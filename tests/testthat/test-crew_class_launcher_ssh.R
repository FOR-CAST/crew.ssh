test_that("build_ssh_args constructs the remote ssh command", {
  spec <- crew_ssh_node(
    "host1",
    1L,
    rscript = "Rscript",
    projdir = "/proj",
    ssh_options = c("-o", "BatchMode=yes")
  )
  args <- build_ssh_args(spec, call = "crew::crew_worker(x)")
  expect_identical(args[1:3], c("-o", "BatchMode=yes", "host1"))
  expect_length(args, 4L)
  expect_identical(args[[4]], "cd '/proj' && 'Rscript' -e 'crew::crew_worker(x)'")
})

test_that("build_ssh_args interleaves r_arguments and omits options when NULL", {
  spec <- crew_ssh_node("a", 1L, rscript = "Rscript", projdir = "/p", ssh_options = NULL)
  args <- build_ssh_args(spec, "f()", r_arguments = c("--vanilla", "--no-echo"))
  expect_identical(args[[1]], "a")
  expect_identical(args[[2]], "cd '/p' && 'Rscript' --vanilla --no-echo -e 'f()'")
})

test_that("build_ssh_args prepends -tt only when request_tty = TRUE", {
  spec <- crew_ssh_node(
    "host1",
    1L,
    rscript = "Rscript",
    projdir = "/p",
    ssh_options = c("-o", "BatchMode=yes")
  )
  expect_identical(
    build_ssh_args(spec, "f()", request_tty = TRUE)[1:4],
    c("-tt", "-o", "BatchMode=yes", "host1")
  )
  expect_false("-tt" %in% build_ssh_args(spec, "f()"))
})

test_that("build_ssh_args waits on the node before R starts when given a delay", {
  spec <- crew_ssh_node("a", 1L, rscript = "Rscript", projdir = "/p", ssh_options = NULL)
  args <- build_ssh_args(spec, "f()", delay = 5)
  expect_identical(args[1:3], c("-S", "none", "a"))
  expect_identical(args[[4]], paste0("cd '/p' && ", stagger_wait(5), " && 'Rscript' -e 'f()'"))
  expect_match(stagger_wait(5), "^\\{ n=5 && while ")
  expect_identical(build_ssh_args(spec, "f()", delay = 0), c("a", "cd '/p' && 'Rscript' -e 'f()'"))
  expect_null(stagger_wait(0))
  ## large delays are written out, not in scientific notation
  expect_match(stagger_wait(1e5), "^\\{ n=100000 ")
})

test_that("a worker that waits connects without ssh connection sharing", {
  ## a later -S replaces an earlier one and overrides ControlPath, so `-S none` comes
  ## after the user's options, right before the host
  user <- c("-o", "ControlMaster=auto", "-o", "ControlPath=~/.ssh/cm-%C", "-S", "/tmp/cm", "-M")
  spec <- crew_ssh_node("a", 1L, rscript = "Rscript", projdir = "/p", ssh_options = user)
  args <- build_ssh_args(spec, "f()", delay = 5)
  expect_identical(args[seq_len(length(user) + 3L)], c(user, "-S", "none", "a"))
  expect_identical(build_ssh_args(spec, "f()")[seq_len(length(user) + 1L)], c(user, "a"))
})

test_that("with a slice, the node checks and sets the slice before it waits", {
  spec <- normalize_nodes(
    c(a = 1L),
    rscript = "Rscript",
    projdir = "/p",
    ssh_options = NULL,
    slice = "crew.slice",
    memory_max = "50%"
  )$a
  cmd <- utils::tail(build_ssh_args(spec, "f()", delay = 3), 1L)
  at <- function(x) regexpr(x, cmd, fixed = TRUE)[[1]]
  expect_gt(at("set-property"), 0L)
  expect_lt(at("set-property"), at("n=3 && while"))
  expect_lt(at("n=3 && while"), at("systemd-run"))
})

test_that("the node's wait starts R only if its ssh session is still there", {
  skip_on_os("windows")
  done <- tempfile("crew_ssh_done_")
  on.exit(unlink(done), add = TRUE)
  ## the waiting shell's parent stands in for the remote sshd
  cmd <- paste(stagger_wait(2), "&& touch", shQuote(done))
  inner <- sprintf("sh -c %s &", shQuote(cmd))
  ## parent stays: R starts after the wait
  stays <- processx::process$new("sh", c("-c", paste(inner, "sleep 4")))
  on.exit(stays$kill(), add = TRUE)
  deadline <- Sys.time() + 6
  while (!file.exists(done) && Sys.time() < deadline) {
    Sys.sleep(0.1)
  }
  expect_true(file.exists(done))
  unlink(done)
  ## parent exits after 0.5 s: the wait ends without starting R
  processx::run("sh", c("-c", paste(inner, "sleep 0.5")))
  Sys.sleep(3)
  expect_false(file.exists(done))
})

test_that("a wait that cannot check its ssh session says so and does not start R", {
  skip_on_os("windows")
  done <- tempfile("crew_ssh_done_")
  bin <- tempfile("crew_ssh_bin_")
  dir.create(bin)
  on.exit(unlink(c(done, bin), recursive = TRUE), add = TRUE)
  ## a `ps` without -p, as on some minimal systems
  writeLines(
    c("#!/bin/sh", "echo 'ps: unrecognized option: p' >&2", "exit 1"),
    file.path(bin, "ps")
  )
  Sys.chmod(file.path(bin, "ps"), "0755")
  res <- processx::run(
    "sh",
    c("-c", paste(stagger_wait(30), "&& touch", shQuote(done))),
    env = c("current", PATH = paste(bin, Sys.getenv("PATH"), sep = ":")),
    error_on_status = FALSE,
    timeout = 10
  )
  expect_identical(res$status, 1L)
  expect_match(res$stderr, "the wait before R starts ended early", fixed = TRUE)
  expect_false(file.exists(done))
})

test_that("R starts on a node are about seconds_stagger apart, counting live workers only", {
  skip_on_os("windows")
  controller <- crew_controller_ssh(
    nodes = c(a = 5L, b = 1L),
    projdir = "/proj",
    host = "127.0.0.1",
    seconds_stagger = 5
  )
  private <- controller$launcher$.__enclos_env__$private
  procs <- list()
  on.exit(
    {
      for (h in procs) try(h$kill(), silent = TRUE)
      try(controller$terminate(), silent = TRUE)
    },
    add = TRUE
  )
  ## as launch_worker() does: work out the delay, start a client, book its start
  start <- function(host, now) {
    delay <- private$.stagger_delay(host, now)
    h <- processx::process$new("sleep", "60")
    procs[[length(procs) + 1L]] <<- h
    private$.retain(h, host)
    private$.ssh_due[[as.character(h$get_pid())]] <- now + delay
    delay
  }
  now <- Sys.time()
  delays <- c(start("a", now), start("a", now), start("b", now), start("a", now + 0.2))
  expect_identical(delays, c(0, 5, 0, 10))
  ## working it out alone does not move the schedule (a worker that fails to spawn)
  expect_identical(private$.stagger_delay("a", now + 0.2), 15)
  expect_identical(private$.stagger_delay("a", now + 0.2), 15)
  ## a client that exits frees its booking: only the earlier ones count
  procs[[4L]]$kill()
  procs[[4L]]$wait(2000)
  expect_identical(private$.stagger_delay("a", now + 0.2), 10)
  expect_length(private$.ssh_due, 3L)
  ## once the node's bookings are long past, the next worker starts at once
  expect_identical(private$.stagger_delay("a", now + 60), 0)
  ## off when seconds_stagger is 0
  launcher <- controller$launcher
  launcher$seconds_stagger <- 0
  expect_identical(private$.stagger_delay("a", now), 0)
  launcher$terminate()
  expect_length(private$.ssh_due, 0L)
})

test_that("no wait is longer than (cap - 1) * seconds_stagger", {
  skip_on_os("windows")
  controller <- crew_controller_ssh(
    nodes = c(a = 2L),
    projdir = "/proj",
    host = "127.0.0.1",
    seconds_stagger = 5
  )
  private <- controller$launcher$.__enclos_env__$private
  procs <- list()
  on.exit(
    {
      for (h in procs) {
        try(h$kill(), silent = TRUE)
      }
      try(controller$terminate(), silent = TRUE)
    },
    add = TRUE
  )
  start <- function(now) {
    delay <- private$.stagger_delay("a", now)
    h <- processx::process$new("sleep", "60")
    procs[[length(procs) + 1L]] <<- h
    private$.retain(h, "a")
    private$.ssh_due[[as.character(h$get_pid())]] <- now + delay
    delay
  }
  now <- Sys.time()
  expect_identical(c(start(now), start(now)), c(0, 5))
  ## the first exits while the second still waits: its replacement would book 5 s after
  ## the second, 9 s away
  procs[[1L]]$kill()
  procs[[1L]]$wait(2000)
  expect_identical(private$.stagger_delay("a", now + 1), 5)
})

test_that("a staggered worker's ssh command waits before R starts", {
  skip_on_os("windows")
  argsfile <- tempfile("crew_ssh_args_")
  bin <- fake_ssh(sprintf('printf "%%s\\n" "$*" >> %s; sleep 60', shQuote(argsfile)))
  path <- Sys.getenv("PATH")
  Sys.setenv(PATH = paste(bin, path, sep = .Platform$path.sep))
  controller <- crew_controller_ssh(
    nodes = c(a = 2L),
    projdir = "/proj",
    host = "127.0.0.1",
    seconds_stagger = 7
  )
  private <- controller$launcher$.__enclos_env__$private
  on.exit(
    {
      for (handle in private$.handles) {
        try(handle$kill(), silent = TRUE)
      }
      try(controller$terminate(), silent = TRUE)
      Sys.setenv(PATH = path)
      unlink(c(bin, argsfile), recursive = TRUE)
    },
    add = TRUE
  )
  controller$launcher$launch_worker(call = "crew::crew_worker()")
  controller$launcher$launch_worker(call = "crew::crew_worker()")
  deadline <- Sys.time() + 5
  while ((!file.exists(argsfile) || length(readLines(argsfile)) < 2L) && Sys.time() < deadline) {
    Sys.sleep(0.05)
  }
  lines <- readLines(argsfile)
  expect_length(lines, 2L)
  expect_length(grep("&& \\{ n=[0-9]+ && while ", lines), 1L)
  expect_length(grep("&& \\{ n=(6|7) && while ", lines), 1L)
  ## only the worker that waits gets a connection of its own
  expect_length(grep("-S none ", lines, fixed = TRUE), 1L)
})

test_that("build_ssh_args is unchanged without a slice", {
  spec <- normalize_nodes(
    c(host1 = 1L),
    rscript = "Rscript",
    projdir = "/proj",
    ssh_options = NULL
  )$host1
  expect_identical(build_ssh_args(spec, "f()")[[2]], "cd '/proj' && 'Rscript' -e 'f()'")
})

test_that("build_ssh_args runs R in a scope in the node's slice", {
  spec <- crew_ssh_node("a", 1L, rscript = "Rscript", projdir = "/p", slice = "crew.slice")
  expect_identical(
    build_ssh_args(spec, "f()")[[2]],
    paste(
      "cd '/p' &&",
      "systemd-run --user --scope --quiet --collect --slice='crew.slice' 'Rscript' -e 'f()'"
    )
  )
})

test_that("build_ssh_args sets the slice's limit before R starts", {
  spec <- crew_ssh_node(
    "a",
    1L,
    rscript = "Rscript",
    projdir = "/p",
    slice = "crew.slice",
    memory_max = "50%"
  )
  steps <- strsplit(build_ssh_args(spec, "f()")[[2]], " && ", fixed = TRUE)[[1]]
  expect_length(steps, 4L)
  expect_identical(steps[[1]], "cd '/p'")
  expect_match(steps[[2]], memory_delegated_command, fixed = TRUE)
  expect_identical(
    steps[[3]],
    "systemctl --user set-property --runtime 'crew.slice' 'MemoryMax=50%' MemorySwapMax=0"
  )
  expect_identical(
    steps[[4]],
    "systemd-run --user --scope --quiet --collect --slice='crew.slice' 'Rscript' -e 'f()'"
  )
})

## Run a node's remote command here under sh, with stand-ins for grep, systemctl,
## systemd-run and Rscript that log their arguments (systemd-run then runs the command it
## was given), so the shell text itself is exercised without systemd or ssh.
run_remote_here <- function(spec, delegated = TRUE) {
  bin <- tempfile("crew_ssh_bin_")
  dir.create(bin)
  calls <- file.path(bin, "calls.log")
  stub <- function(name, ...) {
    writeLines(
      c("#!/bin/sh", sprintf('echo "%s $*" >> "%s"', name, calls), ...),
      file.path(bin, name)
    )
    Sys.chmod(file.path(bin, name), "0755")
  }
  stub("grep", sprintf("exit %d", if (delegated) 0L else 1L))
  stub("systemctl")
  stub(
    "systemd-run",
    'while [ $# -gt 0 ]; do case "$1" in --*) shift ;; *) break ;; esac; done',
    'exec "$@"'
  )
  stub("Rscript")
  withr::defer(unlink(bin, recursive = TRUE))
  withr::local_envvar(PATH = paste(bin, Sys.getenv("PATH"), sep = .Platform$path.sep))
  spec$rscript <- "Rscript"
  spec$projdir <- tempdir()
  result <- processx::run(
    "sh",
    c("-c", remote_command(spec, c("-e", shQuote("f()")))),
    error_on_status = FALSE
  )
  result$calls <- if (file.exists(calls)) readLines(calls) else character()
  result
}

test_that("the remote command sets the limit, then runs R in the slice", {
  skip_on_os("windows")
  spec <- crew_ssh_node("a", 1L, slice = "crew.slice", memory_max = "50%")
  result <- run_remote_here(spec)
  expect_identical(result$status, 0L)
  expect_length(result$calls, 4L)
  expect_match(
    result$calls[[1]],
    "^grep -qw memory /sys/fs/cgroup/user.slice/user-[0-9]+[.]slice/user@[0-9]+[.]service/"
  )
  expect_identical(
    result$calls[-1],
    c(
      "systemctl --user set-property --runtime crew.slice MemoryMax=50% MemorySwapMax=0",
      "systemd-run --user --scope --quiet --collect --slice=crew.slice Rscript -e f()",
      "Rscript -e f()"
    )
  )
})

test_that("the remote command refuses to start R when the limit cannot hold", {
  skip_on_os("windows")
  spec <- crew_ssh_node("a", 1L, slice = "crew.slice", memory_max = "50%")
  result <- run_remote_here(spec, delegated = FALSE)
  expect_identical(result$status, 1L)
  expect_match(result$stderr, "memory controller is not delegated")
  expect_length(result$calls, 1L)
  expect_match(result$calls[[1]], "^grep ")
})

test_that("dispatcher_port extracts the port from a crew_worker url", {
  call <- 'crew::crew_worker(settings = list(url = "tcp://127.0.0.1:57231", x = 1))'
  expect_identical(dispatcher_port(call), 57231L)
  expect_identical(dispatcher_port('list(url = "tcp://localhost:5000")'), 5000L)
  expect_true(is.na(dispatcher_port("no url here")))
})

test_that("rewrite_url_port repoints only the dispatcher port", {
  expect_identical(
    rewrite_url_port('url = "tcp://127.0.0.1:57231"', 57231L, 49152L),
    'url = "tcp://127.0.0.1:49152"'
  )
  ## a like-numbered token elsewhere is left untouched
  expect_identical(
    rewrite_url_port('x = 57231; "tcp://127.0.0.1:57231"', 57231L, 49152L),
    'x = 57231; "tcp://127.0.0.1:49152"'
  )
})

test_that("build_ssh_args adds the reverse-tunnel forward when requested", {
  spec <- crew_ssh_node(
    "host1",
    1L,
    rscript = "Rscript",
    projdir = "/p",
    ssh_options = c("-o", "BatchMode=yes")
  )
  args <- build_ssh_args(spec, "f()", tunnel = "49152:127.0.0.1:55000")
  expect_identical(args[1:4], c("-R", "49152:127.0.0.1:55000", "-o", "ExitOnForwardFailure=yes"))
  expect_false("-R" %in% build_ssh_args(spec, "f()"))
})

test_that("weighted_pick distributes launches in proportion to caps", {
  caps <- c(small = 1L, big = 3L)
  assigned <- caps * 0L
  picks <- character(sum(caps))
  for (i in seq_len(sum(caps))) {
    index <- weighted_pick(assigned, caps)
    host <- names(caps)[index]
    picks[i] <- host
    assigned[host] <- assigned[host] + 1L
  }
  expect_identical(as.integer(table(factor(picks, levels = names(caps)))), c(1L, 3L))
})

test_that("the launcher subclasses crew_class_launcher", {
  controller <- crew_controller_ssh(
    nodes = c(a = 1L, b = 3L),
    projdir = "/proj",
    host = "127.0.0.1"
  )
  on.exit(try(controller$terminate(), silent = TRUE), add = TRUE)
  expect_s3_class(controller$launcher, "crew_class_launcher_ssh")
  expect_s3_class(controller$launcher, "crew_class_launcher")
})

## Worker stdout/stderr is the only record of why a worker died: the ssh client
## forwards the remote R's output, and ssh's own "Timeout, server not
## responding" goes to the same stream. Discarding it makes a lost worker
## undiagnosable, which is what happened before these tests existed.
ssh_controller <- function(...) {
  crew_controller_ssh(nodes = c(a = 1L), projdir = "/proj", host = "127.0.0.1", ...)
}

test_that("log paths are NULL when no log directory is configured", {
  controller <- ssh_controller()
  on.exit(try(controller$terminate(), silent = TRUE), add = TRUE)
  private <- controller$launcher$.__enclos_env__$private
  expect_null(private$.log_path("stdout", "worker1"))
  expect_null(private$.log_path("stderr", "worker1"))
})

test_that("log paths are per-worker files under the configured directory", {
  dir <- tempfile("crew_ssh_logs_")
  joined <- ssh_controller(log_directory = dir)
  on.exit(try(joined$terminate(), silent = TRUE), add = TRUE)
  private <- joined$launcher$.__enclos_env__$private
  expect_identical(private$.log_path("stdout", "w1"), file.path(dir, "w1.log"))
  ## joined by default, so stderr is merged into the stdout file
  expect_identical(private$.log_path("stderr", "w1"), "2>&1")

  split <- ssh_controller(log_directory = dir, log_join = FALSE)
  on.exit(try(split$terminate(), silent = TRUE), add = TRUE)
  private_split <- split$launcher$.__enclos_env__$private
  expect_identical(private_split$.log_path("stdout", "w1"), file.path(dir, "w1-stdout.log"))
  expect_identical(private_split$.log_path("stderr", "w1"), file.path(dir, "w1-stderr.log"))
})

test_that("log_prepare creates the log directory", {
  root <- tempfile("crew_ssh_logs_")
  dir <- file.path(root, "nested")
  controller <- ssh_controller(log_directory = dir)
  on.exit(
    {
      try(controller$terminate(), silent = TRUE)
      unlink(root, recursive = TRUE)
    },
    add = TRUE
  )
  expect_false(dir.exists(dir))
  controller$launcher$.__enclos_env__$private$.log_prepare()
  expect_true(dir.exists(dir))
})

## crew drops its launch records, and with them the handles launch_worker() returns, once later
## workers connect. A collected handle killed its ssh client (`cleanup = TRUE`), and with it the
## worker's connection and reverse tunnel, mid-task.

## the host is an ssh client's second-to-last argument (the last is the remote command)
host_of <- function(handle) {
  args <- handle$get_cmdline()
  args[length(args) - 1L]
}

## running ssh clients per host
live_by_host <- function(private, hosts) {
  running <- Filter(function(h) h$is_alive(), private$.handles)
  as.integer(table(factor(vapply(running, host_of, character(1L)), levels = hosts)))
}

test_that("a worker's ssh client survives garbage collection of crew's handle", {
  skip_on_os("windows")
  beat <- tempfile("crew_ssh_beat_")
  bin <- fake_ssh('i=0; while :; do i=$((i+1)); echo $i > "$CREW_SSH_TEST_BEAT"; sleep 0.1; done')
  path <- Sys.getenv("PATH")
  Sys.setenv(PATH = paste(bin, path, sep = .Platform$path.sep), CREW_SSH_TEST_BEAT = beat)
  controller <- ssh_controller()
  private <- controller$launcher$.__enclos_env__$private
  on.exit(
    {
      for (handle in private$.handles) {
        try(handle$kill(), silent = TRUE)
      }
      try(controller$terminate(), silent = TRUE)
      Sys.setenv(PATH = path)
      Sys.unsetenv("CREW_SSH_TEST_BEAT")
      unlink(c(bin, beat), recursive = TRUE)
    },
    add = TRUE
  )
  controller$launcher$launch_worker(call = "crew::crew_worker()")
  Sys.sleep(0.5)
  invisible(gc(full = TRUE))
  Sys.sleep(0.5)
  first <- as.integer(readLines(beat))
  Sys.sleep(0.5)
  expect_gt(as.integer(readLines(beat)), first)
})

test_that("the launcher drops exited ssh clients and releases the rest on terminate", {
  skip_on_os("windows")
  bin <- fake_ssh("exit 0")
  path <- Sys.getenv("PATH")
  Sys.setenv(PATH = paste(bin, path, sep = .Platform$path.sep))
  controller <- ssh_controller()
  private <- controller$launcher$.__enclos_env__$private
  on.exit(
    {
      try(controller$terminate(), silent = TRUE)
      Sys.setenv(PATH = path)
      unlink(bin, recursive = TRUE)
    },
    add = TRUE
  )
  first <- controller$launcher$launch_worker(call = "crew::crew_worker()")
  first$wait(5000)
  controller$launcher$launch_worker(call = "crew::crew_worker()")
  expect_length(private$.handles, 1L)
  controller$launcher$terminate()
  expect_length(private$.handles, 0L)
})

## Placement by cumulative launches let a node exceed its cap once workers were replaced (after a
## crash, or with tasks_max): a node whose workers finished sooner kept getting its share.
test_that("each launch goes to the node with the lowest share of live workers", {
  skip_on_os("windows")
  bin <- fake_ssh("sleep 60")
  path <- Sys.getenv("PATH")
  Sys.setenv(PATH = paste(bin, path, sep = .Platform$path.sep))
  controller <- crew_controller_ssh(
    nodes = c(a = 1L, b = 3L),
    projdir = "/proj",
    host = "127.0.0.1"
  )
  private <- controller$launcher$.__enclos_env__$private
  on.exit(
    {
      for (handle in private$.handles) {
        try(handle$kill(), silent = TRUE)
      }
      try(controller$terminate(), silent = TRUE)
      Sys.setenv(PATH = path)
      unlink(bin, recursive = TRUE)
    },
    add = TRUE
  )
  for (i in 1:4) {
    controller$launcher$launch_worker(call = "crew::crew_worker()")
  }
  expect_identical(live_by_host(private, c("a", "b")), c(1L, 3L))
  ## a worker on b exits: the next launch refills b, although a has had fewer launches
  exited <- Filter(function(h) host_of(h) == "b", private$.handles)[[1L]]
  exited$kill()
  exited$wait(5000)
  controller$launcher$launch_worker(call = "crew::crew_worker()")
  expect_identical(live_by_host(private, c("a", "b")), c(1L, 3L))
})

## crew asks for a replacement as soon as a worker disconnects, while that worker's ssh client is
## still exiting. With every node still counted full, the tie sent the replacement to the first
## node, over its cap.
test_that("a launch onto full nodes waits for an exiting worker's slot", {
  skip_on_os("windows")
  bin <- fake_ssh('sleep "$CREW_SSH_TEST_SLEEP"')
  path <- Sys.getenv("PATH")
  Sys.setenv(PATH = paste(bin, path, sep = .Platform$path.sep))
  controller <- crew_controller_ssh(
    nodes = c(a = 1L, b = 1L),
    projdir = "/proj",
    host = "127.0.0.1"
  )
  private <- controller$launcher$.__enclos_env__$private
  on.exit(
    {
      for (handle in private$.handles) {
        try(handle$kill(), silent = TRUE)
      }
      try(controller$terminate(), silent = TRUE)
      Sys.setenv(PATH = path)
      Sys.unsetenv("CREW_SSH_TEST_SLEEP")
      unlink(bin, recursive = TRUE)
    },
    add = TRUE
  )
  Sys.setenv(CREW_SSH_TEST_SLEEP = "60")
  controller$launcher$launch_worker(call = "crew::crew_worker()")
  Sys.setenv(CREW_SSH_TEST_SLEEP = "2")
  controller$launcher$launch_worker(call = "crew::crew_worker()")
  Sys.setenv(CREW_SSH_TEST_SLEEP = "60")
  expect_message(
    controller$launcher$launch_worker(call = "crew::crew_worker()"),
    "every node at its cap \\(a=1 b=1\\); a slot freed after"
  )
  Sys.sleep(0.5)
  expect_identical(live_by_host(private, c("a", "b")), c(1L, 1L))
})

## crew also asked for workers while more than the caps' total were connected, one a minute.
## Started anyway after the wait, they put every node over its cap and sat idle.
test_that("a launch onto full nodes starts nothing when no slot frees", {
  skip_on_os("windows")
  bin <- fake_ssh("sleep 60")
  path <- Sys.getenv("PATH")
  Sys.setenv(PATH = paste(bin, path, sep = .Platform$path.sep))
  controller <- crew_controller_ssh(
    nodes = c(a = 1L, b = 1L),
    projdir = "/proj",
    host = "127.0.0.1"
  )
  private <- controller$launcher$.__enclos_env__$private
  private$.seconds_full <- 0.5
  on.exit(
    {
      for (handle in private$.handles) {
        try(handle$kill(), silent = TRUE)
      }
      try(controller$terminate(), silent = TRUE)
      Sys.setenv(PATH = path)
      unlink(bin, recursive = TRUE)
    },
    add = TRUE
  )
  controller$launcher$launch_worker(call = "crew::crew_worker()")
  controller$launcher$launch_worker(call = "crew::crew_worker()")
  expect_message(
    handle <- controller$launcher$launch_worker(call = "crew::crew_worker()"),
    "every node at its cap \\(a=1 b=1\\); none freed in [0-9.]+ s, so no worker was started\n?$"
  )
  expect_null(handle)
  expect_length(private$.handles, 2L)
  expect_identical(live_by_host(private, c("a", "b")), c(1L, 1L))
  ## a request for several workers stops at the first refused
  out <- collect_messages(
    controller$launcher$launch_workers(call = "crew::crew_worker()", n = 3L)
  )
  expect_identical(out$value, list(NULL, NULL, NULL))
  expect_length(grep("crew asked for 3 workers; live a=1/1 b=1/1", out$messages, fixed = TRUE), 1L)
  expect_length(grep("none freed in", out$messages, fixed = TRUE), 1L)
  expect_length(private$.handles, 2L)
})

test_that("a request for several workers shares one wait", {
  skip_on_os("windows")
  ## with CREW_SSH_TEST_FLAG set, a worker's ssh client exits once that file exists
  bin <- fake_ssh(paste(
    'if [ -n "$CREW_SSH_TEST_FLAG" ]; then',
    'while [ ! -e "$CREW_SSH_TEST_FLAG" ]; do sleep 0.05; done;',
    "else sleep 60; fi"
  ))
  flag <- tempfile("crew_ssh_flag_")
  path <- Sys.getenv("PATH")
  Sys.setenv(PATH = paste(bin, path, sep = .Platform$path.sep))
  controller <- crew_controller_ssh(nodes = c(a = 2L), projdir = "/proj", host = "127.0.0.1")
  private <- controller$launcher$.__enclos_env__$private
  private$.seconds_full <- 4
  on.exit(
    {
      for (handle in private$.handles) {
        try(handle$kill(), silent = TRUE)
      }
      try(controller$terminate(), silent = TRUE)
      Sys.setenv(PATH = path)
      Sys.unsetenv("CREW_SSH_TEST_FLAG")
      unlink(c(bin, flag), recursive = TRUE)
    },
    add = TRUE
  )
  Sys.setenv(CREW_SSH_TEST_FLAG = flag)
  controller$launcher$launch_worker(call = "crew::crew_worker()")
  Sys.unsetenv("CREW_SSH_TEST_FLAG")
  controller$launcher$launch_worker(call = "crew::crew_worker()")
  ## the first worker's slot frees ~1 s into the request; the second worker waits out the
  ## rest of the request's 4 s, not 4 s of its own
  system2("sh", c("-c", shQuote(paste("sleep 1; touch", shQuote(flag)))), wait = FALSE)
  out <- collect_messages(
    controller$launcher$launch_workers(call = "crew::crew_worker()", n = 2L)
  )
  expect_false(is.null(out$value[[1L]]))
  expect_null(out$value[[2L]])
  expect_length(grep("a slot freed after", out$messages, fixed = TRUE), 1L)
  expect_length(grep("this request's wait was used up", out$messages, fixed = TRUE), 1L)
  ## the shared end is cleared with the request
  expect_null(private$.ssh_deadline)
  ## the request message gives the counts before the request
  expect_match(out$messages[[1L]], "crew.ssh was asked for 0 workers and started 0", fixed = TRUE)
  expect_identical(c(private$.ssh_asked, private$.ssh_started), c(2L, 1L))
  ## counted from the controller's start, as crew counts its launches
  controller$launcher$terminate()
  expect_identical(c(private$.ssh_asked, private$.ssh_started), c(0L, 0L))
})

## the refusal goes through crew's own accounting: crew records the launch, counts it as
## failed once seconds_launch has passed, and asks again
test_that("crew counts a refused launch as failed and asks again", {
  skip_on_os("windows")
  bin <- fake_ssh("sleep 60")
  path <- Sys.getenv("PATH")
  Sys.setenv(PATH = paste(bin, path, sep = .Platform$path.sep))
  controller <- crew_controller_ssh(
    nodes = c(a = 1L),
    projdir = "/proj",
    host = "127.0.0.1",
    seconds_launch = 1
  )
  private <- controller$launcher$.__enclos_env__$private
  on.exit(
    {
      for (handle in private$.handles) {
        try(handle$kill(), silent = TRUE)
      }
      try(controller$terminate(), silent = TRUE)
      Sys.setenv(PATH = path)
      unlink(bin, recursive = TRUE)
    },
    add = TRUE
  )
  controller$start()
  private$.seconds_full <- 0.3
  controller$launcher$launch_worker(call = "crew::crew_worker()")
  status <- c(connections = 0L, cumulative = 0L, awaiting = 1L, executing = 0L)
  out <- collect_messages(controller$launcher$scale(status = status))
  expect_length(grep("crew asked for 1 worker; live a=1/1", out$messages, fixed = TRUE), 1L)
  expect_length(grep("none freed in [0-9.]+ s, so no worker was started\n?$", out$messages), 1L)
  expect_identical(utils::tail(controller$launcher$launches$total, 1L), 1L)
  Sys.sleep(1.5)
  out <- collect_messages(controller$launcher$scale(status = status))
  expect_identical(controller$launcher$failed, 1L)
  expect_identical(utils::tail(controller$launcher$launches$total, 1L), 2L)
  ## the request message shows crew's counts as it decided: one launch, now failed
  expect_length(grep("launches 1, failed 1", out$messages, fixed = TRUE), 1L)
  expect_length(grep("so no worker was started", out$messages, fixed = TRUE), 1L)
  expect_length(private$.handles, 1L)
})

test_that("scale() keeps crew's counts for the launch messages", {
  controller <- crew_controller_ssh(nodes = c(a = 1L), projdir = "/proj", host = "127.0.0.1")
  on.exit(try(controller$terminate(), silent = TRUE), add = TRUE)
  private <- controller$launcher$.__enclos_env__$private
  ## no tasks, so scale() launches nothing
  controller$launcher$scale(status = c(connections = 3L, cumulative = 5L, awaiting = 0L, executing = 0L))
  expect_match(
    private$.counts(),
    paste0(
      "^crew at [0-9:]{8}: connections 3, cumulative 5, awaiting 0, executing 0; launches 0, ",
      "failed 0; crew.ssh was asked for 0 workers and started 0$"
    )
  )
  ## a count missing from crew's status reads NA rather than stopping the launch
  private$.ssh_status <- c(connections = 3L)
  expect_match(private$.counts(), "connections 3, cumulative NA, awaiting NA", fixed = TRUE)
  controller$launcher$terminate()
  expect_null(private$.ssh_status)
})
