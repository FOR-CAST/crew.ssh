# The bundled node-provisioning template (inst/templates) restores the default renv
# profile and then each profile in `crew.ssh.renv_profiles`. These tests run it
# with --dry-run in a scratch project. The dry run still runs the read-only ssh
# preflight, but the host is under .invalid, so it fails at name resolution and
# the script goes on to print the remote script it would run.

run_template_dry_run <- function(
  renv_profiles = NULL,
  profile_locks = character(),
  local_library = NULL
) {
  template <- system.file("templates", "sync-nodes.R", package = "crew.ssh")
  dir <- tempfile("crew-ssh-template-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)

  hosts <- c(
    "options(",
    "  crew.ssh.nodes = c('unresolvable-host.invalid' = 1L),",
    "  crew.ssh.projdir = '/srv/project',",
    "  crew.ssh.branch = 'main',",
    "  crew.ssh.rscript = 'Rscript-9.9.9'",
    ")",
    if (!is.null(renv_profiles)) {
      sprintf("options(crew.ssh.renv_profiles = %s)", deparse(renv_profiles))
    },
    if (!is.null(local_library)) {
      sprintf("options(crew.ssh.local_library = %s)", deparse(local_library))
    }
  )
  writeLines(hosts, file.path(dir, "_hosts.R"))
  for (p in profile_locks) {
    dir.create(file.path(dir, "renv", "profiles", p), recursive = TRUE)
    writeLines("{}", file.path(dir, "renv", "profiles", p, "renv.lock"))
  }

  res <- processx::run(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", template, "--dry-run"),
    wd = dir,
    error_on_status = FALSE,
    stderr_to_stdout = TRUE,
    timeout = 120
  )
  ## right-trimmed: the script prints the remote script with cat(x, "\n"), which
  ## leaves a space before the final newline
  lines <- trimws(strsplit(res$stdout, "\n", fixed = TRUE)[[1]], which = "right")
  list(status = res$status, lines = lines)
}

default_restore <- "Rscript-9.9.9 -e 'renv::restore(prompt = FALSE)'"

test_that("each extra profile is restored after the default profile", {
  out <- run_template_dry_run(c("landr", "dev"), profile_locks = c("landr", "dev"))
  expect_identical(out$status, 0L)

  at <- function(line) match(line, out$lines)
  default <- at(default_restore)
  landr <- at("RENV_PROFILE=landr Rscript-9.9.9 -e 'renv::restore(prompt = FALSE)'")
  dev <- at("RENV_PROFILE=dev Rscript-9.9.9 -e 'renv::restore(prompt = FALSE)'")
  done <- at("echo '[done]'")

  expect_false(anyNA(c(default, landr, dev, done)))
  expect_true(default < landr && landr < dev && dev < done)
  expect_true(any(out$lines == "Extra renv profiles: landr, dev"))
})

test_that("without the option only the default profile is restored", {
  out <- run_template_dry_run()
  expect_identical(out$status, 0L)
  expect_true(default_restore %in% out$lines)
  expect_false(any(grepl("RENV_PROFILE", out$lines, fixed = TRUE)))
})

test_that("a profile name that is not a plain name stops before any node is contacted", {
  out <- run_template_dry_run("landr; rm -rf ~", profile_locks = character())
  expect_false(identical(out$status, 0L))
  expect_true(any(grepl("crew.ssh.renv_profiles must be profile names", out$lines, fixed = TRUE)))
  expect_false(any(grepl("preflight", out$lines, fixed = TRUE)))
})

test_that("renv's own 'default' profile name and path components are rejected", {
  for (bad in c("default", "..")) {
    out <- run_template_dry_run(bad, profile_locks = character())
    expect_false(identical(out$status, 0L))
    expect_true(any(grepl("other than 'default'", out$lines, fixed = TRUE)))
  }
})

test_that("a profile without a lockfile stops before any node is contacted", {
  out <- run_template_dry_run(c("landr", "typo"), profile_locks = "landr")
  expect_false(identical(out$status, 0L))
  expect_true(any(grepl("renv.lock for crew.ssh.renv_profiles: typo", out$lines, fixed = TRUE)))
  expect_false(any(grepl("preflight", out$lines, fixed = TRUE)))
})

test_that("with crew.ssh.local_library each library is copied in a script of its own", {
  out <- run_template_dry_run("landr", profile_locks = "landr", local_library = TRUE)
  expect_identical(out$status, 0L)
  at <- function(pattern) grep(pattern, out$lines)[1L]
  landr_restore <- at("^RENV_PROFILE=landr Rscript-9.9.9 -e 'renv::restore")
  restore_done <- at("^echo '\\[done\\]'")
  copy_header <- at("^--- DRY RUN: copy script")
  copy_cd <- grep("^cd '/srv/project'$", out$lines)[2L]
  default_copy <- at("^r_out=\\$\\(Rscript-9.9.9 -e")
  landr_copy <- at("^r_out=\\$\\(RENV_PROFILE=landr Rscript-9.9.9 -e")
  positions <- c(landr_restore, restore_done, copy_header, copy_cd, default_copy, landr_copy)
  expect_false(anyNA(positions))
  expect_false(is.unsorted(positions, strictly = TRUE))
  expect_identical(out$lines[copy_cd - 1L], "set -e")
  expect_length(grep("cp -RL", out$lines, fixed = TRUE), 2L)
  expect_true(any(grepl("^Local library: once every node has restored", out$lines)))
})

test_that("without crew.ssh.local_library nothing is copied", {
  out <- run_template_dry_run()
  expect_identical(out$status, 0L)
  expect_false(any(grepl("cp -RL", out$lines, fixed = TRUE)))
  expect_false(any(grepl("copy script", out$lines, fixed = TRUE)))
  out <- run_template_dry_run(local_library = FALSE)
  expect_false(any(grepl("cp -RL", out$lines, fixed = TRUE)))
})

## Run the dry run's copy commands for the default library from `root` (the project), with
## a fake Rscript that reports `lib` as the library, as renv::paths$library() would.
## `fake_r` replaces the fake Rscript's commands.
run_copy_commands <- function(
  out,
  root,
  lib,
  fake_r = c("echo 'renv noise'", "echo \"CREWSSH_LIB=$CREWSSH_TEST_LIB\"")
) {
  first <- grep("^r_out=\\$\\(Rscript-9.9.9 -e", out$lines)[1L]
  last <- grep("packages in \\$lib", out$lines)[1L]
  bin <- file.path(root, "bin")
  dir.create(bin, showWarnings = FALSE)
  fake <- file.path(bin, "Rscript-9.9.9")
  writeLines(c("#!/bin/sh", fake_r), fake)
  Sys.chmod(fake, "0755")
  script <- c("set -e", out$lines[first:last])
  processx::run(
    "bash",
    c("-c", paste(script, collapse = "\n")),
    wd = root,
    env = c("current", PATH = paste(bin, Sys.getenv("PATH"), sep = ":"), CREWSSH_TEST_LIB = lib),
    error_on_status = FALSE
  )
}

## a project with a package cache and a library under it; `pkgs` are linked into the cache
copy_fixture <- function(pkgs = "pkgA") {
  root <- tempfile("crew-ssh-proj-")
  dir.create(root)
  root <- normalizePath(root)
  cache <- file.path(root, "cache")
  lib <- file.path(root, "renv", "library")
  dir.create(lib, recursive = TRUE)
  for (pkg in pkgs) {
    dir.create(file.path(cache, pkg), recursive = TRUE)
    writeLines(pkg, file.path(cache, pkg, "DESCRIPTION"))
    file.symlink(file.path(cache, pkg), file.path(lib, pkg))
  }
  list(root = root, cache = cache, lib = lib)
}

test_that("the copy reads the library path that R prints", {
  out <- run_template_dry_run(local_library = TRUE)
  line <- grep("^r_out=\\$\\(Rscript-9.9.9 -e", out$lines, value = TRUE)[1L]
  code <- sub("^.*-e '(.*)'\\)$", "\\1", line)
  code <- sub("renv::paths$library()", "\"/x/lib\"", code, fixed = TRUE)
  expect_identical(utils::capture.output(eval(parse(text = code))), "CREWSSH_LIB=/x/lib")
})

test_that("the copy swaps each linked package for a copy and leaves others alone", {
  skip_on_os("windows")
  out <- run_template_dry_run(local_library = TRUE)
  fx <- copy_fixture(c("pkgA", "pkgC"))
  on.exit(unlink(fx$root, recursive = TRUE), add = TRUE)
  dir.create(file.path(fx$lib, "pkgB"))
  writeLines("B", file.path(fx$lib, "pkgB", "DESCRIPTION"))
  ## left over from an interrupted sync
  stage <- paste0(fx$lib, ".crewssh-staging")
  dir.create(file.path(stage, "pkgC"), recursive = TRUE)
  res <- run_copy_commands(out, fx$root, fx$lib)
  expect_identical(res$status, 0L)
  for (pkg in c("pkgA", "pkgC")) {
    expect_identical(unname(Sys.readlink(file.path(fx$lib, pkg))), "")
    expect_identical(readLines(file.path(fx$lib, pkg, "DESCRIPTION")), pkg)
    expect_true(dir.exists(file.path(fx$cache, pkg)))
  }
  expect_identical(readLines(file.path(fx$lib, "pkgB", "DESCRIPTION")), "B")
  expect_false(dir.exists(stage))
  expect_match(res$stdout, "3 packages in ", fixed = TRUE)
})

test_that("a link to a missing cache entry is left as it is, with a warning", {
  skip_on_os("windows")
  out <- run_template_dry_run(local_library = TRUE)
  fx <- copy_fixture("pkgA")
  on.exit(unlink(fx$root, recursive = TRUE), add = TRUE)
  ## e.g. a package dropped from renv.lock whose cache entry was later removed
  file.symlink(file.path(fx$cache, "gone"), file.path(fx$lib, "pkgD"))
  res <- run_copy_commands(out, fx$root, fx$lib)
  expect_identical(res$status, 0L)
  expect_match(res$stderr, "pkgD links to a missing cache entry", fixed = TRUE)
  expect_identical(unname(Sys.readlink(file.path(fx$lib, "pkgD"))), file.path(fx$cache, "gone"))
  expect_identical(unname(Sys.readlink(file.path(fx$lib, "pkgA"))), "")
})

test_that("a failed copy leaves the package linked and stops the sync", {
  skip_on_os("windows")
  skip_if(identical(Sys.info()[["effective_user"]], "root"), "root reads unreadable files")
  out <- run_template_dry_run(local_library = TRUE)
  fx <- copy_fixture("pkgD")
  on.exit(unlink(fx$root, recursive = TRUE), add = TRUE)
  ## a file that cannot be read cannot be copied
  Sys.chmod(file.path(fx$cache, "pkgD", "DESCRIPTION"), "0000")
  res <- run_copy_commands(out, fx$root, fx$lib)
  expect_false(identical(res$status, 0L))
  expect_match(res$stderr, "copying .*pkgD failed")
  expect_identical(unname(Sys.readlink(file.path(fx$lib, "pkgD"))), file.path(fx$cache, "pkgD"))
  expect_length(list.files(paste0(fx$lib, ".crewssh-staging")), 0L)
  expect_length(list.files(fx$lib), 1L)
})

test_that("a copy that cannot be moved in says the package is missing and where its copy is", {
  skip_on_os("windows")
  out <- run_template_dry_run(local_library = TRUE)
  fx <- copy_fixture("pkgA")
  on.exit(unlink(fx$root, recursive = TRUE), add = TRUE)
  ## a final rename that fails, after the link is removed
  dir.create(file.path(fx$root, "bin"))
  writeLines(c("#!/bin/sh", "exit 1"), file.path(fx$root, "bin", "mv"))
  Sys.chmod(file.path(fx$root, "bin", "mv"), "0755")
  res <- run_copy_commands(out, fx$root, fx$lib)
  stage <- paste0(fx$lib, ".crewssh-staging")
  expect_false(identical(res$status, 0L))
  expect_match(res$stderr, "pkgA is missing", fixed = TRUE)
  expect_match(res$stderr, file.path(stage, "pkgA"), fixed = TRUE)
  expect_false(file.exists(file.path(fx$lib, "pkgA")))
  expect_identical(readLines(file.path(stage, "pkgA", "DESCRIPTION")), "pkgA")
})

test_that("an R error stops the copy with R's message", {
  skip_on_os("windows")
  out <- run_template_dry_run(local_library = TRUE)
  fx <- copy_fixture("pkgA")
  on.exit(unlink(fx$root, recursive = TRUE), add = TRUE)
  res <- run_copy_commands(out, fx$root, fx$lib, fake_r = c("echo 'Error: boom' >&2", "exit 1"))
  expect_false(identical(res$status, 0L))
  expect_match(res$stderr, "Error: boom", fixed = TRUE)
  expect_no_match(res$stderr, "no project library", fixed = TRUE)
  expect_identical(unname(Sys.readlink(file.path(fx$lib, "pkgA"))), file.path(fx$cache, "pkgA"))
})

test_that("a library outside the project is not copied into", {
  skip_on_os("windows")
  out <- run_template_dry_run(local_library = TRUE)
  fx <- copy_fixture("pkgA")
  other <- tempfile("crew-ssh-proj-")
  dir.create(other)
  other <- normalizePath(other)
  on.exit(unlink(c(fx$root, other), recursive = TRUE), add = TRUE)
  res <- run_copy_commands(out, other, fx$lib)
  expect_false(identical(res$status, 0L))
  expect_match(res$stderr, "outside the project", fixed = TRUE)
  expect_identical(unname(Sys.readlink(file.path(fx$lib, "pkgA"))), file.path(fx$cache, "pkgA"))
})

## Run the template for real against fake nodes that share one codename, so the first is
## the warm node and the rest fan out after it; with `prewarmed`, the codename is the
## control node's, so all restore at once. A fake `ssh` on PATH answers the codename
## preflight, logs each restore and copy, and fails the steps named in `fail`
## ("<host>:restore" or "<host>:copy"). `args` are passed to the template.
run_template_fake_nodes <- function(
  nodes,
  fail = character(),
  local_library = TRUE,
  prewarmed = FALSE,
  args = character()
) {
  template <- system.file("templates", "sync-nodes.R", package = "crew.ssh")
  dir <- tempfile("crew-ssh-template-")
  bin <- file.path(dir, "bin")
  dir.create(bin, recursive = TRUE)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  writeLines(
    c(
      "options(",
      sprintf("  crew.ssh.nodes = c(%s),", paste(sprintf("'%s' = 1L", nodes), collapse = ", ")),
      "  crew.ssh.projdir = '/srv/project',",
      "  crew.ssh.branch = 'main',",
      "  crew.ssh.rscript = 'Rscript-9.9.9',",
      sprintf("  crew.ssh.local_library = %s", deparse(local_library)),
      ")"
    ),
    file.path(dir, "_hosts.R")
  )
  writeLines(
    c(
      "#!/bin/sh",
      "## the host is the argument before the remote command, 'bash -s'",
      "for a; do [ \"$a\" = bash ] && break; host=$a; done",
      "script=$(cat)",
      "case \"$script\" in",
      "  *lsb_release*)",
      "    if [ -n \"$CREWSSH_TEST_PREWARMED\" ]; then printf '%s\\n' \"$script\" | sh",
      "    else echo crewssh-test-codename; fi",
      "    exit 0 ;;",
      "  *renv::restore*) step=restore ;;",
      "  *) step=copy ;;",
      "esac",
      "echo \"$step $host\" >> \"$CREWSSH_TEST_LOG\"",
      "case \" $CREWSSH_TEST_FAIL \" in *\" $host:$step \"*) echo \"$step failed\" >&2; exit 3 ;; esac",
      "echo \"[$step] ok\""
    ),
    file.path(bin, "ssh")
  )
  Sys.chmod(file.path(bin, "ssh"), "0755")
  log <- file.path(dir, "steps.log")
  file.create(log)
  res <- processx::run(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", template, args),
    wd = dir,
    env = c(
      "current",
      PATH = paste(bin, Sys.getenv("PATH"), sep = ":"),
      CREWSSH_TEST_LOG = log,
      CREWSSH_TEST_FAIL = paste(fail, collapse = " "),
      CREWSSH_TEST_PREWARMED = if (prewarmed) "yes" else "",
      ## R CMD check limits mclapply() to 2 cores; the template forks one per node
      `_R_CHECK_LIMIT_CORES_` = "false"
    ),
    error_on_status = FALSE,
    stderr_to_stdout = TRUE,
    timeout = 120
  )
  lines <- strsplit(res$stdout, "\n", fixed = TRUE)[[1]]
  at <- match("===== summary =====", lines)
  if (is.na(at)) {
    stop("the template printed no summary:\n", res$stdout, call. = FALSE)
  }
  summary <- lines[seq(at + 1L, length(lines))]
  summary <- summary[nzchar(summary)]
  list(
    status = res$status,
    steps = readLines(log),
    summary = stats::setNames(trimws(sub("^\\S+", "", summary)), sub("\\s.*$", "", summary))
  )
}

test_that("packages are copied on every node that restored, after all restores", {
  skip_on_os("windows")
  out <- run_template_fake_nodes(c("n1", "n2", "n3"), fail = "n2:copy")
  expect_identical(out$status, 1L)
  restores <- grep("^restore ", out$steps)
  copies <- grep("^copy ", out$steps)
  expect_setequal(out$steps[restores], paste("restore", c("n1", "n2", "n3")))
  expect_setequal(out$steps[copies], paste("copy", c("n1", "n2", "n3")))
  expect_true(max(restores) < min(copies))
  expect_identical(out$summary, c(n1 = "OK", n2 = "FAILED (copy; restore OK)", n3 = "OK"))
})

test_that("a failed copy on the warm node does not stop its group's restores", {
  skip_on_os("windows")
  out <- run_template_fake_nodes(c("n1", "n2", "n3"), fail = "n1:copy")
  expect_setequal(out$steps[grep("^restore ", out$steps)], paste("restore", c("n1", "n2", "n3")))
  expect_identical(out$summary, c(n1 = "FAILED (copy; restore OK)", n2 = "OK", n3 = "OK"))
})

test_that("a node whose restore failed or was skipped is not copied", {
  skip_on_os("windows")
  out <- run_template_fake_nodes(c("n1", "n2"), fail = "n1:restore")
  expect_identical(out$steps, "restore n1")
  expect_identical(out$summary, c(n1 = "FAILED", n2 = "SKIPPED"))
  out <- run_template_fake_nodes(c("n1", "n2"), local_library = FALSE)
  expect_setequal(out$steps, paste("restore", c("n1", "n2")))
  expect_identical(out$status, 0L)
  expect_identical(out$summary, c(n1 = "OK", n2 = "OK"))
})

test_that("pre-warmed nodes, and fan-out under --force, are copied when they restored", {
  skip_on_os("windows")
  out <- run_template_fake_nodes(c("n1", "n2"), fail = "n1:restore", prewarmed = TRUE)
  expect_setequal(out$steps, c("restore n1", "restore n2", "copy n2"))
  expect_identical(out$summary, c(n1 = "FAILED", n2 = "OK"))
  out <- run_template_fake_nodes(c("n1", "n2"), fail = "n1:restore", args = "--force")
  expect_identical(out$steps, c("restore n1", "restore n2", "copy n2"))
  expect_identical(out$summary, c(n1 = "FAILED", n2 = "OK"))
})

test_that("a crew.ssh.local_library that is not TRUE or FALSE stops before any node is contacted", {
  out <- run_template_dry_run(local_library = "yes")
  expect_false(out$status == 0L)
  expect_true(any(grepl("crew.ssh.local_library must be TRUE or FALSE", out$lines, fixed = TRUE)))
})
