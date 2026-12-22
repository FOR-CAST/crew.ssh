# End-to-end test of the real launch path over a loopback SSH hop to localhost:
# launcher builds the command -> ssh starts a remote R -> crew_worker dials back
# -> runs a task -> returns the result. Opt-in (see skip_if_no_local_ssh()).

test_that("a worker runs a task over ssh to localhost", {
  skip_on_cran()
  skip_if_no_local_ssh()

  # The worker's R must find `crew`; point it at a projdir whose .Rprofile
  # restores the current library paths (mirrors how a real project's renv would).
  projdir <- tempfile("crew_ssh_proj_")
  dir.create(projdir)
  on.exit(unlink(projdir, recursive = TRUE), add = TRUE)
  libs <- paste0('c("', paste(.libPaths(), collapse = '", "'), '")')
  writeLines(sprintf(".libPaths(%s)", libs), file.path(projdir, ".Rprofile"))

  # Capture the worker's output, so a worker that dies leaves a record. This is
  # the only end-to-end check that the log path actually reaches processx.
  logdir <- tempfile("crew_ssh_logs_")
  on.exit(unlink(logdir, recursive = TRUE), add = TRUE)

  controller <- crew_controller_ssh(
    nodes = c(localhost = 1L),
    projdir = projdir,
    host = "127.0.0.1",
    seconds_idle = 5,
    log_directory = logdir
  )
  controller$start()
  on.exit(try(controller$terminate(), silent = TRUE), add = TRUE)

  controller$push(command = 1L + 1L, name = "probe")
  controller$wait(seconds_timeout = 90)
  out <- controller$pop()

  expect_false(is.null(out))
  expect_identical(out$result[[1]], 2L)
  expect_true(dir.exists(logdir))
  expect_gte(length(list.files(logdir)), 1L)
})

test_that("a staggered worker whose ssh client is killed while it waits never starts R", {
  skip_on_cran()
  skip_if_no_local_ssh()

  logdir <- tempfile("crew_ssh_logs_")
  on.exit(unlink(logdir, recursive = TRUE), add = TRUE)
  controller <- crew_controller_ssh(
    nodes = c(localhost = 3L),
    projdir = tempdir(),
    host = "127.0.0.1",
    log_directory = logdir,
    seconds_stagger = 6
  )
  on.exit(try(controller$terminate(), silent = TRUE), add = TRUE)
  launcher <- controller$launcher
  ## each worker prints a line once R starts
  call <- 'cat("R started\\n")'
  launcher$launch_worker(call)
  second <- launcher$launch_worker(call)
  launcher$launch_worker(call)
  Sys.sleep(2)
  second$kill()
  deadline <- Sys.time() + 40
  started <- function() {
    sum(grepl("R started", unlist(lapply(list.files(logdir, full.names = TRUE), readLines))))
  }
  while (started() < 2L && Sys.time() < deadline) {
    Sys.sleep(0.5)
  }
  ## the first and third start R (about 12 s apart); the second, killed during its wait, never does
  Sys.sleep(8)
  expect_identical(started(), 2L)
})
