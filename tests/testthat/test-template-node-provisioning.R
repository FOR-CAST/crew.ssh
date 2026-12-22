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

test_that("with crew.ssh.local_library each library is copied after all restores", {
  out <- run_template_dry_run("landr", profile_locks = "landr", local_library = TRUE)
  expect_identical(out$status, 0L)
  at <- function(pattern) grep(pattern, out$lines)[1L]
  landr_restore <- at("^RENV_PROFILE=landr Rscript-9.9.9 -e 'renv::restore")
  default_copy <- at("^lib=\\$\\(Rscript-9.9.9 -e")
  landr_copy <- at("^lib=\\$\\(RENV_PROFILE=landr Rscript-9.9.9 -e")
  done <- at("^echo '\\[done\\]'")
  expect_false(anyNA(c(landr_restore, default_copy, landr_copy, done)))
  expect_true(landr_restore < default_copy && default_copy < landr_copy && landr_copy < done)
  expect_length(grep("cp -RL", out$lines, fixed = TRUE), 2L)
  expect_true(any(grepl("^Local library: packages are copied", out$lines)))
})

test_that("without crew.ssh.local_library nothing is copied", {
  out <- run_template_dry_run()
  expect_identical(out$status, 0L)
  expect_false(any(grepl("cp -RL", out$lines, fixed = TRUE)))
  out <- run_template_dry_run(local_library = FALSE)
  expect_false(any(grepl("cp -RL", out$lines, fixed = TRUE)))
})

## Run the dry run's copy commands for the default library from `root` (the project), with
## a fake Rscript that reports `lib` as the library, as renv::paths$library() would.
run_copy_commands <- function(out, root, lib) {
  first <- grep("^lib=\\$\\(Rscript-9.9.9 -e", out$lines)[1L]
  last <- grep("packages in \\$lib", out$lines)[1L]
  bin <- file.path(root, "bin")
  dir.create(bin, showWarnings = FALSE)
  fake <- file.path(bin, "Rscript-9.9.9")
  writeLines(c("#!/bin/sh", "echo 'renv noise'", "echo \"CREWSSH_LIB=$CREWSSH_TEST_LIB\""), fake)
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
  line <- grep("^lib=\\$\\(Rscript-9.9.9 -e", out$lines, value = TRUE)[1L]
  code <- sub("^.*-e '(.*)' \\|.*$", "\\1", line)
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
  dir.create(file.path(fx$lib, "pkgC.crewssh-copy"))
  res <- run_copy_commands(out, fx$root, fx$lib)
  expect_identical(res$status, 0L)
  for (pkg in c("pkgA", "pkgC")) {
    expect_identical(unname(Sys.readlink(file.path(fx$lib, pkg))), "")
    expect_identical(readLines(file.path(fx$lib, pkg, "DESCRIPTION")), pkg)
    expect_true(dir.exists(file.path(fx$cache, pkg)))
  }
  expect_identical(readLines(file.path(fx$lib, "pkgB", "DESCRIPTION")), "B")
  expect_length(list.files(fx$lib, pattern = "crewssh-copy"), 0L)
  expect_match(res$stdout, "3 packages in ", fixed = TRUE)
})

test_that("a failed copy leaves the package linked and stops the sync", {
  skip_on_os("windows")
  out <- run_template_dry_run(local_library = TRUE)
  fx <- copy_fixture("pkgA")
  on.exit(unlink(fx$root, recursive = TRUE), add = TRUE)
  ## a link whose target is gone cannot be copied
  file.symlink(file.path(fx$cache, "gone"), file.path(fx$lib, "pkgD"))
  res <- run_copy_commands(out, fx$root, fx$lib)
  expect_false(identical(res$status, 0L))
  expect_match(res$stderr, "copying .*pkgD failed")
  expect_identical(unname(Sys.readlink(file.path(fx$lib, "pkgD"))), file.path(fx$cache, "gone"))
  expect_length(list.files(fx$lib, pattern = "crewssh-copy"), 0L)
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

test_that("a crew.ssh.local_library that is not TRUE or FALSE stops before any node is contacted", {
  out <- run_template_dry_run(local_library = "yes")
  expect_false(out$status == 0L)
  expect_true(any(grepl("crew.ssh.local_library must be TRUE or FALSE", out$lines, fixed = TRUE)))
})
