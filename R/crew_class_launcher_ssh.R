## SSH launcher plugin for crew.
##
## Subclass of crew::crew_class_launcher whose workers are remote R processes
## started over SSH. Each launch is placed on the node whose share of live
## workers (live / cap) is currently lowest, so that no node runs more than its
## capacity while another has room, and heterogeneous nodes share one controller
## in proportion to their `caps`. Build controllers with crew_controller_ssh();
## this class is exported only for advanced use.

## Pick the node index whose share of live workers (live / cap) is lowest; ties
## go to the first (lowest-index) node. Internal.
weighted_pick <- function(live, caps) {
  which.min(live / caps)
}

## Extract the dispatcher TCP port from a crew_worker() call's url
## (tcp://127.0.0.1:PORT or tcp://localhost:PORT); NA_integer_ if not found.
## Used only in reverse-tunnel mode. Internal.
dispatcher_port <- function(call) {
  m <- regmatches(call, regexpr("tcp://(?:127\\.0\\.0\\.1|localhost):[0-9]+", call, perl = TRUE))
  if (!length(m)) {
    return(NA_integer_)
  }
  as.integer(sub(".*:", "", m))
}

## Rewrite the url port in a crew_worker() call so the worker dials its node-local
## reverse-tunnel port instead of the dispatcher port directly. Internal.
rewrite_url_port <- function(call, from_port, to_port) {
  sub(
    sprintf("(tcp://(?:127\\.0\\.0\\.1|localhost):)%d\\b", from_port),
    sprintf("\\1%d", to_port),
    call,
    perl = TRUE
  )
}

## Exits non-zero unless the user's systemd manager has the memory controller
## delegated to it. Without it a slice's MemoryMax= is accepted and has no effect.
## Internal.
memory_delegated_command <- paste0(
  "grep -qw memory ",
  "\"/sys/fs/cgroup/user.slice/user-$(id -u).slice/user@$(id -u).service/cgroup.controllers\""
)

## The remote shell command that runs `<rscript> <args>` on a node:
##   "cd <projdir> && <rscript> <args>"
## With a slice, R runs in a systemd scope in that slice, so a node's workers share
## its cgroup:
##   "cd <projdir> && systemd-run --user --scope --quiet --collect --slice=<slice> <rscript> <args>"
## With a memory_max as well, two steps come before R: refuse to start unless the
## memory controller is delegated, then set MemoryMax= and MemorySwapMax=0 on the
## slice. `set-property --runtime` is idempotent, works on a slice that does not
## exist yet, and changes a running slice's limit in place. `args` must already be
## quoted for the remote shell. Internal.
remote_command <- function(spec, args, delay = 0) {
  run <- c(shQuote(spec$rscript), args)
  setup <- NULL
  if (!is.null(spec$slice)) {
    slice <- shQuote(spec$slice)
    run <- c("systemd-run --user --scope --quiet --collect", paste0("--slice=", slice), run)
    if (!is.null(spec$memory_max)) {
      setup <- c(
        sprintf(
          "{ %s || { echo %s >&2; exit 1; }; }",
          memory_delegated_command,
          shQuote(paste(
            "crew.ssh: the memory controller is not delegated to the systemd user",
            "manager, so MemoryMax= on the slice would have no effect"
          ))
        ),
        sprintf(
          "systemctl --user set-property --runtime %s %s MemorySwapMax=0",
          slice,
          shQuote(paste0("MemoryMax=", spec$memory_max))
        )
      )
    }
  }
  paste(
    c(paste("cd", shQuote(spec$projdir)), setup, stagger_wait(delay), paste(run, collapse = " ")),
    collapse = " && "
  )
}

## The node-side wait before R starts (seconds_stagger), as a shell command, or NULL for no
## wait. It sleeps in 1-second steps while the ssh session that started it ($PPID, the
## remote sshd) is alive, and fails if that session ends first, so R is not started for a
## controller that has gone (without -tt the remote command gets no SIGHUP). `ps -p`, not
## `kill -0`, which also fails when the process belongs to another user. A wait that ends
## early says why on stderr (the worker log), as when `ps -p` does not work on the node.
## build_ssh_args() turns off ssh connection sharing for these workers: through a shared
## connection, $PPID is the master's sshd, which outlives this worker's client. The
## message reaches a log only while the client runs (log_directory set). POSIX sh.
stagger_wait <- function(delay) {
  if (!(delay > 0)) {
    return(NULL)
  }
  sprintf(
    paste(
      "{ n=%s && while [ \"$n\" -gt 0 ] && ps -p \"$PPID\" >/dev/null 2>&1;",
      "do sleep 1; n=$((n - 1)); done && [ \"$n\" -eq 0 ] || { echo %s >&2; exit 1; }; }"
    ),
    format(delay, scientific = FALSE),
    shQuote(paste(
      "crew.ssh: the wait before R starts ended early (the ssh session closed, or",
      "\"ps -p\" does not work on this node); not starting R"
    ))
  )
}

## Build the argument vector for the `ssh` client that launches one worker:
##   c([-tt], [-R <fwd> -o ExitOnForwardFailure=yes], <ssh options>, <host>,
##     "cd <projdir> && <rscript> [r_arguments] -e '<call>'")
## `spec` is a normalized crew_ssh_node (host/rscript/projdir/ssh_options/slice
## resolved; see remote_command() for the slice form); `call` is crew's
## crew_worker() call string. Paths and the call are shQuote()d for the remote
## shell. `request_tty` prepends `-tt` (force a remote pseudo-tty) so the remote R
## receives SIGHUP and dies when the local ssh client is killed. `tunnel` (e.g.
## "49152:127.0.0.1:55000") adds a reverse port-forward so the worker dials the
## dispatcher back over the ssh connection (no inbound port needed). `delay`
## (whole seconds) makes the node wait before R starts, over a connection of its own:
## `-S none`, after `ssh_options` and so after any -S, -M or ControlPath there (a later
## -S replaces an earlier one, and it overrides ControlPath), turns connection sharing
## off; see stagger_wait(). Pure + side-effect-free so it is unit-testable. Internal.
build_ssh_args <- function(
  spec,
  call,
  r_arguments = NULL,
  request_tty = FALSE,
  tunnel = NULL,
  delay = 0
) {
  remote <- remote_command(spec, c(r_arguments, "-e", shQuote(call)), delay = delay)
  tty <- if (isTRUE(request_tty)) "-tt"
  forward <- if (!is.null(tunnel)) c("-R", tunnel, "-o", "ExitOnForwardFailure=yes")
  own <- if (delay > 0) c("-S", "none")
  c(tty, forward, spec$ssh_options, own, spec$host, remote)
}

#' SSH launcher class
#'
#' \strong{Experimental.} An [R6][R6::R6Class] subclass of
#' [crew::crew_class_launcher] whose workers are remote R processes started over
#' SSH. Construct controllers with [crew_controller_ssh()] rather than using this
#' class directly.
#'
#' @section Placement:
#' Each call to `launch_worker()` selects the node whose share of live workers
#' (`live / cap`, counting the workers whose `ssh` client is still running) is
#' currently lowest, so workers are distributed across nodes in proportion to
#' their per-node `caps`. With `workers = sum(caps)` no node runs more than its
#' capacity, whether the pool is persistent (`seconds_idle = Inf`, the
#' [crew_controller_ssh()] default) or its workers are replaced, as after a crash
#' or with `tasks_max`: a node whose workers finish sooner gets the next launches.
#' A replacement requested while every node is still full (its predecessor's
#' `ssh` client has not yet exited) waits up to 10 seconds for a slot to free.
#' If none frees, no worker is started. `crew` still counts that worker as
#' launching until `seconds_launch` has passed (so a slot that frees meanwhile can
#' stay empty until then), then as failed, and asks again if it still needs one.
#' So no node runs more workers than its cap, even when `crew` asks for more
#' workers than the caps allow. A request for several workers shares one wait and
#' stops at the first worker refused. Each request from `crew` is reported in a
#' message with `crew`'s counts (connected and cumulative workers, awaiting and
#' executing tasks, launches, failed launches) and how many workers the launcher
#' has been asked for and started since the controller started, and each one
#' made while every node is full with how it ended. A worker whose `ssh` client does not exit
#' keeps its slot, because its process is still on the node: a client whose
#' connection dropped exits once the keepalive gives up, but a remote R process
#' that never exits holds the slot until it is stopped.
#'
#' With `seconds_stagger` above 0 (in [crew_controller_ssh()]), the R processes
#' of workers started on the same node start about that many seconds apart: the
#' `ssh` client starts at once, and the node waits before starting R. This
#' spreads out the package loading of many workers that start together, for
#' example from a shared network filesystem. The wait counts toward
#' `seconds_launch` and is at most `(cap - 1) * seconds_stagger`, so a
#' replacement for a worker that exits early may start closer to the others.
#' It ends without starting R if the `ssh` session ends first (for example when
#' the controller stops); a wait that cannot check its session (`ps -p` fails
#' on the node) says so on the worker's standard error. Workers that wait make
#' an `ssh` connection of their own (connection sharing off), so that the
#' session they check is theirs; where logging in needs connection sharing,
#' keep `seconds_stagger = 0`.
#'
#' @section Worker teardown:
#' On normal shutdown the worker exits gracefully (the dispatcher closes the
#' connection, or `seconds_idle` / `seconds_wall` elapse), which also bounds how
#' long any stranded worker can survive. A *hard* kill of the local `ssh` client
#' does not by itself guarantee the remote R exits; set `request_tty = TRUE` in
#' [crew_controller_ssh()] to launch with `ssh -tt` so the remote receives
#' `SIGHUP` and dies with the client (at the cost of merged/altered stdout-stderr
#' capture). Note that any *child processes the worker spawns* (for example a
#' `docker run` container) are owned by their own service and are not reaped by
#' SSH or `crew`; the worker code is responsible for tearing those down.
#'
#' The launcher holds each worker's `ssh` client until the client exits: `crew`
#' releases its own handle to a client once later workers connect, and a
#' collected handle would kill the client, and the worker's connection with it.
#'
#' @section Reverse-tunnel dial-back:
#' With `tunnel = TRUE` (in [crew_controller_ssh()]) the dispatcher binds
#' `127.0.0.1` and each worker is launched with `ssh -R <node-port>:127.0.0.1:<dispatcher-port>`,
#' so the worker dials a node-local port that is forwarded back to the dispatcher
#' over the existing SSH connection. No inbound firewall port is opened on the
#' control node, which suits locked-down networks. Each worker gets a distinct
#' node-local port (so co-located workers do not collide) and the tunnel lives
#' and dies with that worker's `ssh` process.
#'
#' @family ssh
#' @export
crew_class_launcher_ssh <- R6Class(
  classname = "crew_class_launcher_ssh",
  inherit = crew::crew_class_launcher,
  public = list(
    #' @field nodes Named list of resolved [crew_ssh_node()] specifications,
    #'   keyed by host. Set by [crew_controller_ssh()].
    nodes = NULL,
    #' @field caps Named integer vector of per-node worker capacities. Set by
    #'   [crew_controller_ssh()].
    caps = NULL,
    #' @field request_tty Logical; if `TRUE`, launch with `ssh -tt` so the remote
    #'   R is killed when the local ssh client is. Set by [crew_controller_ssh()].
    request_tty = FALSE,
    #' @field tunnel Logical; if `TRUE`, the worker dials the dispatcher back
    #'   through an SSH reverse tunnel (no inbound port needed). Requires the
    #'   dispatcher on `127.0.0.1`. Set by [crew_controller_ssh()].
    tunnel = FALSE,
    #' @field log_directory Directory for per-worker log files, or `NULL` to
    #'   discard worker output. Set by [crew_controller_ssh()].
    log_directory = NULL,
    #' @field log_join Logical; if `TRUE`, a worker's standard error is merged
    #'   into its single log file. Set by [crew_controller_ssh()].
    log_join = TRUE,
    #' @field seconds_stagger About how many seconds apart the R processes of
    #'   workers started on the same node start; `0` starts them at once. Set by
    #'   [crew_controller_ssh()].
    seconds_stagger = 0,
    #' @description Launch one worker as a remote R process over SSH.
    #' @param call Character string with the `crew::crew_worker()` call to run on
    #'   the worker (supplied by `crew`).
    #' @return A `processx` handle for the local `ssh` client process, or
    #'   `NULL` if every node is still at its cap after the wait (no worker is
    #'   started).
    launch_worker = function(call) {
      host <- private$.pick_node()
      if (is.null(host)) {
        return(NULL)
      }
      spec <- self$nodes[[host]]
      name <- crew::crew_random_name()
      private$.log_prepare()
      tunnel <- NULL
      if (isTRUE(self$tunnel)) {
        dport <- dispatcher_port(call)
        if (is.na(dport)) {
          stop(
            "crew.ssh: cannot determine the dispatcher port for the reverse ",
            "tunnel; the controller host must be '127.0.0.1' (use ",
            "crew_controller_ssh(tunnel = TRUE)).",
            call. = FALSE
          )
        }
        ## worker dials its node-local port; ssh -R forwards it to the dispatcher.
        rport <- private$.next_tunnel_port()
        call <- rewrite_url_port(call, dport, rport)
        tunnel <- sprintf("%d:127.0.0.1:%d", rport, dport)
      }
      ## build_ssh_args() cd's into projdir first so the remote .Rprofile / renv
      ## activate and relative paths resolve, then runs the crew_worker() call.
      now <- Sys.time()
      delay <- private$.stagger_delay(host, now)
      handle <- processx::process$new(
        command = "ssh",
        args = build_ssh_args(
          spec,
          call,
          private$.r_arguments,
          self$request_tty,
          tunnel,
          delay = delay
        ),
        cleanup = TRUE,
        stdout = private$.log_path("stdout", name),
        stderr = private$.log_path("stderr", name)
      )
      private$.retain(handle, host)
      ## each started worker books its R start; a client that exits frees its booking
      private$.ssh_due[[as.character(handle$get_pid())]] <- now + delay
      handle
    },
    #' @description Launch `n` workers, sharing one wait for a slot, and
    #'   stopping at the first one refused because every node is at its cap.
    #' @param call,n As for [crew::crew_class_launcher]'s `launch_workers()`.
    #' @return A list of `n` handles, `NULL` from the first refused one on.
    launch_workers = function(call, n) {
      message(sprintf(
        "crew.ssh %s: crew asked for %d worker%s; live %s. %s",
        format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        n,
        if (n == 1L) "" else "s",
        paste0(names(self$caps), "=", private$.live(), "/", self$caps, collapse = " "),
        private$.counts()
      ))
      private$.ssh_asked <- private$.ssh_asked + as.integer(n)
      ## NA until the request's first wait sets the shared end (.pick_node())
      private$.ssh_deadline <- NA
      on.exit(private$.ssh_deadline <- NULL, add = TRUE)
      handles <- vector("list", n)
      for (i in seq_len(n)) {
        handle <- self$launch_worker(call)
        if (is.null(handle)) {
          break
        }
        handles[[i]] <- handle
        private$.ssh_started <- private$.ssh_started + 1L
      }
      handles
    },
    #' @description Keep `crew`'s counts for the launch messages, then scale
    #'   as [crew::crew_class_launcher] does.
    #' @param status,throttle As for [crew::crew_class_launcher]'s `scale()`.
    #' @return As for [crew::crew_class_launcher]'s `scale()`.
    scale = function(status, throttle = NULL) {
      private$.ssh_status <- status
      private$.ssh_status_time <- Sys.time()
      super$scale(status = status, throttle = throttle)
    },
    #' @description Release the `ssh` clients of the launched workers, then
    #'   terminate as [crew::crew_class_launcher] does.
    #' @return `NULL` (invisibly).
    terminate = function() {
      private$.handles <- list()
      private$.ssh_status <- NULL
      private$.ssh_status_time <- NULL
      private$.ssh_due <- list()
      private$.ssh_asked <- 0L
      private$.ssh_started <- 0L
      super$terminate()
    }
  ),
  private = list(
    ## The handles of the launched workers' ssh clients, named by node, kept until each client
    ## exits. crew drops its own launch records, and with them the handles launch_worker()
    ## returns, once later workers connect; a collected handle kills its client
    ## (`cleanup = TRUE`), which closes the worker's connection and reverse tunnel mid-task.
    ## The live ones also give each node's worker count for placement.
    .handles = list(),
    .prune = function() {
      alive <- vapply(private$.handles, function(h) h$is_alive(), logical(1L))
      private$.handles <- private$.handles[alive]
      if (length(private$.ssh_due)) {
        pids <- as.character(vapply(private$.handles, function(h) h$get_pid(), integer(1L)))
        private$.ssh_due <- private$.ssh_due[intersect(names(private$.ssh_due), pids)]
      }
      invisible(NULL)
    },
    .retain = function(handle, host) {
      private$.prune()
      new <- list(handle)
      names(new) <- host
      private$.handles <- c(private$.handles, new)
      handle
    },
    ## monotonic counter -> a distinct node-local reverse-tunnel port per launch
    ## (private/dynamic range 49152-59151) so co-located workers never collide.
    .tunnel_counter = 0L,
    .next_tunnel_port = function() {
      private$.tunnel_counter <- private$.tunnel_counter + 1L
      49152L + ((private$.tunnel_counter - 1L) %% 10000L)
    },
    ## crew asks for a replacement as soon as a worker disconnects, while that worker's ssh
    ## client may still be exiting. With every node then counted full, wait (up to this many
    ## seconds) for a slot to free. If none frees, start nothing: crew also asked for workers
    ## while more than the caps' total were connected, one a minute, and starting them anyway
    ## after a 60-second wait put every node over its cap and stalled the controller each time.
    .seconds_full = 10,
    ## the shared end of a launch_workers() request's wait (NA in a request until its first
    ## wait sets it)
    .ssh_deadline = NULL,
    ## crew's status at the last scale(), and when, for the launch messages ("ssh" in the
    ## names so they cannot shadow crew's own private fields, which share this environment)
    .ssh_status = NULL,
    .ssh_status_time = NULL,
    ## workers asked for and started since the controller started (reset by terminate(), as
    ## crew's start() resets its own counts); crew's launch total is pruned and can restart
    .ssh_asked = 0L,
    .ssh_started = 0L,
    ## when each live worker's R process is due to start, by its ssh client's pid
    .ssh_due = list(),
    ## whole seconds a worker on `host` launched at `now` waits before R starts, so that R
    ## starts on a node are about seconds_stagger apart; 0 when staggering is off. Counts
    ## only the bookings of the node's live workers, so clients that exit at once (a node
    ## refusing ssh) do not push its schedule out. launch_worker() books the start once the
    ## ssh client is running. At most (cap - 1) * seconds_stagger, the longest wait of a
    ## node's first round of workers, which crew_controller_ssh() checks against
    ## seconds_launch: a replacement for a worker that exits while later ones still wait
    ## would otherwise wait past it, and each such replacement further.
    .stagger_delay = function(host, now = Sys.time()) {
      stagger <- self$seconds_stagger
      if (is.null(stagger) || !(stagger > 0)) {
        return(0)
      }
      private$.prune()
      live <- private$.handles[names(private$.handles) == host]
      pids <- as.character(vapply(live, function(h) h$get_pid(), integer(1L)))
      due <- private$.ssh_due[intersect(pids, names(private$.ssh_due))]
      if (!length(due)) {
        return(0)
      }
      last <- max(do.call(c, unname(due)))
      delay <- ceiling(as.numeric(difftime(last + stagger, now, units = "secs")))
      max(0, min(delay, max(0L, self$caps[[host]] - 1L) * stagger))
    },
    .counts = function() {
      count <- function(x) {
        if (x %in% names(private$.ssh_status)) private$.ssh_status[[x]] else NA_integer_
      }
      total <- self$launches$total
      sprintf(
        paste0(
          "crew%s: connections %s, cumulative %s, awaiting %s, executing %s; launches %s, ",
          "failed %s; crew.ssh was asked for %d workers and started %d"
        ),
        if (is.null(private$.ssh_status_time)) {
          ""
        } else {
          paste0(" at ", format(private$.ssh_status_time, "%H:%M:%S"))
        },
        count("connections"),
        count("cumulative"),
        count("awaiting"),
        count("executing"),
        if (length(total)) total[length(total)] else 0L,
        if (is.null(self$failed)) NA_integer_ else self$failed,
        private$.ssh_asked,
        private$.ssh_started
      )
    },
    .live = function() {
      private$.prune()
      as.integer(table(factor(names(private$.handles), levels = names(self$caps))))
    },
    .pick_node = function() {
      live <- private$.live()
      if (all(live >= self$caps)) {
        full <- paste(names(self$caps), live, sep = "=", collapse = " ")
        start <- Sys.time()
        deadline <- start + private$.seconds_full
        ## within a launch_workers() request, the first wait sets the end of the request's
        ## wait; cut: a later worker's wait is cut short by it
        shared <- private$.ssh_deadline
        cut <- FALSE
        if (!is.null(shared)) {
          if (is.na(shared)) {
            private$.ssh_deadline <- deadline
          } else if (shared < deadline) {
            deadline <- shared
            cut <- TRUE
          }
        }
        while (all(live >= self$caps) && Sys.time() < deadline) {
          Sys.sleep(0.1)
          live <- private$.live()
        }
        waited <- as.numeric(difftime(Sys.time(), start, units = "secs"))
        freed <- !all(live >= self$caps)
        message(sprintf(
          "crew.ssh %s: every node at its cap (%s); %s",
          format(start, "%Y-%m-%d %H:%M:%S"),
          full,
          if (freed) {
            sprintf("a slot freed after %.1f s", waited)
          } else {
            paste0(
              sprintf("none freed in %.1f s, so no worker was started", waited),
              if (cut) " (this request's wait was used up)"
            )
          }
        ))
        if (!freed) {
          return(NULL)
        }
      }
      names(self$caps)[weighted_pick(live, self$caps)]
    },
    ## Per-worker log capture. crew defines these helpers only on its LOCAL
    ## launcher (they read its `options_local`), and this class inherits from the
    ## base `crew_class_launcher`, so there is nothing to inherit and they are
    ## implemented here. Capturing the local ssh client's streams is what records
    ## the remote worker's output AND ssh's own diagnostics -- notably
    ## "Timeout, server ... not responding", the one trace a worker killed by a
    ## dropped connection leaves behind.
    .log_prepare = function() {
      if (!is.null(self$log_directory)) {
        dir.create(self$log_directory, recursive = TRUE, showWarnings = FALSE)
      }
      invisible(NULL)
    },
    .log_path = function(which, name) {
      if (is.null(self$log_directory)) {
        return(NULL)
      }
      if (identical(which, "stderr")) {
        ## processx merges stderr into stdout when told "2>&1"
        if (isTRUE(self$log_join)) {
          return("2>&1")
        }
        return(path.expand(file.path(self$log_directory, paste0(name, "-stderr.log"))))
      }
      suffix <- if (isTRUE(self$log_join)) "" else "-stdout"
      path.expand(file.path(self$log_directory, paste0(name, suffix, ".log")))
    }
  )
)
