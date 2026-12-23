# crew.ssh (development version)

* No node runs more workers than its cap any more. When `crew` asked for a worker while every node was full, the launcher waited up to 60 seconds for a slot and then started the worker anyway, on a node at its cap. In one run `crew` asked for a worker every minute for 18 minutes while more workers than the caps' total were connected; it ended with 122 workers for 100 slots, the extra ones idle, and the controller stalled for each wait. The launcher now waits up to 10 seconds (in a test with real workers, an exiting worker's slot freed after 0.3 seconds) and starts nothing if no slot frees. `crew` still counts that worker as launching until `seconds_launch` has passed, then as failed, and asks again if it still needs one. A request for several workers shares one wait and stops at the first worker refused.
* Each request from `crew` for workers is reported in a message with `crew`'s counts (connected and cumulative workers, awaiting and executing tasks, launches, failed launches) and how many workers the launcher has been asked for and started since the controller started, and each one made while every node is full with how it ended, to find out why `crew` asks for more workers than the caps allow.
* `crew_controller_ssh(seconds_stagger = )` starts the R processes of workers on the same node about that many seconds apart (a whole number), so many workers starting together load their packages a few at a time, which eases a shared network filesystem. The `ssh` client starts at once and the node waits before starting R, so the controller does not block; the wait ends without starting R if the `ssh` session ends first, and says why on the worker's standard error if it cannot check the session. Workers that wait each make an `ssh` connection of their own (connection sharing off), so where logging in needs connection sharing, keep `seconds_stagger = 0`. The wait counts toward `seconds_launch` and is at most `(cap - 1) * seconds_stagger`, so a replacement for a worker that exits early may start closer to the others; the controller warns when that is half of `seconds_launch` or more. Off (`0`) by default.
* The `sync-nodes.R` template takes `crew.ssh.local_library = TRUE` to copy packages from the renv cache into each node's project library once every node has restored, so workers load them from local disk rather than through symlinks into a cache on a shared network filesystem. As `renv::isolate()` does, but one package at a time, through a staging directory beside the library, so a failed copy leaves the package linked to the cache; a link whose cache entry is gone is left as it is, with a warning. The copy is a phase of its own, after the restores, so a slow or failed copy on a node does not hold up or stop the nodes that restore after it. The library must be inside the project. Off by default.

# crew.ssh 0.0.10

* `crew_controller_ssh()` and `crew_ssh_node()` gain `slice` and `memory_max`, which cap the memory of a node's workers together. With `slice`, each worker starts as `systemd-run --user --scope --slice=<slice> <rscript> ...`, so a node's workers share one cgroup; with `memory_max` (e.g. `"50%"`), each launch first sets `MemoryMax=` and `MemorySwapMax=0` on the slice, and refuses to start the worker where the node's systemd user manager cannot enforce them. The kernel then holds a shared machine to an agreed share of its RAM even when a task needs more memory than estimated. `crew_ssh_check()` takes the same arguments and reports `memory_delegated` and `memory_max_gb`, the limit R sees. Without them, workers launch as before.

# crew.ssh 0.0.9

* A replacement worker no longer lands on a node at its cap while the worker it replaces is still exiting. `crew` asks for the replacement as soon as a worker disconnects, but the old worker's `ssh` client lives on for a few seconds while its R process exits, so every node could still look full; the tie went to the first node in `caps`. When workers finish together, as the first wave of a `tasks_max = 1` pool does, that node went over its cap and stayed there. A launch onto full nodes now waits up to 60 seconds for a slot to free.

# crew.ssh 0.0.8

* Per-node caps now hold when workers are replaced, as after a crash or with `tasks_max`. Each launch goes to the node with the lowest share of live workers (`live / cap`, counting workers whose `ssh` client is still running) instead of the lowest share of all launches so far. Counting launches let a node exceed its cap: a node whose workers finished sooner kept getting its share of new workers while the other node's were still running.

# crew.ssh 0.0.7

* Workers no longer die mid-task when more workers launch. `crew` (>= 1.3) drops its launch records, and with them the handles `launch_worker()` returns, once later workers connect. A collected handle killed its `ssh` client (it is created with `cleanup = TRUE`), which closed the worker's connection and reverse tunnel, so `mirai`'s `autoexit` ended the worker and `crew` reported its task as crashed. In practice any worker whose task outlasted the next launch was lost, typically within seconds. The launcher now keeps each client's handle until the client exits, and releases them on `terminate()`.

# crew.ssh 0.0.6

* `crew_controller_ssh()` gains `log_directory` and `log_join`, which capture each worker's output to a per-worker log file. The launcher previously probed for `crew`'s inherited log helpers, but those are defined only on `crew`'s *local* launcher (they read its `options_local`) and this class inherits from the base launcher, so the "fall back to discarding output" path was the only one ever taken and worker output was always discarded. Because the local `ssh` client's streams carry both the remote R process's output and `ssh`'s own diagnostics, a worker that dies with its connection now leaves a record instead of vanishing silently.

* The default `ssh_options` now set `ServerAliveCountMax` alongside `ServerAliveInterval`. Only the interval was set before, so OpenSSH's default count of 3 applied and the client abandoned a connection after 90 seconds of silence. A worker that loses its connection is terminated by `mirai`'s `autoexit`, and its task restarts from the beginning, so a brief stall on the control node could destroy every worker on every node at once and discard hours of work per worker. The new default tolerates 10 minutes.

# crew.ssh 0.0.5

* The bundled `sync-nodes.R` template restores the renv profiles listed in the new `crew.ssh.renv_profiles` option on each node, after the default profile (`RENV_PROFILE=<profile> <rscript> -e 'renv::restore(prompt = FALSE)'`, from `renv/profiles/<profile>/renv.lock` in the node's fast-forwarded checkout, so that lockfile must be committed and pushed). Before this, only the default profile was restored, so a profile that workers use (e.g. a separate library for one kind of task) was never updated on the nodes. The script stops before contacting any node if a listed name is not a plain profile name (`default`, `.` and `..` are rejected) or has no `renv/profiles/<profile>/renv.lock` in the project root.

# crew.ssh 0.0.4

* The bundled `sync-nodes.R` template now runs `git submodule sync` before `git submodule update` on each node, so a change to a submodule's URL in `.gitmodules` (e.g. repointing to a fork) is picked up. Without it, `git submodule update` kept using each node's previously-configured remote and failed to fetch the new pinned commit.

# crew.ssh 0.0.3

* The bundled `sync-nodes.R` template now provisions nodes **in parallel** (base `parallel::mclapply`, one fork per node) instead of one at a time. To keep a shared (networked) renv cache from being recompiled by every node at once, it preflights each node's OS codename, groups nodes by codename, restores the first node of each group first to warm the shared cache, then fans the rest of the group out in parallel to link it. Distinct codename groups warm concurrently. The control node is preflighted too: a group whose codename matches the control node skips the warm step (its cache is assumed already populated by the control node's own library) and fans out immediately. New `--force` flag fans a group out even if its warm node failed.

# crew.ssh 0.0.2

* `crew_ssh_monitor()` no longer crashes during long sessions: it polls nodes with concurrent `processx` child processes instead of forking the R session with `parallel::mclapply()` (forking from inside the running Shiny gadget is unsafe and intermittently errored on every node), and the renderer now degrades a failed poll to "unreachable" rather than erroring.

# crew.ssh 0.0.1

* `crew_ssh_monitor()` opens a live CPU and memory dashboard (a `miniUI` gadget, rendered in the Viewer pane) that polls each Linux node over SSH on a timer, so a running cluster can be watched in one window instead of an `htop` per machine; a no-dependency Bash equivalent is bundled at `system.file("templates/cluster-monitor.sh", package = "crew.ssh")`.

# crew.ssh 0.0.0.9000

* Initial experimental release.
* New `project-setup` vignette (integrating crew.ssh into a `targets`/`renv` project) plus a bundled, project-agnostic node-provisioning template at `system.file("templates/sync-nodes.R", package = "crew.ssh")`.
* `crew_class_launcher_ssh` is the underlying launcher; it places workers across nodes in proportion to their per-node capacities.
* `crew_controller_ssh()` creates a `crew` controller whose workers run on remote machines over SSH, for distributing `targets` pipelines across computers on a local network; `request_tty = TRUE` forces `ssh -tt` so the remote R exits when the local ssh client is killed; `tunnel = TRUE` dials the dispatcher back through an SSH reverse tunnel (`ssh -R`) so no inbound port needs to be open on the control node (suits firewalled networks).
* `crew_ssh_check()` preflight-checks each node over SSH (connectivity, project directory, resolved `Rscript` and R version, and package availability).
* `crew_ssh_node()` describes one remote machine (host, per-node worker capacity, and optional `rscript` / `projdir` / `ssh_options` overrides) for heterogeneous clusters.
