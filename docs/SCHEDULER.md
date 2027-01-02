# Chain Scheduler

Design reference for `app/src/tasks/scheduler.jl` (pools, task records, `run_task`),
`app/src/tasks/chain.jl` (the chain executor) and `app/src/events.jl` (the event bus).

The scheduler exists to solve two problems the old R version had: (1) images were processed in
lockstep batches — image 1 sat idle after finishing import instead of starting denoise immediately,
and (2) there was no per-stage concurrency awareness — GPU-bound denoising and CPU-parallel
segmentation were treated identically. This file documents every non-obvious decision made to
fix those problems.

> **Where this runs.** Everything below describes the scheduler wherever it lives — and in **dev** it can
> live in a second process. With the runner enabled (Settings → System, dev only) the API server hands
> tasks *and chains* to the detached **task runner** (`app/src/runner/`, port 7657), which owns the pools
> and the task registry there instead, so restarting the backend no longer kills work in flight. Same
> `run_task`/`run_chain`, same pools, same frames; the API server relays them. Off by default and
> unavailable in a production install, in which case everything here runs in the API server exactly as
> documented. Background jobs and the task preview are never on it.
> How it works and why dev-only: [`docs/RUNNER.md`](RUNNER.md).

> The scheduler is for **image/set-scoped analysis tasks** (`CciaTask`). One-off **project-/bundle-scoped**
> operations with no image target — Settings data patches, Project Manager export/import — are NOT
> scheduler tasks; they're **background jobs** (`app/src/jobs.jl`), which also now owns the process-kill
> primitives (`_kill_tree`/`_kill_proc_tree`/`_kill_listeners_on_port`) this doc's `cancel_task!` uses.
> When to use which, and how project-wide ops run end-to-end: [`docs/JOBS.md`](JOBS.md).

---

## Core rule

> Each image progresses through the chain independently. A stage's concurrency limit is a
> property of the stage (resource pool), not a property of the batch.

Image A starting segmentation has nothing to do with whether image B has finished denoising yet.
The only gates are: (a) did this image's previous node finish, and (b) is there a free slot in
this node's resource pool.

---

## Execution model

```
run_chain(proj, image_uids; chain="my-chain")
```

Concurrency is **not** a `run_chain` argument — it is a property of the named resource pools
defined globally in `config.toml` `[pools]` (see Resource pools below).

Internally spawns three kinds of concurrent tasks (`Threads.@spawn`):

```
image_tasks  — one task per image, walks all "image"-scope nodes in topo order
set_tasks    — one task per "set"-scope node, waits for all images then runs once
incr_tasks   — one task per "incremental"-scope node, event-driven debounced watcher
```

All three kinds run concurrently. `run_chain` `fetch`es all of them before returning —
it blocks the caller until the entire chain finishes.

### Why `Threads.@spawn` (not `@async`)?

A **Task** is a coroutine the Julia runtime schedules; a **thread** is an OS thread it runs *on*. Both
macros create Tasks — the difference is placement. `@async` pins its Task to the *current* thread
(concurrency, never parallelism); `Threads.@spawn` lets the scheduler place it on any thread in the
pool. Tasks are multiplexed onto the `-t` count (`prod` and the backend `dev.jl` spawns both pass
`-t auto`), so 50 images means 50 Tasks over ~N threads — **not** 50 threads.

A Task only occupies a thread while it is *running*; every yield point hands the thread back. Waiting
on a subprocess is a yield point — `run_py` reads `eachline(out_pipe)` then `wait(proc)`, both
libuv-backed — so a node blocked on cellpose costs no thread at all, and its parallelism lives in the
OS processes rather than in Julia. What *does* hold a thread hostage is work that never yields:
pure-Julia compute loops and `ccall`s into C (notably HDF5, hence the `_with_h5` serialisation). Under
`@async` those run on the one shared thread and stall every other image *and* the WS accept loop —
that, not subprocess waiting, is the reason for `Threads.@spawn`.

Hence two independent ceilings: a pool's slot `limit` (the one you tune) and the thread count, which
only bites for Julia-side non-yielding work.

---

## Resource pools

There is **one** concurrency mechanism: the global pools in `scheduler.jl`. (An earlier design added a
second, per-run `Base.Semaphore` layer on `ChainRun`; it was removed — it double-gated, and was never
wired from the API, which silently disabled it. Pools are config-only.)

Pools are **global and persistent**, shared across every chain run and every module-page task —
all execution goes through `run_task` → `_pool(name)` → the pool's queue. Defined in `config.toml`:

```toml
[pools]
cpu     = 20   # general CPU compute — most tasks
gpu     = 1    # the GPU — cellpose family; raise for batch segmentation
io      = 8    # local disk IO — bioformats2raw import/convert, crop
hpc     = 1    # jobs dispatched to the HPC cluster at once (was "network")
```

One pool per real bottleneck resource; the name says *what* it rations, not *how much*. Every limit is
only a starting default — each is a live throttle (below), so you can drop `io` to 1 while importing
over a slow SMB share without editing config or restarting. `hpc` is the lane for tasks dispatched
to a cluster (`run_task(...; target = TARGET_HPC)`, whatever the spec's own pool): its limit is the
number of jobs in flight there, and a dispatched task holds no local `cpu`/`gpu` slot
(`docs/todo/HPC_PLAN.md` → Decision 6; dispatch in `app/src/hpc/dispatch.jl`). It was called `network` until then;
`init_cecelia!` renames a stored `[pools] network` in `custom.toml` (`migrate_custom_conf!`).

`_pools_init!` reads `[pools]` at first use; `cpu` always exists (falls back to
`tasks_concurrent_limit()`). A task names its pool in the `resource_pool` field of its JSON spec, a
chain node in `ChainNode.resource_pool`. **A missing pool warns once** and falls back to `cpu` — a GPU
task silently landing in the wide cpu pool was the original "all GPU tasks run at once" bug.

**What a task reports as its pool is the one it RUNS in**: `effective_pool_name(task, requested)`, i.e.
the request, else the spec, then through that fallback. The `TaskRecord`, the run-log entry (`pool`),
every `task:status` frame (`execute_task` passes it as `on_status`'s 4th argument) and the
`chain:node:*` frames (`_node_pool_name`) all carry it. That is what the Task Manager's Pool column and
the task list's pool tag show. Reporting the *requested* name would label work "gpu" while it ran in cpu.

### Slot-acquire model — a resizable slot budget, not a worker count

Each pool (`ResourcePool` in `_POOLS`) owns **one** persistent `Channel` of `TaskJob`s, **one**
dispatcher task draining it, a mutable `limit` (= max concurrent jobs), a live `in_flight` count, and a
`Threads.Condition` guarding both counters. The dispatcher pulls a job, calls `_acquire_slot!` (blocks
while `in_flight >= limit`), then runs it on its own spawned task, which releases the slot in a
`finally`. A pool with `limit = 1` runs its jobs strictly one at a time — that is how `gpu` work is
serialised.

Because a slot is claimed **at execution time** and checked against the *current* `limit`, a pool never
runs more than `limit` jobs at once — including the instant after a throttle-down. So `resize_pool!`
only sets `limit` and `notify`s, keeping the same queue and dispatcher (no queued job is ever orphaned):

- **grow** → the `notify` wakes a dispatcher waiting for a slot; the backlog fans out immediately.
- **shrink** → running jobs are never interrupted; the dispatcher stays blocked in `_acquire_slot!`
  until enough drain, so occupancy settles down to the new limit without ever oversubscribing.

This replaced a design that swapped the queue on resize, which orphaned already-queued jobs onto the
old workers at the old concurrency. `resize_pool!` also *creates* a pool if absent — the REPL/test path
(tests register `slow_pool`/`par_pool` this way).

### Live pool limits (Task Manager throttle)

Each pool's limit is a live throttle, not a fixed config value — the day-to-day control (the old R
"concurrent tasks" slider, but one per resource). `set_pool_limit!(name, limit)` = `resize_pool!` to
apply immediately **plus** a merged write to the user's `custom.toml` `[pools]` (like
`set_projects_dir!`) so it survives a restart. Clamped to `[1, POOL_LIMIT_MAX]`. Exposed as
`POST /api/pools/set` `{name, limit}`, which rejects unknown pool names so typo pools can't accumulate
in `custom.toml`. The UI is `PoolThrottle.vue` — a compact 2×2 slider grid (`cpu`/`gpu`, then
`io`/`hpc`) in a `TeleportPopover` off the Task Manager toolbar (the sliders icon), not Settings.

### Reporting occupancy

`list_pools()` → `[(; name, limit)]` for every initialised pool (this feeds the pool dropdowns).
`pool_status()` → the same plus **live occupancy**: `running` = `in_flight` (slots executing now),
`queued` = tasks in `_TASKS` at `:queued` for that pool. The two snapshots are taken under their **own**
locks (`_POOLS_LOCK`, `_TASKS_LOCK`) and merged outside both — never nest them. `GET /api/pools` serves
`pool_status()`; the `PoolThrottle` popover polls it (~1.5 s) for the "running / limit" readout + bar
under each slider. There is no `pool:*` WS event — occupancy is poll-only.

### Thread budgets — a pool slot is not a core budget

A pool limit caps how many tasks run at once. It says nothing about how many **threads** each one
takes, and the default answer is "all of them": any numpy/scipy call reaching BLAS grabs every core,
so `cpu` at its default limit of 20 means twenty tasks each asking for 32 threads on a 32-core box.

`run_py` therefore sets **`OPENBLAS_NUM_THREADS`** (`BLAS_THREADS_PER_TASK`, currently 4) on every
Python task it launches. That is the only layer that can: the variable is read when the child imports
numpy, so nothing inside Python can change it afterwards — and a `threadpoolctl` context manager only
bounds the pools already *loaded* when it is entered, which is a genuine hole (clustering loads a
second BLAS after the first is capped).

**Bounded is the default because unbounded is not neutral.** Measured on a 32-core box, nothing gets
faster with all cores and one thing gets much slower:

| workload | 32 threads | 4 threads |
|---|---|---|
| drift estimation (`kSUFux/mkh3Tu`) | 56.3 s (309.7 s ×4 concurrent) | **31.8 s (70.7 s ×4)** |
| scanpy neighbors + leiden + umap | 44.6 s | 44.0 s — flat, not BLAS-bound |
| spatial KDTree neighbour graph | 0.14 s | 0.14 s — not BLAS at all |
| dense SVD 20000×400 | 2.30 s | **1.28 s** |
| dense GEMM 4000² | 1.04 s | 0.91 s — memory-bound at this size |

Four concurrent drift tasks *uncapped* (309.7 s) are slower than running them one after another
(4 × 56.3 = 225 s) — past a point the threads fight for cache rather than work.

**A task's own thread pools are a second budget.** The table above is about the pools numpy and
scipy open *underneath* a task. A task that parallelises its own work — coastal maps its z-planes
over a `ThreadPoolExecutor` — opens pools the BLAS variable never sees, so `run_py` also sets
**`CECELIA_TASK_WORKERS`** (`task_worker_threads()`, `[tasks].workerThreads`).

Its default is **derived from the machine**, not a constant: `cores ÷ 4`, capped at 16. The divisor
is how many tasks are expected to be *computing* at once, which is deliberately not the `cpu` pool
limit of 20 — a limit is not an expectation, and sizing for the worst case would leave a lone task
running on one core of thirty-two. It is the same assumption `BLAS_THREADS_PER_TASK` was chosen
under.

Read it through `cpu_utils.task_workers(cap=…)`. The `cap` is for a stage **measured** to stop
scaling. An algorithmic ceiling like that belongs next to its measurement, not in a config file — no
machine makes 8 the right number for a stage that degrades past 4.

#### Three stages, three curves, and one number governing all of them

"Coastal's flow metrics" names two different mechanisms, and an earlier version of this section
conflated them. Measured on a 32-core box (synthetic arrays at production geometry; a second session
measured the same shapes independently with a different harness and agreed on every direction):

| stage | mechanism | 1 | 4 | 8 | 16 | 32 |
|---|---|---|---|---|---|---|
| **segmentation** flow metrics | threads over Z | 8.37 s | 2.13 | 1.23 | 0.84 | **0.60** |
| **segmentation** region growing | threads over Z | — | **peak** | 1.5× worse | 2× worse | — |
| **training** flow metrics | joblib PROCESSES over frames | 2.80 s/seq | 1.33 | 1.01 | 0.84 | **0.78** |

Two things follow, and neither was written down before:

**Segmentation's flow stage scales to the box** — 14× at 32 threads against 6.8× at 8. `FLOW_WORKERS`
was `task_workers()`, so on a 32-core machine it ran at 8 and left ~2× unclaimed; it now passes
`scales_linearly=True` (below), which is opt-in. Raising the throttle is worth ~2× on a lone
segmentation. `PREDICT_WORKER_CAP = 4` is exactly right and should not
be touched: it is the one stage measured to degrade.

**Training's flow stage is not the same curve, because it is not the same mechanism.** joblib forks a
worker process per job and pickles the frame stack to each, so its steady state improves with width
but its POOL SPAWN grows with it: 2.99 s for the first sequence at 8 workers, 4.79 s at 32. Over six
sequences 8 wins on total; over sixty, steady state dominates and 32 does. So "raise the slider when
the machine is yours" is right for segmentation, and for training only if the run is long.

Beware measuring this by sweeping `n_jobs` inside one process: changing it **respawns** loky's pool, so
the spawn cost lands on whichever width was measured first. That artefact is what makes the joblib
stage look like it degrades past 4 workers. One width per process is the only honest harness.

**So each stage now states its own shape, and `task_workers()` answers accordingly.** It was one
number for stages with opposite curves; `cap=` could only ever say *less than* the budget.

| the stage's claim | how it says so | what it gets |
|---|---|---|
| degrades past N | `task_workers(cap=N)` | `min(budget, N)` — an algorithmic ceiling, next to its measurement |
| keeps scaling | `task_workers(scales_linearly=True)` | `max(budget, usable CPUs)`, but only if allowed |
| neither | `task_workers()` | the budget |

Widening needs **both** conditions, because either alone is wrong:

1. **The budget must be DERIVED.** An explicit `[tasks].workerThreads` is the user saying how wide a
   task may go, and a stage exceeding it would make the slider a suggestion. Julia computes the AND
   (`task_workers_widen() && task_workers_derived()`) and ships the result as
   `CECELIA_TASK_WORKERS_WIDEN`, so the decision has one home — a Python-side `or` could widen past a
   number somebody typed.
2. **`[tasks].widenLinearStages` must be on. Default OFF** — and not because widening is unproven.
   The `cpu` pool admits several tasks at once, so a linear stage inside each of them oversubscribes
   the box. That is a judgement about how a machine is shared, which is the user's, so it is a control
   in the throttle popover (shown only while the budget is derived, since it does nothing otherwise)
   rather than a default anybody inferred.

The widening TARGET is `usable_cpus()`, passed in as `CECELIA_USABLE_CPUS` rather than re-derived from
`os.cpu_count()` — the affinity mask and cgroup quota are exactly what that helper exists to apply, and
a second implementation of it is the drift this codebase keeps one canonical helper to avoid.

`FLOW_WORKERS` is the one call site claiming linear scaling, and `PREDICT_WORKERS` must never claim it
— its curve turns down, which is the opposite claim and already served by `cap=`. Test-enforced.

Training's joblib stage fits neither shape and is deliberately left alone — its optimum moves with the
sequence count, which is a third shape. See `docs/TODO.md`.

**The budget is sized from what this PROCESS may use, not from the machine.** `Sys.CPU_THREADS`
counts the box, which is the wrong number the moment the process is confined — a PBS/Slurm job with
four cores of a 128-core node, a container run with `--cpus`. Since the same number now caps joblib's
worker *processes*, sizing from the box means forking workers for CPUs the process cannot touch.
`usable_cpus()` narrows it by two Linux limits, smallest wins: the affinity mask
(`/proc/self/status: Cpus_allowed_list`) and the cgroup-v2 quota (`/sys/fs/cgroup/cpu.max`). On macOS
and Windows the machine count is the best available. Both numbers are reported by
`GET /api/tasks/threads` (`cores` = usable, `machineCores` = the box) and the throttle names both only
when they differ.

**The throttle's ceiling is `usable_cpus()`, not a round number.** It was a flat 64 on the reasoning
that an I/O-bound task may want more threads than cores — which stopped being true when the number
began capping processes. 64 processes on 32 cores is not a perf choice, it is contention.

**`Threads.nthreads()` is not this.** Settings → Diagnostics reports it as *Server threads* and it is
Julia's own pool, fixed at start by `-t`. It bounds the API's concurrency, not a task's width, and
reading it as a CPU budget is the obvious mistake — so diagnostics reports `cpus` and `cpusMachine`
beside it.

**A third parallelism, and the one that was escaping: joblib.** coastal's optical flow — the heaviest
CPU stage of BOTH training and segmentation — is `Parallel(n_jobs=-1)`, which spawns a worker
**process** per core. None of the variables above touch it: each child inherits its own
`OPENBLAS_NUM_THREADS`, so on a 32-core box one task meant 32 processes × 4 BLAS threads. `n_jobs=-1`
resolves through `joblib.cpu_count()`, which honours **`LOKY_MAX_CPU_COUNT`**, so `run_py` sets that
to the same `task_worker_threads()` — one number for "how wide may one task go", reaching coastal with
no change on the coastal side and no per-task param. The preview worker gets it too: uncapped, a
preview forked a process per core for a viewport-sized region while a real task was running.

(The per-stage numbers, and why "raise the slider" cuts differently for training and segmentation,
are in *Three stages, three curves* above.)

This is why "is training using the budget?" had a surprising answer. `train_run.py` reads
`CECELIA_TASK_WORKERS` nowhere and torch ignores `OPENBLAS_NUM_THREADS`, so the answer looked like
"no" — but its expensive stage is coastal's flow, which was taking the whole box through joblib. The
budget now governs it. **The trade-off is real**: a LONE run goes less wide than it could. That is the
same trade the pool limits and the BLAS budget already make, and it is now visible — raise the slider
when the machine is yours.

**`OPENBLAS_NUM_THREADS` only — deliberately not `OMP_NUM_THREADS`.** That one also throttles torch's
intra-op parallelism, and torch on CPU is the one workload measured that genuinely wants the cores: a
cellpose-shaped conv stack goes 0.19 s → 0.34 s at 4 threads. Capping OpenBLAS alone leaves torch
untouched while drift keeps the full win. An MKL-backed numpy is unaffected by this variable and
simply keeps the old behaviour — no regression, no benefit.

A task that has **measured** a need for more raises it locally with
`cecelia.utils.cpu_utils.limit_blas_threads`. Do not raise it on a hunch; the table above is what
"obviously wants all cores" actually looks like when measured.

**`CECELIA_TASK_WORKERS` is settable live**, in the same popover as the pool sliders (`PoolThrottle`,
Task Manager / module pages / Chain page) via `GET`+`POST /api/tasks/threads[/set]` →
`set_task_worker_threads!`. It belongs there because it answers the same question the pool limits do —
how hard may this machine work — and a number that can only be changed by hand-editing `config.toml`
is a number nobody changes.

Two things differ from a pool slider and both are surfaced in the UI:

- **It applies to the NEXT task started**, not the running one. The value reaches a task as an env var
  `run_py` sets at spawn, and it is read when the child imports numpy — nothing can retrofit it. A
  pool resize, by contrast, takes effect at the next admission.
- **It has an `auto` state.** No `[tasks].workerThreads` key means the machine-derived number, and
  clearing the setting REMOVES the key rather than writing today's derived value — a written 16 stops
  following the box the moment the config moves to another machine. The readout says `auto · 16` for
  the first and `16` for the second, because they are not the same setting.

With the detached runner enabled, the set is **forwarded to the runner** (`/threads/set`) as well as
applied locally: the runner is then the process that spawns Python, so it is the process whose config
decides the budget. Best-effort — a runner that is down does not fail the control, the same rule the
pool limit follows.

`BLAS_THREADS_PER_TASK` stays a constant, deliberately: it is a measured number (the table above),
not a preference, and the workload that wants it changed wants `limit_blas_threads` at the call site
instead.

### Queue visibility — :queued vs :running

A node that is waiting for a pool slot and a node actively executing are **different states**, and
the live view must distinguish them (a saturated GPU pool must not look like a hang).

`_execute_image_chain!` marks the node `:queued` *before* calling `run_task`, then flips it to
`:running` only when the job actually starts — driven by `run_task`'s `on_status_change` callback
(`_execute_job!` calls `_set_status!(rec, :running)` once it holds a slot).
So `startedAt` (and the live elapsed timer) counts from the real slot acquisition, not from when
the image thread reached the node. With `gpu = 1` and three images, the live grid shows one
`:running` and two `:queued`, and each task's elapsed reflects its own ~2 min, not 2/4/6 min.

**A cluster run has a second queue.** Its local `running` means it holds an `hpc` slot. The cluster may
still be holding the job in its own queue, so the run also reports its cluster stage — *uploading* →
*queued* → *running* → *downloading* — as `task:hpc` frames (`on_hpc` through `run_task` /
`execute_task`; `hpc_stage`/`hpc_job` in `list_tasks`). The Task Manager shows the stage next to the
pool tag (`hpc · queued`), with the job id in the tooltip. A long cluster queue must not look like a hang
(`docs/todo/HPC_PLAN.md` → Q4).

> **Pitfall (tests):** `node:running` fires from the job's own task while `node:done`
> fires from the image thread, so a size-1 pool has a benign running/done handoff overlap (both
> contend on `run._lock`). Assert serialisation by **wall-clock** (sum of durations), not by
> counting concurrent `node:running`/`node:done` events. A size-N>1 pool is race-free because all
> N `running` events precede any `done`.

---

## Chain cancel

### Data structures

`_CANCELLED_CHAINS::Set{String}` — set of run IDs that have been cancelled.
`_CANCELLED_CHAINS_LOCK::ReentrantLock` — guards all reads and writes to the set.

Both live in `app/src/tasks/scheduler.jl` — in the **package**, not the API layer, so cancel works
from the REPL and tests with no server running.

### Public API (exported from `Cecelia.jl`)

```julia
cancel_chain_run!(run_id::String)   # flag the run AND kill its running tasks
is_chain_cancelled(run_id::String)  # return true if run_id is in the set
```

Cancel works on **two fronts**, because flag-checking alone leaves an in-flight subprocess running:

1. **Flag** — `cancel_chain_run!` adds `run_id` to `_CANCELLED_CHAINS`. The `_is_cancelled()`
   closure is checked BETWEEN nodes, so not-yet-started nodes are marked `:cancelled` and skipped.
2. **Kill** — `cancel_chain_run!` then looks up every `TaskRecord` whose `chain_run_id == run_id`
   and calls `cancel_task!(tid)` on it, which SIGKILLs the running subprocess (`_kill_tree`).
   The chain threads this id through: `run_task(...; chain_run_id = run.id)` stores it on the
   `TaskRecord` (collect ids under `_TASKS_LOCK`, then cancel outside it — `cancel_task!` re-locks).

When the killed task returns `nothing`, the chain marks the node `:cancelled` (not `:failed`) by
re-checking `_is_cancelled()` after `run_task` returns — so the GUI shows cancelled, not a green
"done" or a red "failed".

### How the check reaches the executor

`run_chain` (in `chain.jl`) receives an `on_cancel_check` kwarg (a `Function`). The WS handler
in `sockets.jl` passes `on_cancel_check = is_chain_cancelled`. Inside `run_chain`, the closure:

```julia
_is_cancelled() = on_cancel_check(run.id)   # run.id — NOT run.run_id (that field doesn't exist)
```

is injected into `_execute_image_chain!`, `_run_set_scope_node!`, and `_run_incremental_node!`.

In `_run_set_scope_node!` the cancel check also runs before the barrier wait; if cancelled, the
set-scope runner marks all pending images as `:cancelled` and signals the done channel to unblock
waiting image threads (avoiding deadlock).

**Race guard (start window):** if cancel arrives after the job sets `:running` but before the
task's `on_process` callback records the subprocess handle, `cancel_task!` would find `rec.proc ==
nothing` and skip the kill. `_execute_job!`'s `on_process` wrapper closes this: right after storing
`rec.proc`, it re-checks its own record (`job.rec.status === TASK_CANCELLED`) and kills immediately if so.

### Chain nodes run through `execute_task`

**`execute_task` (`app/src/tasks/scheduler/execute.jl`) is the canonical single-task pathway**, and a chain node
is a task. It resolves the `fun_name`, dispatches on the task's own `scope` (so a set node lands in
`_execute_set_task` and its members still get one joint fit), wires `on_log`/`on_progress`/`on_status`/
`on_result`, and guarantees a terminal status on every exit path. The API server (`handle_task_run` →
`run_in_process`), the detached runner's task handler, and **both chain node runners** all go through
it, so they cannot disagree.

Everything a node needs beyond a standalone run is a **field on the shared `TaskRequest`** —
`chain_run_id` and `chain_node_id`, which carry into the `TaskRecord` so a client can match the task to
the node it sees in `chain:node:*` (the GUI keys a chain row `runId::nodeId::imageUid`). They ride the
wire format too, so a runner-executed node keeps its node identity. **Grow the request; never fork the
executor.** The `chain nodes run through execute_task` testset fails if either runner calls `run_task`
or `_run_task` directly again, or if those fields leave `TaskRequest`.

#### Why — five bugs came out of the fork

The chain used to re-assemble that wiring by hand. Every one of these was found in production, none
was caught by a type or a test, and all five have the same shape — *"the standalone path wires X, the
chain path forgot X"*:

| bug | cause |
|---|---|
| a set-scope node wrote **no `<img>/logs/<fun_name>.log`** | called the inner `_run_task`, skipping `_wrap_log_with_file` |
| it appeared in **no task list**, and its output fell through to the server's **stdout** | no `_register_task!`, so no `TaskRecord` for the console or task-log view to attach to |
| **no run-log entry** | the pool worker's `open_run_log!` never ran |
| a node declaring `resource_pool: "gpu"` ran **unqueued** | no `put!(pool.queue, job)` |
| **no chain node ever showed progress**, any scope | neither runner passed `on_progress`, so `run_task` took its `(n, t) -> nothing` default |

Two behaviours are deliberately kept by the chain rather than delegated, because they are chain
concerns and `execute_task` cannot know them:

- **The chain's cancel check outranks the task's.** `cancel_chain_run!` sets a chain flag, not a task
  one, so a node killed that way comes back `:failed` from the task's own accounting. Both runners
  apply `is_cancelled() ? :cancelled : …` over the returned status. (The set-scope path previously had
  no cancel branch at all — a cancelled set node was recorded as a failure.)
- **Barriers, axis gating, resume and node state** stay in `chain.jl`. Only *run one task and announce
  it* moved.

`run_chain`'s `on_status_change` kwarg was **removed**: its only job was forwarding per-node
`TaskRecord`s, which is now `execute_task`'s, and nothing had ever passed one. Node status reaches
clients over the chain event bus (`chain:node:*`), which is what every real client reads.

#### The node log prefix is a wire format

A node's log line is prefixed `[imageUid/nodeId]`, and that is **parsed**, not decoration: a
`chain:log` frame carries no taskId, so `frontend/src/stores/ws.ts` reads the prefix off the line and
attributes it to the task row with that `(imageUid, chainNodeId)`. The set-scope path used to emit
`[set/<node>]` — the literal string `set` where a uid belongs — so the lookup matched no task and the
Tasks page read *"no output yet"* while the identical line reached the console and the log file
perfectly well. It only became visible once the node HAD a task row to attribute to.

Set-scope now uses the **representative image's uid** (`first(imgs)`), which is the same image
`run_task` keys its single `TaskRecord` to — one task, one row, one uid. Pinned by the
`a chain node's log prefix is [imageUid/nodeId]` testset, which also transcribes the frontend's regex
so the two cannot drift apart silently.

#### Per-node progress rides the event bus

A node's progress reaches a client as a **`task:progress` frame built by `subscribe_chain_frames!`**,
from a `node:progress` chain event — the same carrier as the four `node:*` transitions, and the same
one builder both processes already subscribe to. Neither `sockets.jl` nor the runner learned anything
new; both emit an identical frame because they share the builder.

It is fired from the node runners rather than wired per call site **because that wiring is what
drifted**. The standalone path passes `on_progress` to `run_task` in two places (`execute_task`, and
the runner's own task handler); the chain does not go through `execute_task` and wired it in neither
of its two node runners, so `run_task` took its `(n, t) -> nothing` default. The Python side has
emitted `[PROGRESS] n/total` all along and `run_py` routes it — only the last hop was missing, so **no
chain node had ever shown progress, of any scope**.

`task:status` deliberately stays off this path: a chain node emits none, or the Task Manager would show
a second row per node (see `subscribe_chain_frames!`). Progress attaches to the row the `/api/tasks`
snapshot already publishes, so it adds telemetry without adding rows. A node with no task id is
dropped rather than emitted with `""`, which would mint or clobber a blank row.

#### Still open — incremental nodes

`_run_incremental_node!` is now the **only** runner that still calls `_run_task` directly
(`on_process = _ -> nothing`, no `_TASKS` entry), so the whole table above still applies to an
incremental node: no log file, no task record, no run-log entry, no pool slot, no progress, and
`cancel_chain_run!` cannot reach a subprocess it spawned.

It was left deliberately rather than swept in with the others. An incremental node **re-invokes as
images arrive**, so "a `TaskRequest` per invocation or per node" is a real lifecycle decision — one
record per invocation floods the task list, one per node lies about which run is in flight — and the
set/image swap was like-for-like precisely because neither has that problem. Decide it, then route it
the same way. See `docs/TODO.md` → *Incremental node subprocesses not killed on chain cancel*.

Its **params** are already prepared like any run's: each invocation passes them through
`resolve_run_params` (spec defaults incl. `formerKeys` renames, group order, axis guards across the
batch) and `validate_params` before `_run_task`, so a saved chain's renamed key reaches the task and
a bad value fails the node instead of running.

A set-scope or incremental task launched from a **module page** is unaffected either way:
`handle_task_run` already goes through `execute_task`.

---

## Task cancel is acknowledged, and duplicate runs are refused

A user report showed three gaps around one Cancel: the row read `cancelled` while a
`measure_labels_run.py` from an earlier run of the same task kept running.

- **`cancel_task!` returns whether it cancelled anything** — `false` for an id this process isn't
  running (unknown, or already done/failed). The `task:cancel` handler (`handle_task_cancel` in
  `api/src/sockets.jl`) asks the scheduler, background jobs and the runner, and answers with
  `task:cancel:ack {found}`; on a miss the asking tab logs "Not running in this backend" on the row. The
  frontend no longer sets `cancelled` itself: it shows "Cancelling…" until the task's own terminal frame
  or a miss-ack arrives.
- **A duplicate in-flight run is refused.** `_register_task!` checks, under `_TASKS_LOCK` and in the same
  step as the insert, for a queued/running record with the same `fun_name`, the same output name
  (`task_params_name`: the output, or for a `writesInto` task like tracking the segmentation it writes
  into, so tracking B and T on one image don't collide; `""` when neither) and any shared image (a set-scope record carries
  every member in `image_uids`). A hit throws `DuplicateRunError` before anything is queued, which
  `execute_task` reports like any pre-job failure: `[ERROR] Already running on this image: …` and a
  terminal `failed`. A cancelled run still winding down no longer counts for that key — but it still
  blocks its own **id**: a run under a reused id (the GUI mints a fresh one per re-run, but a REPL or
  older client may not) is refused until the previous run under the id has deregistered, because its run-log close, outcome and status frames are all keyed by the id and would
  otherwise land on the new run.
- **A record is deregistered by identity, not id** (`_deregister_task!(rec)`), and a job carries its
  own record (`TaskJob.rec`) — defence in depth for the same id reuse: deleting by id let an old run's
  late deregistration remove the new run's record, which could then never be cancelled.

- **A run that is not done removes the new images it made.** Crop, copy, Z/T-project, bin, resample Z,
  register and split into tissues register each output image with `add_image!` before writing its
  pixels, and mark it done after. `_execute_job!` runs `_run_task` inside `tracking_new_images`
  (`model/set.jl`), which records every `(set, uid)` that `add_image!` registers on that Julia task; when
  the run ends cancelled or failed (returned `nothing`, or threw), `discard_new_images!` deletes them with
  `delete_image!` and the task log says how many went. A done run keeps them. Only images registered
  during a scheduled run are tracked — an import's `add_image!` in a route is never undone. A
  `_run_task` that registered images from a task it spawned itself would escape the tracking (none
  does). A backend crash mid-run still leaves them: no Julia code runs to discard them.

What this does **not** cover: a Python child orphaned by a backend *crash*. The installed-app launcher
restarts the backend without killing its children, and nothing records the task's pid, so such a
process is invisible to every cancel. The run-log entry it left is reaped as `interrupted` at the next
project open; the process itself must be killed by hand.

---

## pool_name override in run_task

Both `run_task` overloads take `pool_name::String = ""`; when non-empty it overrides the task spec's
`resource_pool`, directing that one call to a specific pool. Two callers use it:

- **WS handler** — `handle_task_run` (`sockets.jl`) forwards `poolName` from the `task:run` message,
  which the frontend populates from the pool dropdown in `TaskRunner.vue`.
- **Chain nodes** — `_execute_image_chain!` passes `pool_name = node.resource_pool`, so a node routes
  to its configured pool even when the task spec's default differs.

---

## Node scopes

| `scope` | Who runs it | When |
|---------|------------|------|
| `"image"` (default) | Image thread | Once per image, after all predecessor nodes for that image are done |
| `"set"` | Dedicated set-scope thread | Once for the whole set, after ALL images arrive at the barrier |
| `"incremental"` | Dedicated watcher thread | After each upstream node:done event, debounced |

**Scope is inherited from the task spec, not restated per node.** The task JSON's `"scope"` field
is the single source of truth (`task_scope`, `task.jl`). A `ChainNode` / `chain_node` built with no
explicit `scope` resolves it from the spec via `_task_default_scope(fn)` (`chain.jl`) — so
`chain_node("behaviour.hmm")` and dragging HMM/clustering onto the whiteboard both produce a
picnic node without the author naming the scope. An explicit non-empty `scope` still overrides
(force a set task per-image if ever needed); a frozen template's stored scope is honoured verbatim.
The whiteboard drop handler mirrors this — `def.scope ?? 'image'` picks the node's visual type.

### Set-scope (picnic) nodes

A picnic node is a synchronisation point: every image must arrive before anything runs.
The HMM training example: one model trained on all images' tracking output simultaneously.

**Barrier protocol** (two `Channel{Nothing}` per set-scope node):

```
_barriers[node_id]      capacity=N   (arrive channel)
_barriers_done[node_id] capacity=N   (done broadcast channel)
```

Image thread arrival:
1. `_barrier_arrive!(run, node_id)` — `put!(arrive_ch, nothing)`, then blocks on done channel
2. `_barrier_wait_done!(run, node_id)` — `take!(done_ch)`, then continues downstream

Set-scope runner:
1. `_barrier_wait_all!(run, node_id)` — `take!(arrive_ch)` N times (one per image)
2. Runs the task once over the participating image set
3. `_barrier_signal_done!(run, node_id)` — `put!(done_ch, nothing)` N times

**Critical**: the skip check (resume) in `_run_set_scope_node!` is placed AFTER
`_barrier_wait_all!`, not before. If placed before, image threads would block on
`_barrier_arrive!` forever because the set-scope runner already returned.

**Barrier policies** (`ChainNode.barrier_policy`):

| Policy | Behaviour |
|--------|-----------|
| `"all"` (default) | Run with all images regardless of upstream failures |
| `"require_all"` | Abort (all images `:failed`) if any image failed upstream |
| `"successful_only"` | Run with only upstream-successful images; failed ones get `:skipped` |

After a set-scope node, downstream per-image nodes resume the `"image"` scope. The picnic is
a single sync point, not a mode switch for the rest of the chain.

### Incremental nodes

An incremental node subscribes to `"node:done"` events from its upstream node. It does not
block image threads — image threads skip it entirely (continue past it in the node loop).
Instead, a dedicated watcher thread:

1. Pre-populates already-done images (resume scenario)
2. Subscribes to `"node:done"` events
3. Runs a `timedwait` drain loop: collects events, fires the plot task after each debounce window
4. Exits when all images are accounted for

**Debounce**: `timedwait(() -> isready(event_ch), debounce_s; pollint=0.005)` — waits up to
`debounce_s` for the next event. If more images arrive within that window, they're all included
in the next plot batch. Prevents firing once per image when ten images clear a stage simultaneously.

**Fault isolation**: incremental nodes are excluded from the fault-isolation check in the image
thread loop. A failed plot never kills the pipeline. The `incremental_ids` set in
`_execute_image_chain!` is the mechanism.

---

### Pre-flight

`chain_preflight(proj, template, image_uids)` (`app/src/tasks/chain/preflight.jl`, route
`POST /api/chains/preflight`) reads a template against each target image before a run: a
`channelSelection` name the image lacks and a `valueNameSelection` input neither on the image nor made by
an ancestor node are **fail**; a step `task_applies` rejects (it will be `:skipped`) and an output that
already exists are **warn** — a label set always (its writers never version), an image version only with
`keep_previous_version()` off. Advisory — the whiteboard offers
*Run anyway*; fault isolation still keeps a bad image from stopping the rest. It reuses the history
builder's spec reading (`_history_leaves`), so "what does this param read" has one answer.

### Manual steps

A task whose spec carries a `"manual"` block (`{"prompt", "open"}`, read by `task_manual`) is a
**manual step**: its `_run_task` is the *prepare* action, then the node parks at `:waiting` until the
user continues it. Code: `app/src/tasks/chain/manual.jl`. Design and first consumer (gating):
`docs/todo/CHAIN_FROM_HISTORY_PLAN.md` Part A.

- **Scope decides the grain.** Image scope parks each image on its own and continues it on its own;
  downstream nodes of a continued image run while others still wait. Set scope parks once after the
  barrier and continues all members together (a failed check on any member holds them all).
- **The check.** On continue, the parked thread runs `manual_check(task, img, params)` per image —
  `nothing` passes, a string refuses and is returned as the reason; the node stays parked. Default
  method: always passes. A task with a precondition adds a method for its own type.
- **Continue** mirrors cancel: a process-wide registry (`_CHAIN_WAITERS`) keyed by run id, so
  `continue_chain_node!(run_id, node_id; image_uids)` works from the REPL, the WS
  (`chain:continue`) and the runner (`POST /continue-chain`) with no handle on the run.
- **Durable.** `:waiting` is persisted. A process that dies leaves it on disk; resume parks the node
  again **without re-running prepare** (it could redo over the user's work), and
  `_reset_stale_nodes!` keeps a waiting node unless its params changed. A run that is not live is
  continued on disk (`continue_parked_on_disk!`, same check) and then resumed — the WS handler does
  both, so a click means the same thing either way.
- **Cancel** releases a parked step as `:cancelled`; a later resume retries it, prepare included,
  which is why prepare must never destroy user work.
- **First consumer: `gate.manual_gate`** (`app/src/tasks/gate/`). Prepare copies an exemplar's gates
  (`copyFrom`) onto an image that has none (`copy_gating!(…; replace = false)`); the check holds the
  image until every `requiredPops` path exists on its label set; `open: "gate"` puts an **Open** button
  on the waiting node that lands on the Gating page with that image selected. `hidden` in the spec, so
  it is a chain step only — not in the Gating page's function list.
- **Banking.** Prepare's task is banked as done when the node parks; the later `done`/`cancelled`
  frame carries `waited` and is not banked again (`chain_frames.jl`).

## Value-name propagation between linked nodes

A processing task consumes an input image version (a `valueName`) and produces a new one — e.g.
`cleanupImages.smooth` reads `default` and writes `smoothed`. Because the output only
exists on disk **after** the chain runs, a downstream node's `valueNameSelection` widget can't
offer it from the image (the image still only has `default` at authoring time). Two pieces close
this gap so a chain like `import → smooth → driftCorrect` can be wired before any image
is processed:

1. **Declared output (introspectable).** Every producer declares its output value_name in the JSON
   spec — a top-level `"outputValueName"` for a fixed output (`smoothed`, `driftCorrected`,
   `afCorrected`), or an `outputValueName` **param** when the user names it (`segment.cellpose`).
   The task's `_run_task` reads the fixed form via `_spec_output_value_name(task, default)` instead
   of hardcoding the string, so exactly one place states it. `GET /api/tasks/definitions` serves
   the field to the whiteboard.

2. **Edge-driven prefill (whiteboard).** On connecting A→B, `ChainModule.vue` reads A's declared
   output (`nodeOutputValueName`) and prefills every field-compatible `valueNameSelection` param on
   B with it (`propagateValueName`) — matched by field (`filepath` vs `labels`). The value is
   **auto-populated but editable**: it's offered through `paramContext.extraValueNames` (upstream
   outputs merged into the dropdown even though they don't exist on the image yet), and
   `ParamRenderer`'s auto-select watch keeps an already-valid edge value instead of resetting it to
   the image's active version.

The chain executor already threads real outputs at run time — the composite step-wiring
(`params["valueName"] = result["valueName"]`, `task.jl`) and each node re-reading `ccid.json` — so
propagation is an **authoring-time convenience**, not a second execution path.

## Template vs run record

Two distinct artifacts. This matters for reproducibility.

**Template** (`<project>/settings/chains/<name>.json`) — reusable, no images baked in.
Editing a template after a run has started does not retroactively change what that run did.

> **Path must match the API.** Chains live under `settings/chains/`, computed identically by the
> package (`_chains_dir` in `chain.jl`) and the API (`_chains_dir_for_project` in `api/src/routes.jl`).
> The whiteboard **saves** a template through the API, then `run_chain` **loads** it through the
> package — if the two dirs disagree, every chain run fails with "template not found". They once
> diverged (API moved to `settings/chains/`, the package stayed at `<project>/chains/`); both now
> also migrate a legacy `<project>/chains/` on access. A round-trip test asserts the settings/ path.

**Run record** (`<project>/settings/chains/runs/<run_id>/run.json`) — created when a template is
applied to a set of images. It stores a **frozen** `template_hash` (SHA-256 of the content), not the
template inline and not a pointer to the template *file*: the content is cached once under
`settings/chains/.cache/<hash>.json`, and `load_chain_run` resolves the hash back to it. So editing the
template afterwards can't rewrite history, and `run.json` stays compact.

**What a run left out is in the record, not only the log.** Two fields say so, both optional on read
(a `run.json` written before them loads with them empty):

- `image_states[uid][node_id].reason` — written beside `"status": "skipped"`, and only then: the
  task's applicability reason (missing axis / pixel size), `upstream step <id> <status>` for fault
  isolation, or the `successful_only` barrier dropping an upstream failure. A set-scope node fits on
  the remaining subset, so this is how its one result says which images it does not cover. Any other
  transition clears it (`_update_node_state!`, `_reset_stale_nodes!`, `_force_restart_from!`).
- `excluded_images` — `{uid: reason}` for images `handle_chain_run` dropped before the run existed
  (`_drop_excluded`: the image is excluded). They are not in `image_uids`, so without this the run
  could not say its selection was larger. Carried across the runner boundary as
  `ChainRequest.excluded`; a resume keeps the record it was created with.

**What the run was asked to run with is in the record too**, so it can be read — and replayed —
without the current template. Each execution (the fresh run, or the latest resume) writes:

- `overrides` — the caller's per-node overrides, `{node_id: {param: value}}` (`run_chain(...;
  overrides)`; the GUI sends none, so `{}`). **A resume keeps them**, with any it is given merged on top
  per node: it continues the same run, and before they were recorded a GUI Resume (which sends none)
  of a run started with overrides re-ran every `:done` node without them. A run.json from before them
  has none to keep. `continue_parked_on_disk!` hashes with them for the same reason.
- `node_params` — `{node_id: params}`, what each step runs with before the per-image steps
  (`_record_node_params`): stored params clamped to the current spec, the overrides on top, sections
  lifted, group order resolved, spec defaults filled. So a value a default supplied is on record, not
  only the ones somebody set. The per-image step (`_apply_param_requires` dropping an axis-guarded
  param) is in each image's `runlog.json`, which records the fully resolved params of every run.
  A resume keeps the recorded entry of a step it does not re-run (`:done` on every image) — its resume
  hash ignores defaults and clamps, so re-resolving it could record a default changed since its
  outputs were made — and records fresh params for the steps it re-runs. A step re-run on only some
  images records the new params; the kept images' values are in their run logs.

Both are **absent on a run.json written before them, and absent means unknown** (`nothing` in
`ChainRun`), never "no overrides"; a re-save keeps them absent. `GET /api/chains/run` returns them as
`overrides` / `nodeParams`, `null` when unknown. `params_hash` stays the resume key; these are the
readable record beside it.

### Queue after — a run that starts when one already going finishes

The runner's **Queue after** control (shown while a function is queued or running on any selected
image) is ONE button: it names the function when only one is live, and gains a picker of the live
functions when several are — with no default, since the task list's order is not a reliable dispatch
order and waiting for the wrong run starts the follow-up on missing outputs (`queueAfterTarget`,
`utils/queueAfter.ts`). It sends `chain:run` with an inline `template` instead of a `chain` name: a chain built on
the spot and never saved (`run_chain(...; template)`, validated like a saved one; run.json keeps its
frozen copy, so resume and replay work as for any run). It has two nodes:

- `wait` — an **`after_live`** node for the running function (`app/src/tasks/chain/after_live.jl`). It
  starts nothing: per image it waits for every run of that `fn` queued or running in its process
  (`_TASKS`, the records the duplicate-run guard reads) **and** for the task ids the browser saw live there
  (`params.waitFor`, uid → ids) until each has a banked outcome (`banked_task_outcome`). The ids cover a
  run on the other process (task on the runner, chain in the backend) and one that ended before the
  chain looked. It then takes their outcome — any cancelled → `cancelled`, else any failed → `failed`,
  else `done`. An image with nothing to wait for, on it or on the chain's other images, is `done` at
  once. Otherwise, when its own runs are over (or it had none — a sweep's early finisher has no live row
  at the click), it still holds while a run of that `fn` is going on any other image of the chain (local,
  or an id seen there), then looks again for 2 s: a sequential sweep sends its next value only once the
  previous one has ended on every image, so an image done early would otherwise run the follow-up on
  that value's output. "A run of that `fn` going" includes the **other process's** live runs
  (`_peer_live_runs_of`): a sweep's next value gets new task ids that neither `_TASKS` nor the click-time
  `waitFor` holds, so with the sweep on the runner and the chain in the backend (or the other way round)
  the wait used to end after value 1. Each process installs a reader of the other's `/api/tasks`
  (`set_peer_live_tasks!` — the backend's reads the runner, the runner's reads the backend), cached
  0.4 s. A missed read (a busy peer's timeout) keeps its last answer for 30 s; a peer silent longer counts
  as idle (it is gone, and holding on it would stall the chain). A code bug in the reader is rethrown.
  A peer run found on the image itself counts toward its outcome when this process banked one (the
  backend banks every runner outcome it relays). The outcome is still its own runs' only. A set run's ids reach `waitFor` under
  every member: the browser takes them from `imageUids` on a row it dispatched, and from the in-flight
  snapshot's `image_uids` (`list_tasks`) on one it adopted. A chain
  cancel stops the wait, never the run waited for. It fires **no** `chain:node:*` events (`quiet`): the
  run it waits for already has its own rail row, and a node frame under that task id would list and bank
  the same work twice. Cohort QC, the history readers and `nodeParams` skip it — it ran nothing. Image
  scope only (validated).
- `next` — the runner's function with the runner's params and pool. Set scope runs with
  `successful_only`, so an image whose run failed or was cancelled sits out.

**The chain editor refuses an `after_live` node** (`assertNoAfterLive`, at `applyTemplate`): it has no
field for the flag, so a saved wait step would come back as a plain run of the waited-for function.

**Resume never retries an `after_live` node** (`_reset_stale_nodes!`, the executor's skip): what it
waited for is over, so waiting again would find nothing and pass — running the follow-up on an image
whose run failed, was cancelled, or died with the process (crash recovery marks it `failed`).

### Replay — a new run from a past run's settings

`run_chain(proj, image_uids; from_run = "<run id>")` starts a **fresh** run (new id, new run.json)
from the past run's **frozen** template — the cached content its `template_hash` names, already pruned
to its start dot — with the overrides it recorded, plus any `overrides` given now merged on top per node.
Empty `image_uids` = the past run's images. The new run.json says `from_run`. `run_id` and `from_run`
are exclusive (resume continues a run; replay starts another).

- **Same path as any launch.** WS `chain:run` with `fromRun` (`handle_chain_run` reads the source's
  `chain_name` / `image_uids` from its run.json when not sent, then the usual guards —
  `_drop_excluded` included — and `ChainRequest.from_run` across the runner boundary). The Live
  toolbar's ↻ sends it for the selected run. No HTTP launch route, as for every chain run.
- **A replay re-resolves against today's specs.** Spec defaults and range clamps are read now, so a
  default changed in a release since makes a step run with a different value. When the source
  recorded `node_params`, the replay logs one line per value that differs (`_log_replay_drift`:
  `step n1 'x' was 5 there, now 3`); both records are in the two run.json files.
- **A source from before overrides were recorded** replays its frozen template alone and logs that
  any overrides it ran with are unknown.
- Not on the autonomous MCP's `run_chain` yet: its lock check reads the current template's params, so
  a replay needs that check run against the frozen nodes first.
- **The record is enough to reproduce.** `Chain replay reproduces a real step's measures (CONTMESH)`
  (`app/test/suite/chain_replay.jl`) runs a real measure step with overrides the template lacks, moves the
  template on, then replays: the cell table comes back equal, every column (CPU, deterministic, so exact).

A single task run has no run record of its own, so an image it drops is recorded in **that image's**
`runlog.json` instead: a `skipped` entry with a `reason`, under the task id the rest of the selection
ran with (`skip_run_log!`, `app/src/run_log.jl`). A set-scope task that ran but found nothing to work
on in some images (clustering, HMM or motif discovery over images with no tracks / cells in the chosen populations) names them
in its result as `"skipped" => {uid => reason}`; the scheduler closes those images' entries `skipped`
with that reason instead of `done` (`run_skipped`), and the page's result line reads "finished on 17
images · 9 skipped". `skipped` means nothing was written there: an image whose cells lack the measures gets empty
columns from an HMM or motif run, so it closes `done`, and only the run's `partOf` leaves it out.

That freeze is load-bearing beyond reproducibility: it is *why* a template can be edited, renamed or
deleted at all without a snapshot mechanism. Renaming one is a plain file move
(`POST /api/chains/rename`) and past runs keep the name they ran under — a historical fact, not stale
data. The only thing a rename degrades is a run *in flight*, because the Live view fetches the current
template by name for its column layout (it already falls back to a task-derived layout on a miss),
which is why the whiteboard disables the control while the chain has a live run.

### Who may author a template, and who may run one

Templates have three authors: the whiteboard (`POST /api/chains/save` — a verbatim overwrite of the
user's own canvas, including its `positions`), the REPL (`chain_node`/`make_chain`), and Claude over
the MCP (`POST /api/chains/create` — create-only, 409 on an existing name).

Only the whiteboard can *not* produce an invalid template: it offers only real task defs and can't
draw an edge to a node that isn't there. The other two can, and until author-time validation existed a
typo surfaced as a mid-run `_task_from_fun_name` throw or a `KeyError` in `_topo_sort` — after the
user pressed Run. **`validate_chain_template` (`chain.jl`) is the gate**: unknown `fn`, dangling edge
(either endpoint), self-edge, cycle, unknown scope/`barrier_policy`/`resource_pool`, bad
`startTargets`, out-of-spec params. It is what `/api/chains/create` runs before writing. It cannot
check intent or anything per-image (`requires`/axis gating is evaluated against a real image at run
time; selection params name project state) — a valid template is well-formed, not sensible.

**Stored params meet a spec that moved.** A template outlives a spec edit, so a value saved under a
wider range (cellpose `cellDiameter` 1–500 → 2–60) would fail every run. The executor runs each node
with `_node_run_params`: stored int/float values clamped to the CURRENT `[min, max]`
(`_clamp_to_spec`, one log line per moved value), then this run's `overrides` on top, unclamped.
`run_chain` checks those params for every node before starting (`_validate_run_params`, skipping
nodes a resume won't re-run), so a bad override fails at launch rather than mid-run. The whiteboard
clamps the same way when it loads a chain (`clampParamsToSpec`). A direct `run_task` is never clamped.

**Running is a separate right.** There is exactly one launch path, the WS message `chain:run`
(`api/src/sockets.jl` → `handle_chain_run`), with no HTTP equivalent — which is what keeps chain runs
a user action even though Claude can author the chain. `handle_chain_run` also owns the guards
`run_chain` itself does not have (project exists, `_drop_excluded`), so a second launch entry point
would have to share them rather than re-implement them. What `_drop_excluded` drops is passed on as
`ChainRequest.excluded` and lands in run.json `excluded_images` (*Template vs run record*).

### Live QC row

A task whose spec declares `"qcPlot": "<plotDefId>"` (`segment.cellposeMeasure` /
`segment.measureLabels` → `segmentation_qc`) gets an automatic QC thumbnail in a band above the image
grid, aligned to the producing column. QC is **not** a chain node — it's an overlay tied to the
producing node, toggled from the Live toolbar. A segment run can produce several segmentations, so each
column stacks **one thumbnail per `value_name`** (B, T, …), discovered from the canonical population
picker (`/api/plots/populations?popType=labels`). Each `ChainQcNode` shows the aggregate cell count + a
per-image sparkline (`POST /api/plot_data`, `popType=labels` + `chartType=count`; one debounced request
per image, re-run as images clear the stage — incremental fill), and expands on click to the full
`SummaryCanvas module="segment"`. All of it reuses the canonical plot framework — no bespoke QC route or
panel. Distinct from user-dragged plot nodes (a separate, later mechanism).

### Cohort QC at the end of a run

When every image thread, set node and incremental watcher has returned, `run_chain` runs
`chain_cohort_qc!` (`app/src/qc_cohort.jl`) — the **same** `cohort_check!` the module pages' *Check
cohort consistency* button posts to (`POST /api/qc/cohort/check`), not a parallel pipeline. For every
set holding one of the run's images it checks each step that finished (`:done`) on some image and that
the check can answer (`cohort_has_answer`: banked `COHORT_METRICS`, or a composite's steps), judging
the **newest** clustering/HMM run as the button's run selector does — for a composite
(`behaviour.hmm`), each step's own newest run, so an older run's outliers are not re-logged as this
run's; then, where the set has
hand-drawn gates, the gating check (`gating.flow`/`gating.track`, `app/src/qc_gating.jl`) — a run that
re-segments or re-tracks changes what every gate selects. Same artefacts as the button: the set
sidecar, per-image `cohort.{fun}` / `gating.*` findings, and a *Cecelia — Cohort check* lab-log entry
for whatever flagged; one `[INFO]`/`[WARN]` line per check goes to the run's log. Skipped on a
cancelled run, and when no step finished (a resume with nothing left to do). It never throws: a failed
check is logged, and the run's outcome is the steps', as always (QC warns, never blocks).

### Loading past runs into the Live view

The whiteboard Live tab renders runs from **two sources**, normalised to one task-like shape:
1. **Live** — the in-memory task store (WS `chain:node:*` events), for a run happening/just-happened
   this session.
2. **Persisted** — loaded from disk so a past run survives a reload. `GET /api/chains/runs?projectUid`
   lists run records (id, chain, `createdAt`, image count — read straight from each `run.json`
   header, newest first); `GET /api/chains/run?projectUid&runId` returns a run's frozen template
   (nodes/edges for the layered layout) + per-image per-node **status** (`load_chain_run`). The Live
   view synthesises task entries from `image_states` (funName from the frozen template node, label
   from the task def); persisted runs have **status but no timing** (`ImageNodeState` stores no
   started/finished — the elapsed timer is live-only). The run dropdown merges both, tags live runs
   `· live`, and labels each with its timestamp.

---

## Resume and restart semantics

### params_hash

Every `ImageNodeState` stores a `params_hash`: SHA-256 of the canonical (sorted-key) JSON of the
effective params at the time the node ran. "Effective params" = node params merged with any
per-node overrides passed to `run_chain` (on a resume, the run's recorded `overrides` with the new
ones on top).

On resume, `_execute_image_chain!` skips a node if:
```julia
st.status == :done && st.params_hash == _params_hash(effective_params)
```

Both conditions must hold. A node that completed but whose params have since changed will be reset
to `:pending` by `_reset_stale_nodes!` and re-run.

### _reset_stale_nodes!

Pre-pass before resuming — called once on the loaded run, before spawning threads.

Iterates nodes in topological order. For each node and each image:

| Condition | Action |
|-----------|--------|
| `status == :running` | → `:failed` (crash recovery — a crash left it mid-flight) |
| `status ∈ (:failed, :skipped, :cancelled)` | → `:pending` (retry) |
| `status == :done` and `params_hash` changed | → `:pending` (params stale) |
| Any predecessor of this node was reset to `:pending` in this pass | → `:pending` (downstream dirty) |

Staleness propagates downstream via a topo-ordered predecessor map — if n3 re-runs because its
params changed, n4 and n5 are also reset even if their own params are unchanged.

### Explicit start node (`start_node` — "resume from here")

`_reset_stale_nodes!` only re-runs nodes that are *stale* (failed / crashed / params-changed) and
their descendants — a node that is `:done` with unchanged params is always kept and skipped. To
**force** a re-run of a completed section (e.g. re-do measurements with the same params), `run_chain`
takes an optional `start_node`:

```julia
run_chain(proj, String[]; run_id, start_node = "n3")   # re-run n3 + everything downstream
```

`_force_restart_from!` resets `start_node` **and all its descendants** (`_descendants`, transitive
successors over the edge set) back to `:pending` across every image — regardless of status or
`params_hash`. It runs *after* `_reset_stale_nodes!`, so it only ever adds to the reset set. Upstream
(ancestor) nodes are untouched: they stay `:done` and are skipped. This is the whiteboard Live-tab
"resume from here" — pick a node, everything from it down re-runs, everything above it is reused.

The WS `chain:run` message carries `runId` (→ resume) and optional `startNode`; the frontend Live
tab sends them when you hit **Resume** (with or without a picked node). See `docs/UI.md` → Chain
whiteboard.

### Fresh-run start dot (`start_targets` — UML initial node)

For a *fresh* run there's an authored entry point: a **UML start dot** on the edit whiteboard, linked
to the task(s) a run begins from. It's persisted as `ChainTemplate.start_targets` (the node ids the
dot links to; the dot isn't a task). At run start, `run_chain` calls `_prune_to_start`:

- `start_targets` empty ⇒ template unchanged — run the whole chain from its natural roots (backward-
  compatible; existing chains are untouched).
- non-empty ⇒ execute **only the reachable subgraph** — the inclusive descendants of the targets.
  Edges into a target from now-excluded nodes are dropped, so a target becomes an effective root.

So dropping the dot mid-chain runs from there onward (upstream tasks kept in the editor as drafts,
skipped for the run), and linking it to one branch runs that branch while a disconnected branch stays
a draft. Pruning happens once, up front, so every downstream stage (topo sort, per-image state,
resume, the frozen `template_snapshot`) sees one clean effective template — no node knows it was
pruned. Distinct from `start_node` above: `start_targets` is a persisted *authoring* choice for fresh
runs; `start_node` is a transient *resume* choice made on the Live tab.

The autonomous MCP's `run_chain` checks the same subgraph: `nodes_that_run` (`mcp/cecelia_mcp/autonomous.py`)
mirrors `_prune_to_start`, so a draft step before the dot is never refused for writes it won't make.

### In-place restart (no new task record)

Resume re-uses the existing `run.id`. There is no "new task created" on resume — the run record
is mutated in place. A module-page **Re-run** is different: the frontend sends `"task:restart"` under
a **fresh** task id and the task store resets the existing entry to it (`restart()` returns the new id)
rather than appending a duplicate. Fresh, because every frame is routed to its row by id: under a
reused id the old run's late final `cancelled` landed on the re-run and pinned it.

### Reuse unchanged steps — a past run stands in for an identical one

`params_hash` skips a node only within ONE run (resume). Across runs, a chain run started with
**`reuse = true`** (REPL `run_chain(...; reuse = true)`, `ChainRequest.reuse`, WS `chain:run` `reuse`,
the Run panel's *Reuse unchanged steps* toggle, remembered per profile) marks an image-scope node
**reused** instead of dispatching it when the image's run log holds an identical run whose output is
still current (`app/src/tasks/chain/reuse.jl`). Off by default. Galaxy's job cache read onto the run
log (`docs/todo/GALAXY_LESSONS_PLAN.md` → L3).

**The key** — compared against the newest `done`, not-`unchanged` entry that made the node's output
(`_run_maker`, archive included):

| Part | Same means |
|---|---|
| task | the same `fun` |
| code | the same `ceceliaVersion`, recorded on both sides (an entry without one never matches); the same `ceceliaCommit` — both absent (two releases) or equal, with this process's commit re-read now in a Revise dev backend (`cecelia_commit(; fresh = true)`), never the one cached before a `git pull` — a process without Revise keeps the commit of the code it loaded; a release against a dev commit never matches; and for a plugin or hand-dropped module the same `source` (plugin + version + ref + `sha256` of the step's code and every plugin's shared `python/` (all on its `PYTHONPATH`), or file + `sha256`; a `.jl` edited since it was loaded never matches — `_reuse_source_same`) |
| scale | the same `env.scale` the run computed with (`run_scale_used` — `{x, y, z}` µm, `t` min/frame); an entry without one never matches |
| params | the sanitised params + `valueName` that `run_task` would log (`resolve_run_params` + a composite's step defaults, `_will_run_params` → `_run_log_params`), as canonical JSON with keys sorted at every level. A composite run logged before step defaults were stamped, with a step default left out of its params, no longer matches and re-runs once |
| inputs | every name read at the same name + vN (`run_inputs`); no recorded `inputs` on a task that reads names = no match |
| gates | every gate read at the same content hash (`run_gates`) |

**"Unchanged since"** is identity, never a content hash or a stat: the output is still on the image
(`_run_has_output`), no later `done` run made it (it would be the maker), and nothing the run read
has been replaced since, directly or upstream — `stale_outputs_for` lists it neither stale nor
unknown. A re-run of an upstream step `replaces` what the downstream run read, so the staleness walk
catches it. Not a stat of the store (`store_rev`): the run log records no stamp of the store as a run
left it, and an mtime against `finishedAt` (local time, whole seconds) is not a comparison worth
trusting. The cost: a change no task records (a hand-edited store, a calibration rewrite) is invisible
to reuse, as it is to the staleness walk.

**Which nodes.** Image-scope task nodes whose every chain predecessor was itself reused (a
predecessor that ran wrote its output anew). Never: set-scope or incremental nodes, "Queue after"
steps, manual steps, a node whose output namespace the image cannot check (only image versions and
label sets are; clusters, graphs, stats… always run), Branching (it reads the pixels of the active image
version, which its recorded `inputs` don't name), a fixed `default` output (a
new image's), a task with a model picker (a model retrained under the same name changes nothing the
key sees), a run that assumed a missing scale or would now (`env.scaleDefaulted`, `run_scale_defaults`),
or anything after a node that ran. A calibration corrected from one recorded value to another changes
`env.scale`, so the step re-runs.

**Code identity is coarse.** "Same code" is `ceceliaVersion` + `ceceliaCommit` + a non-built-in task's
`source`. None of them moves with a Python env upgrade (cellpose/btrack/scanpy — nothing records the env's
identity) or with uncommitted edits to a checkout (the commit is HEAD): turn reuse off after either.

**Visible, never silent** (plan Decision 3):
- the node is `:done` with `ImageNodeState.reused` = the reused entry's `taskId` (run.json `reused`,
  `GET /api/chains/run` → `reused`); it ran no task, so its `task_id` stays empty and nothing is banked;
- `chain:node:done` carries `reused`, and the Live view shows **reused** (tooltip: the run it kept);
- the image's run log gets a `skipped` entry, reason `reused <taskId>` (`RUN_LOG_REUSED_PREFIX`), empty
  `taskId`. Readers pass over skipped entries, so the reused run stays the output's maker for
  `_run_maker`, `stale_outputs_for` and `history_params_table` (`_history_rows` also drops a reused
  node's chain-record row);
- the executor logs `REUSE [uid/node] fn: unchanged since run <taskId>`.

A resume keeps the run's recorded `reuse` unless the caller passes it. Tests:
`app/test/suite/chain_reuse.jl`.

---

## Event bus

`app/src/events.jl` — package-level pub/sub, no API dependency.

```julia
subscribe_chain_events!("node:done",    handler)   # handler(payload::NamedTuple)
subscribe_chain_events!("node:running", handler)
unsubscribe_chain_events!("node:done",  handler)
```

**Events fired** (from `_update_node_state!`, outside the `run._lock`):

| Event | Payload fields | Fired when |
|-------|---------------|-----------|
| `"node:queued"` | *base* = `run_id, chain_name, project_uid, image_uid, node_id, fn, params, task_id` | Node submitted to its pool, waiting for a free slot |
| `"node:running"` | *base* | The job acquired a slot and started (real start) |
| `"node:done"` | *base* `+ result` | Node transitions to `:done` |
| `"node:failed"` | *base* `− params + status` | Node transitions to `:failed`, `:skipped` or `:cancelled` (`status` carries which) |

**`task_id` — the correlation handle.** The scheduler task the node ran as, captured under `run._lock`
alongside the result. It matters because **a chain run emits no `task:status` frames at all**:
`handle_chain_run` passes no `on_status_change`, by design — the GUI renders chain nodes from
`chain:node:*` keyed by `runId::nodeId::imageUid`, and emitting parallel `task:status` frames would give
every chain node a second row in the Task Manager. But chain nodes *are* registered in `_TASKS`, so they
appear in `GET /api/tasks` and hence in the task console — which without `task_id` could only ever
report them as "finished, outcome unseen". The record also carries **`chain_node_id`** (passed down from
the executor's `run_task` call), reported on the snapshot for the mirror-image reason: the GUI keys a chain
row `runId::nodeId::imageUid`, so a snapshot row that names only the *run* cannot be matched to one, and a
reloaded tab adopting it would list the same node twice. A set-scope node bypasses `run_task` entirely, so
it has no record and no node id — clients must treat that as "not adoptable", never guess. It is `""`, never `nothing`, when there is no task to
correlate (skipped/cancelled before submission; set-scope and incremental nodes bypass `run_task`
entirely) — consumers must treat that as "no correlation available". The bridge reads it through
`_ev_task_id`, so a hand-fired REPL event that omits the field can't take chain telemetry down.

**Why fired outside the lock**: handlers may need to read `run.image_states` or trigger further
work. Re-entering `run._lock` from inside the lock would deadlock. The result is captured inside
the lock into a `Ref` before the lock releases, so the event payload is consistent.

**Handler safety**: `_fire_chain_event!` copies the handler list before iterating (so
subscribe/unsubscribe during dispatch affects the next dispatch, not the current one) and wraps
each call in `try/catch` (a misbehaving handler must not disrupt chain execution).

**REPL usage**: subscribe directly from the REPL for live feedback during a chain run:
```julia
subscribe_chain_events!("node:done", p -> println("$(p.image_uid)/$(p.node_id) done"))
run_chain(proj, uids; chain="my-chain")
```

**Triggering a run from the UI**: `ws.ts` sends `{ type: "chain:run", projectUid, chain, imageUids }`. The handler in `sockets.jl` (`handle_chain_run`) calls `load_project(project_uid)` then `run_chain` in a `Threads.@spawn` so the WS thread is never blocked. On success it broadcasts `chain:run:done`; on error `chain:run:failed` (also surfaced in the log console).

**API WebSocket bridge**: `api/src/server.jl` subscribes to **all five** events at startup and
broadcasts each to every connected client, `chain:`-prefixed with camelCase keys:
- `chain:node:queued`  — `{type, runId, chainName, projectUid, imageUid, nodeId, fn, params, taskId}`
- `chain:node:running` — same shape
- `chain:node:waiting` — same shape; a manual step parked (see *Manual steps*)
- `chain:node:done`    — `{…, params, result}`
- `chain:node:failed`  — `{…, status}` (which of failed/skipped/cancelled)

`ws.ts` routes these into `taskStore.addFromChainEvent`, which upserts a `TaskEntry` keyed by `runId::nodeId::imageUid`. The Live tab in `ChainModule.vue` renders these tasks as a VueFlow grid.

---

## State machine per image per node

```
:pending → :queued → :running → :done
                              → :waiting → :done       (manual step, continued — see *Manual steps*)
                                         → :cancelled
                              → :failed
                              → :cancelled (cancel_chain_run! killed the subprocess mid-run)
         → :queued → :cancelled (cancel flag seen before the job got a slot)
         → :skipped  (fault isolation: a DIRECT predecessor is :failed/:cancelled/:skipped)
         → :skipped  (the task does not apply to this image — missing axis / pixel size)
```

Every `:skipped` carries its `reason` in `run.json` (*Template vs run record*).

**Fault isolation is per-predecessor, not global.** A node is skipped only when one of its *own*
direct predecessors failed/was cancelled/was skipped — not when *any* node in the chain failed.
This keeps independent branches of a fan-out independent: with `driftCorrect → {segA, segB}`, a
failure in `segA` does not skip `segB` (they share only the upstream ancestor). `:skipped` is in
the trigger set so a failure propagates transitively down a branch (pred failed → node skipped →
its successor sees a skipped pred → also skipped). Topo order guarantees every predecessor's status
is set before a node is evaluated. Incremental (plot) predecessors never gate. The predecessor map
is built from `template_snapshot.edges` in `_execute_image_chain!`.

`:queued` is the slot-wait state (submitted to its pool, no free slot yet); `:running` is set when the
job acquires a slot and starts — see *Queue visibility* above.

Transitions are written under `run._lock` and persisted to `run.json` after every change
(`_save_run!` inside the lock). Events are fired outside the lock.

---

## Concurrency invariants

These are easy to break accidentally:

1. **`run._lock` guards `image_states` and `_save_run!`** — never read or write `image_states`
   from outside the lock without understanding the consequence. Tests that mutate states directly
   must call `_save_run!` after.

2. **Events fire outside the lock** — `_fire_chain_event!` is called after the `lock(run._lock) do`
   block returns. Any code path that fires an event must not hold `run._lock`.

3. **Incremental nodes are excluded from fault isolation** — `incremental_ids` set in
   `_execute_image_chain!`. If you add a new scope type, decide whether it gates image progression
   or not, and update this exclusion accordingly. A manual step is a node *kind*, not a scope: it
   gates like any image/set node, and the validator refuses one with incremental scope.

4. **Set-scope skip check is after `_barrier_wait_all!`** — see the picnic node section above.
   Moving it before causes a deadlock that is non-obvious to debug.

5. **Concurrency lives in the global pool, not the chain** — there is no per-run semaphore. A node
   blocks inside `run_task` on its pool's queue. Don't reintroduce a chain-level gate; size
   the pool in `config.toml` instead. The slot is released in the dispatcher's `finally`, so it comes
   back even if the job dies.

6. **Mark `:queued` before `run_task`, `:running` from the job** — the node must not flip to
   `:running` until the job actually starts (via `on_status_change`), or `startedAt`/elapsed and the
   "waiting vs running" distinction break (the 2/4/6-min bug).

7. **`Threads.@spawn` not `@async`** — tasks call blocking Python subprocesses. `@async` would
   starve other images on the same thread. If you change the execution model, verify that blocking
   I/O in `_run_task` still works.

8. **Every job posts to `job.done` exactly once — in a `finally`.** `run_task` is parked in
   `take!(job.done)`, nothing else will ever wake it, and an exception in the dispatcher's
   fire-and-forget `Threads.@spawn` is **silent**. So a throw escaping `_execute_job!` costs a submitter
   blocked forever and a `TaskRecord` stranded at `:running` (`_deregister_task!` never runs) — while
   looking fine, because the slot was already released: pools read idle as `list_tasks()`, the GUI and
   the task console keep listing a finished task. Hence `post!` (never a bare `put!` — the channel holds
   1) in a `finally`, and an outer `catch` that marks the record `:failed`. Both `Threads.@spawn`s in
   `_start_pool!` log their exceptions for the same reason — and a dispatcher that dies wedges its whole
   pool at `:queued`. Pinned by the *"Job posts its result even when the error path throws"* testset.

   > The console side of this pairs with it: WS task frames are lossy by design, so the task console
   > must reconcile `GET /api/tasks` in **both** directions — see `docs/API.md`. A row that is only ever
   > added produces the same false "still running" readout from the opposite direction.

### Terminal outcomes are banked for replay (`recent_tasks`)

A unit of work on the WS task rail announces how it ENDED exactly once, in one frame — and that frame is
droppable by design (per-client drop-on-full queue in `server.jl`). Nothing survived it: a task is
deregistered the instant it finishes, so `list_tasks()` can only say what is in flight, and a background
job was never in that registry at all. A client that missed the frame could never learn the outcome — the
task console counted every such run as "finished, outcome unseen" (`0 done · 17 ended` for nine images
that all succeeded) and the browser left the task pinned at `running`.

So terminal frames are kept, in `app/src/tasks/task_outcomes.jl`: a bounded log (`_OUTCOME_CAP` = 500)
written by `record_task_outcome!`, read by `recent_tasks(; since)` → `GET /api/tasks/recent`. A consumer
that missed the live frame **reconstructs it** from there — same shape, same handlers, no second code
path (`api/task_console.jl`, `frontend/src/utils/taskReconcile.ts`).

- **Written at the rail's status SINKS, not by the producers.** A terminal outcome reaches a client
  through exactly two carriers, and both bank it: `ws_status` (`api/src/sockets.jl`) for `task:status`,
  and the `node:done`/`node:failed` chain-event subscribers (`api/src/server.jl`) for `chain:node:*`.
  Sinks, not producers, is what makes coverage automatic — scheduler tasks, background jobs
  (`pool="job"`) and batch movies (`pool="viewer"`) all reach `ws_status`, so a new producer needs no
  extra thought. Banking in the scheduler's `_deregister_task!` instead (where this started) covers only
  *that* producer and leaves a dropped project-export frame stranding its row forever. **Both carriers
  are needed:** a chain run passes no `on_status_change`, so a chain node never reaches `ws_status` at
  all — banking only there left every chain node unrecoverable. **Two carriers, two banks, no more.**
  `record_task_outcome!` no-ops on a non-terminal status (and on `"skipped"`, which never ran), so a sink
  hands over every status unfiltered and the terminal test exists in exactly one place.
- **A consequence, and the right one:** a REPL `run_task` banks nothing — no client to recover, no server
  to serve the route. This is a reporting aid for the rail, not task state.
- **One row per task id**, re-appended on repeat. Both repeats are real: a cancel is announced twice
  (immediately from `on_status_change`, then as the final status), and `task:restart` reuses the id for a
  new run whose outcome must supersede the old one.
- **The start is read and forgotten by id, so it is guarded both ways.** A repeat of the same terminal
  status keeps the `started_at` the first one banked (the start is already gone from the in-flight map) —
  but only until a new run registers under the id, so a restart cancelled before it ran banks `""`.
  A start the caller **passes** — even `""`, as a relay of the runner's frame does — is banked as is and
  never re-derived; only an omitted one (`nothing`) is derived from this process's own note.
  A terminal frame arriving while another run is queued/running under the id (`_live_run_under`) is not
  that run's — `run_task` deregisters before the final frame is sent, so a restart can register in the
  gap — and it leaves that run's start alone, banking `""` for its own.
- **`image_uids` is carried** — a set-scope task's full member list exists *only* on that frame, and a
  replay without it invalidates the representative image's plots alone.
- **`since` is inclusive**, so a poller always re-reads its own newest entry; two units finishing in the
  same millisecond would otherwise let a poll landing between them drop the second forever. Consumers
  de-duplicate by task id, which they must anyway.
- **Not run history.** Fixed size, in memory, gone on restart. Durable per-image history is the run
  log → `GET /api/tasks/history`.

### The durable half: a run is logged twice, not once

`{1/uid}/runlog.json` is the record that outlives every process. It is written at **both** ends of a
run — `open_run_log!` at `:running`, `close_run_log!` at the terminal status — and that shape is
load-bearing, not bookkeeping taste:

| status | means |
|---|---|
| `running` | started; outcome not yet known |
| `done` / `failed` | finished; `failed` is recorded so repeated failures are visible, not just successes |
| `cancelled` | stopped by someone |
| `interrupted` | its **process died mid-run** — reaped at the next project open |

Two bugs are why. First, `:cancelled` used to be skipped on the reasoning that "the user aborted — not
an outcome worth logging". A cancel is also how a task ends when its process is killed, so a
segmentation twenty minutes in could end leaving *nothing*: no entry, no outcome, and a task log that
just stopped mid-stream, indistinguishable from a crash. Second, and the reason opening early is not
optional: **an append-on-finish log cannot record a run that never reaches its finish.** The detached
runner holds its queue in memory with no spool (`docs/RUNNER.md`), so a Ctrl-C or a crash takes every
in-flight task with it and no Julia code ever runs again. Only something already on disk can say the
run happened.

Each entry also carries `by`, the profile that launched it. It is set where the run is ASKED for
(`handle_task_run` / `handle_chain_run` stamp `TaskRequest.by` / `ChainRequest.by`), not where it
executes: the detached runner is a separate process whose active profile can predate a switch. A chain's
nodes run as `chain_run_as(run)` — the launcher (`run.json` `by`), or whoever last resumed it
(`resumed_by`); a task sees it as `params["_by"]` beside `_task_id`.

**What made it** — five more fields, each absent when unknown and on older entries, never guessed:

| field | written | from |
|---|---|---|
| `ceceliaVersion` | at open | `cecelia_version()` of the process that RUNS it (the detached runner can lag the backend) |
| `ceceliaCommit` | at open | `cecelia_commit(; fresh = true)`: the git commit of a source checkout or dev-channel install (`.cecelia-version`), the code the process runs: read once without Revise (prod, the detached runner — a `git pull` under it changes nothing it runs), re-read at every stamp under Revise (whose dev backend reloads on a `git pull`, so the 30 s cache would name the code from before it); absent for a release, whose version names the code. A checkout with uncommitted edits still reports its HEAD |
| `source` | at open | `task_source_stamp(fun)`: where a non-built-in task came from — `{tier: "plugin", plugin, version?, ref?, sha256?}` (manifest + install record + a hash of the step's code files and every plugin's `python/`, which chain reuse compares — a reinstall can keep the version) or `{tier: "hand-dropped", file}`; absent for a built-in |
| `author` | at open | `run_author(by, caller)` — the `author_stamp()` shape `{profile, via?, model?, session?}`. `caller` is `caller_stamp()` captured where `by` is (`handle_task_run` → `TaskRequest.caller` → `TaskRecord.caller`). The router binds `via`/model/session for a `/ws` connection from its upgrade headers, so a `task:run` from the autonomous MCP (which sends `X-Cecelia-Client: claude` on its connect) reads `via: claude`. A chain carries it the same way: `ChainRequest.caller` → `run_chain(; caller)` → `ChainRun.caller` (in memory only; a resume brings its own) → each node's `TaskRequest`. A REPL `run_task` / `run_chain` has no caller → `{profile}` only |
| `env` | at close | the task result's `"runEnv"` (`run_env_of`). A runner reports it through the sidecar it already hands back (`qcOutPath` JSON — a segmenter gets it back from `bank_segment_qc!`'s own parse, anything else via `read_run_env`). Today: `segment.cellpose` → `{device, cellpose, blockSize, overlap}` (cellpose's own resolved `model.device`, installed version); `segment.coastal` → `{device, coastal, blockSize, overlap}` (the torch device inference ran on — `cuda`/`mps`/`cpu`, chosen at run time; `coastal_utils.coastal_build()` as `<version>+<commit>`, the commit read from the install's `direct_url.json`). `blockSize`/`overlap` come from the shared base (`SegmentationUtils.run_env`): the tile size `auto` resolved from the RAM/VRAM free at run time, and the overlap. `clustPops.cluster` / `clustTracks.cluster` / `clustRegions.cluster` → `{device, seed}` (`_cluster_run_env`, `qc.jl`: `"cuda"`/`"cpu"`, whichever path of `find_populations` actually ran; region k-means reports the seed only); `behaviour.motif_discovery` → `{seed}` (its Leiden runs on the CPU only); `spatialAnalysis.cellContacts` / `contactsMeshes` → `{distanceColumns}` (the `min_distance#` columns really written: a target without cells is skipped; `old_scale_distances` reads it). A custom checkpoint (cellpose) and every coastal model add `modelWeights`: one `source_fingerprint` per weights file (`segment_model_weights_env`); a built-in cellpose model is pinned by name + `cellpose` and gets none. A composite's result carries every step's `runEnv` merged in step order (`_with_steps_run_env`), so a segment + measure run records its segmenter's |

`env.scale` is the scheduler's own addition on every run (and `run_task_logged!`'s): the scale the run
computed with, `run_scale_used` → `{x, y, z}` µm + `t` min/frame (`img_physical_sizes`, recorded or
defaulted), read as the run starts. Chain reuse compares it (*Reuse unchanged steps*).

`env.scaleDefaulted` is the scheduler's own addition, not a task's: for a task declaring
`requires.scale`, the axes the run computed with no recorded value for (`img_defaulted_scale` — a 3D
image's missing or invalid z step, an unrecognised unit), as `{axis: {reason: "missing"|"invalid"|"unknownUnit", used}}`, `used` = the value the run computed with (`img_physical_sizes`; µm/px or min/frame — not always 1.0) (`run_scale_defaults`). Also on a
failed run's entry. Absent when nothing was assumed. `docs/MODULES.md` → *Requires*.

**What it used** — `usage`, stamped at close by the same rule (absent when unknown, never guessed), so
the history can set memory used beside memory requested and a spec's `hpc.mem` model can be checked
against real runs. No task carries code for it: `_execute_job!` binds a `RunUsage` accumulator
(`with_run_usage`, `app/src/run_usage.jl` — a `ScopedValue`) around `_run_task`, and two things report
into it:

- **`run_py`, locally.** Each runner writes its own peak at exit to the file `run_py` names in
  `CECELIA_USAGE_OUT` (`script_utils.register_usage_report`, registered by `script_params`, which every
  runner calls): `getrusage` on Linux/macOS, the peak working set on Windows — the larger of the runner
  and the largest child it waited for. Julia cannot measure it: libuv reaps the child, so its rusage
  never reaches us. A runner killed outright writes nothing.
- **The HPC dispatch**, from the scheduler accounting it already logs (`_hpc_log_usage` →
  `run_usage_from_hpc`; `docs/HPC.md` → *Resources used*).

| key | local | cluster |
|---|---|---|
| `source` | `"local"` | `"slurm"` / `"pbs"` |
| `host` | `gethostname()` | — |
| `peakRssBytes` | largest runner peak | `MaxRSS` / `resources_used.mem` |
| `runs` | Python runs that reported | jobs that reported |
| `reqMemBytes`, `cpus`, `reqWallSeconds` | — | booked (`reqWallSeconds` absent = no limit) |
| `wallSeconds`, `cpuSeconds` | — (wall time is `at` → `finishedAt`) | summed over the jobs |
| `gpuUtilPct`, `final` | — | where reported; `final: false` = accounting not closed yet |

Several reports in one run merge (`merge_run_usage!`): maxima for peaks and bookings, sums for times and
`runs`. A set-scope run stamps the same total on every image it covered.

**Format.** Every entry written now carries `format` (`RUN_LOG_FORMAT`, 1), stamped where the entry is created; a close keeps the number its open wrote. Absent = format 0, written before the field existed. Entries are never migrated in place: readers stay tolerant of every older format (a missing field reads as not recorded) and check `run_entry_format(e)` only when they need a field a newer format guarantees. The number is bumped when a field changes meaning, not for a new optional field (`run_log.jl` → *Format*).

**`groupKeys`** — `{group: [stored entry key, …]}` in run order, for a repeatable group the run ran out of key order (`modelsOrder = ["1","0"]`). The logged `params` hold the group renumbered into run order (`_apply_group_order`), but each entry was filled from the start of the key it was stored under; the Methods table compares a logged entry with that start (`_hp_flat`). Absent when no group moved, and on entries written before the field — read by position then.

**What it read and what it replaced** — stamped at open by `run_provenance` (`app/src/run_provenance.jl`),
from the task spec alone, so every task gets it with no per-task code. Re-runs overwriting their
output is by design (`keep_previous_version()` is the opt-in that keeps image versions); the record is
what says it happened. All three fields are absent on older entries and when there is nothing to say:

| field | what |
|---|---|
| `inputs` | `[{param, name, ns?, version?, pinned?}]` — every `valueNameSelection` param that does not write (the leaves `_history_leaves` reads for pre-flight and chain-from-history). An empty picker is resolved to the active name it meant. `version` is the pin (`params["version"]`, `pinned: true`) for `valueName`, else `_latest` of a fresh `ccid.json` read — on image versions and label sets; other namespaces carry the name only. Populations stay in `params` (`run_pop_reads`) |
| `gates` | `[{valueName, path, hash, popType?}]` — every gated population the run reads (`run_gates`: every population picker, track pickers included — `B/qc/_tracked` reads the cell gate `/qc`; `popType: "track"` for a track gate; cluster/region pops are not gates), with the content hash of its gate definition when the run started (`pop_gate_hashes`; covers the parent chain — it names the gate, not the data: a re-segmentation changes cells under the same hash). Gates are edited in place; `gate_state_for_hash` finds the gate a hash names in the sidecar or `gating/{vn}.history.jsonl` (`docs/POPULATION.md` → Storage). A population not in the sidecar is left out |
| `unchanged` | `true` on a `done` run that left its output byte-identical (its task returned `"unchanged" => true`). Stamped at close, which drops `replaces`: nothing was overwritten, and the run is never anyone's maker |
| `replaces` | `{name, ns?, version?, taskId?, at?, fun?}` when the output already existed and this run overwrites it: an image version (unless `keepPreviousVersion`), a label set (always — label writers never version), or for a write-into task (tracking, `segment.measureLabels`) the newest earlier run that shares a step with it and wrote that label set — a re-measure names the segment + measure run, a re-track the tracking composite, never the segmentation the tracks went into; for a label correction that re-measures (`segment.correct_measures`) the set it corrected, naming its newest maker whether or not they share a step; for a task that rewrites a label set in place (`"rewritesInPlace"`, a bare `segment.correct`) that label set, naming its newest plain writer. `taskId`/`at`/`fun` name the newest `done` run that made it, from the log or its archive; absent = the output predates the log or came from outside it |

**What is stale downstream** — `stale_outputs_for(img)` (`app/src/correction_staleness.jl`, beside the
correction staleness enumerator) reads the two fields back. An output is stale when its current maker
(the newest `done` run that wrote it) read an input a later `done` run `replaces`, or read one whose own
maker is stale, or read a gate that has moved or gone since (the `gates` hash it stamped, against the
sidecar now; found by uid, so a rename keeps it current); each entry carries `because`, the chain of
links (`{read, replacedBy}` / `{read, madeBy}` / `{gate, changed: "moved"|"removed"}`). `out_of_step`
lists every writer whose own record says its result no longer stands — stale, or its output gone — for
the own-gate guard (`run_pop_reads(img; current = true)`). A `replaces` with a version matches a read of that version only, so a step pinned to
`v1` is not stale when `v2` is overwritten. A maker with no `inputs` for a task that reads names was
logged before inputs were recorded: `unknown`, never stale — and so is what was made from it, and a read
whose version has several possible makers that disagree (several plain writers, or a pinned version its
one logged writer may not have made: a minted version records no `replaces`; a write-into mints none, so
it never adds a candidate version). A track run reads the labels,
so a re-track neither stales nor clouds the one before it, and a write-into's maker is the label set's
plain writer, never an earlier write-into — even one that rebuilt the table, unless the run reads the
table through a gated population (below). That asymmetry with
"replaced" below is deliberate: a re-measure that has itself gone stale (on the intensity image it
read through `intensityValueName`) stays flagged, but a whole-segmentation track run after it reads
clean, because it links on label-geometry centroids, which do not depend on the intensity image. A
track run limited to a gated population on the label set (`popsToTrack`, any population picker naming
it — `gated_pop_refs`) reads the table: its cells were picked by gates on those columns, so a rebuilding
write-into of another kind is its maker too, and a stale re-measure stales it (`madeBy`). A PLAIN reader
of the label set (branching, a clustering) reads every column on it: its makers are the newest writer and
each write-into before it back to the newest that rebuilt the table, so a track run in between does not
hide a stale re-measure. A later write-into of another kind is a replaced input only
when it rebuilds the table (its `replaces` chain leads back to a plain writer): a re-measure after
tracking rebuilds the centroids tracking read and drops the track columns, so it stales the tracks; a
re-track after a re-measure only adds track columns, so the measures stay current. A label correction
with measures (`segment.correct_measures`) rebuilds the table the same way: its tracks are flagged (they
were linked on the pre-correction labels; the carried-over track columns are not re-linked), as the
correction report above flags the per-track table — unless it rewrote no pixel: a `done` run whose task
returned `"unchanged" => true` is logged `unchanged` with no `replaces` (`run_unchanged`, stamped by
`close_run_log!`), and the walk and `_run_maker` pass over it, as it made nothing. A correction logged before its record named the set it corrected has no `replaces` (or another set's): the walk
derives it, as `run_replaces` would have stamped it. Known gaps (not flagged, as before): a write-into
whose chain does not reach a plain writer — the label set came from a bare segmenter
(`segment.cellpose`, `importLabels`), so the first standalone measure records no `replaces`. The record
cannot tell that apart from a re-track without a spec-level "rebuilds the table" declaration. A bare
`segment.correct` (label correction with no measures, replayed from a chain or the REPL) deliberately
stales no track run: the h5ad and the centroids the tracks were linked on are unchanged, and the next
re-measure rebuilds the table and stales the tracks then (the run's own log warns that the h5ad
describes the pre-correction labels). It does rewrite the pixels in place: its spec declares
`"rewritesInPlace": "valueName"` (`task_rewrites_in_place_key`), so it records a `replaces` of the label
set (naming its newest plain writer; dropped when no pixel changed, as above), and a reader of the
label pixels (branching) made before it is flagged — while no write-into of that set is. A run that changes only the tracks (tracking, their correction or measures, `tracking.update_tracks`) replaces nothing such a reader read: the mask and the cells' measures stay. A write-into stays current until a later run of the same label set that shares a step with it supersedes it (a re-segment + measure supersedes a lone re-measure, a re-track a track correction); a re-measure shares no step with tracking, so it does not hide stale tracks. A re-measure `replaces` the label set as a whole: the record does not tell a reader of its pixels (branching) from a reader of its measures, so the first is flagged too — and so is a pixel-only reader whose makers include a stale re-measure under a track run. A population picker is followed only for a write-into on its own label set (gated tracking, above); otherwise a population reader (clustering) is not followed through it (populations are not `inputs`). Archive included. Surfaced per image as
`stale` / `staleUnknown` in the analysis lineage (`GET /api/analysis/lineage`, MCP
`get_analysis_lineage`). In the GUI, `stale` (not `staleUnknown`) shows on the image table's QC dot, one finding per output under the task that made it, and as a Run-panel note when the picked task reads a stale plain output (`lib/staleOutputs.ts`). Report only — nothing is deleted or re-run.

**The cap moves entries, it never drops them.** `runlog.json` is rewritten whole on every open and
close, so it holds the newest `RUN_LOG_CAP` (200); the overflow is appended to `runlog.archive.jsonl`
beside it (one entry per line) *before* the rewrite, so a kill in between duplicates rather than loses.
A failed append keeps the entries in the main file. The readers that answer "what made this output"
fall back to it (`run_log_params_for_output`, the `replaces` lookup, the claim checks, `_last_track_measures_params`, Kiwi's task-ref check, and `run_pop_reads` — the guard on editing a gate that runs read — via
`read_run_log_history`); the history views show the recent window. A label-set rename rewrites names
in both files; an analysis reset keeps both (`ANALYSIS_KEEP`).

`reap_run_log_for_project!` (`api/src/runner_api.jl`) closes those out at project open, converting
stale `running` entries to `interrupted`. It reaps only what it can *prove* is dead — a task the
detached runner is still executing must survive a backend restart untouched, since that is the runner's
entire purpose — so it skips the reap when the runner is alive but won't list its tasks. See
`_live_task_ids`.

**Readers must treat `status` as an open set.** `running` on disk is a real state, not a corrupt entry,
and `cancelled`/`interrupted`/`running` all mean *no output was produced* — never attribute a result to
one.

### …and so is the START (`note_task_started!`)

The same problem from the other end: a client asking "how long has this been running?" had nothing to
ask, so it timed the task from when it first happened to *see* it — the console printed `≥0s` for a task
that had been running for twenty minutes, and the GUI's elapsed restarted from zero on a page reload.

`TaskRecord` now carries `queued_at` (set at registration) and `started_at` (set in `_set_status!` the
moment a pool slot is acquired), both UTC, both published by `list_tasks()` → `GET /api/tasks` as
ISO-8601 strings. `started_at − queued_at` is therefore the real queue wait, which is what makes a task
blocked on a busy GPU read as *waiting* rather than as a run of zero seconds.

It also carries **`project_uid`** — which project the row's `image_uid` belongs to, resolved from the
image's own path at submit time (`img_project_uid`). One server serves every project under
`projects_dir()`, so a client watching the whole rail rather than one project (the task console) cannot
tell two images apart by uid; it is read off the path rather than stored because a project's identity is
its directory name (`docs/OBJECTMODEL.md`).

The record also carries the **`params` the run was submitted with** (post-`_flatten_sections`, so the
shape `run_task` consumed — and flattening is idempotent, so it can be handed straight back). Same
motivation one step further on: a client that didn't launch the task knew its `fun_name` but nothing
about its configuration, so it had to withhold Re-run rather than relaunch on the JSON defaults. They are
published all-or-nothing (`_publishable_params` → `null` if any value isn't a JSON-native shape), because
`GET /api/tasks` writes the whole snapshot in one `JSON3.write`: one unserialisable value would otherwise
throw and take the endpoint down for every row. It whitelists shapes rather than attempting the write,
because attempting it doesn't fail where it must — JSON3 throws on a `Function` but serialises a plain
struct into an object, and a client would then Re-run on that object as if it were the param.

But the record dies with the task, and the duration is mostly wanted afterwards — the chain bridge fires
`node:done` only once `run_task` has returned *and deregistered*, and a dropped terminal frame is
recovered from `recent_tasks` minutes later. So the start is also banked on the rail, beside the outcomes
and by the same rules:

- **Same sink rule.** The scheduler stamps it when there is a record (exact, at the transition);
  `ws_status` stamps it on the first `running` frame otherwise, which is what covers the producers with no
  record at all — background jobs and batch movies. `note_task_started!` is **first-write-wins**, so the
  two writers can never fight and a re-announced `running` doesn't restart the clock.
- **One home at a time.** `record_task_outcome!` copies the start into the banked row (`started_at`) and
  then forgets the in-flight note, so nothing can report two different starts for one task. The map is
  bounded (`_STARTED_CAP`, oldest evicted) as a backstop for a producer that never announces an outcome.
- **`record_task_outcome!` returns the row it banked**, and every sink publishes *those* values on the
  live frame — so the live frame and the replayed one cannot disagree about when the task ran.
- **`""` means unknown, never epoch zero** (`iso_utc(nothing)`). A task cancelled from the queue never
  ran; a consumer must fall back to its own clock rather than render a duration of decades.

Wire fields, consumers and the fallback rule: `docs/API.md` → *Elapsed time is served, not guessed*.

---

## REPL API

```julia
using Cecelia
init_cecelia!()

# Build a chain with the thin helpers (auto-generates node IDs). Both REPL doors OVERWRITE a saved
# chain of the same name — re-running the script rebuilds it — unlike the whiteboard's create route,
# which refuses a taken name (409). Past runs keep their own content-hashed template copy.
make_chain(proj, "my-pipeline", [
    chain_node("importImages.omezarr"),
    chain_node("segment.cellpose"; resource_pool="gpu",
               params=Dict("models" => Dict("0" => Dict("model" => "cpsam_v2")))),
    chain_node("testTasks.set_task"),                # picnic node — "set" comes from its spec
])

# Or build manually (identical result, more control over node IDs)
n1 = ChainNode(; id="import",  fn="importImages.omezarr")
n2 = ChainNode(; id="smooth", fn="cleanupImages.smooth")
save_chain_template!(proj, ChainTemplate("my-pipeline", [n1, n2], [ChainEdge(n1.id, n2.id)]))

# Fresh run (pool concurrency comes from config.toml [pools], not from run_chain)
run = run_chain(proj, image_uids;
    chain       = "my-chain",
    overrides   = Dict("n2" => Dict("threshold" => 0.5)),
    on_log      = line -> println(line))

# Resume (pass run_id, ignore image_uids)
run = run_chain(proj, String[];
    run_id      = run.id,
    overrides   = Dict("n3" => Dict("threshold" => 0.7)))

# Inspect state
run.image_states[uid]["n2"].status      # :done / :failed / :skipped / …
run.image_states[uid]["n2"].result      # Dict returned by the task
run.image_states[uid]["n2"].params_hash # SHA-256 of effective params at run time

# Load a completed run from disk
run = load_chain_run(proj, run_id)
run.overrides; run.node_params           # what it was asked to run with (`nothing` = unknown, old run)

# Replay: a NEW run of that run's frozen template + recorded overrides (empty uids = its images)
rerun = run_chain(proj, String[]; from_run = run.id)

# Reuse unchanged steps: a node whose identical past run is still current is marked reused, not run
run = run_chain(proj, image_uids; chain = "my-chain", reuse = true)
run.image_states[uid]["n2"].reused      # the reused run's taskId, or nothing if it ran
```

---

## File map

| File | Role |
|------|------|
| `app/src/tasks/scheduler.jl` | Resource pools + dispatchers, `TaskRecord`/`_TASKS`, `run_task`, cancel registry |
| `app/src/tasks/chain.jl` | Chain data model, executor, barriers, resume logic, `chain_node`/`make_chain` REPL helpers |
| `app/src/tasks/chain/manual.jl` | Manual steps: park, continue registry, on-disk continue |
| `app/src/tasks/chain/reuse.jl` | Reuse unchanged steps: the reuse key, `reusable_run`, `_mark_reused!` |
| `app/src/events.jl` | Package-level pub/sub event bus |
| `app/src/tasks/testTasks/image_task.jl` | Mock image-scope task (supports `waitMs` for timing tests) |
| `app/src/tasks/testTasks/set_task.jl` | Mock set-scope task |
| `app/src/tasks/testTasks/incremental_plot_task.jl` | Mock incremental plot task |
| `app/test/runtests.jl` | Pool, chain-run, resume, barrier-policy and job-completion testsets |
| `api/src/routes.jl` | `api_chains_list`, `api_chains_get`, `api_chains_save` — chain CRUD over HTTP |
| `frontend/src/modules/ChainModule.vue` | Whiteboard page: Edit tab (palette, VueFlow canvas, node config) + Live tab (real-time task grid) |
| `frontend/src/components/ChainTaskNode.vue` | Custom VueFlow node for image/incremental-scope tasks |
| `frontend/src/components/ChainPicnicNode.vue` | Custom VueFlow node for set-scope tasks (visually distinct) |
| `frontend/src/components/ChainLiveNode.vue` | Custom VueFlow node for live run display (status-colored header) |
| `frontend/src/components/ChainQcNode.vue` | QC thumbnail in the Live view's QC band (see *Live QC row*) |
