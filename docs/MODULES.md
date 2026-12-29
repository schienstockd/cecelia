# Module Functions & Pages

This document is the authoritative how-to for adding a new analysis function (task) to Cecelia and wiring it to a module page. Follow it in order — every step is required.

---

## Concepts

**Task** — a unit of work that runs on a single image or a set of images. Always backed by a Julia struct + a co-located JSON spec. Optionally invokes a Python subprocess.

**Module page** — a Vue route that gives users access to one or more tasks for a particular analysis stage (Import, Cleanup, Segmentation, …). A module page is mostly a wrapper around `<TaskRunner>` — the rest is automatic.

**`fun_name`** — the canonical dotted identifier `"category.taskName"` that ties together the JSON spec, the Julia registry, the WS protocol, and the frontend. It is the single source of truth for what a task is.

---

## Checklist — adding a task (go through every box)

This doc has grown; use this as the run-list. Details for each are in the numbered sections.
Each box that has a mechanical gate names the ratchet — a green suite means the box got checked.

- [ ] **Two co-located files, same base name** — `.jl` (struct + `_run_task`) + `.json` (param spec). §1, §3
- [ ] **Register** — one `register_builtin_task!("category.myTask", MyTask(); spec = …)` line right after the struct. §4
- [ ] **`resource_pool`** in the JSON. §3
- [ ] **Typed params** — a `Base.@kwdef struct <Task>Params` + `parse_<task>_params(::AbstractDict)`; `_run_task` calls it at the top and reads `p.field` thereafter. §1 → *Struct*. Enforced by `typed params ratchet` in `app/test/suite.jl`.
- [ ] **Collapse advanced params** — task JSONs with more than 6 top-level params put the tuning ones behind a `type: "section"` block with `collapsed: true` (see `segment/cellpose.json`). §3. Enforced by `test_task_json_convention.py`.
- [ ] **Zarr / OME-XML only through `zarr_utils` / `ome_xml_utils`** — never bare `zarr.open`, `tifffile.imread`, `.from_zarr`, or a hand-rolled OME-XML parse. Per-frame reads through `zarr_utils.read_timepoint`; `dask.array` inside a runner needs `# DASK-OK: <reason>` on the import. Enforced by `test_zarr_access_convention.py` + `zarr-access ratchet` in `app/test/suite.jl`.
- [ ] **Bank QC** — `write_qc` with an objective `metrics` count + a `warn` finding for the bad case, under the task's **`value_name`/`outputValueName`** (NOT hardcoded `"default"` — per label set, so cohort works). §1 → *QC*.
- [ ] **Cohort metrics** — add the keys to `COHORT_METRICS` (built-in) or call `register_cohort_metrics!` (custom). A task that banks QC without either needs `# COHORT-EXEMPT: <reason>` in its `.jl` file. §1 → *QC*. Enforced by `cohort-metrics ratchet` in `app/test/suite.jl`.
- [ ] **Observer summary layer** — does this task produce analysable data (measures / pops / clusters / behaviour / **phenotype** / lineage) the AI observer should see? If so, extend the read-only summary route + MCP tool (or add a field), per [`docs/todo/OBSERVER_DATA_ACCESS_PLAN.md`](todo/OBSERVER_DATA_ACCESS_PLAN.md). Don't let a new data type land with the observer blind to it.
- [ ] **Tests** — dispatch + a bad-param `ParamValidationError`, and a QC finding unit test; a `tests` block in the spec when a committed fixture gives a known answer. §7 → *Declared tests*
- [ ] **Module page + route + nav** if it needs its own page. §7–§9
- [ ] **Persist every user-settable option** (no bare `ref()`). §7 → *RULE*

---

## 1. Julia task handler

Create the co-located files under `app/src/tasks/<category>/`:

```
app/src/tasks/<category>/<name>.jl       ← struct + _run_task
app/src/tasks/<category>/<name>.json     ← param spec (served to Vue via API)
app/src/tasks/<category>/<name>_run.py   ← OPTIONAL: Python compute (run by path via run_py)
```

The filenames must match (`drift_correct.jl` ↔ `drift_correct.json` ↔ `drift_correct_run.py`). The
`_run.py` lives **here**, beside its `.jl` — not in the `python/` package (which is the IO library
only). It's run by path, so it never makes `app/` an importable Python package.

**Naming convention (keep it consistent — no outliers without a reason):**
- Category dirs are camelCase: `cleanupImages`, `clustPops`, `clustTracks`, `tracking`, …
- `fun_name` is `<category>.<name>` — category camelCase, `<name>` snake_case
  (`clustPops.cluster`, `tracking.bayesian_tracking`, `cleanupImages.afCorrect` (legacy)).
- The Python **runner** is `app/src/tasks/<category>/<name>_run.py` — the `_run` suffix marks a
  subprocess entry point; reusable logic lives in `python/cecelia/utils/*.py`.
- Python subprocess entry points that are **not** scheduler tasks (data-layer writers invoked by
  the engine, e.g. the categorical-obs writer) live in `python/cecelia/writers/`, **not** under `tasks/`.

### Struct

```julia
struct MyTask <: CciaTask end
```

One struct per task. No fields needed.

### `_run_task` signature

```julia
function _run_task(task::MyTask, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)
```

Never implement the public `run_task` — only `_run_task`. The scheduler's `run_task` wraps it: validates params, acquires a pool slot, writes the log file, then calls `_run_task`.

### Reading the input image

```julia
value_name = string(get(params, "valueName", VERSIONED_DEFAULT_VAL))
ccid       = joinpath(img._dir, "ccid.json")
raw        = Dict{String,Any}(String(k) => v for (k, v) in JSON3.read(read(ccid, String)))

filename = versioned_get_field(raw, "filepath", value_name)
if isnothing(filename)
    on_log("[ERROR] No filepath for valueName='$value_name'")
    return nothing
end

proj_dir = dirname(dirname(img._dir))
im_path  = joinpath(proj_dir, "0", img.uid, string(filename))
```

`img._dir` is `{proj}/1/{uid}/` — the metadata directory.  
`{proj}/0/{uid}/` is the image data directory.

**If your task writes into a subdirectory of `img._dir`, create it.** Nothing is pre-created at import
any more (docs/OBJECTMODEL.md → *Disk layout*): a subdirectory exists iff something has written to it,
which is what makes an image folder a readable summary of what has run. So `mkpath(dirname(out))` — or
Python's `atomic_path` / `write_h5ad_atomic`, which do it for you. `task_run_dir` also makes its own,
so a `run_py` params JSON needs nothing.

### Writing the output + registering it

```julia
out_path       = joinpath(proj_dir, "0", img.uid, "ccidMyResult.zarr")
out_value_name = _spec_output_value_name(task, "myResult")   # from the JSON, not hardcoded
out_filename   = "ccidMyResult.zarr"

# … run the actual work (Python subprocess or pure Julia) …

raw2 = Dict{String,Any}(String(k) => v for (k, v) in JSON3.read(read(ccid, String)))
versioned_set_field!(raw2, "filepath", out_filename, out_value_name)
open(ccid, "w") do io; JSON3.write(io, raw2); end

return Dict{String,Any}("valueName" => out_value_name, "filename" => out_filename)
```

Return `nothing` on failure. The scheduler marks the task failed and the frontend shows it in red.

**Declare a fixed output value_name in the JSON, don't hardcode it in the `.jl`.** A producer's
output handle is a **single source of truth**: a top-level `"outputValueName"` in the task spec.
Read it with `_spec_output_value_name(task, "<fallback>")` (`app/src/tasks/task.jl`) rather than
writing a bare string literal, so the whiteboard can introspect it and prefill a downstream node's
input `valueName` (see *Value-name propagation* in `docs/SCHEDULER.md`). The fallback keeps a task
working if the JSON field is ever missing.

```json
{ "task": "afCorrect", "fun_name": "cleanupImages.afCorrect",
  "resource_pool": "cpu", "outputValueName": "afCorrected", "params": [ … ] }
```

Two other output shapes exist, both already introspectable and not to be re-expressed as a bare
literal: a task whose output name is **user-chosen** exposes an `outputValueName` **param** (e.g.
`segment.cellpose`), and a **composite** declares a top-level `outputValueName` that its executor
collapses `ccid.json` down to (see *`outputValueName` — canonical output registration* below).

**`qcPlot` (optional).** A top-level `"qcPlot": "<plotDefId>"` on a task spec declares its default QC
plot — a `plotDefinitions/*.json` registry id (e.g. `segment.cellposeMeasure` /
`segment.measureLabels` → `"segmentation_qc"`). The whiteboard Live view then auto-shows a QC
thumbnail for that node (see `docs/SCHEDULER.md` → *Live QC row*); no other wiring needed.

**`citations` (required on every built-in task; `[]` when it runs no published method).** The published methods the task runs, as bare DOIs:
`"citations": ["10.1038/s41592-020-01018-x"]`. A method only one setting runs takes a param-style
condition: `{ "doi": "10.1038/s41598-019-41695-z", "showIf": { "clusterMethod": "leiden" } }`; a
`"<group>.<param>"` key (`"models.model"`) holds when any entry of that repeatable group does. A
composite cites its steps' citations too. They fill the `cite` column of the Parameters CSV
(`history_params_table`, read through `task_citations`, which drops anything that is not a bare DOI).
Check every DOI against Crossref before adding it; a testset fails on a malformed one in a built-in spec, and on a built-in spec with no `citations` key. A composite whose steps carry the citations says `[]`.

**`purpose` / `useWhen` / `notWhen` (required on every visible task).** What the task is for, and
when it is — and is not — the right step. `purpose` is one line; `useWhen` takes 1–3 lines and
`notWhen` 0–3. A `hidden` task may skip them.

```json
"purpose": "Remove shot noise from photon-limited movies with a trained model",
"useWhen": ["Photon-limited channels: sparse, low photon counts"],
"notWhen": ["Saturated or bright channels: no shot noise left to remove"],
```

- **One source, two readers:** the module page (the purpose and the lines sit under the function
  picker) and the MCP (`get_task_catalogue`, `get_module_params`, which always get plain text). There
  is no separate troubleshooting doc.
- **A line may carry an advisory check:** `{ "text": "After Drift correction: …", "check":
  "driftCorrected" }`. The task page runs it over the selected images: a `useWhen` line shows ok when
  it holds for all of them and a warning when any misses it; a `notWhen` line warns when its condition
  holds for any. Each finding carries a count
  ("2 of 3 images not drift-corrected"). `!id` negates (`"!pixelSizeSet"` for "Pixel sizes missing").
  Ids live in `TASK_CHECKS` (`frontend/src/utils/taskDiscovery.ts`), answered from the image the
  store already holds — no request; an unknown id fails `taskDiscovery.test.ts`. A check never blocks
  Run (a hard prerequisite is a `required` param), and attach one only where it truly answers the
  line. A line without one stays neutral.
- **A line about what is PICKED in the form is answered under that param, not by a `check`** — a
  check sees only the images. "Saturated or bright channels" is the channel-pick advisory, "Needs a
  model" and "Movies shorter than the model's temporal window" are Denoising's model advisory
  (*Param advisories* below). The line stays as text: it is what the MCP reads.
- **Each line is a property of the method, in the user's words** — "needs photon-sparse signal",
  "blurs cell edges". Never a channel, a percentile or a threshold for some dataset: the reader still
  has to reason about their own data.
- **Each line is traceable** to the task's code, its docs or a plan's measurement. Cite the source in
  the PR that adds or changes it.
- **A problem fixed at an earlier step says so** ("Noisy or drifting images: fix them in Cleanup
  before tuning this"), naming the other task by its label.
- Copy rules as for a `tip` (`docs/ui/COPY.md`): sentence case, no trailing period, one sentence,
  at most 80 characters. Enforced by the `every visible task says what it is for` testset
  (`app/test/suite/task_spec_ratchets.jl`). Design: `docs/todo/TASK_DISCOVERY_PLAN.md`.

### `live_outputs` (optional) — let a viewer watch the output while it's written

Most tasks assemble a result and write it once, so there is nothing to look at until they finish. A task
that instead **creates its store up front and streams into it** can declare that, and the viewer will
offer a live preview mid-run:

```julia
live_outputs(::MySegment, params::AbstractDict) = segment_live_outputs(params)
```

The default method (`app/src/tasks/task.jl`) declares nothing, which is the right answer unless the
output is genuinely readable while incomplete — **do not** add an overload just because a task produces
labels. `segment.cellpose` streams frame-by-frame and overloads it; `segment.branching` builds its store
in RAM and writes it at the end, so it doesn't.

Each entry is `(kind, value_name, files)` where `kind` names the store family a viewer resolves against
(`"labels"`, `"branchLabels"`). The scheduler records the declaration on the `TaskRecord` at submit time
and `GET /api/tasks` publishes it; a throwing overload is caught and treated as "nothing to watch",
because a preview must never be able to stop a task running. Full flow: `docs/SEGMENTATION.md` →
*Previewing a running run*.

### QC — REQUIRED for every new task

**Every task that produces a result must emit sensible QC.** This is a hard convention, not a
nice-to-have: QC is how the image-table indicator, the chain whiteboard, the lab log and the AI
observer all learn "this ran, and here's whether the output looks right." A task with no QC is
invisible to all of them. QC is **advisory** — it never fails or gates a task (`level ∈ info|warn`,
never `error`; the run either succeeded or it didn't, separately). See `docs/ai-assist/QC-PROCESS.md`
and the traffic-light model in `docs/todo/QC_OBSERVER_PLAN.md`.

After the work succeeds, bank two things through `write_qc` (`app/src/qc.jl`) — the one canonical
writer, never a hand-rolled sidecar:

1. **Objective metric(s)** — a countable, cohort-comparable number your task produces (`nCells`,
   `nTracks`, `nClusters`, a mean/fraction). Stored under `metrics`; it's the datum cohort QC and the
   observer aggregate across a set.
2. **A `warn` finding for the unambiguous bad case** — "produced nothing", "collapsed to one
   cluster/state", "canvas grew abnormally". Keep the text brief + actionable (short = the problem;
   long = the imperative action; numbers go in `detail`).

**The text lives in `QC_TEXT`, not at the call site.** Add an entry keyed by the finding's `code` to
the catalog in `app/src/qc/text.jl`, then emit it by code. Wording is then reviewable as a set
(`pixi run ui-copy` lists every QC string alongside the rest of the app's copy) instead of being
buried in an analysis function:

```julia
# app/src/qc/text.jl — QC_TEXT
"mycat.no_output" => (
    short = "No objects produced",
    long  = "Check the inputs/params and re-run this step."),
```

```julia
# after the task's work succeeds, inside _run_task
n = <objective count you already computed>
findings = n == 0 ? [qc_finding("warn", "mycat.no_output")] : Dict{String,Any}[]
write_qc(img, "mycat.myTask", out_value_name, findings;
         metrics = Dict{String,Any}("nCells" => n))
```

Numbers that belong *in* the message (rarely — most belong in `detail`) go in as `{name}`
placeholders filled from keywords: `qc_finding("info", "mycat.dominant"; pct = 92)`. A missing
substitution or an unknown key throws, so a half-rendered `{pct}` can't reach a user. Pass `key =`
only where one code carries two wordings — see the note on the catalog. The four-argument
`qc_finding(level, code, short, long)` stays for **custom modules**, which have no catalog entry.

- **Keep the finding logic in a PURE helper and unit-test it** (like `_segment_qc_findings`,
  `cluster_qc_findings`, `hmm_states_qc_findings`, `track_measures_qc_findings` in `qc.jl`) — the
  thresholds live in one testable place, the task just calls it and writes.
- **If the metric is comparable across a set's images, add it to `COHORT_METRICS`** (`app/src/qc_cohort.jl`,
  `"mycat.myTask" => ["nCells", …]`) so cohort-outlier detection and the observer pick it up for free.
- **A metric may be cohort-only — banked with NO finding attached — and that is not an oversight.**
  Some numbers cannot be judged from one image but are decisive against a set. `importImages.omezarr`'s
  `windowNeeded` is the example: the 8-bit ceiling one image asked for is neither right nor wrong, but
  the window a *set* needs is `max(windowNeeded)` across it, so the number only means something in
  company. There is no threshold to warn on, so it rides through as a metric and `qc_cohort.jl`'s
  outlier detector does the judging. Measured across nine movies: 609–1498, a 2.46x spread. When a
  metric has no sensible per-image threshold, bank it and say why, rather than inventing one.
  > **Don't reach for this to justify a metric you can't otherwise defend.** AF correction carried a
  > derived `ceiling` here on the reasoning that two images with different ceilings sit on different
  > intensity scales. Both halves of that turned out weak: the ratio it scaled is gone, and intravital
  > intensities aren't comparable between movies anyway — acquisition drift swamps it. "Cohort-only"
  > must mean *the number is real and only interpretable in company*, not *I couldn't find a threshold*.
- **Set-scope / Python tasks:** compute per-image stats in Python and hand them back via a `qcOutPath`
  JSON the Julia handler reads (the `segment.cellpose` / clustering pattern — `qcOutPath` param →
  `write_qc` per image), so counting stays where the data is.
- **Genuinely no objective signal** (e.g. a denoising/correction whose only failure mode is
  perceptual)? Say so in a comment and skip QC deliberately — do **not** invent a meaningless metric.
  This is the *only* exemption, and it must be explicit: a `# QC-EXEMPT: <reason>` comment by the
  `_run_task` **and** an entry in `QC_EXEMPT` (fun_name → reason) in the `QC-required ratchet` testset
  (`app/test/suite/ratchets.jl`). That ratchet scans the file(s) holding every registered task's
  `_run_task` for `write_qc` (or a shared writer: `write_cluster_qc!`, `bank_segment_qc!`,
  `write_metadata_qc!`) and fails a task that has neither QC nor the two-part exemption — and an
  exemption that has gone stale because the task now banks QC.

Reuse the shared helpers in `qc.jl` rather than re-deriving: `qc_finding`, `write_qc`,
`qc_canvas_expansion` (spatial-transform tasks), `category_dist_metrics` (state/label distributions),
`track_count_metrics`. Add a test in `app/test/runtests.jl` in the same change.

### Running a Python subprocess

Spawn the task's Python runner through **`run_py`** (`app/src/py_runner.jl`) — the single place
Cecelia launches Python (the Julia analogue of the old R `self$pyScript`). It writes the params
JSON, sets `PYTHONPATH=python/` (so the script does `import cecelia.*` with **no** `sys.path` bootstrap),
streams stdout (`[PROGRESS] n/total` → `on_progress`, the rest → `on_log`), registers the process
for cancellation, and returns clean-exit (checks both `exitcode` AND `termsignal` — libuv reports
`exitcode==0` for killed procs):

**Count in your natural unit; do not throttle in the runner.** Report every unit of work you do —
per timepoint, per frame, per tile — and let `script_utils.StdoutLogger.progress` decide what is worth
a line. It coalesces to `PROGRESS_MIN_FRACTION` (1%) of the total, always keeping the first line (which
sizes the bar) and the last (which completes it), so a task emits ~100 lines however finely it counts:
AF's 900 timepoint-passes over a 180-frame 4-channel movie become 100 lines. A per-runner throttle is a
different number in every task and a new one to get wrong in the next one — same reason the frontend
coalesces continuous controls at the sink (`docs/UI.md`). The opposite failure is worse and was the
live one: AF reported `0/3, 1/3, 2/3, 3/3` for a run whose two long spans were each a single step, so
the bar stood still for minutes at a time.

```julia
ok = run_py("tasks/<category>/<name>_run.py",
    (; imPath = im_path, imCorrectionPath = out_path, myParam = params["myParam"]),
    task_run_dir(img._dir);          # set-scope tasks pass the set/project `_dir` instead
    on_log = on_log, on_progress = on_progress, on_process = on_process)
ok || return nothing
```

The params file lands in `task_run_dir(<obj>._dir)` (the run's task dir — `<_dir>/tasks/`, **never**
a temp dir; consistent across every task) and the Python script deletes it after reading. Pass the
exact params your runner expects as the second arg (a `NamedTuple` or `Dict`).

> **If you change the params CONTRACT, bump `PY_CONTRACT_VERSION`** (`app/src/py_runner.jl`) *and*
> `CONTRACT_VERSION` (`cecelia.utils.script_utils`). A key renamed or removed, a changed type or unit, a
> new REQUIRED key — not an additive optional one. `run_py` ships the version as
> `CECELIA_PY_CONTRACT` and `script_params` refuses a mismatch, because your runner is spawned fresh
> from disk while the backend calling it may be running older code (`app/src` is Revise-tracked and does
> not always reload). Without it a rename surfaces inside the runner as something like
> `invalid literal for int() with base 10: 'CH3'`. The two constants are asserted equal by the
> `language boundaries agree on their protocol` testset — see
> [`docs/ARCHITECTURE.md`](ARCHITECTURE.md) → *Every language boundary carries a version*.
>
> **Channel params are indices, never names.** Resolve them Julia-side (the `*_for_python` translators)
> and read them with `script_utils.channel_indices` / `channel_index`, which name the translator and the
> fix when a name slips through. Enforced by `NoBareChannelCoercionTest`.

### Porting a task to HPC

A task can run its Python half on a batch cluster (`docs/todo/HPC_PLAN.md`). The handler still runs
here, unchanged; only `run_py` calls leave. Porting is three edits, and the ratchet
`HPC dispatch: ported tasks declare every run_py` (`app/test/suite/hpc_dispatch.jl`) holds them:

1. **Declare the I/O of every `run_py` call**, as absolute local paths:
   ```julia
   ok = run_py("tasks/<category>/<name>_run.py", params, task_run_dir(img._dir);
       reads  = [im_path, label_store],                 # files or whole stores (dirs)
       writes = [joinpath(img._dir, "labelProps", "$vn.h5ad"), qc_out_path],
       on_log = on_log, on_progress = on_progress, on_process = on_process)
   ```
   Reads must sit under the project or the models folder (`<config_dir>/models`); writes under the
   project. On the cluster the reads are synced to the project's mirror, every path in the params is
   rewritten to the mirror's, and exactly the writes come back, through a staging path and a rename.
   Locally the two lists are unused.
2. **List `"hpc"` in the spec's `env`** and give it the whole `"hpc"` block of job defaults (all four
   keys; there are no class defaults): `"hpc": {"cpus": 8, "mem_gb": 64, "gpus": 1, "walltime_min": 240}`. The env chip under the function
   name then offers local ⇄ hpc, and the run form shows these, editable per run. A composite can list
   `"hpc"` only when every step does; its steps run with the composite's block.
3. **Size anything from the machine with `run_cpu_threads(; cap)`** (`run_usage.jl`): when dispatched it is the
   job's whole allocation, locally the cpu pool's headroom capped at `cap` (`measure_labels.jl` sizes its
   workers this way). `hpc_task_cpus()` is the cluster half alone.

A missed read fails fast: any other absolute path in the params refuses the run before submitting,
naming the path. A missed write is lost, and the log names it (`[WARN] The cluster job also changed …`);
the dispatch end-to-end test asserts there are none. Not portable yet: set-scope tasks, custom tasks,
and runs needing a non-default pixi env.

> **Migration note:** several existing tasks (cleanup/segment/tracking) still inline the spawn loop
> and bootstrap `sys.path` in their runner — that older pattern works but is being migrated to
> `run_py`. **New tasks must use `run_py`.** `clustPops.cluster` is the reference example.

---

## 2. Python script

Location: `app/src/tasks/<category>/<name>_run.py`

### Boilerplate

Launched via `run_py`, which sets `PYTHONPATH=python/`, so `import cecelia.*` resolves directly — **no
`sys.path` manipulation**:

```python
"""One-line description of what this script does."""

# `cecelia.*` resolves via PYTHONPATH=python/ (set by the Julia launcher, app/src/py_runner.jl::run_py).
import cecelia.utils.zarr_utils    as zarr_utils
import cecelia.utils.ome_xml_utils as ome_xml_utils
import cecelia.utils.script_utils  as script_utils
from cecelia.utils.dim_utils import DimUtils
# import other cecelia.utils.* as needed (e.g. correction_utils)

import json, argparse

def run(params: dict) -> None:
    log = script_utils.Log(params)          # wraps print() to stdout
    total = ...                             # compute before loop so bar is determinate
    log.progress(0, total)

    for i, item in enumerate(items):
        # ... process ...
        log.progress(i + 1, total)

def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--params', required=True)
    args = parser.parse_args()
    with open(args.params) as f:
        params = json.load(f)
    run(params)

if __name__ == '__main__':
    main()
```

### Progress protocol — REQUIRED, and enforced on both sides

A task reports progress as `[PROGRESS] n/total` on stdout. `run_py`'s reader parses that line and calls
`on_progress(n, total)`; every other line goes to `on_log`. **Two halves, and both are now tests** —
this was documented as required for a long time and was still missing from **10 of 24** `run_py` call
sites, because a convention nobody checks is a suggestion.

**1. Python: emit through the logger, never a bare print.**

```python
log = script_utils.get_logfile_utils(params)
log.progress(0, total)          # sizes the bar
...
log.progress(done, total)       # every unit you finish
```

`StdoutLogger.progress` coalesces to `PROGRESS_MIN_FRACTION` (1%) **at the sink**, so a runner reports
every unit it does and one place decides what is worth emitting — the same rule the frontend's
continuous controls follow. A bare `print('[PROGRESS] …')` opts out of that: `segmentation_utils`
printed one line per tile, which on a 181-timepoint movie cut into one tile each is 181 uncoalesced
lines, each a stdout write, a Julia parse and a WS frame to every connected client. Pinned by
`ProgressGoesThroughTheLoggerTest` (`python/cecelia/tests/test_atomic_io.py`).

A maintenance patch is the exception: it receives an injected `log` callable and runs as a background
job over the task rail rather than through `run_py`, so it formats the line itself.

**Report the slow phase, not just the obvious loop.** Coastal segmentation resolved every timepoint's
valid box *before* the tile loop — described in its own comment as "one cheap attr read per timepoint",
measured at ~4 minutes on a 181-timepoint movie — and reported nothing for the whole of it, so the task
looked wedged. Two sequential scales are fine: `StdoutLogger.progress` treats a changed `total` as a new
scale, not a step along the old one.

**2. Julia: forward the callback.**

```julia
ok = run_py("tasks/<cat>/<name>_run.py", params, task_run_dir(img._dir);
            on_log = on_log, on_progress = on_progress, on_process = on_process)
```

Omitting `on_progress` throws away every line the runner emits — `run_py` parses them and calls a
no-op, so the Python phase (usually the long one) reports nothing however carefully it counts. Pinned
by the `every run_py call forwards on_progress` testset, which balances parens rather than scanning a
line window (some `run_py` kwarg lists run to 25 lines) and exempts only two single-value metadata
reads by name.

### Zarr conventions

Two OME-ZARR layouts coexist — always detect rather than assume:

```python
im_dat, zarr_group_info = zarr_utils.open_as_zarr(params['imPath'])
# im_dat[0] is the full-res array; im_dat[1], im_dat[2], ... are downsampled. Plain zarr: read a
# frame at a time with zarr_utils.read_timepoint (CLAUDE.md → Image / OME-ZARR access)
```

Write output with:
```python
zarr_utils.create_multiscales(result_array, params['imCorrectionPath'],
                               dim_utils=dim_utils, nscales=len(im_dat))
ome_xml_utils.save_meta_in_zarr(params['imCorrectionPath'], params['imPath'],
                                 changed_shape=result_array.shape, dim_utils=dim_utils)
```

---

## 3. JSON spec

Location: `app/src/tasks/<category>/<name>.json` — served to Vue via `GET /api/tasks/definitions?category=<category>`. Never copy it to `frontend/`.

### Minimal structure

```json
{
  "task":          "myTask",
  "fun_name":      "myCategory.myTask",
  "label":         "My Task",
  "category":      "My Category",
  "group":         "Segment",
  "env":           ["local"],
  "resource_pool": "default",
  "params": []
}
```

`fun_name` is the canonical identifier — must match the `register_builtin_task!` name and the WS `funName` field.

`resource_pool` sets the default pool for this task. Pools are defined in `app/config.toml`. Standard values:

| Pool | Limit | Use for |
|------|-------|---------|
| `cpu` | 20 | general CPU compute — most tasks (the default) |
| `gpu` | 1 | the GPU — Cellpose family (raise for batch segmentation) |
| `io` | 8 | local disk IO — OME-ZARR import/convert, crop |
| `hpc` | 1 | jobs dispatched to the HPC cluster at once — no tasks yet (was `network`; `docs/todo/HPC_PLAN.md` D6) |

Limits are starting defaults only — each is adjustable live in the `PoolThrottle` popover (Task
Manager, any module page, the Chain page), so throttle whenever you need (e.g. drop `io` to 1 when
importing over a slow network share).

### `group` — the sub-heading a function sits under in the picker

```json
{ "fun_name": "tracking.correct", "category": "Track", "group": "Correct" }
```

Says what the function is **for** within its module. The module page's Function select renders each
group as an `<optgroup>` and the chain palette as a sub-heading (`utils/taskGroups.ts`
`groupTaskDefs`). Headings appear only when a module has two or more groups; a task without `group` in
a grouped module lands under **Other**. Group order is the workflow list `GROUP_ORDER` in that helper,
and unknown groups go after it, alphabetically. Reuse an existing name before inventing one. The same word
means the same thing in every module (`Measure`, `Correct`, `Correction tools`).

Not `category`: `category` is the module, and the lab-log digest groups by it. `group` is
presentational, and no backend code reads it. Design + per-module assignments:
[`docs/todo/FUNCTION_GROUPS_PLAN.md`](todo/FUNCTION_GROUPS_PLAN.md).

### `hidden` — a registered task with no module-page entry

```json
{ "fun_name": "importImages.remove", "hidden": true }
```

Keeps the task **out of the module page's function list** while leaving it fully registered: runnable
from the REPL via `run_task`, dispatchable over the WS rail, and available as a **chain node**. Use it
when a purpose-built UI now does the task's job better, but the task itself still earns its place.

The one user today is `importImages.remove` ("Remove image data"): the Manage images page's Delete modal owns
that interaction now (`docs/UI.md` → *Deleting is one modal with four scopes*), but the task is still a
legitimate chain step — correct an image, then free the original — and it is the package suite's
real-task workhorse for chain end-to-end, fault-isolation and scope tests, which is why it was hidden
rather than deleted.

**Filtered in `useTaskDefs` (the module-page path) and nowhere else, on purpose.** The chain whiteboard
and the `taskDefs` label store hit the same `/api/tasks/definitions` and must still see hidden tasks —
the whiteboard to offer the node, the label store to resolve its name for run tags. Filtering at the
route would silently take the chain capability away too, which is the opposite of the intent.

**`"retired": true`** goes beside it on a task that refuses to run and is kept only so old runs and saved
chains can be read (`retired_correction.jl`): the chain palette leaves it out (`offeredTaskDefs`).

### `comingSoon` — flag a task as not-yet-ready without hiding it

```json
{ "fun_name": "segment.someTask", "comingSoon": true, "comingSoonNote": "Coming in 0.2.1 — under test" }
```

Marks a task whose **runtime plumbing is registered and runnable from the REPL / API / chain**, but
is not ready for GUI users yet. The frontend picker greys the row and appends the note:
`Some task — Coming in 0.2.1 — under test`. `Run` is disabled for the same
reason. This is a static task-level flag (in the JSON), unlike `requires`, which is an image-shaped
gate — the task doesn't run for anyone through the picker, whatever they select.

Kept UI-only on purpose: the backend accepts REPL/API/chain calls without objection, so the task can
be tested off-GUI and the release cycle only has to flip the flag in the JSON to publish it. No Julia
or TS change needed to promote a task from coming-soon to shipped.

- `comingSoon: true` — required; the flag itself.
- `comingSoonNote` — optional short reason after the em-dash (default: `"Coming soon"`). Keep it short,
  it lands in a `<select>` option label.

Wired through `frontend/src/utils/taskGating.ts` → `taskGatingReason` short-circuits `comingSoon`
before the `requires` checks; the picker + Run button read the same predicate.

### `methodsText` — the step's sentence in a Methods report

The step as a Methods section states it, with `{param}` slots (a param KEY; inside a repeatable group
the first entry speaks for it). A string, or a list of fragments joined in order where a fragment
`{"text": …, "showIf": {…}}` is kept only when its `showIf` holds for the run's params (the form's own
evaluator), so one template covers every setting of a select:

```json
"methodsText": [
  "Drift between timepoints was estimated on {driftChannel}",
  { "showIf": { "driftEstimator": "multiLag" }, "text": " by cross-correlation between frames up to {driftMaxLag} frames apart" },
  { "showIf": { "driftEstimator": "sitkRigid" }, "text": " by rigid registration in SimpleITK" },
  "."
]
```

Values are filled from the run's params over the spec defaults and read as a reader says them
(`app/src/ai/methods_text.jl`): a number takes the unit in its label's brackets (`"Radius (µm)"` → 50 µm),
a select its option label, a channel/population/measure picker the names in words. A picker whose empty value means something (none
picked = the whole segmentation) says it in `emptyText` (`{valueName}` there is the label set the run read); without one, an empty
slot drops the sentence, also when only some of the images are empty. Write the plural —
"{n} frames" — and a value of 1 reads "1 frame". A setting
that was saved in frames (`framesKey`) is stated as those frames for the runs that hold them. Where the images disagree on a slot the report
states the spread itself. A step whose template cannot be filled falls back to a plain sentence from its
changed parameters. Write one for every task a Methods section would mention: the
`every built-in methodsText names real params` testset checks each slot and `showIf` key is a param of
the task. Add the task's `citations` with it (and a Crossref-generated line in
`app/src/ai/references.toml` for a new DOI). `docs/ANALYSIS.md` → *Methods report*.

**The text describes today's code, so say where it doesn't hold for older runs.** A run whose log lacks a param
the text reads gets the plain sentence, unless the param has an `absentDefault` (a composite's runs from before
0.2.15 logged no step defaults, so there a missing param ran at its default). A change of method that leaves the
params alone has to be in the spec: `"methodsTextFrom": "0.2.13"` beside `methodsText` gives runs from before that
release the plain sentence, `"from": "0.2.15"` on a fragment leaves out only that fragment (a fragment always has a `showIf`; `{}` = every run),
`"until": "0.2.13"` on another fragment is what those older runs say instead,
and `"from"` on a citation (`{"doi": …, "from": …, "showIf": {}}`) leaves it out of the parameter table and the report. When an earlier step wrote what the fragment
describes, add `"fromRun": "tracking.track_measures"`: the version of the run it read then counts, not its own. Name the release that
first ships the change. A run the log wrote without a version stamp (releases before 0.2.13) counts as older.

### `sweep` — run the task once per value of one param

```json
{ "fun_name": "behaviour.hmm_states", "sweep": { "output": "colName", "params": ["numStates", "postFiltering"] } }
```

Opts the task into the form's **Sweep** toggle: pick one of `params`, type values (`2, 3, 4`, a range
`2:5`, or `0.5:2:0.5`) and a name template (`{name}_{v}`), and Run sends one ordinary `task:run` per
value with that param and the output name (`output`) changed. Expanded in
`frontend/src/utils/paramSweep.ts` (`expandSweep`); no route or chain is involved, so history, delete,
QC and re-run treat each run as any other.

- `output` — the param the task writes its output under (`text` or `valueNameInput`). Opt in only
  when two runs with different names really coexist on disk — columns, sidecars **and QC** keyed by
  that name. A task with a fixed output name (`cleanupImages.*`), or one writing into its input's
  table (tracking, motifs, contacts), must not declare it. Audit: `docs/todo/PARAM_SWEEP_PLAN.md`.
- `params` — top-level (or `section`) `int`/`float`/`select` keys. A key inside a repeatable `group`
  has no single value to vary, so cellpose/coastal's per-model knobs are not sweepable yet.
- Values must be valid as typed (inside `[min, max]`, whole for `int`); names already on a selected
  image (from the output's `namespace`) are refused before anything is sent.
- `sequential: true` — the runs write into ONE shared file (columns added to the image's label-props
  table: HMM states, Detect aggregates, the three clusterings), so two at once would lose one's columns. The form then sends
  each run when the previous one has finished (`utils/sweepSequence.ts`); a cancelled run stops the
  rest, a failed one does not. Required when `output` is a plain `text` param: with no `namespace` the
  backend's duplicate-run guard sees one name for every run and refuses all but the first
  (`docs/SCHEDULER.md` → *duplicate runs are refused*). Enforced by the sweep ratchet in
  `app/test/suite/task_spec_ratchets.jl`; the label-props writers are listed in
  `python/cecelia/tests/test_sweep_label_props_sequential.py` (add a new one there). The runs go to the
  images selected at Run, however long they take. The sequence lives in the tab: a reload drops runs not
  yet sent.
- A composite serves its first step's block (`api/src/routes.jl`), so `behaviour.hmm` sweeps through
  `behaviour.hmm_states`. Pinned by the "a sweep block names params the spec has" ratchet.

### Requires — axis-shape and physical-scale gating

A task that only makes sense on a particular image shape (a timelapse for tracking, a Z-stack for
future 3D-only work), or that cannot produce meaningful numbers without a calibration, declares it
once in its JSON:

```json
"requires": { "axes": ["T"], "scale": ["xy", "t"] }
```

The absent-field default is *"applies to any image"*, so most specs leave it out — annotate only when
the task genuinely fails on a wrong-shape image. One predicate, three enforcement points:

- **Frontend picker** — `frontend/src/utils/taskGating.ts` (`taskApplies`/`taskGatingReason`) greys the
  option and blocks Run when the current selection doesn't carry the required axes; the ChainModule
  palette shows a passive axis badge (`T`, `Z`, …) on each requiring node.
- **Scheduler** — `run_task` in `app/src/tasks/scheduler.jl` raises `TaskApplicabilityError` before
  claiming a pool slot. Covers the REPL, custom modules, direct API callers.
- **Chain executor** — `app/src/tasks/chain.jl` calls `task_applies(task, img)` per-image; a
  non-applying step is marked `:skipped` (log line `SKIP [uid/node] …`) so mixed-image chains still
  run on the applicable subset. `:skipped` propagates as fault-isolation, matching upstream-failure
  behaviour.

Composite tasks **inherit** their steps' requirements: `task_requires_axes(::CompositeTask)` unions
across the composite's steps (Julia), and the definitions endpoint mirrors that union into the served
spec (`api/src/routes.jl → api_task_definitions`) so the frontend gate sees the composite's true
needs without walking steps. So an HMM composite (`states + transitions`) inherits `:T` from its
leaves — don't repeat the annotation.

The image side of the predicate is `img_axes(img)::Set{Symbol}` in `app/src/model/image.jl`, derived
from `img.meta`'s `SizeT`/`SizeZ`/`SizeC` (persisted at import from OME-XML). `TimeIncrement` is a
fallback signal for `:T` on pre-SizeT projects. `img_has_time(img)` = `:T ∈ img_axes(img)`.

#### `scale` — the calibration half

`scale` lists the physical scales the task needs the image to have RECORDED: `"xy"` (pixel size),
`"t"` (frame interval), `"z"` (voxel depth). Declared by anything computing in microns or µm/min —
every segmenter, tracking and its measures, the spatial analyses, flow training.

**Why it is a gate and not a warning.** `img_physical_sizes` falls back to `1.0` for any axis the file
does not carry, and that default is deliberately indistinguishable from a genuine 1 µm/px (see its
docstring, and `img_is_calibrated`). So an uncalibrated image does not fail — it produces numbers that
look like microns and are pixels. Nothing downstream can tell.

**A declaration is intersected with the image's own axes** (`task_missing_scale`): `scale: ["xy","t"]`
asks nothing of a static image's time step and `"z"` asks nothing of a single plane, so a task
declares what its MATHS uses rather than enumerating the 2D/3D/static/timelapse combinations. The
image side is `img_scale_axes(img)::Set{Symbol}` → `{:XY, :Z, :T}`, each present **and > 0** — a zero
is not a measurement.

**It is fixable, and the copy says so.** Unlike a missing axis, this is metadata the user can enter,
so `task_applicability_reason` names the field and points at the metadata editor, and the frontend
reason reads *"Measures in microns — set the pixel size in the image metadata"*. The same condition
surfaces per image in the image table's **Scale** column (`isBlocked` in
`frontend/src/utils/inclusion.ts`), which is sortable so the images needing attention come first.

That predicate is **derived, never stored** — deliberately not the `included` flag with a reason
written into it. `included` carries a user-authored note that an edit would destroy, a stored flag
would go stale the moment the metadata is fixed, and the row's "Include in processing" toggle would
have to lie. Exclusion is a choice; blocking is a fact about the file. They share the row's
presentation and nothing else.

**What the gate does not cover is warned, never blocked.** No task declares `"z"` (a z-stack with no
voxel depth would otherwise refuse every spatial task), and an unrecognised unit passes the gate. So
for any task declaring a `scale`, the scheduler asks `img_defaulted_scale(img, need)` which axes the
run computes with no recorded value for — a 3D image's missing or invalid z step (spatial need ⇒ z on a z-stack), a
missing interval, a unit `length_unit_um`/`time_unit_seconds` doesn't know — and, when any: writes a
`[WARN]` line to the task log at start, stamps `env.scaleDefaulted` (`{axis: {reason: "missing"|"invalid"|"unknownUnit", used}}`, `used` = the value the run computed with (`img_physical_sizes`; µm/px or min/frame — not always 1.0), via `run_scale_defaults`)
on the run-log entry at close, and banks `calibration.*_assumed` findings under
`qc/calibration.{fun}/` once the run is done (`write_defaulted_scale_qc!`; a re-run with the scale set
clears them). A task needs nothing for this beyond its `scale` declaration. Import QC
(`metadata_qc_findings`) still flags the image itself; this flags the run that used the default.

**Do not** hand-roll `img.meta["SizeT"] > 1` inside a task — reach for `task_applies` (or `img_axes`
if you truly need the axis set). Tests: `app/test/runtests.jl` → *Axis gating — img_axes +
task_applies*.

### Param types

Full reference (see CLAUDE.md for the concise table):

**`int` / `float`** — slider plus a number field when `min`+`max` are set. A typed value is clamped
into `[min, max]` (the server's bound), so off-step values like 0.32 on a 0.05 step are reachable; a
`unit` param is the exception (below):
```json
{ "key": "radius", "label": "Radius", "type": "int", "min": 0, "max": 40, "step": 1, "default": 10 }
```

**`bool`** — checkbox:
```json
{ "key": "applyGaussian", "label": "Apply Gaussian", "type": "bool", "default": true }
```

**`text`** — free-text input:
```json
{ "key": "outputName", "label": "Output name", "type": "text", "default": "result" }
```

**`filePath`** — one **existing file**: the same shape as `dirPath`, but Browse opens the shared
`FileBrowser` in `mode="file"`, filtered to the param's `extensions` (case-insensitive; omit for any
file). Still typeable, for the same reason. Validation requires an existing file, so a path typo is
named at the field rather than reaching the runner.
```json
{ "key": "csvPath", "label": "Track file", "type": "filePath", "required": true,
  "extensions": [".xml", ".csv", ".tsv"], "placeholder": "Browse for the exported file" }
```
`FileBrowser`'s `file` mode is the generalisation of its `bundle` mode (`.ccbundle`) — one predicate
for "which entries may be picked" (`isPickable` in `utils/fsPath.ts`), so a new format is a prop
rather than another branch.

**`dirExtensions`** — on a `filePath`, suffixes of a format that is a **folder** on disk, picked as one
file: an OME-Zarr store is a directory. Browse then offers such a folder as a pick instead of opening
it, and validation accepts an existing directory with that suffix. Any other folder is still
navigated into, never picked. `segment.importLabels` takes a zarr store or a TIFF this way:
```json
{ "key": "labelsPath", "type": "filePath", "extensions": [".zarr", ".tif", ".tiff"],
  "dirExtensions": [".zarr"] }
```

**`dirPath`** — a destination **folder**: a text field plus a Browse button opening the shared
`FileBrowser` in `mode="dir"` (the same picker the `.ccbundle` project export uses). Still typeable,
since pasting a remembered path beats browsing to it. `placeholder` describes what an empty value
falls back to.
```json
{ "key": "outDir", "label": "Destination", "type": "dirPath", "default": "",
  "placeholder": "Default export folder", "tip": "Folder to write into" }
```
It browses the filesystem of the machine running the **server** — for a normal local install, the
user's own machine. A native OS folder dialog is not available to us: browsers never expose real
paths, and `showDirectoryPicker()` is Chromium-only and hands back an opaque handle the Julia side
could not write to. Validation accepts empty (the consumer's default) and a folder that does not
exist yet (destinations are created on demand), and rejects an existing **file** — the one
unambiguous mistake, caught before the task does its work rather than after.

**A run Claude starts is fenced.** When the run's caller stamp says Claude (`via: claude` — a
`task:run` / `chain:run` from the autonomous MCP server, whose headers the router binds), every
`filePath` and `dirPath` value must sit inside the run's project folder or the default export folder
(`agent_path_fence`, `app/src/tasks/task/path_fence.jl`, applied by `run_task` through
`validate_params(…; path_fence)`). Anything else is refused before the run, naming the param;
symlinks and `..` are resolved first. A run started from the app or the REPL has no fence — an import
from `~/Downloads` is normal there. A new path-typed param gets the fence for free; a path hidden in a
`text` param would not, so declare paths with these two types.

**`select`** — dropdown. Use `options` array; `multiple: true` for multi-select:
```json
{
  "key": "mode", "label": "Correction mode", "type": "select", "default": "divide",
  "options": [
    { "label": "Divide",   "value": "divide" },
    { "label": "Subtract", "value": "subtract" },
    { "label": "None",     "value": "none" }
  ]
}
```

**`channelSelection`** — channel picker populated from image metadata. `multiple: true` for multi-channel.
The chips are the channels **every** selected image has (`sharedChannels`); a stored name outside
that list is neither shown nor sent — the Task Runner drops it from the run's and the preview's params,
not the form (until the picker is edited: a click commits what is on show)
(`pruneChannelSelections` in `frontend/src/tasks/paramValues.ts`; `channelRoles` keys too). A picker
whose every channel is missing is not sent empty — several tasks read `[]` as "all channels" — the
Run button is refused with "<label>: none on these images" instead. A picker cut only in part still
runs, but the Run panel shows a warn note ("Channels not on every image left out", each picker and its
dropped names on hover — `trimmed` / `trimmedChannelsNote`): with mixed panels the shared list can be
AF alone, and a run on it must not pass unnoticed.
The submitted value is a list of channel **names**; the handler resolves them with
`channel_indices(get(params, "channels", nothing), channel_names(img; value_name = value_name), …)`
— 0-based, errors by name. Both helpers are mandatory (`app/CLAUDE.md` → *Channel names → indices*) and a
suite detector fails a handler that skips them:
```json
{ "key": "driftChannel", "label": "Drift channel", "type": "channelSelection", "multiple": false, "default": [] }
```

> **It stores channel NAMES, and Python wants 0-based indices — translate with the one resolver.**
> `channel_indices(params["myChannels"], ch_names; what = "myChannels")` and its single-value sibling
> `channel_index` (both `app/src/model/image.jl`, with `ccid_channel_names(raw)` for the names). It is
> idempotent on integers, so a REPL/test/chain caller handing back a translated dict is fine, and an
> **unmatched name raises** naming the available channels.
>
> Do NOT hand-roll `findfirst(==(String(ch)), ch_names)`. Six handlers did, and drifted into three
> behaviours that were each silently wrong: an already-resolved index crashed four of them
> (`String(::Int64)`), an unmatched name was dropped by five (so a stale saved param quietly segmented
> on the wrong channels, or corrected against a denominator missing a term), and `drift_correct` fell
> back to **index 0** — registering a whole timelapse against SHG at 99.5% zeros. The `no seventh copy`
> detector in the `one resolver turns channel names into indices` testset fails on a new one. The Python
> counterpart is `script_utils.channel_indices`, which catches the mirror-image failure: a *name*
> arriving where an index was due, meaning this translation never ran.

**`valueNameSelection`** — picks from registered image versions. `"field"` names which list:

| `field` | Lists | Use when the task |
|---|---|---|
| omitted | image versions (`img.filepaths`) | takes an image |
| `"labels"` | value names with **mask pixels** (`img.labels`) | reads or writes the mask |
| `"labelPropsNames"` | value names with a **measurement table** (`img.labelPropsNames`) | reads or writes the `.h5ad` and nothing else |
| `"spatialGraphs"` | neighbour graphs by run suffix | takes a graph |

```json
{ "key": "valueName", "label": "Segmentation", "type": "valueNameSelection", "field": "labels", "default": "default" }
{ "key": "valueName", "label": "Tracks",       "type": "valueNameSelection", "field": "labelPropsNames", "default": "default" }
```

**`labels` and `labelPropsNames` are two independent registries, and picking the wrong one loses
data silently.** `labels` is written when a mask is produced; `label_props` when a table is. A
directly-imported track set registers only the second — there are no mask pixels to register — and a
freshly segmented image only the first, until it is measured. Five specs gated a track-consuming
picker on `labels`, so tracks imported by `ccia-importTracks` simply did not appear in
`tracking.track_measures`, `tracking.correct` or the plugin's own measure task, with nothing saying
why. Ratcheted both ways: a param whose label calls itself a *segmentation* must read `labels`, and a
task that never touches a mask must not.

**`valueNameInput`** — the INPUT-side twin's opposite: the name this task **writes under**. Free text
with the names already in that namespace offered (an `<input>` + native `<datalist>`), so re-running
onto an existing output is a pick and naming a new one is still just typing. Declare the **namespace**,
not the field — the field the suggestions come from follows from it, so a spec never states it twice:
```json
{ "key": "outputValueName", "label": "Name", "type": "valueNameInput", "namespace": "labels", "default": "default" }
```

Namespaces: `filepaths`, `labels`, `spatialGraphs`, `tracks`, `branches`, `clusters`, `regions`,
`stats`, `rois`, `models`, `obsCols`. Where the suggestions come from depends on the namespace's **scope**,
which is not uniform:

| scope | namespaces | source |
|---|---|---|
| per image | `filepaths`, `labels`, `spatialGraphs`, `stats`, `rois` | the image payload (`consumerField` names the field) |
| per (image, value_name) | `clusters`, `regions` | the payload, for the ACTIVE segmentation — a clustering belongs to a segmentation, not an image |
| **global** | `models` | injected spec `options` (`_inject_dynamic_options!`), because the model vault is not a property of any image |
| not wired | `tracks`, `branches`, `obsCols` | renders as a plain input — no suggestions, everything else still works |

`obsCols` is deliberately not wired: listing obs columns means opening the `.h5ad` on every form
render, for the two least-used tasks. See `docs/TODO.md` → *Value-name input — the one namespace left
out*.

> **Use it for every param that names an output, whatever the key is called.** Eleven params across
> six spellings do (`outputValueName`, `valueNameSuffix`, `graphSuffix`, `statsSuffix`, `colName`,
> `modelName`) — the keys stay, because they name five genuinely different storage shapes and one
> shared name would make the handlers lie. The `namespace` is what makes them one concept, and it is
> what `utils/taskOutput.taskOutput` reads to answer "what does this task write" for the chain
> whiteboard, the preview layer stem and the param suggestions — **one rule, three callers**. Adding a
> fourth place that sniffs for a particular key is the bug this replaced.

**`outputRegistry`** — on a label-writer's `valueNameInput`, the `ccid.json` registry the name lands in
when it is not `labels`: `segment.branching` writes `"outputRegistry": "branch_labels"`. The run's
taken-name guard (`output_registry`, `app/src/tasks/task/spec_leaves.jl` → `assert_labels_free`, `app/src/segmentation.jl`) and the form's
"Exists — use …" hint (`labelsTakenAdvisory`) both read it, so they check the same registry.

Unlike `text`, the value is validated (`app/src/tasks/task.jl`): non-empty, no path separator. It
becomes a filename stem, a dict key or a column suffix, so `a/b` would silently write elsewhere. Dots
are allowed — real names use them (`flow.cyto`).

**`chipSelect`** — multi-pick from a fixed set, rendered as `ChipSelect` chips rather than a
dropdown or a comma-separated text field. `options` plus a **list** `default`; `validate_params`
checks each element against `options`, exactly as it does for `select`.

```json
{ "key": "temporalScales", "label": "Temporal scales", "type": "chipSelect",
  "default": ["1", "2", "4", "8"],
  "options": [{ "label": "1", "value": "1" }, { "label": "2", "value": "2" }] }
```

Reach for it whenever a param is "some of these", instead of asking the user to type a delimited
list — a text field there is a parse error waiting to happen, and the values usually reach a runner
that fails much later and much less clearly.

**`channelRoles`** — one ROLE per channel of the selected images, `{ channelName: role }`, drawn as
one row per channel with a segmented `ChipSelect` (`—` plus the spec's `options`). Reach for it
instead of several `channelSelection` lists when each channel plays exactly one part: separate lists
let one channel sit in all of them, and nothing on screen says which wins. `validate_params` checks
each role against `options` (`""` = unused); the task's translator resolves the names. `exclude`
names a sibling `channelSelection` whose channels get no row. Inside a repeatable group it works per
entry — a group entry's params see that entry's values (`showIf`, figures, `exclude`) on both sides.
Value helpers: `frontend/src/utils/channelRoles.ts`. Used by AF correction: per channel to correct,
each other channel `competing` / `af` / unused.

```json
{ "key": "channelRoles", "label": "Other channels", "type": "channelRoles", "exclude": "targetChannel",
  "default": {}, "options": [{ "label": "Competes", "value": "competing" }, { "label": "AF", "value": "af" }] }
```

**`imagePicker`** — a spatial selection AUTHORED on the image. Instead of eight int fields, the row
shows a summary + a **Draw…** button that opens the **viewer window** on `context.images[0]`, at the
version the task reads, in crop mode: the viewer's preview box (`utils/viewer/previewBox.ts`, no size
budget, optional **Square**) draws the XY area and `ViewerCropBar` adds the z/t ranges and Use /
Cancel. The two windows talk through `viewerStore.cropPick` (`utils/viewer/cropPick.ts`): the form
writes a request, the viewer answers with the task's box on Use, the form clears it. The
`geometry` field says what to draw:

| `geometry` | Value shape | Use |
|---|---|---|
| `box3d` | `{ x0, x1, y0, y1, z0, z1, t0, t1 }` — half-open pixels; `z0/z1/t0/t1 = -1` keep the whole axis | `editImages.cropImage` |

```json
{ "key": "cropBox", "label": "Crop area", "type": "imagePicker",
  "geometry": "box3d", "required": true, "default": null,
  "tip": "Draw the region to keep; z/t unset = keep whole axis" }
```

Preview version comes from the sibling `valueNameSelection` — the widget draws over the same version
the task will read. The task runs against every selected image; the preview is `context.images[0]`
and the same value applies to all of them. Reach for this whenever a task consumes a spatial region
of an image; a follow-up geometry (`box2d`, `point2d`, `line2d`, `polygon2d`) is a matter of
a new viewer mode beside the box. Handler reads the value as a nested dict — coerce JSON3 keys
with `pairs(box)` before unpacking.

**`imageSelection`** — one image of the open project, by uid; `""` = none. A plain select listing
`Set / image` for every image the frontend has loaded (`ParamRenderer.vue`). The validator treats it as a
string, and the handler resolves it with `init_object(img_project_uid(img), uid)`. Use it when a task
names ANOTHER image than the one it runs on — today `gate.manual_gate`'s `copyFrom` exemplar.

**`setSelection`** — one set of the open project, by uid; `""` = the source image's own set (shown as
*Same set*). Validated as a string; the handler resolves it against `proj._sets` and fails the run on
an unknown uid. Use it when a task makes a NEW image and the user may want it elsewhere — today
`editImages.cropImage`'s `toSetUid`.

### Which picker — decide this before writing the param

Every picker below already documents *how it works*. This table is the question that comes first:
**what does the task consume?** Getting it wrong is not a cosmetic slip — a `valueNameSelection`
labelled "Segmentation" on a task that measures tracks was both the wrong control and the wrong word,
and it shipped in an example plugin.

| The task consumes | Use | Why |
|---|---|---|
| an image / a version of one | `valueNameSelection`, `field` omitted | |
| a segmentation's **mask pixels** | `valueNameSelection`, `field: "labels"` | `labels` is the mask registry |
| one **whole measured set**, tracked or not (a producer/maintainer of measures) | `valueNameSelection`, `field: "labelPropsNames"` | the whole set, not a subset of it — `tracking.track_measures`, `tracking.correct` |
| **cells of chosen gates** | `popSelection`, `accepts: ["live"]` | `tracking.bayesian_tracking`, `segment.branching` (single mode) |
| **tracks** — anything measured or modelled *along* a track | `popSelection`, `accepts: ["track", "trackclust"]` + `pop_df_multi` | `behaviour.hmm_states`, `behaviour.hmm_transitions`, `behaviour.motif_discovery`, `clustTracks.cluster`, `trackTools.cumulativeChange` |
| any population, resolved to cells | `popSelection`, `accepts: [...]` + `pop_df_multi` | spatial analysis, clustering |

**"On tracks" means a track population, not a segmentation.** The whole set is available as the
derived `/_tracked` pop (`track_id > 0`), which the picker offers at the root whenever tracking was
run **ungated** — including every directly imported track set — so choosing the pop picker does not
cost you the "just measure everything" case. And do not add a `valueName` dropdown beside it: see
*Derive the segmentation from the pops* below.

**`popSelection`** — two modes.

- **Single** (default): a dropdown of populations for the selected image + sibling `valueName`, plus `"NONE (whole segmentation)"`. The widget fetches `GET /api/gating/pop-tree` for ONE pop tree, flattens the tree to paths, and emits one path (or `"NONE"`). The map is the param's **single** `accepts` token (`live`/`flow` → the flow gates; `singlePopType` in `frontend/src/utils/popGroups.ts`), so a single picker declares exactly one token — test-pinned (`task_spec_ratchets.jl` → *popSelection params declare accepts*). Used by `segment.branching`.
- **Across segmentations** (`"multiple": true` or `"acrossSegmentations": true`): a chip multi-select listing populations from **every** segmentation, each value **prefixed with its value_name** (`"A/_tracked"`, `"B/qc"`, `"C/qc/_tracked"`, …). Source is `GET /api/plots/populations` (the same cross-segmentation picker the summary canvas uses), which injects the **derived `/_tracked`** pop (`track_id > 0`, not stored in a gating file) alongside the stored gates — the flat pop tree endpoint would miss it. The value is a `string[]`. The Julia handler passes these straight to `pop_df(imgs, uids, pop_type, pops)`, whose **prefix syntax** (`"A/qc"` → value_name `A`, path `/qc`) pools cells across segmentations into one frame tagged with `value_name`. This is how `behaviour.hmm_*` fit tracked `A`, `B`, `C` from every image in one run — there is **no separate `valueName` param**; the segmentations are exactly those named by the pops.

**`popScope` — legacy; declare `accepts` instead.** Every built-in now declares `accepts`; `popScope` stays honoured (a shim over `accepts`: `_scope_accepts` in `gating/popmanager/allow_list.jl`) so user custom modules written against it keep rendering, and the UMAP view still asks for it. Its flaw is that it claims a fixed set whatever the task reads — three built-ins advertised types their Julia never resolved. Instead of hand-rolling a raw `popType` (+ `includeRoot`) per module, a `popSelection` param declares **`"popScope": "cells"`** or **`"popScope": "tracks"`** — the Julia parity of the old R `isTrack` attribute + `tracksOnly` flag. The backend (`population_scope_groups` in `population_manager.jl`, package-side + tested) resolves the scope across **multiple sources** and cell-vs-track filters the result:
- **`"cells"`** → flow gates (`/qc`, …) + cell clusters (`clust`) + an **existence-checked all-cells root** (`"<seg> · all"`). Drops the derived `/_tracked` sets.
- **`"tracks"`** → the derived tracked sets (root `/_tracked` — only when the segmentation has **ungated** tracks — and per-gate `/qc/_tracked`) + per-track gates (`track`) + track clusters (`trackclust`). Drops plain cell gates like `/qc`, so a picker never offers a non-track population, and never fabricates an "all" root that has no tracks.

Cluster pops are included by default; set **`"includeClusters": false`** to omit `clust`/`trackclust`. `popScope` is preferred over the raw `popType`/`includeRoot` knobs (still honoured when `popScope` is absent, e.g. the summary-canvas picker). Membership is **not** resolved in the widget — the Julia handler resolves label IDs via the gating engine.

**`accepts` — the explicit pop_type allow-list (supersedes `popScope`).** A `popSelection` declares **`"accepts": [...]`** — the exact pop_types the function **resolves** (check the task's read, not the intent), any of `live`/`flow` (cell gates), `clust` (cell clusters), `region` (spatial regions), `track` (per-track gates + the derived `_tracked` sets), `trackclust` (track clusters). This is the general form: it can offer **cells AND tracks in one picker** (`popScope` can't). A function that operates on cells but should accept *any* population — spatial analysis, region/cell clustering — declares **all** of them:
```json
{ "key": "pops", "label": "Populations", "type": "popSelection", "accepts": ["live", "clust", "region", "track", "trackclust"], "multiple": true, "default": [] }
```
Track-grained pops (`track`/`trackclust`/`_tracked`) selected into a **cell** function expand to their member cells. Because the selected value carries only the path (not its type), a consumer of a mixed-`accepts` picker MUST resolve membership with **`pop_df_multi`** (`population_manager.jl`) — it discovers each pop's type (`resolve_pop_type`), calls `pop_df` per type at `granularity=:cell`, and stacks/dedups. Do **not** hand-roll a single `get(params,"popType","flow")` default: that was the bug that hid tracked cells and returned empty for region/cluster pops. Annotation tasks that write `<ns>.cell.*` columns derive the namespace with **`pop_namespace`** (tracked source → `live`, else `flow`).

**Derive the segmentation from the pops — don't add a `valueNameSelection` dropdown.** A single-segmentation task should NOT pair a `popSelection` with a separate "Segmentation" dropdown: each picker value is already value_name-prefixed (`"B/qc"`, all-cells root `"B/"`), so the segmentation is implied by the pick. Resolve it with **`pops_value_name(pops)`** (`population_manager.jl`) — it drives which cells are read *and* where output/annotation is written. A separate dropdown is redundant and a footgun (pick a pop from segmentation B while the dropdown says A → the run silently resolves to zero cells). The spatial-analysis tasks all do this; `acrossSegmentations:false` keeps a picker to one segmentation. The all-cells "whole segmentation" case is the picker's per-segmentation `"all"` root (`"B/"`), which `population_accept_groups` always offers when `live` is accepted — no `includeRoot` flag needed.

Current users: `behaviour.hmm_states` / `behaviour.hmm_transitions` / `behaviour.motif_discovery` (`:cell`) and `clustTracks.cluster` (`:track`) → `accepts:["track","trackclust"]`, read through `pop_df_multi` so a per-track gate or track cluster resolves beside the `_tracked` sets; `tracking.bayesian_tracking` → `accepts:["live"]` (across segmentations; each picked pop is tracked on its own under its flow pop's uid, so only flow gates — tracked pops would be nonsensical. The exception to *derive the segmentation from the pops*: it keeps its Segmentation dropdown because it writes into that segmentation and the track + measures composite shares it, and refuses a pop from another segmentation); `segment.branching` → `accepts:["live"]` (single mode; its resolver is wider, but the picker lists one map); all spatial-analysis functions + `clustPops.cluster` / `clustRegions.cluster` → `accepts:["live","clust","region","track","trackclust"]` (any population, resolved to cells via `pop_df_multi`). A built-in popSelection without `accepts` (or with `popScope`/`popType`) fails `task_spec_ratchets.jl`.

**`labelPropsColsSelection`** — multi-select chip list of per-cell measure columns. Fetches `GET /api/gating/channels` for the segmentation of the **first selected population** (pops carry their value_name as a prefix; falls back to a sibling `valueName`, then the image's first segmentation). Renders the `measureGroups` headings (Morphology, Channels, … *Behaviour*, *Contacts & distances* — see `allObs` below); the var feature columns are shown with **intensity columns shown by channel name** (`mean_intensity_0` → `channelNames[0]`, `nuc_mean_intensity_0` → `nuc_<name>`, mirroring Julia `_channel_label`) plus shape columns. Structural columns (`label`, `track_id`, lineage, `pop`, `value_name`) are excluded. The stored value of an **intensity column is its channel name** (`CD4`, `nuc_CD4` — `channelColumnName`, `utils/channelNames.ts`), resolved to each image's own column by the task (`pooled_channel_columns`); every other column is stored as its column name. A selection saved as raw `mean_intensity_N` migrates to names when the form loads (`docs/todo/CHANNEL_NAMES_PLAN.md`). Optional `"trimPrefix"` collapses to one flat group filtered to that prefix with the label trimmed — e.g. the standalone transitions state picker offers only `live.cell.hmm.state.*` shown as their bare suffix. Used by `behaviour.hmm_states` (`modelMeasurements`) and `behaviour.hmm_transitions` (`hmmStates`):
```json
{ "key": "modelMeasurements", "label": "Properties", "type": "labelPropsColsSelection", "multiple": true, "default": ["live.cell.speed", "live.cell.angle"] }
```

**`allObs`** — on a `labelPropsColsSelection`, the default offers the behaviour obs (`live.*`) and the
contacts & distances (`…contact#…`, `…min_distance#…`, tracked or not — `isDefaultObsMeasure`, chosen by
measure kind, not the `live.`/`flow.` prefix); `"allObs": true` offers EVERY obs measure, clusters,
regions and the rest too. For a task that can rank or weight by any measure (`spatialAnalysis.roiDiscovery` → *Rank by*); a model-fitting
picker keeps the default, where an id-like obs column would be a feature nobody meant.

**`motionDimsSelection`** — `auto | 2D | 3D` selector for whether track/behaviour measures are computed in-plane or in full 3D (used by `tracking.track_measures`). In `auto` it calls `GET /api/tracking/motion-dims` for the selected image + sibling `valueName` (server-side detector, cached by h5ad mtime) and shows the recommendation **+ a warning before Run** (e.g. "Auto → 2D — z reads as jitter…"), with override to 2D/3D. Value sent: `"auto"`/`"2D"`/`"3D"`; the handler resolves `auto` via `detect_motion_dims`. See `docs/TRACKING.md` → *Motion dimensionality*.
```json
{ "key": "dims", "label": "Motion dimensions", "type": "motionDimsSelection", "default": "auto" }
```

**`section`** — collapsible group of params, not repeatable. Use for Advanced / Filters sub-panels:
```json
{
  "key": "advanced", "label": "Advanced", "type": "section", "collapsed": true,
  "params": [
    { "key": "sigma", "label": "Sigma", "type": "float", "min": 0, "max": 5, "step": 0.1, "default": 1.0 }
  ]
}
```
A section whose every child is ruled out (`showIf`, `hidden`, `requires.axes` — nested sections
included) is not drawn: no empty collapsible. One rule, `paramApplies` in `frontend/src/tasks/paramValues.ts`.

### Fields any param may carry

The types above answer *what control is drawn*. These answer *when* and *how*, and apply to every
type — including `section` and `group`, where they hide the whole box.

**`showIf` — this param only applies under another param's value.** Declared in the spec, beside the
param it is about. Keys are AND-ed; a list within one key is OR-ed:

```json
{ "key": "maxDistance", "label": "Match distance (px)", "type": "float", "showIf": { "mode": "attach" } }
{ "key": "sigma",       "label": "Sigma",  "type": "float", "showIf": { "method": ["gaussian", "bilateral"] } }
```

Four operator forms read the value rather than matching it: `{ "csvPath": { "notEndsWith": ".xml" } }`
(also `endsWith`) for a path's extension, and `{ "correctChannels": { "minItems": 2 } }` for a
multi-select holding at least n entries (`maxItems` for at most n: `{ "groupBy": { "maxItems": 0 } }`
is "nothing selected") — add `"equals": v` to count only entries equal to v, of a
list or of a map's values (AF correction's "different cell types" is
`{ "channelRoles": { "minItems": 1, "equals": "competing" } }`: it only means something when
something competes), and `{ "sigma": { "above": 0 } }` for a number that is switched on, and
`{ "model": { "notIn": ["cyto2", "cyto3"] } }` for any value but the listed ones. An operator neither side implements satisfies nothing.

Comparison is on the **string** form: a spec is JSON and a control's value is whatever the widget
emits, so `"1"` in a spec matches the number `1` a slider produced. Without that the same condition
would work behind a `select` and silently fail behind an `int`.

An **absent** value falls back to the referenced param's **spec default**, and only then satisfies
nothing. In the form that changes nothing — `buildParamValues` seeds the bag from the defaults before
anything renders, so the key is always present.

It matters for the two callers that validate RAW params: chain-node validation and a composite's
sub-step validation. Without the fallback `validate_params` saw `nothing` for the mode key, ruled the
conditional param out, and skipped its validation **entirely** — not the required-check, all of it. A
run was still safe (`run_task` applies `_apply_spec_defaults` first), so what was lost is the
pre-flight check — the one that exists to reject a typo before a long job rather than after it
(`_spec_defaults`, `app/src/tasks/task.jl`).

The suite's per-param sweep SATISFIES a `showIf` before probing the param it guards, for the same
reason: otherwise a conditional param is never reached and reads as one with no constraints.

A `showIf` naming a key no param declares can never be satisfied, so the control is hidden forever
with no error. The suite rejects that (`showIf conditions name a param that exists`).

**`formerKeys` — the keys a param was stored under before a rename.** Saved funParams and saved
chains keep the old key forever, so renaming a `key` silently resets every saved setting to the default
(it happened to `divisionChannels` → `competingChannels`). List the old key and both sides read it when
the new one is absent: the form (`savedValueFor` in `paramValues.ts`) and every run
(`_apply_spec_defaults`). Only the new key is written from then on.

```json
{ "key": "createUmap", "formerKeys": ["mergeUmap"], "label": "Calculate UMAP", "type": "bool", "default": true }
```

**`oneOff` — a value that belongs to one run.** A correction's edit list (`trackOps`) names
tracks by id, so an earlier run's list would edit whatever holds those ids now. Set
`"oneOff": true` and the form never fills the param from an earlier run, another image's settings or a
vault (`withoutOneOff` in `paramValues.ts`), and empties it once the run is sent (`afterSubmit`). Typed
but not run, it survives navigation like any edit. The run log still records it, and chain from history
leaves the task out (`_has_one_off`). Top-level params only.

**`absentDefault` — what a run logged before the param existed ran with.** When a new param's
`default` changes behaviour (the old behaviour is now one option, not the default), a past run's
logged params lack the key, and reading them against the spec default misdescribes it: the Methods
text, the parameter table and chain-from-history would all say it ran the new behaviour. Set
`absentDefault` to the option that matches the old behaviour; `run_params_as_ran(fn, params)`
(`tasks/task/spec_leaves.jl`) fills it for a logged run without the key — the Methods text, a chain
run's node table and RO-Crate (`node_params`), a replay's drift log (`_log_replay_drift`),
`_history_rows` (parameter table, chain-from-history), the observer's task history
(`/api/tasks/history`), an image's `runLog` (`_enriched_run_log`, the agent's image info), the claim checks (`claim_preprocessing`, `_claim_params_for`) and the form's
restore by output name (`read_module_fun_params_by_name`, `run_log_params_for_output`) read through it.
A banked `funParamsByName` blob is stamped at banking with the default the run got for each such param
the caller left out (`fun_params_to_bank`: an agent's `task:run` may send only some params); a blob
that still lacks one (banked before) takes the value from the name's finished run in the run log (a
set's record: its images' logs), else the `absentDefault` (`_banked_as_ran`). A run logged with no params stays unknown; a chain
template's node params and a "Queue after" node (not stamped with defaults) are never filled. The flat
last-run blob (`funParams`, the form's starting point for a name with nothing to restore) is returned
as stored.
A repeatable group's child may carry one too: `run_params_as_ran` fills it in every entry (a banked form record: top-level only).

```json
{ "key": "cellRegion", "type": "select", "default": "blended", "absentDefault": "nearest", … }
```

**`labelUnit` — relabel a chipSelect's options with a physical quantity read off the SELECTED
IMAGES.** Frontend-only, and it changes the label while leaving the `value` untouched, so the
submitted params and `validate_params`' option check are unaffected.

```json
{ "key": "temporalScales", "type": "chipSelect", "labelUnit": "frameDuration",
  "default": ["1", "2", "4", "8"] }
```

One value today: `frameDuration` reads each option as a frame LAG and appends what it spans at the
finest frame interval among the selected images — `"4"` → `"4 · 60s"`. It exists because a frame lag
is not a displacement until you know the interval: the same chips are 5–40 s on one movie and
15–120 s on another, and `opticalFlow.train` has a mode where those SECONDS are what defines the
model. With no interval to read, the label is left exactly as the spec wrote it — a chip reading
`4 · 4s` off a defaulted 1.0 would be a measurement nobody made.

Reach for it instead of a second control holding the same information in other units. The pair it
replaced was a chipSelect of lags and a free-text box of seconds, `showIf`-switched — two ways to say
one thing, and the text box could express a span that was not a whole number of frames and so got
silently rounded. Arithmetic + rule in `frontend/src/utils/frameDuration.ts`; the accompanying
readout ("15s, 30s, 60s, 120s at 15s/frame") is a `paramAdvisors.ts` entry, not more label.

**`hidden` — the SERVER ruled this param out.** Set by `_inject_dynamic_options!`, never authored in
a spec file (a spec-file `hidden: true` is just a param nobody can set — delete it instead).

**Which of the two to reach for is one question: is the form enough?**

| The condition | Where it goes |
|---|---|
| "applies only when `mode` is `attach`" | `showIf` — the form knows |
| "the file you picked is an XML export, which has no columns" | a server hook setting `hidden` — needs to READ the file |
| "this image has no second channel" | a server hook — needs the image |

Keep that line. Anything decidable from the form belongs in the JSON, so a **plugin author never
writes Julia to make a field disappear** — they ship a spec and a task `.jl`, and the spec is the
half they can reason about. `_inject_dynamic_options!` must **assign** `hidden`, not only set it: the
spec is resolved once against an empty form and again on every `triggersOptions` edit, so a hook that
only ever sets `true` can never take a flag back.

**`variant`** — `"chips"` on a `select` renders the same closed set as a segmented `ChipSelect`
instead of a dropdown. Same type, same validation; only the rendering differs. For a short closed set
every choice shows at once, where a dropdown hides all but one and makes a binary look like a list
that might be long. Keep the labels short — the row label already carries the question:

```json
{ "key": "frameBase", "label": "First frame is", "type": "select", "variant": "chips",
  "default": "1", "options": [{ "value": "0", "label": "0" }, { "value": "1", "label": "1" }] }
```

`"chips"` on a `text` types a list of words the user invents as chips (`ChipInput`: Enter or a comma
adds one, × removes it). The value is still ONE comma-separated string, so the task parses it as
before (split on commas, trim, drop empties and repeats — `utils/chipInput.ts` mirrors that); `max`
caps the count. Use it when the field is a vocabulary, like Find ROIs' review labels:

```json
{ "key": "reviewLabels", "label": "Review labels", "type": "text", "variant": "chips", "max": 12,
  "default": "of interest, artefact, unsure", "tip": "The answers you select per ROI, …" }
```

**`optionsFrom`** — fill a picker's `options` from a named runtime source, instead of writing a Julia
hook to walk the spec and do it by hand:

```json
{ "key": "model", "type": "select", "optionsFrom": "cellposeModels" }
```

Registered sources live in `_OPTION_SOURCES` (`app/src/tasks/task.jl`): `cellposeModels`,
`coastalModels`, `flowModels`. Vault options are **appended** to any literal `options` the spec
already declares — which is how coastal keeps `None` first and selectable, so a vault that is empty
until you train something is a legible choice rather than a select that rejects its own default.

`cellposeModels` options also carry `backend` (the pixi env the model runs in), which the preview's
model comparison filters by; a source may add such fields and they reach the form unchanged.

Resolved for every task before the dispatch hook, so no `_needs_dynamic_options` overload is needed.
An unregistered name is warned about once and leaves the declared options alone, rather than emptying
the picker.

**`defaultFrom`** — the other half of the picker: a `default` that comes from a SETTING rather than a
literal in the spec.

```json
{ "key": "ngffVersion", "type": "select", "defaultFrom": "zarr.ngffVersion" }
```

Registered sources are in `_DEFAULT_SOURCES`. This is not cosmetic: the import form carried a literal
`"0.4"` while a comment claimed it pre-filled from `store_layout()`. It did not — and since the GUI
submits every declared param, choosing zarr v3 in Settings and importing from the form silently
produced a v2 store. A source that is unregistered or throws leaves the spec's own `default` alone.

**`triggersOptions: true`** — editing this param re-resolves the whole task's options against the
current form (debounced at the sink). For a param whose value other params' options derive from: an
importer's file path, whose columns become the mapping fields' suggestions. Options obtained this way
are **suggestions only** — validation never depends on the form, so a field fed this way must stay
valid on its own.

**`tip`** — required on every param; one line, under 90 characters. Ratcheted.

**`tips` — image-dependent variants of `tip`.** An array of `{ text, requires? }`; the renderer picks
the first entry whose `requires` is satisfied by the selected images, else nothing (no info icon).
Use this instead of a Vue computed switching strings — same declarative shape as `requires`. If no
entry omits `requires`, a non-matching image gets no tip, which is the point on a param whose only
tip is temporal:

```json
{ "key": "valueName", "label": "Image to smooth", "type": "valueNameSelection",
  "tips": [
    { "text": "Use a drift-corrected version — frames must be aligned", "requires": { "axes": ["T"] } }
  ]}
```

Exactly one of `tip` / `tips` per param.

**`requires` — this param only applies when the IMAGE carries the axes it names.** The image-side
twin of `showIf`. Same shape as the task-level `requires` (see *Requires — axis-shape …* above), but
scoped to a single param: the picker hides it on an image without the axes, and the effective run
drops it (`_apply_param_requires` in `app/src/tasks/task.jl`), so the handler's `get(params, key,
default)` returns the "off" default. Reach for it when a task's math applies to any image but a
subset of controls is axis-specific — the smoothing task's spatial sigma applies to a still, its
temporal window does not. Gating the whole task on `TaskDef.requires` would refuse a run that works:

```json
{ "key": "temporalFrames", "label": "Temporal window (frames)", "type": "int", "default": 3,
  "requires": { "axes": ["T"] } }
```

Same rule as `showIf`: a param the image has ruled out is **not** required. Set-scope tasks
intersect across the whole vector — any image missing the axis drops the param for the run.

**`required`** / **`requiredMessage`** — the run is refused if the value is missing OR an empty
collection, both server-side (`validate_params`, so it holds for a chain and the REPL) and on the Run
button, which shows the reason instead of `Run on N images`.

`requiredMessage` is the sentence to show. Prefer it: `Required param 'basisPops' is missing` is a
wire key, not something a user can act on, and the nine tasks that hand-rolled this check as a
post-run log line were already saying the useful thing —

```json
{ "key": "basisPops", "label": "Populations", "type": "popSelection",
  "required": true, "requiredMessage": "Select at least 2 populations" }
```

A param `showIf` has ruled out is **not** required, on both sides. Otherwise the two combine into a
form that cannot be submitted and shows nothing explaining why.

A required param's `default` is unusable by definition — that is what required means — so it is
exempt from the suite's "the spec's own defaults satisfy the spec" check.

**Overloading `validate_params` for one task** (the spec cannot express a cross-param rule — see
`TrackCorrect`, `TrainFlowModel`): declare it `(task::YourTask, params::Dict{String,Any}; kwargs...)`
and forward `kwargs...` through the `invoke`. Keywords do not take part in Julia dispatch, so a
keyword-**less** overload is skipped — silently, no error — the moment a caller passes one, and the
call lands on the generic `::CciaTask` method instead. Callers do pass them (`extra_options` from
chain template validation, `in_composite` from a composite), so without `kwargs...` your check simply
never runs on those paths. Test-enforced: every method of `validate_params` must accept keywords.

**`multiple`** — on a picker type (`select`, `channelSelection`, `popSelection`,
`labelPropsColsSelection`), the value becomes an ARRAY and the widget multi-picks.

**`step`** — slider granularity for `int` / `float`, alongside `min` and `max`.

**`unit`** — *Length params (`unit`)*: `"um"` (a length) or `"um2"` (an area) on an `int` / `float`
whose label says `(µm)` / `(µm²)` (ratchet: *a length param declares its unit*). Its `min`/`max`/`step`
are then the slider span at ×1 — the pixel size the defaults were tuned at (`UM_REFERENCE_PX`, 0.3 µm,
intravital 2P) — not bounds:

- **Slider** — `frontend/src/tasks/umRange.ts`: the span × a factor (× factor² for an area), the step
  rounded to 1-2-5. The factor is **auto** from the finest calibrated pixel size among the selected
  images (`px / 0.3` → the nearest of 1, 0.5, 0.2, 0.1 …; never above 1, so coarse data keeps the spec
  span), or one the user picks in the *µm ×…* select by the Parameters heading (kept per project in
  `profileStorage`). SIM at 0.041 µm/px → ×0.1: `windowSize` 5–500 becomes 0.5–50 µm in 0.1 steps.
  The chain editor uses auto.
- **Typed value** — the number field beside the slider keeps any non-negative value, past the span
  too; the slider just sits at its end.
- **Server** — `_validate_range` / `_clamp_to_range` (`tasks/task/validate.jl`) check only the sign:
  ≥ 0, or > 0 when the spec's floor is above 0. The frontend `clampToSpec` mirrors it.
- **Default** — scaled with the slider (`scaledDefault` in umRange.ts; Julia twin `_scaled_default`,
  `tasks/task/um_scale.jl`): × factor (× factor² for an area), on the scaled step, never rounded to 0
  from a positive default. Only a value nothing set: the form fills it (`buildParamValues`, a group's
  default entries and a new entry too), and moves it when the factor changes while it is still the
  filled value (`rescaleUmDefaults`); a draft leaves such values out (`draftValues`) so its restore
  scales them anew. A new chain node stores no image-dependent default (`topLevelDefaults`), its
  form shows the scaled one (`scaledParamDefault`), and an edit of a group entry leaves the shown,
  never-stored µm values out again (`withoutEntryUmDefaults`) — the server fills a stored entry's
  missing µm sub-param per image (`_fill_entry_defaults`; its other missing sub-params from the spec, so
  the Python runners read entry keys without literal fallbacks); a value the node already stored stays.
  A position seed (`entryDefaults`) keeps the editor's scale. A run that omits the key — REPL, MCP, a chain — fills it at the image's own factor in
  `resolve_run_params` (a set run: the finest image). A saved run's, a draft's or a chain node's
  value the user set is never rescaled. A composite fills its steps' µm params the same way
  (`_apply_spec_defaults(::CompositeTask)`; other omitted keys stay the step handler's). **A chain saved
  before µm defaults scaled** carries no `umScaled` stamp (`CHAIN_UM_STAMP`, chain/persistence.jl):
  its omitted µm values are filled at ×1 when it is read (`legacy_um_params`), so it runs as it always
  did, and its editor shows ×1. Every chain written since is stamped; a whiteboard re-save keeps the
  file's stamp. A `(µm)` number field at its scaled default says so on hover. Both twins
  are pinned to `app/test/golden/um_scaled_defaults.json`.
- **Served** — `/api/tasks/definitions` with `projectUid` + `imageUids` (or `setUid`) serves the specs
  with these defaults at those images' factor (`scale_spec_defaults!`, um_scale.jl) and stamps
  `umScale` on each spec holding a `unit` param; the MCP `get_module_params` passes its images there
  and says per task (`umDefaults`) whether it shows scaled or per-µm reference defaults.
- **History** — a run logs its params as resolved, so an omitted µm param is logged at its image's
  scaled default. The Methods parameter table compares each image's run against the defaults at that
  image's factor (`_history_param_defaults(fn; um_scale)`, chain/history_params.jl), so an untouched
  value doesn't count as changed. *Chain from history* drops a µm value still at that default,
  including a group entry's µm values when all of them are at its key's scaled start
  (`_history_without_um_defaults`, chain/from_history.jl). The node then leaves them out, and the
  server scales them per image again. An entry with any other µm value is kept whole, so a pass
  never runs at two scales.
  Known gap: a reordered group (`modelsOrder`) is logged renumbered, so the table compares an entry
  with the defaults of its run position, not its stored key. A chain built from such a run keeps
  those entries at the exemplar's scale.
- **`hardMin` / `hardMax`** — limits the tool itself enforces at any scale (btrack: join distance
  ≥ 1 µm). The slider, the scaled default, `clampToSpec` and `_validate_range` all hold them.
- **Not a `unit`: btrack's motion model** (`accuracy`, the three noise multipliers). `accuracy` is a
  length, but it is weighed against the noise covariances (µm², and `G` is squared into `Q`): scaled
  alone it fragments tracks on SIM. They scale together or not at all.

**Time params (`unit: "min"`, `unit: "um/min"`)** — a setting the user enters as a duration in
minutes, or as a speed in µm/min, that the task runs as frames on each image at its own frame
interval (`img_physical_sizes` → `time_step`). Always a `float`; the label says `(min)` /
`(µm/min)` (ratchets: *a length param declares its unit*, *a time param says what it counts*).
Design and decisions: `docs/todo/TIME_PARAMS_PLAN.md`.

- **Bounds** — sign only, as for a length (`_is_unit_param`, tasks/task/validate.jl). The **default is
  never scaled**: a duration or a speed means the same thing at any pixel size or interval
  (`_is_length_param`, which gates default scaling, stays µm-only).
- **`timeAs`** (`"min"` only) — what the minutes become, `TIME_AS` in tasks/task/time_params.jl:
  `"interval"` a frame difference (`frames_in`, whole intervals rounded down); `"missed"` consecutive
  unobserved frames (intervals − 1: btrack's `max_lost`); `"points"` a count of detections
  (intervals + 1).
- **`minFrames` / `maxFrames`** — whole numbers the converted value is held to: the fewest frames the
  setting means anything at, the most the tool accepts (btrack: `max_lost` ≤ 10). Applied after
  `timeAs`, in the setting's own unit (detections for `"points"`).
- **`framesKey`** — the key the setting was stored under while it was in frames (µm per frame for a
  speed). A saved value under it runs **as stored**, unconverted, so a chain node or history re-run
  saved before the change gives the frame count it always did. **`framesDefault`** is what that key
  defaulted to. A chain without the `timeInMinutes` stamp is from before the change: the old keys it left
  out are written down as `"old-default"` when it is read (`complete_old_frames!`, which also completes a
  record holding old keys and none of the new ones, e.g. from an old script). A setting converted later needs its own stamp. They run at
  `framesDefault` (a speed's scaled to the image, as the µm default was), so it never runs half in
  frames. Overriding a setting in minutes drops its old key (`_drop_overridden_frames`). Not `formerKeys`, which would copy a
  frame count across as minutes.
- **`floorKey`** (`"um/min"` only) — the param holding the smallest distance the speed runs as
  (tracking's `minSearchRadius`). The Methods sentence states it beside the speed; the handler applies it.
- **Run time** — the handler calls `time_param_frames(task, key, params, time_step)` →
  `(; frames, note)` or `speed_param_distance(…)` → `(; distance, note)` per image and logs `note`
  (minutes, frames, interval, and any floor or cap).
- **In the form** (`frontend/src/tasks/timeParams.ts`) — the slider span scales by the coarsest
  selected interval over 15 s/frame (`autoTimeScale`, 1-2-5); every `min` field gets an advisory with
  the frames it runs as at each interval the selected images run at (`timeFramesAdvisory`; `runSeconds`
  mirrors `img_physical_sizes`, so an image with none recorded reads back at 1 min/frame). A saved
  `framesKey` value is never converted: the form keeps it (`heldFrames`), the run gets it as stored
  and the advisory warns. An edit of that setting drops it (`framesKeysOf`), and so does a sweep over it.

**`collapsed`** — a `section` starts closed. Use for Advanced; a section the user needs on first run
should not be collapsed.

**`repeatable`** / **`labelKey`** — on a `group`: whether entries can be added and reordered, and
which sub-param's value is shown in each entry's header so the list is readable when collapsed.

**`entryDefaults`** — on a `repeatable` `group`: an array of starting values, indexed by ENTRY
POSITION, overlaid when an entry is added. Index 0 is the first entry and is normally `{}` — the
sub-params' own defaults already describe it.

Needed because entries of a repeatable group are **not interchangeable**. They are applied in run
order and each fills only what an earlier one left, so a second entry is a pass over the *remainder*.
Born as a copy of the first it does the same work twice: it grows to nearly the same regions, is
clipped along the earlier pass's boundaries, and leaves slivers — measured on a real coastal two-pass
config where both passes carried the same growing threshold. So a spec that supports stacking has to
say what a *second* entry should be, not just what *an* entry is.

A new entry is the sub-param defaults, then the FIRST entry's live values for everything the entries
should share (which model, which channels), then `entryDefaults[position]` for what must differ —
in that order, so what must differ wins. Positions past the end reuse the last element.

Applied only when an entry is ADDED, never to fill a saved config's missing keys: a resolver that
back-filled position defaults would silently change what an existing run computes.

**`entriesTip`** — on a `repeatable` `group`: one line saying HOW the entries combine, shown above the
list as soon as there are two. Per task, not in the renderer: coastal's and cellpose's entries are
applied in order and each labels only what an earlier one left, while the AF spec's channel
combinations are independent and order means nothing — the renderer used to assert coastal's rule for
all three. Omit it and no line appears.

Shown rather than tooltipped, because a user who adds a second entry cannot guess that the entries are
not independent, and the cost of not knowing is a second pass configured like the first: double the
compute for almost no extra objects.

**`vis`** — how a numeric param is DRAWN in the figure offered beside a repeatable group
(`tasks/paramVis.ts` → `components/VisualAid.vue`, in a `FloatingPanel`; off by default). One of `text` (the value, no shape — which model,
matched as what, on which channels), `diameter` (a circle of that size), `blur` (a soft ring),
`distance` (a span), `area` (a disc whose *area* is the value) or `fraction` (its number only). Omit it
and the param is not drawn; an unrecognised value is ignored rather than guessed at.

Rows are ordered `text` → sizes → `fraction`: what this entry IS, then what size it looks for, then how
readily it grows. A `text` row shows `none` for an empty list rather than a blank cell — an empty
channel set resolves to channel 0 downstream and segments something nobody picked, so blank would hide
a real mistake. A row no column carries at all is dropped either way.

`fraction` and `text` get no shape on purpose. A rail with a filled bar cost a row of height to say
what `0.2` beside `0.8` already says, and the earlier rail-plus-handle version looked exactly like the
real sliders in the form — a control you cannot move is worse than a picture, because you try to drag
it.

A role, not a key match. Matching on `seedSize` inside the renderer would make the picture a second
description of the form, free to diverge from it — the same class of bug as the preview that ignored
the order chips.

**`figure`** — a figure offered beside ONE param, by name: `"figure": "smoothMethod"`, built by that
name's entry in `tasks/paramFigures.ts`. For a choice whose options differ in what they DO rather than
in any number on the form, where `vis` has nothing to draw — smoothing's `temporalStat` is three words
sharing the same window, the same sigma and the same channels, and what separates them is only visible
as a spot moving through a window (a `grid` row with frames; see `VisRole`) — or, when the options
differ in geometry, a `scene` row of dots and lines (`neighbourGraph`: which cells Delaunay, kNN,
radius and fixed windows link). The builder is handed the
selected images and the CURRENT form values, so the figure redraws as the form changes and can size
its own cost row to the user's movie. Named in the spec for the same reason `vis` is a role: a picture
keyed off `temporalStat` inside `ParamRenderer` is a second description of the form, and the next task
that wants one would have to edit a Vue file to get it. An unknown name draws nothing.

Why it exists: coastal's model group carries eleven numbers per pass, and columns of digits do not
answer the question that decides whether a multi-pass run works — *are these passes looking for
different objects?* Two circles of visibly different size do, and two identical columns answer it just
as clearly.

Scale is shared across every row of the same DIMENSION — all lengths on one scale, areas on their own,
thresholds on a track. Scaling each row against only its own columns is what the first version did,
and it made a single-column group draw every shape at full radius, since each row's one value is
trivially its own maximum. Captions are in image **pixels** when the images agree on a pixel size,
since pixels are what the engine receives and what a reference tuned in pixels can be checked against.

**`acrossSegmentations`** — on a `popSelection`, list populations from EVERY segmentation
(value_name-prefixed) rather than just the sibling `valueName`'s.

**`trimPrefix`** — on a `labelPropsColsSelection`, collapse to one flat group filtered to that prefix,
with the prefix stripped from the labels (display only — the stored value stays the raw column name).

**`params`** — the child params of a `section` or `group`. Their values are stored FLAT in the values
dict, not nested, which is why a `showIf` may cross that boundary in either direction. A chain node may
hold a section's values nested under its key; the run lifts them only where no flat value exists
(`_flatten_sections`), so moving an existing param into a section is safe only because the chain editor
reads both and drops the flat copy on an edit (`storedValueFor` / `withStoredValue`, `tasks/paramValues.ts`).

**`$include`** — not a param but an item IN the params array: `{ "$include": "imageTiling" }` splices
in every param from `app/src/tasks/fragments/imageTiling.json`. For a block repeated verbatim across
tasks (tiling is in three). Expanded server-side by `_expand_params_array`, so the frontend only ever
sees the flattened result.

---

### Keeping this reference honest

Two ratchets, because spec fields drift in both directions:

- **`every task spec field is declared and documented`** — a field used in any spec must be declared
  in `frontend/src/tasks/types.ts` (`ParamDef`) **or** read by Julia, AND appear backticked in this
  section. It caught `includeChannels` in `clustPops/cluster.json`: authored, plausible-looking, and
  read by **nothing** — the frontend match was `napariOverlays.ts`, an unrelated movie-overlay
  concept. A spec that declares something no consumer reads is a lie about the form.
- **`showIf conditions name a param that exists`** — a condition on a key no param declares can never
  be satisfied, so the control is hidden forever with no error anywhere.
- **`showIf on a select names one of its options`** — the value-side twin: `{ "method": "kmean" }`
  names a real key but a value no option has, with the same hidden-forever result. Checked only
  against a fixed `options` list (not `optionsFrom` or server-injected options).

Both walk `spec_dirs()` in `app/test/suite.jl`, which covers built-ins, `docs/examples/custom-modules`
and `docs/examples/plugins`. Add a field here when you add it to `ParamDef`, not afterwards.

---

**`group`** — repeatable/sortable list of sub-param sets. Each entry is keyed `"0"`, `"1"`, … in the values dict. Use for things like "one segmentation model per set of channels":
```json
{
  "key": "models", "label": "Segmentation models", "type": "group",
  "repeatable": true,
  "default": { "0": { "model": "cpsam_v2", "cellChannels": [], "cellDiameter": 10 } },
  "params": [
    { "key": "model",        "label": "Model",    "type": "select",           "options": [...] },
    { "key": "cellChannels", "label": "Channels", "type": "channelSelection", "multiple": true, "default": [] },
    { "key": "cellDiameter", "label": "Diameter", "type": "float", "min": 2, "max": 60, "default": 10 }
  ]
}
```

`section` inside `group.params` works — use it for Advanced sub-panels within each group entry.

`tip` on a param adds a tooltip to its label in the UI, and is **required on every param** — the one
exemption is a `section`/`group`, which is a container header rather than an input. `app/test/runtests.jl`
fails the build on a param with no `tip` (and on one over 90 characters, running to a second
sentence, or ending in a period), across `app/src/tasks/**` and the drop-in examples in
`docs/examples/custom-modules/**` alike (`plotDefinitions/` params are a defaults bag, never
rendered as a form — see `docs/UI.md`) — one shared `each_spec` walk, so a new
spec directory is added in one place. Write what the parameter
*does*, not why it exists; long explanations go in the relevant `docs/<AREA>.md`. Rationale and the
frontend half of the same rule: `docs/ui/COPY.md` → *Tooltip coverage*.

---

## 4. Register the task

**In the task's own `.jl`, right after the struct** — one line:

```julia
struct MyTask <: CciaTask end
register_builtin_task!("myCategory.myTask", MyTask(); spec = joinpath(@__DIR__, "<name>.json"))
```

It records the instance under its `fun_name` (what `_task_from_fun_name` and `_fun_name_map()` read)
and the spec path by type (what `_spec_path` → `_task_spec` reads). The framework never names a task
type, so nothing else lists it. A name or type registered twice is an error at load. Custom drop-in
modules do the same with `register_task!` (`docs/CUSTOM_MODULES.md`).

**`app/src/Cecelia.jl`** — `include` the `.jl` with the other task files (after `tasks/task.jl`, which
defines the registry).

Both `app/src/` files are Revise-tracked. Adding a new struct requires a server restart; changing a function body does not.

### Param advisories — a live "know this before you run" note

Some params are easy to set wrongly in a way the user cannot see from the form: the right value
depends on *their data*. For those, a param can carry an **advisory** — one muted line under the
control, with a severity icon and the reasoning on hover.

Register an advisor in **`frontend/src/tasks/paramAdvisors.ts`**; `ParamRenderer` renders every one
of them through the same block, so **adding one needs no template change**.

```ts
anisotropyBoxUm: {
  reloadOn: ctx => [ctx.images?.[0]?.uid],          // re-run when the context changes
  advise: async (value, ctx, param) => ({ severity: 'ok', message: '69×68 grid · 37 MB', tip: '…' }),
},
```

`advise` receives the param it is running on (`AdvisorParam` — `type`/`key`/`field`) as well as the
value and the context. A KEY-registered advisor can ignore it; a TYPE-registered one usually cannot,
because one widget type can mean different things — see the version advisory below.

One entry point, `advise`, async. It started as two kinds — a pure `compute` and an async `load` —
until both real advisors needed to fetch and `compute` had no user; a purely local advisory is just
an `advise` that never awaits. `ParamRenderer` re-runs it on the value and on `reloadOn`, and
sequences the results so a slider drag can't land an out-of-order answer. `reloadOn` returns plain
values (strings, numbers, a sibling's value): the watch compares them as one JSON key
(`advisoryReloadKey`), so it re-runs when one changes, not on every unrelated param write.

- **Keyed by param TYPE first, then param KEY.** Types are global (`motionDimsSelection` can only mean
  one thing); keys are per-task and repeat — the motion param's key is just `dims`. So register a
  widget-type advisor under the type and a one-off under a distinctive key.
- **Return `null` rather than guessing** when an input is missing. An advisory that is absent is
  fine; one that shows a wrong number is not.
- **Ask for the ACTIVE image version, don't read a stored per-image size.** The frame extent is a
  property of a *version*: drift correction expands the canvas (`output.canvas_expansion`) and a crop
  shrinks it, so EaMaVq is 512×512 as imported and 544×548 corrected. `GET /api/images/geometry`
  resolves a version (omit `valueName` ⇒ the active one) and reads the extent off its store. Storing
  `SizeX`/`SizeY` on the image was tried first and reverted for exactly this: a version-dependent
  value in a version-independent slot, silently wrong on every corrected image.
- **Advisory, never a gate.** Same rule as QC: it informs, it does not block. Say what it costs and
  let the user decide — the grid advisor's own tooltip ends "this is a heads-up, not a limit".
- **Every image-version picker carries the mismatch advisory** (`valueNameSelection` →
  `imageVersionAdvisory`), because picking a version other than the ACTIVE one is a property of the
  widget, not of any one task. `ok` "active version" when they match, `warn` naming the active
  version when they don't, and silent when there is only one version to pick or the name is an
  upstream chain output that doesn't exist yet. **Registered under the TYPE, so it must check
  `param.field`** — `valueNameSelection` also picks label sets (`labels`) and neighbour graphs
  (`spatialGraphs`), neither of which has an "active" to compare against;
  `paramValues.isImageVersionField` is the one answer to that, shared with `preferredValueName` so
  the form cannot preselect a value its own advisory warns about.

  It is there because of a real, silent, expensive miss: `WIaUjL/p6t4mC` is active on `afCorrected`
  (605×617, drift-corrected) and was re-segmented on `default` (the 512×512 raw import). The run
  reported done and banked 92 374 cells; the viewer then laid a 512×512 label store over a 605×617
  image and every neutrophil appeared displaced in XY. Nothing in the app said the run and the view
  were on different versions, and the only way to find out was comparing the two store shapes on
  disk. Running an older version is legitimate — hence an advisory, not a guard.
- **Two signals, not one — return a `flag` when the DATA is the problem.** `message`/`severity`
  answer *"what should I do?"*. The optional `flag` (a second severity icon with its own tooltip)
  answers *"how much can I trust what this is based on?"*. They move independently:

  | | message / severity | flag |
  |---|---|---|
  | motion dims | "2D recommended" — a mild, actionable note | z is *reversing*: the axis reads as jitter (`fail`) |
  | grid spacing | "64×64 grid · 33 MB" — an ordinary setting | image uncalibrated, so µm are read as px (`warn`) |

  **Rule of thumb: if re-running with a different setting would not change it, it is a flag, not a
  severity.** Merging them loses information in a specific direction — the advice's tone swallows the
  data's. That is not hypothetical: generalising the motion advisory flattened "2D recommended" and
  "your z axis is noise" into one `warn`, and the severe fact disappeared from the UI until the maintainer
  noticed the missing icon.
- **The judgement goes in the `.ts`, not the SFC**, so thresholds and wording are unit-tested
  (`paramAdvisors.test.ts`) — the component only fetches and renders. This is the frontend testing
  convention (`docs/DEV.md` → *Tests*) and the reason the mechanism exists at all: the first advisory
  was hand-rolled inside `ParamRenderer` as five bespoke computeds plus its own template block, and
  the second would have been a second copy.

- **A rule the Run enforces lives in Julia, and the form asks for it.** Register the validator next to
  the rule (`register_param_validator!(fun_name, key, f)`, `app/src/tasks/param_validators.jl`); the
  form fetches it from `POST /api/tasks/validate`. A param one task owns registers
  `backendAdvisor(fun_name, key)` under its key (Train denoise's `inputFrames`). Otherwise nothing
  is needed on the frontend: the definitions route stamps `backendAdvisory: true` on every param
  with a registered validator (`stamp_backend_advisories!`), and `paramAdvisor` hands a stamped
  param to **`taskBackendAdvisor`**, which asks about the form's own task (`ctx.funName`). So a
  shared key (`channels`, `model`) asks the backend on the tasks that registered it and on no other.
  A verdict that reads a sibling param passes `reload_on = ["graphSuffix"]`: the server stamps it as
  `advisoryReloadOn`, and the form re-asks when that sibling changes (Cluster regions' pooling).
  The **channel-pick advisory** is the main user: picked channels saturated or not photon-limited,
  from the import's per-channel facts (`channel_signal_flags`, which the denoise gate and
  `import.photon_limited` also read). "Saturated" there means clipped at the level import calls
  `warn` (`channel_clipped_heavily`); a trace pile-up, `info` at import, is neither dropped nor
  warned about. A cleanup task opts in with one row in the table at the end of
  `app/src/tasks/channel_advisory.jl`. Denoising's `model` has one too: no model in the vault, or a
  temporal window longer than the movies, refused at Run by the same `denoise_short_movie`.

> **If an advisory duplicates a backend number, pin both sides.** The anisotropy grid advisory
> mirrors `_aniso_grid_bytes` in `branching.jl` (40 bytes per box per frame) so the estimate shown
> before a run matches what the run reports after. That duplication is deliberate — a round-trip for
> a multiplication would be worse — and a test asserts the same value on both sides, so changing one
> fails the other. It is still an **estimate**: it uses the default import's `SizeX`/`SizeY`, and a
> drift-corrected variant has a larger canvas, so it reads slightly under. An advisory should be
> honest about that in its own docstring rather than implying precision it doesn't have.

### Tasks launched outside a module page (computed params, new-image output)

A task's params don't have to be typed into a form. **`editImages.cropImage`**: its form asks the
viewer window for a box (`utils/viewer/cropPick.ts`, bridged through `viewerStore.cropPick`), the user
draws it on the image (`ViewerCropBar.vue`), and the form sends the computed box as the task's params.
Two patterns it demonstrates:

- **Computed params, minimal spec.** Only `valueName` + `x0/x1/y0/y1` are declared in the JSON (for
  validation); the optional `z0/z1/t0/t1` are sent as extra params and pass through untouched
  (`_validate_params_against_spec` only iterates declared params). Use this when a UI computes params
  rather than asking for them.
- **Producing a NEW image (not a version).** A crop changes the extent, so it can't be a version of the
  source. The handler recovers the parent set from `img._dir` (`load_project` → find the set containing
  `img.uid`), calls `add_image!` (new uid + `{proj}/0|1/{uid}`), writes the zarr into the new image's zero
  dir, then registers `filepath`/`imChannelNames` on the **new** image's `ccid.json`. It returns
  `{newImageUid, setUid}`; the frontend adds the image live via `/api/images/meta` + `addImagesFromApi`
  (see `stores/ws.ts`). Contrast with the correction tasks, which register a new **version** of the same
  image via `versioned_set_field!`. A cancelled or failed run's new image is removed by the scheduler
  (`docs/SCHEDULER.md` → *Task cancel is acknowledged…*), so the handler just returns `nothing`.

---

## 5. Composite tasks

A composite task chains two or more existing tasks in sequence, reusing their Python scripts and Julia handlers without any duplication. It is defined by JSON only — no new `.jl` file needed.

### JSON definition

```json
{
  "task":          "hmm",
  "fun_name":      "behaviour.hmm",
  "label":         "HMM (states + transitions)",
  "category":      "Behaviour",
  "env":           ["local"],
  "resource_pool": "cpu",
  "scope":         "set",
  "composite":     ["behaviour.hmm_states", "behaviour.hmm_transitions"]
}
```

The `"composite"` array lists the `fun_name`s of constituent steps in execution order. No `"params"` block is needed — the GUI merges the param specs from each constituent task automatically (dedup by key, first step wins). A param marked `"hideInComposite": true` on any step after the first is **omitted** from the merged form — use it for a value the composite derives internally rather than asking the user for. Example: `behaviour.hmm_transitions.hmmStates` is hidden in the `behaviour.hmm` composite because the states step's output column is threaded into it automatically (see *Runtime behaviour*), and `segment.measureLabels.outputValueName` after `segment.correct`, which hands on the set it corrected.

`hideInComposite` is **three** rules: the form omits it (above); a value saved under it is never read as something the run used (`_history_leaves` has no leaf for it; `_composite_sets`); *and*, or the task is unrunnable, `validate_params` skips it when the step is validated as part of a composite (`in_composite = true`, `app/src/tasks/task.jl`). The wiring only happens inside `_run_task`, i.e. after validation, so a `required` hidden param would otherwise fail every composite run naming a field the form does not have. Standalone — a module page, a chain node, a REPL call — the requirement still applies, because then nothing supplies it.

### `outputValueName` — canonical output registration

If `"outputValueName"` is set, the composite executor runs a clean-up pass on `ccid.json` after all steps succeed:

- It snapshots the existing `filepath` keys before the first step runs.
- After the last step, it removes every filepath entry that was added during the composite run and is not the canonical name.
- It writes a single entry `outputValueName → last_step_filename` and sets `_active` to that name.

**Why this matters:** each constituent task registers its own output value name in `ccid.json` (`afCorrected`, `driftCorrected`, …). Without `outputValueName`, all of those entries would persist. With it, only the canonical name survives.

Set `outputValueName` to the value name that should be visible after the composite completes. It does not have to match any individual step's value name — the executor will insert/replace it.

### Intermediate file cleanup

After the last step succeeds, the executor deletes from disk any file returned as `"filename"` by steps 1..N-1 (all steps except the final one). The path resolved is `{proj}/0/{uid}/{filename}`.

This is automatic for any composite — constituent tasks do not need to know they are running inside a composite. The AF+drift composite therefore leaves only `ccidDriftCorrected.ome.zarr` on disk; `ccidAfCorrected.ome.zarr` (the intermediate written by `afCorrect`) is deleted once `driftCorrect` finishes.

Files created by the final step are never deleted.

### Runtime behaviour

A generic `CompositeTask` struct in `task.jl` handles execution:

1. Looks up each step's task via `_task_from_fun_name`.
2. Passes the full composite params dict to step 1.
3. After each step, injects `params["valueName"] = result["valueName"]` so the next step reads the previous step's output. Each step re-reads `ccid.json` from disk and finds the filepath registered by the previous step. The set-scope composite additionally threads `result["stateColumn"]` → `params["hmmStates"] = [stateColumn]`, so `behaviour.hmm` chains states → transitions on a single user-set `colName` without exposing the derived state column (see `hideInComposite` above).
4. If any step returns `nothing` (failure), the composite aborts and returns `nothing` immediately — no cleanup is attempted.
5. Progress from each step is scaled into a `1/N` slice of the total bar (step 1 → 0–50%, step 2 → 50–100% for a two-step composite).
6. Intermediate files and ccid.json entries are cleaned up (see above), then the final result dict is returned.

### Registration

One line in `app/src/tasks/task_registry.jl` — the composite has no `.jl` of its own:

```julia
register_builtin_task!("myCategory.myComposite", CompositeTask("myCategory.myComposite");
    spec = joinpath(@__DIR__, "myCategory", "my_composite.json"))
```

No `.py` script for the composite — the steps' Python scripts are reused. A **custom** composite
(a user drop-in or plugin) registers the same `CompositeTask` through `register_task!` instead:
[`docs/CUSTOM_MODULES.md`](CUSTOM_MODULES.md) → *A composite*.

**Adding a task trait? Give it a `::CompositeTask` method.** A composite's steps run through
`_run_task` directly and are never consulted as tasks in their own right, so whatever the composite
answers *is* the answer — and a missing method is silent, looking exactly like "the feature doesn't
work for this task". The list lives on `CompositeTask` in `app/src/tasks/task.jl`
(`task_requires_axes`, `_section_keys`, `live_outputs`, `task_previewable`, `preview_params`,
`task_output_name`). It has caught people twice: the live preview shipped broken, and params-per-output-name
banked nothing for any segmentation started from a module page — both because the page runs
`segment.cellposeMeasure`, not `segment.cellpose`. Neither showed up in the frontend, because
`api_task_definitions` merges a composite's step params before the frontend ever sees them.

### When to use composite vs a new standalone task

Use composite when two or more tasks are naturally sequential and share no new logic. Write a standalone task when the combined operation has meaningful optimisations that compositing would lose (e.g., holding an intermediate array in memory across steps to avoid a write-then-read cycle).

---

## 6. Set-scope tasks (run once over many images)

Most tasks are **image-scope**: the GUI runs them once per selected image. A **set-scope** task runs **once over the whole selected image vector** — used when the computation spans images jointly (e.g. `behaviour.hmm` fits one HMM across all selected images so the states are comparable). The clustering tasks (Phase 2) will use the same mechanism.

A set-scope task differs from an image-scope task in three places:

1. **`_run_task` dispatches on a vector.** Define `_run_task(::MyTask, imgs::Vector{CciaImage}, params; on_log, on_progress, on_process)` instead of the single-`img` form. Build the pooled cross-image table with `pop_df(imgs, uids, pop_type, pops; …)` (it stacks per-image rows and tags each with a `uID` column). Write results back **per image** (loop `imgs`, write each one's labelProps). See `app/src/tasks/behaviour/hmm_states.jl`.
2. **The JSON spec declares `"scope": "set"`.** This is what routes the run. `task_scope(task)` reads it (default `"image"`). It also makes the task a **picnic node** on the whiteboard automatically — a chain node inherits its scope from this field (`_task_default_scope`, see `docs/SCHEDULER.md` → *Node scopes*), so you never restate scope when building a chain.
   ```json
   { "fun_name": "behaviour.hmm_states", "task": "hmmStates", "label": "HMM states", "category": "Behaviour", "scope": "set", "env": ["local"], "resource_pool": "default", "params": [ … ] }
   ```
3. **Invocation passes all image UIDs.** The scheduler has a set-scope overload `run_task(task, imgs::Vector{CciaImage}, params; …)` that queues through the pool like the single-image form (status + logfile attach to the first image as representative). The WS `task:run` handler (`api/src/sockets.jl`) checks `task_scope`: a `"set"` task reads `imageUids` from the message and runs the vector form once; an `"image"` task keeps the per-image loop. The frontend `TaskRunner` sends `imageUids: selectedUids` (one `task:run`) when `def.scope === 'set'`.

**Composites can be set-scope too.** A composite with `"scope": "set"` (e.g. `behaviour.hmm` = `hmm_states` → `hmm_transitions`) runs each step's set-scope form over the image vector in sequence; `_run_task(::CompositeTask, imgs::Vector{CciaImage}, …)` handles this (no per-image ccid.json rewriting — set-scope behaviour tasks add obs columns rather than creating value_names).

The module page hosts a set-scope task exactly like any other — `ModuleLayout` already allows multi-image selection; `TaskRunner` does the scope-aware submit. `BehaviourModule.vue` is the reference (TaskRunner in `#right`, plot canvas in the `#plots` slot).

---

## 7. Tests

Every new task ships with tests in `app/test/runtests.jl`. Run the suite:

```bash
cd app && julia --project test/runtests.jl
```

Minimum coverage per task:

```julia
# fun_name resolves
@test _task_from_fun_name("myCategory.myTask") isa MyTask

# param validation — bad input rejected
@test_throws ParamValidationError run_task(MyTask(), img, Dict("radius" => -1))

# param validation — good input accepted (no throw)
run_task(MyTask(), img, Dict("valueName" => "default", "radius" => 5); on_log=_->nothing)
# assert result dict shape, or use @test isnothing(result) for tasks needing external binaries
```

For tasks requiring external binaries (bioformats2raw, napari/.venv), gate behind a presence check and skip gracefully:

```julia
if isfile(bioformats2raw_bin())
    @testset "omezarr real import" begin ... end
end
```

### Declared tests — a `tests` block in the spec

A spec can also say how to check its own output: run on a fixture named by its **properties**, with
these params, and the outputs must satisfy these assertions. One runner,
`app/test/suite/task_spec_tests.jl`, executes every declared test — built-in specs, the shipped examples
under `docs/examples/`, and a plugin author's own modules dir when `CECELIA_SPEC_TEST_MODULES` points at
one ([`CUSTOM_MODULES.md`](CUSTOM_MODULES.md) → *Declared tests*). Parsing and evaluation are
`app/src/tasks/task/spec_tests.jl` (`parse_spec_tests`, `evaluate_spec_assertion`). The assertion
names follow [Galaxy's image assertions](https://github.com/galaxyproject/galaxy/blob/dev/lib/galaxy/tool_util/verify/asserts/image.py)
(`has_image_n_labels` → `n_labels`, …), read through our own readers. Plan:
`docs/todo/GALAXY_LESSONS_PLAN.md` → L2.

```json
"tests": [
  {
    "name": "six planted cubes",
    "fixture": {"properties": ["cells", "image-store", "label-store", "marker-names"], "technology": "synthetic"},
    "params": {"outputValueName": "seg"},
    "outputs": [
      {"cells": "seg", "assert": [
        {"type": "n_labels", "value": 6},
        {"type": "center_of_mass", "value": {"x": 11.5, "y": 7.5, "z": 1.5}, "delta": 0.01},
        {"type": "mean_intensity", "channel": "pop", "value": 200, "delta": 0.01}
      ]}
    ]
  }
]
```

- **`fixture`** — `properties` (the `test-data/fixtures.toml` vocabulary), optional `technology`, and
  `need`: what `fixture_for(props...; technology, need)` takes. No match + a `need` → the test is
  skipped and names its `test-data/NEEDS.toml` request; no match and no `need` fails. The runner
  runs the task on a fresh temp copy of the fixture's project, never on the committed files, and
  fails any declared output the run did not write (`spec_output_stamp`: `store_rev` for a store, inode +
  mtimes for the cell table, before and after) — so a fixture that already holds the output can't pass the assertions for a task that wrote
  nothing.
- **`params`** — passed to `run_task` as is (validated like any run). Image-scoped tasks only.
- **`outputs`** — each names exactly one output by value name — `image` (an image version),
  `labels` (a label set) or `cells` (a cell table) — and lists its `assert`ions.
- **Tolerance** — every assertion has `value` (with optional `delta`, default 0: pass when
  `|observed − value| ≤ delta`) or `min`/`max` (inclusive), or both (both must hold).

| `type` | Output | Measures |
|---|---|---|
| `width`, `height`, `channels`, `depth`, `frames` | `image`, `labels` | Level-0 size of the store's x / y / c / z / t axis (`store_axis_sizes`); 1 for an axis the store lacks |
| `n_labels` | `cells` | Rows in the cell table (one per object per frame) |
| `mean_object_size` | `cells` | Mean `area`: pixels in 2D, voxels in 3D |
| `center_of_mass` | `cells` | `Σ area·centroid / Σ area` per axis, in pixels. `value` is `{"x":…, "y":…, "z":…, "t":…}` (any subset); `delta` is a Euclidean distance; no `min`/`max` |
| `mean_intensity` | `cells` | Mean over objects of a `channel`, named as the user sees it (resolved per image) |
| `mean_measure` | `cells` | Mean over objects of any measure `column`, finite values only |

Pixel statistics on a store (Galaxy's image-wide `mean_intensity`, `n_labels` counted in the label
image) are not offered: Julia reads store metadata only (the zarr-access ratchet), so they would need a
Python evaluator. A cell table answers the same questions for every segmentation task.

**Expected values come from a definition or the fixture's construction, never from a previous run** —
the measure test's numbers are the cubes `python/cecelia/tests/make_contacts_mesh_fixture.py` plants.
A test that can only be written from the code's own output belongs to another task. Choose
properties that pick the fixture the numbers describe; if a later fixture with the same properties
sorts first, the test fails loudly and the properties get narrower.

---

## 7. Module page

A module page is a Vue component at `frontend/src/modules/<Name>Module.vue`. Most pages are just `ModuleLayout` + `TaskRunner`.

### Minimal template

```vue
<script setup lang="ts">
import ModuleLayout from '../components/ModuleLayout.vue'
import TaskRunner   from '../tasks/TaskRunner.vue'
import { useTaskDefs } from '../composables/useTaskDefs'

const { defs, reload: reloadDefs } = useTaskDefs('myCategory')   // must match JSON "task" category
</script>

<template>
  <ModuleLayout module="myCategory" :show-attrs="true" :show-filter="true">
    <template #right="{ selectedUids, selectedNames }">
      <TaskRunner
        :defs="defs"
        :on-reload-defs="reloadDefs"
        module="myCategory"
        :selected-uids="selectedUids"
        :selected-names="selectedNames"
      />
    </template>
  </ModuleLayout>
</template>
```

`useTaskDefs('myCategory')` fetches `GET /api/tasks/definitions?category=myCategory` on mount and returns `{ defs, loading, reload }`. Pass `defs` to `TaskRunner` and `:on-reload-defs="reload"` — `TaskRunner` shows a **Reload** button when `defs` is empty so the user can recover without navigating away. The category string must match the value in the JSON specs' `"task"` field (or more precisely, the category grouping in the API's definition endpoint — currently the directory name under `app/src/tasks/`).

### The panel shows the runner or the task list, never both

`TaskRunner` has two halves — the **function runner** (function + params + run + pool) and the module's
**task list** — and shows one at a time: with a long param list a split left neither usable. A one-line
summary under Run (`TaskSummaryLine`) says what is running or how the last run went, and its **Tasks** link
switches to the list; two toggles at the top of the panel switch either way. A module page gets this for
free — nothing to wire.

It uses the shared two-half-panel primitive (`usePaneExpand` + `PaneExpandBar` + `TaskSummaryLine`), which
the batch-movies and animation panels use too — **don't add another variant of this toggle**. Full
contract, the consumers, and why the halves are hidden by a CSS rule rather than a per-element guard:
`docs/UI.md` → *Two-half side panels*.

> **Functions not showing on the module page?** `useTaskDefs` fetches on mount and auto-retries up to 5 times (2 s apart) if the server is still starting. If defs are still empty after that, `TaskRunner` shows a **Reload** button — click it to retry. The most common causes: (1) the Julia server isn't running yet; (2) a task JSON file has a syntax error (check the Julia console for `Skipping malformed task spec` warnings); (3) `api/src/routes.jl` was changed but the server wasn't restarted — those files are not Revise-tracked.

### Remembering task params

`TaskRunner` does **not** keep param values in `localStorage`. They are remembered **per object in
`ccid.json`** (`meta["funParams"]["<fun_name>"]`), mirroring the old R `moduleFunParams`:

- **On run**, `api/src/sockets.jl` (`_remember_fun_params`) saves the submitted params to **each
  processed image** (a record of what params produced it) *and* to the **set** (the shared
  last-used default). The frontend sends `setUid` in `task:run` for this.
- **On load**, `TaskRunner` fetches `GET /api/tasks/funparams?projectUid&fun&imageUid?&setUid?` and
  populates the form **image → set → task-defaults**. It passes `imageUid` only when exactly one
  image is selected (the form is one config applied to all selected images, so with several
  selected it shows the set-level default). The fetch re-runs on function change and on project/set
  switch — which is what stops one project's params leaking into another (there is no project-keyed
  localStorage; `ccid.json` is the single source of truth).
- **A load that did not happen is not "nothing saved".** `fetchSavedParams` answers `null` when it
  could not ask (no project uid yet) or did not get an answer (non-OK response, a throw), and
  `resolveInitialParams` then LEAVES THE FORM ALONE. Only a real answer — including an empty one —
  builds values, because `buildParamValues` answers every param with its spec default and stamping
  that over a filled-in form is indistinguishable from the user's settings being forgotten.
  This was a live bug on every task: `projectMeta.openProject` writes `sets` before `current`
  (deliberately — see that store), so `setUid` went non-empty while the project uid was still null,
  the load ran with no uid, returned `{}`, and the form was reset to defaults with nothing re-running
  it once the project arrived. The fetch is therefore watched on **`projectUid` as well as** fun and
  set — a re-run when the uid appears is what makes the `null` answer recoverable rather than a form
  stuck empty.

#### Remembered PER OUTPUT NAME, too

One blob per task is wrong the moment a task runs twice under different names. Segmenting `Tcell` and
then `Neutrophil` left the form showing Neutrophil's settings, so re-running `Tcell` meant re-entering
every model parameter by hand — the reason `valueNameInput` exists at all.

Params are therefore ALSO banked under the output name the run wrote, in a **separate** meta key
(`meta["funParamsByName"]["<fun>"]["<name>"]`) — separate rather than nested inside `funParams[fun]`,
which would make that blob ambiguous about whether a key is a param or a name. Old entries keep
working untouched; there is no migration.

- **A task whose output changes pixel values sets `intensityCalibrated` to false** (only
  `cleanupImages.denoise`: SUPPORT dims weak signal, by an amount that differs between images). The
  image payload's `intensitySources` maps each such version to the nearest stored version made by a
  calibrated step (`_intensity_sources`, `api/src/routes/helpers.jl`), and a `valueNameSelection` param with
  `preferCalibrated` set (measureLabels' `intensityValueName`, and so every segment + measure
  composite) preselects that source instead of the active version and warns when the denoised one is
  picked (`preselectVersion`, `imageVersionAdvisory`). Segmenting on the denoised version is unchanged.
  The taint crosses images: a crop, copy, bin, projection, z-resample or registration made from a
  denoised version (`derived_sources(meta)`, `app/src/model/image.jl`) has its `default` mapped to
  `""` — no aligned calibrated version in that image — so the picker warns there too (`_inherited_taint`).
- **A task that writes INTO its input declares `writesInto`.** Tracking names no output: it writes
  track columns into the segmentation it read. Without a name its params were only ever banked as
  "the last run", so on an image with B and T tracked the form showed T's settings for B, and
  deleting a B track set rebuilt B's measures with T's `dims`. A top-level `"writesInto": "valueName"`
  names the input param, and `Cecelia.task_params_name` (Julia) / `taskParamsName` (TS) bank and look
  up params under it; picking that input on the form restores its record (`namesParamsRecord`).
  Explicit, never inferred from `valueName`: an image task reads one too but writes a new, fixed-name
  image. Declared by `tracking.bayesian_tracking`, `tracking.track_measures`, `tracking.correct` and
  `segment.measureLabels` (its `outputValueName` picks the label set it re-measures, so the run log records
  the re-measure as a write INTO that set and its `replaces`); a composite inherits its first step's
  (`task_writes_into_key` folds the same way).
  A task that rewrites the label set it reads IN PLACE, adding no columns and naming no output (the retired
  `segment.correct`), declares `"rewritesInPlace": "<param key>"` instead — not `writesInto` (only a task that also measures the set again declares both, plus
  `"sameWorkAs": ["segment.measureLabels"]`, the task whose work it does itself: `segment.update_measures`; likewise
  `tracking.update_tracks` for the track correction and the track measures): it banks
  nothing by name and is never a maker; the run log records a `replaces` of that set, so a reader of its
  pixels is reported stale (`task_rewrites_in_place_key`, `docs/SCHEDULER.md` → *What is stale
  downstream*). `task_corrected_key` folds it through a composite: `segment.correct_measures` is banked
  under, and recorded as writing INTO, the set it corrected, whatever `outputValueName` says (its
  correction step hands the set on). The definitions route serves such a composite with both keys.
  The track-set delete reads the rebuild's `dims` + `windowMinutes` from the run log's latest done
  measures run for the name — never from the by-name record, which dispatch writes whatever the
  outcome and which every params-era run also logged (one with no log entry means the log was lost) —
  then from what the measures QC banked (`motionDims`, `windowMinutes`), and otherwise refuses before deleting
  anything (`_track_measures_rebuild_params`).
- **What a task makes without naming it: `producesPop` and `producesColumns`.** Tracking derives the
  population `<label set><popsToTrack>/_tracked` (`"producesPop": "_tracked"` on `popsToTrack`); HMM
  writes `live.cell.hmm.state.<colName>` (`"producesColumns": ["live.cell.hmm.state.{}"]` on `colName`,
  `{}` = the param's value). Neither is an output name, so neither changes banking or the run log's
  output identity; chain-from-history reads them to wire a reader of `…/_tracked` to its tracking and a
  column reader (Cluster tracks' `clusterMeasures`) to its HMM, and keys an HMM sweep one version per
  `colName` (`app/src/tasks/chain/from_history.jl`).
  A task whose column names depend on the image (the contact routes: `<A kind>.cell.contact#<target>`)
  answers `task_written_columns(task, img, params)` in Julia instead; `run_write_check` reads either, so
  an AI run that only adds new declared columns may start (`app/src/tasks/chain/preflight.jl`). Beside it,
  `task_written_set` names the one set those columns go to, when the params say it (else a name on any set
  counts as taken), and `task_written_images` the images written, when a run reaches past those it was
  started on (a lens query). A `writesInto` task may answer `task_written_columns` only if it lists
  everything it writes or drops, the per-track table included (track measures do; tracking does not).
- **The name comes from the spec, not from a key.** `Cecelia.task_output_name(fun, params)` reads the
  `namespace` declaration, because six different keys can carry it. It is the Julia twin of
  `utils/taskOutput.taskOutput`, pinned against the same specs by *task_output_name agrees with the
  frontend rule* — they cannot call each other, so the specs are the contract (same arrangement as
  the calibration writers).
- **The flat blob still tracks the most recent run**, whatever it was called, because that is what a
  NEW name falls back to. Starting from the last run beats starting from bare task defaults.
- **A name that predates the record is answered from the run log.** A key that only fills from the
  run that writes it is empty on every project that already exists, so the feature shipped restoring
  nothing at all. `run_log_params_for_output` recovers it from `runlog.json`, which has always kept
  each run's params — newest **successful** run of that name wins, so the names that restore are the
  names the picker offers. Details: `docs/OBJECTMODEL.md` → *`meta["funParamsByName"]`*.
- **`matched` decides whether the form is replaced.** `GET …/funparams` answers `{params, matched}`;
  `matched` means the params came from a by-name record rather than the fallback. `TaskRunner` only
  overwrites the form when it is true — applying the fallback would stamp the previous run's params
  over edits the user had just made, which is the same failure the `null` rule above exists to stop.
- **Restored on COMMIT, never per keystroke.** `ParamRenderer` emits `commit` when a `valueNameInput`
  is finished (blur, or picking a suggestion — `SuggestInput` dispatches a native `change` on accept),
  not on `update:modelValue`. Typing toward `Tcell2` passes through `Tcell`, and swapping every other
  field mid-word would be worse than not having the feature.
- **The name the user just typed is kept.** A restored record carries the output name it was saved
  with; `onParamCommit` writes the committed value back over it, because silently rewriting the field
  someone just typed in is never right.
- **"Copy from a previous run" reaches records on ANOTHER image.** The by-name blob is per-image dir,
  so typing `default` on `nG1jSi`'s form legitimately returns `nG1jSi`'s own settings — never
  `fXgbTl`'s, however carefully `fXgbTl` was tuned. The picker (`CopyFunParamsModal`, opened from the
  parameters heading in `TaskRunner`) lists `(image, valueName)` pairs the SET has records for and
  routes the chosen pair's params through the same `paramHandoff` → `applyOffer` path the flow-model
  vault uses. Source list = `funParamsByName[fun]` keys ∪ matching `run_log` `done` entries — same
  union `run_log_params_for_output` reads from, so a pre-`funParamsByName` run is still reachable.
  Endpoint: `GET /api/tasks/funparams/sources?projectUid&setUid&fun` (`api_task_fun_params_sources`
  in `api/src/routes.jl`). Fetch on pick is the existing `GET /api/tasks/funparams?imageUid&valueName`
  — no new persistence path, no run-side change.

Whiteboard chain nodes are unaffected — their params live in the per-project chain template, not in
`funParams`.

`ModuleLayout` provides the image table on the left and the `#right` slot for the task panel. Key props:

| Prop | Default | Effect |
|------|---------|--------|
| `module` | required | Key used by the task store and log store |
| `show-attrs` | `false` | Show attribute columns and filter in the image table |
| `show-filter` | `false` | Show the text filter row above the image table |
| `allow-manage` | `false` | Show set management controls |
| `no-set-hint` | `''` | Text shown when no set is selected |

### Custom actions

To add a button above the table (e.g. "Add images"):

```vue
<template #actions="{ hasSet }">
  <button class="cc-btn cc-btn-primary" :disabled="!hasSet" @click="doSomething">
    <i class="pi pi-plus" /> Do something
  </button>
</template>
```

The slot also receives `{ setUid, selectedUids, selectUids }`, so a bar item can act on the current
selection — that is where the Manage images page's Copy / Move / Delete live (`ImageFileActions.vue`; see
`docs/UI.md` → *File operations*). Per-image actions go in the row's ⋯ menu instead.

### Below-table content

**RULE — a plot below the image table MUST use the plot registry + `SummaryCanvas`. Never a bespoke
chart component or a bespoke `/api/plots/*` route.** There is **one** way to host a plot (module page
*and* the `/analysis` board): a `plotDefinitions/*.json` registry entry rendered by `SummaryCanvas` →
`SummaryPanel` → `PlotChart`. Reusing `PlotChart` alone in a hand-rolled panel is **not** compliance
— that's the anti-pattern (it was done once for segmentation QC and had to be reworked). See
`docs/PLOTS.md` → *Hosting* and `docs/ANALYSIS.md` → *Plot families*.

To add a module-page plot:
1. Write `app/src/plotDefinitions/<id>.json` — `{ id, label, module: "<thisModule>", family: "summary",
   chartTypes, dataSource: { popType, granularity, measure, measureOptions }, scopeModes,
   whiteboardCompatible }`. Served via `GET /api/plots/definitions`. Data comes from the existing
   `POST /api/plot_data` (`plot_summary_data`) — no new route.
2. Host it in the `#plots` slot with `SummaryCanvas` (the reference is `BehaviourModule.vue`).
   `ModuleLayout` wraps `#plots` in the shared, collapse-persisted section — do NOT add your own
   `CollapsibleSection` (that's the divergence this replaced):

```vue
<template #plots="{ selectedUids }">
  <SummaryCanvas :image-uids="selectedUids" module="<thisModule>" />
</template>
```

`whiteboardCompatible: true` also makes it available on the whiteboard — one definition, both places.

`CollapsibleSection` (from `'../components/CollapsibleSection.vue'`) is only for **non-plot**
supplementary panels (previews, tables, controls) placed in the rare `#below-table` slot — never wrap
a bespoke chart in it, and never hand-wrap the `#plots` canvas (ModuleLayout already does).

### RULE: persist every user-settable option (do NOT use a bare `ref()`)

**Any UI option on a module page or canvas — chart type, scope toggle, compare mode, highlighted
pops, slider values, etc. — MUST live in persisted view state, not a plain `ref()`.** A `ref()`
silently resets when the page remounts (every navigation for most pages; for kept-alive plot pages, a project switch or an LRU eviction — `docs/UI.md` → *Kept-alive pages*); options must survive that.

- **Canvas pages** (anything using `useCanvasPanels`): per-panel options go in the panel's `state`
  object; canvas-level options go in the per-canvas **`shared`** bag via **`useViewState(shared,
  defaults)`** — declare every option in the one `defaults` literal and it persists automatically,
  with no per-field wiring. See `composables/useViewState.ts` and docs/UI.md → "Persisting view
  state — the three scopes".
- **Plain module pages**: image-table selection is already persisted by `ModuleLayout` (per
  `${module}|${setUid}`). For other page-level options, use the same pattern — a store-backed bag +
  `useViewState`, keyed by the module.

This is a hard convention: when adding a new page or option, the persistence is part of "done".
The bug class it prevents (plots reverting, selections vanishing on navigation) is easy to ship and
tedious to catch by clicking through — so put the option in the `defaults` bag from the start.

**The one carve-out: an option whose restored value has a SIDE EFFECT, rather than just describing a
view.** Restoring a chart type costs nothing, so losing it is pure annoyance and the rule applies.
Restoring a switch that spawns a process, occupies a GPU or starts a job is *doing the thing* — not
remembering a preference — and the user never asked for it in this session. Those stay session-only
(the Pinia store already outlives route changes, so navigating away and back does not lose them; only
a reload does, which is the right boundary). Live example and reasoning:
`stores/taskPreview.ts` → `enabled` / `pinned`. Don't "fix" one of these back to `localStorage`.

### Custom task:result handling

If a task sends back a result that needs frontend side-effects beyond the default filepath update, add a handler in `frontend/src/stores/ws.ts` inside the `task:result` block:

```typescript
// ws.ts — inside the `if (type === 'task:result')` block
const addedValueName = meta.valueName as string | undefined
const addedFilename  = meta.filename  as string | undefined
if (addedValueName && addedFilename) {
    // already handled generically — update img.filepaths[addedValueName] = addedFilename
}
// custom: update something else specific to your task
if (meta.myCustomField) {
    // e.g. update channel names, set a flag, etc.
}
```

The generic handler already covers the common case (`valueName` + `filename` → `img.filepaths` update). Only add custom logic for fields beyond that.

---

## 8. Wire up the route and navigation

### Route — `frontend/src/main.ts`

```typescript
import MyModule from './modules/MyModule.vue'

const router = createRouter({
  routes: [
    // ... existing routes ...
    { path: '/mymodule', component: MyModule, meta: { label: 'My Module' } },
  ]
})
```

### Navigation — `frontend/src/components/AppSidebar.vue`

Add an entry to the `navItems` array:

```typescript
{ to: '/mymodule', label: 'My Module', icon: 'pi-<icon-name>', tip: 'One-line tooltip.', requiresProject: true }
```

`requiresProject: true` greys out the item when no project is open. Use `false` for Settings-style pages that don't need a project. Pick the icon from `frontend/src/lib/iconLegend.ts` (`docs/UI.md` → *Icons*).

---

## 9. API category registration

The API endpoint `GET /api/tasks/definitions?category=X` reads specs by looking up the registered tasks (`_fun_name_map()`) whose `fun_name` starts with `X.` and whose JSON spec has a matching category.

**No explicit API registration step is needed.** Once the task is registered and its JSON has the right `fun_name`, the endpoint automatically serves it. The category grouping in the response is derived from the part before the `.` in `fun_name` (`cleanupImages`, `importImages`, etc.).

---

## 10. Common gotchas

**`api/src/` is not Revise-tracked.** Changes to `api/src/server.jl` or `api/src/sockets.jl` require a full server restart. Changes to `app/src/` (the Cecelia package) are hot-reloaded by Revise — except struct definitions and `include` statements, which also need a restart.

**Adding a Julia dependency.** Add it to `app/Project.toml`, then run `julia --project -e 'import Pkg; Pkg.instantiate()'` from the `api/` directory before restarting. The `api/` environment has its own manifest and won't pick up new deps automatically — the server will fail to precompile Cecelia until you do this.

**`fun_name` must be consistent.** The same string must appear in: the JSON spec's `"fun_name"` field, the `register_builtin_task!` name, and the `funName` field sent in the WS `task:run` message. The frontend derives `funName` from `TaskDef.fun_name` which it reads from the JSON spec. A mismatch between the map key and the spec field causes the task to be found by fun_name but dispatched to the wrong handler.

**Group param values arrive as a dict with string keys.** In Julia: `params["models"]` is a `Dict` (or JSON3 object) with keys `"0"`, `"1"`, … If you iterate entries, coerce with `String(k)`. See `cellpose_models_for_python` (`tasks/segment/cellpose.jl`) for the pattern.

**JSON3 yields `Symbol` keys, not `String` keys.** When reading `ccid.json`, always do:
```julia
raw = Dict{String,Any}(String(k) => v for (k, v) in JSON3.read(...))
```
without this, `get(raw, "filepath", nothing)` silently returns `nothing`.

**`proc.exitcode == 0` doesn't mean success on cancel.** libuv sets `exitcode = 0` for signal-killed processes. Always check `proc.termsignal == 0` as well.

**The frontend never has its own task JSON copies.** `frontend/src/tasks/definitions/` is intentionally empty. Specs are always fetched from the API. If you accidentally put a JSON there, the API copy is still used — but the stale file will confuse future contributors.

**Params are persisted to localStorage per (module, task) pair.** `TaskRunner` saves param values on function switch and on run. Users reopening the module will see their last-used values, not the JSON defaults. This is intentional — don't fight it, just make sure JSON defaults are sensible starting points.

---

## Module pattern
Every task = **co-located files, same base name**:
```
app/src/tasks/<category>/<name>.jl       # Julia: struct + _run_task implementation
app/src/tasks/<category>/<name>.json     # Param spec — single source of truth
app/src/tasks/<category>/<name>_run.py   # OPTIONAL: Python compute, run by path via run_py
```
The `.jl`/`.json` (and `_run.py` if present) filenames must match — `remove.jl` pairs with `remove.json`, `cellpose.jl` with `cellpose.json` + `cellpose_run.py`. Never bundle multiple tasks into one `.jl` file. The `_run.py` sits **next to** its `.jl` (not in the `python/` package); it's run by path, so it doesn't make `app/` importable Python. This mirrors the custom-module layout (`docs/CUSTOM_MODULES.md`).

The JSON spec is served to Vue via `GET /api/tasks/definitions?category=X` — Vue never maintains its own copy. Do **not** add task JSONs to `frontend/`. The `frontend/src/tasks/definitions/` directory is intentionally empty.

When adding a new task, also register it — one line after the struct in its `.jl`:
`register_builtin_task!("category.myTask", MyTask(); spec = joinpath(@__DIR__, "myTask.json"))` (§4).

**And emit QC** — every result-producing task MUST bank sensible QC via `write_qc` (an objective
`metrics` count + a `warn` finding for the bad case) and add cohort-comparable metrics to
`COHORT_METRICS`. This is mandatory, not optional; the only exemption is a task with genuinely no
objective signal (e.g. perceptual denoising), and it must be an explicit comment. Full guide + the
pattern: *QC — REQUIRED for every new task* above.

---

