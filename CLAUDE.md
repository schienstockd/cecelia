# Cecelia Feijoa — Project Guide

Cecelia: measure, group, track and compare cells in tissue and time-lapse images, with a record of how every number was made (Nature Communications 2025).
**Scope** — what is in, what is out: [README → Scope](README.md#scope); how a request gets in:
[CONTRIBUTING](CONTRIBUTING.md#how-a-request-gets-in). The
object model decides scope, not the field: don't default to immunology or intravital framing.
Stack: **Julia** (backend/WS server) · **Vue 3 + TypeScript** (frontend, WebGPU browser viewer) · **Python** (analysis env: cellpose/btrack/scanpy)

## How to read the docs without burning the context window

`docs/` is ~1 MB. **Read a slice, not a file.** For anything over ~40 KB:

```bash
grep -n '^#\{2,3\} ' docs/UI.md      # section index with line numbers — ~400 tokens
sed -n '1918,2137p' docs/UI.md       # then read only the section you need
```

- **Inventory lookups are a grep, not a read.** `docs/inventory/*.md` are flat bullet lists —
  `grep -n -i '<thing>' docs/inventory/FRONTEND.md` is the first lookup, not the last: grep the source too.
- **Two directories are excluded from default search — for different reasons.** Pass
  `--exclude-dir=archive --exclude-dir=todo` (grep) or skip `docs/archive/**` and `docs/todo/**`
  (Glob) unless you are deliberately going there. Together they are 1.6 MB and supply ~40% of doc
  grep hits on ordinary terms — measured at ~30% of the tokens a 20-grep discovery sweep returns.
  - `docs/archive/` (380 KB) — **not authoritative**, superseded by definition. Only open one if you
    want the historical ask.
  - `docs/todo/` (1.2 MB) — **authoritative but narrow**: a plan is reference for whoever is working
    *that* plan. It is reached **by name**, from a pointer (a code comment, `docs/TODO.md`, this file);
    349 code citations already do exactly that, so grep was never the access path. **Before designing
    anything, grep [`docs/todo/README.md`](docs/todo/README.md)** — a complete one-row-per-plan index
    with each plan's status — so you find a locked design instead of rebuilding it. Skipping that
    check is how a parked design gets re-derived. The index's completeness is test-enforced
    (`python/cecelia/tests/test_doc_index_convention.py`), so it can be trusted.
- **Area rules live in nested `CLAUDE.md` files, loaded on demand:** [`frontend/CLAUDE.md`](frontend/CLAUDE.md)
  (Vue/CSS + the two mandatory UI lookups), [`app/CLAUDE.md`](app/CLAUDE.md) (Julia conventions, tasks,
  `run_py`, `channel_indices`, ccid.json versioning). Don't duplicate their content up here.

## Doc index

**Keep the docs current — update the relevant file in the same change, not after.**

| Doc | Covers |
|---|---|
| [`INVENTORY.md`](INVENTORY.md) | Index → `docs/inventory/*.md`: what exists and where. **Check before building.** Add a line per new shared component |
| [`docs/ai-assist/GOVERNANCE_INDEX.md`](docs/ai-assist/GOVERNANCE_INDEX.md) | Index of the 18 governance / process docs (drift-prevention, reviewers, effectiveness log). Different noun than `INVENTORY.md` (process rules, not code components). **Check before writing a new governance doc** — add a row in the same commit |
| [`docs/MAP.md`](docs/MAP.md) | Task-first index of *where things live* — "I want to change how QC findings are reported / cancel a subprocess / add a resource pool." Skeleton; extend when the sweep uncovers a nav entry |
| [`docs/MAINTAINABILITY.md`](docs/MAINTAINABILITY.md) | The standard a change gets checked against — comment/docstring rules, cross-module contracts, file-responsibility rules. Checklist at the bottom. Update when a future audit finds a new pattern |
| [`user-docs/README.md`](user-docs/README.md) | **For users, not developers:** a map of every page, panel and feature, and the recipes. **Generated** — the tables from `navGroups.ts` + `lib/guides/mapData.ts` + `recipes.ts` (the same data as the in-app map), the prose from `user-docs/parts/*.md`; `utils/userDocs.test.ts` fails when it's stale (`npx vitest run -u src/utils/userDocs.test.ts`), and `utils/guideMap.test.ts` when a sidebar page has no map entry |
| [`FAQ.md`](FAQ.md) | Highlight reel of the *counterintuitive* why (AI-written, no Rust, browser-not-Electron). Punch lines only — detail stays in `docs/` |
| [`docs/ARCHITECTURE.md`](docs/ARCHITECTURE.md) | Layer boundaries, WS protocol, data-model contracts, log rail, repo layout, ports, OME-ZARR dual-format, hidden invariants. **55 KB — slice it** |
| [`docs/SCHEDULER.md`](docs/SCHEDULER.md) | Chain executor: per-image threading, resource pools, barriers, resume, event bus. **89 KB — slice it** |
| [`docs/HPC.md`](docs/HPC.md) | Running a task's Python on a SLURM/PBS cluster over SSH: settings scopes, cluster env install, dispatch at `run_py`, mirror, stages/cancel/reattach, schedulers, testing on a real site, troubleshooting |
| [`docs/RUNNER.md`](docs/RUNNER.md) | The detached task runner (dev only): process, lifecycle, routes, staleness, chain claims |
| [`docs/JOBS.md`](docs/JOBS.md) | Background jobs vs scheduler tasks: `jobs.jl` registry, process-kill primitives, data patches, export/import |
| [`docs/UI.md`](docs/UI.md) | Frontend conventions, component catalog, module pages, plots, design tokens. **255 KB — slice it.** Mandatory subsets: [`ui/PRIMITIVES.md`](docs/ui/PRIMITIVES.md), [`ui/COPY.md`](docs/ui/COPY.md) |
| [`docs/MODULES.md`](docs/MODULES.md) | Adding task functions and module pages; task JSON, registry, param widgets, composite pattern, the module file pattern. **118 KB — slice it** |
| [`docs/CUSTOM_MODULES.md`](docs/CUSTOM_MODULES.md) | User drop-in tasks: `<config_dir>/modules/`, `register_task!`, `/api/tasks/custom-modules` |
| [`docs/OBJECTMODEL.md`](docs/OBJECTMODEL.md) | Project/Set/Image hierarchy, disk layout, ccid.json shape, versioned fields, transactions, calibration. **41 KB — slice it** |
| [`docs/SEGMENTATION.md`](docs/SEGMENTATION.md) | Segmentation pipeline: class hierarchy, base/nuc label types, tiling, output zarr, staged stores. **146 KB — slice it** |
| [`docs/CLEANUP.md`](docs/CLEANUP.md) | Cleanup steps (AF correction, …): behaviour beyond each step's Methods sentence, as methods audits found it |
| [`docs/CLUSTERING.md`](docs/CLUSTERING.md) | Clustering steps: what the shared Leiden engine and each step do beyond the Methods sentence |
| [`docs/SPATIAL.md`](docs/SPATIAL.md) | Spatial steps (neighbour graph, …): behaviour beyond each step's Methods sentence, as methods audits found it |
| [`docs/TRACKING.md`](docs/TRACKING.md) | Cell tracking (btrack): gated-population input, track lineage in H5AD obs, vendored config. **90 KB — slice it** |
| [`docs/DATAMODEL.md`](docs/DATAMODEL.md) | AnnData conventions: `.h5ad` layout, feature names, `label_props`, mesh paths |
| [`docs/POPULATION.md`](docs/POPULATION.md) | Population manager & gating: pop types, transforms, `gating/{value_name}.json`, `pop_df`, gate↔track. **102 KB — slice it** |
| [`docs/API.md`](docs/API.md) | HTTP/WS surface: routing conventions, binary responses, route index, HTTP.jl v2 conventions. **183 KB — slice it** |
| [`docs/PLOTS.md`](docs/PLOTS.md) | **Adding ANY plot** — registry + `SummaryCanvas`, never a bespoke panel/route. Chart types, encoding model, renderer spec. **94 KB — slice it** |
| [`docs/ANALYSIS.md`](docs/ANALYSIS.md) | The Analysis board (`/analysis`): tabs, plates, persistence keys, plot-family registries, PDF/CSV export. **56 KB — slice it** |
| [`docs/NOTEBOOKS.md`](docs/NOTEBOOKS.md) | Notebooks Playground (`/notebooks`): Pluto engine, `CeceliaNb`, registry + snapshots, `/api/notebooks/*` |
| [`docs/DEV.md`](docs/DEV.md) | Branches, commits, PRs, tagging, `pixi run dev`, test categories + fixtures, **Windows compatibility helpers**. **75 KB — slice it** |
| [`docs/INSTALL.md`](docs/INSTALL.md) | Installation, Unix + Windows — the *how*. Needs review before production deployment |
| [`docs/SHIPPING.md`](docs/SHIPPING.md) | Distribution architecture — the *why*: Pixi/constructor + browser stack, update model, Python env + version pins. **40 KB — slice it** |
| [`docs/RELEASING.md`](docs/RELEASING.md) | Release *policy*: when to tag, rc-vs-release-vs-milestone, pre-1.0 versioning, cutting checklist |
| [`docs/USER_REPORTS.md`](docs/USER_REPORTS.md) | **A user sent a bug report** — private intake repo, triage against `main`, public issues, reply. Follow it for any report |
| [`docs/PROVENANCE.md`](docs/PROVENANCE.md) | How this software was built and how we know it works — field context, per-subsystem validation record, attribution + publication position. Longer version of the README's *How this software was built* section |
| [`docs/FUTURE.md`](docs/FUTURE.md) | **Non-goals**: built, measured or decided against — don't rebuild these |
| [`docs/ROADMAP.md`](docs/ROADMAP.md) | Temporary forward goals: phases + post-v1 backlog. Consult before starting a new phase |
| [`docs/MILESTONES.md`](docs/MILESTONES.md) | Append-only ledger of what landed and how it was packaged. Add an entry at each freeze/release |

### Where a note goes — four trackers, four jobs

- **`docs/TODO.md` — open work only.** Someone intends to do it. When an item is done, **delete it** —
  no "Fixed" log (git history, merged PRs and the auto-generated release notes already have it; a
  hand-maintained list caused recurring merge conflicts). Items are keyed by **title**, not a number
  (numeric IDs retired 2026-08-05 — half the code comments citing one pointed at a deleted item). Cite
  as `docs/TODO.md` → *Title*. **From code, prefer a permanent reference** — a `docs/<AREA>.md` section
  or a `docs/todo/X_PLAN.md` path, which cannot dangle when the work ships. There's a routing table at
  the top of TODO.md — check it before adding an entry.
- **`docs/FUTURE.md` — don't rebuild these.** Only something built, measured or decided against, with
  a dated decision by the maintainer or a measurement. Work waiting on a trigger goes in the owning plan's
  *Decisions*; a real gap is a TODO item. **A fact worth recording that nobody should act on is not a TODO
  item** — and not a FUTURE entry either, unless someone decided it.
- **`docs/todo/*_PLAN.md` — parked plans.** A standalone design doc for a feature too big for a TODO
  item: locked decisions + a phased build sequence + cross-file architecture. Created when a feature
  needs real design before/while building, when a topic is paused but the thinking must be preserved,
  or when code needs a stable pointer. Promote the durable parts into `docs/<AREA>.md` once built.
  **Excluded from default search** — find one via the complete status index in
  [`docs/todo/README.md`](docs/todo/README.md), which is also the convention doc. Add a row there in
  the same change that adds a plan; a plan absent from the index is invisible.
- **`docs/archive/` — do not act on anything in here.** Shipped feature briefs and one-off audits, kept
  as a record of what was asked (the project is openly AI-assisted; the asking is part of how it was
  built). **They are not documentation and nothing in them is authoritative** — a brief reads like a
  confident spec long after the design moved, was rejected, or shipped differently. Every file carries
  an `ARCHIVED` banner on line 1. If a grep leads you here, go find the current answer in
  `docs/<AREA>.md` or `docs/todo/*_PLAN.md`. When a brief's work lands, add an outcome note under the
  banner in the same PR. Convention: [`docs/archive/README.md`](docs/archive/README.md).

---

> **Going in circles or losing the thread:** if two+ rounds pass on one question without clear
> progress, or an important aspect keeps being deferred/glossed over, surface it explicitly for the
> user to decide (or add it to `docs/TODO.md` and move on) rather than pushing through.

## Before implementing anything — mandatory discovery step

Fresh context windows don't know what already exists — which is how we ended up with duplicates
(two shutdown buttons, hand-rolled zarr access, a private napari reader stack). Before writing any
code, find the existing implementation of everything the task touches:

1. Check the matching [`docs/inventory/*.md`](INVENTORY.md) for the canonical component/helper — use
   it, don't rebuild it. It's a **grep**, not a read.
2. Grep/find for the specific function, component, or pattern (a reader, a store, a base component).
3. Report what you found before writing code.
4. Build on what exists — only write new if the search genuinely comes up empty.
5. If in doubt: search, don't build.

Using a hand-rolled solution when a util or component already exists is a bug, not a style choice.
When you add a significant new shared component, add a line to the matching `docs/inventory/*.md` in
the same change.

**Rendering UI? The primitive catalog is mandatory** — see [`frontend/CLAUDE.md`](frontend/CLAUDE.md),
which loads automatically when you touch `frontend/`.

## Cite sources for non-trivial algorithms

Applies to **all languages**. When implementing a non-trivial or published algorithm — numeric
transforms, methods from a paper, code ported from a reference implementation — add a comment with the
**citation** (paper + DOI, and/or the reference-implementation URL) and, where feasible, **validate
against golden values** from that reference in the test suite. Reserve this for the parts where "is
this actually correct?" genuinely matters — not ordinary code or small helpers.

Example: `app/src/gating/transforms.jl` (logicle ← Moore & Parks 2012, cross-checked against
FlowUtils' `logicle_c`, golden values asserted in `app/test/runtests.jl`).

---

## Real-data visual validation for biological-signal work

The automated test categories check code correctness — that a function does what it's supposed to,
that a pipeline runs to completion, that the data model round-trips. They don't check scientific
correctness: whether a segmentation captured the cells that mattered, whether a track is a real
cell trajectory, whether a gate put the right population in the right bucket. When a numeric fit
or optimisation metric can't confirm that the intended *biological* signal was captured — and
that's usually true for segmentation, tracking, gating, and rendering — the bar is a documented
visual check on real data by whoever has the domain expertise. Documented durably: a test comment,
a note in the relevant `docs/<AREA>.md`, or the PR description. Not left in memory.

Segmentation is the case that showed why this matters: an accuracy metric computed without ground
truth pointed away from temporal smoothing; visual inspection on real intravital data showed
temporal smoothing was in fact what captured the cells. The metric was optimising something other
than the biological signal. Full record in [`docs/PROVENANCE.md`](docs/PROVENANCE.md).

---

## H5AD / cell-data access — always go through the readers/writers

**Never touch `.h5ad` (or its HDF5 internals) directly.** There are dedicated readers/writers in both
languages — one idiom: build a view, refine it, finish with a terminal verb. You read a labeled
DataFrame, you write a labeled DataFrame.

| | Julia (`app/src/label_props.jl`) | Python (`python/cecelia/utils/label_props_utils.py`) |
|---|---|---|
| **Read** | `label_props(img\|path) \|> select_cols/view_centroid_cols/filter_rows \|> as_df` | `LabelPropsView(path).view_centroid_cols().filter_by_label(ids).as_df()` |
| **Write** (append obs cols) | `label_props(path) \|> v -> add_obs(v, df) \|> save!` | `LabelPropsView(path).add_obs(df).save()` |

- No `h5open`/`HDF5.*` (Julia) or `h5py`/`anndata` (Python) on cell data, and don't read the whole
  table and filter in memory — push the selection into the view.
- **Every `.h5ad` write goes through `write_h5ad_atomic`** (`python/cecelia/utils/atomic_io.py`), creating
  one *or* rewriting one. Never `adata.write_h5ad(final_path)`. Same family for other durable output:
  `write_json_atomic`, `write_atomic`, `atomic_path`; Julia's counterpart is `write_atomic`.
- **One sanctioned exception — file *creation*.** Building a *new* `.h5ad` is the producing task's job
  and uses `anndata` directly; the view wraps an *existing* file.
- Deviating (e.g. a cheap one-attribute metadata peek) needs an **inline comment on that exact line**
  saying why. No silent raw access.

Enforced by `test_h5ad_access_convention.py` (Python side: only the listed sanctioned wrappers +
task creators may `import h5py` / `import anndata`). Full rule + rationale + truncated-HDF5 case:
[`docs/DATAMODEL.md`](docs/DATAMODEL.md) → *Reading and writing `.h5ad`*.

---

## Image / OME-ZARR access — always go through `zarr_utils`

**The same rule, for image data.** No bare `zarr.open` / `da.from_zarr` / `tifffile.imread` on image or
label stores, and never read NGFF `.zattrs` or OME-XML yourself. ONE set of readers —
`python/cecelia/utils/zarr_utils.py` (+ `ome_xml_utils.py`) — used by the pipeline tasks, the napari
bridge, and external consumers (coastal).

| Need | Use |
|---|---|
| Open an OME-ZARR (image **or** labels) as a level list | `open_as_zarr(path, as_dask=…)` / `open_zarr(path, multiscales=N, as_dask=…)` |
| **Write** a store | `with zarr_utils.staged_store(final_path) as staging:` — then `create_multiscales`/`open_multiscales_for_writing` on `staging`, **never** on `final_path` |
| **Compression** for any array you create | `compressor=zarr_utils.store_compressor(kind)`, `kind='image'` or `'labels'`. NEVER omit it, never hand-build a `Blosc`/`Zstd` |
| Resolve the series wrapper (bioformats2raw `0/` vs flat root) | `zarr_utils.series_base(path)` — structural, read-only |
| NGFF axes / per-axis scale | `read_axes(path)` / `read_scale(path)` |
| OME-XML parse / pixel unit / frame interval | `ome_xml_utils.load_ome_xml/read_pixel_unit/read_scale_from_ome_xml/read_time_increment` |

- **Don't copy these readers into a new module** or re-open a store you already opened.
- **Reads are read-only** — `zarr_data_to_list` only mutates on a WRITE-mode open.
- **The compressor is a decision, not a default**, and the two kinds need *opposite* settings — pass the
  right `kind`. Selectable in Settings → Storage; enforced by `test_store_compressor_convention.py`.
- **Never write a store at its final path — stage it.** A writer that opens the final path destroys the
  previous store then fills it over minutes; a cancelled re-run leaves `ccid.json` pointing at a
  truncated store, and on a single-level store the missing frames read as **zeros with no error**.
  Enforced by `test_store_staging_convention.py`.
- **One sanctioned exception — file *creation*,** via `zarr_utils.create_multiscales`.
- **`dask.array` is opt-in, and never at import time.** Reads are plain zarr: per-frame through
  `zarr_utils.read_timepoint`, whole-stack statistics through `intensity_utils.channel_histograms`
  (one plane at a time — faster and ~20× less RAM than the dask graph it replaced). No module under
  `python/cecelia/utils/` may import dask at load time (~0.5 s): a function that needs it imports it
  locally, and `zarr_utils.is_dask(a)` recognises a dask array without importing it. A task runner that
  reaches for `import dask.array` marks the line `# DASK-OK: <reason>`. Rationale + measurements:
  [`docs/todo/DASK_NARROW_PLAN.md`](docs/todo/DASK_NARROW_PLAN.md).

Enforced by `test_zarr_access_convention.py` + `test_dask_import_isolation.py` + the `zarr-access ratchet` testset in `app/test/suite.jl`
(Julia side: only `api/src/image_render.jl` may `using Zarr`). Full rationale + drifted-reader case +
compressor numbers: [`docs/SEGMENTATION.md`](docs/SEGMENTATION.md) → *Image / OME-ZARR access*.

---

## Spawning Python — always go through `run_py`

**Never spawn a Python subprocess by hand.** One launcher — `run_py` in `app/src/py_runner.jl` — for
every Python task runner and data-layer writer. It writes the params JSON to the run's task dir, sets
`PYTHONPATH=python/` (so runners `import cecelia.*` with **no `sys.path` bootstrapping** — a new
`sys.path.insert(... __file__ ...)` in a runner is a red flag), streams `[PROGRESS] n/total`, registers
the process for cancellation, and checks `exitcode` **and** `termsignal`. Signature, options and the
anti-patterns it exists to delete: [`app/CLAUDE.md`](app/CLAUDE.md) → *Spawning Python*.

Enforced by the `python spawn ratchet` testset in `app/test/suite/ratchets.jl` (only
`app/src/py_runner.jl` may spawn `python` by hand).

---

## Windows compatibility

**All code must run on Linux, macOS, and Windows.** Every item below has already caused a real bug —
use the named helper, never re-derive the platform branch inline: `python_bin_path()`,
`bioformats2raw_bin()`, `expand_user()` (never `Base.expanduser` — a silent no-op on Windows),
`ensure_config_dir()`, `agent_bin_path()`, `_kill_tree`/`free_port` (never inline
`kill`/`pgrep`/`taskkill`), `_path_bytes` (size on disk), always `joinpath()`, and **always pass `encoding="utf-8"` to
Python text I/O** (the default is cp1252 on Windows). Launcher logic lives in `pixi.toml` tasks, not
shell scripts. The full table — which helper, which bug, and why each one exists — is in
[`docs/DEV.md`](docs/DEV.md) → *Windows compatibility*. **Read it before writing any path, process, or
file-encoding code.**

Enforced by: `app/test/suite/ratchets.jl` (`bioformats2raw-bin ratchet`, `process-kill helpers
ratchet`, `python spawn ratchet` — only sanctioned owners may spawn those binaries) +
`test_utf8_encoding_convention.py` (every text-mode `open()` in `python/cecelia/**` and `app/src/**`
must pass `encoding="utf-8"`). The Julia helpers themselves have unit tests under
`app/test/suite/config.jl` + `observer.jl`.

---

## Testing

Write AND run the matching category in the same change as the code. All four run in CI on every OS.

| You changed… | Command |
|---|---|
| Julia package core (`app/`) — data model, persistence, task dispatch, param validation, scheduler/chain | `pixi run test-pkg` (add testsets to `app/test/suite.jl`) |
| A tracking, behaviour, clustering or spatial task (`app/src/tasks/`) — also | `pixi run test-harness` (planted data; not in `test-pkg`) |
| An API handler/adapter (`api/src/*.jl`) with logic worth pinning | `pixi run test-api` |
| Frontend logic — **extract it out of the `.vue` SFC into `frontend/src/utils/*.ts` first** | `pixi run test-frontend` |
| Python analysis-env code (`python/cecelia/**`) | `pixi run test-py` |

**A new test is evidence only once you have watched it fail.** For a bug fix, run it against the pre-fix
code (`git show origin/main:<file> > <file>`, run, restore) and confirm it fails for the stated reason.
**A fixture or fake for a parser, API or library is copied from that dependency's real output**, never
written from what the caller expects — a fixture invented to match the parser has passed three times.
Both rules are from [MicroClaw](https://github.com/Micro-Claw/microclaw) (`docs/todo/MICROCLAW_LESSONS_PLAN.md`).

**Any change to core package functionality ships with a test in the same change** — core = the data
model and its persistence, the versioned-variable convention, task dispatch, param validation. The
four specific obligations (ccid.json round-trip, versioned-field on-disk shape, task dispatch, one
bad-param case), the fixture conventions and the enforced fixture size cap are in
[`docs/DEV.md`](docs/DEV.md) → *Core-functionality test rule* / *Test data fixtures*.

Tests must **not** depend on the dev projects dir — use the committed `test-data/` fixtures via
`fixture_path(...)` + `have_fixture(...)`. Enforced on the Python side by
`test_dev_dir_leakage_convention.py` (no `CECELIA_DEV_DIR` reads, no `cecelia_conf()["dirs"]
["projects"]` reads, no hardcoded projects-dir paths). This is about tests only: sessions read the
projects dir freely (see *Dev dir config*).

**A test whose assertions depend on a property of the data (µm, still vs movie, markers, regions, 2D)
asks for it — `fixture_for(:cells, :calibrated, …)` — and gets a fixture that has it, or none. None →
add a request to `test-data/NEEDS.toml` and let the test skip; never test on a stand-in and note the
gap in the PR.** A reservation like "not run on <X> data" names the request id. [`docs/DEV.md`](docs/DEV.md)
→ *Ask for properties, not a path*.

---

## Git & commits

**Branch + PR for everything; never commit or push to `main`** (releases are tagged off `main` after
merge). **One change per PR, described in at most 150 words**, written to a file in its own step before `gh pr create`
(the Bash guard refuses the rest). Full conventions — branch naming, commit style, how PRs are opened, release tagging — in
[`docs/DEV.md`](docs/DEV.md).

**Agents: remind the maintainer about worktree cleanup.** When `pixi run bootstrap-worktree` prints its
cleanup nudge (how many worktrees can be removed now), or a PR of yours has just merged, relay it and
suggest `pixi run prune-worktrees` (report first, `--remove` on the maintainer's go-ahead). One line, not a menu — and
don't run `--remove` unasked. [`docs/DEV.md`](docs/DEV.md) → *Removing worktrees*.

**Found, not fixed → fix it, or file it if ordinary use hits it.** A small defect that changes no result is
fixed in the PR that found it, or dropped as minor. One that needs its own PR or the maintainer's answer gets an
issue, not just a line in the PR description, when it is a **wrong result** (a wrong value, plot, exported text or
run record) that ordinary settings, data and steps give, or was **hit** (met in a real run, not a case built to check
the code). Not filed: what only unlikely steps, an input nobody has or a documented limit gives; a missing test; a
defect in our own tools that broke no real night, commit or score.
`pixi run agent-found -- --where <path:line> --body-file <file>`. The file, at most 60 words above the line `---`:

```
<title: what goes wrong, in plain words>
Wrong result: <what comes out, what is right>      (or `Hit: <the run, log or report>`)
Who hits it: <the setting, data and steps>         (not needed with `Hit:`)
Fix: <if known>
---
<the evidence, any length: it stays in the local log>
```

One issue per cause: when open ones look alike, it lists them and files nothing until you add your place to one
(`--add-to N`) or say it is another cause (`--new-cause`). (Keep
the title in the file: pixi's task parser breaks on an apostrophe in a quoted argument.) The nightly fix window verifies it, and a fix
run or the maintainer picks it up; the issue closes with the bug. Then put its `#number` on the PR
line. A recital finding you didn't fix: say why it is wrong or
minor, its slug alone is not enough; a choice kept on purpose says why (by design, or the `docs/todo` plan that holds it). The Bash guard
blocks a `gh pr create|edit` body with an unpointed "left as is / out of scope / pre-existing /
not in this PR" line (`.claude/hooks/pr_leftovers.py`).

**Agents: "merge when green" ends the session.** Said by the maintainer, it means they are done with it. So before you set
the PR to merge, settle what is left: fix the small things in it, file a wrong result as above, file a part of the request
you did not do with `gh issue create` (one short issue), and drop the rest. After the merge, end with what landed: no question,
no list of follow-ups, no offer. Only what stops the merge and needs them goes in a last line `NEEDS YOU: <the decision>`. Work that has to wait for
the merge (updating a checkout, say) runs behind a background command that waits for it. The night scheduler closes the
session after 3 idle hours, window included ([`docs/DEV.md`](docs/DEV.md) → *Sessions close when you are done with them*).

**Agents: ask before every commit and before opening/pushing a PR — explicitly, each time; don't
commit or push proactively.** A "go ahead" to do the work is not approval to commit it.

**Agents: state your reservations BEFORE every commit — ONE prioritized list with fanout AND
convention-check findings woven in, evidence cited underneath.** Kiwi-shape: claims + references.
When asked to commit/push (or asked for the PR url — that request itself calls the commit):

```bash
pixi run recital -- --claim "<the commit subject>"
```

(No apostrophe in the claim: pixi's task parser fails on one before the script starts.)

`recital` (`python/cecelia/effectiveness/recital.py`) spawns the reviewers via `claude -p`,
emits their `_run` events **and** one `_finding` row per outcome-tag-requiring bullet
(`**confirmed**` / `**should reuse**` / `**reproduced**` / `**design flaw**` …) to the effectiveness log **atomically with the spawn**
(so nothing can be silently skipped in autonomous mode — the failure that motivated this
design was four consecutive reviewer runs where the parent skipped emission every time), and
prints the formatted recital body — evidence folds + tail lines already in place, each
outcome-tag-requiring bullet prefixed with a `[slug]` — to stdout. Weave the printed findings
into your prioritized reservations list, tag each with a `[slug: outcome]` pair from the
closed vocabulary (copy the slug from the recital body verbatim):

- `[<slug>: fixed_pre_commit]` — the fix is in the diff you're about to commit.
- `[<slug>: false_positive: <reason>]` — the finding is wrong; the reason says why, citing the code.
- `[<slug>: dropped_no_action: <reason>]` — right but minor; the reason says why it doesn't matter. `nobody hits
  this` is one, when the reviewer names no ordinary use that reaches it and you know none.
- `[<slug>: filed: #N]` — a **wrong result** in a file this branch doesn't change, filed with
  `pixi run agent-found`. The hook checks the file and the number; that ordinary use hits it is your word.

Shipping with a known finding is not an answer (`shipped_with_finding` is refused). A wrong result in a file
you did change is fixed here; if the fix needs the maintainer's decision, ask before committing, and if they
keep it, tag `dropped_no_action: the maintainer kept it, <why>`.

The reason is one line inside the tag (no `]`); the hook blocks a pair that needs one and has none,
and logs it on the resolution row. Nothing
reads the finding again once it is answered, so check it in the code before you call it wrong or minor.

**`plausible` fanout notes and `inferred` result notes need a tag too**: check each in the code, then
answer it. The other advisories (`potential duplicate`, `display`, plan `scope` / `answered` /
`unverified`) and the inventory, lint, changelog and licence checks need none.

Bare `[fixed_pre_commit]` / `[<outcome>: <reason>]` forms are still accepted for legacy /
un-slugged findings, but slug-paired form is preferred — the commit hook writes a
`_finding_resolved` row per pair, which is what turns the effectiveness rollup from runtime
telemetry into evidence (see [`docs/todo/FINDINGS_EMISSION_PLAN.md`](docs/todo/FINDINGS_EMISSION_PLAN.md)).

Then append the recital body to the commit message. Don't reassure or wait to be asked "any
reservations?". Recital saves its body to `$(git rev-parse --absolute-git-dir)/recital-body.md`
(each worktree has its own); append that file — don't capture stdout to a temp file and search
for it later. The body ends with `_Recital stamp: <branch>@<sha>_`; on an agent commit the hook
blocks a message with no stamp, or one stamped for a different change.

- **Fanout audit** catches **case-F fix drift** — a fix that leaves other divergent call sites broken.
- **Convention check** catches **convention drift** — a new helper/component/endpoint that duplicates an existing canonical or skips an existing framework, an untyped shape where an enum/struct exists, and comment content in the wrong home (`**wrong home**`, outcome-tagged like `**should reuse**`).
- **Result review** catches **silent wrong results** — a change that makes a number, a cell set, a channel or a unit wrong with no error. It runs only when the diff touches a result path (`recital.json`; prompt: `docs/ai-assist/RESULT_REVIEW.md`), in a copy of the staged tree, and reproduces what it can. A `**reproduced**` finding needs a tag: commit its repro as a test carrying `RESULT-REVIEW: <slug>` and fix the code in place, never the reviewer's test. The hook blocks a commit that changes such a test unless it tags the slug `false_positive`, which the nightly judge then checks. `--claim` is what it is told the change is for, marked unverified. Rounds that keep reproducing new made-up inputs against the same function (recital prints `_Repeat probing: …_`) → stop adding branches: `RESULT_REVIEW.md` → *When rounds don't converge*.
- **Plan review** catches **plan drift** — a parked plan (`docs/todo/*_PLAN.md`) whose account of the code is wrong (`**wrong claim**`), that rebuilds what exists or another plan designs (`**already exists**`), or whose decision, null or kill criterion fails at its own goal (`**design flaw**`); all three need a tag. A fresh read-only session, run only when the diff adds to a plan. **Run it before presenting a plan, not only at commit** — `docs/ai-assist/PLAN_REVIEW.md`.
- **Inventory check** (mechanical) catches **inventory drift** — a new shared file no `docs/inventory/*.md` names, or a new route missing from `docs/API.md` → *Route index*.
- **Maintainability lint** (mechanical) catches a task file pushed past 200 lines, incident history (dataset uids, dated authorship, phase codes, commit SHAs) in new comments, a `RESULT-REVIEW:` marker outside a file header or with an unparseable slug, a new test line reaching a fixture by path instead of `fixture_for`, and a hand-rolled shape with a canonical helper (`REUSE_RULES`: non-atomic write, own `git` subprocess, hand-built image path, `<table>`, …) — `docs/MAINTAINABILITY.md`. The reuse rules also run on every Edit/Write (`.claude/hooks/check_reuse_on_write.py`, exit 2 with the fix); a deliberate use carries `MAINT-EXEMPT: <reason>`.
- **Changelog check** (mechanical) catches a changed task default with no `CHANGELOG.md` line on the branch: a default changes results on re-run, so it belongs under *Read this first* (`docs/RELEASING.md`).
- **Licence check** (mechanical) catches a new dependency whose licence isn't GPL-3+ compatible: when the diff touches `pixi.lock`, `frontend/package-lock.json` or a `Manifest.toml`, every package that is new or relicensed and not plainly compatible is listed (`not GPL-3+ compatible`, or unknown — look it up). Advisory; an incompatible one is the maintainer's call.
- **Methods audit check** (mechanical) catches a step whose Methods text was checked against code the diff changes: `audit stale: <task>`. Re-read its text and tips against the new code in this PR, then re-hash the entry. Advisory.
- **Test value** (mechanical, runs beside the reviewers) catches **tests that can't fail**: `**passes on base**` — the change edits code and adds tests, and none of them fails on the code before it (watch it fail); `**untested**` — on a result path, mutants of the changed lines survive the tests that name the function (one finding per function, ≤ 20 mutants a file); `**no browser test**` — a `fix/*` branch changes a `.vue` file, `style.css` or a layout util and adds no `*.browser.test.ts` (a bug seen on screen gets a browser test that fails without the fix — `docs/DEV.md` → Tests → GUI). Passes-on-base covers frontend vitest files too. All three need a `[tv-…: outcome]` tag: add a test whose expected value comes from a definition, never from the code's own output — or `false_positive: <refactor / why the mutant changes nothing a caller sees>`. Nothing mutates it again after the merge. `docs/todo/TEST_VALUE_PLAN.md` → P4.

_Below is the older manual protocol (fallback if `pixi run recital` is unavailable):_

- `_Fanout audit: run_` (or `_skipped — docs-only diff_` / `_skipped — no modified code_` /
  `_no fanout audit needed_`)
- `_Convention check: run_` (or `_skipped — docs-only diff_` / `_skipped — no additions_` /
  `_skipped — tests-only_` / `_no convention check needed_`)
- `_Inventory check: run_` (or `_run — every new shared file and route is documented_` /
  `_skipped — no new shared files or routes_`) — mechanical, not a reviewer subagent; warns when the
  diff adds a shared util/component/handler file that no `docs/inventory/*.md` names, or a route
  `docs/API.md` → *Route index* doesn't list. A genuine one-off file opts out with an
  `INVENTORY-EXEMPT: <reason>` comment. See
  `python/cecelia/effectiveness/inventory_coverage.py`.
- `_Maintainability lint: run_` (or `_run — nothing flagged_` / `_skipped — no source files_`) —
  mechanical; a load-bearing line opts out with `MAINT-EXEMPT: <reason>`. See
  `python/cecelia/effectiveness/maintainability_lint.py`.
- `_Changelog check: run_` (or `_run — N default change(s), `CHANGELOG.md` updated_` /
  `_skipped — no default changed_`) — mechanical. See `python/cecelia/effectiveness/changelog_check.py`.
- `_Licence check: run_` (or `_run — N new package(s), all GPL-3+ compatible_` /
  `_run — no new or relicensed package_` / `_skipped — no lockfile changed_`) — mechanical. See
  `python/cecelia/effectiveness/licence_check.py`.
- `_Methods audit check: run_` (or `_run — N audit(s), none made stale_`) — mechanical. See
  `python/cecelia/effectiveness/methods_audit_check.py`.
- `_Test value: run_` (or `_run — nothing flagged_` / `_skipped — no added tests with a source change,
  no result path_`) — mechanical. See `python/cecelia/effectiveness/test_value.py`.

Missing any of the tails = that mechanism went dark. Don't reassure or wait to be asked "any
reservations?". Fanout audit catches case-F fix drift; convention check catches convention drift
(a new helper/component/endpoint that duplicates an existing canonical); the inventory check
catches a new shared file or route the next session's discovery grep won't find; the maintainability
lint catches the file-size and comment-history rules at write time. See
[`docs/DEV.md`](docs/DEV.md) → *Commits*.

**Convention-check findings need a tag too**: the hook blocks a commit whose `**should reuse**` or
`**wrong home**` finding has none. `**potential duplicate**` is advisory.

**Per-finding outcome tag — required, enforced by a pre-commit hook.** Every finding recital gives a
`[slug]` must carry an outcome tag. Preferred form is the slug-paired `[<slug>: <outcome>]` — copy the slug printed by
`pixi run recital` verbatim; the hook parses each pair and writes a matching
`_finding_resolved` row to `~/.cecelia-effectiveness/events.jsonl`, so the effectiveness rollup
can join it back to the pending `_finding` row and render evidence rather than just counts.
Legacy bare `[fixed_pre_commit]` / `[<outcome>: <reason>]` still accepted for un-slugged
findings.

The hook is a **git `commit-msg` hook** (`.githooks/commit-msg` → `.claude/hooks/check_commit_recital.py`),
so it reads the real message — `-m`, `-F`, editor — in the worktree actually committed to. It
checks for a matching outcome tag per finding, blocks the commit if any are missing, blocks if
any slug is tagged twice (the same finding can't have two outcomes) or `filed` for a file the branch
changes, and writes resolution rows
for each slug-paired outcome. **Activate once per clone: `pixi run install-git-hooks`** — the
Claude Code Bash guard (`.claude/settings.json` PreToolUse) blocks `git commit` into a cecelia
checkout until it's set, and blocks `--no-verify` / `-n` (commits into other repos pass).
**An agent's commit (`CLAUDECODE=1`, set by Claude Code) is blocked unless recital actually ran
for this change** — findings or not; never copy another commit's check trailer. A throwaway WIP commit uses `CECELIA_SKIP_RECITAL_CHECK=1`. It doesn't validate the
outcome itself — a wrong `false_positive` still passes —
but the disclosure step can't be silently skipped. That's what turns advisory into "advisory-with-teeth" for autonomous mode:
findings in the log become gradeable later (did shipped-anyway correlate with real bugs?)
rather than just noise in a text output the reader may not see.

**Every logged finding needs its tag — even one you fixed and trimmed from the message.** The
hook blocks the commit while any finding recital logged for this change (same parent SHA
**and** branch — parallel worktrees share a base SHA) has no `[slug: outcome]` pair in this commit
or an earlier one on the branch, and lists them by slug and `file:line`. Nothing closes a finding
for you: a fixed one says `fixed_pre_commit`, a minor one you leave says `dropped_no_action`.

**A merge of main needs no recital:** its changes were reviewed in their own PRs. The hook doesn't
ask for one, and `pixi run recital` skips it: reviewing main's code logs findings no commit can close.

Bypass with `CECELIA_SKIP_RECITAL_CHECK=1 git commit …` for real emergencies.

---

## Dev dir config — single source of truth

`cecelia-feijoa/.env` (git-ignored, machine-specific):
```
CECELIA_DEV_DIR=~/cecelia-feijoa/dev
```
`init_cecelia!` reads it automatically — no env var export needed; the `CECELIA_DEV_DIR` env var still
overrides it. `config_dir()` in `app/src/config.jl` is the **one resolver**: explicit arg →
`CECELIA_DEV_DIR` env → `.env` → `~/.cecelia` (installed-app default). Don't re-derive the path.

**The lab projects are readable.** Their directory is `[dirs] projects` in `<dev dir>/custom.toml`
(`grep -A3 '^\[dirs\]' ~/cecelia-feijoa/dev/custom.toml`). Read and `find` it with plain commands,
and run checks on real movies against temp copies (lab data is never committed). Don't `cat .env` to
find a path: auto mode denies it as a secrets read. A denial blocks that one command, not the
directory, so retry the read on its own before writing "can't access" anywhere.

```bash
pixi run dev     # supervises BOTH the Revise backend (:8080) AND the frontend — ONE command
```
`api/dev.jl` supervises the frontend too, so do NOT run `pixi run frontend` alongside `dev`.
`pixi run prod` = no Revise. `pixi run stop` stops all by port. Details, ports and the worktree-sharing
caveat: [`docs/DEV.md`](docs/DEV.md) → *Development environment*, [`docs/ARCHITECTURE.md`](docs/ARCHITECTURE.md) → *Repository layout*.
