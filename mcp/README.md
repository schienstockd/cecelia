# Cecelia MCP observer server

A [Model Context Protocol](https://modelcontextprotocol.io) server that gives Claude **read** access
to a running Cecelia project — project state, images, task logs, QC, lineage, populations, measures,
and the lab log — marks and navigation on the user's screen, and **writes taken only when the user
asks**: things added beside the user's own (populations, boards, figures, chains, notebooks, Blackboard
notes, lab-log lines), and changes only to what Claude added. Every tool and its kind (read / add /
edit / point / drive / plumbing) is listed in [`cecelia_mcp/tools.json`](cecelia_mcp/tools.json); see
*The no-mutation guarantee* below for why each write is recoverable.

Claude can **design** work but never **start** it: there is no `submit_task` and no way to launch a
chain run. That is the arc in [`docs/ai-assist/OBSERVER.md`](../docs/ai-assist/OBSERVER.md) — Phase 1
(observe) and Phase 2 (actionable assist) have shipped; `submit_task` / `adjust_params` /
`acknowledge_flag` remain deliberately **not** wired.

It's a **standalone stdio process** (Python + the [MCP SDK](https://github.com/modelcontextprotocol/python-sdk)'s `MCPServer`)
that talks to the Julia API over HTTP. It is separate infra, not part of the `cecelia` Python package
(one language per top-level dir) — but it imports one stdlib helper from it,
`cecelia.utils.loopback` (reach the app on whichever scheme it serves), so `python/` is on its
`PYTHONPATH` next to `mcp/`.

## Layout

```
mcp/
  cecelia_mcp/
    client.py    # read-only HTTP client + the ALLOW-LIST (stdlib only; the no-mutation guarantee)
    guidance.py  # what the server TELLS a session about its own toolset (see below)
    tools.json   # THE list of tools, each with its kind (read/add/edit/point/drive/run/plumbing)
    tool_kinds.py # loads tools.json; a kind → the tool's MCP annotations
    monitor.py   # pure session monitor: 10-attempts pattern + WS frame → observation (no I/O)
    wsclient.py  # thin WS listener that feeds the monitor from ws://…/ws
    server.py    # MCPServer — wires the client into the read tools + poll_observations + the additive writes
  tests/
    test_client.py    # stdlib unittest, HTTP mocked
    test_monitor.py   # the 10-attempts pattern + frame normalization (pure, no socket)
    test_server.py    # tool registration + the guidance guard (every tool is named; instructions stay small)
    test_guarantees.py # a promise in the prose must name the test that backs it (see below)
```

## The server briefs the session — `guidance.py`

`check my current project in cecelia` is a sufficient prompt. There is nothing to paste, because the
server carries its own instructions:

- **`SERVER_INSTRUCTIONS`** → `MCPServer(instructions=…)`, delivered in the `initialize` response and
  landing in the client's system prompt. It only has to get the assistant to the front door: resolve
  the project with `list_projects` (most-recently-opened first) — or with `find_object` when the user
  quotes a uid instead of a project — then call `get_session_briefing`.
  **Keep it short** — the observer is registered user-scope, so this is in context for every `claude`
  session on the machine, Cecelia-related or not. `test_server.py` holds the budget.
- **`BRIEFING_GUIDANCE`** → merged into `get_session_briefing`'s response as `guidance`. The long form:
  the grouping discipline before any cross-image figure, the add-only rules for boards, the
  designs-but-never-runs rule for chains, how to open. Costs nothing until a session opens a project.

Per-tool detail belongs in the tool's own docstring (also always in context); `guidance.py` is only
for what spans tools. **A new tool must be named there** or the assistant never offers it — enforced by
`GuidanceTest` in `mcp/tests/test_server.py`, with a three-tool exemption for the observer's own
autonomous-loop bookkeeping. The in-app agent is Kiwi, spawned against this same server with its own
system prompt (`kiwi_system_prompt` in `api/src/kiwi_turn.jl`) layered on top — the earlier standalone
autonomous "Ask Claude" pass and its separate `observer_prompt.jl` rules file were dropped.

### A promise must name the test that backs it

This prose is Python; the behaviour it describes is Julia. Nothing tied the two, so a promise could be
false for months — and one was: both this docstring and the guidance claimed the server "rejects …
rather than writing a board that renders blank" while the expander happily wrote one that did.
`tests/test_guarantees.py` holds the list of server guarantees the prose makes, each with the test that
proves it, and fails on a new unlisted one. Two rules keep it honest:

1. **State only guarantees the assistant ACTS on.** "Add-only, cannot rename or delete" changes what it
   tells the user; "the server refuses to write a blank board" changed nothing — it submits and either
   gets a 422 or doesn't. That sentence was deleted rather than tested. A guarantee that only reassures
   can be wrong, and being right buys nothing.
2. **Say what to DO, not what the server promises.** "A 422 names what was available — read it and
   resubmit" is worth more than any assurance, and cannot rot.

## Tools

The core routes, with what each returns. The complete list, with each tool's kind, is
[`cecelia_mcp/tools.json`](cecelia_mcp/tools.json) — a server refuses to register a tool missing there, and
its kind becomes the tool's MCP `readOnlyHint` / `destructiveHint`.

| Tool | Backing route | Returns |
|---|---|---|
| `get_project_info(project_uid)` | `GET /api/images` | name, kind, image count, sets, per-status breakdown |
| `list_images(project_uid)` | `GET /api/images` | every image: uid, name, status, set |
| `find_object(query, limit=50)` | `GET /api/objects/find` | which PROJECT a uid (or a name fragment) lives in — image, set or project. The only tool that takes no `project_uid`; it is how a uid quoted in a note gets one, instead of `list_images` over every project |
| `get_image_info(project_uid, image_uid, fields=None)` | `GET /api/images/meta` | `channelNames`, `sizeC`/`Z`/`T`, `physicalSizeX`/`Y`/`Z`, `labels`, `qc`, `runLog` (note: `get_image_notes`); `fields` = only those top-level keys |
| `get_image_notes(project_uid, image_uid)` | `GET /api/images/meta` | the user's note for the image |
| `get_qc_metrics(project_uid, image_uid)` | `GET /api/images/meta` | per-image QC flags/metrics |
| `get_task_log(project_uid, image_uid, fun, max_bytes=20000)` | `GET /api/images/tasklog` | raw log text for one task fn on one image — the newest `max_bytes`; a first line says when it was cut (`0` = whole log) |
| `get_task_history(project_uid, limit=100, image_uid="", fun="", output_name="")` | `GET /api/tasks/history` | `{count, total, truncated, history}` — recent runs, newest first; each row carries the run's `params` (tuning trail) and `outputName` (what it wrote); the filters narrow before `limit`/`total` and reach archived runs, so the params behind one output are one small read |
| `get_module_params(category="")` | `GET /api/tasks/definitions` | task param specs (valid ranges/defaults/types) for parameter suggestions; pass the category (fun_name prefix). Project-independent |
| `get_plot_catalogue(module="")` | `GET /api/plots/definitions` | plot types the board can render (chart types, data needs, scope modes) — to suggest a visualization. Project-independent |
| `get_cohort_qc(project_uid, set_uid, fun_name, value_name=None)` | `GET /api/qc/cohort` | per-set mean/SD + z-scored outliers over a task's banked metric; no `value_name` → `byValueName` map |
| `get_analysis_lineage(project_uid, image_uid="", set_uid="")` | `GET /api/analysis/lineage` | synthesized pipeline: per-image `steps` + seg/track/cluster/gating links, project chains/boards, roll-up |
| `get_methods_report(project_uid, set_uid="", run_id="", image_uids=None)` | `GET /api/analysis/methods` | draft Methods section (Markdown + parameter table) for a set, image list or chain run; who started each step, by recorded model |
| `get_populations(project_uid, image_uid="", set_uid="", value_names=None, pop_type="", fields=None)` | `GET /api/analysis/populations` | per-image population definitions: tree + gate geometry / filter rule (defs only; counts are the measure slice). `value_names` / `pop_type` / `fields` (per-pop keys) cut a whole-set reply MCP-side (`_narrow_populations`) |
| `get_measure_summary(project_uid, image_uid="", set_uid="")` | `GET /api/analysis/measures` | per-population phenotype (intensities+morphology) + motility summaries (median/quantiles/mean/n); gated pops else base |
| `get_behaviour_summary(project_uid, image_uid="", set_uid="")` | `GET /api/analysis/behaviour` | per-image HMM state distribution (fraction per state) + transition counts |
| `get_cluster_summary(project_uid, image_uid="", set_uid="", run="")` | `GET /api/analysis/clusters` (`run` filtered MCP-side) | per clustering run: n clusters, sizes, largest fraction, feature list (cell=clustPops, track=clustTracks), and per run a `profiles` entry (per-cluster n + z-scored feature means — the heatmap's matrix) |
| `get_region_clusters(project_uid, image_uid="", set_uid="")` | `GET /api/analysis/spatial` | per-image spatial region-clustering runs (regions.{suffix}: n regions, sizes) — neighbourhood-composition niches |
| `get_contact_stats(project_uid, image_uid="", set_uid="")` | `GET /api/analysis/spatial` | per-image pairwise cell-type contact log-odds (association/avoidance per population pair, with permutation z/p) |
| `get_spatial_patterns(project_uid, image_uid="", set_uid="")` | `GET /api/analysis/spatial` | per-image spatialPattern runs: per population the nearest-neighbour ratio vs random relabelling of the graph's cells (+ p), and a descriptive Clark–Evans R |
| `get_proximity_profiles(project_uid, image_uid="", set_uid="")` | `GET /api/analysis/spatial` | per-image proximityProfile runs: per population and distance band around a structure or signed across a region edge, its share of the reference cells (default: all cells of the segmentations that hold counted cells) in that band vs over all bands (log2 enrichment), plus per-population wave statistics (peak, centroid, FWHM, onset, order) |
| `get_chains(project_uid)` | `GET /api/analysis/chains` | whiteboard chains: wired templates (node DAG + task fns) + recent runs with node-outcome roll-ups |
| `suggest_chain(project_uid, image_uids, keep=None, retrain=False)` | `GET /api/chains/suggest` | a chain template built mechanically from what ran on the exemplar images — the same answer as the whiteboard's *From history…* dialog (final outputs to keep, conflicts to ask, gate steps). Read-only; Claude follows the dialog's steps and lists any change it makes, so its chain and the dialog's stay comparable |
| `get_repl_api()` | `GET /api/repl/api` | notebook/REPL data-access surface: the read accessors + their live docstrings + the `docs/REPL.md` cookbook (write rules). Read before generating `using Cecelia` code. Project-independent |
| `get_session_briefing(project_uid)` | `GET /api/observer/briefing` | session startup context: project name + image count + `excludedCount`, flagged images (warn/fail QC — each with `included`, each finding with its `fun`), recent lab-log entries (7 days), and the `guidance`. Call first when a chat begins |
| `read_lab_log(project_uid)` | `GET /api/lablog` | the full lab-log markdown |
| `get_recent_logs(level="", source="", limit=100)` | `GET /api/logs/recent` | recent console records `{seq,ts,level,source,message,detail?}` — where a Julia-side task crash lands (not in `get_task_log`). `detail` is the stacktrace; `source` is which process spoke (`backend`/`napari`/`preview`/`runner`/`notebooks`) |
| `poll_observations(project_uid)` | *(in-process, WS-fed)* | `{observations, stats}` since the last poll — the "sit next to me" signal (see below) |
| `set_observer_active(active)` | *(in-process)* | the off switch — stop/resume surfacing; counting continues while off |
| `get_observer_stats()` | *(in-process)* | session throttle/cost state without draining (surfaced count, cap, throttled, token estimate) |
| `append_lab_log(project_uid, lines)` | `POST /api/lablog/append` | **write** — appends a dated `[Claude]` entry, append-only |
| `create_notebook(project_uid, name, cells, description="")` | `POST /api/notebooks/write` | **write** — serialises Julia `cells` into a runnable Pluto notebook (env-activation cell prepended, snapshot v1). Create-only (409 on an existing name); the user then edits/owns it in Pluto |
| `add_analysis_board(project_uid, name, plots, template="", compare_by="")` | `POST /api/boards/add` | **write** — ADDS one Analysis board (a figure on `/analysis`). Add-only: cannot modify, rename, reorder or delete a board, so it lands beside the user's own and is one click to delete. `compare_by` is what it compares across images — `"per_image"`, `"summarised"`, or an image ATTRIBUTE name (`"Mouse"`, or `"Treatment,Mouse"`); omitting it gives a single-image board, not a cross-image figure. 409 on a duplicate name; server-**validated** against the project (unknown plot id / chart the spec doesn't offer / measure it doesn't carry / population that doesn't exist / a `popType` that cannot reach the named populations / an attribute the project lacks → 422 naming what was available), because a bad `tkey` renders an EMPTY panel with no error. NOT `/api/projects/boards`, the browser's whole-document autosave |
| `add_to_canvas(project_uid, set_uid, plots, page="workbench", entry="", section="")` | `POST /api/canvas/add` | **write** — ADDS plots to ONE page's canvas of ONE named set (`page`: the Workbench, `/workbench`, by default, or a module page's key, which takes its own summary plots only), never the active set. Create-only: cannot move or remove a unit; a plot's `replaces` swaps one of the agent's own earlier units in place. `plots` as in `add_analysis_board` plus the Workbench's own views (`runs`, `populations`, `analysis`, and `scratch`: a figure or table from `run_scratch`, shown as not kept); no clustering views, no `compare_by` (the Workbench's own control). `entry` + `section` make the add one round of a Blackboard thread (the section must already be in the entry's text; the Workbench's Rounds view groups by it). 404 on an unknown set, 422 on a plot the Workbench cannot show or a thread the Blackboard does not have |
| `add_gate(project_uid, image_uid, value_name, name, gate, parent="root", colour="#22c55e", dry_run=False, parts=None)` | `POST /api/gating/pop/add-gate` | **write** — ADDS one gated population (a PROPOSED gate, stamped `createdBy`, ✦ in the manager) under an existing parent; a split adds one per part, `parts` `[{part, name?, colour?}]` naming / colouring each. 409 on a taken name, 404 on a missing parent, 422 on a bad column / transform / geometry — before anything is written. `dry_run` = the counts, nothing written |
| `add_boolean_pop(project_uid, image_uid, value_name, name, op="and", pops=None, not_pops=None, parent="root", colour="#22c55e", dry_run=False)` | `POST /api/gating/pop/add-boolean` | **write** — ADDS one COMBINED population (`pops` and/or-ed, minus `not_pops`, ∩ parent — "qc but not OTI"), stamped like `add_gate`. 404 on a missing parent / term, 409 on a taken name, 422 on a bad name / operator / loop. `dry_run` = the counts |
| `add_filter_pop(project_uid, image_uid, value_name, name, conditions, parent="root", colour="#22c55e", dry_run=False)` | `POST /api/gating/pop/add-filter` | **write** — ADDS one FILTER population (`conditions` `[{measure, fun, values}]` AND-ed on cell columns (raw values; centroid_* in the gates' unit), ∩ parent), stamped like `add_gate`. 404 on a missing parent, 409 on a taken name, 422 on a bad name / operator / value / column. `dry_run` = the counts |
| `add_cluster_pops(project_uid, image_uid, value_name, run, groups, pop_type="clust", dry_run=False)` | `POST /api/gating/pop/add-cluster-pops` | **write** — GROUPS one clustering run's clusters into populations (`groups` `[{name, clusters, colour?}]`, several clusters each), written to every image of the run, stamped like `add_gate`. 404 on an unknown run, 409 on a taken name or a cluster another population of the run holds, 422 on a bad name / id / a cluster in two groups — checked on every image first. `dry_run` = per-group counts + `unassigned` |
| `set_cluster_pops(project_uid, image_uid, value_name, run, groups, pop_type="clust", dry_run=False)` | `POST /api/gating/pop/set-cluster-pops` | **write** — REGROUPS cluster populations CLAUDE made (`groups` `[{path, clusters?, name?, colour?}]`, `clusters` the whole new list), every image of the run; the grouping is checked as it will be after the call. 403 on the user's, 409 `cluster_taken` against a population not being changed, 422 on a bad id / path. `dry_run` = the counts |
| `set_gate(…, path, gate=None, dry_run=False, name=None, colour=None)` / `delete_gate(…, path, dry_run=False, pop_type="flow")` | `POST /api/gating/pop/set-own-gate` / `delete-own` | **write** — move / rename / recolour (one split part at a time) / remove a population CLAUDE made; 403 `not_claude_made` for anything at or under `path` the user drew — and, for `set_gate`, any combination built on it |
| `copy_gating(project_uid, source_image, target_images, value_name, pop_type="flow", replace=False, dry_run=False)` | `POST /api/gating/pop/copy-own` | **write** — puts one image's whole gating tree on others, stamped like `add_gate`. An image that already has gating is skipped with the reason; `replace` overwrites one only when every population there is CLAUDE's and unread by a run. `dry_run` = the same reply |
| `gate_histogram`, `gate_plot`, `gate_cells_view(…, pops?, z?, region?)`, `gate_examples(…, pop \| parent+gate, mode=boundary\|random)`, `gate_stats` | `GET /api/gating/summary`, `plot-image`, `cells-image`, `examples`, `stats` | the distribution, the plot, the cells in the image (zoomed, several pops of any type — gates, clusters, regions — in their colours), example crops just inside / outside a cut, the counts. The whole gating toolset is ONE definition (`gating_views.py`) registered by both servers |
| `create_chain(project_uid, name, nodes, edges, start_targets=None)` | `POST /api/chains/create` | **write** — authors a whiteboard chain TEMPLATE (the wired task DAG). Create-only (409) + server-**validated** (unknown task / dangling edge / cycle / out-of-range param → 400 naming the offender). Params may be sparse. **There is no tool to run it** — the user launches it from the whiteboard |

## Live observation — the 10-attempts pattern (Slice B)

Beyond the on-demand reads, the server keeps a **session monitor** fed by the API's WebSocket event
stream (`ws://…/ws`, best-effort — reconnects on its own, never blocks the read tools). It watches for
patterns the user is too close to notice and exposes them through **`poll_observations`** — a *pull*
tool Claude calls periodically while watching a project (MCP is client-pull; unsolicited server→client
push is a later slice). Each poll returns `{observations, stats}`, where `observations` is a
(usually empty) list of:

- **`repeat_attempts`** — the same function has run **>3 times on one image this session**
  (`imageUid`, `fn`, `attempts`, `completed`/`failed` tallies, `lastOutcome`). The core signal.
  Counting is session-scoped and **launch-path-agnostic**: whiteboard chain nodes and module-page
  single tasks land in the same tally (both terminal outcomes are counted once each).
- **`image_note_added`** — the user added a note to an image (`imageUid`, `note`).
- **`lab_log_entry_added`** — a user (non-`[Claude]`/`[Cecelia]`) lab-log entry appeared (`summary`).

The monitor is pure and unit-tested (`tests/test_monitor.py`); the WS listener only decodes frames and
feeds it. The connection is receive-only — no mutation path is added.

### Throttle, token cost & off switch (Slice C)

To bound token cost (the doc's honest caveat: heavy sessions can be ~10× the ~10-20-event estimate),
the monitor caps how many observations it surfaces per session (`surfaceCap`, default 20). Once the
cap is hit it **goes quiet**: `poll_observations` returns no new `observations`, and the suppressed
patterns are appended to the **lab log** silently instead (a single compact `[Claude]` block) — so
nothing is lost, but no chat tokens are spent narrating them. `stats` (also via `get_observer_stats`)
reports `surfacedCount`, `surfaceCap`, `throttled`, `enabled`, and an `estimatedTokens` running gauge
(surfaced × ~2.5k — an estimate; the server can't see Claude's real usage). **`set_observer_active(false)`**
is the off switch: surfacing stops but attempt counting keeps running, so re-enabling resumes with full
history.

## The no-mutation guarantee

Every request goes through `ALLOWED_ROUTES` in `client.py`. Its writes, each commented there:
`POST /api/lablog/append` (append-only); `POST /api/notebooks/{write,describe,revise}` and
`POST /api/blackboard/{create,revise}` (create-only, or snapshot-then-overwrite so the old version is
restorable); `POST /api/blackboard/{status,outcome,section-outcome}` (metadata only; a section verdict
never replaces a person's); `POST /api/chains/create` and `POST /api/boards/add` (create-only +
validated); and `POST /api/observer/labarchives/set` (replaces the LabArchives context sidecar).
The `POST /api/viewer/*` and `/api/push/target` routes write nothing to disk: they draw marks, move
the viewer, or register where to push. No allow-listed route can edit or delete the user's project data (no
h5ad, ccid.json, a gate or figure the user made, or an existing chain or board); the gate and figure
routes that change or delete refuse anything Claude did not make. A call to any other
route raises `DisallowedRoute` — so if a future tool ever wires in a mutating route, the test suite
fails loudly rather than a project being silently mutated. `test_client.py` asserts the exact write
set, and changing that list is the deliberate gate on widening what Claude can do.

### Claude designs; the user runs

There is no `run_chain` / `submit_task` tool, and adding one is not a small decision — a chain run's
nodes replace the store/h5ad for their `value_name`, so it would be the first action here that can
destroy results. Today that boundary is enforced by the **transport**, not by a rule: launching a
chain is the WebSocket message `chain:run` (`api/src/sockets.jl`) with no HTTP route at all, and this
client speaks only HTTP. `test_client.py` and `test_server.py` pin both halves (no launch route
reachable, no launch tool registered).

Two related routes are also deliberately absent: `/api/chains/save` (an unguarded overwrite — that
one is the whiteboard saving the user's own canvas) and `/api/chains/{rename,delete}`. Renaming or
removing the user's chain is an in-place mutation; both are GUI-only. A "revision" from Claude is a
NEW chain beside the original, which the user compares on the canvas and then keeps or deletes.

Note what makes that cheap for chains specifically: a `ChainRun` stores a **content-hashed copy** of
the template it ran, so past runs are unaffected by any later edit, rename or delete of a template.
Chains need no snapshot/versioning of the kind notebooks have — see `docs/SCHEDULER.md` →
*Template vs run record* and *Who may author a template, and who may run one*.

### Exploring: `run_scratch` (cecelia-autonomous)

The observer never runs code. The plugin's other server, `cecelia-autonomous`, offers `run_scratch` in GUI
mode and no-GUI chat (never the eval runner): Python with state against the project open in Cecelia,
each call approved by the user. The kernel (`python/cecelia/scratch/kernel.py`) is a child of that MCP
server (`cecelia_mcp/scratch.py`), so it is per Claude session and exits with it; it starts with `cc`
(the project view, `cecelia_client.ProjectView`), `SCRATCH` (`<project>/scratch/<session>/`, which export
skips), `pd`, `np`, the readers, `show_layer` and `preview_task` (a segmentation task on one region, through the
task preview's worker). A call that makes labels and shows none says so (`labels_not_shown`). The reply names files it wrote in scratch, its own writes elsewhere
(an audit hook) and files anyone changed in the project during the call (an mtime walk that skips
stores). Each call is logged, with its code, to `<scratch>/_calls.jsonl`. Scratch is a working folder: a session's
folder nothing wrote to for 30 days is deleted when a kernel next starts on the project (logged in
`scratch/_swept.jsonl`). Scratch finds a number and is not kept: before answering, the agent promotes the
code behind each number it reports (`promote_scratch`, below), and a reply that returned something or
wrote a file says so in `kept`. Plan: `docs/todo/AGENT_SCRATCH_PLAN.md`.

To show the user what it drew, the agent puts a scratch figure or table on a set's Workbench
(`add_to_canvas`, view `scratch`): served by `GET /api/scratch/file`, only from inside `scratch/`
once symlinks are resolved, marked **Scratch** (not kept), left off when the Workbench is sent to a
board. Plan: `docs/todo/SCRATCH_VIEWS_PLAN.md`.

`promote_scratch` keeps what scratch found: the agent's self-contained code becomes a set-scope module
`analysis.<name>` in the user's modules folder (`cecelia_mcp/promote.py`) and runs once on a set through
`run_task`, under the same rules. Its tables land in `<project>/analyses/<name>/<run>/`, which an export
carries, and the run records its code like any dropped-in module. See `docs/CUSTOM_MODULES.md` → *Kept analyses*.

## Running it

1. Start the Cecelia backend: `pixi run dev` (serves the API on `:8080`, or your port slot's port — the MCP follows it unless `CECELIA_API_URL` says otherwise).
2. Start this server: `pixi run mcp` (stdio). Override the API with `CECELIA_API_URL`.

### Wire into Claude Code

**You don't have to do this by hand.** Kiwi → Assistant has a **Set up** / **Fix** button on the
Terminal row: it POSTs `/api/observer/register`, which installs the **Cecelia Claude Code plugin**
(`claude-plugin/`: this server plus the caller hook that stamps model + session on Claude's writes)
with every machine-specific value resolved, so plain `claude` gets the tools in every session. **Fix**
is the re-sync after a move, reinstall or port change, and also replaces an old
`claude mcp add-json` registration. The config file it uses for the *in-app* agent is
`<config_dir>/observer-mcp.json` (`api/src/observer_api.jl` → `_write_observer_mcp_config`), which
also works as `claude --mcp-config <path>` for a single session. See
[`../docs/ai-assist/OBSERVER-SETUP.md`](../docs/ai-assist/OBSERVER-SETUP.md). The manual route below
gives the tools **without** the caller hook, so Claude's writes are stamped without a model; use it
only when you'd rather edit the config yourself.

Add to your Claude Code MCP config (adjust the absolute path to this checkout):

```json
{
  "mcpServers": {
    "cecelia-observer": {
      "command": "pixi",
      "args": ["run", "mcp"],
      "cwd": "/home/dominik/cc-workspace/cecelia/cecelia-feijoa"
    }
  }
}
```

Then, with a project open, ask e.g. *"describe my project"*, *"what failed on image 7?"*, or
*"note in the lab log that I switched cellpose diameter to 30 because the nuclei were undersegmented."*

## Tests

`pixi run test-mcp` — stdlib `unittest`, HTTP mocked, no server required.
