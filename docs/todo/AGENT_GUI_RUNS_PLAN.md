# Agent runs in a GUI session: plan

**Status:** built (2026-11-28) — P1–P3 in one PR; not yet used in a real session. Checked against the
code twice before building; the second pass found D4 mostly built and the chain pre-flight weaker than
`run_replaces` (see *Second check*; the pre-flight now uses it too). Open questions answered by the builder's defaults (end of file).
**2026-12-03:** a measure run Claude starts no longer moves `_active`, so a segment + measure into a new
set runs, and measuring or tracking into a set Claude made runs (`aiMade`); see *What D3 refuses*.
**2026-12-28:** a first track measures on the user's tracks, motif discovery and lens queries run (#3074).
Code: `mcp/cecelia_mcp/gui_mode.py`, `autonomous.py` (`gui_project`, `check_writes`), `run_write_check`
(`app/src/tasks/chain/preflight.jl`) behind `POST /api/tasks/write-check`, `adoptsForeignTask`
(`frontend/src/utils/runningTasks.ts`), the plugin's second server (`plugin.json` 1.1.0).

## Second check (2026-11-28)

- **D4 is mostly built.** Every task/chain frame is broadcast to every socket (`api/src/sockets.jl`
  `_broadcast_task` → `broadcast_ws`). Chain nodes from any socket already get a live row
  (`stores/ws.ts` `chain:node:*` → `addFromChainEvent`). `adoptInFlight` (`ws.ts`) already pulls the
  scheduler's in-flight set into the list, but only on (re)connect and project switch. The gap is single
  tasks only: `task:status` for an unknown id hits `setStatus`'s `if (!t) return`. Fix = an unknown id
  triggers a (debounced) `adoptInFlight()`.
- **The chain pre-flight did not catch the case that started this** (fixed since: it calls
  `run_replaces` with the resolved params). `/api/chains/preflight` warned "replaces the existing" only for image versions and label sets
  (`_preflight_fields` returns `nothing` for other namespaces), so a `clustRegions` / clustering / HMM
  re-run under an existing name passed silently — for the user's own chain runs too. `run_replaces`
  covers those (it also reads the run log), so D3 and the pre-flight both use it.
- **D2 holds.** `caller_hook.py` never emits `permissionDecision`, and `observer_plugin.jl` writes
  `enabledPlugins` / `pluginConfigs`, no allow-list.
- **New cost for D1:** `autonomous_server.py` also registers the whole gating and figure toolsets
  (`register_gating_tools`, `register_figure_tools`). Added to the plugin as-is, the GUI session gets
  every gating/figure tool twice. GUI mode registers only `get_lock`, `run_task`, `run_chain`, `wait_*`.

## Goal

Let Claude, co-driving with the user in the GUI (observer plugin), **start** a task or chain run
instead of only designing a chain the user then presses Run on. Narrowly: only runs whose every output
is a **new** name, and only with the user approving each call.

Trigger: in a co-driving session Claude had to hand over a one-node chain (`clustRegions`, new suffix
`gBT`) for the user to press Run on. The design step was real work; the press was not.

## Where things stand (checked 2026-11-28)

| Piece | Where | State |
|---|---|---|
| Observer cannot start work | `mcp/cecelia_mcp/guidance.py:56-58`, `mcp/tests/test_server.py:327` `test_no_tool_can_start_work`, `docs/inventory/MCP.md` | By design: launching is a WebSocket message and the observer speaks HTTP only |
| Autonomous server | `mcp/cecelia_mcp/autonomous.py`, `autonomous_server.py` | Has `run_task` / `run_chain` / `wait_*`, a project lock (`CECELIA_MCP_PROJECT`, unset = refuse all), an optional output prefix, and refuses `overwrite=true` without the prefix (`autonomous.py` `output_name_violations`). Meant for disposable projects, plus `pixi run chat` (no GUI, `HEADLESS_MODE_PLAN.md` D2) |
| AI switch | `api/src/server.jl:962-969` (`_from_claude` + `ai_refusal`) | AI off refuses every Claude request, WebSocket upgrade included |
| Authorship | `caller_stamp()` / `author_stamp()` | Runs started by Claude are stamped with model + session |
| What a run replaces | `run_replaces(fun_name, img, params)` (`app/src/run_log.jl:468`) | Already answers "does this run overwrite something that exists" per task |
| Task Manager | `frontend/src/stores/tasks.ts` `setStatus` (`if (!t) return`), `stores/ws.ts` | A run started from another socket gets no live row; it appears only after a reconnect or project switch |

## What a run can damage

- **Re-using a name silently overwrites.** `clustRegions`, cell clustering and HMM (`colName`) have no
  `overwrite` param: the same `valueNameSuffix` / `colName` rewrites `regions.<suffix>` etc.
  (`docs/audit/agent-sandbox-value-name.md` L2). The `overwrite=true` guard does not catch these.
- **Measure runs move `_active`** (L1; `measure_labels.jl`, `tasks/task/composite.jl`), so the user's
  next session opened on Claude's measured segmentation. Since 2026-12-03 only the user's own measure
  runs and the image-version writers still do (see *What D3 refuses*). A plain segmentation does not
  (`register_label_files!` passes `set_active = false`, `segmentation.jl`). `labels` / `label_props`
  writers overwrite and never version (`app/CLAUDE.md`, versioned variable pattern), but a taken label
  name is refused unless `overwrite = true` (`assert_labels_free`).
- **vN versioning does not help.** `keep_previous_version()` covers only the pixel writers, and nothing
  forces it on for agent runs.
- **GPU contention.** The `gpu` pool has limit 1, so a Claude cellpose run queues the user's own.

## Proposed decisions

### D1: reuse `cecelia-autonomous` in the GUI session, in a "GUI lock" mode
No new server. The plugin adds the autonomous server; in GUI mode its lock is the project the user has
open (or each call's project, checked against the open one; see open question 1), with no prefix.
Rejected: a per-session grant in Preferences (repeats the AI switch), and an in-app "Claude wants to
run X — Allow?" dialog (a pending-request store, a WS frame, a dialog, its mount, an `AI_SURFACES`
entry; mostly repeats Claude Code's own per-call prompt). See costs below.

### D2: approval is the existing per-call prompt
Claude Code asks before every tool call and the app writes no MCP allow-list, so each `run_task` is
approved by the user at the keyboard. This is the gate `HEADLESS_MODE_PLAN.md` D2 already accepts.
`docs/ai-assist/OBSERVER.md` Phase 2 ("human confirmation on every action") and the co-driving audit
("Launch step: ask with cost", `docs/archive/OPUS_AUDIT_CLAUDE_CO_DRIVING_REPORT.md:77`) point the
same way.

### D3: two hard refusals in GUI mode
1. **Any run where `run_replaces` is not `nothing`.** Covers the silent-overwrite tasks without a
   per-task list. Needs a dry-run route so the MCP side can ask before submitting.
2. **Any task that writes `labels`, `label_props` or `filepath`** (segmentation, measure, pixel
   cleanup). These change what the user's images open on. *Superseded (2026-11-30): narrowed to what
   changes the user's results or what their images open on — see* What D3 refuses, as built.

The refusal message names a free name to use instead, as the autonomous server already does.

### D4: the run shows up live in the Task Manager
Adopt unknown run ids in `stores/tasks.ts` / `stores/ws.ts` when a frame arrives for them, for single
tasks and chain nodes (`chain:node:*`, not yet checked). Without this the user cannot see or cancel
Claude's run without reloading, which defeats D2.

### D5: guidance and the guarantee test change together
`guidance.py`'s "nothing here can START it" and `test_no_tool_can_start_work` are the code-level form of
the old stance. Rewrite both in the same change, so the test pins the new boundary (GUI mode exposes
`run_task` / `run_chain`; it still refuses D3) rather than being deleted.

## Costs (touchpoints, counted by the review agent)

| Option | Code | Tests | Docs | Total |
|---|---|---|---|---|
| Keep as is | 0 | 0 | 0 | 0 |
| **D1–D5 (recommended)** | 7 | 4 | 3 | ~14 |
| + per-session grant | +~4 | | | ~18 |
| + in-app Allow dialog | +~5 | | | ~19 |

Code: `mcp/claude-plugin/cecelia/.claude-plugin/plugin.json` (add the server, bump the version),
`autonomous.py`, `autonomous_server.py`, `guidance.py`, `server.py`, a dry-run route for `run_replaces`
(`api/src/task_validate_api.jl` plus registration), `frontend/src/stores/ws.ts`.
Tests: `mcp/tests/test_server.py`, `mcp/tests/test_autonomous.py`, a `ws.ts` test, a Julia route test.
Docs: `docs/inventory/MCP.md`, `docs/todo/HEADLESS_MODE_PLAN.md`, `docs/ai-assist/OBSERVER.md`.

## Phases

- **P1:** D3's dry-run route + refusals in `autonomous.py` (unit-tested, no GUI change).
- **P2:** D4 live adoption of foreign single-task ids (chain nodes already work; see *Second check*).
- **P3:** D1 GUI-lock mode + plugin wiring + D5 guidance/test rewrite. Ship only after P2.

## What this reverses

No recorded decision (agent-overnight is parked, and is about unattended runs). It reverses the
code-level stance in `guidance.py`, `test_no_tool_can_start_work`, `docs/inventory/MCP.md` ("never in a
GUI user's session") and `HEADLESS_MODE_PLAN.md` gap 2. Kiwi is unaffected: it gets read tools only
(`tools.json` `_about`).

## Open questions — the defaults built (change if they turn out wrong)

1. **Lock: each call's project is checked against the project open in the GUI**, i.e. the newest
   `lastOpenedAt` from `GET /api/projects`, asked per call. A switch in the app moves the lock.
2. **"Don't ask again" is accepted** as the user's choice; no in-app dialog.
3. **No pool restriction.** Since D3 was narrowed a new segmentation runs, so a Claude cellpose run can
   queue the user's own on the `gpu` pool (limit 1). Accepted: the user approves each call, sees the run
   in the Task Manager and can cancel it there, and the guidance asks Claude to say what a long or GPU
   run is before starting it. Revisit if it queues real work.

## What D3 refuses, as built

`gui_mode.write_refusals` on `/api/tasks/write-check`'s answer (`run_write_check`, whose params go
through `_will_run_params`: `resolve_run_params` as `run_task` does, plus a composite's step defaults,
so an omitted name is the default name the run will write). Loosened after a review of each reason
against the code (2026-11-30): only what changes the user's results or what their images open on is
refused.
- **a write INTO a label set the user made** (measure, tracking, AF cells; track measures but for the case below): re-measuring
  rebuilds the table; tracking renumbers tracks and drops every `live.*` column, HMM states and track
  measures included (`tracking_utils.merge_track_lineage`). A write into a set Claude made runs:
  `run_write_check` reports `aiMade` when on every image the newest run that made the set had an AI
  author (`output_made_by_ai`, `run_provenance.jl`); a set with no logged maker counts as the user's.
  In a chain, a set an UPSTREAM step of the same run creates counts as Claude's too (since 2026-12-23):
  the check reads the images before the run, where that set does not exist, so segment → track was
  refused as writing into the user's set (`new_label_set`, `upstream_of`). A step on a parallel branch
  does not count, nor does a maker that would replace an existing set. Accepted, not checked: two tracking
  steps on that one new set in one chain both run, the second redoing the first (only Claude's own set).
  Track measures on the USER's tracks run since 2026-12-28 when nothing they write or drop is there yet
  (`task_written_columns` lists all of it, the per-track table included; #3074). The tables decide, not the
  run log: after a re-track dropped the earlier measures, a logged measure run is no replace
  (`_write_replaces`, the chain pre-flight's warning too).
  Re-tracking a set Claude made BEFORE the run is still refused by the replace rule below. Accepted, not checked: a
  set Claude made that the user has since gated on or picked still counts as Claude's for a first write
  of another kind (tracking after Claude's measure) — the user's gates are their own files, and the
  newest maker is what decides;
- a label set a run makes and measures (`measures`: a segment + measure composite) **runs since
  2026-12-03**: the scheduler hands every task `_via` beside `_by` (`_scheduler_params`, `jobs.jl`), and
  a measure run with an AI `_via` (`run_by_ai`, `run_log.jl`) adds its `label_props` without making it
  the active one (`measure_labels.jl`). It pins the set the images open on now
  (`label_props_active_pin`, `helpers.jl`), so a table with no `_active` cannot fall back to Claude's.
  Two readers answer "which set": gating (`label_props_active_name`: `_active`, else the loaded image's
  first set, read through the loader's own `loaded_label_props`) and `resolve_value_name` (`_active`,
  else a literal `default`). The pin is gating's set when the two agree, or when `resolve_value_name`'s
  names no set (it then moves from a missing set to a real one). When both name real, different sets
  (a `default` set that is not gating's first) any pin moves one, so `run_write_check` reports the
  images as `defaultUnclear` and GUI mode refuses the run before launch; the measure step refuses it
  too, for a run that skips the check. The GUI refusal says to leave those images out or have the
  user star their default first: the accept step below is also the non-destructive way to set it. The trigger is any AI `_via`, so every run through
  `cecelia-autonomous` gets it (its client marks calls `via: claude`): the overnight app tier (P4b) and
  `pixi run chat`, not the synthetic tier, whose REPL `run_task` passes no caller. This builds the
  measure half of `AGENT_OVERNIGHT_PLAN.md`'s L1 proposal under a different trigger than its prefix;
- **an image version** (namespace "") unless the task makes a new image (`effect == "new-image"`:
  bin, crop, projections, register…) or is a fixed `default` not written into — a version becomes
  what the image opens on while `keepPreviousVersion` is off, and nothing turns it on for agent runs;
- **a run that names no output**: what it changes cannot be checked (`segment.correct` rewrites a
  label set in place; removing or re-importing an image). Except one that declares the columns
  it writes, in the cell or per-track table (`producesColumns`, HMM's `colName`, or `task_written_columns`: contacts, motif
  discovery, lens queries): it runs when none exists yet (`columnsTaken`) — `add_obs` overwrites a column
  in place. Which set is read: the one the task names (`task_written_set`: contacts, motifs, lens), else ANY
  label set of the image (HMM, and motif populations named without a set, resolve against image 1's active
  set, which a per-image read cannot mirror). A lens query scores every image of its region run, so all of
  them are checked (`task_written_images`). Accepted, not checked: the approval prompt shows only the images
  sent (`run_task` and `run_chain` tell Claude to say so first), and two steps of one chain that write the same new column
  both run, the second overwriting the first (only that chain's own output);
- **anything `run_replaces` reports**, less a write-into with nothing left (`_write_replaces`), on any target image, with `free` (`<name>_2`, …,
  `free_label_name`'s naming) named in the refusal.
Chains: every node is checked against all target images before `chain:run` is sent. `overwrite: true`
stays refused (no prefix in GUI mode).
Limits: a namespace not on the image (regions, clusters, models, …) is "replaced" only if the run log
(or its archive) records the run that made it; an output from before the run log is not seen. Built
for measure runs only (2026-12-03): the image-version writers (`versioned_filepath_write!`,
`composite.jl`) still move `_active`, so image versions stay refused. The user's accept step for
Claude's set is built for label sets (2026-12-04): the star on a label-set row of the Image metadata
dialog → `POST /api/images/labels/active` → `set_active_label_set!` (`model/image.jl`), which sets
`label_props._active` — the label-set half of `promote_value_name!` in `AGENT_OVERNIGHT_PLAN.md`. On an image whose readers
disagree (`defaultUnclear`) the dialog shows no set as default, so either can be starred if it has a
mask (the dialog lists sets from `labels`). Not covered: `labels._active`, a set with no table, a
table-only set (no row to star), and image versions — the rollback half of that plan stays unbuilt. Tests: `app/test/suite/agent_keeps_default.jl`, `mcp/tests/test_autonomous.py`.

The chain pre-flight's own replace warning now calls `run_replaces` too (through `_write_replaces`; the run
log's stamp stays on the log alone, since `correction_staleness.jl` follows it), on each node's resolved params
(follow-up PR), so the user's chain runs see a taken regions / clusters / HMM name as well, spelled out
or left at its default. The run log's own stamp at open (`run_provenance` + `open_run_log!` from
`scheduler/jobs.jl`, and `run_task_logged!`) records the same params — `with_step_defaults`
(`tasks/task/composite.jl`), the composite step-default fill `_will_run_params` uses — so a composite run
with its name left out records the `replaces` pre-flight warned about, and its entry names the output a
later `run_replaces` matches. Chain reuse keys on the same params (`_will_run_params` in `chain/reuse.jl`);
accepted cost: a composite run logged before this change whose params left a step default out was
stamped without it, so its key no longer matches and it re-runs once (one that set every step key
still matches). A later step's default never fills a key an earlier step sets for it
(`_step_default_counts`: `valueName` / `outputValueName`, forwarded — `segment.correct` → `measureLabels`
— and `hmmStates`, threaded from the HMM states step); the history defaults table (`_history_param_defaults`:
Methods, chain-from-history) applies the same rule, so `segment.ridgesMeasure`'s stamped `ridges` reads as
its default. `segment.correct_measures` is named by the set it corrected (`task_corrected_key`: `segment.correct`
rewrites `valueName` in place and hands it on), in `task_params_name` and `_run_output_identity` alike. A
`valueName` left out is recorded as its first step's default, `default`, the set the run corrects; the
duplicate-run guard sees the params as submitted, so there it stays unnamed (the form and the cockpit always
name it). Such a run always `replaces` the set it corrects, so GUI mode still refuses one on an existing set.
