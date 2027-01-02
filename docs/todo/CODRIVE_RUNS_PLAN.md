# Co-driving runs: scripted user asks, checked against the live app

**Status:** **P0 built** (2026-12-19): `pixi run codrive-run <script>` (`scripts/agent_eval/codrive_run.py`);
**P1 done** (2026-12-20): run 2 passed 9 of 9 turns after #3157, #3158 and #3159 were fixed; P2 next. Split from
[`RECIPE_AGENT_RUNS_PLAN.md`](RECIPE_AGENT_RUNS_PLAN.md) after its round 1: three autonomous
analyses reached none of the nine ROI, viewer and canvas tools. Those tools exist to show a person
something, and an agent analysing alone has no reason to call them. That plan now tests autonomous
analysis only. This one tests co-driving.

## Goal

When a person asks in plain words, does the agent pick the right tool, does the call reach the live
app (backend, then the open window), and does the app end up in the state they asked for? Each
failure is one of the following, at a named step:
- **wrong tool:** the agent picked the wrong tool, so the fault is in the tool's description or in
  the guidance;
- **tool error:** the call failed or was refused;
- **wrong state:** the call returned OK but the app does not show what was asked.

The analysis is not scored.

## What exists (verified 2026-12-19)

- **The MCP layer of every tool in scope has unit tests**, all against a mocked client
  (`mcp/tests/test_server.py`, `test_scratch.py`, `test_autonomous.py`). The backend routes have
  Julia tests (`api/test/suite/viewer_request.jl`, `movie_rois.jl`).
- **Nothing tests the full path**, from an MCP call through the backend to a real window and back.
  That is where #2946 and #2947 were found.
- **The run harness exists from round 1:**
  - `run_app.py prepare` builds the copy.
  - `--viewers` opens a main window plus one headed pop-out per image (`open_viewers.mjs`).
  - `launch` runs `claude -p` with only the MCP servers, in an isolated instance on slot ≥ 1.
- **Read-backs for the checks:**
  - ROIs: `GET /api/rois`.
  - Plot notes: `GET /api/blackboard/plot-notes`.
  - Open plots: `GET /api/viewer/plots`.
  - Viewer view state: `GET /api/viewer/props`. `set_viewer_view` saves what it applies as the
    image's viewer settings, so camera, channels and contrast can be checked from there.
  - Overlays are not part of a saved view. They are checked with a live screenshot,
    `POST /api/viewer/screenshot`.
  - The canvas: `GET /api/canvas/units` lists the units Claude added to a set's page, each with
    the `replaces` it named.
- **Trace parsing exists:** `trace_view.py` (used by `run_app.py` `summarise_trace`) and the
  stream-json `tool_use` reader in `python/cecelia/effectiveness/agent_sandbox.py`. The closest
  per-turn splitter is `codrive_record.exchanges()` ([`CODRIVE_RECORD_PLAN.md`](CODRIVE_RECORD_PLAN.md),
  P1 built): one exchange per user message, with its Cecelia calls, writes and failures. Its reader
  (`events`) keeps only turns typed by a person, but `exchanges(evs)` takes a plain event list.
  P0 reuses `exchanges`: it reads the run's own `trace.jsonl` and puts a `user` event, with the
  script's text, at each point where the harness sent a turn. The harness's sends are not echoed
  into stdout, so it logs the trace line count at each send. A `result` event's `total_cost_usd` is the session's
  running total, so the run's cost is the last turn's figure, not a sum (Decision 7). The run stays inside its `--root`.
- **Copy modes:** `app_project.build` already has `raw`, `measured` and `results`
  (`run_app.py --results`). `results` copies each image's labels, cell tables, data and QC, and
  renames uid references (`_rename_part_of`).
- **Multi-turn:** `run_record.py --ask-why` resumes a session with `--resume`. Each resume re-reads
  the whole session, and the budget cap applies only after that first read (~$6 per resume in
  `guide_run.py`'s help text). That rules out resuming once per turn.

## Locked decisions

1. **The test is a script of user turns, one session.** One `claude -p` process with
   `--input-format stream-json`. The harness sends the next turn when the previous turn's result
   arrives. That keeps one budget cap and a warm cache. No `--resume` per turn.
2. **Each turn has three parts:**
   - **Text:** plain words with no tool names, as a person would ask.
   - **Expected tools:** the tools the turn needs. Every entry must be called; an entry that is a
     list is met by any one of its tools (turn 2: an overlay or `mark_cells`). A turn that called
     none of an entry's tools is `wrong tool`, even if it called others.
   - **State check:** run by the harness against the backend or the copy, never on the agent's word.

   A check that has no read-back is recorded as `unchecked`, not as passed.
3. **Start from a finished analysis.** Co-driving is about showing results, so the copy carries the
   source's populations, clusters, regions and boards. This extends `--results`; it is not a new
   mode. Boards are project-level (`settings/analysisBoards.json`), not per image, so P0 adds that
   file and whatever per-image gating and ROI files `results` leaves out, with the same uid renaming.
4. **The first project is multiplex: `mjphFQ` image `2dR91B` (tissue03).**
   - It is not intravital.
   - Its source carries a finished analysis.
   - It holds the cells the asks name: 16,004 "CD20 B" and 56,524 "Lymphoid, mixed" of 171,845
     cells, and the "Low signal" cluster turn 8 names (8,011). The first pick, `3BprTf` (small, and the one the fixture cuts use), had none: 808 cells,
     no B or lymphoid cluster cells, 1 myeloid (P1 run 1). An ask about cells the image does not
     have tests the image, so a script's image is picked by counting the populations its asks name.

   **No re-segmentation first** (decided 2026-12-19). The `cells` set uses DAPI + CD45 only, so the
   epithelium is only partly outlined, but this test checks tools, not segmentation. The asks
   name what that set does outline: immune (CD45⁺) cells and their populations.

   Further scripts are added per project once the first one runs clean.
5. **The script covers the nine tools.** The script is the source of truth
   (`scripts/agent_eval/briefs/codrive_multiplex.toml`, 9 turns): open the image
   (`open_in_viewer`); show the B cells (`set_viewer_view` overlay or `mark_cells`, checked by a
   screenshot right after the turn, since a `mark_cells` marker is in memory only); mark dense immune
   places (`add_roi_set`); go to the second (`seek_roi`); suggest a label for each
   (`propose_roi_label`); which are not looked at yet (`get_rois`); a cluster composition plot on the
   Workbench with a note (`add_to_canvas` + `add_plot_note`); swap it for one without the low-signal
   cluster (`add_to_canvas` with `replaces`); what notes are on it (`get_plot_notes`).

   The viewer draws cluster and region populations as well as gated ones (`OverlayRow` carries a
   `popType`), but only for pop types switched on in its panel, and all start off. No overlay patch
   could switch one on, so `set_viewer_view` could show no cluster population (P1 run 1, #3158).
   #3139 is about `gate_cells_view`, a plot. A turn 2 with no row for the B cells is a finding, not a
   reason to reword the ask.
   Turn 2's check reads the screenshot's overlay rows whatever the agent did (`population =
   "CD20 B"`): no row for the B cells is `wrong state`, even when the agent, told by
   `set_viewer_view` to look first, went straight to `mark_cells`. A `{error}` reply is a failed call
   (`trace_view.failed`) and is listed on its turn either way.
6. **Approval-only tools come in a second script.** These are `replace_gate`, `run_scratch`,
   `promote_scratch` and `record_roi_movies`.
   - They need a mode in which a person approves each call. In a co-driving run, the script plays
     that person.
   - **Two things are needed, not one.** First, the tools exist only in GUI or no-GUI mode
     (`user_approves_each_call()`, `mcp/cecelia_mcp/autonomous.py`, "never the agent-eval runner").
     Either mode changes more than these four tools; the list is in `RECIPE_AGENT_RUNS_PLAN.md`
     *Open for the maintainer*. GUI mode fits a co-driving run, since the windows are open.
     Second, someone has to approve each call.
   - The proposed approver: `--permission-prompt-tool` pointing at a scripted approver, run
     without `--dangerously-skip-permissions`. The approver allows a call only during the turn
     that asks for that tool, and denies it otherwise. Tool permissions are fixed when `claude -p`
     starts (`run_app.py` `build_command`), so a per-call approver is what lets one process
     (Decision 1) approve per turn. This is the per-call prompt of `AGENT_GUI_RUNS_PLAN.md` D2/D3,
     with the script answering it.
   - The maintainer decides whether this counts (open, below). The first script leaves them out.
7. **Budget:** `--max-budget-usd 3` per script. Run 1's nine turns cost $2.15 on an 808-cell image.
   `2dR91B` has 171,845 cells, so replies are larger: if run 2 stops on the cap, its unreached turns
   are `not reached`, not a regression; read the trace before raising the cap.
8. **Rerun the script after each batch of new co-driving tools.** Because it is scripted, a rerun
   compares like with like. Each new tool adds a turn. Unlike the autonomous runs, a repeat is
   useful: it is a regression test of the full path.

## Phases

- **P0 — harness.**
  - **Built:** `app_project.build(results=True, gates=True)` (`run_app.py --results --with-gates`)
    adds each image's `gating/` and `rois/` and the project's `settings/analysisBoards.json`, its
    `imageUid`s renamed to the copy's (Decision 3).
  - **Built:** `scripts/agent_eval/codrive_run.py`, beside `run_app.py`, not in it: it reuses
    `run_app`'s copy, viewers and command, and adds the turn driver (stream-json in, one turn per
    `result`), the read-backs (`CHECKS`) run right after each turn, and a per-turn verdict: pass /
    wrong tool / tool error / wrong state / unchecked / not reached. Writes `codrive.json` and
    `codrive.md` into the run's root.
  - The script lives with the other run inputs, at
    `scripts/agent_eval/briefs/codrive_multiplex.toml`.
  - The state checks call the read-backs above.
  - **Built:** before the first turn, `open_answering_viewers` checks that the main window opens the
    image and each pop-out draws a screenshot. Windows that do not answer are reopened once, and
    then the run stops before spending anything. In P1 run 1 every viewer call of the session went
    unanswered while the windows stood open; five later sessions and probes answered within 2 s, so
    the cause is not traced, only guarded. After every turn the pop-outs are asked again
    (screenshot only: opening again would change the view); a turn after which they did not answer
    says so on its record (P1 says which of those are filed).
  - **Built:** `python/cecelia/tests/test_codrive_run.py`: the driver against a stand-in `claude`
    replaying real stream-json events, the turn split, verdicts, every check against a mocked
    API, and the `gates` copy. Before it was built, a two-turn Haiku session (2026-12-19, < $0.01)
    confirmed that `--input-format stream-json` takes a turn per line on one process and that
    `total_cost_usd` is the session's running total.
- **P1 — first run** on an isolated instance (slot ≥ 1), with viewers open. **Run 1 done**
  (2026-12-19, $2.15, `docs/validation/runs/2026-12-19-codrive-multiplex.md`): 7 of 9 turns passed.
  Filed #3157 (seek_roi / set_viewer_view time out in the client before the route answers
  `no_viewer`), #3158 (no overlay patch can switch on a pop type, so no cluster population can be
  shown), #3159 (gate views 404 a cluster population with only flow paths listed). **Run 2 done**
  (2026-12-20, $2.63, `docs/validation/runs/2026-12-20-codrive-multiplex.md`) on `2dR91B` after
  those fixes: 9 of 9 turns passed, the windows answered throughout, and the recurring
  `get_image_info` call with a made-up field is #3138 (filed in round 1; fix in #3170, after this run).
  - One run, at most $3.
  - Each wrong tool, tool error or wrong state is filed as an issue, one fix per PR, and so is a
    failed call listed on a turn that another call then met.
    Not filed against a tool: the verdict of a turn cut off by the budget cap, the usage limit or an API
    server error (`cut`; its verdict is `not reached`, and its failed calls are still filed),
    and a viewer turn whose windows were already deaf before it (`windowsDeafBefore`): that is the
    harness's to trace. Windows that answered before a turn and not after it (`windowsDeaf` only)
    are filed against that turn's last viewer call.
  - A validation entry goes in `docs/validation/runs/` (`VALIDATION_RECORD_PLAN.md` Decision 3).
    It carries its own coverage table, one row per turn. Round 1's table stays as round 1's record.
- **P2 — after P1 runs clean:** a second project's script, then the approval script (Decision 6),
  if the maintainer allows it.

## What would change this plan

- **The agent picks the wrong tool on most turns** with plain asks: the tool descriptions are the
  finding. Fix those, not the script's wording. Reword a turn only when it was ambiguous to a person
  too.
- **Two clean reruns in a row with no new tools:** drop to rerunning only when a tool in the script
  changes.

## Open for the maintainer

- **The approval script (Decision 6).** Does a scripted approval count as "a person approves each
  call", and may the run use GUI mode to register the tools? Recommended: yes to both, for these
  runs only. The approval is per turn, the script is the record of what was approved, and GUI
  mode is what a co-driving user runs anyway.

## Out of scope

- Scoring the analysis. That belongs to the autonomous runs (`RECIPE_AGENT_RUNS_PLAN.md`).
- A CI job: CI has no Anthropic API access.
