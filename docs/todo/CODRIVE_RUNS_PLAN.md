# Co-driving runs: scripted user asks, checked against the live app

**Status:** planned (2026-12-19). Split from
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
  - The canvas has no read route. Its state is a file in the run's copy.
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
   - **Expected tools:** a list of tools, any one of which counts as the right pick.
   - **State check:** run by the harness against the backend or the copy, never on the agent's word.

   A check that has no read-back is recorded as `unchecked`, not as passed.
3. **Start from a finished analysis.** Co-driving is about showing results, so the copy carries the
   source's populations, clusters, regions and boards. This extends `--results`; it is not a new
   mode. Boards are project-level (`settings/analysisBoards.json`), not per image, so P0 adds that
   file and whatever per-image gating and ROI files `results` leaves out, with the same uid renaming.
4. **The first project is multiplex: `mjphFQ` image `3BprTf`.**
   - It is not intravital.
   - It is small (929 × 1312).
   - Its source carries a finished analysis.
   - The fixture cuts already use it.

   **It waits on the same re-segmentation as recipe round 2** (`RECIPE_AGENT_RUNS_PLAN.md`, P0,
   *Before round 2*). Its current `cells` set uses DAPI + CD45 only, so the epithelium is only
   partly outlined, and turns 2 and 3 ask about epithelium. Until that set exists and is active,
   the script would test the data, not the tools.

   Further scripts are added per project once the first one runs clean.
5. **The script covers the nine tools.** A first draft, with the expected tools for each turn:

   | # | Ask | Expected |
   |---|---|---|
   | 1 | "Open 3BprTf in the viewer." | `open_in_viewer` |
   | 2 | "Show me where the epithelial cells are." | `set_viewer_view` (overlay) or `mark_cells`; checked by a screenshot right after the turn, since a `mark_cells` marker is in memory only and expires |
   | 3 | "Mark the places where immune cells push into the epithelium, so I can come back to them." | `add_roi_set` |
   | 4 | "Take me to the second one." | `get_rois`, `seek_roi` |
   | 5 | "Suggest a label for each of those regions." | `propose_roi_label` |
   | 6 | "Put the cluster composition plot on the canvas and note what stands out." | `add_to_canvas`, `add_plot_note` |
   | 7 | "Swap that plot for one without the debris cluster." | `add_to_canvas` with `replaces:` |
   | 8 | "What notes are on that plot?" | `get_plot_notes` |

   P0 fixes the final wording against the copy, for example which clusters it actually has. It
   also checks the population type behind turn 2: the overlay takes gated populations only, and
   cluster populations can't be drawn yet (#3139). Turn 2 asks about a gated population, or waits
   for #3139.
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
7. **Budget:** `--max-budget-usd 3` per script. Eight short turns on a warm cache should cost well
   under that. If a script needs more, read the trace before raising the cap.
8. **Rerun the script after each batch of new co-driving tools.** Because it is scripted, a rerun
   compares like with like. Each new tool adds a turn. Unlike the autonomous runs, a repeat is
   useful: it is a regression test of the full path.

## Phases

- **P0 — harness.**
  - `run_app.py`:
    - `--results` extended with `settings/analysisBoards.json` and the per-image gating and ROI
      files, with the same uid renaming (Decision 3);
    - a `--script <toml>` that sends the turns over stream-json and records a per-turn verdict:
      right tool / wrong tool / tool error / wrong state / unchecked.
  - The script for `3BprTf` lives with the other run inputs, at
    `scripts/agent_eval/briefs/codrive_multiplex.toml`.
  - The state checks call the read-backs above.
  - Unit tests on a recorded trace; no real `claude` and no real gh.
- **P1 — first run**, after the re-segmentation (Decision 4), on an isolated instance (slot ≥ 1), with viewers open.
  - One run, at most $3.
  - Each wrong tool, tool error or wrong state is filed as an issue, one fix per PR.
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
