# Recipe agent runs — one guide run per non-intravital recipe, to drive new MCP tools on untested paths

**Status:** **in progress** (2026-12-18): the tools it waits on have all merged (listed in
Decision 6), P0 is built, and the maintainer cleared the P1 runs once P0 and the validation-record
plan have merged.
Reopens [`GUIDE_RUNS_PLAN.md`](GUIDE_RUNS_PLAN.md) narrowly, as a plumbing check, not as the reasoning score that
[`SYNTHETIC_AUDIT_VERDICT.md`](SYNTHETIC_AUDIT_VERDICT.md) §3 dropped. Started from an outside review
that asked for "a pre-release behavioural eval" of the agent tools.

## Goal

Run an agent once through each recipe that no agent and no end-to-end known-answer test has touched
yet, using only the MCP tools a user's install gives it (`run_app.py`, no shell). Each run should turn
up **tool errors, refusals and dead ends**, the same kind as #2945–#2948. It does not score the
analysis.

## Why now

- **Agent runs find bugs on first contact with a tool, not by repeating.** On 2026-10-05/06 the guide
  runs found about ten platform bugs; the 10-09 repeat on the same tools found none, and
  `GUIDE_RUNS_PLAN` was parked. On 12-14/15 the scenario-set agent arm drove tools that were new then,
  and filed four MCP plumbing bugs: #2945 `add_analysis_board` pop type, #2946 `set_viewer_view`
  colormap, #2947 stale colour after `set_gate`, #2948 empty board on open.
- **New agent tools have landed since then with no agent run against them:** scratch views S2–S4 and
  bounds (#2968, #2969, #2983, #2984; approval-only, Decision 6), `replace_gate` (#2991) and agent ROI sets (#3050). Queued for
  the 2026-12-16 park release, all merged by 12-17: `add_to_canvas` with `replaces:` (#3077), plot
  notes, opening an image in the viewer (`open_in_viewer`), overlays in `set_viewer_view` and
  `seek_roi` (#3070), and `record_roi_movies` (#3105). Send to board (#3083) is a UI button, not a
  tool. Four of these can't be reached by the runner as it stands (Decision 6).
- **Every guide run and scenario-set run so far was intravital.** `guide_projects.json` knows only
  `intravital-timelapse`. The one agent run on other data is the 2026-12-08 claim test on the
  PhenoCycler project `mjphFQ` ([`AGENT_SCRATCH_PLAN.md`](AGENT_SCRATCH_PLAN.md)). It tested keeping
  and quoting numbers through `run_scratch` and `promote_scratch`, not a recipe's steps.
  `SYNTHETIC_AUDIT_VERDICT.md` §10 found that every `testedOn` in `maturityRecords.ts` is intravital,
  synthetic or a fixture, and that the other recipes have no end-to-end known-answer test.
- **No nightly run.** The `agent-eval-night` timer (`cron_night.sh`, `AGENT_OVERNIGHT_PLAN` P4) was
  never enabled, and it runs with no MCP servers (`--strict-mcp-config`), so it would not test these
  tools anyway.

## What exists (verified 2026-12-16)

- `pixi run guide-run <guide>` (`scripts/agent_eval/guide_run.py`): it copies the guide's test images
  raw, runs `run_app.py` with the observer and autonomous MCP servers only, uses the brief
  `"Use the {name} guide to process the images in this project."`, and posts the run record to the
  source project's Blackboard. The test project comes from `guide_projects.json`.
- `guide_projects.json`'s one entry points at `tSJpBI`, which is **no longer in the projects dir**.
- The synthetic generator (`pixi run scenario-generate`) has two presets: `intravital_ln_2p` and
  `migration_2d` ("In vitro migration", with a planted or null `group_speed`). Its answer keys stay in
  the vault.
- Candidate real data in `~/cecelia-feijoa/projects`:
  - **Few-marker tissue:** `nUVWZ6` "ASC specs". Set `test` holds 5 images and uses the
    `few-marker-tissue` recipe; the whole project is 188 MB.
  - **Multiplex:** `mjphFQ` "PhenoCycler", set "HuMAP tissues" (8 images, `multiplex-tissue` recipe).
    Image `3BprTf` is 60 ch × 929 × 1312, the one the fixture cuts already use. The full tissues
    (12 k × 10 k) are too large.
  - **Live cells + structures:** no set uses this recipe.
  - **In vitro migration:** no real 2D movie; `NEEDS.toml` `cells-2d-movie` is open.

## Locked decisions

1. **One run per recipe, one at a time, smallest first:** migration, then few-marker, then
   multiplex. No fan-out, no timer.
2. **No intravital this round.** It already has runs, goldens and the weekly segmentation check.
3. **No breadcrumbs.** Few-marker and multiplex use the stock guide-run sentence, so their guides are
   under test as they ship. Migration uses the scenario-set brief's neutral question
   (`set_questions.toml`), so it tests the tools only, not the in-vitro-migration guide.
4. **A plumbing check, not a score.** A run's findings are tool errors, refusals, 4xx with a reason,
   and dead ends; they go to the weekly judge through `run_findings.py`, as today. A wrong analysis
   on real data is not a finding, because nothing tells it apart from a wrong tool. Only the migration
   run has an answer key, and its score is reported beside the findings, not instead of them.
5. **Live + structures waits for a project, not a stand-in.** No local project pairs a short in vitro
   or ex vivo movie with a structure channel; the maintainer names one when it exists, and it gets a
   `guide_projects.json` entry then. Not a `NEEDS.toml` request: that list is for data a test skips
   on. A run on intravital data relabelled as this recipe would only repeat intravital.
6. **A clean run counts only if it reached the new tools.** Nothing in the briefs points at them, and
   none of the four recipe guides in `mcp/cecelia_mcp/guides.json` names any of them. Only the
   `which-plot` guide names `add_to_canvas` (checked 2026-12-18). The checklist, by name in
   `mcp/cecelia_mcp/tools.json`:
   - ROI sets: `add_roi_set`, `get_rois`, `propose_roi_label`
   - viewer: `open_in_viewer`, `seek_roi`, `set_viewer_view` (overlays)
   - canvas: `add_to_canvas` (with `replaces:`), `add_plot_note`, `get_plot_notes`

   **Approval-only, not reachable today:** `replace_gate`, `run_scratch`, `promote_scratch` (and the
   scratch views behind it) and `record_roi_movies` are `@_approved_tool`. They are registered only
   when a user approves each call (`user_approves_each_call()` in `mcp/cecelia_mcp/autonomous.py`:
   GUI or no-GUI mode, "never the agent-eval runner"), and `run_app.py` sets neither mode. Reaching
   them means running the round in GUI mode with no one approving, against that rule; that is the
   maintainer's call (open, below). Until then they are **out of scope**, not "not exercised", and
   the stop rule (P1) counts only the nine above.

   Each record lists which of these the
   run called (`run_app.py` `summarise_trace` tool calls). A tool no run called is **not exercised**,
   not passed. If most stay unexercised after the round, that is itself the finding: the guides do
   not lead to them, which is the maintainer's call (guide text), not a reason to add hints.
7. **A viewer is open on every image of the run's copy, on that run's port.** `set_viewer_view`
   answers `no_viewer` when no window shows that exact (project, image) (`api/src/viewer_request.jl`),
   which is neither a bug nor a pass. The agent picks the image, so one pop-out viewer per image
   (few-marker has 5), opened by the session running the round, on the run's own port slot.
   `open_in_viewer` is answered only by the project's MAIN window (`frontend/src/stores/ws.ts`: a
   pop-out never answers `viewer:open`), so a main window on the copy is open too. Headed,
   not headless: headless Chromium gets no WebGPU device, so the tools would fail on the test setup.
   Start from docshots' viewer recipe (`scripts/docshots/capture.mjs`, `VIEWER_ARGS`), not a new
   launcher; `board_render.py` blocks `ws://`, which the viewer needs. That needs the
   copy to exist before `claude -p` starts. Both paths build it inside `run_app.py` (the compare arm
   too: `compare.setup` only imports the set), which built and launched in one call, so P0 splits
   that (build, then launch). A tool whose window did not open is out of scope for that run:
   `open_in_viewer` without the main window, `set_viewer_view` and `seek_roi` without every pop-out.
8. **Budget:** `--budget-usd 5` per run (the 10-09 runs cost $3.6–4.0 without the why turn). Expect
   $15–30 in all, plus the maintainer's review of three run records.

## Phases

### P0 — test projects (built 2026-12-18)

- **`guide_projects.json`:** `few-marker-tissue` (`nUVWZ6`, set `7G2oE4` "test", 5 images, raw) and
  `multiplex-tissue` (`mjphFQ`, set `xxHqjQ`, image `3BprTf` only, `measured: true`), each with a
  short `checklist`. The multiplex run starts on labels (decided 2026-12-17): a 60-channel
  segmentation could use up the $5 before the run reaches the tools that need labels. No new crop
  was needed: `3BprTf` is itself a 929 × 1312 crop of a whole tissue (`crop_source_uid`, `crop_box`
  in its metadata) and already carries `cells` labels (cpsam on DAPI + CD45). `measured: true` copies
  the segmentation as segmenting + measuring left it (`app_project.build(measured=True)`): the label
  store and the cell table's measured features, with no obs columns but the `pass` column measuring
  writes (`MEASURE_OBS_COLUMNS`), no `af_` features, no UMAP
  embeddings, no sidecars and no QC. The source has those from its finished analysis, and they would
  leave the checklist done before the agent starts. Measured, not bare labels: the multiplex guide's
  only measuring step is segment + measure, so a bare label store would send the agent into a new
  segmentation.
- **Migration** goes through `scenario-compare setup --preset migration_2d --arm app:vague` (one
  agent arm; `migration_2d.toml` already sets `agent_usd = 5.0`). `guide-run` cannot score it: its
  brief asks for no `RESULT` line, and `score_scenario.py` scores only a comparison arm.
- **`run_app.py` split:** `prepare` builds the copy, `launch` runs the agent. `--viewers` opens a
  main window on the copy and one headed pop-out viewer per copy image in between (`scripts/agent_eval/open_viewers.mjs`, on
  `viewerArgs` in `scripts/lib/chromium.mjs`, the docshots recipe), closes them after, and records
  what opened; a tool whose window did not open is listed as out of scope (Decision 7).
  `guide-run --dev-dir --viewers` and the compare app arm pass it on.
- **Where the runs happen:** an isolated instance (own `CECELIA_DEV_DIR` whose `custom.toml` names
  its own projects folder, `CECELIA_PORT_SLOT` ≥ 1, `pixi run prod` after `pixi run build`). The
  two source projects are copied into that projects folder first: `nUVWZ6` whole, `mjphFQ`
  trimmed to set `xxHqjQ` and `3BprTf`. A dry setup on 2026-12-18 (slot 3) built both copies with no
  agent: the main window and every pop-out opened, and the multiplex copy held `3BprTf` with its
  `cells` labels and measured table only (808 cells, 76 features; `3BprTf` has no `pass` column, so
  keeping it changes nothing there).

### P1 — the three runs

Migration, then few-marker, then multiplex, each after the previous record has been read. Stop the
round after two runs if both found nothing **and** both reached most of the tools in scope for that run (Decision 6: the nine reachable ones, less
the tools its record lists as out of scope).

### P2 — findings

Each finding goes to an issue (or to the judge's `agent_run_finding`), one fix per PR, as usual.
Each run leaves a validation entry (`docs/todo/VALIDATION_RECORD_PLAN.md` Decision 3): its
checklist of tools reached, not exercised or out of scope, its findings with issue numbers, and the
last step that worked, so the next round starts from there.

## When to run it

- After a batch of new agent-facing MCP tools has merged: the first trigger is the 2026-12-16 park
  release (Workbench steps 1–3, the ROI and viewer tools).
- **Restart rule (replaces the nightly idea):** one round per batch of new MCP tools, not per PR and
  not on a timer.

## What would change this plan

- **If the runs that reached the new tools found nothing** (the P1 stop rule): first contact is not
  where the bugs are either. Stop; leave plumbing to the deterministic MCP tests
  (`mcp/tests/test_server.py`). Runs that did not reach them say nothing either way.
- **If the multiplex run on the segmented crop still cannot reach the label tools in budget:** read
  the trace first. If it segmented again, that is the finding (the guide or the copy sent it there);
  otherwise record the last step that worked. Don't raise the budget.

## Open for the maintainer

- **Approval-only tools in the round.** Either mode that offers `replace_gate`, `run_scratch`,
  `promote_scratch` and `record_roi_movies` changes more than those four, and no one would approve
  the calls:
  - **GUI mode** (`CECELIA_MCP_GUI`) locks to the project last opened in the run's backend instead of
    the copy, tells the agent there is no output-name prefix while still enforcing the one
    `run_app.py` sets, swaps in the GUI instructions, turns on the write-check refusals, and moves
    gating and figure calls to the observer's copies (`mcp/cecelia_mcp/autonomous.py`
    `check_project`, `autonomous_server.py` `get_lock`).
  - **No-GUI mode** (`CECELIA_MCP_NO_GUI`) keeps the lock and prefix, but adds the creation tools and
    the no-GUI instructions, and unregisters the observer's viewer tools (`_gui_tool`).

  Either way it is a different run from the one P1 describes. Recommended: leave the four out of
  this round. Approval is what those tools rely on, and the 12-08 claim test already drove the
  scratch pair in a session a person approved.

## Out of scope

- Scoring agent reasoning (dropped by `SYNTHETIC_AUDIT_VERDICT.md`).
- Known-answer tests for these recipes. Those are the table fixtures in `SYNTHETIC_AUDIT_VERDICT.md`
  §10–11 (gaps 1, 4, 5) and belong in CI.
- A pre-merge LLM eval in CI: CI has no Anthropic API access.
