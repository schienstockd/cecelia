# Recipe agent runs — one guide run per non-intravital recipe, to drive new MCP tools on untested paths

**Status:** **parked** (2026-12-16), not started. Reopens [`GUIDE_RUNS_PLAN.md`](GUIDE_RUNS_PLAN.md)
narrowly, as a plumbing check, not as the reasoning score that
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
  bounds (#2968, #2969, #2983, #2984), `replace_gate` (#2991) and agent ROI sets (#3050). Queued for
  the 2026-12-16 park release: `add_to_canvas` with `replaces:`, stickies, Send to board, opening an
  image in the viewer (`open_in_viewer`), overlays in `set_viewer_view` and `seek_roi`.
- **Every agent run so far was intravital.** `guide_projects.json` knows only `intravital-timelapse`.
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
   none of the four recipe guides in `mcp/cecelia_mcp/guides.json` names `replace_gate`, ROI sets,
   `seek_roi`, `add_to_canvas`, stickies or `set_viewer_view`. Each record lists which new tools the
   run called (`run_app.py` `summarise_trace` tool calls). A tool no run called is **not exercised**,
   not passed. If most stay unexercised after the round, that is itself the finding: the guides do
   not lead to them, which is the maintainer's call (guide text), not a reason to add hints.
7. **A viewer is open on every image of the run's copy, on that run's port.** `set_viewer_view`
   answers `no_viewer` when no window shows that exact (project, image) (`api/src/viewer_request.jl`),
   which is neither a bug nor a pass. The agent picks the image, so one pop-out viewer per image
   (few-marker has 5), opened by the session running the round, on the run's own port slot. Headed,
   not headless: headless Chromium gets no WebGPU device, so the tools would fail on the test setup.
   Start from docshots' viewer recipe (`scripts/docshots/capture.mjs`, `VIEWER_ARGS`), not a new
   launcher; `board_render.py` blocks `ws://`, which the viewer needs. That needs the
   copy to exist before `claude -p` starts: the compare path already builds it at `setup`; `run_app.run`
   builds it and launches in one call, so P0 splits that (build, then launch). A run without the tabs
   marks the viewer tools (`set_viewer_view`, `open_in_viewer`, `seek_roi`) out of scope for that run.
8. **Budget:** `--budget-usd 5` per run (the 10-09 runs cost $3.6–4.0 without the why turn). Expect
   $15–30 in all, plus the maintainer's review of three run records.

## Phases

### P0 — test projects

- Add `guide_projects.json` entries for `few-marker-tissue` (`nUVWZ6`, set `test`) and
  `multiplex-tissue` (`mjphFQ`, image `3BprTf` only), each with a short `checklist`.
- Migration goes through `scenario-compare setup --preset migration_2d --arm app:vague` (one agent arm;
  `compare.py` takes a single arm, `migration_2d.toml` already sets `agent_usd = 5.0`). `guide-run`
  cannot score it: its brief asks for no `RESULT` line, and `score_scenario.py` scores only a
  comparison arm.
- Split `run_app.run` so the copy is built before the agent launches (Decision 7), and open one
  headed pop-out viewer per image on the run's port slot (the compare arm's slot for migration, not
  the maintainer's app).

### P1 — the three runs

Migration, then few-marker, then multiplex, each after the previous record has been read. Stop the
round after two runs if both found nothing **and** both reached most of the new tools (Decision 6).

### P2 — findings

Each finding goes to an issue (or to the judge's `agent_run_finding`), one fix per PR, as usual.
Record what each recipe's run reached (the last step that worked) in this plan, so the next round
starts from there.

## When to run it

- After a batch of new agent-facing MCP tools has merged: the first trigger is the 2026-12-16 park
  release (Workbench steps 1–3, the ROI and viewer tools).
- **Restart rule (replaces the nightly idea):** one round per batch of new MCP tools, not per PR and
  not on a timer.

## What would change this plan

- **If the runs that reached the new tools found nothing** (the P1 stop rule): first contact is not
  where the bugs are either. Stop; leave plumbing to the deterministic MCP tests
  (`mcp/tests/test_server.py`). Runs that did not reach them say nothing either way.
- **If the multiplex run cannot get past segmentation in budget:** move it to a pre-segmented
  fixture cut, so the run reaches the tools downstream of labels.

## Out of scope

- Scoring agent reasoning (dropped by `SYNTHETIC_AUDIT_VERDICT.md`).
- Known-answer tests for these recipes. Those are the table fixtures in `SYNTHETIC_AUDIT_VERDICT.md`
  §10–11 (gaps 1, 4, 5) and belong in CI.
- A pre-merge LLM eval in CI: CI has no Anthropic API access.
