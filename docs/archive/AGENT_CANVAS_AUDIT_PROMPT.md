> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. Current
> design lives in [`docs/todo/AGENT_SCRATCH_PLAN.md`](../todo/AGENT_SCRATCH_PLAN.md) (agent code
> against project data) and [`docs/todo/MCP_BOARD_AUTHORING_PLAN.md`](../todo/MCP_BOARD_AUTHORING_PLAN.md)
> (Claude's add-only board path).
>
> **Outcome:** not run as of archiving (2026-12-08, `origin/main` 9c57fe5c9); no
> `docs/todo/AGENT_CANVAS_AUDIT.md` exists. Two Gemini mockups went with the brief (a 39-slide batch
> screen with flag cards; a `tissues` vs `tissues_af` AUC comparison with a scratch-code card); they
> are not in the repo. Read against main:
>
> 1. **"The agent-vs-platform audit" is not a file.** The three gaps were a 2026-12-03 conversation
>    after the agent session page was scratched (Claude Code + plugin is the session). Gap 1 (record the
>    agent's code) is #2723; gap 2 (agent runs don't move `_active`) is in `AGENT_GUI_RUNS_PLAN.md`.
> 2. **The board already shows images, but not a live viewer.** Image-strip frames are napari
>    screenshots kept as board-asset sidecars, and `FigureView` shows a banked figure by name
>    (`docs/ANALYSIS.md`). Claude's board path is add one, never modify or delete.
> 3. **"0 of 21" is segmentation errors** (diameter, swap, blur; `QC_CORRECTNESS_PLAN.md`). The brief's
>    artefacts (channel shift, fold) are a different class with no measured rate.
> 4. **`run_scratch` exists, but agents skip the record.** The scratch claim test, round 1 (2026-12-08),
>    failed: one session never used `run_scratch`, one left its numbers as scratch. The premise
>    "the chain is the record" assumes the agent takes that path.
> 5. **The mockup's code is partly invented.** `pop_df` exists (`cecelia_client.py`); `compute_auc`
>    does not.
> 6. **Host, the maintainer's call (2026-12-08): the board is too stiff;** the host should behave like a
>    module page's free plot canvas (`FloatingCanvasHost`: drag, resize, zoom, Tile). That canvas is
>    keyed per module and per image (`summary:<module>`, `gate:…`, saved to
>    `{objUid}/moduleCanvases.json`), and Claude can only read, re-view and mark its plots
>    (`list_open_plots`, `set_plot_view`, `mark_plot`); there is no add path onto it.

# Agent canvas audit

Audit an idea, do not build it. Decide whether Cecelia should let Claude Code drive a
free canvas, and if so the smallest version worth testing. **"Don't do this" is a valid
verdict.** Do not argue for the idea because it was proposed.

Output: `docs/todo/AGENT_CANVAS_AUDIT.md`, verdict first (do it / smaller test / don't),
then evidence. Add its row to `docs/todo/README.md`.

## Idea

Claude Code drives a blank whiteboard and spawns individual Cecelia elements onto it
(viewer region, gate plot, image card, flag card, note), analysing images together with
the user. No menu, no fixed structure.

Motivating workflow: the user verifies segmentation and gates on one reference slide.
Claude reads the recorded lineage, scales it to the other 38 slides with `run_chain` and
`run_task`, and screens the batch with `run_scratch`. The 36 clean slides collapse into
one card of dots. Only suspect slides get cards, each with its evidence (a shifted
channel distribution clipping the gate, a fold with a density spike) and Approve or
Exclude. Decisions are written to the lineage and the Methods text.

## Why it matters

Many users will want agents to run analysis. A plain Claude Code session has no visual
surface, and the user would have to trust a transcript or scripts in `/tmp`. This is the
concrete form of the third gap from the agent-vs-platform audit ("Cecelia beside the
agent"), and PR #2783 (scratch workers, promotion by clean rerun) is the nearest work.

## Shape (hypothesis to test)

- **Canvas is a view. The chain is the record.** Every card is a reference to a recorded
  run, gate, image or review, never a second copy of the analysis. Delete the canvas and
  the analysis still reproduces.
- **Ownership is visible.** Agent-spawned elements are marked. The agent never edits the
  user's elements (the existing rule for proposed gates and populations).
- **Exception-only.** Clean results collapse. Only suspects get cards. The user can pin
  and dismiss.
- **Declared elements.** The agent can only spawn what a catalogue declares (see the
  figure-spec idea), so spawning stays safe and checkable.

## Constraints already decided

- No maturity scores. Evidence only: PR numbers, paths, command output, measured rates.
- The detector comes before the canvas. Segmentation QC caught 0 of 21 injected errors,
  and claim checks only compare segmentation and tracking runs. A canvas that shows weak
  flags well is still a weak check.
- Screen against the cohort (median and MAD), not against one reference slide, and flag
  within an experimental group first, so real treatment effects are not called drift.
- Excluded slides change n. Exclusions must feed experiment design and the Methods text,
  with a reason attached.
- The 0.3.0 hardening phase is open. A new surface has a cost.

## Questions to answer, each with evidence

1. **Host.** Which existing surface can host this?
   - Analysis board: Claude has an add-only path. Can it host a viewer region and an
     image card, or only plots? Is its layout scoped to one set, or can an agent-owned
     board span sets?
   - Module-page plot canvas: scoped per page. Can one agent work across pages?
   - Chain whiteboard: nodes are steps. Can a node carry evidence cards without becoming
     a second surface?
   - New thin canvas of references that reuses the plot and viewer components.
   Recommend one for the test, and say what blocks the others. Read the code, do not
   guess.
2. **Spawn path.** What does Claude's current add path allow and forbid (add, move,
   recolour, remove)? What would a `spawn_element` MCP tool need, and which element types
   (viewer view, gate plot, image card, text note) can be declared today?
3. **Detector.** Can a screen of a batch against the cohort (channel intensity
   distributions, gate clipping, local density) be built from existing QC and
   `run_scratch`? Build the injected-artifact test first: inject a synthetic channel
   shift and a fold-like density spike into a clean batch. Report catch rate and
   false-flag rate. If the catch rate is low, say so and stop there.
4. **Record.** Do Approve and Exclude become recorded steps that reproduce and reach the
   Methods text? Does the canvas layout stay outside the record?
5. **Reuse.** Which parts already exist: chain from history, gates that follow their
   cloud and Check images, cohort QC, the code record (#2723), Claude's population tools?
   What is genuinely new?
6. **Value test.** Define the smallest experiment: one dataset, one session, four element
   types onto the chosen host, against plain Claude Code with screenshots on the same
   task. Measure injected errors caught, time to verify, and whether the lineage
   reproduces the result. Say what result would end the idea.
7. **Cost and risk.** Maintenance cost of a new surface during hardening, clutter,
   ownership confusion, and a free canvas weakening the "structured platform" claim.

## Method and output

- Read code, PRs and issues. Mark measured vs reasoned. Every finding needs a PR number,
  path or command output. State what you could not verify.
- Output: verdict; recommended host with reasons; the detector test result or a plan for
  it; the minimal experiment and its end condition; reuse vs new; reservations.

## Wary of

Judging by how good the mock looks. A canvas that becomes a second record. Flags that
confuse real biology with drift. Showing evidence for a check that does not work.
Building a new surface when an existing board would answer the question.
