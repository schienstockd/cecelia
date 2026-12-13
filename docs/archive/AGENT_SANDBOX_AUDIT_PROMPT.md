> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. Current
> design lives in [`docs/todo/WORKBENCH_PLAN.md`](../todo/WORKBENCH_PLAN.md) (the canvas and the
> agent's add) and [`docs/todo/AGENT_SCRATCH_PLAN.md`](../todo/AGENT_SCRATCH_PLAN.md) (agent code
> against project data, kept analyses).
>
> **Outcome:** not run as of archiving (2026-12-14, `origin/main` 68bd407f8); no
> `docs/todo/AGENT_SANDBOX_PLAN.md` exists.

# Audit: a sandbox for agent-authored plots and processing

## Problem
The Workbench (see PR #2921, `docs/todo/WORKBENCH_PLAN.md`) lets Claude place only what Cecelia already has. It cannot push a free-form plot to the canvas or custom analysis/processing to the viewer, so prototyping happens in notebooks and scratchpads. For Claude to co-drive Cecelia, exploring analysis and processing should be simple and available through the UI.

## Proposal to test (challenge it, don't assume it)
A sandbox layer with one lifecycle: draft → try → keep or discard → promote.

- **Plots:** a declarative spec (e.g. Vega-Lite) bound to Cecelia data, with a Python escape hatch.
- **Processing:** a function (crop in → image or labels out), run on an ROI or a few frames, shown as a temporary viewer layer with parameter sliders.
- **Guardrails:** read-only inputs, scratch-only outputs, visible code, recorded inputs and parameters, no use in final figures or batch runs until promoted.

## Questions
1. What already exists that covers part of this? Check the plot spec index, interactive views, canvas units and MCP tools, task and module definitions, the viewer's layer path, notebook support and the figure spec work. Cite files and lines.
2. What is the smallest extension of the existing plot definitions that allows free-form plots? Is Vega-Lite (or another grammar) worth adding next to the current renderer? Check licences.
3. How would a processing draft run and reach the viewer? Cover data access, crop/ROI selection, execution, layer transport, errors, timeouts, cancellation and memory limits.
4. What isolation does agent-written code need on a local, single-user install? State the threat model and what a separate process does and does not protect.
5. Where do drafts live, how are they versioned, and when are they cleaned up?
6. What does promotion produce (plot definition, task, module), and which checks must it pass?
7. What must stay out of scope? Name anything here that is overengineered.
8. Does this have value without an agent, e.g. for a user writing their own snippet?

## Prior art: viewers
Look at how napari and related tools (e.g. its MCP servers, ImageJ/Fiji scripting, Vizarr/Viv, Neuroglancer) handle the parts a draft needs. Check current docs and source, and cite them.

- How does user or agent code add and update a layer?
- How are large and time-lapse images computed lazily or on the visible region only?
- How are parameter controls generated from a function?
- How are slow steps run, cancelled and reported?
- Where does the code run, and what isolation is there, if any?
- How does a snippet become a plugin?

For each, say: copy, adapt, reuse directly or skip, and why. Do not propose replacing the Cecelia viewer unless the evidence is strong.

## Prior art: plotting
Compare Vega-Lite, Observable Plot and ECharts (with vue-echarts) against the current renderer. Also look at what to borrow from Mosaic (linked views over large data), marimo (reactive drafts and parameters) and Vue Flow (node-graph canvas for processing chains).

For each, check:

- Can Claude write it as data that can be schema-validated, without running code?
- Does it cover the plots Cecelia needs, including large cell and track tables?
- Does it support linked selection and export for figures?
- Vue 3 fit, bundle size, maintenance and licence.

Say: copy, adapt, reuse directly or skip, and why. Do not add a second grammar unless the current renderer cannot reasonably be extended.

## Rules
- Audit and plan only. No source changes.
- Read the code before claiming anything about it. Mark unverified claims.
- Prefer reusing existing primitives over new ones.

## Output
`docs/todo/AGENT_SANDBOX_PLAN.md`:
- findings, with evidence
- recommended design and rejected alternatives
- phases, each small and with a done-when check (plots first unless the code says otherwise)
- open decisions for me
