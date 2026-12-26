# Validation entries

One file per hand-run evaluation, as `docs/todo/VALIDATION_RECORD_PLAN.md` Decision 3 lays out: commit, command, data, numbers and
verdict. Agent-run entries are `scripts/agent_eval/run_record.py`'s render text, reduced: no
pictures, and lab project and image identifiers withheld until the plan's open question on lab uids
is answered.

## Known-answer checks

- [Cut and touching cells](2026-12-24-cut-and-touching-cells.md): a rule that rejoins a cut cell's track, and the timeline's touching-cells flag, on T cell movies.

## Methods audits (`docs/todo/METHODS_CODE_AUDIT_PLAN.md`)

`<date>-methods-audit-<task>.md`: does a step's Methods text match its code. An audit runs nothing,
so it keeps the commit and the verdict and replaces command/data/numbers with its hashed inputs (a
fenced `methods-audit` block) and a claim table. `python scripts/methods_audit_stale.py` re-hashes the
inputs and prints the audits a later change made stale (advisory, exit 0).
So far: [`afCorrect`](2026-12-21-methods-audit-af-correct.md),
[`denoise`](2026-12-22-methods-audit-denoise.md),
[`driftCorrect`](2026-12-22-methods-audit-drift-correct.md),
[`smooth`](2026-12-22-methods-audit-smooth.md),
[`track_measures`](2026-12-24-methods-audit-track-measures.md),
[`clustPops.cluster`](2026-12-24-methods-audit-clust-pops.md),
[`bayesian_tracking`](2026-12-25-methods-audit-bayesian-tracking.md),
[`clustTracks.cluster`](2026-12-25-methods-audit-clust-tracks.md),
[`clustRegions.cluster`](2026-12-25-methods-audit-clust-regions.md),
[`hmm_states`](2026-12-25-methods-audit-hmm-states.md), [`hmm_transitions`](2026-12-25-methods-audit-hmm-transitions.md),
[`hmm`](2026-12-25-methods-audit-hmm.md),
[`motif_discovery`](2026-12-25-methods-audit-motif-discovery.md),
[`cellNeighbours`](2026-12-25-methods-audit-cell-neighbours.md),
[`regionEdge`](2026-12-25-methods-audit-region-edge.md),
[`cellContacts`](2026-12-26-methods-audit-cell-contacts.md),
[`proximityProfile`](2026-12-26-methods-audit-proximity-profile.md).

## Tool coverage: recipe agent runs (`docs/todo/RECIPE_AGENT_RUNS_PLAN.md` Decision 6)

These nine tools are for showing a person something, so an autonomous run has no reason to call
them. Since 2026-12-19 they are tested by scripted co-driving runs
(`docs/todo/CODRIVE_RUNS_PLAN.md`); this table stays as round 1's record.
Recipe round 2: [multiplex confirmation](2026-12-20-recipe-multiplex.md) (finished, 0 tool errors, after #3137/#3139 fixed).
Co-drive runs: [run 1](2026-12-19-codrive-multiplex.md) (7/9 turns), [run 2](2026-12-20-codrive-multiplex.md) (9/9, after the fixes).

| Tool | [migration](2026-12-19-recipe-migration.md) | [few-marker](2026-12-19-recipe-few-marker.md) | [multiplex](2026-12-19-recipe-multiplex.md) |
|---|---|---|---|
| `add_roi_set` | not exercised | not exercised | not exercised |
| `get_rois` | not exercised | not exercised | not exercised |
| `propose_roi_label` | not exercised | not exercised | not exercised |
| `open_in_viewer` | not exercised | not exercised | not exercised |
| `seek_roi` | not exercised | not exercised | not exercised |
| `set_viewer_view` | not exercised | not exercised | not exercised |
| `add_to_canvas` | not exercised | not exercised | not exercised |
| `add_plot_note` | not exercised | not exercised | not exercised |
| `get_plot_notes` | not exercised | not exercised | not exercised |
