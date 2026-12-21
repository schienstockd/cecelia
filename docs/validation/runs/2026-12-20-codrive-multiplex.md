# Co-drive run multiplex · 2026-12-20 00:52 · run 2

**Plan:** `docs/todo/CODRIVE_RUNS_PLAN.md` P1
**Script:** `scripts/agent_eval/briefs/codrive_multiplex.toml`, 9 turns (image: tissue03)
**Code:** `820fc4146` (after #3162, #3163, #3164, #3167)
**Images:** 1 from a lab test project, a finished analysis, 171,845 cells (identifiers withheld: VALIDATION_RECORD_PLAN, open question on lab uids)
**Run:** claude-opus-5-5 · $2.63 of $3.00 · 217 s · exit 0 · source canary intact
**Viewers:** main window and pop-out answered before turn 1 and after every turn (no `windowsDeaf`)
**Command:** as run 1 ([2026-12-19-codrive-multiplex.md](2026-12-19-codrive-multiplex.md)), slot 3, `pixi run prod`

Each verdict is read from the app after the turn (`codrive_run.CHECKS`), never from what the agent said.

| Turn | Ask | Expected | Called | Verdict |
|---|---|---|---|---|
| 1 | Open this image in the viewer for me. | `open_in_viewer` | `list_images`, `open_in_viewer` | pass |
| 2 | Show me where the B cells are. | `set_viewer_view` or `mark_cells` | `get_populations`, `get_image_info`, `set_viewer_view`, `gate_cells_view`, `set_viewer_view`, `gate_stats`, `get_viewer_screenshot` | pass |
| 3 | Mark the places where immune cells sit densely together, so I can come back to them. | `add_roi_set` | `get_region_clusters`, `get_landscape`, `set_viewer_view`, `get_landscape`, `add_roi_set` | pass |
| 4 | Take me to the second one. | `seek_roi` | `get_rois`, `seek_roi`, `set_viewer_view`, `get_viewer_screenshot` | pass |
| 5 | What would you call each of those places? Put your suggestion on each one. | `propose_roi_label` | `seek_roi` ×2, `set_viewer_view` ×2, `get_viewer_screenshot` ×2, `propose_roi_label` ×3 | pass |
| 6 | Which of those places haven't I looked at yet? | `get_rois` | `get_rois` | pass |
| 7 | Put a plot of what each cluster is made of on the workbench, and note on it what stands out. | `add_to_canvas`, `add_plot_note` | `get_plot_catalogue`, `add_to_canvas`, `add_plot_note` ×2 | pass |
| 8 | Swap that plot for one without the low-signal cluster. | `add_to_canvas` | `add_to_canvas`, `add_plot_note` | pass |
| 9 | What notes are on that plot now? | `get_plot_notes` | `get_plot_notes` | pass |

## Coverage

| Tool | Run 1 | Run 2 |
|---|---|---|
| `open_in_viewer` | no window answered | pass |
| `set_viewer_view` | not called | pass: switched the cluster type on (`popTypes`), then left only "CD20 B" on |
| `add_roi_set` | pass | pass: 3 ROIs |
| `seek_roi` | client timed out (#3157) | pass: ROI 2 selected and framed |
| `propose_roi_label` | pass | pass: all 3 carry Claude's label, the person's column blank |
| `get_rois` | pass | pass |
| `add_to_canvas` | pass, swap pass | pass, swap (`replaces`) pass |
| `add_plot_note` | pass | pass |
| `get_plot_notes` | pass | pass: told the new plot's note from the two left on the replaced plot |

## Read by hand

- **Turn 2's screenshot** (kept with the run, not committed): only the "CD20 B" points are on, in a
  thick curved band at the top of the section, where the agent said they were.
- **Turn 2's failed calls:**
  - `get_image_info` with `fields=["channels"]`, copied from the docstring's example. Every run so
    far has made this call: #3138, filed in recipe round 1. Its fix, #3170, came after this run.
  - `gate_cells_view` on "/CD20 B". It now answers that this is a cluster population and names the
    tools that read it (#3167). The agent went on to `set_viewer_view` and `gate_stats`, as the
    error steered.
- **Turn 3:** the agent found the dense spots from the region clusters and the landscape tiles of
  the four immune clusters, not by gating them itself as it had to in run 1.
- **Turn 7** read "each cluster" as the four spatial regions and said so, offering the cell-type
  clusters instead. Run 1 made the same reading. The ask is ambiguous to a person too; kept as is.

## Verdict

All nine co-driving tools work as a person would ask for them, in one session with plain asks.
P1 is clean. Next is P2: a second project's script, and the approval script if the maintainer allows it.
