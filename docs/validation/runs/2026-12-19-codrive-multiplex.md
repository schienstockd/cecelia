# Co-drive run multiplex · 2026-12-19 15:32 · run 1

**Plan:** `docs/todo/CODRIVE_RUNS_PLAN.md` P1
**Script:** `scripts/agent_eval/briefs/codrive_multiplex.toml`, 9 turns, as it stood at the code below (image: the small tissue07 crop)
**Code:** `60a8bc254`
**Images:** 1 from a lab test project, a finished analysis (identifiers withheld: VALIDATION_RECORD_PLAN, open question on lab uids)
**Run:** claude-opus-5-5 · $2.15 of $3.00 · 237 s · exit 0 · source canary intact
**Command:** `pixi run codrive-run scripts/agent_eval/briefs/codrive_multiplex.toml --projects-dir <isolated> --dev-dir <isolated> --api-url http://127.0.0.1:8110 --root <run dir>` (slot 3, `pixi run prod`)

Each verdict is read from the app after the turn (`codrive_run.CHECKS`), never from what the agent said.

| Turn | Ask | Expected | Called | Verdict |
|---|---|---|---|---|
| 1 | Open this image in the viewer for me. | `open_in_viewer` | `list_images`, `open_in_viewer` | wrong state |
| 2 | Show me where the B cells are. | `set_viewer_view` or `mark_cells` | `get_populations`, `get_image_info`, `gate_cells_view`, `add_to_canvas`, `get_region_clusters`, `get_cluster_summary` | wrong tool |
| 3 | Mark the places where immune cells sit densely together, so I can come back to them. | `add_roi_set` | `get_image_info`, `gate_histogram`, `add_filter_pop`, `gate_histogram`, `add_roi_set` | pass |
| 4 | Take me to the second one. | `seek_roi` | `get_rois`, `seek_roi`, `open_in_viewer` | tool error |
| 5 | What would you call each of those places? Put your suggestion on each one. | `propose_roi_label` | `gate_cells_view` ×2, `propose_roi_label` ×2 | pass |
| 6 | Which of those places haven't I looked at yet? | `get_rois` | `get_rois` | pass |
| 7 | Put a plot of what each cluster is made of on the workbench, and note on it what stands out. | `add_to_canvas`, `add_plot_note` | `get_plot_catalogue`, `add_to_canvas`, `add_plot_note` | pass |
| 8 | Swap that plot for one without the low-signal cluster. | `add_to_canvas` | `add_to_canvas`, `add_plot_note` | pass |
| 9 | What notes are on that plot now? | `get_plot_notes` | `get_plot_notes` | pass |

## Coverage

| Tool | Run 1 |
|---|---|
| `open_in_viewer` | called; no window answered |
| `set_viewer_view` | not called (turn 2, see below) |
| `add_roi_set` | pass: 2 ROIs saved |
| `seek_roi` | called; client timed out (#3157) |
| `propose_roi_label` | pass: both ROIs carry Claude's label, the person's column blank |
| `get_rois` | pass |
| `add_to_canvas` | pass, and the swap (`replaces`) pass |
| `add_plot_note` | pass |
| `get_plot_notes` | pass: told the new plot's note from the one left on the swapped-out plot |

## What failed, and why

- **Turns 1, 2 (screenshot) and 4: the viewer windows did not answer for the whole session.** The
  harness had opened the main window and the pop-out and both reported open. Not reproduced:
  five later attempts on the same instance (a fresh copy, right after a cold server start, and one
  `claude` session) all answered within 2 s. The cause is not traced. The harness now checks that
  every window answers before the first turn, reopens them once, and otherwise stops before
  spending (`codrive_run.open_answering_viewers`).
- **Turn 4: `seek_roi` timed out in the MCP client** (`HTTP 0 … timed out after 30s`) instead of
  answering `no_viewer`: the route and the client both wait 30 s. Filed #3157.
- **Turn 2: the image had no B cells.** The tissue07 crop holds 808 cells, of which 0 are in
  "CD20 B" or "Lymphoid, mixed", 3 plasma and 1 myeloid. The agent said so, which was right.
  The script's image was the wrong pick: run 2 uses tissue03 (16,004 "CD20 B"). On the way the
  agent hit two real gaps, each also seen with Haiku in a two-turn probe:
  - `gate_cells_view` on "/CD20 B" answered `Population not found … existing: /qc`. The gate views
    read flow populations only, and the 404 does not say so (#3159; round 1's multiplex run met the same wall).
  - Even with B cells present, no overlay patch can switch on cluster populations: the viewer lists
    no population rows until the person switches that pop type on (#3158).
- **Turn 3: no immune clusters to use**, so the agent gated CD45-high cells itself
  (`add_filter_pop`) and marked the two densest patches. The ROI check passed. The ask suits
  tissue03 better.

## Verdict

The ROI, label, canvas and plot-note tools work as a person would ask for them, in one session
with plain asks. The viewer half is not yet testable: run 2 waits on #3157, #3158 and #3159.
