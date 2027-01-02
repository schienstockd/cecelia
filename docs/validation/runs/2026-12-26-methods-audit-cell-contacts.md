# Methods audit · `spatialAnalysis.cellContacts` · 2026-12-26

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P2.
**Code:** audited at `78867a7c9` (origin/main); the hashes below are of the PR that adds this entry.
**Verdict:** distances, units, frames and targets are right on planted cells. The step had no Methods sentence; it
has one now. Its purpose said it finds whether cells "touch", but it applies a 10 µm limit to the distance between
centres. Two defects are filed and not fixed here (Decision 6): a cell in both populations is matched to itself, so
contacts within one population read 100% (#3440), and a target that has become empty keeps an earlier run's
columns (#3442). Behaviour below Methods resolution is in [`docs/SPATIAL.md`](../../SPATIAL.md) → *Cell contacts,
points*.

**Re-read after #3440 and #3442 were fixed** (the text versioned at 0.2.16; the hashes are of that code): a cell in both
populations is matched to its nearest other cell, and an emptied target's columns are emptied on a re-run. Rows 8 and 9
describe older runs. An empty Population A still stops the step before it writes.

*Cell contacts (meshes)* is not covered: it shares only the target names and columns (`contact_targets.jl`). Its
distances come from meshes in Python (`mesh_utils.py`). #3440 holds there too, checked on two planted squares.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

`CellContactsParams` counts under `CellContacts`, the definition before it.

```methods-audit
task: spatialAnalysis.cellContacts
7328d0504461  app/src/tasks/spatialAnalysis/cellContacts.json#methodsText
577edaded54a  app/src/tasks/spatialAnalysis/cellContacts.json#purpose
d9a949ee3dec  app/src/tasks/spatialAnalysis/cellContacts.json#useWhen
3be8ba4fc808  app/src/tasks/spatialAnalysis/cellContacts.json#notWhen
4f53cda18c2b  app/src/tasks/spatialAnalysis/cellContacts.json#citations
92d7043b33cc  app/src/tasks/spatialAnalysis/cellContacts.json#requires
b0a3826b4e87  app/src/tasks/spatialAnalysis/cellContacts.json#params.label
3ec49da98ec7  app/src/tasks/spatialAnalysis/cellContacts.json#params.default
44136fa355b3  app/src/tasks/spatialAnalysis/cellContacts.json#params.options
b85e94f09b86  app/src/tasks/spatialAnalysis/cellContacts.json#params.tip
44136fa355b3  app/src/tasks/spatialAnalysis/cellContacts.json#params.showIf
a319401ef39a  app/src/tasks/spatialAnalysis/cellContacts.json#params.min
75c565ada70a  app/src/tasks/spatialAnalysis/cellContacts.jl:CellContacts
1698f082d296  app/src/tasks/spatialAnalysis/cellContacts.jl:parse_cell_contacts_params
619aec5871fc  app/src/tasks/spatialAnalysis/cellContacts.jl:_centroid_matrix
638cebd37b39  app/src/tasks/spatialAnalysis/cellContacts.jl:_nearest_contacts
648baf7ecd18  app/src/tasks/spatialAnalysis/cellContacts.jl:_target_cloud
25f70c829074  app/src/tasks/spatialAnalysis/cellContacts.jl:_run_task
9b4571fa4e2c  app/src/tasks/spatialAnalysis/contact_targets.jl:_contact_target
f3067cf52932  app/src/tasks/spatialAnalysis/contact_targets.jl:_contact_target_groups
e6bd512271af  app/src/tasks/spatialAnalysis/contact_targets.jl:_log_stale_combined
d08d9d88d58d  app/src/tasks/spatialAnalysis/contact_targets.jl:_contact_col_names
f6c08c9c1bd3  app/src/tasks/spatialAnalysis/contact_targets.jl:_contact_columns
6eab25f08f1d  app/src/model/image.jl:img_physical_sizes
cf4fd3fc0ab1  app/src/gating/popmanager/mixed_resolution.jl:pop_df_multi
93c3b95f1118  app/src/label_props.jl:scale_centroids!
```

## Claims

Status: **match**, **drift**, **unstated**, **stated elsewhere**, as in the
[`afCorrect` entry](2026-12-21-methods-audit-af-correct.md). `jl` = `app/src/tasks/spatialAnalysis/cellContacts.jl`,
`ct` = `contact_targets.jl` beside it. Tests are in `app/test/suite/spatial_neighbours.jl` unless said otherwise.

### C1 — the spec as it stood

| # | Claim | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | `purpose`: "nearest target cell and whether they touch" | `jl:_run_task`: centre distance ≤ limit | **drift** | purpose reworded |
| 2 | "Contact distance (µm)", "Centroid distance (µm) counting as contact" | `jl:_centroid_matrix`, each axis scaled by its own size; limit included | match | *cellContacts pairs within a frame*, against a brute-force search at 0.5 × 0.5 × 2 µm |
| 3 | Population A tip: "the nearest B cell and whether it is in contact" | `jl:_nearest_contacts` | match, but for a cell in both populations (row 9) | `harness_interactions.jl`, pairs planted 6 µm apart |
| 4 | Target tip: "One distance per target; one population across segmentations counts as one" | `ct:_contact_target_groups` | match | *cellContacts target groups*, *one column set per target*; the tip now warns of row 9 instead of the second half |
| 5 | Combine targets: "One distance to the nearest of all targets; off = one per target" | as row 4 | match | *one column set per target* |
| 6 | `useWhen`, `notWhen` | `jl:_target_cloud` pools segmentations, each at its own scale | match | same test |
| 7 | Defaults: 10 µm, separate targets | the same in the spec and `CellContactsParams` | match | `task_spec_ratchets.jl` |
| 8 | QC, empty target: "No contact columns were written for it" | `jl:_run_task` skips it; earlier columns stay | **drift** | text corrected; **filed #3442** (planted: identical columns after the gate was emptied) |

### C2 — behaviour no text stated, now in the `methodsText`

| # | Behaviour | Code | Status | Test (C3) |
|---|---|---|---|---|
| 9 | A cell in both populations is its own nearest target, at 0 µm | `jl:_nearest_contacts` | unstated → text and tip; **filed #3440** | **new:** *a cell also in the target is matched to itself* |
| 10 | Only cells of the same frame are compared | `jl:_nearest_contacts` | unstated → text | *cellContacts nearest B is per frame* |

The sentence each setting prints is pinned by *Methods report — contacts and proximity state what each setting ran*
in `methods_report.jl`.

### Stated elsewhere (Decision 7) — all in `SPATIAL.md` → *Cell contacts, points*

| # | Behaviour | Code |
|---|---|---|
| 11 | A cell without a target in its frame has no distance but `contact` 0 | `jl:_run_task` (`NaN .<= x`) |
| 12 | `contact_id` doesn't name the segmentation when a target spans several | `jl:_nearest_contacts` |
| 13 | Frame numbers on one side only: all frames are searched together, with a log line | `jl:_run_task` |
| 14 | A 2D against a 3D segmentation fails | `KDTree` dimensions |
| 15 | A stack with no Z spacing runs at 1 µm per plane; no correction at the image border | `img_physical_sizes`; nothing in `jl` |

**Counts.** C1, 8 claims: 6 match, 2 drift. Unstated → text: 2. Stated elsewhere: 5. Filed: 2. New tests: 1, plus
its part of the sentence test, both watched failing on changed code.

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | "Touch" is not what a centre distance shows | audit | **held** — row 1 |
| H2 | A cell in both populations contacts itself | coordinator's brief | **held** — 689 of 689 cells at 0 µm on the KDIeEm test movie; row 9, #3440 |
| H3 | An emptied target leaves old columns behind | audit | **held** — planted; row 8, #3442 |
| H4 | Z is scaled as X and Y | coordinator's brief | **dropped** — row 2's test |
| H5 | Frames are mixed | coordinator's brief | **dropped** — row 10's test |
| H6 | The approach measures say "nearest surface" whichever contacts step ran | audit | **held** — `track_approach.jl`'s header corrected |
| H7 | Copies of H6 in the `approach_index` docstring and `TRACKING.md`, and no warning of row 9 in the meshes tip | commit fanout review (`fanout-343547cf`, `fanout-8adac574`, `fanout-404c2fd4`) | **held; missed by the audit** — corrected |
