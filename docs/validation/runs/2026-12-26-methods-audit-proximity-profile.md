# Methods audit · `spatialAnalysis.proximityProfile` · 2026-12-26

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P2.
**Code:** audited at `78867a7c9` (origin/main); the hashes below are of the PR that adds this entry.
**Verdict:** bands, shares, wave statistics and areas match their definitions, in µm and per frame. The step had no
Methods sentence; it has one now. One defect matters to a published result: the 0.5 added to every count lifts rare
populations in small bands, so one with no cell in a band can read as enriched there (#3441, filed, not fixed:
Decision 6). An empty population also shrinks the default reference in that image (#3447, filed). #3436, until now only read from the code, holds on a planted padded canvas. QC blamed a
missing edge distance when the cells were only past the maximum. Behaviour below Methods resolution is in
[`docs/SPATIAL.md`](../../SPATIAL.md) → *Proximity profile*.

**Re-read after #3433, #3435, #3441 and #3447 were fixed** (the text versioned at 0.2.16; the hashes are of that code):
the 0.5 is added to the observed and the expected number, so a band with fewer cells than expected can't read as
enriched; the default reference is the counted populations' segmentations, empty populations included; image density
leaves drift padding out, except inside a frame's box and after the
*Edit image* steps the text names. Rows 7, 13, 14, 15 and 23 describe older runs.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

`ProximityProfileParams` counts under `ProximityProfile`, the definition before it. The edge run it can read has its
own audit; here only the readers of its columns and outline are inputs.

```methods-audit
task: spatialAnalysis.proximityProfile
8d0c6e167e41  app/src/tasks/spatialAnalysis/proximityProfile.json#methodsText
7f683216292a  app/src/tasks/spatialAnalysis/proximityProfile.json#purpose
7d7a2fb3c0c3  app/src/tasks/spatialAnalysis/proximityProfile.json#useWhen
8fc25fcf258b  app/src/tasks/spatialAnalysis/proximityProfile.json#notWhen
4f53cda18c2b  app/src/tasks/spatialAnalysis/proximityProfile.json#citations
92d7043b33cc  app/src/tasks/spatialAnalysis/proximityProfile.json#requires
8ea18e871f9b  app/src/tasks/spatialAnalysis/proximityProfile.json#params.label
3afa93ca77b2  app/src/tasks/spatialAnalysis/proximityProfile.json#params.default
18968821a30d  app/src/tasks/spatialAnalysis/proximityProfile.json#params.options
a650cdb4e2af  app/src/tasks/spatialAnalysis/proximityProfile.json#params.tip
23eaadb79963  app/src/tasks/spatialAnalysis/proximityProfile.json#params.showIf
816e0397ca75  app/src/tasks/spatialAnalysis/proximityProfile.json#params.min
25553898835f  app/src/tasks/spatialAnalysis/proximityProfile.jl:ProximityProfile
903359627ac0  app/src/tasks/spatialAnalysis/proximityProfile.jl:_edge_source
4960f3fc700f  app/src/tasks/spatialAnalysis/proximityProfile.jl:parse_proximity_profile_params
1483aba1c7b7  app/src/tasks/spatialAnalysis/proximityProfile.jl:_proximity_members
dec90f1a6c4c  app/src/tasks/spatialAnalysis/proximity_edge.jl:_proximity_density!
d58e53a1094b  app/src/tasks/spatialAnalysis/proximityProfile.jl:_run_task
ee7e9743baa4  app/src/tasks/spatialAnalysis/proximity_bands.jl:PROXIMITY_PSEUDOCOUNT
40f296515ff7  app/src/tasks/spatialAnalysis/proximity_bands.jl:proximity_bands
1fc29cfd8bdd  app/src/tasks/spatialAnalysis/proximity_bands.jl:proximity_band_index
fb15cbc73217  app/src/tasks/spatialAnalysis/proximity_bands.jl:_side_bands
f12b4a983847  app/src/tasks/spatialAnalysis/proximity_bands.jl:proximity_edge_bands
141f02899aed  app/src/tasks/spatialAnalysis/proximity_bands.jl:proximity_edge_band_index
ab24967304ac  app/src/tasks/spatialAnalysis/proximity_bands.jl:proximity_records
e1487acc4b54  app/src/tasks/spatialAnalysis/proximity_bands.jl:proximity_edge_findings
69fe4388cbd7  app/src/tasks/spatialAnalysis/proximity_bands.jl:PROXIMITY_MIN_BAND_CELLS
56e41ee8e613  app/src/tasks/spatialAnalysis/proximity_bands.jl:proximity_findings
0a899a540d10  app/src/tasks/spatialAnalysis/proximity_bands.jl:_per_mm
609f64eab0da  app/src/tasks/spatialAnalysis/proximity_bands.jl:proximity_band_areas
f8dee585d101  app/src/tasks/spatialAnalysis/proximity_bands.jl:proximity_add_density!
5a27d81c0bfb  app/src/tasks/spatialAnalysis/proximity_edge.jl:proximity_edge_lookup
96270f30f53e  app/src/tasks/spatialAnalysis/proximity_edge.jl:proximity_edge_placer
bff4cde39a2f  app/src/tasks/spatialAnalysis/proximity_waves.jl:PROXIMITY_ONSET_FRAC
15bcef3a8ce3  app/src/tasks/spatialAnalysis/proximity_waves.jl:proximity_wave_stats
74a5ce004f78  app/src/tasks/spatialAnalysis/region_edge_axis.jl:signed_edge_distance
a92035ddf7b7  app/src/region_edge_lines.jl:region_edge_columns
c81cf767494b  app/src/tasks/spatialAnalysis/region_edge_axis.jl:region_edge_shape
d48f5ea3552e  app/src/tasks/spatialAnalysis/region_edge_axis.jl:region_edge_cell_fractions
14d97d20466c  app/src/tasks/spatialAnalysis/region_edge_axis.jl:is_tissue_edge
619aec5871fc  app/src/tasks/spatialAnalysis/cellContacts.jl:_centroid_matrix
638cebd37b39  app/src/tasks/spatialAnalysis/cellContacts.jl:_nearest_contacts
648baf7ecd18  app/src/tasks/spatialAnalysis/cellContacts.jl:_target_cloud
6eab25f08f1d  app/src/model/image.jl:img_physical_sizes
cf4fd3fc0ab1  app/src/gating/popmanager/mixed_resolution.jl:pop_df_multi
93c3b95f1118  app/src/label_props.jl:scale_centroids!
```

## Claims

Status: **match**, **drift**, **unstated**, **stated elsewhere**, as in the
[`afCorrect` entry](2026-12-21-methods-audit-af-correct.md). `jl` = `app/src/tasks/spatialAnalysis/proximityProfile.jl`;
`pb`, `pe`, `pw` = `proximity_bands.jl`, `proximity_edge.jl`, `proximity_waves.jl` beside it. Tests are in
`app/test/suite/proximity_profile.jl` (P) and `proximity_waves.jl` (W).

### C1 — the spec as it stood

| # | Claim | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | `purpose`: "near a structure or across a region edge, in distance bands" | `jl:_run_task` | match | P, W end to end |
| 2 | "Nearest structure cell" | `jl:_proximity_members`: centre to centre, same frame | match; the tip now says centres | P, *on a real calibrated timecourse* (brute force, in µm) |
| 3 | "Region edge: signed, negative inside" and "its own cells are counted too" | `pe:proximity_edge_lookup`, `proximity_edge_placer` | match | W, *from a region edge on a movie* |
| 4 | Band width, "Width of each distance band from the structure" | `pb:proximity_bands`, `proximity_edge_bands` | **drift**: also from an edge | tip shortened; P and W, *bands + band index* |
| 5 | Bands: "from the structure, or per side of the edge; then one open band" | as row 4 | match | same |
| 6 | Maximums: "0 = Bands, then one open band" | `pb:_side_bands`, `proximity_edge_band_index` | match; the last band is cut at the maximum | W, *signed band index* |
| 7 | Reference: "Shares are of these cells; empty = all cells" | `jl:_run_task` always adds the counted cells; empty = only the segmentations that hold a counted cell | **drift** | tip corrected, the sentence says it; `proximity_reference_superset.jl`; **filed #3447** |
| 8 | Density per: "Area each band covers; tissue leaves out empty slide" | `pb:proximity_band_areas`, `proximity_add_density!` | match, but "image" includes drift padding (#3436) | W, *band area + density*; row 15 |
| 9 | Tissue outline: "run of the all-cells root" | `is_tissue_edge` refuses others | match | `region_edge_axis.jl` |
| 10 | `useWhen`, `notWhen` | — | match; a vessel segmented as one object is a single point (`SPATIAL.md`) | — |
| 11 | Defaults: 15 µm, 3 bands, structure, image area, no maximum | the same in the spec and `ProximityProfileParams` | match | P, *dispatch + params* |
| 12 | QC and log: "No cell has an edge distance", "check its segmentation", "Pick a population that is not the structure itself", "N counted of M reference cells" | all also hold for cells past a maximum, an empty gate, or frames without structure | **drift** | four texts corrected; **new** assertion in P, *QC findings* |
| 13 | Comments: enrichment is against "the whole image"; the 0.5 makes an empty band read "strongly depleted" | `pb:proximity_records`: cells in no band are left out of both shares; row 14 | **drift** (comments, and the MCP tool's text) | corrected |

`citations` is empty, rightly: the arithmetic is Cecelia's own. The SPACEc paper named in `pb`'s header as the idea's
source resolves on Crossref.

### C2 — behaviour no text stated, now in the `methodsText`

| # | Behaviour | Code | Status | Test (C3) |
|---|---|---|---|---|
| 14 | 0.5 on every count can turn a rare population's depletion into enrichment | `pb:proximity_records` | unstated → text; **filed #3441** | **new:** in P, *shares, enrichment, overlapping populations* |
| 15 | Image density counts drift padding as area | `pb:proximity_band_areas` | unstated → text; #3436, now run: 178,000 instead of 18,000 µm² in the outer band, shares unchanged | — |
| 16 | The expectation is the share over all bands: cells in no band are left out | `pb:proximity_records` | unstated → text | **new:** same testset as row 14 |
| 17 | Structure cells, and frames without one, are left out; a cell counts once per frame | `jl:_proximity_members` | unstated → text | P, end to end; **new:** a structure of one cell |
| 18 | Peak, centroid, width, onset and order come from closed bands, off shares, or off density with a tissue outline | `pw:proximity_wave_stats` | unstated → text | W, *worked by hand*, *read density* |

The sentence each setting prints is pinned by *Methods report — contacts and proximity state what each setting ran*
in `methods_report.jl`.

### Stated elsewhere (Decision 7) — all in `SPATIAL.md` → *Proximity profile*

| # | Behaviour | Code |
|---|---|---|
| 19 | No permutation, no p-value; the image is the unit | `pb` header; `plot_data.jl:_proximity_matrix` averages images |
| 20 | No correction at the image border | nothing in `jl` or `pb` |
| 21 | Wave statistics weigh bands alike; an empty band counts as 0 | `pw:proximity_wave_stats` |
| 22 | In sparse tissue the outline leaves the gaps out, so density reads high; counts aren't cut to it | `pb:proximity_band_areas`; planted, 581 against 333 cells/mm² |
| 23 | A region name re-used on a second segmentation (#3435) | `region_edge_shape` |

**Counts.** C1, 13 claims: 9 match, 4 drift. Unstated → text: 5. Stated elsewhere: 5. Filed: 2 (#3441, #3447); #3436
confirmed. New tests: 4 assertions in P and the sentence test, each watched failing on changed code.

Copies of row 7's claim in the MCP texts and `jl`'s comments were corrected after the commit reviews
(`fanout-f9cc753e`, `fanout-c85eb35c`, `fanout-3e57ac52`).

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | The 0.5 turns the sign for rare populations | audit | **held** — planted; row 14, #3441 |
| H2 | Cells past a maximum change the expectation | audit | **held** — 828 of 1377 cells left on the test movie; row 16 |
| H3 | QC names the wrong cause for an empty population | audit | **held** — planted; row 12 |
| H4 | Image density counts padding | regionEdge audit (#3436), from the code | **held** — planted; row 15 |
| H5 | Padding also reaches a density inside a tissue outline | audit | **dropped** — outer band 10,485 against 11,111 cells/mm² |
| H6 | The stratified null (`stratified_null.jl`) applies here | coordinator's brief | **dropped** — only *Interaction matrix* and *Spatial pattern* use it; row 19 |
| H7 | "Band width … from the structure" is wrong for an edge run | audit | **held** — row 4 |
| H8 | The reference is more than the picked cells | audit | **held** — row 7 |
| H9 | A hidden density setting leaks into the sentence of a structure run | audit | **dropped** — sentence test |
| H10 | The audit's sentence and tip said the default reference is all segmented cells; it is those of the counted populations' segmentations | commit result review (`result-e3affa53`) | **held; the audit's own error** — corrected |
| H11 | An empty population takes its segmentation out of the default reference in that image | commit result review (`result-e3affa53`, second round) | **held; missed by the audit** — planted (share 0.19 became 0.32); row 7, #3447 |
| H12 | Copies of "against the image's composition" in `jl`'s header, `JULIA_APP.md` and `mcp/README.md` | commit fanout review (`fanout-11fdcfc7`, `fanout-780e1ccf`, `fanout-f9cc753e`) | **held; missed by the audit** — corrected |
