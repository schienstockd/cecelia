# Motility metrics from the Pizzagalli / Cabini / Wortel review — plan

> **Status: in progress (2026-10-31).** P0 done; P1 (#1862), P4 (#1865) and P2 (#1868) merged;
> P3a built (2026-12-31; rules in `docs/TRACKING.md` → *Bouts*) without Decision 1b and without motifs: a motif's
> run is made of windows of a set length, so it follows *Window* and *Top K motifs*, not the cell (agreed 2027-01-02). P3b not started.
> P5 (behaviour around a contact) built 2027-01-02 (rules in `docs/TRACKING.md` → *Around a contact*; *As built*
> under P5). P3c (contacts per partner, Decision 1b) built 2027-01-02 (rules in `docs/TRACKING.md` →
> *Contacts per partner*; *As built* under P3c). Next: P3b. Plan branch history:
> `docs/motility-metrics-plan`.

## Goal

Add the measures and guards the review recommends that Cecelia does not yet have, each on an
existing surface (track measures task, track table, `track_diagnostics` battery, a population-input
behaviour task) — no new engine, no new page.

## What we already have (grep-verified on `origin/main` 93a95574)

| Review item | Where it lives |
|---|---|
| speed, duration, path length, displacement, straightness, displacement/outreach ratio, turning angle, overall angle, asphericity | `_TRACK_AGG_COLS`, `app/src/tasks/tracking/track_measures.jl` → `{vn}__tracks.h5ad` |
| step speed / turning angle per cell | `live.cell.speed`, `live.cell.angle` (cell obs) |
| MSD + log-log slope, directional autocorrelation + persistence lag (1/e) | `app/src/tracking/track_diagnostics.jl` (`track_msd`, `track_autocorrelation`, `persistence_lag`) |
| Hotelling T² (bias, unknown direction), with step spacing | `drift_test` — wired as a **drift QC**, not a biology readout |
| pair angle-vs-distance (local alignment) | `analyze_cell_pairs` / `track_pair_drift` in the battery |
| volume-edge artefact (angle to plane, 32.7°) | `plane_angle_profile` / `plane_artefact` |
| HMM states over time, motif sub-tracks, whole-track clustering | `behaviour.hmm_states`, `behaviour.motif_discovery`, `clustTracks` |
| per-frame cell–cell contact | `<popType>.cell.contact#<target>`, `.min_distance#<target>`, `.contact_id#<target>` (`contactsMeshes`, `cellContacts`) |

## Tracklets — the old R had them, the port dropped them

The old R stack ran celltrackR on the fly, so `subtracks()` was an argument away:
`tracks.aggregate.fun(subtracks.i=)` / `tracks.measure.fun(steps.subtracks=)` in
`old-R-shiny-version/R/trackHelpers.R`, and user-facing on HMM as `skipTimesteps` + `subtrackOverlap`
(`tracks.build.hmm.dt`, same file — recomputes `live.cell.speed`/`angle` over `1 + skipTimesteps`
frames). The track-measures GUI call with `steps.subtracks = 10` is commented out
(`inst/app/modules/server/trackingImagesServer.R:244`).

The port precomputes at native resolution, so the HMM knobs became no-ops and were dropped —
recorded in a former `docs/FUTURE.md` entry (*Temporal downsampling / overlapping tracklets*, removed
once built), which named the blocker as a **storage decision**. Decision 2 below is that decision.

## Contact time — old-R prior art (analysis Rmds, not the package)

`old-R-shiny-version/vignettes/behaviourCD11c.Rmd:1044-1135` and
`behaviourLymphaticVessels.Rmd:1000-1025` computed, by hand per analysis:
- contact time (min) = frame interval × frames in contact (`contact#….TRUE.n`, from `tracksInfo`);
- unique partners per cell: `contact_id#` → the partner's `track_id`, then `n_distinct`;
- time per partner = total contact time ÷ unique partners — the "time spent scanning on individual
  DCs?" question.

No bouts anywhere. Decision 1b makes these first-class.

## Decisions (proposed — numbered for citation; ✋ = the maintainer's call, see *Open questions*)

1. **Arrest is "time in a population", not a speed threshold in a task.** A per-cell filter
   population (`live.cell.speed < 2 µm/min`, gated by the user) carries the threshold. The measure is
   the generic **dwell** summary of a per-cell flag or state per track: fraction of time, number of
   bouts, mean and longest bout (minutes), and censoring counts. The same summary gives **contact
   bouts** (`contact#<target>`), and **HMM state dwell** (the state column; not motifs, see *Status*) — three users,
   so one implementation (rule of three). Follows the "question in the population" rule; folds in
   the BEHAV3D audit's run-length takeaway; supersedes `BEHAVIOUR_READOUT_PLAN.md` P2's arrest item
   and its open question 4. The fraction alone already exists: `track_props` gives
   `<pt>.cell.contact#<t>.mean` and per-state frequencies `{m}.{cat}`. What is new is the bouts.
1b. **Partner-aware contacts, when the target population is tracked.** A flag on `contact#<target>`
   gives partner-blind bouts: a T cell sliding DC1→DC2 without letting go is one bout, and per
   partner it is two. Partner identity = `contact_id#<target>` (a label) → the partner's `track_id`.
   Add `nPartners` and `timePerPartner` (min) next to the dwell columns, and leave them out when the
   target is untracked. `contact_id` holds only the NEAREST partner, so simultaneous contacts would
   flicker and fragment per-partner bouts: P3c stores every partner in range. Decision 5 has the
   nearest-only caveat.
2. ✋ **Tracklets = per-cell window columns, window in MINUTES.** **Built with a TRAILING window**, which
   ends at its cell: a centred one covers a different span at different frame rates
   (`app/src/tracking/track_windows.jl`). The centred wording below is the original proposal.
   `trackMeasures` gains
   `windowMinutes` (0 = off). It writes `live.cell.window.{speed,straightness,displacement}` to cell
   obs, each computed over the centred window of ⌈windowMinutes / frame interval⌉ frames (celltrackR
   `subtracks(i, overlap = i-1)` — maximal overlap). One window per `valueName` run, recorded in the
   track table `uns` and shown in the form (*Auto shows what was picked*). Per-track: median of each
   windowed measure → `live.track.window.{speed,straightness}` (NaN for tracks shorter than the
   window). This resolves all three routes that entry listed at once: minutes, not frames, make
   different frame rates comparable (old `skipTimesteps`); centred windows are the overlapping
   tracklets (old `subtrackOverlap`); and the per-cell columns feed HMM / motif / clustering as
   features with no change to those tasks.
3. **Duration bias is a QC finding, not a footnote.** Fast, straight cells leave the volume sooner, so
   whole-track measures partly measure track length. The battery gains a Spearman ρ of
   `live.track.speed` and `live.track.straightness` against `live.track.duration`. Above a threshold
   (constant in `track_diagnostics.jl`, alongside the others) it banks a `tracking.duration_bias`
   finding: short text "Speed tracks track length (ρ = …)", long text pointing at the windowed
   measures from Decision 2. The `trackDiagnostics` plot adds the scatter. Advisory only, like every
   finding in the battery.
4. **Fürth fit, with a noise term, joins the MSD.** Fit
   `MSD(τ) = 2·N·M·(τ − P·(1 − e^(−τ/P))) + 2·N·σ²` over lags ≤ `max_lag`, which gives the motility
   coefficient M, the persistence time P and the localisation noise σ. M and P are frame-rate- and
   duration-independent, so they join `COHORT_METRICS`. σ is the **noise floor** the review asks for
   (detection jitter inflates speed and turning and deflates arrest, and differs by cell type). If σ
   is large relative to the step length, that is the trigger for track smoothing (see *Not doing*).
   Verify the noise-term form against Thomas et al. 2020 before building.
5. **Directed motion toward a TARGET population, from columns we already write.** Per cell:
   `live.cell.approach#<target>` = −Δ`min_distance#<target>` / Δt (µm/min). Per track:
   `live.track.approachIndex#<target>` = (d_first − d_last) / trackLength, the McCutcheon index with
   "toward the nearest surface of the target population" as the direction (−1 to 1). Generic: the
   target is whatever population the contacts task was pointed at (cells, a segmented vessel, the
   TBM). This replaces a chemotactic index toward a fixed drawn direction, which would be a
   task-specific cue. Caveat to document: the nearest target cell can change between frames
   (`contact_id`), so this is approach to the population, not to one partner.
6. **Dwell is computed on read, in `track_props`, and nothing is stored.**
   `app/src/tracking/track_props.jl` already aggregates any per-cell column per track at read time
   (`{m}.mean/.median/…` for numeric, `{m}.{cat}` frequency for categorical). It is the source for
   track gating and per-track plots, and it never goes stale. Dwell becomes a third aggregate family
   there: for a 0/1 flag (`contact#`, `is.aggregate`) and for each category of a categorical column
   (`hmm.state`, not `motif.class`) it adds `{m}[.{cat}].nBouts / .boutMean / .boutMax / .nCensored`.
   Bout lengths are in minutes, so the frame interval has to reach `track_props`. The suffixes are
   registered next to `_TRACK_NUM_AGG_SUFFIXES` so `track_aggregate_base` keeps inverting the
   names. **Arrest** needs population membership as a per-cell flag. ✋ Either `track_props` gains a
   `pops` argument that turns membership into flag columns before aggregating (P0 costs it), or arrest
   rides on an HMM speed state, which the dwell family already covers. Approach (Decision 5) is
   numeric per cell, so its per-track mean comes free once the per-cell column exists. The index
   itself (first/last distance over path length) is one more motility column in `trackMeasures`, and
   only when `min_distance#*` already exists at measure time.
7. **Dwell is censored data and is summarised that way.** A bout that touches its track's first or
   last frame is censored: the cell left the volume, the movie ended, or tracking broke, and all three
   look the same in the data. The gap rule is answered (Q5: bridge). Per-track columns carry `nBouts` and `nCensored`. The
   **population-level** bout duration (plot, MCP) is a Kaplan–Meier median, never a mean of observed
   bouts. Check Beltman et al. 2009a's truncation correction before building, in case KM alone is not
   enough.
8. **Order index φ goes in the battery, per frame.** |Σvᵢ| / Σ|vᵢ| over each frame's steps, drawn as a
   curve over time — the review's global-alignment readout, and a direct detector for a field-wide
   event (chemokine release, damage). Cheap, no storage. A per-tile φ in the landscape is optional and
   comes later.

9. **How a bout is measured** (P3a; settles what Decision 7 left loose).
   - Length = last in-frame − first in-frame + one frame interval, so a one-frame contact lasts one
     interval, not zero.
   - A frame that was not measured is a gap (Q5), never an out-frame. A NaN flag is one. **For contacts the
     flag does not say so:** both routes write `contact#` = 0 where `min_distance#` is NaN, i.e. no target
     cell was found in that frame (`cellContacts.jl`, `cell_contacts_mesh_run.py`). So a `contact#<target>`
     bout is read together with its `min_distance#<target>`, and a non-finite distance is a gap. Without
     this, one frame of failed target segmentation cuts a long contact into two short ones. The stored
     columns stay as they are, so `contact#….mean` does not change.
   - **Frames without a target are bridged up to a limit:** 1 minute, turned into missed frames per image
     by the conversion the tracker's `maxGapMin` uses (`"timeAs": "missed"`, `"minFrames": 1`). The floor
     of one frame means a movie slower than 30 s a frame still bridges a single one, so there the span is
     longer than a minute; the tip gives the limit in frames for the image. With sparse targets such a
     frame can be a real absence, and unlimited bridging would join two contacts minutes apart. A longer
     stretch ends the bout as end-censored, and an in-frame straight after it starts a start-censored one.
   - A missing detection of the **tracked cell** stays as Q5 has it: bridged, whatever its length, because
     the tracker made it one track. Such gaps are at most Allowed gap in tracks made from 0.2.16 on; older
     tracks can hold longer ones, as can tracks joined by hand (`docs/TRACKING.md`).
   - A bout is **start-censored** when it holds the track's first measured frame and **end-censored**
     when it holds the last (or a target-free stretch over the limit cut it). `nCensored` counts bouts with either.
   - `boutMean` and `boutMax` use observed lengths, censored bouts included, so both are lower bounds
     when `nCensored > 0`. Their tips say so.
   - The Kaplan–Meier curve takes only bouts whose **start was seen**; an unseen end is right-censored.
     A bout already running when the track starts is more likely to be a long one, so adding it as
     right-censored would bias the curve. How many were left out is shown beside the curve.
   - A median the curve never reaches is reported as "not reached", with the longest time followed,
     never as a number.
   - No built-in long/short cut-off. A user who wants one gates tracks on `boutMax`, once P3b puts it on
     the gate axes.
10. **Behaviour around a contact is read per event, against cells not in contact** (P5). An event is one
   P3a bout of a 0/1 flag on a tracked cell; `contact#<target>` is the first use.
   - *Before* is the `aroundMinutes` ending at the last out-frame ahead of the bout, *during* is the bout's
     in-frames, *after* is the `aroundMinutes` starting at the first out-frame behind it. The window is
     snapped to whole frames (`window_span`); one shorter than two frames is refused with a message,
     since a turn needs three positions.
   - **A phase is a sub-track, and only what lies wholly inside it counts.** Speed, turning angle and
     straightness are recomputed on the phase's own positions with the existing `Track` functions, as
     `window_measures` does. The stored columns can't be averaged by phase: `live.cell.speed` belongs to
     the step ending at its cell, `live.cell.angle` to the turn one cell earlier, and `live.cell.window.*`
     to the whole window behind it, so each would leak across the boundary. The step into and the step
     out of a contact belong to no phase.
     The phase's `Track` keeps every position the cell has between its ends, frames without a target
     included, and is given the frame interval: without it a turn across a missing frame would be
     counted, which `live.cell.angle` leaves out.
   - Shape and intensity are read per frame, so they average over the phase's frames.
   - A side counts only when it was seen: *before* needs a seen start, *after* a seen end, and both the
     whole window measured and free of another bout of the same flag.
   - **Comparing groups within one phase uses every event that has that phase.** Asking a *before* value
     to have an *after* too would drop contacts the track's end cut off, mostly long ones, and unequally
     between groups that differ in contact length.
   - **Comparing phases with each other uses the events that have all the phases shown**, or a phase
     would be read on other events than its neighbour. This is the plot's second view, and its title
     says it holds complete events only. For straightness it shows *before* and *after*, and complete means
     those two.
   - Which events count is decided per measure: *during* needs one frame for shape, two positions for
     speed, three for a turn. Straightness has no *during*, since it falls with length and bouts differ
     in length.
   - Each view shows, per group and phase, how many events were left out and why (start not seen, end
     not seen, too short, another contact nearby, window not fully measured). The difference readout adds
     the events with no reference track, which the raw one keeps.
   - **Reference:** tracks of the same population and image, measured over the same frames, with no
     bout of that flag in them. An event with no such track has no reference. The readout is event − reference, with the raw values
     beside it. This removes movie-wide changes over time. It does not make contacting and
     non-contacting cells alike, and the plot's tip says so.
   - **No column of that contacts run is offered** (`_contact_col_names`, containment and `contact_id#`
     included), nor its `approach#`: they change around a contact by definition. HMM states, motifs and
     `live.cell.window.*` are not offered either, since they look beyond their own frame.
   - **No claim of attraction.** A cell wandering at random also heads for the target just before it
     touches it, because only the ones that did are picked. So "straighter before contact" can be
     compared between groups, and only with their speeds shown, but does not show a cell sensed its
     target. That needs a null of its own and is not in P5.
   - **The unit:** events average to their track, tracks to the image, then the plot's own unit setting
     (image or replicate) applies. Events are never the n.

## Phases

Each phase is independently shippable, ordered by value per cost.

### P0 — audit (½ day, no code)
- Where are short tracks dropped today (track measures, plots' min-duration filters, gating
  defaults, HMM `drop_na`)? The review says dropping them makes the selection bias worse; we need the
  real list before P1's text recommends anything.
- Cost of feeding population membership into `track_props` as flag columns (Decision 6's arrest
  route): is there a cheap per-cell membership read (`pop_membership_fetch`?), and does the
  track-gating path call `track_props` once per plot or per gate?
- How the frame interval reaches `track_props` (bout lengths in minutes).
- Confirm `Track` / `_step_dists` treat frame gaps the way Decision 2's windows assume.

**P0 findings (2026-10-31)** — answered by reading the code:
- **The tracker itself drops short tracks.** `bayesianTracking` removes every track under
  `minTimepoints` (default 5) before writing (`python/cecelia/utils/tracking_utils.py`, the "filter
  short tracks" step); those cells come back untracked. That is the short-track removal the review
  says amplifies selection bias, applied before any measure runs. Nothing downstream (track measures,
  `track_props`, HMM) drops by length — they return NaN for too-short inputs. Worth an option and a
  form tip once P1's `tracking.duration_bias` finding shows real data is affected; not changed here.
- **btrack bridges gaps** (`max_lost = 5` in `cell_config.json`), so tracks DO contain missing
  frames. `step_speeds` divides by the real Δt, so per-cell speed is gap-safe; P2's windows must be
  windows in TIME (the Δt between positions), never a count of positions. Same for Decision 7's
  bout lengths.
- **Frame interval reaches `track_props`** for free: it holds the image, and `img_physical_sizes(img)`
  returns `(pixel_res, time_step)`.
- **Membership read for arrest**: `pop_membership_fetch` (`gating/popmanager/pop_df.jl`) is the
  canonical reader; costing it per track plot remains for P3.

### P1 — guards in the battery (no storage change)
Decisions 3, 4 and 8. Touchpoints: `track_diagnostics.jl` (three functions plus the summary fields),
`qc/text.jl` (`tracking.duration_bias`), `COHORT_METRICS`, `api/src/tracking_api.jl` (wire fields),
the `trackDiagnostics` panel (scatter, Fürth line, φ curve), `docs/TRACKING.md` table, golden tests
in `app/test/suite.jl` (Fürth on a simulated PRW with known M/P/σ). About 7 files.

### P2 — windowed (tracklet) measures
Decision 2. Touchpoints: `TrackMeasuresParams` + its JSON spec (`windowMinutes`), the per-cell block
and `_TRACK_AGG_COLS` in `track_measures.jl`, `plotDefinitions/track_measures.json`, the
`cell_cards.jl` list and `docs/TRACKING.md`. Tests: the window matches celltrackR `subtracks` + `straightness` on the golden fixture. About 7 files.

### P3 — dwell / bouts (arrest, contact, state)
Decisions 1, 6 and 7. Touchpoints: `track_props.jl` (dwell family, suffix constant, the
`track_aggregate_base` naming rule), its testsets in `app/test/suite.jl` (bouts, censoring, gaps), a
KM dwell plot definition (population-level, per `docs/PLOTS.md`), the MCP summary picks the columns up
(check `mcp/cecelia_mcp/guidance.py`), `docs/TRACKING.md` / `docs/ANALYSIS.md`, and a pointer in
`BEHAVIOUR_READOUT_PLAN.md`. About 6 files, plus the `pops` route for arrest if chosen.

#### P3 — what building it actually takes (found 2026-10-31, before starting)

The plan treated P3 as "a suffix family in `track_props`". Reading the read path, it is three pieces:
1. **Pure bouts** (`tracking/track_bouts.jl`): run-lengths of a per-cell 0/1 or categorical series in
   TIME, with the answered gap rule (bridge a missing detection when in on both sides; a measured
   out frame ends the bout; Decision 9 sets the limit) and start/end censoring; plus a Kaplan–Meier median over bouts.
   Unit-testable alone.
2. **`track_props` family**: `{m}[.{cat}].nBouts/.boutMean/.boutMax/.nCensored`, registered beside
   `_TRACK_NUM_AGG_SUFFIXES` so `track_aggregate_base` inverts them (with `cell_cols` the longest-base
   rule already handles `{m}.{cat}.boutMax`; the name-only rule needs the suffixes stripped first).
   Needs the frame interval (`img_physical_sizes`) inside `track_props`.
3. **Reachability — the part the plan missed.** Nothing computes unless a plot or gate NAMES the
   column (`pop_df` → `track_aggregate_measures`), and the track gate-axis picker today offers only the
   motility table (`/api/gating/channels` `columns`); per-track aggregates of cell columns are offered
   only by the clustering feature picker (`cellObsMeasures` + `trackAggregates`). So P3 needs the
   channels endpoint to list dwell columns for flag/categorical obs, and the axis picker to show them
   (`frontend/src/utils/measureGroups.ts` grouping). Arrest via a gated population (answered Q2) adds
   population membership as flag columns (`pop_membership_fetch`) and a picker entry per population.
Split into P3a (1 + 2 + clustering-picker exposure, contacts and HMM states, and the Kaplan–Meier plot of
Decision 9) and P3b (gate-axis picker + population-membership flags for arrest). P3b changes the gating
UI — needs the maintainer's eyes. Since then `popfrac:<path>` (`track_pop_fractions`,
`tracking/track_classes.jl`) has shipped a track's share of cells in a population, so P3b reuses its
membership read and adds only the bouts.

#### P3c — contacts per partner (Decision 1b, after P5)
Asked for 2027-01-02. P3a counts a cell sliding from one target to the next as one contact; this follows
each partner (the target's `track_id`) on its own.
1. **Every partner in range, not the nearest.** `contact_id#` holds the nearest target only, and split
   on the nearest, a swap between two held targets reads as contacts that ended. So
   `cellContacts` and `contactsMeshes` also store, per cell and frame, every target within the contact
   distance (mesh route: overlapping counts, as in `contact#`), with its segmentation and `track_id` **at
   run time**. Labels joined later would point at other cells once the target is segmented again.
   Contacts run before this lack the list: the measures are not offered until the task is run again.
2. **Store**: a pairs file beside the cell table (an obs column holds one number per cell). First check
   whether the neighbour graph's format serves (`save_graph`, `spatial_graph_edges`); its radius mode is
   the points route's list, the mesh route's surface distances are not in it. Names, clearing and run
   delete live in `contact_targets.jl`.
3. **Bouts**, on `track_bouts`: a partner is (segmentation, `track_id`), and its bout ends when it is seen
   out of range, whoever is nearest. A partner not detected in a frame follows P3a's rule for a frame
   without a target: bridged up to 1 min, after that the end is unseen.
4. **Outputs**: `nPartners`; `timePerPartner` (min) = the mean over partners of each one's own contact
   time, not the total ÷ partners used in old R; and a *per partner* choice on the bout-duration plot
   (bouts with two partners may overlap). Not offered where the target is untracked. Partners in range
   without a track are left out and their share shown; a partner whose track breaks counts twice
   (documented).
5. **Files**: both contact tasks, `contact_targets.jl`, `mesh_utils.py` (an all-in-range search),
   `track_props.jl`, `track_bouts.jl`, `bout_duration.jl` + its definition, `docs/TRACKING.md`; label →
   `track_id` through `_tracked_label_ids`.
6. **Planted tests** (`pixi run test-harness`): a slide from one target to the next gives two; two targets
   held for 10 min with the nearest swapping give two whole contacts and 10 min per partner; the same
   label and `track_id` in two pooled segmentations stay two partners; a partner gap within and over the
   limit; the target segmented again leaves the values unchanged.

**As built (2027-01-02)**, where the text above left a choice or the code had its own view:
- **Store**: not the neighbour graph's format. It is undirected, needs a Python writer, and has no place for the
  frames a target was found in, without which "out of range" and "not detected" look the same. The list is a JSON sidecar
  of the cell table like the HMM fit record's, so renaming, deleting, exporting and importing a segmentation already cover it.
  It holds no distances. Nothing is listed where the target is untracked.
- **Cost**, planted: 100,000 cells over 100 frames, tracked, add 0.05 s and 0.15 MB to a run at 10 µm, and 0.2 s and 0.5 MB at
  50 µm (730,000 pairs). A still of 120,000 untracked cells adds nothing. By surface, 500 cells against 500 take 1.7 s a
  frame; the list adds 0.3 s at 10 µm and 3.5 s at 50 µm.
- A track that touched only targets without a track has no `nPartners`, rather than 0.
- Cluster tracks gets its own chip (`partners:<contact>`), so a saved `bouts:<contact>` still means what it did.
- **Checked** on copies of seven real movies at 30, 15 and 10 µm: partners, time per partner and every bout equal a separate
  calculation from positions and tracks, and the columns and plots there before are unchanged. That shows the code runs,
  not how those cells behave. By surface it ran on planted cells only. The first look on real data is the maintainer's.
- `timePerPartner` counts cut contacts at the length seen, as `boutMean` does (Decision 9), and `nPartners` can grow with
  track length (Decision 3). `docs/TRACKING.md` says both.
- The plot is *each contact* by default. The definition JSON needed no change.

### P4 — approach toward a target
Decision 5. `trackMeasures` writes per-cell `approach#<target>` and the per-track index for each
`min_distance#*` column present at measure time (re-run it after contacts). Per-track means then come
free from `track_props`. About 3 files.

### P5 — behaviour before, during and after a contact (after P3a)
Decision 10. From the germinal-centre paper below: we have contacts per frame, but nothing lines tracks
up on one (grepped `app/src`, `api/src`, `frontend/src`, `python/cecelia`, `docs`, 2026-12-31).
1. **Pure events** (`tracking/track_events.jl`): P3a bouts + the track's times, positions and frame
   interval (or one per-frame series) → before / during / after values per event, with the seen-side rule
   and the reference. Unit-testable alone.
2. **A plot definition** on the behaviour summary page and the Analysis board (`docs/PLOTS.md`): value
   or difference from reference on y, split by population and group. Two views (Decision 10): **groups
   within one phase**, the default, on every event that has the phase; and **phases side by side**, three
   phases on x, on complete events only. Read on demand; nothing stored. The number of events, tracks and
   images is shown per phase and group, with the events left out and why.
3. **Tests with planted answers** (`pixi run test-harness`): tracks that slow only during contact read
   as slower during and unchanged before and after; tracks that ignore contact read as no difference
   from reference (the flag is planted independently of movement: with contacts from geometry, faster
   cells meet more targets); one frame without a target cell inside a contact leaves it one event, at 15 s and at 60 s a frame; a stretch
   over the limit does not; a missing frame inside a phase adds no turn; a movie-wide slowdown is removed by the reference; a bout cut by the track's end
   gives no *after*, yet
   still counts for *before* in the default view and not in the side-by-side one.

**As built (2027-01-02)**, where the text above left a choice or the code had its own view:
- The default view shows one phase at a time, picked in the header, not three panels at once.
- Across images a dot is an image or a replicate; "each track" is offered on a single image only, as the unit rule says.
- *Around* starts at 2 min.
- The test between phases is paired, since each dot has all of them, and is made within each population. Grouped by an image
  attribute, the test is between the groups, within each population and phase. On one image it warns that the n is tracks.
- Movement is read in the plane or in 3D as the stored `live.cell.speed` was. On the project it was checked on, tracks of
  one set had been measured both ways, which the plot now says.
- A measure that comes out empty in a full window counts as *window not fully measured*, in a contact as *too short*.
- The plot states no claim (no claim strip): a claim is checked against a stored column, and this has none.

The first look on real data is the maintainer's. Not in P5: grouping event curves into named patterns,
events from three populations at once.

## Why P5, and what was tested (2026-12-31)

Two papers were audited; rows in [`EXTERNAL_AUDITS.md`](../ai-assist/EXTERNAL_AUDITS.md).

- **Contact length and the approach to a contact are what separated the groups** in Min et al. 2026
  ([bioRxiv](https://doi.org/10.64898/2026.09.02.748910), EZH2-mutant germinal-centre B cells):
  similar numbers of T helper cell contacts, shorter ones in the mutant, and straighter movement before
  contact in the wild type. Their 10-minute tracks cut long contacts short and their 7-minute cut-off
  comes from the same data, hence Decision 9. They compare events across cells with no reference, hence
  Decision 10.
- **A sharp-turn measure was tried and dropped**; see *Not doing*.

## Answered (the maintainer, 2026-10-31)

- **Q1 → one window per run.** `windowMinutes` on `trackMeasures`; a second time scale is a second
  segmentation run. Decision 2 locked as written.
- **Q2 → arrest via a gated population.** `track_props` takes population membership as per-cell flags
  (through `pop_membership_fetch`) and the dwell family aggregates them; no speed threshold anywhere.
- **Q3 → no smoothed arrest column.** The windowed per-cell speed (P2) is the smooth stop/go signal.
- **Q5 → bridge gaps.** A missing detection with contact (or membership) on both sides continues the
  bout; only a MEASURED out-of-population frame ends it. Censoring at track start/end is unchanged.
- **Q4 shrinks:** dwell is compute-on-read, so no column is stored under a population's name — a
  rename can only break a saved track gate drawn on a dwell column. Key the columns by population
  path (the same rule as `contact#<target>`); revisit only if a renamed gate actually breaks.

## Open questions (the maintainer) — as first asked

1. **Decision 2 storage.** One window per `valueName` run (proposed), or several windows side by side
   (`live.cell.window5m.speed`, `…window15m…`)? Side by side lets HMM mix scales, at the cost of a
   column per window per measure.
2. **Arrest route (Decision 6).** Population membership into `track_props` (most general; costs a
   membership read on every track plot), or arrest as an HMM speed state's dwell (free once P3
   lands, but needs an HMM run first)?
3. **Smooth arrest.** The review recommends a smoothed arrest coefficient for ML (Pizzagalli et al.
   2019b). Its formula has not been read yet. Worth adding as a column next to Decision 1's fraction,
   or do the windowed speed columns (Decision 2) already cover it?
4. **Column naming by population** (only if the `pops` route wins). Dwell columns keyed by
   population path break when a population is renamed. Key by a stable population id plus a display
   name, as clustering does?

5. **Gap rule inside a bout.** (a) A frame gap ends the bout, censored on both sides — consistent
   with the battery's "a time gap is not a lag". (b) Bridge missing detections when the cell is in
   contact on both sides (nothing shows it let go), and only a measured non-contact frame breaks the
   bout — this stops tracker gaps (`maxLost`) from fragmenting contacts. Proposed by the BEHAV3D
   audit session.

## Not doing (and why)

- **Optical-flow histograms (HOF/HOOF), video action recognition** — for data that cannot be
  tracked; ours can.
- **Kalman smoothing of track positions** — not until P1's σ shows detection noise is material
  ("measure before calling it a bug"). If it does, it becomes a `trackMeasures` option.
- **Chemotactic index toward a fixed, user-drawn direction** — covered generically by Decision 5 with
  the structure segmented as a population.
- **A sharp-turn measure** (largest angle between the net moves before and after a frame) — tested
  2026-12-31 on the public [CBVCC](https://www.dp-lab.info/cbvcc/) data: 300 clips of skin T cells,
  labelled for a sudden turn. Balanced accuracy of a logistic regression, cross-validated by source
  movie: hand-drawn tracks 0.82 with our whole-track measures, 0.84 with windowed straightness, 0.85–0.86 with the turn
  added (3, 5 or 8 min); simple automatic tracks 0.75, 0.73 and 0.72–0.75. All within each other's
  intervals. The labels were pre-sorted on the hand-drawn tracks' turning angle, so that arm flatters.
- **Rayleigh test** — Hotelling already covers unknown-direction bias; Rayleigh adds a 2D-only
  variant.
- **Per-image internal-control normalisation** (the review's fix for movie-to-movie variation) — an
  analysis-board feature rather than a measure; a `docs/TODO.md` item if someone wants it.
- **Simulation-based robustness checks** — celltrackR's simulators were not ported; out of scope.
