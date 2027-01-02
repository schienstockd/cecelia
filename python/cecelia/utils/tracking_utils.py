"""
Bayesian (btrack) cell tracking — port of the old cecelia `bayesian_tracking_utils.py`.

btrack (Ulicna et al. 2021, Front. Comput. Sci.; https://github.com/quantumjot/btrack)
links per-cell centroids across time into tracks. This module reads centroids from a
segmentation's label-props H5AD, runs btrack, and writes the lineage columns back into the
same H5AD `obs`, following our AnnData convention (docs/DATAMODEL.md):

  - `obs.index`      = integer cell label (preserved; we align on it)
  - `X` / `var`      = feature matrix (preserved untouched)
  - `obsm['spatial']` + `uns['spatial_cols']` = centroids (`centroid_x`/`_y`/`_z`, present axes)
  - `obsm['temporal']` + `uns['temporal_cols']` = time (`centroid_t`)

Track lineage is identity, not a measurement, so it goes into `obs` (NOT `X`):
`track_id, track_parent, track_root, track_state, track_generation, cell_id`. Cells not in
a track get `NaN`. No track *measures* (speed/angle) are computed here — gating on track
properties is a later phase (docs/POPULATION.md).

Membership for the gated case is resolved by Julia (the sole gate evaluator) and handed to
us as an explicit list of label IDs — we never evaluate gates here.

Coordinates are scaled to **µm** before btrack sees them (`physicalSizes` from Julia's
`img_physical_sizes`, skimage order `[sz, sy, sx]`), so every distance param —
`maxSearchRadius`, `distThresh`, `thetaDist` — is in µm. This matches `track_measures`,
which already reports µm/min from the same accessor, and handles anisotropic Z: at
0.33 µm XY vs 2 µm Z, pixel-space tracking under-counted a one-plane hop 6-fold.
"""
import os

import numpy as np
import pandas as pd
import anndata as ad

import btrack
from btrack import config as btrack_config
from btrack import utils as btrack_utils
from btrack.models import MotionModel

import cecelia.utils.label_props_utils as label_props_utils
from cecelia.utils.atomic_io import write_h5ad_atomic

# btrack Track.to_dict() fields we keep (per-timepoint rows; ID == btrack track number)
_TRACK_COLS = ("ID", "parent", "root", "state", "generation", "t", "label_id")
_POS_COLS = ("x", "y", "z")

# `track_source` sentinel written when tracking runs on the whole segmentation, not on a gated pop.
# Bypasses the pop→pop conflict/attribution rules (whole-seg is the documented "prime everything"
# mode, docs/todo/MULTI_POP_TRACKING_ORPHANS_PLAN.md decision 1). Kept as a module-level const so the
# conflict detector, `_write_back`, and the Julia writer's mirror (`WHOLE_SEG_TRACK_SOURCE` in
# `app/src/gating/population_manager.jl`) all agree on the string.
WHOLE_SEG_TRACK_SOURCE = "whole_seg"

# Join candidates (links + divisions) per tracklet the optimiser is handed. Successful runs on real
# 2P data had 0.9-1.8; a 2D SIM movie at `distThresh = 10` µm had 86 links per tracklet and, with
# branching, 5200 links + divisions, and never returned. Above the cap the run stops with a suggested
# `distThresh` that brings it to `_HEALTHY_JOINS_PER_TRACKLET`.
MAX_JOINS_PER_TRACKLET = 10
_HEALTHY_JOINS_PER_TRACKLET = 2

# btrack's hypothesis engine bins track ends with `HypercubeBin(const unsigned int bin_xyz, …)`
# (src/hyperbin.cc), built from `dist_thresh`, so the threshold is truncated to whole coordinate units
# (µm here): below 1 the bin is 0 wide, a division by zero cast to int — undefined (Linux x86 proposed
# no joins; macOS arm64 proposed all of them on the test fixture) — and 1.5 searches 1 µm bins,
# dropping some joins between 1 and 1.5 µm (logged as a warning by `_check_join_load`). Rescaling the coordinates is no way round it: the motion
# model's `accuracy` is a length too and btrack rejects it above 10 (src/tracker.cc).
MIN_DIST_THRESH = 1.0


# A cell that keeps moving steadily while it is missed makes a long step that is right. It counts as steady
# when it is found within `limit / STEADY_FRACTION` of where its mean velocity over its last
# `STEADY_DETECTIONS` detections puts it. Measured in docs/TRACKING.md, "Steps over missed frames".
STEADY_DETECTIONS = 5
STEADY_FRACTION = 4


def _long_steps(df: pd.DataFrame, limit: float, max_gap: float = np.inf) -> np.ndarray:
    """True on each row of `df` (sorted by track, then time) that lies over `limit` µm from the row before
    it in the same track, unless the cell was moving there steadily, or over `max_gap` frames after it."""
    track, t = df["track_id"].to_numpy(), df["t"].to_numpy(dtype=float)
    pos = df[list(_POS_COLS)].to_numpy(dtype=float)
    same = np.r_[False, track[1:] == track[:-1]]
    step = np.r_[0.0, np.linalg.norm(np.diff(pos, axis=0), axis=1)]
    cut = same & (np.diff(t, prepend=t[:1]) > max_gap)
    starts = np.flatnonzero(~same)
    # btrack compares in float32: a step exactly at the limit is not over it
    for i in np.flatnonzero(same & ~cut & (step > limit + 1e-3)):
        last = i - 1
        # only the detections since the track's start or its latest cut say how this cell moves
        piece = max(starts[np.searchsorted(starts, last, side="right") - 1], np.flatnonzero(cut[:i]).max(initial=0))
        first = max(piece, last - STEADY_DETECTIONS + 1)
        if first < last:
            expected = pos[last] + (pos[last] - pos[first]) / (t[last] - t[first]) * (t[i] - t[last])
            if np.linalg.norm(pos[i] - expected) <= limit / STEADY_FRACTION:
                continue
        cut[i] = True
    return cut


def cut_long_steps(track_df: pd.DataFrame, limit: float, min_timepoints: int = 1,
                   max_gap: float = np.inf) -> tuple[pd.DataFrame, int]:
    """Cut every track at the steps `_long_steps` finds; returns the table and the number of cuts.

    btrack moves a track with no detection along at its last speed and measures the search radius
    from that predicted position, so after a few missed frames it can take a cell several radii from
    where the track was last seen. It also keeps an unseen track for 5 frames whatever `max_lost` says,
    so steps over `max_gap` frames are cut too, steady or not.

    The piece before a cut keeps the track's id and mother; each later piece is a new root (its parent
    and root are itself, generation 0) and the last one keeps the daughters. When that one is shorter
    than `min_timepoints`, so about to be dropped, its daughters become roots.
    """
    df = track_df.sort_values(["track_id", "t"], kind="stable").reset_index(drop=True)
    cut = _long_steps(df, limit, max_gap)
    if not cut.any():
        return track_df, 0

    old = df["track_id"].to_numpy(copy=True)
    first_new = int(old.max()) + 1
    n_cuts = np.cumsum(cut)
    # the cut that opened each row's piece, or 0 for rows before their track's first cut
    before_track = pd.Series(n_cuts - cut).groupby(old).transform("first").to_numpy()
    new = np.where(n_cuts > before_track, first_new + n_cuts - 1, old)
    df["track_id"] = new
    piece = new != old
    df.loc[piece, "parent"] = df.loc[piece, "root"] = new[piece]
    df.loc[piece, "generation"] = 0

    # rows are in time order, so the last piece wins
    last_piece = {o: n for o, n in zip(old[piece], new[piece])}
    size = df["track_id"].value_counts()
    up, moved = {}, set()
    for tid, parent in df.drop_duplicates("track_id")[["track_id", "parent"]].itertuples(index=False):
        up[tid] = parent
        if parent != tid and parent in last_piece:
            up[tid] = last_piece[parent] if size[last_piece[parent]] >= min_timepoints else tid
            moved.add(tid)

    def lineage(tid):
        gen = 0
        while up.get(tid, tid) != tid:
            tid, gen = up[tid], gen + 1
        return tid, gen

    for tid, parent in up.items():
        if parent != tid or tid in moved:
            df.loc[df["track_id"] == tid, ["parent", "root", "generation"]] = (parent, *lineage(tid))
    return df, int(cut.sum())


class BayesianTrackingUtils:
    def __init__(self, params: dict, logger):
        self.log = logger
        self.task_dir   = params["taskDir"]
        self.value_name = params.get("valueName", "default")
        # P1d pass-through: chain-run pinned version (docs/todo/VN_VERSIONING_PLAN.md → D3);
        # stored for logs / future writer routing. Path assembly stays legacy (P4b rewrites).
        self.version = params.get("version")
        # Vendored btrack base config — path supplied by the caller (the tracking task runner ships
        # it beside itself), so this IO helper never reaches into package-data. Loaded from disk so
        # headless/production runs never hit btrack's network download.
        self.btrack_config_path = params["btrackConfig"]
        # explicit gated-population label IDs (None = track the whole segmentation)
        self.label_ids  = params.get("labelIds", None)
        # Stable per-pop provenance stamped on every row this run writes: the gated pop's UID from
        # the gating sidecar, or `"whole_seg"` for the un-gated whole-segmentation run. `_write_back`
        # uses it to delete PRIOR rows written by this same source before laying down the new ones
        # — so re-tracking a pop replaces its own tracks, without touching cells tracked under
        # another pop. See docs/todo/MULTI_POP_TRACKING_PLAN.md Decision 1. Missing → "whole_seg"
        # so an older Julia handler that hasn't been updated still lands somewhere sensible.
        self.track_source = str(params.get("trackSource", WHOLE_SEG_TRACK_SOURCE))
        # Override the P1 conflict detector — write over labels that are currently owned by a
        # different pop's `track_source`. Never set implicitly. Used by the intentional pop→pop
        # refinement idiom (see MULTI_POP_TRACKING_ORPHANS_PLAN.md decision 2); the whole-seg
        # non-symmetry doesn't need it because whole_seg is already treated as bypass.
        self.force_track_source = bool(params.get("trackSourceForce", False))
        # Live pop UIDs the Julia handler saw when it launched this run — used to sweep rows stamped
        # with a `track_source` from a pop that no longer exists (MULTI_POP_TRACKING_ORPHANS_PLAN.md
        # decision 3). `None` disables the sweep, for a legacy Julia handler that doesn't emit the
        # param — behaviour matches the shipped code. An empty list runs the sweep normally: every
        # pop-authored row is now an orphan, `whole_seg` rows survive (sentinel).
        live = params.get("liveTrackSources", None)
        self.live_track_sources = None if live is None else set(str(s) for s in live)

        self.max_search_radius   = params["maxSearchRadius"]
        # [sz, sy, sx] in µm — skimage axis order, matching the centroid columns, the same shape
        # `img_physical_sizes` hands every other spatial task (cellNeighbours, the mesh tasks,
        # track_measures). Absent/empty for an uncalibrated image.
        self.physical_sizes      = params.get("physicalSizes") or None
        self.max_lost            = params["maxLost"]
        self.track_branching     = bool(params["trackBranching"])
        self.min_timepoints      = params["minTimepoints"]
        self.accuracy            = params["accuracy"]
        self.prob_to_assign      = params["probToAssign"]
        self.noise_inital        = params["noiseInital"]
        self.noise_processing    = params["noiseProcessing"]
        self.noise_measurements  = params["noiseMeasurements"]
        self.lambda_link         = params["lambdaLink"]
        self.lambda_branch       = params["lambdaBranch"]
        self.lambda_time         = params["lambdaTime"]
        self.lambda_dist         = params["lambdaDist"]
        self.theta_time          = params["thetaTime"]
        self.theta_dist          = params["thetaDist"]
        self.dist_thresh         = params["distThresh"]
        # frames from one detection to the next when `max_lost` are missed between them; joining
        # track ends may not reach further, or it would put back the gaps `_track` cuts
        self.max_gap             = self.max_lost + 1
        self.time_thresh         = min(params["timeThresh"], self.max_gap)
        self.segmentation_miss_rate = params["segmentationMissRate"]

        self.props_path = os.path.join(self.task_dir, "labelProps", f"{self.value_name}.h5ad")

    # ── main ──────────────────────────────────────────────────────────────────────
    def track_objects(self):
        self.log.progress(0, 4)
        self.log.log(f">> Read centroids: {self.props_path}")
        # read centroids through the LabelPropsView chain — the one H5AD access idiom
        # (docs/DATAMODEL.md), mirror of the Julia LabelProps reader.
        view = label_props_utils.LabelPropsView(self.props_path)
        if self.label_ids is not None:
            view.filter_by_label(self.label_ids)
        centroid_df = self._centroids_from_view(view)
        if self.label_ids is not None:
            self.log.log(f">> Restricted to {len(centroid_df)} cells from gated population")
        self.log.progress(1, 4)

        self.log.log(">> Start tracking objects")
        track_df = self._track(centroid_df)
        self.log.progress(2, 4)

        # drop unassigned, sort, then filter short tracks
        track_df = track_df.dropna(axis=0).sort_values("label_id")
        n_before = track_df["track_id"].nunique()
        track_df = track_df[
            track_df.groupby("track_id")["track_id"].transform("size") >= self.min_timepoints
        ]
        n_after = track_df["track_id"].nunique()
        self.log.log(f"> {n_before} tracks -> {n_after} after min {self.min_timepoints} timepoints")

        # cell_id: 1-based index within each track, ordered by time
        track_df["cell_id"] = track_df.groupby("track_id")["t"].rank(method="first").astype(int)
        self.log.progress(3, 4)

        self._write_back(track_df)
        self.log.progress(4, 4)
        self.log.log(">> done")

    # ── centroids → btrack input frame (x, y, z, t, label_id) ──────────────────────
    def _centroids_from_view(self, view) -> pd.DataFrame:
        temporal_cols = view.temporal_columns()      # ['centroid_t'] or [] (guarded → explicit)
        if not temporal_cols:
            raise SystemExit(
                "[ERROR] No temporal axis in label props — tracking needs a timecourse "
                f"segmentation (value_name='{self.value_name}')")

        df = view.view_centroid_cols().as_df()    # centroid_x/_y[/_z] + centroid_t + label (label-filtered)
        labels = df["label"].to_numpy(dtype=np.int64)
        t = df[temporal_cols[0]].to_numpy(dtype=np.float64)

        # ── pixels → µm ─────────────────────────────────────────────────────────────
        # ONE shared conversion (`scale_centroids`, the mirror of Julia's `scale_centroids!`) rather than
        # a local multiply, so the linking, the µm/min measures and the spatial tasks all convert the
        # same way. It scales the CENTROID COLUMNS, never `centroid_t` — see below on why time is left in
        # frames.
        #
        # Scaling the COORDINATES, not each spatial param, for two reasons.
        #
        # 1. It makes every distance param physical at once — `maxSearchRadius`, `distThresh`,
        #    `thetaDist` — and any added later, with one conversion rather than one per param.
        #    `track_measures` already reports µm/min from the same `img_physical_sizes`, so the
        #    linking and the measures computed on its own output now share a coordinate system;
        #    they did not, which is how "radius 8" and "a 8 µm jump" could both be true.
        # 2. It fixes Z ANISOTROPY, which no per-param conversion can. On this data a voxel is
        #    ~0.33 µm in XY and 2 µm in Z, so in pixel space btrack scored a one-plane hop as
        #    0.33 µm of motion when it is 2 µm — a 6x under-count, and exactly the direction that
        #    links cells at different depths. In µm the axes are commensurate by construction.
        #
        scaled = label_props_utils.scale_centroids(
            df, self.physical_sizes if self.physical_sizes else (1.0, 1.0, 1.0))

        # select each axis BY NAME (never positionally) — z is absent for 2D; btrack still wants a z
        # column, so fill zeros. (btrack's own frame schema is t,x,y,z,label_id.)
        x = scaled["centroid_x"].to_numpy(dtype=np.float64)
        y = scaled["centroid_y"].to_numpy(dtype=np.float64)
        z = (scaled["centroid_z"].to_numpy(dtype=np.float64)
             if "centroid_z" in scaled.columns else np.zeros_like(labels, dtype=np.float64))

        return pd.DataFrame({"t": t, "x": x, "y": y, "z": z, "label_id": labels})

    def _btrack_config(self):
        """The btrack config for this run: the vendored base config with the form's params applied."""
        cfg = btrack_config.load_config(self.btrack_config_path)

        # probability NOT to assign a track (reversed prob_to_assign), as in old cecelia:
        # assumes 0.0001 highest / 0.1 lowest. The floor is for prob_to_assign = 1: btrack refuses a
        # probability of 0 without raising, then aborts the process on its first prediction.
        prob_not_assign = max((0.1 - (1 / 10000)) * (1 - self.prob_to_assign), 1 / 10000)

        # Rebuild the motion model through btrack's constructor rather than assigning fields.
        # btrack derives the process noise Q = G.T @ G once, in MotionModel's validator, and only
        # when Q is None; the C++ tracker is handed Q, never G. Assigning a scaled G onto the loaded
        # model re-validates G but keeps the old Q, so `noiseProcessing` used to change nothing.
        # Dropping Q and passing the scaled G makes btrack recompute Q from it.
        mm = cfg.motion_model
        fields = mm.model_dump(exclude={"Q"})
        fields.update(
            max_lost=self.max_lost,
            prob_not_assign=prob_not_assign,
            accuracy=self.accuracy * 10,  # highest that worked without crashing
            P=mm.P * self.noise_inital,
            G=mm.G * self.noise_processing,
            R=mm.R * self.noise_measurements,
        )
        cfg.motion_model = MotionModel(**fields)

        cfg.hypothesis_model.lambda_link = self.lambda_link
        cfg.hypothesis_model.lambda_branch = self.lambda_branch
        cfg.hypothesis_model.lambda_time = self.lambda_time
        cfg.hypothesis_model.lambda_dist = self.lambda_dist
        cfg.hypothesis_model.theta_time = self.theta_time
        cfg.hypothesis_model.theta_dist = self.theta_dist
        cfg.hypothesis_model.dist_thresh = self.dist_thresh
        cfg.hypothesis_model.time_thresh = self.time_thresh
        cfg.hypothesis_model.segmentation_miss_rate = self.segmentation_miss_rate

        if self.track_branching and "P_branch" not in cfg.hypothesis_model.hypotheses:
            cfg.hypothesis_model.hypotheses = list(cfg.hypothesis_model.hypotheses) + ["P_branch"]
        return cfg

    # ── run btrack ──────────────────────────────────────────────────────────────────
    def _track(self, centroid_df: pd.DataFrame) -> pd.DataFrame:
        if self.dist_thresh < MIN_DIST_THRESH:
            u = "µm"
            raise SystemExit(
                f"[ERROR] Distance threshold {self.dist_thresh:g} {u}: btrack cannot join track "
                f"ends below {MIN_DIST_THRESH:g} {u}. Set it to {MIN_DIST_THRESH:g} {u}.")
        objects = btrack_utils.objects_from_dict(
            {k: np.asarray(centroid_df[k].values) for k in centroid_df.columns})

        cfg = self._btrack_config()

        with btrack.BayesianTracker() as tracker:
            tracker.configure(cfg)
            tracker.max_search_radius = self.max_search_radius
            tracker.append(objects)
            if len(centroid_df) and np.ptp(centroid_df["z"]) == 0:
                # btrack drops an unseen track predicted outside the volume, and a flat one has no
                # inside; given x and y only, it uses its own depth for 2D
                tracker.volume = tuple((centroid_df[k].min(), centroid_df[k].max()) for k in ("x", "y"))
            self._link_every_frame(tracker, centroid_df["t"].to_numpy())
            self._check_join_load(tracker.tracks)
            # No time limit, on purpose. A GLPK timeout returns the tracks unmerged, so a limit
            # would make results depend on machine speed. Pass `options={}` explicitly: with no
            # options btrack falls back to its GLPK_OPTIONS = {"tm_lim": 60_000} (60 s). And
            # `optimize(**kw)` nests kwargs as options={"options": ...}, which GLPK ignores.
            tracker.optimise(options={})
            tracks = tracker.tracks

        cols = _TRACK_COLS + _POS_COLS
        frames = [pd.DataFrame(x.to_dict(), columns=cols) for x in tracks]
        track_df = pd.concat(frames, ignore_index=True) if frames else pd.DataFrame(columns=cols)
        track_df = track_df.rename(columns={"ID": "track_id"}).dropna(axis=0)
        limit = max(self.max_search_radius, self.dist_thresh)
        track_df, n_cut = cut_long_steps(track_df, limit, self.min_timepoints, self.max_gap)
        if n_cut:
            self.log.log(f">> Cut {n_cut} steps over {limit:g} µm or {self.max_lost} missed frames")
        return track_df.drop(columns=list(_POS_COLS))

    @staticmethod
    def _link_every_frame(tracker, t: np.ndarray):
        """Link from the first to the last frame with a cell.

        btrack calls a run complete when the NEXT frame to link is the last one (`step`,
        src/tracker.cc), and `track` stops there: after its first step of one frame, or after any
        `step_size` frames. A step longer than the movie leaves only the first case (3 frames); the
        extra step links that last frame, and nothing when none is left.
        """
        tracker.track(step_size=int(np.ptp(t)) + 1 if len(t) else 1)
        tracker.step(1)

    def _check_join_load(self, tracklets):
        """Stop before the optimiser when `distThresh`/`timeThresh` hand it more joins than it can solve.

        The optimiser has no time limit (see `_track`), so an oversized join radius does not fail, it
        never returns. Counted, not timed, so the verdict does not depend on machine speed.
        """
        u = "µm"
        starts, ends = tracklet_ends(tracklets)
        load = join_candidates(starts, ends, self.dist_thresh, self.time_thresh,
                               self.track_branching)
        n = max(1, len(starts))
        per_track = load / n
        self.log.log(f">> Optimiser: {len(starts)} tracklets, {load} join candidates "
                     f"({per_track:.1f} per tracklet, within {self.dist_thresh:g} {u} "
                     f"and {self.time_thresh} frames)")
        if int(self.dist_thresh) != self.dist_thresh:
            proposed = int(join_counts(starts, ends, self.dist_thresh, self.time_thresh).sum())
            in_range = int(join_counts(starts, ends, self.dist_thresh, self.time_thresh,
                                       btrack_bins=False).sum())
            if proposed < in_range:
                self.log.log(f">> [WARN] btrack searches whole {u}: it offers {proposed} of the "
                             f"{in_range} joins within {self.dist_thresh:g} {u}. Use a whole "
                             f"number for Distance threshold.")
        if per_track <= MAX_JOINS_PER_TRACKLET:
            return
        fit = suggest_dist_thresh(starts, ends, self.dist_thresh, self.time_thresh,
                                  self.track_branching)
        hint = (f"set Distance threshold to {fit:g} {u}" if fit is not None
                else f"even {MIN_DIST_THRESH:g} {u} is too far, lower Time threshold")
        if self.track_branching and fit is None:
            hint += " or turn off Track branching"
        raise SystemExit(
            f"[ERROR] Distance threshold {self.dist_thresh:g} {u} gives each track end "
            f"{per_track:.0f} candidate joins (over {MAX_JOINS_PER_TRACKLET}); the optimiser "
            f"would not finish. Objects here are closer than that: {hint}.")

    # ── write lineage back into obs (our AnnData convention) ────────────────────────
    #
    # PROVENANCE-AWARE MERGE. Sequential runs of `bayesian_tracking` on the SAME segmentation used to
    # overwrite `track_id`: `add_obs` builds a full-length column filled with NaN for labels not in
    # the current run, so tracking `/qc/CD169-/fragments` after `/qc/CD169-/cells` NaN-ed out the
    # cells rows and left only fragments' tracks. The new contract, per
    # docs/todo/MULTI_POP_TRACKING_PLAN.md Decision 1:
    #
    #   1. DELETE prior rows written by THIS run's source (`track_source == self.track_source`) —
    #      re-running one pop removes its own previous tracks as a unit, wherever those cells now
    #      sit (a re-gated pop's edge doesn't leak old ids).
    #   2. COMPACT surviving `track_id`s to `1..N` and remap `track_parent`/`track_root` through the
    #      same permutation — every id space is renumbered together, so a chain of tracking runs
    #      doesn't grow ids without bound.
    #   3. WRITE new run's rows with `track_id` starting at `N+1` and stamp `track_source` on them.
    #
    # Non-symmetry with whole-seg: `whole_seg`-sourced rows aren't matched by a per-pop delete step,
    # so `track whole_seg → track pop A` refines A's cells but leaves the rest of the segmentation's
    # tracks intact. That's the intended "prime everything, refine one pop" mode.
    def _write_back(self, track_df: pd.DataFrame):
        merge_track_lineage(self.props_path, track_df, self.track_source,
                            live_track_sources=self.live_track_sources,
                            force_track_source=self.force_track_source, log=self.log)


def merge_track_lineage(props_path: str, track_df: pd.DataFrame, track_source: str,
                        live_track_sources=None, force_track_source: bool = False, log=None):
    """The provenance-aware lineage merge (see the comment block on `BayesianTrackingUtils._write_back`).

    Module-level so it can run WITHOUT a btrack configuration: an EMPTY `track_df` is "delete
    `track_source`'s tracks" — steps 1–3 and 5 run (delete, orphan sweep, compact, invalidate the
    track-derived `live.*` columns) and step 4 writes nothing. That is the per-run delete's track-set
    path (`app/src/tasks/tracking/delete_track_source_run.py`), so a delete leaves the table in
    exactly the state a re-run would, rather than a second implementation of the same rules.
    """
    view = label_props_utils.LabelPropsView(props_path)
    obs = view.adata.obs
    labels_all = obs.index.astype(np.int64).to_numpy()
    n_labels   = len(labels_all)

    # ── 1. read the existing lineage into aligned float arrays ──────────────────
    def _read_float(col: str) -> np.ndarray:
        return (obs[col].to_numpy(dtype=np.float64, copy=True)
                if col in obs.columns else np.full(n_labels, np.nan))
    cur_id     = _read_float("track_id")
    cur_parent = _read_float("track_parent")
    cur_root   = _read_float("track_root")
    cur_state  = _read_float("track_state")
    cur_gen    = _read_float("track_generation")
    cur_cellid = _read_float("cell_id")
    # `track_source` is a categorical/string column; read as strings ("" for missing) so the
    # delete-mask comparison below is a plain equality (never NaN-vs-string).
    if "track_source" in obs.columns:
        src_series = obs["track_source"]
        src_obj = src_series.astype(object).where(src_series.notna(), None).to_numpy(copy=True)
    else:
        src_obj = np.array([None] * n_labels, dtype=object)

    # ── 2. delete prior rows this same source authored ─────────────────────────
    # `track_source == ""` addresses the LEGACY rows (no marker — written before provenance), so the
    # per-run delete can clear them too; a tracking run never passes "" (its source is a pop uid or
    # `whole_seg`), so for the tracker this is the plain equality it always was.
    del_mask = np.array([(s or "") == track_source for s in src_obj])
    if del_mask.any():
        for arr in (cur_id, cur_parent, cur_root, cur_state, cur_gen, cur_cellid):
            arr[del_mask] = np.nan
        for i in np.where(del_mask)[0]:
            src_obj[i] = None
        log.log(f">> Delete {int(del_mask.sum())} rows previously written by "
                     f"track_source='{track_source}'")

    # Row lookup by label id, shared between the conflict check below and the WRITE step. Both
    # want "which row is label L on" — before the guard, we didn't need it here.
    rowof = {int(l): i for i, l in enumerate(labels_all)}

    # ── 2a. orphan sweep (MULTI_POP_TRACKING_ORPHANS_PLAN P3) ─────────────────
    # A row still stamped by a `track_source` that is NOT in the live pop-UID set (nor the
    # whole_seg sentinel) belongs to a pop the user has already deleted. Nothing in the
    # tracking pipeline would ever fire that source's DELETE again, so without this sweep those
    # rows persist forever and their `track_id` bleeds into whichever live pop later includes
    # the same label. Sweep NaNs those rows and clears their src marker, mirroring the DELETE
    # step's contract; COMPACT then re-numbers around them.
    # `None` disables the sweep (a legacy Julia handler that never emits the param → shipped
    # code path unchanged). An empty live-set is a valid config — every pop-authored row is
    # then an orphan; `whole_seg` rows always survive.
    if live_track_sources is not None:
        live = live_track_sources
        sweep_idx = [i for i, s in enumerate(src_obj)
                     if isinstance(s, str) and s and s != WHOLE_SEG_TRACK_SOURCE
                        and s not in live]
        if sweep_idx:
            sweep_idx_arr = np.array(sweep_idx, dtype=np.int64)
            for arr in (cur_id, cur_parent, cur_root, cur_state, cur_gen, cur_cellid):
                arr[sweep_idx_arr] = np.nan
            for i in sweep_idx:
                src_obj[i] = None
            log.log(f">> Sweep {len(sweep_idx)} orphan rows "
                         f"(track_source from deleted population(s))")

    # ── 2b. conflict detector (MULTI_POP_TRACKING_ORPHANS_PLAN P1) ─────────────
    # After DELETE, any row still stamped with a track_source other than {None, whole_seg,
    # track_source} is currently owned by a DIFFERENT live pop. Writing over it would
    # silently transfer lineage ownership and leave the previous owner's DELETE step unable to
    # find it on a future re-run. Fail by default and name the labels; the caller passes
    # `trackSourceForce=true` to override (the intentional pop→pop refinement idiom — whole-seg
    # → pop is already bypass because whole_seg is treated as "prime everything, refine one pop"
    # and doesn't count as a conflict).
    conflicts = []
    for lbl in track_df["label_id"].to_numpy(dtype=np.int64):
        r = rowof.get(int(lbl))
        if r is None:
            continue
        s = src_obj[r]
        if s is None or s == WHOLE_SEG_TRACK_SOURCE or s == track_source:
            continue
        conflicts.append((int(lbl), str(s)))
    if conflicts:
        sample = conflicts[:5]
        tail = f" (and {len(conflicts) - 5} more)" if len(conflicts) > 5 else ""
        pairs = ", ".join(f"label={l} source='{s}'" for l, s in sample)
        msg = (f"track_source='{track_source}': {len(conflicts)} labels already owned by "
               f"other population(s). First: {pairs}{tail}. "
               f"Re-track the owning populations first, adjust their definitions to remove overlap, "
               f"or pass trackSourceForce=true.")
        if force_track_source:
            log.log(f">> [WARN] {msg} — proceeding under trackSourceForce=true")
        else:
            raise ValueError(msg)

    # ── 3. compact surviving track_ids to 1..N (with parent/root remapped) ─────
    survivor_mask = ~np.isnan(cur_id)
    n_surviving = 0
    if survivor_mask.any():
        unique_old = np.unique(cur_id[survivor_mask].astype(np.int64))
        n_surviving = len(unique_old)
        id_map = {int(old): new for new, old in enumerate(unique_old, start=1)}

        def _remap(arr: np.ndarray) -> np.ndarray:
            out = np.full_like(arr, np.nan)
            nz = ~np.isnan(arr)
            for i in np.where(nz)[0]:
                m = id_map.get(int(arr[i]))
                # A parent/root that pointed at a deleted track has no image in id_map → NaN.
                if m is not None:
                    out[i] = m
            return out
        cur_id     = _remap(cur_id)
        cur_parent = _remap(cur_parent)
        cur_root   = _remap(cur_root)

    # ── 4. write the run's rows: new track_ids from n_surviving + 1 ────────────
    # Renumber the whole run atomically so internal parent/root references stay intact after the
    # shift.
    run_uniq = np.unique(track_df["track_id"].to_numpy(dtype=np.int64))
    offset   = n_surviving
    run_map  = {int(old): offset + i + 1 for i, old in enumerate(run_uniq)}

    def _offset_series(s: pd.Series) -> np.ndarray:
        vals = s.to_numpy()
        out  = np.full(len(vals), np.nan)
        for i, v in enumerate(vals):
            # NaN check tolerates both numeric NaN and pandas' None (btrack root == track_id
            # by construction, so `root`/`parent` are never NaN here — the guard is defensive).
            try:
                iv = int(v)
            except (TypeError, ValueError):
                continue
            m = run_map.get(iv)
            if m is not None:
                out[i] = m
        return out

    run_new_id     = _offset_series(track_df["track_id"])
    run_new_parent = _offset_series(track_df["parent"])
    run_new_root   = _offset_series(track_df["root"])
    run_state      = track_df["state"].to_numpy(dtype=np.float64)
    run_gen        = track_df["generation"].to_numpy(dtype=np.float64)
    run_cellid     = track_df["cell_id"].to_numpy(dtype=np.float64)
    run_labels     = track_df["label_id"].to_numpy(dtype=np.int64)

    # `rowof` is built once above (before the conflict check) and reused here.
    for i in range(len(track_df)):
        r = rowof.get(int(run_labels[i]))
        if r is None:
            continue
        cur_id[r]     = run_new_id[i]
        cur_parent[r] = run_new_parent[i]
        cur_root[r]   = run_new_root[i]
        cur_state[r]  = run_state[i]
        cur_gen[r]    = run_gen[i]
        cur_cellid[r] = run_cellid[i]
        src_obj[r]    = track_source

    # ── 5. invalidate stale track measures + write ─────────────────────────────
    # Same policy as the pre-provenance path: any cached `live.cell.*` / `live.track.*` was
    # computed against the previous tracking output and is now wrong.
    stale = [c for c in obs.columns if is_stale_track_measure(c)]
    if stale:
        log.log(f">> Invalidate {len(stale)} stale track-measure columns")

    n_written = int(np.sum(~np.isnan(cur_id)))
    log.log(f">> Save {n_written} tracked cells -> {props_path}")
    view.drop_obs(stale).add_obs({
        "track_id":         cur_id,
        "track_parent":     cur_parent,
        "track_root":       cur_root,
        "track_state":      cur_state,
        "track_generation": cur_gen,
        "cell_id":          cur_cellid,
    }).add_categorical_obs("track_source", labels_all, src_obj).save()

def tracklet_ends(tracklets):
    """`(starts, ends)` of btrack tracklets as `(n, 4)` arrays of `t, x, y, z`, row i = tracklet i."""
    starts = np.array([(trk.t[0], trk.x[0], trk.y[0], trk.z[0]) for trk in tracklets],
                      dtype=np.float64).reshape(-1, 4)
    ends = np.array([(trk.t[-1], trk.x[-1], trk.y[-1], trk.z[-1]) for trk in tracklets],
                    dtype=np.float64).reshape(-1, 4)
    return starts, ends


def join_counts(starts, ends, dist_thresh, time_thresh, btrack_bins=True) -> np.ndarray:
    """Per tracklet, how many tracklets btrack's hypothesis engine offers it as a link partner.

    The rule of btrack's `HypothesisEngine::create` (src/hypothesis.cc): a tracklet starting
    `1 <= dt <= time_thresh` frames after this one ends, within `dist_thresh` of its last position —
    and, with `btrack_bins`, only if its start falls in a neighbouring `HypercubeBin` cell, which is
    what loses joins at a fractional `dist_thresh` (see `MIN_DIST_THRESH`). `btrack_bins=False`
    counts every pair in range.
    """
    from scipy.spatial import cKDTree

    counts = np.zeros(len(ends), dtype=np.int64)
    if len(ends) == 0:
        return counts
    bin_xyz = int(dist_thresh)          # btrack's `unsigned int bin_xyz`
    binned = btrack_bins and bin_xyz != dist_thresh and bin_xyz >= 1
    if binned:
        # hash_index: floor((1. / bin) * x) on the float position
        cell = lambda a: np.floor((1.0 / bin_xyz) * a[:, 1:].astype(np.float32).astype(np.float64))
        start_cell, end_cell = cell(starts), cell(ends)
    start_t = starts[:, 0]
    by_frame = {t: np.where(start_t == t)[0] for t in np.unique(start_t)}
    trees = {t: cKDTree(starts[idx, 1:]) for t, idx in by_frame.items()}
    start_frames = np.array(sorted(trees))
    end_t = ends[:, 0]
    for te in np.unique(end_t):
        rows = np.where(end_t == te)[0]
        lo = np.searchsorted(start_frames, te + 1, side="left")
        hi = np.searchsorted(start_frames, te + time_thresh, side="right")
        for ts in start_frames[lo:hi]:
            if not binned:
                counts[rows] += trees[ts].query_ball_point(ends[rows, 1:], dist_thresh,
                                                           return_length=True)
                continue
            hits = trees[ts].query_ball_point(ends[rows, 1:], dist_thresh)
            for r, h in zip(rows, hits):
                if h:
                    near = np.abs(start_cell[by_frame[ts][h]] - end_cell[r]) <= 1
                    counts[r] += int(near.all(axis=1).sum())
    return counts


def join_candidates(starts, ends, dist_thresh, time_thresh, branching) -> int:
    """Links, plus with branching every pair of a tracklet's partners as a division (btrack's count)."""
    k = join_counts(starts, ends, dist_thresh, time_thresh)
    divisions = int((k * (k - 1) // 2).sum()) if branching else 0
    return int(k.sum()) + divisions


def suggest_dist_thresh(starts, ends, dist_thresh, time_thresh, branching):
    """A `distThresh` to suggest: the largest 1-2-5 step in `[MIN_DIST_THRESH, dist_thresh)` with a
    healthy load, else `MIN_DIST_THRESH` if it passes the cap, else None (no distance is enough)."""
    n = max(1, len(starts))
    exp = int(np.floor(np.log10(dist_thresh)))
    steps = sorted({m * 10.0 ** e for e in range(0, exp + 1) for m in (1, 2, 5)
                    if MIN_DIST_THRESH <= m * 10.0 ** e < dist_thresh}, reverse=True)
    load = {d: join_candidates(starts, ends, d, time_thresh, branching) / n for d in steps}
    for d in steps:
        if load[d] <= _HEALTHY_JOINS_PER_TRACKLET:
            return float(f"{d:.4g}")
    if steps and load[MIN_DIST_THRESH] <= MAX_JOINS_PER_TRACKLET:
        return MIN_DIST_THRESH
    return None


def is_stale_track_measure(col: str) -> bool:
    """A cell-obs column computed along the tracks, so wrong once they change: every `live.cell.*` /
    `live.track.*`, every `motif.*` (found along a track's steps), and any `<pt>.cell.approach#`
    (track_approach.jl) whatever its pop-type prefix — it differences distances along the old tracks. Mirrors `is_stale_track_measure` in Julia
    (app/src/tracking/track_approach.jl)."""
    return col.startswith(("live.cell.", "live.track.", "motif.")) or ".cell.approach#" in col


def write_track_props(params: dict, log):
    """
    Create the companion per-track h5ad `{value_name}__tracks.h5ad` — ONE row per track.

    Track measures (computed in Julia, `app/src/tracking/motility/`) land in `X`/`var` so they are
    gateable one-point-per-track; lineage goes in `obs`; the obs index is the `track_id`. This
    is the mirror of `measure_utils._to_anndata`: building a NEW .h5ad from scratch is the
    producing task's job and uses `anndata` directly (docs/DATAMODEL.md). The Julia
    `tracking.track_measures` handler hands us the table via the params JSON.

    Params:
      outPath       - absolute path of the track h5ad to write
      trackIds      - list[int], obs index (one per track)
      measureNames  - list[str], var names (the live.track.* measures)
      X             - list[list[float|None]] of shape (n_tracks, n_measures); None → NaN
      lineage       - dict[str, list[float|None]], per-track obs columns aligned to trackIds
    """
    out_path      = params["outPath"]
    track_ids     = params.get("trackIds", []) or []
    measure_names = params.get("measureNames", []) or []
    x_rows        = params.get("X", []) or []
    lineage       = params.get("lineage", {}) or {}

    n_tracks, n_meas = len(track_ids), len(measure_names)
    if n_tracks and x_rows:
        # None → np.nan for a float matrix (JSON has no NaN, so Julia sent nulls)
        X = np.asarray(x_rows, dtype=np.float32).reshape(n_tracks, n_meas)
    else:
        X = np.empty((n_tracks, n_meas), dtype=np.float32)

    obs = pd.DataFrame(index=[str(int(t)) for t in track_ids])
    for col, vals in lineage.items():
        obs[col] = np.asarray(vals, dtype=np.float64)

    adata = ad.AnnData(
        X   = X,
        obs = obs,
        var = pd.DataFrame(index=list(measure_names)),
    )
    adata.uns["cecelia_table"] = "tracks"   # marks this h5ad as a per-track table

    os.makedirs(os.path.dirname(out_path), exist_ok=True)
    write_h5ad_atomic(adata, out_path)
    log.log(f">> wrote {n_tracks} tracks ({n_meas} measures) -> {out_path}")
    return out_path
