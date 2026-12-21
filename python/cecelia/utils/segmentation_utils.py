"""
Base class for tiled image segmentation.

Handles the common loop (T × XY tiles), global label ID management,
post-processing, nucleus-cytoplasm matching, and label zarr writing.

Subclasses implement predict_slice() for specific algorithms (cellpose,
optical flow, etc.).
"""

import contextlib
import os
import typing

import numpy as np

import cecelia.utils.zarr_utils as zarr_utils
import cecelia.utils.script_utils as script_utils
import cecelia.utils.intensity_utils as intensity_utils
import cecelia.utils.norm_cache as norm_cache
import cecelia.utils.tile_budget as tile_budget

from skimage import morphology, segmentation
from scipy import ndimage


def px_radius(um, phys_size_um):
    """Microns → a whole-pixel morphological radius on an axis of ``phys_size_um`` µm/px. 0 stays off,
    and a value the user SET is at least 1 px — rounding it to "off" reads as the control being broken."""
    um = float(um)
    if um <= 0:
        return 0
    return max(1, int(round(um / max(float(phys_size_um), 1e-6))))


def halo_labels(labels, radius_px, whole_cell=False):
    """The halo store for ``labels``: each object grown by ``radius_px``, keeping its id, so Measure
    pairs it with its object (``halo_{measure}_intensity_N``).

    A RING by default (the grown object minus the object itself), so a marker is read around the
    object rather than diluted by its inside; ``whole_cell`` keeps the whole grown object. Growth stops
    where two objects meet (``expand_labels``), so rings never overlap. Shared by every segmenter that
    offers ``haloSize`` — SegmentationUtils' subclasses and ``segment.ridges``.
    """
    grown = segmentation.expand_labels(labels, radius_px)
    if not whole_cell:
        grown[labels > 0] = 0
    return grown.astype(labels.dtype, copy=False)


def count_labels(arr):
    """Number of distinct non-zero label IDs in a label array — the objective cell count for QC.
    Label IDs are assigned globally-incrementing across tiles AND timepoints, so this is the total
    number of segmented object instances (matching one row per object in the measured .h5ad)."""
    return int(np.unique(arr[arr > 0]).size)


def label_sizes(arr):
    """Voxel (pixel, in 2D) count of every distinct non-zero label in `arr`, in label-id order.
    `label_sizes(arr).size == count_labels(arr)` — it is the same `np.unique` with the counts kept,
    so the segmentation QC gets object sizes for free from the call that already counted them."""
    _, sizes = np.unique(arr[arr > 0], return_counts=True)
    return sizes


def object_stats(frame_sizes, voxel_size_um, is_3d):
    """Summary of a run's objects for the segmentation QC (`seg.*` findings, `segmentation.jl`).

    `frame_sizes` is one array of per-object voxel counts per timepoint (`label_sizes`, in frame
    order); `voxel_size_um` is `(x, y, z)` in microns, None for an axis the image has no size for.
    A diameter needs every axis it spans: one missing axis read as 1 µm beside a real 0.5 µm one gives a
    number in no unit, which the QC would judge against `cellDiameter` — so on a PARTIAL calibration
    `eqDiameterUm` is left out and the size findings skip, as for an empty run. With no calibration at
    all every axis is 1 (voxels), matching how the runner reads `cellDiameter` on such an image. Returns the raw numbers ONLY — every threshold
    lives in Julia (`seg_object_qc_findings`), so a band can move without touching the runner:

      frameCounts    - objects per timepoint
      nObjects       - total objects
      eqDiameterUm   - 101 percentiles (0..100) of each object's equivalent diameter in microns:
                       the circle of the same AREA in 2D, the sphere of the same VOLUME in 3D. That
                       is what `cellDiameter` is compared against; 101 numbers are enough to read any
                       fraction to ~1% without banking one number per object.
    """
    frame_counts = [int(np.asarray(s).size) for s in frame_sizes]
    sizes = (np.concatenate([np.asarray(s, dtype=np.float64) for s in frame_sizes])
             if frame_sizes else np.zeros(0))
    spanned = list(voxel_size_um[:3] if is_3d else voxel_size_um[:2])
    if all(v is None for v in spanned):
        spanned = [1.0] * len(spanned)     # uncalibrated: voxels, as `cellDiameter` is read then too
    calibrated = all(v is not None for v in spanned)
    px, py, pz = (spanned + [1.0])[:3]
    out = {'frameCounts': frame_counts, 'nObjects': int(sizes.size), 'is3D': bool(is_3d)}
    if sizes.size and calibrated:
        if is_3d:
            eq = np.cbrt(6.0 * sizes * float(px) * float(py) * float(pz) / np.pi)
        else:
            eq = 2.0 * np.sqrt(sizes * float(px) * float(py) / np.pi)
        out['eqDiameterUm'] = [float(v) for v in np.percentile(eq, np.arange(101))]
    return out


def overlap_counts(a, b):
    """Shared pixels between every non-zero label of `a` and of `b`, plus each label's own size.

    Returns ``(inter, counts_a, counts_b, labels_a, labels_b)``: ``inter[i, j]`` = pixels where
    ``a == labels_a[i]`` and ``b == labels_b[j]``. ONE co-occurrence histogram over the paired label
    maps, not a boolean op per label pair — O(pixels) instead of O(labels²) array comparisons (the
    old pairwise form cost ~27 s/frame at 400×400 labels). IoU and nucleus coverage are both read
    off it (`SegmentationUtils._compute_iou_matrix`, `_match_nuc_cyto`)."""
    labels_a = np.unique(a[a > 0])
    labels_b = np.unique(b[b > 0])
    na, nb = len(labels_a), len(labels_b)
    if na == 0 or nb == 0:
        return (np.zeros((na, nb), dtype=np.int64), np.zeros(na, np.int64), np.zeros(nb, np.int64),
                labels_a, labels_b)
    # Label VALUES are arbitrary and non-contiguous (cellpose leaves gaps), so histogram over
    # dense 0..n-1 indices rather than the raw ids — searchsorted is exact here because
    # np.unique returns sorted values and every pixel below is drawn from that same set.
    both = (a > 0) & (b > 0)
    ia = np.searchsorted(labels_a, a[both]).astype(np.int64)
    ib = np.searchsorted(labels_b, b[both]).astype(np.int64)
    inter = np.bincount(ia * nb + ib, minlength=na * nb).reshape(na, nb)
    counts_a = np.bincount(np.searchsorted(labels_a, a[a > 0]), minlength=na)
    counts_b = np.bincount(np.searchsorted(labels_b, b[b > 0]), minlength=nb)
    return inter, counts_a, counts_b, labels_a, labels_b


def nuc_match_stats(cells, matched, ratios):
    """The `objectStats.nucMatch` payload the `seg.nuclei_*` findings read (`segmentation.jl`):
    cells seen before any `removeUnmatched`, cells that got a nucleus, and the median nucleus/cell
    area ratio over the matched pairs (left out when there are none)."""
    out = {'cells': int(cells), 'matched': int(matched)}
    if ratios:
        out['areaRatioMedian'] = float(np.median(ratios))
    return out


def match_nuclei_to_cells(cell_ids, nuc_ids, shared, nuc_px, threshold):
    """The nucleus↔cell matching rule: ``[(cell_id, nucleus_id)]``, at most one nucleus per cell.

    One rule, no optimisation: a nucleus belongs only to its HOME cell — the one holding most of its
    pixels — and is kept when at least ``threshold`` of it lies there (its coverage, ``shared /
    nuc_px``; not IoU, which reads as the nucleus's share of a large cell). A cell offered several
    nuclei keeps the one it shares most pixels with (ties to the lower id). A nucleus with no single
    home (two cells hold equal shares) is ambiguous and stays unmatched — the "can't tell" answer, not
    a guess. Domain: segmenter output where a nucleus lies mostly inside one cell; anything else is
    left out and counted by the `seg.nuclei_unmatched` finding.

    Inputs are parallel arrays over co-occurring pairs (any id type), so the dense segmenter path
    (`_match_nuc_cyto`) and the sparse label-import path (`label_import_utils.match_to_base`) share
    it."""
    cell_ids, nuc_ids = np.asarray(cell_ids), np.asarray(nuc_ids)
    shared = np.asarray(shared, np.float64)
    keep = shared > 0
    cell_ids, nuc_ids, shared = cell_ids[keep], nuc_ids[keep], shared[keep]
    cover = shared / np.asarray(nuc_px, np.float64)[keep]
    if shared.size == 0:
        return []
    # each nucleus's home: its largest share, held by exactly one cell
    nu, ni = np.unique(nuc_ids, return_inverse=True)
    best = np.full(nu.size, -1.0); np.maximum.at(best, ni, shared)
    at_best = shared == best[ni]
    n_best = np.bincount(ni, weights=at_best, minlength=nu.size)
    home = at_best & (n_best[ni] == 1) & (cover >= threshold)
    # each cell: the home nucleus it shares most pixels with, ties to the lower nucleus id
    order = np.lexsort((nuc_ids[home], -shared[home], cell_ids[home]))
    c, n = cell_ids[home][order], nuc_ids[home][order]
    first = np.r_[True, c[1:] != c[:-1]] if c.size else np.zeros(0, bool)
    return list(zip(c[first].tolist(), n[first].tolist()))


def seam_contacts(labels, block, axis):
    """Contacts between DIFFERENT labels across tile seams, and across control lines halfway
    through each tile, along one axis (-2 = Y, -1 = X) of a frame's labels.

    A cell crossing a seam that the stitch joined has one id on both sides, so across a seam only
    genuinely touching neighbours should differ — the same rate as anywhere else in the image,
    which the control lines measure. Cells cut by the seam and left unjoined show up as extra
    contacts on the seam lines only. Returns the raw counts (contacts, pixels examined) for both;
    the verdict lives in Julia (`seg_seam_qc_findings`).
    """
    extent = labels.shape[axis]
    seams = list(range(block, extent, block))
    controls = [c for c in (s + block // 2 for s in range(0, extent, block)) if 0 < c < extent]

    def count(positions):
        n = px = 0
        for pos in positions:
            a = np.take(labels, pos - 1, axis=axis)
            b = np.take(labels, pos, axis=axis)
            n += int(np.count_nonzero((a > 0) & (b > 0) & (a != b)))
            px += int(a.size)
        return n, px

    (sn, spx), (cn, cpx) = count(seams), count(controls)
    return {'seamContacts': sn, 'seamPixels': spx, 'controlContacts': cn, 'controlPixels': cpx}


class TemporalWindow(typing.NamedTuple):
    """The tile through time, plus everything a subclass needs to know about where it came from.

    One object rather than six keyword arguments. It got to six one at a time — each new capability
    (sharing the flow between passes, then between timepoints, then reading fewer channels) needed
    one more fact about the window, and every addition meant a pass over every subclass and every
    test stub that implements `predict_slice`. The facts are all about the SAME thing, so they
    travel together.

    frames:   `[W, ...tile axes]`, `W <= 2*TEMPORAL_RADIUS+1`. TRUNCATED at the start and end of the
              movie rather than reflected or edge-padded, because repeating a frame invents zero
              motion and mirroring invents motion outright.
    index:    which frame of `frames` is the tile's OWN timepoint. Not always the middle, for the
              truncation reason above.
    start:    index in the MOVIE of `frames[0]`, so a frame — or a frame pair — can be named in
              absolute terms. `index` is relative to the window and two different windows share it.
    tile:     `(y0, y1, x0, x1)` in full-image coordinates: what stays the same as the window walks
              forward in time, and what must not be conflated when it moves sideways.
    channels: the image channel indices `frames` carries, in axis order, or None for all of them.
              Narrowing the read renumbers the channel axis, so a subclass must MAP an image channel
              index through this rather than index `frames` with it — see
              `CoastalUtils._project_window`, and `_context_channels` for why the read is narrowed.
    id:       identifies THIS window, stable across the model groups that share it and never reused.
              The window is built once per (tile, timepoint) and handed to every group, so work that
              is expensive and group-independent can be cached against it. Comparing the arrays, or
              their `id()`, would both be wrong: two windows can hold equal pixels, and a freed
              array's `id()` gets reused.

    z_span:   `(z0, z1)` — the planes of the store `frames` covers, or None when the caller did not
              say. Each timepoint is narrowed to its OWN span (a drift-padded store moves it), and
              every frame of the window is read at that span, so `z` in one window and `z` in the
              next are the same plane only while the span holds.

    `start` + `tile` + `z_span` are what let a subclass carry work between TIMEPOINTS, and `id`
    deliberately cannot — it changes with every window, which is what makes it safe for the
    per-window cache.
    """

    frames: object
    index: int
    start: int
    tile: tuple
    channels: object = None
    id: int = 0
    z_span: tuple = None


class SegmentationUtils:

    LABEL_DTYPE = np.uint32

    # Frames either side of t that `predict_slice` needs. 0 = the tile only, which is every
    # algorithm that segments a single timepoint (cellpose). A TEMPORAL algorithm — one whose
    # prediction for t depends on t±r, e.g. optical-flow metrics — sets this and the base supplies
    # the window. Declared by the SUBCLASS so the base never special-cases a particular method.
    #
    # The window is read at TILE extent, not whole frames: widening the per-timepoint read would
    # hold r*2+1 full frames in RAM (~300 MB each on a 1036x1055x35x4ch uint16 movie), destroying
    # the property that peak memory is one frame. See docs/todo/COASTAL_SEGMENTATION_PLAN.md.
    TEMPORAL_RADIUS = 0

    def __init__(self, params, dim_utils):
        self.params = params
        self.dim_utils = dim_utils
        # THE progress/log sink for this segmenter. `StdoutLogger.progress` coalesces to
        # `PROGRESS_MIN_FRACTION` at the sink, which is why nothing here should `print('[PROGRESS] …')`
        # by hand: a bare print is a second implementation that emits one line per unit however many
        # that is (a 181-timepoint movie cut into one tile each = 181 uncoalesced lines, and every one
        # is a stdout write, a Julia parse and a WS frame to every client).
        self.logger = script_utils.get_logfile_utils(params)
        # Physical pixel size, for the params expressed in MICRONS. Those are the ones that describe
        # a CELL rather than a grid: the same number then means the same biology on every image of a
        # set, which is the whole point of one parameter value per set. A px value silently means
        # something different the moment the zoom changes.
        self.phys_size_x = (dim_utils.im_physical_size_um('x', default=1.0) if dim_utils else 1.0)
        self.phys_size_y = (dim_utils.im_physical_size_um('y', default=self.phys_size_x)
                            if dim_utils else 1.0)
        # `auto` (the default) is resolved per run: the tile size once the frame and the machine are
        # known (`resolve_block_size`), the overlap from the cell size (`_auto_overlap`, below, once
        # the physical pixel size is known). A number is taken as given.
        self.block_size_param = tile_budget.parse_tiling_param(params.get('blockSize', tile_budget.AUTO))
        self.block_size = self.block_size_param
        self.overlap_param = tile_budget.parse_tiling_param(params.get('overlap', tile_budget.AUTO),
                                                            allow_zero=True)
        self.tiling_note = ''
        self.overlap = (self.overlap_param if self.overlap_param is not None
                        else self._auto_overlap())
        # Min IoU to join a cell cut by a tile seam (see `_stitch_tile_seams`); 0 = off
        self.label_overlap = float(params.get('labelOverlap', 0.25))
        self.match_threshold = float(params.get('matchThreshold', 0.5))
        self.remove_unmatched = bool(params.get('removeUnmatched', False))
        # Sizes are AREAS in square microns; erosion/expansion are lengths in microns. Same reason
        # as the coastal params: a px value silently means something else the moment the zoom
        # changes, so one value per set is only meaningful in physical units.
        self.min_cell_size = self.px_area_from_um2(params.get('minCellSize', 0))
        self.cell_size_max = self.px_area_from_um2(params.get('cellSizeMax', 0))
        # Boundary smoothing, in pixels of gaussian sigma. Cosmetic and OFF by default: it changes
        # every measured shape descriptor, so it must be a deliberate choice, not a silent default.
        self.label_smoothing = self.px_from_um(params.get('labelSmoothing', 0.0))
        # A morphological radius has to be a whole number of pixels, and a value the user SET must
        # never round to "off" — that reads as the control being broken.
        self.label_expansion = self._px_radius(params.get('labelExpansion', 0))
        self.label_erosion = self._px_radius(params.get('labelErosion', 0))
        # Halo: a SECOND store grown from the final base labels, same ids — the base keeps its
        # outline (nuclear stain, shape) while the halo collects a membrane marker around it. A ring
        # (grown minus base) by default; `haloWholeCell` keeps the whole grown object. See `halo_labels`.
        self.halo_size = self._px_radius(params.get('haloSize', 0))
        self.halo_whole_cell = bool(params.get('haloWholeCell', False))
        self.clear_touching_border = bool(params.get('clearTouchingBorder', False))
        self.clear_depth = bool(params.get('clearDepth', False))
        self.normalise_to_whole = bool(params.get('normaliseToWhole', True))
        # The image channels the tile's channel axis carries, in axis order — None while it carries
        # all of them. Set by `predict_from_zarr` for the length of a run; a caller handing
        # `predict_slice` its own full-channel tile (the preview) leaves it None. See `tile_channel`.
        self.tile_channels = None
        self.task_dir = params['taskDir']
        # Hands out `TemporalWindow.id`. Monotonic for the life of the instance so a value is never
        # reused, which is the property a subclass caching against it depends on.
        self._context_counter = 0
        # The last temporal window's raw frames, for `_window_frames` to carry into the next one.
        self._prev_window = None
        self.output_value_name = params.get('outputValueName', 'default')
        # P1d pass-through: chain-run pinned version (docs/todo/VN_VERSIONING_PLAN.md → D3);
        # stored for logs / future writer routing. Path assembly stays legacy (P4b rewrites).
        self.version = params.get('version')

    @staticmethod
    def entry_param(model_params, key):
        """Sub-param `key` of one `models` entry. No fallback: `resolve_run_params` (sections.jl) fills
        every sub-param an entry left out from the task spec — a µm one at the image's scale, a later
        pass from its `entryDefaults` seed — before any run or preview reaches Python, so a literal
        here could only disagree with the spec."""
        v = model_params.get(key)
        if v is None:
            raise ValueError(f'{key} missing from a model group: resolve_run_params (sections.jl) fills it '
                             f'from the task spec, so a caller building `models` by hand must set it')
        return v

    def px_from_um(self, um):
        """Microns → pixels on this image's X axis. 0 stays 0, so "off" survives the conversion."""
        um = float(um)
        return 0.0 if um <= 0 else um / max(self.phys_size_x, 1e-6)

    def _px_radius(self, um):
        """Microns → a whole-pixel morphological radius — see the module ``px_radius``."""
        return px_radius(um, self.phys_size_x)

    def px_area_from_um2(self, um2):
        """Square microns → pixel COUNT. Uses both axes: assuming square pixels is fine on this
        data and wrong in general, and a size filter that is quietly 2x off is hard to spot."""
        um2 = float(um2)
        if um2 <= 0:
            return 0
        return int(round(um2 / max(self.phys_size_x * self.phys_size_y, 1e-12)))

    @staticmethod
    def model_order(models):
        """The model-group keys to run, in run order.

        ORDER IS SEMANTIC: groups are applied in turn and `_write_tile_to_arr` fills only pixels an
        earlier group left, so the first group has first claim on every pixel. Running a
        small-object pass before the cell pass is a different segmentation, not the same one
        relabelled.

        Which entries run, and in which order, is settled BEFORE this: `_apply_group_order` in
        `task.jl` resolves the form's `<group>Order` by rebuilding the group itself — dropping the
        entries that will not run and renumbering the rest into run order. So there is nothing to
        select here and no task-specific param to read, and a caller constructing `models` by hand
        (a REPL session, a test) gets the obvious behaviour.

        Sorted NUMERICALLY, which is the one thing a plain `sorted` gets wrong: past nine entries
        `'10'` sorts before `'2'`, silently reordering the passes.
        """
        return sorted(models.keys(), key=lambda k: (len(str(k)), str(k)))

    def _model_channels(self, model_params):
        """The image channel indices one model group reads — None when the engine cannot say.

        None (the default) keeps every channel in the read. An engine that declares its channels
        here never has the others read at all — not into the frame, not into the temporal window.
        """
        return None

    def _context_channels(self):
        """Which image channels the run reads — the frame AND the temporal window. None for all.

        The union of `_model_channels` over every group, or None as soon as one group cannot say.
        The others are never read. The frame's channel count IS the run's memory, whatever the tile
        size (measured in `docs/SEGMENTATION.md` → *Tiling*).

        Returns a SORTED tuple, and it is a property of the RUN, not of one model group: the window
        is built once per (tile, timepoint) and shared by every group (see `predict_slice`), so the
        answer has to be the union of what they all need or a later group is handed a window
        missing its channel. The base passes the same tuple back as `TemporalWindow.channels` so the
        subclass can map an image channel index onto its position in the window it was given —
        without that the axis silently means something different and the wrong channel is
        segmented, which is why `_project_window` and `tile_channel` map rather than index directly.
        """
        per_group = [self._model_channels(mp)
                     for mp in (self.params.get('models') or {}).values()]
        if not per_group or any(c is None for c in per_group):
            return None
        return tuple(sorted({int(c) for chans in per_group for c in chans}))

    def tile_channel(self, tile, ch):
        """Image channel `ch` of a tile, whether or not the run narrowed the tile's channel axis.

        A subclass indexes the tile through this, never with `tile[ch]`: once the read is narrowed
        (`_context_channels`) position `ch` holds a DIFFERENT channel, and segmenting the wrong one
        raises nothing.
        """
        if self.tile_channels is None:
            return tile[ch]
        position = {int(c): i for i, c in enumerate(self.tile_channels)}
        if int(ch) not in position:
            # Not a fallback: segmenting a channel other than the one asked for is the silent
            # wrong answer this mapping exists to prevent.
            raise ValueError(f'the tile carries channels {list(self.tile_channels)} but channel '
                             f'{ch} was asked for — `_model_channels` must declare it')
        return tile[position[int(ch)]]

    # ── Tiling ────────────────────────────────────────────────────────────────

    def _blank_is_empty(self, model_params):
        """True when this engine, given an all-zero input, finds nothing — so a blank tile can be
        skipped. False (the default) keeps every tile: an engine that inverts its input, or one
        that is not purely a function of the normalised pixels, must not opt in."""
        return False

    def _tile_is_blank(self, tile, model_params, norm_params):
        """True when every channel this group reads is at or below its window's low end.

        Lossless, not a guess: the engines map `lo` to 0 and clip, and thresholds and filters
        before that only lower or smooth values, so such a tile reaches the model as all zeros. It
        needs a known window for every channel (`norm_params`) and an engine that finds nothing in
        zeros (`_blank_is_empty`); otherwise the tile is segmented. On a tile scan, the tiles outside
        the tissue are blank (measured in `docs/SEGMENTATION.md` → *Blank tiles are skipped*).
        """
        if not norm_params or not self._blank_is_empty(model_params):
            return False
        channels = self._model_channels(model_params)
        if not channels:
            return False
        for ch in channels:
            if ch not in norm_params:
                return False
            if float(np.max(self.tile_channel(tile, ch))) > norm_params[ch][0]:
                return False
        return True

    def _object_size_um(self, model_params):
        """The size, in µm, of one object this model group segments — None when the engine cannot
        say. Sets the Auto overlap (`tile_budget.auto_overlap`)."""
        return None

    def _tile_cost(self, n_z):
        """What one tile pixel costs this engine (`tile_budget.TileCost`) for an `n_z`-plane tile —
        None when it has not been measured, which makes Auto use the whole frame."""
        return None

    def _auto_overlap(self):
        sizes = [self._object_size_um(mp) for mp in (self.params.get('models') or {}).values()]
        sizes = [s for s in sizes if s]
        size_px = self.px_from_um(max(sizes)) if sizes else None
        return tile_budget.auto_overlap(size_px)

    def resolve_block_size(self, height, width, n_z, held_bytes=0):
        """Set `block_size` for a frame of `height` × `width` × `n_z`, and return it.

        A number from the params is kept. `auto` asks `tile_budget` for the largest tile that fits
        what is free NOW, `held_bytes` being what the run already holds (frame + label buffers). The
        run and the preview both call this, so the preview's seam warning matches what a run started
        now would do. `tiling_note` keeps the reason for the log.
        """
        if self.block_size_param is not None:
            self.block_size = self.block_size_param
            self.tiling_note = f'{self.block_size} px (set)'
            return self.block_size
        cost = self._tile_cost(n_z)
        free_vram = None
        if cost is not None and cost.vram_per_px > 0:
            from cecelia.utils.gpu_utils import free_vram_gb     # torch: only an engine that uses it
            gb = free_vram_gb()
            free_vram = gb * 1e9 if gb is not None else None
        import cecelia.utils.cpu_utils as cpu_utils
        self.block_size, why = tile_budget.auto_block_size(
            cost, height, width, self.overlap, held_bytes=held_bytes,
            free_ram=cpu_utils.available_memory_bytes(), free_vram=free_vram)
        self.tiling_note = f'auto: {why}'
        return self.block_size

    def run_env(self):
        """What this run resolved at run time, for the run log's `env` (app/src/run_log.jl): the tile
        size (`auto` depends on the RAM/VRAM free when the run started) and the overlap. `blockSize`
        is absent until `resolve_block_size` has run — never a guess. A subclass adds its device and
        engine version on top (`env = super().run_env()`)."""
        env = {}
        if self.block_size is not None:
            env['blockSize'] = int(self.block_size)
        if self.overlap is not None:
            env['overlap'] = int(self.overlap)
        return env

    def predict_slice(self, tile, model_params, norm_params=None, window=None):
        """Override in subclass. tile=[C,Z,Y,X] or [C,Y,X]. Returns uint32 label mask.

        `window` is a `TemporalWindow` — the same tile through time — and is passed ONLY when the
        subclass sets `TEMPORAL_RADIUS > 0`, so a subclass that does not want it never has to accept
        it (cellpose does not, and neither does any existing third-party subclass). See
        `TemporalWindow` for what it carries and why those facts travel together.

        `window.frames` matches `tile` on every axis they share — including z when the valid-box skip
        has narrowed this timepoint (see *Skipping the padding a drift correction added* below), and
        excluding the channel axis when `_context_channels` has narrowed that. A subclass that takes
        its pixels from the window therefore never has to ask which of the two was narrowed.
        """
        raise NotImplementedError

    # ── Main loop ─────────────────────────────────────────────────────────────

    def predict_or_stop(self, im_dat):
        """`predict_from_zarr`, but an out-of-memory error stops the run with the tile size to set.

        What the runners call. On OOM the process exits, which frees the models and caches with it;
        the log gets one line naming the size that ran out and the one to try instead
        (`tile_budget.out_of_memory_message`), rather than a CUDA stack.
        """
        try:
            return self.predict_from_zarr(im_dat)
        except Exception as exc:
            msg = tile_budget.out_of_memory_message(exc, self.block_size)
            if msg is None:
                raise
            self.logger.log(f'[ERROR] {msg}')
            raise SystemExit(1) from exc

    def predict_from_zarr(self, im_dat):
        """Segment: iterate T × XY tiles for each model, ONE TIMEPOINT AT A TIME.

        Each timepoint is filled (tiles), seam-stitched, post-processed, nuc/base matched, and
        streamed to its on-disk label store before the next — so peak memory is one FRAME of labels
        per type, not the whole T×Z×Y×X stack (the previous version allocated the full stack and
        OOM'd on large time-lapses). This is a pure reordering: every post-fill step already looped
        per timepoint, and the only cross-frame state is the monotonic ``max_labels`` counter (which
        the per-frame steps never touch), so the label output is byte-identical."""
        models = self.params.get('models', {})
        model_keys = self.model_order(models)
        dim_utils = self.dim_utils
        self._prev_window = None

        # Global norm params (from lowest-res level)
        all_norm_params = {}
        if self.normalise_to_whole:
            for key in model_keys:
                all_norm_params[key] = self._compute_norm_params(im_dat, models[key])

        # Image label store shape derives from the full image shape (tiling now reads whole frames
        # via zarr_utils.read_timepoint, so per-axis image indices are no longer needed here).
        im_shape = list(im_dat[0].shape)

        T = dim_utils.dim_val('T') if dim_utils.is_timeseries() else 1
        H = dim_utils.dim_val('Y')
        W = dim_utils.dim_val('X')
        is_3d = dim_utils.is_3D()
        # Dimensionality is decided HERE, once, from the metadata. A single-plane image still has a
        # length-1 Z axis whenever its source did, and handing that `[C,1,Y,X]` tile on let every
        # engine guess 3D from `tile.ndim` while this method cropped and post-processed as 2D — a
        # crash on any image bigger than one tile. So the singleton Z is dropped at read time:
        # engines see `[C,Y,X]`, the frame buffer is `[Y,X]`, and only the store write puts the axis
        # back. Same rule as `branching_run.py`: everything downstream sees 2D frames.
        drop_z = 'Z' in dim_utils.im_dim_order and not is_3d

        # On-disk label store shape/axes: image shape without C (may include T)
        label_axes = [ax for ax in dim_utils.im_dim_order if ax != 'C']
        label_shape = [im_shape[i] for i, ax in enumerate(dim_utils.im_dim_order) if ax != 'C']
        store_la_t = label_axes.index('T') if 'T' in label_axes else None

        # Per-FRAME label buffer: label axes without T (the unit we hold in RAM and process at a time)
        frame_axes = [ax for ax in label_axes if ax != 'T' and not (drop_z and ax == 'Z')]
        frame_shape = [label_shape[i] for i, ax in enumerate(label_axes)
                       if ax != 'T' and not (drop_z and ax == 'Z')]
        fa_y = frame_axes.index('Y')
        fa_x = frame_axes.index('X')
        fa_z = frame_axes.index('Z') if 'Z' in frame_axes else None

        # Input-image frame axes = image axes without T — KEEPS the channel axis, so its Y/X indices
        # differ from the (channel-less) label frame's. Used to tile the in-RAM input frame.
        # `read_axes` is what `read_timepoint` returns; `in_axes` is that after the singleton Z goes.
        read_axes = [ax for ax in dim_utils.im_dim_order if ax != 'T']
        read_z = read_axes.index('Z') if drop_z else None
        in_axes = [ax for ax in read_axes if not (drop_z and ax == 'Z')]
        tile_rank = len(in_axes)
        ifa_y = in_axes.index('Y')
        ifa_x = in_axes.index('X')
        ifa_z = in_axes.index('Z') if 'Z' in in_axes else None
        ifa_c = in_axes.index('C') if 'C' in in_axes else None

        # Which planes/rows/columns actually hold data, per timepoint. `None` for every store that
        # never padded, which is most of them — then the spans are the whole frame and nothing changes.
        store_la_z = label_axes.index('Z') if 'Z' in label_axes else None
        store_la_y = label_axes.index('Y')
        store_la_x = label_axes.index('X')
        n_z = im_shape[dim_utils.im_dim_order.index('Z')] if 'Z' in dim_utils.im_dim_order else 0
        im_path_for_box = self.params.get('imPath')

        # Axis indices on the FULL input array (time axis still present) — the in-RAM frame has T
        # dropped, so its indices cannot address other timepoints. Only used for temporal context.
        ia_t = dim_utils.im_dim_order.index('T') if 'T' in dim_utils.im_dim_order else None
        ia_y = dim_utils.im_dim_order.index('Y')
        ia_x = dim_utils.im_dim_order.index('X')
        ia_z = dim_utils.im_dim_order.index('Z') if 'Z' in dim_utils.im_dim_order else None
        ia_c = dim_utils.im_dim_order.index('C') if 'C' in dim_utils.im_dim_order else None

        # Which channels the temporal window has to carry (see `_context_channels`). Resolved once:
        # it is a property of the run, and re-asking per timepoint would let it drift mid-run.
        # Dropped when there is no channel axis to index, or when it would ask for all of them
        # anyway — then the read stays exactly what it was.
        ctx_channels = self._context_channels() if ia_c is not None else None
        if ctx_channels is not None:
            ctx_channels = tuple(sorted({int(c) for c in ctx_channels}))
            n_c = int(dim_utils.dim_val('C'))
            if not ctx_channels or len(ctx_channels) >= n_c:
                ctx_channels = None
        # The frame is read with the same channels as the window, so the tile carries them too.
        self.tile_channels = ctx_channels

        # Collect unique matchAs labels in order; 'base' is always the primary type
        match_as_list = list(dict.fromkeys(
            models[k].get('matchAs', 'base') for k in model_keys
        ))
        max_labels = {ma: 0 for ma in match_as_list}
        # Every store this run writes: the segmented types, plus the halo derived from the primary.
        store_types = match_as_list + (['halo'] if self.halo_size > 0 else [])
        # Which pass produced which labels — see `zarr_utils.write_label_passes`. Collected as the
        # run goes and stamped onto each store at the end, so a stacked run's merged labels can
        # still answer "did the cell pass or the fragment pass find this object".
        pass_ranges = {ma: [] for ma in match_as_list}

        labels_dir = os.path.join(self.task_dir, 'labels')
        os.makedirs(labels_dir, exist_ok=True)
        nscales = len(im_dat)

        def _store_path(ma):
            # 'base' → {outputValueName}.zarr; other types → {outputValueName}_{ma}.zarr
            name = f'{self.output_value_name}.zarr' if ma == 'base' \
                else f'{self.output_value_name}_{ma}.zarr'
            return os.path.join(labels_dir, name)

        counts = {ma: 0 for ma in store_types}
        # Per-timepoint object sizes of the PRIMARY type ('base' when present), for `object_stats`.
        # Kept from the `np.unique` that counts the labels anyway, so the QC costs no extra pass.
        stats_type = 'base' if 'base' in match_as_list else match_as_list[0]
        frame_sizes = []
        # Nucleus matching tally, filled by `_match_nuc_cyto` (base + nuc runs only).
        self._nuc_match = {'cells': 0, 'matched': 0, 'ratios': []}

        # Every timepoint's valid span, resolved UP FRONT rather than inside the loop. Two things
        # need it early: the XY span decides how many tiles a frame is cut into, and the progress
        # total has to be known before the first tile is reported. One cheap attr read per timepoint.
        # …and reported, because it is not free. The comment above called it one cheap attr read; on a
        # 181-timepoint movie it measured ~4 MINUTES, all of it before the tile loop can report
        # anything, so the task looked wedged for its whole first phase. Two sequential scales (T here,
        # then the tile total) is fine: `StdoutLogger.progress` treats a changed total as a new scale
        # rather than a step along the old one, which is exactly this case.
        spans = {}
        for t in range(T):
            self.logger.progress(t, T)
            box = (zarr_utils.read_valid_box(im_path_for_box, timepoint=t)
                   if im_path_for_box else None)
            spans[t] = {
                'Z': self._valid_span(box, 'Z', n_z) if store_la_z is not None else (0, n_z),
                'Y': self._valid_span(box, 'Y', H),
                'X': self._valid_span(box, 'X', W),
            }

        # Auto tile size, against what is free now minus what this run holds for its whole length:
        # the frame (only the channels read) and one label buffer per type.
        planes = n_z if is_3d else 1
        n_read = len(ctx_channels) if ctx_channels else (int(dim_utils.dim_val('C')) if ia_c is not None else 1)
        held = H * W * planes * (n_read * np.dtype(im_dat[0].dtype).itemsize
                                 + len(store_types) * np.dtype(self.LABEL_DTYPE).itemsize)
        self.resolve_block_size(H, W, planes, held_bytes=held)
        self.logger.log(f'>> tiling: {self.tiling_note}; overlap {self.overlap} px')
        blank_tiles = 0
        seam_totals = {}

        # Tiles are cut over the NARROWED frame, so their count can differ per timepoint.
        xy_tiles_by_t = {t: self._create_xy_tiles(sp['Y'][1] - sp['Y'][0],
                                                  sp['X'][1] - sp['X'][0])
                         for t, sp in spans.items()}
        total = sum(len(v) for v in xy_tiles_by_t.values())
        done = 0
        # Re-scale to the tile total at once, so the bar switches to the phase that will actually take
        # the time rather than sitting at the scan's 100% until the first tile lands.
        self.logger.progress(0, total)

        _extent = {'Z': n_z, 'Y': H, 'X': W}

        # BOTH skip messages are reported here, once, for the whole movie — the z one used to print
        # from inside the loop under `if t == 0`. The spans ARE per timepoint (`spans[t]`, and every
        # narrow/read/write-back below uses that frame's own), but one line of frame 0's numbers
        # reads exactly like a single decision carried over all 200 frames. The distinct-span count
        # is what tells the two apart at a glance, so it is part of the message rather than something
        # to go and check on the store.
        def _span_msg(axes):
            if not any(spans[t][ax] != (0, _extent[ax]) for ax in axes for t in spans):
                return None
            at_t0 = ', '.join(f'{ax.lower()} {spans[0][ax][0]}:{spans[0][ax][1]} of {_extent[ax]}'
                              for ax in axes)
            n = len({tuple(spans[t][ax] for ax in axes) for t in spans})
            return at_t0 + (f' at t0, {n} distinct span(s) over {T} timepoints' if T > 1 else '')

        _z_msg = _span_msg(['Z'])
        if _z_msg:
            print(f'>> skipping padded z planes: segmenting {_z_msg}', flush=True)
        _yx_msg = _span_msg(['Y', 'X'])
        if _yx_msg:
            print(f'>> skipping padded XY: segmenting {_yx_msg}', flush=True)

        # Each store is written through `zarr_utils.staged_store`: streamed into a staging sibling
        # and renamed onto its final path only once its pyramid is complete. So re-running a
        # value_name that is ALREADY registered and then cancelling leaves the existing labels
        # intact, instead of truncating them while ccid.json still advertises them. The stack holds
        # one staging context per label type; each promotes as it unwinds.
        # See docs/SEGMENTATION.md → *Stores are written staged, never in place*.
        with contextlib.ExitStack() as stack:
            staged = {ma: stack.enter_context(zarr_utils.staged_store(_store_path(ma)))
                      for ma in store_types}
            # Open one on-disk store per label type up front; frames are streamed into level 0 below.
            stores = {ma: self._open_label_store(staged[ma], label_shape, label_axes, nscales)
                      for ma in store_types}

            for t in range(T):
                # Read this timepoint's image ONCE into RAM (time axis dropped → frame_axes layout), then
                # tile it in memory. Reading each tile from the store instead re-fetches whole chunks per
                # tile — the over-read the old whole-level fortify() worked around. See
                # zarr_utils.read_timepoint / docs/todo/ZARR_STREAMING_PLAN.md (Phase 1).
                frame_in = zarr_utils.read_timepoint(im_dat[0], dim_utils, t, drop_time=True,
                                                     channels=ctx_channels)
                if drop_z:
                    frame_in = np.squeeze(frame_in, axis=read_z)

                # Narrow to the region that holds data. Everything below — tiling, cellpose, post-
                # processing, nuc/cyto matching — then runs on the reduced frame unchanged; only the
                # WRITE puts it back at its offset, so the store keeps its full shape.
                z0, z1 = spans[t]['Z'] if (ifa_z is not None and store_la_z is not None) else (0, n_z)
                y0, y1 = spans[t]['Y']
                x0, x1 = spans[t]['X']
                narrowed = (z0, z1) != (0, n_z)
                if narrowed:
                    frame_in = self._narrow_axis(frame_in, ifa_z, z0, z1)
                frame_in = self._narrow_axis(frame_in, ifa_y, y0, y1)
                frame_in = self._narrow_axis(frame_in, ifa_x, x0, x1)

                # `normaliseToWhole` off: one window per frame, over the whole frame (not per tile).
                frame_norm = ({} if self.normalise_to_whole or ifa_c is None else
                              {k: self._frame_norm_params(frame_in, ifa_c, models[k], ctx_channels)
                               for k in model_keys})

                # One frame's labels per type (uint32 zeros), no time axis — sized to the span we
                # actually segment, so the buffer and the tiles agree. Allocated AFTER the span is
                # known, not before the read.
                frame_shape_t = list(frame_shape)
                if fa_z is not None:
                    frame_shape_t[fa_z] = z1 - z0
                frame_shape_t[fa_y] = y1 - y0
                frame_shape_t[fa_x] = x1 - x0
                frame = {ma: np.zeros(frame_shape_t, dtype=self.LABEL_DTYPE) for ma in match_as_list}
                seam_strips = {k: {} for k in model_keys}

                for read_yx, write_yx, crop_yx in xy_tiles_by_t[t]:
                    # The temporal window is a property of the TILE and the TIMEPOINT — no part of
                    # it depends on which model group is about to read it — so it is built once
                    # here, outside the group loop. It used to be built inside: a second `models`
                    # group (which is how multi-pass segmentation is expressed, see
                    # `_write_tile_to_arr`) re-read the same 17 frames from the store and handed a
                    # temporal subclass a fresh array, which then recomputed the same optical flow
                    # over it. On a coastal run that doubled both the read and the single most
                    # expensive step in the task.
                    #
                    # Everything a subclass may need to know about the window travels with it —
                    # which frames, where in the movie, which tile, which channels, and an id that
                    # tells "the window I was just given" from "a different one that looks alike".
                    # See `TemporalWindow`.
                    window = None
                    if self.TEMPORAL_RADIUS > 0 and ia_t is not None:
                        # tile-extent reads across the clamped window; truncated at the movie
                        # edges, never reflected or edge-padded (see predict_slice docstring)
                        lo = max(0, t - self.TEMPORAL_RADIUS)
                        hi = min(T - 1, t + self.TEMPORAL_RADIUS)
                        # `read_yx` indexes the NARROWED frame, but these frames come from the
                        # full store — so the XY offset has to be added back, exactly as the z
                        # span is re-applied below. Without it the window would be read from the
                        # wrong part of the image whenever XY was narrowed, silently handing a
                        # temporal subclass pixels that do not correspond to its own tile.
                        read_yx_full = (slice(read_yx[0].start + y0, read_yx[0].stop + y0),
                                        slice(read_yx[1].start + x0, read_yx[1].stop + x0))
                        tile_box = (read_yx_full[0].start, read_yx_full[0].stop,
                                    read_yx_full[1].start, read_yx_full[1].stop)
                        frames = self._window_frames(
                            (tile_box, (z0, z1), ctx_channels), lo, hi,
                            lambda t2: self._extract_tile(
                                im_dat[0], t2, ia_t, ia_y, ia_x, read_yx_full,
                                z_idx=ia_z if narrowed else None, z=(z0, z1),
                                c_idx=ia_c if ctx_channels else None, c=ctx_channels))
                        if drop_z:
                            # the window is the tile through time, so it is 2D like the tile
                            frames = np.squeeze(frames, axis=1 + read_z)
                        self._context_counter += 1
                        window = TemporalWindow(
                            frames=frames, index=t - lo, start=lo, tile=tile_box,
                            channels=ctx_channels, id=self._context_counter, z_span=(z0, z1))

                    for model_key in model_keys:
                        model_params = models[model_key]
                        match_as = model_params.get('matchAs', 'base')
                        norm_p = (all_norm_params.get(model_key) if self.normalise_to_whole
                                  else frame_norm.get(model_key))

                        # tile from the in-RAM input frame (t_idx=None: no time axis; input-frame Y/X)
                        tile = self._extract_tile(frame_in, 0, None, ifa_y, ifa_x, read_yx)
                        self.check_rank(tile, tile_rank, is_3d, 'tile')

                        if window is None and self._tile_is_blank(tile, model_params, norm_p):
                            # Nothing above the window's low end: after normalisation the model
                            # would see zeros. Skipped, not approximated — see `_tile_is_blank`.
                            masks = np.zeros(tile.shape[1:], dtype=self.LABEL_DTYPE)
                            blank_tiles += 1
                        elif window is not None:
                            # Narrowed to THIS timepoint's span, like the tile — the window is the
                            # tile through time and must match it on every axis. A subclass takes
                            # its pixels from the window, so a full-depth one silently re-segments
                            # the padding. Each frame's OWN span may differ — drift moves the stack
                            # — but the window is one array with one z extent, and t's span is the
                            # one the output is written back at.
                            masks = self.predict_slice(tile, model_params, norm_p, window)
                        else:
                            # every non-temporal subclass
                            masks = self.predict_slice(tile, model_params, norm_p)
                        self.check_rank(masks, 3 if is_3d else 2, is_3d,
                                        f'{type(self).__name__}.predict_slice masks')

                        # Every group's write takes the next block of ids off one monotonic
                        # counter, so the block IS the record of which pass produced them —
                        # nothing per-pixel or per-label has to be carried through stitching,
                        # smoothing and the size filters to keep it true. Offset BEFORE the crop:
                        # the seam stitch reads the padding, so a label living only there still
                        # needs an id no other tile holds.
                        first_id = max_labels[match_as] + 1
                        masks, max_labels[match_as] = self.offset_pass(
                            masks, max_labels[match_as])
                        if max_labels[match_as] >= first_id:
                            pass_ranges[match_as].append(
                                {'group': model_key, 'from': first_id,
                                 'to': max_labels[match_as]})
                        if self.label_overlap > 0:
                            self._collect_seam_strips(seam_strips[model_key], masks, read_yx,
                                                      write_yx, y1 - y0, x1 - x0)
                        masks = self._crop_masks(masks, crop_yx, is_3d)

                        # la_t=None → write into the frame buffer at its Y/X (no time index)
                        self._write_tile_to_arr(
                            frame[match_as], masks, 0, None, fa_y, fa_x, write_yx)

                    # Live preview: put this tile's labels on disk now, so a viewer watching the
                    # staging store sees the frame fill in tile by tile (`live_outputs`). Without it a
                    # single-plane image — a big multiplex scan — wrote nothing until its one frame was
                    # done. Raw labels: seams unstitched, not post-processed or matched; the frame write
                    # below overwrites every pixel of it. One tile per frame skips it (that write
                    # follows at once), and so does an empty tile (zero is the store's fill value).
                    if len(xy_tiles_by_t[t]) > 1:
                        for ma in store_types:
                            if ma in frame:
                                self._stream_tile(stores[ma][1], frame[ma], t, write_yx,
                                                  (store_la_t, store_la_z, store_la_y, store_la_x),
                                                  (z0, z1), (y0, x0), drop_z, fa_y, fa_x)

                    done += 1
                    self.logger.progress(done, total)

                # Per-frame post-fill steps. Passing la_t=None, T=1 takes the whole-array branch of each
                # helper — i.e. exactly one iteration of the loop each already ran over timepoints.
                # Per group: two passes are two segmentations, and one's cell is not the other's.
                for model_key, strips in seam_strips.items():
                    ma = models[model_key].get('matchAs', 'base')
                    frame[ma] = self._stitch_tile_seams(frame[ma], strips)
                del seam_strips

                # How well the seams were joined, for `seg.seam_cuts` — only where there are seams.
                if len(xy_tiles_by_t[t]) > 1:
                    for ax in (fa_y, fa_x):
                        for k, v in seam_contacts(frame[stats_type], self.block_size,
                                                  ax - len(frame_axes)).items():
                            seam_totals[k] = seam_totals.get(k, 0) + v

                for ma in frame:
                    # no `real_border`: a run processes whole frames, so its array edge IS the image edge
                    frame[ma] = self.post_process(frame[ma], frame_axes, None, 1, is_3d)

                if 'base' in frame and 'nuc' in frame:
                    frame['base'], frame['nuc'] = self._match_nuc_cyto(
                        frame['base'], frame['nuc'], None, 1)

                # Last: grown from the FINAL primary labels (post-processed, matched), so its ids are
                # exactly the objects that survived and Measure pairs them by id.
                if self.halo_size > 0:
                    frame['halo'] = self.halo_labels(frame[stats_type])

                # Stream each type's frame to disk and tally its (globally unique) label IDs. IDs never
                # repeat across timepoints (max_labels is monotonic), so per-frame counts sum to the
                # whole-stack distinct-ID count the previous code returned.
                for ma in store_types:
                    _, level0, _ = stores[ma]
                    sl = tuple(t if i == store_la_t else
                               (0 if drop_z else slice(z0, z1)) if i == store_la_z else
                               slice(y0, y1) if i == store_la_y else
                               slice(x0, x1) if i == store_la_x else
                               slice(None) for i in range(level0.ndim))
                    level0[sl] = frame[ma]
                    sizes = label_sizes(frame[ma])
                    counts[ma] += int(sizes.size)
                    if ma == stats_type:
                        frame_sizes.append(sizes)

            # The label store inherits the same fact about itself: outside these spans it is zero
            # because nothing was segmented there, not because nothing was found. Recording it means
            # a downstream consumer skips the same region without re-deriving the geometry — the
            # propagation rule in docs/ARCHITECTURE.md → *The valid box*.
            #
            # Only the axes that were ACTUALLY narrowed are recorded: writing a full-extent span for
            # an axis nothing skipped would claim a restriction that isn't one.
            recorded = [ax for ax in ('Z', 'Y', 'X')
                        if (ax != 'Z' or store_la_z is not None)
                        and any(spans[t][ax] != (0, _extent[ax]) for t in spans)]
            if recorded:
                for ma in store_types:
                    zarr_utils.write_valid_box(
                        staged[ma], recorded,
                        {t: {ax: spans[t][ax] for ax in recorded} for t in sorted(spans)})

            # Which pass produced which labels. Written per store, EXCEPT that a matched `nuc`
            # store's ids are not its own: `_match_nuc_cyto` rewrites every kept nucleus to the base
            # label it matched, so the base store's ranges are the ones that describe it, and its own
            # would name ids that no longer exist. A halo carries its primary's ids, so the same.
            # Same condition the matching itself ran under, in the per-frame block above.
            matched_nuc = 'base' in match_as_list and 'nuc' in match_as_list
            for ma in store_types:
                entries = (pass_ranges['base'] if (ma == 'nuc' and matched_nuc) else
                           pass_ranges[stats_type] if ma == 'halo' else pass_ranges[ma])
                # Only worth recording when there was more than one pass to tell apart — a single
                # pass would write one range covering everything, which says nothing.
                if len({e['group'] for e in entries}) > 1:
                    zarr_utils.write_label_passes(staged[ma], entries)

            # Build the pyramids from the on-disk level 0 (bounded — one timepoint at a time)
            for ma in store_types:
                g, level0, chunks = stores[ma]
                self._finalize_label_pyramid(g, level0, label_axes, nscales, chunks)

        # Object sizes + per-frame counts for the `seg.*` findings — an attribute rather than a second
        # return value so every caller of `predict_from_zarr` keeps its contract. The runners bank it
        # beside `labelCounts`.
        self.object_stats = object_stats(
            frame_sizes,
            tuple(dim_utils.im_physical_size_um(ax, default=None) for ax in 'xyz')
            if dim_utils else (1.0, 1.0, 1.0),
            is_3d)
        if seam_totals:
            self.object_stats['seam'] = seam_totals
        if self._nuc_match['cells']:
            self.object_stats['nucMatch'] = nuc_match_stats(**self._nuc_match)

        if blank_tiles:
            self.logger.log(f'>> skipped {blank_tiles} blank tile(s): no signal above the '
                            f'intensity window')
        # Objective QC count per label type (banked by the Julia handler via the qc/ sidecar).
        self.tile_channels = None
        self._prev_window = None
        return counts

    def _window_frames(self, key, lo, hi, read):
        """Frames `lo..hi` of one tile, stacked `[W, ...]` — carrying over the previous window's.

        Consecutive windows of one tile overlap by all but one frame (at radius 8, 16 of 17), and
        re-reading the overlap from the store was 14% of a coastal timepoint. So the frames the
        previous window already holds are copied across and only the new ones are read.

        `key` is everything that decides what a frame's pixels ARE besides its timepoint — the tile,
        the z span, the channels — and a frame is reused only when it matches; anything else reads
        the whole window, as before. Only the LAST window is kept, so a run of several XY tiles
        (which walks every tile of a timepoint before moving on) never matches and behaves as before.

        Peak memory is unchanged: building a window used to hold its frames twice at once (the list
        and its stack), and now it holds the previous window and the new one.
        """
        prev = self._prev_window
        self._prev_window = None
        if prev is not None and prev[0] == key and lo <= prev[2] and hi >= prev[1]:
            _, plo, phi, parr = prev
            a, b = max(lo, plo), min(hi, phi)
            out = np.empty((hi - lo + 1,) + parr.shape[1:], dtype=parr.dtype)
            out[a - lo:b - lo + 1] = parr[a - plo:b - plo + 1]
            del prev, parr
            for t2 in list(range(lo, a)) + list(range(b + 1, hi + 1)):
                out[t2 - lo] = read(t2)
        else:
            del prev
            out = np.stack([read(t2) for t2 in range(lo, hi + 1)])
        self._prev_window = (key, lo, hi, out)
        return out

    # ── Tile helpers ──────────────────────────────────────────────────────────

    def _create_xy_tiles(self, H, W):
        """Generate (read_yx, write_yx, crop_yx) tuples for XY tiling with overlap."""
        ov = self.overlap
        tiles = []
        y = 0
        while y < H:
            y1 = min(y + self.block_size, H)
            x = 0
            while x < W:
                x1 = min(x + self.block_size, W)

                ry0 = max(0, y - ov)
                ry1 = min(H, y1 + ov)
                rx0 = max(0, x - ov)
                rx1 = min(W, x1 + ov)

                # Actual padding added on each side
                pad_top    = y - ry0
                pad_bottom = ry1 - y1
                pad_left   = x - rx0
                pad_right  = rx1 - x1

                tiles.append((
                    (slice(ry0, ry1), slice(rx0, rx1)),   # read region
                    (slice(y, y1),    slice(x, x1)),       # write region
                    (pad_top, pad_bottom, pad_left, pad_right),  # crop amounts
                ))
                x = x1
            y = y1
        return tiles

    def _extract_tile(self, im_data, t, t_idx, y_idx, x_idx, read_yx, z_idx=None, z=None,
                      c_idx=None, c=None):
        """Extract one XY tile for timepoint t. Returns numpy array.

        `z_idx`/`z` narrow the read to the `(z0, z1)` planes that hold data — pushed into the index
        rather than sliced off afterwards, so the padded planes are never read at all. `z_idx=None`
        (the default) reads the whole stack, which is every caller that is not the valid-box skip.

        `c_idx`/`c` do the same for channels, for `_context_channels`. The channel axis is KEPT
        (a list index, not a scalar) even for a single channel, so the window's shape still matches
        the tile's and every axis lookup downstream stays put.
        """
        idx = [slice(None)] * len(im_data.shape)
        if t_idx is not None:
            idx[t_idx] = t
        idx[y_idx] = read_yx[0]
        idx[x_idx] = read_yx[1]
        if z_idx is not None and z is not None:
            idx[z_idx] = slice(int(z[0]), int(z[1]))
        if c_idx is not None and c is not None:
            idx[c_idx] = list(c)
        return np.asarray(im_data[tuple(idx)])

    @staticmethod
    def check_rank(arr, rank, is_3d, what):
        """Raise unless `arr` has `rank` axes — the dimensionality decided from the metadata.

        A tile or mask of the wrong rank does not fail where it is made: it fails as a broadcast or
        axis error several calls later (`_crop_masks`, `split_z_gaps`), naming neither the cause nor
        the engine. This makes the drift fail at the source instead."""
        if arr.ndim != rank:
            kind = '3D stack' if is_3d else 'single-plane image'
            raise ValueError(f'{what} has shape {tuple(arr.shape)}; a {kind} needs {rank} axes '
                             f'(see SegmentationUtils.predict_from_zarr → drop_z)')

    def _crop_masks(self, masks, crop_yx, is_3d):
        """Remove overlap padding from predictions. crop_yx=(top, bottom, left, right)."""
        pt, pb, pl, pr = crop_yx
        if is_3d:
            Y, X = masks.shape[1], masks.shape[2]
            return masks[:, pt:Y - pb if pb else None, pl:X - pr if pr else None]
        else:
            Y, X = masks.shape[0], masks.shape[1]
            return masks[pt:Y - pb if pb else None, pl:X - pr if pr else None]

    def _write_tile_to_arr(self, arr, masks, t, la_t, la_y, la_x, write_yx):
        """Merge a tile into the label array, KEEPING whatever is already labelled there.

        Stacking model groups is how multi-pass segmentation is expressed: a second group with a
        smaller diameter picks up cells the first missed. `predict_from_zarr` loops the repeatable
        `models` group, and every group's labels are offset by the running `max_labels[match_as]`,
        so a later group's IDs are always numerically LARGER than an earlier group's.

        This used to merge with `np.maximum`, which therefore let the later group win every
        overlapping pixel — a small-diameter second pass silently ate the first pass's cells. Nobody
        wants that, so the merge fills only unlabelled pixels.

        Within a single group this is a no-op: `_create_xy_tiles` write regions are
        `(slice(y, y1), slice(x, x1))` with `x = x1` advancing, i.e. exactly tiling and disjoint
        (only the READ regions overlap, and `_crop_masks` removes that padding). So the destination
        is always 0 there and `np.maximum`, assignment and fill-only all agree.
        """
        idx = [slice(None)] * arr.ndim
        if la_t is not None:
            idx[la_t] = t
        idx[la_y] = write_yx[0]
        idx[la_x] = write_yx[1]
        idx = tuple(idx)
        arr[idx] = self.fill_unlabelled(arr[idx], masks)

    @staticmethod
    def _stream_tile(level0, frame_arr, t, write_yx, store_axes, z_span, yx_off, drop_z, fa_y, fa_x):
        """Write one tile's region of the frame buffer into the on-disk level 0 at its place in the
        store — the same placement as the frame write in `predict_from_zarr`, cut to the tile.

        Write regions tile the frame disjointly (`_create_xy_tiles`), so tiles never overwrite each
        other; chunks a tile edge cuts through are read-modify-write, which is safe because only this
        thread writes the store. Skipped when the region holds no label."""
        la_t, la_z, la_y, la_x = store_axes
        wy, wx = write_yx
        src = [slice(None)] * frame_arr.ndim
        src[fa_y], src[fa_x] = wy, wx
        tile = frame_arr[tuple(src)]
        if not tile.any():
            return
        y_off, x_off = yx_off
        dst = tuple(t if i == la_t else
                    (0 if drop_z else slice(*z_span)) if i == la_z else
                    slice(y_off + wy.start, y_off + wy.stop) if i == la_y else
                    slice(x_off + wx.start, x_off + wx.stop) if i == la_x else
                    slice(None) for i in range(level0.ndim))
        level0[dst] = tile

    @staticmethod
    def fill_unlabelled(dst, src):
        """THE multi-pass merge rule: `src` fills only what `dst` left unlabelled.

        Extracted so the run and the PREVIEW cannot disagree about it. They did: the preview looped
        the model groups but reassigned its output block each time, so a two-group config previewed
        as the LAST group alone — full-frame and unclipped, because nothing had claimed pixels ahead
        of it. See `offset_pass` for the other half.
        """
        return np.where(dst > 0, dst, src)

    @staticmethod
    def offset_pass(masks, max_label):
        """`(masks, new_max)` with this pass's ids moved above every earlier pass's.

        The other half of stacking, and the reason `fill_unlabelled` is enough to keep provenance:
        each pass owns a contiguous id block, so which pass found an object is a range check rather
        than anything carried per-pixel. Returns `max_label` unchanged for an empty pass, so a pass
        that finds nothing consumes no ids and leaves no empty range behind.
        """
        if not np.any(masks > 0):
            return masks, max_label
        masks = masks.copy()
        masks[masks > 0] += max_label
        return masks, int(masks.max())

    # ── Normalisation ─────────────────────────────────────────────────────────

    def _time_steps(self, shape, max_frames):
        """`{t_idx: stride}` that evenly strides the time axis down to at most `max_frames` frames, for
        `intensity_utils.channel_histograms(steps=...)`; `{}` when that isn't needed or possible. A
        no-op for a single-timepoint image (a large tiled mosaic), which is why subsampling can't hurt
        the case that most depends on a global window."""
        if not max_frames or max_frames < 1:
            return {}
        t_idx = self.dim_utils.dim_idx('T')
        if t_idx is None or shape[t_idx] <= max_frames:
            return {}
        return {t_idx: -(-shape[t_idx] // max_frames)}      # ceil → at most max_frames frames

    def _compute_norm_params(self, im_dat, model_params, max_frames=None):
        """Per-channel percentile clipping range for scale-to-whole normalisation.

        Why scale-to-whole exists at all: on a large TILED image, per-tile normalisation gives each
        tile its own window and the segmentation comes out **patchy** — visibly inconsistent from tile
        to tile. A global window is the fix. (It sometimes also helps intravital, and sometimes not —
        which is why `normaliseToWhole` is a user option, `segmentationOptions/normaliseToWhole`.)

        ``max_frames`` — read at most this many TIMEPOINTS (evenly strided) instead of all of them.
        Opt-in, default None = exact, because this function also serves real runs and silently
        changing their statistic would change existing results. The **preview** passes it: the exact
        statistic costs ~28 s on a single-level timelapse (measured, `EaMaVq` 201 × 20 × 544 × 548,
        ~2.4 GB read), which is the entire latency of a preview whose inference is 0.35 s.

        Subsampling trades only TEMPORAL coverage — every frame it reads is read in full, so spatial
        coverage is untouched. That is what makes it safe for the case that most needs a global window:
        a large tiled mosaic is typically a single timepoint, so the stride is 1 and the result is
        exact. It degrades only on timelapses, where consecutive frames are highly redundant.

        Scale-to-whole is required — a per-tile/per-frame window would swing with local brightness
        and give inconsistent masks — so the percentile is GLOBAL. Two ways to get it without a
        per-tile/frame dependency:
          • pyramided store → take it from the small lowest-res level (a cheap whole-image proxy),
            or the next finer one when that holds too few voxels (`_pyramid_percentile_range`).
          • single-level store (drift/AF/cellpose-corrected outputs, nscales=1) → `im_dat[-1]` IS the
            full-res level, so materialising it OOMs on large movies. Instead stream a per-value
            histogram (exact for integer data, ~256 KB/channel regardless of size) and read the
            percentile off its CDF. Same statistic, bounded memory. See ZARR_STREAMING_PLAN.md.
        Excludes background zeros in both paths (matches the historical `data[data > 0]`).

        **Cached per image** (`norm_cache`), because nothing about this depends on the run: it is a
        property of the image and the percentile, recomputed from scratch every time. Two model groups
        over the same channels used to pay for it twice in ONE run. The key records which of the two
        paths above produced the number — they are different answers to the same question, and which
        one runs depends on how many levels the caller opened, so no fingerprint can catch it.
        """
        c_idx = self.dim_utils.dim_idx('C')
        normalise_perc = float(self.entry_param(model_params, 'normalise'))
        channels = script_utils.channel_indices(
            list(model_params.get('cellChannels', [])) + list(model_params.get('nucChannels', [])),
            'cellChannels/nucChannels', 'cellpose_models_for_python (cellpose.jl)')

        streaming = len(im_dat) == 1
        # `max_frames` belongs in the variant too: a strided read is a different statistic, and the
        # preview passes one where the run does not — so a preview must not leave its approximation
        # behind for the run to pick up.
        variant = (f'stream{int(max_frames)}' if streaming and max_frames
                   else 'stream' if streaming else 'pyr')
        im_path = self.params.get('imPath')
        fp = (norm_cache.fingerprint(im_path, im_dat[0].shape, im_dat[0].dtype)
              if im_path else None)
        cache = norm_cache.read(im_path, fp) if fp else {}
        keys = {ch: norm_cache.key(ch, None, normalise_perc,
                                   norm_cache.ZEROS_EXCLUDED, variant) for ch in channels}
        result = {ch: cache[keys[ch]] for ch in channels if keys[ch] in cache}
        todo = [ch for ch in channels if ch not in result]
        if not todo:
            return result

        fresh = {}
        if streaming:
            # bounded streaming histogram over the (single, full-res) level
            level = im_dat[0]
            hists = intensity_utils.channel_histograms(
                level, c_idx, channels=todo, steps=self._time_steps(level.shape, max_frames))
            for ch, hist in zip(todo, hists):
                hist = hist.copy()
                hist[0] = 0                       # drop background zeros
                if int(hist.sum()) > 100:
                    fresh[ch] = (float(intensity_utils.hist_percentile(hist, 100 - normalise_perc)),
                                 float(intensity_utils.hist_percentile(hist, normalise_perc)))
        else:
            for ch in todo:
                rng = self._pyramid_percentile_range(im_dat, c_idx, ch, normalise_perc)
                if rng is not None:
                    fresh[ch] = rng

        result.update(fresh)
        # Only what was actually derived. A channel too empty to have a range (the `> 100` guards)
        # gets no entry rather than a cached absence, so it is retried rather than remembered wrong.
        if fp and fresh:
            cache.update({keys[ch]: v for ch, v in fresh.items()})
            norm_cache.write(im_path, fp, cache)
        return result

    # Largest single-channel read the pyramid path walks up to, past the lowest level, looking for
    # enough voxels. 16 M voxels is ~64 MB as float32; a channel still under the `> 100` cut-off at
    # that size is empty, and reading a slide scan's full-res channel to prove it would not be bounded.
    MAX_WINDOW_LEVEL_VOXELS = 1 << 24

    def _pyramid_percentile_range(self, im_dat, c_idx, ch, normalise_perc):
        """`_percentile_range` of channel `ch` from the COARSEST pyramid level with enough non-zero
        voxels for one. A small image's lowest level can hold no more than the `> 100` cut-off in any
        channel, so the lowest level alone would leave every channel unwindowed. The lowest level is
        always read, as before, so every range it could give is unchanged; finer levels are read one
        channel at a time and never past `MAX_WINDOW_LEVEL_VOXELS`."""
        for i, level in enumerate(reversed(im_dat)):
            if i and int(np.prod(level.shape)) // level.shape[c_idx] > self.MAX_WINDOW_LEVEL_VOXELS:
                return None
            idx = [slice(None)] * len(level.shape)
            idx[c_idx] = ch
            rng = self._percentile_range(np.asarray(level[tuple(idx)]), normalise_perc)
            if rng is not None:
                return rng
        return None

    # Most non-zero voxels one frame of a tile may hold in a channel that has no frame/image window.
    # Below a cell's worth, so stretching them per tile cannot change which cells are found. Fixed on
    # purpose rather than read from `_percentile_range`: raising that cut-off must trip this check,
    # not move it.
    MAX_UNWINDOWED_VOXELS = 100

    @classmethod
    def _refuse_unwindowed_signal(cls, frame, ch_idx):
        """Raise when one frame of a tile holds real signal in a channel `norm_params` has no window
        for. The subclass's fallback would then window the tile by its own percentiles, i.e. give
        each tile its own brightness, with no error. A missing entry is only legitimate for a channel
        the base found too empty for a window, and a tile is part of its frame, so it is near-empty
        too. Callers pass ONE frame: a temporal window spans several, and the limit is per frame."""
        nonzero = int(np.count_nonzero(frame))
        if nonzero > cls.MAX_UNWINDOWED_VOXELS:
            raise ValueError(
                f'channel {ch_idx} has {nonzero} non-zero voxels in this tile but no '
                'frame/image intensity window. A per-tile window would give each tile its own '
                'brightness. The base must supply `norm_params` for every channel with signal.')

    @staticmethod
    def _percentile_range(data, normalise_perc):
        """`(lo, hi)` at the `100 - p` / `p` percentiles of the non-zero voxels — None when fewer than
        100 are non-zero, so an empty channel gets no window rather than a made-up one. The one
        formula for both the whole-image and the per-frame window."""
        valid = np.asarray(data).ravel()
        valid = valid[valid > 0]
        if len(valid) <= 100:
            return None
        return (float(np.percentile(valid, 100 - normalise_perc)),
                float(np.percentile(valid, normalise_perc)))

    def _frame_norm_params(self, frame, c_axis, model_params, frame_channels=None):
        """Per-channel window over ONE frame — `normaliseToWhole` off: each frame on its own.

        The same statistic as `_compute_norm_params`, over one timepoint instead of the whole image,
        so a movie that bleaches or brightens is windowed frame by frame. Over the WHOLE frame, never
        the tile: per-tile windows give every tile its own brightness, which is the patchiness the
        whole-image window exists to remove. `frame_channels` names the image channel at each
        position of `frame`'s channel axis when the read was narrowed (`_context_channels`).
        """
        perc = float(self.entry_param(model_params, 'normalise'))
        channels = script_utils.channel_indices(
            list(model_params.get('cellChannels', [])) + list(model_params.get('nucChannels', [])),
            'cellChannels/nucChannels', 'cellpose_models_for_python (cellpose.jl)')
        position = ({int(c): i for i, c in enumerate(frame_channels)} if frame_channels
                    else None)
        out = {}
        for ch in channels:
            pos = ch if position is None else position.get(int(ch))
            if pos is None:
                continue
            rng = self._percentile_range(np.take(frame, pos, axis=c_axis), perc)
            if rng is not None:
                out[ch] = rng
        return out

    # ── Post-processing ───────────────────────────────────────────────────────

    def post_process(self, arr, label_axes, la_t, T, is_3d, real_border=None):
        """Apply erosion, expansion, min-size filter, and border clearing.

        ``real_border`` says which of the array's Y/X faces are the **image** edge, as
        ``{'Y': (lo_is_image_edge, hi_is_image_edge), 'X': (…)}``. ``None`` (the default, and what the
        full run passes) means all of them are — the run processes whole frames, so its array edge IS
        the image edge.

        It exists for the task preview, which runs this on a CROP of one plane. There, most edges are
        just where the user stopped looking, and two steps would otherwise be silently wrong about
        them — both in the direction of showing fewer cells than the run produces:

        * ``clear_touching_border`` would clear every cell at the crop edge. The more you zoom in, the
          more it deletes, so a parameter the run applies at the image border only would look
          catastrophic. Passed as ``mask`` to ``clear_border``, where ``False`` marks the bands that
          are genuinely image edge.
        * the size filter would judge a cell on its **clipped** pixel count, dropping cells that are
          only small because the crop cut them. Labels touching a non-image edge are exempted.

        ``label_expansion`` stays approximate on a crop — an edge cell cannot grow into pixels outside
        it. That needs a halo around the region to fix, which would change what the preview reads;
        it is an edge-only cosmetic difference, so it is left alone deliberately.
        """
        for t in range(T):
            if la_t is not None:
                idx = tuple(t if i == la_t else slice(None) for i in range(arr.ndim))
                vol = arr[idx].copy()
            else:
                vol = arr.copy()

            # Smoothing FIRST: it cleans the segmenter's raw outline, and erosion/expansion are
            # deliberate size changes the user then applies to a clean shape.
            if self.label_smoothing > 0:
                vol = self._smooth_labels(vol, self.label_smoothing, is_3d)

            if self.label_erosion > 0:
                vol = self._erode_labels(vol, self.label_erosion, is_3d)

            if self.label_expansion > 0:
                vol = segmentation.expand_labels(vol, self.label_expansion)

            # Labels the crop cut through, and the mask marking which bands to actually clear. Built
            # once per volume because both steps below need it (see the docstring).
            border_mask, clipped = self._crop_edges(vol, real_border)

            if self.min_cell_size > 0 or self.cell_size_max > 0:
                labels, counts = np.unique(vol[vol > 0], return_counts=True)
                for lb, cnt in zip(labels, counts):
                    if int(lb) in clipped:
                        continue        # measured short by the crop — not a size the run would see
                    if (self.min_cell_size > 0 and cnt < self.min_cell_size) or \
                       (self.cell_size_max > 0 and cnt > self.cell_size_max):
                        vol[vol == lb] = 0

            if self.clear_depth and is_3d:
                # Clear labels touching Z axis borders (first and last Z slice)
                z_axis = label_axes.index('Z') if 'Z' in label_axes else 0
                for face_idx in [0, vol.shape[z_axis] - 1]:
                    face = tuple(face_idx if i == z_axis else slice(None) for i in range(vol.ndim))
                    for lb in np.unique(vol[face]):
                        if lb > 0:
                            vol[vol == lb] = 0

            if self.clear_touching_border:
                if is_3d:
                    # Clear Y/X borders per Z slice; don't clear Z borders
                    for z in range(vol.shape[0]):
                        vol[z] = segmentation.clear_border(vol[z], mask=border_mask)
                else:
                    vol = segmentation.clear_border(vol, mask=border_mask)

            if la_t is not None:
                arr[idx] = vol
            else:
                arr[:] = vol

        return arr

    def halo_labels(self, labels):
        """The halo store for ``labels`` at this run's ``halo_size`` — see the module ``halo_labels``."""
        return halo_labels(labels, self.halo_size, self.halo_whole_cell)

    # The two Y/X faces of each axis, as an index into the LAST two axes of `vol` — so one table
    # serves a 2D [Y,X] mask and a 3D [Z,Y,X] volume (`Ellipsis` absorbs the leading axes).
    _YX_FACES = {'Y': ((0, slice(None)), (-1, slice(None))),
                 'X': ((slice(None), 0), (slice(None), -1))}

    def _crop_edges(self, vol, real_border):
        """`(border_mask, clipped_labels)` for `post_process` — see its docstring.

        `border_mask` is what `clear_border` takes as `mask`: **False marks a band to clear**, i.e. a
        real image edge. `clipped_labels` are the ids touching a non-image edge, whose pixel count the
        crop cut short. `real_border=None` → `(None, set())`, which is `clear_border`'s own default
        (every edge cleared) and no exemptions: exactly the behaviour before this argument existed.
        """
        if real_border is None:
            return None, set()

        border_mask = np.ones(vol.shape[-2:], dtype=bool)
        clipped = set()
        for ax_name, (lo_idx, hi_idx) in self._YX_FACES.items():
            lo_real, hi_real = real_border.get(ax_name, (True, True))
            for is_image_edge, idx in ((lo_real, lo_idx), (hi_real, hi_idx)):
                if is_image_edge:
                    border_mask[idx] = False       # the run would clear here too
                else:
                    face = vol[(Ellipsis,) + idx]
                    clipped.update(int(lb) for lb in np.unique(face) if lb > 0)
        return border_mask, clipped

    def _collect_seam_strips(self, strips, masks, read_yx, write_yx, H, W):
        """Keep this tile's PADDED prediction across each seam it borders, for `_stitch_tile_seams`.

        A seam at `pos` gets a band `[pos - h, pos + h)` with `h = min(overlap, pos, dim - pos)`; the
        tiles either side both read that band (the overlap padding is exactly what makes it theirs
        too), so each has its own prediction of every cell crossing it. The band spans this tile's
        WRITE range on the other axis, which the neighbour across the seam shares on a regular grid.
        Keyed `(axis, pos, other-axis start)`; `'lo'` is the tile before the seam, `'hi'` the one after.

        Copied, not sliced: a view would keep the whole padded tile alive until the frame is done.
        """
        (ry, rx), (wy, wx) = read_yx, write_yx
        rows = slice(wy.start - ry.start, wy.stop - ry.start)
        cols = slice(wx.start - rx.start, wx.stop - rx.start)
        for pos, side in ((wy.start, 'hi'), (wy.stop, 'lo')):
            h = min(self.overlap, pos, H - pos)
            if h > 0:
                band = slice(pos - h - ry.start, pos + h - ry.start)
                strips.setdefault(('Y', pos, wx.start), {})[side] = masks[..., band, cols].copy()
        for pos, side in ((wx.start, 'hi'), (wx.stop, 'lo')):
            h = min(self.overlap, pos, W - pos)
            if h > 0:
                band = slice(pos - h - rx.start, pos + h - rx.start)
                strips.setdefault(('X', pos, wy.start), {})[side] = masks[..., rows, band].copy()

    def _stitch_tile_seams(self, vol, strips):
        """Give a cell cut by a tile seam one id: match the two tiles' predictions of the seam band.

        Each tile writes only its own region, so a cell crossing a seam lands as two ids. Matching
        must compare the two tiles' predictions over the SAME pixels — the band both read (see
        `_collect_seam_strips`). Comparing the written labels instead can never match: two tiles'
        labels never share a pixel, so their IoU is always 0.

        Per band, pairs with IoU >= `label_overlap` are taken greedily by IoU, one-to-one, so one
        cell cannot absorb two. Merges chain through union-find — a cell on a tile corner crosses
        two seams — and every chain takes its smallest id, an id an earlier tile already allocated,
        so no id is invented (the pass ranges stay sufficient for provenance).
        """
        parent = {}

        def find(a):
            while parent.get(a, a) != a:
                a = parent[a]
            return a

        for pair in strips.values():
            if 'lo' not in pair or 'hi' not in pair:
                continue
            iou, labs_lo, labs_hi = self._compute_iou_matrix(pair['lo'], pair['hi'])
            ii, jj = np.nonzero(iou >= self.label_overlap)
            used_lo, used_hi = set(), set()
            for k in np.argsort(-iou[ii, jj], kind='stable'):
                i, j = int(ii[k]), int(jj[k])
                if i in used_lo or j in used_hi:
                    continue
                used_lo.add(i)
                used_hi.add(j)
                a, b = find(int(labs_lo[i])), find(int(labs_hi[j]))
                if a != b:
                    parent[max(a, b)] = min(a, b)

        if not parent:
            return vol
        lut = np.arange(int(vol.max()) + 1, dtype=vol.dtype)
        for lb in parent:
            if lb < lut.size:
                lut[lb] = find(lb)
        return lut[vol]

    def _smooth_labels(self, vol, sigma, is_3d):
        """Round each label's XY outline by `sigma` px, without letting it take a neighbour's pixels.

        Blur the label's binary mask and re-threshold at 0.5 — the standard boundary smoother, and the
        one that gives a σ knob rather than a structuring-element size, so "a tiny bit" is expressible.

        Two constraints make it safe to run on a whole label image rather than one mask:

        * **A label may only occupy pixels that were background or its own.** Otherwise a smoothed
          label bulges into the neighbour it touches and quietly steals area — on a cytoplasmic
          reporter, where cells touch constantly, that is a measurement error rather than a cosmetic
          one. The consequence to accept knowingly: a boundary SHARED by two labels does not move, so
          this rounds the free outline and leaves genuine contacts alone.
        * **The guard reads the ORIGINAL volume**, so no label's result depends on how many were
          processed before it. Deterministic, and independent of label numbering.

        XY only in 3D (`sigma_z = 0`). The wrinkle is in the in-plane outline, and voxels here are ~6x
        anisotropic (2.0 µm z against 0.33 xy), so blurring across z would move an object between
        planes — a much bigger change than the one being asked for.

        A label that would vanish entirely is left as it was: smoothing is cosmetic and must never be
        a size filter (that is `minCellSize`, which is explicit about it).
        """
        if sigma <= 0:
            return vol
        sigma_vec = (0.0, sigma, sigma) if is_3d else (sigma, sigma)
        pad = int(np.ceil(3 * sigma))
        out = vol.copy()
        for lb_idx, sl in enumerate(ndimage.find_objects(vol)):
            if sl is None:
                continue
            lb = lb_idx + 1
            grown = tuple(slice(max(0, s.start - pad), min(dim, s.stop + pad))
                          for s, dim in zip(sl, vol.shape))
            sub = vol[grown]
            mask = (sub == lb)
            new = ndimage.gaussian_filter(mask.astype(np.float32), sigma_vec) > 0.5
            new &= (sub == 0) | mask          # background or self, never a neighbour
            if not new.any():
                continue
            out_sub = out[grown]
            out_sub[mask & ~new] = 0          # pixels the label gave up
            out_sub[new & (sub == 0)] = lb    # pixels it gained, from background only
        return out

    def _erode_labels(self, vol, amount, is_3d):
        """Erode each label independently by `amount` pixels."""
        from skimage.morphology import disk, ball
        struct = ball(amount) if is_3d else disk(amount)
        out = np.zeros_like(vol)
        for lb in np.unique(vol[vol > 0]):
            eroded = ndimage.binary_erosion(vol == lb, struct)
            out[eroded] = lb
        return out

    # ── Nucleus-cytoplasm matching ────────────────────────────────────────────

    def _match_nuc_cyto(self, cyto, nuc, la_t, T):
        """Re-assign nuc label IDs to match cyto IDs, per timepoint, by `match_nuclei_to_cells`: each
        nucleus goes to the cell holding most of it when at least `match_threshold` of it lies there, one
        per cell. The gate is the nucleus's own coverage, not IoU: a HeLa nucleus is ~15% of its cell,
        and a 0.3 IoU gate dropped almost every one, silently.

        Tallies the match on `self._nuc_match` (when the run set it up), for the `seg.nuclei_*`
        findings: cells seen BEFORE `removeUnmatched`, cells matched, and each pair's nucleus/cell
        area ratio (nuclei as large as their cells mean swapped channels)."""
        cyto_out = cyto.copy()
        nuc_out = np.zeros_like(nuc)
        tally = getattr(self, '_nuc_match', None)

        for t in range(T):
            if la_t is not None:
                idx = tuple(t if i == la_t else slice(None) for i in range(cyto.ndim))
                c_vol = cyto[idx]
                n_vol = nuc[idx]
            else:
                c_vol = cyto
                n_vol = nuc

            inter, counts_c, counts_n, labels_c, labels_n = overlap_counts(c_vol, n_vol)
            ii, jj = np.nonzero(inter)
            pairs = match_nuclei_to_cells(ii, jj, inter[ii, jj], counts_n[jj], self.match_threshold)
            new_nuc = np.zeros_like(n_vol)
            matched = set()
            for ci, ni in pairs:
                lc = labels_c[ci]
                new_nuc[n_vol == labels_n[ni]] = lc
                matched.add(lc)
                if tally is not None:
                    tally['ratios'].append(float(counts_n[ni]) / float(counts_c[ci]))
            if tally is not None:
                tally['cells'] += len(labels_c)
                tally['matched'] += len(pairs)

            if la_t is not None:
                nuc_out[idx] = new_nuc
                if self.remove_unmatched:
                    c_copy = cyto_out[idx].copy()
                    for lc in labels_c:
                        if lc not in matched:
                            c_copy[c_copy == lc] = 0
                    cyto_out[idx] = c_copy
            else:
                nuc_out[:] = new_nuc
                if self.remove_unmatched:
                    for lc in labels_c:
                        if lc not in matched:
                            cyto_out[cyto_out == lc] = 0

        return cyto_out, nuc_out

    # ── Skipping the padding a drift correction added ─────────────────────────
    #
    # A drift-corrected canvas holds each frame at its own offset and zeroes the rest: 3-56% of the
    # z planes across the movies on this machine, 8 valid planes in an 18-plane canvas at worst. The
    # whole z-stack goes to cellpose in ONE call (it stitches across z internally), so those planes
    # cost real GPU time and produce nothing.
    #
    # Safe because a valid box is a CONTIGUOUS [start, stop) by construction, so restricting z to it
    # can only drop LEADING/TRAILING planes. Interior planes inside the span are kept, and the
    # dropped ones are all-zero, so they yield no labels for `stitch_threshold` to link across —
    # the stitching semantics inside the span are unchanged rather than merely assumed to be.
    #
    # Deliberately NOT a crop: the output store keeps its full shape and the skipped planes stay
    # zero. Each frame sits at its own offset because the correction aligned them in a shared
    # canvas; cropping per frame would put them back out of register.
    #
    # The skip is a property of the BASE, not of any one algorithm: `predict_from_zarr` narrows what
    # it hands `predict_slice` and puts the labels back at the offset, so every subclass gets it by
    # implementing nothing. What a subclass must be able to rely on is that EVERY array it is handed
    # for one timepoint — the tile and, when `TEMPORAL_RADIUS > 0`, the temporal window — is narrowed
    # to the same span. It was not: the window was read from the full store and came back full depth
    # while the tile was narrowed, which broke coastal on any drift-corrected 3D image.
    @staticmethod
    def _narrow_axis(arr, axis, lo, hi):
        """`arr` restricted to `[lo, hi)` along `axis` — for an array already in RAM.

        The window frames are narrowed by `_extract_tile`'s `z_idx=`/`z=` instead, which is the same
        restriction pushed into the store index so the padded planes are never read at all. That is
        only possible where the read has not happened yet, which is why there are two spellings.
        """
        if (lo, hi) == (0, arr.shape[axis]):
            return arr
        return arr[tuple(slice(lo, hi) if i == axis else slice(None) for i in range(arr.ndim))]

    @staticmethod
    def _narrow_z(arr, axis, z0, z1):
        """`arr` restricted to z planes `[z0, z1)`. The z spelling of `_narrow_axis`."""
        return SegmentationUtils._narrow_axis(arr, axis, z0, z1)

    @staticmethod
    def _valid_span(box, axis, n, min_span=2):
        """`(lo, hi)` of `axis` to segment for one timepoint, given that frame's valid `box`.

        The axis-generic form of `_valid_z_span` — the rule is a property of the BOX, not of z, and a
        drift correction pads XY exactly as it pads Z. How much that matters is per-image and worth
        measuring rather than assuming: on a 5.8 px-drift movie the XY padding is 0.4% and not worth
        the read, while on a 139.9 px-drift one the canvas is 605x617 around a 512x512 frame and 30%
        of every cellpose pass is padding (zolIMa/Dml3RG and WIaUjL/p6t4mC respectively, measured).

        See `_valid_z_span` for the safety argument, which is the same on every axis: a valid box is
        a contiguous [start, stop), so narrowing can only drop LEADING/TRAILING slices, and those are
        all-zero. Every ambiguous case widens rather than narrows.
        """
        if not box or n <= 0:
            return 0, n
        rng = box.get(axis)
        if not rng:
            return 0, n
        lo, hi = int(rng[0]), int(rng[1])
        lo, hi = max(0, lo), min(int(n), hi)
        if hi - lo < max(1, min_span) or (lo == 0 and hi == n):
            return 0, n
        return lo, hi

    @staticmethod
    def _valid_z_span(box, n_z, min_span=2):
        """`(z0, z1)` of z to segment for one timepoint, given that frame's valid `box`.

        Returns the whole stack whenever there is nothing trustworthy to narrow to — no box, no Z in
        it, a degenerate range, or a span so thin that segmenting it is not meaningfully 3D. Doing
        MORE work is always the safe direction here: the cost of a wrong narrow span is missing
        cells, and the cost of a wrong wide one is the status quo.

        The thin-span branch is a **safety net, not a live path**: drift places each frame whole, so
        a real box is always the SOURCE depth (8, 13 or 31 planes across the stores on this machine
        — never below 2). Measured 2026-08-12; the invariant behind it is pinned by
        `test_drift_geometry.py::test_every_frames_z_span_is_the_source_depth`, so if a future
        producer starts emitting thin boxes that test fails rather than this guard quietly
        switching the skip off.

        Kept as the named z spelling — it carries the z-specific rationale above, and it is what the
        `_valid_z_span` tests address. The rule itself lives in `_valid_span`.
        """
        return SegmentationUtils._valid_span(box, 'Z', n_z, min_span=min_span)

    def _compute_iou_matrix(self, a, b):
        """IoU matrix between all pairs of non-zero labels in a and b, from `overlap_counts`
        (one histogram, O(pixels)). Used by the tile-seam join. `IouMatrixOracleTest` pins it
        against the pairwise form."""
        inter, counts_a, counts_b, labels_a, labels_b = overlap_counts(a, b)
        iou_mat = np.zeros(inter.shape, dtype=np.float32)
        ii, jj = np.nonzero(inter)
        overlap = inter[ii, jj]
        iou_mat[ii, jj] = overlap / (counts_a[ii] + counts_b[jj] - overlap)
        return iou_mat, labels_a, labels_b

    # ── Zarr output ───────────────────────────────────────────────────────────

    def _open_label_store(self, out_path, label_shape, label_axes, nscales):
        """Create the label multiscales group + an EMPTY level-0 array on disk, streamed one frame
        at a time by predict_from_zarr. Returns ``(group, level0, chunks)``.

        Delegates to `zarr_utils.open_multiscales_for_writing` — the ONE streaming writer every
        other task (drift/AF/smooth/bin/dtype/tProject/zProject/crop/resampleZ/segment.correct/
        segment.ridges/segment.branching) already uses. This used to be a hand-rolled twin that
        called `multiscales_metadata` directly, and it had already drifted: no `unit_for_axis`,
        so every cellpose/coastal label store shipped scale numbers with no physical unit stamped
        on any axis (a viewer reading `.zattrs` saw `scale: [1.0, …, 0.596, 0.596]` and no way to
        know what the numbers meant). Collapsing to one call fixes that and pins format inheritance
        + label chunker + label codec at one site — the same "one canonical helper per job"
        discipline that `staged_store`, `store_compressor` and `carry_valid_box` already follow.

        ``out_path`` is a STAGING path handed over by ``zarr_utils.staged_store`` — never the final
        store path. Nothing is cleared here: the staging path is guaranteed absent on entry, and
        clearing the final path is exactly the truncation that staging exists to prevent.
        """
        return zarr_utils.open_multiscales_for_writing(
            out_path, tuple(label_shape), self.LABEL_DTYPE, self.dim_utils,
            axes=label_axes,
            nscales=nscales,
            kind='labels',
            reference_zarr=self.params.get('imPath'),
        )

    def _finalize_label_pyramid(self, g, level0, label_axes, nscales, chunks):
        """Build downsampled label pyramid levels from the on-disk level 0 (bounded per timepoint)."""
        zarr_utils.write_label_pyramid(g, level0, label_axes, nscales, chunks)
