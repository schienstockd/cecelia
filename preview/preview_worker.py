"""Resident preview worker — runs a task's real compute over one visible region, on demand.

A runtime process, like `napari/napari_bridge.py` and `mcp/` (not part of the `cecelia` IO library).
It exists for one measured reason: the fixed cost of a Python process that can segment is **17.7 s**
(11.7 s `import cecelia.utils` + 5.7 s `import cellpose` + 0.2 s model construction; cellpose 4's
cpsam is a 1.2 GB ViT-L, so construction is ~2 s rather than 0.2 s), which is fatal
per preview and irrelevant once. Staying resident pays it at toggle-on. Model construction is cheap
enough that warm *models* are a minor bonus, not the point — see
docs/todo/TASK_PREVIEW_PLAN.md (Decision 8).

What it does NOT do:

* **No second cellpose implementation.** It calls `CellposeUtils.predict_slice`, the same method the
  full run uses, so a preview cannot drift from the thing it is previewing.
* **No 3D.** One z-plane, always. A visible z-stack is many times the cost of a plane and that is
  not a preview. In 3D display mode it previews the current plane and reports `fallback2d` so the
  caller can say so. (Under cellpose 3 there was also no shortcut, because cyto* rescaled to a
  canonical diameter and cost tracked CELLS rather than pixels. **Cellpose 4 is the opposite** —
  cpsam runs fixed 256 px tiles, so cost tracks PIXELS and is linear in region area: measured
  0.28 s / 1.03 s / 4.14 s for 256² / 512² / 1024² on an RTX 2000 Ada, ~1.5 GiB peak VRAM. A
  downsampled preview would now be cheaper, which makes it a real option rather than a dead end —
  but it would no longer be "the same compute as the run", so it is not taken here.)
* **Scratch labels store on disk, no image blocks over the wire.** The mask is written to
  `{task_dir}/labels/{value_name}__preview.ome.zarr` and the reply carries `path`/`valueName`
  rather than an inline block. The browser then fetches it through the same
  `/api/viewer/slab?labels=<vn>&preview=1` route as a finished mask — one reader, one geometry,
  one texture path. This overrides an earlier napari-era design that RETURNED the block inline
  (`cecelia.utils.block_transfer`) to avoid staging in the project tree; that reasoning stopped
  applying when the browser viewer became the sole preview surface, and the block-over-WS path
  needed its own decode + texture upload rather than riding the labels slab.

  Debris is bounded: the previous preview's store is wiped at the start of each request, a
  `cleanup` message clears every `*__preview.ome.zarr` under a task_dir, and an `atexit` handler
  sweeps the last-known task dirs when the worker itself exits.

  AF preview follows the same pattern with per-channel image stores at
  `{task_dir}/{value_name}__preview_af_ch{N}.ome.zarr` and the reply carries `previewImages`; the
  browser swaps each corrected channel's slab URL onto the scratch store
  (`/api/viewer/slab?preview_af=1&sourceChannel=N`). Flow planes stay off disk — PNG bytes,
  viewer-agnostic — because they are canvas plots, not layers.

Protocol: one JSON message per connection, same shape as the napari bridge.
    {"type": "ping"}     -> {"type": "ok", "protocol": PROTOCOL, "env": ENV_NAME}
    {"type": "preview", ...} -> {"type": "ok",
                                 "layers"       : [{kind, name, valueName, path, shape, axes}, …]?,
                                 "previewImages": [{sourceChannel, name, valueName, path,
                                                     shape, axes}, …]?,
                                 "region": …, "fallback2d": bool, plus per-task fields}
    {"type": "cleanup", "taskDir": "..."} -> {"type": "ok"}   removes every scratch preview store
                                                             (labels AND AF images) keyed on
                                                             {task_dir}
    {"type": "render", "params": {...}} -> {"type": "ok", "paths": [...]}   stills on the viewer's
                                                             shader — `render_animation_run`'s
                                                             params with `outPaths`, one PNG per state

Stills ride here rather than in a worker of their own because this process already has the lifecycle
a resident one needs (docs/todo/STILLS_WORKER_PLAN.md): a fresh renderer per still pays ~1.9 s of
start-up for a frame that takes milliseconds. Requests run off the event loop, renders and previews
under separate locks, so a card sheet does not wait behind a cellpose preview; `ping` takes neither.

`PROTOCOL` exists because a running worker is ADOPTED, not relaunched, when the backend restarts — that
is deliberate (a warm worker survives a Revise restart, which is most of its value) but it means stale
worker code otherwise outlives every restart. It presented as a bare "Preview failed": a worker from
before the AF backend existed ignored `funName`, fell through to the segmentation path, and raised
"no models in preview params". Bump this whenever the reply shape or the backend set changes.
"""
import asyncio
import atexit
import base64
import glob
import itertools
import json
import os
import shutil
import threading
import traceback

import numpy as np
import zarr

import cecelia.utils.correction_utils as correction_utils
import cecelia.utils.label_compare as label_compare
import cecelia.utils.smooth_utils as smooth_utils
import cecelia.utils.ome_xml_utils as ome_xml_utils
import cecelia.utils.slice_utils as slice_utils
import cecelia.utils.zarr_utils as zarr_utils
import cecelia.utils.script_utils as script_utils
from cecelia.utils import lifeline, loopback
from cecelia.utils.dim_utils import DimUtils

#: Task dirs we have staged preview stores into this session, for `atexit` cleanup and for the
#: `cleanup` message. Best-effort: adds are cheap and a torn-down worker cannot rely on `finally`.
_PREVIEW_TASK_DIRS: set = set()

#: Suffix used for every preview labels store. Keyed off the value_name so a preview for `smoothed`
#: doesn't tread on a preview for `default`, and so `_sweep_preview_labels` can wipe every preview
#: in a task dir with one glob whatever the value_name was.
_PREVIEW_LABEL_SUFFIX = '__preview.ome.zarr'

#: Suffix stem for AF preview image stores. Per-channel — every corrected channel writes its own store,
#: keyed off the value_name AND the source channel index (`{vn}__preview_af_ch{N}.ome.zarr`) so the
#: browser can swap ONE channel's slab URL onto the scratch store while the others keep reading the
#: source. Same glob idiom as the labels sweep — `_sweep_preview_af` wipes them all.
_PREVIEW_AF_STEM = '__preview_af_ch'
_PREVIEW_AF_SUFFIX = '.ome.zarr'

# `cellpose_utils` is imported LAZILY, by the cellpose backend only — see `_cellpose_imports`. It pulls
# in cellpose and torch (3.1 s of the worker's import cost, measured warm), and AF correction needs
# neither: `af_correct_frame` is numpy. The worker was built for segmentation and grew a second backend,
# so the import stayed at module level and every backend paid for every other backend's dependencies.

# Timepoints read for the whole-image normalisation statistic. Measured on `EaMaVq` (201 frames,
# single-level): exact = 30.6 s, 20 frames = 3.3 s, and the resulting mask counts were IDENTICAL at
# every budget down to 2 frames (the window itself moves ~3% at 20, ~35% at 2). 20 keeps the statistic
# stable and the wait short. Runs stay EXACT — see `_compute_norm_params(max_frames=…)`.
NORM_FRAMES = 20

#: `(z, xy)` stride for the correction's global values. A full pass over a 181-frame movie costs tens of
#: seconds; at (2, 4) the same derivation gives byte-identical background levels on real data. Safe
#: because every value is an interior histogram threshold and the channel has a background population to
#: find it in — the one assumption, spelled out on `correction_utils.af_weight_stats`. Unlike the true
#: max of the percentile window this all replaced, which is biased low by construction and so could
#: never be made cheap. Runs stay exact: they pass no stride.
AF_PREVIEW_STRIDE = (2, 4)


def _preview_timepoints(dim_utils, max_frames=NORM_FRAMES):
    """At most `max_frames` timepoints, evenly strided — or None for "read them all".

    The AF analogue of `SegmentationUtils._time_steps`: same ceil-stride policy and the same
    `NORM_FRAMES` budget, expressed as the index list `af_weight_stats` takes rather than the `steps`
    dict `channel_histograms` takes. Two spellings because the two APIs differ, one policy.

    The AF path had NO time budget while the cellpose path had had one all along, which is most of why
    a first AF preview felt broken and a first cellpose preview did not. Measured on
    `zolIMa/2h06xA` (181 x 4 x 31 x 1024 x 1024), on top of `AF_PREVIEW_STRIDE`:

        all 181 frames  26.6 s      backgrounds {1: 24, 2: 20, 3: 31}
        20 frames        2.9 s      IDENTICAL
        10 frames        1.4 s      IDENTICAL
        5 frames         0.7 s      IDENTICAL

    Byte-identical for the same reason the spatial stride is: every value is an interior histogram
    threshold, and subsampling does not move one as long as the channel still has a background
    population to find it in. Runs stay EXACT — they pass no budget, as they pass no stride.
    """
    if not dim_utils.is_timeseries():
        return None
    total = int(dim_utils.dim_val('T'))
    if not max_frames or max_frames < 1 or total <= max_frames:
        return None
    stride = -(-total // max_frames)                  # ceil → at most max_frames frames
    return list(range(0, total, stride))


_CELLPOSE = None


def _cellpose_imports():
    """The segmentation stack, imported on first use and remembered.

    Deferred because it costs 3.1 s of cellpose + torch (measured warm) that an AF-only session never
    needs — and a resident worker pays its imports where the user is waiting, at toggle-on. Both callers
    are already cellpose-only paths, so no AF request can reach this.

    Cheap to keep resident once loaded, which is the whole premise of this process; the point is only
    that it is not loaded for a task that has no use for it.
    """
    global _CELLPOSE
    if _CELLPOSE is None:
        from cecelia.utils.cellpose_utils import CellposeUtils
        from cecelia.utils.segmentation_utils import count_labels
        _CELLPOSE = (CellposeUtils, count_labels)
    return _CELLPOSE

#: Reply-shape + backend-set version. The backend refuses to adopt a worker that doesn't match and
#: relaunches instead — see `_ensure_preview!`. 1: single `mask` field, cellpose only.
#: 2: `layers` list with per-layer kind, cellpose + AF correction.
#: 3: layers carry `source`, the viewer layer they derive from, so the bridge can mirror its colormap.
#:    Bumped even though the bridge falls back gracefully: an adopted protocol-2 worker would omit it
#:    and quietly render every corrected channel grey, which reads as "the fix didn't work".
#: 4: AF correction is the power weight, not a ratio. `derived` carries `background` /
#:    `competingBackgrounds` / `saturatedFrac` / `exponent` where it carried `ceiling` / `background` /
#:    `afBackground`. This bump is the load-bearing kind: an adopted protocol-3 worker still has the old
#:    `af_correct_frame`, so it would keep serving RATIO previews — hollowed-out overlapping cells and
#:    all — against a backend that believes it is showing the new method. Silently, and the preview's
#:    entire purpose is to agree with the run.
#: 5: two fixes, one of which has no shape at all. (a) `af_channel_indices` had moved to `script_utils`
#:    and the call here still used the old name, so every AF preview died on `AttributeError` — a fix
#:    INSIDE the worker is exactly the case adoption gets wrong and nothing else can catch, so it earns
#:    a bump on its own; see `PREVIEW_PROTOCOL` in `app/src/preview.jl` for the behavioural rule.
#:    (b) the REQUEST now carries `channelNames` from `ccid.json`, the only authoritative copy — an
#:    adopted protocol-4 worker ignores the field and falls back to the store's stale OME-XML, which
#:    renders every corrected channel grey.
#:
#: 6: `segment.coastal` is a backend. Squarely the "answers differently" case the rule is about: an
#:    adopted protocol-5 worker has no coastal entry, so it raises "no preview backend for
#:    'segment.coastal'" — and the user would see a preview toggle that never works, on a fresh
#:    checkout, with nothing in the log pointing at an old process.
#:
#: 7: `opticalFlow.inspect` is a backend. It answers with `planes` (PNGs) instead of `layers`, so an
#:    adopted protocol-6 worker returns "no preview backend for 'opticalFlow.inspect'" and the flow
#:    panel is permanently empty with nothing in the log naming the stale process.
#:
#: NOT bumped for the AF cold-start work (per-channel background cache, `_preview_timepoints`, lazy
#: cellpose import), and that restraint is the rule working rather than an oversight. The rule is
#: "bump when an adopted older peer would ANSWER differently" — an old worker here answers the same
#: backgrounds (measured byte-identical) and the same reply shape, just slower. Bumping anyway would
#: cost every user a fresh 18 s of imports to fix nothing, which is precisely the adoption this
#: version exists to allow. A version that moves on every commit is a version nobody can reason about.
#: 8: the flow planes are COLOUR-mapped (`params.colormap`, viridis by default). Bumped by the same
#:    rule the AF work was not: an adopted protocol-7 worker ignores the parameter and answers grey
#:    PNGs, which reads as "the colormap setting does nothing" with no error anywhere.
#: 9: `opticalFlow.inspect` is pre-training only — no model, no probability plane. An adopted
#:    protocol-8 worker would still emit `probability` for a request that no longer asks for one.
#: 10: two new backends — `opticalFlow.probability` (the model's prob map, post-training) and
#:    `segment.coastalMeasure` (the composite the Segment page actually runs). Backend-set changes
#:    need the bump for the reason the header gives: an adopted older worker ignores what it has
#:    never heard of and fails with "no preview backend", which reads as a broken button rather than
#:    a stale process.
#:
#: NOT bumped for the flow-inspect region crop or the websocket frame cap below. The crop lives
#: entirely in the REQUEST (`api/src/optical_flow_api.jl` sends narrower bounds); a worker of any
#: version answers whatever region it is handed, so an adopted protocol-10 worker answers identically.
#: The cap is on messages the worker RECEIVES, and requests are a few hundred bytes.
#: 12: the bleedthrough estimator is chosen per combination by `exclusive` (different cell types →
#:     the TLS slope; possibly co-labelled → the envelope floor). Load-bearing again: an adopted
#:     protocol-11 worker always uses the envelope, which on a mutually-exclusive pair derives ~5x too
#:     small a coefficient — so it would preview a correction that visibly leaves the overspill in,
#:     against a backend that believes it is showing the new one.
#: 11: AF correction unmixes BLEEDTHROUGH before the dominance weight
#:     (`correction_utils.af_bleedthrough_alphas`). The load-bearing kind of bump, the same case as 4:
#:     an adopted protocol-10 worker still has the old one-mechanism `af_correct_frame`, so it would
#:     keep serving previews in which a leaked channel erases the target it leaked into — silently,
#:     against a backend that believes it is showing the new method, for a preview whose entire purpose
#:     is to agree with the run. Its `derived` readout would also lack `bleedthrough`.
#: 13: reply shape changed for LABELS previews — layers carry `valueName`/`path` instead of an
#:     inline `block`. The API returns a preview slab URL and the browser fetches the mask through
#:     `/api/viewer/slab?labels=<vn>&preview=1`; an adopted protocol-12 worker would still send the
#:     block and the browser would see nothing. AF is now `NotImplementedError` here (deferred to
#:     P7.1) — an old worker still segments channels the client cannot render.
#: 14: AF preview writes ONE image store per corrected channel and the reply carries
#:     `previewImages` (`sourceChannel`, `valueName`, `path`, `axes`, `shape`) instead of the
#:     `NotImplementedError`. The browser fetches each corrected channel through
#:     `/api/viewer/slab?preview_af=1&sourceChannel=N` in place of the source channel — same reader,
#:     same texture upload as a normal image slab. An adopted protocol-13 worker would still 501 on
#:     AF, so the browser AF toggle would keep looking broken against a backend that believes it works.
#: 15: `segment.ridges` (skimage meijering/sato/frangi + threshold + CC) enters the previewable set.
#:     Same reply shape as `segment.cellpose` — one `labels` layer on disk via `_stage_labels_store`.
#:     A protocol-14 worker responds "no preview backend for 'segment.ridges'", which reads to a user
#:     as the button being dead on the Ridges page.
#: 16: a `render` command — stills on the shared shader. A protocol-15 worker answers "unknown
#:     command: 'render'", which reads as a card that never renders; the backend's fallback (the
#:     one-off renderer) would hide that, so the bump is what replaces the stale worker.
#: 17: `cleanupImages.smooth` enters the previewable set (`_preview_smooth`, the run's compute via
#:     `smooth_utils`). A protocol-16 worker answers "no preview backend", i.e. a dead button.
#: 18: the ping names the pixi env this worker runs in (`env`, from `CECELIA_PY_ENV`), because a
#:     cellpose 3 model is now previewed in the `cellpose-v3` env and adoption has to match the env to
#:     the model (#1555). Also a fix inside the worker: cellpose 4 refuses a model name it does not know
#:     instead of loading `cpsam_v2` under it.
#: 19: the socket needs the API token (`_authorized`). A protocol-18 worker answers any account on
#:     the machine — run compute over your files and hand back the result — so it must be replaced.
#: 20: AF combinations take `afChannels` — autofluorescence-only references that zero the target where
#:     they are bright (`correction_utils.af_correct_frame` step (c)). A protocol-19 worker ignores the
#:     key, so it would preview the old brightness contest and leave the AF in, against a run that
#:     removes it.
#: 21: the AF-reference mask takes the measured leak INTO the reference out before thresholding
#:     (`correction_utils.af_reference_field`). A protocol-20 worker hollows bright target cells.
#: 22: new backend `segment.ridgesMeasure` (the ridges composite); a protocol-21 worker answers
#:     "no preview backend" for it.
#: 23: new backend `editImages.splitTissues` — the WHOLE image, whatever the view, since tissues are
#:     found slide-wide; the reply names what it counted (`countNoun`). A protocol-22 worker answers
#:     "no preview backend" for it.
#: 24: new backend `spatialAnalysis.regionEdge` — the shape the run measures from, whole image, one
#:     colour per piece. A protocol-23 worker answers "no preview backend" for it.
#: 25: `compare` on a segmentation preview — several models on one region (`_labels_reply`). A
#:     protocol-24 worker ignores it: no outlines come back, and every compared model overwrites the
#:     form's own mask on screen.
#: 26: the smoothing preview takes the gate's noise from the data area and scales the flow guide, as the
#:     run does. A protocol-25 worker would show the old smoothing.
#: 27: AF correction samples bleedthrough over the whole frame (`correction_utils.af_weight_stats`). An older
#:     worker previews a different correction from the one the run writes.
#: 28: AF correction handles floating-point images and leaves the empty part of an AF reference out of its
#:     threshold. A protocol-27 worker previews a different correction from the one the run writes.
PROTOCOL = 28

#: Named in the error a channel NAME raises, so the message points at the Julia function that should
#: have resolved it — see `script_utils.channel_indices`.
_AF_TRANSLATOR = 'af_combinations_for_python (af_correct.jl)'
_CELLPOSE_TRANSLATOR = 'cellpose_models_for_python (cellpose.jl)'

HOST = "127.0.0.1"
#: `CECELIA_PREVIEW_PORT` (the backend pins it), else this user's port slot — so a standalone
#: `pixi run preview` binds the port this user's backend probes, not slot 0's (another user's).
PORT = loopback.service_port("preview")
#: The pixi env this worker was launched in (`preview_env_name`, app/src/preview.jl), echoed in the ping.
ENV_NAME = os.environ.get("CECELIA_PY_ENV", "default")

# Frame cap, set explicitly on both resident-Python legs rather than left implicit — same number and
# same reason as `WS_MAX_SIZE` in napari_bridge.py and `WS_MAX_FRAME_SIZE` in app/src/utils.jl, which
# is where the measurement and the failure mode are written down. Only inbound requests pass through
# this one (they are tiny); it is here so the two workers cannot disagree about the number.
WS_MAX_SIZE = 64 * 1024 * 1024

_AXES = ("X", "Y", "Z", "T")


class PreviewState:
    """Everything worth keeping between previews. Opening the image and reading its OME-XML is the
    other per-invocation cost a resident process removes."""

    def __init__(self):
        self._images = {}        # im_path → (zarr levels, dim_utils, the OME-XML it was built from)
        self._model_cache = {}   # shared with each CellposeUtils instance (see `segmenter`)
        self._norm = {}          # (im_path, channels, normalise) → cellpose norm params
        self._af = {}            # (im_path, channel, method) → per-channel AF stats
        self._af_alpha = {}      # (im_path, src, dst, method) → bleedthrough coefficient (0.0 = none)
        self._af_mask = {}       # (im_path, ref, sources) → (per-scale levels, {source: leak alpha})
        self._compare_ref = (None, None)   # (comparison id, mask) of the form's model — see `_labels_reply`
        self._smooth = {}        # (im_path, channels, spatial params, stat, frames) → (gain, gate sigma, flow scale)

    def image(self, im_path):
        """The image as plain ZARR levels, plus its `DimUtils`.

        Not dask: every reader here works a frame or a plane at a time, and a dask slice rebuilds and
        executes a graph per read — measured at **9.3x** on AF's per-frame derivation
        (`af_correct_image` 278.7 s → 30.1 s) and **12x** on a 17-frame temporal window (1.276 s →
        0.106 s on `zolIMa/VJy1Nx`, 512 px crop). Cellpose's whole-image normalisation streams too:
        `channel_histograms` reads one plane at a time (docs/todo/DASK_NARROW_PLAN.md Decision 7)."""
        # Asked every time, parsed only after a rewrite: `parse_meta` returns the same object until the
        # file changes. The metadata editor corrects a pixel size in place, and every µm size below
        # (diameters, filters) is read through `dim_utils`.
        meta = ome_xml_utils.parse_meta(im_path)
        held = self._images.get(im_path)
        if held is None or held[2] is not meta:
            levels = held[0] if held else zarr_utils.open_as_zarr(im_path)[0]
            dim_utils = DimUtils(meta, use_channel_axis=True)
            dim_utils.calc_image_dimensions(levels[0].shape, axes=zarr_utils.read_axes(im_path))
            self._images[im_path] = held = (levels, dim_utils, meta)
            # what was derived at the old pixel size goes with it (AF mask levels, for one)
            for cache in (self._norm, self._af, self._af_alpha, self._af_mask, self._smooth):
                for key in [k for k in cache if k[0] == im_path]:
                    del cache[key]
        return held[:2]

    def segmenter(self, params, dim_utils):
        """A fresh `CellposeUtils` per preview — params change every time, and that is the point —
        but carrying the loaded-model dict across, so switching a threshold doesn't reload a model."""
        CellposeUtils, _ = _cellpose_imports()
        seg = CellposeUtils(params, dim_utils)
        seg._model_cache = self._model_cache
        return seg

    def norm_params(self, seg, levels, im_path, model_params, t=0):
        """Whole-image percentile ranges, cached — **the** thing that makes a second preview fast.

        Measured on `EaMaVq` (201 × 20 × 544 × 548): `_compute_norm_params` takes **24 s**, because
        scale-to-whole is global by definition and it streams a histogram over the entire level. That
        dwarfs the ~0.5 s of inference it feeds, so paying it per preview would make the tuning loop
        pointless.

        It only depends on the image, the channels read, and the `normalise` percentile — none of
        which are what you tune. Diameter, thresholds, filters and `stitchThreshold` all reuse it, so
        the first preview on an image is slow and every subsequent one is not. Changing a channel or
        the percentile correctly misses the cache."""
        if not seg.normalise_to_whole:
            # Each frame on its own, as the run does it: over the WHOLE frame at timepoint `t`, not
            # the visible crop. The lowest-res level keeps that cheap; percentiles barely move with
            # resolution. Not cached: it changes with `t`, and one small frame is fast.
            order = [ax for ax in seg.dim_utils.im_dim_order if ax != 'T']
            if 'C' not in order:
                return None
            frame = zarr_utils.read_timepoint(levels[-1], seg.dim_utils, t, drop_time=True)
            return seg._frame_norm_params(frame, order.index('C'), model_params)
        key = (im_path,
               tuple(sorted(script_utils.channel_indices(
                   model_params.get("cellChannels"), "cellChannels", _CELLPOSE_TRANSLATOR))),
               tuple(sorted(script_utils.channel_indices(
                   model_params.get("nucChannels"), "nucChannels", _CELLPOSE_TRANSLATOR))),
               model_params.get("normalise"))
        if key not in self._norm:
            self._norm[key] = seg._compute_norm_params(
                levels, model_params, max_frames=NORM_FRAMES)
        return self._norm[key]

    def af_stats(self, im_path, levels, dim_utils, channel_idx, competing_channels, method,
                 exclusive=True, af_channels=(), af_sources=()):
        """The correction's global values — one background level per participating channel — cached.

        The AF analogue of `norm_params`, and the same bargain: deriving these costs a pass over the
        movie, against **5-7 ms** to correct one visible plane with them. So the first preview of an
        image is slow and every one after it is instant.

        CACHED PER CHANNEL, not per combination. A background level depends on the image, the channel
        and the method — plus the two preview-only budgets below, which are module CONSTANTS and so are
        deliberately absent from the key. Make either one a parameter and it has to join the key, or a
        preview will keep serving values derived at the old budget. Keying the
        whole `AfWeightStats` by `(target, competitors)` therefore re-derived the SAME numbers once per
        combination: a three-channel AF setup asks for {1,2,3} three times over (target 1 vs 2,3; target
        2 vs 1,3; target 3 vs 1,2), and paid a full pass each time. Measured on `zolIMa/2h06xA`, one
        pass 26.9 s → **80.7 s** for the preview the user actually configured.

        So the cache holds one entry per channel and the stats are assembled from it; only genuinely
        missing channels are derived, in a single pass over their union. The second and third
        combinations of that setup now cost nothing.

        `AF_PREVIEW_STRIDE` and `_preview_timepoints` are the two concessions to the cold start, and both
        are safe because every value here is an interior threshold over a histogram, which subsampling
        does not move. (It was safe before for a more delicate reason — the ceiling was a
        COUNT-thresholded max rather than a true max — and that reason is gone along with the ceiling.)
        """
        competing = script_utils.channel_indices(
            competing_channels, f'competingChannels for channel {channel_idx}', _AF_TRANSLATOR)
        channels = script_utils.channel_indices(
            [channel_idx], 'the target channel', _AF_TRANSLATOR) + competing

        uniq = list(dict.fromkeys(channels))
        # only this combination's target and competitors: an AF channel of THIS combination is not in
        # `competing`, and one that competes elsewhere is fitted there — as the run does
        wanted_pairs = [(s, d) for s in uniq for d in uniq if s != d]
        missing_ch = [ch for ch in uniq if (im_path, ch, method) not in self._af]
        # keyed by the ESTIMATOR too: `exclusive` picks between the TLS slope and the envelope floor,
        # which differ ~5x on real data, so a cached value from the other mode is a different number
        def _mode(dst):
            return bool(exclusive) if dst == int(channel_idx) else True
        missing_pairs = [p for p in wanted_pairs
                         if (im_path, p[0], p[1], method, _mode(p[1])) not in self._af_alpha]
        # A bleedthrough coefficient belongs to an ordered PAIR, so it gets its own cache rather than
        # being squeezed into the per-channel one — and it is derived pair-by-pair
        # (`af_bleedthrough_alphas` loops over pairs independently), so deriving it over a SUBSET of the
        # channels gives the same number as over all of them. That is what keeps the two caches
        # composable: a third combination naming an already-seen pair pays nothing.
        needed = list(dict.fromkeys(missing_ch + [c for p in missing_pairs for c in p]))
        if needed:
            # one pass over the union of what is not yet known, never per combination
            derived = correction_utils.af_weight_stats(
                self.image(im_path)[0][0], dim_utils, needed,
                background_method=method, spatial_stride=AF_PREVIEW_STRIDE,
                timepoints=_preview_timepoints(dim_utils),
                exclusive={int(channel_idx): bool(exclusive)})
            for ch in needed:
                # nbins and exponent are image-wide rather than per-channel, but they are two ints and
                # carrying them here keeps this to ONE cache — a second one keyed by image would have to
                # be invalidated in step with this, for nothing
                self._af[(im_path, ch, method)] = (
                    derived.backgrounds[ch], derived.saturated[ch], derived.nbins, derived.exponent,
                    None if derived.bins is None else derived.bins[ch])
            for s in needed:
                for d in needed:
                    # ABSENT means "no leak detected", and that has to be cached as 0.0 — leaving the key
                    # out would make every subsequent preview re-derive the whole pass to learn the same
                    # nothing, which is the cold start this cache exists to pay once.
                    #
                    # Keyed by the mode THIS PAIR was derived under, which is only the caller's flag for
                    # pairs INTO the requested target; every other pair fell back to the default. Keying
                    # them all by the caller's flag would file a default-derived value under the other
                    # mode, and a later request for that target would read a coefficient from the
                    # estimator it did not ask for.
                    if s == d:
                        continue
                    mode = bool(exclusive) if d == int(channel_idx) else True
                    self._af_alpha.setdefault(
                        (im_path, s, d, method, mode), float(derived.alphas.get((s, d), 0.0)))

        entries = [self._af[(im_path, ch, method)] for ch in channels]
        return correction_utils.AfWeightStats(
            backgrounds={ch: entries[i][0] for i, ch in enumerate(channels)},
            alphas={p: self._af_alpha[(im_path, p[0], p[1], method, _mode(p[1]))]
                    for p in wanted_pairs
                    if self._af_alpha.get((im_path, p[0], p[1], method, _mode(p[1])), 0.0) > 0.0},
            saturated={ch: entries[i][1] for i, ch in enumerate(channels)},
            nbins=entries[0][2], exponent=entries[0][3],
            bins=None if entries[0][4] is None else {ch: e[4] for ch, e in zip(channels, entries)},
            **(self.af_levels(im_path, dim_utils, af_channels, af_sources, method)
               if af_channels else {}))

    def af_levels(self, im_path, dim_utils, af_channels, sources, method):
        """The mask's global half per AF-reference channel — `af_levels` and `af_leaks` as
        `AfWeightStats` kwargs — cached per reference AND source set.

        The source set is part of the key because the leak correction subtracts every target and
        competitor the RUN derives over (`af_correct_image` → all combinations), and the levels are
        those of the corrected field; `_preview_af` passes exactly that set. Derived by the run's own
        `af_weight_stats` at the preview's budgets."""
        refs = [int(c) for c in af_channels]
        srcs = tuple(sorted(int(c) for c in sources))
        missing = [r for r in refs if (im_path, r, srcs, method) not in self._af_mask]
        if missing:
            derived = correction_utils.af_weight_stats(
                self.image(im_path)[0][0], dim_utils, list(srcs), background_method=method,
                spatial_stride=AF_PREVIEW_STRIDE, timepoints=_preview_timepoints(dim_utils),
                af_channels=missing)
            for r in missing:
                self._af_mask[(im_path, r, srcs, method)] = (derived.af_levels[r], derived.af_leaks[r])
        got = {r: self._af_mask[(im_path, r, srcs, method)] for r in refs}
        return {'af_levels': {r: v[0] for r, v in got.items()},
                'af_leaks': {r: v[1] for r, v in got.items()}}

    def smooth_globals(self, im_path, sel, spatial_key, spatial_fn, stat, half, restore_gain):
        """`(gain, gate_sigma, flow_scale)` for a smoothing preview — the run's whole-image values, cached.

        All come from a seeded sample of planes across the movie, exactly as `smooth_run.py` derives them
        (`smooth_utils.estimate_gain` / `estimate_gate_sigma` / `estimate_flow_scale`), so the preview of a
        tile is scaled, gated and warped the way the run will do it. Deriving them over the visible
        tile instead would make a dim tile look brighter than the run writes it. The first preview of
        an image pays the sample (tens of planes); later ones, at the same settings, cost nothing.
        """
        key = (im_path, tuple(sel), spatial_key, stat, half, bool(restore_gain))
        if key not in self._smooth:
            levels, dim_utils = self.image(im_path)
            level = levels[0]
            idx = {ax: dim_utils.dim_idx(ax) for ax in ('T', 'C', 'Z')}
            nt = level.shape[idx['T']] if idx['T'] is not None else 1
            nz = level.shape[idx['Z']] if idx['Z'] is not None else 1

            def read_plane(t, c, z):
                sl = [slice(None)] * level.ndim
                for ax, v in (('T', t), ('C', c), ('Z', z)):
                    if idx[ax] is not None:
                        sl[idx[ax]] = v
                return np.asarray(level[tuple(sl)], dtype=np.float32)

            def box_at(t):
                return zarr_utils.read_valid_box(im_path, timepoint=t)

            gain = 1.0
            if restore_gain and np.issubdtype(level.dtype, np.integer):
                gain = smooth_utils.estimate_gain(read_plane, spatial_fn, sel, nt, nz, box_at)[0]
            gate_sigma = (smooth_utils.estimate_gate_sigma(read_plane, spatial_fn, sel, nt, nz,
                                                           box_at)[0]
                          if stat == 'gated' and half > 0 else None)
            flow_scale = (smooth_utils.estimate_flow_scale(read_plane, spatial_fn, sel, nt, nz, box_at)
                          if stat == 'farneback' and half > 0 else 1.0)
            self._smooth[key] = (gain, gate_sigma, flow_scale)
        return self._smooth[key]


STATE = PreviewState()


def _axis_lengths(dim_utils):
    out = {}
    for ax in _AXES:
        if dim_utils.dim_idx(ax) is not None:
            out[ax] = int(dim_utils.dim_val(ax))
    return out


def _axis_indices(dim_utils, exclude=()):
    """Axis letter → array axis index. `exclude` drops an axis and shifts the ones after it, which is
    how the label store's axes relate to the image's (labels have no channel axis)."""
    order = [ax for ax in dim_utils.im_dim_order if ax not in exclude]
    return {ax: (order.index(ax) if ax in order else None) for ax in (*_AXES, "C")}


def _as_cyx(cropped, dim_utils):
    """The cropped block → `[C, Y, X]`, which is what `predict_slice` takes for a 2D tile.

    T and Z are size 1 by construction (one timepoint, one plane), so dropping them is a reshape, not
    a projection — nothing is averaged or lost."""
    order = list(dim_utils.im_dim_order)
    kept = [ax for ax in order if ax not in ("T", "Z")]
    arr = cropped.reshape([s for ax, s in zip(order, cropped.shape) if ax not in ("T", "Z")])
    if "C" in kept:
        return np.moveaxis(arr, kept.index("C"), 0)
    return arr[np.newaxis, ...]


def _real_image_edges(bounds, axis_len):
    """Which of the crop's Y/X faces are the IMAGE edge, not just where the user stopped looking.

    `SegmentationUtils.post_process` needs this to avoid two crop artefacts that both show FEWER cells
    than the run produces: clearing every cell at the crop edge, and size-filtering a cell on its
    clipped pixel count. See that method's docstring.
    """
    out = {}
    for ax in ("Y", "X"):
        if ax not in bounds:
            continue
        lo, hi = int(bounds[ax][0]), int(bounds[ax][1])
        full = int(axis_len.get(ax, hi))
        out[ax] = (lo <= 0, hi >= full)
    return out


def _region_signal(im_path, bounds, tile):
    """Does this region contain image data at all? `(has_signal, why)`.

    "0 cells" is ambiguous and the ambiguity is expensive: on a drift-corrected stack, aiming at a
    padded plane returns 0 cells and looks EXACTLY like a diameter that is too large, so the user
    retunes parameters against a region that could never produce a mask (see docs/TODO.md → A third of a
    drift-corrected stack can be empty, which this
    was measured on).

    Two checks, authoritative first:

    * **The valid box** (`zarr_utils.read_valid_box`, #435) — the producer recorded which part of the
      store is data rather than padding, per timepoint. This is a fact, not an inference, and it is the
      case that actually bites. `None` means the store never padded, which is most of them.
    * **All-zero pixels** — the fallback for a store with no box (an unpadded region can still be
      genuinely black: a channel with no signal here, or outside the specimen).
    """
    try:
        t_lo = int(bounds["T"][0]) if "T" in bounds else None
        box = zarr_utils.read_valid_box(im_path, timepoint=t_lo)
    except Exception:
        box = None                      # no box, unreadable, or an older store — fall through
    if box:
        for ax, (lo, hi) in box.items():
            if ax not in bounds:
                continue
            r_lo, r_hi = int(bounds[ax][0]), int(bounds[ax][1])
            if r_hi <= int(lo) or r_lo >= int(hi):        # region lies wholly outside the data
                return False, "padding"
    if not np.any(tile):
        return False, "blank"
    return True, ""


def _preview_t(ctx):
    """The timepoint the preview shows (0 for a single timepoint)."""
    return int(ctx.bounds.get('T', (0, 1))[0])


def _run_block_size(seg, ctx):
    """The tile size a run started NOW would use on this image — `auto` resolved like the run does
    (`SegmentationUtils.resolve_block_size`), from the full frame and what is free at this moment.

    Approximate in one direction: this worker holds its own model on the GPU, which a run would not,
    so free memory reads lower here and the warning errs towards "would tile".
    """
    # every plane, even when the preview shows one (`fallback2d`): the RUN segments the stack
    return seg.resolve_block_size(int(ctx.axis_len.get('Y', 1)), int(ctx.axis_len.get('X', 1)),
                                  max(int(ctx.axis_len.get('Z', 1)), 1))


def _run_tile_seams(bounds, axis_len, block_size):
    """Tile-write boundaries the RUN would place strictly inside this region, per axis.

    The preview hands the whole visible region to `predict_slice` as ONE tile. A run does not: it tiles
    at `blockSize` and re-stitches labels split across each seam (`_create_xy_tiles` →
    `_stitch_tile_seams`). So where a seam crosses the previewed region, the run's mask there is the
    product of two inferences plus an IoU re-join, and the preview's is a single inference — the counts
    and boundaries near it legitimately differ.

    The test is POSITIONAL, not "is the region bigger than blockSize": the grid is anchored at the image
    origin (`y = 0, block_size, 2*block_size, …`) and only the *write* bounds land on it (reads are
    padded by `overlap`). A 600 px region sitting inside one 1024 px tile has no seam; a 300 px one
    straddling y=512 has one.
    """
    seams = {}
    if not block_size or block_size < 1:
        return seams
    for ax in ("Y", "X"):
        if ax not in bounds:
            continue
        lo, hi = int(bounds[ax][0]), int(bounds[ax][1])
        full = int(axis_len.get(ax, hi))
        n = sum(1 for b in range(block_size, full, block_size) if lo < b < hi)
        if n:
            seams[ax] = n
    return seams


class PreviewContext:
    """Everything a preview backend needs, computed once by `preview` before it dispatches.

    The split exists so each task's compute is the ONLY thing that varies: opening the image, turning
    the viewer's region into bounds, and cropping are identical whether you are previewing a
    segmentation or a correction, and previously they were welded to cellpose.
    """

    __slots__ = ('im_path', 'task_dir', 'value_name', 'params', 'levels', 'dim_utils',
                 'axis_len', 'bounds', 'fallback2d', 'given_names', 'compare')

    def __init__(self, im_path, task_dir, value_name, params, levels, dim_utils,
                 axis_len, bounds, fallback2d, given_names=None, compare=None):
        self.im_path, self.task_dir, self.value_name = im_path, task_dir, value_name
        self.params, self.levels, self.dim_utils = params, levels, dim_utils
        self.axis_len, self.bounds, self.fallback2d = axis_len, bounds, fallback2d
        self.given_names = list(given_names or ())
        self.compare = compare or None

    def crop(self):
        """The visible region of the image, all channels, as `[C, Y, X]`."""
        sl = slice_utils.crop_slice_tuple(
            self.levels[0].ndim, _axis_indices(self.dim_utils), self.bounds)
        return _as_cyx(zarr_utils.fortify(self.levels[0][sl]), self.dim_utils)

    def crop_at_t(self, t):
        """The same region at timepoint `t`, as `[C, Y, X]` — read one frame at a time. `self.levels`
        is plain zarr (see `PreviewState.image`), so a temporal window costs one chunk read per frame.
        """
        sl = slice_utils.crop_slice_tuple(
            self.levels[0].ndim, _axis_indices(self.dim_utils), {**self.bounds, 'T': (t, t + 1)})
        return _as_cyx(zarr_utils.fortify(self.levels[0][sl]), self.dim_utils)

    def block_geometry(self):
        """`(axes, full_shape, block_shape)` for a channel-less block covering this region — what the
        receiver needs to place it in a full-extent layer with no translate."""
        axes = [ax for ax in self.dim_utils.im_dim_order if ax != 'C']
        full = [self.axis_len[ax] if ax in self.axis_len else 1 for ax in axes]
        sl = slice_utils.crop_slice_tuple(
            len(axes), _axis_indices(self.dim_utils, exclude=('C',)), self.bounds)
        shape = tuple(len(range(*x.indices(d))) for x, d in zip(sl, full))
        return axes, [int(x) for x in full], shape

    def channel_names(self):
        """Display name per channel index, for naming a layer after the channel it corrects.

        The request's `channelNames` WINS. `ccid.json` is authoritative for channel names — they are
        user-editable — so only Julia knows them, and the store's OME-XML is a different copy that is
        routinely out of date: on a real image it still read `CH1..CH4` while the viewer showed
        `SHG`/`nuc-GFP`/`mem-TOM`/`CD169-Kat`, which named the corrected layer `CH3 AF` and pointed its
        `source` at a layer that does not exist — so the colormap mirror found nothing and every
        corrected channel came out grey.

        OME-XML remains the fallback for a caller that sends no names (a REPL or test driving the worker
        directly). It is a fallback, not a second source of truth.
        """
        if self.given_names:
            return list(self.given_names)
        try:
            px = ome_xml_utils.parse_meta(self.im_path).images[0].pixels
            return [c.name or f'ch{i}' for i, c in enumerate(px.channels)]
        except Exception:
            return []


def _layer_disk(kind, name, value_name, path, axes, full_shape, source=None):
    """One layer for the browser viewer to fetch. `kind` decides Labels vs Image on the receiving end.

    The mask is on DISK — the reply carries its `path` and `valueName`, not a decoded block. The
    browser fetches it through `/api/viewer/slab?labels=<vn>&preview=1` (the same reader as the real
    labels slab), so there is no second decode path and the preview and the run share one texture
    upload.

    `source` names the viewer layer this one is DERIVED from — kept for the AF path, which does not
    yet write to disk (P7.1).
    """
    out = {'kind': kind, 'name': name, 'valueName': str(value_name),
           'path': str(path),
           'shape': [int(x) for x in full_shape], 'axes': list(axes)}
    if source:
        out['source'] = str(source)
    return out


def _sweep_preview_labels(task_dir):
    """Best-effort delete of every `*__preview.ome.zarr` (and its staging siblings) under
    `{task_dir}/labels/`. Called from the `cleanup` message and from atexit — never per request,
    since a viewer may still be reading the last preview."""
    if not task_dir:
        return
    labels_dir = os.path.join(task_dir, 'labels')
    if not os.path.isdir(labels_dir):
        return
    for pattern in (f'*{_PREVIEW_LABEL_SUFFIX}',
                    f'*{_PREVIEW_LABEL_SUFFIX}.partial',
                    f'*{_PREVIEW_LABEL_SUFFIX}.superseded'):
        for path in glob.glob(os.path.join(labels_dir, pattern)):
            try:
                shutil.rmtree(path, ignore_errors=True)
            except OSError:
                pass


def _sweep_preview_af(task_dir):
    """Best-effort delete of every `*__preview_af_ch*.ome.zarr` (and its staging siblings) directly
    under `{task_dir}/`. The AF stores sit at the image meta root, not under `labels/`, because they
    are image data — one per corrected channel — and the slab route resolves them from
    `dirname(image_zarr_path)` which IS the task dir."""
    if not task_dir or not os.path.isdir(task_dir):
        return
    for pattern in (f'*{_PREVIEW_AF_STEM}*{_PREVIEW_AF_SUFFIX}',
                    f'*{_PREVIEW_AF_STEM}*{_PREVIEW_AF_SUFFIX}.partial',
                    f'*{_PREVIEW_AF_STEM}*{_PREVIEW_AF_SUFFIX}.superseded'):
        for path in glob.glob(os.path.join(task_dir, pattern)):
            try:
                shutil.rmtree(path, ignore_errors=True)
            except OSError:
                pass


def _atexit_sweep():
    for td in list(_PREVIEW_TASK_DIRS):
        _sweep_preview_labels(td)
        _sweep_preview_af(td)


atexit.register(_atexit_sweep)


# The region writer lives in `zarr_utils` (`write_region_levels`), shared with the agent's scratch
# layers (`cecelia_client.show_layer`). A module-level name, so a test can patch this module's call.
def _write_region_levels(staging, block, axes, full_shape, bounds, im_path, kind):
    zarr_utils.write_region_levels(staging, block, axes, full_shape, bounds, im_path, kind)


def _stage_labels_store(block, axes, full_shape, bounds, task_dir, value_name, im_path=None):
    """Write the preview labels into `{task_dir}/labels/{value_name}__preview.ome.zarr`.

    The block is region-sized; the store is FULL-image-sized with the block placed at `bounds` and
    the rest left as the array's fill value (0 — unwritten label chunks read as background, which is
    exactly what a preview outside the region should show). This is the geometry the real labels slab
    reads at, so `/api/viewer/slab?labels=<vn>&preview=1` rides the same reader with no offset
    fiddling on either side (`try_serve_slab` just retargets the path).

    The staging + promote lifecycle comes from `zarr_utils.staged_store`: it clears a killed request's
    `.partial` debris and replaces the previous preview at the same path only once the new one is
    complete.

    Returns the promoted absolute path.
    """
    _PREVIEW_TASK_DIRS.add(task_dir)
    labels_dir = os.path.join(task_dir, 'labels')
    os.makedirs(labels_dir, exist_ok=True)

    final_path = os.path.join(labels_dir, f'{value_name}{_PREVIEW_LABEL_SUFFIX}')

    # No up-front delete of the previous store: `promote_store` swaps it out in two renames, so a
    # viewer still reading the last preview never finds the path missing (a 409 it would not retry).
    with zarr_utils.staged_store(final_path) as staging:
        _write_region_levels(staging, block, axes, full_shape, bounds, im_path, 'labels')

    return final_path


def _stage_af_image_store(block, axes, full_shape, bounds, task_dir, value_name,
                          channel_index, im_path=None):
    """Write a corrected image channel into
    `{task_dir}/{value_name}__preview_af_ch{N}.ome.zarr`.

    Same geometry story as `_stage_labels_store`: region-sized block placed at `bounds` inside a
    full-image store, unwritten chunks read back as 0. The slab route (`preview_af=1&sourceChannel=N`)
    swaps this in for the source channel's slab, so the geometry MUST match the image or the browser's
    `X-Slab-Shape` assertion will 500 the render.

    The store sits at the image meta root (not under `labels/`), so `dirname(image_zarr_path)` on the
    Julia side resolves directly to it. One store per corrected channel — sibling stores for channels
    the user is A/B toggling against stay separate, so the browser can swap channel-by-channel.

    Codec kind is `'image'`, matching the source image (label codec here would be wrong: the corrected
    output is intensity, not label ids). Returns the promoted absolute path.
    """
    _PREVIEW_TASK_DIRS.add(task_dir)
    os.makedirs(task_dir, exist_ok=True)

    final_path = os.path.join(
        task_dir, f'{value_name}{_PREVIEW_AF_STEM}{int(channel_index)}{_PREVIEW_AF_SUFFIX}')

    # No up-front delete of the previous store: `promote_store` swaps it out in two renames, so a
    # viewer still reading the last preview never finds the path missing (a 409 it would not retry).
    with zarr_utils.staged_store(final_path) as staging:
        _write_region_levels(staging, block, axes, full_shape, bounds, im_path, 'image')

    return final_path


def _preview_cellpose(ctx):
    """Segment the visible region with the task's own `predict_slice` + `post_process`."""
    models = ctx.params.get('models') or {}
    if not models:
        raise ValueError('no models in preview params')

    # `SegmentationUtils.__init__` requires taskDir/outputValueName — it is built to own its output
    # store. A preview never writes one (the block is returned instead), so these only satisfy the
    # constructor's contract; nothing in the preview path resolves them to a real path.
    seg = STATE.segmenter(
        {**ctx.params, 'taskDir': ctx.task_dir, 'outputValueName': ctx.value_name}, ctx.dim_utils)
    tile = ctx.crop()
    # One plane by construction, so `[C,Y,X]` — the same contract the run's tile reader keeps for a
    # single-plane image (`predict_from_zarr` → `drop_z`). Checked, not assumed: a `[C,1,Y,X]` here
    # sends every engine down its 3D branch.
    seg.check_rank(tile, 3, False, 'preview tile')
    axes, full_shape, block_shape = ctx.block_geometry()

    _, count_labels = _cellpose_imports()
    merged, passes = None, []
    for key in _base_groups(seg, models):
        model_params = models[key]
        # Whole-image intensity statistics, applied to the crop: percentiles over the visible
        # region alone would normalise differently from the run, so the preview would show a
        # result the run cannot reproduce. Cached across previews — see `PreviewState.norm_params`.
        norm_params = STATE.norm_params(seg, ctx.levels, ctx.im_path, model_params, _preview_t(ctx))
        masks = seg.predict_slice(tile, model_params, norm_params)
        seg.check_rank(masks, 2, False, 'preview masks')
        merged, passes = _merge_pass(seg, merged, masks, key, passes, count_labels)

    if merged is None:
        raise ValueError('no base model in preview params')
    # The label modifications the RUN applies after inference — smoothing, erosion, expansion, the
    # size filter, border clearing — applied ONCE to the merged image, which is where the run applies
    # them. See `_post_process_merged` for what doing it per pass cost.
    merged, passes = _post_process_merged(seg, merged, passes, ctx)
    counts = {'base': count_labels(merged)}
    block = np.reshape(np.asarray(merged, dtype=seg.LABEL_DTYPE), block_shape)

    has_signal, why = _region_signal(ctx.im_path, ctx.bounds, tile)
    return _labels_reply(ctx, merged, block, axes, full_shape, {
        'counts': counts,
        'passes': passes,
        'hasSignal': has_signal,
        'noSignalWhy': why,
        # tile seams the RUN would place inside this region, which the preview does not reproduce
        'runSeams': _run_tile_seams(ctx.bounds, ctx.axis_len, _run_block_size(seg, ctx)),
        'blockSize': int(seg.block_size),
    })


def _labels_reply(ctx, merged, block, axes, full_shape, reply):
    """Finish a segmentation preview's reply: the mask on disk, and the model comparison if asked for.

    A comparison is one request per model on the same region: first the form's own params
    (`{"id": …, "reference": true}`), then each other model with the same `id`. The reference is an
    ordinary preview, mask and all, and is kept to match the others against. The others write no store —
    there is one per output name, and it belongs to the form's model — and answer with outlines.
    """
    cmp = ctx.compare
    is_reference = not cmp or bool(cmp.get('reference'))
    if is_reference:
        path = _stage_labels_store(
            block, axes, full_shape, ctx.bounds, ctx.task_dir, ctx.value_name, im_path=ctx.im_path)
        reply['layers'] = [_layer_disk('labels', 'Preview', ctx.value_name, path, axes, full_shape)]
    if cmp:
        cmp_id, ref = str(cmp.get('id')), None
        merged = np.asarray(merged)
        if is_reference:
            STATE._compare_ref = (cmp_id, merged)
        else:
            ref_id, ref = STATE._compare_ref
            if ref_id != cmp_id:
                raise ValueError('the comparison has no reference mask; preview the form first')
        # the image's metadata, not the store's scale: an uncalibrated store is stamped 1.0 µm
        diameter, unit = label_compare.median_diameter(
            merged, tuple(ctx.dim_utils.im_physical_size_um(a, default=None) for a in ('x', 'y')))
        reply['compare'] = {**label_compare.compare_to(ref, merged), 'medianDiameter': diameter, 'unit': unit}
    return reply


def _base_groups(seg, models):
    """The `base` model groups a preview segments, in the order the RUN applies them.

    `SegmentationUtils.model_order`, not `sorted()` — the ordering rule is numeric, so past nine
    groups a plain sort puts `'10'` before `'2'` and previews the passes in an order no run uses.
    Only `base`: a preview judges the primary label type, and a `nuc` pass is matched INTO the base
    by the run rather than shown beside it.
    """
    return [k for k in seg.model_order(models)
            if str(models[k].get('matchAs', 'base')) == 'base']


def _post_process_merged(seg, merged, passes, ctx):
    """`post_process` the MERGED label image, then re-count what each pass still contributes.

    ORDER IS THE POINT. The run applies these steps ONCE, after every model group has been merged
    into the frame — `SegmentationUtils.predict_from_zarr` loops the groups writing through
    `fill_unlabelled`, and only then calls `post_process`. Both preview backends used to call it
    per pass, INSIDE that loop, so on a two-pass config the preview and the run disagreed: the
    preview smoothed and size-filtered each pass at its FULL extent and then let the merge clip it,
    while the run clips first and filters the clipped result.

    Measured on zolIMa/fXgbTl with the maintainer's own flowTom config (seedSize 10.61/2.65, minComponentSize
    1.1): 52 objects in run order against 53 in the old preview order, with non-identical
    foreground — and it diverges at `minCellSize` 0 as well, because `labelSmoothing` defaults to
    0.5 and is equally order-sensitive. A preview that cannot predict its own run is worse than no
    preview, which is the same reason `fill_unlabelled` was extracted in the first place.

    Re-counting is a range query because `post_process` only ever ZEROES a label or reshapes it — it
    never renumbers — so the id ranges `_merge_pass` recorded are still true afterwards. Without
    this the per-pass `objects` would be the pre-filter count and a pass whose every object the size
    filter removed would still report them.

    The call's own arguments, unchanged from when this was inline: `la_t=None, T=1` takes the
    whole-array branch, which is the one iteration the run does per frame; `is_3d=False` because a
    preview is a single z-plane, so `clearDepth` can never apply (the 2D warning covers that); and
    `real_border` keeps the two crop-sensitive steps honest about looking at a CROP rather than the
    image — see `post_process` for why both would otherwise show fewer cells than the run.
    """
    merged = seg.post_process(merged, ['Y', 'X'], None, 1, False,
                              real_border=_real_image_edges(ctx.bounds, ctx.axis_len))
    for p in passes:
        kept = merged[(merged >= p['from']) & (merged <= p['to'])]
        p['objects'] = int(np.unique(kept).size)
    return merged, passes


def _merge_pass(seg, merged, masks, key, passes, count_labels):
    """Stack one pass onto the preview exactly as `predict_from_zarr` stacks it into the store.

    `offset_pass` + `fill_unlabelled` are the run's own two primitives, so this cannot drift from
    what a run produces — which is the whole point, and what the previous version got wrong by
    overwriting its output block per group.

    `passes` accumulates `{group, from, to, objects}`: the same id ranges the run stamps onto the
    store via `write_label_passes`, plus a count, so the reply can say what the SECOND pass actually
    contributed. On a two-pass config that number is the one being judged — it is the objects pass 1
    missed, and a preview showing only a merged total cannot tell you it is zero.
    """
    masks = np.asarray(masks, dtype=seg.LABEL_DTYPE)
    # The running id counter comes from the RANGES, not from `merged.max()`. A pass whose output is
    # entirely covered by an earlier one leaves no trace in the array, so `merged.max()` would fall
    # back to the previous pass's top and the NEXT pass would reuse ids this one already owns —
    # overlapping ranges, and every later `objects` count wrong. `predict_from_zarr` keeps
    # `max_labels` as a separate monotonic counter for exactly this reason.
    top = passes[-1]['to'] if passes else 0
    first_id = top + 1
    masks, top = seg.offset_pass(masks, top)
    merged = masks if merged is None else seg.fill_unlabelled(merged, masks)
    if top >= first_id:
        # Counted AFTER the merge: a pass-2 object entirely covered by pass 1 contributes nothing to
        # the picture, so counting its own output would report objects that are not on screen.
        kept = merged[(merged >= first_id) & (merged <= top)]
        passes.append({'group': str(key), 'from': first_id, 'to': top,
                       'objects': int(np.unique(kept).size)})
    return merged, passes


_WINDOW_ID = itertools.count(1)


def _next_window_id():
    """A window id that is never reused in this process — what `TemporalWindow.id` requires."""
    return next(_WINDOW_ID)


def _coastal_imports():
    """Deferred like `_cellpose_imports`, and for the same reason: torch + coastal cost a session
    that never previews a flow model nothing."""
    from cecelia.utils.coastal_utils import CoastalUtils
    from cecelia.utils.segmentation_utils import count_labels, TemporalWindow
    return CoastalUtils, count_labels, TemporalWindow


def _temporal_window(ctx, radius):
    """`(context, centre)` — the visible region across a temporal window, as `[W, C, Y, X]`.

    `centre` indexes the requested timepoint WITHIN the window, which is not `radius` at the ends of
    the movie: the window is clamped there, never reflected, because repeating a frame invents motion
    that was not imaged. Every caller needs that index, so it is returned rather than re-derived.

    Shared by the coastal segmentation preview and both flow canvas plots because all three claim to
    show what a RUN is fed over the window `predict_from_zarr` would have built. Two copies of the
    clamping were already two chances for one of those claims to stop being true; they were also two
    copies of the read, and only one of them would have been made fast.
    """
    t_now = int(ctx.bounds.get('T', (0, 1))[0])
    n_t = int(ctx.axis_len.get('T', 1))
    lo = max(0, t_now - radius)
    hi = min(n_t - 1, t_now + radius)
    # Each frame is reduced to [C, Y, X] by the same helper the single-frame path uses, so the window
    # is exactly "the tile, through time".
    return np.stack([ctx.crop_at_t(t) for t in range(lo, hi + 1)]), t_now - lo


def _preview_coastal(ctx):
    """Segment the visible region with the flow model — same `predict_slice` the run calls.

    The one difference from the cellpose backend is the shape of the input. Coastal's prediction for a
    timepoint reads frames AROUND it, so the region alone is not enough: the worker hands over one
    plane at one timepoint, and this rebuilds the temporal window the run's `predict_from_zarr` would
    have built, over the SAME region and by the same rules — clamped at the movie's ends, never
    reflected, and the model's own radius rather than a preview-specific one. Get that wrong and the
    preview shows something the run cannot reproduce, which is worse than no preview.
    """
    models = ctx.params.get('models') or {}
    if not models:
        raise ValueError('no models in preview params')

    CoastalUtils, count_labels, TemporalWindow = _coastal_imports()
    seg = CoastalUtils(
        {**ctx.params, 'taskDir': ctx.task_dir, 'outputValueName': ctx.value_name}, ctx.dim_utils)

    axes, full_shape, block_shape = ctx.block_geometry()
    context, centre = _temporal_window(ctx, seg.TEMPORAL_RADIUS)
    tile = context[centre]
    seg.check_rank(tile, 3, False, 'preview tile')        # see `_preview_cellpose`

    # `predict_slice` takes ONE `TemporalWindow` (segmentation_utils) — it used to take `context=` and
    # `context_index=`, and it grew to six such kwargs before they were collected into the object. This
    # caller was not updated, so every coastal preview raised `unexpected keyword argument 'context'`.
    # Built here rather than inside `_temporal_window` because the other caller of that helper wants
    # the raw pair for `_project_window`, not a window object.
    #
    #   start:    the movie index of `frames[0]`. `centre` is `t_now - lo`, so this recovers `lo` —
    #             which is not `t_now - radius` at the start of a movie, where the window is clamped.
    #   tile:     full-image Y/X, so work can be carried between timepoints of the SAME region and
    #             not across a region that moved sideways.
    #   channels: None — `crop_at_t` reads every channel, unlike the run, which narrows.
    #   id:       monotonic per process. The per-window caches key on it and must never see a value
    #             twice, so it cannot be derived from the timepoint (the user nudges t back and forth
    #             over a region that has changed).
    y0, y1 = ctx.bounds.get('Y', (0, int(ctx.axis_len.get('Y', 0))))
    x0, x1 = ctx.bounds.get('X', (0, int(ctx.axis_len.get('X', 0))))
    window = TemporalWindow(
        frames=context, index=centre,
        start=int(ctx.bounds.get('T', (0, 1))[0]) - centre,
        tile=(int(y0), int(y1), int(x0), int(x1)),
        channels=None, id=_next_window_id())

    merged, passes = None, []
    for key in _base_groups(seg, models):
        model_params = models[key]
        norm_params = STATE.norm_params(seg, ctx.levels, ctx.im_path, model_params, _preview_t(ctx))
        masks = seg.predict_slice(tile, model_params, norm_params, window)
        seg.check_rank(masks, 2, False, 'preview masks')
        merged, passes = _merge_pass(seg, merged, masks, key, passes, count_labels)

    if merged is None:
        raise ValueError('no base model in preview params')
    merged, passes = _post_process_merged(seg, merged, passes, ctx)
    counts = {'base': count_labels(merged)}
    block = np.reshape(np.asarray(merged, dtype=seg.LABEL_DTYPE), block_shape)

    has_signal, why = _region_signal(ctx.im_path, ctx.bounds, tile)
    return _labels_reply(ctx, merged, block, axes, full_shape, {
        'counts': counts,
        'passes': passes,
        'hasSignal': has_signal,
        'noSignalWhy': why,
        'runSeams': _run_tile_seams(ctx.bounds, ctx.axis_len, _run_block_size(seg, ctx)),
        'blockSize': int(seg.block_size),
    })


def _preview_flow_inspect(ctx):
    """"What goes INTO a model" — every flow metric plane for one timepoint, as PNGs.

    A PRE-TRAINING view, and no model appears in it at all. The question is *which of these look
    like cells*, asked before anything is trained; the metrics are a property of the movie, the
    channels and the temporal scales, and a checkpoint has nothing to say about them. An earlier
    version took an optional model and added its probability map, which quietly turned a "what
    should I train on" panel into a "what did I train" one.

    Nor instances: those are SEGMENTATION output and the Segment page previews them through the
    normal preview path — a second instance renderer here would be the same picture computed a
    different way.

    A BACKEND rather than a new message type, so the region maths, the image handle, the norm-param
    cache and the reply envelope are all the ones `preview` already has — and the window/projection
    is built by the same `CoastalUtils` the real run uses, so these are the planes a run is actually
    fed. Returns `planes`, not `layers`: canvas plots, nothing near napari.
    """
    seg, mp, frame, metrics, scales = _flow_frame_and_metrics(ctx)
    planes = [('input (projected)', frame)] + [(k, metrics[k]) for k in sorted(metrics)]
    return {**_planes_reply(ctx, planes),
            'metricKeys': sorted(metrics),
            'temporalScales': list(scales)}


def _flow_frame_and_metrics(ctx):
    """`(seg, model_params, frame, metrics, scales)` for the timepoint in view.

    Shared by the metric sheet and the probability map because it must be: both claim to show what a
    RUN is fed, and two copies of the window/projection/metric build would be two chances to drift
    from `CoastalUtils` — the exact silent-misalignment failure the metric-set contract exists to
    prevent. One path, used by both, and it is the run's own.
    """
    models = ctx.params.get('models') or {}
    if not models:
        raise ValueError('no models in preview params')

    CoastalUtils, _, _ = _coastal_imports()
    seg = CoastalUtils(
        {**ctx.params, 'taskDir': ctx.task_dir, 'outputValueName': ctx.value_name}, ctx.dim_utils)
    mp = models[sorted(models.keys())[0]]
    # `_temporal_for`, not `temporal_config`: the run's resolution, including the Temporal scale mode
    # and the plane rename it needs. Reading the manifest directly showed the TRAINED offsets whatever
    # the form said, so under "Match durations" the preview and the run disagreed about the very
    # channels this view exists to display.
    scales, cumulative, dropped, rename = seg._temporal_for(mp)

    context, centre = _temporal_window(ctx, seg.TEMPORAL_RADIUS)

    window = seg._project_window(context, mp, STATE.norm_params(seg, ctx.levels, ctx.im_path, mp, _preview_t(ctx)))
    # `_plane_features` rather than `_flow_metrics` + a local drop: it is the run's own composition of
    # the two, so the rename cannot be forgotten here while the run applies it.
    frame, metrics = seg._plane_features(window, centre, scales, cumulative, dropped, rename)
    return seg, mp, frame, metrics, scales


def _planes_reply(ctx, planes):
    """`{planes: [{name, png}]}` — the canvas-plot envelope. No layers, nothing near napari."""
    from cecelia.utils.plane_render import DEFAULT_COLORMAP, plane_png
    cmap = str(ctx.params.get('colormap') or DEFAULT_COLORMAP)
    return {'planes': [{'name': n,
                        'png': base64.b64encode(plane_png(a, colormap=cmap)).decode('ascii')}
                       for n, a in planes]}


def _preview_flow_probability(ctx):
    """"How good is this model" — the projected input beside the model's probability map.

    The POST-training counterpart to `_preview_flow_inspect`, and deliberately a separate view: that
    one is asked before a model exists and must not take one (a model picker there turned "what
    should I train on" into "what did I train"). This one is meaningless without a checkpoint.

    Two planes only. Not instances — those are segmentation output and the Segment page previews them
    through the normal preview path; the question here is whether the model learned to tell cell from
    background at all, which is exactly what the probability map shows and what instances hide behind
    a threshold and a growing step.

    `predict_frame` returns `(prob_map, instances, props)` and the run throws the first away
    (`CoastalUtils._predict_plane`), so this is the one place it is looked at.
    """
    seg, mp, frame, metrics, _scales = _flow_frame_and_metrics(ctx)
    # `_get_inference` is the run's own accessor and it CACHES per model — so scrubbing t or z
    # re-runs the network but does not rebuild it, which is what makes this fast enough to be a
    # canvas plot rather than a job.
    prob, _instances, _props = seg._get_inference(mp).predict_frame(frame, metrics)
    return {**_planes_reply(ctx, [('input (projected)', frame),
                                 ('probability', np.asarray(prob, dtype=np.float32))]),
            'metricKeys': sorted(metrics)}


def _preview_af(ctx):
    """AF-correct the visible region, one scratch image store per corrected channel.

    Same shape as the pre-P7 (napari-era) path — `af_weight_stats` is derived over the WHOLE image
    (tens of seconds on a real movie, cached; do NOT derive over the crop, that is the whole reason
    for the split) and `af_correct_frame` is per-voxel arithmetic on the visible tile. The change is
    delivery: instead of an inline block per corrected channel that napari stamps as a new Image
    layer, each channel's corrected pixels go to
    `{task_dir}/{value_name}__preview_af_ch{N}.ome.zarr` and the reply carries a `previewImages`
    entry per corrected channel `{sourceChannel, valueName, path, shape, axes}`. The browser flips
    that channel's slab URL onto the scratch store (`/api/viewer/slab?preview_af=1&sourceChannel=N`),
    keeping A/B by toggling the preview on/off rather than side-by-side layers (a two-texture compare
    mode would be its own design).

    Codec is `'image'` — the corrected output is intensity, not label ids — and dtype is the source
    image's, so `af_correct_frame` casts in place and the slab route sees the same bytes-per-voxel it
    would have for the original channel.
    """
    combos = {int(k): v for k, v in (ctx.params.get('afCombinations') or {}).items()}
    if not combos:
        raise ValueError('no channel combinations in preview params')
    method = str(ctx.params.get('backgroundMethod', 'triangle'))

    tile = ctx.crop()                       # [C, Y, X]
    axes, full_shape, block_shape = ctx.block_geometry()
    names = ctx.channel_names()
    out_dtype = ctx.levels[0].dtype

    preview_images, stats_out = [], {}
    # the channels the RUN fits reference leaks from: every target and competitor of every
    # combination that does anything (`af_correct_image`'s `fit`), so the preview's levels are the run's
    sources = []
    for t, v in sorted(combos.items()):
        comp = script_utils.channel_indices(
            (v or {}).get('competingChannels'), f'competingChannels for channel {t}', _AF_TRANSLATOR)
        if comp or (v or {}).get('afChannels'):
            sources += [c for c in [int(t)] + comp if c not in sources]
    for ch in sorted(combos):
        # `channel_indices` here does two things: coerces string names → ints, and points a stale
        # backend at the Julia translator it should have gone through. A miss in the combo list means
        # the caller sent something we can't compute against — skip cleanly, don't raise.
        competing = script_utils.channel_indices(
            combos[ch].get('competingChannels'), f'competingChannels for channel {ch}',
            _AF_TRANSLATOR)
        refs = script_utils.channel_indices(
            combos[ch].get('afChannels'), f'afChannels for channel {ch}', _AF_TRANSLATOR)
        competing = [c for c in competing if c not in refs]
        if not competing and not refs:
            continue
        stats = STATE.af_stats(ctx.im_path, ctx.levels, ctx.dim_utils, ch, competing, method,
                               exclusive=bool(combos[ch].get('exclusive', True)),
                               af_channels=refs, af_sources=sources)
        slabs = {c: tile[c] for c in [ch] + competing}
        leaks = stats.af_leaks or {}
        raw = {c: _af_reference_field(ctx, c)
               for c in dict.fromkeys(refs + [s for r in refs for s in leaks.get(r, {})])}
        fields = {r: correction_utils.af_reference_field(raw, r, leaks.get(r, {})) for r in refs}
        corrected = correction_utils.af_correct_frame(slabs, ch, stats, out_dtype,
                                                      af_fields=fields or None)
        # Reshape to the channel-less block shape (T/Z restored as length-1) — the store is
        # channel-less (one file per channel), so no channel axis lands in `axes`/`full_shape` either.
        block = np.reshape(corrected, block_shape)
        preview_path = _stage_af_image_store(
            block, axes, full_shape, ctx.bounds, ctx.task_dir, ctx.value_name,
            channel_index=ch, im_path=ctx.im_path)
        label = names[ch] if ch < len(names) else f'ch{ch}'
        preview_images.append({
            'sourceChannel': int(ch),
            'name': f'{label} AF',
            'badge': 'AF',
            'valueName': str(ctx.value_name),
            'path': str(preview_path),
            'shape': [int(x) for x in full_shape],
            'axes': list(axes),
        })
        # `af_derived_values` is the same helper the run's QC reports through, so the readout on
        # the preview toggle and the banked metric cannot disagree about a name or a value.
        stats_out[str(ch)] = correction_utils.af_derived_values(stats, ch, refs)

    if not preview_images:
        raise ValueError('no combination names a competing or AF channel')

    has_signal, why = _region_signal(ctx.im_path, ctx.bounds, tile)
    return {
        'hasSignal': has_signal,
        'noSignalWhy': why,
        'derived': stats_out,
        'previewImages': preview_images,
    }


def _af_reference_field(ctx, channel):
    """An AF reference's smoothed fields over the visible region, as `[scale, Y, X]` — matching the run.

    The run smooths the WHOLE frame in 3D (`correction_utils.af_mask_field`), and the Z term is not a
    detail: XY-only smoothing left 14-19% of CART on AF-bright voxels on `RFtn9f/jrNNl2` against 1-3%
    (`AF_MASK_SCALES_UM`). So this reads the region padded by 4 sigma on every smoothed axis (a Z window
    around the plane, a margin in Y/X), smooths that, and cuts the visible plane back out. Padding is
    clamped at the image edge, which is where the run's own filter sees an edge too, so the two agree
    there as well; elsewhere the residual difference is a gaussian tail beyond 4 sigma.
    """
    du = ctx.dim_utils
    order = list(du.im_dim_order)
    sigmas = correction_utils.af_mask_sigmas(du)
    padded, inner = {}, {}
    for ax, (lo, hi) in ctx.bounds.items():
        if ax not in order:
            continue
        sg = max(sigma[order.index(ax)] for sigma in sigmas)
        pad = int(np.ceil(4 * sg)) if sg > 0 else 0
        plo, phi = max(0, int(lo) - pad), min(int(ctx.axis_len.get(ax, hi)), int(hi) + pad)
        padded[ax] = (plo, phi)
        inner[ax] = slice(int(lo) - plo, int(lo) - plo + (int(hi) - int(lo)))
    sl = list(slice_utils.crop_slice_tuple(ctx.levels[0].ndim, _axis_indices(du), padded))
    if 'C' in order:
        sl[order.index('C')] = slice(int(channel), int(channel) + 1)
    fields = correction_utils.af_mask_field(zarr_utils.fortify(ctx.levels[0][tuple(sl)]), sigmas)
    cut = tuple(inner.get(ax, slice(None)) for ax in order)
    return np.stack([_as_cyx(f[cut], du)[0] for f in fields])


def _preview_smooth(ctx):
    """Smooth the visible region at the current timepoint with the run's own compute.

    `smooth_utils.smooth_timepoint` over the tile, across the temporal window the run would use
    (clamped at the ends of the movie, as the run clamps), then the run's whole-image gain
    (`PreviewState.smooth_globals`). The one difference from a run is the tile edge: a Gaussian or
    bilateral near the crop border sees fewer neighbours than it would in the full plane, the same
    seam caveat every tiled preview carries.

    Delivered like AF's preview: one scratch image store per smoothed channel at
    `{task_dir}/{value_name}__preview_af_ch{N}.ome.zarr` — the per-channel image-preview store, named
    for its first user — so the browser swaps that channel's slab onto it and A/B is the preview
    toggle. Unselected channels are untouched, as in the run.
    """
    p = ctx.params
    sel = [int(c) for c in (p.get('channels') or [])] or list(range(int(ctx.axis_len.get('C', 1))))
    method = str(p.get('spatialMethod', 'gaussian'))
    spatial_key = (method, float(p.get('spatialSigma', 1.0)), float(p.get('bilateralColor', 10.0)),
                   float(p.get('bilateralReach', 3.0)), float(p.get('bilateralPolish', 0.6)))
    spatial_fn = smooth_utils.build_spatial_fn(*spatial_key)
    frames = int(p.get('temporalFrames', 3))
    stat = str(p.get('temporalStat', 'median'))
    half = max(0, (frames - 1) // 2) if frames > 1 else 0
    gain, gate_sigma, flow_scale = STATE.smooth_globals(ctx.im_path, sel, spatial_key, spatial_fn, stat,
                                                        half, bool(p.get('restoreGain', True)))

    t_now = int(ctx.bounds.get('T', (0, 1))[0])
    n_t = int(ctx.axis_len.get('T', 1))
    tiles, spatial = {}, {}

    def spatial_at(t, c):
        t = min(max(t, 0), n_t - 1)              # clamp, as the run does
        if t not in tiles:
            tiles[t] = ctx.crop_at_t(t) if 'T' in ctx.axis_len else ctx.crop()
        if (t, c) not in spatial:
            spatial[(t, c)] = spatial_fn(np.asarray(tiles[t][c], dtype=np.float32))
        return spatial[(t, c)]

    outs = smooth_utils.smooth_timepoint(spatial_at, sel, t_now, half, frames, stat, gate_sigma,
                                         float(p.get('farnebackMaxShiftPx', 8.0)), flow_scale)
    axes, full_shape, block_shape = ctx.block_geometry()
    names = ctx.channel_names()
    level_dtype = ctx.levels[0].dtype
    dtype_max = (np.iinfo(zarr_utils.native_dtype(level_dtype)).max
                 if np.issubdtype(level_dtype, np.integer) else None)

    preview_images = []
    for c in sel:
        out, _ = smooth_utils.apply_gain(outs[c], gain, dtype_max)
        block = np.reshape(out.astype(level_dtype), block_shape)
        path = _stage_af_image_store(block, axes, full_shape, ctx.bounds, ctx.task_dir,
                                     ctx.value_name, channel_index=c, im_path=ctx.im_path)
        label = names[c] if c < len(names) else f'ch{c}'
        preview_images.append({
            'sourceChannel': int(c),
            'name': f'{label} smoothed',
            'badge': 'Smooth',
            'valueName': str(ctx.value_name),
            'path': str(path),
            'shape': [int(x) for x in full_shape],
            'axes': list(axes),
        })

    has_signal, why = _region_signal(ctx.im_path, ctx.bounds, tiles[min(max(t_now, 0), n_t - 1)])
    return {
        'hasSignal': has_signal,
        'noSignalWhy': why,
        'derived': {'gain': round(float(gain), 3)},
        'previewImages': preview_images,
    }


#: fun_name → the compute that previews it. A task absent here is not previewable, which the Julia
#: side already declares via `task_previewable` — this is the other half of the same statement.
# A COMPOSITE needs its own entry, mapped to the backend of the step a preview actually runs. The
# module pages run the composites (`segment.cellposeMeasure`, `segment.coastalMeasure`), not the bare
# segmenters, so a composite missing here is not a corner case — it is the preview button being dead
# on the page people use. This has now shipped broken twice for exactly that reason, so the pairing is
# asserted by `test_preview_backends_cover_composites.py` rather than left to whoever adds the next
# composite noticing that this file exists.
def _preview_ridges(ctx):
    """Ridge-detect the visible region with the task's own filter+threshold+CC.

    Same reply shape as `_preview_cellpose` — one labels layer on disk. Mirrors the run:
    the filter+threshold+CC is applied per-Z when `perZ=True`, otherwise on a Z-MIP over the
    cropped region. No tiling and no multi-model merge, so there are no seams or per-pass
    outputs to report."""
    from skimage.filters import frangi, meijering, sato, threshold_otsu
    from skimage.measure import label as cc_label
    from skimage.morphology import remove_small_objects

    p = ctx.params
    filt_name = str(p.get('filter', 'meijering'))
    filters = {'meijering': meijering, 'sato': sato, 'frangi': frangi}
    if filt_name not in filters:
        raise ValueError(f'unknown filter {filt_name!r}; expected one of {sorted(filters)}')

    sig_min   = int(p.get('sigmaMin', p.get('sigmaMinPx', 1)))
    sig_max   = int(p.get('sigmaMax', p.get('sigmaMaxPx', 5)))
    threshold = float(p.get('threshold', 0.0))
    dark      = bool(p.get('darkRidges', False))
    per_z     = bool(p.get('perZ', True))
    min_size  = int(p.get('minSizePx', 5))
    ch        = p.get('channelIndex', p.get('channel'))
    if ch is None or (isinstance(ch, str) and not ch.isdigit()):
        raise ValueError('channel index missing — pick the fibre channel on the page')
    ch = int(ch)
    if sig_min <= 0 or sig_max < sig_min:
        raise ValueError(f'invalid sigma range: min={sig_min} max={sig_max}')
    sigmas = range(sig_min, sig_max + 1)
    fn = filters[filt_name]

    def _binarise(response):
        if threshold > 0:
            return response > threshold
        nz = response[response > 0]
        if nz.size < 32:
            return np.zeros_like(response, dtype=bool)
        return response > threshold_otsu(nz)

    def _label_2d(frame_2d, offset):
        resp = fn(frame_2d.astype(np.float32), sigmas=sigmas, black_ridges=dark).astype(np.float32)
        mask = _binarise(resp)
        if min_size > 0:
            mask = remove_small_objects(mask, min_size=min_size)
        lab, _ = cc_label(mask, connectivity=2, return_num=True)
        lab = lab.astype(np.uint32)
        if offset > 0:
            lab = np.where(lab > 0, lab + offset, 0).astype(np.uint32)
        n_here = int(lab.max()) - offset if lab.size else 0
        return lab, offset + max(0, n_here)

    tile = ctx.crop()                            # [C, Y, X] or [C, Z, Y, X]
    axes, full_shape, block_shape = ctx.block_geometry()

    if ch >= tile.shape[0]:
        raise ValueError(f'channel {ch} out of range (image has {tile.shape[0]} channels)')
    ch_data = tile[ch]                           # (Y, X) or (Z, Y, X)

    # Output block shape MUST equal block_shape. block_geometry() derives it from the same axes as
    # the image sans C, so it is 2D for a T=Z=1 crop, 3D when a Z-slab is being previewed, etc.
    offset = 0
    if ch_data.ndim == 2:
        block, offset = _label_2d(ch_data, offset)
    elif ch_data.ndim == 3:
        if per_z:
            block = np.zeros(ch_data.shape, dtype=np.uint32)
            for z in range(ch_data.shape[0]):
                block[z], offset = _label_2d(ch_data[z], offset)
        else:
            proj, offset = _label_2d(ch_data.max(axis=0), offset)
            block = np.broadcast_to(proj, ch_data.shape).astype(np.uint32)
    else:
        raise ValueError(f'unexpected channel data rank {ch_data.ndim}')

    block = np.reshape(block, block_shape)
    has_signal, why = _region_signal(ctx.im_path, ctx.bounds, tile)
    preview_path = _stage_labels_store(
        block, axes, full_shape, ctx.bounds, ctx.task_dir, ctx.value_name, im_path=ctx.im_path)
    return {
        'counts': {'base': int(offset)},
        'passes': [],
        'hasSignal': has_signal,
        'noSignalWhy': why,
        'layers': [_layer_disk('labels', 'Preview', ctx.value_name, preview_path, axes, full_shape)],
    }


def _preview_split_tissues(ctx):
    """The tissues `editImages.splitTissues` would cut, numbered as the run numbers its images.

    The one backend that ignores the visible region: tissues are found on a low-resolution level of
    the WHOLE image (`tissue_split_utils.detect_tissues`, the run's own derivation), and a preview of
    part of a slide would number and split differently. Cheap regardless — a few seconds on a
    60-channel slide scan. The mask is staged full-image at every pyramid level, so the viewer shows
    it at any zoom; each tissue is its own label, i.e. its own colour."""
    from cecelia.utils import tissue_split_utils

    p = ctx.params
    px_um = ctx.dim_utils.im_physical_size_um('x', default=None)
    if not px_um:
        raise ValueError('pixel size not set — set it in the image metadata so areas and gaps mean µm')
    chs = p.get('channelIndices')
    det = tissue_split_utils.detect_tissues(
        ctx.levels, ctx.dim_utils, px_um, tissue_split_utils.SplitParams.from_dict(p),
        channels=[int(c) for c in chs] if chs else None)
    axes = [ax for ax in ctx.dim_utils.im_dim_order if ax != 'C']
    full_shape = [int(ctx.axis_len.get(ax, 1)) for ax in axes]
    path = _stage_detection_labels(det, axes, full_shape, ctx.task_dir, ctx.value_name, ctx.im_path)
    return {
        'counts': {'base': len(det.tissues)},
        'countNoun': 'tissue',
        'wholeImage': True,
        'passes': [],
        'derived': {'tissues': [t.as_dict() for t in det.tissues]},
        'region': {'Y': [0, int(det.full_yx[0])], 'X': [0, int(det.full_yx[1])]},
        'layers': [_layer_disk('labels', 'Preview', ctx.value_name, path, axes, full_shape)],
    }


def _preview_region_edge(ctx):
    """The shape `spatialAnalysis.regionEdge` would measure from — the run's own `region_mask` on the
    same centroids, radius and hole setting — as a whole-image mask, one colour per piece, so the radius
    and Fill holes can be judged before the run. Its outline is the boundary line the run draws.

    The current frame only on a timecourse; on a stack, the 3D shape cut at the current plane and shown
    on every plane (`fallback2d`). The cells come from the cell table, not the pixels."""
    from scipy import ndimage as ndi
    from cecelia.utils import region_edge_utils as reu
    from cecelia.utils.label_props_utils import LabelPropsView, scale_centroids
    from cecelia.utils.tissue_split_utils import Detection

    p = ctx.params
    sizes = [float(v) for v in p['physicalSizes']]
    close_um, fill = float(p['closeRadius']), bool(p['fillHoles'])
    view = LabelPropsView(p['propsPath']).only_centroid_cols()
    d = view.as_df(); ccols = view.centroid_columns(order=['z', 'y', 'x']); tcols = view.temporal_columns(); view.close()
    if tcols and tcols[0] in d.columns:
        d = d[d[tcols[0]].to_numpy() == _preview_t(ctx)]
    has_z = 'centroid_z' in ccols and int(ctx.axis_len.get('Z', 1)) > 1
    if not has_z:
        ccols = [c for c in ccols if c != 'centroid_z']
    labels = d['label'].to_numpy(dtype=np.int64)
    sel = np.ones(len(labels), bool) if p.get('regionLabels') is None else \
        np.isin(labels, np.asarray(p['regionLabels'], dtype=np.int64))
    coords = scale_centroids(d, sizes)[ccols].to_numpy(dtype=np.float64)
    size_of = {'centroid_z': sizes[0], 'centroid_y': sizes[1], 'centroid_x': sizes[2]}
    axis_of = {'centroid_z': 'Z', 'centroid_y': 'Y', 'centroid_x': 'X'}
    extent = [int(ctx.axis_len.get(axis_of[c], 1)) * size_of[c] for c in ccols]
    # as the run: the border is that of the frame's image, not of the padding drift correction added
    step = reu.grid_step(close_um)
    valid = zarr_utils.read_valid_box(ctx.im_path, timepoint=_preview_t(ctx) if tcols else None)
    n_px = {axis_of[c].lower(): int(ctx.axis_len.get(axis_of[c], 1)) for c in ccols}
    box = reu.image_box_um(valid, list(n_px), n_px, sizes)
    window = reu.frame_window(box, extent, step)
    local = coords - reu.window_origin(window, step)
    in_frame, step = reu.region_mask(local[sel], extent, close_um, fill, window,
                                     others_um=local[~sel], box_um=box)
    mask = np.zeros(reu.grid_shape(extent, step), bool)
    mask[window] = in_frame
    plane = mask
    if has_z:                                    # the 3D shape at the plane on screen
        z = int(ctx.bounds.get('Z', (0, 1))[0])
        plane = mask[min(int(np.floor(z * sizes[0] / step)), mask.shape[0] - 1)]
    pieces, n = ndi.label(plane)
    full_yx = (int(ctx.axis_len['Y']), int(ctx.axis_len['X']))
    det = Detection(labels=pieces.astype(np.uint32), level=0, factor_yx=(step / sizes[1], step / sizes[2]),
                    full_yx=full_yx, px_um=step, tissues=[])
    axes = [ax for ax in ctx.dim_utils.im_dim_order if ax != 'C']
    full_shape = [int(ctx.axis_len.get(ax, 1)) for ax in axes]
    path = _stage_detection_labels(det, axes, full_shape, ctx.task_dir, ctx.value_name, ctx.im_path)
    out = {
        'counts': {'base': int(n)},
        'countNoun': 'piece',
        'wholeImage': True,
        'passes': [],
        'derived': {'regionCells': int(sel.sum()), 'gridUm': step,
                    'fracInSmallPieces': reu.frac_in_small_pieces(in_frame, step, local[sel])},
        'region': {'Y': [0, full_yx[0]], 'X': [0, full_yx[1]]},
        'layers': [_layer_disk('labels', 'Preview', ctx.value_name, path, axes, full_shape)],
    }
    if has_z:
        out['fallback2d'] = True
    return out


def _stage_detection_labels(det, axes, full_shape, task_dir, value_name, im_path):
    """`_stage_labels_store` for a mask that covers the WHOLE image but exists only at the detection
    level: every pyramid level is filled nearest-neighbour from `det.labels`, in row bands, so level 0
    of a 55k × 25k slide never sits in RAM. Same path, geometry and lifecycle as the region store."""
    from cecelia.utils import tissue_split_utils
    _PREVIEW_TASK_DIRS.add(task_dir)
    labels_dir = os.path.join(task_dir, 'labels')
    os.makedirs(labels_dir, exist_ok=True)
    final_path = os.path.join(labels_dir, f'{value_name}{_PREVIEW_LABEL_SUFFIX}')

    enc = zarr_utils.store_encoding_of(im_path)
    fmt, separator = enc.get('zarr_format', 2), enc.get('separator')
    nscales = len(zarr_utils.open_as_zarr(im_path, as_dask=False)[0])
    xy = zarr_utils.store_xy_tile(im_path) or zarr_utils.DEFAULT_XY_TILE
    axes_up = [str(a).upper() for a in axes]
    yi, xi = axes_up.index('Y'), axes_up.index('X')
    with zarr_utils.staged_store(final_path) as staging:
        g = zarr.open_group(staging, mode='w', zarr_format=fmt)
        zarr_utils.write_multiscales_attrs(g, zarr_utils.multiscales_metadata(axes_up, nscales), fmt)
        for lv in range(nscales):
            stride = 2 ** lv
            shape = tuple(-(-n // stride) if ax in ('Y', 'X') else n
                          for ax, n in zip(axes_up, full_shape))
            chunks = tuple(min(shape[i], xy) if ax in ('Y', 'X') else 1
                           for i, ax in enumerate(axes_up))
            arr = g.create_array(str(lv), shape=shape, chunks=chunks, dtype=det.labels.dtype,
                                 fill_value=0,
                                 **zarr_utils._codec_kwargs('labels', fmt, separator=separator))
            xs = np.arange(shape[xi]) * stride
            band = max(chunks[yi], (1 << 24) // max(shape[xi], 1) // chunks[yi] * chunks[yi])
            for y0 in range(0, shape[yi], band):
                y1 = min(shape[yi], y0 + band)
                block = tissue_split_utils.labels_block(
                    det.labels, det.factor_yx, np.arange(y0, y1) * stride, xs)
                expand = [np.newaxis] * len(axes_up)
                expand[yi], expand[xi] = slice(None), slice(None)
                block = block[tuple(expand)]                 # NGFF: Y always precedes X
                sl = [slice(None)] * len(axes_up)
                sl[yi] = slice(y0, y1)
                arr[tuple(sl)] = np.broadcast_to(
                    block, tuple(shape[i] if ax not in ('Y', 'X') else block.shape[i]
                                 for i, ax in enumerate(axes_up)))
    return final_path


_BACKENDS = {
    'segment.cellpose': _preview_cellpose,
    'segment.cellposeMeasure': _preview_cellpose,
    'segment.coastal': _preview_coastal,
    'segment.coastalMeasure': _preview_coastal,
    'segment.ridges': _preview_ridges,
    'segment.ridgesMeasure': _preview_ridges,
    'opticalFlow.inspect': _preview_flow_inspect,
    'opticalFlow.probability': _preview_flow_probability,
    'cleanupImages.afCorrect': _preview_af,
    'cleanupImages.smooth': _preview_smooth,
    'editImages.splitTissues': _preview_split_tissues,
    'spatialAnalysis.regionEdge': _preview_region_edge,
}


def preview(msg):
    im_path = msg['imPath']
    task_dir = msg['taskDir']
    value_name = str(msg.get('outputValueName', 'preview'))
    region = msg.get('region') or {}
    params = dict(msg.get('params') or {})
    fun_name = str(msg.get('funName', 'segment.cellpose'))

    backend = _BACKENDS.get(fun_name)
    if backend is None:
        raise ValueError(f'no preview backend for {fun_name!r}; '
                         f'known: {sorted(_BACKENDS)}')

    levels, dim_utils = STATE.image(im_path)
    axis_len = _axis_lengths(dim_utils)
    bounds, fallback2d = slice_utils.preview_region_bounds(
        region.get('xy') or {}, region.get('z'), region.get('t'),
        axis_len, ndisplay=int(region.get('ndisplay', 2)))
    if 'X' not in bounds or 'Y' not in bounds:
        raise ValueError(f'empty preview region: {region.get("xy")!r}')

    ctx = PreviewContext(im_path, task_dir, value_name, params, levels, dim_utils,
                         axis_len, bounds, fallback2d,
                         given_names=msg.get('channelNames'), compare=msg.get('compare'))
    out = backend(ctx)
    out.setdefault('hasSignal', True)
    out.setdefault('noSignalWhy', '')
    # a backend that previews more than the view (the whole slide) reports its own region
    out.setdefault('region', {ax: list(v) for ax, v in bounds.items()})
    out['fallback2d'] = fallback2d or bool(out.get('fallback2d'))
    out['valueName'] = value_name
    out['funName'] = fun_name
    return out


#: The one GPU host stills render on, built by the first `render` and kept: its device and compiled
#: pipelines are the start-up a still would otherwise pay. Renders take turns on it.
_RENDER_HOST = None
_RENDER_LOCK = threading.Lock()
#: Previews keep running one at a time, as they did on the event loop.
_PREVIEW_LOCK = threading.Lock()


def render(msg):
    """Stills: `render_animation_run.render_stills` on the kept host. The request's volume and labels
    are dropped after, so an idle worker holds the pipelines, not the last image."""
    global _RENDER_HOST
    from cecelia.utils import wgpu_host
    from cecelia.writers import render_animation_run
    if _RENDER_HOST is None:
        _RENDER_HOST = wgpu_host.MipHost()
    try:
        # stdout: the backend tees it to the log rail
        return render_animation_run.render_stills(msg["params"], _RENDER_HOST, script_utils.StdoutLogger())
    finally:
        _RENDER_HOST.set_volume(np.zeros((1, 1, 1, 1), np.uint16))
        _RENDER_HOST.set_labels(None)


def _command_lock(kind):
    return _RENDER_LOCK if kind == "render" else None if kind == "ping" else _PREVIEW_LOCK


def execute_command(msg):
    kind = msg.get("type", "")
    if kind == "ping":
        return {"type": "ok", "protocol": PROTOCOL, "env": ENV_NAME, "backends": sorted(_BACKENDS)}
    if kind == "render":
        return {"type": "ok", "paths": render(msg)}
    if kind == "preview":
        return {"type": "ok", **preview(msg)}
    if kind == "cleanup":
        # Toggle-off / stop path — the API calls this before killing the worker so a subsequent
        # session doesn't inherit a stale scratch store on the slab route. Both label previews AND
        # AF image previews get swept; both are keyed off `{task_dir}`.
        task_dir = str(msg.get("taskDir") or "")
        _sweep_preview_labels(task_dir)
        _sweep_preview_af(task_dir)
        _PREVIEW_TASK_DIRS.discard(task_dir)
        return {"type": "ok"}
    raise ValueError(f"unknown command: {kind!r}")


def _execute_locked(msg):
    lock = _command_lock(msg.get("type", ""))
    if lock is None:
        return execute_command(msg)
    with lock:
        return execute_command(msg)


async def handle(ws):
    async for raw in ws:
        try:
            # Off the event loop, so a render and a preview (or a ping) are not queued behind each other.
            reply = await asyncio.to_thread(_execute_locked, json.loads(raw))
        except Exception as e:                       # never let one bad request kill the worker
            traceback.print_exc()
            reply = {"type": "error", "msg": f"{type(e).__name__}: {e}"}
        await ws.send(json.dumps(reply))


#: The API token (app/src/api_token.jl): handed over by the backend in the env, or read from
#: `<config_dir>/api-token` by a standalone `pixi run preview` (`loopback.api_token`), so this user's
#: backend can drive it. Loopback is shared by every account on the machine, and this worker runs
#: compute over whatever paths it is sent, with YOUR file access — so the handshake must carry
#: `Authorization: Bearer <token>`. No token → every connection is refused: fail closed rather than
#: serve anyone.
_TOKEN = loopback.api_token()


def _authorized(authorization: str | None, token: str = _TOKEN) -> bool:
    import hmac
    return bool(token) and hmac.compare_digest((authorization or "").encode("utf-8"),
                                               f"Bearer {token}".encode("utf-8"))


def _check_token(connection, request):
    from http import HTTPStatus
    if not _authorized(request.headers.get("Authorization")):
        return connection.respond(HTTPStatus.UNAUTHORIZED, "not authorized for this preview worker\n")
    return None


async def main():
    import websockets
    if not _TOKEN:
        print("preview worker: no CECELIA_API_TOKEN — refusing every connection", flush=True)
    async with websockets.serve(handle, HOST, PORT, max_size=WS_MAX_SIZE,
                                process_request=_check_token):
        print(f"preview worker ready on ws://{HOST}:{PORT}", flush=True)
        await asyncio.Future()


def _backend_gone():
    print("preview worker: the backend that launched it is gone — exiting", flush=True)
    _atexit_sweep()   # os._exit skips atexit


if __name__ == "__main__":
    # Launched by the backend: exit with it, by any route (`lifeline`) — nothing else would stop an
    # orphan, which then holds VRAM and the port. A standalone `pixi run preview` is not watched.
    lifeline.exit_with_parent(on_exit=_backend_gone)
    asyncio.run(main())
