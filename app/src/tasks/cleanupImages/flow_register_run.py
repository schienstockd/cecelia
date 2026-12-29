"""
Flow-based per-pixel registration task.

For each z-plane, compute dense Farneback optical flow between the reference
channel of consecutive timepoints, then warp EVERY channel at that (z, t) by
the same flow — cross-channel-consistent per-pixel deformation correction.

Sits between `stackAlign` (per-plane rigid) and `smooth` (temporal denoise) in
the cleanup pipeline. Fixes non-rigid within-frame deformation (a moving
sample being captured row-by-row during a resonant/galvo scan) that neither
rigid frame alignment nor smoothing can undo.

Ref-channel flow is applied to all channels at the same (z, t) — matches
stackAlign's "reference channel drives, others follow" pattern. Runs at
~0.15s per (t, z) so a typical (126 T × 6 Z) volume completes in ~2 minutes.

Parameter contract (JSON written by Julia):
  imPath             - absolute path to input .ome.zarr
  imOutPath          - absolute path to write flow-registered .ome.zarr
  registerChannel    - int, 0-based channel index used to estimate flow
  structuralChannels - list[int], 0-based channel indices copied through unwarped
                       (e.g. SHG/collagen — dense flow across cell-motion channels
                       misidentifies its own signal as sample deformation and shears
                       static structure; excluding structural channels from the warp
                       stops that class of artefact at the source)
  referenceMode      - "previous" | "first"
  winsize            - int, Farneback averaging window
  pyrLevels          - int, Farneback pyramid levels
  maxShiftPx         - float, per-pixel flow-magnitude clamp

Per-frame post-warp reference-vs-warped pearson correlation is measured at
mid-Z and emitted to the QC sidecar (`frameCorrelation`, `unalignedCorrelation`)
as a diagnostic — the delta says whether flow HELPED per frame. Derived from
Galene's frame-quality signal (Warren et al. 2018, eLife 7:e35800;
FrameWarpAligner.cpp:241-243). Galene also uses it to blank failing frames
(:277-278); we ship the metric only — on our first anchor movie (c91ICQ) the
metric confirmed flow uniformly helps and no frame needed to be blanked, so
the gate would have been a knob with nothing to catch. If a future movie shows
a correlation cliff we'll re-open the gate.
"""

import cv2
import numpy as np

# `cecelia.*` resolves via PYTHONPATH=python/, set by the Julia launcher.
# STREAMING-READ-EXEMPT: optical-flow registration reads FRAME PAIRS (ref, moving) per Z, with
# per-channel warping in the same loop. `read_timepoint` returns one full frame at a time;
# there is no "pair" primitive, and the per-plane cv2.remap needs the plane, not the volume.
# The runner assumes a fixed [T, C, Z] axis order (documented in the task JSON).
import cecelia.utils.zarr_utils as zarr_utils
import cecelia.utils.ome_xml_utils as ome_xml_utils
from cecelia.utils.dim_utils import DimUtils
import cecelia.utils.script_utils as script_utils
import cecelia.utils.smooth_utils as smooth_utils
from cecelia.utils.atomic_io import write_json_atomic


_FARNEBACK_FIXED = dict(pyr_scale=0.5, iterations=3, poly_n=5, poly_sigma=1.2,
                        flags=cv2.OPTFLOW_FARNEBACK_GAUSSIAN)


def _flow(prev, curr, winsize, pyr_levels, scale=1.0):
    """`scale` is `smooth_utils.estimate_flow_scale`'s: the solver finds no motion in dim raw counts."""
    return cv2.calcOpticalFlowFarneback(
        np.asarray(prev, dtype=np.float32) * scale,
        np.asarray(curr, dtype=np.float32) * scale,
        None, _FARNEBACK_FIXED['pyr_scale'], pyr_levels, winsize,
        _FARNEBACK_FIXED['iterations'], _FARNEBACK_FIXED['poly_n'],
        _FARNEBACK_FIXED['poly_sigma'], _FARNEBACK_FIXED['flags'],
    )


def _pearson_masked(a, b, mask=None):
    """Pearson correlation over `mask` == True, else full arrays. Returns 0.0
    on empty selection or zero variance (a correlation on constant data is
    undefined; treat as 'no evidence of alignment')."""
    if mask is not None:
        a = a[mask]
        b = b[mask]
    if a.size < 2:
        return 0.0
    a = a.astype(np.float64, copy=False)
    b = b.astype(np.float64, copy=False)
    a_ = a - a.mean()
    b_ = b - b.mean()
    denom = np.sqrt((a_ * a_).sum() * (b_ * b_).sum())
    if denom == 0:
        return 0.0
    return float((a_ * b_).sum() / denom)


def run(params):
    log = script_utils.get_logfile_utils(params)

    im_path         = params['imPath']
    im_out_path     = params['imOutPath']
    register_channel = script_utils.channel_index(
        params.get('registerChannel'), 'registerChannel', 'flow_register.jl')
    structural_channels = frozenset(script_utils.channel_indices(
        params.get('structuralChannels'), 'structuralChannels', 'flow_register.jl'))
    reference_mode  = params.get('referenceMode', 'previous')
    winsize         = int(params.get('winsize', 17))
    pyr_levels      = int(params.get('pyrLevels', 5))
    max_shift_px    = float(params.get('maxShiftPx', 16.0))

    if reference_mode not in ('previous', 'first'):
        raise ValueError(
            f'referenceMode must be "previous" or "first", got {reference_mode!r}')

    log.log(f'>> open image: {im_path}')
    im_dat, _ = zarr_utils.open_as_zarr(im_path, as_dask=False)
    omexml    = ome_xml_utils.parse_meta(im_path)
    dim_utils = DimUtils(omexml, use_channel_axis=True)
    dim_utils.calc_image_dimensions(im_dat[0].shape, axes=zarr_utils.read_axes(im_path))

    log.log(f'>> image dims: {dim_utils.im_dim_order} {dim_utils.im_dim}')
    log.log(f'>> reference channel: {register_channel}, mode: {reference_mode}, '
            f'winsize={winsize}, pyr_levels={pyr_levels}, max_shift={max_shift_px} px')
    if structural_channels:
        log.log(f'>> structural channels (passthrough, no warp): '
                f'{sorted(structural_channels)}')

    n_t = dim_utils.dim_val('T')
    n_c = dim_utils.dim_val('C')
    n_z = dim_utils.dim_val('Z')
    H   = dim_utils.dim_val('Y')
    W   = dim_utils.dim_val('X')
    mid_z = n_z // 2

    # Progress: n_t frames + 1 metadata step.
    total = n_t + 1
    log.progress(0, total)

    out_shape = im_dat[0].shape
    out_dtype = im_dat[0].dtype

    # Per-frame flow diagnostics (for the QC sidecar).
    flow_max  = np.zeros(n_t, dtype=np.float32)
    flow_mean = np.zeros(n_t, dtype=np.float32)
    # Post-warp reference-channel pearson correlation at mid-Z, measured over the
    # covered region (pixels where flow was within the maxShiftPx clamp). Emitted
    # as a QC diagnostic — the delta against `unaligned_correlation` says whether
    # flow helped per frame. Galene's frame-quality signal — see Warren et al.
    # 2018 (eLife 7:e35800) and FrameWarpAligner.cpp:241-243. Galene also uses
    # it as a frame gate (:277-278); we ship the metric only, per the plan.
    # Frame 0 is identity by construction (correlation = 1).
    frame_correlation     = np.ones(n_t, dtype=np.float32)
    unaligned_correlation = np.ones(n_t, dtype=np.float32)

    yy, xx = np.mgrid[0:H, 0:W].astype(np.float32)

    # Dim indices to slice into (T, C, Z, Y, X) arrays generically. All the
    # tasks in this dir have used TCZYX ordering; guard so we notice if it
    # ever differs.
    if ''.join(dim_utils.im_dim_order) != 'TCZYX':
        raise ValueError(
            f'flow_register expects TCZYX; got {"".join(dim_utils.im_dim_order)}')

    # One factor for the movie, for estimating the flow only: the pixels that are warped are not scaled.
    flow_scale = smooth_utils.estimate_flow_scale(
        lambda t, c, z: np.asarray(im_dat[0][t, c, z], dtype=np.float32), lambda plane: plane,
        [register_channel], n_t, n_z, lambda t: zarr_utils.read_valid_box(im_path, timepoint=t))
    log.log(f'>> flow guide scaled by {flow_scale:.2f}')

    with zarr_utils.staged_store(im_out_path) as staging:
        group, level0, pchunks = zarr_utils.open_multiscales_for_writing(
            staging, out_shape, out_dtype, dim_utils, nscales=len(im_dat),
            reference_zarr=im_path)

        # First frame is identity by construction.
        level0[0, ...] = im_dat[0][0, ...]
        log.progress(1, total)

        for t in range(1, n_t):
            frame_max = 0.0
            frame_mean_accum = 0.0
            # Captured at z == mid_z for the post-warp correlation metric.
            warped_ref_mid = None
            ref_at_mid = None
            mov_ref_at_mid = None
            over_at_mid = None
            for z in range(n_z):
                if reference_mode == 'first':
                    ref_frame = np.asarray(
                        im_dat[0][0, register_channel, z], dtype=np.float32)
                else:
                    ref_frame = np.asarray(
                        im_dat[0][t - 1, register_channel, z], dtype=np.float32)
                mov_frame = np.asarray(
                    im_dat[0][t, register_channel, z], dtype=np.float32)

                flow = _flow(ref_frame, mov_frame, winsize, pyr_levels, flow_scale)
                mag = np.sqrt(flow[..., 0] ** 2 + flow[..., 1] ** 2)
                frame_max = max(frame_max, float(mag.max()))
                frame_mean_accum += float(mag.mean())

                map_x = xx + flow[..., 0]
                map_y = yy + flow[..., 1]
                over = mag > max_shift_px

                if z == mid_z:
                    # Warped register channel at mid-Z, computed here so the
                    # correlation metric is well-defined even when the register
                    # channel is (unusually) in structuralChannels.
                    warped_ref_mid = cv2.remap(
                        mov_frame, map_x, map_y,
                        interpolation=cv2.INTER_LINEAR,
                        borderMode=cv2.BORDER_REPLICATE,
                    )
                    if over.any():
                        warped_ref_mid = np.where(over, mov_frame, warped_ref_mid)
                    ref_at_mid = ref_frame
                    mov_ref_at_mid = mov_frame
                    over_at_mid = over

                for c in range(n_c):
                    if c in structural_channels:
                        level0[t, c, z] = im_dat[0][t, c, z]
                        continue
                    mov = np.asarray(im_dat[0][t, c, z], dtype=np.float32)
                    warped = cv2.remap(
                        mov, map_x, map_y,
                        interpolation=cv2.INTER_LINEAR,
                        borderMode=cv2.BORDER_REPLICATE,
                    )
                    if over.any():
                        warped = np.where(over, mov, warped)
                    level0[t, c, z] = zarr_utils.cast_to_store(warped, out_dtype)

            flow_max[t]  = frame_max
            flow_mean[t] = frame_mean_accum / n_z

            if warped_ref_mid is not None:
                covered = ~over_at_mid
                frame_correlation[t]     = _pearson_masked(warped_ref_mid, ref_at_mid, covered)
                unaligned_correlation[t] = _pearson_masked(mov_ref_at_mid,  ref_at_mid, None)

            log.progress(1 + t, total)

        log.log(f'>> build pyramid + save: {im_out_path}')
        zarr_utils.write_multiscale_pyramid(group, level0, dim_utils, len(im_dat), list(pchunks))

        log.log('>> save OME-XML metadata')
        ome_xml_utils.save_meta_in_zarr(
            staging, im_path,
            changed_shape=out_shape,
            dim_utils=dim_utils,
        )
        zarr_utils.write_calibration(staging, dim_utils)
        zarr_utils.carry_intensity_gain(im_path, staging)

        # Pass through the source's valid box: flow-register pulls pixels
        # laterally by at most `maxShiftPx` (default 16 px), negligible against
        # a 512+ px frame and much smaller than the drift-canvas expansion the
        # upstream `driftCorrect` recomputes anyway.
        if zarr_utils.carry_valid_box(im_path, staging):
            log.log(f'>> carried valid box from {im_path}')

    # QC sidecar: per-frame flow diagnostics + params echo.
    qc_out_path = params.get('qcOutPath')
    if qc_out_path:
        doc = {
            'dimOrder':             ''.join(dim_utils.im_dim_order),
            'sourceShape':          [int(x) for x in im_dat[0].shape],
            'referenceMode':        reference_mode,
            'winsize':              winsize,
            'pyrLevels':            pyr_levels,
            'maxShiftPx':           max_shift_px,
            'structuralChannels':   sorted(structural_channels),
            'flowMax':              [float(x) for x in flow_max],
            'flowMean':             [float(x) for x in flow_mean],
            'frameCorrelation':     [float(x) for x in frame_correlation],
            'unalignedCorrelation': [float(x) for x in unaligned_correlation],
        }
        write_json_atomic(qc_out_path, doc)
        log.log(f'>> saved flow-register QC: {qc_out_path}')

    log.progress(total, total)
    log.log('>> done')


def main():
    params = script_utils.script_params()
    if params is None:
        print('[ERROR] No params file provided (--params missing or not found)', flush=True)
        raise SystemExit(1)
    run(params)


if __name__ == '__main__':
    main()
