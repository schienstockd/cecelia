"""
Measure labels task entry point.

Called by the Julia measureLabels task handler as a subprocess.
Reads label zarrs and the intensity image, computes per-cell morphology and
intensity properties, and writes an AnnData .h5ad file.

Parameter contract (JSON written by Julia):
  imPath            - absolute path to the intensity image .ome.zarr
  taskDir           - metadata directory ({proj}/1/{uid}/)
  outputValueName   - label set name (default 'default')
  labelDir          - absolute path to {task_dir}/labels/
  labelFiles        - list of zarr filenames to load, e.g. ['default.zarr', 'default_nuc.zarr']
  intensityMeasure  - 'mean' or 'median'
  gaussianFilter    - Gaussian sigma for intensity pre-smooth (0 = off)
  extendedMeasures  - bool: trimesh 3D shape descriptors (3D images only)
  timepoints        - 0-based timepoints to measure, or null for all; none holding a cell writes no file
  blockSize         - XY block edge (px) objects are assigned to and measured from
  nThreads          - worker budget (processes), sized by the Julia handler
"""

import sys
import os
# `cecelia.*` resolves via PYTHONPATH=python/, set by the Julia launcher (app/src/py_runner.jl::run_py).

import cecelia.utils.zarr_utils as zarr_utils
import cecelia.utils.ome_xml_utils as ome_xml_utils
import cecelia.utils.script_utils as script_utils
from cecelia.utils.dim_utils import DimUtils
from cecelia.utils.measure_utils import MeasureUtils


def _label_type_from_filename(filename: str, output_value_name: str) -> str:
    """
    Derive the label type from the zarr filename.
    '{outputValueName}.zarr'       → 'base'
    '{outputValueName}_{type}.zarr' → type (e.g. 'nuc')
    """
    stem = filename.replace('.zarr', '')
    prefix = f'{output_value_name}_'
    if stem == output_value_name:
        return 'base'
    if stem.startswith(prefix):
        return stem[len(prefix):]
    return stem


def run(params: dict):
    log = script_utils.get_logfile_utils(params)

    im_path    = params['imPath']
    label_dir  = params['labelDir']
    label_files = params['labelFiles']
    out_vn     = params.get('outputValueName', 'default')

    log.log(f'>> open image: {im_path}')
    # Plain zarr, not dask: every read below goes through `fortify(arr[slice])` per frame, so the
    # dask handle only ever added graph overhead. Measured on a real store (zolIMa/ldYr8J, 0.78 GB):
    # a per-timepoint copy is 2.71 s from zarr vs 6.09 s from dask, at half the peak RSS. See
    # docs/todo/ZARR_STREAMING_PLAN.md -> locked decision 2.
    im_dat, _ = zarr_utils.open_as_zarr(im_path, as_dask=False)

    omexml    = ome_xml_utils.parse_meta(im_path)
    dim_utils = DimUtils(omexml, use_channel_axis=True)
    dim_utils.calc_image_dimensions(im_dat[0].shape, axes=zarr_utils.read_axes(im_path))

    log.log(f'>> dims: {dim_utils.im_dim_order} {dim_utils.im_dim}')

    # Open each label zarr and map to its label type
    label_zarrs: dict = {}
    label_passes: list = []
    label_axes = None
    for fname in label_files:
        fpath = os.path.join(label_dir, fname)
        if not os.path.exists(fpath):
            log.log(f'[WARN] Label file not found, skipping: {fpath}')
            continue
        ltype = _label_type_from_filename(fname, out_vn)
        try:
            # open labels through the shared reader (same as the image above) — a list of
            # multiscale levels; measure_from_zarr takes level 0 (full-res). NOT hand-rolled zarr.
            label_zarrs[ltype], _ = zarr_utils.open_as_zarr(fpath, as_dask=False)
            log.log(f'>> opened label "{ltype}": {fpath}')
        except Exception as e:
            log.log(f'[WARN] Could not open {fpath}: {e}')
            continue
        if ltype == 'base':
            # Which model group found each object, recorded on the store by the segmenter. The BASE
            # store only: a matched `nuc` store's ids were rewritten to the base label they matched,
            # so its own ranges name ids that no longer exist (see `write_label_passes`).
            label_passes = zarr_utils.read_label_passes(fpath)
            label_axes = zarr_utils.store_axes(
                fpath, label_zarrs[ltype][0].ndim,
                [ax for ax in dim_utils.im_dim_order if ax != 'C'])

    if 'base' not in label_zarrs:
        log.log('[ERROR] No base label file found — cannot measure')
        raise SystemExit(1)

    # `nThreads` comes from the Julia handler, sized to the CPU pool's current headroom (and capped
    # at 8). It is spent on worker PROCESSES — see `MeasureUtils.measure_from_zarr`.
    n_workers = max(1, int(params.get('nThreads', 1)))

    gains = zarr_utils.read_intensity_gain(im_path)
    if any(g != 1.0 for g in gains.values()):
        log.log('>> intensities divided by the brightness factor of smoothing: '
                + ', '.join(f'ch{c} {g:.2f}' for c, g in sorted(gains.items())))

    mu = MeasureUtils(params, dim_utils)
    out_path = mu.measure_from_zarr(label_zarrs, im_dat, log, label_passes=label_passes,
                                    n_workers=n_workers, label_axes=label_axes,
                                    intensity_gain=gains)

    if out_path is None and params.get('timepoints') is None:   # some timepoints may hold no cell
        log.log('[ERROR] Measurement returned no output')
        raise SystemExit(1)

    log.log('>> done')


def main():
    params = script_utils.script_params()
    if params is None:
        print('[ERROR] No params file provided (--params missing or not found)', flush=True)
        raise SystemExit(1)
    run(params)


if __name__ == '__main__':
    main()
