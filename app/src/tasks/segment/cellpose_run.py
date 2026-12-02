"""
Cellpose segmentation task entry point.

Called by the Julia cellposeSegment task handler as a subprocess.
Reads params from a JSON file (path passed via --params), runs tiled
cellpose segmentation, and writes labels as multiscale OME-ZARR.

Parameter contract (JSON written by Julia):
  imPath            - absolute path to the input .ome.zarr
  taskDir           - metadata directory ({proj}/1/{uid}/)
  outputValueName   - output subdirectory name (default 'default')
  models            - dict keyed "0","1",…; each entry:
      model           - v4 model name ('cpsam_v2', 'cpsam') or a checkpoint path
      matchAs         - 'base' or 'nuc'
      cellChannels    - 0-based channel indices for cell signal
      nucChannels     - 0-based indices for nucleus signal (optional)
      cellDiameter    - expected cell diameter in µm
      normalise       - percentile for intensity normalisation (default 99.9)
      medianFilter    - median filter kernel size (0 = off)
      gaussianFilter  - gaussian sigma (0.0 = off)
      threshold       - absolute intensity threshold (0 = off)
      stitchThreshold - cellpose z-stitch threshold (0.0 = per-slice 2D)
  blockSize         - XY tile size in pixels, or 'auto' (default: largest that fits)
  overlap           - XY tile overlap in pixels (default 64)
  labelOverlap      - min IoU to join a cell cut by a tile seam (0 = off)
  matchThreshold    - share of a nucleus that must lie inside its cell (default 0.5)
  removeUnmatched   - remove base cells with no matching nuc (default false)
  minCellSize       - remove objects smaller than this AREA in um^2 (0 = off)
  cellSizeMax       - remove objects larger than this AREA in um^2 (0 = off)
  labelExpansion    - expand labels by N um (0 = off)
  labelErosion      - erode labels by N um (0 = off)
  haloSize          - also write {vn}_halo.zarr: labels grown by N um, same ids (0 = off)
  haloWholeCell     - halo keeps the whole grown object instead of the ring (default false)
  clearTouchingBorder - remove cells touching image XY border
  clearDepth        - remove cells touching first/last Z slice (3D only)
  normaliseToWhole  - one intensity window for the whole image (default true); false: one per frame
"""

import sys
import os
# `cecelia.*` resolves via PYTHONPATH=python/, set by the Julia launcher (app/src/py_runner.jl::run_py).
import cecelia.utils.zarr_utils as zarr_utils
import cecelia.utils.ome_xml_utils as ome_xml_utils
import cecelia.utils.script_utils as script_utils
from cecelia.utils.dim_utils import DimUtils
from cecelia.utils.cellpose_utils import CellposeUtils
from cecelia.utils.atomic_io import write_json_atomic


def run(params):
    log = script_utils.get_logfile_utils(params)

    im_path  = params['imPath']

    log.log(f'>> open image: {im_path}')
    # Plain zarr: `predict_from_zarr` uses `read_timepoint` per frame — no dask compute anywhere.
    # (The old user `useDask` toggle was inert once per-timepoint streaming landed; removed.)
    im_dat, _ = zarr_utils.open_as_zarr(im_path, as_dask=False)

    omexml    = ome_xml_utils.parse_meta(im_path)
    dim_utils = DimUtils(omexml, use_channel_axis=True)
    dim_utils.calc_image_dimensions(im_dat[0].shape, axes=zarr_utils.read_axes(im_path))

    log.log(f'>> dims: {dim_utils.im_dim_order} {dim_utils.im_dim}')
    log.log(f'>> models: {sorted(params.get("models", {}).keys())}')

    cp = CellposeUtils(params, dim_utils)
    log.log(f'>> GPU: {cp.gpu_device if cp.use_gpu else "none (CPU)"}')
    log.log(f'>> normalise_to_whole={cp.normalise_to_whole}')   # tiling is logged once resolved

    label_counts = cp.predict_or_stop(im_dat)

    # Bank the objective per-type cell count for QC (the Julia handler reads this and writes the qc/
    # sidecar — same qcOutPath pattern as drift_correct_run.py). Best-effort; never fails the task.
    qc_out_path = params.get('qcOutPath')
    if qc_out_path:
        # `runEnv` rides the same file: the handler copies it into its result → run log `env`.
        write_json_atomic(qc_out_path, {'labelCounts': label_counts,
                                         'objectStats': getattr(cp, 'object_stats', None),
                                         'runEnv': cp.run_env()})
        log.log(f'>> saved segment QC counts: {label_counts}')

    log.log('>> done')


def main():
    params = script_utils.script_params()
    if params is None:
        print('[ERROR] No params file provided (--params missing or not found)', flush=True)
        raise SystemExit(1)
    run(params)


if __name__ == '__main__':
    main()
