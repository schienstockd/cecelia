"""
The two Python steps of `segment.update_measures` around the measuring (update_measures.jl).

Parameters (JSON written by Julia):
  phase      - 'apply': write the drawn edits into a copy of the mask
               'carry': bring over what only the old cell table has
  apply:  store, copy (paths), axes (used when the store names none), planes (`apply_edit_runs`),
          newCells ([[id, id it was split from, 0 when drawn]], oldest first),
          logId, seq (the mark on the copy), siblings ([{store, copy, derived}]: the nucleus / halo
          masks, which follow), halo ({um, wholeCell, umPerPx} the halo was made with, or null),
          resultFile ({alsoTouched}: the cells whose sibling pixels changed)
  carry:  oldTable, newTable (paths), touched (ids an edit changed), sameMask (the run log
          vouches that oldTable was measured from this mask), resultFile;
          partTable, timepoints when only those were measured: newTable is then made from both, or the
          result is {"needsFull": true} (`splice_timepoints`). {"otherMask": true} with exit code 1 when
          oldTable is not of this mask
"""

import os
import shutil

from cecelia.utils import script_utils, zarr_utils
from cecelia.utils.atomic_io import write_json_atomic
from cecelia.utils.label_props_utils import LabelPropsView
from cecelia.utils.label_sibling_utils import follow_siblings, halo_settings
from cecelia.utils.label_update_utils import OtherMaskError, apply_edit_runs, carry_table
from cecelia.utils.measure_utils import splice_timepoints
from cecelia.utils.segmentation_utils import px_radius


def apply(params, log):
    os.makedirs(os.path.dirname(params['copy']), exist_ok=True)
    siblings = params.get('siblings') or []
    for s in [params, *siblings]:
        shutil.copytree(s['store'], s['copy'])
    levels, _ = zarr_utils.open_zarr(params['copy'], mode='r+')
    axes = zarr_utils.store_axes(params['copy'], levels[0].ndim, params['axes'])
    apply_edit_runs(levels, axes, params['planes'])
    zarr_utils.write_label_passes(params['copy'], zarr_utils.with_new_cells(
        zarr_utils.read_label_passes(params['copy']), params['newCells']))
    zarr_utils.write_label_edits_mark(params['copy'], params['logId'], params['seq'])
    log.log(f'>> edits written into the mask ({len(params["planes"])} plane(s), {len(levels)} level(s))')

    also = set()
    before = zarr_utils.open_zarr(params['store'])[0][0]
    times = sorted({p['t'] for p in params['planes']})
    for s in siblings:
        name = os.path.basename(s['copy'])
        sib, _ = zarr_utils.open_zarr(s['copy'], mode='r+')
        if sib[0].shape != levels[0].shape or zarr_utils.store_axes(s['copy'], sib[0].ndim, axes) != axes:
            log.log(f'[ERROR] {name} is laid out differently from the mask, so it cannot follow the edits')
            raise SystemExit(1)
        halo = None
        if s['derived']:
            h = params.get('halo')
            halo = halo_settings(before, sib[0], axes, times, h and (px_radius(h['um'], h['umPerPx']), h['wholeCell']))
            log.log(f'>> halo of {halo[0]} px' + ('' if h else ', read off the mask: no run on record made it'))
        ids = follow_siblings(before, levels[0], sib, axes, times, halo)
        log.log(f'>> {name} follows: {len(ids)} cell(s) changed')
        also |= ids
    write_json_atomic(params['resultFile'], {'alsoTouched': sorted(also)})


def carry(params, log):
    if params.get('partTable') and not splice_timepoints(
            params['oldTable'], params['partTable'], params['newTable'], params['timepoints'], params['touched']):
        write_json_atomic(params['resultFile'], {'needsFull': True})
        return
    new = LabelPropsView(params['newTable'])
    try:
        result = carry_table(LabelPropsView(params['oldTable']), new, params['touched'],
                             same_mask=params['sameMask'])
    except ValueError as e:
        write_json_atomic(params['resultFile'], {'otherMask': isinstance(e, OtherMaskError)})
        log.log(f'[ERROR] {e}')
        raise SystemExit(1)
    new.save()
    write_json_atomic(params['resultFile'], result)
    log.log(f'>> {result["nCarried"]} column(s) carried over; {result["nAdded"]} cell(s) added, '
            f'{result["nRemoved"]} gone')


def run(params):
    {'apply': apply, 'carry': carry}[params['phase']](params, script_utils.get_logfile_utils(params))


def main():
    params = script_utils.script_params()
    if params is None:
        print('[ERROR] No params file provided (--params missing or not found)', flush=True)
        raise SystemExit(1)
    run(params)


if __name__ == '__main__':
    main()
