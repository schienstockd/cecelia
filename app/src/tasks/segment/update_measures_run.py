"""
The two Python steps of `segment.update_measures` around the measuring (update_measures.jl).

Parameters (JSON written by Julia):
  phase      - 'apply': write the drawn edits into a copy of the mask
               'carry': bring over what only the old cell table has
  apply:  store, copy (paths), axes (used when the store names none), planes (`apply_edit_runs`),
          logId, seq (the mark on the copy)
  carry:  oldTable, newTable (paths), touched (ids an edit changed), sameMask (the run log
          vouches that oldTable was measured from this mask), resultFile;
          partTable, timepoints when only those were measured: newTable is then made from both, or the
          result is {"needsFull": true} (`splice_timepoints`)
"""

import os
import shutil

from cecelia.utils import script_utils, zarr_utils
from cecelia.utils.atomic_io import write_json_atomic
from cecelia.utils.label_props_utils import LabelPropsView
from cecelia.utils.label_update_utils import apply_edit_runs, carry_table
from cecelia.utils.measure_utils import splice_timepoints


def apply(params, log):
    os.makedirs(os.path.dirname(params['copy']), exist_ok=True)
    shutil.copytree(params['store'], params['copy'])
    levels, _ = zarr_utils.open_zarr(params['copy'], mode='r+')
    axes = zarr_utils.store_axes(params['copy'], levels[0].ndim, params['axes'])
    apply_edit_runs(levels, axes, params['planes'])
    zarr_utils.write_label_edits_mark(params['copy'], params['logId'], params['seq'])
    log.log(f'>> edits written into the mask ({len(params["planes"])} plane(s), {len(levels)} level(s))')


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
