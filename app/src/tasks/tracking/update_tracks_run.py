"""
The Python steps of writing track edits (update_tracks.jl) that the measuring in Julia does not cover.

Parameters (JSON written by Julia):
  phase  - 'check': is the cell table of this mask, ids and centres
           'carry': bring over what only the old per-track table has, when the tracks kept their cells
  check:  store, table (paths), axes (used when the store names none), timepoints (null: all),
          resultFile ({sameMask})
  carry:  oldTable, newTable (paths of the per-track tables)
"""

from cecelia.utils import script_utils, zarr_utils
from cecelia.utils.atomic_io import write_json_atomic
from cecelia.utils.label_props_utils import LabelPropsView
from cecelia.utils.label_update_utils import carry_track_table, table_is_of_mask


def check(params, log):
    arr = zarr_utils.open_zarr(params['store'])[0][0]
    axes = zarr_utils.store_axes(params['store'], arr.ndim, params['axes'])
    same = table_is_of_mask(arr, axes, LabelPropsView(params['table']), params['timepoints'],
                            progress=log.progress)
    write_json_atomic(params['resultFile'], {'sameMask': same})


def carry(params, log):
    new = LabelPropsView(params['newTable'])
    n = carry_track_table(LabelPropsView(params['oldTable']), new)
    new.save()
    log.log(f'>> {n} column(s) of the tracks carried over')


def run(params):
    {'check': check, 'carry': carry}[params['phase']](params, script_utils.get_logfile_utils(params))


def main():
    params = script_utils.script_params()
    if params is None:
        print('[ERROR] No params file provided (--params missing or not found)', flush=True)
        raise SystemExit(1)
    run(params)


if __name__ == '__main__':
    main()
