"""The array and table halves of *Update measures* (``segment.update_measures``): hand edits written into
a copy of the mask, and what the old cell table held carried onto the one measured from it.

Design: docs/todo/CORRECTION_DIRECT_PLAN.md -> D6. The edits are the row runs of app/src/label_edits.jl.
"""

import numpy as np
import pandas as pd

from cecelia.utils.label_props_utils import is_categorical_obs
from cecelia.utils.measure_utils import AF_PREFIX, is_clipped_obs_column


def apply_edit_runs(levels, axes, planes):
    """Write hand edits into every pyramid level of a label store, in place.

    ``planes`` is ``[{'t', 'z', 'runs': [[x, y, len, before, after], …]}, …]`` in level-0 pixels, runs in
    the order they were made. A level's pixels are every ``2**level``-th level-0 pixel from 0
    (`write_multiscale_pyramid`) — what the viewer drew (`apply_label_edits!`, label_edits.jl).
    """
    for k, arr in enumerate(levels):
        n = 2 ** k
        h, w = arr.shape[axes.index('Y')], arr.shape[axes.index('X')]
        for p in planes:
            hits = []
            for x, y, length, _, after in p['runs']:
                lo, hi = -(-x // n), min((x + length - 1) // n, w - 1)
                if y % n == 0 and y // n < h and lo <= hi:
                    hits.append((y // n, lo, hi + 1, after))
            if not hits:
                continue
            y0, y1 = min(r[0] for r in hits), max(r[0] for r in hits) + 1
            x0, x1 = min(r[1] for r in hits), max(r[2] for r in hits)
            at = {'T': p['t'], 'Z': p['z'], 'Y': slice(y0, y1), 'X': slice(x0, x1)}
            sel = tuple(at[a] for a in axes)
            block = np.asarray(arr[sel])
            if axes.index('Y') > axes.index('X'):
                block = block.T
            for y, lo, hi, after in hits:
                block[y - y0, lo - x0:hi - x0] = after
            arr[sel] = block.T if axes.index('Y') > axes.index('X') else block


def carry_table(old, new, touched, same_mask=False):
    """Stage onto ``new`` (a `LabelPropsView` of the re-measured table) every column, embedding and run
    record only ``old`` has; the caller saves. Raises ``ValueError`` when the two are not of the same mask: a
    cell not in ``touched`` is in one only, or lies elsewhere, so an id no longer means the same cell and its
    track would land on another one; or no such cell is there to compare and the caller doesn't know them to be
    (``same_mask``). Also when ``old`` has a measure ``new``
    lacks: it was measured another way, and swapping would lose it. Corrected intensities (``af_``) are neither
    carried nor missed: they are made again from the new table (`af_cells_write`, af_cells.jl).

    Returns what QC reads: ``nBefore`` / ``nAfter`` / ``nAdded`` / ``nRemoved`` cells, ``nCarried`` columns, and
    ``nOtherChanged``, the cells not in ``touched`` whose measures moved (none should).
    """
    a, b = old.adata, new.adata
    lost = [v for v in a.var_names if v not in set(b.var_names) and not v.startswith(AF_PREFIX)]
    if lost:
        raise ValueError(f'the new table lacks {len(lost)} measure(s) of the old one: {", ".join(lost[:5])}')

    labels = old.labels()
    if not _same_cells(a, b, {str(int(i)) for i in touched}, same_mask):
        raise ValueError('the mask was changed after its cells were measured. Run Measure labels on it, '
                         'then update again; the edits stay')
    carried = [c for c in a.obs.columns if c not in b.obs.columns and not is_clipped_obs_column(c)]
    numeric = [c for c in carried if not is_categorical_obs(a.obs[c])]
    if numeric:
        new.add_obs(pd.DataFrame({'label': labels, **{
            c: pd.Series(a.obs[c].array).to_numpy(dtype=float, na_value=np.nan) for c in numeric}}))
    for c in carried:
        if c not in numeric:
            new.add_categorical_obs(c, labels, [None if pd.isna(v) else v for v in a.obs[c]])
    for k in old.obsm_keys():
        if k not in new.obsm_keys():
            new.add_obsm(k, labels, old.obsm(k))
    new.add_uns({k: v for k, v in a.uns.items() if k not in b.uns})

    before, after = set(labels.tolist()), set(new.labels().tolist())
    same = sorted((before & after) - {int(i) for i in touched})
    cols = [v for v in a.var_names if v in set(b.var_names)]
    changed = 0
    if same and cols:
        index = [str(i) for i in same]
        x, y = _values(a, index, cols), _values(b, index, cols)
        changed = int((~np.isclose(x, y, rtol=1e-4, atol=1e-6, equal_nan=True)).any(axis=1).sum())
    return {'nBefore': len(before), 'nAfter': len(after), 'nAdded': len(after - before),
            'nRemoved': len(before - after), 'nCarried': len(carried), 'nOtherChanged': changed}


def _same_cells(a, b, touched, unless_none):
    ids = [i for i in a.obs_names if i not in touched]
    if set(ids) != {i for i in b.obs_names if i not in touched}:
        return False
    if not ids:
        return unless_none
    x, y = a[ids], b[ids]
    return all(np.allclose(x.obsm[k], y.obsm[k], rtol=0, atol=0.01)            # px, timepoints
               for k in ('spatial', 'temporal') if k in a.obsm and k in b.obsm)


def _values(adata, index, cols):
    x = adata[index, cols].X
    return np.asarray(x.toarray() if hasattr(x, 'toarray') else x, dtype=float)
