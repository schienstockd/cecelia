"""Compare two label images of the same region: which cells both have, and their outlines as SVG paths.

Used by the task preview's model comparison (`preview/preview_worker.py`): one mask per model, matched
against the model in the form.
"""
import numpy as np
from skimage.measure import approximate_polygon, find_contours, regionprops

from cecelia.utils.segmentation_utils import label_sizes, object_stats, overlap_counts

#: Two cells are the same cell above this overlap (IoU). Above 0.5 a cell can match at most one other,
#: so no assignment step is needed (Kirillov et al. 2019, Panoptic Segmentation, doi:10.1109/CVPR.2019.00963).
MATCH_IOU = 0.5

#: Outline simplification, px. Keeps a path short (a region can hold thousands of cells) at an error
#: below what is visible.
OUTLINE_TOLERANCE = 0.4


def match_labels(ref, other, min_iou=MATCH_IOU):
    """Ids in each image that are the same cell in both: `(ref_ids, other_ids)`, two sets."""
    ref, other = np.asarray(ref), np.asarray(other)
    if ref.shape != other.shape:
        raise ValueError(f'masks differ in shape: {ref.shape} vs {other.shape}')
    if min_iou < 0.5:
        raise ValueError('min_iou below 0.5 allows a cell to match two others')
    inter, ref_n, oth_n, ref_ids, oth_ids = overlap_counts(ref, other)
    i, j = np.nonzero(inter)
    same = inter[i, j] / (ref_n[i] + oth_n[j] - inter[i, j]) > min_iou
    return set(ref_ids[i[same]].tolist()), set(oth_ids[j[same]].tolist())


def outline_path(labels, ids=None):
    """The outlines of `ids` (default all) as ONE SVG path in pixel coordinates: pixel (0, 0) covers
    [0, 1) x [0, 1). Every piece of a cell is drawn, holes included."""
    out = []
    for r in regionprops(np.asarray(labels)):
        if ids is not None and r.label not in ids:
            continue
        y0, x0 = r.bbox[0], r.bbox[1]
        # padded so a cell on the region's edge still closes; -1 undoes the pad, +0.5 is pixel centre → edge
        for c in find_contours(np.pad(r.image, 1).astype(float), 0.5):
            c = approximate_polygon(c, OUTLINE_TOLERANCE)
            if len(c) < 4:
                continue
            pts = [f'{x + x0 - 0.5:.1f} {y + y0 - 0.5:.1f}' for y, x in c[:-1]]
            out.append('M' + 'L'.join(pts) + 'Z')
    return ''.join(out)


def median_diameter(labels, px_um=(None, None)):
    """`(median equivalent diameter, unit)` of the cells, as the run's own QC computes it
    (`object_stats`): µm with a pixel size `(x, y)`, px without one. None with no cells, or when only one
    axis has a size (a diameter would then be in no unit)."""
    stats = object_stats([label_sizes(np.asarray(labels))], (*px_um, None), False)
    pct = stats.get('eqDiameterUm')
    return (pct[50] if pct else None), ('px' if None in px_um else 'µm')


def compare_to(ref, labels):
    """`labels` against `ref` for display: `extra` cells only it has, `missing` cells only `ref` has, and
    the outlines of each group. With `ref=None` (the reference itself) every cell is `same`."""
    labels = np.asarray(labels)
    ids = set(np.unique(labels[labels > 0]).tolist())
    if ref is None:
        return {'cells': len(ids), 'extra': 0, 'missing': 0,
                'paths': {'same': outline_path(labels), 'extra': '', 'missing': ''}}
    ref = np.asarray(ref)
    ref_hit, hit = match_labels(ref, labels)
    missing = set(np.unique(ref[ref > 0]).tolist()) - ref_hit
    return {'cells': len(ids), 'extra': len(ids - hit), 'missing': len(missing),
            'paths': {'same': outline_path(labels, hit), 'extra': outline_path(labels, ids - hit),
                      'missing': outline_path(ref, missing)}}
