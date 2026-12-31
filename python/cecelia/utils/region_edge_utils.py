"""
Where a region's boundary is, from its cells, and how far every cell sits from it.

A region here is a set of cells — the whole tissue (every cell), a region cluster, a gate, aggregated
cells. Its SHAPE is drawn from their centroids alone, never from pixels, so it works on any segmented
image (a split tissue, a crop mid-section, a timecourse) and on any channel panel:

1. the centroids are rasterised on a grid of `step` µm (`close_um / GRID_PER_RADIUS`, at least 1 µm);
2. closed with a disk (2D) or ball (3D) of radius `close_um` — empty space is inside the region unless
   an empty disk of that radius fits in it, so two solid blocks of cells join across almost twice the
   radius, and lone cells only when much closer (the erosion is one step smaller, so no cell is left
   behind as a lone pixel). The closing runs as if the image went on past the frame
   (empty there), so a region running off the frame is not eaten back from that side, and a region
   within `FRAME_SNAP_UM` of the frame is extended to it — it runs off the image there. Sparse cells leave
   wider gaps at the frame, which are closed when they can be chance (`_chance_gaps`);
3. holes are filled when `fill_holes` (default): in a tissue a hole is a tear, not a boundary. In 3D a hole
   closed within a plane is filled in that plane, so a tear through the whole stack is filled as in 2D. A
   hole that reaches the frame in x or y stays open.

"The frame" is the part of the canvas that holds image. Drift correction places each time point on a
larger canvas with empty padding round it: `frame_window` cuts the grid to that time point's image, and
everything here then runs on the cut grid (cell positions relative to its corner).

Then, per cell: `inside` (the cell's grid point is in the shape), `dist` (µm to the boundary, from
whichever side) and `piece` (which connected piece of the shape that boundary belongs to: the one the
cell is in, or outside, the nearest — `edge_fields` holds all three for every grid point). The frame is never boundary: the inside distance is taken with the frame padded as
region, so a cell next to where the tissue leaves the field of view reads the distance to the nearest
edge that IS visible. Near the frame that is an upper bound — the true edge may lie outside the image.

The grid distance is centre-to-centre; half a step is taken off and floored at 0, so a cell on the
boundary reads ~0 rather than one step. The boundary sits one to two steps outside the outermost cell
centroids (5 to 10 µm on the 5 µm grid of the default 75 µm radius), so distances from inside read that
much longer, and from outside that much shorter, than the distance to those centroids.

`edge_contours` turns a 2D shape into the boundary polylines the viewer draws, cut wherever they run
along the frame.
"""
import numpy as np

#: Grid steps per closing radius. 15 keeps a 75 µm radius on a 5 µm grid.
GRID_PER_RADIUS = 15
#: Finest grid step, µm — below this the grid is finer than any centroid's meaning.
MIN_STEP_UM = 1.0


def grid_step(close_um):
    """Grid step (µm) for a closing radius."""
    return max(MIN_STEP_UM, float(close_um) / GRID_PER_RADIUS)


def _ball(r, ndim):
    grids = np.ogrid[tuple(slice(-r, r + 1) for _ in range(ndim))]
    return sum(g * g for g in grids) <= r * r


def _grid_index(coords_um, step, shape):
    idx = np.floor(np.asarray(coords_um, float) / step).astype(int)
    return tuple(np.clip(idx[:, k], 0, shape[k] - 1) for k in range(len(shape)))


def _count(coords_um, step, shape):
    """How many of ``coords_um`` lie at every grid point."""
    coords_um = np.asarray(coords_um, float).reshape(-1, len(shape))
    grid = np.zeros(shape, np.int32)
    if len(coords_um):
        np.add.at(grid, _grid_index(coords_um, step, shape), 1)
    return grid


def grid_shape(extent_um, step):
    """Grid shape covering ``extent_um`` (µm per axis, same order as the coordinates)."""
    return tuple(int(np.ceil(float(e) / step)) + 1 for e in extent_um)


def image_box_um(valid_box, axes, n_px, sizes):
    """``(lo, hi)`` µm per axis (``axes`` e.g. ``['z','y','x']``) of the image on its canvas, from a
    `zarr_utils.read_valid_box`; None when the whole canvas is image. ``n_px`` = the canvas per axis,
    ``sizes`` = µm per pixel ``[z, y, x]``."""
    if valid_box is None:
        return None
    size_of = dict(zip("zyx", sizes))
    px = [valid_box.get(a.upper(), (0, n_px[a])) for a in axes]
    return [(max(lo, 0) * size_of[a], min(hi, n_px[a]) * size_of[a]) for a, (lo, hi) in zip(axes, px)]


def frame_window(box_um, extent_um, step):
    """The part of the `grid_shape` grid that holds image, a slice per axis: ``box_um`` as `image_box_um`
    gives it (None = the whole canvas). Laid out as the grid itself is, one cell past the far side, so a
    box on the grid's steps measures as the same image without padding does."""
    shape = grid_shape(extent_um, step)
    if box_um is None:
        return tuple(slice(0, n) for n in shape)
    out = []
    for (lo, hi), n in zip(box_um, shape):
        start = min(int(np.floor(lo / step)), n - 1)
        out.append(slice(start, max(min(int(np.ceil(hi / step)) + 1, n), start + 1)))
    return tuple(out)


def window_origin(window, step):
    """µm position of a `frame_window`'s corner: subtract it from cell positions to work on the cut grid."""
    return np.array([w.start for w in window], float) * step


#: A region this close to the frame (about a cell: the last centroid never sits ON the frame) runs off
#: the image there, so it is extended to the frame; a wider gap is empty glass and keeps its edge. The
#: least distance, for dense tissue: sparse cells leave wider gaps (`_chance_gaps`).
FRAME_SNAP_UM = 20.0
#: Fewest cells a local density is read from; where fewer are near, it is not known.
SPACING_CELLS = 15
#: … and in the widest window, which at a corner of the image is three quarters outside it.
SPACING_CELLS_WIDEST = 4
#: A pocket at the frame is no chance gap between the region's cells when more than this many were expected
#: in it. Cells placed at random over an image, 25 to 30 µm apart, leave gaps of up to about this size.
GAP_MAX_EXPECTED = 20.0
#: Other cells fill the strip between the region and the frame, as another tissue, when this many of the
#: region's cells were expected among them.
LAYER_MIN_EXPECTED = 16.0
#: The highest share a region is taken to have of the cells beside a gap: one other cell stands for at most
#: 2.3 expected ones. In a region gated on size the few cells cut by the frame are others, all at the frame.
MAX_SHARE = 0.9


def _smooth(a, sigma):
    from scipy import ndimage as ndi
    return ndi.gaussian_filter(a.astype(np.float32), sigma, mode="constant", truncate=3.0)


def _local_density(cells, ground, step, close_um):
    """Cells per grid point of ``ground`` (where the region's cells lie) around every grid point, 0 where too
    few are near to say. The window is the narrowest of a few Gaussians, up to ``close_um`` wide, that holds
    `SPACING_CELLS` cells, so the density of dense tissue does not leak into sparse tissue beside it."""
    out = np.zeros(cells.shape, np.float32)
    for frac in (1.0, 0.7, 0.5, 0.35, 0.25):                 # the narrowest that qualifies is written last
        sigma = [frac * close_um / step] * cells.ndim
        near, area = _smooth(cells, sigma), _smooth(ground, sigma)
        # cells under the window: its effective width is sqrt(4 pi) sigma, and all of an axis thinner than
        # that (a sum along it is sqrt(2 pi) sigma times the smoothed value)
        size = np.prod([((4 if n > (4 * np.pi) ** 0.5 * sg else 2) * np.pi) ** 0.5 * sg for sg, n in zip(sigma, cells.shape)])
        ok = (near * size >= (SPACING_CELLS_WIDEST if frac == 1.0 else SPACING_CELLS)) & (area > 1e-3)
        out[ok] = near[ok] / area[ok]
    return out


def _spacing(density, ground):
    """The cells' spacing (grid steps) around every grid point, 0 where `_local_density` cannot say: the side
    of the square, or cube, that holds one cell. Tissue thinner in z than that is one layer of cells, spaced
    as in 2D."""
    known = density > 0
    dens = np.where(known, density, 1.0)
    out = dens ** (-1.0 / density.ndim)
    if density.ndim == 3:
        out = np.maximum(out, (dens * np.maximum(ground.sum(axis=0), 1)) ** -0.5)
    return np.where(known, out, 0.0)


def _snap_to_frame(mask, step):
    """``mask`` extended straight to the frame, along each axis, wherever the region comes within
    `FRAME_SNAP_UM` of that side — the strip between a region that runs off the image and the frame.
    Per axis, so a thin stack (every plane near its top or bottom) does not grow in x and y.

    On the grid: along each line, when the region's grid point nearest a side lies at most ``k`` steps
    from the frame's grid point (``k = ceil(FRAME_SNAP_UM / step)``), every point between them is set;
    nothing else changes — no strip floats off a region further in, and none grows past the region."""
    k = max(1, int(np.ceil(FRAME_SNAP_UM / step)))
    out = mask.copy()
    for ax, n in enumerate(mask.shape):
        m = min(k + 1, n)                         # the frame's point and the k steps in from it
        before = np.moveaxis(out, ax, 0).copy()   # both ends grow from the same state (they may overlap)
        view = np.moveaxis(out, ax, 0)            # sequential over axes, so corners fill too
        # a point within the k steps is set when a region point lies between it and step k (inclusive)
        view[:m] |= np.logical_or.accumulate(before[:m][::-1], axis=0)[::-1]
        view[n - m:] |= np.logical_or.accumulate(before[n - m:], axis=0)
    return out


# Dilation / erosion by `_ball(r)` through a distance transform: the same ball (every grid point within
# r), but in time linear in the grid. A structuring element's cost grows with the ball's volume — on a
# 3D stack at a fine step (~14k voxels) that took tens of minutes for a few thousand cells.
def _dilate(mask, r):
    """``mask`` dilated by `_ball(r)`: every grid point within ``r`` steps of a set one."""
    from scipy import ndimage as ndi
    if not mask.any():
        return mask.copy()
    d = ndi.distance_transform_edt(~mask)
    return d * d <= r * r + 0.5          # squared distances are integers: exact, no float edge


def _erode(mask, r):
    """``mask`` eroded by `_ball(r)`, everything outside the array unset: a point stays when no unset
    point lies within ``r`` steps. One unset layer around the array stands for all of outside (the
    nearest outside point to any inside one lies in it); the distance transform alone ignores outside."""
    from scipy import ndimage as ndi
    d = ndi.distance_transform_edt(np.pad(mask, 1))[tuple(slice(1, -1) for _ in range(mask.ndim))]
    return d * d > r * r + 0.5


def _close(pts, close_um, step):
    """The cells' grid points closed with a ball of ``close_um``."""
    r = max(1, int(round(close_um / step)))
    # erode one grid step LESS than the dilation: a rasterised disk closing leaves the corner cell of a
    # region as a lone pixel (a separate piece, and a boundary line around it); one step of slack keeps
    # every cell joined to its shape, at the cost of the boundary sitting ≤ one step further out
    # The closing runs on a grid padded past the frame with EMPTY space, wider than the radius: a region
    # cut off by the frame closes as if the image went on (the frame does not erode it), and empty
    # glass between the region and the frame stays empty. Counting the frame as region instead
    # (`border_value=1`) glued any region within ~a radius of the frame to it, erasing that real edge.
    if r > 1:
        pad = r + 1
        closed = _erode(_dilate(np.pad(pts, pad), r), r - 1)
        mask = closed[tuple(slice(pad, pad + n) for n in pts.shape)]
    else:
        mask = _dilate(pts, 1)
    return mask | pts


def _share(cells, others, inside, sigma):
    """The region's share of the cells within ``inside`` around every grid point (``sigma`` grid steps)."""
    own, rest = _smooth(np.where(inside, cells, 0), sigma), _smooth(np.where(inside, others, 0), sigma)
    return np.minimum(own / np.maximum(own + rest, 1e-12), MAX_SHARE)


def _other_layers(closed, strips, coords, rest, sides, step, close_um):
    """The points of ``strips`` (between ``closed`` and the frame) that another tissue fills: along that stretch
    of the frame, `LAYER_MIN_EXPECTED` of the region's cells were expected among the other cells there, from its
    share of the cells beside it, and its share there is at most a tenth of that. Read over windows of
    ``close_um`` and four times that, along the frame.

    Cells within half a cell of the frame don't count: those are the ones the frame cuts, which a region gated
    on size leaves out although it runs off the image. So a single row of other cells is no layer. Half a cell
    is less than a grid step in dense tissue, so it is read from the centroids (``coords`` the region's,
    ``rest`` the others', µm) and the image's ``sides`` (``(lo, hi)`` µm per axis)."""
    out = np.zeros_like(strips)
    share = _share(_count(coords, step, closed.shape), _count(rest, step, closed.shape), closed, close_um / step)
    deepest = max(1, int(np.ceil(FRAME_SNAP_UM / step)))
    for ax in range(closed.ndim):
        for flip in (False, True):
            shape, strip, sh, res = (
                np.flip(a, 0) if flip else a for a in (np.moveaxis(b, ax, 0) for b in (closed, strips, share, out)))
            gap = np.where(shape.any(axis=0), shape.argmax(axis=0), 0)      # steps from the frame to the region
            if not ((gap >= 1) & (gap <= deepest)).any():
                continue
            beside = np.take_along_axis(sh, gap[None], axis=0)[0]
            near = []                                                       # (depth, place) of the cells near this side
            for um in (coords, rest):
                depth = sides[ax][1] - um[:, ax] if flip else um[:, ax] - sides[ax][0]
                k = depth <= FRAME_SNAP_UM
                near.append((depth[k], np.delete(um[k], ax, axis=1)))
            hit = np.zeros(gap.shape, bool)
            for width in (1, 4):
                sigma = width * close_um / step
                size = ((2 * np.pi) ** 0.5 * sigma) ** gap.ndim             # cells under a window of height 1

                def window(um):
                    return _smooth(_count(um, step, gap.shape), sigma) * size
                dens = window(np.concatenate([um for _, um in near])) / (_smooth(np.ones(gap.shape), sigma) * size * step ** gap.ndim)
                spacing = np.zeros(gap.shape)
                for _ in range(4):      # the frame cuts the cells centred up to half a spacing outside it too
                    spacing = ((min(FRAME_SNAP_UM, sides[ax][1] - sides[ax][0]) + spacing / 2) / np.maximum(dens, 1e-9)) ** (1 / closed.ndim)
                deep = [(d, um, d > spacing[_grid_index(um, step, gap.shape)] / 2) for d, um in near]
                for k in range(1, deepest + 1):
                    here = (gap >= k) & (gap <= deepest)
                    if not here.any():
                        break
                    n_own, n_rest = (window(um[ok & (d < k * step)]) for d, um, ok in deep)
                    foreign = n_own <= beside / 10 * (n_own + n_rest)
                    hit |= here & foreign & (-np.log1p(-beside) * n_rest >= LAYER_MIN_EXPECTED)
            at = np.arange(len(shape)).reshape((-1,) + (1,) * gap.ndim)
            res |= strip & hit & (at < gap)
    return out


def _chance_gaps(empty, base, cells, others, step, close_um, density=None, layers=None):
    """The pockets of ``empty`` (what ``base`` leaves out) at the frame that can be a gap between the region's
    cells, where the tissue goes on: connected parts that the region and the frame enclose. None is

    - a part that takes a whole side of the frame, where the region does not reach that side at all;
    - a part in which more of the region's cells were expected than chance leaves out (`GAP_MAX_EXPECTED`;
      it has none with a chance of ``exp(-expected)``), from their density beside it (a long strip of glass,
      or simply the outside) or from their share of the cells beside it and the other cells in it (another
      tissue).

    ``density`` None: parts the plane has judged already, so only the other cells in them count. A part that
    reaches into ``layers`` (`_other_layers`) is none either."""
    from scipy import ndimage as ndi
    lab, n = ndi.label(empty)
    if n == 0:
        return empty
    keep = np.ones(n + 1, bool)
    near = tuple(ndi.distance_transform_edt(~base, return_distances=False, return_indices=True)[(slice(None), empty)])
    if density is not None:
        beside = density[near]
        expected = np.bincount(lab[empty], weights=np.where(beside > 0, beside, np.inf), minlength=n + 1)
        at_frame = np.zeros(n + 1, bool)
        for ax in range(lab.ndim):
            for side in (0, -1):
                here = np.unique(np.take(lab, side, axis=ax))
                at_frame[here] = True
                if len(here) == 1:
                    keep[here] = False
        keep &= at_frame & (expected <= GAP_MAX_EXPECTED)
    if others is not None and others[empty].any():
        share = _share(cells, others, base, close_um / step / 2)[near]
        n_other = np.bincount(lab[empty], weights=others[empty], minlength=n + 1)
        share = np.bincount(lab[empty], weights=share, minlength=n + 1) / np.maximum(np.bincount(lab[empty], minlength=n + 1), 1)
        keep &= -n_other * np.log1p(-share) <= GAP_MAX_EXPECTED
    if layers is not None:
        keep[np.unique(lab[layers])] = False
    keep[0] = False
    return keep[lab]


def _outline(coords, rest, sides, shape, step, close_um):
    """``(mask, snap_um)`` on a grid of ``shape`` from the centroids (µm) of the region's cells, and of the others (or None): the closing of
    the region's, extended to the frame within `FRAME_SNAP_UM`, unless another tissue lies between
    (`_other_layers`), and further where what is left can be a gap between its cells (`_chance_gaps`); and the
    widest gap closed at the frame, or `FRAME_SNAP_UM`.

    A stack no deeper than the cells' spacing is one layer of cells, running off the image above and below,
    so the region is closed in the plane there. A ball would sink in between the cells from beyond the first
    and last plane, and open holes where they meet."""
    from scipy import ndimage as ndi
    cells = _count(coords, step, shape)
    others = None if rest is None else _count(rest, step, shape)
    pts = cells > 0
    closed = _close(pts, close_um, step)
    base, layers = _snap_to_frame(closed, step), None
    if others is not None and others.any():
        layers = _other_layers(closed, base & ~closed, coords, rest, sides, step, close_um)
        base &= ~layers
    # the cells' own ground: without the step the outline reaches past them (the frame is no outline)
    # nor the grid's last layer, which starts at or past the far side of the image
    ground = ndi.binary_erosion(base, border_value=1)
    ground[~np.pad(np.ones([n - 1 for n in ground.shape], bool), [(0, 1)] * ground.ndim)] = False
    ground |= pts
    density = _local_density(cells, ground, step, close_um)
    out = base
    if cells.ndim == 3:
        layer = _spacing(density, ground).max(axis=0) >= cells.shape[0] - 1
        if layer.any():
            flat = _outline(coords[:, 1:], None if rest is None else rest[:, 1:], sides[1:], shape[1:], step, close_um)[0]
            out = base | _chance_gaps(flat & layer & ~base, base, cells, others, step, close_um, layers=layers)
    out = out | _chance_gaps(~out, out, cells, others, step, close_um, density, layers)
    at_frame = out & ~base
    at_frame[(slice(1, -1),) * out.ndim] = False
    if not at_frame.any():
        return out, FRAME_SNAP_UM
    return out, max(FRAME_SNAP_UM, float(ndi.distance_transform_edt(~closed)[at_frame].max() * step))


def region_mask(coords_um, extent_um, close_um=75.0, fill_holes=True, window=None, others_um=None, box_um=None):
    """``(mask, step)``: the region's shape on a grid of ``step`` µm, from its cells' centroids
    (``coords_um``, n × ndim µm, same axis order as ``extent_um``). Empty mask when no cells.
    ``window`` (`frame_window`) = only that part of the grid, whose sides are then the frame;
    ``coords_um`` and ``others_um`` are relative to its corner (`window_origin`), and ``box_um`` is the
    `image_box_um` it was cut to. ``others_um``: the centroids of the cells that are not the region's, which
    tell another tissue at the frame from a gap."""
    return region_shape(coords_um, extent_um, close_um, fill_holes, window, others_um, box_um)[:2]


def region_shape(coords_um, extent_um, close_um=75.0, fill_holes=True, window=None, others_um=None, box_um=None):
    """`region_mask`, and the widest gap (µm) between the region and the frame that was closed:
    ``(mask, step, snap_um)``, at least `FRAME_SNAP_UM`."""
    from scipy import ndimage as ndi            # lazy: scipy.ndimage import is not free
    step = grid_step(close_um)
    if window is None:
        window = frame_window(None, extent_um, step)
    shape = tuple(w.stop - w.start for w in window)
    coords, rest = (None if um is None else np.asarray(um, float).reshape(-1, len(shape)) for um in (coords_um, others_um))
    if not len(coords):
        return np.zeros(shape, bool), step, FRAME_SNAP_UM
    if box_um is None:
        box_um = [(w.start * step, min((w.stop - 1) * step, float(e))) for w, e in zip(window, extent_um)]
    sides = [(lo - o, hi - o) for (lo, hi), o in zip(box_um, window_origin(window, step))]    # µm, from the window's corner
    mask, snap_um = _outline(coords, rest, sides, shape, step, close_um)
    if fill_holes:
        # a stack plane by plane: a tear open at the first and last plane is still closed within each, and a
        # hole closed on every side is closed in every plane it crosses
        mask = ndi.binary_fill_holes(mask) if mask.ndim == 2 else np.stack([ndi.binary_fill_holes(p) for p in mask])
    return mask, step, snap_um


#: A piece of a region's shape holding fewer of its cells than this is a speck — stray cells away from
#: the region's body. Most of a region in specks means its cells are scattered, with no edge to speak of.
SMALL_PIECE_CELLS = 10


def frac_in_small_pieces(mask, step, coords_um):
    """Share of the cells at ``coords_um`` (the region's own) that sit in a piece of ``mask`` holding
    fewer than `SMALL_PIECE_CELLS` of them. 0 for no cells."""
    from scipy import ndimage as ndi
    coords_um = np.asarray(coords_um, float).reshape(-1, mask.ndim)
    if len(coords_um) == 0 or not mask.any():
        return 0.0
    lab = ndi.label(mask)[0][_grid_index(coords_um, step, mask.shape)]
    sizes = np.bincount(lab)
    return float(np.mean(sizes[lab] < SMALL_PIECE_CELLS))


def n_pieces(mask):
    """How many separate pieces the shape falls into — many means the radius is too small for how
    sparse the region's cells are."""
    from scipy import ndimage as ndi
    return int(ndi.label(mask)[1]) if mask.any() else 0


def edge_fields(mask, step):
    """``(signed, piece)`` on the grid of ``mask``: every grid point's signed µm to the boundary (negative
    inside, positive outside; NaN everywhere when the shape has no visible boundary — empty, or covering
    the whole frame) and the piece (`ndi.label`, 1…n) whose edge that distance is to — the piece it lies
    in, or outside, the nearest one (0 everywhere when the shape is empty). The frame is never boundary,
    as `edge_distances` says; this is the field it samples."""
    from scipy import ndimage as ndi
    if not mask.any():
        return np.full(mask.shape, np.nan, np.float32), np.zeros(mask.shape, np.int32)
    lab = ndi.label(mask)[0].astype(np.int32)
    # outside: distance to the nearest region grid point (the frame is simply not region), and which one
    d_out, near = ndi.distance_transform_edt(~mask, sampling=step, return_indices=True)
    piece = lab[tuple(near)]
    if mask.all():
        return np.full(mask.shape, np.nan, np.float32), piece
    # inside: distance to the nearest non-region grid point, the frame padded as region
    d_in = ndi.distance_transform_edt(np.pad(mask, 1, constant_values=True), sampling=step)
    d_in = d_in[tuple(slice(1, -1) for _ in range(mask.ndim))]
    # centre-to-centre on the grid: half a step off, floored at 0 (module docstring)
    signed = np.where(mask, -np.maximum(d_in - step / 2.0, 0.0), np.maximum(d_out - step / 2.0, 0.0))
    return signed.astype(np.float32), piece


def sample_grid(field, step, coords_um):
    """``field``'s value at each of ``coords_um`` (n × ndim µm): the grid cell the point falls in."""
    coords_um = np.asarray(coords_um, float).reshape(-1, field.ndim)
    return field[_grid_index(coords_um, step, field.shape)] if len(coords_um) else field[:0].ravel()


def edge_distances(mask, step, coords_um, fields=None):
    """``(inside, dist)`` for cells at ``coords_um``: inside the shape (bool) and µm to its boundary
    from either side. ``dist`` is NaN for every cell when the shape has no visible boundary (empty, or
    covering the whole frame). ``fields`` = `edge_fields(mask, step)` when the caller already has them
    (the piece of each cell is `sample_grid` of its second)."""
    coords_um = np.asarray(coords_um, float).reshape(-1, mask.ndim)
    if len(coords_um) == 0:
        return np.zeros(0, bool), np.zeros(0)
    signed, _ = fields if fields is not None else edge_fields(mask, step)
    return sample_grid(mask, step, coords_um), np.abs(sample_grid(signed, step, coords_um).astype(np.float64))


def edge_contours(mask2d, step):
    """The boundary of a 2D shape as polylines, µm ``(y, x)`` each (k × 2), with every stretch that runs
    along the image frame removed — the frame is not boundary. Grid cell ``i`` covers
    ``[i·step, (i+1)·step)``, so a contour at grid coordinate ``c`` is at ``(c + 0.5)·step`` µm. Each line
    is simplified to within half a grid step (Douglas–Peucker, `skimage.measure.approximate_polygon`)."""
    from skimage.measure import find_contours, approximate_polygon   # lazy
    h, w = mask2d.shape
    out = []
    if not mask2d.any():
        return out
    for c in find_contours(np.pad(mask2d, 1, constant_values=False).astype(np.uint8), 0.5):
        c = c - 1.0
        on_frame = (c[:, 0] < 0) | (c[:, 0] > h - 1) | (c[:, 1] < 0) | (c[:, 1] > w - 1)
        start = None
        for i, f in enumerate(np.append(on_frame, True)):
            if not f and start is None:
                start = i
            elif f and start is not None:
                if i - start > 1:
                    out.append((approximate_polygon(c[start:i], tolerance=0.5) + 0.5) * step)
                start = None
    return out
