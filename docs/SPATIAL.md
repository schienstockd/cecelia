# Spatial steps — what each does beyond its Methods sentence

The **Spatial** tasks (`app/src/tasks/spatialAnalysis/`) and region clustering read cell positions. Each
task's `methodsText` says what a paper's Methods needs; this file holds the behaviour a methods audit found
that a reader of the numbers does not need but a user debugging a result might
(`docs/todo/METHODS_CODE_AUDIT_PLAN.md` → Decision 7). One section per audited step; the audit entries under
`docs/validation/runs/*-methods-audit-*.md` point here. Design of the shared graph:
[`docs/todo/SPATIAL_REGIONS_PLAN.md`](todo/SPATIAL_REGIONS_PLAN.md).

## Neighbour graph (`spatialAnalysis.cellNeighbours`)

The method is the task's `methodsText` (`cellNeighbours.json`). Below it:

- **Positions** are the cell centroids in µm, X and Y, plus Z when the cell table has it. Distances are
  straight lines in that space, so 3D for a stack. An image with no pixel size is refused. A stack with no Z
  spacing isn't: it runs at 1 µm per plane, and the image carries the QC note about the missing spacing
  (`metadata.z_spacing_unknown`).
- **Which cells.** Only the picked cells are in the graph; an unpicked cell is no one's neighbour. All picked
  segmentations go into one graph, so cells of two segmentations can be neighbours. A cell in several picked
  populations counts once. Picking only whole segmentations ("all"), one that an image lacks is left out
  without a message. The graph never links two images.
- **Radius.** A link of exactly the radius is kept, in *Delaunay* and in *Fixed radius*. At one radius both
  leave the same cells without links, because a cell's nearest neighbour is always a Delaunay link. A 3D
  Delaunay mesh has about 14 links per cell before the cut, a 2D one about 6.
- **k nearest neighbours** has no distance limit. The links are one-way: a cell's k nearest need not have it
  among theirs. *Cluster regions* reads each cell's own k; *Interaction matrix*, the QC counts and the viewer
  count a pair once if either cell lists the other. So the mean degree in QC can exceed k.
- **Frames with few cells** get no links: under 3 cells, for kNN k cells or fewer, and for Delaunay in a
  stack under 4 cells or all cells in one Z-plane (in 2D, all on one line). Those cells count as isolated. A defect, #3388. On a still
  image, or with *Per timepoint* off, too few cells for the method stop the run instead.
- **Two cells at exactly the same position** (the same mask in two pooled segmentations): Delaunay leaves one
  of them out, so it has no links. *Fixed radius* and kNN link them.
- **Per timepoint** needs a frame number for every picked segmentation. If one has none, all frames are
  pooled.
- **Fixed windows** link no cells. The grid starts at 0 µm and reaches the outermost picked cell. Its step is
  half a window, and a cell's own window is the one centred on the tile it falls in. A cell lies in two
  windows per axis, or in one in the outer half tile of the grid. Z joins the grid only when the picked cells
  span two windows or more in Z, which is decided per image. Frames are kept, and *Cluster regions* decides
  whether to count per frame. *Interaction matrix* refuses a window graph.
- **QC** warns on a graph without links, on one where at least half the cells have none, and on a mean degree
  under 3.

Pinned by `python/cecelia/tests/test_neighbour_graph_definition.py` (each method against its definition, small
frames), `test_spatial_knn_edges.py`, `test_window_grid_depth.py` and `test_spatial_utils.py`.

## Cell contacts, points (`spatialAnalysis.cellContacts`)

The method is the task's `methodsText` (`cellContacts.json`). Below it:

- **Distance** is between cell centres in µm, X and Y, plus Z when the cell table has it, each axis by its own
  pixel size. Two touching cells are about one cell diameter apart, so the threshold is a centre distance, not a
  gap. A distance equal to the threshold counts. A stack with no Z spacing runs at 1 µm per plane.
- **Only the nearest target cell** is recorded, however far it is. The columns don't say how many are in reach.
- **A cell in both populations** finds itself: 0 µm, in contact, its own label as `contact_id` (#3440). Contacts
  within one population therefore read 100%. *Cell contacts (meshes)* does the same.
- **Targets.** Each picked population gets its own columns. The same population path in several segmentations is
  one target, and `contact_id` doesn't say which segmentation the label is from.
- **No target cell in a frame:** the distance is empty, `contact_id` 0 and `contact` 0, so the cell counts as not
  in contact in a share. Cells outside Population A are empty in every column.
- **A target without any cells** is skipped with a QC warning, and columns from an earlier run stay (#3442).
- **Frame numbers on one side only:** all frames are searched together, and the log says so.
- **A 2D and a 3D segmentation** can't be compared: the run fails.
- **Image border.** Nothing is corrected: a cell near the border can have a nearer partner outside the image.

Pinned by `app/test/suite/spatial_neighbours.jl` (*cellContacts …*) and `harness_interactions.jl` (planted pairs).

## Proximity profile (`spatialAnalysis.proximityProfile`)

The method is the task's `methodsText` (`proximityProfile.json`); the arithmetic is in `proximity_bands.jl` and
`proximity_waves.jl`. Below it:

- **Bands** include their outer edge. A maximum that isn't a multiple of the width shortens the last band.
- **Distance to a structure** is to the centre of its nearest cell, not to its surface. A vessel or follicle
  segmented as one large object is a single point; use a region edge for those.
- **Reference.** With none picked it is every cell of the segmentations that hold counted cells. An image where
  one population is empty can so lose a whole segmentation from it (#3447): pick the reference to avoid that. Counted cells are always added, so a share never exceeds 1. Structure cells are in neither the counts nor the reference.
- **Cells in no band** are in neither share: those without a distance, and those past a maximum. So a maximum
  changes the enrichment of the bands that stay.
- **Enrichment** is log2 of `((n + 0.5) / (band + 0.5)) / ((population + 0.5) / (all + 0.5))`. In a small band this
  lifts rare populations: one with no cell there reads above 0 when the band has fewer than about 0.5 divided by its
  image share, so 50 cells for a 1% population (#3441). Read the cell counts beside it. An empty band has no value.
- **No test.** There is no permutation and no p-value. The image is the unit: a movie's cells are pooled over
  frames within it, and the plots compare images.
- **Peak and the rest** weigh every closed band alike, whatever its cell count. An empty band counts as 0. Onset is
  where 10% of the summed values, from the innermost band out, is reached. Order is by centroid.
- **Density** (region edge only) is cells per band area, summed over frames on a movie. The area of the image
  includes the padding of a drift-corrected movie, which makes the outer bands read low (#3433, was #3436): with half of a
  planted canvas empty, 1,100 instead of 11,100 cells/mm². A tissue outline avoids this. It is drawn from
  the cells, though, so where they are sparse the gaps are not area and the density reads high. Counts are not cut to it.
- **Region edge** distances come from *Distance to region edge*, with its limits. Re-using a region name on a
  second segmentation pairs one outline's areas with another's distances (#3435).
- **Image border.** Nothing is corrected: a cell near the border can be closer to a structure outside the image.
- **QC** warns on bands under 20 reference cells and on a population with no cell in any band.

Pinned by `app/test/suite/proximity_profile.jl`, `proximity_waves.jl`, `proximity_reference_superset.jl` and
`proximity_single_population.jl`.

## Distance to region edge (`spatialAnalysis.regionEdge`)

The method is the task's `methodsText` (`regionEdge.json`); the geometry is in
`python/cecelia/utils/region_edge_utils.py`. Below it:

- **Which cells are measured.** Every cell of the region's segmentation, not of others. The distance is the
  same positive number from inside and outside; `inside` tells them apart. A region of the whole segmentation
  has no `inside` column, as every cell is inside. Plots along an edge show inside as negative.
- **Closing radius.** Two solid blocks of cells join when they are less than about twice the radius apart. Lone
  cells need to be much closer: cells on a square grid join up to about 1.4 times the radius, a single pair
  only when closer still.
- **Grid.** The outline is drawn on a grid of a fifteenth of the closing radius, at least 1 µm. It sits one to
  two grid steps outside the outermost centroids, which is 5 to 10 µm at the default 75 µm radius and up to
  130 µm at 1000 µm. From inside distances read that much longer, from outside that much shorter.
- **Image border.** The outline is extended to a border it comes within 20 µm of, or within one grid step if
  that is larger. Sparse cells leave wider gaps there by chance, and these are closed too. The run's log gives the
  widest gap closed.
  - A gap counts as chance when the region encloses it and at most 20 of the region's cells were expected in it, both
    from their density beside it and from their share of the cells there. So a long strip of empty glass, a side of
    the image the region doesn't reach, and another tissue at the border keep their edge.
  - Another tissue between the region and the border stays outside also when it is thinner than 20 µm: where at least 16
    of the region's cells were expected among the other cells along that stretch and at most a tenth are there. A
    few stray cells, or a layer too short to tell, are still taken in.
  - Other cells within half a cell spacing of the border are not counted as such a layer: a region gated on size
    leaves out the cells the border cuts, and still runs off the image. So a single row of other cells at the
    border is taken in too. In a gap wider than 20 µm they do count: from centroids alone they look like another
    tissue there, so a sparse region gated on size can keep a false edge.
  - An enclosed bay smaller than that is taken for tissue, be it empty glass or a small structure of other cells.
    With cells 25 µm apart that is up to about 110 × 110 µm.
  - In a stack this includes the first and last plane, so tissue that starts deeper has its top surface as an edge.
    A stack no deeper than the cells' spacing is outlined as one layer, in 2D.
  - Of planted images filled with cells 25 to 35 µm apart, about 1 in 100 still gets a false edge, and then a distance
    for every cell. A gap that joins the outside at a real edge is not enclosed and stays: with a real edge in view
    and cells 30 µm apart, 6 of 60 planted images had over 5% of cells more than 60 µm short, 1 of 60 at 25 µm.
    In stacks 15 to 30 µm deep, a population 30 µm apart among other cells had a false edge in about 1 of 20.
    A population 30 µm apart that a size gate leaves without any cell the border cuts had one in 7 of 24 images with
    cells 12 µm wide and 14 of 24 with cells 25 µm wide, and in 11 and 12 of 12 stacks 20 µm deep.
    Cells further apart than about half the closing radius get one more often, as gaps between them
    are then outside: raise the radius. So does the padding around a drift-corrected frame (#3433).
- **Next to the border** the distance is an upper limit: a nearer edge can lie outside the image.
- **Holes.** Only a hole closed on every side is filled. A tear that reaches the image border stays open, and so
  does one that runs through a whole stack (#3434).
- **No distance.** A frame without region cells gives no distance, and all its cells count as outside. A frame
  the region fills gives no distance, and all its cells count as inside. QC warns only when no cell in the whole
  image has one.
- **Z spacing.** Distances are in µm, each axis by its own pixel size. A stack with no Z spacing runs at 1 µm
  per plane. An image with one plane is measured in 2D.
- **Unreadable image file.** The borders on the far sides are then unknown, and edges there count. The log says so.
- **Piece numbers** count the separate parts of the region in one frame. Part 1 in one frame need not be part 1
  in the next.
- **QC, scattered region**, looks at the worst frame. One frame with fewer than 10 region cells is enough.
- **One name, one outline.** The outline is saved per image and name. Running the same name on a second
  segmentation replaces it, but the first segmentation keeps its distances to the old outline (#3435).

Pinned by `python/cecelia/tests/test_region_edge_definition.py` (planted regions), `test_region_edge_utils.py`,
`test_region_edge_frame_gap.py`, `test_region_edge_frame_snap.py`, `test_region_edge_sparse.py`,
`test_region_edge_sparse_review.py`, `test_region_edge_patch_review.py`, `test_region_edge_thin_layer.py`,
`test_region_edge_cut_cells.py`, `test_region_edge_shallow_bay.py` and `app/test/suite/region_edge.jl`.
