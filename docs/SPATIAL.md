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
- **Frames with few cells** link the cells there are. With k cells or fewer, kNN links each cell to all the others.
  Delaunay needs 3 cells in 2D and 4 in a stack, not all in one plane or on one line. Cells short of that are
  triangulated in the plane they span; on a line, each links to the next. The radius cut then applies as usual. A
  cell alone in its frame has no links. A still image, or all frames pooled, follows the same rules. Runs before
  0.2.16 gave such frames no links, and stopped on such a still image.
- **Two cells at exactly the same position** (the same mask in two pooled segmentations): Delaunay leaves one
  of them out, so it has no links, unless all cells of the frame are on one line. *Fixed radius* and kNN link them.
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
- **Only the nearest target cell** is in the columns, however far it is. They don't say how many are in reach.
- **Every tracked target in reach** is also listed, so a contact can be followed per partner
  ([`TRACKING.md`](TRACKING.md) → *Contacts per partner*). *Cell contacts (meshes)* does the same. Contacts run before
  this have no list: run them again.
- **A cell in both populations** never finds itself: it gets its nearest other cell of that target, or no distance
  when it is the only one in its frame. The same label number in another segmentation is another cell. *Cell
  contacts (meshes)* does the same.
- **Targets.** Each picked population gets its own columns. The same population path in several segmentations is
  one target, and `contact_id` doesn't say which segmentation the label is from.
- **No target cell in a frame:** the distance is empty, `contact_id` 0 and `contact` 0, so the cell counts as not
  in contact in a share. Cells outside Population A are empty in every column.
- **A target without any cells** is skipped with a QC warning, also when it is the only one. Columns an earlier run
  wrote for it are emptied: no distance, not in contact. Its approach measures and its list of partners are removed.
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
- **Reference.** With none picked it is every cell of the segmentations the counted populations are in, also where
  one of them is empty in an image. Counted cells are always added, so a share never exceeds 1. Structure cells are
  in neither the counts nor the reference.
- **Cells in no band** are in neither share: those without a distance, and those past a maximum. So a maximum
  changes the enrichment of the bands that stay.
- **Enrichment** is log2 of `(n + 0.5) / (expected + 0.5)`, with expected = the population's share over all bands
  times the band's cells. It is 0 at that share and below 0 in a band with fewer. The 0.5 pulls bands
  with few expected cells towards 0. Read the cell counts beside it. An empty band has no value.
- **No test.** There is no permutation and no p-value. The image is the unit: a movie's cells are pooled over
  frames within it, and the plots compare images.
- **Peak and the rest** weigh every closed band alike, whatever its cell count. An empty band counts as 0. Onset is
  where 10% of the summed values, from the innermost band out, is reached. Order is by centroid.
- **Density** (region edge only) is cells per band area, summed over frames on a movie. The area of the image is
  that of each frame's image, without the padding drift correction added. A tissue outline also leaves out empty
  slide. It is drawn from the cells, though, so where they are sparse the gaps are not area and the density reads
  high. Counts are not cut to it.
- **Region edge** distances come from *Distance to region edge*, with its limits. Each population is divided by the
  areas around its own segmentation's outline. One that spans several segmentations gets no density, and a movie's
  edge run from before outlines held each frame's image gets none over the image. QC says why.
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
    are then outside: raise the radius.
- **Drift padding.** The border is that of each frame's image, from the valid box drift correction saves with the
  image. The *Edit image* steps that move or combine pixels drop that box (Bin, Crop, Flip, the projections,
  Register, Resample Z, Split into tissues), so a drift-corrected movie then counts its whole canvas again, as an
  edge here and as area in *Proximity profile*. The box is one rectangle per frame: the empty corners a rigid
  correction leaves inside it, and the strips a per-plane one does, count as image too.
- **Next to the border** the distance is an upper limit: a nearer edge can lie outside the image.
- **Holes.** A stack is filled plane by plane, so a tear through all planes is filled as in 2D. A tear that reaches
  the image border in X or Y stays open.
- **No distance.** A frame without region cells gives no distance, and all its cells count as outside. A frame
  the region fills gives no distance, and all its cells count as inside. QC warns only when no cell in the whole
  image has one.
- **Z spacing.** Distances are in µm, each axis by its own pixel size. A stack with no Z spacing runs at 1 µm
  per plane. An image with one plane is measured in 2D.
- **Unreadable image file.** The borders on the far sides are then unknown, and edges there count. The log says so.
- **Piece numbers** count the separate parts of the region in one frame. Part 1 in one frame need not be part 1
  in the next.
- **QC, scattered region**, looks at the worst frame. One frame with fewer than 10 region cells is enough.
- **One name on several segmentations.** Each keeps its own outline (`regionEdges/<segmentation>/<name>`). The viewer
  and movies draw them all. Outlines saved before that don't say whose they are: they are used
  for the segmentation whose distances they give at its cells, and for no other.

Pinned by `python/cecelia/tests/test_region_edge_definition.py` (planted regions), `test_region_edge_utils.py`,
`test_region_edge_frame_gap.py`, `test_region_edge_frame_snap.py`, `test_region_edge_sparse.py`,
`test_region_edge_sparse_review.py`, `test_region_edge_patch_review.py`, `test_region_edge_thin_layer.py`,
`test_region_edge_cut_cells.py`, `test_region_edge_shallow_bay.py`,
`app/test/suite/region_edge.jl` and `region_edge_segmentations.jl`.
