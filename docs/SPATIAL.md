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
  that is larger. In a stack this includes the first and last plane, so tissue that starts deeper than that has
  its top surface as an edge. Two cases count the border as an edge although the tissue goes on: cells further
  apart than about 15 µm, more often the sparser they are (#3432), and the padding around a drift-corrected
  frame (#3433).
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
`test_region_edge_frame_gap.py`, `test_region_edge_frame_snap.py` and `app/test/suite/region_edge.jl`.
