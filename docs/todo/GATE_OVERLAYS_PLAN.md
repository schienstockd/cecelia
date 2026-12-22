# Overlays on the gating plot — populations, segmentations, images and treatments on one gate

**Status:** in progress · P1 + P2 built (branches `feat/gate-overlays-p1`, `feat/gate-overlays-p2`; the
durable part is in `docs/POPULATION.md` → *Overlays on a gating plot*); P3 not started. The **Check**s
(KiTRYL on the lab box) not yet run. Plan review rounds 1–3 folded in.

## Goal

Put cells from **another population, another segmentation, another image or a whole treatment group** on
the gating plot the maintainer is drawing on, on the same axes and transforms, with the plot's gates on
top. The questions it answers:

- "Where does my cut fall on the new segmentation?" (same image, two segmentations)
- "Does this gate hold on the other movies?" (same population, several images)
- "Where do MERTK cells sit against WT on this gate?" (pooled by an image attribute)
- "Is population A where population B is?" (two populations of one tree; this one already exists)

## Why now

The MERTK project on the lab box (`KiTRYL`, Claude session `823e5068…`, 2026-12-16 to 2026-12-21) was
tuning a B-cell segmentation. Every comparison it showed on the Workbench was a matplotlib PNG
(`kind: "scratch"` units): old vs new segmentation per crop, outline comparisons, and finally
"Whole-cell size gate: your cut vs the new segmentation". That last figure is two segmentations'
volume histograms on the `/Kat-/cells` gate's transform with the 0.68 cut drawn. It showed the known
bleb cell falling to 0.65–0.66 at frames 85–88, so the gate drops it during the event. Cecelia had no
plot that could draw that figure, for two reasons:

1. The new segmentations were label stores in a scratch folder, cut from crops, not segmentations
   Cecelia knows. No plot reads them.
2. Even for two real segmentations, no plot puts them on a **gate's** axis with the gate drawn.

Reason 1 is agent behaviour (P1, last bullet). Reason 2 is this plan.

## What exists (read on `origin/main` b9c2dbdc5)

| Piece | What it does today | Where |
|---|---|---|
| Summary plots, `cell_properties` histogram/box/violin | Overlays series = populations × segmentations × images, or images grouped by attribute (`groupAttr`). One measure, plain/log axis; no gate transform, no gate drawn | `docs/PLOTS.md` §1 *Series dimensions*; `app/src/plotDefinitions/cell_properties.json` |
| Gating plot highlighted-population layers | Each highlighted (eye) population of **this** image's **this** segmentation's tree is fetched from `/api/gating/plotdata` with the plot's effective transform specs and drawn as coloured dots (2D) or outline counts (1D). Highlights are scoped: global scope keeps them in the canvas `shared` bag for every plot, local scope in the plot's `PlotState.hl` | `GatePlotPanel.vue` `loadPopLayers` / `plotQ`; `GatingPlots.vue` `panelHL`; `PlotLayers.vue`; `HistogramLayer.vue`; `plots/histGeometry.ts` `histogramView` |
| `/api/gating/plotdata` | Takes `imageUid`, `valueName`, `popType`, `pop`, `x`, `y` and full transform specs, which it uses as sent. Columns are read with `raw_channel_names=true`, so an intensity column is named by channel **index** (`mean_intensity_3`); a missing column comes back as an empty buffer with 200 | `api/src/gating_api.jl` `api_gating_plotdata`, `_xy_pair`; `app/src/gating/popmanager/pop_df.jl` `pop_plot_cols` |
| Channel-name remapping across images | Gate copy and rule preview point each column at the target's column for the same channel **name** (`plan_gating_copy` → `remapped`), give a reason for each skipped image, and keep the source tree's spatial unit with the target's pixel size | `app/src/gating/popmanager/copy.jl`; `match_channel_columns` (`label_props.jl`); `/api/gating/rule-preview` (`api/src/gating_views_api.jl`); `docs/POPULATION.md` → *Copy gating* |
| Missing-column reason | `_missing_column_hint` names why a plot has no values | `api/src/gating_views_api.jl` |
| `MontageId` / `idQ` / `plotQ` | A typed plotdata query that carries its own image, segmentation and pop type | `frontend/src/plots/montage.ts` |
| Gate montage | A grid of read-only gate tiles: the tiles are a tree's **gates** (gating strategy) or **channel pairs** (pairs matrix). One `MontageId` per montage, not one per tile | `components/plots/GateMontage.vue` |
| MCP `gate_plot` | A server-rendered PNG of one image/segmentation/population with its child gates; 2D only (`render_gate_plot_png` has no histogram path; `gate_histogram` returns JSON) | client `mcp/cecelia_mcp/gating_views.py`; route `api/src/gating_views_api.jl` `_gate_plot_picture`; renderer `api/src/gate_plot_render.jl` `render_gate_plot_png` |
| Attribute → image groups | `image_attr_groups` (the attribute join) and its TypeScript twin `attrGroupsOf`. `/api/plots/attrs` lists names and values only, no uids | `app/src/model/set.jl`; `frontend/src/plots/series.ts` |
| Population picker across images | `SeriesPicker` lists populations across the selected images, grouped by segmentation, with a reorderable pick-order strip (`ChipSelect`) | `components/canvas/SeriesPicker.vue`; `plots/series.ts` |
| Evenly strided downsample | Deterministic `_downsample(vals, cap)` | `app/src/plotting/plot_data.jl` |

So the layer drawing, the transform echo and the name remapping all exist. What's missing is a layer
that names a population on **another** image or segmentation, with its columns remapped by name.

## How FlowJo does it (the model we follow)

- **Layout Editor overlays:** drag populations from any sample onto one plot; each is a layer in its
  own colour, named by sample + population. Layers can be reordered.
- **Histograms:** overlays default to **Normalized to Mode** (each curve scaled to its own peak), with
  an optional **offset** (staggered curves, a ridgeline).
- **Dot plots:** each layer a colour; dots, contour or density per layer; gates shown for the base
  layer.
- **Iterate by sample / keyword:** build once, redraw per sample or per keyword value.
- **Pooling is explicit:** you **concatenate** samples into a new one, usually after downsampling each
  to equal events so one big sample doesn't dominate. Drawing never pools by itself.
- **Population Comparison** scores how different two histograms are (Overton, Kolmogorov–Smirnov,
  Chi-squared T(x)).

## Decisions (2026-12-21)

1. **The gating plot is the host**, not a new summary spec. The figure people need has a gate on it,
   and only the gating plot draws gates on their own transform. (`docs/ANALYSIS.md`: the gating page is
   deliberately not registry-hosted; this keeps it so. A board host is P3.)
2. **A layer is a `MontageId` + `pop`** (`plots/montage.ts`: image, segmentation, pop type). Montage's
   `idQ` / `plotQ` gain the optional ref ids; the overlay fetch passes the panel's own flags
   (`fromZero = axisFromZero`, `autoLinear = true`) so base, highlights and overlays are asked for the
   same way. (Moving the panel's base and highlight fetches onto montage's builder is a follow-up
   cleanup, not P1.) From P2 a layer may instead
   name an attribute value. **Highlights stay separate**: `hl` keeps its global/local scope and stays the
   same-tree "backgating" source; overlays are a per-plot list (`PlotState`, local only). Both feed one
   draw path (`PlotLayers` / `HistogramLayer`), highlights first.
3. **Layers use the base plot's effective transform specs** (`effXs` / `effYs`, as `loadPopLayers`
   already sends), so a logicle `T` or asinh cofactor is the base image's and every layer lands in the
   gates' coordinate system.
4. **Columns resolve by channel NAME, the way a gate copy does.** A layer on another image or
   segmentation sends the base's `x` / `y` plus the base's ids (`refImageUid`, `refValueName`);
   plotdata remaps them with the same rule as `plan_gating_copy` / rule preview
   (`match_channel_columns`). Without this a layer from an image with a different channel order plots
   the wrong channel with no error. **Spatial axes:** the layer's own tree is left untouched (its
   position gates stay in their own unit, so its cell set doesn't change); the spatial columns
   `pop_plot_cols` returns are converted to the **base** tree's unit afterwards (px ↔ µm with the layer
   image's pixel size). Rule preview's map hook is not the model here: it sets the unit membership is
   computed in, not the unit the values are plotted in.
   *As built (P1):* the ref is three ids — `refImageUid`, `refValueName` and `refPopType` — because the
   base's unit is that of the tree its dots were read in (a region or cluster tree can be in µm while the
   flow tree is in px). And the overlay is **stricter than the copy**: a channel column across two images
   that either image has no name for is refused (the copy reads it by index).
5. **A layer that can't be drawn says why**, from the server: every overlay request carries the ref ids
   (also when they equal the layer's own), and plotdata answers any such request it can't draw with a
   4xx and the reason (channel name missing or ambiguous — the copy's skip reason; column
   not measured — `_missing_column_hint`; population not on that tree; as built, also a channel column
   across two images that either image has no name for). The panel shows one line under
   the legend, like the summary plots' `nSkipped` notice. An empty buffer then only ever means 0 cells.
   An overlay on the **base's own tree** (same `MontageId`) follows a population rename the way `hl`
   does (`watchPopRenames` in `GatingPlots.vue`). That watcher knows only the base tree, so a cross-tree
   overlay is left out of it (otherwise any base edit would drop it, or rename it by a coincidental
   path match); its own tree's rename or delete shows as the "not on that tree" reason.
   For a spatial axis, an uncalibrated layer image on a µm base (or the reverse) is skipped with the
   copy's reason, "no physical pixel size" (`plan_gating_copy`), never drawn in the wrong unit.
6. **1D scaling: one rule on one axis.** *Counts* (default while there are only highlights) or
   *% of mode* (default once any overlay is on). In % of mode, **each source** — the base, or one
   overlay — is divided by its own peak, and a highlighted subset is divided by **its base's** peak, so a
   backgated subset still reads as a share of the base while overlays from other images compare by
   shape. The y axis is 0–100%.
7. **Pooled attribute layers take equal cells per image by default** (FlowJo's concatenate +
   downsample): each image capped at the smallest image's count with the existing `_downsample`
   stride. A toggle turns it off ("all cells").
8. **One layer per image is the default; pooling is a deliberate pick** (an attribute layer), matching
   FlowJo where drawing never pools by itself.
9. **Saved with the plot on the gating page** (`PlotState`, like its axes), so a reload shows the same
   figure. Boards don't have a gating plot to save it in until P3.
10. **Segmentations are compared on the same image.** "Where does my cut fall on the new segmentation"
    means both segmentations of one image. A crop is a different image with a subset of the cells; a
    crop layer on a whole-image base compares different cell sets, so the picker marks such a layer
    "different image" and doesn't call it the same cells.

## Design

### The control

A fifth control row under X / Y / colour / pop: **Overlay**. The layers are chips (colour swatch, short
name, remove, drag to reorder) — the reorderable pick-order strip `SeriesPicker` already has
(`pickedOrderChips`, `plots/series.ts`), removable chips as `.cc-tag` (`docs/ui/PRIMITIVES.md`). A **+**
opens the picker:

- **What:** a population — reuse `SeriesPicker`'s listing of populations across images grouped by
  segmentation if it fits an inline popover; otherwise its data helpers (`plots/series.ts`) behind a
  smaller popover. To decide when building, not a new picker either way.
- **From:** *this image* (default), another image in the set, or *all images where `<attribute>` =
  `<value>`* (P2).
- **Segmentation:** the chosen image's segmentations; the base's one by default.

The chip name is only what differs from the base: `new seg`, `tCyE8b`, `MERTK`, `new seg · /Kat-/cells`.
Hovering a chip gives the full image · segmentation · population.

### Drawing

- **2D:** unchanged rule (`docs/PLOTS.md` → *A population overlay is always DOTS*): the base keeps its
  render mode, each layer is dots in its colour, base dimmed (`plots/dimLayer.ts`). Layer order = chip
  order.
- **1D:** `histogramView` takes each layer's counts plus its source (base or overlay) and applies
  Decision 6; adds `offset` (0 = overlaid, >0 = staggered ridgeline). `HistogramLayer` draws each
  layer as an outline in its colour, filled at low alpha when offset.
- **Legend:** base + each layer, names as the chips.
- **Export:** layers go through the existing `PlotLayers` / `HistogramLayer` `exportSvgContent`.

### Data

- **Per-image / per-segmentation layers (P1):** plotdata gains `refImageUid` / `refValueName`; when they
  differ from the layer's ids it remaps `x` / `y` by channel name (Decision 4) and answers a layer it
  can't draw with a reason (Decision 5). The remap helper is the one `plan_gating_copy` uses, called for
  two columns, not a new one.
- **Pooled layers (P2):** plotdata gains `cap=<n>` (evenly strided, `_downsample`). The attribute value
  resolves to images through `image_attr_groups` / `attrGroupsOf`, not a client-side join on
  `/api/plots/attrs`. The client reads each image's population count (`/api/gating/stats`), fetches each
  image capped at the minimum, and concatenates.

## Phases

### P1 — layers from other images and segmentations (one PR)

- plotdata: `refImageUid` / `refValueName`, name remap, reasons (Decisions 4, 5).
- `GatePlotPanel` + `GatingPlots`: overlays in `PlotState`; the Overlay row and picker; layers fetched
  with montage's `plotQ` (Decision 2); skipped-layer notice; same-tree overlays in `watchPopRenames`.
- `histGeometry.ts` `histogramView` + `HistogramLayer.vue`: Decision 6 scaling, offset. `histogramView`
  also builds the gating-strategy montage's 1D tiles (`GateMontage.vue`): they keep counts (the new
  argument defaults to counts, no offset), so their output is unchanged.
- MCP `gate_plot` gains `overlays: [{image_uid?, value_name?, pop}]`, and `render_gate_plot_png` gains a
  1D picture (`y = "histogram"`) with the same scaling, so the agent can draw the motivating figure (a
  1D volume gate) itself instead of a matplotlib PNG. The agent sees the picture; putting a live gating
  plot on the user's Workbench needs the P3 board host.
- Agent guidance (`mcp/cecelia_mcp/scratch.py` `SHOW_HINT` and the session briefing): to compare
  segmentations, segment **the same image** into a named segmentation (`run_task`, allowed to the
  autonomous runner; a crop image only when both segmentations are run on that crop), not label stores
  in scratch; then compare with `gate_plot` overlays.
- Tests: `histogramView` scaling (unit: a highlighted subset keeps its share of the base in % of mode;
  an overlay peaks at 100%); a layer from an image with a different channel order plots the same channel
  **name** (backend, two images of a fixture with permuted channels — ask `fixture_for` for it, or add a
  `test-data/NEEDS.toml` request); a missing channel/column/population gives the reason, not an empty
  layer (backend + browser).

**Check:** on the lab box, segment the whole tCyE8b movie with the new settings into a named
segmentation; on its gating page draw `/Kat-/cells` volume as a histogram with `Bcells` as the base and
the new segmentation as an overlay, % of mode, the 0.68 cut visible.

### P2 — treatment layers (pooled by attribute, equal cells per image)

- Picker's *From: all images where…*; `cap` on `/api/gating/plotdata`; the equal-cells toggle.
- Chip name shows the n per image (`MERTK · 4 images × 1,203`).
- **Check:** WT vs MERTK on one gate in a set with both arms (zolIMa has none; KiTRYL or a fixture).

### P3 — a board host, and iterate by image or attribute

- A read-only gating plot with overlays on boards and the Workbench, so a saved board and an agent's
  `add_to_canvas` (`page="workbench"`) can show it. Host: `GatingStrategyView`'s single-plot mode
  (already in `INTERACTIVE_VIEWS`, `analysisBoard` + `workbench`, drawn by `GateMontage`) gains layers,
  rather than a new view.
- A third gate-montage tile producer, **one tile per image or per attribute value**: `PanelDef` carries
  its own `MontageId` instead of one per montage. Same channels (remapped by name), same gate (each
  image's own tree when it has the population, else the base's outline greyed), same layers.

Bigger than P1/P2; decide after P2 is used.

### Later — comparing layers numerically

A KS distance (or FlowJo's T(x)) between the base and each 1D layer, shown on the chip. Only after the
overlays are in use; a number without the picture invites over-reading.

## Not in this plan

- Viewer outlines of two segmentations on the image (the session's `outline_compare.png`): the viewer's
  mask picker, `docs/todo/VIEWER_OVERLAY_PARITY_PLAN.md` / `MULTI_MASK_PLAN.md` territory.
- Summary plots on a gate's transform: not needed once P1 exists — the 1D gating plot with layers is
  that figure.

## Open questions

- P3 host: board only, or also a toggle on the gating page itself? Decide after P2.
