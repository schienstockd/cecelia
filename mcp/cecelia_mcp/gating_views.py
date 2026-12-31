"""Gating for Claude — ONE toolset, registered by both the observer (`server.py`) and the autonomous
server (`autonomous_server.py`).

Every gating tool lives here once: its docstring, its request, and its registration
(`register_gating_tools`). `GatingClient` is the request side; each server's client mixes it in and
supplies only its own guard — the observer none beyond its allow-list, the autonomous server its project
lock, its output-name prefix and the measured-segmentation check (`_gating_guard`). `GATING_ROUTES` is
the routes the toolset needs, which both allow-lists include, so the two servers cannot drift apart.

Writes go ONLY through the Claude-scoped routes — `/api/gating/pop/add-gate`, `add-boolean`,
`add-filter`, `add-cluster-pops`, `set-cluster-pops`, `set-own-gate`, `delete-own`, `copy-own` — which
change nothing the user drew (the server checks every population's `createdBy`).
The general `/api/gating/pop/*` routes (add / set-gate / delete / rename / move) stay GUI-only.
"""
from __future__ import annotations

import base64
import json

from cecelia.utils import loopback

GATE_PLOT_DOC = """The gate plot as an image: the cells of population `pop` on `x` × `y` AFTER `transform` (the
space gate coordinates are in), drawn as the app's gating plot draws them — each dot coloured by its
local density — with `pop`'s child gates outlined and named. Axes run from 0 to the whole
segmentation's maximum (grown to fit gate edges near the data; an open-ended threshold's far edge
is clipped at the border), titled with the channel names.
`x`/`y` are gateable columns of segmentation `value_name` (e.g. `mean_intensity_2` = channel index 2;
get_measure_summary lists them, get_image_info lists channel names in index order).
`transform`: {"kind": "linear"} (default) | {"kind": "asinh", "cof": 150} |
{"kind": "log", "floor": 1} | {"kind": "logicle", "T": 4096, "W": 0.5, "M": 4.5, "A": 0}; a logicle or
asinh sent without its parameters takes the channel's own (logicle top = its max — the reply's
`transform` says which). One spec sets both axes; `{"x": spec, "y": spec}` sets each (to match a gate
stored with different axis transforms — its `x_transform`/`y_transform` pass as they are). Alongside
the image: each axis's extent and the gates with their path and coordinates (a gate reaching past the
axes is clipped in the picture, not in the list; each gate's `raw` is its geometry in raw values, what to
quote). The tick labels are RAW values; gate coordinates and
`extent` are in THIS plot's transformed space — a gate is re-projected into it, so its vertices match
the stored ones only when the plot uses the gate's own transforms. With a non-linear transform, read
vertices off gate_histogram's `grid`, not off the ticks. A split gate (one divider, a population per
region) lists as `slice` (`vertices` of a line run on to infinity, `side` 1 = left of its direction) or
`quadrant` (`centre`, 4 counter-clockwise `arms`, sector `quadrant` 1–4). A 1D gate (x = y = its channel,
drawn on that channel's histogram) lists as `range` (`lo`, `hi`) or `bisector` (`cut`, `side` 1 = above);
a bisector with a `rule` cuts at the parent's density valley inside `rule.lo`–`rule.hi`, and `rule_ok`
says whether it found one. A rectangle or polygon with `"rule": {"kind": "follow"}` is drawn where it moved
to follow the cloud it was drawn on, a cross on the peak it found (`rule_peak`); `rule_ok` false = no such
cloud here, so it stays where it was drawn, dashed.
`y="histogram"`: a 1D plot of `x` (its 1D gates drawn on it), y in cell counts — or in % of mode once
there are overlays, each source scaled to its own peak (the reply's `scale`).
`overlays`: [{"image_uid"?, "value_name"?, "pop"}] — populations of another image of the project and/or
another segmentation (default: this image / `value_name`) drawn on the same axes and transforms, each in
its own colour (2D: dots over the base dimmed; 1D: an outline). The base's `x`/`y` are matched by channel
NAME on each, positions converted to the base's unit. The reply's `layers` gives each one's colour and n;
one that can't be drawn is in `skipped` with the reason. To compare two segmentations, overlay one on
the other on the SAME image (a crop is a different image, with a subset of the cells)."""

GATE_CELLS_VIEW_DOC = """The image with populations marked — the check of a gate where it matters, on the cells.
One timepoint `t` (default the middle frame) in the saved viewer contrast, with segmentation
`value_name`'s outlines. Two looks:
  - `pop`: its cells in one colour, the rest of its parent population in another (the reply names
    both) — what the gate took and what it left.
  - `pops` (a list of paths): each population's cells in ITS OWN colour, nothing else outlined — the
    viewer's look of a tree. List a parent before its children (later ones draw over earlier).
`z`: [plane] or [lo, hi] (their max) — default the whole stack's max, which piles every plane's
outlines on top of each other; give a few planes round the cells you are judging. `region`:
[x0, y0, x1, y1] in image pixels — zoom in; a whole frame is too small to judge an outline by.
`channels`: channel indices to show (default those visible in the viewer; get_image_info lists names
in index order). `image_version`: which image version is under the outlines (default the active one).
Any cell population — gates, cluster and region pops (add_cluster_pops), tracked cells — and
`pops` may mix them (track and branch populations are not drawn: gate_stats reads them). Alongside the image: t, the frame count, and the cells at t per population."""

GATE_EXAMPLES_DOC = """Example cells to JUDGE a gate by — a sheet of crops, each cell at its own t, centred,
z ± `z_half` planes max-projected: the raw crop, then the same crop with that one cell outlined.
`mode="boundary"` (default): the `n` cells just INSIDE the gate's edge (top row, green bar) and the `n`
just OUTSIDE it in the parent (bottom row, magenta bar) — the cells the cut decides, which is where a
gate is right or wrong. `mode="random"`: `n` random cells of the population (are they what the name
says?). Give `pop`, or `parent` + `gate` (add_gate's shape) to look at a gate BEFORE writing it.
`n` ≤ 8; `side_um` the crop side in µm (default 15); `channels` as gate_cells_view.
The reply's `tiles` list each crop in sheet order: row, col, side, label id, t, z, its position on
the gate's axes and its distance to the edge (transformed space, axes scaled to the parent's range)."""

GATE_HISTOGRAM_DOC = """The distribution to choose a gate from: per axis, quantiles + an even-width count table of
segmentation `value_name`'s cells (inside population `pop`), AFTER `transform` — the same space gate
coordinates are in. `x`/`y` are gateable columns (e.g. `mean_intensity_2` = channel index 2); `y`
defaults to `x`. With a `y`, also `grid`: the joint x × y counts on a 20 × 20 grid (`counts[j][i]` =
y-bin j low → high, x-bin i; edges in gate coordinates) — the shape of the cloud, to trace a polygon
round a population or put a cut in a valley. Which columns exist depends on the measure task (mesh
measures such as `volume_mesh` only come from the mesh-measuring tasks); get_image_info lists channel
names in index order. On a non-linear axis, `raw` gives min / max / quantiles back in raw values — the
numbers to quote.
`transform`: {"kind": "linear"} (default) | {"kind": "asinh", "cof": 150} |
{"kind": "log", "floor": 1} | {"kind": "logicle", "T": 4096, "W": 0.5, "M": 4.5, "A": 0}; a logicle or
asinh sent without its parameters takes the channel's own (logicle top = its max), as gate_plot draws it.
One spec sets both axes; `{"x": spec, "y": spec}` sets each. `stale` (else null): as gate_stats — the pop is
built on cluster ids picked before a re-run of their clustering."""

GATE_STATS_DOC = """Cells in population `pop` and its % of the parent. `pop` may be a gate (`/qc`) or a
tracked set (`/qc/_tracked`, `/_tracked`) — the same paths a task takes as input. `stale` (else null) says
the pop, or a cluster pop it is built on (above it, or one it combines or excludes), picked its ids on an earlier run of a clustering that was re-run since:
the count is of whatever those ids mean now. Say so before using it; re-pick with set_cluster_pops."""

GATE_SHAPE_DOC = """`gate` is in TRANSFORMED coordinates — the space gate_plot reports `extent` and gates in, not its
raw tick labels:
{"kind": "rectangle", "x_channel", "y_channel", "x_transform", "y_transform",
 "x_min", "x_max", "y_min", "y_max"}  or
{"kind": "polygon", "x_channel", "y_channel", "x_transform", "y_transform",
 "vertices": [[x1, y1], [x2, y2], [x3, y3], …]}  (≥ 3 vertices, closed implicitly) — either may add
 `"rule": {"kind": "follow"}`: on each image it moves with the cloud it is drawn around (same shape and
 size; it stays put where that cloud is missing or further than its own width/height away)  or
a 1D gate on ONE channel (`y_channel` may be left out), drawn on its histogram:
{"kind": "range", "x_channel", "x_transform", "lo", "hi"}  or
{"kind": "bisector", "x_channel", "x_transform", "cut"}  — two populations, `name+` above and `name-`;
either may follow the parent's density valley per image: a bisector's `"rule": {"kind": "valley", "lo": a,
"hi": b}` (a search window), a range's `"lo_rule"` / `"hi_rule"` (one per end); the cut / end you give is
where it sits when no valley is found  or
a split of the plane, one population per part:
{"kind": "slice", "x_channel", "y_channel", …, "vertices": [[x1, y1], [x2, y2], …]}  — a dividing line (≥ 2
points, may bend; its ends run on) → `name+` (the side toward higher values) and `name-`;
{"kind": "quadrant", "x_channel", "y_channel", …, "centre": [x, y]}  — arms along the axes (or 4
counter-clockwise `arms`) → `name++`, `name-+`, `name--`, `name+-` (each sector by where it points: x sign, then y sign).
`x_channel`/`y_channel` are gateable columns (e.g. `mean_intensity_2`, `volume_mesh`); each
transform is gate_plot's `transform` for that axis: {"kind": "linear"} (default) |
{"kind": "asinh", "cof": 150} | {"kind": "log", "floor": 1} |
{"kind": "logicle", "T": 4096, "W": 0.5, "M": 4.5, "A": 0}; a logicle or asinh sent without its
parameters takes the channel's own (logicle top = its max), as gate_plot draws it. A gate listed by gate_plot has the
same geometry fields — add the channels and transforms you plotted with. A one-channel threshold
is a bisector (or a range); "positive vs negative where the dip is, on every image" is a bisector with
a valley rule whose window brackets the dip — not the pile of zero cells at the axis floor. A population whose cloud is not axis-aligned is a polygon."""

ADD_GATE_DOC = """ADD one gated population (a split: one per region) — a PROPOSED gate the user reviews in the population manager.
It lands as a new child of `parent`, marked as yours (✦); the user deletes or undoes it in one click.
409 if the name is taken under that parent or by another population type (pick another name;
never try to replace theirs); 404 if `parent` does not exist; 422 on a column, transform or
geometry that cannot be a gate — the message says which. Only when the user asked for a gate or
agreed to one.

""" + GATE_SHAPE_DOC + """
`value_name` is the segmentation, exactly; `parent` an existing path as gate_plot's `pop` takes it
("root", "/qc"); `name` plain, no "/" and not starting with "_" — set_gate renames or recolours it later.

A split's parts are `name` + their suffix (`+` / `-`, `++` / `-+` / `--` / `+-`), all in `colour`, unless
`parts` = `[{part, name?, colour?}, …]` gives a part its own: `part` is that suffix, e.g. a bisector on Kat
→ `[{"part": "+", "name": "Kat+", "colour": "#F36E9F"}, {"part": "-", "name": "Kat-", "colour": "#547606"}]`,
a quadrant's four cell types → four parts. A part left out keeps the default. Use it whenever the user's
names or colours differ — never a polygon instead of the split.

Place it from gate_histogram's `grid` / gate_plot on `parent` with the SAME transform. Before writing,
`dry_run=True` answers with the counts and writes nothing, and gate_examples with `parent` + `gate`
shows the cells the cut decides. The reply carries the stored `path`, `count` (inside) and `outside`
over `parentCount`, the `gate` as stored and `gateRaw`, its geometry in raw values; a split lists every
part's `part` / `path` / `count` / `colour` in `parts` (all are added or none — one taken name refuses the
split). Tell the user it is a proposal, with the numbers — cuts in raw values (`gateRaw`), never transformed ones."""

ADD_BOOLEAN_POP_DOC = """ADD one COMBINED population — a set operation over populations that already exist, instead
of a drawn shape. The way to say "everything in qc except OTI" (`parent="/qc"`, `not_pops=["/qc/OTI"]`), "GFP+
or TOM+" (`op="or"`, `pops=[…]`) or "TOM+ and GFP+ but not CD169+" (`op="and"`, `pops=[…]`, `not_pops=[…]`).
Never fake one with add_gate — a polygon with the other gate cut out of it misses cells past its edges
and stops following the gate it excludes when the user moves it.

Membership = the `pops` combined with `op` ("and" | "or"), minus every `not_pops` one, ∩ `parent` —
so `pops=[]` means "the parent's cells". Each term is a full population path (get_populations); terms
may sit anywhere in the tree, but never under the new population itself. get_populations shows an
existing combination as `boolean: {op, pops, not}` — pass them as op / pops / not_pops to reproduce it
(its terms by path: on another image, check get_populations there that the same paths exist).

Like add_gate: a PROPOSAL marked as yours (✦), only when the user asked or agreed; 404 if `parent` or a
term does not exist, 409 on a taken name, 422 on a bad name / operator / a combination that would
depend on itself. `dry_run=True` gives the counts and writes nothing. delete_gate removes it; set_gate
renames or recolours it but cannot change its terms (not a gate) — delete and add again. The reply is add_gate's, with `gate: null` and
the stored `boolean`. Tell the user it is a proposal, with the numbers."""

ADD_FILTER_POP_DOC = """ADD one FILTER population — cells picked by RULES on their measures, AND-ed, instead of a
drawn shape. The way to say "area > 50 and mean_intensity_2 > 300" or "clusters 3 and 7 of the movement
run" (`{"measure": "clusters.movement", "fun": "in", "values": [3, 7]}`) — any rule on one column, or a
threshold you would otherwise draw as a box running to the plot's edge.

`conditions` = `[{measure, fun, values}, …]`, every one must hold. `fun`: gt / gte / lt / lte (one number),
eq / neq (one value), in (a list). `measure` is a cell-table column (gate_plot's channels; a per-track
column is not one). Thresholds are in the column's raw values — no transform, unlike a gate — except a
position column (centroid_*), which is in the gates' unit: µm on a calibrated image, as gate_plot and
gate_histogram show it, not the pixel value in the cell table. A number sent as a string ("3") is taken
as the number, as the population manager's form does. Membership =
the conditions ∩ `parent`. get_populations shows an existing one as `filter: {…, conditions}` — pass its
`conditions` (or the single measure / fun / values as one condition) to reproduce it.

Like add_gate: a PROPOSAL marked as yours (✦), only when the user asked or agreed; 404 if `parent` does not
exist, 409 on a taken name, 422 on a bad name / operator / value / a column the cells don't have.
`dry_run=True` gives the counts and writes nothing. delete_gate removes it; set_gate renames or recolours
it but cannot change its rules (not a gate) — delete and add again. The reply is add_gate's, with `gate: null` and the stored `filter`.
Tell the user it is a proposal, with the numbers."""

SET_GATE_DOC = """MOVE, RENAME or RECOLOUR a population YOU made (✦) — `path` the population, then any of:
`gate` (same shape as add_gate), `name` (the new name only; it stays under the same parent), `colour` (hex).
One part of a split (bisector / slice / quadrant) is renamed or recoloured on its own — "/cut+" → "Kat+",
each part one call — while moving it moves its siblings. A combination or filter population takes a name
and colour, never a gate. 409 when the new name is taken. Moving or renaming:
403 `not_claude_made` when it, anything gated under it, or a combination built on it is the user's —
including one of yours they have since edited; 403 `used_by_runs` when a task (clustering, tracking, …)
read it, anything under it, or a combination built on it and its result still stands, naming the tasks — only they change those
(propose a new gate instead; or, when they asked you to redo it, cecelia-autonomous replace_gate). `dry_run=True` answers with the new counts and writes nothing. The
reply is add_gate's."""

ADD_CLUSTER_POPS_DOC = """GROUP a clustering run's clusters into populations — several clusters per population, the
whole grouping in one call: `groups` = `[{name, clusters: [ids], colour?}, …]`, e.g. clusters 2, 5 and 9
are all T cells → `{"name": "T cells", "clusters": [2, 5, 9]}`. This is what cluster populations are for;
a run of tens of clusters becomes a handful of named populations the user keeps, renames or deletes.

`run` = the run's suffix and `pop_type` = "clust" (cells), "trackclust" (tracks) or "region" — both from
get_cluster_summary (`suffix`, `granularity`). Read its `profiles` first and group clusters whose
top-|z| features agree; name each group by those features ("fast straight", "CD8 high") — a cell-type
name is the user's call, so propose it, never assert it. `image_uid` / `value_name`: any image of the run
and the run's segmentation; the populations are written to EVERY image of the run (`images`; `skipped` =
members that no longer carry it), as the cluster page does. A refine run's populations (get_cluster_summary
`runs[run].refines`) go under the population it refines — `path` in the reply says where.

A cluster belongs to one population of a run: 409 `cluster_taken` (naming the holder) when one is
already in a population, 409 on a taken name, 422 on an id the run lacks or one cluster in two groups,
404 on an unknown run — all checked on every image before anything is written. The reply gives each
population's `count` (cells or tracks, summed over the run's images), `total` (the cells or tracks the
run clustered, not every cell of the segmentation), and `unassigned` — the run's clusters no population
holds yet. `dry_run=True` gives the same numbers and writes nothing; pass
a partial grouping and read `unassigned` for what is left. Marked as yours (✦), only when the user asked
or agreed. set_cluster_pops changes yours; delete_gate with `pop_type` removes one (from every image of
the run). Tell the user it is a proposal, with the numbers."""

SET_CLUSTER_POPS_DOC = """REGROUP cluster populations YOU made (✦) — add_cluster_pops' edit, as set_gate is add_gate's:
`groups` = `[{path, clusters?, name?, colour?}, …]`, one per population to change. `clusters` is its WHOLE new
list (not a diff), `name` renames it, `colour` recolours it. "Move cluster 4 from fast to slow" is one call
with both: `[{"path": "/fast", "clusters": [1, 2]}, {"path": "/slow", "clusters": [3, 4]}]`. The grouping is
checked as it will be after the call, so swaps between your populations go through. `run` / `pop_type` as
in add_cluster_pops; written to every image of the run, all or nothing.

403 `not_claude_made` when a population is the user's, including one of yours they have since edited;
403 `used_by_runs` when a task read it. 409 `cluster_taken` when a cluster you add is held by a population
you are not changing (409 on a taken name). 422 on an id the run lacks, a cluster in two groups, or a path
that is not a population of this run. Re-picking `clusters` re-stamps the run (clears a stale warning).
The reply is add_cluster_pops' (each population's new `path`, `count`, `unassigned`). `dry_run=True`
writes nothing. Only when the user asked or agreed; say what changed, with the numbers."""

DELETE_GATE_DOC = """REMOVE a population YOU made (✦), with everything under it — every one of those must be yours
too, else 403 `not_claude_made` naming the user's; 403 `used_by_runs` when a task read one of them;
409 when a combined (boolean) population of the user's reads it. `pop_type` = "flow" (default: gates,
combinations, filter populations) or the cluster type add_cluster_pops wrote ("clust", "trackclust",
"region"), which removes it from every image of its run. `dry_run=True` lists what would go and removes nothing. The user can undo it."""

COPY_GATING_DOC = """COPY one image's whole gating strategy — every gate, combination and filter population of
segmentation `value_name`, parents first — onto other images of the project, in one call. The way to "use
these gates on the other mice"; never rebuild a tree with one add_gate per population.

`source_image` holds the gating; `target_images` a list of image uids. Each needs a segmentation of the same
name. The copies are marked as yours (✦) and each image's copy is one undo step for the user. `pop_type`:
"flow" (cells, default) or "track". Channels are matched by NAME, and a gate that follows its cloud or a
density valley finds it again on each image; a fixed cut stays where it was drawn, so look at gate_plot on
a target before you rely on it.

An image that already has gating is skipped, and `skipped` says why ({uid: reason}). `replace=True`
overwrites it only where every population there is yours and no task has read one; a tree holding anything of
the user's stays as it is: only they replace it. One holding a population the source renamed or moved since the
last copy is skipped too: delete_gate the old gating there first. Also skipped: no such segmentation, a channel the gates read that it lacks or has twice, a
path another population type uses. The rest are still copied (`copied`); `warnings` ({uid: [{column, pops}]}) are
gated columns a target's table lacks: those populations come out empty there. `dry_run=True` answers the same and writes nothing: use it first with
`replace`. Only when the user asked or agreed; tell them which images were copied and which skipped, and why.
404 / 422 when the source has no gating on `value_name`."""

PLOT_ROUTE = "/api/gating/plot-image"
CELLS_ROUTE = "/api/gating/cells-image"
EXAMPLES_ROUTE = "/api/gating/examples"
SUMMARY_ROUTE = "/api/gating/summary"
STATS_ROUTE = "/api/gating/stats"
ADD_ROUTE = "/api/gating/pop/add-gate"
ADD_BOOLEAN_ROUTE = "/api/gating/pop/add-boolean"
ADD_FILTER_ROUTE = "/api/gating/pop/add-filter"
ADD_CLUSTER_ROUTE = "/api/gating/pop/add-cluster-pops"
SET_CLUSTER_ROUTE = "/api/gating/pop/set-cluster-pops"
SET_ROUTE = "/api/gating/pop/set-own-gate"
DELETE_ROUTE = "/api/gating/pop/delete-own"
COPY_ROUTE = "/api/gating/pop/copy-own"

# What the toolset calls — both servers' allow-lists include exactly this set. The POSTs are
# the Claude-scoped writes (create-only, and change/remove only what Claude drew).
GATING_READ_ROUTES = frozenset({("GET", PLOT_ROUTE), ("GET", CELLS_ROUTE), ("GET", SUMMARY_ROUTE),
                                ("GET", STATS_ROUTE), ("GET", EXAMPLES_ROUTE)})
GATING_WRITE_ROUTES = frozenset({("POST", ADD_ROUTE), ("POST", ADD_BOOLEAN_ROUTE), ("POST", ADD_FILTER_ROUTE),
                                 ("POST", ADD_CLUSTER_ROUTE), ("POST", SET_CLUSTER_ROUTE),
                                 ("POST", SET_ROUTE),
                                 ("POST", DELETE_ROUTE), ("POST", COPY_ROUTE)})
GATING_ROUTES = GATING_READ_ROUTES | GATING_WRITE_ROUTES


def with_doc(doc: str):
    """Set a tool's docstring before the server's decorator reads it."""
    def deco(fn):
        fn.__doc__ = doc
        return fn
    return deco


# Each kind's parameters as the plot routes read them (`_axis_transform`); a stored gate spells asinh's
# `cofactor`, the routes `cof` — both are taken, so a transform from a reply can be passed back as is.
TRANSFORM_PARAMS = {"linear": (), "log": ("floor",), "asinh": ("cof",), "logicle": ("T", "W", "M", "A")}


def _axis_query(axis: str, spec: dict | None) -> dict:
    t = dict(spec or {})
    kind = t.pop("kind", "linear")
    if kind not in TRANSFORM_PARAMS:
        raise ValueError(f"transform kind {kind!r} is not one of {', '.join(TRANSFORM_PARAMS)}")
    if kind == "asinh" and "cofactor" in t:
        t.setdefault("cof", t.pop("cofactor"))
    bad = [k for k in t if k not in TRANSFORM_PARAMS[kind]]
    if bad:
        raise ValueError(f"{kind} transform takes {list(TRANSFORM_PARAMS[kind]) or 'no parameters'}, "
                         f"not {bad}")
    return {f"{axis}t": kind, **{f"{axis}{k}": v for k, v in t.items()}}


def axis_transform_query(transform: dict | None) -> dict:
    """A gating transform → the gating routes' per-axis query keys (`xt`, `xcof`, … for x and y).

    One spec (`{"kind": "log", "floor": 1}`) applies to both axes; `{"x": spec, "y": spec}` sets each
    (an axis left out is linear). Anything the routes cannot read is refused — they would ignore it and
    draw a different plot than the one asked for."""
    t = transform or {}
    if "x" in t or "y" in t:
        if set(t) - {"x", "y"}:
            raise ValueError("transform is one spec for both axes or {\"x\": spec, \"y\": spec}, not both")
        return {**_axis_query("x", t.get("x")), **_axis_query("y", t.get("y"))}
    return {**_axis_query("x", t), **_axis_query("y", t)}


def plot_query(project_uid: str, image_uid: str, value_name: str, x: str, y: str,
               transform: dict | None, pop: str) -> dict:
    return {"projectUid": project_uid, "imageUid": image_uid, "valueName": value_name,
            "x": x, "y": y, "pop": pop or "root", **axis_transform_query(transform)}


OVERLAY_KEYS = {"image_uid": "imageUid", "value_name": "valueName", "pop": "pop"}


def overlays_query(overlays: list[dict] | None) -> dict:
    """gate_plot's `overlays` → the picture route's `overlays` (a JSON list, camelCase keys). A key the
    route can't read is refused rather than dropped — it would draw a different layer than the one asked."""
    if not overlays:
        return {}
    out = []
    for o in overlays:
        if not isinstance(o, dict) or not o.get("pop"):
            raise ValueError('each overlay is {"image_uid"?, "value_name"?, "pop"} with a pop')
        bad = [k for k in o if k not in OVERLAY_KEYS]
        if bad:
            raise ValueError(f"an overlay takes {list(OVERLAY_KEYS)}, not {bad}")
        out.append({OVERLAY_KEYS[k]: str(v) for k, v in o.items() if v not in (None, "")})
    return {"overlays": json.dumps(out)}


def cells_query(project_uid: str, image_uid: str, value_name: str, pop: str, t: int,
                channels: list[int] | None, image_version: str, pops: list[str] | None = None,
                z: list[int] | None = None, region: list[int] | None = None) -> dict:
    q = {"projectUid": project_uid, "imageUid": image_uid, "valueName": value_name, "pop": pop or "root"}
    if t >= 0:
        q["t"] = t
    if channels:
        q["channels"] = ",".join(str(int(c)) for c in channels)
    if image_version:
        q["imageVersion"] = image_version
    if pops:
        q["pops"] = loopback.query_list(pops)
    if z:
        q["z"] = "-".join(str(int(v)) for v in z[:2])
    if region:
        q["region"] = ",".join(str(int(v)) for v in region)
    return q


def split_png(reply: dict) -> tuple[bytes, dict]:
    """A picture route's reply → (the PNG bytes, everything else that came with it)."""
    return base64.b64decode(reply.get("png") or ""), {k: v for k, v in reply.items() if k != "png"}


class GatingClient:
    """The toolset's requests. Mixed into each server's client, which provides `_request` and may
    override `_gating_guard` — called before every request with `write` saying whether it changes a
    population."""

    def _gating_guard(self, project_uid: str, image_uid: str, value_name: str, write: bool) -> None:
        pass

    def _ids(self, project_uid: str, image_uid: str, value_name: str) -> dict:
        return {"projectUid": project_uid, "imageUid": image_uid, "valueName": value_name}

    def gate_histogram(self, project_uid: str, image_uid: str, value_name: str, x: str, y: str,
                       transform: dict | None, pop: str, bins: int) -> dict:
        self._gating_guard(project_uid, image_uid, value_name, False)
        q = {**plot_query(project_uid, image_uid, value_name, x, y, transform, pop), "bins": bins}
        return self._request("GET", SUMMARY_ROUTE, q)

    def gate_plot(self, project_uid: str, image_uid: str, value_name: str, x: str, y: str,
                  transform: dict | None, pop: str, overlays: list[dict] | None = None) -> tuple[bytes, dict]:
        self._gating_guard(project_uid, image_uid, value_name, False)
        oq = overlays_query(overlays)
        for o in overlays or []:     # each layer's image + segmentation is read too
            self._gating_guard(project_uid, o.get("image_uid") or image_uid, o.get("value_name") or value_name, False)
        return split_png(self._request("GET", PLOT_ROUTE, {**plot_query(
            project_uid, image_uid, value_name, x, y, transform, pop), **oq}))

    def gate_cells_view(self, project_uid: str, image_uid: str, value_name: str, pop: str, t: int,
                        channels: list[int] | None, image_version: str, pops: list[str] | None = None,
                        z: list[int] | None = None, region: list[int] | None = None) -> tuple[bytes, dict]:
        self._gating_guard(project_uid, image_uid, value_name, False)
        return split_png(self._request("GET", CELLS_ROUTE, cells_query(
            project_uid, image_uid, value_name, pop, t, channels, image_version, pops, z, region)))

    def gate_examples(self, project_uid: str, image_uid: str, value_name: str, pop: str = "",
                      mode: str = "boundary", n: int = 6, parent: str = "", gate: dict | None = None,
                      side_um: float = 15.0, z_half: int = 2, channels: list[int] | None = None,
                      seed: int = 1) -> tuple[bytes, dict]:
        self._gating_guard(project_uid, image_uid, value_name, False)
        q = {**self._ids(project_uid, image_uid, value_name), "mode": mode, "n": n,
             "sideUm": side_um, "zHalf": z_half, "seed": seed}
        if pop:
            q["pop"] = pop
        else:   # a gate not written yet: add_gate's `gate`, as JSON text
            q.update(parent=parent or "root", gate=json.dumps(gate or {}))
        if channels:
            q["channels"] = ",".join(str(int(c)) for c in channels)
        return split_png(self._request("GET", EXAMPLES_ROUTE, q))

    def gate_stats(self, project_uid: str, image_uid: str, value_name: str, pop: str) -> dict:
        self._gating_guard(project_uid, image_uid, value_name, False)
        return self._request("GET", STATS_ROUTE, {**self._ids(project_uid, image_uid, value_name), "pop": pop})

    def add_gate(self, project_uid: str, image_uid: str, value_name: str, name: str, gate: dict,
                 parent: str = "root", colour: str = "#22c55e", dry_run: bool = False,
                 parts: list[dict] | None = None) -> dict:
        # Create-only: ONE new gated population under an existing parent (409 on a taken name, 404 on a
        # missing parent, 422 on a column / transform / geometry that cannot be a gate). `gate` goes
        # out untouched — the stored `gate_spec` shape; the server validates every field of it.
        self._gating_guard(project_uid, image_uid, value_name, True)
        body = {**self._ids(project_uid, image_uid, value_name), "parent": parent or "root",
                "name": name, "gate": gate, "dryRun": bool(dry_run)}
        if colour:
            body["colour"] = colour
        if parts:
            body["parts"] = list(parts)
        return self._request("POST", ADD_ROUTE, body=body)

    def add_boolean_pop(self, project_uid: str, image_uid: str, value_name: str, name: str,
                        op: str = "and", pops: list[str] | None = None, not_pops: list[str] | None = None,
                        parent: str = "root", colour: str = "#22c55e", dry_run: bool = False) -> dict:
        # Create-only, like add_gate: ONE combined population over existing ones; the server checks the
        # terms exist and cannot loop. `not_pops` goes out as `not` (a Python keyword on this side).
        self._gating_guard(project_uid, image_uid, value_name, True)
        body = {**self._ids(project_uid, image_uid, value_name), "parent": parent or "root", "name": name,
                "op": op or "and", "pops": list(pops or []), "not": list(not_pops or []),
                "dryRun": bool(dry_run)}
        if colour:
            body["colour"] = colour
        return self._request("POST", ADD_BOOLEAN_ROUTE, body=body)

    def add_filter_pop(self, project_uid: str, image_uid: str, value_name: str, name: str,
                       conditions: list[dict], parent: str = "root", colour: str = "#22c55e",
                       dry_run: bool = False) -> dict:
        # Create-only, like add_gate: ONE filter population, its conditions AND-ed; the server checks the
        # operators, the values and that every column is one the cells have.
        self._gating_guard(project_uid, image_uid, value_name, True)
        body = {**self._ids(project_uid, image_uid, value_name), "parent": parent or "root", "name": name,
                "conditions": list(conditions or []), "dryRun": bool(dry_run)}
        if colour:
            body["colour"] = colour
        return self._request("POST", ADD_FILTER_ROUTE, body=body)

    def set_gate(self, project_uid: str, image_uid: str, value_name: str, path: str, gate: dict | None = None,
                 dry_run: bool = False, name: str | None = None, colour: str | None = None) -> dict:
        self._gating_guard(project_uid, image_uid, value_name, True)
        body = {**self._ids(project_uid, image_uid, value_name), "path": path, "dryRun": bool(dry_run)}
        # only what changes is sent: the server refuses a call that changes nothing
        for k, v in (("gate", gate), ("name", name), ("colour", colour)):
            if v is not None:
                body[k] = v
        return self._request("POST", SET_ROUTE, body=body)

    def add_cluster_pops(self, project_uid: str, image_uid: str, value_name: str, run: str,
                         groups: list[dict], pop_type: str = "clust", dry_run: bool = False) -> dict:
        # Create-only, like add_gate: the whole grouping of one run, all or nothing; the server writes it to
        # every image of the run and checks ids, names and that no cluster is in two populations.
        self._gating_guard(project_uid, image_uid, value_name, True)
        body = {**self._ids(project_uid, image_uid, value_name), "popType": pop_type or "clust",
                "run": run, "groups": list(groups or []), "dryRun": bool(dry_run)}
        return self._request("POST", ADD_CLUSTER_ROUTE, body=body)

    def set_cluster_pops(self, project_uid: str, image_uid: str, value_name: str, run: str,
                         groups: list[dict], pop_type: str = "clust", dry_run: bool = False) -> dict:
        # Only populations Claude made: the server checks each one's stamps, on every image of the run.
        self._gating_guard(project_uid, image_uid, value_name, True)
        body = {**self._ids(project_uid, image_uid, value_name), "popType": pop_type or "clust",
                "run": run, "groups": list(groups or []), "dryRun": bool(dry_run)}
        return self._request("POST", SET_CLUSTER_ROUTE, body=body)

    def delete_gate(self, project_uid: str, image_uid: str, value_name: str, path: str,
                    dry_run: bool = False, pop_type: str = "flow") -> dict:
        self._gating_guard(project_uid, image_uid, value_name, True)
        return self._request("POST", DELETE_ROUTE, body={**self._ids(project_uid, image_uid, value_name),
                                                         "path": path, "popType": pop_type or "flow",
                                                         "dryRun": bool(dry_run)})

    def copy_gating(self, project_uid: str, source_image: str, target_images: list[str], value_name: str,
                    pop_type: str = "flow", replace: bool = False, dry_run: bool = False) -> dict:
        # One guard: the targets take the same `value_name` in the same project, and the server skips, by
        # name, a target without that segmentation, where a guard would refuse the whole call.
        self._gating_guard(project_uid, source_image, value_name, True)
        targets = [target_images] if isinstance(target_images, str) else list(target_images)
        return self._request("POST", COPY_ROUTE, body={
            **self._ids(project_uid, source_image, value_name), "toImageUids": targets,
            "popType": pop_type or "flow", "replace": bool(replace), "dryRun": bool(dry_run)})


def register_gating_tools(tool, client: GatingClient) -> dict:
    """Register the gating toolset on a server: `tool` is its tool decorator (error handling included),
    `client` its `GatingClient`. Returns {name: function} — the same names and signatures on both."""
    from mcp.server.mcpserver import Image   # the MCP SDK only where a server registers tools

    def picture(png: bytes, meta: dict) -> list:
        return [Image(data=png, format="png"), meta]

    @tool
    @with_doc(GATE_HISTOGRAM_DOC)
    def gate_histogram(project_uid: str, image_uid: str, value_name: str, x: str, y: str = "",
                       transform: dict | None = None, pop: str = "root", bins: int = 30) -> dict:
        return client.gate_histogram(project_uid, image_uid, value_name, x, y or x, transform, pop,
                                     max(5, min(bins, 80)))

    @tool
    @with_doc(GATE_PLOT_DOC)
    def gate_plot(project_uid: str, image_uid: str, value_name: str, x: str, y: str,
                  transform: dict | None = None, pop: str = "root", overlays: list[dict] | None = None) -> list:
        return picture(*client.gate_plot(project_uid, image_uid, value_name, x, y, transform, pop, overlays))

    @tool
    @with_doc(GATE_CELLS_VIEW_DOC)
    def gate_cells_view(project_uid: str, image_uid: str, value_name: str, pop: str = "root", t: int = -1,
                        channels: list[int] | None = None, image_version: str = "",
                        pops: list[str] | None = None, z: list[int] | None = None,
                        region: list[int] | None = None) -> list:
        return picture(*client.gate_cells_view(project_uid, image_uid, value_name, pop, t, channels,
                                               image_version, pops, z, region))

    @tool
    @with_doc(GATE_EXAMPLES_DOC)
    def gate_examples(project_uid: str, image_uid: str, value_name: str, pop: str = "",
                      mode: str = "boundary", n: int = 6, parent: str = "", gate: dict | None = None,
                      side_um: float = 15.0, z_half: int = 2, channels: list[int] | None = None) -> list:
        return picture(*client.gate_examples(project_uid, image_uid, value_name, pop, mode, n, parent, gate,
                                             side_um, z_half, channels))

    @tool
    @with_doc(GATE_STATS_DOC)
    def gate_stats(project_uid: str, image_uid: str, value_name: str, pop: str) -> dict:
        return client.gate_stats(project_uid, image_uid, value_name, pop)

    @tool
    @with_doc(ADD_GATE_DOC)
    def add_gate(project_uid: str, image_uid: str, value_name: str, name: str, gate: dict,
                 parent: str = "root", colour: str = "#22c55e", dry_run: bool = False,
                 parts: list[dict] | None = None) -> dict:
        return client.add_gate(project_uid, image_uid, value_name, name, gate, parent, colour, dry_run, parts)

    @tool
    @with_doc(ADD_BOOLEAN_POP_DOC)
    def add_boolean_pop(project_uid: str, image_uid: str, value_name: str, name: str, op: str = "and",
                        pops: list[str] | None = None, not_pops: list[str] | None = None,
                        parent: str = "root", colour: str = "#22c55e", dry_run: bool = False) -> dict:
        return client.add_boolean_pop(project_uid, image_uid, value_name, name, op, pops, not_pops, parent,
                                      colour, dry_run)

    @tool
    @with_doc(ADD_FILTER_POP_DOC)
    def add_filter_pop(project_uid: str, image_uid: str, value_name: str, name: str, conditions: list[dict],
                       parent: str = "root", colour: str = "#22c55e", dry_run: bool = False) -> dict:
        return client.add_filter_pop(project_uid, image_uid, value_name, name, conditions, parent, colour, dry_run)

    @tool
    @with_doc(SET_GATE_DOC)
    def set_gate(project_uid: str, image_uid: str, value_name: str, path: str, gate: dict | None = None,
                 dry_run: bool = False, name: str | None = None, colour: str | None = None) -> dict:
        return client.set_gate(project_uid, image_uid, value_name, path, gate, dry_run, name, colour)

    @tool
    @with_doc(DELETE_GATE_DOC)
    def delete_gate(project_uid: str, image_uid: str, value_name: str, path: str,
                    dry_run: bool = False, pop_type: str = "flow") -> dict:
        return client.delete_gate(project_uid, image_uid, value_name, path, dry_run, pop_type)

    @tool
    @with_doc(ADD_CLUSTER_POPS_DOC)
    def add_cluster_pops(project_uid: str, image_uid: str, value_name: str, run: str, groups: list[dict],
                         pop_type: str = "clust", dry_run: bool = False) -> dict:
        return client.add_cluster_pops(project_uid, image_uid, value_name, run, groups, pop_type, dry_run)

    @tool
    @with_doc(SET_CLUSTER_POPS_DOC)
    def set_cluster_pops(project_uid: str, image_uid: str, value_name: str, run: str, groups: list[dict],
                         pop_type: str = "clust", dry_run: bool = False) -> dict:
        return client.set_cluster_pops(project_uid, image_uid, value_name, run, groups, pop_type, dry_run)

    @tool
    @with_doc(COPY_GATING_DOC)
    def copy_gating(project_uid: str, source_image: str, target_images: list[str], value_name: str,
                    pop_type: str = "flow", replace: bool = False, dry_run: bool = False) -> dict:
        return client.copy_gating(project_uid, source_image, target_images, value_name, pop_type, replace, dry_run)

    return {f.__name__: f for f in (gate_histogram, gate_plot, gate_cells_view, gate_examples, gate_stats,
                                    add_gate, add_boolean_pop, add_filter_pop, add_cluster_pops, set_cluster_pops, set_gate,
                                    delete_gate, copy_gating)}
