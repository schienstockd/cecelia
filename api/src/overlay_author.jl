# ── overlay_author.jl — resolve populations/tracks into what a movie draws ────────────────────
#
# Given an image, a segmentation and a `pop_type`, this walks `resolve_pops` + the label store's
# centroids ONCE and hands back a per-t closure of positions (`build_overlays3d_for`) that every
# movie's frames read, and the label → colour map a population mask draws (`mask_id_colours`). The
# movie renderer's shader draws both (`writers/render_animation_run.py`).
#
# The design mirrors the browser's overlay pass: one full resolve at open, then a per-frame slice.
# Every frame allocates ONLY the vectors it draws — no per-frame `label_props` read, no re-scoring of
# pop membership. Precomputing per-t bags of (x, y, colour) is what makes a 181-frame movie a
# reasonable amount of work; the alternative (filter by t inside the closure) would rescan the whole
# table 181 times.
#
# **Coordinate space**: native voxels — the shader projects them with the frame's own camera.
# `pixel_transform` is the region + stride a 2D movie or still renders (`_view_render_params`).
#
# `hex_to_rgb` is here rather than as a general utility for the same reason. Pop colours arrive from
# the gating maps as `#rrggbb`/`#rgb`; parsing them is a five-line helper whose only consumer today
# is this file. When a second consumer appears (a legend renderer for the browser overlay pass, say),
# lift it out then.

using ColorTypes: RGB
using FixedPointNumbers: N0f8
using JSON3

const _HEX_RE = r"^#?([0-9a-fA-F]{6}|[0-9a-fA-F]{3})$"

# Shared source of truth for the house track palette, the three track-colour-mode names, and the
# five-stop heat ramp — same JSON the browser reads in `frontend/src/plots/palettes.json`. Kept as
# ONE file so a colour edit lands in the movie renderer AND the browser look without a
# code change, and a mode the browser knows is a mode this author accepts by construction.
# Path is resolved once at include: api/src/overlay_author.jl → ../../frontend/src/plots/palettes.json.
const _PALETTES_JSON_PATH = normpath(joinpath(@__DIR__, "..", "..", "frontend", "src", "plots",
                                              "palettes.json"))

"""
    hex_to_rgb(hex) -> RGB{N0f8}

Parse `#rrggbb` or `#rgb` (case-insensitive, `#` optional) into an `RGB{N0f8}` for the primitives.
An unparseable colour returns opaque white — a pop with a bad colour is legible rather than
invisible, and the malformed value is the caller's problem to surface.
"""
function hex_to_rgb(hex::AbstractString)::RGB{N0f8}
    m = match(_HEX_RE, strip(String(hex)))
    m === nothing && return RGB{N0f8}(1, 1, 1)
    h = m.captures[1]
    length(h) == 3 && (h = string(h[1], h[1], h[2], h[2], h[3], h[3]))
    r = parse(Int, h[1:2]; base = 16) / 255
    g = parse(Int, h[3:4]; base = 16) / 255
    b = parse(Int, h[5:6]; base = 16) / 255
    RGB{N0f8}(r, g, b)
end

"The inverse of `hex_to_rgb`: `#rrggbb`, lower case."
rgb_to_hex(c::RGB{N0f8})::String =
    "#" * join(string(reinterpret(UInt8, v); base = 16, pad = 2) for v in (red(c), green(c), blue(c)))

# The region and stride a 2D movie or still renders (`_view_render_params`). `crop` is 0-based inclusive
# `(x = x0:x1, y = y0:y1)`; the frame is then downsampled so `max(H, W) ≤ max_px` when max_px > 0.
# `x_lo`/`y_lo` are the native 0-based origin of the cropped-and-drawn frame; `step` the stride;
# `dW`/`dH` the size of the drawn frame — one derivation of these numbers for every 2D render.
struct PixelTransform
    x_lo::Int
    y_lo::Int
    step::Int
    cW::Int          # cropped native extent, before stride
    cH::Int
    dW::Int          # drawn frame size, after stride
    dH::Int
end

"""
    pixel_transform(H, W; crop = nothing, max_px = 0) -> PixelTransform

The region (`crop`, 0-based, clamped to the frame) and integer stride (the smallest that fits
`max(H, W)` in `max_px`; 0 = native) a 2D movie or still renders of a native (H, W) frame.
"""
function pixel_transform(H::Int, W::Int; crop = nothing, max_px::Int = 0)::PixelTransform
    (H > 0 && W > 0) || throw(ArgumentError("pixel_transform: frame size must be positive"))
    x_lo, y_lo = 0, 0
    cH, cW = H, W
    if crop !== nothing
        xr = get(crop, :x, nothing)
        yr = get(crop, :y, nothing)
        if xr !== nothing
            x_lo = clamp(first(xr), 0, W - 1)
            x_hi = clamp(last(xr),  x_lo, W - 1)
            cW = x_hi - x_lo + 1
        end
        if yr !== nothing
            y_lo = clamp(first(yr), 0, H - 1)
            y_hi = clamp(last(yr),  y_lo, H - 1)
            cH = y_hi - y_lo + 1
        end
    end
    step = max_px > 0 ? max(1, cld(max(cH, cW), max_px)) : 1
    dW = length(1:step:cW)
    dH = length(1:step:cH)
    PixelTransform(x_lo, y_lo, step, cW, cH, dW, dH)
end

# ─────────────────────────────────────────────────────────────────────────────────
# The overlay author itself.
# ─────────────────────────────────────────────────────────────────────────────────

const _EMPTY_POINTS = (; x = Int[], y = Int[], colour = RGB{N0f8}[])
const _EMPTY_SEGS   = (; x0 = Int[], y0 = Int[], x1 = Int[], y1 = Int[], colour = RGB{N0f8}[])

# Fallback used ONLY when `palettes.json` is missing (a broken checkout — not a normal state), so
# the movie renderer still draws SOMETHING instead of throwing at `include` time. The parity test in
# `api/test/runtests.jl` asserts these numbers match the JSON, so drift is caught immediately.
const _CECELIA_TRACK_PALETTE_FALLBACK = [
    RGB{N0f8}(0xEB / 255, 0xD4 / 255, 0x41 / 255),
    RGB{N0f8}(0x46 / 255, 0x82 / 255, 0xB4 / 255),
    RGB{N0f8}(0xAA / 255, 0x1F / 255, 0x5E / 255),
    RGB{N0f8}(0xB3 / 255, 0xBC / 255, 0xC2 / 255),
    RGB{N0f8}(0x2F / 255, 0x4F / 255, 0x4F / 255),
    RGB{N0f8}(0x5F / 255, 0xB0 / 255, 0xB7 / 255),
    RGB{N0f8}(0xC7 / 255, 0x7D / 255, 0xA6 / 255),
    RGB{N0f8}(0xD9 / 255, 0x8E / 255, 0x32 / 255),
    RGB{N0f8}(0x3E / 255, 0x6D / 255, 0x8E / 255),
    RGB{N0f8}(0x8E / 255, 0x45 / 255, 0x85 / 255),
    RGB{N0f8}(0x7A / 255, 0x8B / 255, 0x99 / 255),
    RGB{N0f8}(0xC1 / 255, 0x55 / 255, 0x3E / 255),
]

# Same five browser heat-ramp anchors (`BLUE_HEAT_ANCHORS` in `frontend/src/plots/flowColors.ts`),
# used as the fallback when the JSON is missing. Cool → hot: dark blue → cyan → green → orange → red.
const _HEAT_STOPS_FALLBACK = (RGB{N0f8}(0x0B / 255, 0x1A / 255, 0x4D / 255),
                              RGB{N0f8}(0x17 / 255, 0x93 / 255, 0xFF / 255),
                              RGB{N0f8}(0x04 / 255, 0xFA / 255, 0x00 / 255),
                              RGB{N0f8}(0xFF / 255, 0xA8 / 255, 0x05 / 255),
                              RGB{N0f8}(0xFF / 255, 0x38 / 255, 0x56 / 255))
# The browser's `noValue` (`NO_VALUE_HEX`), likewise.
const _NO_VALUE_FALLBACK = RGB{N0f8}(0x1A / 255, 0x1A / 255, 0x1A / 255)

# Parse a single hex string in the JSON to `RGB{N0f8}`. Strict — an unparseable colour is a JSON
# authoring error and should fail load, not fall back to white.
function _hex_to_rgb_strict(hex::AbstractString)::RGB{N0f8}
    m = match(_HEX_RE, strip(String(hex)))
    m === nothing && error("palettes.json: unparseable hex colour '$hex'")
    h = m.captures[1]
    length(h) == 3 && (h = string(h[1], h[1], h[2], h[2], h[3], h[3]))
    r = parse(Int, h[1:2]; base = 16) / 255
    g = parse(Int, h[3:4]; base = 16) / 255
    b = parse(Int, h[5:6]; base = 16) / 255
    RGB{N0f8}(r, g, b)
end

# Load palettes.json ONCE at include time. Missing file → warn and fall back to the frozen literals
# above (broken checkout). Malformed content → let the error propagate; JSON drift is a bug, not a
# recovery path.
function _load_palettes()
    if !isfile(_PALETTES_JSON_PATH)
        @warn "palettes.json missing — falling back to frozen literals. Restore \
               frontend/src/plots/palettes.json to keep browser + Julia in sync." path = _PALETTES_JSON_PATH
        return (palette = collect(_CECELIA_TRACK_PALETTE_FALLBACK),
                modes    = ["track", "speed", "solid", "pop", "cell", "subpop", "class"],
                heat     = collect(_HEAT_STOPS_FALLBACK),
                branch   = RGB{N0f8}[],
                no_value = _NO_VALUE_FALLBACK,
                mixed    = _hex_to_rgb_strict(OVERLAY_GREY),
                region_edge = "#ffd33d")
    end
    doc = JSON3.read(read(_PALETTES_JSON_PATH, String))
    pal = [_hex_to_rgb_strict(String(h)) for h in doc.palettes.cecelia]
    modes = [String(m) for m in doc.trackColorModes]
    heat  = [_hex_to_rgb_strict(String(h)) for h in doc.heatRamp]
    branch = [_hex_to_rgb_strict(String(h)) for h in get(doc, :branchTypeColours, String[])]
    no_value = _hex_to_rgb_strict(String(get(doc, :noValue, "#1A1A1A")))
    mixed = _hex_to_rgb_strict(String(get(doc, :trackMixed, "#9ca3af")))
    region_edge = String(get(doc, :regionEdge, "#ffd33d"))
    (palette = pal, modes = modes, heat = heat, branch = branch, no_value = no_value, mixed = mixed,
     region_edge = region_edge)
end

const _PALETTES_DATA = _load_palettes()

# The house 12-colour palette from `PALETTES.cecelia` in the shared JSON. Same list as the browser
# look, so a movie's tracks share colours with a look's tracks by construction.
const CECELIA_TRACK_PALETTE = _PALETTES_DATA.palette

# A track's own colour (RGB): `palette[|id| % n]` — the "track" ribbon mode (`_colour_hops`) and a colour-by
# of `track_id` (`_cb_prepare`), so a cell's mask, its dot and its ribbon agree. The browser's
# `trackIdHex` (`viewerOverlays.ts`).
track_id_colour(id::Integer) = (pal = CECELIA_TRACK_PALETTE; pal[mod(abs(id), length(pal)) + 1])
track_id_colour(id::Real) = track_id_colour(round(Int, id))

# The column whose value IS a track's identity: coloured as its ribbon, not by a scale (`_cb_scale_of`).
const TRACK_ID_COLUMN = "track_id"

# The neutral grey for "every cell" / "every track" with no colour picked — the browser's
# `ALL_TRACKS_GREY` / `TRACK_SOURCE_GREY`.
const OVERLAY_GREY = "#9ca3af"

# A cell a colour-by column has no value for — dots, ribbons and a mask coloured by it (`_cb_prepare`,
# `mask_id_colours`). A dark grey no lighter than the ramp's floor, so "no data" never outshines a low
# value — the browser's `NO_VALUE_RGB` (`palettes.json` → `noValue`).
const NO_VALUE_COLOUR = _PALETTES_DATA.no_value

# A ribbon step in the "subpop" / "class" modes whose cell is in no sub-population, or whose track is
# mixed (`track_classes`) — the browser's `TRACK_MIXED_HEX` (`palettes.json` → `trackMixed`).
const TRACK_MIXED_COLOUR = _PALETTES_DATA.mixed

# The modes that colour a ribbon by its population's sub-populations (`_step_colours`).
const TRACK_STEP_MODES = ("subpop", "class")

# The track-colour-mode names accepted by `build_overlays3d_for(track_color_mode = ...)`. Read
# from the JSON so a mode the browser knows is a mode this author accepts — no silent fallback to
# `"track"` on a new mode name.
const TRACK_COLOR_MODES = _PALETTES_DATA.modes

# Heat ramp (cool → hot), used by `track_color_mode = "speed"`. Same anchors as the browser's
# `BLUE_HEAT_ANCHORS`; interpolation is done at draw time in `_heat_ramp` below.
_heat_stops() = _PALETTES_DATA.heat
function _heat_ramp(u::Real)::RGB{N0f8}
    stops = _heat_stops()
    n = length(stops)
    u = clamp(Float64(u), 0.0, 1.0)
    j = u * (n - 1)
    i = clamp(floor(Int, j) + 1, 1, n - 1)
    f = j - (i - 1)
    a = stops[i]; b = stops[i + 1]
    RGB{N0f8}((1 - f) * Float64(a.r) + f * Float64(b.r),
              (1 - f) * Float64(a.g) + f * Float64(b.g),
              (1 - f) * Float64(a.b) + f * Float64(b.b))
end

# ─────────────────────────────────────────────────────────────────────────────────
# Shared overlay state — the collection every author consumes
# ─────────────────────────────────────────────────────────────────────────────────
#
# One walk of the image → per-t bags of native-voxel (x, y, z, colour), which
# `build_overlays3d_for` hands every movie frame, 2D and 3D. Pop resolution,
# `track_color_mode` semantics, tail-length windowing and colour handling all live
# in ONE place.

struct OverlayState
    # Per-t bags in NATIVE VOXEL coords. `x`, `y`, `z` are Float64 (a centroid is
    # sub-voxel), the colour is the pop's / track-mode's resolved colour.
    pts_by_t    :: Dict{Int,NamedTuple{(:x, :y, :z, :colour),
                        Tuple{Vector{Float64},Vector{Float64},
                              Vector{Float64},Vector{RGB{N0f8}}}}}
    # Segments bucketed by arrival timepoint `t1` — the render loop slices this by
    # `[t + 2 - tail_length, t + 1]` to pick a frame's visible tail window.
    segs_by_end :: Dict{Int,NamedTuple{(:x0, :y0, :z0, :x1, :y1, :z1, :colour),
                        Tuple{Vector{Float64},Vector{Float64},Vector{Float64},
                              Vector{Float64},Vector{Float64},Vector{Float64},
                              Vector{RGB{N0f8}}}}}
    has_t         :: Bool
    tail_length   :: Int
    tracks_active :: Bool
end

# Iterate over the segments a frame `t` should show. Returns `(pts_raw, segs_raw)`
# in NATIVE VOXELS — the caller projects. `segs_raw.t1` carries the arrival
# timepoint per segment and `segs_raw.tail` the tail length it was windowed by, for
# the shader's tail fade (`tailAlpha` in `shaders/overlay_quads.wgsl`, head = t + 1). `tail` is a column
# rather than a scalar so `merge_overlay_closures` can concatenate it like the rest.
function _state_at(state::OverlayState, t::Int)
    pts = get(state.pts_by_t, state.has_t ? t : 0, nothing)
    segs_raw = nothing
    if state.tracks_active && !isempty(state.segs_by_end)
        hi = t + 1
        lo = hi - state.tail_length + 1
        xs0 = Float64[]; ys0 = Float64[]; zs0 = Float64[]
        xs1 = Float64[]; ys1 = Float64[]; zs1 = Float64[]
        cs  = RGB{N0f8}[]; t1_vec = Int[]
        for e in lo:hi
            bag = get(state.segs_by_end, e, nothing)
            bag === nothing && continue
            for k in eachindex(bag.x0)
                push!(xs0, bag.x0[k]); push!(ys0, bag.y0[k]); push!(zs0, bag.z0[k])
                push!(xs1, bag.x1[k]); push!(ys1, bag.y1[k]); push!(zs1, bag.z1[k])
                push!(cs,  bag.colour[k]); push!(t1_vec, e)
            end
        end
        isempty(xs0) || (segs_raw = (; x0 = xs0, y0 = ys0, z0 = zs0,
                                       x1 = xs1, y1 = ys1, z1 = zs1,
                                       colour = cs, t1 = t1_vec,
                                       tail = fill(state.tail_length, length(t1_vec))))
    end
    (pts, segs_raw)
end

# ── Colour-by / colour-overrides — per-vertex colouring by an obs column ──────────
#
# Viewer colours points / track ribbons by a chosen obs column: categorical values
# (String, Bool, Integer) go through `category_colours` (the population palette by
# sorted position — a population never repaints a value, except a cluster column with cluster
# populations: their colours, `_cb_groups`); continuous columns (Float) go through a viridis-ish heat ramp
# normalised over the frame's df range. `colour_overrides` is a
# `{value_string → hex}` map that wins per-value.
#
# ONE resolver builds a per-row closure so the collection loop just does
# `_push_point!(t, xyz, cb_resolve(default_col, i))` at every push site — three
# extra characters per site, and colourBy lights up for populations AND tracks in
# BOTH 2D and 3D atomically.
#
# `track_color_mode` interaction — when `colour_by` is set, tracks force to
# `"pop"` (the arriving cell's colour, which the colour_by resolver already
# baked into `col`). Viewer's `color_by` overrides its categorical/speed
# palettes the same way; matching that keeps the browser view and the movie
# in the same colours. NOTE the target is "pop", not "solid": after the two
# modes diverged, "solid" paints a uniform palette[0] and would discard the
# colour_by result.

_prep_overrides(colour_overrides) = colour_overrides === nothing ? nothing :
    Dict{String,RGB{N0f8}}(String(k) => hex_to_rgb(String(v)) for (k, v) in colour_overrides)

# `_cb_prepare`'s `groups` for `cb_col` on segmentation `vn`: its cluster populations' colours
# (`cluster_pop_colours`; `track` = a track-table column), or `nothing` — no column, not a cluster
# column, or no population claims an id.
function _cb_groups(img, vn, cb_col; track::Bool)
    cb_col === nothing && return nothing
    g = cluster_pop_colours(img, cb_col, vn; track)
    isempty(g) ? nothing : _prep_overrides(g)
end
# a value's wire key, missing / nothing included (never a key)
_val_key_of(v) = (v === nothing || ismissing(v)) ? "" : Cecelia._val_key(v)

# The scale a colour-by column maps onto: `continuous` → the heat ramp over `range` (`nothing` = no
# finite value); else the categorical `levels`, sorted by `string`. Decided by `_is_categorical_col`
# on `kind_col` (the whole column — what a plot of it decides) — the rule the plots use, so a column is
# a ramp or a palette the same way in the movie, the viewer's payload (`valueKind`) and a plot.
# Several columns = several segmentations' tables, pooled as the viewer's `pooledColourScale`: the
# levels' union and the ranges' span, so a value is one colour on every segmentation drawn. The kind
# is the first table's. `nothing` / `missing` entries are "no value". `feature` = the column is a measured
# feature (a marker by name), not an obs result: a quantity, never a code set — as the plots
# apply the few-integer-levels rule to obs columns only.
function _cb_scale_of(cols::AbstractVector, cb_col::AbstractString; kind_col = nothing, feature::Bool = false)
    isempty(cols) && return nothing
    # a track id names a track: each its ribbon's colour (`track_id_colour`), never a ramp over the ids
    cb_col == TRACK_ID_COLUMN && return (; continuous = false, track = true, range = nothing, levels = Any[])
    continuous = feature || !Cecelia._is_categorical_col(something(kind_col, cols[1]), cb_col)
    if continuous
        vals = Float64[Float64(v) for c in cols for v in c if v isa Real && isfinite(Float64(v))]
        # a column with its own scale (the lens scores' z) keeps it — one colour, one value, every image
        fixed = Cecelia.fixed_colour_range(cb_col)
        return (; continuous, track = false,
                  range = fixed !== nothing ? fixed : isempty(vals) ? nothing : (minimum(vals), maximum(vals)),
                  levels = Any[])
    end
    present(c) = (v for v in c if !(v === nothing || ismissing(v)))
    # a table storing the column as text and another as numbers do not pool — their values could not
    # be sorted together; the other kind's values fall to the pop colour
    textual(c) = (f = iterate(present(c)); f === nothing ? nothing : f[1] isa AbstractString)
    kinds = filter(!isnothing, map(textual, cols))
    want = isempty(kinds) ? nothing : first(kinds)
    levels = sort(unique(Any[v for c in cols if textual(c) === want for v in present(c)]); by = category_sort_key)
    (; continuous, track = false, range = nothing, levels)
end

# The rows whose every `cols` value is a finite number — the cells the viewer can draw (its overlays
# payload sends only those) when `cols` are the centroid columns.
#
# COLUMN AT A TIME, never `df[i, c]` in a loop. Per-cell `df[i, name]` looks the column up by name and
# returns an untyped value on every call — over a whole cell table that dominates the overlays route.
# The `_col_*` helpers below are the function barrier: each receives one concrete column vector, so the
# loop inside is type-stable.
function _finite_rows(df, cols)
    keep = trues(size(df, 1))
    for c in cols
        keep .&= _finite_mask(getproperty(df, Symbol(c)))
    end
    keep
end
_finite_mask(v::AbstractVector) = BitVector(map(x -> x isa Real && isfinite(Float64(x)), v))
# `idx` picks rows (already finite where the column is a centroid); one typed output vector per column.
_col_f64(v::AbstractVector, idx) = Float64[Float64(v[i]) for i in idx]
_col_f32(v::AbstractVector, idx) = Float32[Float32(v[i]) for i in idx]
_col_int(v::AbstractVector, idx) = Int[Int(v[i]) for i in idx]
# `Cecelia._col_or` (whole column as Float64, a non-number → `d`) and `Cecelia._col_str` (as text) live
# in the package (`app/src/utils.jl`) — the pop resolvers there loop cell tables the same way.
# The columns `_build_overlay_state`'s loops read, typed ONCE per frame — every branch indexes these
# instead of `df[i, name]`. A non-number or NaN x/y/t/track reads as NaN and the loops skip it; `z`
# keeps the flat-plane 0.0 for a missing value. An absent column is an empty vector — the loops test
# presence first.
const _OverlayCols = NamedTuple{(:x, :y, :t, :z, :k, :ts, :pop),
    Tuple{Vector{Float64},Vector{Float64},Vector{Float64},Vector{Float64},Vector{Float64},Vector{String},Vector{String}}}
function _overlay_cols(df)::_OverlayCols
    has(c) = hasproperty(df, Symbol(c))
    C(c) = getproperty(df, Symbol(c))
    f(c, d) = has(c) ? Cecelia._col_or(C(c), d) : Float64[]
    s(c) = has(c) ? Cecelia._col_str(C(c)) : String[]
    (; x = f("centroid_x", NaN), y = f("centroid_y", NaN), t = f("centroid_t", NaN),
       z = f("centroid_z", 0.0), k = f("track_id", NaN), ts = s("track_source"), pop = s("pop"))
end

"""
    _cb_scale(img, value_names, colour_by) -> scale | nothing

One colour-by scale over the cell tables of `value_names` (`_cb_scale_of`), over the cells the viewer
can draw — a finite centroid on every axis, as its overlays payload. `nothing` when there is no
colour-by or no table holds the column — `_cb_prepare` then reads its own table's.
"""
# ── A track-table colour-by column on the cells ───────────────────────────────────
# A track clustering (`clusters.*` of `{vn}__tracks.h5ad`, clustTracks) is offered as a colour-by
# (`trackColourColumns`, gating_api.jl) but is not a cell column: each cell takes its TRACK's value
# through `track_id` (the track table's `label`). Every colour-by read goes through these two, so the
# viewer's dots, its scale, and the movie's dots, ribbons and mask all see the column.

"""`{track_id => value}` when `col` is a track-table column of `vn` and not a cell one, else `nothing`."""
function _track_colour_values(img, vn::AbstractString, col)
    _is_track_colour_col(img, vn, col) || return nothing
    c = String(col)
    tlp = label_props(img_track_props_path(img, vn))
    select_cols(tlp, [c])
    tdf = as_df(tlp)
    ids = Cecelia._col_or(getproperty(tdf, :label), NaN)
    vals = tdf[!, c]
    Dict{Int,Any}(Int(ids[i]) => vals[i] for i in eachindex(ids) if isfinite(ids[i]))
end

"""Whether `col` is a track-table column of `vn` and not a cell one (no read of its values)."""
function _is_track_colour_col(img, vn::AbstractString, col)::Bool
    col === nothing && return false
    c = String(col)
    lp = label_props(img; value_name = vn)
    (c in col_names(lp; data_type = :obs) || !isempty(selectable_cols(lp, [c]))) && return false
    path = img_track_props_path(img, vn)
    isfile(path) && c in col_names(label_props(path); data_type = :obs)
end

"""Add `col` to a cell `df` holding `track_id`: each cell its track's value (`missing` untracked)."""
function _add_track_colour_col!(df, tv, col)
    (tv === nothing || hasproperty(df, Symbol(col)) || !hasproperty(df, :track_id)) && return df
    tid = Cecelia._col_or(getproperty(df, :track_id), NaN)
    df[!, String(col)] = Any[Cecelia.is_track_id(t) ? get(tv, Int(t), missing) : missing for t in tid]
    df
end

function _cb_scale(img, value_names, colour_by)
    (colour_by === nothing || isempty(String(colour_by))) && return nothing
    cb_col = String(colour_by)
    cols = Any[]; kind_col = nothing; feature = false
    for v in unique(String.(value_names))
        try
            lp = label_props(img; value_name = v)
            tv = _track_colour_values(img, v, cb_col)
            tv === nothing && isempty(selectable_cols(lp, [cb_col])) && continue
            # a marker by name is a feature (a quantity); an obs or track-table result is not
            kind_col === nothing && (feature = tv === nothing && !(cb_col in col_names(lp; data_type = :obs)))
            view_centroid_cols(lp)
            select_cols(lp, tv === nothing ? [cb_col] : ["track_id"])
            df = _add_track_colour_col!(as_df(lp), tv, cb_col)
            keep = _finite_rows(df, [c for c in String.(propertynames(df)) if startswith(c, "centroid_")])
            kind_col === nothing && (kind_col = df[!, cb_col])
            push!(cols, df[keep, cb_col])
        catch e
            @warn "colour-by scale: column read failed" value_name = v colour_by exception = e
        end
    end
    isempty(cols) ? nothing : _cb_scale_of(cols, cb_col; kind_col, feature)
end

# Given a df that has the `colour_by` column present, return a per-row resolver
# `(default_col::RGB, i::Int) -> RGB`. `nothing` means colourBy is disabled OR the
# column is absent — the caller falls back to the pop's own colour. Levels are coloured by
# `category_colours` exactly as the viewer's `categoryColours` does. `scale` (`_cb_scale`) is the
# one shared over every segmentation drawn; `nothing` = this table's own. A row with no value (missing,
# NaN, a level outside the scale) is `NO_VALUE_COLOUR` — the viewer's `colourByValue` — not
# `default_col`: a pop colour there read as a value. An override for the value still wins.
function _cb_prepare(df, cb_col::Union{Nothing,String},
                     cb_overrides::Union{Nothing,Dict{String,RGB{N0f8}}}; scale = nothing,
                     groups::Union{Nothing,Dict{String,RGB{N0f8}}} = nothing)
    cb_col === nothing && return nothing
    sym = Symbol(cb_col)
    sym in propertynames(df) || return nothing
    col = df[!, sym]
    scale = something(scale, _cb_scale_of([col], cb_col))
    if scale.track
        return (default, i) -> begin
            v = col[i]
            (v isa Real && isfinite(Float64(v)) && v > 0) || return NO_VALUE_COLOUR
            cb_overrides === nothing || (k = string(round(Int, v)); haskey(cb_overrides, k) && return cb_overrides[k])
            track_id_colour(v)
        end
    elseif scale.continuous
        (lo, hi) = something(scale.range, (0.0, 1.0))
        span = hi - lo
        return (default, i) -> begin
            v = col[i]
            (v isa Real && isfinite(Float64(v))) || return NO_VALUE_COLOUR
            if cb_overrides !== nothing
                # Try `string(v)` first, then `string(Int(v))` when v is an integer-valued Real.
                # Frontend override maps come from user-typed values in the settings pane; a user
                # types `"0"` for a category the AnnData column stores as `0.0`, so match both.
                k = string(v)
                haskey(cb_overrides, k) && return cb_overrides[k]
                if v isa Real && isfinite(Float64(v)) && isinteger(Float64(v))
                    ki = string(Int(v))
                    haskey(cb_overrides, ki) && return cb_overrides[ki]
                end
            end
            # a zero-width range shades at the ramp's middle, as the viewer's `colourByValue`
            _heat_ramp(span > 0 ? clamp((Float64(v) - lo) / span, 0.0, 1.0) : 0.5)
        end
    else
        uniq = scale.levels
        hexes = category_colours(uniq)
        palette = Dict{Any,RGB{N0f8}}(k => hex_to_rgb(String(v)) for (k, v) in hexes)
        return (default, i) -> begin
            v = col[i]
            if cb_overrides !== nothing
                # Try `string(v)` first, then `string(Int(v))` when v is an integer-valued Real.
                # Frontend override maps come from user-typed values in the settings pane; a user
                # types `"0"` for a category the AnnData column stores as `0.0`, so match both.
                k = string(v)
                haskey(cb_overrides, k) && return cb_overrides[k]
                if v isa Real && isfinite(Float64(v)) && isinteger(Float64(v))
                    ki = string(Int(v))
                    haskey(cb_overrides, ki) && return cb_overrides[ki]
                end
            end
            # a cluster column with cluster populations: the population's colour, an id in none "no value"
            groups === nothing || return get(groups, _val_key_of(v), NO_VALUE_COLOUR)
            haskey(palette, v) && return palette[v]
            NO_VALUE_COLOUR
        end
    end
end

# ── The viewer's per-pop eyes on a recorded look (#1784) ─────────────────────────
# The viewer draws a pop's points and its cell-track ribbon each by its OWN eye — user intent, apart
# from the Population Manager's `show`, which only seeds a pop the viewer has no stored eye for
# (`frontend/src/utils/viewer/popEyes.ts`). A look read off the viewer carries both bags as
# `{valueName => {"<popType>::<path>" => on}}` (`popEyes` / `ribbonEyes`); a batch carries none and
# draws `show`.

"""
    parse_look_eyes(raw) -> Dict{String,Dict{String,Bool}}

A look's eye bag (`popEyes` / `ribbonEyes`), either key spelling; anything else is no eyes.
"""
function parse_look_eyes(raw)::Dict{String,Dict{String,Bool}}
    out = Dict{String,Dict{String,Bool}}()
    raw isa AbstractDict || return out
    for (vn, e) in raw
        e isa AbstractDict || continue
        out[String(vn)] = Dict{String,Bool}(String(k) => v for (k, v) in e if v isa Bool)
    end
    out
end

"""
    look_eye_on(eyes, vn, pop_type, path, fallback) -> Bool

Whether a pop's eye is on — its stored eye on segmentation `vn`, keyed by pop type AND path (two pop
types can share a path on one segmentation), else `fallback` (the manager's `show`) — the viewer's
`popEyeOn`.
"""
look_eye_on(eyes::AbstractDict, vn, pop_type, path, fallback::Bool) =
    look_eye_on(get(eyes, String(vn), Dict{String,Bool}()), pop_type, path, fallback)
# one segmentation's bag (`eyes[vn]`); `nothing` = no eyes
look_eye_on(seg_eyes::Union{Nothing,AbstractDict}, pop_type, path, fallback::Bool) =
    seg_eyes === nothing ? fallback : get(seg_eyes, "$(pop_type)::$(path)", fallback)

# A pop drawn by the manager's `show` — every batch, and every pop a look has no eye for.
_shown(_path, show::Bool) = show

"""
    plan_ribbon_eye(plan, vn, lvn, pop_type, path, show) -> Bool

Whether pop `path` of layer `(lvn, pop_type)` has its cell-track ribbon eye on under an overlay plan
(`overlay_track_plan`): the look's ribbon eye, else `show` minus the path-only `hidden_track_pops`
(`""` = the pops' own segmentation `vn`). The renderer (`viewer_overlay_closure`) and the title card
(`_config_overlay_pops`) both ask here.
"""
function plan_ribbon_eye(plan, vn::AbstractString, lvn::AbstractString, pop_type, path, show::Bool)
    p = String(path)
    hidden = p in get(plan.hidden_track_pops, String(lvn), String[]) ||
             (lvn == vn && p in get(plan.hidden_track_pops, "", String[]))
    look_eye_on(plan.ribbon_eyes, lvn, pop_type, p, show && !hidden)
end

# Native-voxel collection. Three branches:
#   * `all_tracks = true`  → whole-segmentation ribbons (every cell with `track_id > 0`)
#   * cell pop_types       → `resolve_pops` + centroid table
#   * track pop_types      → `pop_df(...; granularity=:cell)` (gates live on `track_props`)
# All three funnel into the SAME `_push_point!` / `_push_track!`, and every track colour goes through
# ONE hop colouring (`_colour_hops`). If any of these behaviours are wrong here, every downstream
# author is wrong the same way — which is the drift guarantee.
#
# `_overlay_parts` is the read: points (coloured) and the raw track histories, keyed
# `(track id, group)`, each entry carrying its cell's colour — so a track whose colour-by value
# changes (an HMM state switch) stays ONE history, hop for hop — the group is the pop path a ribbon belongs to (`""` for whole
# segmentation tracks), so a caller can make each pop its own ribbon source, as the viewer does.
# A pop's points are read when `point_on(path, show)`, its tracks when `track_on(path, show)` — the
# manager's `show` by default; a viewer look passes its point / ribbon eyes (`look_eye_on`).
function _overlay_parts(img; value_name::AbstractString, pop_type::PopTypeArg,
                        pops_filter::Union{Nothing,AbstractVector{<:AbstractString}} = nothing,
                        include_tracks::Bool = true,
                        all_tracks::Bool = false,
                        all_tracks_colour::AbstractString = OVERLAY_GREY,
                        colour_by::Union{Nothing,AbstractString} = nothing,
                        colour_overrides::Union{Nothing,AbstractDict} = nothing,
                        cb_scale = nothing,
                        point_on::Function = _shown, track_on::Function = _shown,
                        dim_untracked::Bool = false, hide_untracked::Bool = false)
    cb_col = (colour_by === nothing || isempty(String(colour_by))) ? nothing : String(colour_by)
    cb_overrides_rgb = _prep_overrides(colour_overrides)
    pt = string(pop_type)
    vn = String(value_name)
    cb_track = _track_colour_values(img, vn, cb_col)
    cb_groups = _cb_groups(img, vn, cb_col; track = cb_track !== nothing)
    # the scale is the whole table's drawable cells (as the viewer's payload), never the subset a
    # pop-filtered read holds
    cb_col === nothing || cb_scale !== nothing || (cb_scale = _cb_scale(img, [vn], cb_col))
    is_track_pt = is_track_grained(pt)

    lp   = label_props(img; value_name = vn)
    hasT = !isempty(temporal_columns(lp))
    obs  = col_names(lp; data_type = :obs)
    hasK = "track_id" in obs
    # a marker colour-by (`CD4`, `af_CD4`) is a feature, not an obs column: the pop read names it
    cb_var = cb_col !== nothing && !(cb_col in obs) && !isempty(selectable_cols(lp, [cb_col]))

    pts_by_t   = Dict{Int,NamedTuple{(:x, :y, :z, :colour),
                        Tuple{Vector{Float64},Vector{Float64},
                              Vector{Float64},Vector{RGB{N0f8}}}}}()
    track_hist = Dict{Tuple{Int,String},Vector{Tuple{Int,Float64,Float64,Float64,RGB{N0f8}}}}()
    _push_point!(t, xyz, colour) = begin
        bag = get!(pts_by_t, t) do
            (; x = Float64[], y = Float64[], z = Float64[], colour = RGB{N0f8}[])
        end
        push!(bag.x, xyz[1]); push!(bag.y, xyz[2]); push!(bag.z, xyz[3])
        push!(bag.colour, colour)
    end
    _push_track!(kid, colour, t, xyz, group::AbstractString = "") = begin
        hist = get!(track_hist, (kid, String(group)), Tuple{Int,Float64,Float64,Float64,RGB{N0f8}}[])
        push!(hist, (t, xyz[1], xyz[2], xyz[3], colour))
    end

    if all_tracks
        if !hasK
            @warn "_build_overlay_state: all_tracks requested but no track_id column" value_name = vn
        else
            view_centroid_cols(lp; order = [:x, :y, :z])
            select_cols(lp, ["track_id"])
            cb_col === nothing || cb_track !== nothing || select_cols(lp, [cb_col])
            df = _add_track_colour_col!(as_df(lp), cb_track, cb_col)
            has_z = "centroid_z" in names(df)
            default_col = hex_to_rgb(String(all_tracks_colour))
            cb_resolve = _cb_prepare(df, cb_col, cb_overrides_rgb; scale = cb_scale, groups = cb_groups)
            c = _overlay_cols(df)
            @inbounds for i in 1:size(df, 1)
                px = c.x[i]; py = c.y[i]
                (isnan(px) || isnan(py)) && continue
                t = hasT ? c.t[i] : 0.0
                (hasT && !isfinite(t)) && continue
                pz = has_z ? c.z[i] : 0.0
                ti = hasT ? Int(round(t)) : 0
                colour = cb_resolve === nothing ? default_col : cb_resolve(default_col, i)
                _push_point!(ti, (px, py, pz), colour)
                if include_tracks
                    traw = c.k[i]
                    isfinite(traw) || continue
                    kid = Int(round(traw))
                    kid > 0 || continue
                    _push_track!(kid, colour, ti, (px, py, pz))
                end
            end
        end
    elseif !is_track_pt
        pops = try
            resolve_pops(img, pt; value_name = vn)
        catch e
            @warn "_build_overlay_state: resolve_pops failed" value_name pop_type exception = e
            NamedTuple[]
        end
        if pops_filter !== nothing
            want = Set(String(p) for p in pops_filter)
            pops = [p for p in pops if String(p.path) in want]
        end
        view_centroid_cols(lp; order = [:x, :y, :z])
        hasK && select_cols(lp, ["track_id"])
        # the run that authored each cell's track (MULTI_POP_TRACKING_ORPHANS_PLAN.md) — a pop's ribbon
        # keeps its own tracks and unattributed ones, as the viewer's `filterPayloadByTrackSource`
        hasTS = hasK && "track_source" in obs
        hasTS && select_cols(lp, ["track_source"])
        cb_col === nothing || cb_track !== nothing || select_cols(lp, [cb_col])
        df = _add_track_colour_col!(as_df(lp), cb_track, cb_col)
        has_z = "centroid_z" in names(df)
        n = size(df, 1)
        # Typed columns ONCE (`_overlay_cols`), then index them per label — never `df[i, name]`.
        c = _overlay_cols(df)
        cx, cy, ct, cz, ck, cts = c.x, c.y, c.t, c.z, c.k, c.ts
        clab = _col_int(getproperty(df, :label), 1:n)::Vector{Int}
        row_of = Dict{Int,Int}()
        sizehint!(row_of, n)
        @inbounds for i in 1:n
            row_of[clab[i]] = i
        end
        cb_resolve = _cb_prepare(df, cb_col, cb_overrides_rgb; scale = cb_scale, groups = cb_groups)
        for p in pops
            show = Bool(get(p, :show, true))
            pon = point_on(String(p.path), show)
            default_col = hex_to_rgb(String(p.colour))
            # A pop is ribbon-drawable when it was TYPED as a track pop OR when its cells actually
            # hold `track_id > 0` (a hand-drawn flow gate over cells that were later tracked). Data
            # fact + typed fact, both required to pass; `hasK` still gates on the segmentation
            # actually having a track_id column at all. See MULTI_POP_TRACKING_PLAN.md Decision 2.
            is_track_pop = (Bool(get(p, :is_track, false)) ||
                            Bool(get(p, :has_tracks, false))) && hasK
            ton = include_tracks && is_track_pop && track_on(String(p.path), show)
            (pon || ton) || continue
            uid = String(something(get(p, :uid, nothing), ""))
            for L in p.labels
                i = get(row_of, Int(L), 0)
                i == 0 && continue
                px = cx[i]; py = cy[i]
                (isnan(px) || isnan(py)) && continue
                t = hasT ? ct[i] : 0.0
                (hasT && !isfinite(t)) && continue
                pz = has_z ? cz[i] : 0.0
                ti = hasT ? Int(round(t)) : 0
                colour = cb_resolve === nothing ? default_col : cb_resolve(default_col, i)
                untracked = hasK && !Cecelia.is_track_id(ck[i])
                pon && !(hide_untracked && untracked) &&
                    _push_point!(ti, (px, py, pz), (dim_untracked && untracked) ? _dim_untracked(colour) : colour)
                if ton
                    traw = ck[i]
                    isfinite(traw) || continue
                    kid = Int(round(traw))
                    kid > 0 || continue
                    if hasTS && !isempty(uid)
                        tsv = cts[i]
                        (isempty(tsv) || tsv == Cecelia.WHOLE_SEG_TRACK_SOURCE || tsv == uid) || continue
                    end
                    _push_track!(kid, colour, ti, (px, py, pz), String(p.path))
                end
            end
        end
    else
        # Track path — `pop_df(; granularity=:cell)` for track/trackclust: their gates live on
        # `track_props` and `resolve_pops`'s cell fetch cannot evaluate them.
        m = try
            load_pop_tree(img; value_name = vn, pop_type = pt)
        catch e
            @warn "_build_overlay_state: load_pop_tree failed" value_name pop_type exception = e
            nothing
        end
        pop_meta = Dict{String,NamedTuple}()
        want_paths = String[]
        if m !== nothing
            paths = String[path for path in pop_paths(m) if !pop_at(m, path).transient]
            if pops_filter !== nothing
                pf = Set(String(p) for p in pops_filter)
                paths = [p for p in paths if p in pf]
            end
            for path in paths
                p = pop_at(m, path)
                show = Bool(hasproperty(p, :show) ? p.show : true)
                pon = point_on(String(path), show); ton = include_tracks && track_on(String(path), show)
                (pon || ton) || continue
                pop_meta[String(path)] = (colour = hex_to_rgb(String(p.colour)), pon, ton)
                push!(want_paths, String(path))
            end
        end
        if !isempty(want_paths)
            df = try
                # `expand_cluster_pops=false`: ONE segmentation's overlay — the run-wide expansion would
                # draw every co-clustered segmentation's cells on it (as `resolve_pops`, the viewer's).
                pop_df(img, pt, want_paths; value_name = vn, granularity = :cell,
                       centroids = :pixel, include_x = false, include_obs = true,
                       pop_cols = cb_var ? [cb_col] : nothing, expand_cluster_pops = false)
            catch e
                @warn "_build_overlay_state: pop_df failed" value_name pop_type paths = want_paths exception = e
                nothing
            end
            df === nothing || _add_track_colour_col!(df, cb_track, cb_col)
            if df !== nothing && size(df, 1) > 0
                col_exists(c) = c in names(df)
                has_z = col_exists("centroid_z")
                # `pop_df(include_obs=true)` already surfaced every obs column; a marker colour-by
                # (`cb_var`) was asked for by name through `pop_cols`.
                cb_resolve = _cb_prepare(df, cb_col, cb_overrides_rgb; scale = cb_scale, groups = cb_groups)
                c = _overlay_cols(df)
                # presence tested ONCE, not `names(df)` per row per column
                hx = col_exists("centroid_x") && col_exists("centroid_y")
                ht = col_exists("centroid_t"); hp = col_exists("pop"); hk = col_exists("track_id")
                fallback_path = first(want_paths)
                @inbounds for i in 1:size(df, 1)
                    hx || break
                    px = c.x[i]; py = c.y[i]
                    (isnan(px) || isnan(py)) && continue
                    t = ht ? c.t[i] : 0.0
                    (ht && !isfinite(t)) && continue
                    pz = has_z ? c.z[i] : 0.0
                    ti = ht ? Int(round(t)) : 0
                    pop_path = hp ? c.pop[i] : fallback_path
                    meta = get(pop_meta, pop_path, nothing)
                    meta === nothing && continue
                    default_col = meta.colour
                    colour = cb_resolve === nothing ? default_col : cb_resolve(default_col, i)
                    meta.pon && _push_point!(ti, (px, py, pz), colour)
                    if meta.ton && hk
                        traw = c.k[i]
                        isfinite(traw) || continue
                        kid = Int(round(traw))
                        kid > 0 || continue
                        _push_track!(kid, colour, ti, (px, py, pz), pop_path)
                    end
                end
            end
        end
    end
    (; pts_by_t, track_hist, hasT)
end


# One hop of a track: arrival frame, track id, the two ends (native voxels), the arriving cell's colour.
const _Hop = Tuple{Int,Int,Float64,Float64,Float64,Float64,Float64,Float64,RGB{N0f8}}

const _SegBag = NamedTuple{(:x0, :y0, :z0, :x1, :y1, :z1, :colour),
                           Tuple{Vector{Float64},Vector{Float64},Vector{Float64},
                                 Vector{Float64},Vector{Float64},Vector{Float64},Vector{RGB{N0f8}}}}

"""
    _hops_of(track_hist; group = nothing) -> Vector{_Hop}

A track history's hops — one per pair of CONSECUTIVE frames: a tracker gap is not drawn across, as in
the viewer (`buildMultiTrackBuffer`). `group` keeps one pop's ribbon (`nothing` = all). A hop carries
its ARRIVING cell's colour (the viewer's `'cell'` mode reads the end row too).
"""
function _hops_of(track_hist; group::Union{Nothing,AbstractString} = nothing)
    out = _Hop[]
    for ((kid, g), hist) in track_hist
        (group === nothing || g == group) || continue
        length(hist) >= 2 || continue
        sort!(hist; by = first)
        for k in 1:(length(hist) - 1)
            t0, x0, y0, z0 = hist[k]
            t1, x1, y1, z1, col = hist[k + 1]
            t1 - t0 == 1 || continue
            push!(out, (t1, kid, x0, y0, z0, x1, y1, z1, col))
        end
    end
    out
end

"""
    _colour_hops(sources, mode; um = (1.0, 1.0, 1.0)) -> Dict{Int,_SegBag}

Colour every ribbon source's hops by the viewer's rule (`buildMultiTrackBuffer` — keep the two in
step) and bucket them by arrival frame. `sources` is `[(; hops, solid, pop)]` in the viewer's source
order; source `i`'s fallback colour is the palette's `i`-th, as there.
  * "track" — `palette[|track id| % n]`, the track's own colour whatever its source;
  * "speed" — the hop's length in µm (x, y, z — `um` is µm per native voxel), on the heat ramp over
    the range of EVERY source's hops, so one speed is one colour across the frame;
  * "solid" — the source's colour (`solid`: its Tracks-legend colour), else the palette's `i`-th;
  * "pop"   — the source's population colour (`pop`), else the palette's `i`-th;
  * "cell"  — each hop's arriving-cell colour (a colour-by column: HMM states along a track); a
    source read without a colour-by (`cb = false`: per-segmentation tracks; track clusters with no
    column) takes its "pop" colour, as the viewer's source without values does;
  * "subpop" / "class" — the source's `step(track id, frame)` (`_step_colours`: the arriving cell's
    sub-population, or the track's class); a source without one takes its "pop" colour.
"""
function _colour_hops(sources, mode::AbstractString; um = (1.0, 1.0, 1.0), heads = nothing)
    pal = CECELIA_TRACK_PALETTE; n = length(pal)
    len(h) = sqrt(((h[6] - h[3]) * um[1])^2 + ((h[7] - h[4]) * um[2])^2 + ((h[8] - h[5]) * um[3])^2)
    lo = Inf; hi = -Inf
    if mode == "speed"
        for s in sources, h in s.hops
            v = len(h); lo = min(lo, v); hi = max(hi, v)
        end
    end
    span = (isfinite(lo) && hi > 0 && hi > lo) ? hi - lo : 0.0
    grey = RGB{N0f8}(0.9, 0.9, 0.9)
    segs = Dict{Int,_SegBag}()
    for (i, s) in enumerate(sources)
        own = pal[mod(i - 1, n) + 1]
        solid = something(s.solid, own); popc = something(s.pop, own)
        for h in s.hops
            colour = mode == "speed" ? (span > 0 ? _heat_ramp((len(h) - lo) / span) : grey) :
                     mode == "solid" ? solid :
                     mode == "pop"   ? popc :
                     mode == "cell"  ? (get(s, :cb, true) ? h[9] : popc) :
                     mode in TRACK_STEP_MODES ? (st = get(s, :step, nothing); st === nothing ? popc : st(h[2], h[1])) :
                     track_id_colour(h[2])
            bag = get!(segs, h[1]) do
                (; x0 = Float64[], y0 = Float64[], z0 = Float64[],
                   x1 = Float64[], y1 = Float64[], z1 = Float64[], colour = RGB{N0f8}[])
            end
            push!(bag.x0, h[3]); push!(bag.y0, h[4]); push!(bag.z0, h[5])
            push!(bag.x1, h[6]); push!(bag.y1, h[7]); push!(bag.z1, h[8])
            push!(bag.colour, colour)
            (heads !== nothing && get(s, :heads, false) === true) &&
                _note_head!(get!(_HeadBag, heads, i), h, colour)
        end
    end
    segs
end

# A track's head dot (`_track_heads`): each tracked cell at its frame, in the colour of the hop that
# ARRIVES at it — a track's first cell in its first hop's. Keyed `(t, x, y, z)`; a bag holds
# `key => (colour, arrived)`, so an arrival overwrites a departure and never the reverse.
# `_colour_hops(...; heads)` fills one bag per source marked `heads`, by source index.
const _HeadBag = Dict{NTuple{4,Float64},Tuple{RGB{N0f8},Bool}}
function _note_head!(heads::_HeadBag, h, colour)
    heads[(h[1], h[6], h[7], h[8])] = (colour, true)
    k0 = (h[1] - 1, h[3], h[4], h[5])
    get(heads, k0, (colour, false))[2] || (heads[k0] = (colour, false))
    heads
end

"""
    _track_heads(heads, drawn) -> Dict{Int, points bag}

The head dots of the per-segmentation tracks (`_colour_hops(...; heads)`, sources marked `heads`): a
dot on every tracked cell in its ribbon's colour, so tracks drawn with no population still show where
each cell is — except a cell a population already draws as a dot (`drawn`, the same `(t, x, y, z)`
key). The viewer's `trackHeadLayers` (`viewerOverlays.ts`).
"""
function _track_heads(heads, drawn)
    out = Dict{Int,NamedTuple{(:x, :y, :z, :colour),Tuple{Vector{Float64},Vector{Float64},Vector{Float64},Vector{RGB{N0f8}}}}}()
    for (k, (colour, _)) in heads
        k in drawn && continue
        bag = get!(out, Int(k[1])) do
            (; x = Float64[], y = Float64[], z = Float64[], colour = RGB{N0f8}[])
        end
        push!(bag.x, k[2]); push!(bag.y, k[3]); push!(bag.z, k[4]); push!(bag.colour, colour)
    end
    out
end

"""
    _step_colours(img, value_name, pop_type, path, mode) -> Union{Nothing, Function}

A cell-track ribbon's colour per step in the sub-population modes — the viewer's `stepRgbFor`
(`utils/viewer/trackClass.ts`): `(track id, frame) -> RGB`. "subpop" → the arriving cell's first
sub-population (`track_step_children`); "class" → the track's class (`track_classes`). Either is
`TRACK_MIXED_COLOUR` where no sub-population holds the step / the track is mixed. `nothing` for any
other mode, a non-flow layer, or a population with no sub-populations (the ribbon keeps its colour).
"""
function _step_colours(img, value_name::AbstractString, pop_type, path::AbstractString, mode::AbstractString)
    (mode in TRACK_STEP_MODES && string(pop_type) == "flow") || return nothing
    m = load_pop_tree(img; value_name = value_name, pop_type = "flow")
    has_pop(m, path) || return nothing
    colour(c) = hex_to_rgb(m.pops[c].colour)
    if mode == "class"
        r = track_classes(img; value_name, parent = path)
        isempty(r.children) && return nothing
        by = Dict(t => (c == Cecelia.TRACK_CLASS_MIXED ? TRACK_MIXED_COLOUR : colour(c)) for (t, c) in zip(r.table.track_id, r.table.class))
        return (kid, _t) -> get(by, kid, TRACK_MIXED_COLOUR)
    end
    s = track_step_children(img; value_name, parent = path)
    isempty(s.children) && return nothing
    cols = [colour(c) for c in s.children]
    (kid, t) -> (j = get(s.step, (kid, t), 0); j == 0 ? TRACK_MIXED_COLOUR : cols[j])
end

# µm per native voxel, (x, y, z) — the speed colouring's metric (the viewer's payload is in µm).
function _voxel_um(img)
    try
        sizes = first(img_physical_sizes(img))
        (physical_size_for_axis(sizes, :x), physical_size_for_axis(sizes, :y), physical_size_for_axis(sizes, :z))
    catch
        (1.0, 1.0, 1.0)
    end
end

_track_mode(mode::AbstractString) = mode in TRACK_COLOR_MODES ? String(mode) :
    (@warn "unknown track_color_mode, falling back to \"track\"" mode = mode; "track")

# One (segmentation, pop type) read as ONE ribbon source — `build_overlays3d_for`. A colour-by column
# colours the tracks by the arriving cell ("cell"); "pop" is each cell's own pop / source colour.
function _build_overlay_state(img; value_name::AbstractString, pop_type::PopTypeArg,
                              pops_filter::Union{Nothing,AbstractVector{<:AbstractString}} = nothing,
                              include_tracks::Bool = true,
                              tail_length::Int = 30,
                              all_tracks::Bool = false,
                              all_tracks_colour::AbstractString = OVERLAY_GREY,
                              track_color_mode::AbstractString = "track",
                              solid_colour::Union{Nothing,AbstractString} = nothing,
                              colour_by::Union{Nothing,AbstractString} = nothing,
                              colour_overrides::Union{Nothing,AbstractDict} = nothing)
    parts = _overlay_parts(img; value_name, pop_type, pops_filter, include_tracks, all_tracks,
                           all_tracks_colour, colour_by, colour_overrides)
    tracks_active = include_tracks && parts.hasT && tail_length > 0
    cb_on = colour_by !== nothing && !isempty(String(colour_by))
    mode = _track_mode(track_color_mode)
    mode = (cb_on || mode == "pop") ? "cell" : mode
    src = (; hops = tracks_active ? _hops_of(parts.track_hist) : _Hop[],
             solid = solid_colour === nothing ? nothing : hex_to_rgb(String(solid_colour)), pop = nothing)
    OverlayState(parts.pts_by_t, _colour_hops([src], mode; um = _voxel_um(img)), parts.hasT,
                 tail_length, tracks_active)
end

# ── The viewer's overlays, as one plan ─────────────────────────────────────────────
# What the browser viewer draws (`ViewerWindow.vue` → `loadOverlays` + `rebuildOverlays`), and so
# what a movie of it must draw. Only the MASK is one segmentation at a time; nothing else is a property
# of the shown segmentation (docs/todo/VIEWER_OVERLAY_PARITY_PLAN.md):
#   • pop dots — every segmentation's shown pops, of every cell pop type that is on;
#   • cell-track ribbons — those pops' tracks ("Show cell-track ribbons"), one ribbon source per pop,
#     minus the pops whose ribbon eye is off (`hiddenTrackPops`, per segmentation);
#   • per-segmentation tracks — every segmentation whose track eye is on;
#   • track-cluster ribbons — the shown trackclust pops of EVERY segmentation.
# A segmentation with track-cluster pops draws only those while the chip is on: its plain and
# cell-track ribbons stand down (trackclust colours the SAME tracks by cluster — both would stack two
# ribbons per track). Every ribbon is coloured by ONE rule (`_colour_hops`) over all of them.

"""
    overlay_track_plan(ov) -> (; segs, gated, hidden_track_pops, trackclust, pop_types,
                                 mask_pop_types, pop_all_segs, track_colours, pop_eyes, ribbon_eyes)

The plan half of an overlays dict (`_overlays_raw_from_config`, either key spelling):
  * `segs` — per-segmentation sources `[(valueName, colour)]`; `""` valueName = the overlays' own
    segmentation, `""` colour = the viewer's default (the palette by source position);
  * `gated` — cell-track ribbons; `trackclust` — the chip;
  * `hidden_track_pops` — `{valueName => paths}` whose ribbon eye is off (`""` = the pops' segmentation);
  * `pop_types` / `pop_all_segs` — the pop layers: these cell pop types on every segmentation (a
    viewer look), else the caller's one `(valueName, popType)` (a batch);
  * `mask_pop_types` — the pop types a look's mask is coloured by when not `pop_types` (the viewer's
    *Colour* on track clusters: `["trackclust"]`); empty = `pop_types` (`mask_pop_scope`);
  * `track_colours` — the viewer's Tracks-legend colours, keyed as its sources are (`vn`,
    `vn::path`, `vn::popType::path`, `vn::trackclust::path`);
  * `skeletons` / `spatial_graphs` / `region_edges` — `(name, colour)` lines drawn static: a look's
    skeletons, neighbour graphs and region boundaries (`plan_draws_lines`);
  * `pop_eyes` / `ribbon_eyes` — a viewer look's point and ribbon eyes (`parse_look_eyes`); empty for
    a batch. A pop with an eye draws by it, whatever its `show`; a ribbon eye outranks
    `hidden_track_pops`, which is path-only.
A dict without `trackSegs` (the smoke route, older callers) reads the legacy `allTracks` /
`includeTracks` / `trackSources` keys the same way they always drew.
"""
function overlay_track_plan(ov)
    g(k, d) = (v = get(ov, Symbol(k), nothing); v === nothing ? get(ov, String(k), d) : v)
    hidden = g("hiddenTrackPops", nothing)
    hidden_track_pops = Dict{String,Vector{String}}()
    if hidden isa AbstractDict
        for (k, v) in hidden
            v isa AbstractVector && (hidden_track_pops[String(k)] = String[String(x) for x in v])
        end
    elseif hidden isa AbstractVector
        hidden_track_pops[""] = String[String(x) for x in hidden]
    end
    trackclust = Bool(g("showTrackclust", false))
    pts_raw = g("popTypes", nothing)
    pop_types = pts_raw isa AbstractVector ? String[String(x) for x in pts_raw] : String[]
    mpts_raw = g("maskPopTypes", nothing)
    mask_pop_types = mpts_raw isa AbstractVector ? String[String(x) for x in mpts_raw] : String[]
    pop_all_segs = Bool(g("popAllSegmentations", false))
    tc_raw = g("trackSourceColours", nothing)
    track_colours = tc_raw isa AbstractDict ?
        Dict{String,String}(String(k) => String(v) for (k, v) in tc_raw if v isa AbstractString && !isempty(v)) :
        Dict{String,String}()
    pop_eyes = parse_look_eyes(g("popEyes", nothing))
    ribbon_eyes = parse_look_eyes(g("ribbonEyes", nothing))
    # the skeletons drawn as lines, `{valueName => colour}` (a look's `skeletons`, `skeleton_segments`)
    sk_raw = g("skeletons", nothing)
    skeletons = sk_raw isa AbstractDict ?
        sort!(Tuple{String,String}[(String(k), v isa AbstractString ? String(v) : "") for (k, v) in sk_raw]) :
        Tuple{String,String}[]
    # the neighbour graphs drawn as lines, `{suffix => colour}` (a look's `spatialGraphs`, `spatial_graph_segments`)
    sg_raw = g("spatialGraphs", nothing)
    spatial_graphs = sg_raw isa AbstractDict ?
        sort!(Tuple{String,String}[(String(k), v isa AbstractString ? String(v) : "") for (k, v) in sg_raw]) :
        Tuple{String,String}[]
    gw = g("spatialGraphWidth", nothing)
    spatial_graph_width = gw isa Real && gw > 0 ? Float64(gw) : SPATIAL_GRAPH_WIDTH
    # only the edges between cells of the pops drawn (a look's `spatialGraphPopsOnly`)
    spatial_graph_pops_only = Bool(something(g("spatialGraphPopsOnly", false), false))
    # the region boundaries drawn as lines, `{name => colour}` (a look's `regionEdges`, `region_edge_segments`)
    re_raw = g("regionEdges", nothing)
    region_edges = re_raw isa AbstractDict ?
        sort!(Tuple{String,String}[(String(k), v isa AbstractString ? String(v) : "") for (k, v) in re_raw]) :
        Tuple{String,String}[]
    rw = g("regionEdgeWidth", nothing)
    region_edge_width = rw isa Real && rw > 0 ? Float64(rw) : REGION_EDGE_WIDTH
    # "Tracked only": the segmentations whose untracked cells' dots are dimmed (a viewer look's)
    du_raw = g("dimUntracked", nothing)
    dim_untracked = du_raw isa AbstractVector ? Set{String}(String(x) for x in du_raw) : Set{String}()
    # "Untracked: hide": the segmentations whose untracked cells' dots are not drawn at all
    hu_raw = g("hideUntracked", nothing)
    hide_untracked = hu_raw isa AbstractVector ? Set{String}(String(x) for x in hu_raw) : Set{String}()
    rest = (; hidden_track_pops, trackclust, pop_types, mask_pop_types, pop_all_segs, track_colours, pop_eyes,
              ribbon_eyes, skeletons, spatial_graphs, spatial_graph_width, spatial_graph_pops_only,
              region_edges, region_edge_width, dim_untracked, hide_untracked)
    segs_raw = g("trackSegs", nothing)
    if segs_raw isa AbstractVector
        segs = Tuple{String,String}[(_wstr_any(s, "valueName", :valueName), _wstr_any(s, "colour", :colour))
                                    for s in segs_raw if s isa AbstractDict]
        return (; segs, gated = Bool(g("gatedRibbons", false)), rest...)
    end
    inc = Bool(g("includeTracks", true))
    col = String(g("allTracksColour", OVERLAY_GREY))
    asked = Bool(g("allTracks", false))
    # a NAMED source with no colour takes the viewer's default (the palette by position, `""`), as the
    # translator writes it; `col` is the unnamed single source's colour only
    all_tracks, sources = _whole_seg_track_sources(asked, g("trackSources", nothing); default_colour = "")
    segs = !(all_tracks && inc) ? Tuple{String,String}[] :
           isempty(sources) ? [("", col)] : [(s["valueName"], s["colour"]) for s in sources]
    # the pops' ribbons were the non-`allTracks` mode — sources all hidden do not make them one
    (; segs, gated = inc && !asked, rest...)
end

# The segmentations overlays draw from — every one with a cell table, mask or not (an imported track
# set has a table and no mask), in the image's order. The viewer's `meta.cellTableNames` is this list;
# pops, per-segmentation tracks and track clusters all iterate it, on both sides.
_overlay_segmentations(img) = String[vn for vn in img_value_names(img) if !is_reserved_value_name(vn)]

# The pops of one (segmentation, popType) — `resolve_pops`, the list the viewer's pop payload carries
# (shown or not), in its order. Empty when it can't be read.
function _overlay_pops(img, vn::AbstractString, pt)
    try
        resolve_pops(img, pt; value_name = vn)
    catch
        NamedTuple[]
    end
end
_overlay_pop_paths(img, vn::AbstractString, pt) = String[String(L.path) for L in _overlay_pops(img, vn, pt)]

"""
    trackclust_segmentations(img) -> Vector{String}

The segmentations with track-cluster pops — whose trackclust ribbons draw under the chip and whose
other ribbons stand down (the viewer keys this on its payload listing pops, shown or not).
"""
trackclust_segmentations(img) =
    String[vn for vn in _overlay_segmentations(img) if !isempty(_overlay_pop_paths(img, vn, "trackclust"))]

# The per-segmentation sources in the viewer's order (`meta.cellTableNames`) — a source's position is
# its palette colour. `""` is the overlays' own segmentation; a name the image doesn't list goes last.
function _ordered_segs(img, segs, vn::AbstractString)
    pos = Dict(v => i for (i, v) in enumerate(_overlay_segmentations(img)))
    sort(collect(segs); by = s -> get(pos, isempty(first(s)) ? vn : first(s), typemax(Int)))
end

# The Tracks-legend key of a pop's cell-track ribbon — the viewer's `trackPopSourceKey`.
_track_pop_key(vn, pt, path) = pt == "flow" ? "$(vn)::$(path)" : "$(vn)::$(pt)::$(path)"

"""
    viewer_overlay_closure(img; value_name, pop_type, plan, show_pops, …) -> closure | nothing

The viewer's overlays (see the block comment above) as ONE `t -> (points, segments)` closure in native
voxel coordinates — the 2D rail and the keyframe renderer both draw through this. `value_name` /
`pop_type` / `pops_filter` are the one pop layer of a batch (and the segmentation a `""` track source
means); a viewer look's `plan.pop_all_segs` draws every segmentation's pops of `plan.pop_types`
instead. `colour_by` colours the pop DOTS, as the viewer's pop payload does — its ribbons, like every
ribbon, are coloured by `track_color_mode` (`_colour_hops`); in "cell" the pops' and the track
clusters' ribbons take the column (the viewer fetches both payloads with it), per-segmentation tracks
their "pop" colour.
"""
function viewer_overlay_closure(img; value_name::AbstractString, pop_type::PopTypeArg = "flow",
                                plan, show_pops::Bool = false,
                                pops_filter::Union{Nothing,AbstractVector{<:AbstractString}} = nothing,
                                tail_length::Int = 30, track_color_mode::AbstractString = "track",
                                colour_by::Union{Nothing,AbstractString} = nothing,
                                colour_overrides::Union{Nothing,AbstractDict} = nothing)
    vn = String(value_name)
    tc_vns = plan.trackclust ? trackclust_segmentations(img) : String[]
    rgb(hex) = (hex === nothing || isempty(hex)) ? nothing : hex_to_rgb(String(hex))
    pts = Dict{Int,NamedTuple{(:x, :y, :z, :colour),
                   Tuple{Vector{Float64},Vector{Float64},Vector{Float64},Vector{RGB{N0f8}}}}}()
    add_points!(bags) = for (t, b) in bags
        acc = get!(pts, t) do
            (; x = Float64[], y = Float64[], z = Float64[], colour = RGB{N0f8}[])
        end
        append!(acc.x, b.x); append!(acc.y, b.y); append!(acc.z, b.z); append!(acc.colour, b.colour)
    end
    has_t = false
    seg_srcs = Any[]; gated_srcs = Any[]; tc_srcs = Any[]

    # Per-segmentation tracks — the viewer's first sources, so the palette fallback counts them first,
    # in its order (the cell tables').
    for (src, col) in _ordered_segs(img, plan.segs, vn)
        svn = isempty(src) ? vn : src
        (isempty(svn) || svn in tc_vns) && continue
        parts = _overlay_parts(img; value_name = svn, pop_type = "flow", all_tracks = true)
        has_t |= parts.hasT
        # a named source: its colour (the look's, else its Tracks-legend one) is its "solid" colour,
        # its "pop" colour the palette's; the unnamed batch source draws "pop" in its grey
        solid = isempty(src) ? nothing : rgb(isempty(col) ? get(plan.track_colours, svn, nothing) : col)
        push!(seg_srcs, (; hops = _hops_of(parts.track_hist), solid,
                           pop = isempty(src) ? rgb(col) : nothing, cb = false, heads = true, vn = svn))
    end

    # the cells of every pop drawn as a point — what a graph's "only between shown populations" keeps
    shown_cells = Set{Tuple{String,Int}}()
    # the same, by `(t, x, y, z)` per segmentation — the cells a track head dot stands down for
    dotted = Dict{String,Set{NTuple{4,Float64}}}()
    # Pop layers: dots (coloured by colour-by) + one cell-track ribbon source per pop.
    layers = !show_pops ? Tuple{String,String,Any}[] :
        plan.pop_all_segs ?
            [(lvn, lpt, nothing) for lvn in _overlay_segmentations(img)
                                 for lpt in (isempty(plan.pop_types) ? [String(pop_type)] : plan.pop_types)] :
            (isempty(vn) ? Tuple{String,String,Any}[] : [(vn, String(pop_type), pops_filter)])
    # one colour-by scale over every segmentation's dots (the viewer's `drawnColourScale`)
    cb_scale = _cb_scale(img, dot_segmentations(img, plan, vn, show_pops; pop_type = String(pop_type)), colour_by)
    for (lvn, lpt, lf) in layers
        ribbons = plan.gated && !(lvn in tc_vns)
        # a pop's points by its point eye, its ribbon by its ribbon eye (a look's; else `show`)
        point_on(path, show) = look_eye_on(plan.pop_eyes, lvn, lpt, path, show)
        ribbon_on(path, show) = plan_ribbon_eye(plan, vn, lvn, lpt, path, show)
        parts = _overlay_parts(img; value_name = lvn, pop_type = lpt, pops_filter = lf,
                               include_tracks = ribbons, colour_by, colour_overrides, cb_scale,
                               point_on, track_on = ribbon_on,
                               dim_untracked = lvn in get(plan, :dim_untracked, Set{String}()),
                               hide_untracked = lvn in get(plan, :hide_untracked, Set{String}()))
        has_t |= parts.hasT
        add_points!(parts.pts_by_t)
        for (t, b) in parts.pts_by_t, i in eachindex(b.x)
            push!(get!(Set{NTuple{4,Float64}}, dotted, lvn), (Float64(t), b.x[i], b.y[i], b.z[i]))
        end
        if get(plan, :spatial_graph_pops_only, false)
            for L in _overlay_pops(img, lvn, lpt)
                point_on(String(L.path), Bool(L.show)) || continue
                lf === nothing || L.path in lf || continue
                for l in L.labels; push!(shown_cells, (lvn, Int(l))); end
            end
        end
        ribbons || continue
        for L in _overlay_pops(img, lvn, lpt)
            ribbon_on(String(L.path), Bool(L.show)) || continue
            lf === nothing || L.path in lf || continue
            hops = _hops_of(parts.track_hist; group = String(L.path))
            isempty(hops) && continue
            key = _track_pop_key(lvn, lpt, L.path)
            push!(gated_srcs, (; hops, solid = rgb(get(plan.track_colours, key, String(L.colour))),
                                 pop = rgb(String(L.colour)), cb = cb_scale !== nothing,
                                 step = _step_colours(img, lvn, lpt, String(L.path), _track_mode(track_color_mode))))
        end
    end

    # Track-cluster ribbons — every segmentation's, one source per pop whose ribbon eye is on (a look's
    # `ribbonEyes`, else the manager's `show`) — the viewer's trackclust loop.
    for tvn in tc_vns
        # with the column, as the viewer's trackclust payload (`fetchTrackclustPayload`) — the dots'
        # scale where there are dots, else its own table's (`colourByValue` with no pooled scale)
        tscale = cb_scale !== nothing ? cb_scale : _cb_scale(img, [tvn], colour_by)
        parts = _overlay_parts(img; value_name = tvn, pop_type = "trackclust", include_tracks = true,
                               colour_by, colour_overrides, cb_scale = tscale)
        has_t |= parts.hasT
        for L in _overlay_pops(img, tvn, "trackclust")
            look_eye_on(plan.ribbon_eyes, tvn, "trackclust", String(L.path), Bool(L.show)) || continue
            hops = _hops_of(parts.track_hist; group = String(L.path))
            isempty(hops) && continue
            key = "$(tvn)::trackclust::$(L.path)"
            push!(tc_srcs, (; hops, solid = rgb(get(plan.track_colours, key, String(L.colour))),
                              pop = rgb(String(L.colour)),
                              # a table without the column gives its hops the pop colour anyway
                              cb = colour_by !== nothing && !isempty(String(colour_by))))
        end
    end

    # Skeletons — static lines, each frame's own (`skeleton_segments`, the viewer's reader too)
    # (lines, colour — nothing = by branch type, end-timepoint lane — `static_line_t1`)
    skels = Tuple{SkeletonSegments,Union{Nothing,RGB{N0f8}},Float64}[]
    for (svn, col) in get(plan, :skeletons, Tuple{String,String}[])
        s = skeleton_segments(img, svn)
        s === nothing && (@warn "skeleton '$svn' has no drawn lines — re-run branching" image = img.uid; continue)
        length(s) == 0 && continue
        push!(skels, (s, col == SKELETON_BY_TYPE || isempty(col) ? nothing : rgb(col), static_line_t1(nothing)))
    end
    # Neighbour graphs — the same static lines, one per edge, placed once and held across renders and
    # the viewer route (`spatial_graph_frames` — a time-lapse graph runs to millions of edges)
    for (sfx, col) in get(plan, :spatial_graphs, Tuple{String,String}[])
        gf = spatial_graph_frames(img, sfx)
        gs = gf === nothing ? nothing : gf.g
        gs === nothing && (@warn "neighbour graph '$sfx' is gone — re-run the graph" image = img.uid; continue)
        length(gs) == 0 && continue
        segs_g = get(plan, :spatial_graph_pops_only, false) ? spatial_graph_between(gs, shown_cells) : gs.segs
        length(segs_g) == 0 && continue
        push!(skels, (segs_g, rgb(isempty(col) ? SPATIAL_GRAPH_COLOUR : col),
                      static_line_t1(get(plan, :spatial_graph_width, SPATIAL_GRAPH_WIDTH))))
    end
    # Region boundaries — the same static lines (`region_edge_segments`, the viewer's reader)
    for (name, col) in get(plan, :region_edges, Tuple{String,String}[])
        es = region_edge_segments(img, name)
        es === nothing && (@warn "region edge '$name' is gone — re-run it" image = img.uid; continue)
        length(es) == 0 && continue
        push!(skels, (es, rgb(isempty(col) ? REGION_EDGE_COLOUR : col),
                      static_line_t1(get(plan, :region_edge_width, REGION_EDGE_WIDTH))))
    end

    sources = vcat(seg_srcs, gated_srcs, tc_srcs)
    (isempty(pts) && all(s -> isempty(s.hops), sources) && isempty(skels)) && return nothing
    tracks_active = has_t && tail_length > 0 && !isempty(sources)
    # one colouring for the ribbons AND the per-segmentation tracks' head dots — every source at once, so
    # a head takes its hop's colour exactly (a speed range or a palette slot is the frame's, not one source's)
    heads = Dict{Int,_HeadBag}()
    coloured = (has_t && !isempty(sources)) ?
        _colour_hops(sources, _track_mode(track_color_mode); um = _voxel_um(img), heads) : Dict{Int,_SegBag}()
    for (i, bag) in heads
        add_points!(_track_heads(bag, get(dotted, sources[i].vn, Set{NTuple{4,Float64}}())))
    end
    segs = tracks_active ? coloured : Dict{Int,_SegBag}()
    state = OverlayState(pts, segs, has_t, tail_length, tracks_active)
    return function(t::Int)
        p, sg = _state_at(state, t)
        (p === nothing || isempty(p.x)) && (p = nothing)
        sg = _with_skeleton_lines(sg, skels, t)
        (sg === nothing || isempty(sg.x0)) && (sg = nothing)
        (p, sg)
    end
end

# A neighbour graph's line colour when a look names none — the viewer's `SPATIAL_GRAPH_COLOUR`.
const SPATIAL_GRAPH_COLOUR = "#ffffff"
# A region boundary's line colour when a look names none — `palettes.json` → `regionEdge`, the
# viewer's `REGION_EDGE_COLOUR`.
const REGION_EDGE_COLOUR = _PALETTES_DATA.region_edge
# (its default width, `SPATIAL_GRAPH_WIDTH`, is shared with the viewer through `shader_constants.jl`)

"""
    static_line_t1(width) -> Float64

A static line's end-timepoint lane (`t1`): -1 draws it unfaded at the tail width (a skeleton); a line
with its own `width` carries -(1 + width), which `lineWidth` (`shaders/overlay_quads.wgsl`) reads back
— the viewer's `staticLineTEnd`.
"""
static_line_t1(width) = width isa Real && width > 0 ? -(1.0 + width) : -1.0

"""
    plan_draws_lines(plan) -> Bool

Whether an `overlay_track_plan` draws static lines — skeletons, neighbour graphs or region boundaries
— which, like tracks, need the overlay closure even with no pops or mask.
"""
plan_draws_lines(plan) = !isempty(plan.skeletons) || !isempty(get(plan, :spatial_graphs, ())) ||
                         !isempty(get(plan, :region_edges, ()))

# A look's skeleton colour meaning "by branch type" — the viewer's `SKELETON_BY_TYPE`, and what it
# always sends: each line takes its branch's skan type colour (`branch_type_colour`).
const SKELETON_BY_TYPE = "branchType"

"""
    branch_type_colour(type) -> RGB{N0f8}

A skeleton line's colour by its branch's skan `branch-type` (0 endpoint-to-endpoint, 1
endpoint-to-junction, 2 junction-to-junction, 3 isolated cycle) — `palettes.json` →
`branchTypeColours`, the list the viewer reads. Any other code (-1: a table without the column) is white.
"""
branch_type_colour(type::Integer) =
    0 <= type < length(_PALETTES_DATA.branch) ? _PALETTES_DATA.branch[type + 1] : RGB{N0f8}(1, 1, 1)

# One frame's tail segments with the skeletons' lines appended, every segment with its `plane` (the
# plane it draws on; -1 = every plane, a Z-flattened skeleton). A static line's `t1` is negative: the
# shader draws it unfaded (`tailAlpha`), as the viewer does (`appendSkeletonLines`) — -1 at the tail
# width, a graph's -(1 + width) at its own (`static_line_t1`).
function _with_skeleton_lines(sg, skels, t::Int)
    isempty(skels) && return sg === nothing ? nothing : merge(sg, (; plane = floor.(Float64.(sg.z1))))
    x0 = Float64[]; y0 = Float64[]; z0 = Float64[]; x1 = Float64[]; y1 = Float64[]; z1 = Float64[]
    cs = RGB{N0f8}[]; t1 = Float64[]; tail = Int[]; plane = Float64[]
    if sg !== nothing
        append!(x0, sg.x0); append!(y0, sg.y0); append!(z0, sg.z0)
        append!(x1, sg.x1); append!(y1, sg.y1); append!(z1, sg.z1)
        append!(cs, sg.colour); append!(t1, sg.t1); append!(tail, sg.tail)
        append!(plane, floor.(Float64.(sg.z1)))
    end
    for (s, c, tend) in skels
        idx = skeleton_segments_at(s, t)
        append!(x0, s.x0[idx]); append!(y0, s.y0[idx]); append!(z0, s.z0[idx])
        append!(x1, s.x1[idx]); append!(y1, s.y1[idx]); append!(z1, s.z1[idx])
        append!(cs, c === nothing ? branch_type_colour.(s.type[idx]) : fill(c, length(idx))); append!(t1, fill(tend, length(idx))); append!(tail, zeros(Int, length(idx)))
        append!(plane, Float64.(s.plane[idx]))
    end
    (; x0, y0, z0, x1, y1, z1, colour = cs, t1, tail, plane)
end

"""
    merge_overlay_closures(closures) -> ((args...) -> (points, segments)) | nothing

One overlay closure out of several — a movie drawing more than one track source, each built by its
own `build_overlays3d_for` call with its own colour. Each call's points and
segments are concatenated column by column, so the merged closure returns the same shape its parts
do (2D or 3D, whatever their arguments). `nothing` for an empty list.
"""
function merge_overlay_closures(closures::AbstractVector)
    isempty(closures) && return nothing
    length(closures) == 1 && return only(closures)
    cat_nt(a, b) = a === nothing ? b : b === nothing ? a :
                   NamedTuple{keys(a)}(map(vcat, values(a), values(b)))
    (args...) -> begin
        pts = nothing; segs = nothing
        for cl in closures
            p, s = cl(args...)
            pts = cat_nt(pts, p); segs = cat_nt(segs, s)
        end
        (pts, segs)
    end
end

# ─────────────────────────────────────────────────────────────────────────────────
# 3D overlays — world positions; the movie renderer's shader projects them.
# ─────────────────────────────────────────────────────────────────────────────────
#
# A 3D movie is drawn by the browser viewer's own shaders (`writers/render_animation_run.py`), and
# its point and track-tail passes project with the SAME camera as the raycast (one uniform block).
# So Julia hands over positions, not pixels: there is no second projection to keep in step with the
# volume.

"""
    build_overlays3d_for(img; value_name, pop_type,
                         pops_filter = nothing, include_tracks = true, tail_length = 30,
                         all_tracks = false, all_tracks_colour = OVERLAY_GREY,
                         track_color_mode = "track", solid_colour = nothing, include_points = true,
                         colour_by = nothing, colour_overrides = nothing)
        -> (t -> (points, segments))

Per-t closure over the shared overlay state (`_build_overlay_state`, the same one the 2D author
reads), in native voxel coordinates. Points: `(; x, y, z, colour)`; segments: the tail window's
`(; x0, y0, z0, x1, y1, z1, colour, t1, tail)`. Either is `nothing` when the frame has none.
"""
function build_overlays3d_for(img; value_name::AbstractString, pop_type::PopTypeArg,
                              pops_filter::Union{Nothing,AbstractVector{<:AbstractString}} = nothing,
                              include_tracks::Bool = true,
                              tail_length::Int = 30,
                              all_tracks::Bool = false,
                              all_tracks_colour::AbstractString = OVERLAY_GREY,
                              track_color_mode::AbstractString = "track",
                              solid_colour::Union{Nothing,AbstractString} = nothing,
                              include_points::Bool = true,
                              colour_by::Union{Nothing,AbstractString} = nothing,
                              colour_overrides::Union{Nothing,AbstractDict} = nothing)
    state = _build_overlay_state(img;
                                  value_name = value_name, pop_type = pop_type,
                                  pops_filter = pops_filter, include_tracks = include_tracks,
                                  tail_length = tail_length, all_tracks = all_tracks,
                                  all_tracks_colour = all_tracks_colour,
                                  track_color_mode = track_color_mode,
                                  solid_colour = solid_colour,
                                  colour_by = colour_by,
                                  colour_overrides = colour_overrides)
    return function(t::Int)
        pts, segs = _state_at(state, t)
        (!include_points || pts === nothing || isempty(pts.x)) && (pts = nothing)
        (segs === nothing || isempty(segs.x0)) && (segs = nothing)
        (pts, segs)
    end
end


# ─────────────────────────────────────────────────────────────────────────────────
# Mask author — the P4 outline pass, per-t.
# ─────────────────────────────────────────────────────────────────────────────────

# A colour `t` of the way from `rgb` to white, in 0–255 bytes rounded as the browser's `mix` rounds
# (`frontend/src/utils/colour.ts`: `c * (1 - k) + 255 * k`, `Math.round` — half up).
# "Tracked only" (TRACK_SUBPOP_GATING_PLAN Decision 9): an untracked cell's dot keeps this much of its
# colour — dimmed, not hidden. The viewer's `UNTRACKED_DIM` (frontend/src/utils/viewerOverlays.ts).
const UNTRACKED_DIM = 0.35
_dim_untracked(c::RGB{N0f8})::RGB{N0f8} =
    RGB{N0f8}(float(c.r) * UNTRACKED_DIM, float(c.g) * UNTRACKED_DIM, float(c.b) * UNTRACKED_DIM)

function _towards_white(c::RGB{N0f8}, t::Real)::RGB{N0f8}
    k = clamp(Float64(t), 0.0, 1.0)
    byte(x) = clamp(round(Int, Float64(reinterpret(UInt8, x)) * (1 - k) + 255 * k, RoundNearestTiesUp), 0, 255)
    RGB{N0f8}(reinterpret(N0f8, UInt8(byte(red(c)))), reinterpret(N0f8, UInt8(byte(green(c)))),
              reinterpret(N0f8, UInt8(byte(blue(c)))))
end

# Depth of a pop path in the gate tree (path segments) — the browser's `depthOf`.
_pop_depth(path::AbstractString) = count(!isempty, split(path, '/'))
# Is `path` `sub` or below it — the browser's `isInSubtree` (`frontend/src/utils/popName.ts`).
_pop_in_subtree(path::AbstractString, sub::AbstractString) = path == sub || startswith(path, sub * "/")

"""
    mask_pop_colours(layers; pale = MASK_PARENT_PALE, grey = OVERLAY_GREY) -> Dict{Int,RGB{N0f8}}

THE population-mask colour rule — the viewer's *Colour* mask (`maskPopTable`,
`frontend/src/utils/maskPopTable.ts`) and a movie's population mask both draw it. `layers` are one per
(segmentation, pop type), each `(; cells, pops)`: `cells` the cell table's labels, `pops` the SHOWN
pops `(; path, colour, labels)` in payload order. Per id:
  - the deepest pop wins (gate-tree depth; a tie goes to the later pop in layer, then payload order);
  - a pop with a shown descendant in its own layer draws `pale` of the way to white;
  - a cell in no shown pop is `grey`; an id that is neither a cell nor in a pop is absent (not drawn).
Pinned to the browser by a shared fixture (`frontend/src/utils/maskPopTable.parity.json`).
"""
function mask_pop_colours(layers; pale::Real = MASK_PARENT_PALE, grey::AbstractString = OVERLAY_GREY)
    out = Dict{Int,RGB{N0f8}}()
    grey_rgb = hex_to_rgb(grey)
    for layer in layers, L in layer.cells
        id = Int(L)
        id > 0 && (out[id] = grey_rgb)
    end
    entries = Tuple{Int,Int,RGB{N0f8},Any}[]   # (depth, order, colour, labels)
    for layer in layers
        paths = String[String(p.path) for p in layer.pops]
        for p in layer.pops
            path = String(p.path)
            parent = any(q -> q != path && _pop_in_subtree(q, path), paths)
            c = hex_to_rgb(String(p.colour))
            push!(entries, (_pop_depth(path), length(entries) + 1, parent ? _towards_white(c, pale) : c, p.labels))
        end
    end
    sort!(entries; by = e -> (e[1], e[2]))
    for (_, _, c, labels) in entries, L in labels
        id = Int(L)
        id > 0 && (out[id] = c)
    end
    out
end

# One (segmentation, pop type) layer of a population mask: the shown pops (in `pops_filter`, when set)
# with their labels, in `resolve_pops` order — a track pop type's expanded to cells via `pop_df`, as
# `_build_overlay_state` does (its gates live on `track_props`). `cells` is filled by the caller.
function _mask_pop_layer(img, vn::String, pt::String, pops_filter, pop_eyes = nothing)
    want = pops_filter === nothing ? nothing : Set(String(p) for p in pops_filter)
    keep(path) = want === nothing || String(path) in want
    # a look's point eye, else the manager's `show`
    on(path, show::Bool) = look_eye_on(pop_eyes, pt, path, show)
    pops = NamedTuple{(:path, :colour, :labels),Tuple{String,String,Vector{Int}}}[]
    if !is_track_grained(pt)
        resolved = try
            resolve_pops(img, pt; value_name = vn)
        catch e
            @warn "mask_id_colours: resolve_pops failed" value_name = vn pop_type = pt exception = e
            NamedTuple[]
        end
        for p in resolved
            (on(String(p.path), Bool(get(p, :show, true))) && keep(p.path)) || continue
            push!(pops, (; path = String(p.path), colour = String(p.colour), labels = Int[Int(L) for L in p.labels]))
        end
        return pops
    end
    m = try
        load_pop_tree(img; value_name = vn, pop_type = pt)
    catch e
        @warn "mask_id_colours: load_pop_tree failed for track pop_type" value_name = vn pop_type = pt exception = e
        nothing
    end
    m === nothing && return pops
    for path in pop_paths(m)
        p = pop_at(m, path)
        (!p.transient && keep(path) && on(String(path), Bool(hasproperty(p, :show) ? p.show : true))) || continue
        push!(pops, (; path = String(path), colour = String(p.colour), labels = Int[]))
    end
    isempty(pops) && return pops
    df = try
        # `expand_cluster_pops=false`: ONE segmentation's overlay — the run-wide expansion would draw
        # every co-clustered segmentation's cells on it (as `resolve_pops`, the viewer's).
        pop_df(img, pt, String[p.path for p in pops]; value_name = vn, granularity = :cell,
               centroids = :pixel, include_x = false, include_obs = true, expand_cluster_pops = false)
    catch e
        @warn "mask_id_colours: pop_df failed for track pop_type" value_name = vn pop_type = pt exception = e
        nothing
    end
    (df === nothing || size(df, 1) == 0) && return pops
    at = Dict(p.path => i for (i, p) in enumerate(pops))
    # typed columns once (`_col_or`, `_col_str`), never `df[i, name]` per cell
    labs = Cecelia._col_or(getproperty(df, :label), NaN)
    cpop = hasproperty(df, :pop) ? Cecelia._col_str(getproperty(df, :pop)) : nothing
    _mask_pop_fill!(pops, at, labs, cpop)
end

# Each finite label into the pop its `pop` path names (every label into the first pop with no
# column). Typed vectors in, so the per-cell loop is type-stable (`_finite_rows`'s function barrier).
function _mask_pop_fill!(pops, at::Dict, labs::Vector{Float64}, cpop::Union{Nothing,Vector{String}})
    fallback = first(pops).path
    @inbounds for i in eachindex(labs)
        lab = labs[i]
        isfinite(lab) || continue
        j = get(at, cpop === nothing ? fallback : cpop[i], nothing)
        j === nothing || push!(pops[j].labels, Int(round(lab)))
    end
    pops
end

"""
    dot_segmentations(img, plan, vn, show_pops) -> Vector{String}

The segmentations whose pops' dots a movie draws: every overlay segmentation with a pop drawn (its
point eye, else `show` — `_seg_draws_pops`) when the plan shows pops on all of them, else `vn`; none
without pops. The dots' colour-by scale pools over these, and so does the mask's (`mask_id_colours`'s
`scale_vns`), so a value is one colour on dot and mask — and the same set as the viewer's
`drawnColourScale`: a segmentation whose pops are all hidden draws no dot and adds no level.
"""
dot_segmentations(img, plan, vn::AbstractString, show_pops::Bool; pop_type::AbstractString = "flow") =
    dot_segmentations(img, Bool(plan.pop_all_segs), vn, show_pops;
                      pop_types = get(plan, :pop_types, String[]), pop_eyes = get(plan, :pop_eyes, nothing),
                      pop_type)
function dot_segmentations(img, pop_all_segs::Bool, vn::AbstractString, show_pops::Bool;
                           pop_types = String[], pop_eyes = nothing, pop_type::AbstractString = "flow")
    show_pops || return String[]
    pop_all_segs || return isempty(vn) ? String[] : [String(vn)]
    pts = isempty(pop_types) ? [String(pop_type)] : String.(pop_types)
    String[String(s) for s in _overlay_segmentations(img) if _seg_draws_pops(img, String(s), pts, pop_eyes)]
end

# Whether segmentation `vn` draws a point of any of `pop_types` — a pop whose eye (`look_eye_on`, else
# the manager's `show`) is on: the viewer's `layerDrawsAny`. A track pop type, or pops that fail to
# resolve, count as drawing — a level kept is the old behaviour, a level dropped would be a guess.
function _seg_draws_pops(img, vn::String, pop_types, pop_eyes)::Bool
    eyes = pop_eyes === nothing ? Dict{String,Dict{String,Bool}}() : pop_eyes
    for pt in pop_types
        is_track_grained(pt) && return true
        pops = try
            resolve_pops(img, pt; value_name = vn)
        catch
            return true
        end
        any(p -> look_eye_on(eyes, vn, pt, String(p.path), Bool(get(p, :show, true))), pops) && return true
    end
    false
end

# The segmentations a colour-by scale pools over for a population drawn from `vn`: the dots'
# (`dot_segmentations`) plus `vn`'s own — shared by the mask (`mask_id_colours`) and the movie legend.
pooled_scale_segmentations(dot_vns, vn::AbstractString)::Vector{String} =
    unique(filter(!isempty, vcat(String.(dot_vns), [String(vn)])))

# Whether a mask's colour-by takes the dots' pooled scale: a POPULATION mask only (the viewer's
# `popsMaskLayer`); the all-cells and track-cluster masks keep their segmentation's own, as the viewer's
# do. The mask (`mask_id_colours`) and the card's colour bar (`_colour_by_ramps`) both ask here.
mask_pools_dots(dot_vns, all_cells::Bool, pop_type, pop_types)::Bool =
    dot_vns !== nothing && !isempty(dot_vns) && !all_cells &&
    !(string(pop_type) == "trackclust" || (pop_types !== nothing && "trackclust" in pop_types))

"""
    mask_id_colours(img; value_name, pop_type, pop_types = nothing, pops_filter = nothing,
                    pop_eyes = nothing, all_cells = false, all_cells_colour = OVERLAY_GREY,
                    colour_by = nothing, colour_overrides = nothing, scale_vns = nothing) -> Dict{Int,RGB{N0f8}}

Which labels a movie's mask draws, and in what colour. A population mask is `mask_pop_colours` over
the shown pops of `pop_types` (default `[pop_type]`) on `value_name` — the viewer's *Colour* mask:
deepest pop wins, parents pale, the rest of the cells grey — "shown" by `pop_eyes` (a look's point
eyes on `value_name`, `"<popType>::<path>" => on`) where it has one, else the manager's `show`. `all_cells` paints every cell
`all_cells_colour` instead. `colour_by` recolours the drawn cells by an obs column (a population mask:
only its pops' cells — the pops select, the column shades); every other drawn cell, and one with no
value, is `NO_VALUE_COLOUR` — the viewer's `shadeByValue` (`maskPopTable.ts`). An id absent from the map is not drawn. The
shader takes it as its label colour table (`labelColours`, `render_animation_run.py`).
"""
function mask_id_colours(img; value_name::AbstractString, pop_type::PopTypeArg,
                         pop_types::Union{Nothing,AbstractVector{<:AbstractString}} = nothing,
                         pops_filter::Union{Nothing,AbstractVector{<:AbstractString}} = nothing,
                         pop_eyes::Union{Nothing,AbstractDict} = nothing,
                         all_cells::Bool = false,
                         all_cells_colour::AbstractString = OVERLAY_GREY,
                         colour_by::Union{Nothing,AbstractString} = nothing,
                         colour_overrides::Union{Nothing,AbstractDict} = nothing,
                         scale_vns::Union{Nothing,AbstractVector{<:AbstractString}} = nothing)
    pt = string(pop_type)
    vn = String(value_name)
    cb_col = (colour_by === nothing || isempty(String(colour_by))) ? nothing : String(colour_by)
    cb_overrides_rgb = _prep_overrides(colour_overrides)
    cb_groups = _cb_groups(img, vn, cb_col; track = _is_track_colour_col(img, vn, cb_col))
    # the cell table's labels — one `.h5ad` read of `obs/_index`; scanning the mask per frame for its
    # ids would be nT reads over the whole label store
    cell_ids() = try
        _labels_ids_for(img, vn, "cells")
    catch e
        @warn "mask_id_colours: cell table read failed" value_name exception = e
        Int[]
    end

    # ── id → colour.
    id_colours = Dict{Int,RGB{N0f8}}()
    # the ids `colour_by` may recolour: every cell, or a population mask's pops' cells
    gated = nothing
    if all_cells
        # `all_cells_colour == "rainbow"` cycles `CECELIA_TRACK_PALETTE` by id — asked for by the
        # compare-grid path where a uniform gray outline was invisible against the channels (dense
        # segmentation collapses to identical tiny rings on the encoded frame).
        is_rainbow = lowercase(String(all_cells_colour)) == "rainbow"
        solid = is_rainbow ? nothing : hex_to_rgb(String(all_cells_colour))
        palette = CECELIA_TRACK_PALETTE
        pal_n   = length(palette)
        for L in cell_ids()
            id_colours[L] = is_rainbow ? palette[mod(L - 1, pal_n) + 1] : solid
        end
    else
        cells = cell_ids()
        layers = [(; cells, pops = _mask_pop_layer(img, vn, String(lpt), pops_filter, pop_eyes))
                  for lpt in (pop_types === nothing ? [pt] : pop_types)]
        id_colours = mask_pop_colours(layers)
        gated = Set{Int}(L for layer in layers for p in layer.pops for L in p.labels)
    end

    # ── colour_labels — recolour the drawn ids by their value in an obs column. Same `_cb_prepare`
    # resolver the overlay authors use, so a labels layer coloured by "clusters" and a points layer
    # coloured by "clusters" pick the SAME hex per value — one palette, one place. `nothing` if the
    # column is absent OR colour_by wasn't asked for → falls through to the colours built above.
    pooled = mask_pools_dots(scale_vns, all_cells, pt, pop_types)
    if cb_col !== nothing && !isempty(id_colours)
        lp = label_props(img; value_name = vn)
        tv = _track_colour_values(img, vn, cb_col)
        select_cols(lp, tv === nothing ? [cb_col] : ["track_id"])
        df = try
            _add_track_colour_col!(as_df(lp), tv, cb_col)
        catch e
            @warn "mask_id_colours: colour_by column read failed" value_name colour_by exception = e
            nothing
        end
        if df !== nothing
            cb_resolve = _cb_prepare(df, cb_col, cb_overrides_rgb; groups = cb_groups,
                                     scale = _cb_scale(img, pooled ? pooled_scale_segmentations(scale_vns, vn) : [vn],
                                                       cb_col))
            if cb_resolve !== nothing
                # "no data" until a value says otherwise: the complement, a pop cell with no value
                for k in keys(id_colours)
                    id_colours[k] = NO_VALUE_COLOUR
                end
                # the label column typed once (`_col_or`), never `df[i, :label]` per cell
                labs = Cecelia._col_or(getproperty(df, :label), NaN)
                @inbounds for i in eachindex(labs)
                    lab = labs[i]
                    isfinite(lab) || continue
                    lid = Int(round(lab))
                    haskey(id_colours, lid) || continue
                    (gated === nothing || lid in gated) || continue
                    id_colours[lid] = cb_resolve(NO_VALUE_COLOUR, i)
                end
            end
        end
    end

    id_colours
end

"""
    mask_pop_scope(plan, vn, mask_vn, pop_type, pops_filter, all_cells)
        -> (; all_cells, pop_types, pops_filter, pop_eyes)

The pop layers a movie's population mask on `mask_vn` is coloured by — `mask_id_colours`'s
`all_cells` / `pop_types` / `pops_filter`, picked as the viewer picks its *Colour* mask's. A viewer
look (`plan.pop_all_segs`): its mask pop types (`plan.mask_pop_types` — track clusters), else its pop
types, on the mask's OWN segmentation (`maskPopLayers`). Mask pop types alone (a batch on track
clusters) take the same branch. Otherwise a batch: its
one `(vn, pop_type)` layer, whose paths mean nothing in another segmentation's tree — a mask on
another one is every cell. `pop_eyes` are the look's point eyes on `mask_vn` (the viewer's mask table
takes the points' hidden pops, `layerHidden`); `nothing` = the manager's `show`. Both movie resolvers (`_resolve_movie_overlays_mask`,
`_resolve_keyframe_overlay_builders`) ask here.
"""
function mask_pop_scope(plan, vn::AbstractString, mask_vn::AbstractString, pop_type,
                        pops_filter, all_cells::Bool)
    look_types = isempty(plan.mask_pop_types) ? plan.pop_types : plan.mask_pop_types
    # mask pop types (track clusters) are the mask segmentation's own, so a batch takes them as a look does
    (plan.pop_all_segs || !isempty(plan.mask_pop_types)) && return (; all_cells, pops_filter = nothing,
                                   pop_types = isempty(look_types) ? [String(pop_type)] : look_types,
                                   pop_eyes = get(plan.pop_eyes, String(mask_vn), nothing))
    (; all_cells = all_cells || mask_vn != vn, pop_types = nothing, pops_filter, pop_eyes = nothing)
end

"""
    ViewerPalette()

A movie mask's colouring when it draws every label in the viewer's palette (`label_palette.json`,
`id % rows`) — the other colouring is a label → colour table, where an id absent from it is not drawn.
"""
struct ViewerPalette end

"""
    MovieMask

A movie's mask, for the shader (`_mask_params!`): the label store, its outline width and opacity, and
how labels are coloured — `ViewerPalette()` or a `Dict{Int,RGB{N0f8}}` table (an id absent from it is
not drawn). `movie_mask` never builds an empty table: no cells to colour is the palette.

`files` are the segmentation's derived stores drawn with it, `(path, inside)` in the viewer's order —
the renderer packs them into the mask as the slab route does (`compose_label_files!`,
`docs/todo/MASK_FILE_LAYERS_PLAN.md`). Empty = the base mask alone.
"""
struct MovieMask
    labels_path::String
    colours::Union{ViewerPalette,Dict{Int,RGB{N0f8}}}
    contour_px::Int
    opacity::Float64
    files::Vector{Tuple{String,Bool}}
end
MovieMask(labels_path, colours, contour_px, opacity) =
    MovieMask(labels_path, colours, contour_px, opacity, Tuple{String,Bool}[])

"""
    movie_mask_files(img, value_name, hidden) -> Vector{Tuple{String,Bool}}

The derived files the viewer draws with `value_name`'s mask: every one on disk (`img_label_files`)
whose suffix is not in `hidden` — the viewer's rule, all shown unless hidden (`cc.viewerLabelFilesHidden`)
— as `(path, inside)`; a halo packs only its part past the cell (`is_halo_file`).
"""
movie_mask_files(img, value_name::AbstractString, hidden) =
    Tuple{String,Bool}[(path, !Cecelia.is_halo_file(suffix))
                       for (suffix, path) in img_label_files(img, value_name) if !(suffix in hidden)]

"""
    mask_files_hidden(raw) -> Dict{String,Vector{String}}

A config's `labelFilesHidden` / overlays' `maskFilesHidden` — `{segmentation => [suffix…]}`, the
derived files the viewer hides — read leniently: anything else is "none hidden".
"""
mask_files_hidden(raw) = raw isa AbstractDict ?
    Dict{String,Vector{String}}(String(k) => String[String(x) for x in v]
                                for (k, v) in raw if v isa AbstractVector) :
    Dict{String,Vector{String}}()

"""
    movie_mask(img; value_name, contour_px, opacity, files_hidden, kwargs...) -> MovieMask | nothing

"All cells" with no `colour_by` draws every label in the viewer's palette; otherwise the colours are
`mask_id_colours` — the population mask (`mask_pop_colours`), or every cell recoloured by `colour_by`. `nothing` when the label store is not
on disk or the colours could not be resolved (logged). `files_hidden`: the derived files not drawn
(`movie_mask_files`). `kwargs` are `mask_id_colours`'s.
"""
function movie_mask(img; value_name::AbstractString, contour_px::Integer, opacity::Real,
                    all_cells::Bool = false, colour_by = nothing,
                    files_hidden::AbstractVector{<:AbstractString} = String[], kwargs...)
    lp = img_labels_path(img, value_name)
    isdir(lp) || return nothing
    colours = if all_cells && (colour_by === nothing || isempty(String(colour_by)))
        ViewerPalette()
    else
        table = try
            mask_id_colours(img; value_name = value_name, all_cells = all_cells,
                            colour_by = colour_by, kwargs...)
        catch e
            @warn "movie mask: colours failed" value_name exception = e
            return nothing
        end
        # no cells to colour (no cell table) — the palette, as the viewer's `maskPopTable` → null
        isempty(table) ? ViewerPalette() : table
    end
    MovieMask(String(lp), colours, Int(contour_px), Float64(opacity),
              movie_mask_files(img, value_name, files_hidden))
end
