# ── Movie / legend / view helpers (formerly napari_api.jl) ─────────────────────
#
# The shared, view-agnostic helpers that survived the viewer retirement (napari-era) (P9). They compute movie
# output paths + suffixes, resolve label/branch value names for a movie config, build the compare
# grid (rows/columns) that the offline renderer walks, resolve overlay pop colours, and render the
# tidy legend content the /api/viewer/overlay-legend route serves.
#
# Consumers: movie_rail.jl (offline renderer), viewer_api.jl (props / pick-rect / overlay-legend),
# sockets.jl (movie:record and compare-grid dispatch), movies_api.jl (file naming), gating_api.jl
# (colour overrides), tracking_api.jl (track-scheme colour resolution), api/test/runtests.jl.


# coerce a JSON value (Int/Float/String/null) to a non-negative Int; blank/garbage → 0.
# Used for the z-window dial, which can arrive as null (empty input) or a float.
function _to_int(x)::Int
    x === nothing && return 0
    x isa Integer && return max(0, Int(x))
    x isa Real    && return max(0, round(Int, x))
    x isa AbstractString && return (n = tryparse(Int, x); n === nothing ? 0 : max(0, n))
    0
end

# Layer props are stored as JSON (the single canonical format — see docs/todo/CROP_PANEL_PLAN.md Phase 0).
# The bridge reads/writes this; the in-app crop render (Julia) reads it too. A legacy `.pkl` from before
# the switch is migrated to `.json` by the bridge on first load (see `_legacy_props_path`).
function _props_path(task_dir::String, zarr_path::String)::String
    joinpath(task_dir, "data", basename(zarr_path) * ".json")
end

# ── Label helpers ────────────────────────────────────────────────────────────

# Parse allLabels dict from a request body: {valueName → [file, ...]}
function _parse_all_labels(data)::Dict{String,Vector{String}}
    raw = get(data, :allLabels, nothing)
    raw isa AbstractDict || return Dict{String,Vector{String}}()
    Dict{String,Vector{String}}(
        String(k) => (v isa AbstractVector ? collect(String, v) : String[string(v)])
        for (k, v) in raw
    )
end

# Skeleton-labels equivalent (branchLabels/ store, `({vn}) Branches` layer). Parallel to
# _parse_all_labels; kept separate so the branch payload never mixes into the generic labels
# picker (BRANCHING_PLAN Decision 6).
function _parse_all_branch_labels(data)::Dict{String,Vector{String}}
    raw = get(data, :allBranchLabels, nothing)
    raw isa AbstractDict || return Dict{String,Vector{String}}()
    Dict{String,Vector{String}}(
        String(k) => (v isa AbstractVector ? collect(String, v) : String[string(v)])
        for (k, v) in raw
    )
end

# Requested movie output size from a request body: `(size_x, size_y)`, each `nothing` when absent, blank
# or non-positive — which means "record at the napari canvas size" (the default, and what every movie was
# before the size fields existed). ONE reader for all three surfaces (single record, animation, batch) so
# "blank = canvas" is defined once; the pixel-level validation (clamp, even axes) lives in Python's
# `movie_io.coerce_movie_size`.
function _movie_size_params(data)
    read_axis(key) = begin
        raw = get(data, key, nothing)
        v = raw === nothing ? nothing : tryparse(Int, string(raw))
        (v === nothing || v <= 0) ? nothing : v
    end
    read_axis(:sizeX), read_axis(:sizeY)
end

# What blank size fields record at (`resolution` on a record request): `:full` one output pixel per
# image pixel of the view, anything else `:screen`, the viewer's canvas size (`_record_max_px`).
_movie_resolution(data)::Symbol = _wstr(data, :resolution) == "full" ? :full : :screen

# {proj}/movies/ for an image (img._dir = {proj}/1/{uid}); created if missing. One place the movies
# dir is derived — the single-image recorders and the batch path all go through here.
function _movies_dir(img)::String
    d = joinpath(img_project_dir(img), "movies")
    mkpath(d)
    d
end

# The filename rule now lives in the package (`Cecelia.safe_name_part`) so tasks that name their
# own output files — the OME-TIFF export — and the movie recorders cannot disagree about what a
# safe name is. Kept as a local alias so the movie call sites read unchanged.
_safe_name_part(raw)::String = safe_name_part(raw)

# Movie output path named by the IMAGE (not attrs) — used by the single-image recorders. Sanitises
# img.name, falls back to the uid when blank/unsafe. `suffix` distinguishes timelapse ("") from
# animation ("_animation").
function _movie_named_path(img, uid::AbstractString; suffix::AbstractString = "")::String
    safe = _safe_name_part(img.name)
    joinpath(_movies_dir(img), (isempty(safe) ? String(uid) : safe) * suffix * ".mp4")
end

# `path`, or — when `numbered` and a file is already there — the first free `<stem>_001<ext>`,
# `_002`, … beside it. Off = the caller overwrites, which is what a re-record of one view wants; on =
# "keep the last one too". One rule for movies and figures (`_figure_filename`) — and, through the
# package's `numbered_name`, for a cropped image's name.
function _numbered_if_taken(path::AbstractString, numbered::Bool)::String
    numbered || return String(path)
    stem, ext = splitext(path)
    numbered_name(stem, isfile; ext)
end

# A user-supplied filename addition → a safe `_suffix` fragment, or "" for none. Same character rule as
# the image name above, so one movie name can't be sanitised two ways.
#
# It exists because a movie is named after the IMAGE: record the AF-corrected version and then the raw
# import and the second overwrites the first, with nothing in the name to say which is which. The
# frontend prefills it with the open image VERSION (the usual reason two movies of one image differ),
# but it is free text — the comparison someone wants to label is not always a version.
# The rule is the package's `name_suffix`, shared with a cropped image's name.
const MOVIE_SUFFIX_MAX = NAME_SUFFIX_MAX
_movie_suffix(raw)::String = name_suffix(raw)

# Sentinel token in `file_attrs` meaning "the shown channel names joined by '-'" — mirrors the
# frontend MOVIE_CHANNELS_TOKEN (utils/batchMovie.ts); keep the two in sync.
const MOVIE_CHANNELS_TOKEN = "__channels__"

# Attr-named output filename: <attr1>_<attr2>_..._<uid|image name>[_suffix].mp4 (mirrors the R
# `paste(fileAttrs...) _ uid`).
# `file_attrs` is the ordered list of attribute keys and/or the channels token; `channel_names` are the
# channels shown in the movie (used only where the token appears, joined by '-'). Blank/missing attrs
# are dropped. Pure (attr dict + uid + channels) → testable.
#
# WHAT TERMINATES THE NAME is a choice, because the two recorders had made it differently and neither
# was wrong: a single viewer recording is named after the IMAGE
# (`_movie_named_path`), a batch after the uid — so regenerating a viewer movie from its restored config
# produced a differently-named file beside the original. Pass `name` (the image's) to terminate with it
# instead; blank keeps the uid.
#
# The uid is the SAFE default and stays the default: it is unique by construction, while two images in a
# set may well share a name and would then write over each other — the same collision the single-image
# recorder has always had, which is what its `suffix` exists to break.
function _movie_basename(attr::AbstractDict, uid::AbstractString, file_attrs::Vector{String},
                         channel_names::Vector{String} = String[];
                         suffix::AbstractString = "", name::AbstractString = "")::String
    parts = String[]
    for a in file_attrs
        if a == MOVIE_CHANNELS_TOKEN
            chans = join(filter(!isempty, strip.(channel_names)), "-")
            isempty(chans) || push!(parts, chans)
        else
            val = strip(String(get(attr, a, "")))
            isempty(val) || push!(parts, val)
        end
    end
    # an image with an unnameable name (punctuation only) still has to produce a file, so fall back
    tail = _safe_name_part(name)
    push!(parts, isempty(tail) ? String(uid) : tail)
    # the user's filename addition goes BEFORE the extension (it arrives already sanitised + `_`-led
    # from `_movie_suffix`), so the file is still an .mp4 to every listing that filters on the suffix
    _safe_name_part(join(parts, "_")) * suffix * ".mp4"
end

# Channels shown in the movie for `img` = the `config.channels` keys (the ones given a colormap),
# ordered by the image's channel list so the filename is stable. `config` may be missing/empty.
function _shown_channel_names(img, config, vn)::Vector{String}
    chans = get(config, :channels, nothing)
    (chans isa AbstractDict && !isempty(chans)) || return String[]
    wanted = Set(String(k) for k in keys(chans))
    ch_all = channel_names(img; value_name = vn)
    ch_all === nothing ? collect(wanted) : String[c for c in ch_all if c in wanted]
end

# ── Label layers in a movie ───────────────────────────────────────────────────
# Cell segmentation masks live in `img.labels` and render as `({vn}) Labels`. `open_image` clears the
# canvas, so a movie asks for them back by name — `:labelValueNames` on the config. What it asks for is
# THREE-valued:
#
#   * `nothing` — the config says nothing (it predates the setting, or the caller records the live
#     view). Leave the canvas alone.
#   * `String[]` — an explicit "none". Not the same as `nothing`: a user who cleared the picker must
#     get a movie without them, even though the viewer still shows them.
#   * a list — show exactly these, hide every other registered set.
#
# Skeletons (`segment.branching`, `img.branch_labels`) are NOT named this way any more: they ride in
# the look as `skeletons` and are drawn as lines. `:branchValueNames` is legacy-only — a recording made
# before that named its skeletons there, and `frontend/src/utils/movieRestore.ts` (`lookRestore`) turns
# it back into the look's `skeletons`. Nothing on the frontend sends it now.

# Label OUTLINE width in pixels: 0 = filled, N = an N-px contour, which is what lets
# the channel signal under a mask stay readable. Read from a request body or a movie config through the
# one accessor so the routes and the recorder cannot disagree about the key or its floor. Clamped
# rather than validated — a negative contour is meaningless to the renderer, and failing a whole batch
# over a display nicety would be the wrong trade.
const LABEL_CONTOUR_MAX = 10
_label_contour(src)::Int = clamp(_to_int(get(src, :labelContour, 0)), 0, LABEL_CONTOUR_MAX)

# How much of the z stack a movie shows: the whole thing as a 3D render, or one slice in 2D.
# `show3D` wins — a z index alongside it is a leftover from the last time 2D was chosen, and dropping
# it silently would be worse than ignoring it. `nothing` for the slice means "whatever is showing",
# which is what every recording did before the setting existed.
_show_3d(src)::Bool = Bool(get(src, :show3D, false))
"""
    FrameTextShow = Union{Bool,Int,Float64}

A movie's timestamp or scale bar (`_frame_text`): `false` off; `true` on at the movie's own size; `n`
(Int) on at `n` frame px; `f` (Float64) on at `f` × the frame's height — the viewer's px over its
canvas height, so the text keeps the proportion it has on screen at any movie size.
"""
const FrameTextShow = Union{Bool,Int,Float64}
_text_on(x::FrameTextShow) = x !== false
# `x`'s size onto a per-frame overlay dict, as px or as a fraction of the frame height
function _text_size!(d::AbstractDict, x::FrameTextShow, px_key::String, frac_key::String)
    x isa Int && (d[px_key] = x)
    x isa Float64 && (d[frac_key] = x)
    d
end

"""
    RenderQuality = Union{Symbol,Int}

A 3D movie's ray-cast density: a preset (`:draft` / `:standard` / `:high`) or the viewer's Steps
(`_render_quality`). `_ray_steps_params` puts it on the renderer's params.
"""
const RenderQuality = Union{Symbol,Int}
_ray_steps_params(q::Symbol) = ("renderQuality" => String(q),)
_ray_steps_params(q::Int) = ("renderQuality" => "viewer", "raySteps" => q)

# 3D ray-cast quality from a request / authored config — the keyframe renderer's `render_quality`:
# a preset (`renderQuality` draft / standard / high = 128 / 256 / 512 samples per ray) overrides; any
# other value ("viewer", or none) is the viewer's Steps, a look's `steps` (on the config, or in its
# `look`) — `:standard` when it has none (docs/todo/DRAW_SPEC_PLAN.md Phase 3).
const RAY_STEPS_RANGE = (16, 1024)
function _render_quality(src, look = nothing)::RenderQuality
    raw = _cfg_get(src, "renderQuality", "viewer")
    q = raw isa AbstractString ? String(raw) : "viewer"
    q in ("draft", "standard", "high") && return Symbol(q)
    steps = _cfg_maybe(src, "steps")
    steps === nothing && look isa AbstractDict && (steps = _cfg_maybe(look, "steps"))
    steps isa Real && steps > 0 ? clamp(round(Int, steps), RAY_STEPS_RANGE...) : :standard
end

# A movie's timestamp / scale bar (`FrameTextShow`) from a request / config, each key read off it or
# else its `look`: off when `on_key` is false (the viewer's switch); at the viewer's px (`px_key`, a
# look's `timestampPx` / `scaleBarPx`) scaled to the frame by the viewer canvas's height
# (`textCanvasPx`), or as frame px when that is unknown; else at the movie's own size.
function _frame_text(src, on_key::AbstractString, px_key::AbstractString, look = nothing)::FrameTextShow
    val(k) = (v = _cfg_maybe(src, k); v === nothing && look isa AbstractDict ? _cfg_maybe(look, k) : v)
    on = val(on_key)
    on === nothing || Bool(on) || return false
    px = val(px_key)
    px isa Real && px > 0 || return true
    canvas = val("textCanvasPx")
    canvas isa Real && canvas > 0 ? clamp(Float64(px) / Float64(canvas), 0.005, 0.3) :
                                    clamp(round(Int, px), 6, 200)
end

function _z_slice(src)::Union{Int,Nothing}
    _show_3d(src) && return nothing
    raw = get(src, :zSlice, nothing)
    raw === nothing ? nothing : raw isa AbstractRange ? first(raw) : max(0, _to_int(raw))
end

# What a 2D movie draws in z: the max over `zRange` when the config names one (the "max" pick, or
# Fill from view of the viewer's ±n window), else the one plane `_z_slice`. `nothing` in 3D / unset.
function _z_planes(src)::Union{Int,UnitRange{Int},Nothing}
    _show_3d(src) && return nothing
    zr = _z_range(src)
    zr === nothing && return _z_slice(src)
    length(zr) == 1 ? first(zr) : zr
end

# The planes `[lo, hi]` an authored config names (`zRange`), as `lo:hi`, or `nothing` — for 2D the
# planes to max over, for 3D the box to render (the viewer's Depth crop / ±n window). Clamped to each
# image later (`_plane_window`), since one config runs across stacks of different depths.
function _z_range(src)::Union{UnitRange{Int},Nothing}
    src isa AbstractDict || return nothing
    raw = get(src, :zRange, get(src, "zRange", nothing))
    (raw isa AbstractVector && length(raw) == 2 && all(v -> v isa Real && isfinite(v), raw)) || return nothing
    lo, hi = minmax(max(0, round(Int, raw[1])), max(0, round(Int, raw[2])))
    lo:hi
end

# Which stretch of the timelapse a movie sweeps, as FRAME INDICES — `(t_start, t_end)`, with `nothing`
# for the end meaning "the last frame". Absent is the whole thing, which is what every recording did
# before the control existed.
#
# Indices rather than a percentage (the 3D crop's choice) because that is the recorders' own contract
# all the way down — `_t_sweep_frames` here, `record_timelapse` in the bridge, `napari_utils` in Python
# — and every one of them CLAMPS to the image's own length. So one range applied across a batch of
# unequal timelapses records to the end of each rather than failing on the short ones.
#
# One reader for both entry points: the viewer's recorder puts these on the request, the batch page
# puts them in its authored config, and they mean the same thing in both.
function _t_range(src)::Tuple{Int,Union{Int,Nothing}}
    t0  = max(0, _to_int(get(src, :tStart, 0)))
    raw = get(src, :tEnd, nothing)
    t1  = raw === nothing ? nothing : max(t0, _to_int(raw))
    (t0, t1)
end

# Full attr-named output path under {proj}/movies/.
function _movie_out_path(img, file_attrs::Vector{String}, channel_names::Vector{String} = String[];
                         suffix::AbstractString = "", by_image::Bool = false)::String
    joinpath(_movies_dir(img),
             _movie_basename(img.attr, img.uid, file_attrs, channel_names;
                             suffix = suffix, name = by_image ? String(img.name) : ""))
end

# The overlay pops a movie config DRAWS, as one list of {valueName, popType, path, ribbon} (the shape
# overlay_legend_content turns into {name, colour}), mirroring the renderer (`_overlays_raw_from_config`
# → `viewer_overlay_closure`) so the card names what the movie shows:
#  • the shown `popType` pops (in `popsFilter`, when set) of the pops' segmentation — "shown" by a
#    look's point eyes (`popEyes`) where it has them — points, and their
#    cell-track ribbons ride on the same row, since the points ARE the pop's colour;
#  • track-cluster ribbons — every segmentation's trackclust pops whose ribbon eye is on (a look's
#    `ribbonEyes`, else `show`) — ribbon-only rows (`ribbon`).
# Per-segmentation tracks are not pops — `_track_source_items` lists them.
function _config_overlay_pops(img, config)
    out = Vector{Dict{String,Any}}()
    _has_label_props(img) || return out
    if Bool(get(config, :showPopulations, false))
        pt = String(get(config, :popType, "flow"))
        pf = get(config, :popsFilter, nothing)
        # the renderer's plan: its pop types, all-segmentations flag and a look's point / ribbon eyes
        # (`look_eye_on`); a batch has none — the manager's `show`. A pop whose points are off still has
        # a row while its cell-track ribbon draws (`viewer_overlay_closure`: gated, not stood down for
        # trackclust, track-drawable).
        plan = overlay_track_plan(_overlays_raw_from_config(config, false))
        all_segs = plan.pop_all_segs
        # `popsFilter` scopes the ONE batch pop layer; the renderer ignores it on a look's
        # all-segmentation layers (`viewer_overlay_closure` gets `pops_filter = nothing` there), so the
        # card must too, or it would drop rows for pops the movie draws.
        keep = (!all_segs && pf isa AbstractVector && !isempty(pf)) ? Set(String.(pf)) : nothing
        # A viewer look: these pop types on every segmentation. Else the ONE segmentation the movie
        # draws pops from (`_config_pop_segmentation`); none → none drawn.
        pops_vn = _config_pop_segmentation(config)
        tc = plan.trackclust ? Set(trackclust_segmentations(img)) : Set{String}()
        ribbon_row(vn, lpt, L) = plan.gated && !(vn in tc) &&
            (Bool(get(L, :is_track, false)) || Bool(get(L, :has_tracks, false))) &&
            plan_ribbon_eye(plan, pops_vn, vn, lpt, L.path, Bool(L.show))
        layers = if all_segs
            [(vn, String(p)) for vn in _overlay_segmentations(img)
                             for p in (isempty(plan.pop_types) ? [pt] : plan.pop_types)]
        else
            pop_vn = _config_pop_segmentation(config)
            isempty(pop_vn) ? Tuple{String,String}[] : [(pop_vn, pt)]
        end
        for (vn, lpt) in layers, L in _overlay_pops(img, vn, lpt)
            ((look_eye_on(plan.pop_eyes, vn, lpt, L.path, Bool(L.show)) || ribbon_row(vn, lpt, L)) &&
             (keep === nothing || L.path in keep)) || continue
            push!(out, Dict{String,Any}("valueName" => vn, "popType" => lpt, "path" => L.path, "ribbon" => false))
        end
    end
    if Bool(get(config, :showTrackclust, false))
        # drawn by a look's ribbon eye, else `show` — as `viewer_overlay_closure`'s trackclust loop
        tc_eyes = overlay_track_plan(_overlays_raw_from_config(config, false)).ribbon_eyes
        for vn in trackclust_segmentations(img)
            try
                for L in resolve_pops(img, "trackclust"; value_name = vn)
                    look_eye_on(tc_eyes, vn, "trackclust", String(L.path), Bool(L.show)) || continue
                    push!(out, Dict{String,Any}("valueName" => vn, "popType" => "trackclust", "path" => L.path,
                                                "ribbon" => true))
                end
            catch
            end
        end
    end
    out
end

# ── Overlay legend content ────────────────────────────────────────────────────
# Canonical legend rows shared by /api/viewer/overlay-legend (viewer_api.jl) and the movie title card
# (`_title_card_content` below). Pure — walks pop trees, no viewer canvas.

# Gather a {value(str) => X} map for colouring by `column`, pooling every user population (across
# segmentations, in the given pop_types) that FILTERS on `column` — `names_of(vn, pop_type)` gives one
# (segmentation, pop type)'s map. First pop (by segmentation/type order) wins a shared value: the
# viewer's colour-by pools the column's levels over every loaded segmentation, so the legend does too.
# Empty when `column` is blank / a special key.
function _gather_pop_overrides(img, column::AbstractString, pop_types, names_of)::Dict{String,String}
    out = Dict{String,String}()
    (isempty(column) || column == "track_id") && return out
    for vn in versioned_keys(img.label_props)
        is_reserved_value_name(vn) && continue
        for pt in pop_types
            try
                for (k, val) in names_of(String(vn), pt)
                    get!(out, k, val)
                end
            catch
                # pop tree for this (vn, pop_type) unavailable → nothing to contribute
            end
        end
    end
    out
end

# {value(str) => population name} — so the colour-by legend reads the pop name where one defines a value.
# A cluster column reads the SAME names the plots do (`cluster_run_names`, the image's own cluster
# populations then its clustering run's), so a run member without its own copy of the names says
# "Directed" here as on the plot, not the raw IDs; other pop types read the image's own populations.
function _pop_labels_for(img, column::AbstractString, pop_types)
    c = Cecelia.ClusterNames()           # run members load from the image's project
    names_of(vn, pt) = (Cecelia._is_cluster_pop_type(pt) && startswith(column, Cecelia._cluster_measure_prefix(pt))) ?
        Cecelia.cluster_run_names(c, img, vn, pt, column) : pop_label_overrides(_live_map(img, vn, pt), column, img)
    _gather_pop_overrides(img, column, pop_types, names_of)
end

# {value(str) => population colour} for a cluster column (`clusters.*`) on segmentation `vn`: each id a
# CLUSTER population claims takes that population's colour, so the dots, the ribbons, the mask and the
# legend draw the user's groups — "slow" = ids 2, 3, 6 — in one colour, as the population-coloured mask
# does. An id no population claims is "no value" (`_cb_prepare`'s `groups`). The pop type is the one
# that filters the column at its grain — a track-table column (`track`) is a track clustering's, a cell
# one a cell clustering's, so two runs sharing a suffix never lend each other colours — and the
# colours are the run's, by name, as the legend's names are (`Cecelia.cluster_run_colours`). Empty for
# a non-cluster column or a run no population was made from.
function cluster_pop_colours(img, column::AbstractString, vn::AbstractString; track::Bool)::Dict{String,String}
    pt = Cecelia.cluster_column_pop_type(column, track ? :track : :cell)
    pt === nothing && return Dict{String,String}()
    try
        Cecelia.cluster_run_colours(Cecelia.ClusterNames(), img, vn, pt, column)
    catch
        Dict{String,String}()       # pop tree or run sidecar unreadable → the column's own slots
    end
end

# ({id => name}, {id => colour}) for a cluster column over the segmentations `vns`: each one's run at the
# column's grain (a track-table column → its track clustering), names and colours from the SAME run, so
# a legend row never reads one run's name beside another's colour; first segmentation to name an id wins.
function _cluster_legend_groups(img, column::AbstractString, vns)
    labels = Dict{String,String}(); groups = Dict{String,String}()
    for v in vns
        track = try _is_track_colour_col(img, v, column) catch; false end
        pt = Cecelia.cluster_column_pop_type(column, track ? :track : :cell)
        pt === nothing && continue
        nm = try Cecelia.cluster_run_names(Cecelia.ClusterNames(), img, v, pt, column) catch; Dict{String,String}() end
        hx = cluster_pop_colours(img, column, v; track)
        for (k, n) in nm
            haskey(labels, k) && continue
            labels[k] = n
            haskey(hx, k) && (groups[k] = hx[k])
        end
    end
    labels, groups
end

# Merge the client's user colour overrides ({value(str) => hex}, from recolouring a legend swatch) on
# TOP of the slot colours — the user's explicit choice wins.
function _apply_user_overrides!(overrides::Dict{String,String}, user)::Dict{String,String}
    (user === nothing || !(user isa AbstractDict)) && return overrides
    for (k, v) in pairs(user)
        (v === nothing || isempty(String(v))) && continue
        overrides[String(k)] = String(v)
    end
    overrides
end

# CANONICAL legend content for an image's overlays — one source of truth for the overlay-legend route
# (analysis-board strip) and the title card. Given a `column` (colour-by measure), an `overlay_pops`
# list ({valueName, popType, path} or nothing) and user recolours, returns:
#  • colourBy:    {column, items:[{value, colour, label(pop name)}]} for each value on `column` a
#    population names or the user recoloured. The colour is the value's OWN slot (`category_colours`
#    over the column's levels on `value_names` — a movie's dot segmentations — else on every
#    segmentation, as the viewer pools every loaded segmentation's levels) — or, for an id a cluster
#    population claims, that population's colour (`cluster_pop_colours`, as the dots draw it).
#  • colourBy.range: [lo, hi] when the column is continuous (a ramp, so no items) — the still's colour bar.
#  • populations: [{name, colour}] for each requested point/track pop (deduped by name); `colour` is
#    `nothing` (no swatch) for tracks coloured by track id / speed.
# POP-TYPES-OK: priority order (first pop wins a shared value); every type that can filter a
# cell or track colour column — branch pops filter the branch table, never a colour-by column
const COLOUR_BY_POP_TYPES = ("trackclust", "track", "clust", "region", "flow")

# {value(str) => hex} for `wanted` values of `column`: each value's slot among the column's levels
# pooled over the segmentations drawn (`drawn()`, asked only when there is a value to colour;
# `_cb_scale`, as the viewer's
# `pooledColourScale` and the movie pool them) — by `category_colours`. A value is matched by its
# wire key (true → "1") or its text (a filter stored as "true"). A value the column does not hold (or
# a continuous column) has no swatch to show and is left out.
function _legend_slot_colours(img, column::AbstractString, wanted, drawn::Function)::Dict{String,String}
    isempty(wanted) && return Dict{String,String}()
    scale = _cb_scale(img, drawn(), column)
    (scale === nothing || scale.continuous) && return Dict{String,String}()
    _legend_slots(scale.levels, wanted)
end

# The pure half of `_legend_slot_colours`: `wanted` string keys → their slot colour among `levels`.
function _legend_slots(levels, wanted)::Dict{String,String}
    slots = Dict{String,String}()
    for (v, hex) in category_colours(levels)
        slots[Cecelia._val_key(v)] = hex
        get!(slots, string(v), hex)
    end
    Dict{String,String}(k => slots[k] for k in wanted if haskey(slots, k))
end

function overlay_legend_content(img, column::AbstractString, overlay_pops, user_overrides;
                                value_names = nothing)
    drawn() = something(value_names, _overlay_segmentations(img))
    # a cluster column's rows: each drawn segmentation's run at the column's grain, its names with its
    # colours (`_cluster_legend_groups`); any other column, every population that names a value
    labels, groups = startswith(column, "clusters.") ? _cluster_legend_groups(img, column, drawn()) :
                     (_pop_labels_for(img, column, COLOUR_BY_POP_TYPES), Dict{String,String}())
    colours = merge(_legend_slot_colours(img, column, keys(labels), drawn),
                    filter(kv -> haskey(labels, kv.first), groups))
    _apply_user_overrides!(colours, user_overrides)
    cby = [Dict{String,Any}("value" => k, "colour" => colours[k], "label" => get(labels, k, k))
           for k in sort(collect(keys(colours)); by = k -> category_sort_key(something(tryparse(Float64, k), k)))]
    cbd = Dict{String,Any}("column" => column, "items" => cby)
    # before the pop loop: it rebinds `drawn` to a row's track colour
    rng = isempty(cby) ? _legend_range(img, column, drawn) : nothing
    rng === nothing || (cbd["range"] = rng)

    pops = Vector{Dict{String,Any}}()
    if overlay_pops !== nothing
        # Resolve every requested row first, so rows sharing a name can be told apart below.
        rows = NamedTuple[]
        for pp in overlay_pops
            # Both key spellings: the route's JSON3 body is Symbol-keyed, `_config_overlay_pops` String-keyed.
            vn   = _wstr_any(pp, :valueName, "valueName")
            pt   = _wstr_any(pp, :popType, "popType")
            path = _wstr_any(pp, :path, "path")
            (isempty(vn) || isempty(pt)) && continue
            # A captured track layer may say the colour its tails ARE drawn in (`colour`; null = by
            # track id / speed, no one swatch is true) — the viewer's colour mode outranks the pop's.
            drawn = haskey(pp, :colour) ? (pp[:colour] isa AbstractString ? String(pp[:colour]) : nothing) : missing
            if endswith(path, "_tracked")
                push!(rows, (; vn, kind = :tracked, path, own = nothing, stale = false, colour = drawn === missing ? nothing : drawn))
                continue
            end
            # A cell-track ribbon (`track` layer over a flow / clust / region pop) is its own row, in
            # the tails' colour: the pop's points may be drawn alongside in the pop's colour.
            ribbon = pt == "track"
            try
                m = _live_map(img, vn, ribbon ? read_pop_type(img, vn, path) : pt)
                p = pop_at(m, path)
                push!(rows, (; vn, kind = ribbon ? :ribbon : :pop, path, own = p.name, stale = cluster_pop_stale_in(m, path, img) !== nothing,
                               colour = drawn === missing ? p.colour : drawn))
            catch
                # pop tree / path unavailable → skip
            end
        end
        # One tracked pop in a segmentation = its whole tracks ("<vn> tracks", one row per source as
        # `_track_source_items`). Several (tracking per population) = one row each, named by the pop it
        # tracks. Plain pops sharing a name (two branches' "CD8") climb their paths (`pop_display_labels`).
        tracked = Dict{String,Set{String}}()
        for r in rows
            r.kind === :tracked && push!(get!(tracked, r.vn, Set{String}()), r.path)
        end
        # `/_tracked` (the root's) is still the whole segmentation's tracks, beside per-pop ones
        per_pop(r) = r.kind === :tracked && length(tracked[r.vn]) > 1 && !is_root(pop_parent(r.path))
        lpath(r) = per_pop(r) ? pop_parent(r.path) : r.path
        owns = Dict(lpath(r) => r.own for r in rows if r.own !== nothing)
        labelled = filter(r -> r.kind !== :tracked || per_pop(r), rows)
        labels = pop_display_labels(lpath.(labelled); name_of = q -> get(owns, q, nothing))
        names = [r.kind === :tracked && !per_pop(r) ? "$(r.vn) tracks" :
                 r.kind === :pop ? labels[lpath(r)] : "$(labels[lpath(r)]) tracks" for r in rows]
        # Tails are drawn per segmentation, each in its own colour: a track row whose name another
        # segmentation also uses says which segmentation it is ("B OTI tracks").
        vns_of = Dict{String,Set{String}}()
        for (r, n) in zip(rows, names)
            r.kind === :pop || push!(get!(vns_of, n, Set{String}()), r.vn)
        end
        seen = Set{Tuple{String,Any}}()
        for (r, n) in zip(rows, names)
            name = r.kind !== :pop && length(vns_of[n]) > 1 ? "$(r.vn) $(n)" : n
            r.stale && (name *= " (before re-run)")     # its clusters were picked on an earlier run
            # a pop row: one per NAME — one pop spans segmentations (one layer each); a track row: one
            # per name AND colour, so tails drawn in another colour keep their swatch
            key = (name, r.kind === :pop ? nothing : r.colour)
            key in seen && continue
            push!(seen, key)
            push!(pops, Dict{String,Any}("name" => name, "colour" => r.colour))
        end
    end
    (; colourBy = cbd, populations = pops)
end

# A continuous colour-by column's [lo, hi]: the span the viewer's ramp covers (`_cb_scale`, pooled over
# the segmentations drawn, a fixed scale kept), so a still's colour bar reads the colours it shows.
# `nothing` for no column, a categorical one or one with no values.
function _legend_range(img, column::AbstractString, drawn::Function)
    isempty(column) && return nothing
    scale = _cb_scale(img, drawn(), column)
    (scale === nothing || !scale.continuous || scale.range === nothing) && return nothing
    Float64[scale.range[1], scale.range[2]]
end

# The per-segmentation tracks a movie draws (the translator's `trackSegs`), as legend rows: one per
# drawn source ("tracks" for the overlays' own segmentation). A segmentation drawing track clusters is
# left out — its plain tracks stand down (`viewer_overlay_closure`). A swatch only when one colour IS
# what the tails are (`_colour_hops`): "solid" is the source's colour (else the palette's by position),
# "pop" the palette's by position (the unnamed batch source: its grey) — and "cell" and "subpop" /
# "class" too, where a per-segmentation source has no colour-by and no sub-populations, so draws its
# "pop" colour; by track or speed, none.
function _track_source_items(config, img = nothing)::Vector{Dict{String,Any}}
    ov = _overlays_raw_from_config(config, false)
    ov === nothing && return Dict{String,Any}[]
    mode = ov["trackColorMode"]
    tc = (img !== nothing && ov["showTrackclust"]) ? Set(trackclust_segmentations(img)) : Set{String}()
    # the segmentation the unnamed `""` source draws — the renderer's, so the pops' own resolver
    # (`popValueName`, else the mask's), not just the translator's `popValueName`-only `valueName`
    pop_vn = _config_pop_segmentation(config)
    colours = ov["trackSourceColours"]
    items = Dict{String,Any}[]
    i = 0
    segs = [(String(s["valueName"]), String(s["colour"])) for s in ov["trackSegs"]]
    img === nothing || (segs = _ordered_segs(img, segs, pop_vn))
    for (vn, col) in segs
        (isempty(vn) ? pop_vn : vn) in tc && continue
        i += 1
        own = rgb_to_hex(CECELIA_TRACK_PALETTE[mod(i - 1, length(CECELIA_TRACK_PALETTE)) + 1])
        swatch = mode == "solid" ? (isempty(vn) ? own : !isempty(col) ? col : get(colours, vn, own)) :
                 (mode in ("pop", "cell") || mode in TRACK_STEP_MODES) ? (isempty(vn) ? col : own) : nothing
        push!(items, Dict{String,Any}("label" => isempty(vn) ? "tracks" : "$(vn) tracks", "colour" => swatch))
    end
    items
end

# The segmentations a movie's Colour-by swatches take their levels from — the ones its mask's scale
# pools over (`pooled_scale_segmentations`), so a swatch is the colour of the dots and mask cells it labels.
# The pop types, eyes and all-segmentations flag come from the renderer's own plan (`overlay_track_plan`),
# never re-parsed here. Pops off → no dots (and `_overlays_raw_from_config` may have no plan to give).
function _legend_colour_segmentations(img, config)::Vector{String}
    vn = String(_config_pop_segmentation(config))
    _cfg_bool(config, "showPopulations") || return pooled_scale_segmentations(String[], vn)
    plan = overlay_track_plan(_overlays_raw_from_config(config, false))
    pooled_scale_segmentations(dot_segmentations(img, plan, vn, true; pop_type = _cfg_str(config, "popType", "flow")), vn)
end

# The colour bars a movie's card needs for a continuous colour-by: one card section per range the
# movie shades on, `ramp` = the heat stops with the range's ends. Only what takes the column counts —
# the dots, a mask coloured by it (`mask_vns`, those the movie draws), and track-cluster ribbons in
# "cell" mode — each over the segmentations its renderer pools (`viewer_overlay_closure`,
# `mask_id_colours`). They usually agree: one bar, headed by the column. Where they don't, each bar
# says whose it is, as one bar would mislabel the others' colours.
function _colour_by_ramps(img, config, column::AbstractString, mask_vns)::Vector{Dict{String,Any}}
    ov = _overlays_raw_from_config(config, !isempty(mask_vns))
    ov === nothing && return Dict{String,Any}[]
    plan = overlay_track_plan(ov)
    vn, pt = String(_config_pop_segmentation(config)), String(ov["popType"])
    dots = dot_segmentations(img, plan, vn, Bool(ov["showPopulations"]); pop_type = pt)
    range_of(vns) = _legend_range(img, column, () -> vns)
    dot_range = isempty(dots) ? nothing : range_of(dots)
    drawn = Tuple{String,Any}[("populations", dot_range)]
    if get(ov, "maskColourBy", false)
        for m in mask_vns
            scope = mask_pop_scope(plan, vn, m, pt, nothing, Bool(ov["allCells"]))
            pooled = mask_pools_dots(dots, scope.all_cells, pt, scope.pop_types)
            push!(drawn, ("mask $m", range_of(pooled ? pooled_scale_segmentations(dots, m) : [m])))
        end
    end
    if ov["trackColorMode"] == "cell"
        for v in unique(String[p["valueName"] for p in _config_overlay_pops(img, config) if p["ribbon"]])
            push!(drawn, ("$v track clusters", dot_range === nothing ? range_of([v]) : dot_range))
        end
    end
    filter!(d -> d[2] !== nothing, drawn)
    ranges = unique(last.(drawn))
    stops = [rgb_to_hex(c) for c in _heat_stops()]
    [Dict{String,Any}(
         "heading" => length(ranges) == 1 ? String(column) :
                      "$column — " * join([n for (n, q) in drawn if q == r], ", "),
         "items" => Dict{String,Any}[],
         "ramp" => Dict{String,Any}("colours" => stops, "lo" => r[1], "hi" => r[2])) for r in ranges]
end

# Assemble the Julia-side title-card content for an image under a movie config (Phase H). Title = image
# name + its attribute values ("MERTK — mouse 1 — location B"); the Populations / Tracks / Colour-by
# sections all come from the CANONICAL `overlay_legend_content` helper. CHANNELS are NOT added here — the
# recorder adds them from the live viewer (the only place channel colour lives). Returns `nothing` when
# the card is disabled/absent so the recorder skips it. `mask_vns` = the masks the movie draws.
function _title_card_content(img, config; mask_vns = _config_compare_segmentations(config))
    tc = get(config, :titleCard, nothing)
    (tc === nothing || !(tc isa AbstractDict) || !Bool(get(tc, :enabled, false))) && return nothing

    attrs = String[]
    if img.attr isa AbstractDict
        for k in sort(collect(keys(img.attr)))
            v = strip(String(img.attr[k])); isempty(v) || push!(attrs, v)
        end
    end
    title = join(vcat([img.name], attrs), " — ")

    sections = Vector{Dict{String,Any}}()
    # Populations (incl. track pops) — the shown pops through the canonical legend helper → {name, colour}
    # rows. ONE section, matching the strip / single-record card (overlay_legend_content dedups by name).
    # A ribbon-only row's swatch is the pop's colour only when the tails ARE that colour (`_colour_hops`):
    # "pop" mode; "cell" with no Colour by; "subpop" / "class" where the row's pop has no per-step
    # colours (`_step_colours` → nothing: not a flow pop, or no sub-populations). By track id, speed,
    # one solid colour or a colour-by, no pop swatch is true.
    plist = _config_overlay_pops(img, config)
    ov    = _overlays_raw_from_config(config, false)
    mode  = ov === nothing ? "" : String(ov["trackColorMode"])
    pop_coloured(row) = mode == "pop" ||
        (mode == "cell" && isempty(String(get(config, :colourBy, "")))) ||
        (mode in TRACK_STEP_MODES &&
         _step_colours(img, row["valueName"], row["popType"], String(row["path"]), mode) === nothing)
    items = Dict{String,Any}[]
    seen  = Set{String}()
    for ribbon in (false, true)
        part = filter(p -> p["ribbon"] == ribbon, plist)
        isempty(part) && continue
        # the legend helper merges rows by name, so the rule is asked of every ribbon row: a swatch only
        # when all of them draw their pop colour (track-cluster rows, `_config_overlay_pops`, always do)
        swatch = !ribbon || all(pop_coloured, part)
        for p in overlay_legend_content(img, "", part, nothing).populations
            p["name"] in seen && continue
            push!(seen, p["name"])
            push!(items, Dict{String,Any}("label" => p["name"],
                                          "colour" => swatch ? p["colour"] : nothing))
        end
    end
    append!(items, _track_source_items(config, img))
    isempty(items) || push!(sections, Dict{String,Any}("heading" => "Populations", "items" => items))
    # Colour-by — value → pop colour + name for the colour-by measure, or a colour bar for a continuous one.
    column = String(get(config, :colourBy, ""))
    if !isempty(column)
        segs   = _legend_colour_segmentations(img, config)
        legend = overlay_legend_content(img, column, nothing, get(config, :colourOverrides, nothing);
                                        value_names = isempty(segs) ? nothing : segs)
        items  = [Dict{String,Any}("label" => it["label"], "colour" => it["colour"]) for it in legend.colourBy["items"]]
        isempty(items) ? append!(sections, _colour_by_ramps(img, config, column, mask_vns)) :
                         push!(sections, Dict{String,Any}("heading" => "Colour by", "items" => items))
    end

    Dict{String,Any}(
        "enabled"     => true,
        "durationSec" => Float64(get(tc, :durationSec, 3.0)),
        "title"       => title,
        "note"        => String(get(tc, :note, "")),
        "sections"    => sections,   # the recorder prepends a "Channels" section from the live viewer
    )
end

# A recorded movie's card (single record, 3D record, animation) from the LOOK the movie draws: the
# client builds title + sections from its view snapshot, which names only the channel layers — so a
# card listed no populations or tracks. The look carries the overlay flags the recorder draws from,
# so its sections come from the same `_title_card_content` the batch uses. Keeps the client's title,
# note, duration and any "Channels" section it built (the animation's keyframe union); the recorder
# still adds the live channels for a single record. `mask_vns`: the masks the request draws
# (default: the look's).
function _title_card_from_look(img, card::AbstractDict, look::AbstractDict; mask_vns = nothing)::Dict{String,Any}
    cfg = Dict{Symbol,Any}(Symbol(k) => v for (k, v) in pairs(look))
    cfg[:titleCard] = Dict{Symbol,Any}(:enabled => true)
    out = Dict{String,Any}(String(k) => v for (k, v) in pairs(card))
    content = _title_card_content(img, cfg; mask_vns = something(mask_vns, _config_compare_segmentations(cfg)))
    content === nothing && return out
    chans = Any[s for s in something(get(card, :sections, nothing), get(card, "sections", Any[]))
                if _wstr_any(s, :heading, "heading") == "Channels"]
    out["sections"] = vcat(chans, content["sections"])
    out
end

# ── Side-by-side comparison ───────────────────────────────────────────────────
# docs/todo/MOVIE_COMPARE_PLAN.md. A comparison is N recordings plus one compose, NOT one clever
# render: each column goes through the SAME path a single movie uses, so overlays, staging, cancel and
# the size policy keep working untouched, and the finished files are composed frame-by-frame in the
# bridge (D1; D2 records why the alternative — several versions as layers of one canvas — was rejected).
#
# What differs between cells is TWO dimensions, and a movie is a GRID of them:
#
#   * image VERSIONS run across the columns (raw next to AF-corrected),
#   * segmentation MASKS run down the rows (model A above model B).
#
# Pick two of one and one of the other and the grid degenerates to a single row — a plain side-by-side
# comparison, whichever list it came from. Pick two of BOTH and you get the cross-product, which is the
# only layout that answers "does this correction change what each model segments?" in one file.
#
# Everything downstream of the grid is blind to what made two cells differ, which is what D9 bought:
# the pass loop, the per-frame progress arithmetic, cancel, staging, the caption band and the compose
# all key off `Vector{MovieRow}` and never ask. Adding a third dimension would be a builder here plus a
# picker in the UI — though note the cost is multiplicative, not additive (see `_grid_frame_total`).

# One column: what its caption says, and the movie config that produces it. Config keys are Symbols
# because that is how every reader here (`_apply_movie_config!`, `_title_card_content`,
# `_shown_channel_names`) addresses them.
const MovieColumn = NamedTuple{(:label, :config),Tuple{String,Dict{Symbol,Any}}}
# One row of the grid: the cells across it, and what the caption under the whole strip says. A
# single-row grid captions nothing — there is no outer compose to hang a label on.
const MovieRow = NamedTuple{(:label, :columns),Tuple{String,Vector{MovieColumn}}}

# The config's whole base, as the Symbol-keyed Dict a column carries. Split out so both builders pin
# their own key onto the SAME starting point — a column differs from its config by one entry, never by
# which keys survived being copied.
_column_base(config)::Dict{Symbol,Any} = Dict{Symbol,Any}(Symbol(k) => v for (k, v) in pairs(config))

# The columns of a VERSION comparison: the authored config once per selected version, in the order the
# user put the chips in. `""` means the active version — what the config already meant on its own.
function _version_columns(config, value_names::AbstractVector)::Vector{MovieColumn}
    base = _column_base(config)
    MovieColumn[(; label  = (n = strip(String(vn)); isempty(n) ? "active" : n),
                   config = merge(base, Dict{Symbol,Any}(:valueName => strip(String(vn)))))
                for vn in value_names]
end

# The columns of a SEGMENTATION comparison: one label set per column, every column on the SAME image
# version. Pinning the version is what keeps the two dimensions independent — a mask row varies only
# the mask, so the row reads as one model's answer to one image.
#
# Cheap by construction: with the version fixed, no column after the first re-opens the image
# (`_version_is_open`), so the passes differ only by which mask is on screen — no re-sampled contrast,
# no reloaded pyramid.
function _segmentation_columns(config, label_value_names::AbstractVector,
                               value_name::AbstractString)::Vector{MovieColumn}
    base = _column_base(config)
    MovieColumn[(; label  = (n = strip(String(sn)); isempty(n) ? "none" : n),
                   config = merge(base, Dict{Symbol,Any}(
                       :valueName       => value_name,
                       :labelValueNames => String[strip(String(sn))])))
                for sn in label_value_names]
end

# The ONE grid builder every recorder calls. Versions across, masks down:
#
#   * 2+ of BOTH        → the cross-product. One row per mask; that row's cells are the versions.
#   * 2+ of one only    → a single row of that list, side by side — the plain comparison.
#   * neither           → one cell, which is an ordinary single recording.
#
# The degenerate cases are not special-cased anywhere below: a plain movie is a 1x1 grid, and a
# comparison is a 1xN one, so `_record_grid!` has exactly one shape to reason about.
function _compare_grid(config)::Vector{MovieRow}
    versions = _config_value_names(config)              # never empty ("" = the active version)
    masks    = _config_compare_segmentations(config)
    # Pin the pops' segmentation before a cell narrows `labelValueNames` to its own mask: unpinned, a
    # row's renderer would fall back to THAT row's mask while the title card (whole config) names the
    # first mask's pops. Same default the batch panel sends (`popValueName = labelValueNames[0]`).
    if length(masks) > 1 && isempty(_cfg_str(config, "popValueName", ""))
        config = merge(_column_base(config), Dict{Symbol,Any}(:popValueName => _config_pop_segmentation(config)))
    end
    if length(versions) > 1 && length(masks) > 1
        # A cell draws ONE mask on ONE version; the row is captioned with the mask, so the caption
        # under each cell can stay the version and read as a column header repeated per row.
        return MovieRow[(; label   = m,
                           columns = _version_columns(
                               merge(_column_base(config), Dict{Symbol,Any}(:labelValueNames => String[m])),
                               versions))
                        for m in masks]
    end
    length(masks) > 1 &&
        return MovieRow[(; label = "", columns = _segmentation_columns(config, masks, first(versions)))]
    MovieRow[(; label = "", columns = _version_columns(config, versions))]
end

# Fold ONE row of N cells into the squarest rectangle that holds them — the `grid` layout (4 → 2x2,
# 6 → 3x2, 5 → 3 then 2). Four movies side by side are four times as wide as they are tall, which is a
# strip nobody can read on a slide; wrapping them is a purely cosmetic rearrangement of cells that were
# going to be recorded anyway.
#
# Deliberately NOT a new compositor: it hands `_record_grid!` the same `Vector{MovieRow}` the
# cross-product builds, so the nested compose, the per-cell captions, the frame arithmetic, cancel and
# staging are the machinery that already exists. A short last row is centred on black by
# `movie_io._pad_to`, which is why a non-square count needs no special case.
#
# Only ever applied to a SINGLE row: with both lists comparing something, versions-across/masks-down
# already fixes both directions and there is nothing to rearrange. Two cells wrap to one row of two —
# which is the row layout — so small counts need no guard either.
# Mirrors `wrapShape` (frontend/src/utils/movieCompare.ts).
"""Tiles per row when `n` tiles wrap into a near-square grid — the compare grid's wrap and the ROI
contact sheet's (`roi_sheet_per_row`); `wrapShape` (utils/movieCompare.ts) is the frontend's twin."""
grid_columns(n::Integer)::Int = n <= 0 ? 0 : ceil(Int, sqrt(n))

function _wrap_grid(rows::Vector{MovieRow}, layout::AbstractString)::Vector{MovieRow}
    (layout != "grid" || length(rows) != 1) && return rows
    cols = rows[1].columns
    n    = length(cols)
    n <= 1 && return rows
    ncol = grid_columns(n)
    # No row label: the cells carry their own captions and a wrapped row means nothing on its own —
    # captioning it would put a blank band under every strip.
    MovieRow[(; label = "", columns = cols[i:min(i + ncol - 1, n)]) for i in 1:ncol:n]
end

# The versions a config records, in column order. `valueNames` is the comparison list; a config from
# before it existed (or one the user never touched) carries a single `valueName`, and "" — the active
# version — is a perfectly good single column. Never empty, so callers always have one column.
function _config_value_names(config)::Vector{String}
    raw = get(config, :valueNames, nothing)
    names = raw === nothing ? String[] : [String(v) for v in raw]
    isempty(names) ? [String(get(config, :valueName, ""))] : names
end

# The segmentations a config splits into columns. Authored once for a whole batch and must not vary
# per image — an image missing one of the sets would otherwise get a different number of columns
# than its neighbours.
function _config_compare_segmentations(config)::Vector{String}
    raw = get(config, :labelValueNames, nothing)
    raw === nothing && return String[]
    seen = Set{String}()
    String[v for v in (strip(String(x)) for x in raw)
           if !isempty(v) && !(v in seen) && (push!(seen, v); true)]
end

# D4: how the columns are contrasted. "reference" (the default) applies column 1's intensity mapping to
# the others, so a correction is judged on one ruler; "version" leaves each column with the saved napari
# settings of its own version. Anything else reads as the default rather than failing a whole batch.
_share_contrast(mode)::Bool = String(mode) != "version"

# Frames one T-sweep writes for `img` over `[t_start, t_end]` — 0 when the image has no usable T axis.
# Mirrors the bridge's own range arithmetic (`napari_utils.record_timelapse`): one frame per timepoint,
# both ends inclusive.
function _t_sweep_frames(img, t_start::Int, t_end)::Int
    n = something(meta_int(img.meta, "SizeT"), 0)
    n <= 1 && return 0
    t0 = max(0, t_start)
    t1 = t_end === nothing ? n - 1 : min(_to_int(t_end), n - 1)
    t1 <= t0 ? 0 : (t1 - t0 + 1)
end

# Frames a whole grid renders, so the passes and the composes drive ONE progress bar instead of
# restarting it per cell: a pass per CELL, plus a compose per row (only when a row has something to
# compose) and one more to stack the rows. An estimate made before anything runs — the bridge clamps it
# if a pass comes out longer.
#
# Note what this makes visible: a grid is rows x cols RENDERS. 2 versions x 2 masks is four full
# recordings, not two — which is why the UI states the pass count on the button before you commit.
function _grid_frame_total(n_rows::Int, n_cols::Int, per_pass::Int)::Int
    cells = n_rows * n_cols
    (cells <= 1 || per_pass <= 0) && return 0
    composes = (n_cols > 1 ? n_rows : 0) + (n_rows > 1 ? 1 : 0)
    (cells + composes) * per_pass
end
# …and the same count read off the ACTUAL grid, which is what `_record_grid!` uses. It mirrors the loop
# unit for unit — a pass per cell, a compose per row that has something to compose (a one-cell row IS
# its own strip), and a stack when there is more than one row. The rectangular form above assumes every
# row is the same width; this one cannot be wrong about a grid it was handed, and the two are asserted
# to agree on rectangular input.
function _grid_frame_total(rows::Vector{MovieRow}, per_pass::Int)::Int
    cells = sum(length(r.columns) for r in rows; init = 0)
    (cells <= 1 || per_pass <= 0) && return 0
    (cells + count(r -> length(r.columns) > 1, rows) + (length(rows) > 1 ? 1 : 0)) * per_pass
end
