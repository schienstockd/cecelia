# Figures — a still, a filmstrip or a z-strip of one region, rendered from the raw image in one
# standard look. docs/todo/FIGURES_PLAN.md.
#
# The renderer is `python/cecelia/writers/render_figure.py` (the viewer's own shader, via the shared
# still renderer). This file owns the half that needs the image model: a spec names WHAT to show
# (crop, frames, rows of channels, contrast); everything the image already knows — its store, channel
# names, pixel size, z step, frame interval — is filled in here from the image's own accessors, so a
# spec can't disagree with its image and nobody hard-codes a pixel size or an interval again.
#
# Registering the result with the Movies page is the API's job (`api/src/figures_api.jl`); from the
# REPL this renders to a directory and returns the paths.

"""
    figure_params(img, spec) -> Dict{String,Any}

The renderer's params for `spec` on `img`: the spec plus `zarrPath` (the spec's `valueName`, default the
active image version), `channelNames`, and — only when the image records them (`img_scale_axes`) —
`pixelSizeUm` / `zStepUm` / `zAniso` and `timeIncrementS`. Without a recorded XY scale there is no
scale bar; without a recorded interval, frames are labelled `t<n>`. Raises when the version doesn't exist.
"""
function figure_params(img::CciaImage, spec::AbstractDict)::Dict{String,Any}
    p = Dict{String,Any}(String(k) => v for (k, v) in spec)
    # the viewer look a figure was saved with is resolved into `lookOverlays` by the API
    # (`figure_look_overlays`, which needs the overlay authors) — the renderer never reads it
    delete!(p, "look")
    vn = get(p, "valueName", nothing)
    vn = (vn === nothing || vn == "") ? nothing : String(vn)
    zp = img_filepath(img, vn)
    zp === nothing && error("figure: image $(img.uid) has no image version $(repr(vn)) " *
                            "(has: $(join(sort!(collect(versioned_keys(img.filepath))), ", ")))")
    p["zarrPath"] = zp
    names = something(channel_names(img; value_name = vn), String[])
    haskey(p, "channelNames") || (p["channelNames"] = names)
    # A row's channel may be a NAME (what the user knows) or a 0-based index — `channel_indices` is the
    # one resolver, and it raises by name on a miss.
    p["rows"] = [_figure_row(r, names) for r in get(p, "rows", Any[])]
    # Explicit display ranges may be keyed by name too (the viewer's on-screen contrast is).
    disp = get(p, "display", nothing)
    if disp isa AbstractDict && get(disp, "ranges", nothing) isa AbstractDict
        d = Dict{String,Any}(String(k) => v for (k, v) in disp)
        d["ranges"] = Dict{String,Any}(string(only(channel_indices([_channel_key(k)], names;
                                                                   what = "figure display range"))) => v
                                       for (k, v) in d["ranges"])
        p["display"] = d
    end
    axes = img_scale_axes(img)
    sizes, step_min = img_physical_sizes(img)          # (z, y, x) µm; minutes per frame
    if :XY in axes
        p["pixelSizeUm"] = sizes[end]
        :Z in axes && (p["zStepUm"] = sizes[1]; p["zAniso"] = sizes[1] / sizes[end])
    else
        delete!(p, "scaleBarUm")
    end
    :T in axes && (p["timeIncrementS"] = step_min * 60)
    p["style"] = _effective_figure_style(img, get(p, "style", nothing))   # the project's, under the spec's
    p
end

function _figure_row(row::AbstractDict, names::Vector{String})::Dict{String,Any}
    r = Dict{String,Any}(String(k) => v for (k, v) in row)
    r["channels"] = map(get(r, "channels", Any[])) do ch
        c = Dict{String,Any}(String(k) => v for (k, v) in ch)
        c["c"] = only(channel_indices([c["c"]], names; what = "figure channel"))
        c
    end
    r
end
_figure_row(row, names) = row          # not a dict: left for the renderer's own validation to name

# A range key arrives as a JSON object key — always a string — so "2" is the index 2, not a name.
_channel_key(k) = (s = String(k); i = tryparse(Int, s); i === nothing ? s : i)

"""
    render_figure(img, spec; out_dir, task_dir = task_run_dir(img._dir), on_log = println) -> (; figure, spec, preview)

Render `spec` on `img` into `out_dir`: `figure.png` (the layout at the style's dpi), `preview.png` (≤ 1600 px
a side) and `figure.json` (the spec as rendered — measured display ranges included). `spec` holds only
what to show; see `render_figure.py` for its fields (`kind`, `center`, `sizePx`, `z`, `zHalf`, `frames` or
`t` + `planes`, `rows` (a channel's `c` is a name or a 0-based index), `display`, `interpolation`, `scaleBarUm`, `style`, `valueName`).

`look_overlays` draws a viewer look's mask, points, tracks and graph edges on every tile: the API's
`figure_look_overlays` resolves a spec's `look` into it through the movies' overlay authors (a figure
tile is the movie frame of that look). Without it a figure draws pixels only.

A bad spec fails with the renderer's message, which names the field.

```julia
render_figure(img, Dict("center" => [597, 361], "sizePx" => 90, "z" => 9, "zHalf" => 1,
                        "frames" => [50, 64, 80], "valueName" => "denoised",
                        "rows" => [Dict("channels" => [Dict("c" => "mem-TOM", "colour" => "#ff00ff", "name" => "tdTom")])],
                        "scaleBarUm" => 5); out_dir = "fig")
```
"""
function render_figure(img::CciaImage, spec::AbstractDict; out_dir::AbstractString,
                       task_dir::AbstractString = task_run_dir(img._dir), on_log::Function = println,
                       look_overlays::Union{Nothing,AbstractDict} = nothing)
    params = figure_params(img, spec)
    params["outDir"] = abspath(out_dir)
    look_overlays === nothing || (params["lookOverlays"] = look_overlays)
    mkpath(out_dir)
    errs = String[]
    log = line -> (startswith(line, "[ERROR]") && push!(errs, line); on_log(line))
    ok = run_py("writers/render_figure.py", params, task_dir; on_log = log)
    ok || error("figure: the renderer failed" * (isempty(errs) ? " — see the log" : ": " * join(errs, "; ")))
    (; figure = joinpath(params["outDir"], "figure.png"), spec = joinpath(params["outDir"], "figure.json"),
       preview = joinpath(params["outDir"], "preview.png"))
end

# ── Staleness (FIGURES_PLAN P4) ───────────────────────────────────────────────────────────────────
# A figure describes the data while the image version it was rendered from is the same store — and,
# when it draws a viewer look's overlays, while the segmentations they come from are the same (labels,
# cell table, populations). Recorded at render time; compared when the figure is listed.

# A segmentation as a figure's overlays read it: its labels version and store, its cell table and its
# population trees (`gating/{vn}[__type].json`, or a co-clustered sibling's when a cluster map is
# borrowed — `pop_tree_sidecar`) — `nothing` when the image has no such segmentation.
function _segmentation_stamp(img::CciaImage, vn::AbstractString)
    haskey(img.labels, String(vn)) || return nothing
    mt(p) = ispath(p) ? mtime(p) : nothing
    trees = unique(filter(!isnothing, [pop_tree_sidecar(img, String(vn); pop_type = t)
                                       for t in union(["flow"], keys(POP_TREE_SUFFIX))]))
    Dict{String,Any}("version" => resolve_version(img, :labels, String(vn)),
                     "labelsMtime" => mt(img_labels_path(img, String(vn))),
                     "propsMtime" => mt(img_label_props_path(img, String(vn))),
                     "popsMtime" => isempty(trees) ? nothing : maximum(mtime, trees))
end

# Why the segmentation stamped `was` no longer is what the figure drew, or `nothing`.
function _segmentation_stale(img::CciaImage, vn::AbstractString, was::AbstractDict)
    now = _segmentation_stamp(img, vn)
    now === nothing && return "segmentation $vn is gone"
    w(k) = get(was, k, nothing)
    newer(k) = (w(k) isa Real && now[k] isa Real && now[k] > w(k) + 1)
    now["version"] == something(w("version"), now["version"]) ||
        return "segmentation $vn is now $(now["version"]) (was $(w("version")))"
    (newer("labelsMtime") || newer("propsMtime")) && return "segmentation $vn was re-run since"
    (newer("popsMtime") || (w("popsMtime") === nothing && now["popsMtime"] !== nothing)) &&
        return "the populations on $vn changed since"
    nothing
end

"""
    figure_source(img, value_name = nothing) -> Dict

What a figure was rendered from: the image version's name (the active one when `nothing`), its
version (`vN`) and the store's mtime. A re-process replaces the store (staged writes rename a new
directory into place), so its mtime moves even when the version name does not. `segmentations` are the
ones its overlays draw from (`figure_look_segmentations` in the API), each stamped with its labels
version, label store / cell table mtimes and its population trees' newest mtime.
"""
function figure_source(img::CciaImage, value_name::Union{AbstractString,Nothing} = nothing;
                       spec_style = nothing, segmentations = String[])::Dict{String,Any}
    # the IMAGE version (`filepath`), not `resolve_value_name` — that resolves a segmentation
    vn = value_name === nothing ? String(versioned_active(img.filepath)) : String(value_name)
    zp = img_filepath(img, vn)
    segs = Dict{String,Any}()
    for s in segmentations
        st = _segmentation_stamp(img, s)
        st === nothing || (segs[String(s)] = st)
    end
    src = Dict{String,Any}("valueName" => vn, "version" => resolve_version(img, :filepath, vn),
                           "storeMtime" => (zp !== nothing && ispath(zp)) ? mtime(zp) : nothing,
                           # the style it was drawn in beyond the house defaults — a project style
                           # change then marks it out of date
                           "style" => _effective_figure_style(img, spec_style))
    isempty(segs) || (src["segmentations"] = segs)
    src
end

"""
    figure_stale_reason(img, source) -> Union{Nothing,String}

Why a figure rendered from `source` (`figure_source`) no longer shows the data, or `nothing`.
"""
function figure_stale_reason(img::CciaImage, source::AbstractDict; spec_style = nothing)::Union{Nothing,String}
    vn = String(get(source, "valueName", ""))
    zp = img_filepath(img, isempty(vn) ? nothing : vn)
    (zp === nothing || !ispath(zp)) && return "image version $(repr(vn)) is gone"
    now = figure_source(img, isempty(vn) ? nothing : vn)
    now["version"] == get(source, "version", now["version"]) ||
        return "image version $vn is now $(now["version"]) (was $(source["version"]))"
    was = get(source, "storeMtime", nothing)
    (was isa Real && now["storeMtime"] isa Real && now["storeMtime"] > was + 1) &&
        return "image version $vn was re-processed since"
    # recorded since figures followed the project style; absent (older figures) = nothing to compare
    if haskey(source, "style")
        drawn = Dict{String,Any}(String(k) => v for (k, v) in source["style"])
        drawn == _effective_figure_style(img, spec_style) || return "the project's figure style changed since"
    end
    segs = get(source, "segmentations", nothing)
    if segs isa AbstractDict
        for s in sort!(collect(String(string(k)) for k in keys(segs)))
            was = get(segs, s, get(segs, Symbol(s), nothing))
            was isa AbstractDict || continue
            why = _segmentation_stale(img, s, Dict{String,Any}(String(k) => v for (k, v) in was))
            why === nothing || return why
        end
    end
    nothing
end

# ── The project's figure style (FIGURES_PLAN Decision B) ──────────────────────────────────────────
# The house style lives in ONE file the renderer and the style editor also read; a project may override
# any of its keys in `{project}/settings/figureStyle.json`. A spec's own `style` wins over the project's.

const FIGURE_STYLE_FILE = normpath(joinpath(@__DIR__, "..", "..", "frontend", "src", "lib", "figureStyle.json"))

"""
    figure_style_schema() -> JSON3.Object

The house style file: `defaults`, numeric `limits` and string `choices` for every style key.
"""
figure_style_schema() = JSON3.read(read(FIGURE_STYLE_FILE, String))

_project_figure_style_path(project_dir::AbstractString) = joinpath(project_dir, "settings", "figureStyle.json")

"""
    project_figure_style(project_dir) -> Dict{String,Any}

The project's overrides of the house style (`{}` when it has none, or the file is unreadable).
"""
function project_figure_style(project_dir::AbstractString)::Dict{String,Any}
    f = _project_figure_style_path(project_dir)
    isfile(f) || return Dict{String,Any}()
    raw = try JSON3.read(read(f, String)) catch; nothing end
    raw isa AbstractDict || return Dict{String,Any}()
    first(clean_figure_style(raw))
end

"""
    clean_figure_style(raw) -> (style, errors)

`raw` reduced to the keys the house style has, each checked against its limit or choices: `style` holds
the valid ones, `errors` one line per rejected key naming what is allowed. `tileMm` may be `nothing`
(auto by frame count).
"""
function clean_figure_style(raw::AbstractDict)::Tuple{Dict{String,Any},Vector{String}}
    schema = figure_style_schema()
    out, errs = Dict{String,Any}(), String[]
    for (k, v) in raw
        key = String(k)
        if !haskey(schema[:defaults], Symbol(key))
            push!(errs, "$key: not a style setting"); continue
        end
        if haskey(schema[:choices], Symbol(key))
            opts = collect(String, schema[:choices][Symbol(key)])
            String(something(v, "")) in opts ? (out[key] = String(v)) :
                push!(errs, "$key: one of $(join(opts, ", "))")
        elseif key == "tileMm" && v === nothing
            out[key] = nothing
        elseif v isa Real
            lo, hi = schema[:limits][Symbol(key)]
            lo <= v <= hi ? (out[key] = v) : push!(errs, "$key: $(lo)–$(hi)")
        else
            push!(errs, "$key: a number")
        end
    end
    out, errs
end

"""
    set_project_figure_style!(project_dir, raw) -> Vector{String}

Replace the project's overrides with `raw` (`{}` = the house style) — only when every key is valid;
returns the errors otherwise, writing nothing.
"""
function set_project_figure_style!(project_dir::AbstractString, raw::AbstractDict)::Vector{String}
    style, errs = clean_figure_style(raw)
    isempty(errs) || return errs
    write_atomic(_project_figure_style_path(project_dir)) do io
        JSON3.write(io, style)
    end
    String[]
end

# The style a figure is drawn in, beyond the house defaults: the project's, then the spec's own.
_effective_figure_style(img::CciaImage, spec_style) =
    merge(project_figure_style(img_project_dir(img)),
          spec_style isa AbstractDict ? Dict{String,Any}(String(k) => v for (k, v) in spec_style) : Dict{String,Any}())
