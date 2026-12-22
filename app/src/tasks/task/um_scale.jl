# ── µm params: the image-scale factor and the scaled default ─────────────────────────────────────
#
# A `unit` param's spec range AND default were tuned on intravital 2P data (~0.3 µm/px, cells ~10 µm).
# The form scales the slider by a factor from the selected images' pixel size (`frontend/src/tasks/
# umRange.ts`), and the default with it. A run that leaves the param out — a REPL / MCP / chain call,
# which never went through the form — gets the same scaled default here, from the image it runs on
# (`resolve_run_params` → `_apply_spec_defaults`). A value the caller set is never touched.
#
# This file is the Julia twin of `autoUmScale` / `scaledDefault` in umRange.ts; both are pinned to the
# same cases in `app/test/fixtures/um_scaled_defaults.json`. docs/MODULES.md → *Length params (`unit`)*.

"""µm/px the µm defaults and ranges were tuned at — `UM_REFERENCE_PX` in umRange.ts."""
const UM_REFERENCE_PX = 0.3
"""The factors on offer — `UM_SCALES` in umRange.ts."""
const UM_SCALES = (5.0, 2.0, 1.0, 0.5, 0.2, 0.1, 0.05, 0.02, 0.01)

"""
    img_pixel_size_um(img) -> Union{Float64,Nothing}

The image's calibrated X pixel size in µm (`img_physical_sizes`, unit-converted), or `nothing` when
it is uncalibrated (`img_is_calibrated`) — the server read of the form's `calibratedPixelSizesUm`.
"""
img_pixel_size_um(img::CciaImage)::Union{Float64,Nothing} =
    img_is_calibrated(img) ? img_physical_sizes(img)[1][3] : nothing

"""
    um_auto_scale(px_or_img_or_imgs) -> Float64

The µm factor a pixel size earns: 1 at or above `UM_REFERENCE_PX` (or uncalibrated), else the
`UM_SCALES` entry nearest `px / UM_REFERENCE_PX` in log distance. For several images, the finest
calibrated one — as the form picks it.
"""
function um_auto_scale(px::Union{Real,Nothing})::Float64
    (px === nothing || !(px > 0) || px >= UM_REFERENCE_PX) && return 1.0
    want = log10(px / UM_REFERENCE_PX)
    best = 1.0
    for s in UM_SCALES
        s > 1 && continue
        abs(log10(s) - want) < abs(log10(best) - want) && (best = s)
    end
    best
end
um_auto_scale(img::CciaImage) = um_auto_scale(img_pixel_size_um(img))
function um_auto_scale(imgs::AbstractVector)
    sizes = Float64[s for s in (img_pixel_size_um(i) for i in imgs if i isa CciaImage) if s !== nothing]
    um_auto_scale(isempty(sizes) ? nothing : minimum(sizes))
end
um_auto_scale(::Any) = 1.0

# niceStep (frontend/src/utils/niceStep.ts): 1, 2 or 5 × 10^k at or above x.
function _nice_step(x::Real)::Float64
    (x > 0 && isfinite(x)) || return 1.0
    p = 10.0^floor(log10(x)); f = x / p
    (f <= 1 ? 1 : f <= 2 ? 2 : f <= 5 ? 5 : 10) * p
end

# `onStep` in umRange.ts: snap to a multiple of `step`, rounded as JS's `toFixed` would.
function _on_step(x::Real, step::Real)::Float64
    decimals = max(0, -floor(Int, log10(step)) + 1)
    round(round(x / step, RoundNearestTiesUp) * step; digits = decimals)
end

function _scaled_step(p::AbstractDict, k::Real)::Float64
    is_int = string(get(p, "type", "")) == "int"
    base = Float64(something(get(p, "step", nothing), is_int ? 1 : 0.01))
    step = round(_nice_step(round(base * k; sigdigits = 9)); sigdigits = 6)
    is_int ? max(1.0, round(step, RoundNearestTiesUp)) : step
end

"""
    _scaled_default(p, v, scale) -> Any

`v` (a spec default for param spec `p`) at the µm factor `scale` — `scaledDefault` in umRange.ts:
× scale (× scale² for `um2`), on the scaled step, never rounded to 0 from a positive value, inside
`hardMin`/`hardMax`. A param without a `unit`, a non-number, or scale 1 → `v` unchanged.
"""
function _scaled_default(p::AbstractDict, v, scale::Real)
    (_is_length_param(p) && string(get(p, "type", "")) in ("int", "float")) || return v
    (v isa Real && !(v isa Bool) && isfinite(v) && scale != 1 && scale > 0) || return v
    k = string(get(p, "unit", "")) == "um2" ? scale * scale : scale
    is_int = string(get(p, "type", "")) == "int"
    step = _scaled_step(p, k)
    raw = v * k
    out = is_int ? round(raw, RoundNearestTiesUp) : _on_step(raw, step)
    (raw > 0 && out <= 0) && (out = is_int ? 1.0 : step)
    out = Float64(_clamp_to_range(out, p))
    is_int ? Int(out) : out
end

# A spec default at `scale`, a `group`'s too: its default entries carry sub-param values, whose µm
# ones scale like a leaf's (cellpose's `models` default holds `cellDiameter`).
function _scaled_spec_default(p::AbstractDict, v, scale::Real)
    scale == 1 && return v
    string(get(p, "type", "")) == "group" || return _scaled_default(p, v, scale)
    v isa AbstractDict || return v
    leaves = Dict{String,Any}()
    for sp in something(get(p, "params", nothing), Any[])
        sp isa AbstractDict || continue
        for leaf in (string(get(sp, "type", "")) == "section" ? something(get(sp, "params", nothing), Any[]) : (sp,))
            leaf isa AbstractDict && (leaves[string(get(leaf, "key", ""))] = leaf)
        end
    end
    Dict{String,Any}(string(ek) => (e isa AbstractDict ?
        Dict{String,Any}(string(k) => (haskey(leaves, string(k)) ? _scaled_default(leaves[string(k)], x, scale) : x)
                         for (k, x) in e) : e)
        for (ek, e) in v)
end

# Does this param's default depend on the image — a `unit` param, or a group holding one?
function _scales_with_image(p::AbstractDict)::Bool
    _is_length_param(p) && return true
    string(get(p, "type", "")) == "group" || return false
    any(sp -> sp isa AbstractDict && (_is_length_param(sp) ||
              any(l -> l isa AbstractDict && _is_length_param(l), something(get(sp, "params", nothing), Any[]))),
        something(get(p, "params", nothing), Any[]))
end

# What a NEW entry at `pos` (0-based) of a repeatable group starts with — the rule of the form's
# `newEntryDefaults` (frontend/src/tasks/paramValues.ts): child defaults, the group default for the
# first entry, `entryDefaults[min(pos, end)]` for later ones.
function _hp_entry_defaults(g, pos::Int)::Dict{String,Any}
    d = Dict{String,Any}(g.child)
    seed = if pos == 0
        g.first isa AbstractDict && !isempty(g.first) ? first(values(g.first)) : nothing
    elseif g.table isa AbstractVector && !isempty(g.table)
        g.table[min(pos, length(g.table) - 1) + 1]
    else
        nothing
    end
    seed isa AbstractDict && for (k, v) in seed
        haskey(d, string(k)) && (d[string(k)] = v)
    end
    d
end

# A group value with each entry's MISSING sub-params filled from what a new entry under that KEY
# starts with (`_hp_entry_defaults` at position = key — the form's `newEntryDefaults`: the spec's
# default entry for "0", an `entryDefaults` seed for later ones, else the sub-param's own default).
# A µm one at `scale` (`_scaled_default`); `scale = nothing` (no image in hand) leaves µm ones out.
# Every other one as the spec states it, so a handler never meets a key it must invent a value for —
# `cellpose_utils` / `coastal_utils` read entry keys without fallbacks. A renamed sub-param stored
# under a `formerKeys` spelling takes that value. `only(leaf)` narrows which sub-params are filled
# (a legacy chain node: the µm ones, `legacy_um_params`).
# Keyed, not by run order: the chain editor leaves out exactly the values equal to that start
# (`withoutEntryUmDefaults`, also by key), so what it dropped is what comes back, scaled to the
# image, whatever order the passes run in. The same object when nothing was missing.
function _fill_entry_defaults(p::AbstractDict, grp::AbstractDict, scale::Union{Real,Nothing};
                              only::Function = _ -> true)
    leaves = Dict{String,Any}()
    for sp in something(get(p, "params", nothing), Any[])
        sp isa AbstractDict || continue
        for l in (string(get(sp, "type", "")) == "section" ? something(get(sp, "params", nothing), Any[]) : (sp,))
            l isa AbstractDict && haskey(l, "default") && !isempty(string(get(l, "key", ""))) &&
                only(l) && !(scale === nothing && _is_length_param(l)) && (leaves[string(l["key"])] = l)
        end
    end
    isempty(leaves) && return grp
    g = (; child = Dict{String,Any}(k => l["default"] for (k, l) in leaves),
           first = get(p, "default", nothing), table = get(p, "entryDefaults", nothing))
    out = nothing
    for (ek, e) in grp
        e isa AbstractDict || continue
        miss = [k for k in keys(leaves) if !haskey(e, k)]
        isempty(miss) && continue
        start = _hp_entry_defaults(g, max(0, something(tryparse(Int, string(ek)), 0)))
        ne = Dict{String,Any}(string(k) => v for (k, v) in e)
        for k in miss
            l = leaves[k]
            former = _stored_key(k, get(l, "formerKeys", nothing), ne)
            ne[k] = former !== nothing ? ne[former] :
                    _spec_value(_scaled_default(l, _spec_value(start[k]), something(scale, 1.0)))
        end
        out === nothing && (out = Dict{String,Any}(string(k) => v for (k, v) in grp))
        out[string(ek)] = ne
    end
    something(out, grp)
end

"""
    _apply_group_entry_defaults(task, params; um_scale, only) -> Dict

Fill every stored group entry's missing sub-params from the spec (`_fill_entry_defaults`), the µm
ones at `um_scale`. Runs BEFORE `_apply_group_order`, which renumbers entries into run order: the
fill is by the key the entry was stored under. `um_scale = nothing` (no image in hand) leaves the µm
ones out. Never mutates `params`.
"""
function _apply_group_entry_defaults(task::CciaTask, params::Dict{String,Any};
                                     um_scale::Union{Real,Nothing} = 1.0,
                                     only::Function = _ -> true)::Dict{String,Any}
    spec = _task_spec(task)
    isnothing(spec) && return params
    out = params
    for p in something(get(spec, "params", nothing), Any[])
        p isa AbstractDict && string(get(p, "type", "")) == "group" || continue
        key = string(get(p, "key", ""))
        grp = get(out, key, nothing)
        grp isa AbstractDict || continue
        filled = _fill_entry_defaults(p, grp, um_scale; only)
        filled === grp && continue
        out === params && (out = copy(params))
        out[key] = filled
    end
    out
end

"""
    scale_spec_defaults!(spec, scale) -> Bool

A served task spec (`/api/tasks/definitions`) with its µm defaults at `scale`, as the form fills them
for the images in hand: every param's `default` through `_scaled_spec_default` (a group's default
entries too), a group's `entryDefaults` seeds likewise, at any depth of section / group. Mutates `spec`;
a param dict reached twice (a composite's merged params are its steps' own objects) is scaled once.
Returns whether the spec holds a `unit` param at all — the caller's cue to say what scale it shows.
"""
function scale_spec_defaults!(spec::AbstractDict, scale::Real; seen::Base.IdSet{Any} = Base.IdSet{Any}())::Bool
    found = false
    walk(ps) = for p in something(ps, Any[])
        p isa AbstractDict || continue
        _is_length_param(p) && (found = true)
        if !(p in seen)
            push!(seen, p)
            get(p, "framesDefault", nothing) === nothing || get(p, "framesKey", nothing) === nothing ||
                (p["framesDefault"] = _scaled_default(_old_frames_spec(p), p["framesDefault"], scale))
            haskey(p, "default") && (p["default"] = _scaled_spec_default(p, p["default"], scale))
            tbl = get(p, "entryDefaults", nothing)
            tbl isa AbstractVector && (p["entryDefaults"] = Any[e isa AbstractDict ?
                only(values(_scaled_spec_default(p, Dict{String,Any}("0" => e), scale))) : e for e in tbl])
        end
        walk(get(p, "params", nothing))
    end
    walk(get(spec, "params", nothing))
    found
end

"""
    legacy_um_params(task, params) -> Dict

A chain node's stored `params` with every µm value it left out filled at ×1 — the spec default, as a
run filled it before µm defaults scaled with the image. For a chain saved before then (no
`umScaled` stamp, `chain_template_from_raw`): it stored some µm values at their ×1 default (the
whiteboard stored every top-level default) and left others out (section and Advanced params), so
scaling only the omitted ones would pair a ×1 search radius with a SIM-scaled distance threshold.
Filled ×1, the chain runs exactly as it did. Same shape as stored (sections stay nested — a filled key
goes top level only when no section holds it); a composite fills its steps' µm params. Never mutates.
"""
function legacy_um_params(task::CciaTask, params::AbstractDict)::Dict{String,Any}
    p = _apply_group_entry_defaults(task, Dict{String,Any}(String(k) => v for (k, v) in params);
                                    um_scale = 1.0, only = _is_length_param)
    flat = _flatten_sections(task, p)
    filled = _apply_spec_defaults(task, flat; um_scale = 1.0, only = _scales_with_image)
    # …and an old µm default the node ran with (`OLD_DEFAULT`) is ×1 too
    added = [k for k in keys(filled) if !haskey(flat, k) || (flat[k] == OLD_DEFAULT && filled[k] != OLD_DEFAULT)]
    isempty(added) && return p
    p = copy(p)
    for k in added
        p[k] = filled[k]
    end
    p
end
