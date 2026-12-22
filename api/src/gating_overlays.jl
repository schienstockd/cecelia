# ── Layers on a gating plot: a population from another image or segmentation ────────────────────
#
# A gate plot's LAYER is a population on another image and/or segmentation, drawn on the base plot's
# axes, in its transforms, with its gates on top (docs/POPULATION.md → *Overlays on a gating plot*).
# Two readers share the one read here: `/api/gating/plotdata` with `refImageUid` / `refValueName` (the
# Gate page's Overlay row) and `/api/gating/plot-image` with `overlays` (the MCP `gate_plot`).
#
# The base names its columns on ITS image (intensity columns by channel index); the layer reads the
# column with the same channel NAME on its own image and puts spatial columns into the base tree's unit
# (`plan_overlay_columns`, beside the copy's `plan_gating_copy`). A layer that can't be drawn answers
# 4xx with the reason — an empty layer then only ever means 0 cells.

# (x, y) of layer `pop` on `img`'s segmentation `vn_req`, read on the base plot's columns `x` / `y`
# (named on `ref`'s `rvn`, whose dots were read under pop type `rpt`) and transformed with the base's
# `xt` / `yt` — or an error tuple. The session's labels pin belongs to the base's own segmentation, so
# only a layer on that one honours it.
function _overlay_xy(img::CciaImage, vn_req::AbstractString, pop::AbstractString, pt_req::AbstractString,
                     ref::CciaImage, rvn::AbstractString, rpt::AbstractString, x, y, xt, yt;
                     labels_version = nothing, with_labels::Bool = false)
    (isempty(vn_req) || haskey(img.label_props, vn_req)) ||
        return _gerr(422, "no segmentation '$vn_req' on this image")
    vn = _resolve_vn(img, vn_req)
    pt = read_pop_type(img, vn, pop, pt_req)
    pin = (img.uid == ref.uid && vn == rvn) ? labels_version : nothing
    m = _live_map(img, vn, pt; labels_version = pin)
    (is_root(pop) || has_pop(m, pop)) || return _pop_not_found(m, pop)
    plan = plan_overlay_columns(ref, img; ref_value_name = rvn, ref_pop_type = rpt, value_name = vn, pop_type = pt,
                                cols = [x, y])
    plan.skip === nothing || return _gerr(422, plan.skip)
    lx, ly = plan.cols
    rd = _plot_cols_raw(img, vn, pt, with_labels ? [lx, ly, "label"] : [lx, ly], pop; labels_version = pin)
    xr, yr = _xy_pair(rd)
    # an empty read is 0 cells — or a column this table lacks, which the whole segmentation says
    if isempty(xr) && isempty(first(_xy_pair(_plot_cols_raw(img, vn, pt, [lx, ly], ROOT; labels_version = pin))))
        return _gerr(422, "No values for $lx / $ly on $vn — " * _missing_column_hint(img, vn, (lx, ly); labels_version = pin))
    end
    sc(v, s) = s == 1.0 ? v : v .* s
    (; xv = Float32.(transform_column(xt, sc(xr, plan.scale[1]))),
       yv = Float32.(transform_column(yt, sc(yr, plan.scale[2]))),
       labs = (with_labels && !isempty(xr)) ? rd[3] : Float64[], vn, pt, cols = (lx, ly))
end

# `GET /api/gating/plotdata` with `refImageUid` (+ `refValueName`, `refPopType`): the layer as
# [x, y(, label)] Float32s on the base plot's axes. The transforms are the base's: the client echoes the
# base's effective spec; a bare kind takes its parameters from the BASE's data, as its own axes did.
# `cap=<n>`: at most n cells, evenly strided (`_downsample`'s stride, `_downsample_keep`) — a pooled layer reads every image
# at the smallest one's count, so one big image doesn't drown the rest (decision 7).
function _overlay_plotdata(q::AbstractDict, img::CciaImage)
    ref, err = _gating_image(get(q, "projectUid", ""), get(q, "refImageUid", ""))
    err === nothing || return err
    isempty(get(q, "z", "")) || return _gerr(400, "z is not read for a layer (refImageUid): leave it out")
    x = get(q, "x", ""); y = get(q, "y", "")
    (isempty(x) || isempty(y)) && return _gerr(400, "x and y required")
    rvn = _resolve_vn(ref, get(q, "refValueName", ""))
    pin = _labels_version_pin(q)
    rpt = read_pop_type(ref, rvn, ROOT, get(q, "refPopType", get(q, "popType", "")))
    xt, yt = _auto_axes(q, ref, rvn, rpt, x, y, _axis_transform(q, "x"), _axis_transform(q, "y"); labels_version = pin)
    with_labels = get(q, "withLabels", "") == "1"
    r = _overlay_xy(img, get(q, "valueName", ""), get(q, "pop", ROOT), get(q, "popType", ""), ref, rvn, rpt,
                    x, y, xt, yt; labels_version = pin, with_labels)
    r isa Tuple && return r
    cap = something(tryparse(Int, get(q, "cap", "")), 0)
    keep = Cecelia._downsample_keep(length(r.xv), cap)   # the kept cells' indices
    n = length(keep)
    stride = with_labels ? 3 : 2
    buf = Vector{Float32}(undef, stride * n)
    @inbounds for (i, k) in enumerate(keep)
        buf[stride*(i-1) + 1] = r.xv[k]; buf[stride*(i-1) + 2] = r.yv[k]
        with_labels && (buf[stride*(i-1) + 3] = Float32(r.labs[k]))
    end
    200, collect(reinterpret(UInt8, buf))
end

# The `overlays` of a plot-image request: `[{imageUid?, valueName?, pop}]` as JSON text (an image or
# segmentation left out is the base's). → (specs, nothing) or (nothing, error tuple).
function _parse_overlays(q::AbstractDict, base_uid::AbstractString, base_vn::AbstractString)
    raw = get(q, "overlays", "")
    isempty(raw) && return (NamedTuple{(:imageUid, :valueName, :pop),NTuple{3,String}}[], nothing)
    parsed = try JSON3.read(raw) catch; nothing end
    parsed isa AbstractVector || return (nothing, _gerr(400, "overlays: a JSON list of {imageUid?, valueName?, pop}"))
    out = NamedTuple{(:imageUid, :valueName, :pop),NTuple{3,String}}[]
    for o in parsed
        (o isa AbstractDict && haskey(o, :pop)) || return (nothing, _gerr(400, "overlays: each needs a `pop`"))
        s(k, d) = (v = get(o, k, nothing); v === nothing || isempty(string(v)) ? String(d) : string(v))
        push!(out, (imageUid = s(:imageUid, base_uid), valueName = s(:valueName, base_vn), pop = s(:pop, ROOT)))
    end
    (out, nothing)
end

# Each overlay read on the base picture's axes, coloured from the population palette in order; one that
# can't be drawn is listed in `skipped` with the reason rather than failing the whole picture.
function _picture_layers(specs, project_uid::AbstractString, ref::CciaImage, rvn::AbstractString,
                         rpt::AbstractString, x, y, xt, yt; labels_version = nothing)
    layers = []; skipped = []
    for (i, s) in enumerate(specs)
        colour = POPULATION_PALETTE[mod1(i, length(POPULATION_PALETTE))]
        img, err = _gating_image(project_uid, s.imageUid)
        r = err === nothing ? _overlay_xy(img, s.valueName, s.pop, "", ref, rvn, rpt, x, y, xt, yt; labels_version) : err
        if r isa Tuple
            push!(skipped, (; s..., reason = String(JSON3.read(r[2]).error)))
        else
            push!(layers, (; s..., valueName = r.vn, colour, n = count(isfinite, r.xv), xv = r.xv, yv = r.yv))
        end
    end
    layers, skipped
end

# ── 1D: one channel's histograms, the base and each layer on one axis ─────────────────────────────
# The Julia twin of `frontend/src/plots/histGeometry.ts` (`histCounts`, `histogramView`), so the agent's
# picture and the Gate page scale alike: counts, or % of mode — each source divided by its own peak.

const _HIST_BINS = 128

# The one bin rule (`Cecelia._hist_counts` over `_bin_edges`) on the values INSIDE the view: the browser
# leaves the rest out (`histCounts`), where the canonical would pile them into the edge bins.
_view_hist_counts(v::AbstractVector, lo::Real, hi::Real, n::Int = _HIST_BINS)::Vector{Float64} =
    hi > lo ? Float64.(Cecelia._hist_counts([x for x in v if isfinite(x) && lo <= x <= hi], Cecelia._bin_edges(lo, hi, n))) :
              zeros(Float64, n)

"""
    _hist_view(base, layers, lo, hi; scale) -> (; series, ymax, yticks)

`base` and each layer's values (TRANSFORMED x) binned over [lo, hi]. `scale = "count"` leaves them as
counts; `"mode"` divides each by its own peak (×100), so layers from other images compare by shape on a
0–100 % axis (docs/todo/GATE_OVERLAYS_PLAN.md decision 6). `series[1]` is the base.
"""
function _hist_view(base::AbstractVector, layers::AbstractVector, lo::Real, hi::Real; scale::AbstractString = "count")
    counts = [_view_hist_counts(v, lo, hi) for v in (base, layers...)]
    if scale == "mode"
        counts = [(p = maximum(c; init = 0.0); p > 0 ? c .* (100 / p) : c) for c in counts]
        return (; series = counts, ymax = 108.0,
                  yticks = [Dict("pos" => v, "label" => "$(Int(v))%") for v in 0.0:25.0:100.0])
    end
    top = max(1.0, maximum(maximum(c; init = 0.0) for c in counts))
    step = max(1.0, Cecelia._nice_step(top / 5 * (1 - 1e-9)))
    (; series = counts, ymax = top * 1.08,
       yticks = [Dict("pos" => v, "label" => string(Int(v))) for v in 0.0:step:top])
end
