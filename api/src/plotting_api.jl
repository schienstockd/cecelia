# ── Plotting API ─────────────────────────────────────────────────────────────────
#
# HTTP routes for the analysis-plot canvas (docs/UI.md). Thin wrappers (docs/ARCHITECTURE.md
# layer boundary): the aggregation is the PACKAGE function `plot_summary_data` (pop_df → bins /
# frequency counts); these handlers only parse the request, delegate, and serialise. Plot specs
# are PACKAGE JSON under app/src/plotDefinitions, served like task specs (Vue keeps no copy).
# Reuses `_gating_image` / `_resolve_vn` / `_gerr` from gating_api.jl (same include scope).

# JSON has no NaN/Inf literal, so JSON3.write throws on them. Aggregates legitimately produce
# non-finite values (mean of an empty/all-NaN group, sd/sem/ci95 when n<2, a measure like
# `aspect_ratio` = minor/major that's NaN when major=0). Recursively map every non-finite float to
# `nothing` (→ JSON null) so the client just sees a gap instead of the whole request 500-ing.
_json_safe(x::AbstractDict) = Dict{String,Any}(string(k) => _json_safe(v) for (k, v) in x)
_json_safe(x::AbstractVector) = Any[_json_safe(v) for v in x]
_json_safe(x::AbstractFloat) = isfinite(x) ? x : nothing
# NamedTuples are how most handlers shape a response, and without this method one passes through
# untouched — so "recursively" was only true for the Dict-shaped half of the routes, and any handler
# that returned a NamedTuple carrying a NaN still 500-ed. Rebuilt as a NamedTuple, not a Dict, so the
# response key ORDER survives.
_json_safe(x::NamedTuple) = NamedTuple{keys(x)}(map(_json_safe, values(x)))
_json_safe(x) = x

# Fold a completed stats compute into the day's `[Cecelia]` digest via `record_stats_event!`
# (docs/ai-assist/LAB-LOG.md). Best-effort: a lab-log failure never disrupts the plot response. The
# in-file sig-dedup means re-fetches of the same comparison during a session fold into ONE bullet —
# so this call is safe to fire on every stats-bearing response.
function _record_stats_event(project_uid::AbstractString, result::AbstractDict)
    haskey(result, "comparisons") || return
    cmp = result["comparisons"]
    cmp isa AbstractDict || return
    groups = get(cmp, :groups, get(cmp, "groups", String[]))
    isempty(groups) && return
    p   = try Float64(get(cmp, :p_value, get(cmp, "p_value", NaN))) catch; NaN end
    isfinite(p) || return
    test = String(get(cmp, :test, get(cmp, "test", "")))
    note = String(get(cmp, :method_note, get(cmp, "method_note", "")))
    sig  = String(get(cmp, :significance, get(cmp, "significance", "")))
    chart = String(get(result, "chartType", ""))
    measure = String(get(result, "measure", ""))
    grp_labels = String[String(g) for g in groups]
    method = isempty(note) ? test : note
    pfmt = p < 0.001 ? "p < 0.001" : "p = " * replace(string(round(p; sigdigits = 3)), r"0+$" => "")
    line = "Stats: $method on $measure ($(join(grp_labels, ", "))): $pfmt $sig" |> strip
    key  = string(chart, "|", measure, "|", test, "|", join(grp_labels, ","), "|", round(p; sigdigits = 4))
    proj = try load_project(String(project_uid)) catch; nothing end
    proj === nothing && return
    try record_stats_event!(proj, key, line) catch e
        @warn "record_stats_event! failed" exception=e
    end
end

# ── GET /api/plots/definitions[?module=X] — the plot-type registry ────────────────
#
# Flat list of plot specs. A spec declares where it belongs in one of two ways:
#   • `module: "phenotype"`            — a single page (most specs).
#   • `modules: {page => [popType…]}`  — SEVERAL pages, each offering its own subset of the spec's
#     `dataSource.popTypes`. This is how ONE "Population summary" spec replaced five near-identical
#     per-popType copies while each page still curates the population families it shows: Phenotype
#     offers gated + cell clusters, Behaviour tracked + track clusters, Spatial regions.
#
# The narrowing happens HERE, server-side: a page is served the spec with `dataSource.popTypes` already
# cut to that page's allow-list, so the frontend just renders a picker over whatever it was given and
# needs no per-page knowledge. The universal Analysis board (no `module` query) gets the full list.
# See docs/PLOTS.md → *Which page a plot belongs to*.
function _narrow_spec_poptypes(spec::AbstractDict, want::AbstractString)
    isempty(want) && return spec
    _, allow = spec_on_page(spec, want)
    allow === nothing && return spec
    keep = Set(allow)
    ds = get(spec, "dataSource", nothing)
    ds isa AbstractDict || return spec
    pts = get(ds, "popTypes", nothing)
    pts isa AbstractVector || return spec
    out  = Dict{String,Any}(String(k) => v for (k, v) in spec)
    outds = Dict{String,Any}(String(k) => v for (k, v) in ds)
    # preserve the spec's own ordering (it decides the default = first offered), not the allow-list's
    outds["popTypes"] = [p for p in pts if String(get(p, "popType", "")) in keep]
    out["dataSource"] = outds
    out
end

function api_plot_definitions(req::HTTP.Request)
    q    = HTTP.queryparams(HTTP.URI(req.target))
    want = get(q, "module", "")
    specs = Any[]
    # `plot_specs()` (app/src/analysis_board_spec.jl) is the ONE reader of the registry, so the board
    # expander validates against exactly the specs this route serves. Narrowing stays here — it is a
    # per-request view, not a property of the registry.
    for spec in plot_specs()
        (isempty(want) || spec_on_page(spec, want)[1]) && push!(specs, _narrow_spec_poptypes(spec, want))
    end
    200, JSON3.write(specs)
end

# ── GET /api/plots/populations — populations available across selected images/segmentations ──
# Query: projectUid, popType (default "live"), an OPTIONAL valueName, and an image selector (one of):
#   - setUid [+ imageUids? comma-sep subset]  → the set's images (optionally narrowed), OR
#   - imageUid                                → a single image.
# Returns the UNION of populations across the selected images, grouped by segmentation:
#   [{ valueName, populations: [{ path, name, colour }] }]
# This is the read-only series picker for the summary canvas — it lets the user overlay populations
# from several images AND several segmentations on one plot (docs/UI.md). Dedup by path per
# segmentation (first image wins colour/name); segmentations in first-appearance order.
#
# `valueName` narrows to ONE segmentation. Absent = every one on the image, which is what the summary
# canvas and the cross-segmentation task pickers want; the gating/track canvas is pinned to the
# segmentation its toolbar selects and asks for that one. It is a narrowing of the SOURCE, not a filter
# on the answer, because the answer is not free: deciding which `_tracked` rows are real evaluates each
# tracked segmentation's gates (`tracked_pop_parents`), so filtering afterwards would pay for every
# segmentation on the image to show one.
function api_plot_populations(req::HTTP.Request)
    q    = HTTP.queryparams(HTTP.URI(req.target))
    proj = get(q, "projectUid", "")
    set_uid = get(q, "setUid", "")
    pop_type = get(q, "popType", "live")
    granularity = get(q, "granularity", "")
    scope = get(q, "popScope", "")
    want_vn = get(q, "valueName", "")
    isempty(proj) && return _gerr(400, "projectUid required")
    imgs = CciaImage[]
    if !isempty(set_uid)
        obj = try; init_object(proj, set_uid); catch e; return _gerr(400, sprint(showerror, e)); end
        obj isa CciaSet || return _gerr(400, "setUid is not a set: $set_uid")
        want_raw = get(q, "imageUids", "")
        want = isempty(want_raw) ? Set(string.(obj.image_uids)) :
               Set(string.(split(want_raw, ","; keepempty = false)))
        imgs = [im for (im, uid) in zip(obj._images, obj.image_uids) if string(uid) in want]
        isempty(imgs) && return _gerr(400, "no matching images in set $set_uid")
    else
        img, err = _gating_image(proj, get(q, "imageUid", ""))
        err === nothing || return err
        imgs = CciaImage[img]
    end

    # All the picker logic (scope/pop_type selection, cross-image/cross-pop_type union + dedup,
    # derived-pop injection, cell-vs-track filtering, pop_type tagging) lives in the PACKAGE
    # (Revise-tracked, tested) — this route just resolves the images and shapes the result as JSON.
    # The one place `valueName` acts: the enumerator's source list. An unknown name simply yields
    # nothing for that image rather than a 400 — a segmentation can legitimately be absent from some
    # images of a set, and the picker's answer for those is "no populations", not an error.
    # The source list is `pop_value_names` over the pop types this request loads: a skeleton (`SHG`)
    # with a branch table but no cell table is a segmentation only for the branch pop type.
    accepts_raw = get(q, "accepts", "")
    req_pts = !isempty(accepts_raw) ?
        Cecelia._accept_pop_types(Cecelia._normalise_accepts(split(accepts_raw, ","; keepempty = false))) :
        isempty(scope) ? plot_pop_types(pop_type, granularity) : String[]
    names_for = img -> (ks = pop_value_names(img, req_pts);
                        isempty(want_vn) ? ks : [v for v in ks if String(v) == want_vn])
    has_cells = v -> any(im -> haskey(im.label_props, v), imgs)
    load_map = (img, vn, pt) -> load_pop_tree(img; value_name = vn, pop_type = pt)
    # A derived `/_tracked` is offered only where it is INFORMATIVE: the segmentation is tracked, that
    # population holds tracks, and no sub-population holds exactly the same ones (then the deeper pop
    # is the one that was tracked and this row is a copy of it). `tracked_pop_parents` answers for a
    # whole segmentation at once, so it is computed once per (image, value_name) and reused for every
    # candidate path; a population is offered when ANY selected image has it, like the rest of the union.
    tp_cache = Dict{Tuple{String,String},Set{String}}()
    tracked_parents = (im, vn) -> get!(tp_cache, (String(im.uid), String(vn))) do
        (vn in String.(versioned_keys(im.label_props))) ?
            tracked_pop_parents(im; value_name = vn) : Set{String}()
    end
    tracked_ok = (vn, _pt, parent, dpath) -> dpath != "/_tracked" ? true :
        any(im -> parent in tracked_parents(im, vn), imgs)
    # `accepts` (comma-sep pop_type allow-list, Decision 14) is the module-function picker: the exact
    # pop_types a task's popSelection declares (supersedes `popScope`, which stays as a shim). Then
    # `popScope` (cells|tracks). Absent both → legacy summary-canvas path (raw popType + granularity).
    groups = try
        if !isempty(accepts_raw)
            population_accept_groups(imgs, names_for, load_map,
                                     split(accepts_raw, ","; keepempty = false);
                                     derived_ok = tracked_ok, has_cells = has_cells)
        elseif !isempty(scope)
            include_clusters = get(q, "includeClusters", "true") != "false"
            population_scope_groups(imgs, names_for, load_map, scope;
                                    include_clusters = include_clusters, derived_ok = tracked_ok)
        else
            # A track-granularity plot reads `live` per track: an untracked segmentation has no live
            # pops there (the board validator applies the same rule — `board_spec_populations`). At
            # cell granularity `live` is the cell-gate token and keeps the untracked gates.
            plot_load = granularity == "track" ? live_where_tracked(load_map) : load_map
            plot_population_groups(imgs, names_for, plot_load,
                                   plot_pop_types(pop_type, granularity); derived_ok = tracked_ok)
        end
    catch e
        return _gerr(400, sprint(showerror, e))
    end
    # `granularity`/`category` are derived here from (popType, path) — the single canonical derivation
    # (`is_track_pop`/`pop_category`) — so every path (accepts / popScope / legacy) emits them uniformly.
    result = [Dict("valueName" => g.value_name,
                   "populations" => [Dict("path" => p.path, "name" => p.name,
                                          "colour" => p.colour, "popType" => string(p.pop_type),
                                          "uid" => p.uid, "run" => get(p, :run, ""), "runAt" => get(p, :run_at, ""),
                                          "granularity" => pop_granularity(p.pop_type, p.path),
                                          "category" => pop_category(p.pop_type, p.path))
                                     for p in g.populations])
              for g in groups]
    200, JSON3.write(result)
end

# ── GET /api/plots/attrs — image-attribute names available across a set ────────────
# Query: projectUid, setUid [+ imageUids? comma-sep subset]. Returns the attribute names present on
# the set's images plus their distinct values: `{ attrs: [{name, values:[…]}] }`. Powers the
# "compare by attribute" scope picker on the summary canvas (group images by e.g. Treatment).
function api_plot_attrs(req::HTTP.Request)
    q    = HTTP.queryparams(HTTP.URI(req.target))
    proj = get(q, "projectUid", "")
    set_uid = get(q, "setUid", "")
    isempty(proj) && return _gerr(400, "projectUid required")
    isempty(set_uid) && return 200, JSON3.write(Dict("attrs" => []))   # single image → no cross-image attrs
    obj = try; init_object(proj, set_uid); catch e; return _gerr(400, sprint(showerror, e)); end
    obj isa CciaSet || return _gerr(400, "setUid is not a set: $set_uid")
    want_raw = get(q, "imageUids", "")
    want = isempty(want_raw) ? Set(string.(obj.image_uids)) :
           Set(string.(split(want_raw, ","; keepempty = false)))
    # one tabulation of img.attr for the whole app (Cecelia.attr_value_counts) — the LabArchives
    # cohort-gap check reads the same levels, and they must not come out two different ways.
    picked = [im for (im, uid) in zip(obj._images, obj.image_uids) if string(uid) in want]
    200, JSON3.write(Dict("attrs" => [Dict("name" => n, "values" => String[v for (v, _) in vals])
                                      for (n, vals) in attr_value_counts(picked)]))
end

# The images a plot request covers, as `(image, uid)`: a set's (narrowed to `imageUids`, in set order), or
# the one image. Returns `(pairs, error response or nothing)`.
function _plot_image_pairs(body, proj, set_uid::AbstractString)
    if isempty(set_uid)
        img, err = _gating_image(proj, string(get(body, "imageUid", "")))
        return err === nothing ? ([(img, img.uid)], nothing) : (nothing, err)
    end
    obj = init_object(proj, set_uid)
    obj isa CciaSet || return nothing, _gerr(400, "setUid is not a set: $set_uid")
    want = Set(string.(get(body, "imageUids", obj.image_uids)))
    pairs = [(im, uid) for (im, uid) in zip(obj._images, obj.image_uids) if uid in want]
    isempty(pairs) ? (nothing, _gerr(400, "no matching images")) : (pairs, nothing)
end

# "Measure along the edge" (chartType "edge", app/src/plotting/edge_profile.jl): the picked populations'
# measure binned by signed distance to a regionEdge run. Body adds `suffix` (the run), `bandWidth` (µm),
# `maxDist` (µm per side, optional) and `edgeWeight` ("track" | "cell").
function _api_edge_profile(body, proj, pop_type, targets, measure, scope, group_attrs, group_order)
    targets === nothing && return _gerr(400, "series required (select populations to plot)")
    measure === nothing && return _gerr(400, "measure required")
    bw = get(body, "bandWidth", 10.0); md = get(body, "maxDist", nothing)
    w = string(get(body, "edgeWeight", "track"))
    w in ("track", "cell") || return _gerr(400, "edgeWeight must be track or cell")
    try
        set_uid = string(get(body, "setUid", ""))
        pairs, err = _plot_image_pairs(body, proj, set_uid)
        err === nothing || return err
        attr_map = isempty(set_uid) || isempty(group_attrs) ? nothing :
                   image_attr_groups(first.(pairs), last.(pairs), group_attrs)
        result = edge_profile_data(first.(pairs), last.(pairs), pop_type, targets;
                                   edge = string(something(get(body, "suffix", ""), "")), measure = measure,
                                   band_width = bw isa Real ? Float64(bw) : NaN,
                                   max_dist = (md === nothing || md == 0) ? nothing : (md isa Real ? Float64(md) : NaN),
                                   weighting = Symbol(w), scope = isempty(set_uid) ? :summarised : scope,
                                   attr_map = attr_map, attr_order = group_order)
        return 200, JSON3.write(_json_safe(result))
    catch e
        return _gerr(400, sprint(showerror, e))
    end
end

# How long bouts last, as survival curves (app/src/plotting/bout_duration.jl). `statUnit` image / replicate
# draws one curve per unit; a single image has one unit, so its bouts are pooled. `boutPer` "partner" counts a
# contact once per target track touched.
function _api_bout_duration(body, proj, pop_type, targets, measure, scope, stat_unit, replicate_attrs, group_attrs, group_order)
    targets === nothing && return _gerr(400, "series required (select populations to plot)")
    measure === nothing && return _gerr(400, "measure required")
    try
        set_uid = string(get(body, "setUid", ""))
        pairs, err = _plot_image_pairs(body, proj, set_uid)
        err === nothing || return err
        imgs, uids = first.(pairs), last.(pairs); cross = !isempty(set_uid)
        result = bout_duration_data(imgs, uids, pop_type, targets; measure = measure,
                                    per = Symbol(something(get(body, "boutPer", nothing), "contact")),
                                    scope = cross ? scope : :summarised,
                                    stat_unit = cross && stat_unit != :individual ? :image : :individual,
                                    unit_map = cross && stat_unit == :replicate ? design_replicates(imgs, uids, replicate_attrs) : nothing,
                                    attr_map = cross && !isempty(group_attrs) ? image_attr_groups(imgs, uids, group_attrs) : nothing,
                                    attr_order = group_order)
        return 200, JSON3.write(_json_safe(result))
    catch e
        return _gerr(400, sprint(showerror, e))
    end
end

# A measure before, during and after a contact (app/src/plotting/contact_events.jl). Body adds `contactEvents`:
# `{flag, around (min), view ("before" | "during" | "after" | "phases"), readout ("value" | "difference")}`. A dot is
# an image or replicate across images and a track on one image, never an event.
function _api_contact_events(body, proj, pop_type, targets, measure, chart, stat_unit, replicate_attrs, group_attrs, group_order, image_agg; kw...)
    targets === nothing && return _gerr(400, "series required (select populations to plot)")
    measure === nothing && return _gerr(400, "measure required")
    chart in ("boxplot", "points", "bar") || return _gerr(400, "around a contact plots as boxplot, points or bar")
    image_agg in (:mean, :median) || return _gerr(400, "imageAgg must be mean or median around a contact")
    ev = body["contactEvents"]
    flag = ev isa AbstractDict ? string(something(get(ev, "flag", nothing), "")) : ""
    isempty(flag) && return _gerr(400, "contactEvents needs the contact's `flag`")
    around = get(ev, "around", nothing)
    around isa Real && around > 0 || return _gerr(400, "contactEvents needs `around`, in minutes")
    try
        set_uid = string(get(body, "setUid", ""))
        pairs, err = _plot_image_pairs(body, proj, set_uid)
        err === nothing || return err
        imgs, uids = first.(pairs), last.(pairs); cross = !isempty(set_uid)
        result = contact_event_data(imgs, uids, pop_type, targets, chart; flag, measure, around, cross, image_agg,
                                    view = string(get(ev, "view", "before")), readout = string(get(ev, "readout", "value")),
                                    unit_map = cross && stat_unit == :replicate ? design_replicates(imgs, uids, replicate_attrs) : nothing,
                                    attr_map = cross && !isempty(group_attrs) ? image_attr_groups(imgs, uids, group_attrs) : nothing,
                                    attr_order = group_order, kw...)
        get(kw, :stats_enabled, false) && _record_stats_event(proj, result)
        return 200, JSON3.write(_json_safe(result))
    catch e
        return _gerr(400, sprint(showerror, e))
    end
end

# ── POST /api/plot_data — server-side aggregation for one summary panel ────────────
# Body: { projectUid, popType, granularity ("cell"|"track"),
#         chartType ("histogram"|"frequency"|"bar"|"boxplot"), measure, bins?, normalize?,
#         POPULATION selector (one of):
#           - series: [{valueName, pop}, …]  → one series per (segmentation, pop); lets the user
#             overlay populations from DIFFERENT segmentations on one plot, OR
#           - valueName + pops:[…]           → all pops on a single segmentation (legacy shape),
#         AND an image selector (one of):
#           - imageUid                       → single image, OR
#           - setUid [+ imageUids subset]    → CROSS-IMAGE: scope="per_image" (default; one series
#             per image) or "summarised" (pool the images). }
# Returns the `plot_summary_data` result (binEdges/categories + series; each series carries `uID`).
function api_plot_data(body_bytes::Vector{UInt8})
    body = try
        JSON3.read(String(body_bytes), Dict{String,Any})
    catch
        return _gerr(400, "invalid JSON body")
    end
    proj      = string(get(body, "projectUid", ""))
    pop_type  = string(get(body, "popType", "live"))
    chart     = string(get(body, "chartType", "histogram"))
    gran      = Symbol(string(get(body, "granularity", "cell")))
    measure_v = get(body, "measure", nothing)
    measure   = measure_v === nothing ? nothing : string(measure_v)
    nbins     = Int(round(Float64(get(body, "bins", 30))))
    normalize = _wbool(body, "normalize", false) ? :fraction : :none
    scope     = Symbol(string(get(body, "scope", "per_image")))
    vn_req    = string(get(body, "valueName", ""))
    raw_pts   = _wbool(body, "rawPoints", false)
    # raw points drawn per series (evenly strided, `_downsample`); 0 = every point. The box/strip
    # charts send their Subsample toggle here; anything else keeps the 1500 default.
    max_pts   = max(0, _wint(body, "maxPoints", 1500))
    raw       = _wbool(body, "raw", false)          # export mode: per-datapoint rows, not summaries
    stat_unit = Symbol(string(get(body, "statUnit", "individual")))   # individual cell/track, per-image agg, or per replicate
    # `replicate`: the experiment design's replicate is the unit — `replicateAttrs` (its parents,
    # outermost first) name it; the images of one replicate collapse together (`design_replicates`,
    # `_replicate_frame`). Runs as the image collapse over the relabelled frame.
    rep_v     = get(body, "replicateAttrs", nothing)
    replicate_attrs = rep_v isa AbstractVector ? String[string(a) for a in rep_v if !isempty(string(a))] : String[]
    image_agg = Symbol(string(get(body, "imageAgg", "mean")))         # per-image collapse: mean | median | sum
    # `perPop` {valueName, pop}: divide each image's value by that population's count in the image —
    # "specks in contact per nucleus" (plot_data.jl `_per_population_frame`); any segmentation
    per_v     = get(body, "perPop", nothing)
    per = per_v isa AbstractDict && !isempty(string(get(per_v, "valueName", ""))) && !isempty(string(get(per_v, "pop", ""))) ?
          (string(per_v["valueName"]), string(per_v["pop"])) : nothing
    # a cell two of the `series` share counts in each of them, not in one (plot_data.jl `_targets_frame`)
    whole_pops = _wbool(body, "wholePops", false)
    # replicate as the unit: leave out images that hold only some of its populations (plot_data.jl `_uneven_images`)
    shared_images = _wbool(body, "sharedImages", false)
    composition = _wbool(body, "composition", false)  # categorical measure → per-image category fractions
    gb_v      = get(body, "groupBy", nothing)
    group_by  = (gb_v === nothing || isempty(string(gb_v))) ? nothing : string(gb_v)
    collapse  = _wbool(body, "collapseSeries", false)   # pool pops/images → series by groupBy only

    # matrix/heatmap (chartType="matrix"): pools the whole frame into one grid (docs/PLOTS.md §9).
    # `matrixMode` profile → `measures` rows × `category` levels (z-scorable); crosstab → split the
    # `category` "from<sep>to" values into a transition matrix (normalised row/col/total or counts).
    mm_v      = get(body, "matrixMode", nothing)
    matrix_mode = (mm_v === nothing || isempty(string(mm_v))) ? nothing : string(mm_v)
    cat_v     = get(body, "category", nothing)
    category  = (cat_v === nothing || isempty(string(cat_v))) ? nothing : string(cat_v)
    measures_v = get(body, "measures", nothing)
    measures  = measures_v === nothing ? nothing : String[string(m) for m in measures_v]
    separator = string(get(body, "separator", "_"))
    zscore    = _wbool(body, "zscore", false)
    mnorm_v   = string(get(body, "matrixNormalize", "none"))
    matrix_normalize = mnorm_v in ("row", "col", "total", "enrichment", "density") ? Symbol(mnorm_v) : :none
    # composition per area (`density`): the tissue outline's region-edge run the areas are drawn from
    tissue_edge = let v = get(body, "tissueEdge", nothing); (v === nothing || isempty(string(v))) ? "tissue" : string(v) end
    # clustering run suffix (cluster pop_types only): lets the per-population cluster heatmap resolve
    # value_name to the run's segmentation instead of the drifting active one (plot_data.jl _cluster_pop_vn).
    sfx_v     = get(body, "suffix", nothing)
    cluster_suffix = (sfx_v === nothing || isempty(string(sfx_v))) ? nothing : string(sfx_v)
    # group cross-image series by one or MORE image ATTRIBUTES (e.g. "Treatment", or "Treatment" ×
    # "Mouse") instead of per-image — images sharing the combined value pool into one series labelled by
    # the combination (joined with ".", mirroring the old R `paste0(axisX, ".", interaction)`). Accepts a
    # string (single) or an array (combined); docs/PLOTS.md §3.
    ga_v      = get(body, "groupAttr", nothing)
    group_attrs = ga_v === nothing ? String[] :
                  ga_v isa AbstractString ? (isempty(ga_v) ? String[] : String[String(ga_v)]) :
                  ga_v isa AbstractVector ? String[string(a) for a in ga_v if !isempty(string(a))] :
                  String[]
    # the user's order of those groups (combined values, as `image_attr_groups` joins them); groups it
    # doesn't name follow, category-sorted (`_ordered_cats`)
    go_v       = get(body, "groupOrder", nothing)
    group_order = go_v isa AbstractVector ? String[string(v) for v in go_v] : nothing

    # Between-group hypothesis tests (STATS_ANNOTATIONS_PLAN.md). When enabled, `plot_summary_data`
    # attaches a `comparisons` field to the response with the StatsResult. `test="auto"` picks
    # Mann-Whitney (2 groups) or Kruskal-Wallis (>2); other values must match the allow-list below.
    stats_v         = get(body, "stats", nothing)
    stats_enabled   = stats_v isa AbstractDict && Bool(get(stats_v, "enabled", false))
    stats_test_str  = stats_v isa AbstractDict ? string(get(stats_v, "test", "auto")) : "auto"
    stats_test_str in ("auto","ttest","mannwhitney","anova","kruskal") ||
        return _gerr(400, "stats.test must be one of auto|ttest|mannwhitney|anova|kruskal")
    stats_test      = Symbol(stats_test_str)
    # `paired`: test within each unit (image / replicate) across the compared series — the same test
    # names map to their paired forms (stats.jl `_paired_test`); applied only where the units pair
    stats_paired    = stats_v isa AbstractDict && Bool(get(stats_v, "paired", false))

    gran in (:cell, :track) || return _gerr(400, "granularity must be cell or track")
    scope in (:per_image, :summarised) || return _gerr(400, "scope must be per_image or summarised")
    stat_unit in (:individual, :image, :replicate) || return _gerr(400, "statUnit must be individual, image or replicate")
    stat_unit == :replicate && isempty(replicate_attrs) && return _gerr(400, "statUnit replicate needs replicateAttrs")
    image_agg in (:mean, :median, :sum) || return _gerr(400, "imageAgg must be mean, median or sum")
    if per !== nothing
        # a ratio per population only for values that add up over an image: its count, or its total
        counts = measure === nothing && chart in ("boxplot", "violin", "strip", "points", "bar") && normalize == :none
        totals = measure !== nothing && chart in ("boxplot", "points", "bar") && stat_unit != :individual && image_agg == :sum
        (counts || totals) ||
            return _gerr(400, "perPop needs each point to be an image's count or total (statUnit image + imageAgg sum)")
    end

    # A PRECOMPUTED per-population-PAIR statistic (the interaction matrix) has no population
    # selection: its rows/columns are fixed by the `neighbourStats` run it reads, so requiring pops
    # here rejects the only body the panel can send. Route it through the targets form with an empty
    # target list — `plot_summary_data` intercepts on `matrixMode` before touching pop_df.
    # The HMM state-count elbow is the same kind of readout: it reads the runs' fit records.
    precomputed = (chart == "matrix" && matrix_mode !== nothing && matrix_mode in ("interaction", "proximity")) ||
                  chart == "elbow"

    # A PER-IMAGE METRIC read from an analysis run's sidecars (SPATIAL_PATTERN_PLAN Decision 8): one dot
    # per image, populations (or population pairs) fixed by the run, grouped by image attribute. Same route, same renderer;
    # the aggregation is the shared `_summary_agg` (app/src/plotting/image_metrics.jl).
    im_v = get(body, "imageMetric", nothing)
    image_metric = (im_v === nothing || isempty(string(im_v))) ? nothing : string(im_v)
    if image_metric !== nothing
        src = get(IMAGE_METRIC_SOURCES, image_metric, nothing)
        src === nothing && return _gerr(400, "imageMetric must be one of $(join(sort!(collect(keys(IMAGE_METRIC_SOURCES))), "|"))")
        (measure !== nothing && measure in src.measures) ||
            return _gerr(400, "measure for $(image_metric) must be one of $(join(src.measures, "|"))")
        chart in ("boxplot", "points", "bar") ||
            return _gerr(400, "a per-image metric plots as boxplot, points or bar")
        sfx = string(something(get(body, "suffix", ""), ""))
        try
            set_uid_m = string(get(body, "setUid", ""))
            pairs, err = _plot_image_pairs(body, proj, set_uid_m)
            err === nothing || return err
            attr_map = isempty(group_attrs) ? nothing : image_attr_groups(first.(pairs), last.(pairs), group_attrs)
            result = image_metric_summary(first.(pairs), last.(pairs), image_metric, chart;
                                          measure = measure, suffix = sfx,
                                          pop = string(something(get(body, "pop", ""), "")),
                                          pops = (pv = get(body, "pops", nothing)) === nothing ? nothing : string.(pv),
                                          compare = string(something(get(body, "compare", "pops"), "pops")),
                                          at = string(something(get(body, "at", ""), "")),
                                          attr_map = attr_map, attr_order = group_order,
                                          stats_enabled = stats_enabled, stats_test = stats_test, stats_paired = stats_paired, raw = raw)
            stats_enabled && _record_stats_event(proj, result)
            return 200, JSON3.write(_json_safe(result))
        catch e
            return _gerr(400, sprint(showerror, e))   # same contract as the population path below
        end
    end

    # population targets: explicit (value_name, pop) pairs, or the legacy single-segmentation form.
    # `targets === nothing` → use the legacy `pops` + resolved `value_name` path.
    raw_series = get(body, "series", nothing)
    targets = nothing
    if precomputed
        targets = Tuple{String,String}[]
    elseif raw_series !== nothing
        targets = Tuple{String,String}[(string(get(s, "valueName", "")), string(get(s, "pop", "")))
                                       for s in raw_series]
        isempty(targets) && return _gerr(400, "series required (select populations to plot)")
        any(t -> isempty(t[1]) || isempty(t[2]), targets) &&
            return _gerr(400, "each series needs a valueName and a pop")
    else
        pops = [string(p) for p in get(body, "pops", String[])]
        isempty(pops) && return _gerr(400, "pops (or series) required (select populations to plot)")
    end

    chart == "edge" && return _api_edge_profile(body, proj, pop_type, targets, measure, scope, group_attrs, group_order)
    chart == "survival" && return _api_bout_duration(body, proj, pop_type, targets, measure, scope, stat_unit,
                                                     replicate_attrs, group_attrs, group_order)
    get(body, "contactEvents", nothing) === nothing ||
        return _api_contact_events(body, proj, pop_type, targets, measure, chart, stat_unit, replicate_attrs, group_attrs,
                                   group_order, image_agg; raw, max_points = max_pts, shared_images, stats_enabled, stats_test, stats_paired)

    set_uid = string(get(body, "setUid", ""))
    try
        if !isempty(set_uid)
            # CROSS-IMAGE: load the set, optionally narrow to a requested image subset (in set order).
            obj = init_object(proj, set_uid)
            obj isa CciaSet || return _gerr(400, "setUid is not a set: $set_uid")
            want = Set(string.(get(body, "imageUids", obj.image_uids)))
            pairs = [(im, uid) for (im, uid) in zip(obj._images, obj.image_uids) if uid in want]
            isempty(pairs) && return _gerr(400, "no matching images in set $set_uid")
            # uID → combined attribute value (the chosen attributes' values joined with "."; empty
            # components dropped). Images with no value for any chosen attribute fall back to their uID
            # in _series_groups. Built once, passed to the aggregation.
            # `image_attr_groups` (app/src/model/set.jl) is the ONE join rule — the track plots group by
            # the same attributes for the same reason, so it is not spelled twice.
            attr_map = isempty(group_attrs) ? nothing :
                       image_attr_groups(first.(pairs), last.(pairs), group_attrs)
            unit_map = stat_unit == :replicate ? design_replicates(first.(pairs), last.(pairs), replicate_attrs) : nothing
            agg_unit = stat_unit == :replicate ? :image : stat_unit
            result = targets === nothing ?
                plot_summary_data(first.(pairs), last.(pairs), pop_type,
                                  [string(p) for p in get(body, "pops", String[])], chart;
                                  scope = scope, value_name = isempty(vn_req) ? nothing : vn_req,
                                  granularity = gran, measure = measure, nbins = nbins,
                                  normalize = normalize, group_by = group_by, collapse_series = collapse, raw_points = raw_pts, max_points = max_pts, raw = raw, stat_unit = agg_unit, image_agg = image_agg, composition = composition, per = per, unit_map = unit_map, shared_images = shared_images,
                                  matrix_mode = matrix_mode, measures = measures, category = category,
                                  separator = separator, zscore = zscore, matrix_normalize = matrix_normalize, tissue_edge = tissue_edge,
                                  attr_map = attr_map, attr_order = group_order, cluster_suffix = cluster_suffix,
                                  stats_enabled = stats_enabled, stats_test = stats_test, stats_paired = stats_paired) :
                plot_summary_data(first.(pairs), last.(pairs), pop_type, targets, chart;
                                  scope = scope, granularity = gran, measure = measure,
                                  nbins = nbins, normalize = normalize, group_by = group_by,
                                  collapse_series = collapse, raw_points = raw_pts, max_points = max_pts, raw = raw, stat_unit = agg_unit, image_agg = image_agg, composition = composition, per = per, unit_map = unit_map, shared_images = shared_images,
                                  matrix_mode = matrix_mode, measures = measures, category = category,
                                  separator = separator, zscore = zscore, matrix_normalize = matrix_normalize, tissue_edge = tissue_edge,
                                  attr_map = attr_map, attr_order = group_order,
                                  # `suffix` names WHICH RUN — a clustering run for a cluster plot, a
                                  # neighbourStats run for the interaction matrix. Same field, same meaning.
                                  stats_suffix = something(cluster_suffix, ""), whole_pops = whole_pops,
                                  stats_enabled = stats_enabled, stats_test = stats_test, stats_paired = stats_paired)
            stats_enabled && _record_stats_event(proj, result)
            return 200, JSON3.write(_json_safe(result))
        end
        # single image
        img, err = _gating_image(proj, string(get(body, "imageUid", "")))
        err === nothing || return err
        result = targets === nothing ?
            plot_summary_data(img, pop_type, [string(p) for p in get(body, "pops", String[])], chart;
                              # empty → nothing (pop_df falls back to the active segmentation, same as
                              # _resolve_vn); leaving it nothing lets the cluster run-resolver in
                              # plot_data.jl (_cluster_pop_vn) pick the run's value_name from `suffix`.
                              value_name = isempty(vn_req) ? nothing : _resolve_vn(img, vn_req, string(pop_type)), granularity = gran,
                              measure = measure, nbins = nbins, normalize = normalize,
                              group_by = group_by, collapse_series = collapse, raw_points = raw_pts, max_points = max_pts, raw = raw, stat_unit = (stat_unit == :replicate ? :image : stat_unit), image_agg = image_agg, composition = composition, per = per,
                              matrix_mode = matrix_mode, measures = measures, category = category,
                              separator = separator, zscore = zscore, matrix_normalize = matrix_normalize, tissue_edge = tissue_edge,
                              cluster_suffix = cluster_suffix,
                              stats_enabled = stats_enabled, stats_test = stats_test, stats_paired = stats_paired) :
            plot_summary_data(img, pop_type, targets, chart;
                              granularity = gran, measure = measure, nbins = nbins,
                              normalize = normalize, group_by = group_by, collapse_series = collapse, raw_points = raw_pts, max_points = max_pts, raw = raw, stat_unit = (stat_unit == :replicate ? :image : stat_unit), image_agg = image_agg, composition = composition, per = per,
                              matrix_mode = matrix_mode, measures = measures, category = category,
                              separator = separator, zscore = zscore, matrix_normalize = matrix_normalize, tissue_edge = tissue_edge,
                              stats_suffix = something(cluster_suffix, ""), whole_pops = whole_pops,
                              stats_enabled = stats_enabled, stats_test = stats_test, stats_paired = stats_paired)
        stats_enabled && _record_stats_event(proj, result)
        return 200, JSON3.write(_json_safe(result))
    catch e
        return _gerr(400, sprint(showerror, e))
    end
end

