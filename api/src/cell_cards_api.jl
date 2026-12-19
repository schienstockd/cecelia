# ── /api/cell_cards — snapshot cards for behaviour clusters ──────────────────────
#
# Wraps the pure `cell_cards_metadata` (app/src/cell_cards.jl) with:
#   1. HTTP body parsing (matches `frontend/src/components/plots/cellCards.ts` types)
#   2. a still per chosen `t` on the viewer's shader — crop = medoid track's bbox, the track drawn on
#      it (`behaviour_cards.jl` → `render_view_stills`)
#   3. each still saved as a board-asset (`settings/board-assets/<id>.png`)
#   4. Sidecar payload cache under `analysis/cell_cards/{value_name}__{suffix}.json`. Served as-is
#      while its `stamp` matches (see `_cell_cards_stamp`: cluster output, saved viewer display,
#      pop name/colour, render size) — so a plain refetch after a contrast or colour change is
#      never stale. On a miss, cards whose pixels can't have changed reuse their frames (`renderKeys`)
#      — a colour change or one card's reshuffle re-renders that card only.
#
# Channels are all of them; specs are the saved viewer JSON's `resolved_display_specs` (what the
# viewer shows), sampled-contrast defaults on a never-opened image.
#
# Request:
#   POST /api/cell_cards
#   { projectUid, rootUid, valueName, suffix, pops: [{path, clusterIds:[int], seed?:int}],
#     maxPx?=320, padPx?=8, setUid?, imageUids? }
#   `setUid` + `imageUids` (a set view): the cards root on the set-order first of `imageUids`, not
#   `rootUid` — the image the heatmap and cluster map anchor their run on (`_cell_cards_set_root`).
#   `seed` > 0 swaps that card's medoid for another representative track (`medoid_track`).
# Response:
#   { pool: [{uid, value_name}], cards: [ Card ] }   — matches CardsResponse.

using JSON3

_cell_cards_dir(img_dir::String) = joinpath(img_dir, "analysis", "cell_cards")
_cell_cards_sidecar(img_dir::String, value_name::String, suffix::String) =
    joinpath(_cell_cards_dir(img_dir), "$(value_name)__$(suffix).json")

# Why a request's `valueName` / `suffix` can't name a file stem, or `nothing`. Both are joined onto
# `labelProps/` (the clustfeatures lookup) and `analysis/cell_cards/` (the sidecar write), so each must
# be one path component: `../labelProps/B` or an absolute `/…/labelProps/B` resolves to a real run and
# writes the sidecar outside `cell_cards/`. Same rule as `Cecelia.value_name_problem` (#1510) —
# switch to it once that lands.
function _cell_cards_name_problem(v::AbstractString)::Union{Nothing,String}
    isempty(v) && return "cannot be empty"
    (occursin('/', v) || occursin('\\', v)) && return "cannot contain a path separator"
    (v == "." || v == "..") && return "is not a usable name"
    nothing
end

# mtime of the `clusters.{suffix}` writer's most recent output on this pool member — used as the
# cheap staleness key. Uses the tracks h5ad's own mtime (the cluster column lives there, so a
# clustering run rewrites it). Non-existent path → 0.0 so a stale-then-missing degrades to "always
# rebuild" rather than "always fresh".
function _cluster_mtime(img::CciaImage, value_name::String)::Float64
    p = img_track_props_path(img, value_name)
    isfile(p) ? mtime(p) : 0.0
end

# Everything that decides what the sheet shows, per pool member: the tracks h5ad the cluster column
# lives in and the saved viewer display (`cards_specs_mtime`); per requested pop: cluster ids, seed,
# and name + colour (baked into the trace); plus the render size. Served only while this matches
# exactly (`cards_stamp_fresh`).
function _cell_cards_stamp(pu::String, img::CciaImage, pool_uids::Vector{String},
                           value_name::String, pops, max_px::Int, pad_px::Int)::Dict{String,Any}
    cluster_mt = Dict{String,Any}(); specs_mt = Dict{String,Any}()
    for u in pool_uids
        pm_img = u == img.uid ? img : init_object(pu, u)
        cluster_mt["$(u)/$(value_name)"] = _cluster_mtime(pm_img, value_name)
        specs_mt[u] = cards_specs_mtime(pm_img)
    end
    # the image form, as the renderer reads it — a borrowing segmentation sees the lender's names + colours
    m = load_pop_tree(img; value_name=value_name, pop_type="trackclust", backfill_save=false)
    # Order-insensitive: sorted by path, ids sorted.
    pop_rows = sort([Any[p.path, sort(p.cluster_ids), p.seed,
                         haskey(m.pops, p.path) ? m.pops[p.path].name : nothing,
                         haskey(m.pops, p.path) ? m.pops[p.path].colour : nothing] for p in pops];
                    by = first)
    Dict{String,Any}("clusterMtime" => cluster_mt, "specsMtime" => specs_mt,
                     "pops" => pop_rows, "maxPx" => max_px, "padPx" => pad_px)
end

const _CELL_CARDS_SHAPE_VERSION = 8   # v8: stamp (pops/seeds/specs/labels/size) + renderKeys

function _write_cell_cards_sidecar(sidecar_path::String, payload, stamp, render_keys)
    mkpath(dirname(sidecar_path))
    doc = Dict{String,Any}(
        "shapeVersion" => _CELL_CARDS_SHAPE_VERSION,
        "pool" => [Dict("uid" => pm.uid, "value_name" => pm.value_name) for pm in payload.pool],
        "cards" => payload.cards_json,
        "statScales" => payload.stat_scales,
        "stamp" => stamp,
        "renderKeys" => render_keys)
    write_json_atomic(sidecar_path, doc)
end

# Read the medoid track's own history from `pop_df` — one (t, x, y) per cell along the track, in
# native pixels. Returns an empty vector when the pop_df call fails or the required columns are
# absent. The shared `render_medoid_filmstrip` handles the per-frame "dot + tail" build.
function _cell_trace_history(med_img::CciaImage, value_name::String, pop_path::String,
                              track_id::Int)::Vector{Tuple{Int,Float64,Float64}}
    hist_df = try
        # `expand_cluster_pops=false`: ONE segmentation's track — track ids are per segmentation, so
        # pooling the clustering run's other segmentations could splice their same-id track in.
        pop_df(med_img, "trackclust", [pop_path]; value_name=value_name, granularity=:cell,
               centroids=:pixel, include_x=false, include_obs=true, expand_cluster_pops=false)
    catch; nothing end
    hist = Tuple{Int,Float64,Float64}[]
    hist_df === nothing && return hist
    (Symbol("track_id") in propertynames(hist_df) &&
     Symbol("centroid_t") in propertynames(hist_df) &&
     Symbol("centroid_x") in propertynames(hist_df) &&
     Symbol("centroid_y") in propertynames(hist_df)) || return hist
    for row in eachrow(hist_df)
        tid = row.track_id; ismissing(tid) && continue
        Int(round(Float64(tid))) == track_id || continue
        pt = trace_point(row.centroid_t, row.centroid_x, row.centroid_y)
        pt === nothing || push!(hist, pt)
    end
    hist
end

# The uid a set view's cards root on: the set-order first of the view's `image_uids`
# (`_set_anchor_index`, as `api_plots_cluster_map`) — the image the heatmap anchors its run on. Falls
# back to `root_uid` when none of the view's images is in the set. Returns (uid, error-or-nothing).
function _cell_cards_set_root(pu::AbstractString, set_uid::AbstractString, image_uids,
                              root_uid::AbstractString)::Tuple{String,Union{Nothing,String}}
    sobj = try init_object(String(pu), String(set_uid)) catch; nothing end
    sobj isa CciaSet || return String(root_uid), "setUid is not a set: $set_uid"
    picked = image_uids isa AbstractVector ? String[string(u) for u in image_uids] : String[String(root_uid)]
    k = _set_anchor_index(sobj.image_uids, picked)
    (k === nothing ? String(root_uid) : String(sobj.image_uids[k])), nothing
end

function api_cell_cards(body_bytes::Vector{UInt8})
    data = try JSON3.read(String(body_bytes)); catch; nothing end
    data === nothing && return 400, JSON3.write((; error = "invalid JSON body"))

    pu       = _wstr(data, :projectUid)
    root_uid = _wstr_any(data, :rootUid,    :root_uid)
    vn       = _wstr_any(data, :valueName,  :value_name)
    suffix   = _wstr(data, :suffix)
    (isempty(pu) || isempty(root_uid) || isempty(suffix)) &&
        return 400, JSON3.write((; error = "projectUid, rootUid, suffix required"))
    for (field, v) in (("valueName", vn), ("suffix", suffix))
        isempty(v) && continue   # an absent valueName is derived from disk below
        prob = _cell_cards_name_problem(v)
        prob === nothing || return 400, JSON3.write((; error = "$field $prob"))
    end

    pops_raw = get(data, :pops, nothing)
    pops_raw isa AbstractVector ||
        return 400, JSON3.write((; error = "pops (array) required"))
    pops = @NamedTuple{path::String, cluster_ids::Vector{Int}, seed::Int}[]
    for p in pops_raw
        path = String(get(p, :path, ""))
        ids_raw = get(p, :clusterIds, get(p, :cluster_ids, Any[]))
        ids = Int[Int(round(Float64(x))) for x in ids_raw]
        (isempty(path) || isempty(ids)) && continue
        seed = get(p, :seed, 0)
        seed = seed isa Real && isfinite(seed) ? max(0, Int(round(Float64(seed)))) : 0
        push!(pops, (path=path, cluster_ids=ids, seed=seed))
    end
    isempty(pops) && return 400, JSON3.write((; error = "no valid pops in request"))

    max_px = Int(round(Float64(get(data, :maxPx, get(data, :max_px, 320)))))
    pad_px = Int(round(Float64(get(data, :padPx, get(data, :pad_px, 8)))))

    # A set view roots the cards on the SET-ORDER first of its images — the heatmap's `first(imgs)` and
    # the cluster map's anchor — so all three read one run, whatever order the view lists them in.
    set_uid = _wstr(data, :setUid)
    if !isempty(set_uid)
        root_uid, serr = _cell_cards_set_root(pu, set_uid, get(data, :imageUids, nothing), root_uid)
        serr === nothing || return 400, JSON3.write((; error = serr))
    end

    img, gerr = _gating_image(pu, root_uid)
    gerr === nothing || return gerr[1], gerr[2]["body"]

    # Derive value_name when absent — the run's anchor segmentation (`cluster_run_anchor`: the active
    # one if it carries the suffix, else the first), the one whose pops the cluster page's rail lists,
    # so two segmentations clustered separately under one suffix don't give cards for the other run.
    if isempty(vn)
        vn = try
            cluster_run_anchor(img, suffix; granularity=:track, family="clusters")
        catch; "" end
        isempty(vn) && return 404, JSON3.write((; error = "no clustering run '$suffix' on $(root_uid)"))
    end

    # Cache freshness check — cheapest path. Sidecar sits under the ROOT image's analysis/ dir and is
    # mirrored to every pool member (Decision 8). The stamp's pool is `partOf` (the run's images);
    # the metadata pass below returns the full (uid, vn) pool.
    sidecar = _cell_cards_sidecar(img._dir, vn, suffix)
    pool_uids = try
        entry = Cecelia._clustfeatures_entry(img_track_props_path(img, vn), suffix; family="clusters")
        entry === nothing && error("no clustfeatures entry")
        Cecelia._clustfeatures_part_of(entry, img.uid)
    catch e
        return 404, JSON3.write((; error = "clustering run '$suffix' not found on $(img.uid): $(sprint(showerror, e))"))
    end
    stamp = try _cell_cards_stamp(pu, img, pool_uids, vn, pops, max_px, pad_px); catch; nothing end
    prev = read_cards_sidecar(sidecar)

    if stamp !== nothing && cards_stamp_fresh(prev, _CELL_CARDS_SHAPE_VERSION, stamp)
        # Cache hit — return ONLY the wire fields (`pool`, `cards`, `statScales`); the rest lives in
        # the sidecar for freshness accounting and is not part of the response contract.
        return 200, JSON3.write(Dict{String,Any}(
            "pool"       => get(prev, "pool", Any[]),
            "cards"      => get(prev, "cards", Any[]),
            "statScales" => get(prev, "statScales", Dict{String,Any}())))
    end

    # Cold path — compute metadata, render frames, cache.
    pool, cards_meta = try
        cell_cards_metadata(img, vn, suffix, pops; proj_uid=pu)
    catch e
        return 500, JSON3.write((; error = "cell_cards_metadata failed: $(sprint(showerror, e))"))
    end

    # Uniform crop across every card so cell POPULATIONS are visually comparable side by side.
    # Side = the largest bbox extent across all cards + 2×pad, clamped by the
    # renderer to native. `track_bbox` here is called with pad=0 to keep the metric to the raw
    # motion; the renderer re-adds its own pad centred on each medoid.
    uniform_side = 0
    med_imgs = Dict{String,CciaImage}()
    for c in cards_meta
        mi = c.medoid.uid == img.uid ? img : get!(med_imgs, c.medoid.uid) do
            init_object(pu, c.medoid.uid)
        end
        bx = try
            bb = track_bbox(mi, c.medoid.value_name, c.medoid.track_id; pad_px=0)
            max(bb.x[2] - bb.x[1] + 1, bb.y[2] - bb.y[1] + 1)
        catch; 0 end
        uniform_side = max(uniform_side, bx)
    end
    uniform_side = uniform_side > 0 ? uniform_side + 2 * pad_px : nothing

    # Time axis is derived from the ACTIVE image's saved sidecar (`img`) — the analysis board's
    # current image version is the one the user is looking at, and its OME-XML/ccid records the real
    # TimeIncrement. A medoid on a different image version may resolve to a filepath whose sidecar
    # lacks the T axis; without this, `t_s` was silently absent and the label fell back to "t=N".
    interval_s = try
        :T in img_scale_axes(img) ? Float64(img_physical_sizes(img)[2]) * 60.0 : nothing
    catch; nothing end

    # Per-card memo (`CardMemo`): a colour change or one card's reshuffle re-renders that card only
    # — unless the reshuffled track's bbox changes the shared `uniform_side`, which is in every key.
    specs_mt = stamp === nothing ? Dict{String,Any}() : stamp["specsMtime"]
    memo = CardMemo(prev, _CELL_CARDS_SHAPE_VERSION)

    cards_json = Any[]
    for c in cards_meta
        med_img = c.medoid.uid == img.uid ? img : get!(med_imgs, c.medoid.uid) do
            init_object(pu, c.medoid.uid)
        end
        rkey = JSON3.write(Any[c.medoid.uid, c.medoid.value_name, c.medoid.track_id, c.frames_ts,
                               c.colour, uniform_side, max_px, pad_px,
                               get(specs_mt, c.medoid.uid, nothing), interval_s])
        filmstrip = card_filmstrip!(memo, c.path, rkey) do
            trace_history = _cell_trace_history(med_img, c.medoid.value_name, c.path, Int(c.medoid.track_id))
            render_medoid_filmstrip(med_img, c.medoid.value_name, c.medoid.track_id,
                                    c.frames_ts, pu;
                                    trace_history=trace_history,
                                    trace_colour=hex_to_rgb(c.colour),
                                    max_px=max_px, pad_px=pad_px,
                                    crop_side=uniform_side, interval_s=interval_s)
        end
        push!(cards_json, Dict{String,Any}(
            "path"      => c.path,
            "name"      => c.name,
            "colour"    => c.colour,
            "n"         => c.n,
            "medoid"    => Dict("uid" => c.medoid.uid, "value_name" => c.medoid.value_name,
                                "track_id" => c.medoid.track_id,
                                "frames" => [c.frames_ts[1], c.frames_ts[end]]),
            "filmstrip" => filmstrip,
            "stats"     => [Dict("name" => s.name,
                                 "min" => s.min, "q25" => s.q25, "median" => s.median,
                                 "q75" => s.q75, "max" => s.max) for s in c.stats]))
    end

    # statScales: pool-wide [globalMin, globalMax] per measure across every card in this response.
    # The FE's mini-boxplots share this scale per measure so a box's box+whiskers position is
    # comparable card-to-card (unshared scales would let every card normalise to itself and hide the
    # very cross-pop difference the layout is trying to show). Measures that appear on no card are
    # simply absent from the map. Same ends the box uses (raw min/max — see card_stats).
    stat_scales = Dict{String,Vector{Float64}}()
    for c in cards_meta, s in c.stats
        cur = get(stat_scales, s.name, nothing)
        stat_scales[s.name] = cur === nothing ? Float64[s.min, s.max] :
                              Float64[min(cur[1], s.min), max(cur[2], s.max)]
    end

    pool_img_dirs = Dict{String,String}()
    for pm in pool
        haskey(pool_img_dirs, pm.uid) && continue
        pool_img_dirs[pm.uid] = (pm.uid == img.uid ? img : get!(() -> init_object(pu, pm.uid), med_imgs, pm.uid))._dir
    end

    # Mirror the sidecar to EVERY pool member per Decision 8 — a cell-cards view opened on any pool
    # member reads its local copy. For a pool of 1 this collapses to the root (a no-op mirror).
    payload = (pool = pool, cards_json = cards_json, stat_scales = stat_scales)
    seen_dirs = Set{String}()
    for pm in pool
        d = get(pool_img_dirs, pm.uid, nothing); d === nothing && continue
        d in seen_dirs && continue   # multi-vn on the same image → one sidecar per image, not per (uid, vn)
        push!(seen_dirs, d)
        # No stamp (couldn't read the pop tree / an image) → write none, so the next call re-checks.
        _write_cell_cards_sidecar(_cell_cards_sidecar(d, vn, suffix), payload,
                                  something(stamp, Dict{String,Any}()), memo.keys)
    end

    doc_out = Dict{String,Any}(
        "pool"       => [Dict("uid" => pm.uid, "value_name" => pm.value_name) for pm in pool],
        "cards"      => cards_json,
        "statScales" => stat_scales)
    200, JSON3.write(doc_out)
end
