# pop_df — the unified population accessor: given (image, value_name, pop_path) return a
# DataFrame of that population's cells, pop_type-agnostic. This is the ONE read path for every
# consumer (plots, exports, gating engine, notebook helpers) — a caller building its own filter is
# a bug, since booleans/derived/regions each resolve differently and re-doing that logic inline is
# how three separately-wrong "just filter label_props" attempts landed in the same PR queue.
# Derived populations (from a transform/re-index of another population) live here too — same
# accessor, different resolver.

# ── pop_df — unified population accessor (pop_type-agnostic) ─────────────────────
#
# `pop_df` is the single accessor for the cells of any population, across ALL pop_types
# (flow, live, clust, transient — docs/POPULATION.md), pooling across populations and
# value_names. It lives here with the pop-tree infrastructure (generic, pop_type-neutral),
# NOT in the gating engine — gating is only one membership source. It builds on the gate-
# evaluation internals (`recompute!`, `cells_in_pop`) defined in gating_engine.jl (resolved
# at call time) and reads cell tables via `label_props`.
#
# Image-owned data-access API (functions dispatching on ::CciaImage): `label_props` (H5AD
# tables), `pop_df` (population cells), `load_pop_tree`/`save_pop_tree!` (population trees) —
# mirroring the R cciaImage accessors but kept in subsystem files, not a single god-object.

# THE population-ref grammar — split a (possibly value-name-prefixed) pop ref into (value_name, path).
# A prefix names the value_name ("Tcells/_tracked"); a leading-slash path ("/cd4/cd8") or the root
# stays in `default_vn`; a bare name ("cd4") is a root child in `default_vn`. The all-cells root after
# a prefix is `"Tcells/"` (what the picker sends) — and `"Tcells/root"` too: `root` is the root's own
# name everywhere else in the grammar (a bare `"root"`, `parent="root"`), so `<vn>/root[/…]` means the
# root, not a pop called "root". Read as a pop path, it would come back EMPTY without a word: pop_df
# skips absent pops so a pooled set tolerates partial definitions.
function _split_pop_ref(ref, default_vn::AbstractString)::Tuple{String,String}
    p = String(ref)
    (startswith(p, "/") || is_root(p)) && return (String(default_vn), p)
    idx = findfirst('/', p)
    idx === nothing && return (String(default_vn), "/" * p)
    vn, path = p[1:idx-1], p[idx:end]
    path == "/" * ROOT && return (vn, "/")
    startswith(path, "/" * ROOT * "/") && return (vn, path[ncodeunits(ROOT)+2:end])
    (vn, path)
end

# Group pop refs by value_name (`_split_pop_ref` grammar).
function _group_pops_by_value_name(pops, default_vn::AbstractString)
    groups = Dict{String,Vector{String}}()
    for p in pops
        vn, path = _split_pop_ref(p, default_vn)
        push!(get!(groups, vn, String[]), path)
    end
    groups
end

# Drop rows that are NA/NaN in any requested measure column (mirrors R popDT `dropNA`).
# Only `pop_cols` are considered (the user-requested measures), not bookkeeping columns.
function _drop_na_rows(df::DataFrame, pop_cols)::DataFrame
    pop_cols === nothing && return df
    cols = intersect(String.(pop_cols), names(df))
    isempty(cols) && return df
    keep = trues(nrow(df))
    for c in cols
        _keep_present!(keep, df[!, c])       # the column once, never `df[i, c]` per cell
    end
    df[keep, :]
end
# A function barrier: one concrete column, so the per-cell test is type-stable.
function _keep_present!(keep::BitVector, col::AbstractVector)
    @inbounds for i in eachindex(col)
        v = col[i]
        (ismissing(v) || (v isa AbstractFloat && isnan(v))) && (keep[i] = false)
    end
    keep
end

# core pop_df over injectable providers (testable headless):
#   load_map(vn)            -> PopulationTree for value_name vn
#   fetch(vn, cols)         -> DataFrame(label + cols) for value_name vn
function _pop_df(load_map::Function, fetch::Function, pop_type::PopTypeArg, pops;
                 default_vn::AbstractString="default", pop_cols=nothing,
                 unique_labels::Bool=true, drop_na::Bool=false,
                 membership_fetch::Function=fetch,
                 evaluate::Function=(m, vn) -> recompute!(m, cols -> membership_fetch(vn, cols)))::DataFrame
    frames = DataFrame[]
    for (vn, vpops) in _group_pops_by_value_name(pops, default_vn)
        # The root alone needs no membership — every row of the table IS the root — so skip the map
        # load + gate evaluation. That is what keeps a whole-dataset read (a gate plot's extents, read
        # on every render) at the cost of its own columns, not of every gate's columns too.
        m = all(is_root, vpops) ? nothing : load_map(vn)
        # gate eval must read RAW channel columns (gates store {measure}_intensity_{i});
        # `fetch` may rename output columns to channel names, so keep them separate.
        # `evaluate` = `recompute!` over `membership_fetch`; a caller that knows the image passes the
        # cached form (`recompute_cached!`)
        m === nothing || evaluate(m, vn)
        cols = pop_cols === nothing ? nothing : unique(vcat("label", String.(pop_cols)))
        req = cols === nothing ? String[] : filter(!=("label"), cols)
        # `pop_cols = ["label"]` asks for the labels ALONE — fetch exactly that, because an empty
        # selection is every fetch's "all columns" (a whole-table read to get one column).
        label_only = pop_cols !== nothing && !isempty(pop_cols) && isempty(req)
        base = fetch(vn, label_only ? ["label"] : req)                   # label + requested cols
        byrow = m === nothing ? nothing : Dict(lab => i for (i, lab) in enumerate(base.label))
        for pop in vpops
            # a pop may be defined on only some images of a pooled set (e.g. a cluster pop written
            # to the run's `partOf` images): skip it where absent rather than erroring the whole set.
            rows = if m === nothing
                collect(1:nrow(base))                                   # root, no map: table order
            else
                (is_root(pop) || has_pop(m, pop)) || continue
                [byrow[l] for l in cells_in_pop(m, pop) if haskey(byrow, l)]
            end
            isempty(rows) && continue
            sub = base[rows, :]
            sub[!, :pop] = fill(String(pop), nrow(sub))
            sub[!, :value_name] = fill(vn, nrow(sub))
            push!(frames, sub)
        end
    end
    isempty(frames) && return DataFrame()
    df = reduce((a, b) -> vcat(a, b; cols=:union), frames)
    if unique_labels && nrow(df) > 0
        # collapse to one row per cell, most-specific pop wins. Dedup key mirrors R popDT's
        # merge cols — intersect(["uID","value_name","label","track_id"], names) — so uID
        # (set-level pooling) and track_id only participate when those columns are present.
        key = intersect([:uID, :value_name, :label, :track_id], propertynames(df))
        df[!, :__depth] = [count(==('/'), p) for p in df.pop]
        sort!(df, [key..., :__depth]; rev=vcat(falses(length(key)), true))
        df = unique(df, key)
        select!(df, Not(:__depth))
    end
    drop_na && (df = _drop_na_rows(df, pop_cols))
    df
end

# Per-TRACK assembly (`granularity=:track`): ONE row per track instead of one per cell.
# Cell-level gate membership is evaluated as usual; the member cells' `track_id`s select rows
# from the companion per-track table `{vn}__tracks.h5ad` (measures in X/var, lineage in obs). A
# track belongs to a pop if any of its cells are in that pop. Mirrors the `_pop_df` dedup, but
# the row key is the track (value_name, track_id), not the cell label.
function _pop_df_tracks(img::CciaImage, load_map::Function, pops, default_vn::AbstractString;
                        pop_cols=nothing, unique_labels::Bool=true, drop_na::Bool=false,
                        cell_measures=String[], categorical=String[],
                        labels_version::Union{AbstractString,Nothing}=nothing)::DataFrame
    frames = DataFrame[]
    for (vn, vpops) in _group_pops_by_value_name(pops, default_vn)
        # per-track feature table (label == track_id): motility (from `{vn}__tracks.h5ad`) ⊕ on-read
        # aggregates of `cell_measures` (HMM-state / transition frequencies, intensity/morphology
        # means). SAME source (`track_props`) as the `track`/`trackclust` gating path — so a `live`
        # `_tracked` population clusters on the identical per-track features as a hand-drawn track
        # gate. This is why clustTracks works off `_tracked` pops. Empty → untracked seg, skip.
        # The aggregates are the caller's `cell_measures` PLUS whatever the requested columns name
        # (`_track_read_measures`) — a plot asking for `live.cell.hmm.state.movement.1` gets it.
        cm = _track_read_measures(img, vn, cell_measures, pop_cols)
        ttab = track_props(img; value_name=vn, categorical=categorical, cell_measures=cm,
                           numeric=track_numeric_bases(pop_cols, cm), both=track_both_bases(pop_cols, cm),
                           bouts=track_bout_cols(pop_cols))
        nrow(ttab) == 0 && begin
            @warn "pop_df(:track): no tracks for value_name=$vn — run tracking.track_measures first" vn
            continue
        end
        # narrow to requested measures (keeping the track-key bookkeeping); empty pop_cols = all cols
        if !(pop_cols === nothing || isempty(pop_cols))
            keep = intersect(unique(vcat("label", "track_id", "num_cells", String.(pop_cols))), names(ttab))
            select!(ttab, keep)
            add_pop_fraction_cols!(ttab, img, vn, pop_cols)   # `popfrac:<path>` shares (Cluster tracks)
        end

        # cell-level gate membership (Julia is the evaluator), then cell label → track_id
        m = load_map(vn)
        recompute_cached!(m, img, vn, "flow", pop_membership_fetch(img, vn, "flow"; labels_version=labels_version);
                          labels_version=labels_version)
        cellobs = label_props(img; value_name=vn, version=labels_version) |>
                  lp -> select_cols(lp, ["track_id"]) |> as_df
        cell_tid = Dict{Int,Int}()
        cl = cellobs[!, "label"]; ct = cellobs[!, "track_id"]   # the columns once, not a row lookup per cell
        for i in eachindex(cl, ct)
            t = ct[i]
            (t isa Number && !isnan(t)) || continue
            cell_tid[Int(cl[i])] = Int(t)
        end

        trow = Dict(Int(t) => i for (i, t) in enumerate(ttab.label))

        for pop in vpops
            (is_root(pop) || has_pop(m, pop)) || continue      # on some images of the set only: skipped, as for cells
            tids = unique(cell_tid[l] for l in cells_in_pop(m, pop) if haskey(cell_tid, l))
            rows = [trow[t] for t in tids if haskey(trow, t)]
            isempty(rows) && continue
            sub = ttab[rows, :]
            sub[!, :track_id]   = sub.label
            sub[!, :pop]        = fill(String(pop), nrow(sub))
            sub[!, :value_name] = fill(vn, nrow(sub))
            push!(frames, sub)
        end
    end
    isempty(frames) && return DataFrame()
    df = reduce((a, b) -> vcat(a, b; cols=:union), frames)
    if unique_labels && nrow(df) > 0
        key = intersect([:uID, :value_name, :track_id], propertynames(df))
        df[!, :__depth] = [count(==('/'), p) for p in df.pop]
        sort!(df, [key..., :__depth]; rev=vcat(falses(length(key)), true))
        df = unique(df, key)
        select!(df, Not(:__depth))
    end
    drop_na && (df = _drop_na_rows(df, pop_cols))
    df
end

# Expand a per-track result (one row per `(value_name, track_id)`) to its member cells: one row
# per cell with `label` (cell), `track_id`, `pop`, `value_name`. Used by `pop_df(pop_type="track",
# granularity=:cell)` so a track gate can hand napari / downstream the cells of the gated tracks
# (the "selecting a track pulls in all its cells" behaviour). Cell measures are NOT re-attached —
# the gate is over track properties; callers wanting cell measures read them via a `:cell` pop_df.
function _expand_tracks_to_cells(img::CciaImage, trackdf::DataFrame; cell_cols=String[],
                                centroids::Union{Bool,Symbol}=false,
                                labels_version::Union{AbstractString,Nothing}=nothing)::DataFrame
    # the per-track frame identifies each track by `label` (label == track_id on the track table);
    # older callers may pass an explicit `track_id` column. Accept either.
    tidcol = "track_id" in names(trackdf) ? "track_id" : ("label" in names(trackdf) ? "label" : nothing)
    (isempty(trackdf) || tidcol === nothing || !("value_name" in names(trackdf))) && return DataFrame()
    ccols = String.(collect(cell_cols))
    frames = DataFrame[]
    for vn in unique(trackdf.value_name)
        sub = trackdf[trackdf.value_name .== vn, :]
        # read member cells' track_id (+ any requested CELL columns, e.g. `live.cell.hmm.state.*`
        # for the HMM plots — these are per-cell obs, not on the per-track table, so they must be
        # carried here); unknown columns are ignored by the reader.
        #
        # `centroids` widens that read to the member cells' COORDINATES, resolved per value_name by the
        # same rule as `_fetch_with_centroids` (never a hardcoded column list — a 2D segmentation has no
        # `centroid_z`). Without it `pop_df(pop_type="track", granularity=:cell, centroids=:physical)`
        # returned a frame with no coordinates at all and `_pop_df_finish` could only warn about it —
        # which is what the track PLOTS need (a gated/clustered track's path is drawn from these).
        lp = label_props(img; value_name=vn, version=labels_version)
        want = centroids === false ? unique(vcat("track_id", ccols)) :
               unique(vcat("track_id", ccols, centroid_columns(lp), temporal_columns(lp)))
        co = select_cols(lp, want) |> as_df
        keep = is_track_id.(co.track_id)
        co = co[keep, :]; nrow(co) == 0 && continue
        co[!, :track_id] = Int.(co.track_id)
        tid_rows = Dict{Int,Vector{Int}}()
        for (i, t) in enumerate(co.track_id); push!(get!(tid_rows, t, Int[]), i); end
        # requested cols living on the CELL table — plus the coordinate columns when they were asked
        # for, which are per-cell by definition (the whole point of the :cell expansion)
        present = intersect(filter(!=("track_id"), want), names(co))
        # requested cols that live on the TRACK table instead (e.g. `clusters.{suffix}` for the HMM
        # plots' per-cluster mode) — carried onto every member cell as a per-track constant.
        track_cols = intersect(setdiff(ccols, present), names(sub))
        for r in eachrow(sub)
            tid = Int(r[tidcol])
            rows = get(tid_rows, tid, Int[])
            isempty(rows) && continue
            cdf = co[rows, :]
            out = DataFrame(label=cdf.label, track_id=tid,
                            pop=String(r.pop), value_name=vn)
            for c in present;    out[!, c] = cdf[!, c]; end       # cell columns, per member cell
            for c in track_cols; out[!, c] = fill(r[c], nrow(out)); end  # track columns, per-track constant
            push!(frames, out)
        end
    end
    isempty(frames) ? DataFrame() : reduce((a, b) -> vcat(a, b; cols=:union), frames)
end

# Per-TRACK GATING (`pop_type="track"`): gates are defined on TRACK properties — one point per
# track — NOT on cell properties (contrast `_pop_df_tracks`, which gates cells then aggregates).
# Data source is `track_props` (label == track_id, one row per track: motility from
# `{vn}__tracks.h5ad` + on-read aggregates of `cell_measures`/`categorical`). The gate map loads
# from `gating/{vn}__tracks.json` and is evaluated directly over that per-track table by the
# generic `_pop_df` core (membership is by `label`, which here IS the track_id). `granularity=:track`
# returns the gated track rows; `granularity=:cell` expands them to member cells.
function _pop_df_track_gating(img::CciaImage, pops, default_vn::AbstractString;
                              pop_type::PopTypeArg="track",
                              cell_measures=String[], categorical=String[], pop_cols=nothing,
                              unique_labels::Bool=true, drop_na::Bool=false,
                              granularity::Symbol=:track,
                              centroids::Union{Bool,Symbol}=false,
                              map_hook::Union{Function,Nothing}=nothing,
                              labels_version::Union{AbstractString,Nothing}=nothing)::DataFrame
    # one track_props table per value_name (label == track_id); cache within this call. The
    # cluster column (`clusters.{suffix}`, written by clustTracks into the track table obs) comes
    # free via track_props' motility leftjoin, so `trackclust` membership needs no cell_measures.
    tp_cache = Dict{String,DataFrame}()
    cm_cache = Dict{String,Vector{String}}()
    cm_for(vn) = get!(() -> _track_read_measures(img, vn, cell_measures, pop_cols), cm_cache, vn)
    get_tp(vn) = get!(tp_cache, vn) do
        track_props(img; value_name=vn, cell_measures=cm_for(vn), categorical=categorical,
                    numeric=track_numeric_bases(pop_cols, cm_for(vn)),
                    both=track_both_bases(pop_cols, cm_for(vn)),
                    bouts=track_bout_cols(pop_cols))
    end
    load_map = vn -> _hooked(load_pop_tree(img; value_name=vn, pop_type=pop_type), map_hook)
    fetch = function (vn, cols)
        tp = get_tp(vn)
        isempty(tp) && return DataFrame(label=Int[])
        isempty(cols) && return tp
        keep = intersect(unique(vcat("label", String.(cols))), names(tp))
        # `popfrac:<path>` shares (a track run's "Populations" features) are in no table — add them,
        # or the cluster heatmap of a `trackclust` run silently drops those rows
        add_pop_fraction_cols!(select(tp, keep), img, vn, cols)
    end
    # Gate evaluation needs the aggregates the GATES name, which need not be among the caller's
    # output columns (a gate on `area.mean` while plotting motility). Reuse the output table when it
    # already carries them; otherwise read through the shared source, which aggregates what is asked.
    # "Carries" is by COLUMN, not base: the output table forces a base numeric for `x.mean`, so a gate on
    # the share `x.1` would find no column there and the population would come back empty.
    membership_fetch = function (vn, cols)
        extra = setdiff(track_aggregate_measures(img, vn, cols), cm_for(vn))
        absent = setdiff(String.(collect(cols)), names(get_tp(vn)))
        (isempty(extra) && isempty(track_aggregate_measures(img, vn, absent))) ? fetch(vn, cols) :
            pop_membership_fetch(img, vn, pop_type; cell_measures=cm_for(vn), categorical=categorical)(cols)
    end

    trackdf = _pop_df(load_map, fetch, pop_type, pops; default_vn=default_vn,
                      pop_cols=pop_cols, unique_labels=unique_labels, drop_na=drop_na,
                      membership_fetch=membership_fetch)
    # :cell expansion carries the requested cell columns (pop_cols that are per-cell obs, e.g. the
    # HMM state/transition columns for the HMM plots) onto the member cells.
    granularity === :track ? trackdf :
        _expand_tracks_to_cells(img, trackdf; cell_cols=(pop_cols === nothing ? String[] : pop_cols),
                                centroids=centroids, labels_version=labels_version)
end

# The cell measures a per-track read of `value_name` aggregates: the caller's explicit `cell_measures`
# plus every base the requested `pop_cols` name (`track_aggregate_measures`). Derived HERE, in the one
# accessor, so every track-grained plot that names an aggregate column (an HMM-state frequency,
# `area.mean`) gets it without its caller spelling the base out. `nothing`/empty `pop_cols` (read
# everything) derives nothing: there is no closed list of "every aggregate".
_track_read_measures(img::CciaImage, vn::AbstractString, cell_measures, pop_cols)::Vector{String} =
    unique(vcat(String.(collect(cell_measures)),
                (pop_cols === nothing || isempty(pop_cols)) ? String[] :
                    track_aggregate_measures(img, vn, pop_cols)))

# ── Membership data source + the gate-plot read ──────────────────────────────────

# apply a caller's map edit (e.g. the API's transient pick-selection pop) to a freshly-loaded map
_hooked(m::PopulationTree, hook::Union{Function,Nothing}) = (hook === nothing || hook(m); m)

# The pop_type whose map FILE a read loads: a derived pop_type (`live`) has no file of its own and
# reads `flow`'s; every other pop_type its own (`gating_path` picks the suffix). Compared as strings so
# an unrecognised pop_type falls through to its own (empty) map rather than throwing.
_stored_pop_type(pop_type)::String = isempty(_derived_pop_names(pop_type)) ? string(pop_type) : "flow"

# reserved leaf names of the derived pops registered for `pop_type` (`["_tracked"]` for `live`)
_derived_pop_names(pop_type)::Vector{String} =
    [n for (n, sp) in _DERIVED_POPS if string(sp.pop_type) == string(pop_type)]

# The map a read evaluates: `pop_type`'s stored map — or, for a pop_type with registered derived pops
# (`live`), the `flow` map with those pops layered on (they are never stored). `derived_paths` names
# which (`pop_df` passes the requested paths); `nothing` layers each derived pop under the root and
# every population, for a caller that needs the whole map. Then the caller's `map_hook`.
function _read_pop_tree(img::CciaImage, value_name::AbstractString, pop_type::PopTypeArg;
                       derived_paths=nothing, map_hook::Union{Function,Nothing}=nothing)::PopulationTree
    names_ = _derived_pop_names(pop_type)
    isempty(names_) && return _hooked(load_pop_tree(img; value_name=value_name, pop_type=pop_type), map_hook)
    m = load_pop_tree(img; value_name=value_name, pop_type=_stored_pop_type(pop_type))
    paths = derived_paths !== nothing ? derived_paths :
            [string(is_root(p) ? "" : p, "/", n) for p in vcat(ROOT, pop_paths(m)) for n in names_]
    _hooked(_inject_derived_pops!(m, paths, pop_type), map_hook)
end

# WHICH table a pop_type's membership is evaluated over — per-track, the skeleton sidecar, or the
# cell table. The one dispatch `pop_membership_fetch` (reads) and `pop_membership_cols` (names only)
# share, so the cheap check can't point at a different table than the read.
@enum MembershipTable MEMBERSHIP_TRACK MEMBERSHIP_BRANCH MEMBERSHIP_CELL
_membership_table(pop_type)::MembershipTable =
    is_track_grained(pop_type) ? MEMBERSHIP_TRACK :
    string(pop_type) == "branch" ? MEMBERSHIP_BRANCH : MEMBERSHIP_CELL

"""
    pop_membership_fetch(img, value_name, pop_type; labels_version=nothing,
                         cell_measures=String[], categorical=String[]) -> (cols -> DataFrame)

THE table a pop_type's gates and filters are evaluated over, as the `fetch_cols` closure `recompute!`
takes. One definition so a population's members cannot depend on which caller resolved them:
- `track`/`trackclust` → the per-track table (`track_props`, `label == track_id`), aggregating the cell
  measures the requested columns name (`track_aggregate_measures`) on top of `cell_measures`;
- `branch` → the skeleton sidecar `{vn}__branch.h5ad`;
- every other pop_type → the cell table, at `labels_version` (`nothing` = `_latest`; the per-track
  table has no labels-version axis, so the pin does not reach it).

Reads exactly the requested columns (an empty request reads the labels alone — never the whole table).
"""
function pop_membership_fetch(img::CciaImage, value_name::AbstractString, pop_type::PopTypeArg;
                              labels_version::Union{AbstractString,Nothing}=nothing,
                              cell_measures=String[], categorical=String[])::Function
    vn = String(value_name)
    kind = _membership_table(pop_type)
    if kind == MEMBERSHIP_TRACK
        return cols -> (cm = _track_read_measures(img, vn, cell_measures, cols);
                        track_props(img; value_name=vn, categorical=categorical, cell_measures=cm,
                                    numeric=track_numeric_bases(cols, cm), both=track_both_bases(cols, cm),
                                    bouts=track_bout_cols(cols)))
    end
    kind == MEMBERSHIP_BRANCH &&
        return cols -> (branch_props(img, vn) |>
                        lp -> select_cols(lp, cols) |> as_df)
    cols -> (label_props(img; value_name=vn, version=labels_version) |>
             lp -> select_cols(lp, cols) |> as_df)
end

# ── Membership cache ──────────────────────────────────────────────────────────────
# Every gate-plot read, every `/api/gating/stats` call and every plot refresh after a gate write
# evaluated the WHOLE map again — and the GUI asks for the stats once per population after each edit.
# On a 608k-cell movie with logicle gates that was ~2.4 s per evaluation, so one edit on a ten-pop map
# queued ~25 s of identical work. The membership (labels + one mask per pop) is now kept server-wide,
# one slot per (image, segmentation, pop type, labels pin) — ~5 MB of labels at 600k cells.
#
# The stamp is what the evaluation READ: the map exactly as evaluated, and the table it was evaluated
# over. Digesting the evaluated map rather than the file on disk is what lets a hooked read (the API's
# pick-selection pop, injected in memory) be cached too — its labels are part of the digest, in full
# (`to_tree`'s `membership_sig` is a `hash`, which samples a long array).
const _MEMBERSHIP_CACHE = BoundedCache(32)

function _map_digest(m::PopulationTree)::String
    ctx = SHA.SHA2_256_CTX()
    put(x) = SHA.update!(ctx, Vector{UInt8}(JSON3.write(x)))
    # ONLY what `recompute!` reads — not a pop's colour, uid, visibility or edit stamps: a colour change
    # must not re-evaluate the map, and the pick-selection pop gets a fresh uid on every request
    put((string(m.pop_type), m.spatial_unit, repr(m.physical_sizes)))
    for path in topo_order(m)
        p = m.pops[path]
        put((path, p.parent, p.gate === nothing ? nothing : gate_spec(p.gate), filter_spec(p),
             boolean_spec(p), p.explicit_labels === nothing ? -1 : length(p.explicit_labels),
             p.track_class, p.track_class_of))
        p.explicit_labels === nothing || SHA.update!(ctx, collect(reinterpret(UInt8, Int64.(p.explicit_labels))))
    end
    bytes2hex(SHA.digest!(ctx))
end

# the file stamps of the table `pop_membership_fetch` reads for `pop_type` (`_membership_table`), and the
# channel names it reads under: a filter may hold an intensity column by name
function _membership_table_stamp(img::CciaImage, vn::AbstractString, pop_type;
                                 labels_version = nothing)::String
    kind = _membership_table(pop_type)
    named(lp) = file_stamp(lp.path) * "#" * join(something(lp.channel_names, String[]), "\u1f")
    kind == MEMBERSHIP_BRANCH && return named(branch_props(img, vn))
    cell = named(label_props(img; value_name = vn, version = labels_version))
    # the per-track table aggregates cell measures, so it moves with either file
    kind == MEMBERSHIP_TRACK ? string(file_stamp(img_track_props_path(img, vn)), "+", cell) : cell
end

"""
    recompute_cached!(m, img, value_name, pop_type, fetch_cols; labels_version=nothing) -> m

`recompute!(m, fetch_cols)`, served from `_MEMBERSHIP_CACHE` when this map (as loaded, hooks
included) was already evaluated over the same table. `fetch_cols` must be
`pop_membership_fetch(img, value_name, pop_type; labels_version)`'s — the table the stamp describes.
The cached labels and masks are SHARED: read them, never mutate them (`recompute!` replaces, never
edits, so a later recompute of `m` is safe).
"""
function recompute_cached!(m::PopulationTree, img::CciaImage, value_name::AbstractString, pop_type,
                           fetch_cols::Function; labels_version = nothing)::PopulationTree
    vn = String(value_name)
    stamp = try
        string(_membership_table_stamp(img, vn, pop_type; labels_version), "|", _map_digest(m))
    catch
        return recompute!(m, fetch_cols)        # no table to stamp: evaluate as before, uncached
    end
    slot = string(img._dir, "|", vn, "|", pop_type, "|", something(labels_version, ""), "|",
                  any(p -> p.transient, values(m.pops)))
    adopt!(hit) = (m._labels = something(hit)[1]; m._membership = copy(something(hit)[2]); m)
    hit = cache_get(_MEMBERSHIP_CACHE, slot, stamp)
    hit === nothing || return adopt!(hit)
    # ONE evaluation per slot at a time: after an edit the GUI asks for every population's stats, the
    # plots and the viewer overlays at once, and without this each of them missed and evaluated the
    # same map in parallel. The others wait, then take the cached result.
    lock(_membership_slot_lock(slot)) do
        hit = cache_get(_MEMBERSHIP_CACHE, slot, stamp)
        hit === nothing || return adopt!(hit)
        recompute!(m, fetch_cols)
        cache_put!(_MEMBERSHIP_CACHE, slot, stamp, (m._labels, copy(m._membership)))
        m
    end
end

const _MEMBERSHIP_SLOT_LOCKS = Dict{String,ReentrantLock}()
const _MEMBERSHIP_SLOT_LOCKS_LOCK = ReentrantLock()
_membership_slot_lock(slot::String) =
    lock(() -> get!(ReentrantLock, _MEMBERSHIP_SLOT_LOCKS, slot), _MEMBERSHIP_SLOT_LOCKS_LOCK)

"""
    pop_membership_cols(img, value_name, pop_type, cols; labels_version=nothing) -> Vector{String}

The subset of `cols` that `pop_membership_fetch(img, value_name, pop_type)` would return — from
column NAMES only, no data read (the cell/branch table via `selectable_cols`, i.e. `as_df`'s own
resolution; the per-track table via `track_name_sets` + `track_aggregate_base`, the rule
`track_props` builds its aggregates by). Same table as `pop_membership_fetch` (`_membership_table`).
One limit on the track table: an aggregate whose BASE exists is taken as present, so a `.mean` of a
categorical base or an absent category is not caught — it under-reports, never claims a column
missing that a read would return.
"""
function pop_membership_cols(img::CciaImage, value_name::AbstractString, pop_type::PopTypeArg, cols;
                             labels_version::Union{AbstractString,Nothing}=nothing)::Vector{String}
    vn = String(value_name); want = String[String(c) for c in cols]
    kind = _membership_table(pop_type)
    if kind == MEMBERSHIP_TRACK
        is_tracked(img; value_name=vn) || return String[]
        (; direct, cell) = something(track_name_sets(img, vn), (direct = Set{String}(), cell = Set{String}()))
        return String[c for c in want if c in direct || c in TRACK_BOOKKEEPING_COLS ||
                                          track_aggregate_base(c, direct; cell_cols=cell) !== nothing]
    end
    kind == MEMBERSHIP_BRANCH &&
        return selectable_cols(branch_props(img, vn), want)
    selectable_cols(label_props(img; value_name=vn, version=labels_version), want)
end

"""
    missing_gate_columns(m, img; value_name, labels_version=nothing) -> Vector{(column, pops)}

`missing_gate_columns(m, available)` against `img`'s own table for `m`'s pop_type — the table
`pop_membership_fetch` hands `recompute!`, checked by column NAME only (`pop_membership_cols`), so it
is cheap enough for the pop-tree payload (`GET /api/gating/pop-tree`) as well as the gating copy.
"""
missing_gate_columns(m::PopulationTree, img::CciaImage; value_name::AbstractString,
                     labels_version::Union{AbstractString,Nothing}=nothing) =
    missing_gate_columns(m, pop_membership_cols(img, value_name, m.pop_type, _needed_columns(m);
                                                labels_version=labels_version))

"""
    computed_pop_tree(img; value_name, pop_type="flow", labels_version=nothing, map_hook=nothing)
        -> PopulationTree

Load `pop_type`'s map for `value_name` and evaluate its membership over `pop_membership_fetch` —
ready for `cells_in_pop`/`pop_stats`/`has_pop`. Derived pops (`live`'s `_tracked`) are layered under
the root and every population, exactly as `pop_df` resolves them. `map_hook(m)` edits the loaded map before evaluation
(the API injects its transient pick-selection pop this way). `labels_version` pins the cell-table read
and is recorded on the map (`pinned_labels_version`). For a population's DATA use `pop_df`; this is
for a caller that needs the map itself (counts, parent, the tree).
"""
function computed_pop_tree(img::CciaImage; value_name::AbstractString, pop_type::PopTypeArg="flow",
                          labels_version::Union{AbstractString,Nothing}=nothing,
                          map_hook::Union{Function,Nothing}=nothing)::PopulationTree
    m = _read_pop_tree(img, value_name, pop_type; map_hook=map_hook)
    m.pinned_labels_version = labels_version === nothing ? nothing : String(labels_version)
    recompute_cached!(m, img, value_name, pop_type,
                      pop_membership_fetch(img, value_name, pop_type; labels_version=labels_version);
                      labels_version=labels_version)
end

"""
    pop_plot_cols(img, pop_type, pop, cols; value_name=nothing, labels_version=nothing,
                  map_hook=nothing) -> Vector{Vector{Float64}}

One population's values on `cols`, as a gate plot draws them: one vector per REQUESTED column
(duplicates allowed), all from ONE `pop_df` read so `v[k][i]` is the same row for every `k` — the
colour-by measure of a dot must belong to that dot. Rows are cells, or tracks for a track-grained
pop_type, in table order. On top of `pop_df`:
- **gate units** — spatial columns are multiplied by `gate_axis_scale`, so the dots are in the unit
  the map's gates are drawn in (the same `gates_in_um` rule `recompute!` evaluates with). Not
  `centroids=:physical`: that follows the image's calibration, which a px-stamped map does not;
- **raw column names** — gates and plot axes name raw `{measure}_intensity_{i}` columns;
- **missing is empty, per column** — a column the table lacks comes back as an empty vector (no
  throw), so the caller decides what it means; an unknown or empty population makes every vector empty.
NaNs are kept. Track-grained reads aggregate exactly the cell measures `cols` name (pop_df derives them).
"""
function pop_plot_cols(img::CciaImage, pop_type::PopTypeArg, pop::AbstractString, cols;
                       value_name::Union{AbstractString,Nothing}=nothing,
                       labels_version::Union{AbstractString,Nothing}=nothing,
                       map_hook::Union{Function,Nothing}=nothing)::Vector{Vector{Float64}}
    vn = resolve_value_name(img, value_name)
    cols = String.(collect(cols))
    want = unique(cols)
    track = is_track_grained(pop_type)
    # one pop, one segmentation: no dedup (keeps table order), no run-wide cluster expansion, and a
    # track-grained pop_type's rows stay TRACKS (pop_df's default grain would expand them to cells).
    # The per-track aggregates `want` names are derived by pop_df itself (`_track_read_measures`).
    df = pop_df(img, pop_type, [String(pop)]; value_name=vn, pop_cols=want, raw_channel_names=true,
                unique_labels=false, expand_cluster_pops=false,
                granularity=track ? :track : :cell,
                labels_version=labels_version, map_hook=map_hook)
    # into the gates' unit: the same predicate + conversion `recompute!` evaluates with (`df` is
    # `pop_df`'s copy, so scaling it in place cannot reach the cache)
    if any(is_spatial_axis, want)
        m = load_pop_tree(img; value_name=vn, pop_type=_stored_pop_type(pop_type))
        gates_in_um(m) && scale_centroids!(df, m.physical_sizes)
    end
    [c in names(df) ? Float64.(df[!, c]) : Float64[] for c in cols]
end

# ── Derived populations ──────────────────────────────────────────────────────────
# A *derived* population's membership comes from a column rule (a filter on an obs/measure
# column), not a hand-drawn gate. It is materialised transiently at read time as a filtered
# child of its parent and is NEVER stored in a gating file (the gates live under `flow`; a
# derived pop layers a filter on top). This is the shared mechanism behind `live` tracked pops
# (`_tracked` = track_id > 0) and, ahead, population clustering (cluster-membership pops).
#
# Derived pops live in a **reserved namespace: leaf names beginning with `_`**. Hand-drawn gates
# may not use that prefix (enforced in `add_pop!`/`rename_pop!`), so a derived name can never be
# shadowed by — or collide with — a real gate. To add a new derived population, register its
# `_`-prefixed leaf name here; the reservation then applies automatically.
const DERIVED_POP_PREFIX = "_"

struct DerivedPopSpec
    pop_type::PopType       # the pop_type it is derived under (e.g. POP_LIVE)
    filter_measure::String  # obs/measure column the membership filters on
    filter_fun::String      # gt|gte|lt|lte|eq|neq|in
    filter_values::Any
    is_track::Bool
end

# reserved leaf name (incl. the `_` prefix) → how to derive it
const _DERIVED_POPS = Dict{String,DerivedPopSpec}(
    "_tracked" => DerivedPopSpec(POP_LIVE, "track_id", "gt", 0, true),
)

# Reserved leaf name for the auto-created spatial-aggregate population (Decision 14). Unlike
# `_DERIVED_POPS` (query-time injected), this is a *persisted* filter pop written by
# detectAggregates / aggregatesMeshes (filter on `<popType>.cell.is.aggregate > 0`, resolved lazily
# at read by `pop_df`). The `_` prefix keeps it in the reserved namespace (protected from user
# rename/delete, no name collision) and lets `pop_category` tag it "aggregated" for the picker.
const AGGREGATED_POP_NAME = "_aggregated"
# A NAMED aggregate run suffixes its pops `_aggregated_<name>` / `_isolated_<name>` (the cells with no
# neighbour) — `aggregate_pop_names`, tasks/spatialAnalysis/aggregate_runs.jl.
const ISOLATED_POP_PREFIX = "_isolated"

"""True if `name` is in the reserved derived-population namespace (leaf begins with `_`)."""
is_reserved_pop_name(name::AbstractString) = startswith(String(name), DERIVED_POP_PREFIX)

"""
    derived_pop_paths(pop_type) -> Vector{String}

Root-level paths of the derived populations registered for `pop_type` (e.g. `/_tracked` under
`live`). Derived pops are injected at query time rather than stored in the gating map, so callers
that enumerate selectable populations (e.g. the summary-canvas population picker) need this to
surface them. Generic over `_DERIVED_POPS`, so future reserved pops appear automatically.
"""
derived_pop_paths(pop_type::PopTypeArg)::Vector{String} =
    ["/" * name for (name, spec) in _DERIVED_POPS if spec.pop_type == _coerce_pop_type(pop_type)]

# Cached by `_gating_inputs_stamp` (allow_list.jl) — every gating map's digest, the segmentation's
# sidecars, the h5ad's mtime + size and the image's µm/px: a saved gate edit, a borrowed sibling map's
# edit, a calibration edit or a re-tracked segmentation changes the stamp; anything else reuses the
# answer. Worth caching because the picker asks on EVERY load and the answer costs a full
# gate evaluation per tracked segmentation. Module-level, NOT on the image — `init_object` builds a
# fresh `CciaImage` per request, so an object-held cache never survives one.
# Locked and bounded by `BoundedCache` (utils.jl).
const _TRACKED_PARENTS_CACHE = BoundedCache(256)   # small Set{String} values; one slot per segmentation × pop type

"""
    tracked_pop_parents(img; value_name, pop_type = "flow", flush = false) -> Set{String}

The populations whose derived `_tracked` child SAYS SOMETHING the tree does not already say —
`""` standing for the segmentation root (`/_tracked`). A population qualifies when it holds tracks
at all AND no sub-population of it holds exactly the same tracks: where a child's track set is
identical, the child is the population that was tracked and the ancestor's `_tracked` is the same
row a level up.

Generalises the old root-only rule (`has_ungated_tracks`) to every level, because the duplicate it
was written for is not special to the root: tracking gated to `/qc/B` makes `/_tracked` *and*
`/qc/_tracked` copies of `/qc/B/_tracked`. An untracked segmentation qualifies nowhere, so gating a
segmentation no longer offers a `_tracked` under every gate before tracking has run.

Membership is counted in TRACKS (a track belongs to a population if any of its cells do — `pop_df`'s
track rule), because that is the unit the `_tracked` row plots. Cheap exit first: `is_tracked` reads
only the obs column list, so an untracked segmentation costs no gate evaluation.

Cached on the two mtimes it reads (see above); `flush = true` recomputes, for an in-memory edit that
was never written to disk — the same override `pop_df`'s `flush_cache` is.
"""
function tracked_pop_parents(img::CciaImage; value_name::Union{AbstractString,Nothing}=nothing,
                             pop_type::PopTypeArg="flow", flush::Bool=false)::Set{String}
    vn = resolve_value_name(img, value_name)
    slot = string(pop_type, "|", img._dir, "|", vn)
    cached!(_TRACKED_PARENTS_CACHE, slot; stamp = _gating_inputs_stamp(img, vn), flush) do
        _tracked_pop_parents(img, vn, pop_type)
    end::Set{String}
end

# Each tracked cell's label → its track_id. Whole columns in (a function barrier), never `cell[i, name]`
# per cell — this walks the whole cell table.
function _tracked_label_ids(labs::AbstractVector, tids::AbstractVector)::Dict{Int,Int}
    out = Dict{Int,Int}()
    @inbounds for i in eachindex(labs, tids)
        t = tids[i]
        is_track_id(t) && (out[Int(labs[i])] = Int(t))
    end
    out
end

function _tracked_pop_parents(img::CciaImage, vn::AbstractString,
                              pop_type::PopTypeArg)::Set{String}
    out = Set{String}()
    is_tracked(img; value_name=vn) || return out
    cell = label_props(img; value_name=vn) |> lp -> select_cols(lp, ["track_id"]) |> as_df
    "track_id" in names(cell) || return out
    tid = _tracked_label_ids(cell[!, "label"], cell[!, "track_id"])   # cell label → track_id, tracked only
    isempty(tid) && return out
    # No stored gates (or an unreadable map) → the root is the only population there is.
    m = try; load_pop_tree(img; value_name=vn, pop_type=pop_type); catch; nothing; end
    (m === nothing || isempty(pop_paths(m))) && (push!(out, ""); return out)
    try
        recompute!(m, pop_membership_fetch(img, vn, pop_type))
    catch
        push!(out, ""); return out                     # can't evaluate the gates → hide nothing else
    end
    tracks = Dict{String,Set{Int}}("" => Set(values(tid)))
    for p in pop_paths(m)
        tracks[p] = Set(tid[l] for l in cells_in_pop(m, p) if haskey(tid, l))
    end
    for (p, ts) in tracks
        isempty(ts) && continue
        # A child's set can only be a subset of its parent's, so comparing DIRECT children is enough:
        # an equal grandchild forces the child to be equal too.
        kids = p == "" ? [c for c in pop_paths(m) if m.pops[c].parent == ROOT] : direct_children(m, p)
        any(c -> get(tracks, c, Set{Int}()) == ts, kids) && continue
        push!(out, p)
    end
    out
end

