# Phase 2 of docs/todo/MCP_BOARD_AUTHORING_PLAN.md — the SEMANTIC board spec and its expander.
#
# Claude sends what a board should SHOW; this turns it into the `LayoutEntry` the /analysis canvas
# renders, and refuses anything the project cannot actually plot. One call, server-side, exactly as
# `create_chain` takes nodes/edges and the server fills `start_targets` and validates before writing.
#
#     {name: "B vs T motility", template: "2x2",
#      plots: [{plot: "track_measures", measure: "live.track.speed", chart: "boxplot",
#               pops: ["B/qc/_tracked", "T/qc/_tracked"], statUnit: "image"}, …]}
#
# ── What is deliberately NOT here ────────────────────────────────────────────────────────────────────
# * `vis` (palette, jitter, font size, axis labels…). SummaryPanel already resolves `props.vis ??
#   defaultVis()`, so emitting a vis bag here would copy ~25 frontend defaults into Julia where they
#   would drift. An expanded slot carries only semantics; the panel supplies its own look.
# * Grid AREAS beyond uniform grids. `template` is "<cols>x<rows>"; the named comic plates are a
#   frontend catalogue (plots/layoutTemplates.ts) and stay GUI-only rather than being duplicated here.
# * Everything in Decision 4: dragging, resizing, captions. Claude picks which plots and in what order.
#
# ── What validation can and cannot do ────────────────────────────────────────────────────────────────
# It closes the failure the plan names: a bad `tkey` renders an EMPTY plot with no error, so a board can
# look authored and show nothing. Unknown spec id, a chart that spec doesn't offer, a measure it doesn't
# carry, a population that doesn't exist — all rejected before anything is written. It cannot check
# INTENT: nothing here will stop a well-formed board built on a junk clustering run. That is the
# checkpoint's job, not the validator's (see Risks in the plan).

struct BoardSpecError <: Exception
    msg::String
end
Base.showerror(io::IO, e::BoardSpecError) = print(io, "BoardSpecError: ", e.msg)

# `&amp;` LAST, so an escaped entity ("&amp;lt;") decodes one level to "&lt;" and not all the way to "<".
const _NAME_ENTITIES = ("&lt;" => "<", "&gt;" => ">", "&quot;" => "\"", "&#39;" => "'",
                        "&apos;" => "'", "&#38;" => "&", "&amp;" => "&")

"""
    board_display_name(name) -> String

A board name as it should be STORED: stripped, with HTML entities decoded.

Vue renders text escaped, so a stored `&amp;` displays as `&amp;` — the entity itself, forever, on a
tab the user cannot rename from the tool that created it. An LLM authoring a board called
"Behaviour & tracking" escapes the ampersand roughly as often as not; `add_analysis_board` is add-only,
so the cost of not repairing it is a permanently mis-titled board and a manual delete. Repair here
rather than reject: the intent is unambiguous, and an error would spend a round-trip on punctuation.

Idempotent, so normalising at more than one layer is safe.
"""
board_display_name(name::AbstractString) = String(strip(replace(String(name), _NAME_ENTITIES...)))

# ── The plot-spec registry (one reader) ──────────────────────────────────────────────────────────────
# The specs are package JSON; `api/src/plotting_api.jl` serves them to Vue and reads them through here,
# so the expander validates against exactly what the board can render.
plot_specs_dir() = joinpath(@__DIR__, "plotDefinitions")

"""
    plot_specs() -> Vector{Dict{String,Any}}

Every plot spec in the registry: the package's own, then any shipped by hand-dropped modules and
plugins (`user_plot_specs`). A malformed file is skipped with a warning rather than taking the whole
registry down — the same tolerance the HTTP route had.

**Built-ins win on an `id` clash**, the same rule as task `fun_name`s — a plugin must not be able to
replace a package plot by reusing its id. This is the ONE reader, so a plugin's plot reaches the
module page, the Analysis board and the board expander without any of them knowing plugins exist.
See `docs/todo/PLUGINS_PLAN.md` and `docs/PLOTS.md` → *Hosting*.
"""
function plot_specs()
    out = Dict{String,Any}[]
    if isdir(plot_specs_dir())
        for f in sort(readdir(plot_specs_dir(); join = true))
            endswith(f, ".json") || continue
            try
                push!(out, JSON3.read(read(f, String), Dict{String,Any}))
            catch e
                @warn "Skipping malformed plot spec" path = f exception = e
            end
        end
    end
    builtin_ids = Set{String}(string(get(s, "id", "")) for s in out)
    append!(out, user_plot_specs(; exclude_ids = builtin_ids))
    out
end

plot_spec_index() = Dict{String,Any}(String(get(s, "id", "")) => s for s in plot_specs())

"""
    spec_on_page(spec, page) -> (on::Bool, popTypes::Union{Vector{String},Nothing})

Does this plot spec belong on a module page, and which of its `dataSource.popTypes` that page offers
(`nothing` = all). A spec names one page (`module`) or several (`modules: {page => [popType…]}`). The ONE
test behind a page's "+ Plot" picker (`GET /api/plots/definitions?module=`) and the agent's add to that
page's canvas (`expand_workbench_units`), so the two cannot disagree.
"""
function spec_on_page(spec::AbstractDict, page::AbstractString)
    string(get(spec, "module", "")) == page && return (true, nothing)
    mods = get(spec, "modules", nothing)
    mods isa AbstractDict || return (false, nothing)
    k = findfirst(x -> string(x) == page, collect(keys(mods)))
    k === nothing && return (false, nothing)
    allow = mods[collect(keys(mods))[k]]
    (true, allow isa AbstractVector ? String[string(x) for x in allow] : nothing)
end

_bs_str(v, default = "") = v === nothing ? default : string(v)
_bs_strs(v) = v isa AbstractVector ? String[string(x) for x in v] : String[]

"""
    board_spec_populations(proj; pop_types = …) -> Dict{String,Vector{String}}

The populations a board may reference: `"valueName/pop"` (the vocabulary `board_summaries` reports and
the spec accepts) → every `pop_type` it can be fetched under, in priority order, unioned over every
image in the project. A gate is listed `["flow", "live"]` on a tracked segmentation and `["flow"]` on
an untracked one: `live` reads the same flow map but evaluates it per track, so it has no data where
there are no tracks (`is_tracked`).
Each plot then picks the family its own popType reaches (`_pop_fam_in`), not the first one listed.

Built with `plot_population_groups` — **the same enumerator that fills the board's own series picker**
— so the validator accepts exactly what the GUI offers and nothing else. Walking the persisted
populations instead is wrong and was: DERIVED pops are not stored (`docs/POPULATION.md`), so a walk of
the gating sidecars misses `/_tracked` and would have rejected `B/qc/_tracked` — the population the
project's real boards actually plot.
"""
function board_spec_populations(proj::CciaProject;
                                # POP-TYPES-OK: priority order (first type a pop resolves under wins);
                                # `branch` last — Cell properties offers it, on the skeletons
                                pop_types::Vector{String} = ["flow", "live", "track", "trackclust",
                                                             "clust", "region", "labels", "branch"])
    imgs = CciaImage[]
    for s in proj._sets, img in images(s); push!(imgs, img); end
    isempty(imgs) && return Dict{String,String}()
    names_for = img -> pop_value_names(img, pop_types)     # + the skeletons when `branch` is asked for
    # `live` only on a segmentation with tracks: an untracked one's gates are flow pops and nothing else
    load_map  = live_where_tracked((img, vn, pt) -> load_pop_tree(img; value_name = vn, pop_type = pt))
    # A derived `/_tracked` only where it is informative (the pop holds tracks no sub-population
    # already holds) — the same rule the picker applies, so we never accept a population the user
    # cannot select (plotting_api.jl `tracked_ok`). Cached per (image, value_name): the answer covers
    # a whole segmentation, and this walks every image in the project.
    tp_cache = Dict{Tuple{String,String},Set{String}}()
    tracked_parents = (im, vn) -> get!(tp_cache, (String(im.uid), String(vn))) do
        (vn in String.(versioned_keys(im.label_props))) ?
            tracked_pop_parents(im; value_name = vn) : Set{String}()
    end
    tracked_ok = (vn, _pt, parent, dpath) -> dpath != "/_tracked" ? true :
        any(im -> parent in tracked_parents(im, vn), imgs)
    pops = Dict{String,Vector{String}}()
    for pt in pop_types
        groups = try
            plot_population_groups(imgs, names_for, load_map, String[pt]; derived_ok = tracked_ok)
        catch e
            @warn "Could not enumerate populations for a board spec" pop_type = pt exception = e
            continue
        end
        for g in groups, p in g.populations
            fams = get!(pops, "$(g.value_name)$(p.path)", String[])
            string(p.pop_type) in fams || push!(fams, string(p.pop_type))
        end
    end
    pops
end

"""
    board_pop_ref(pops, ref) -> Union{String,Nothing}

The `pops` key (`board_spec_populations`) a board's population reference `ref` names, or `nothing`.
Exact match first. Then a derived leaf the picker HIDES because it copies a deeper one: `P14/_tracked`
when tracking ran on `/P14qc` is the same tracks as `P14/P14qc/_tracked` (`tracked_pop_parents` keeps
only the deepest of a chain of equal sets), and is exactly what a task takes as input — so it resolves
to that offered set, the one the panel's picker can show. Only when the subtree offers ONE shallowest
`…/_tracked`; two (tracking split across sibling gates) is ambiguous and stays unresolved.
"""
function board_pop_ref(pops::AbstractDict, ref::AbstractString)::Union{String,Nothing}
    r = String(ref)
    haskey(pops, r) && return r
    idx = findlast('/', r)
    idx === nothing && return nothing
    leaf = r[idx+1:end]
    haskey(_DERIVED_POPS, leaf) || return nothing
    base = r[1:idx]                                     # "P14/" or "P14/qc/" — the subtree to search
    cands = [String(k) for k in keys(pops)
             if startswith(String(k), base) && endswith(String(k), "/" * leaf) && String(k) != r]
    isempty(cands) && return nothing
    depth = k -> count(==('/'), k)
    top = minimum(depth, cands)
    shallowest = filter(k -> depth(k) == top, cands)
    length(shallowest) == 1 ? only(shallowest) : nothing
end

# `board_pop_ref` for every reference, or the BoardSpecError naming the first that resolves to nothing.
# Each reference stored under a DIFFERENT path is recorded in `resolved` (`{plot, asked, stored}`), so the
# caller can say so — a substitution must never be silent.
function _board_pop_refs(pops::AbstractDict, wanted::AbstractVector, i::Int,
                         resolved::Union{AbstractVector,Nothing} = nothing)::Vector{String}
    map(wanted) do p
        k = board_pop_ref(pops, p)
        k === nothing && throw(BoardSpecError(
            "plots[$i]: no population \"$p\" in this project. " *
            "Use get_populations to see what exists (as valueName/pop)."))
        (resolved === nothing || k == p) ||
            push!(resolved, Dict{String,Any}("plot" => i, "asked" => String(p), "stored" => k))
        k
    end
end

# The families a `pops` entry lists, in priority order. A bare string is one family (an injected `pops`).
_pop_fams(v)::Vector{String} = v isa AbstractString ? String[String(v)] : String[string(x) for x in v]
# The first of `p`'s families inside `fam` (a plot's reachable families), or `nothing`.
_pop_fam_in(pops::AbstractDict, p::AbstractString, fam) =
    (i = findfirst(in(fam), _pop_fams(pops[p])); i === nothing ? nothing : _pop_fams(pops[p])[i])
_pop_fam_label(pops::AbstractDict, p::AbstractString) = join(_pop_fams(pops[p]), "/")

_TEMPLATE_RE = r"^(\d+)\s*[x×]\s*(\d+)$"

# `template` → (cols, rows). Empty picks the smallest near-square grid that holds the plots, which is
# what a generated board wants; anything else must be an explicit "<cols>x<rows>".
function board_template_grid(template::AbstractString, n::Int)
    t = strip(template)
    if isempty(t)
        cols = max(1, ceil(Int, sqrt(max(n, 1))))
        return cols, max(1, ceil(Int, max(n, 1) / cols))
    end
    m = match(_TEMPLATE_RE, lowercase(t))
    m === nothing && throw(BoardSpecError(
        "template must be \"<cols>x<rows>\" (e.g. \"2x2\"); named comic plates are only available in " *
        "the GUI. Got \"$template\""))
    cols, rows = parse(Int, m.captures[1]), parse(Int, m.captures[2])
    (cols in 1:6 && rows in 1:6) ||
        throw(BoardSpecError("template \"$template\" is out of range — 1..6 columns and rows"))
    cols, rows
end

# One CSS grid-area per slot, row-major — the uniform case of plots/layoutTemplates.ts `uniform()`.
board_slot_areas(cols::Int, rows::Int) =
    String["$(r) / $(c) / $(r + 1) / $(c + 1)" for r in 1:rows for c in 1:cols]

const _STAT_UNITS = ("individual", "image", "replicate", "unit")   # replicate / unit: the set's design names them
const _IMAGE_AGGS = ("mean", "median", "sum")   # sum = each image's total

# One entry of `plots` → a `SlotContent`. Every rejection names the offending value AND what was
# available, because the caller is an agent that can correct itself if told what the options are.
function _expand_plot(specs::AbstractDict, pops::AbstractDict, raw, i::Int; resolved = nothing, measure_checked::Bool = false)
    raw isa AbstractDict || throw(BoardSpecError("plots[$i] must be an object"))
    d = Dict{String,Any}(string(k) => v for (k, v) in pairs(raw))

    id = _bs_str(get(d, "plot", get(d, "specId", nothing)))
    isempty(id) && throw(BoardSpecError("plots[$i] needs a `plot` (a plot-spec id)"))
    sp = get(specs, id, nothing)
    sp === nothing && throw(BoardSpecError(
        "plots[$i]: unknown plot \"$id\". Available: $(join(sort(collect(keys(specs))), ", ")); " *
        "views: $(join(sort(collect(keys(BOARD_VIEWS))), ", "))"))

    charts = _bs_strs(get(sp, "chartTypes", nothing))
    chart  = _bs_str(get(d, "chart", nothing))
    if isempty(chart)
        isempty(charts) && throw(BoardSpecError("plots[$i]: \"$id\" declares no chart types"))
        chart = first(charts)
    elseif !(chart in charts)
        throw(BoardSpecError("plots[$i]: \"$id\" does not offer chart \"$chart\". Offers: $(join(charts, ", "))"))
    end

    ds = get(sp, "dataSource", nothing)
    ds = ds isa AbstractDict ? ds : Dict{String,Any}()
    opts    = _bs_strs(get(ds, "measureOptions", nothing))
    measure = _bs_str(get(d, "measure", nothing))
    if isempty(measure)
        measure = _bs_str(get(ds, "measure", nothing))
    elseif !measure_checked && !isempty(opts) && !(measure in opts)
        throw(BoardSpecError(
            "plots[$i]: \"$id\" does not carry measure \"$measure\". Offers: $(join(opts, ", "))"))
    end

    # ── popType: which FAMILIES the panel will load, not a label ────────────────────────────────────
    #
    # Traced, because guessing this wrote a board where all four plots said "Select one or more
    # populations". The panel fetches its population list from GET /api/plots/populations with the
    # panel's `popType`, which the route expands via `plot_pop_types(popType, granularity)` — a track
    # plot unions `[popType, "track"]`, a cell plot is just `[popType]` — and offers each population
    # TAGGED with the family it was found under. The frontend builds every `tkey` from that tag. So a
    # tkey whose family is outside the expansion of the panel's popType is one the picker never offers:
    # it matches nothing, the panel renders empty, and NOTHING errors.
    #
    # That is exactly what `popType: "track"` on `T/qc/_tracked` did. `plot_pop_types("track","track")`
    # is just `["track"]` — track-family pops are gates drawn on per-track measures (`{vn}__tracks.json`)
    # — and that project has none at all (its families are live, labels, region, trackclust). Zero
    # populations, four blank plots. Note "track" IS in track_measures' offered popTypes, so a
    # membership check would not have caught it: what matters is whether the NAMED POPULATIONS are
    # reachable under the popType, not whether the spec lists it.
    #
    # `pops` (board_spec_populations) is the same enumeration the picker uses and tags each population
    # with its family, so it can answer exactly that question.
    offered = get(ds, "popTypes", nothing)
    # a spec on the legacy single `popType`/`granularity` pair offers exactly that one — the rule
    # `popTypeOptions` (frontend plots/popTypes.ts) applies
    legacy = _bs_str(get(ds, "popType", nothing))
    offered = offered isa AbstractVector && !isempty(offered) ? offered :
        isempty(legacy) ? Any[] :
        Any[Dict{String,Any}("popType" => legacy, "granularity" => _bs_str(get(ds, "granularity", nothing), "cell"))]
    _pt_of  = e -> _bs_str(get(e, "popType", nothing))
    _gran_of = e -> _bs_str(get(e, "granularity", nothing))
    # families a given popType would make available on THIS spec (its own granularity entry)
    _families = pt -> begin
        e = findfirst(x -> _pt_of(x) == pt, offered)
        Set(plot_pop_types(pt, e === nothing ? "" : _gran_of(offered[e])))
    end
    first_pt = isempty(offered) ? "" : _pt_of(first(offered))
    asked_pt = _bs_str(get(d, "popType", nothing))

    wanted = _board_pop_refs(pops, _bs_strs(get(d, "pops", nothing)), i, resolved)
    # does a popType's family set reach every named population (under any of the families it has)?
    reaches = fam -> all(p -> _pop_fam_in(pops, p, fam) !== nothing, wanted)

    if isempty(asked_pt)
        # Derive: the spec's first offered popType that actually reaches every named population. With no
        # pops named there is nothing to reach, so the spec's own default stands.
        pop_type = first_pt
        if !isempty(wanted)
            idx = findfirst(e -> reaches(_families(_pt_of(e))), offered)
            idx === nothing && throw(BoardSpecError(
                "plots[$i]: \"$id\" cannot plot $(join(("\"$p\" ($(_pop_fam_label(pops, p)))" for p in wanted), ", ")) " *
                "— it offers $(join((_pt_of(e) for e in offered), ", ")), and none of those reach " *
                "all of them. Pick a different plot or different populations."))
            pop_type = _pt_of(offered[idx])
        end
    else
        # Explicit: must be one the spec offers AND must reach every named population.
        any(e -> _pt_of(e) == asked_pt, offered) || isempty(offered) || throw(BoardSpecError(
            "plots[$i]: \"$id\" does not offer popType \"$asked_pt\". " *
            "Offers: $(join((_pt_of(e) for e in offered), ", ")) — and it is DERIVED from the " *
            "populations anyway, so omit it."))
        fam = _families(asked_pt)
        reaches(fam) || throw(BoardSpecError(
            "plots[$i]: popType \"$asked_pt\" cannot reach " *
            "$(join(("\"$p\" (a $(_pop_fam_label(pops, p)) population)" for p in wanted
                     if _pop_fam_in(pops, p, fam) === nothing), ", ")). " *
            "With popType \"$asked_pt\" this panel only lists $(join(sort(collect(fam)), ", ")) " *
            "populations, so the plot would render blank with no error. popType is DERIVED from the " *
            "populations — omit it."))
        pop_type = asked_pt
    end

    # Populations → `tkey`s ("popType::valueName/pop"), each tagged with ITS OWN family — which is how
    # the picker tags them, and why a track plot can legitimately overlay a `live` pop and a `track` pop
    # in one panel (`plot_pop_types` unions them). A pop listed under several families takes the first
    # one this popType reaches — a gate is `flow` on a cell plot and `live` on a track plot.
    reach = isempty(pop_type) ? Set{String}() : _families(pop_type)
    sel = String["$(something(_pop_fam_in(pops, p, reach), first(_pop_fams(pops[p]))))::$(p)" for p in wanted]

    state = Dict{String,Any}("specId" => id, "chartType" => chart)
    isempty(measure) || (state["measure"] = measure)
    isempty(sel)     || (state["sel"] = sel)
    isempty(pop_type) || (state["popType"] = pop_type)
    gb = _bs_str(get(d, "groupBy", nothing))
    isempty(gb) || (state["groupBy"] = gb)

    # statUnit/imageAgg travel together (utils/statUnitState.ts). Omitted entirely when the caller says
    # nothing, so the panel fills its own default on first open rather than us guessing one here.
    su = _bs_str(get(d, "statUnit", nothing))
    if !isempty(su)
        su in _STAT_UNITS || throw(BoardSpecError(
            "plots[$i]: statUnit must be one of $(join(_STAT_UNITS, ", ")), got \"$su\""))
        agg = _bs_str(get(d, "imageAgg", nothing), "mean")
        agg in _IMAGE_AGGS || throw(BoardSpecError(
            "plots[$i]: imageAgg must be one of $(join(_IMAGE_AGGS, ", ")), got \"$agg\""))
        state["statUnit"] = su
        state["imageAgg"] = agg
    end
    # `perPop`: one of this plot's own populations, divided into the others per image ("per nucleus") —
    # the panel's Per option (docs/PLOTS.md → *Per another population*); stored as the picker keys it
    per = _bs_str(get(d, "perPop", nothing))
    if !isempty(per)
        per in wanted || throw(BoardSpecError(
            "plots[$i]: perPop must be one of the plot's populations ($(join(wanted, ", "))), got \"$per\""))
        length(wanted) > 1 || throw(BoardSpecError(
            "plots[$i]: perPop needs another population to divide — add the plotted one to `pops`"))
        state["perPop"] = per
    end

    # a cell two of the populations share counts in each of them (plot_data.jl `_targets_frame`)
    get(d, "wholePops", false) === true && (state["wholePops"] = true)
    # images that hold only some of a replicate's populations are left out (plot_data.jl `_uneven_images`)
    get(d, "sharedImages", false) === true && (state["sharedImages"] = true)

    title = _bs_str(get(d, "title", nothing))
    isempty(title) || (state["title"] = title)
    Dict{String,Any}("kind" => "summary", "ref" => id, "state" => state)
end

# ── Board VIEWS: the registry-hosted plots that are not plot specs ───────────────────────────────────
#
# The board hosts three plot families (docs/ANALYSIS.md → *Plot families*): summary specs (above), the
# INTERACTIVE views (`frontend/src/components/canvas/interactiveViews.ts`, `analysisBoard: true`) and the
# CLUSTER panels (`frontend/src/modules/cluster/clusterPanels.ts`). Both of the latter are stored as
# `{kind: "interactive", ref: <key>, state}` slots, so one expander covers them. The keys are the
# frontend's; `interactiveViews.test.ts` pins that this table names every board-flagged key of both
# registries — as a view here or as one of `BOARD_VIEWS_UNSUPPORTED` with the reason — so a view added
# there cannot silently be unreachable here.
#
# `fields` are the semantic keys a caller may set; `cluster` says the view is driven by the board's ONE
# clustering run (`shared.clustPopType` + `shared.clustSuffix`, docs/ANALYSIS.md → *Clustering — one run
# per board*); `trackOnly` cluster panels need a track clustering (`trackclust`).
const BOARD_VIEWS = Dict{String,NamedTuple}(
    "gatingStrategy"   => (; fields = ("image", "valueName", "popType", "pop", "hierarchy"), cluster = false, trackOnly = false),
    "trackPaths"       => (; fields = ("pops", "mode"), cluster = false, trackOnly = false),
    "trackDiagnostics" => (; fields = ("pops",), cluster = false, trackOnly = false),
    "popPositions"     => (; fields = ("pops", "frame"), cluster = false, trackOnly = false),
    "hmmStateCards"    => (; fields = ("valueName", "hmmCol"), cluster = false, trackOnly = false),
    "motifCards"       => (; fields = ("valueName",), cluster = false, trackOnly = false),
    "clusterMap"       => (; fields = ("popType", "suffix", "basis"), cluster = true, trackOnly = false),
    "heatmap"          => (; fields = ("popType", "suffix"), cluster = true, trackOnly = false),
    "hmmStates"        => (; fields = ("popType", "suffix"), cluster = true, trackOnly = true),
    "hmmTransitions"   => (; fields = ("popType", "suffix"), cluster = true, trackOnly = true),
    "cellCards"        => (; fields = ("popType", "suffix"), cluster = true, trackOnly = true),
    # a rendered figure from `{project}/figures/` (docs/todo/FIGURES_PLAN.md), named by its file
    "figure"           => (; fields = ("name",), cluster = false, trackOnly = false),
    # one finished kept analysis run's tables and figures (`{project}/analyses/<name>/<run>/`)
    "analysis"         => (; fields = ("name", "run", "file"), cluster = false, trackOnly = false),
)
# Board-flagged, but nothing a spec could name would make them render: they show a viewer screenshot
# the user captured, or a model picked in the vault.
const BOARD_VIEWS_UNSUPPORTED = Dict{String,String}(
    "filmstrip"       => "it shows viewer screenshots, which are captured in the GUI",
    "flowMetrics"     => "it is a model-training view, picked on the Model training page",
    "flowTraining"    => "it needs a model picked in the model vault",
    "flowProbability" => "it needs a model picked in the model vault",
)
# Retired view keys → the key that replaced them, for boards saved and specs written before a rename.
# Mirrors `VIEW_ALIASES` in interactiveViews.ts; `normalise_boards` applies it to saved slots.
# `umap` → `clusterMap`: the cluster view shows more than a UMAP (TRACK_BEHAVIOUR_AXES_PLAN Decision 7).
const BOARD_VIEW_ALIASES = Dict{String,String}("umap" => "clusterMap")

# The cluster map's layouts. Each names its embedding: `obsm['X_{basis}.{suffix}']` (the UMAP, or a track
# run's diffusion axes — TRACK_BEHAVIOUR_AXES_PLAN). Read by the board spec and `/api/plots/cluster-map`.
const CLUSTER_MAP_BASES = ("umap", "diffmap")

# what a view's state starts as on a GUI-added panel (`initialState` / the cluster-panel `hl` bag)
_view_initial_state(key) = key == "clusterMap" ? Dict{String,Any}("labels" => true, "hl" => Any[]) :
    BOARD_VIEWS[key].cluster ? Dict{String,Any}("hl" => Any[]) : Dict{String,Any}()

const _TRACK_FAMILIES = TRACK_FAMILY_POP_TYPES   # interactiveViews.ts TRACK_FAMILIES (same registry)
# the clustering-run families a cluster panel shows: cluster types on a `clusters.{suffix}` column
# (clust, trackclust) — region runs write `regions.{suffix}` and have no cluster panel.
const _CLUST_POP_TYPES = Tuple(pt for pt in CLUSTER_POP_TYPES if pop_type_info(pt).cluster_prefix == "clusters.")

"""
    board_spec_cluster_suffixes(proj) -> Dict{String,Set{String}}

The clustering runs a board may show, per cluster family: `"clust"` (cell clusterings, on each
segmentation's cell table) and `"trackclust"` (track clusterings, on its `__tracks` table), unioned over
the project's images. Cell runs through `img_cluster_suffixes`; the `__tracks` table has no image
accessor, so its runs come from `_clustfeatures_suffixes`, the one sidecar reader.
"""
function board_spec_cluster_suffixes(proj::CciaProject)
    out = Dict{String,Set{String}}(pt => Set{String}() for pt in _CLUST_POP_TYPES)
    for img in images(proj), vn in versioned_keys(img.label_props)
        try
            union!(out["clust"], img_cluster_suffixes(img, vn))
            tp = img_track_props_path(img, vn)
            isfile(tp) && union!(out["trackclust"], _clustfeatures_suffixes(tp))
        catch e
            @warn "Could not read clustering runs for a board spec" image = img.uid value_name = vn exception = e
        end
    end
    out
end

_project_image_uids(proj::CciaProject) = String[String(img.uid) for img in images(proj)]

# the figure files a `figure` view may name: the PNGs in `{project}/figures/`
function _project_figure_names(proj::CciaProject)
    dir = joinpath(proj.root, "figures")
    isdir(dir) || return String[]
    sort!(String[f for f in readdir(dir) if endswith(lowercase(f), ".png")])
end

# The finished kept analysis runs (`kept_analysis_runs`; finished = its `_run.json` exists), as
# `(name, run) => files` (`nothing` when the record lists none). What a board or Workbench `analysis` slot
# may name; tests inject a `[(name, run)]` list instead (files then unknown).
finished_kept_runs(proj::CciaProject) =
    Dict{Tuple{String,String},Any}((String(r["name"]), String(r["run"])) =>
        (f = get(r, "files", nothing); f isa AbstractVector ? String[string(x) for x in f] : nothing)
        for r in kept_analysis_runs(proj.root) if r["finished"] === true)
# The files `KeptAnalysisView` opens on, by extension: figures, tables, Plot specs. Mirrors `keptFileKind`
# (frontend/src/utils/keptAnalysis.ts); any other file is listed there, never opened, so a slot naming one
# would silently open another.
const KEPT_SHOWN_EXT = (".png", ".svg", ".jpg", ".jpeg", ".gif", ".webp", ".csv", ".tsv", ".plot.json")
_kept_runs_dict(runs::AbstractDict) = runs
_kept_runs_dict(runs::AbstractVector) = Dict{Tuple{String,String},Any}((String(n), String(r)) => nothing for (n, r) in runs)

"""
    kept_run_slot_state(runs, name, run, file, i) -> Dict

The state of an `analysis` slot (board or Workbench): a finished kept run by `name` + `run`, and
optionally the `file` it opens on: a figure, table or plot spec (`KEPT_SHOWN_EXT`) the run wrote. `runs` as `finished_kept_runs`.
"""
function kept_run_slot_state(runs, name, run, file, i::Integer)
    nm, rn, f = _bs_str(name), _bs_str(run), _bs_str(file)
    (isempty(nm) || isempty(rn)) && throw(BoardSpecError("plots[$i]: \"analysis\" needs the kept analysis's name and run"))
    have = _kept_runs_dict(runs)
    haskey(have, (nm, rn)) || throw(BoardSpecError("plots[$i]: no finished kept analysis \"$nm\" run \"$rn\". Kept: " *
        (isempty(have) ? "none" : join(("$n/$r" for (n, r) in sort!(collect(keys(have)))), ", "))))
    state = Dict{String,Any}("name" => nm, "run" => rn)
    if !isempty(f)
        any(e -> endswith(lowercase(f), e), KEPT_SHOWN_EXT) || throw(BoardSpecError(
            "plots[$i]: `file` must be a figure, table or plot spec ($(join(KEPT_SHOWN_EXT, ", "))), got \"$f\""))
        files = have[(nm, rn)]
        files === nothing || f in files || throw(BoardSpecError(
            "plots[$i]: \"$nm\" run \"$rn\" has no file \"$f\". Files: $(join(files, ", "))"))
        state["file"] = f
    end
    state
end

# One VIEW entry of `plots` → (`SlotContent`, the clustering run it needs or `nothing`).
function _expand_view(key::AbstractString, d::AbstractDict, pops::AbstractDict, ctx, i::Int)
    def = BOARD_VIEWS[key]
    extra = setdiff(keys(d), ("plot", "specId", "title", def.fields...))
    isempty(extra) || throw(BoardSpecError(
        "plots[$i]: \"$key\" does not take $(join(sort(collect(extra)), ", ")). " *
        "It takes: $(join(def.fields, ", "))"))
    state = _view_initial_state(key)
    str = k -> _bs_str(get(d, k, nothing))
    if key == "gatingStrategy"
        img = str("image")
        if !isempty(img)
            uids = ctx.images()
            img in uids || throw(BoardSpecError(
                "plots[$i]: no image \"$img\" in this project. Images: $(join(uids, ", "))"))
            state["imageUid"] = img
        end
        for (k, sk) in (("valueName", "valueName"), ("popType", "popType"), ("pop", "rootPop"))
            v = str(k); isempty(v) || (state[sk] = v)
        end
        haskey(d, "hierarchy") && (state["showHierarchy"] = get(d, "hierarchy", false) === true)
    elseif key == "figure"
        nm = str("name")
        have = ctx.figures()
        isempty(nm) && throw(BoardSpecError("plots[$i]: \"figure\" needs the figure's `name`. " *
            (isempty(have) ? "This project has no figures yet." : "Figures: $(join(have, ", "))")))
        nm in have || throw(BoardSpecError(
            "plots[$i]: no figure \"$nm\" in this project. Figures: $(join(have, ", "))"))
        state["name"] = nm
    elseif key == "analysis"
        merge!(state, kept_run_slot_state(ctx.analyses(), get(d, "name", nothing), get(d, "run", nothing),
                                          get(d, "file", nothing), i))
    elseif key in ("trackPaths", "trackDiagnostics")
        wanted = _board_pop_refs(pops, _bs_strs(get(d, "pops", nothing)), i, ctx.resolved)
        tags = map(wanted) do p
            f = _pop_fam_in(pops, p, _TRACK_FAMILIES)
            f === nothing && throw(BoardSpecError(
                "plots[$i]: \"$key\" draws tracks; \"$p\" is a $(_pop_fam_label(pops, p)) population. " *
                "It takes $(join(_TRACK_FAMILIES, ", ")) populations."))
            "$f::$p"
        end
        isempty(wanted) || (state["sel"] = String[tags...])
        mode = str("mode")
        if !isempty(mode)
            mode in ("paths", "star", "rose") || throw(BoardSpecError(
                "plots[$i]: mode must be one of paths, star, rose, got \"$mode\""))
            state["mode"] = mode
        end
    elseif key == "popPositions"
        # any family, but ONE per plot (docs/PLOTS.md): the plot's family picker shows one at a time
        wanted = _board_pop_refs(pops, _bs_strs(get(d, "pops", nothing)), i, ctx.resolved)
        if !isempty(wanted)
            # the first family (in the first pop's priority order) every named pop is listed under
            common = filter(f -> all(p -> f in _pop_fams(pops[p]), wanted), _pop_fams(pops[first(wanted)]))
            isempty(common) && throw(BoardSpecError(
                "plots[$i]: \"popPositions\" shows one population type at a time; got " *
                "$(join(unique(_pop_fam_label(pops, p) for p in wanted), ", ")). Use one plot per type."))
            fam = first(common)
            state["sel"] = String["$fam::$(p)" for p in wanted]
            state["popType"] = fam
        end
        if haskey(d, "frame")
            f = get(d, "frame", nothing)
            (f isa Integer && f >= 0) || throw(BoardSpecError("plots[$i]: frame must be a frame number (0, 1, …)"))
            state["frame"] = Int(f)
        end
    elseif key == "clusterMap"
        # layout: the UMAP (default) or a track run's named diffusion axes
        b = str("basis")
        if !isempty(b)
            b in CLUSTER_MAP_BASES || throw(BoardSpecError(
                "plots[$i]: basis must be one of $(join(CLUSTER_MAP_BASES, ", ")), got \"$b\""))
            state["basis"] = b
        end
        elseif key in ("hmmStateCards", "motifCards")
        for k in ("valueName", "hmmCol")
            v = str(k); isempty(v) || (state[k] = v)
        end
    end
    isempty(str("title")) || (state["title"] = str("title"))
    content = Dict{String,Any}("kind" => "interactive", "ref" => String(key), "state" => state)
    def.cluster || return content, nothing

    pt = str("popType")
    isempty(pt) && (pt = def.trackOnly ? "trackclust" : "clust")
    pt in _CLUST_POP_TYPES || throw(BoardSpecError(
        "plots[$i]: popType must be one of $(join(_CLUST_POP_TYPES, ", ")), got \"$pt\""))
    def.trackOnly && pt != "trackclust" && throw(BoardSpecError(
        "plots[$i]: \"$key\" is a track-clustering plot — it needs popType \"trackclust\""))
    sfx = str("suffix")
    have = sort(collect(get(ctx.clusters(), pt, Set{String}())))
    isempty(sfx) && throw(BoardSpecError(
        "plots[$i]: \"$key\" needs the clustering run's `suffix`. " *
        (isempty(have) ? "This project has no $pt clustering." : "$pt runs: $(join(have, ", "))")))
    sfx in have || throw(BoardSpecError(
        "plots[$i]: no $pt clustering \"$sfx\" in this project. " *
        (isempty(have) ? "It has none." : "$pt runs: $(join(have, ", "))")))
    content, (pt, sfx)
end

# What the board compares across images → the `shared` keys `useSummaryData` reads
# (`compareMode`/`compareAttr`/`compareAttr2`). Board-level, not per-slot: the composable destructures
# all three out of the shared bag, so one comparison governs every panel.
#
# This is the difference between a board and a FIGURE. Without it an authored board is stuck on the
# frontend default (single image), which is why the first board authored for a 4-mouse experiment
# compared by image and could not answer "does this differ between mice". `groupAttr` reaches the data
# route generically (api_plot_data builds `attr_map` from `im.attr` for any plot), so this is not
# limited to the two specs whose `scopeModes` happen to list `by_attr` — that field is declarative and
# nothing reads it.
function _compare_state(proj::CciaProject, compare_by::AbstractString;
                        attrs_available::Union{Vector{String},Nothing} = nothing)::Dict{String,Any}
    want = strip(String(compare_by))
    isempty(want) && return Dict{String,Any}()
    want in ("image", "per_image", "summarised") && return Dict{String,Any}("compareMode" => want)

    # anything else names image attributes ("Mouse", or "Treatment,Mouse" to combine two)
    attrs = String[strip(a) for a in split(want, ","; keepempty = false)]
    isempty(attrs) && return Dict{String,Any}()
    length(attrs) <= 2 || throw(BoardSpecError(
        "compareBy takes at most two attributes (the board combines them); got $(length(attrs))"))
    # injectable for the same reason `pops` is: the accept/reject rules are testable without a project
    # on disk. Production passes nothing and gets the project's own images.
    have = attrs_available
    if have === nothing
        imgs = CciaImage[]
        for s in proj._sets, img in images(s); push!(imgs, img); end
        have = String[String(p.first) for p in attr_value_counts(imgs)]
    end
    for a in attrs
        a in have && continue
        # "differs only in case" hint — the same courtesy `channel_indices` pays for channel names,
        # and for the same reason: one experiment shipped `mem-TOM` and `mem-Tom`, and a caller reading
        # an attribute name out of prose (or its own memory) gets the case wrong long before it gets
        # the word wrong. Without the hint the message is "not an attribute" next to a list containing
        # what looks like the same word.
        near = findfirst(h -> lowercase(h) == lowercase(a), have)
        throw(BoardSpecError(
            "compareBy \"$a\" is not an image attribute in this project. " *
            (near !== nothing ? "Did you mean \"$(have[near])\"? (differs only in case)" :
             isempty(have) ?
             "These images carry no attributes at all, so they can only be compared per image — " *
             "use compareBy \"per_image\" (or annotate the set first)." :
             "Available: $(join(have, ", ")). Use get_image_attributes to see their values.")))
    end
    out = Dict{String,Any}("compareMode" => "by_attr", "compareAttr" => attrs[1])
    length(attrs) == 2 && (out["compareAttr2"] = attrs[2])
    out
end

"""
    expand_board(proj, name, plots; template = "", compare_by = "") -> Dict

Validate a board spec against the project and expand it into a `LayoutEntry` (the value stored under
`layouts["tab:<id>"]`). Throws `BoardSpecError` — with a message naming the bad value and the available
ones — rather than writing a board that would render blank.

A `plot` is a plot-spec id (a summary plot) or a board VIEW key (`BOARD_VIEWS`: the gating strategy,
the track plots, HMM/motif cards, a rendered figure by file name, and the clustering plots). Clustering plots on one board must name the
same run (`popType` + `suffix`), which becomes the board's `shared.clustPopType`/`clustSuffix`. Any plot
may carry a `title` (the slot caption).

`measure_checked`: the caller knows the panel can draw the measure, so the plot's own list isn't asked. For a lead's plot, whose
measure is a column of the images (`leads_plot`).

`resolved_pops` (a vector, optional) collects every population stored under a different path than the
spec named — `{plot, asked, stored}`, see `board_pop_ref` — so the caller can report the substitution.

`compare_by` sets what the board compares ACROSS IMAGES — board-level, because that is where
`useSummaryData` keeps it (the `shared` bag, not per-slot):

  - `""`            leave the frontend default (single-image)
  - `"per_image"`   one series per image
  - `"summarised"`  pool the whole set into one series
  - any other value is an image ATTRIBUTE name (e.g. `"Mouse"`) → `by_attr`, so images sharing a value
    pool into one series labelled by it. Two attributes may be combined as `"Treatment,Mouse"`.

The attribute names are validated against the project's own images, because an attribute that does not
exist groups nothing and the board silently falls back to per-image.
"""
function expand_board(proj::CciaProject, name::AbstractString, plots; template::AbstractString = "",
                      pops::Union{AbstractDict,Nothing} = nothing,
                      compare_by::AbstractString = "",
                      attrs::Union{Vector{String},Nothing} = nothing,
                      clusters::Union{AbstractDict,Nothing} = nothing,
                      image_uids::Union{Vector{String},Nothing} = nothing,
                      figures::Union{Vector{String},Nothing} = nothing,
                      analyses = nothing,
                      measure_checked::Bool = false,
                      resolved_pops::Union{AbstractVector,Nothing} = nothing)
    isempty(strip(String(name))) && throw(BoardSpecError("the board needs a name"))
    plots isa AbstractVector || throw(BoardSpecError("`plots` must be a list"))
    isempty(plots) && throw(BoardSpecError("a board needs at least one plot"))

    cols, rows = board_template_grid(template, length(plots))
    slots = cols * rows
    length(plots) <= slots || throw(BoardSpecError(
        "$(length(plots)) plots do not fit a $(cols)x$(rows) board ($slots slots) — " *
        "use a bigger template or fewer plots"))

    specs = plot_spec_index()
    # `pops` is injectable so the accept/reject rules can be tested without a gated+tracked project on
    # disk; production always passes nothing and gets the picker's own list.
    available = pops === nothing ? board_spec_populations(proj) : pops
    # what a VIEW may name, read only when one asks (both walk every image); injectable like `pops`
    clust_memo = Ref{Any}(clusters)
    img_memo = Ref{Any}(image_uids)
    ctx = (; clusters = () -> clust_memo[] === nothing ? (clust_memo[] = board_spec_cluster_suffixes(proj)) : clust_memo[],
             images = () -> img_memo[] === nothing ? (img_memo[] = _project_image_uids(proj)) : img_memo[],
             figures = () -> figures === nothing ? _project_figure_names(proj) : figures,
             analyses = () -> analyses === nothing ? finished_kept_runs(proj) : analyses,
             resolved = resolved_pops)
    contents = Any[nothing for _ in 1:slots]
    run = nothing          # the board's ONE clustering run, as (popType, suffix)
    for (i, p) in enumerate(plots)
        p isa AbstractDict || throw(BoardSpecError("plots[$i] must be an object"))
        d = Dict{String,Any}(string(k) => v for (k, v) in pairs(p))
        key = _bs_str(get(d, "plot", get(d, "specId", nothing)))
        key = get(BOARD_VIEW_ALIASES, key, key)
        if haskey(BOARD_VIEWS, key)
            contents[i], want = _expand_view(key, d, available, ctx, i)
            if want !== nothing
                run === nothing || run == want || throw(BoardSpecError(
                    "plots[$i]: a board shows ONE clustering run, and an earlier plot already shows " *
                    "$(run[1]) \"$(run[2])\" — put \"$(want[2])\" on its own board"))
                run = want
            end
        elseif haskey(BOARD_VIEWS_UNSUPPORTED, key)
            throw(BoardSpecError("plots[$i]: \"$key\" cannot be authored — $(BOARD_VIEWS_UNSUPPORTED[key])"))
        else
            contents[i] = _expand_plot(specs, available, d, i; resolved = resolved_pops, measure_checked)
        end
    end

    # `shared.scope` decides WHERE the board reads each panel's population selection: "global" (the
    # frontend's default) makes every slot use the board-level `shared.sel` and IGNORE its own `sel`;
    # "local" makes each slot use the one it carries. We write per-slot `sel` — one plot may want
    # different populations from the next — so the board must be told to read them, or an authored board
    # renders with no series until the user picks populations by hand. That is exactly what happened the
    # first time this shipped with an empty `shared`.
    #
    # Only `scope` and the requested comparison are set. Everything else in the bag (poolGroups, vis,
    # the clustering picks) is a frontend default we would only be copying — same rule as omitted `vis`.
    shared = any(c -> c !== nothing && haskey(c["state"], "sel"), contents) ?
        Dict{String,Any}("scope" => "local") : Dict{String,Any}()
    merge!(shared, _compare_state(proj, compare_by; attrs_available = attrs))
    run === nothing || merge!(shared, Dict{String,Any}("clustPopType" => run[1], "clustSuffix" => run[2]))

    Dict{String,Any}(
        "cols" => cols, "rows" => rows,
        "slotAreas" => board_slot_areas(cols, rows),
        "contents" => contents,
        "activeIndex" => 0,
        "shared" => shared)
end

"""
    append_board(doc, name, layout; created_by = nothing) -> (BoardsDoc, Int)

Add ONE board to a document — the add-only half of Decision 1. Never touches an existing tab, so the
id bookkeeping lives here rather than in the route. Throws `BoardSpecError` if the name is taken (the
route turns that into a 409), because two boards with one name is a GUI the user cannot navigate.

The name is stored as `board_display_name` gives it (stripped, entities decoded) — normalised HERE, the
invariant's owner, because the REPL reaches this without the route.

`created_by` is the route's `author_stamp()`, stored on the tab as `createdBy` (a REPL add leaves it
off). It survives later saves: the server passes tabs through and the client keeps each tab object
whole (`frontend/src/stores/analysisTabs.ts`).
"""
function append_board(doc::BoardsDoc, name::AbstractString, layout::AbstractDict; created_by = nothing)
    nm = board_display_name(name)
    for t in doc.tabs
        t isa AbstractDict || continue
        strip(_bs_str(get(t, :name, get(t, "name", nothing)))) == nm &&
            throw(BoardSpecError("a board named \"$nm\" already exists — pick another name"))
    end
    id = max(doc.next_id, length(doc.tabs)) + 1
    tab = Dict{String,Any}("id" => id, "name" => nm)
    created_by === nothing || (tab["createdBy"] = created_by)
    tabs = vcat(doc.tabs, Any[tab])
    layouts = merge(doc.layouts, Dict{String,Any}("tab:$(id)" => layout))
    # `activeId` is deliberately NOT moved to the new board when it names one of the user's boards: this
    # is an additive write into a project they may have open, and stealing their active tab is a
    # modification of their view. When it names NO board (a project with no boards yet, where it is 0)
    # there is nothing to steal, and leaving it dangling opened /analysis on an empty `tab:0` beside the
    # new board (#2948) — so the new board becomes the active one.
    has_active = any(t -> t isa AbstractDict &&
                          _boards_int(get(t, :id, get(t, "id", nothing)), -1) == doc.active_id, doc.tabs)
    active = has_active ? doc.active_id : id
    BoardsDoc(doc.version, tabs, active, id, layouts, doc.present, doc.readable), id
end
