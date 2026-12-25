# ── spatialAnalysis.neighbourStats — pairwise cell-interaction statistics ──────────────
#
# "Who neighbours whom, and is it real?" — the canonical CODEX pairwise interaction readout (Goltsev et
# al., Cell 2018): for a set of populations, the log-odds ratio of observed vs expected contacts between
# every pair in the neighbour graph (positive = selective association, negative = avoidance, e.g. T/B
# avoidance = follicle/PALS segregation), PLUS a permutation test that says whether the pattern is
# distinguishable from a random arrangement of the same cell types over the same graph.
#
# This needs NO regions. Interactions are just a labelling of the shared neighbour graph
# (`spatialAnalysis.cellNeighbours` → `spatialGraph/{suffix}.h5ad`), which this task LOADS rather than
# rebuilding — so the neighbourhood means the same thing here as it does in region clustering and the
# graph parameters are not duplicated across task specs. Output is a FLAT table (Decision 9) in a
# per-image spatialStats sidecar, read by the interaction heatmap and MCP.
#
# `shufflePops` (optional) switches to the CONDITIONAL null: labels are shuffled only among those
# populations, the rest stay fixed — e.g. CD69+ vs CD69− T cells shuffled, target cells in place, asks
# whether the CD69+ ones sit next to the targets more than T cells in general do. Tissue zoning cancels
# because both compared groups share the same positions (statistics in `pairwise_contact_logodds`).
#
# `keepPositionAlong` (optional, one per-cell column + `positionBinWidth`) switches to the STRATIFIED
# null: labels trade places only within bins of that column (e.g. distance to a region edge), so two
# populations that both follow the gradient are not called associated for that alone
# (stratified_null.jl).
#
# Division of labour (docs/ARCHITECTURE.md): Julia resolves the populations → per-segment (label →
# basis code) via `pop_df` (so membership composes with gating across poptypes), and names the graph.
# Python (`cell_neighbour_stats_run.py`) loads the graph, joins the codes onto its nodes by
# (valueName, label), and computes the log-odds + permutation z/p (`spatial_utils`). squidpy/CODEX
# attribution in `spatial_utils.pairwise_contact_logodds` + THIRD_PARTY.md.

using DataFrames: DataFrame, nrow, eachrow

struct NeighbourStats <: CciaTask end
register_builtin_task!("spatialAnalysis.neighbourStats", NeighbourStats(); spec = joinpath(@__DIR__, "neighbourStats.json"))

Base.@kwdef struct NeighbourStatsParams
    basisPops::Vector{String}   = String[]
    statsSuffix::String         = "default"
    graphSuffix::String         = "default"
    nPermutations::Int          = 1000
    shufflePops::Vector{String} = String[]
    keepPositionAlong::Vector{String} = String[]   # one per-cell column → the stratified null
    positionBinWidth::Float64   = 25.0
end

function parse_neighbour_stats_params(d::AbstractDict)::NeighbourStatsParams
    NeighbourStatsParams(;
        basisPops     = _str_list(d, "basisPops"),
        statsSuffix   = string(get(d, "statsSuffix", "default")),
        graphSuffix   = string(get(d, "graphSuffix", "default")),
        nPermutations = Int(get(d, "nPermutations", 1000)),
        shufflePops   = _str_list(d, "shufflePops"),
        keepPositionAlong = _str_list(d, "keepPositionAlong"),
        positionBinWidth  = Float64(get(d, "positionBinWidth", 25.0)))
end

# Pure: the basis names the shuffle covers, from the shuffle pops' own pooled `pop_df` rows (named by
# `_basis_name`, as `_basis_segments` names the basis). → (names, nothing) or (nothing, error message).
function _shuffle_basis(basis::AbstractVector{<:AbstractString}, shuffle_df::DataFrame)
    nrow(shuffle_df) == 0 && return (nothing, "no cells in the shuffled populations")
    shuffled = sort(unique(_basis_name(String(r.value_name), String(r.pop)) for r in eachrow(shuffle_df)))
    missing_ = setdiff(shuffled, basis)
    isempty(missing_) || return (nothing, "shuffled populations must also be in Populations: $(join(missing_, ", "))")
    length(shuffled) < 2 && return (nothing, "shuffle at least 2 populations (got $(join(shuffled, ", ")))")
    (shuffled, nothing)
end

# Pure QC helpers (unit-tested per docs/MODULES.md). Advisory only — never gates.
# `coverage` = the fraction of GRAPH nodes that fell into one of the selected populations. A low value
# means the graph was built over a much wider cell set than the analysis asks about, so most of each
# neighbourhood is unlabelled and the pairwise counts rest on a small slice of the graph.
function _neighbour_stats_findings(n_cells::Integer, n_edges::Integer,
                                   coverage::Real = 1.0, n_significant::Integer = -1)
    n_cells == 0 && return [qc_finding("warn", "spatial.no_cells", "No cells",
        "No cells in the selected populations — check the population basis.")]
    n_edges == 0 && return [qc_finding("warn", "spatial.no_edges", "No neighbours found",
        "No contacts between the selected populations in this graph — rebuild the neighbour graph with a larger radius (or k), or select populations that are actually adjacent. On a movie, frames with few cells have no links (kNN: k cells or fewer).")]
    findings = Dict{String,Any}[]
    if coverage < 0.1
        push!(findings, qc_finding("warn", "spatial.low_coverage",
            "Populations cover little of the graph",
            "Rebuild the neighbour graph over these populations, or read the result as covering that subset only.";
            detail = "$(round(Int, coverage * 100))% of graph cells are in the selected populations"))
    end
    n_significant == 0 && push!(findings, qc_finding("warn", "spatial.none_significant",
        "No interaction beat chance",
        "Treat the log-odds as descriptive, or rebuild the graph with a larger radius (or k)."))
    findings
end

# The loaded graph's own QC, re-judged here with the graph task's check (`_neighbours_qc_findings`, same
# `SPARSE_GRAPH_MEAN_DEGREE`): log-odds on a sparse graph rest on a handful of contacts per cell. Pure:
# the runner's QC dict → findings, skipping any code the stats findings already report. A QC without
# `graphEdges` (the runner's early no-coverage exit) carries no graph metrics → none.
function _neighbour_stats_graph_findings(qc::AbstractDict, stats_findings::AbstractVector,
                                         graph_suffix::AbstractString)
    haskey(qc, "graphEdges") || return Dict{String,Any}[]
    have = Set(String(f["code"]) for f in stats_findings)
    m = merge(Dict{String,Any}(qc), Dict{String,Any}("nEdges" => qc["graphEdges"]))   # graph's, not pairs'
    filter(f -> !(String(f["code"]) in have), _loaded_graph_findings(m, graph_suffix))
end

function _run_task(::NeighbourStats, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)
    p = parse_neighbour_stats_params(params)
    isempty(p.basisPops) && (on_log("[ERROR] neighbourStats: select ≥2 populations"); return nothing)
    on_progress(1, 3)

    # the graph is a REQUIRED input, not something this task builds — fail with the available names
    # rather than silently falling back to a graph of its own (that fallback is the divergence this
    # design removes; see cellNeighbours.jl).
    graph_path = img_spatial_graph_path(img, p.graphSuffix)
    if !isfile(graph_path)
        have = img_spatial_graph_suffixes(img)
        on_log("[ERROR] neighbourStats: no neighbour graph \"$(p.graphSuffix)\" for this image — " *
               (isempty(have) ? "run 'Neighbour graph' first" : "available: $(join(have, ", "))"))
        return nothing
    end
    # contacts need cell-to-cell edges; a window graph has none (`region_graph_kind`, clustRegions/graph.jl)
    region_graph_kind(graph_path) === :window && (on_log("[ERROR] neighbourStats: graph \"$(p.graphSuffix)\" " *
        "is a fixed-window graph, which has no contacts — pick a cell-to-cell graph"); return nothing)

    # pops may mix types (gates, clusters, regions, tracked cells) — pop_df_multi resolves each
    # under its own type; set-scope form carries uID (shared _basis_segments).
    df = pop_df_multi([img], [img.uid], p.basisPops; pop_cols = String[], granularity = :cell)
    nrow(df) == 0 && (on_log("[ERROR] neighbourStats: no cells for pops=$(p.basisPops)"); return nothing)
    basis, segments = _basis_segments([img], df)
    length(basis) < 2 &&
        (on_log("[ERROR] neighbourStats: need ≥2 populations for pairwise stats (got $(basis))"); return nothing)

    shuffle = String[]
    if !isempty(p.shufflePops)
        sdf = pop_df_multi([img], [img.uid], p.shufflePops; pop_cols = String[], granularity = :cell)
        names_, err = _shuffle_basis(basis, sdf)
        err === nothing || (on_log("[ERROR] neighbourStats: $err"); return nothing)
        shuffle = names_
    end

    stratify, serr = stratify_param(img, p.keepPositionAlong, p.positionBinWidth)
    serr === nothing || (on_log("[ERROR] neighbourStats: $serr"); return nothing)

    stats_path = img_stats_path(img, p.statsSuffix)
    qc_out_path = joinpath(task_run_dir(img._dir), "neighbour_stats_qc.json")
    on_log("[INFO] neighbourStats: graph=$(p.graphSuffix) basis=$(basis) permutations=$(p.nPermutations)" *
           (isempty(shuffle) ? "" : " shuffle=$(shuffle)") *
           (stratify === nothing ? "" : " keep position along $(stratify["column"]) (bin $(p.positionBinWidth))") *
           " → $(p.statsSuffix)")
    on_progress(2, 3)

    task_params = Dict{String,Any}(
        "graphPath" => graph_path, "graphSuffix" => p.graphSuffix,
        "segments" => segments, "basis" => basis,
        "statsPath" => stats_path,
        "nPermutations" => p.nPermutations,
        "randomState" => 0,
        "shufflePops" => shuffle,
        "qcOutPath" => qc_out_path)
    if stratify !== nothing
        task_params["stratify"] = stratify
        task_params["propsPaths"] = Dict{String,Any}(vn => img_label_props_path(img, vn) for vn in img_value_names(img))
    end

    ok = run_py("tasks/spatialAnalysis/cell_neighbour_stats_run.py", task_params, task_run_dir(img._dir);
                on_log = on_log, on_progress = on_progress, on_process = on_process)
    ok || (on_log("[ERROR] neighbourStats: Python runner failed"); return nothing)

    try
        qc = JSON3.read(read(qc_out_path, String), Dict{String,Any})
        n_cells = Int(get(qc, "nCells", 0)); n_edges = Int(get(qc, "nEdges", 0))
        mean_degree = Float64(get(qc, "meanDegree", 0.0))
        coverage    = Float64(get(qc, "coverage", 1.0))
        n_sig       = Int(get(qc, "nSignificant", -1))
        findings = _neighbour_stats_findings(n_cells, n_edges, coverage, n_sig)
        append!(findings, _neighbour_stats_graph_findings(qc, findings, p.graphSuffix))
        append!(findings, _stratified_null_findings(get(qc, "fixedShare", nothing)))
        metrics = Dict{String,Any}("nCells" => n_cells, "nEdges" => n_edges,
                                   "meanDegree" => mean_degree, "coverage" => coverage,
                                   "nSignificant" => n_sig,
                                   "edgeCountVersion" => _edge_count_version(qc))
        haskey(qc, "nStrata") && merge!(metrics, Dict{String,Any}(
            "nStrata" => Int(qc["nStrata"]), "fixedShare" => Float64(qc["fixedShare"])))
        write_qc(img, "spatialAnalysis.neighbourStats", p.statsSuffix, findings; metrics = metrics)
        on_log("[QC] interactions over $(n_cells) cell(s), $(n_edges) contact(s)" *
               (n_sig >= 0 ? ", $(n_sig) pair(s) beat chance." : "."))
    catch e
        on_log("[QC] could not compute neighbourStats QC: $e")
    end
    on_progress(3, 3)

    on_log("[INFO] neighbourStats done → $(basename(stats_path))")
    Dict{String,Any}("statsPath" => stats_path, "basis" => length(basis), "graphSuffix" => p.graphSuffix)
end
