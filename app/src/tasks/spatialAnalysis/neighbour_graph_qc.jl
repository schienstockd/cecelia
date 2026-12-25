# ── spatialAnalysis.cellNeighbours — the neighbour graph's QC ─────────────────────────────────────
#
# Banked by the graph task and re-judged by each consumer (clustRegions, neighbourStats) on the graph it
# loaded: edge findings for a cell-to-cell graph, the grid for a fixed-window one.

# Pure QC helper (unit-tested per docs/MODULES.md): objective graph metrics → advisory findings. The
# unambiguous problems are an empty graph (no edges — usually a radius far below the cell spacing, or
# wrong units), a majority of isolated cells, and a graph too sparse to describe a neighbourhood:
# a mean degree under `SPARSE_GRAPH_MEAN_DEGREE` leaves each cell's composition vector a handful
# of 0/1 steps, and region clustering on it is noise. An unpruned 2D Delaunay graph averages ~6, so
# falling under 3 means the radius is cutting most real contacts. Delaunay is no way out of an edgeless
# radius graph: its links are cut at the same radius, so both isolate the same cells. Counts bank as metrics, not findings.
const SPARSE_GRAPH_MEAN_DEGREE = 3.0

function _neighbours_qc_findings(n_cells::Integer, n_edges::Integer, isolated_frac::Real,
                                 mean_degree::Real = Inf)
    findings = Dict{String,Any}[]
    if n_cells == 0
        push!(findings, qc_finding("warn", "spatial.no_cells", "No cells",
            "The selection had no cells to build a neighbour graph from — check the population."))
    elseif n_edges == 0
        push!(findings, qc_finding("warn", "spatial.no_edges", "No neighbours found",
            "Raise the radius above the cell spacing, or use a kNN graph. On a movie, frames with few cells get no links (kNN: k cells or fewer)."))
    elseif isolated_frac >= 0.5
        push!(findings, qc_finding("warn", "spatial.many_isolated", "Over half of cells have no neighbours",
            "$(round(Int, isolated_frac * 100))% of cells have no links. Raise the radius, or use a kNN graph. On a movie, frames with few cells get none (kNN: k cells or fewer)."))
    elseif mean_degree < SPARSE_GRAPH_MEAN_DEGREE
        md = round(mean_degree; digits = 1)
        push!(findings, qc_finding("warn", "spatial.sparse_graph"; value = md,
                                   detail = Dict{String,Any}("meanDegree" => md)))
    end
    findings
end

# How the runner counted the graph's edges (`spatial_utils.EDGE_COUNT_VERSION`), banked beside nEdges /
# meanDegree so the cohort check never compares counts made two ways (`COHORT_METRIC_VERSIONS`,
# qc_cohort.jl). A runner that predates the marker counted the upper triangle only: version 1.
_edge_count_version(qc::AbstractDict) = Int(get(qc, "edgeCountVersion", 1))

# The same check, re-run by a graph CONSUMER (clustRegions, neighbourStats) on the graph it loaded:
# `m` = the runner's `spatial_utils.graph_metrics` dict (nCells, nEdges = the GRAPH's edges, isolatedFrac,
# meanDegree). Each finding's detail names the graph, since the run's QC is not the graph's own.
function _loaded_graph_findings(m::AbstractDict, graph_suffix::AbstractString)
    get(m, "method", "") == "windows" && return _window_graph_qc_findings(Int(get(m, "nCells", 0)))
    fs = _neighbours_qc_findings(Int(get(m, "nCells", 0)), Int(get(m, "nEdges", 0)),
                                 Float64(get(m, "isolatedFrac", 0.0)), Float64(get(m, "meanDegree", 0.0)))
    for f in fs
        d = get(f, "detail", nothing)
        d isa AbstractDict || (d = Dict{String,Any}())
        d["graphSuffix"] = String(graph_suffix); f["detail"] = d
    end
    fs
end

# A FIXED-WINDOW graph has no edges by design, so the edge findings above don't apply: its QC is the
# grid and how full its tiles are. The one unambiguous problem is no cells at all. Pure (unit-tested).
_window_graph_qc_findings(n_cells::Integer) = n_cells == 0 ?
    [qc_finding("warn", "spatial.no_cells", "No cells",
        "The selection had no cells to lay windows over — check the population.")] : Dict{String,Any}[]

function _write_window_graph_qc!(img, graph_suffix, qc::AbstractDict, on_log)
    n_cells = Int(get(qc, "nCells", 0))
    shape = Int.(collect(get(qc, "gridShape", Int[])))
    write_qc(img, "spatialAnalysis.cellNeighbours", graph_suffix, _window_graph_qc_findings(n_cells);
             metrics = Dict{String,Any}("nCells" => n_cells, "nTiles" => Int(get(qc, "nTiles", 0)),
                                        "occupiedTiles" => Int(get(qc, "occupiedTiles", 0)),
                                        "cellsPerTile" => Float64(get(qc, "cellsPerTile", 0.0))))
    on_log("[QC] window graph: $(n_cells) cell(s) on a $(join(shape, " × ")) grid of " *
           "$(get(qc, "tile", 0)) µm tiles.")
end
