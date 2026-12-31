# Cohort QC — aggregate the per-image objective metrics banked by `write_qc` (qc.jl) across a
# CciaSet, so a run producing far fewer cells/tracks than its cohort surfaces as an outlier. This is
# the cohort-relative layer QC-PROCESS.md §3 calls for: it READS through `read_qc` (never recomputes
# a metric), aggregates over the set's INCLUDED images, and writes a per-set summary sidecar
#   {proj}/1/{set_uid}/qc/cohort/{funName}/{valueName}.json
# — the source for the morning summary and the MCP get_qc_metrics cohort view.
#
# Advisory only, like the rest of qc.jl: cohort stats never block a task. Cohort membership = the
# set's `included` images; fewer than `_COHORT_MIN_N` values ⇒ stats reported, nothing flagged (you
# can't call an outlier without a cohort to compare against). Recompute-from-current-data on demand,
# so there is no stale state to invalidate when images are added/excluded/re-processed.

using Statistics: mean, std, median

const _COHORT_MIN_N = 3
# Modified z-score cutoff (Iglewicz & Hoaglin 1993, "How to Detect and Handle Outliers"): |Mᵢ| > 3.5
# is their recommended default. Robust — a single outlier doesn't inflate the scale and hide itself
# the way mean/SD does, so a clear anomaly flags even at n=3 (mean/SD needs n≥6 for a lone point to
# reach 2σ). See docs/ai-assist/QC-PROCESS.md §3.
const _COHORT_MODZ_THRESHOLD = 3.5
# When MAD==0 (≥half the values identical → no robust scale), flag a value that departs from the
# constant median by at least this fraction of the median magnitude. 0.5 = 50% (100 vs a 800 cohort
# flags; 801 vs 800 doesn't). See _cohort_outliers.
const _COHORT_MAD0_REL = 0.5

# The objective metrics banked today (segment/measure/tracking tasks → qc.jl). Drives the default
# cohort pass so a caller need only name the (fun, value_name) to aggregate. A second producer just
# adds an entry here.
const COHORT_METRICS = Dict{String,Vector{String}}(
    # a legacy migration: how many segmentations came across. Cohort-comparable because a batch of
    # legacy images migrated together should carry comparable segmentation counts — one that came
    # across with far fewer is a migration that half-failed rather than a biological difference.
    "importImages.migrateLegacy" => ["nSegmentations"],
    # drift correction: movies acquired in one session on one stage should register comparably, so
    # the image whose registration disagreed with itself (`residualPx`) or whose canvas had to grow
    # far more than its peers (`canvasExpansion`) is exactly what a cohort check should surface —
    # neither is visible from the image alone without knowing what normal looks like for that set.
    # `smoothedAwayPx`: motion left in by the trajectory smoothing, absent when it was off.
    "cleanupImages.driftCorrect" => ["residualPx", "canvasExpansion", "maxDriftPx",
                                     "maxAngleDeg", "smoothedAwayPx"],
    # flow-based per-pixel registration: peakFlowPx / meanFlowPx are directly
    # cohort-comparable — a movie whose per-pixel deformation the aligner
    # measured much larger than its peers is unusual (worth a second look at
    # sample motion during that acquisition). meanFrameCorrelation is the
    # post-warp reference-vs-warped pearson averaged over t: a movie whose flow
    # correlated its frames back to the reference far worse than peers is one
    # where the estimator is not converging.
    "cleanupImages.flowRegister" => ["peakFlowPx", "meanFlowPx", "meanFrameCorrelation"],
    "editImages.register"        => ["worstResidualUm", "minTissueCovered", "minTissueRetained"],
    # slides prepared alike carry alike numbers of sections; one that split into far fewer (or far
    # more) is a threshold that missed faint sections or cut one apart
    "editImages.splitTissues"    => ["nTissues"],
    "segment.cellpose"           => ["nCells"],
    "segment.coastal"            => ["nCells"],
    "segment.importLabels"       => ["nCells"],
    # `maxClippedCellFrac`: the worst channel's share of cells with clipped voxels (qc/clipped_cells.jl)
    # — an acquisition property like the import's clipping metrics, so an image far above its session
    # peers is the relative signal its info-only finding leaves to the cohort.
    "segment.measureLabels"      => ["nCells", "maxClippedCellFrac"],
    "segment.afCells"            => ["nCorrected", "sameDyeAfter"],
    # optical-flow training: one model per image, so the cohort question is whether a movie trained
    # like its peers. `finalLoss` is only comparable within a set trained at the same weights and
    # epochs — which is the normal case, since one parameter set per set is the rule — and
    # `lossDrop` (start/end ratio) is the scale-free companion for when it is not.
    # valLossDrop is the cohort-comparable one: `lossDrop` is measured on the training frames, so it
    # can be high across a whole cohort of models that all memorised.
    "opticalFlow.train"          => ["finalLoss", "lossDrop", "valFinalLoss", "valLossDrop",
                                     "epochs"],
    # skeleton branching per image (docs/todo/BRANCHING_PLAN.md): nBranches is the primary count;
    # meanBranchLength flags an image whose skeleton is far more/less fragmented than its peers.
    # `anisotropy` (0 = uniform, 1 = non-uniform) is only banked when the anisotropy pass ran, so
    # images that skipped it are simply absent from that metric's cohort rather than zero-valued.
    # It is also the per-image structure readout plotted against behaviour composition — see
    # docs/todo/SPATIAL_ANISOTROPY_PLAN.md Decision 6.
    "segment.branching"          => ["nBranches", "meanBranchLength", "anisotropy"],
    "tracking.bayesian_tracking" => ["nTracks", "meanTrackLength", "nTrackedCells"],
    # `msdSlope` and `persistenceLag` are the celltrackR diagnostics worth comparing ACROSS images:
    # one movie of the same experiment whose motion reads as confined while its peers are random
    # walks, or whose directional memory is three times longer, is a tracking or acquisition
    # difference, not biology. `driftP` is deliberately NOT here — a p-value is not a quantity to
    # take a median of, and the drift verdict is already a per-image finding. `furthM`/`furthP` (the
    # Fürth fit) don't depend on track length, so they compare where msdSlope can't; `furthSigma` is
    # the localisation noise floor — one movie far noisier than its peers is a segmentation difference.
    # `motionDims` (2 or 3) is categorical, not a quantity: it goes through `_cohort_minority`, not the
    # median/MAD test (see COHORT_CATEGORICAL). Speed, angle and every live.track.* measure are computed
    # in that many dimensions, so a set whose images were measured in 2D and 3D compares numbers that
    # aren't comparable — and `dims = "auto"` decides per image, so a set mixes them silently.
    "tracking.track_measures"    => ["nTracks", "meanSpeed", "meanDisplacement",
                                     "msdSlope", "persistenceLag", "furthM", "furthP", "furthSigma",
                                     "motionDims"],
    # manual track correction: `fracCellsEdited` is the cohort-comparable one — images from one
    # experiment tracked with one parameter set should need comparable hand-correction, so the movie
    # that needed three times as much is either a worse acquisition or a tracking setting that does
    # not suit it. A raw op count is not comparable (it scales with how patient the user was).
    "tracking.correct"           => ["fracCellsEdited", "nCellsReassigned", "nTracksAfter"],
    "tracking.update_tracks"     => ["fracCellsEdited", "nCellsReassigned", "nTracksAfter"],
    # manual label correction: `fracLabelsEdited` for the same reason `fracCellsEdited` is above —
    # comparable across images acquired the same way. `nPixelsRewritten` is the raw effort proxy.
    "segment.correct"            => ["fracLabelsEdited", "nLabelsRemoved", "nPixelsRewritten"],
    "segment.update_measures"    => ["fracCellsEdited", "nEdits"],
    # clustering is set-scope (one run over all images); per-image QC records how each image's points
    # landed, so cohort stats flag an image that collapsed into far fewer clusters / one dominant
    # cluster than its peers (a batch/normalisation outlier). See qc.jl write_cluster_qc!.
    "clustPops.cluster"          => ["nCells", "nClusters", "largestClusterFrac"],
    "clustTracks.cluster"        => ["nTracks", "nClusters", "largestClusterFrac"],
    # HMM (set-scope, one joint fit): per image, how its cells distributed over the states — an image
    # that collapsed to one state / a very different dominant-state fraction is an outlier.
    "behaviour.hmm_states"       => ["nDecoded", "nStates", "dominantStateFrac"],
    "behaviour.hmm_transitions"  => ["nTransitions", "nDistinctTransitions"],
    "behaviour.motif_discovery"  => ["nCells", "nAssignedCells", "nClasses", "medianConfidence"],
    # spatial neighbour graph (per image): edge count + mean degree flag an image whose graph is far
    # sparser/denser than its peers (a radius/density outlier). See spatialAnalysis/cellNeighbours.jl.
    "spatialAnalysis.cellNeighbours" => ["nCells", "nEdges", "meanDegree"],
    "spatialAnalysis.neighbourStats" => ["nCells", "nEdges", "meanDegree"],
    # spatial pattern: an image whose smallest target is far smaller than its peers' reads noisier,
    # and one where every other image differs from random placement but this one doesn't is worth a look
    "spatialAnalysis.spatialPattern" => ["nTargetMin", "nSignificant"],
    # proximity profile: a structure far smaller than its peers', or a thin band, reads noisier
    # an edge run measures from a region edge, not structure cells (its nStructureCells is 0 by
    # construction): `nPlaced`, the counted cells the edge placed, is its "how much was measured"
    "spatialAnalysis.proximityProfile" => ["nStructureCells", "minBandCells", "nPlaced"],
    "spatialAnalysis.detectAggregates" => ["nCells", "nAggregates", "fracAggregated"],
    "spatialAnalysis.cellContacts"     => ["nCellsA", "nContacts", "fracInContact"],
    "spatialAnalysis.contactsMeshes"   => ["nCellsA", "nContacts", "fracInContact"],
    "spatialAnalysis.aggregatesMeshes" => ["nCells", "nAggregates", "fracAggregated"],
    # region edge: a region in far more pieces, or far fewer cells inside, than its peers' is worth a look
    "spatialAnalysis.regionEdge"       => ["nRegionCells", "fracInside", "fracInSmallPieces"],
    # ROI discovery: an image whose mask covers far more of the volume than its peers is thresholding
    # bleed-through, and one with far more/fewer ROIs is worth a look (ROI_TRIAGE_PLAN §4).
    "spatialAnalysis.roiDiscovery"     => ["nCandidates", "nRois", "maskCoverage"],
    # region clustering (set-scope, one run): per-image region distribution — an image collapsed to
    # one region / a very different dominant-region fraction is an outlier. See clustRegions/cluster.jl.
    # A Blended run on a window graph adds, per image, how often the cell vote overrode windows that all
    # agree (`interiorFlipFrac`) and how speckled the cells' regions are: an image far above its peers
    # is where the vote fights the window clustering (REGION_WINDOWS_PLAN.md kill criteria). Absent on
    # cell graphs and Nearest window runs, so those images simply sit out these two.
    "clustRegions.cluster"           => ["nCells", "nClusters", "largestClusterFrac",
                                         "interiorFlipFrac", "speckleBlended"],
    # lens query: an image whose cells mostly score high against a lens from elsewhere holds a lot of
    # "places like this"; nScored drops where the region run left cells out. See clustRegions/lensQuery.jl.
    "clustRegions.lensQuery"         => ["nScored", "nStrong"],
    # import: nChannels/nZ/nT for every image — an odd channel count / dimensionality vs peers means
    # the wrong file was imported or the acquisition was misconfigured. Banked by qc.jl import_metrics.
    # `nChannelsSaturated`/`maxClippedFrac` describe the ACQUISITION rather than a parameter, so they
    # are comparable across a set shot in one session — an image clipping far more than its peers is a
    # real gain/expression difference. See qc.jl saturation_metrics.
    "importImages.omezarr"           => ["nChannels", "nZ", "nT", "nChannelsSaturated",
                                         "maxClippedSignalFrac", "maxClippedFrac",
                                         # Sparsity per acquisition
                                         # (CORRECTION_QC_PLAN.md Q-M4). `maxZeroFrac` surfaces an
                                         # image whose sparsest channel is far sparser than its
                                         # peers — the cohort question the raw threshold cannot
                                         # answer. `minSignalFrac` is the complement, so a
                                         # cohort-outlier check can trigger from either direction.
                                         # Both banked whether or not the photon-limited finding
                                         # fired, matching the saturation split above.
                                         "maxZeroFrac", "minSignalFrac",
                                         # `nPyramidLevels` catches a re-import of one image at a
                                         # different depth from its peers (usually a user leaving the
                                         # default in place). `deepestGridTiles` catches a chunk-shape
                                         # difference the level count alone would hide.
                                         "nPyramidLevels", "deepestGridTiles",
                                         # Depth / time trend of the brightest signal (qc/profile.jl):
                                         # one movie fading or changing with depth far more than its
                                         # session peers is a setting or a prep difference.
                                         "maxSignalFade", "maxDepthChange"],
    # AF correction: both metrics describe the ACQUISITION, which is what makes them comparable across a
    # set shot in one session. `saturatedFrac` is the fraction of input voxels clipped at the sensor —
    # measured across the nine kSUFux movies it spanned 0.001% to 0.018%, a 13x spread at identical
    # settings, so the outlier is a real difference in gain or expression rather than a parameter
    # someone typed. `levelsUsedFrac` says how coarsely the corrected channel ends up quantised.
    #
    # There is deliberately no `ceiling` here. It was carried as a cohort metric to catch two images
    # drifting onto different intensity scales, on the reasoning that the corrected output was
    # `ratio / ceiling * rescale`. The output is now in input counts — no ceiling, nothing derived
    # per image to drift. (And the premise was weak anyway: acquisition drift means intensities are not
    # comparable between intravital movies regardless of what this task does.)
    "cleanupImages.afCorrect"        => ["saturatedFrac", "levelsUsedFrac", "maxBleedthrough"],
)

# Metric keys that name a CATEGORY (a setting the run resolved), not a quantity. A median and MAD
# mean nothing for them, and the relative-departure fallback is asymmetric (with 2s in the majority a
# 3 flags; with 3s in the majority a 2 doesn't). What matters is whether the set agrees, so these go
# through `_cohort_minority`: every image that differs from the most common value is flagged.
const COHORT_CATEGORICAL = Set{String}(["motionDims"])

# Metrics whose DEFINITION changed, so a set re-run in part holds numbers counted two ways. Each entry
# names the marker key the task banks beside them (absent = `legacy`, banked before the marker existed)
# and the metrics the change affects. An image whose marker is older than the newest in the set is left
# out of those metrics' comparison and flagged to re-run instead (`cohort.stale`): comparing the two
# would flag an image, or hide one, only because of when it ran. The other metrics still compare.
# Neighbour graphs: `graph_metrics` counted a kNN graph's upper triangle only (version 1), missing about
# a fifth of the edges and reporting a mean degree of exactly k; it then counted undirected edges (2).
# From 3 the graph also links the cells of frames with few cells (`spatial_utils.EDGE_COUNT_VERSION`).
const COHORT_METRIC_VERSIONS = Dict{String,Any}(
    fun => (key = "edgeCountVersion", legacy = 1.0, metrics = ["nEdges", "meanDegree"])
    for fun in ("spatialAnalysis.cellNeighbours", "spatialAnalysis.neighbourStats"))

"""
    register_cohort_metrics!(fun_name, keys) -> Vector{String}

Declare the cohort-comparable metric keys a task banks, so `get_cohort_qc` / the `/api/qc/cohort` route
can run on `fun_name`. Built-ins are listed in `COHORT_METRICS` above; **custom modules call this at
registration time** to opt their QC into cohort checks (mirrors `register_task!`). Idempotent.
"""
function register_cohort_metrics!(fun_name::AbstractString, keys::AbstractVector)::Vector{String}
    COHORT_METRICS[String(fun_name)] = String[String(k) for k in keys]
end

"""
    cohort_parts(fun_name) -> Vector{String}

For a composite task with no cohort metrics of its own (`segment.cellposeMeasure` runs
`segment.cellpose` → `segment.measureLabels`), the steps that bank them: its QC is banked under those
names. Empty for a task with its own metrics, a non-composite or an unknown name.
"""
function cohort_parts(fun_name::AbstractString)::Vector{String}
    haskey(COHORT_METRICS, fun_name) && return String[]
    filter(s -> haskey(COHORT_METRICS, s), get(COHORT_COMPOSITE_STEPS, String(fun_name), String[]))
end

# Composite fun → its declared step names. Filled from above, like `COHORT_METRICS`: the task framework
# records a composite's steps when it registers it (`_register_cohort_composite!`, task/registry.jl), so
# `cohort_parts` answers without reaching up into the task layer to resolve the name.
const COHORT_COMPOSITE_STEPS = Dict{String,Vector{String}}()

register_cohort_composite!(fun_name::AbstractString, steps::AbstractVector) =
    (COHORT_COMPOSITE_STEPS[String(fun_name)] = String[String(s) for s in steps])
unregister_cohort_composite!(fun_name::AbstractString) = (delete!(COHORT_COMPOSITE_STEPS, String(fun_name)); nothing)

# The no-metrics message, naming a composite's steps when it has them (the route's 400 and the
# Julia API's error say the same thing).
function cohort_no_metrics_message(fun_name::AbstractString)::String
    parts = cohort_parts(fun_name)
    isempty(parts) && return "No cohort metrics for fun '$fun_name'"
    "No cohort metrics for fun '$fun_name' — its steps bank them; ask for $(join(parts, " or "))"
end

# Pure: robust outlier detection. Two regimes:
#  • MAD > 0 — modified z-score (Iglewicz & Hoaglin): Mᵢ = 0.6745·(xᵢ − median)/MAD, flag |Mᵢ| ≥
#    threshold. Robust: one bad image doesn't inflate the scale and mask itself, so a clear outlier
#    flags even at n=3. Outlier entry: {value, z}.
#  • MAD == 0 — DEGENERATE: ≥ half the values are EXACTLY the median, so there is no robust scale
#    (the mean-abs-dev fallback is magnitude-blind at small n — the odd-one-out gets the same z
#    whether it differs by 1 or 700, which is why [800,800,100] never flagged). Judge by RELATIVE
#    departure instead: flag a value that departs ≥ `_COHORT_MAD0_REL` of the median magnitude.
#    Catches 100-vs-800 (0.88), ignores 801-vs-800 (0.001). Outlier entry: {value, relDev}.
# all-identical ⇒ nothing flagged either way. Returns (; n, median, mad, mean, sd, outliers).
# `mean`/`sd` are reported for human context. Unit-tested directly.
function _cohort_outliers(values_by_uid::AbstractDict, threshold::Real = _COHORT_MODZ_THRESHOLD)
    uids = collect(keys(values_by_uid))
    vals = Float64[values_by_uid[u] for u in uids]
    n = length(vals)
    n == 0 && return (; n = 0, median = 0.0, mad = 0.0, mean = 0.0, sd = 0.0, outliers = Dict{String,Any}())
    med = median(vals); μ = mean(vals)
    sd  = n < 2 ? 0.0 : std(vals)
    n < _COHORT_MIN_N &&
        return (; n = n, median = round(med; digits = 3), mad = 0.0,
                  mean = round(μ; digits = 3), sd = round(sd; digits = 3), outliers = Dict{String,Any}())
    mad = median(abs.(vals .- med))
    outliers = Dict{String,Any}()
    if mad > 0
        for (u, v) in zip(uids, vals)
            z = 0.6745 * (v - med) / mad
            abs(z) >= threshold &&
                (outliers[string(u)] = Dict{String,Any}("value" => v, "z" => round(z; digits = 2)))
        end
    else
        scale = max(abs(med), 1.0)                # avoid div-by-zero when the constant level is 0
        for (u, v) in zip(uids, vals)
            rel = abs(v - med) / scale
            rel >= _COHORT_MAD0_REL &&
                (outliers[string(u)] = Dict{String,Any}("value" => v, "relDev" => round(rel; digits = 2)))
        end
    end
    (; n = n, median = round(med; digits = 3), mad = round(mad; digits = 3),
       mean = round(μ; digits = 3), sd = round(sd; digits = 3), outliers = outliers)
end

# Pure: for a CATEGORICAL metric (COHORT_CATEGORICAL), flag every image whose value differs from the
# most common one. A tie for most common flags every image, since no value is "the set's". Fewer than
# `_COHORT_MIN_N` values flags nothing, as for `_cohort_outliers`. Returns the same shape as
# `_cohort_outliers`, so the sidecar, the lab-log lines and the frontend need no special case:
# `median` carries the most common value (`nothing` on a tie), `mad`/`mean`/`sd` are 0, and an
# outlier entry is `{value, majority}`. Unit-tested directly.
function _cohort_minority(values_by_uid::AbstractDict)
    n = length(values_by_uid)
    counts = Dict{Float64,Int}()
    for v in values(values_by_uid); counts[v] = get(counts, v, 0) + 1; end
    top = isempty(counts) ? 0 : maximum(values(counts))
    modes = [v for (v, c) in counts if c == top]
    majority = length(modes) == 1 ? only(modes) : nothing
    outliers = Dict{String,Any}()
    if n >= _COHORT_MIN_N && length(counts) > 1
        for (u, v) in values_by_uid
            v == majority && continue
            outliers[string(u)] = Dict{String,Any}("value" => v, "majority" => majority)
        end
    end
    (; n = n, median = majority, mad = 0.0, mean = 0.0, sd = 0.0, outliers = outliers)
end

# Pure: the images whose definition marker is older than the newest one in the set, as
# `{uid => {value, current}}` (`current` = that newest). Empty when every image agrees, or no image
# banked anything. Unit-tested directly.
function _cohort_stale(versions_by_uid::AbstractDict)
    stale = Dict{String,Any}()
    isempty(versions_by_uid) && return stale
    current = maximum(values(versions_by_uid))
    for (u, v) in versions_by_uid
        v < current && (stale[string(u)] = Dict{String,Any}("value" => v, "current" => current))
    end
    stale
end

# Each included image's definition marker for `fun_name` (`COHORT_METRIC_VERSIONS`): its banked value,
# or `legacy` when it banked the gated metrics without one. Images that banked none of the gated
# metrics (no QC doc, or a fixed-window graph's grid QC) are absent: there is nothing to keep apart.
function _cohort_versions(imgs, fun_name, value_name, ver)
    out = Dict{String,Float64}()
    for img in imgs
        all(mk -> isnothing(_read_metric(img, fun_name, value_name, mk)), ver.metrics) && continue
        v = _read_metric(img, fun_name, value_name, ver.key)
        out[img.uid] = isnothing(v) ? Float64(ver.legacy) : v
    end
    out
end

# A categorical value as text: 2.0 → "2" (banked ints come back as Float64 through `_read_metric`).
_cohort_category(v) = (v isa Real && isinteger(v)) ? string(Int(v)) : string(v)

# Read one banked metric value from an image's (fun, vn) QC doc; `nothing` if absent/non-numeric.
function _read_metric(img::CciaImage, fun_name, value_name, metric_key)
    doc = read_qc(img, fun_name, value_name)
    isnothing(doc) && return nothing
    m = get(doc, :metrics, nothing)
    (m isa AbstractDict) || return nothing
    v = get(m, Symbol(metric_key), nothing)
    (v isa Real && !(v isa Bool)) ? Float64(v) : nothing
end

cohort_qc_dir(set::CciaSet) = joinpath(set._dir, QC_DIRNAME, "cohort")
cohort_qc_path(set::CciaSet, fun_name::AbstractString, value_name::AbstractString = VERSIONED_DEFAULT_VAL) =
    joinpath(cohort_qc_dir(set), string(fun_name), _qc_vn(value_name) * ".json")

"""
    cohort_qc!(set, fun_name, value_name, metric_keys; threshold=3.5) -> Dict

Aggregate the named banked metrics across the set's INCLUDED images and write the cohort summary
sidecar. Returns the summary doc `{funName, valueName, nIncluded, metrics}` where each metric maps to
`{n, median, mad, mean, sd, threshold, outliers}` (outliers by robust modified z-score; `threshold`
is its cutoff). A categorical metric (`COHORT_CATEGORICAL`) flags every image that differs from the
most common value instead (`_cohort_minority`). Advisory; recomputes from current data so it's safe
to call any time.
"""
# PURE → unit-tested. One image's cohort-outlier finding for a metric, from its `_cohort_outliers`
# entry (`{value, z}` when MAD>0, `{value, relDev}` when MAD==0) or its `_cohort_minority` entry
# (`{value, majority}`, a categorical metric) + the cohort median. Brief +
# actionable (short = the problem, long = the action, numbers in `detail`).
function _cohort_finding(metric::AbstractString, entry::AbstractDict, med)
    val = get(entry, "value", nothing)
    dir = (val isa Real && med isa Real) ? (val < med ? "below" : "above") : "from"
    detail = Dict{String,Any}("metric" => string(metric), "value" => val, "median" => med)
    haskey(entry, "z")      && (detail["z"] = entry["z"])
    haskey(entry, "relDev") && (detail["relDev"] = entry["relDev"])
    # An image counted by an older definition is left out of the comparison, not judged by it.
    if haskey(entry, "current")
        detail["current"] = entry["current"]
        return qc_finding("warn", "cohort." * string(metric); key = "cohort.stale",
            metric = metric, value = _cohort_category(val), detail = detail)
    end
    # A categorical metric differs from the set rather than sitting above or below it.
    if haskey(entry, "majority")
        maj = entry["majority"]
        detail["majority"] = maj
        return qc_finding("warn", "cohort." * string(metric); key = "cohort.mixed",
            metric = metric, value = _cohort_category(val), detail = detail)
    end
    # One catalog entry serves every metric; the emitted code stays per-metric.
    qc_finding("warn", "cohort." * string(metric); key = "cohort.outlier",
        metric = metric, value = val, dir = dir, median = med, detail = detail)
end

# Compute the cohort summary + per-image findings WITHOUT writing anything. Returns
# `(doc, imgs, img_findings)`. Shared by the read-only `cohort_qc` (GET) and the persisting
# `cohort_qc!` (the explicit check action) — one computation, two dispositions.
function _cohort_compute(set::CciaSet, fun_name::AbstractString, value_name::AbstractString,
                         metric_keys::AbstractVector; threshold::Real)
    imgs = filter(image_included, images(set))
    metrics = Dict{String,Any}()
    img_findings = Dict{String,Vector{Any}}(img.uid => Any[] for img in imgs)
    ver = get(COHORT_METRIC_VERSIONS, string(fun_name), nothing)
    versions = isnothing(ver) ? Dict{String,Float64}() : _cohort_versions(imgs, fun_name, value_name, ver)
    stale = _cohort_stale(versions)
    gated = isnothing(ver) ? String[] : ver.metrics
    # same-named runs set up differently sit out the metrics their setup changes (qc/cohort_run_setup.jl)
    setup_out = _cohort_setup_differs(imgs, fun_name, value_name)
    for mk in metric_keys
        vals = Dict{String,Float64}()
        skip = string(mk) in gated
        differs = get(setup_out, string(mk), String[])
        for img in imgs
            skip && haskey(stale, img.uid) && continue
            img.uid in differs && continue
            v = _read_metric(img, fun_name, value_name, mk)
            isnothing(v) || (vals[img.uid] = v)
        end
        s = string(mk) in COHORT_CATEGORICAL ? _cohort_minority(vals) : _cohort_outliers(vals, threshold)
        metrics[string(mk)] = Dict{String,Any}(
            "n" => s.n, "median" => s.median, "mad" => s.mad, "mean" => s.mean, "sd" => s.sd,
            "threshold" => Float64(threshold), "outliers" => s.outliers)
        skip && !isempty(stale) && (metrics[string(mk)]["excluded"] = sort(collect(keys(stale))))
        isempty(differs) || (metrics[string(mk)]["setupDiffers"] = differs)
        for (uid, entry) in s.outliers
            haskey(img_findings, uid) && (entry isa AbstractDict) &&
                push!(img_findings[uid], _cohort_finding(string(mk), entry, s.median))
        end
    end
    # the marker itself, as a metric whose outliers are the stale images — so the lab log, the
    # frontend's flagged count and the per-image findings pick them up with no special case
    if !isnothing(ver) && !isempty(versions)
        current = maximum(values(versions))
        metrics[ver.key] = Dict{String,Any}(
            "n" => length(versions), "median" => current, "mad" => 0.0, "mean" => 0.0, "sd" => 0.0,
            "threshold" => Float64(threshold), "outliers" => stale)
        for (uid, entry) in stale
            haskey(img_findings, uid) && push!(img_findings[uid], _cohort_finding(ver.key, entry, current))
        end
    end
    doc = Dict{String,Any}("funName" => string(fun_name), "valueName" => _qc_vn(value_name),
                           "nIncluded" => length(imgs), "metrics" => metrics)
    (doc, imgs, img_findings)
end

"""
    cohort_qc(set, fun_name, value_name, metric_keys; threshold=3.5) -> Dict

READ-ONLY: compute + return the cohort summary, writing NOTHING. The GET path
(`/api/qc/cohort` / MCP `get_cohort_qc`) uses this — a read must be safe (no side effects), so the
sidecar + per-image findings are written only by the explicit `cohort_qc!` (the "check" action).
"""
function cohort_qc(set::CciaSet, fun_name::AbstractString, value_name::AbstractString,
                   metric_keys::AbstractVector; threshold::Real = _COHORT_MODZ_THRESHOLD)
    doc, _, _ = _cohort_compute(set, fun_name, value_name, metric_keys; threshold)
    doc
end

# PERSIST: compute, then write the per-set summary sidecar AND per-image cohort findings — so an
# outlier surfaces on the IMAGE (table indicator, whiteboard, lab log, MCP), not just in the sidecar.
# Per-image findings go under the `cohort.{fun}` namespace so they never clobber the task's own `{fun}`
# QC doc. Write an image ONLY when it has a finding, or to CLEAR an existing `cohort.{fun}` doc (a
# fixed cohort un-flags) — never create a fresh empty placeholder on an image that never flagged
# (that put an empty `cohort.{fun}.json` on every image on every check). This is the explicit
# user/auto action (POST /api/qc/cohort/check), never a GET.
function cohort_qc!(set::CciaSet, fun_name::AbstractString, value_name::AbstractString,
                    metric_keys::AbstractVector; threshold::Real = _COHORT_MODZ_THRESHOLD)
    doc, imgs, img_findings = _cohort_compute(set, fun_name, value_name, metric_keys; threshold)
    cohort_fun = "cohort." * string(fun_name)
    for img in imgs
        findings = img_findings[img.uid]
        # skip empty placeholders: write only when there's a finding, or when clearing a prior doc
        (isempty(findings) && !isfile(qc_path(img, cohort_fun, value_name))) && continue
        write_qc(img, cohort_fun, value_name, findings)
    end
    path = cohort_qc_path(set, fun_name, value_name); mkpath(dirname(path))
    write_json_atomic(path, doc)
    doc
end

"""
    cohort_qc_for!(set, fun_name, value_name="default"; threshold=3.5) -> Dict

Convenience: run `cohort_qc!` for the known metrics of `fun_name` (`COHORT_METRICS`). Errors if the
fun isn't a known metric producer.
"""
# Lab-log summary lines for a cohort-check result doc (PURE → unit-tested). Headline with a
# severity symbol + one indented line per outlier (metric, value, median). `cohort_has_outliers`
# says whether anything flagged, so the caller can skip logging an all-clear (the toast covers that).
function cohort_has_outliers(doc::AbstractDict)
    any(m -> (m isa AbstractDict) && !isempty(get(m, "outliers", Dict())),
        values(get(doc, "metrics", Dict())))
end

# Images are referenced by stable uid (the default `name_of = identity`) — names change, uids don't,
# and the lab-log panel resolves uid→name on demand. `name_of` is kept as a hook for a caller that
# genuinely needs a different rendering, but the stored lab-log record is uid-based.
function cohort_qc_summary_lines(doc::AbstractDict; name_of = identity)
    fun = string(get(doc, "funName", "?")); n = get(doc, "nIncluded", 0)
    vn  = string(get(doc, "valueName", ""))
    # name the label set when it isn't the default, so per-label-set cohorts (clustTracks.cluster on
    # T vs B) read distinctly in the lab log
    fun = (isempty(vn) || vn == VERSIONED_DEFAULT_VAL) ? fun : "$fun ($vn)"
    outs = String[]
    for (mk, m) in get(doc, "metrics", Dict())
        (m isa AbstractDict) || continue
        med = get(m, "median", nothing)
        for (uid, e) in get(m, "outliers", Dict())
            val = (e isa AbstractDict) ? get(e, "value", nothing) : nothing
            if (e isa AbstractDict) && haskey(e, "majority")
                maj = e["majority"]
                push!(outs, "  $(name_of(string(uid))) — $(mk) $(_cohort_category(val)) " *
                            "(most of the set: $(isnothing(maj) ? "no single value" : _cohort_category(maj)))")
                continue
            end
            if (e isa AbstractDict) && haskey(e, "current")
                push!(outs, "  $(name_of(string(uid))) — $(mk) $(_cohort_category(val)) " *
                            "(the set's newest: $(_cohort_category(e["current"])); left out, re-run it)")
                continue
            end
            push!(outs, "  $(name_of(string(uid))) — $(mk) $(val) (cohort median $(med))")
        end
    end
    isempty(outs) ?
        [severity_symbol("ok") * " $(fun): all $(n) image(s) within range"] :
        vcat([severity_symbol("warn") * " $(fun): $(length(outs)) outlier(s) across $(n) image(s)"],
             sort(outs))
end

function _cohort_keys(fun_name::AbstractString)
    ks = get(COHORT_METRICS, string(fun_name), nothing)
    isnothing(ks) && error(cohort_no_metrics_message(fun_name) *
                           " (known: $(join(sort(collect(keys(COHORT_METRICS))), ", ")))")
    ks
end

# READ-ONLY convenience (GET path): compute + return, no writes.
cohort_qc_for(set::CciaSet, fun_name::AbstractString,
              value_name::AbstractString = VERSIONED_DEFAULT_VAL;
              threshold::Real = _COHORT_MODZ_THRESHOLD) =
    cohort_qc(set, fun_name, value_name, _cohort_keys(fun_name); threshold = threshold)

# PERSIST convenience (the "check" action): compute + write sidecar + per-image findings.
cohort_qc_for!(set::CciaSet, fun_name::AbstractString,
               value_name::AbstractString = VERSIONED_DEFAULT_VAL;
               threshold::Real = _COHORT_MODZ_THRESHOLD) =
    cohort_qc!(set, fun_name, value_name, _cohort_keys(fun_name); threshold = threshold)

# Value_names actually banked for a fun across the set's included images — the on-disk QC filenames
# under each image's qc/{fun}/ dir. Different producers bank under different value_names (segment/
# tracking under "default"; clustering per label set, e.g. "T"/"B"), so a cohort check must DISCOVER
# them rather than assume "default" (which is why a plain `get_cohort_qc(fun)` on clustering returned
# n=0). Sorted + distinct; empty if the fun banked nothing anywhere in the set.
function cohort_value_names(set::CciaSet, fun_name::AbstractString)::Vector{String}
    vns = Set{String}()
    for img in filter(image_included, images(set))
        fdir = qc_fun_dir(img, fun_name)
        isdir(fdir) || continue
        for f in readdir(fdir)
            endswith(f, ".json") && push!(vns, String(chopsuffix(f, ".json")))
        end
    end
    sort(collect(vns))
end

# The RUN suffix a value_name was banked under (`write_cluster_qc!` and HMM states store `runSuffix` on
# each doc), read from the first included image that carries it; "" for funs that bank no run (segment/
# tracking). Lets the cohort filter "this run's value_names" without parsing the composite key.
function _value_name_run(set::CciaSet, fun_name::AbstractString, value_name::AbstractString)::String
    for img in filter(image_included, images(set))
        d = read_qc(img, fun_name, value_name); d === nothing && continue
        s = string(get(d, :runSuffix, "")); isempty(s) || return s
    end
    ""
end

# Restrict discovered value_names to those banked by a specific clustering run (suffix). `run` empty ⇒
# no filtering (all value_names).
_value_names_for_run(set::CciaSet, fun_name::AbstractString, vns::AbstractVector, run::AbstractString) =
    isempty(run) ? vns : filter(vn -> _value_name_run(set, fun_name, vn) == run, vns)

# The distinct clustering RUNS banked for a fun across the set — each run's `run` suffix + the composite
# value_names (`{labelSet}.{suffix}`) it produced + the most recent banking time. Powers the cohort
# button's run selector: cluster QC is banked PER RUN (write_cluster_qc!), so "check this run" checks
# exactly that run's value_names — the fix for a later run silently overwriting an earlier one. Funs
# that bank no run suffix (segment/tracking) return []. Ordered most-recent-first (by QC file mtime) so
# the selector defaults to the latest run.
function cohort_runs(set::CciaSet, fun_name::AbstractString)
    acc = Dict{String,Tuple{Set{String},Float64}}()   # run => (value_names, latest mtime)
    for img in filter(image_included, images(set))
        fdir = qc_fun_dir(img, fun_name); isdir(fdir) || continue
        for f in readdir(fdir)
            endswith(f, ".json") || continue
            vn = String(chopsuffix(f, ".json"))
            doc = read_qc(img, fun_name, vn); doc === nothing && continue
            run = string(get(doc, :runSuffix, "")); isempty(run) && continue
            t = mtime(joinpath(fdir, f))
            vns, at = get(acc, run, (Set{String}(), 0.0))
            push!(vns, vn); acc[run] = (vns, max(at, t))
        end
    end
    runs = [(; run = r, valueNames = sort(collect(v[1])), at = v[2]) for (r, v) in acc]
    sort(runs; by = x -> x.at, rev = true)
end

# READ-ONLY: cohort summary for EVERY value_name a fun banked across the set → {value_name => doc}.
# How a caller that doesn't know the suffix (the observer, the in-app button) gets per-label-set
# cohorts — T-cells and B-cells as SEPARATE cohorts, which is correct (same value_name compared across
# images). `run` restricts to one clustering run's value_names (see cohort_runs). Empty when the fun
# banked nothing (or nothing under `run`) anywhere in the set; an error for a composite, whose QC
# is banked under its steps.
function cohort_qc_for_all(set::CciaSet, fun_name::AbstractString;
                           threshold::Real = _COHORT_MODZ_THRESHOLD, run::AbstractString = "")::Dict{String,Any}
    isempty(cohort_parts(fun_name)) || error(cohort_no_metrics_message(fun_name))
    Dict{String,Any}(vn => cohort_qc_for(set, fun_name, vn; threshold = threshold)
                     for vn in _value_names_for_run(set, fun_name, cohort_value_names(set, fun_name), run))
end

# PERSIST variant of the above (the "check" action): writes each value_name's sidecar + per-image findings.
function cohort_qc_for_all!(set::CciaSet, fun_name::AbstractString;
                            threshold::Real = _COHORT_MODZ_THRESHOLD, run::AbstractString = "")::Dict{String,Any}
    isempty(cohort_parts(fun_name)) || error(cohort_no_metrics_message(fun_name))
    Dict{String,Any}(vn => cohort_qc_for!(set, fun_name, vn; threshold = threshold)
                     for vn in _value_names_for_run(set, fun_name, cohort_value_names(set, fun_name), run))
end

# One fun's cohort reply in the route's shape: the single doc for an explicit `value_name`, else every
# value_name it banked as `{funName, valueNames, byValueName}`. `persist` picks the check action
# (`cohort_qc_for!`, writes) over the read (`cohort_qc_for`, writes nothing).
function cohort_qc_reply(set::CciaSet, fun_name::AbstractString;
                         value_name::AbstractString = "", threshold::Real = _COHORT_MODZ_THRESHOLD,
                         run::AbstractString = "", persist::Bool = false)::Dict{String,Any}
    if isempty(value_name)
        byval = persist ? cohort_qc_for_all!(set, fun_name; threshold, run) :
                          cohort_qc_for_all(set, fun_name; threshold, run)
        return Dict{String,Any}("funName" => string(fun_name), "valueNames" => sort(collect(keys(byval))),
                                "byValueName" => byval)
    end
    persist ? cohort_qc_for!(set, fun_name, value_name; threshold) :
              cohort_qc_for(set, fun_name, value_name; threshold)
end

"""
    cohort_qc_by_step(set, fun_name; value_name="", threshold=3.5, run="", step_runs=Dict(), persist=false) -> Dict

A COMPOSITE's cohort QC, answered from its steps (`segment.cellposeMeasure` → `segment.cellpose` +
`segment.measureLabels`): `{funName, parts, byStep: {step => cohort_qc_reply(step)}}`, keyed per step so
a caller sees which step each metric came from. Each step is judged under `step_runs[step]` when given,
else `run` — a composite's steps bank their own runs (`behaviour.hmm` → `hmm_states` + `hmm_transitions`).
Errors for a fun with no parts.
"""
function cohort_qc_by_step(set::CciaSet, fun_name::AbstractString; value_name::AbstractString = "",
                           threshold::Real = _COHORT_MODZ_THRESHOLD, run::AbstractString = "",
                           step_runs::AbstractDict = Dict{String,String}(),
                           persist::Bool = false)::Dict{String,Any}
    parts = cohort_parts(fun_name)
    isempty(parts) && error(cohort_no_metrics_message(fun_name))
    Dict{String,Any}("funName" => string(fun_name), "parts" => parts,
                     "byStep" => Dict{String,Any}(
                         step => cohort_qc_reply(set, step; value_name, threshold,
                                                 run = String(get(step_runs, step, run)), persist)
                         for step in parts))
end

# Every cohort doc in a reply of either shape above (single doc, byValueName, byStep) — what the check
# action logs.
function cohort_reply_docs(reply::AbstractDict)::Vector{Any}
    haskey(reply, "byStep") && return reduce(vcat, (cohort_reply_docs(r) for r in values(reply["byStep"]));
                                             init = Any[])
    haskey(reply, "byValueName") && return collect(Any, values(reply["byValueName"]))
    Any[reply]
end

# ── The check action, one code path for the button and the chain ─────────────────────────────────
#
# The "Check cohort consistency" button (POST /api/qc/cohort/check) and the end of a chain run
# (`chain_cohort_qc!`) both run THIS: compute + persist the cohort docs, then write a lab-log entry
# for whatever flagged.

"""
    cohort_has_answer(fun_name) -> Bool

A fun the cohort check can answer: it banks cohort metrics (`COHORT_METRICS`), it is a composite whose
steps do (`cohort_parts`), or it is a gating QC fun (`gating.flow` / `gating.track`, `qc_gating.jl`),
which is computed across the set rather than read from banked metrics.
"""
cohort_has_answer(fun_name::AbstractString) =
    haskey(COHORT_METRICS, fun_name) || is_gating_qc_fun(fun_name) || !isempty(cohort_parts(fun_name))

"""
    cohort_reply(set, fun_name; value_name="", threshold, run="", step_runs=Dict(), persist=false) -> Dict

The cohort answer for one fun in the route's shape: its own reply (`cohort_qc_reply`), a composite's
steps (`cohort_qc_by_step`, each under `step_runs[step]` when given, else `run`), or — for a gating QC
fun — the set-wide gating check (`gating_qc!`, which writes its per-image docs only when `persist`).
"""
function cohort_reply(set::CciaSet, fun_name::AbstractString; value_name::AbstractString = "",
                      threshold::Real = _COHORT_MODZ_THRESHOLD, run::AbstractString = "",
                      step_runs::AbstractDict = Dict{String,String}(),
                      persist::Bool = false)::Dict{String,Any}
    is_gating_qc_fun(fun_name) && return gating_qc!(set, gating_qc_pop_type(fun_name);
                                                    value_name, threshold, write = persist)
    haskey(COHORT_METRICS, fun_name) ?
        cohort_qc_reply(set, fun_name; value_name, threshold, run, persist) :
        cohort_qc_by_step(set, fun_name; value_name, threshold, run, step_runs, persist)
end

# The lab-log lines for one doc of a check reply: a gating doc has its own summary, every other doc the
# cohort one.
_check_summary_lines(d::AbstractDict) = is_gating_qc_fun(string(get(d, "funName", ""))) ?
    gating_qc_summary_lines(d) : cohort_qc_summary_lines(d)

"""
    cohort_check!(proj, set, fun_name; value_name="", threshold, run="", step_runs=Dict()) -> Dict

The explicit check action: `cohort_reply(...; persist = true)` — the set sidecar and the per-image
`cohort.{fun}` findings (or the gating docs) — then a "Cecelia — Cohort check" lab-log entry for each
doc that flagged (an all-clear is not logged). The lab-log write is best-effort: a failure there never
fails the check. Shared by `POST /api/qc/cohort/check` and `chain_cohort_qc!`.
"""
function cohort_check!(proj::CciaProject, set::CciaSet, fun_name::AbstractString;
                       value_name::AbstractString = "", threshold::Real = _COHORT_MODZ_THRESHOLD,
                       run::AbstractString = "",
                       step_runs::AbstractDict = Dict{String,String}())::Dict{String,Any}
    reply = cohort_reply(set, fun_name; value_name, threshold, run, step_runs, persist = true)
    try
        stamp_cohort_check!(set, fun_name)   # the GUI's Checks cluster reads when it last ran
    catch e
        @warn "cohort check: stamp write failed" exception = e
    end
    flagged = [d for d in cohort_reply_docs(reply) if d isa AbstractDict && cohort_has_outliers(d)]
    try
        for d in flagged
            append_lab_log!(proj, "Cecelia — Cohort check", _check_summary_lines(d))
        end
    catch e
        @warn "cohort check: lab-log append failed" exception = e
    end
    reply
end

# The run a chain-end check should judge for a fun: clustering and HMM bank QC per run, and the run a
# chain node just made is the newest — the same default the button's run selector picks. "" for a fun
# that keeps no runs (segment/tracking) or no cohort metrics of its own.
function _newest_cohort_run(set::CciaSet, fun_name::AbstractString)::String
    haskey(COHORT_METRICS, fun_name) || return ""
    runs = cohort_runs(set, fun_name)
    isempty(runs) ? "" : String(first(runs).run)
end

# A composite's per-step runs for the chain-end check: each step's own newest run (`behaviour.hmm` →
# `hmm_states` + `hmm_transitions`), so the check judges what this chain made rather than every past run
# of the steps. Empty for a non-composite.
_newest_cohort_step_runs(set::CciaSet, fun_name::AbstractString)::Dict{String,String} =
    Dict{String,String}(step => _newest_cohort_run(set, step) for step in cohort_parts(fun_name))

"""
    chain_cohort_qc!(proj, image_uids, fun_names; on_log) -> Vector{Dict}

Cohort QC at the end of a chain run: for every set holding one of the run's images, `cohort_check!` each
of `fun_names` the check can answer (clustering/HMM: the newest run; a composite: each step's newest
run), then the gating check on that set's hand-drawn gates (`gating.flow`, `gating.track`) — a chain that re-segments or re-tracks changes
what every gate selects. Writes one log line per check and returns `[{setUid, funName, flagged}]`.
Never throws: QC is advisory, and a failed check must not turn a finished chain into a failed one.
"""
function chain_cohort_qc!(proj::CciaProject, image_uids::AbstractVector, fun_names::AbstractVector;
                          on_log::Function = _ -> nothing)::Vector{Dict{String,Any}}
    out = Dict{String,Any}[]
    want = Set{String}(String.(image_uids))
    funs = unique!(String[String(f) for f in fun_names if cohort_has_answer(String(f))])
    # the gates only after a run that did something (a resume with nothing left to do changes nothing)
    isempty(fun_names) || append!(funs, (gating_qc_fun(pt) for pt in GATING_POP_TYPES))
    for set in sets(proj)
        any(in(want), set.image_uids) || continue
        for fun in funs
            # the gating check only where the set has gates of that kind — otherwise there is nothing to say
            # (or a warning of an earlier check to clear: its gates may be gone since)
            is_gating_qc_fun(fun) && !set_has_gating(set, gating_qc_pop_type(fun)) &&
                isempty(cohort_state(set, [fun])["flaggedUids"]) && continue
            try
                reply = cohort_check!(proj, set, fun; run = _newest_cohort_run(set, fun),
                                      step_runs = _newest_cohort_step_runs(set, fun))
                docs = [d for d in cohort_reply_docs(reply) if d isa AbstractDict]
                n = length(unique(String(string(u)) for d in docs
                                  for m in values(get(d, "metrics", Dict())) if m isa AbstractDict
                                  for u in keys(get(m, "outliers", Dict()))))
                push!(out, Dict{String,Any}("setUid" => set.uid, "funName" => fun, "flagged" => n))
                Base.invokelatest(on_log, n == 0 ?
                    "[INFO] Cohort QC $(fun) on set $(set.uid): no outliers" :
                    "[WARN] Cohort QC $(fun) on set $(set.uid): $(n) image(s) flagged — see the lab log")
            catch e
                Base.invokelatest(on_log, "[WARN] Cohort QC $(fun) on set $(set.uid) failed: " *
                                          sprint(showerror, e))
            end
        end
    end
    out
end

"""
    drop_qc!(img, fun_name, value_name; on_log) -> nothing

Remove one QC record because what it describes is gone, with what cohort checks made of it: the image's
`cohort.{fun}` finding, and the set's stored summary once no image of the set has the record. A later
check visits only the names still banked, so neither would ever be cleared. THE way to delete a record.
"""
function drop_qc!(img::CciaImage, fun_name::AbstractString, value_name::AbstractString;
                  on_log::Function = _ -> nothing)
    _rm_if(qc_path(img, fun_name, value_name); on_log)
    _rm_if(qc_path(img, "cohort." * fun_name, value_name); on_log)
    drop_orphan_cohort_qc!(img, fun_name, value_name; on_log)
end

# The set summaries of (fun, value_name) in `img`'s sets that no image has a record for any more.
function drop_orphan_cohort_qc!(img::CciaImage, fun_name::AbstractString, value_name::AbstractString;
                                on_log::Function = _ -> nothing)
    root = img_project_dir(img)
    manifest = joinpath(root, "project.json")
    isfile(manifest) || return nothing
    rel = joinpath(string(fun_name), _qc_vn(value_name) * ".json")
    for set_uid in read_state_json(manifest; as = Dict{String,Any})["set_uids"]
        set_dir = obj_meta_dir(root, String(set_uid))
        doc = joinpath(set_dir, QC_DIRNAME, "cohort", rel)
        isfile(doc) || continue
        members = set_member_meta_dirs(set_dir)
        img.uid in basename.(members) || continue
        any(d -> isfile(joinpath(d, QC_DIRNAME, rel)), members) || _rm_if(doc; on_log)
    end
    nothing
end

read_cohort_qc(set::CciaSet, fun_name::AbstractString, value_name::AbstractString = VERSIONED_DEFAULT_VAL) =
    (p = cohort_qc_path(set, fun_name, value_name); isfile(p) ? read_state_json(p) : nothing)

# All cohort docs for a set, keyed "funName/valueName" → parsed doc (mirrors read_all_qc).
function read_all_cohort_qc(set::CciaSet)
    root = cohort_qc_dir(set); out = Dict{String,Any}()
    isdir(root) || return out
    for fun in readdir(root)
        fdir = joinpath(root, fun); isdir(fdir) || continue
        for f in readdir(fdir)
            endswith(f, ".json") || continue
            out[string(fun, "/", chopsuffix(f, ".json"))] = read_state_json(joinpath(fdir, f))
        end
    end
    out
end

# ── Last-check state, read back for the GUI's Checks cluster ──────────────────────────────────────
#
# The outcome of a check is already persisted — per-image `cohort.{fun}` docs (or the gating docs) —
# so the state is READ from there, never recomputed. The one fact disk did not hold is WHEN the check last
# ran for a fun (a clean gating check writes nothing), so `cohort_check!` stamps that here.

_cohort_stamp_path(set::CciaSet) = joinpath(cohort_qc_dir(set), "_checks.json")

function _read_cohort_stamps(set::CciaSet)::Dict{String,Any}
    p = _cohort_stamp_path(set)
    isfile(p) || return Dict{String,Any}()
    try
        Dict{String,Any}(String(k) => v for (k, v) in pairs(read_state_json(p)))
    catch
        Dict{String,Any}()
    end
end

"""
    stamp_cohort_check!(set, fun_name; at = time())

Record that the cohort check ran for `fun_name` (and each step of a composite) at `at` (unix seconds).
Called by `cohort_check!`; read back by `cohort_state`.
"""
function stamp_cohort_check!(set::CciaSet, fun_name::AbstractString; at::Real = time())
    stamps = _read_cohort_stamps(set)
    for f in unique!(vcat(String(fun_name), cohort_parts(fun_name)))
        stamps[f] = Float64(at)
    end
    p = _cohort_stamp_path(set); mkpath(dirname(p))
    write_json_atomic(p, stamps)
    stamps
end

# The per-image doc namespace a fun's cohort findings live under: gating QC writes its own `gating.*`
# docs, every other check writes `cohort.{fun}` (cohort_qc!).
_cohort_image_fun(fun_name::AbstractString) =
    is_gating_qc_fun(fun_name) ? String(fun_name) : "cohort." * String(fun_name)

# The newest mtime of the `.json` files in `dir`, or `nothing`.
function _newest_json_mtime(dir::AbstractString)
    isdir(dir) || return nothing
    ts = [mtime(joinpath(dir, f)) for f in readdir(dir) if endswith(f, ".json")]
    isempty(ts) ? nothing : maximum(ts)
end

"""
    cohort_state(set, fun_names) -> Dict

The last cohort check over `fun_names` (composites expanded to their steps), read from disk:
`{checked, checkedAt, flaggedUids, nIncluded, funs: [{funName, checkedAt, flagged}]}`. An image is
flagged when one of its persisted cohort docs for these funs holds a `warn` finding; only included
images count. `checkedAt` (unix seconds) comes from the check stamp, falling back to the set sidecars
(cohort) or the per-image docs (gating) for checks run before the stamp existed. Writes nothing.
"""
function cohort_state(set::CciaSet, fun_names::AbstractVector)::Dict{String,Any}
    stamps = _read_cohort_stamps(set)
    imgs = filter(image_included, images(set))
    steps = String[]
    for f in String.(fun_names)
        cohort_has_answer(f) || continue
        parts = cohort_parts(f)
        append!(steps, isempty(parts) ? [f] : parts)
    end
    unique!(steps)
    all_flagged = Set{String}()
    funs = Dict{String,Any}[]
    for step in steps
        doc_fun = _cohort_image_fun(step)
        flagged = String[]
        img_t = nothing
        for img in imgs
            dir = qc_fun_dir(img, doc_fun)
            t = _newest_json_mtime(dir)
            t === nothing && continue
            img_t = img_t === nothing ? t : max(img_t, t)
            hit = any(readdir(dir)) do f
                endswith(f, ".json") || return false
                d = _read_qc_file(joinpath(dir, f))
                any(x -> string(get(x, :level, "")) == "warn", get(d, :findings, Any[]))
            end
            hit && push!(flagged, img.uid)
        end
        at = get(stamps, step, nothing)
        at === nothing && !is_gating_qc_fun(step) &&
            (at = _newest_json_mtime(joinpath(cohort_qc_dir(set), step)))
        at === nothing && is_gating_qc_fun(step) && (at = img_t)
        union!(all_flagged, flagged)
        push!(funs, Dict{String,Any}("funName" => step, "checkedAt" => at, "flagged" => length(flagged)))
    end
    ats = [f["checkedAt"] for f in funs if f["checkedAt"] !== nothing]
    Dict{String,Any}("checked" => !isempty(ats), "checkedAt" => isempty(ats) ? nothing : maximum(ats),
                     "flaggedUids" => sort!(collect(all_flagged)), "nIncluded" => length(imgs),
                     "funs" => funs)
end
