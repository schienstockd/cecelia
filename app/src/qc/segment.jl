# ── Segmentation QC — the findings every segmenter banks ─────────────────────────────────────────
#
# Lives with the QC layer rather than in segmentation.jl: these build on `qc_finding` / `write_qc`
# (qc.jl), and segmentation.jl keeps only the algorithm-agnostic label-store conventions.
# Every segmentation backend banks through `bank_segment_qc!`.

"""
    segment_qc_findings(counts) -> (findings, primary_count)

Pure QC helper (drift pattern): objective per-type segment counts → advisory findings + the primary
(`base`) count. Only the unambiguous "0 cells" case is a finding; the counts themselves are banked as
metrics by the caller. Algorithm-agnostic — every segmentation backend produces per-type counts.
"""
function segment_qc_findings(counts::AbstractDict)
    primary = haskey(counts, "base") ? counts["base"] :
              (isempty(counts) ? 0 : first(values(counts)))
    findings = primary == 0 ?
        [qc_finding("warn", "segment.no_cells", "No cells segmented",
            "Segmentation produced no objects — check the channels/diameter and re-run this step.")] :
        Dict{String,Any}[]
    findings, primary
end

# ── Segmentation shape QC (`seg.*`) — findings that point back a step ─────────────────────────────
#
# docs/todo/TASK_DISCOVERY_PLAN.md Decision 6 / P4. A segmenter run on noisy or uneven input tends to
# be TUNED (diameter, thresholds, minimum size) when the fix is upstream, in Cleanup. These findings
# say so at the moment it matters, and their `long` text names the earlier step to check first
# (qc/text.jl).
#
# Inputs are only what the runner already had in hand: per-object voxel counts from the `np.unique`
# that counts the labels, summarised by `segmentation_utils.object_stats` into per-frame counts and the
# percentiles of each object's equivalent diameter (circle of equal area in 2D, sphere of equal volume
# in 3D). The size findings need the diameter the user GAVE (cellpose's `cellDiameter`); a segmenter
# with no diameter param (coastal) gets only the count-stability one.
#
# **Every band below is an unvalidated placeholder.** They were picked from geometry (what a 2-cell
# merge does to an equivalent diameter: ×1.26 in 3D, ×1.41 in 2D) and counting noise, NOT calibrated on
# real data. They are `info`, never `warn`, until the maintainer has looked at what fires on real crops (the
# P4 checkpoint; CLAUDE.md → *Real-data visual validation*). Move them here, nowhere else.
const SEG_QC_MIN_OBJECTS     = 20     # fewer objects than this → too few to say anything about sizes
const SEG_MISMATCH_RATIO     = 2.0    # 2D: median eq. diameter over 2× off the given one (either way) → diameter mismatch
const SEG_FRAG_MEDIAN_RATIO  = 0.5    # 3D: median eq. diameter below half the given diameter → fragmented
const SEG_TINY_RATIO         = 0.33   # an object below a third of the reference size is "tiny"…
const SEG_TINY_FRAC          = 0.4    # …and this share of tiny objects → fragmented
const SEG_MERGE_RATIO        = 1.6    # an object above 1.6× the reference size is "far larger"…
const SEG_MERGE_FRAC         = 0.15   # …and this share of them → merged
const SEG_UNSTABLE_MIN_FRAMES = 5     # fewer timepoints → no count-stability verdict
const SEG_UNSTABLE_MIN_MEAN   = 10    # fewer cells per frame on average → counting noise dominates
const SEG_UNSTABLE_STEP       = 0.2   # median frame-to-frame change above 20% of the count → unstable
# Nucleus-anchored runs (`seg_nucleus_qc_findings`). The fill ratio sits between HeLa (median nucleus/
# cell area 0.16) and the same images with channels swapped (0.97), QC_CORRECTNESS_PLAN.
const SEG_NUC_MATCHED_FRAC    = 0.5    # fewer than half the cells got a nucleus → nuclei unmatched
const SEG_NUC_FILL_RATIO      = 0.9    # matched nuclei with a median area ≥ 0.9 × their cell's → nuclei fill cells
# Tile seams (`seg_seam_qc_findings`): label-to-label contacts across a seam vs across control lines
# halfway through each tile. Calibrated on one tile scan, docs/SEGMENTATION.md → *Seam QC*.
const SEG_SEAM_MIN_CONTACTS   = 20    # fewer contacts on the seams → too few to say anything
const SEG_SEAM_RATIO          = 10.0  # seam contact rate this many times the control rate → cut cells

"""
    _frac_below(q, x) -> Float64

Share of objects whose value is below `x`, read off `q` — the 101 percentiles (0..100) banked by
`object_stats` — by linear interpolation between neighbouring percentiles. Exact at the ends (0 below
the minimum, 1 above the maximum), ~1% resolution in between.
"""
function _frac_below(q::AbstractVector{<:Real}, x::Real)::Float64
    n = length(q)
    n < 2 && return isempty(q) ? 0.0 : Float64(x > q[1])
    x <= q[1] && return 0.0
    x > q[end] && return 1.0
    i = searchsortedlast(q, x)                      # q[i] ≤ x (ties: the LAST equal percentile)
    # A run of equal percentiles is a point mass: everything in it is NOT below x when x sits on it.
    q[i] == x && return (searchsortedfirst(q, x) - 1) / (n - 1)
    (i - 1 + (x - q[i]) / (q[i + 1] - q[i])) / (n - 1)
end

"""
    seg_object_qc_findings(stats; diameter_um = nothing) -> Vector{Dict}

Pure QC helper: a runner's `objectStats` (see `segmentation_utils.object_stats`) → advisory `seg.*`
findings. `diameter_um` is the cell diameter the user gave the segmenter, or `nothing` when the
backend has none — then only `seg.counts_unstable` can fire. All are `info`, with the measured numbers
in `detail`. Bands: the `SEG_*` placeholders above.

2D (`is3D` false): two questions, kept apart. Does the population's median size agree with the given
diameter (within `SEG_MISMATCH_RATIO`)? If not, `seg.diameter_mismatch` names both sizes and nothing
else is judged — a scale-robust model (cpsam) segments well at a wrong diameter, and the shifted sizes
say only that the parameter is off. If it does, fragments and merges are judged against the objects'
OWN median, so a diameter that is roughly right does not turn the whole population into a tail.

3D: sizes are judged against the GIVEN diameter (the reference is the diameter itself). Z-stitching
chains or slices whole populations, which shifts the median — exactly what the 2D rule would call a
wrong diameter (lateral-line runs, the QC correctness eval in PR #2649).
"""
function seg_object_qc_findings(stats; diameter_um::Union{Nothing,Real} = nothing)
    findings = Dict{String,Any}[]
    stats isa AbstractDict || return findings
    _get(k) = get(stats, k, get(stats, Symbol(k), nothing))

    q = _get("eqDiameterUm")
    n_obj = something(_get("nObjects"), 0)
    if !isnothing(diameter_um) && diameter_um > 0 && q isa AbstractVector && length(q) >= 2 &&
       n_obj >= SEG_QC_MIN_OBJECTS
        qv = Float64.(collect(q))
        d = Float64(diameter_um)
        med          = qv[cld(length(qv), 2)]
        median_ratio = med / d
        detail = Dict{String,Any}("diameterUm" => d, "medianDiameterUm" => round(med; digits = 2),
                                  "medianRatio" => round(median_ratio; digits = 2), "nObjects" => n_obj)
        is_3d = _get("is3D") === true
        if !is_3d && (median_ratio > SEG_MISMATCH_RATIO || median_ratio < 1 / SEG_MISMATCH_RATIO)
            push!(findings, qc_finding("info", "seg.diameter_mismatch"; median = round(med; sigdigits = 3),
                given = round(d; sigdigits = 3), detail = detail))
        else
            ref        = is_3d ? d : med
            sfx        = is_3d ? "_3d" : ""   # 3D wording: judged against the Diameter, not the rest
            tiny_frac  = _frac_below(qv, SEG_TINY_RATIO * ref)
            large_frac = 1.0 - _frac_below(qv, SEG_MERGE_RATIO * ref)
            frag = tiny_frac >= SEG_TINY_FRAC || (is_3d && median_ratio < SEG_FRAG_MEDIAN_RATIO)
            frag && push!(findings, qc_finding("info", "seg.fragmented"; key = "seg.fragmented" * sfx,
                detail = merge(detail, Dict{String,Any}("tinyFrac" => round(tiny_frac; digits = 3)))))
            large_frac >= SEG_MERGE_FRAC && push!(findings, qc_finding("info", "seg.merged";
                pct = round(Int, large_frac * 100), key = "seg.merged" * sfx,
                detail = merge(detail, Dict{String,Any}("largeFrac" => round(large_frac; digits = 3)))))
        end
    end

    fc = _get("frameCounts")
    if fc isa AbstractVector && length(fc) >= SEG_UNSTABLE_MIN_FRAMES
        c = Float64.(collect(fc))
        mean_c = sum(c) / length(c)
        if mean_c >= SEG_UNSTABLE_MIN_MEAN
            steps = [abs(c[t] - c[t - 1]) / max((c[t] + c[t - 1]) / 2, 1.0) for t in 2:length(c)]
            med = sort(steps)[cld(length(steps), 2)]
            med >= SEG_UNSTABLE_STEP && push!(findings, qc_finding("info", "seg.counts_unstable";
                detail = Dict{String,Any}("medianStep" => round(med; digits = 3),
                                          "meanPerFrame" => round(mean_c; digits = 1),
                                          "nFrames" => length(c))))
        end
    end
    findings
end

"""
    seg_nucleus_qc_findings(counts, stats) -> Vector{Dict}

Runs that matched nuclei to cells only. Pure. Reads the runner's `objectStats.nucMatch`
(`nuc_match_stats`: cells seen BEFORE `removeUnmatched`, cells matched, median nucleus/cell area
ratio); a payload without it — a cell-only run, or Import labels with matching off — gets nothing,
since no nucleus was matched or dropped there. `counts` is kept for the caller's uniform signature.
- `seg.nuclei_unmatched` — fewer than `SEG_NUC_MATCHED_FRAC` of the cells got a nucleus. Nuclei the
  match can't place drop out with no error, and so do the cells when `removeUnmatched` is on.
- `seg.nuclei_fill_cells` — the matched nuclei are about as large as their cells (median area ratio
  ≥ `SEG_NUC_FILL_RATIO`): the nucleus model segmented whole cells, usually swapped channels.
Both need `SEG_QC_MIN_OBJECTS` cells / matched pairs.
"""
function seg_nucleus_qc_findings(counts::AbstractDict, stats)
    findings = Dict{String,Any}[]
    _g(d, k) = d isa AbstractDict ? get(d, k, get(d, Symbol(k), nothing)) : nothing
    nm = _g(stats, "nucMatch")
    nm isa AbstractDict || return findings
    cells, matched = Int(something(_g(nm, "cells"), 0)), Int(something(_g(nm, "matched"), 0))
    if cells >= SEG_QC_MIN_OBJECTS && matched / cells < SEG_NUC_MATCHED_FRAC
        push!(findings, qc_finding("info", "seg.nuclei_unmatched"; pct = round(Int, 100 * matched / cells),
            detail = Dict{String,Any}("nCells" => cells, "nMatched" => matched)))
    end
    med = _g(nm, "areaRatioMedian")
    if med isa Real && matched >= SEG_QC_MIN_OBJECTS && med >= SEG_NUC_FILL_RATIO
        push!(findings, qc_finding("info", "seg.nuclei_fill_cells"; pct = round(Int, 100 * med),
            detail = Dict{String,Any}("medianAreaRatio" => round(med; digits = 3), "nPairs" => matched)))
    end
    findings
end

"""
    seg_seam_qc_findings(stats) -> Vector{Dict}

`seg.seam_cuts` when cells look cut at tile seams: different labels touch across a seam far more
often than across the control lines halfway through each tile (`segmentation_utils.seam_contacts`,
banked as `objectStats.seam` only on a tiled run). A joined seam looks like any other line through
the tissue; an unjoined one leaves a cut, two ids touching, along every cell it crosses.
"""
function seg_seam_qc_findings(stats)
    stats isa AbstractDict || return Dict{String,Any}[]
    seam = get(stats, "seam", get(stats, :seam, nothing))
    seam isa AbstractDict || return Dict{String,Any}[]
    _n(k) = Float64(get(seam, k, get(seam, Symbol(k), 0)))
    sc, sp, cc, cp = _n("seamContacts"), _n("seamPixels"), _n("controlContacts"), _n("controlPixels")
    (sc < SEG_SEAM_MIN_CONTACTS || sp <= 0) && return Dict{String,Any}[]
    seam_rate = sc / sp
    ctrl_rate = cp > 0 ? cc / cp : 0.0
    ratio = ctrl_rate > 0 ? seam_rate / ctrl_rate : Inf
    ratio >= SEG_SEAM_RATIO || return Dict{String,Any}[]
    [qc_finding("info", "seg.seam_cuts";
        detail = Dict{String,Any}("seamContacts" => Int(sc), "controlContacts" => Int(cc),
                                  "ratio" => isfinite(ratio) ? round(ratio; digits = 1) : nothing))]
end

"""
    bank_segment_qc!(img, fun_name, out_value_name, qc_out_path; diameter_um, extra_findings, on_log)

Shared tail of every segmenter: read the runner's `qcOutPath` JSON, turn its counts + object stats
into findings (`segment_qc_findings` + `seg_object_qc_findings`), bank them under `fun_name`, and log
one `[QC]` line per finding. Advisory and best-effort — a failure is logged, never raised.

`extra_findings(qmeta)` adds a task's own findings from the same JSON (label import's id pairing), so
a segmenter with one more signal still banks through here rather than a second `write_qc`.

Returns the runner's `runEnv` from the same parse (`run_env_of`; empty when absent or unreadable), for
the handler to put in its result → the run log's `env`.
"""
function bank_segment_qc!(img::CciaImage, fun_name::AbstractString, out_value_name::AbstractString,
                          qc_out_path::AbstractString; diameter_um = nothing,
                          extra_findings::Function = _ -> Dict{String,Any}[],
                          on_log::Function = _ -> nothing)
    isfile(qc_out_path) || return Dict{String,Any}()
    env = Dict{String,Any}()
    try
        qmeta  = JSON3.read(read(qc_out_path, String))
        env    = run_env_of(Dict{String,Any}(String(k) => v for (k, v) in qmeta))
        counts = Dict{String,Any}(String(k) => Int(v) for (k, v) in get(qmeta, :labelCounts, ()))
        findings, primary = segment_qc_findings(counts)
        stats = get(qmeta, :objectStats, nothing)
        seg = vcat(seg_object_qc_findings(stats; diameter_um = diameter_um),
                   seg_seam_qc_findings(stats), seg_nucleus_qc_findings(counts, stats),
                   extra_findings(qmeta))
        append!(findings, seg)
        metrics = Dict{String,Any}("nCells" => primary, "byType" => counts)
        isnothing(diameter_um) || (metrics["diameterUm"] = diameter_um)
        write_qc(img, fun_name, out_value_name, findings; metrics = metrics)
        on_log("[QC] segmented $primary cell(s)" *
               (length(counts) > 1 ? " ($(join(["$k=$v" for (k, v) in counts], ", ")))" : "") * ".")
        # One line per shape finding, code first: the task log is where a user (or an agent) reading
        # the run looks, and the code prefix is what the MCP discovery toggle filters on.
        for f in seg
            on_log("[QC] $(f["code"]): $(f["short"]) — $(f["long"])")
        end
    catch e
        on_log("[QC] could not compute segment QC: $e")
    end
    env
end
