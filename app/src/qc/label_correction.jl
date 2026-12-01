# ── Label-correction QC — the advisory findings of a manual label correction run ─────────────────
#
# Lives with the QC layer (it builds on `qc_finding`), beside the metrics label_correction.jl computes.

# Threshold matches the tracking side (Decision 8). A mask that needs > 30 % of its labels
# hand-fixed is a segmentation problem, not a correction one — surface it as a warn.
const LABEL_CORRECTION_WARN_FRAC = 0.3

"""
    label_correction_qc_findings(metrics) -> Vector{Dict}

Advisory findings for a correction run. Pure (no I/O) so it is unit-tested directly, mirrors
`track_correction_qc_findings`. Never `error` — a correction the user asked for is not a failure.
One warn when `fracLabelsEdited` crosses the threshold (a mask hand-fixed at that scale is a
segmentation-parameter problem, not a correction one). Empty ops = no findings.
"""
function label_correction_qc_findings(metrics::AbstractDict)::Vector{Dict{String,Any}}
    out = Dict{String,Any}[]
    frac = Float64(get(metrics, "fracLabelsEdited", 0.0))
    if frac >= LABEL_CORRECTION_WARN_FRAC
        push!(out, qc_finding("warn", "correction.labels_large_share_edited";
                              pct = string(round(Int, frac * 100))))
    end
    out
end
