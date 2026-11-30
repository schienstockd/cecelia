# ── The stratified null ("Keep position along"), shared by Interaction matrix + Spatial pattern ──────
#
# Both tests shuffle labels over the neighbour graph's nodes (`spatial_utils.permutation_groups`). With a
# per-cell column picked — a distance to a region edge, a region label — the shuffle stays within frame ×
# stratum, so two populations that both follow a gradient no longer read as associated (or one as
# clustered) merely for sharing their place along it. Statistics in `spatial_utils.stratify_nodes` /
# `pairwise_contact_logodds` / `spatial_pattern_utils.pattern_test`; this is the Julia half: the params,
# the column resolved per segmentation, and the QC.

# Pure: the two params → the column, or nothing for the plain null. A multi-chip picker holds a list;
# the null takes ONE column, so a second pick is refused rather than silently dropped.
function _stratify_column(cols::AbstractVector{<:AbstractString})
    picked = filter(!isempty, String.(cols))
    isempty(picked) && return (nothing, nothing)
    length(picked) > 1 && return (nothing, "keep position along ONE column (got $(join(picked, ", ")))")
    (only(picked), nothing)
end

"""
    stratify_param(img, cols, bin_width) -> (spec | nothing, error | nothing)

The runner's `stratify` param for one image: the picked column resolved to each segmentation's own
column (channel names → this image's columns, `resolve_segment_channel_columns`), and the bin width
(0 = the values as they are, for a label column; a cluster/region column always uses its values, whatever
the width, since binning region ids would merge them). `nothing` = no column picked, the plain null.
"""
function stratify_param(img::CciaImage, cols::AbstractVector{<:AbstractString}, bin_width::Real)
    col, err = _stratify_column(cols)
    err === nothing || return (nothing, err)
    col === nothing && return (nothing, nothing)
    bin_width >= 0 || return (nothing, "bin width must be ≥ 0 (0 = use the values as they are)")
    vns = collect(img_value_names(img))
    ch = resolve_segment_channel_columns([(img, vn) for vn in vns], [col])
    isempty(ch.problems) || return (nothing, join(ch.problems, "; "))
    bw = _is_code_set_name(only(ch.names)) ? 0.0 : Float64(bin_width)
    (Dict{String,Any}("column" => only(ch.names), "binWidth" => bw,
                      "columns" => Dict{String,Any}(vn => only(c) for (vn, c) in zip(vns, ch.cols))), nothing)
end

# A share of the shuffled cells at or above this sits in strata with nothing to swap (one label only), so
# the null barely moves and a non-significant result says little.
const STRATA_MAX_FIXED_SHARE = 0.25

# Pure QC (advisory, never gates): the runner's `fixedShare` → a finding when the strata are too thin.
function _stratified_null_findings(fixed_share::Union{Nothing,Real}; detail = nothing)
    (fixed_share === nothing || fixed_share < STRATA_MAX_FIXED_SHARE) && return Dict{String,Any}[]
    d = Dict{String,Any}("fixedShare" => round(Float64(fixed_share); digits = 2))
    detail === nothing || (d["pop"] = String(detail))
    [qc_finding("warn", "spatial.thin_strata"; detail = d)]
end
