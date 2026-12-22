# ── Clipped cells — the per-cell successor of the import's clipping finding ──────────────────────
#
# The import probe (`saturation_qc_findings`) says a channel clipped, as a share of its voxels. What a
# user can act on is which CELLS that touches: a cell with voxels at the ceiling reads lower than it
# is in that channel. `segment.measureLabels` counts, per cell, the voxels at the import probe's
# ceiling (`topValue` from `intensity_utils.saturation_stats` — not redefined here) into obs
# `clipped_voxels_<c>` (`measure_utils`), and banks one finding per channel from those columns.
#
# **`info` only — no `warn` level, on purpose.** The import's `warn` level is itself a smoke alarm with
# no calibration behind it (`_SATURATION_WARN_SIGNAL_FRAC`), and there is no measurement yet of what
# share of clipped cells changes a gate or a cluster. A per-cell-fraction cut-off picked now would be
# a magic number. Raise one here, with its basis, once real sets show where the share starts to matter.

"""
    clip_ceilings(meta) -> Dict{Int,Int}

The detector ceiling of every channel the import probe flagged as clipped, by 0-based channel index:
`topValue` of each `saturated` entry of `meta["saturation"]` — where its pile-up sits. Empty when the
probe did not run or found no clipping. PURE.
"""
function clip_ceilings(meta::AbstractDict)::Dict{Int,Int}
    out = Dict{Int,Int}()
    for ch in _saturation_channels(meta)
        get(ch, "saturated", false) === true || continue
        top = _cal_num(get(ch, "topValue", nothing))
        i   = _cal_int(get(ch, "index", nothing), -1)
        (isnothing(top) || i < 0) && continue
        out[i] = round(Int, top)
    end
    out
end

"""
    measure_clip_ceilings(raw, im_filename) -> Dict{Int,Int}

[`clip_ceilings`](@ref) for a measurement whose intensities come from `im_filename`, from the image's
ccid `raw`. Empty unless that is the `default` store: the probe measured `default` only
(`ensure_saturation_meta!`), and a derived image (denoised, corrected, rescaled) has other values, so
its ceiling would count the wrong voxels.
"""
function measure_clip_ceilings(raw::AbstractDict, im_filename)::Dict{Int,Int}
    default = versioned_get_field_at(raw, "filepath", VERSIONED_DEFAULT_VAL)
    (isnothing(default) || string(default) != string(im_filename)) && return Dict{Int,Int}()
    clip_ceilings(get(raw, "meta", Dict{String,Any}()))
end

"""
    clip_check_applies(raw, im_filename) -> Bool

Whether a measurement from `im_filename` is checked for clipped cells at all: it reads the `default`
store and the import probe ran on it (with or without clipped channels).
"""
function clip_check_applies(raw::AbstractDict, im_filename)::Bool
    default = versioned_get_field_at(raw, "filepath", VERSIONED_DEFAULT_VAL)
    !isnothing(default) && string(default) == string(im_filename) &&
        !isempty(_saturation_channels(get(raw, "meta", Dict{String,Any}())))
end

"""Obs column of channel `c`'s per-cell clipped-voxel count — `measure_utils.clipped_obs_column`."""
clipped_obs_column(c::Integer) = "clipped_voxels_$(c)"
const _CLIPPED_OBS_RE = r"^clipped_voxels_(\d+)$"

"""
    count_clipped_cells(lp) -> Dict{Int,Int}

Per channel (0-based index) that has a `clipped_voxels_<c>` obs column: how many cells have at least
one clipped voxel. Empty when the table has none (clipping not checked).
"""
function count_clipped_cells(lp)::Dict{Int,Int}   # a `LabelProps` (label_props.jl loads after this file)
    cols = [c for c in col_names(lp; data_type = :obs) if occursin(_CLIPPED_OBS_RE, c)]
    isempty(cols) && return Dict{Int,Int}()
    df = lp |> select_cols(cols) |> as_df
    Dict{Int,Int}(parse(Int, match(_CLIPPED_OBS_RE, c)[1]) =>
                  count(v -> !ismissing(v) && isfinite(v) && v > 0, df[!, c]) for c in cols)
end

"""
    clipped_cells_qc(counts, n_cells, names) -> (findings, metrics)

PURE. `counts` from [`count_clipped_cells`](@ref); `names` the image's channel names (index `c` is
`names[c + 1]`). One `info` finding `measure.cells_clipped` per channel with clipped cells, by channel
order; `metrics` holds `maxClippedCellFrac` (worst channel's share of cells; 0 when `checked` — the
image was measured from the probed store — but no channel was flagged), or is empty when nothing was
checked. See the note at the top of this file for why there is no `warn` level.
"""
function clipped_cells_qc(counts::AbstractDict, n_cells::Integer, names::AbstractVector;
                          checked::Bool = !isempty(counts))
    findings = Dict{String,Any}[]
    metrics  = Dict{String,Any}()
    (checked && n_cells > 0) || return findings, metrics
    # checked with no flagged channel: 0, so the cohort compares a clipping image against all its
    # peers rather than only the others that clipped (as `saturation_metrics` banks 0)
    isempty(counts) && (metrics["maxClippedCellFrac"] = 0.0; return findings, metrics)
    worst = 0.0
    for c in sort!(collect(keys(counts)))
        n = Int(counts[c])
        worst = max(worst, n / n_cells)
        n > 0 || continue
        name = c + 1 <= length(names) && !isempty(names[c + 1]) ? String(names[c + 1]) : "Channel $(c + 1)"
        push!(findings, qc_finding("info", "measure.cells_clipped"; channel = name, count = n,
            n_all = n_cells,
            detail = Dict{String,Any}("channel" => c, "channelName" => name, "nCellsClipped" => n,
                                      "nCells" => n_cells, "column" => clipped_obs_column(c))))
    end
    metrics["maxClippedCellFrac"] = round(worst, digits = 4)
    findings, metrics
end
