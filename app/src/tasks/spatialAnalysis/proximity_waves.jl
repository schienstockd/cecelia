# ── Proximity profile — wave statistics per population (pure, no image, no I/O) ─────────────────────
#
# Along the profile's distance axis (from a structure, or signed across a region edge), WHERE does each
# population sit, and in what ORDER? Read off each population's share per band (`fraction` = its cells
# over the reference cells in that band), over the CLOSED bands only (an open band has no midpoint):
#
# - peak: the band with the highest share (the first, i.e. innermost, on a tie);
# - centroid: the share-weighted mean of the band midpoints (µm);
# - FWHM: the width (µm) of the run of adjacent bands around the peak whose share is ≥ half the peak's;
# - onset: where the cumulative share, from the innermost band outwards and normalised to 1, reaches
#   10% — linear within the band it falls in;
# - rank: 1 = smallest centroid (most inside / nearest the structure).
#
# A band with no reference cells has no share; it counts as 0 here (it breaks the half-maximum run).
# Share is a closed composition — in a dense core everything else reads depleted. The plan asks for
# peaks from DENSITY per tissue area, which needs regionEdge to persist its mask:
# TODO(docs/todo/SPATIAL_WAVES_PLAN.md → Decision 2, "Tissue area per band") — add area/density per band
# and move these statistics onto density once the mask exists. Until then share is the only honest axis.

"""Cumulative share, from the inside, at which a population's wave ONSETS."""
const PROXIMITY_ONSET_FRAC = 0.1

"""
    proximity_wave_stats(pops, records) -> Vector{Dict}

One entry per population (in `pops` order): `pop`, `nCells`, `peakBand`, `peakLo`, `peakHi`,
`peakShare`, `centroid`, `fwhm`, `onset`, `rank`. Values are `nothing` when the population has no share
in any closed band. `records` are `proximity_records` output, bands in axis order.
"""
function proximity_wave_stats(pops::AbstractVector{<:AbstractString}, records::AbstractVector)
    _num(x) = x === nothing ? NaN : Float64(x)
    out = Dict{String,Any}[]
    for pop in pops
        recs = [r for r in records if String(r["pop"]) == pop]
        closed = [r for r in recs if r["lo"] !== nothing && r["hi"] !== nothing &&
                                     isfinite(_num(r["lo"])) && isfinite(_num(r["hi"]))]
        lo = Float64[_num(r["lo"]) for r in closed]; hi = Float64[_num(r["hi"]) for r in closed]
        y = Float64[(f = _num(r["fraction"]); isnan(f) ? 0.0 : f) for r in closed]
        e = Dict{String,Any}("pop" => String(pop), "nCells" => sum((Int(r["n"]) for r in recs); init = 0),
                             "peakBand" => nothing, "peakLo" => nothing, "peakHi" => nothing,
                             "peakShare" => nothing, "centroid" => nothing, "fwhm" => nothing,
                             "onset" => nothing, "rank" => nothing)
        total = sum(y; init = 0.0)
        if total > 0
            ip = argmax(y)                                    # first maximum = innermost on a tie
            e["peakBand"] = String(closed[ip]["band"]); e["peakLo"] = lo[ip]; e["peakHi"] = hi[ip]
            e["peakShare"] = y[ip]
            e["centroid"] = sum((lo .+ hi) ./ 2 .* y) / total
            half = y[ip] / 2
            a = ip; while a > 1 && y[a-1] >= half; a -= 1; end
            b = ip; while b < length(y) && y[b+1] >= half; b += 1; end
            e["fwhm"] = hi[b] - lo[a]
            cum = 0.0
            for k in eachindex(y)
                c = cum + y[k] / total
                if c >= PROXIMITY_ONSET_FRAC
                    e["onset"] = lo[k] + (PROXIMITY_ONSET_FRAC - cum) / (y[k] / total) * (hi[k] - lo[k])
                    break
                end
                cum = c
            end
        end
        push!(out, e)
    end
    ranked = sort([i for i in eachindex(out) if out[i]["centroid"] !== nothing];
                  by = i -> (out[i]["centroid"], i))
    for (r, i) in enumerate(ranked); out[i]["rank"] = r; end
    out
end
