# ── Proximity profile — wave statistics per population (pure, no image, no I/O) ─────────────────────
#
# Along the profile's distance axis (from a structure, or signed across a region edge), WHERE does each
# population sit, and in what ORDER? Read off each population's VALUE per band — its share (`fraction` =
# its cells over the reference cells in that band), or its density per tissue area (below) — over the
# CLOSED bands only (an open band has no midpoint):
#
# - peak: the band with the highest value (the first, i.e. innermost, on a tie);
# - centroid: the value-weighted mean of the band midpoints (µm);
# - FWHM: the width (µm) of the run of adjacent bands around the peak whose value is ≥ half the peak's;
# - onset: where the cumulative value, from the innermost band outwards and normalised to 1, reaches
#   10% — linear within the band it falls in;
# - rank: 1 = smallest centroid (most inside / nearest the structure).
#
# A band with no reference cells has no share; it counts as 0 here (it breaks the half-maximum run).
# Share is a closed composition — in a dense core everything else reads depleted — so a run whose bands
# have an area INSIDE A TISSUE OUTLINE (`proximity_add_density!`, densityArea "tissue") reads them off
# density instead (`value = "density"`), and says so (`waveValue`). Density over the whole image is not
# used: empty slide in an outer band would read as depletion. Share stays the second view (Decision 2).

"""Cumulative share, from the inside, at which a population's wave ONSETS."""
const PROXIMITY_ONSET_FRAC = 0.1

"""
    proximity_wave_stats(pops, records) -> Vector{Dict}

One entry per population (in `pops` order): `pop`, `nCells`, `peakBand`, `peakLo`, `peakHi`,
`peakShare` (its share in the peak band), `peakDensity` (its density there, when read off density),
`centroid`, `fwhm`, `onset`, `rank`, and `waveValue` — what the peak, centroid, width and onset were
read off: `value`, `"share"` (default) or `"density"` (records carrying `density`; a band with none reads
0, as an empty band's share does). Values are `nothing` when the population has none in any closed band.
`records` are `proximity_records` output, bands in axis order.
"""
function proximity_wave_stats(pops::AbstractVector{<:AbstractString}, records::AbstractVector;
                              value::AbstractString = "share")
    _num(x) = x === nothing ? NaN : Float64(x)
    _closed(r) = r["lo"] !== nothing && r["hi"] !== nothing && isfinite(_num(r["lo"])) && isfinite(_num(r["hi"]))
    value in ("share", "density") || throw(ArgumentError("wave value: share or density, not $(value)"))
    on_density = value == "density"
    key = on_density ? "density" : "fraction"
    out = Dict{String,Any}[]
    for pop in pops
        recs = [r for r in records if String(r["pop"]) == pop]
        closed = [r for r in recs if _closed(r)]
        lo = Float64[_num(r["lo"]) for r in closed]; hi = Float64[_num(r["hi"]) for r in closed]
        y = Float64[(f = _num(get(r, key, nothing)); isnan(f) ? 0.0 : f) for r in closed]
        e = Dict{String,Any}("pop" => String(pop), "nCells" => sum((Int(r["n"]) for r in recs); init = 0),
                             "peakBand" => nothing, "peakLo" => nothing, "peakHi" => nothing,
                             "peakShare" => nothing, "peakDensity" => nothing, "centroid" => nothing,
                             "fwhm" => nothing, "onset" => nothing, "rank" => nothing,
                             "waveValue" => on_density ? "density" : "share")
        total = sum(y; init = 0.0)
        if total > 0
            ip = argmax(y)                                    # first maximum = innermost on a tie
            e["peakBand"] = String(closed[ip]["band"]); e["peakLo"] = lo[ip]; e["peakHi"] = hi[ip]
            e["peakShare"] = closed[ip]["fraction"]
            # only when the waves are read off density: its unit is then part of what pools runs
            # (`_proximity_wave_signature`); over the whole image it is the records' second view
            on_density && (e["peakDensity"] = get(closed[ip], "density", nothing))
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
