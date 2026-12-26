# ── spatialAnalysis.proximityProfile — which populations sit near a structure, in distance bands ──
#
# The STRUCTURE is a population whose cells' positions define it: a region (germinal centre, follicle),
# aggregated cells from `detectAggregates`, or any gate. Each counted cell gets its distance to the
# nearest structure cell — the centroid search the contacts points route uses (`_target_cloud` +
# `_nearest_contacts`, cellContacts.jl), so it works in 2D and 3D and per frame on a timecourse. Cells of
# the structure itself are never counted around it. The band arithmetic and the enrichment against each
# population's share over all bands live in `proximity_bands.jl` (pure, unit-tested).
#
# DISTANCE SOURCE: the nearest structure cell (above, the default) or a `regionEdge` run — then the
# distance is signed (negative inside), bands run both sides of 0 and the region's own cells are counted
# (`proximity_edge.jl`). Either way each population also gets wave statistics — peak, centroid, FWHM,
# onset, order — from its share per band, or, on an edge run with band areas inside a tissue outline,
# from its density per band (`proximity_waves.jl`, `proximity_band_areas`).
#
# Output: `proximity/{suffix}.json` (`img_proximity_path`), one record per (population, band). Read by the
# Spatial page's proximity plots (`image_metrics.jl`, `plot_data.jl` → `_proximity_matrix`) and by MCP
# `get_proximity_profiles` (`ai/spatial.jl`). All Julia, no Python round-trip.

using DataFrames: nrow, DataFrame, groupby

struct ProximityProfile <: CciaTask end
register_builtin_task!("spatialAnalysis.proximityProfile", ProximityProfile(); spec = joinpath(@__DIR__, "proximityProfile.json"))

Base.@kwdef struct ProximityProfileParams
    structurePops::Vector{String} = String[]
    pops::Vector{String}          = String[]
    referencePops::Vector{String} = String[]   # empty = every cell of the segmentations holding a counted cell
    proximitySuffix::String       = "default"
    bandWidth::Float64            = 15.0
    nBands::Int                   = 3
    distanceSource::String        = "structure"   # "structure" | "regionEdge"
    edgeName::String              = ""            # the regionEdge run, for distanceSource = "regionEdge"
    maxInside::Float64            = 0.0           # µm; 0 = no maximum (an open band beyond)
    maxOutside::Float64           = 0.0
    densityArea::String           = "image"       # "image" | "tissue": the area a band's density is over
    tissueEdge::String            = ""            # the tissue outline's regionEdge run, for densityArea = "tissue"
end

_edge_source(p::ProximityProfileParams) = p.distanceSource == "regionEdge"

function parse_proximity_profile_params(d::AbstractDict)::ProximityProfileParams
    ProximityProfileParams(;
        structurePops   = _str_list(d, "structurePops"),
        pops            = _str_list(d, "pops"),
        referencePops   = _str_list(d, "referencePops"),
        proximitySuffix = string(get(d, "proximitySuffix", "default")),
        bandWidth       = Float64(get(d, "bandWidth", 15.0)),
        nBands          = Int(get(d, "nBands", 3)),
        distanceSource  = string(something(get(d, "distanceSource", "structure"), "structure")),
        edgeName        = string(something(get(d, "edgeName", ""), "")),
        maxInside       = Float64(something(get(d, "maxInside", 0.0), 0.0)),
        maxOutside      = Float64(something(get(d, "maxOutside", 0.0), 0.0)),
        densityArea     = string(something(get(d, "densityArea", "image"), "image")),
        tissueEdge      = string(something(get(d, "tissueEdge", ""), "")))
end

# one counted population → `(value_name, label) => band index`, structure members left out. Each
# segmentation's cells are searched against the whole structure cloud (it may span segmentations).
function _proximity_members(img::CciaImage, pop::AbstractString, cloud, p::ProximityProfileParams)
    sCoords, sLabels, sT, sKeys = cloud
    df = pop_df_multi([img], [img.uid], [String(pop)]; granularity = :cell, centroids = :physical)
    out = Dict{Tuple{String,Int},Int}()
    nrow(df) == 0 && return out
    for g in groupby(df, :value_name)
        vn = string(first(g.value_name))
        coords, labels, frames = _centroid_matrix(img, vn, DataFrame(g))
        isempty(labels) && continue
        dist, _ = _nearest_contacts(coords, frames, sCoords, sLabels, sT)
        for (l, d) in zip(labels, dist)
            key = (vn, l)
            key in sKeys && continue
            out[key] = proximity_band_index(d, p.bandWidth, p.nBands)
        end
    end
    out
end

# The edge run's band areas and every record's density (`proximity_band_areas`) → `(; unit, problem)`:
# the density unit, or `nothing` and why there is none — then the records carry no area and the waves
# stay on share. Problem `"noShape"` = a run (edge or tissue outline) saved before shapes were.
function _proximity_density!(records, img::CciaImage, p::ProximityProfileParams, bands)
    region = region_edge_shape(img, p.edgeName)
    region === nothing && return (; unit = nothing, problem = "noShape")
    tissue = nothing
    if p.densityArea == "tissue"
        tissue = region_edge_shape(img, p.tissueEdge)
        tissue === nothing && return (; unit = nothing, problem = "noShape")
        # an outline around a population would cut the band areas to it while the counts stay whole
        is_tissue_edge(img, p.tissueEdge) || return (; unit = nothing, problem = "notTissue")
    end
    band_of(s) = proximity_edge_band_index(s, p.bandWidth, p.nBands; max_inside = p.maxInside,
                                           max_outside = p.maxOutside)
    areas, problem = proximity_band_areas(region, tissue, length(bands), band_of)
    problem === nothing || return (; unit = nothing, problem)
    nd = length(region.axes)
    proximity_add_density!(records, areas, nd)
    (; unit = nd == 3 ? "cells/mm³" : "cells/mm²", problem = nothing)
end

function _run_task(::ProximityProfile, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)
    p = parse_proximity_profile_params(params)
    edge = _edge_source(p)
    isempty(p.pops) && (on_log("[ERROR] proximityProfile: select the populations to count"); return nothing)
    edge && isempty(p.edgeName) && (on_log("[ERROR] proximityProfile: pick a region edge run"); return nothing)
    edge && p.densityArea == "tissue" && isempty(p.tissueEdge) &&
        (on_log("[ERROR] proximityProfile: pick the tissue outline's region edge run"); return nothing)
    !edge && isempty(p.structurePops) && (on_log("[ERROR] proximityProfile: select a structure"); return nothing)
    (p.bandWidth > 0 && p.nBands >= 1 && p.maxInside >= 0 && p.maxOutside >= 0) ||
        (on_log("[ERROR] proximityProfile: band width must be > 0, bands ≥ 1, maximums ≥ 0"); return nothing)
    on_progress(1, 3)

    # the members function: pop → (value_name, label) => band index (0 = left out)
    if edge
        n_structure = 0
        bands = proximity_edge_bands(p.bandWidth, p.nBands; max_inside = p.maxInside, max_outside = p.maxOutside)
        place = proximity_edge_placer(img, p)
    else
        cloud = _target_cloud(img, p.structurePops)
        n_structure = cloud === nothing ? 0 : length(cloud[2])
        bands = proximity_bands(p.bandWidth, p.nBands)
        place = cloud === nothing ? nothing : pop -> _proximity_members(img, pop, cloud, p)
    end
    members = Dict{String,Dict{Tuple{String,Int},Int}}()
    reference = Dict{Tuple{String,Int},Int}()
    ref_pops = p.referencePops
    if place !== nothing
        for pop in p.pops
            members[pop] = place(pop)
        end
        # default reference: every cell of the segmentations that hold a counted cell
        isempty(ref_pops) &&
            (ref_pops = sort!(unique(["$(k[1])/$(ROOT)" for m in values(members) for k in keys(m)])))
        for pop in ref_pops
            merge!(reference, place(pop))
        end
        # a counted cell is always part of the reference, so no share can exceed 1
        for m in values(members); merge!(reference, m); end
    end
    records = proximity_records(p.pops, members, reference, bands)
    density = edge ? _proximity_density!(records, img, p, bands) : nothing
    # density over the whole image counts empty slide as area: only a tissue outline's moves the waves
    waves = proximity_wave_stats(p.pops, records;
        value = (edge && density.problem === nothing && p.densityArea == "tissue") ? "density" : "share")
    on_progress(2, 3)

    band_totals = Dict(String(r["band"]) => Int(r["nBand"]) for r in records)
    counted = union(Set{Tuple{String,Int}}(), (keys(m) for m in values(members))...)
    n_counted = length(counted)
    n_placed = count(k -> any(m -> get(m, k, 0) > 0, values(members)), counted)
    n_reference = sum(values(band_totals); init = 0)
    out = Dict{String,Any}(
        "structurePops" => p.structurePops, "pops" => p.pops, "referencePops" => ref_pops,
        "bandWidth" => p.bandWidth, "nBands" => p.nBands, "bands" => [b.label for b in bands],
        "nStructureCells" => n_structure, "nCounted" => n_counted, "nReference" => n_reference,
        "distanceSource" => p.distanceSource, "waves" => waves, "records" => records)
    if edge
        # the tidy per-band table: each record names its image and edge, so rows stand alone
        for r in records; r["image"] = img.uid; r["region"] = p.edgeName; end
        merge!(out, Dict{String,Any}("edgeName" => p.edgeName, "maxInside" => p.maxInside,
                                     "maxOutside" => p.maxOutside, "nPlaced" => n_placed, "image" => img.uid,
                                     "densityArea" => p.densityArea,
                                     "tissueEdge" => p.densityArea == "tissue" ? p.tissueEdge : "",
                                     "densityUnit" => density.unit))
    end
    out_path = img_proximity_path(img, p.proximitySuffix)
    write_json_atomic(out_path, out)

    findings = vcat(edge ? proximity_edge_findings(n_placed, n_counted) : Dict{String,Any}[],
                    (edge && density.problem !== nothing) ?
                        [qc_finding("warn", "proximity.band_area_$(density.problem)")] : Dict{String,Any}[],
                    proximity_findings(n_structure, records; edge = edge))
    metrics = Dict{String,Any}("nStructureCells" => n_structure, "nCounted" => n_counted,
                               "nReference" => n_reference,
                               "minBandCells" => isempty(band_totals) ? 0 : minimum(values(band_totals)))
    edge && (metrics["nPlaced"] = n_placed)
    write_qc(img, "spatialAnalysis.proximityProfile", p.proximitySuffix, findings; metrics = metrics)
    if edge
        on_log("[QC] edge $(p.edgeName): $(n_placed) of $(n_counted) counted cells are in a band; " *
               "$(n_reference) reference cells in $(length(bands)) bands.")
    else
        n_structure == 0 && on_log("[WARN] proximityProfile: no structure cells for $(p.structurePops)")
        on_log("[QC] $(n_structure) structure cells; $(n_counted) counted cells; $(n_reference) reference cells in $(length(bands)) bands.")
    end
    on_progress(3, 3)

    on_log("[INFO] proximityProfile done → $(basename(out_path))")
    Dict{String,Any}("proximityPath" => out_path, "nStructureCells" => n_structure, "nCounted" => n_counted)
end
