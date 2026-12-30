# ── Proximity profile — the pure band arithmetic (no image, no I/O) ──────────────────────────────
#
# Which populations sit near a structure? Every counted cell has a distance (µm) to the nearest cell of
# the structure; the distances fall into equal-width BANDS (0–w, w–2w, …) plus one band beyond the last
# edge. Per band, each population's share of the reference cells is compared with its share over all
# bands together: log2 of the ratio is the enrichment (> 0 = more of it near the structure than overall,
# < 0 = fewer; 0.5 is added to the observed and to the expected cell number). Cells in no band (no
# distance, or beyond an edge run's maximum) are in neither share. That composition is the expectation under random placement
# of the same cells, so no permutation is needed for the effect size; comparisons between groups of
# images use the image as the unit (the per-image metric plots).
#
# Idea from SPACEc's patch proximity analysis (Tan et al., Nat Commun 16:10652, 2025,
# doi:10.1038/s41467-025-65658-3), which counts cells in radii around a structure's border cells. That
# reports raw composition; the image-composition baseline here is ours. No SPACEc code is used.
#
# The DENOMINATOR is a REFERENCE population — by default every cell of the counted populations'
# segmentations (`<vn>/root`) — so a share is "of the tissue's cells in that band", and a single picked
# population or a parent of the others still reads its own distribution. (A baseline built from the
# picked populations alone made a lone population, or a parent covering the rest, read 0 everywhere.)
# The task adds every counted cell to the reference, so a share never exceeds 1.

"""Pseudocount added to the observed and the expected count before the log, so a band without the population reads finite, not −Inf
(the same 0.5 Interaction matrix uses)."""
const PROXIMITY_PSEUDOCOUNT = 0.5

# A band edge as its label says it. The label is a band's KEY (the task's totals and the plots look bands
# up by it), so an edge keeps its decimals (2.25, 0.05: a µm param takes sub-µm widths) — 12 significant
# digits, which only drops float noise (3 × 0.1). No trailing ".0": "0–15 µm", not "0.0–15.0 µm".
function _band_num(x::Real)
    r = round(Float64(x); sigdigits = 12)
    isinteger(r) ? string(Int(r)) : string(r)
end

"""
    proximity_bands(width, n) -> Vector{NamedTuple}

`n` equal-width bands from the structure out to `n × width` µm, plus one open band beyond. Each is
`(lo, hi, label)`; the last has `hi = Inf`.
"""
function proximity_bands(width::Real, n::Integer)
    w = Float64(width)
    bands = [(; lo = (k - 1) * w, hi = k * w, label = "$(_band_num((k - 1) * w))–$(_band_num(k * w)) µm")
             for k in 1:n]
    push!(bands, (; lo = n * w, hi = Inf, label = ">$(_band_num(n * w)) µm"))
    bands
end

"""
    proximity_band_index(d, width, n) -> Int

Which band a distance falls in: 1 for `0 ≤ d ≤ width`, `k` for `(k-1)·width < d ≤ k·width`, `n + 1`
beyond the last edge, and 0 for a cell with no distance (NaN — no structure cell in its frame), which is
left out of the profile.
"""
function proximity_band_index(d::Real, width::Real, n::Integer)::Int
    isnan(d) && return 0
    d <= width && return 1
    min(ceil(Int, d / width), n + 1)
end

# ── Signed bands: both sides of a region edge (Distance source "Region edge") ───────────────────────
#
# A `regionEdge` run gives each cell a SIGNED distance (`signed_edge_distance`, region_edge_axis.jl):
# negative inside, positive outside. Bands run the same width on both sides of 0, ordered left → right
# (deepest inside first), so a record list read in order is the profile along the axis. Each side either
# stops at its maximum distance (cells beyond it are left out) or, with no maximum, ends in one open band.
# docs/todo/SPATIAL_WAVES_PLAN.md → Decision 2.

# a signed µm number for a label: U+2212 minus, and 0 never reads "−0"
_signed_band_num(x::Real) = x == 0 ? "0" : x < 0 ? "−" * _band_num(-x) : _band_num(x)

# how many closed bands one side holds: `n`, or as many as reach its maximum
_side_bands(width::Float64, n::Integer, cap::Float64) = cap > 0 ? ceil(Int, cap / width - 1e-9) : Int(n)

"""
    proximity_edge_bands(width, n; max_inside = 0, max_outside = 0) -> Vector{NamedTuple}

Bands on both sides of a region edge, deepest inside first. Each is `(lo, hi, label, side)` in SIGNED µm
(`side` = `"inside"` | `"outside"`). A side with a maximum (> 0) has `ceil(max / width)` bands, the last
one clipped at the maximum; a side without one has `n` bands plus an open band beyond (`lo = -Inf` inside,
`hi = Inf` outside).
"""
function proximity_edge_bands(width::Real, n::Integer; max_inside::Real = 0, max_outside::Real = 0)
    w = Float64(width); ci = Float64(max_inside); co = Float64(max_outside)
    lab(lo, hi) = "$(_signed_band_num(lo)) to $(_signed_band_num(hi)) µm"
    bands = NamedTuple[]
    ni = _side_bands(w, n, ci)
    ci > 0 || push!(bands, (; lo = -Inf, hi = -ni * w, label = "<$(_signed_band_num(-ni * w)) µm", side = "inside"))
    for k in ni:-1:1
        lo = ci > 0 ? -min(k * w, ci) : -k * w
        push!(bands, (; lo, hi = -(k - 1) * w, label = lab(lo, -(k - 1) * w), side = "inside"))
    end
    no = _side_bands(w, n, co)
    for k in 1:no
        hi = co > 0 ? min(k * w, co) : k * w
        push!(bands, (; lo = (k - 1) * w, hi, label = lab((k - 1) * w, hi), side = "outside"))
    end
    co > 0 || push!(bands, (; lo = no * w, hi = Inf, label = ">$(_signed_band_num(no * w)) µm", side = "outside"))
    bands
end

"""
    proximity_edge_band_index(s, width, n; max_inside = 0, max_outside = 0) -> Int

Position of a signed distance in `proximity_edge_bands(width, n; …)`. A cell is inside when `s` is
negative OR −0.0 (an inside cell on the edge), so the edge itself belongs to the band next to it on the
cell's own side. Within a side the rule is `proximity_band_index`'s: `0 ≤ |s| ≤ width` is the first band,
`(k-1)·width < |s| ≤ k·width` the k-th. 0 = left out: NaN (no edge in view) or beyond a side's maximum.
"""
function proximity_edge_band_index(s::Real, width::Real, n::Integer; max_inside::Real = 0, max_outside::Real = 0)::Int
    isnan(s) && return 0
    w = Float64(width); ci = Float64(max_inside); co = Float64(max_outside)
    inside = signbit(s); a = abs(Float64(s)); cap = inside ? ci : co
    cap > 0 && a > cap && return 0
    nside = _side_bands(w, n, cap)
    k = a <= w ? 1 : ceil(Int, a / w)
    k = cap > 0 ? min(k, nside) : min(k, nside + 1)
    n_left = _side_bands(w, n, ci) + (ci > 0 ? 0 : 1)       # every band at or below the edge
    inside ? n_left - k + 1 : n_left + k
end

"""
    proximity_records(pops, members, reference, bands) -> Vector{Dict}

One record per (population, band), populations in the order given. `members[pop]` and `reference` map
each cell's key — `(value_name, label)` — to its band index (`proximity_band_index`); index 0 is skipped.
Record fields: `pop`, `band` (label), `lo`, `hi` (`nothing` for the open band), `n` (this population's
cells in the band), `nBand` (reference cells in the band), `fraction` (`n / nBand`, `nothing` for an
empty band), `imageFraction` (this population's cells over the reference cells, all bands together) and `log2Enrichment`.
"""
function proximity_records(pops::AbstractVector{<:AbstractString}, members::AbstractDict,
                           reference::AbstractDict, bands::AbstractVector)
    nb = length(bands)
    n_band = zeros(Int, nb)
    for b in values(reference); 1 <= b <= nb && (n_band[b] += 1); end
    n_all = sum(n_band)
    pc = PROXIMITY_PSEUDOCOUNT
    records = Dict{String,Any}[]
    for pop in pops
        m = get(members, pop, Dict())
        counts = zeros(Int, nb)
        for b in values(m); 1 <= b <= nb && (counts[b] += 1); end
        n_pop = sum(counts)
        image_frac = n_all == 0 ? nothing : n_pop / n_all
        for (b, band) in enumerate(bands)
            # observed over expected cells, as Interaction matrix: 0 at the population's overall share, and
            # never above 0 in a band that holds fewer of its cells than that
            enrich = (n_all == 0 || n_band[b] == 0) ? nothing :
                log2((counts[b] + pc) / (n_pop * n_band[b] / n_all + pc))
            push!(records, Dict{String,Any}(
                "pop" => String(pop), "band" => band.label, "lo" => band.lo,
                "hi" => isinf(band.hi) ? nothing : band.hi,
                "n" => counts[b], "nBand" => n_band[b],
                "fraction" => n_band[b] == 0 ? nothing : counts[b] / n_band[b],
                "imageFraction" => image_frac, "log2Enrichment" => enrich))
            # a signed (edge) band says which side of the edge it is on; a structure run's records are
            # unchanged, lo/hi included
            hasproperty(band, :side) && (records[end]["side"] = band.side;
                                        isinf(band.lo) && (records[end]["lo"] = nothing))
        end
    end
    records
end

"""
    proximity_edge_findings(n_placed, n_counted) -> Vector{Dict}

Advisory QC an edge-source run adds: no counted cell is in a band (the run is on another segmentation,
its shape has no edge in view, or every cell is beyond the maximum distances).
"""
proximity_edge_findings(n_placed::Integer, n_counted::Integer) =
    (n_counted > 0 && n_placed == 0) ? [qc_finding("warn", "proximity.no_edge_distance")] : Dict{String,Any}[]

"""Fewest counted cells in a band before its shares read as descriptive only."""
const PROXIMITY_MIN_BAND_CELLS = 20

"""
    proximity_findings(n_structure, records) -> Vector{Dict}

Advisory QC over one run: no structure cells, a picked population with no counted cells (it may BE the
structure — its cells are never counted around itself), and bands too thin to read. `edge = true` (a
region-edge source) has no structure: an empty population has no cells within the bands.
"""
function proximity_findings(n_structure::Integer, records::AbstractVector; edge::Bool = false)
    !edge && n_structure == 0 && return [qc_finding("warn", "proximity.no_structure", "No structure cells",
        "Check the structure population: it resolved to no cells.")]
    findings = Dict{String,Any}[]
    for pop in unique(String(r["pop"]) for r in records)
        sum(Int(r["n"]) for r in records if r["pop"] == pop) == 0 &&
            push!(findings, qc_finding("warn", "proximity.empty_pop", "No cells to count",
                edge ? "Check its gate, its segmentation and the maximum distances." :
                       "Check its gate; the structure's own cells are never counted."; detail = pop))
    end
    thin = unique(String(r["band"]) for r in records if Int(r["nBand"]) < PROXIMITY_MIN_BAND_CELLS)
    isempty(thin) || push!(findings, qc_finding("warn", "proximity.thin_band", "Few cells in a band",
        "Read those bands as descriptive, or widen the bands."; detail = join(thin, ", ")))
    findings
end

# ── Area per band: density per tissue area (Distance source "Region edge") ──────────────────────────
#
# A share is a closed composition — in a dense core everything else reads depleted — so an edge run also
# reports each band's AREA and every population's DENSITY in it (cells per mm², per mm³ on a stack). The
# area comes from the region run's saved shape (`region_edge_shape`): every grid cell falls in the band of
# its signed distance, clipped to the frame's image (not the padding of a drift-corrected movie), and —
# with a tissue outline — counted only where that outline's shape is inside, so empty slide is no area.
# On a movie the area is summed over frames, as the cells are pooled over frames: a density is cells per
# area per frame. docs/todo/SPATIAL_WAVES_PLAN.md → Decision 2.

"""Cells per µm² → per mm² (2D), per µm³ → per mm³ (3D)."""
_per_mm(ndim::Integer) = ndim == 3 ? 1e9 : 1e6

"""
    proximity_band_areas(region, tissue, nb, band_of) -> (areas, problem)

Area (µm², µm³ on a stack) per band, `nb` bands, from `region` (`region_edge_shape` of the edge run) and
`tissue` (the tissue outline's, or `nothing` = the whole image). `band_of(signed)` is the band index of a
signed distance (0 = left out). `problem` is `nothing`, or why there is no area to report: a shape whose
extent was not read from the image (`"extent"`), a tissue outline on other axes (`"axes"`) or missing a
frame the region has (`"frames"`). A still tissue outline stands for every frame.
"""
function proximity_band_areas(region, tissue, nb::Integer, band_of::Function)
    areas = zeros(Float64, nb)
    (region.extent_from_image && (tissue === nothing || tissue.extent_from_image)) || return areas, "extent"
    tissue === nothing || tissue.axes == region.axes || return areas, "axes"
    nd = length(region.axes); s = region.step
    grid = size(region.signed)[2:end]
    tframe = tissue === nothing ? Dict{Int,Int}() : Dict(t => k for (k, t) in enumerate(tissue.t))
    still = tissue !== nothing && tissue.t == [-1]
    tgrid = tissue === nothing ? () : size(tissue.inside)[2:end]
    # the tissue cell holding a region cell's centre, per axis
    tidx = tissue === nothing ? nothing :
        [Int[clamp(floor(Int, (i - 0.5) * s / tissue.step) + 1, 1, tgrid[a]) for i in 1:grid[a]] for a in 1:nd]
    for (f, t) in enumerate(region.t)
        tk = tissue === nothing ? 0 : still ? 1 : get(tframe, t, 0)
        tissue !== nothing && tk == 0 && return zeros(Float64, nb), "frames"
        frac = region_edge_cell_fractions(region, f)
        for I in CartesianIndices(grid)
            b = band_of(region.signed[f, I])
            1 <= b <= nb || continue
            if tissue !== nothing
                tissue.inside[tk, ntuple(a -> tidx[a][I[a]], nd)...] || continue
            end
            w = prod(frac[a][I[a]] for a in 1:nd)
            areas[b] += w * s^nd
        end
    end
    areas, nothing
end

"""
    proximity_add_density!(records, areas, ndim) -> records

Adds `area` (the band's, µm² or µm³) and `density` (this population's cells in it per mm² / mm³; `nothing`
where the band has no area) to every record, its band found by label order (`records` are population-major
over the same bands as `areas`).
"""
function proximity_add_density!(records::AbstractVector, areas::AbstractVector, ndim::Integer)
    nb = length(areas)
    for (i, r) in enumerate(records)
        a = areas[mod1(i, nb)]
        r["area"] = a
        r["density"] = a > 0 ? Int(r["n"]) / a * _per_mm(ndim) : nothing
    end
    records
end
