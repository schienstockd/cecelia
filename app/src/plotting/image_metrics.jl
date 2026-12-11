# ── Per-image metrics from analysis sidecars → summary plots, grouped by image attribute ─────────
#
# docs/todo/SPATIAL_PATTERN_PLAN.md Decision 8. Some readouts are ONE number per image (per population
# or per population pair) that a task already wrote to a sidecar: a spatial-pattern run's NN ratio, a
# neighbourStats run's contact log-odds. `pop_df` yields per-cell/per-track rows, so no popType can carry
# them, and the summary plots could not compare them between groups of images. This turns a run's
# sidecars into a frame shaped like `pop_df`'s output — one row per (image, population), the metric as a
# column — and hands it to the SAME `_summary_agg` every summary plot uses. Grouping by image attribute
# (`attr_map`), the box/strip/bar charts, the between-group tests (`stats.jl`) and the raw CSV export are
# therefore the existing ones, with the image as the statistical unit by construction.
#
# A new source is one entry in `IMAGE_METRIC_SOURCES`: how to list its runs and how to read one run's
# rows.

using DataFrames: DataFrame, nrow, rename

# one run's rows: [(pop, Dict(measure => value))]. Missing / null values become NaN, which the
# aggregation drops (`_finite`), so an untested population is a gap rather than a zero.
_metric_value(v) = (v isa Real && isfinite(v)) ? Float64(v) : NaN

function _pattern_metric_rows(img::CciaImage, suffix::AbstractString)
    runs = _collect_pattern_stats(img)
    s = findfirst(r -> r.suffix == suffix, runs)
    s === nothing && return Tuple{String,Dict{String,Float64}}[]
    run = runs[s]
    [(String(r[:pop]), Dict{String,Float64}(m => _metric_value(get(r, Symbol(m), nothing))
                                            for m in IMAGE_METRIC_SOURCES["spatialPattern"].measures))
     for r in run.records]
end

function _contact_metric_rows(img::CciaImage, suffix::AbstractString)
    stats = _collect_contact_stats(img)
    s = findfirst(r -> r.suffix == suffix, stats)
    s === nothing && return Tuple{String,Dict{String,Float64}}[]
    [("$(p.popA) × $(p.popB)", Dict{String,Float64}("logOdds" => _metric_value(p.logOdds),
                                                    "zScore" => _metric_value(p.zScore)))
     for p in stats[s].pairs]
end

# one row per (population, band): the population as `pop` and the band as its SLICE, so a plot holds one
# band and compares every population, or holds one population and compares its bands in axis order
# (`image_metric_summary`'s `compare`). The run's record order is population-major with the bands in
# axis order, which both orders inherit.
function _proximity_metric_rows(img::CciaImage, suffix::AbstractString)
    runs = _collect_proximity_stats(img)
    s = findfirst(r -> r.suffix == suffix, runs)
    s === nothing && return Tuple{String,String,Dict{String,Float64}}[]
    [(String(r[:pop]), String(r[:band]),
      Dict{String,Float64}(m => _metric_value(get(r, Symbol(m), nothing))
                           for m in IMAGE_METRIC_SOURCES["proximityProfile"].measures))
     for r in runs[s].records]
end

# which null a pattern / contact run used: two images' same-named runs are pooled only when it agrees,
# since a stratified p and a whole-tissue p answer different questions (stratified_null.jl)
function _pattern_signature(img::CciaImage, suffix::AbstractString)
    runs = _collect_pattern_stats(img); i = findfirst(r -> r.suffix == suffix, runs)
    i === nothing ? nothing : _null_signature(runs[i].stratify)
end
function _contact_signature(img::CciaImage, suffix::AbstractString)
    runs = _collect_contact_stats(img); i = findfirst(r -> r.suffix == suffix, runs)
    i === nothing ? nothing : _null_signature(runs[i].stratify)
end
_null_signature(s) = s === nothing ? ("plain",) : ("stratified", s.column, s.binWidth, s.signed)

# what a proximity run measured: two images' same-named runs are comparable only when these agree
function _proximity_signature(img::CciaImage, suffix::AbstractString)
    runs = _collect_proximity_stats(img)
    i = findfirst(r -> r.suffix == suffix, runs)
    # the edge run is part of what was measured: two edge runs over the same bands but different
    # regions are not one quantity (a structure run reads "" here, as every older sidecar does)
    # so is the area a density is over (two runs' densities over different areas are not one quantity)
    i === nothing ? nothing : (runs[i].structurePops, runs[i].pops, runs[i].referencePops, runs[i].bands,
                               runs[i].edgeName, runs[i].densityArea, runs[i].tissueEdge)
end

# the wave statistics also depend on what they were read off: a peak from density and one from share (an
# image whose edge run saved no shape) are not one quantity, nor are densities per mm² and per mm³
function _proximity_wave_signature(img::CciaImage, suffix::AbstractString)
    sig = _proximity_signature(img, suffix)
    sig === nothing && return nothing
    runs = _collect_proximity_stats(img)
    run = runs[findfirst(r -> r.suffix == suffix, runs)]
    basis = isempty(run.waves) ? "share" : string(something(get(first(run.waves), :waveValue, "share"), "share"))
    (sig..., basis, basis == "density" ? run.densityUnit : nothing)
end

# one row per population from a run's wave statistics (`proximity_wave_stats`): where each population
# peaks and in what order, compared between groups of images. A run written before the statistics
# existed has none, so contributes no rows. `peak` is the peak band's midpoint (the stored statistics
# keep its edges, `peakLo`/`peakHi`).
const PROXIMITY_WAVE_MEASURES = ["peak", "centroid", "peakLo", "fwhm", "onset", "rank", "peakShare", "peakDensity"]
function _proximity_wave_rows(img::CciaImage, suffix::AbstractString)
    runs = _collect_proximity_stats(img)
    s = findfirst(r -> r.suffix == suffix, runs)
    s === nothing && return Tuple{String,Dict{String,Float64}}[]
    map(runs[s].waves) do w
        vals = Dict{String,Float64}(m => _metric_value(get(w, Symbol(m), nothing))
                                    for m in PROXIMITY_WAVE_MEASURES if m != "peak")
        vals["peak"] = (vals["peakLo"] + _metric_value(get(w, :peakHi, nothing))) / 2   # NaN if either is
        (String(w[:pop]), vals)
    end
end

"""
    ImageMetricSource(suffixes, rows, measures[, signature])

One per-image metric source: `suffixes(img)` lists the image's runs, `rows(img, suffix)` reads one run as
`(pop, metrics)` pairs — or `(pop, slice, metrics)` for a run with a second dimension (a proximity
run's bands), which the plot holds at one value while comparing the other — and `measures` is the allow-list a request may plot. `signature(img, suffix)`
says what a run MEASURED, for a source whose same-named runs can differ between images (default: every
run of a name is alike). Same shape as `RunKind`.
"""
struct ImageMetricSource
    suffixes::Function
    rows::Function
    measures::Vector{String}
    signature::Function
end
ImageMetricSource(suffixes, rows, measures) = ImageMetricSource(suffixes, rows, measures, (_, _) -> true)

"""
    matching_run_images(imgs, src, suffix) -> (keep::Vector{Bool}, n_skipped)

Which images' run `suffix` measured the same thing. The MOST COMMON signature among the images that
have the run wins (a tie goes to the one that sorts first as text), so the kept set never depends on
which image was selected first. Images without the run are not kept and not counted as skipped.
"""
function matching_run_images(imgs::AbstractVector{<:CciaImage}, src::ImageMetricSource, suffix::AbstractString)
    sigs = [String(suffix) in src.suffixes(img) ? src.signature(img, suffix) : nothing for img in imgs]
    present = [s for s in sigs if s !== nothing]
    isempty(present) && return (falses(length(imgs)), 0)
    counts = Dict{Any,Int}()
    for s in present; counts[s] = get(counts, s, 0) + 1; end
    best = maximum(values(counts))
    winner = first(sort([s for (s, n) in counts if n == best]; by = string))
    keep = [s !== nothing && s == winner for s in sigs]
    (keep, length(present) - count(keep))
end

"""
    IMAGE_METRIC_SOURCES

The per-image metric sources a summary plot can group by image attribute (`dataSource.imageMetric` in a
plot spec), one `ImageMetricSource` each.
"""
const IMAGE_METRIC_SOURCES = Dict{String,ImageMetricSource}(
    "spatialPattern" => ImageMetricSource(img_pattern_suffixes, _pattern_metric_rows,
                                          ["nnRatio", "ceR", "zScore", "nnObserved"], _pattern_signature),
    "neighbourStats" => ImageMetricSource(img_stats_suffixes, _contact_metric_rows,
                                          ["logOdds", "zScore"], _contact_signature),
    "proximityProfile" => ImageMetricSource(img_proximity_suffixes, _proximity_metric_rows,
                                            ["log2Enrichment", "fraction", "n", "density"], _proximity_signature),
    "proximityWaves" => ImageMetricSource(img_proximity_suffixes, _proximity_wave_rows,
                                          PROXIMITY_WAVE_MEASURES, _proximity_wave_signature),
)

# The cohort check pools the same images these plots do: an image whose same-named run was set up
# differently sits out the QC metrics that setup changes (qc/cohort_run_setup.jl). A pattern run's null
# changes how many populations come out significant, not its target counts. A proximity run's structure
# count depends only on its structure (an edge run's is 0 by construction); its band and placed counts
# on the whole setup. Images without the run's sidecar are not judged.
function _run_setup_differs(imgs, src::ImageMetricSource, suffix::AbstractString)::Vector{String}
    keep, n_skipped = matching_run_images(imgs, src, suffix)
    n_skipped == 0 && return String[]
    String[img.uid for (img, k) in zip(imgs, keep) if !k && String(suffix) in src.suffixes(img)]
end
# what a proximity run's structure count depends on: the structure populations, or the edge it used instead
function _proximity_structure_signature(img::CciaImage, suffix::AbstractString)
    runs = _collect_proximity_stats(img); i = findfirst(r -> r.suffix == suffix, runs)
    i === nothing ? nothing : (runs[i].structurePops, runs[i].edgeName)
end
let prox = IMAGE_METRIC_SOURCES["proximityProfile"]
    structure = ImageMetricSource(prox.suffixes, prox.rows, prox.measures, _proximity_structure_signature)
    for (fun, src, metrics) in (("spatialAnalysis.spatialPattern", IMAGE_METRIC_SOURCES["spatialPattern"], ["nSignificant"]),
                                ("spatialAnalysis.proximityProfile", structure, ["nStructureCells"]),
                                ("spatialAnalysis.proximityProfile", prox, ["minBandCells", "nPlaced"]))
        register_cohort_run_setup!(fun, metrics, (imgs, vn) -> _run_setup_differs(imgs, src, vn))
    end
end

# The run to plot: the requested one when some image has it, else the first run present on EVERY image
# (a run missing on some images would silently drop them), else the first run on any — so a stale pick
# saved on a board falls back rather than drawing nothing. Returns (suffix, all suffixes).
function _image_metric_run(imgs, src, suffix::AbstractString)
    per = [Set(src.suffixes(img)) for img in imgs]
    every = isempty(per) ? String[] : sort!(collect(reduce(intersect, per)))
    any_ = sort!(collect(reduce(union, per; init = Set{String}())))
    chosen = String(suffix) in any_ ? String(suffix) :
             !isempty(every) ? first(every) : (isempty(any_) ? "" : first(any_))
    (chosen, any_)
end

"""
    image_metric_frame(imgs, uids, source; suffix="") -> (df, suffix, suffixes, n_skipped)

One row per (image, population[, slice]) of run `suffix` of `source` (a key of `IMAGE_METRIC_SOURCES`):
columns `uID`, `value_name` (""), `pop`, `slice` ("" for a source without a second dimension) and one
column per metric. An image without that run contributes no rows; one whose run measured something else
(`matching_run_images`) is left out and counted in `n_skipped`.
"""
function image_metric_frame(imgs::AbstractVector{<:CciaImage}, uids::AbstractVector, source::AbstractString;
                            suffix::AbstractString = "")
    src = IMAGE_METRIC_SOURCES[String(source)]
    chosen, suffixes = _image_metric_run(imgs, src, suffix)
    keep, n_skipped = matching_run_images(imgs, src, chosen)
    cols = Dict{String,Vector{Float64}}(m => Float64[] for m in src.measures)
    uid_col, pop_col, slice_col = String[], String[], String[]
    for (img, uid, k) in zip(imgs, uids, keep), row in (k ? src.rows(img, chosen) : ())
        pop, slice, vals = length(row) == 3 ? row : (row[1], "", row[2])
        push!(uid_col, String(uid)); push!(pop_col, pop); push!(slice_col, slice)
        for m in src.measures; push!(cols[m], get(vals, m, NaN)); end
    end
    df = DataFrame(uID = uid_col, value_name = fill("", length(uid_col)), pop = pop_col, slice = slice_col)
    for m in src.measures; df[!, m] = cols[m]; end
    (df, chosen, suffixes, n_skipped)
end

"""
    image_metric_summary(imgs, uids, source, chart_type; measure, suffix="", pop="", pops=nothing, attr_map=nothing,
                         attr_order=nothing, stats_enabled=false, stats_test=:auto, stats_paired=false, raw=false) -> Dict

The summary-plot response for a per-image metric: `chart_type` ∈ boxplot | points | bar, each dot one
image. With `attr_map` (uID → attribute value) the series are attribute groups per population and the
between-group test compares images; without it, each population pools its images into one series.
`pops` plots the picked populations (keys as the run stores them, `"<value_name><path>"`), in that order;
`pop` plots one (the interaction pairs' dropdown). Neither = all. The response lists every population
the run holds as `pops`, so the picker can grey out the rest.

A source with a second dimension (`slice`: a proximity run's bands) plots ONE value of it: `compare =
"pops"` (default) puts every population on x at the slice `at`, `compare = "slices"` puts every slice on
x (in the run's order) for the population `at`. A stale or empty `at` falls back to the first option.
The response's `pops` are then the x categories, `atOptions` the other dimension's values, `at` the one
plotted. With `attr_map` and several populations
the test compares attribute groups WITHIN each population (`_stats_within_pops`); only when each
population is a single box (one attribute value) are the populations compared.
"""
function image_metric_summary(imgs::AbstractVector{<:CciaImage}, uids::AbstractVector,
                              source::AbstractString, chart_type::AbstractString;
                              measure::AbstractString, suffix::AbstractString = "",
                              pop::AbstractString = "",
                              pops::Union{Nothing,AbstractVector{<:AbstractString}} = nothing,
                              compare::AbstractString = "pops", at::AbstractString = "",
                              attr_map::Union{Nothing,AbstractDict} = nothing, attr_order = nothing,
                              stats_enabled::Bool = false, stats_test::Symbol = :auto, stats_paired::Bool = false,
                              raw::Bool = false)::Dict{String,Any}
    df, chosen, suffixes, n_skipped = image_metric_frame(imgs, uids, source; suffix = suffix)
    sliced = any(!isempty, df.slice)
    at_options, chosen_at = String[], ""
    if sliced
        # hold one value of the other dimension; what is compared goes on x as the "population"
        by_slices = String(compare) == "slices"
        by_slices && (df = rename(df, :pop => :slice, :slice => :pop))
        at_options = unique(df.slice)
        chosen_at = String(at) in at_options ? String(at) : (isempty(at_options) ? "" : first(at_options))
        df = df[df.slice .== chosen_at, :]
    end
    null_note = _image_metric_null_note(imgs, String(source), chosen)
    run_pops = unique(df.pop)
    picked = pops === nothing ? nothing : String[String(p) for p in pops]
    chosen_pop = ""
    if picked !== nothing
        # the picker's selection: a pop the run lacks has no rows, so it simply draws nothing
        df = df[in(Set(picked)).(df.pop), :]
    else
        # a population the run lacks (a stale pick) falls back to the first; "" plots them all
        chosen_pop = isempty(pop) ? "" : (String(pop) in run_pops ? String(pop) : (isempty(run_pops) ? "" : first(run_pops)))
        isempty(chosen_pop) || (df = df[df.pop .== chosen_pop, :])
    end
    result = _summary_agg(df, chart_type; measure = String(measure), granularity = :cell, nbins = 30,
                          normalize = :none, by_image = attr_map !== nothing, attr_map = attr_map,
                          attr_order = attr_order,
                          raw_points = true, raw = raw,
                          pop_order = something(picked, run_pops),   # the picks, else the run's own order
                          stats_enabled = stats_enabled, stats_test = stats_test, stats_paired = stats_paired)
    # the export keeps one orientation whatever is on x: `pop` the population, `slice` the band
    if raw && sliced && String(compare) == "slices"
        for r in get(result, "rows", Any[])
            haskey(r, "slice") && ((r["pop"], r["slice"]) = (r["slice"], r["pop"]))
        end
    end
    result["imageMetric"] = String(source)
    result["suffix"] = chosen
    result["suffixes"] = suffixes
    result["pops"] = run_pops
    result["pop"] = chosen_pop
    result["nImages"] = length(unique(df.uID))
    result["nSkipped"] = n_skipped
    if sliced
        result["compare"] = String(compare) == "slices" ? "slices" : "pops"
        result["atOptions"] = at_options
        result["at"] = chosen_at
    end
    result["nullNote"] = null_note
    result
end

# The plotted run's null in words (`null_model_note`), from the signature the kept images share — ""
# for the plain shuffle and for sources without a null (proximity).
function _image_metric_null_note(imgs, source::AbstractString, chosen::AbstractString)
    source in ("spatialPattern", "neighbourStats") || return ""
    src = IMAGE_METRIC_SOURCES[source]
    keep, _ = matching_run_images(imgs, src, chosen)
    i = findfirst(keep); i === nothing && return ""
    sig = src.signature(imgs[i], chosen)
    (sig === nothing || first(sig) == "plain") ? "" :
        null_model_note((; column = sig[2], binWidth = sig[3], signed = sig[4]))
end
