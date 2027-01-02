# The HMM state-count comparison (docs/todo/HMM_FIT_QUALITY_PLAN.md, P3): every recorded HMM run across
# the selected images, grouped into FAMILIES of runs that differ only in their number of states, each
# family one curve of fit against K — the log-likelihood elbow. Read from the `{props}.hmmfit.json`
# records `behaviour.hmm_states` leaves (never refits), so it is a precomputed readout like the
# interaction matrix: no population selection, served through `plot_summary_data` (chartType "elbow").
#
# Only runs within a family are comparable: log-likelihood is of the PREPROCESSED observations, so a
# different population, measure set, noise filter or normalisation is a different curve, not a point
# on this one. Information criteria are reported but do not choose K (Pohle et al. 2017,
# doi:10.1007/s13253-017-0283-8) — the reader looks for where the gain per extra state flattens.

# what makes two runs comparable — everything about the fit except numStates. Lists are sorted: the order
# populations and measures are picked in changes nothing in the fit.
_hmm_unordered(v) = v isa AbstractVector ? sort!(String[string(x) for x in v]) : v
_hmm_family_key(e::AbstractDict) = _gate_canon(Dict{String,Any}(
    "pops" => _hmm_unordered(get(e, "pops", String[])),
    "measures" => _hmm_unordered(get(e, "modelMeasurements", String[])),
    "prep" => Dict{String,Any}(String(k) => _hmm_unordered(v)
                               for (k, v) in something(get(e, "preprocessing", nothing), Dict()))))

_hmm_short_measure(m::AbstractString) = replace(String(m), r"^live\.(?:cell|track)\." => "")

_hmm_family_label(e::AbstractDict) =
    join(_hmm_short_measure.(String[string(m) for m in get(e, "modelMeasurements", String[])]), ", ") *
    " · " * join(String[string(p) for p in get(e, "pops", String[])], ", ")

"""
    hmm_fit_runs(imgs) -> Vector{Dict{String,Any}}

Every HMM fit record on `imgs` (all segmentations), one per distinct fit under a run name — a set-scope
run writes the same record into every image it decoded, so a run seen on several images is one point.
Records under one name that are NOT the same fit (`_hmm_same_fit`) are each kept as a point. Within one
family (`_hmm_family_key` — a column re-run on a subset of the images) they are all marked
`mixed = true`: the name holds more than one fit of that curve, as the profile heatmap's `fitMixed` says.
Fits in different families (two segmentations' own runs sharing a colName) are separate curves and
not mixed. Each carries
its `run` (colName). A record whose state column is no longer on its table is skipped: rebuilding the
table (re-measure, re-track) drops the column but leaves the sidecar, and that run's states no longer
exist anywhere.
"""
function hmm_fit_runs(imgs::AbstractVector{<:CciaImage})
    recs_all = Pair{String,Dict{String,Any}}[]
    for img in imgs, vn in img_value_names(img)
        props = img_label_props_path(img, vn)
        recs = read_props_sidecar(hmm_fit_path(props))
        isempty(recs) && continue
        cols = isfile(props) ? Set(col_names(label_props(props); data_type = :obs)) : Set{String}()
        for (run, e) in recs
            (e isa AbstractDict && (_HMM_STATE_PREFIX * run) in cols) || continue
            push!(recs_all, String(run) => Dict{String,Any}(String(k) => v for (k, v) in e))
        end
    end
    _hmm_merge_runs(recs_all)
end

# One record per distinct fit under a run name (PURE → unit-tested): copies of the same fit
# (`_hmm_same_fit`, plotting/plot_data.jl) collapse to the newest `at`; a name with more than one fit
# keeps each, marked `mixed`. Grouped per (run name, family): a family is one curve, so two
# segmentations' sweeps that both write `k2…k4` are each their own curve with their own gains, and
# a name is mixed only when ONE family holds more than one fit under it.
function _hmm_merge_runs(recs)
    byrun = Dict{Tuple{String,String},Vector{Dict{String,Any}}}()
    for (run, e) in recs
        d = copy(e); d["run"] = run
        fits = get!(byrun, (String(run), _hmm_family_key(e)), Dict{String,Any}[])
        i = findfirst(f -> _hmm_same_fit(delete!(copy(f), "run"), e), fits)
        if i === nothing
            push!(fits, d)
        elseif string(get(d, "at", "")) > string(get(fits[i], "at", ""))
            fits[i] = d
        end
    end
    out = Dict{String,Any}[]
    for (_, fits) in byrun
        length(fits) > 1 && foreach(f -> f["mixed"] = true, fits)
        append!(out, fits)
    end
    sort!(out; by = d -> (d["run"], string(get(d, "at", ""))))
end

"""
    hmm_fit_curves(runs) -> Vector{Dict{String,Any}}

Group fit records into families (`_hmm_family_key`) and order each by numStates (PURE → unit-tested).
Per point: `k, run, logLik, aic, bic, converged, nObs, mixed` (another fit of this family shares
this run name — `hmm_fit_runs`), and `gain` = the log-likelihood gained over the
family's previous state count (`nothing` for the first). When one family has two runs at the same K
both are kept as points; the gain is measured from the better of the previous K's. A `mixed` fit has
no gain and is no baseline for one: its run name holds fits of different observations (a subset
re-run), so their log-likelihoods don't compare.
"""
function hmm_fit_curves(runs::AbstractVector)
    fams = Dict{String,Vector{Dict{String,Any}}}(); order = String[]
    for e in runs
        get(e, "numStates", nothing) isa Real && get(e, "logLik", nothing) isa Real || continue
        k = _hmm_family_key(e)
        haskey(fams, k) || (fams[k] = Dict{String,Any}[]; push!(order, k))
        push!(fams[k], e)
    end
    curves = Dict{String,Any}[]
    for key in order
        es = sort(fams[key]; by = e -> (Int(e["numStates"]), string(e["run"])))
        ismixed(e) = get(e, "mixed", false) === true
        best = Dict{Int,Float64}()
        for e in es
            ismixed(e) && continue
            k = Int(e["numStates"]); best[k] = max(get(best, k, -Inf), Float64(e["logLik"]))
        end
        # the previous K over EVERY point: a K holding only mixed fits leaves the next K without a
        # gain, never one measured across it from the K before
        ks = sort!(unique(Int(e["numStates"]) for e in es))
        prev = Dict(ks[i] => ks[i-1] for i in 2:length(ks) if haskey(best, ks[i-1]))
        pts = [Dict{String,Any}(
                   "k" => Int(e["numStates"]), "run" => e["run"], "logLik" => Float64(e["logLik"]),
                   "aic" => get(e, "aic", nothing), "bic" => get(e, "bic", nothing),
                   "converged" => get(e, "converged", nothing), "nObs" => get(e, "nObs", nothing),
                   "mixed" => ismixed(e),
                   "gain" => !ismixed(e) && haskey(prev, Int(e["numStates"])) ?
                       Float64(e["logLik"]) - best[prev[Int(e["numStates"])]] : nothing)
               for e in es]
        push!(curves, Dict{String,Any}("key" => key, "label" => _hmm_family_label(first(es)),
                                       "modelMeasurements" => get(first(es), "modelMeasurements", String[]),
                                       "pops" => get(first(es), "pops", String[]), "points" => pts))
    end
    curves
end

# The /api/plot_data response for chartType "elbow". `series` stays empty (not a pop_df aggregation);
# the curves carry the data.
hmm_fit_curve_data(imgs::AbstractVector{<:CciaImage}) =
    Dict{String,Any}("chartType" => "elbow", "measure" => "logLik", "granularity" => "cell",
                     "curves" => hmm_fit_curves(hmm_fit_runs(imgs)), "series" => Any[])
