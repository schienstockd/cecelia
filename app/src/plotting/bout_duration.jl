# ── Bout duration: how long contacts or states last, as a survival curve ───────────────────────────
#
# Kaplan-Meier curves (`km_curve`, tracking/track_bouts.jl, which cites the method) of the bouts of the
# picked populations' tracks: the share still running after each time. A contact has one curve per
# series, an HMM state one per level. Bouts whose start was not seen are left out and counted.
#
# The unit. `:individual` pools a series' bouts into one curve. `:image` / a replicate (`unit_map`)
# draws one curve per unit and gives the median of the units' medians: bouts of one movie are not
# independent samples, and a movie with many cells would otherwise decide the curve.
#
# A contact counts as one bout whoever is touched, or (`per = :partner`) as one per target track touched
# (tracking/contact_partners.jl), which needs the list its contacts run recorded.
#
# Plotted through the one aggregator route (`/api/plot_data`, chartType "survival"); the spec is
# `plotDefinitions/bout_duration.json`.

using DataFrames: DataFrame, nrow, groupby

const BOUT_STAT_UNITS = (:individual, :image)
const BOUT_PER = (:contact, :partner)

# One curve of a unit's bouts. `minutes` is NaN on the row of a track that had none.
function _bout_curve(d, unit::AbstractString)::Dict{String,Any}
    used = isfinite.(d.minutes) .& d.start_seen
    k = km_curve(d.minutes[used], Vector{Bool}(d.end_seen[used]))
    cut = sort!(unique(d.minutes[used .& .!d.end_seen]))
    Dict{String,Any}("unit" => unit, "time" => k.time, "survival" => k.survival, "atRisk" => k.atRisk,
                     "events" => k.events, "cutAt" => cut, "median" => k.median, "followed" => k.followed,
                     "n" => count(used))
end

"""
    bout_duration_summary(df; by_level, by_image=false, stat_unit=:individual, unit_map=nothing,
                          attr_map=nothing, pop_order=nothing, attr_order=nothing) -> Dict

The plot response from one row per bout: `pop`, `value_name`, `uID`, `track_id`, `level`, `minutes`,
`start_seen`, `end_seen`; a measured track with no bout (of a level) has one row with `minutes` NaN.
Each series carries its `boutCurves`, `median` (`nothing` = not reached), `followed` (the longest followed),
`n` bouts, `nLeftOut` (start not seen) and `nTracks`; with `in_range` / `untracked` columns (per partner), also
`nInRange` targets in range over all frames and `nNoTrack`, those of them without a track. Series follow the compare modes (`_series_groups`).
"""
function bout_duration_summary(df::DataFrame; by_level::Bool, by_image::Bool = false,
                               stat_unit::Symbol = :individual, unit_map = nothing, attr_map = nothing,
                               pop_order = nothing, attr_order = nothing)::Dict{String,Any}
    stat_unit in BOUT_STAT_UNITS || throw(ArgumentError("stat_unit must be individual or image"))
    unit_map === nothing || ((df, attr_map, _) = _replicate_frame(df, unit_map, attr_map))
    groups = _series_groups(df; by_image, group_col = by_level ? "level" : nothing, attr_map, pop_order, attr_order)
    series = map(groups) do g
        d = g.sub
        curves = stat_unit == :individual ? [_bout_curve(d, "")] :
                 [_bout_curve(u, string(first(u.uID))) for u in groupby(d, :uID; sort = true)]
        with = [c for c in curves if c["n"] > 0]          # an image without a bout has no duration to weigh in
        med = stat_unit == :individual ? only(curves)["median"] :
              median_of_units([c["median"] for c in with], [c["followed"] for c in with])
        s = Dict{String,Any}("pop" => g.sid, "value_name" => g.vn, "uID" => g.uid, "group" => g.grp,
                         "boutCurves" => curves, "median" => med,
                         "followed" => isempty(with) ? nothing : maximum(c["followed"] for c in with),
                         "n" => sum(c["n"] for c in curves), "nUnits" => length(with),
                         "nLeftOut" => count(isfinite.(d.minutes) .& .!d.start_seen),
                         "nTracks" => length(unique(zip(d.track_uid, d.value_name, d.track_id))))
        "in_range" in names(d) && (s["nInRange"] = sum(d.in_range); s["nNoTrack"] = sum(d.untracked))
        s
    end
    Dict{String,Any}("chartType" => "survival", "measureType" => "numeric", "granularity" => "track",
                     "statUnit" => String(stat_unit), "series" => series)
end

# One segmentation's bouts of `measure`, for every track in the cell table: one row per bout, or one
# with NaN minutes. `rows` is `nothing` when the segmentation has no such column or no tracks, or `per` partner no
# list of them; `list` says whether it has one (`read_contact_partners`).
function _bout_rows(img::CciaImage, vn::AbstractString, measure::AbstractString, per::Symbol)
    is_tracked(img; value_name = vn) || return (; rows = nothing, list = :none)
    lp = label_props(img; value_name = vn)
    cols = _track_bout_reads(lp, [measure * ".nBouts"])
    measure in cols || return (; rows = nothing, list = :none)
    cells = select_cols(lp, unique(vcat("track_id", cols))) |> as_df
    step = img_physical_sizes(img)[2]
    time_col = first(temporal_columns(lp)); gap = bout_gap_frames(step)
    list, partners = read_contact_partners(lp.path, measure, cells)
    per == :partner && return (; rows = partners === nothing ? nothing :
                                 _partner_bout_rows(partner_bouts_by_track(cells, measure, partners; time_col, gap), step), list)
    levels = is_flag_measure(measure) ? [""] :
        unique(String[_catkey(v) for v in cells[!, measure] if !ismissing(v) && !(v isa Real && !isfinite(v))])
    out = DataFrame(track_id = Int[], level = String[], minutes = Float64[], start_seen = Bool[], end_seen = Bool[])
    for l in levels, tr in bouts_by_track(cells, measure, l; time_col, gap)
        tr.measured || continue
        isempty(tr.bouts) && push!(out, (tr.track_id, l, NaN, false, false))
        for b in tr.bouts; push!(out, (tr.track_id, l, bout_frames(b) * step, b.start_seen, b.end_seen)); end
    end
    (; rows = out, list)
end

# The same, one row per bout with one partner. The track's counts of targets in range stand on its first row only, so
# that they add up over any set of tracks.
function _partner_bout_rows(tracks, step::Real)::DataFrame
    out = DataFrame(track_id = Int[], level = String[], minutes = Float64[], start_seen = Bool[], end_seen = Bool[],
                    in_range = Int[], untracked = Int[])
    for tr in tracks
        tr.measured || continue
        bouts = reduce(vcat, (p.bouts for p in tr.partners); init = TrackBout[])
        isempty(bouts) && push!(out, (tr.track_id, "", NaN, false, false, tr.in_range, tr.untracked))
        for (i, b) in enumerate(bouts)
            push!(out, (tr.track_id, "", bout_frames(b) * step, b.start_seen, b.end_seen, (i == 1) .* (tr.in_range, tr.untracked)...))
        end
    end
    out
end

"""
    bout_duration_data(imgs, uids, pop_type, targets; measure, per=:contact, scope=:per_image, stat_unit=:individual,
                       unit_map=nothing, attr_map=nothing, attr_order=nothing) -> Dict

How long the bouts of `measure` (a contact flag, an HMM state column) last in the tracks
of the `targets` populations (`(value_name, pop)` pairs). Whole tracks: a track counts when any of its
cells is in the population, and with all its frames. A track in two of the populations counts in both.
`per = :partner` counts a contact once per target track touched. `nSkipped` = images without the measure.
`partnerLists` says for how many images a contact can be followed per partner (`ready`), its target has no tracks
(`untracked`), or contacts have to be run again first (`rerun`).
"""
function bout_duration_data(imgs::AbstractVector{<:CciaImage}, uids::AbstractVector, pop_type::PopTypeArg,
                            targets::AbstractVector{<:Tuple}; measure::AbstractString, per::Symbol = :contact,
                            scope::Symbol = :per_image, stat_unit::Symbol = :individual,
                            unit_map = nothing, attr_map = nothing, attr_order = nothing)::Dict{String,Any}
    isempty(bout_measures([measure])) && !is_flag_measure(measure) &&
        throw(ArgumentError("bout duration needs a contact or an HMM state, not '$measure'"))
    per in BOUT_PER || throw(ArgumentError("per must be contact or partner"))
    per == :partner && contact_companion_cols(measure) === nothing &&
        throw(ArgumentError("only contacts are followed per partner, not '$measure'"))
    frames = DataFrame[]; skipped = Set{String}(); lists = Dict(s => Set{String}() for s in (:ready, :untracked, :rerun))
    for (img, uid) in zip(imgs, uids)
        rows = Dict{String,Any}()
        for vn in unique(String[String(t[1]) for t in targets])
            img_has_value_name(img, vn) || continue
            r = _bout_rows(img, vn, measure, per)
            haskey(lists, r.list) && push!(lists[r.list], String(uid))
            r.rows !== nothing ? (rows[vn] = r.rows) : r.list in (:untracked, :rerun) || push!(skipped, String(uid))
        end
        here = [t for t in targets if haskey(rows, String(t[1]))]
        isempty(here) && continue
        tracks = _targets_frame(here, (vn, pops) ->
            pop_df(img, pop_type, pops; value_name = vn, granularity = :track, pop_cols = ["num_cells"],
                   expand_cluster_pops = false); whole_pops = true)
        nrow(tracks) == 0 && continue
        for g in groupby(tracks, [:value_name, :pop])
            r = rows[String(first(g.value_name))]
            d = r[in.(r.track_id, Ref(Set(Int.(g.label)))), :]
            nrow(d) == 0 && continue
            d[!, :value_name] = fill(String(first(g.value_name)), nrow(d))
            d[!, :pop] = fill(String(first(g.pop)), nrow(d))
            d[!, :uID] = fill(String(uid), nrow(d))
            d[!, :track_uid] = d.uID                     # stays the image when `uID` becomes the replicate
            push!(frames, d)
        end
    end
    df = isempty(frames) ? DataFrame() : reduce(vcat, frames)
    r = bout_duration_summary(df; by_level = !is_flag_measure(measure), by_image = scope == :per_image, stat_unit,
                              unit_map, attr_map, pop_order = targets, attr_order)
    contact_companion_cols(measure) === nothing ||
        merge!(r, Dict{String,Any}("boutPer" => String(per), "partnerLists" => Dict(String(k) => length(v) for (k, v) in lists)))
    r["measure"] = String(measure); r["scope"] = String(scope); r["nSkipped"] = length(skipped)
    _attach_stale_pops!(r, imgs, pop_type, _target_refs(targets))
end
