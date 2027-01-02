# ── Around a contact: a measure before, during and after it ────────────────────────────────────────
#
# One dot per track, image or replicate from the events of `track_events` (tracking/track_events.jl, which has the
# rules). Events average to their track and tracks to their image; an event is never a dot, as the contacts of one
# cell are not independent samples. What is drawn goes through `_summary_agg`, so the charts, the comparison by
# attribute and the tests are every summary plot's.
#
# Two views. One phase compares the groups on every event that has it; all phases side by side takes only the
# events that have them all, or a phase would be read on other events than its neighbour.
#
# Plotted through the one aggregator route (`/api/plot_data`, body `contactEvents`); the spec is
# `plotDefinitions/contact_events.json`.

using DataFrames: DataFrame, nrow, groupby, combine, select!, Not
using Statistics: mean

const EVENT_VIEWS = (EVENT_PHASES..., "phases")
const EVENT_READOUTS = ("value", "difference")

# Were the track measures taken in the plane? Read off the stored step speeds, so a phase's speed is on the same
# footing as the Speed of every other plot; `nothing` when none is stored.
function _stored_in_plane(tracks, speed::Dict{Int,Float64})::Union{Bool,Nothing}
    off = zeros(2); n = 0
    for (tr, labels) in tracks, (k, t) in enumerate((_collapse_to_2d(tr), tr)), i in 2:length(labels)
        s = get(speed, labels[i], NaN); isfinite(s) || continue
        off[k] += abs(hypot((t.coords[i, :] .- t.coords[i-1, :])...) / (t.t[i] - t.t[i-1]) - s); n += 1
    end
    n == 0 ? nothing : off[1] < off[2]
end

# One segmentation's tracks, ready for `track_events`, and whether they are read in the plane; `nothing` without
# tracks, the flag or the measure.
function _event_tracks(img::CciaImage, vn::AbstractString, flag::AbstractString, measure::AbstractString)
    is_tracked(img; value_name = vn) || return nothing
    lp = label_props(img; value_name = vn)
    cols = _track_bout_reads(lp, [flag * ".nBouts"])
    flag in cols || return nothing
    per_frame = !haskey(EVENT_MOTILITY, measure); own = per_frame ? measure : "live.cell.speed"
    per_frame || own in col_names(lp; data_type = :obs) || (own = "track_id")       # never measured
    cells = select_cols(lp, unique(vcat("track_id", cols, own))) |> as_df
    per_frame && !(measure in names(cells)) && return nothing
    sizes, step = img_physical_sizes(img)
    time_col = first(temporal_columns(lp))
    bouts = Dict(b.track_id => b for b in bouts_by_track(cells, flag, ""; time_col, gap = bout_gap_frames(step)))
    path = img_label_props_path(img, vn)
    value = own == "track_id" ? Dict{Int,Float64}() :
        Dict{Int,Float64}(Int(l) => _bout_finite(v) ? Float64(v) : NaN for (l, v) in zip(cells.label, cells[!, own]))
    tracks = _load_tracks_with_labels(path, sizes, step)
    flat = !per_frame && any(((t, _),) -> size(t.coords, 2) > 2, tracks) &&
           @something(_stored_in_plane(tracks, value), detect_motion_dims(path, sizes, step).dims == 2)
    out = EventTrack[]
    for (tr, labels) in tracks
        b = get(bouts, tr.id, nothing); b === nothing && continue
        push!(out, EventTrack(flat ? _collapse_to_2d(tr) : tr, round.(Int, tr.t ./ step),
                              per_frame ? Float64[value[l] for l in labels] : Float64[], b.bouts, b.calls, b.measured))
    end
    (; tracks = sort!(out; by = t -> t.track.id), flat = all(t -> size(t.track.coords, 2) < 3, out))
end

# Every event of the picked populations' tracks, one row per phase, plus `uID`, `value_name`, `pop`. The reference
# is the same population's tracks. Also the images left out, and by image the minutes its window covers and whether
# it is read in the plane.
function _event_frame(imgs, uids, pop_type, targets, flag, measure, around)
    frames = DataFrame[]; skipped = Set{String}(); short = Tuple{Float64,String}[]
    reads = Dict{String,@NamedTuple{span::Float64, flat::Bool}}()
    for (img, uid) in zip(imgs, uids)
        tracks = Dict{String,Vector{EventTrack}}(); flat = false
        for vn in unique(String[String(t[1]) for t in targets])
            img_has_value_name(img, vn) || continue
            r = _event_tracks(img, vn, flag, measure)
            r === nothing ? push!(skipped, String(uid)) : (tracks[vn] = r.tracks; flat |= r.flat)
        end
        here = [t for t in targets if haskey(tracks, String(t[1]))]
        isempty(here) && continue
        step = img_physical_sizes(img)[2]; window = frames_in(around, step)
        window < 2 && (push!(short, (step, img.name)); continue)
        reads[String(uid)] = (; span = window_span(around, step), flat)
        members = _targets_frame(here, (vn, pops) ->
            pop_df(img, pop_type, pops; value_name = vn, granularity = :track, pop_cols = ["num_cells"],
                   expand_cluster_pops = false); whole_pops = true)
        nrow(members) == 0 && continue
        for g in groupby(members, [:value_name, :pop])
            vn, ids = String(first(g.value_name)), Set(Int.(g.label))
            d = track_events([t for t in tracks[vn] if t.track.id in ids], measure; window)
            d[!, :uID] .= String(uid); d[!, :value_name] .= vn; d[!, :pop] .= String(first(g.pop))
            push!(frames, d)
        end
    end
    isempty(short) || error("Set Around to at least $(round(2 * maximum(first, short); sigdigits = 3)) min: " *
                            "$(maximum(short)[2]) has a frame every $(round(maximum(first, short); sigdigits = 3)) min and a turn needs two steps")
    (isempty(frames) ? DataFrame() : reduce(vcat, frames), skipped, reads)
end

"""
    event_rows(events, measure; view, readout) -> DataFrame

The rows a view draws on, each with `shown` (the value plotted) and `left_out` (why not; "" when shown). One
phase keeps its own rows; `"phases"` shows an event only when every phase of the measure is there, and
otherwise gives all its rows the first reason. The difference readout also needs a reference (`noReference`).
"""
function event_rows(events::DataFrame, measure::AbstractString; view::AbstractString, readout::AbstractString)::DataFrame
    d = view == "phases" ? copy(events) : events[events.phase .== view, :]
    diff = readout == "difference"
    d[!, :shown] = diff ? d.value .- d.reference : copy(d.value)
    d[!, :left_out] = String[!isempty(r) ? r : diff && !isfinite(v) ? "noReference" : "" for (r, v) in zip(d.reason, d.shown)]
    if view == "phases"
        why = Dict{Any,String}()                      # an event's rows stand in phase order
        ids = collect(zip(d.uID, d.value_name, d.pop, d.track_id, d.event))
        for (k, r) in zip(ids, d.left_out); isempty(get(why, k, "")) && (why[k] = r); end
        d[!, :left_out] = String[why[k] for k in ids]
    end
    d.shown[.!isempty.(d.left_out)] .= NaN
    d
end

# the mean of `col` over events, then tracks, then images, then (with `unit_map`) replicates
function _event_unit_mean(d, col::Symbol, unit_map)
    d = DataFrame(unit = String[string(unit_map === nothing ? u : get(unit_map, u, u)) for u in d.uID],
                  uID = d.uID, track_id = d.track_id, v = d[!, col])
    d = d[isfinite.(d.v), :]
    nrow(d) == 0 && return nothing
    for by in ([:unit, :uID, :track_id], [:unit, :uID], [:unit]); d = combine(groupby(d, by), :v => mean => :v); end
    mean(d.v)
end

# What a reader needs to judge a series: how many events, tracks and images are in it, how many events are not and
# why, and the plain values behind a difference. One entry per series and phase, those with nothing to draw included.
function _event_counts(rows::DataFrame; by_image, attr_map, pop_order, attr_order, unit_map)
    groups = _series_groups(rows; by_image, group_col = "phase", attr_map, pop_order, attr_order)
    out = map(groups) do g
        d = g.sub[isempty.(g.sub.left_out), :]
        why = g.sub.left_out[.!isempty.(g.sub.left_out)]
        Dict{String,Any}("pop" => g.sid, "value_name" => g.vn, "uID" => g.uid, "phase" => g.grp, "n" => nrow(d),
                         "nTracks" => length(unique(zip(d.uID, d.track_id))), "nImages" => length(unique(d.uID)),
                         "leftOut" => Dict{String,Int}(r => count(==(r), why) for r in unique(why)),
                         "value" => _event_unit_mean(d, :value, unit_map), "reference" => _event_unit_mean(d, :reference, unit_map),
                         "speed" => _event_unit_mean(d, :speed, unit_map))
    end
    _in_phase_order(out, e -> e["phase"])
end

# the images `shared_images` took out of the plot
_images_out(r)::Set{String} = haskey(r, "unevenImages") && r["unevenImages"]["leftOut"] ? Set{String}(r["unevenImages"]["images"]) : Set{String}()

# the levels of a categorical axis sort by name, which puts "after" first
_in_phase_order(v, phase) = (at = Dict{Any,Int}(); key(e) = get!(at, (e["uID"], e["value_name"], e["pop"]), length(at));
                             foreach(key, v); sort(v; by = e -> (key(e), something(findfirst(==(phase(e)), EVENT_PHASES), 0))))

"""
    contact_event_summary(events, measure, chart_type; view, readout, cross, unit_map, attr_map, …) -> Dict

The plot response from `_event_frame`'s rows: `_summary_agg`'s boxplot, points or bar, with one dot per track
on a single image and one per image or replicate (`unit_map`) across images (`cross`), plus `eventCounts`. In the
`"phases"` view the series' `group` is the phase and the test is between phases, paired, within each population; grouped
by attribute (`attr_map`) it is between the groups, within each population and phase.
"""
function contact_event_summary(events::DataFrame, measure::AbstractString, chart_type::AbstractString;
                               view::AbstractString = "before", readout::AbstractString = "value", cross::Bool = false,
                               unit_map = nothing, attr_map = nothing, pop_order = nothing, attr_order = nothing,
                               image_agg::Symbol = :mean, shared_images::Bool = false, max_points::Int = 1500,
                               stats_enabled::Bool = false, stats_test::Symbol = :auto, stats_paired::Bool = false)::Dict{String,Any}
    phases = view == "phases"
    rows = nrow(events) == 0 ? events : event_rows(events, measure; view, readout)
    d = nrow(rows) == 0 ? rows : rows[isempty.(rows.left_out), :]
    if nrow(d) > 0
        d = combine(groupby(d, [:uID, :value_name, :pop, :track_id, :phase]), :shown => mean => measure)
        # the image is a level of its own: a mouse's images weigh the same however many contacts each has
        # on one image the track is the unit, which is what pairs its phases
        cross ? (d = _image_agg_frame(d, measure; group_col = "phase", agg = image_agg)) :
        phases ? (d.uID = string.(d.value_name, "|", d.track_id)) : select!(d, Not(:uID))
    end
    r = _summary_agg(d, chart_type; measure, granularity = :track, nbins = 30, normalize = :none,
                     by_image = false, var_cols = Set([String(measure)]), group_by = phases ? "phase" : nothing,
                     raw_points = true, max_points, stat_unit = cross ? :image : :individual, image_agg, unit_map,
                     shared_images, attr_map, pop_order, attr_order, stats_enabled, stats_test,
                     stats_paired = stats_paired || (phases && attr_map === nothing),
                     stats_across_groups = phases && attr_map === nothing)
    # the track pairs its phases, but n is still tracks of one image
    c = get(r, "comparisons", nothing)
    !cross && phases && c !== nothing && haskey(c, "n") && (c["findings"] = stats_qc_findings(c["n"], ones(Int, length(c["n"]))))
    cross || foreach(s -> delete!(s, "pointUids"), r["series"])
    r["series"] = _in_phase_order(r["series"], e -> e["group"])
    # of the images drawn: `shared_images` takes some out
    nrow(rows) == 0 || (rows = rows[.!in.(rows.uID, Ref(_images_out(r))), :])
    r["eventCounts"] = nrow(rows) == 0 ? Any[] :
        _event_counts(rows; by_image = attr_map !== nothing, attr_map, pop_order, attr_order, unit_map)
    r
end

"""
    contact_event_data(imgs, uids, pop_type, targets, chart_type; flag, measure, around, view, readout, cross, raw, …) -> Dict

`measure` (`speed`, `turningAngle`, `straightness`, or a shape or intensity column) before, during and after the
bouts of the 0/1 `flag`, in the tracks of the `targets` populations (`(value_name, pop)` pairs). `around` is the
length of *before* and *after* in minutes, taken as whole frames of each image (`spans` in the response: the
shortest and longest). `nSkipped` = images without the flag or the measure; `nInPlane`, `nIn3D` = how the images'
tracks are read, as their stored track speeds were. `raw` returns every event instead
(`eventRows`). Columns that change around a contact by definition, or look beyond their own frame, are refused.
"""
function contact_event_data(imgs::AbstractVector{<:CciaImage}, uids::AbstractVector, pop_type::PopTypeArg,
                            targets::AbstractVector{<:Tuple}, chart_type::AbstractString; flag::AbstractString,
                            measure::AbstractString, around::Real, view::AbstractString = "before",
                            readout::AbstractString = "value", raw::Bool = false, kw...)::Dict{String,Any}
    view in EVENT_VIEWS || error("view must be one of $(join(EVENT_VIEWS, ", "))")
    readout in EVENT_READOUTS || error("readout must be value or difference")
    is_flag_measure(flag) || error("'$flag' is not a contact")
    haskey(EVENT_MOTILITY, measure) || (measure = _named_measure(imgs, first(targets)[1], measure; pop_type, also = first.(targets)))
    haskey(EVENT_MOTILITY, measure) || any(t -> measure in _var_measure_set(imgs, t[1]), targets) ||
        error("'$measure' can't be read around a contact: pick a movement, shape or intensity measure")
    view == "during" && !("during" in event_phases(measure)) && error("Straightness depends on length, so it has no value during a contact")
    events, skipped, reads = _event_frame(imgs, uids, pop_type, targets, flag, measure, around)
    r = contact_event_summary(events, measure, chart_type; view, readout, pop_order = targets, kw...)
    gone = _images_out(r)
    spans, flat = Float64[x.span for (u, x) in reads if !(u in gone)], Bool[x.flat for (u, x) in reads if !(u in gone)]
    if raw
        keep = [n for n in names(events) if n != "speed" || measure == "straightness"]
        r = Dict{String,Any}("chartType" => "raw", "measure" => String(measure), "granularity" => "track", "series" => Any[],
                         "eventRows" => [Dict{String,Any}(n => e[n] for n in keep) for e in eachrow(events) if !(e.uID in gone)])
    end
    r["measure"] = String(measure); r["eventFlag"] = String(flag); r["eventView"] = String(view); r["eventReadout"] = String(readout)
    r["aroundMinutes"] = Float64(around); r["spans"] = isempty(spans) ? Float64[] : [extrema(spans)...]
    r["nSkipped"] = length(skipped)
    haskey(EVENT_MOTILITY, measure) && (r["nInPlane"] = count(flat); r["nIn3D"] = count(!, flat))
    _attach_stale_pops!(r, imgs, pop_type, _target_refs(targets))
end
