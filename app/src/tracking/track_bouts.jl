# ── Bouts: how long a track stays in contact or in a state ─────────────────────────────────────
#
# A bout is one unbroken stretch of a per-cell flag or level along a track. `track_props` turns bouts
# into per-track columns, Cluster tracks into features, and the bout-duration plot into a survival
# curve. All three read them from here, so they cannot disagree. Rules: docs/TRACKING.md → *Bouts*.
#
# An observed bout is often cut short, by the end of the movie or by the cell leaving the volume, so
# durations are summarised as censored data:
#   Kaplan EL & Meier P (1958), J Am Stat Assoc 53:457-481, doi:10.1080/01621459.1958.10501452
# Only bouts whose start was seen enter the estimate. One already running when the track starts is more
# likely to be a long one (Beltman et al. 2009, J Immunol Methods 347:54-69,
# doi:10.1016/j.jim.2009.05.013), so taking it as right-censored would bias the curve.
#
# Pure over vectors and cell tables: no image, no I/O.

using DataFrames: DataFrame, nrow

"""What one frame of a track says about a bout. Lower wins when a track holds two cells in one frame."""
@enum BoutFrame BOUT_IN = 0 BOUT_OUT = 1 BOUT_FAR = 2 BOUT_NO_TARGET = 3 BOUT_UNMEASURED = 4

"""One bout: its track, first and last frame inside, and whether its start and its end were seen."""
struct TrackBout
    first::Int
    last::Int
    start_seen::Bool
    end_seen::Bool
end
# a one-frame bout lasts one interval, not zero
bout_frames(b::TrackBout)::Int = b.last - b.first + 1
is_censored(b::TrackBout)::Bool = !(b.start_seen && b.end_seen)

# A target-free gap this long or shorter does not end a contact; converted per image (`bout_gap_frames`).
const BOUT_GAP_MIN = 1.0
"""
    bout_gap_frames(time_step) -> Int

How many target-free frames a contact bout bridges on an image `time_step` min/frame apart: the frames
missed within `BOUT_GAP_MIN`, at least one — as the tracker's own gap setting converts (`time_param_frames`, "missed").
"""
bout_gap_frames(time_step::Real)::Int = max(frames_in(BOUT_GAP_MIN, time_step) - 1, 1)

"""
    track_bouts(frames, states; gap) -> Vector{TrackBout}

The bouts of ONE track. `frames` are its cells' frame indices (any order, gaps allowed), `states` what
each says (`BoutFrame`), `gap` the most target-free frames a bout bridges.

- A frame with no cell, or whose value was not measured, says nothing: bridged whatever its length.
- `BOUT_NO_TARGET` frames are bridged up to `gap`. In a stretch that mixes both, only these count.
  A longer stretch ends the bout with its end unseen, and a bout right after it starts with its start unseen.
- `BOUT_FAR`, a target in the frame but no distance to it, is further away than the distance is searched for, or a
  cell that got no surface there. Bridged like a target-free frame; a longer stretch of it alone was outside.
- The bout holding the track's first measured frame has its start unseen; the last one's, its end.
"""
function track_bouts(frames::AbstractVector{<:Real}, states::AbstractVector{BoutFrame}; gap::Integer)::Vector{TrackBout}
    length(frames) == length(states) || throw(ArgumentError("one state per frame"))
    ord = sort!([i for i in eachindex(frames) if isfinite(frames[i])]; by = i -> (frames[i], Int(states[i])))
    out = TrackBout[]
    first_in = last_in = 0
    open = start_seen = false
    prev = BOUT_UNMEASURED              # the last measured state; UNMEASURED = none yet, or lost behind a long gap
    free = far = 0; at = nothing        # the frames without a distance since the last measured one, and those BOUT_FAR
    for i in ord
        f = round(Int, frames[i])
        f == at && continue             # a second cell of the track in this frame: the lower state won
        at = f
        s = states[i]
        s == BOUT_UNMEASURED && continue
        if s == BOUT_NO_TARGET || s == BOUT_FAR
            free += 1; far += s == BOUT_FAR
            if free > gap
                outside = far > gap >= free - far
                open && push!(out, TrackBout(first_in, last_in, start_seen, outside))
                open = false
                prev = outside ? BOUT_OUT : BOUT_UNMEASURED
            end
            continue
        end
        free = far = 0
        if s == BOUT_IN
            open || ((open, first_in, start_seen) = (true, f, prev == BOUT_OUT))
            last_in = f
        elseif open
            push!(out, TrackBout(first_in, last_in, start_seen, true))
            open = false
        end
        prev = s
    end
    open && push!(out, TrackBout(first_in, last_in, start_seen, false))
    out
end

"""
    bout_frame_calls(frames, states; gap) -> Vector{Tuple{Int,Symbol}}

What each frame of ONE track counts as under `track_bouts`' rules, in frame order, once per frame: `:in`, `:out`
(measured outside, or `BOUT_FAR` in a stretch long enough to be outside), `:unknown` (in a stretch without a
distance over `gap` that says nothing) or `:bridged` (too short a stretch to count, or not measured).
"""
function bout_frame_calls(frames::AbstractVector{<:Real}, states::AbstractVector{BoutFrame}; gap::Integer)
    length(frames) == length(states) || throw(ArgumentError("one state per frame"))
    ord = sort!([i for i in eachindex(frames) if isfinite(frames[i])]; by = i -> (frames[i], Int(states[i])))
    out = Tuple{Int,Symbol}[]
    stretch = Tuple{Int,BoutFrame}[]        # places in `out` since the last measured distance
    function settle!()
        far = count(x -> x[2] == BOUT_FAR, stretch); none = length(stretch) - far
        length(stretch) > gap && for (k, s) in stretch
            out[k] = (out[k][1], s == BOUT_FAR && far > gap ? :out : none <= gap < far ? :bridged : :unknown)
        end
        empty!(stretch)
    end
    for i in ord
        f = round(Int, frames[i])
        !isempty(out) && out[end][1] == f && continue       # a second cell of the track: the lower state won
        s = states[i]
        push!(out, (f, s == BOUT_IN ? :in : s == BOUT_OUT ? :out : :bridged))
        s in (BOUT_NO_TARGET, BOUT_FAR) ? push!(stretch, (length(out), s)) : s == BOUT_UNMEASURED || settle!()
    end
    settle!()
    out
end

"""
    flag_bout_states(flag) -> Vector{BoutFrame}
    flag_bout_states(flag, distance, frames, nearest, labels) -> Vector{BoutFrame}

A 0/1 flag per cell. A contact flag is stored as 0 wherever no distance was found, which the other columns
of ALL the table's cells tell apart: `nearest` is the target cell each `distance` is to, `labels` the cells
themselves. A frame held no target for a cell when no cell there has a distance, or only to this cell (a cell
is never its own target). Otherwise there was one: `BOUT_FAR`.
"""
flag_bout_states(flag::AbstractVector)::Vector{BoutFrame} =
    BoutFrame[!_bout_finite(v) ? BOUT_UNMEASURED : v != 0 ? BOUT_IN : BOUT_OUT for v in flag]
function flag_bout_states(flag::AbstractVector, distance::AbstractVector, frames::AbstractVector,
                          nearest::AbstractVector, labels::AbstractVector)::Vector{BoutFrame}
    targets = Dict{Any,Set{Any}}()
    for (f, d, n) in zip(frames, distance, nearest)
        _bout_finite(d) && push!(get!(targets, f, Set{Any}()), n)
    end
    held(i) = any(n -> !isequal(n, labels[i]), get(targets, frames[i], ()))
    BoutFrame[s != BOUT_OUT || _bout_finite(distance[i]) ? s : held(i) ? BOUT_FAR : BOUT_NO_TARGET
              for (i, s) in enumerate(flag_bout_states(flag))]
end
_bout_finite(v) = v isa Real && isfinite(v)

"""
    level_bout_states(vals, level) -> Vector{BoutFrame}

One level of a categorical column, keyed as `track_props` keys its shares (`_catkey`). A cell with no value
(an HMM state at a track's start) was not measured.
"""
level_bout_states(vals::AbstractVector, level::AbstractString)::Vector{BoutFrame} =
    BoutFrame[ismissing(v) || (v isa Real && !isfinite(v)) ? BOUT_UNMEASURED :
              _catkey(v) == level ? BOUT_IN : BOUT_OUT for v in vals]

# ── Column names ──────────────────────────────────────────────────────────────────────────────────

# per-track bout columns: `{flag}{suffix}`, or `{column}.{level}{suffix}` for a categorical column
# …and a contact flag's own, which need the partners its run recorded (contact_partners.jl)
const _TRACK_PARTNER_SUFFIXES = (".nPartners", ".timePerPartner")
const _TRACK_BOUT_SUFFIXES = (".nBouts", ".boutMean", ".boutMax", ".nCensored", _TRACK_PARTNER_SUFFIXES...)
_bout_suffix(c::AbstractString) =
    (i = findfirst(s -> endswith(c, s), _TRACK_BOUT_SUFFIXES); i === nothing ? "" : _TRACK_BOUT_SUFFIXES[i])
"""Is `col` a per-track bout column (`….nBouts`, `….boutMean`, `….boutMax`, `….nCensored`, and of a contact `….nPartners`, `….timePerPartner`)?"""
is_track_bout_col(col::AbstractString)::Bool = !isempty(_bout_suffix(col))
"""The bout columns among `cols` — what a per-track read hands `track_props` as `bouts`."""
track_bout_cols(cols)::Vector{String} =
    cols === nothing ? String[] : String[c for c in String.(collect(cols)) if is_track_bout_col(c)]

# the 0/1 flags a cell table holds; anything else has bouts per level
const _FLAG_MEASURE = r"\.cell\.(contact#|inside#|is\.(aggregate|isolated)(#|$))"
is_flag_measure(col::AbstractString)::Bool = occursin(_FLAG_MEASURE, col)
"""The distance and nearest-target columns stored beside a contact flag; `nothing` for any other measure."""
contact_companion_cols(col::AbstractString)::Union{Tuple{String,String},Nothing} =
    occursin(".cell.contact#", col) ? Tuple(replace(String(col), ".cell.contact#" => ".cell.$k#"; count = 1)
                                            for k in ("min_distance", "contact_id")) : nothing
"""The columns a bout read of `base` needs from the cell table, of those it `has`."""
bout_read_cols(base::AbstractString, has)::Vector{String} =
    String[c for c in (String(base), something(contact_companion_cols(base), ())...) if c in has]

# `motif.class` has no bouts: its cells are the best windows of one set length, overlapping ones merged
# (`motif_discovery_run.py`), so a run follows those settings and not the cell.
# `col` split into its level ("" for a flag) and suffix, given its base; `nothing` when it names no bouts of it
function _bout_level(col::AbstractString, base::AbstractString)
    base == MOTIF_CLASS_COL && return nothing
    suf = _bout_suffix(col)
    suf in _TRACK_PARTNER_SUFFIXES && contact_companion_cols(base) === nothing && return nothing
    mid = chopsuffix(chopprefix(String(col), base), suf)
    is_flag_measure(base) ? (isempty(mid) ? ("", suf) : nothing) :
        (startswith(mid, ".") && ncodeunits(mid) > 1 ? (String(mid[2:end]), suf) : nothing)
end

# ── Over a cell table ─────────────────────────────────────────────────────────────────────────────

# per row what `base` (at `level`, "" for a flag) says
function _bout_states(cells, base::AbstractString, level::AbstractString, time_col::AbstractString)
    isempty(level) || return level_bout_states(cells[!, base], level)
    by = contact_companion_cols(base)
    by !== nothing && all(in(names(cells)), by) || return flag_bout_states(cells[!, base])
    flag_bout_states(cells[!, base], cells[!, by[1]], cells[!, time_col], cells[!, by[2]], cells[!, "label"])
end

"""
    bouts_by_track(cells, base, level; time_col, gap) -> Vector{(; track_id, measured, bouts, calls)}

The bouts of every track in a cell table (`label`, `track_id`, `time_col`, `base` and, for a contact, its
`contact_companion_cols`), sorted by track. The WHOLE table: which frames held a target is read off every cell. `measured` = at least one frame says inside or outside; `calls` = `bout_frame_calls`.
"""
function bouts_by_track(cells, base::AbstractString, level::AbstractString; time_col::AbstractString, gap::Integer)
    states = _bout_states(cells, base, level, time_col)
    times = _bout_times(cells, time_col)
    [(; track_id = t, measured = _bout_measured(times, states, rows), bouts = track_bouts(times[rows], states[rows]; gap),
        calls = bout_frame_calls(times[rows], states[rows]; gap)) for (t, rows) in _bout_track_rows(cells)]
end

# each track's rows in a cell table, sorted by track; its cells' frames; and whether any frame said inside or outside
function _bout_track_rows(cells)::Vector{Tuple{Int,Vector{Int}}}
    rows = Dict{Int,Vector{Int}}()
    for (i, t) in enumerate(cells[!, "track_id"])
        is_track_id(t) && push!(get!(rows, Int(t), Int[]), i)
    end
    [(t, rows[t]) for t in sort!(collect(keys(rows)))]
end
_bout_times(cells, time_col)::Vector{Float64} = Float64[_bout_finite(t) ? Float64(t) : NaN for t in cells[!, time_col]]
_bout_measured(times, states, rows)::Bool = any(i -> isfinite(times[i]) && states[i] in (BOUT_IN, BOUT_OUT, BOUT_FAR), rows)

# One bout column's value for a track. Observed lengths, so the mean and the longest are lower bounds
# while `nCensored` > 0. A measured track that was never inside has 0 bouts and no length.
function _bout_value(tr, suffix::AbstractString, time_step::Real)::Float64
    tr.measured || return NaN
    suffix == ".nBouts" && return length(tr.bouts)
    suffix == ".nCensored" && return count(is_censored, tr.bouts)
    isempty(tr.bouts) && return NaN
    n = bout_frames.(tr.bouts)
    (suffix == ".boutMax" ? maximum(n) : sum(n) / length(n)) * time_step
end

"""
    track_bout_table(cells, cols; time_col, time_step, props_path = nothing) -> DataFrame

`track_id` plus each bout column of `cols` that `cells` can give, in minutes where it is a length. A
column whose base is not in `cells` is left out; a level that never occurs has 0 bouts. The partner columns of a
contact need the record beside `props_path` (`read_contact_partners`) and are left out without one.
"""
function track_bout_table(cells, cols; time_col::AbstractString, time_step::Real, props_path = nothing)::DataFrame
    has = Set(names(cells)); gap = bout_gap_frames(time_step)
    out = DataFrame(track_id = sort!(unique(Int[Int(t) for t in cells[!, "track_id"] if is_track_id(t)])))
    done = Dict{Tuple{String,String},Any}()
    for c in unique(String.(collect(cols)))
        base = track_aggregate_base(c, (); cell_cols = has); base === nothing && continue
        lv = _bout_level(c, base); lv === nothing && continue
        if lv[2] in _TRACK_PARTNER_SUFFIXES
            props_path === nothing && continue
            trs = get!(done, (base, "partners")) do
                p = read_contact_partners(props_path, base, cells).partners
                p === nothing ? nothing : partner_bouts_by_track(cells, base, p; time_col, gap)
            end
            trs === nothing || (out[!, c] = Float64[_partner_value(tr, lv[2], time_step) for tr in trs])
            continue
        end
        trs = get!(() -> bouts_by_track(cells, base, lv[1]; time_col, gap), done, (base, lv[1]))
        out[!, c] = Float64[_bout_value(tr, lv[2], time_step) for tr in trs]     # same track order
    end
    out
end

# ── Durations as censored data ────────────────────────────────────────────────────────────────────

"""
    km_curve(durations, ended) -> (; time, survival, atRisk, events, median, followed)

Kaplan-Meier estimate of the share of bouts still running after `time`. `ended[i]` = the end of bout `i`
was seen; otherwise it is right-censored, and counts as at risk up to and including its own duration.
One entry per time a bout ended. `median` = the first time the share is at or below one half, `nothing`
when the curve never gets there; `followed` = the longest duration seen, `nothing` without bouts.
"""
function km_curve(durations::AbstractVector{<:Real}, ended::AbstractVector{Bool})
    length(durations) == length(ended) || throw(ArgumentError("one `ended` per duration"))
    d = Float64[round(Float64(x); digits = 9) for x in durations]     # the same duration at two intervals ties
    time = Float64[]; survival = Float64[]; at_risk = Int[]; events = Int[]
    s = 1.0; med = nothing
    for t in sort!(unique(d[ended]))
        n = count(>=(t), d); e = count(i -> ended[i] && d[i] == t, eachindex(d))
        s *= (n - e) / n
        push!(time, t); push!(survival, s); push!(at_risk, n); push!(events, e)
        med === nothing && s <= 0.5 + 1e-12 && (med = t)
    end
    (; time, survival, atRisk = at_risk, events, median = med, followed = isempty(d) ? nothing : maximum(d))
end

"""
    median_of_units(medians, followed) -> Float64 | nothing

The median over images or replicates of their own medians, where `nothing` = not reached by
`followed[i]`. Such a unit's median is somewhere above what it was followed for, so the middle is only
known when every one of them was followed at least that long; otherwise `nothing`.
"""
function median_of_units(medians::AbstractVector, followed::AbstractVector)
    n = length(medians); n == 0 && return nothing
    v = sort!(Float64[m === nothing ? Inf : Float64(m) for m in medians])
    mid = isodd(n) ? v[(n + 1) ÷ 2] : (v[n ÷ 2] + v[n ÷ 2 + 1]) / 2
    isfinite(mid) || return nothing
    upper = v[n ÷ 2 + 1]
    all(i -> medians[i] !== nothing || (followed[i] !== nothing && followed[i] >= upper), 1:n) ? mid : nothing
end
