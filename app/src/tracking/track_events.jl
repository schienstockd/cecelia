# ── Events: a track before, during and after a bout ────────────────────────────────────────────────
#
# An event is one bout (track_bouts.jl) of a 0/1 flag on a tracked cell; a contact is the first use. Around
# it a track is cut into three phases, and a measure is taken on each phase alone, next to the same measure
# on the tracks of the image that never had such a bout. Rules: docs/TRACKING.md → *Around a contact*.
#
# A phase is a sub-track. The stored per-cell columns can't be averaged over one: `live.cell.speed` belongs to
# the step ENDING at its cell and `live.cell.angle` to a turn one cell earlier, so the first frames of a phase
# would bring in the phase before.
#
# Pure over tracks: no image, no I/O.

using DataFrames: DataFrame

const EVENT_PHASES = ("before", "during", "after")
# measures taken on the phase's positions; anything else is a per-frame value, averaged over its frames
const EVENT_MOTILITY = Dict{String,Function}("speed" => track_speed, "turningAngle" => track_mean_turning_angle,
                                             "straightness" => track_straightness)
"""The phases a measure has. Straightness falls with length and bouts differ in length, so it has no `during`."""
event_phases(measure::AbstractString)::Vector{String} =
    String[p for p in EVENT_PHASES if !(p == "during" && measure == "straightness")]

"""
    EventTrack(track, frames, values, bouts, calls, measured)

One track as the events read it: its positions (`Track`, with the frame interval), the frame and the per-frame
value of each (`values` empty for a motility measure), and its entry of `bouts_by_track`.
"""
struct EventTrack
    track::Track
    frames::Vector{Int}
    values::Vector{Float64}
    bouts::Vector{TrackBout}
    calls::Vector{Tuple{Int,Symbol}}
    measured::Bool
end

_has_frame(tr::EventTrack, f::Integer)::Bool = !isempty(searchsorted(tr.frames, f))

"""`measure` of `tr` on its positions from frame `lo` to `hi`, and on nothing outside them; `NaN` when they give none."""
function phase_value(tr::EventTrack, lo::Integer, hi::Integer, measure::AbstractString)::Float64
    at = searchsortedfirst(tr.frames, lo):searchsortedlast(tr.frames, hi)
    isempty(at) && return NaN
    f = get(EVENT_MOTILITY, measure, nothing)
    f === nothing || return f(Track(tr.track.id, tr.track.t[at], tr.track.coords[at, :], tr.track.frame_interval))
    v = filter(isfinite, tr.values[at])
    isempty(v) ? NaN : sum(v) / length(v)
end

# The frames of one phase of bout `k`, or why it has none: `(lo, hi, reason)`.
function _phase_span(tr::EventTrack, k::Integer, phase::AbstractString, window::Integer)
    b = tr.bouts[k]
    phase == "during" && return (b.first, b.last, "")
    before = phase == "before"
    (before ? b.start_seen : b.end_seen) || return (0, 0, before ? "startUnseen" : "endUnseen")
    # a seen start or end has an outside frame beside it, with at most bridged ones between
    i = before ? findlast(c -> c[1] < b.first && c[2] == :out, tr.calls) : findfirst(c -> c[1] > b.last && c[2] == :out, tr.calls)
    edge = tr.calls[i][1]
    lo, hi = before ? (edge - window, edge) : (edge, edge + window)
    any(j -> j != k && tr.bouts[j].first <= hi && tr.bouts[j].last >= lo, eachindex(tr.bouts)) && return (lo, hi, "otherBout")
    whole = _has_frame(tr, before ? lo : hi) && !any(c -> lo <= c[1] <= hi && c[2] == :unknown, tr.calls)
    (lo, hi, whole ? "" : "notMeasured")
end

"""
    track_events(tracks, measure; window) -> DataFrame

One row per event and phase (`event_phases`): `track_id`, `event` (its number on the track), `first`, `last` (the
bout's frames), `phase`, `lo`, `hi` (the phase's), `value`, `speed`, `reference`, `n_reference` and `reason`.

- *before* is the `window` frame intervals ending at the last outside frame ahead of the bout, *after* those
  starting at the first one behind it, *during* the bout. The step into and out of a bout is in no phase.
- `reason` is why there is no `value`: `startUnseen`, `endUnseen`, `otherBout` (another bout in the window),
  `notMeasured` (the track does not reach the window's far end, or a stretch of it is unknown), `tooShort`
  (too few positions inside the bout for the measure). Empty when there is one.
- `reference` is the mean over the tracks that were measured and never had such a bout, each on the same frames;
  a track counts when it has a position at both ends of them. `NaN` when there is none.
- `speed` is the speed on the same positions, which straightness is read with.
"""
function track_events(tracks::AbstractVector{EventTrack}, measure::AbstractString; window::Integer)::DataFrame
    window >= 2 || throw(ArgumentError("the window needs two frame intervals: a turn takes three positions"))
    free = [t for t in tracks if t.measured && isempty(t.bouts)]
    seen = Dict{Tuple{Int,Int},Tuple{Float64,Int}}()
    reference(lo, hi) = get!(seen, (lo, hi)) do
        v = filter(isfinite, Float64[phase_value(t, lo, hi, measure) for t in free if _has_frame(t, lo) && _has_frame(t, hi)])
        (isempty(v) ? NaN : sum(v) / length(v), length(v))
    end
    out = DataFrame(track_id = Int[], event = Int[], first = Int[], last = Int[], phase = String[], lo = Int[], hi = Int[],
                    value = Float64[], speed = Float64[], reference = Float64[], n_reference = Int[], reason = String[])
    for tr in tracks, k in eachindex(tr.bouts), phase in event_phases(measure)
        lo, hi, why = _phase_span(tr, k, phase, window)
        value = isempty(why) ? phase_value(tr, lo, hi, measure) : NaN
        isempty(why) && !isfinite(value) && (why = phase == "during" ? "tooShort" : "notMeasured")
        ref, n = isempty(why) ? reference(lo, hi) : (NaN, 0)
        push!(out, (tr.track.id, k, tr.bouts[k].first, tr.bouts[k].last, phase, lo, hi, value,
                    isempty(why) ? phase_value(tr, lo, hi, "speed") : NaN, ref, n, why))
    end
    out
end
