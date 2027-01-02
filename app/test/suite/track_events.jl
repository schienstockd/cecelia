# A track before, during and after a bout (`track_events`), on positions whose answer is known by hand.

using Random: Xoshiro, randperm

const _EV_STATE = Dict('i' => Cecelia.BOUT_IN, 'o' => Cecelia.BOUT_OUT, 'f' => Cecelia.BOUT_FAR, 'n' => Cecelia.BOUT_NO_TARGET, 'u' => Cecelia.BOUT_UNMEASURED)

# One track from its frames, x positions (or an n × 2 matrix) and one letter per frame; `.` = not detected.
function _evt(id, letters, x; step = 1.0, gap = 1, values = Float64[])
    keep = [i for i in eachindex(letters) if letters[i] != '.']
    frames = keep .- 1; states = [_EV_STATE[letters[i]] for i in keep]
    xy = x isa AbstractMatrix ? Float64.(x[keep, :]) : [Float64.(x[keep]) zeros(length(keep))]
    Cecelia.EventTrack(Cecelia.Track(id, frames .* step, xy, step), frames, isempty(values) ? Float64[] : Float64.(values[keep]),
                       track_bouts(frames, states; gap), Cecelia.bout_frame_calls(frames, states; gap),
                       any(in((Cecelia.BOUT_IN, Cecelia.BOUT_OUT, Cecelia.BOUT_FAR)), states))
end
_walk(steps) = cumsum([0; steps])
_ev(d, phase, event = 1) = only(eachrow(d[(d.phase .== phase) .& (d.event .== event), :]))

@testset "frame calls agree with the bouts they are read beside" begin
    rng = Xoshiro(11)
    for _ in 1:1500, gap in (1, 3), pool in ("iiiooooffu", "iiioooonnu", "iiioooofnu")
        frames = sort(randperm(rng, 24)[1:16]); states = [_EV_STATE[rand(rng, collect(pool))] for _ in frames]
        bouts = track_bouts(frames, states; gap); calls = Cecelia.bout_frame_calls(frames, states; gap)
        @assert first.(calls) == frames
        inside = [f for (f, c) in calls if c == :in]
        ok = all(f -> any(b -> b.first <= f <= b.last, bouts), inside) && all(b -> b.first in inside && b.last in inside, bouts)
        # a seen start or end has an outside frame beside it, past bridged ones only; and the other way round,
        # except where a stretch mixes both kinds of frame without a distance (track_bouts ends the bout unseen)
        beside(v) = (i = findfirst(c -> c[2] != :bridged, v); i !== nothing && v[i][2] == :out)
        agree = issubset("fn", pool) ? (<=) : (==)
        ok &= all(b -> agree(b.start_seen, beside(reverse([c for c in calls if c[1] < b.first]))) &&
                       agree(b.end_seen, beside([c for c in calls if c[1] > b.last])), bouts)
        ok || (@test (frames, states, gap) === nothing; break)
    end
    @test Cecelia.bout_frame_calls([0, 1, 2, 3], [_EV_STATE[c] for c in "onni"]; gap = 1) == [(0, :out), (1, :unknown), (2, :unknown), (3, :in)]
    @test Cecelia.bout_frame_calls([0, 1, 2, 3], [_EV_STATE[c] for c in "offi"]; gap = 1)[2:3] == [(1, :out), (2, :out)]
    # a minute of frames beyond the search range was outside; frames without a target beside them say nothing
    @test last.(Cecelia.bout_frame_calls(0:4, [_EV_STATE[c] for c in "offni"]; gap = 1)) == [:out, :out, :out, :bridged, :in]
    @test last.(Cecelia.bout_frame_calls(0:3, [_EV_STATE[c] for c in "ofni"]; gap = 1)) == [:out, :unknown, :unknown, :in]
    @test_throws ArgumentError Cecelia.bout_frame_calls([0, 1], [Cecelia.BOUT_IN]; gap = 1)
end

@testset "phases are read on their own positions" begin
    # 1 µm/min outside, 5 inside, 100 on the steps into and out of the contact
    x = _walk([1, 1, 1, 1, 100, 5, 5, 100, 1, 1, 1])                      # frames 0:11, inside 5:7
    d = track_events([_evt(1, "ooooo" * "iii" * "oooo", x)], "speed"; window = 3)
    b, i, a = _ev(d, "before"), _ev(d, "during"), _ev(d, "after")
    @test (b.lo, b.hi, b.value) == (1, 4, 1.0) && (i.lo, i.hi, i.value) == (5, 7, 5.0) && (a.lo, a.hi, a.value) == (8, 11, 1.0)
    @test (b.first, b.last) == (5, 7) && all(isempty, d.reason) && all(isnan, d.reference) && all(==(0), d.n_reference)
    # minutes, not frames
    @test _ev(track_events([_evt(1, "oooooiiioooo", x; step = 0.5)], "speed"; window = 3), "during").value == 10
    @test_throws ArgumentError track_events(Cecelia.EventTrack[], "speed"; window = 1)
end

@testset "why a phase is left out" begin
    x = _walk(ones(11)); why(l, p; w = 2, k = 1) = _ev(track_events([_evt(1, l, x)], "speed"; window = w), p, k).reason
    @test why("iiiooooooooo", "before") == "startUnseen" && why("iiiooooooooo", "after") == ""
    @test why("oooooooooiii", "after") == "endUnseen" && why("oooooooooiii", "before") == ""
    @test why("oooiioiiooooo"[1:12], "after") == "otherBout" && why("oooiioiioooo", "before"; k = 2) == "otherBout"
    @test why("ooiiioooo...", "before") == "notMeasured"                  # the track starts inside the window
    @test why("ooooiiioo...", "after") == "notMeasured"
    @test why("oooonniiiooo", "before") == "startUnseen"
    @test why("onnooiiioooo", "before"; w = 4) == "notMeasured"           # two frames without a target, farther back
    @test why("oonooiiioooo", "before"; w = 4) == ""                      # one is bridged
    # the window's far frame counts: another contact, or an unknown frame, in exactly that one
    @test why("ooiooooiiooo", "before"; w = 4, k = 2) == "otherBout" && why("ooiooooiiooo", "before"; w = 3, k = 2) == ""
    @test why("oooiioooiooo", "after"; w = 3) == "otherBout" && why("oooiioooiooo", "after"; w = 2) == ""
    @test why("onnooooiiooo", "before"; w = 4) == "notMeasured" && why("onnooooiiooo", "before"; w = 3) == ""
    @test why("oooiioooonno", "after"; w = 4) == "notMeasured" && why("oooiioooonno", "after"; w = 3) == ""
    @test why("oooooioooooo", "during") == "tooShort" && why("oooooiiooooo", "during") == ""
    turn(l, p) = _ev(track_events([_evt(1, l, x)], "turningAngle"; window = 2), p).reason
    @test turn("oooooiiooooo", "during") == "tooShort" && turn("oooooiiioooo", "during") == ""
end

@testset "a missing frame adds no turn, and no step" begin
    # right turns everywhere, 90° each: a turn across the missing frame would read less
    xy = [0 0; 1 0; 1 1; 0 1; 0 0; 1 0; 1 1; 0 1; 0 0; 1 0; 1 1; 0 1]
    d = track_events([_evt(1, "ooo.oooiiiii", xy)], "turningAngle"; window = 6)
    @test _ev(d, "before").value ≈ 90 && _ev(d, "during").value ≈ 90
    # too few positions either side of it to hold a turn: no value, not a wrong one
    d = track_events([_evt(1, "oooo.ooiiiii", xy)], "turningAngle"; window = 3)
    @test _ev(d, "before").reason == "notMeasured"
end

@testset "the reference: tracks without a contact, on the same frames" begin
    x(v) = _walk(fill(v, 11)); contact = _evt(1, "oooooiiioooo", x(1))
    free = [_evt(2, "oooooooooooo", x(3)), _evt(3, "oooooooooooo", x(5))]
    others = [_evt(4, "oooooooooooi", x(90)),                             # has a contact, elsewhere in time
              _evt(5, "uuuuuuuuuuuu", x(90)),                             # never measured
              _evt(6, "oooo........", x(90)), _evt(7, "....oooooooo", x(90))]   # miss one end of the window 1:4
    d = track_events([contact; free; others], "speed"; window = 3); d = d[d.track_id .== 1, :]
    b = _ev(d, "before"); @test (b.reference, b.n_reference) == (4, 2)
    # an event that is left out is compared with nothing
    left = track_events([_evt(1, "iiiooooooooo", x(1)); free], "speed"; window = 3)
    @test _ev(left, "before").n_reference == 0 && isnan(_ev(left, "before").reference)
    # from frame 8 on, track 7 is there at both ends
    a = _ev(d, "after"); @test a.n_reference == 3 && a.reference ≈ 98 / 3
end

@testset "a per-frame value is the mean over the phase's frames; straightness has no during" begin
    v = [NaN, 2, 4, 6, 9, 9, 9, 1, NaN, 3, 7, 7]
    d = track_events([_evt(1, "ooooiiiooooo", zeros(12); values = v)], "area"; window = 3)
    @test _ev(d, "before").value == 4 && _ev(d, "during").value == 9 && _ev(d, "after").value ≈ 11 / 3
    xy = [0 0; 1 0; 2 0; 2 2; 3 3; 3 3; 3 3; 4 3; 5 3; 6 3; 6 3; 6 3]
    d = track_events([_evt(1, "ooooiiiooooo", xy)], "straightness"; window = 3)
    @test d.phase == ["before", "after"]
    @test _ev(d, "before").value ≈ hypot(2, 2) / 4 && _ev(d, "before").speed ≈ 4 / 3 && _ev(d, "after").value ≈ 1
end
