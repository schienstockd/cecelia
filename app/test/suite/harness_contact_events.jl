# ── Downstream harness: what a cell does before, during and after a planted contact ───────────────────
#
# Same entry point as the other harness files. 16 T cells, each with its own DC, which keeps 6 µm from it in
# the planted contact frames and 40 µm in the others: when a cell is in contact owes nothing to how it moves.
# Every cell walks at `_H8_FAST` and turns by exactly `_H8_TURN` each frame, so speed and turning angle are exact
# on any stretch. Through import, Track measures, Cell contacts and the plot's own read:
#   1. slow only during the contact → slower during, unchanged before and after;
#   2. cells that ignore the contact → no difference from the cells without one;
#   3. one frame without a DC inside the contact → still one contact, at 15 s and at 60 s a frame; longer → two;
#   4. a frame a cell was missed in adds no turn;
#   5. a slowdown of the whole movie is in the values, not in the difference;
#   6. a contact that runs to the end of the track has a before and no after, and is not in the side-by-side view.

const _H8_T = 30
const _H8_FAST, _H8_SLOW, _H8_TURN = 10.0, 2.0, 20.0
# kind → frames in contact (0-based)
const _H8_CONTACT = [:slow => 10:17, :ignores => 10:17, :late => 22:29, :never => 1:0]
const _H8_KINDS = (:dc, :tc)

# 4 T cells of each kind, then their DCs. `no_dc`, `missed`: frames (0-based) without any DC / any T cell;
# `slow_from`: every cell walks at half speed from this frame on.
function _plant_contact_events(; dt_min, no_dc = 1:0, missed = 1:0, slow_from = _H8_T)
    kinds = repeat(first.(_H8_CONTACT); inner = 4); inside = Dict(_H8_CONTACT)
    tc = map(enumerate(kinds)) do (k, kind)
        xy = zeros(_H8_T, 2); xy[1, :] .= (250.0 * ((k - 1) % 4 + 1), 250.0 * ((k - 1) ÷ 4 + 1)); θ = k * 0.7
        for f in 1:_H8_T-1                                          # the step from frame f - 1 to f
            v = kind == :slow && f in inside[kind] && f - 1 in inside[kind] ? _H8_SLOW : _H8_FAST
            θ += deg2rad(_H8_TURN)
            xy[f+1, :] .= xy[f, :] .+ v * dt_min * (f > slow_from ? 0.5 : 1.0) .* (cos(θ), sin(θ))
        end
        PlantedTrack(:tc, xy, (; kind))
    end
    dc = map(zip(tc, kinds)) do (t, kind)
        xy = t.xy .+ [(f in inside[kind] ? 6.0 : 40.0) * (c == 1) for f in 0:_H8_T-1, c in 1:2]
        xy[no_dc .+ 1, :] .= NaN
        PlantedTrack(:dc, xy, (;))
    end
    for t in tc; t.xy[missed .+ 1, :] .= NaN; end
    vcat(tc, dc), kinds
end

@testset "harness — around planted contacts" begin
    proj = create_project!(name = "harness-contact-events")
    set  = add_set!(proj; name = "s1"); save!(proj)
    harness_install_plugin!()
    try
        kinds = String[]
        function planted(name; dt_s = 30.0, kw...)
            tracks, ks = _plant_contact_events(; dt_min = dt_s / 60, kw...); kinds = ks
            im = harness_image!(set; name, sx = 0.5, sy = 0.4, dt_s, n_frames = _H8_T)
            harness_kind_cells!(im, tracks, "pts", _H8_KINDS; order = n -> randperm(Xoshiro(3), n))
            harness_kind_gates!(im, "pts", _H8_KINDS)
            harness_run("tracking.track_measures", im, Dict("valueName" => "pts", "dims" => "2D"))
            harness_run("spatialAnalysis.cellContacts", im, Dict{String,Any}(
                "popsA" => ["pts/tc"], "popsB" => ["pts/dc"], "maxContactDist" => 10.0))
            im
        end
        C = ""
        ask(img; frames = 4, kw...) = contact_event_data([img], [img.uid], "flow", [("pts", "/tc")], "boxplot"; flag = C,
                                                         around = frames * Cecelia.img_physical_sizes(img)[2], kw...)
        # the value (or the difference) of one kind's contacts, which must all agree; how many; and why others are not there
        function read(img, kind, phase, measure = "speed"; diff = false, kw...)
            rows = [r for r in ask(img; measure, raw = true, kw...)["eventRows"] if kinds[r["track_id"]] == kind && r["phase"] == phase]
            v = [diff ? r["value"] - r["reference"] : r["value"] for r in rows if isempty(r["reason"])]
            @test all(≈(first([v; NaN]); atol = 1e-3), v)
            (value = isempty(v) ? NaN : mean(v), n = length(v), why = sort([r["reason"] for r in rows if !isempty(r["reason"])]))
        end
        is(x, v; n = 4) = x.n == n && isapprox(x.value, v; atol = 1e-3)

        # ── 1. Slower during, and only then ────────────────────────────────────────────────────────
        img = planted("events")
        C = only(filter(c -> occursin(".cell.contact#", c), names(label_props(img_label_props_path(img, "pts")) |> as_df)))
        @test is(read(img, :slow, "before"), _H8_FAST) && is(read(img, :slow, "after"), _H8_FAST)
        @test is(read(img, :slow, "during"), _H8_SLOW)

        # ── 2. Cells that ignore the contact ───────────────────────────────────────────────────────
        for m in ("speed", "turningAngle"), p in Cecelia.EVENT_PHASES
            @test is(read(img, :ignores, p, m; diff = true), 0)
        end
        @test is(read(img, :slow, "during"; diff = true), _H8_SLOW - _H8_FAST)
        @test is(read(img, :ignores, "during", "turningAngle"), _H8_TURN)

        # ── 3. Frames without a DC ─────────────────────────────────────────────────────────────────
        for dt_s in (15.0, 60.0)
            limit = Cecelia.bout_gap_frames(dt_s / 60)
            one = planted("events-gap-$dt_s"; dt_s, no_dc = 13:13)
            @test is(read(one, :slow, "during"), _H8_SLOW) && is(read(one, :slow, "before"), _H8_FAST)
            two = planted("events-long-gap-$dt_s"; dt_s, no_dc = 12:12+limit)
            b, a = read(two, :slow, "before"), read(two, :slow, "after")
            @test b.n == a.n == 4 && b.why == fill("startUnseen", 4) && a.why == fill("endUnseen", 4)
        end

        # ── 4. A missed frame inside a phase ───────────────────────────────────────────────────────
        gap = planted("events-missed"; missed = 7:7)
        @test is(read(gap, :ignores, "before", "turningAngle"; frames = 6), _H8_TURN)
        @test is(read(gap, :ignores, "before", "turningAngle"; frames = 6, diff = true), 0)

        # ── 5. The whole movie slows down ──────────────────────────────────────────────────────────
        slow = planted("events-slowdown"; slow_from = 18)
        @test is(read(slow, :ignores, "before"), _H8_FAST) && is(read(slow, :ignores, "after"), _H8_FAST / 2)
        @test all(p -> is(read(slow, :ignores, p; diff = true), 0), Cecelia.EVENT_PHASES)

        # ── 6. A contact the track ends in ─────────────────────────────────────────────────────────
        @test is(read(img, :late, "before"), _H8_FAST) && read(img, :late, "after").why == fill("endUnseen", 4)
        c = only(ask(img; measure = "speed")["eventCounts"])
        @test (c["n"], c["nTracks"], c["leftOut"]) == (12, 12, Dict())
        side = ask(img; measure = "speed", view = "phases")
        @test [s["n"] for s in side["series"]] == [8, 8, 8]
        @test all(c -> c["n"] == 8 && c["leftOut"] == Dict("endUnseen" => 4), side["eventCounts"])
    finally
        harness_remove_plugin!()
    end
end
