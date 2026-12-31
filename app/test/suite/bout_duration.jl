# The bout-duration plot (`bout_duration_data`, chartType "survival"): curves from planted bouts, worked
# out by the Kaplan-Meier definition.

_bd(rows) = DataFrame(pop = [r[1] for r in rows], value_name = "B", uID = [r[2] for r in rows], track_uid = [r[2] for r in rows],
                      track_id = [r[3] for r in rows], level = [r[4] for r in rows], minutes = Float64[r[5] for r in rows],
                      start_seen = [r[6] for r in rows], end_seen = [r[7] for r in rows])

@testset "bout duration: what enters the curve, and what is counted beside it" begin
    df = _bd([("/A", "u1", 1, "", 2, true, true), ("/A", "u1", 1, "", 4, true, true), ("/A", "u1", 2, "", 4, true, false),
              ("/A", "u1", 3, "", 9, false, true), ("/A", "u1", 4, "", NaN, false, false),
              ("/B", "u1", 5, "", 6, true, false)])
    r = bout_duration_summary(df; by_level = false)
    a, b = r["series"]
    c = only(a["boutCurves"])
    # three bouts with a seen start: 2, 4, 4+. S(2) = 2/3, S(4) = 2/3 · 1/2 = 1/3
    @test c["time"] == [2, 4] && c["survival"] ≈ [2 / 3, 1 / 3] && c["cutAt"] == [4]
    @test a["median"] == 4 && a["n"] == 3 && a["nLeftOut"] == 1 && a["nTracks"] == 4 && a["followed"] == 4
    # nothing ended: not reached, followed for 6 min
    @test b["median"] === nothing && b["followed"] == 6 && isempty(only(b["boutCurves"])["time"])
    @test r["chartType"] == "survival" && r["statUnit"] == "individual"
    @test_throws ArgumentError bout_duration_summary(df; by_level = false, stat_unit = :cell)
end

@testset "bout duration: one curve per image or replicate, and the median of theirs" begin
    # image u1 has 4 short bouts, u2 one of 10, u3 one of 5: pooled the median is 1, over images 5
    df = _bd([[("/A", "u1", i, "", 1, true, true) for i in 1:4]; ("/A", "u2", 9, "", 10, true, true); ("/A", "u3", 9, "", 5, true, true)])
    @test only(bout_duration_summary(df; by_level = false)["series"])["median"] == 1
    s = only(bout_duration_summary(df; by_level = false, stat_unit = :image)["series"])
    @test s["median"] == 5 && s["nUnits"] == 3 && [c["unit"] for c in s["boutCurves"]] == ["u1", "u2", "u3"]
    # u2 and u3 are one mouse: units m1 (median 1) and m2 (5 and 10, so 5): median 3
    s = only(bout_duration_summary(df; by_level = false, stat_unit = :image, unit_map = Dict("u1" => "m1", "u2" => "m2", "u3" => "m2"))["series"])
    @test s["nUnits"] == 2 && s["median"] == 3 && s["nTracks"] == 6     # track 9 of two images is two tracks
    # by image and by attribute, as every summary plot
    @test length(bout_duration_summary(df; by_level = false, by_image = true)["series"]) == 3
    g = bout_duration_summary(df; by_level = false, by_image = true, attr_map = Dict("u1" => "WT", "u2" => "KO", "u3" => "KO"))["series"]
    @test Dict(x["uID"] => x["n"] for x in g) == Dict("WT" => 4, "KO" => 2)
end

@testset "bout duration on a tracked image" begin
    C, H = "live.cell.contact#flow./T", "live.cell.hmm.state.m"
    # 15 s a frame; inside at frames 1-2 of every track, so 0.5 min with both ends seen on a track of 4+ frames
    b = _bout_image((t, k, f) -> (k in (1, 2) ? 1.0 : 0.0, 5.0, k < 2 ? 1.0 : 2.0); time_step_s = 15)
    n(t) = count(isequal(t), b.cells.track_id)
    r = bout_duration_data([b.img], ["bouts"], "live", [(b.vn, "_tracked")]; measure = C, scope = :summarised)
    s = only(r["series"])
    @test s["median"] ≈ 0.5 && s["group"] == "" && r["measure"] == C && r["nSkipped"] == 0
    # states: one series per level. State 1 holds each track's first frame, so its bouts are all left out
    r = bout_duration_data([b.img], ["bouts"], "live", [(b.vn, "_tracked")]; measure = H, scope = :summarised)
    s1, s2 = r["series"]
    @test (s1["group"], s2["group"]) == ("1", "2") && s1["n"] == 0 && s1["nLeftOut"] == s1["nTracks"] > 0
    # state 2 runs to every track's end: started, never seen to end
    @test s2["median"] === nothing && s2["n"] > 0 && s2["followed"] > 0
    # an image without the measure is counted, a measure that has no bouts refused
    r = bout_duration_data([b.img], ["bouts"], "live", [(b.vn, "_tracked")]; measure = "live.cell.contact#none")
    @test r["nSkipped"] == 1 && isempty(r["series"])
    @test_throws ArgumentError bout_duration_data([b.img], ["bouts"], "live", [(b.vn, "_tracked")]; measure = "live.cell.speed")
end
