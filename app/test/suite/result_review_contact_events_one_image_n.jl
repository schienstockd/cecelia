# RESULT-REVIEW: result-eb7f6a1f
# All phases on one image: the track pairs its phases, but n is tracks of one image, and the test says so.
@testset "around a contact — tracks of one image are not replicates" begin
    d = DataFrame([(uID = "u1", value_name = "B", pop = pop, track_id = t, event = 1, first = 0, last = 0, phase = p, lo = 0, hi = 0,
                    value = 10.0t + k * sign, speed = 1.0, reference = 0.0, n_reference = 1, reason = "")
                   for (pop, off, sign) in (("/A", 0, 1), ("/C", 100, -1)) for t in off .+ (1:8) for (k, p) in enumerate(("before", "during", "after"))])
    ask(d) = contact_event_summary(d, "speed", "boxplot"; view = "phases", stats_enabled = true)["comparisons"]
    codes(c) = [f["code"] for f in c["findings"]]
    one = ask(d[d.pop .== "/A", :])
    @test occursin("paired", one["methodNote"]) && codes(one) == ["stats.cells_as_replicates"]
    # two populations: one test between phases in each, never one across all six boxes
    two = ask(d)
    @test two["paired"] && two["pairing"] == "paired" && occursin("paired", two["methodNote"]) && occursin("within each population", two["methodNote"])
    @test codes(two) == ["stats.cells_as_replicates"] && length(two["comparisonPairs"]) == 6
    @test all(p -> first(split(p["a"], " · ")) == first(split(p["b"], " · ")), two["comparisonPairs"])
    # one population too small to test: the other's result is still its own family, so no line runs on into it
    few = ask(d[d.pop .== "/A" .|| d.track_id .== 101, :])
    @test few["paired"] && few["lettersScope"] == "population" && length(few["groups"]) == 3
end
