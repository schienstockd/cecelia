# RESULT-REVIEW: result-6b35f0da
# "Shared images only" takes images out of the plot, so the counts and plain means beside it cover the rest.
@testset "around a contact — the counts cover the images drawn" begin
    row(u, p, v) = (uID = u, value_name = "B", pop = p, track_id = 1, event = 1, first = 0, last = 0, phase = "before", lo = 0, hi = 0,
                    value = v, speed = 1.0, reference = 0.0, n_reference = 1, reason = "")
    # one mouse: population A has contacts on both images, C on the first only
    d = DataFrame([row("u1", "/A", 1.0), row("u2", "/A", 11.0), row("u1", "/C", 3.0)])
    a(shared) = (r = contact_event_summary(d, "speed", "boxplot"; cross = true, unit_map = Dict("u1" => "m", "u2" => "m"), shared_images = shared);
                 (only(x for x in r["series"] if endswith(x["pop"], "/A"))["points"], only(c for c in r["eventCounts"] if endswith(c["pop"], "/A"))))
    pts, c = a(true);  @test pts == [1] && (c["n"], c["nImages"], c["value"]) == (1, 1, 1)
    pts, c = a(false); @test pts == [6] && (c["n"], c["nImages"], c["value"]) == (2, 2, 6)
end
