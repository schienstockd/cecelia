# RESULT-REVIEW: result-46a5dbdb
# All phases on one image: each track is in all three boxes, so the test between phases is paired by track.
@testset "around a contact — phases of one image are paired by track" begin
    d = DataFrame([(uID = "u1", value_name = "B", pop = "/A", track_id = t, event = 1, first = 0, last = 0, phase = p, lo = 0, hi = 0,
                    value = 10.0t + k, speed = 1.0, reference = 0.0, n_reference = 1, reason = "")
                   for t in 1:8 for (k, p) in enumerate(("before", "during", "after"))])
    ask(d; kw...) = contact_event_summary(d, "speed", "boxplot"; view = "phases", stats_enabled = true, kw...)
    one = ask(d); c = one["comparisons"]
    # each track rises by 1 from phase to phase: the same order in all 8, so Friedman's statistic is n(k - 1) = 16
    @test occursin("paired", c["methodNote"]) && isapprox(c["pValue"], exp(-8); rtol = 1e-6)
    # the dots are still tracks of this image, and carry no made-up image
    @test one["pointIdKind"] == "track" && all(s -> sort(Int.(s["pointIds"])) == 1:8 && !haskey(s, "pointUids"), one["series"])
    # as it is with one track on each of 8 images
    many = copy(d); many.uID = string.("u", many.track_id)
    @test ask(many; cross = true)["comparisons"]["pValue"] ≈ c["pValue"]
end
