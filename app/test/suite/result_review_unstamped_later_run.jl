# RESULT-REVIEW: result-56c717a0
# Releases stamp a run's version since 0.2.13 (2026-11-17), so a run an installed 0.2.12 made has none, on
# whatever day. Its drift smoothing was a gaussian: the sentence must not name today's Savitzky–Golay.
@testset "Methods text of a run by a release that stamped no version is not today's" begin
    fn = "cleanupImages.driftCorrect"
    params = merge(Cecelia._spec_field_by_key(Cecelia._fn_specs(fn), "default"), Dict{String,Any}("driftChannel" => ["SHG"]))
    text(at, ps...) = Cecelia._mr_methods_text(fn, Any[Dict{String,Any}("taskId" => "x", "fun" => fn, "status" => "done",
                                                                        "at" => at, "params" => params, ps...)])
    # the settings it logged, not the smoother that came later
    older(t) = occursin("smoothed over time (σ = 6 frames)", t) && !occursin("Savitzky", t) && !occursin("sudden jumps", t)
    @test older(text("2026-11-05T12:00:00"))
    @test older(text("2026-11-12T12:00:00"))
    # still on the old release after 0.2.13 came out: what its run log wrote (`pool`, no `format`)
    @test older(text("2026-12-10T12:00:00", "pool" => "cpu"))
    @test occursin("Savitzky", text("2026-12-10T12:00:00", "pool" => "cpu", "format" => 1, "ceceliaVersion" => "0.2.13"))
end
