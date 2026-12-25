# RESULT-REVIEW: result-28bc916e
#
# With `dims = "auto"` the Methods sentence said an image was measured in the XY plane when its "Z steps
# showed no persistence". The committed movie's Z steps reverse (autocorrelation about -0.36), but the
# detector calls that unclear and keeps 3D, so the sentence was false for it. The sentence may only say
# that Z was dropped where the check judged it to be jitter, and that unclear images stay in 3D.
@testset "RESULT-REVIEW result-28bc916e: the auto sentence holds for a movie whose Z is unclear" begin
    fx = fixture_for(:cells, :tracked, :real)
    d = Cecelia.detect_motion_dims(fixture_table(fx), [1.0, 1.0, 1.0], 1.0)
    @test d.dims == 3 && d.confidence == "low" && d.metrics["autocorrZ"] < 0
    for fn in ("tracking.track_measures", "tracking.bayesian_track_measures")
        s = Cecelia._mr_methods_text(fn, Any[Dict{String,Any}("taskId" => "x", "fun" => fn, "status" => "done",
            "at" => "2026-12-24T12:00:00", "params" => Dict{String,Any}("popsToTrack" => ["/qc/OTI"], "dims" => "auto"))])
        @test !occursin("whose Z steps showed no persistence", s)
        @test occursin("an automatic check judged to be localisation jitter", s) && occursin("unclear images stay in 3D", s)
    end
end
