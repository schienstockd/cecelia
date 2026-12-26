# RESULT-REVIEW: result-28bc916e
#
# Second finding under this slug. In a movie where no track has 4 positions the detector skips every
# track and returns 2D without assessing z (#3262), so the measures are in the XY plane although the image
# has Z extent. The Methods sentence named only "no Z extent" and "judged to be jitter", and said unclear
# images stay in 3D. It has to name this case as well.
@testset "RESULT-REVIEW result-28bc916e: the auto sentence names images with only short tracks" begin
    mk(id, n) = Cecelia.Track(id, collect(0.0:n-1), hcat(2.0 .* (0:n-1), 1.0 .* (0:n-1), 5.0 .* (0:n-1)), 1.0)
    d = Cecelia._detect_motion_dims([mk(i, 3) for i in 1:40])
    @test d.dims == 2 && d.metrics["nSteps"] == 0            # Z extent of 10, never assessed
    @test Cecelia._detect_motion_dims([mk(i, 4) for i in 1:40]).dims == 3
    for fn in ("tracking.track_measures", "tracking.bayesian_track_measures")
        s = Cecelia._mr_methods_text(fn, Any[Dict{String,Any}("taskId" => "x", "fun" => fn, "status" => "done",
            "at" => "2026-12-24T12:00:00", "params" => Dict{String,Any}("popsToTrack" => ["/qc/OTI"], "dims" => "auto"))])
        @test occursin("in the XY plane for images with no Z extent, with no track of 4 or more positions, or whose Z", s)
    end
end
