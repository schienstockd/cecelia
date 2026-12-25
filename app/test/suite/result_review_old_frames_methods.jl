# RESULT-REVIEW: result-04f1cad6
# A tracking run logged before composite step defaults were recorded lacks its radius. Methods states the
# radius it ran with, 20 µm per frame, not today's default speed.
@testset "Methods text of an old run that lacks its radius states the old one" begin
    fn = "tracking.bayesian_track_measures"
    text(p) = Cecelia._mr_methods_text(fn, [Dict{String,Any}("fun" => fn, "valueName" => "default", "status" => "done",
        "taskId" => "t1", "at" => "2026-08-01T10:00:00", "params" => merge(Dict{String,Any}("popsToTrack" => Any["T/qc"]), p))])
    @test occursin("maximum speed 20 µm/frame, matches fading over gaps of 3 frames with at most 5 missed frames bridged, track ends joined if within 10 µm and 5 frames, tracks of at least 5 timepoints",
                   text(Dict{String,Any}("maxLost" => 3, "minTimepoints" => 5)))
end
