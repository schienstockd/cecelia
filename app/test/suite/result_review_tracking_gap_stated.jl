# RESULT-REVIEW: result-8e8b3355
# Allowed gap is the most missed frames a track keeps, so the Methods
# sentence states it: two runs that kept different gaps never read the same.
@testset "Methods text of a tracking run states its allowed gap" begin
    for fn in ("tracking.bayesian_tracking", "tracking.bayesian_track_measures")
        text(gap) = Cecelia._mr_methods_text(fn, [Dict{String,Any}("fun" => fn, "valueName" => "default", "status" => "done",
            "taskId" => "t1", "at" => "2026-12-01T10:00:00", "params" => Dict{String,Any}("popsToTrack" => Any["T/qc"],
            "maxSpeed" => 80, "maxGapMin" => gap, "minDurationMin" => 1))])
        @test occursin("gaps of at most 1 min", text(1)) && occursin("gaps of at most 5 min", text(5))
        @test text(1) != text(5)
    end
end
