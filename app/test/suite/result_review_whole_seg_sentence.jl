# RESULT-REVIEW: result-1b8ac9a0
# RESULT-REVIEW: result-752101eb
# A whole-segmentation tracking run names the label set it tracked, so two label sets of one image never
# read alike, and the older saved shape of "no population" ("NONE") reads as the empty list it means.
@testset "Methods text of a whole-segmentation run names its label set" begin
    for fn in ("tracking.bayesian_tracking", "tracking.bayesian_track_measures")
        text(vn, pops) = Cecelia._mr_methods_text(fn, [Dict{String,Any}("fun" => fn, "valueName" => vn, "status" => "done",
            "taskId" => "t1", "at" => "2026-12-01T10:00:00", "params" => Dict{String,Any}("valueName" => vn,
            "popsToTrack" => pops, "maxSpeed" => 80, "maxGapMin" => 1, "timeThreshMin" => 1.25, "minDurationMin" => 1))])
        @test text("Tcells", "NONE") == text("Tcells", Any[])
        @test occursin("Tcells", text("Tcells", Any[])) && occursin("Bcells", text("Bcells", Any[]))
        @test text("Tcells", Any[]) != text("Bcells", Any[])
        @test Cecelia._mr_value_text(Any["Tcells/"], Dict{String,Any}("type" => "popSelection")) == "all segmented (Tcells)"
        @test text("x", Any["Tcells/"]) == text("Tcells", Any[])   # the picker's all-cells root
    end
end
