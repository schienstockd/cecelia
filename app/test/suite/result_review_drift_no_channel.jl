# RESULT-REVIEW: result-c774df2a
# Drift correction with no reference channel picked registers on the first channel. Images that disagree
# say so for that image; "none" would claim no channel was used.
@testset "Methods text of drift correction names the fallback channel" begin
    fn = "cleanupImages.driftCorrect"
    run = [Dict{String,Any}("fun" => fn, "valueName" => "default", "status" => "done", "taskId" => "t1",
                            "at" => "2026-12-01T10:00:00", "params" => Dict{String,Any}("driftChannel" => Any["SHG"]))]
    s = Cecelia._mr_methods_text(fn, run, Dict{String,Any}("driftChannel" => [(Any["SHG"], 2), (Any[], 1)]))
    @test s !== nothing && occursin("SHG (2 images) or the first channel (1 image)", s)
end
