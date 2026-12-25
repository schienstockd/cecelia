# RESULT-REVIEW: result-017518da
# `smooth_run.py` takes (frames - 1) // 2 frames on each side, so with 2 frames there is no neighbour
# and Farneback flow never runs; only 3 or more can cite it.
@testset "smoothing cites Farneback only when a temporal window exists" begin
    task = _task_from_fun_name("cleanupImages.smooth")
    cited(n) = "10.1007/3-540-45103-X_50" in Cecelia.task_citations(task,
        Dict{String,Any}("temporalStat" => "farneback", "temporalFrames" => n))
    @test !cited(2)
    @test cited(3)
end
