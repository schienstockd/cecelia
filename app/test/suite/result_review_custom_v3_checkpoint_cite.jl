# RESULT-REVIEW: result-85a21771
# `ccia.fluo` is the Cellpose 3 checkpoint the 0.1.0 installers fetched (CHANGELOG 0.2.0 stopped it);
# Cellpose 4 cannot load it, so a run that used it was made by Cellpose 3 and must not cite the
# Cellpose4 paper.
@testset "a run with the app's old Cellpose 3 checkpoint cites the 2020 paper" begin
    for fn in ("segment.cellpose", "segment.cellposeMeasure")
        got = Cecelia.task_citations(_task_from_fun_name(fn),
            Dict{String,Any}("models" => Dict("0" => Dict("model" => "ccia.fluo"))))
        @test "10.1038/s41592-020-01018-x" in got
        @test !("10.1038/s41592-026-03283-8" in got)
    end
end
