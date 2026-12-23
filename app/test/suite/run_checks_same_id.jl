# RESULT-REVIEW: result-8194912b
# A task restarted from the list keeps its id, so a tick must land on the result the user looked at, not on
# whichever run of that id comes first.
# Reuses `_with_check_image` / `_seg_params` from run_checks.jl (included before this file).
@testset "A tick lands on the run the user saw, also when two runs share a task id" begin
    _with_check_image() do c
        # B is made, renamed to T, and made again by the restart: two results, one id
        c.run!(_SEG_FN, _seg_params("B"; from = "default"); id = "t")
        Cecelia._rename_run_log!(c.img[], "B", "T")
        c.run!(_SEG_FN, _seg_params("B"; from = "default"); id = "t")
        @test c.tick!("T")
        @test c.state("T") == "checked" && c.state("B") == "unchecked"
        # restarted while the list was on screen: the masks there now are not the ones looked at
        seen = c.line("B")
        c.run!(_SEG_FN, _seg_params("B"; from = "default"); id = "t")
        @test !c.tick!("B"; of = seen)
        @test c.state("B") == "unchecked"
        @test c.tick!("B") && c.state("B") == "checked"
    end
end
