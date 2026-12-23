# RESULT-REVIEW: result-206c82f9
# A set renamed to a name a running segmentation is about to write: that run is the maker once it is done.
# Reuses `_with_check_image` / `_seg_params` from run_checks.jl (included before this file).
@testset "A run still writing a name is its maker after a rename took that name" begin
    _with_check_image() do c
        c.run!(_SEG_FN, _seg_params("T"; from = "default"); id = "runT")
        c.tick!("T")
        c.run!(_SEG_FN, _seg_params("B"; from = "default"); id = "runB", status = "running")
        Cecelia._rename_run_log!(c.img[], "T", "B")
        @test get(c.line("B"), "active", false) && !c.tick!("B")
        close_run_log!(c.img[], "runB", "done"; at = "2026-01-03T00:00:00")
        @test c.line("B")["taskId"] == "runB" && c.state("B") == "unchecked"
    end
end
