# RESULT-REVIEW: result-adc33460
# A set renamed to a deleted set's name brings its own run with it: the deleted set's run stays in the log
# under that name and must not pass for its maker.
# Reuses `_with_check_image` / `_seg_params` from run_checks.jl (included before this file).
@testset "A set that took a deleted set's name does not take its tick" begin
    _with_check_image() do c
        c.run!(_SEG_FN, _seg_params("T"; from = "default"); id = "runT")
        c.run!(_SEG_FN, _seg_params("B"; from = "default"); id = "runB")
        c.tick!("B")
        Cecelia._rename_run_log!(c.img[], "T", "B")
        @test c.line("B")["taskId"] == "runT" && c.state("B") == "unchecked"
        # made again under that name: the new run's
        c.run!(_SEG_FN, _seg_params("B"; from = "default"); id = "again")
        @test c.line("B")["taskId"] == "again"
    end
end
