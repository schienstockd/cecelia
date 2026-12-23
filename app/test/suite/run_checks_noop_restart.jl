# RESULT-REVIEW: result-5e8e4d91
# A correction restarted under its id that rewrote no pixel wrote nothing, so a tick goes on the run that did.
# Reuses `_with_check_image` / `_seg_params` from run_checks.jl (included before this file).
@testset "A tick skips a restart that changed nothing" begin
    _with_check_image() do c
        fn = "segment.correct_measures"
        c.run!(_SEG_FN, _seg_params("B"; from = "default"))
        c.run!(fn, _correct_params("B"); id = "cor")
        c.run!(fn, _correct_params("B"); id = "cor", unchanged = true)
        @test c.tick!("B") && c.state("B") == "checked"
        @test c.tick!("B"; checked = false) && c.state("B") == "unchecked"
    end
end
