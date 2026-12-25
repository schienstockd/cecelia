# RESULT-REVIEW: result-d343abcf
# A stopped *Update measures* changed nothing: it swaps mask and table in at the end. So the user's check stands.
# Reuses `_with_check_image` from run_checks.jl (included before this file).
@testset "a stopped measure update leaves the user's check" begin
    _with_check_image() do c
        c.run!(_SEG_FN, _seg_params("B"; from = "default"))
        c.tick!("B")
        for st in ("failed", "cancelled", "interrupted")
            c.run!("segment.update_measures", Dict{String,Any}("valueName" => "B"); status = st)
            @test c.state("B") == "checked"
        end
    end
end
