# RESULT-REVIEW: result-2e9f9b0b
# A touch short enough to be a gap as well: the flag says so while a frame still holds two cells in one outline.
@testset "waiting edits: a short touch is not taken for a gap while its outline is wrong" begin
    (; merged, flags) = touch_case(4)
    @test flags(merged) == ([("touch", [4, 5], false)], 0)
    for l in (302, 303)
        @test flags(k -> k == l ? 16 : merged(k)) == ([("touch", [4, 5], false)], 0)
    end
    @test flags(l -> 16) == ([("touch", [4, 5], true)], 0)                      # after the update: a gap
    @test flags(l -> 16, Dict(500 + t => 4 for t in 4:7)) == ([], 0)
end
