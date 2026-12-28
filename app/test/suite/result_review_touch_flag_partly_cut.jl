# RESULT-REVIEW: result-df5f1db6
# A flag never says the outline is fixed while the scan, on the same sizes, still sees one object. The shared object is
# 36 (each cell 16) and is cut to 27: more than half of track 4 is given back, but it is still far bigger than one cell.
@testset "waiting edits: an outline cut only part of the way is not fixed, whichever tracks were linked" begin
    (; flags) = touch_case(10; shared = 36)
    cut(l) = 302 <= l <= 309 ? 27 : 16
    k_to_c = merge(Dict(500 + t => 3 for t in 10:13), Dict(300 + t => 6 for t in 10:13))
    @test flags(cut) == ([("touch", [4, 5], false)], 0)
    @test flags(cut, k_to_c) == ([("touch", [4, 6], false)], 0)
    @test flags(l -> 16, k_to_c) == ([("touch", [4, 6], true)], 1)
end
