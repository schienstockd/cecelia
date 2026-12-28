# RESULT-REVIEW: result-4441e36c
# Touching cells that changed places need two links. After the first, one track is still broken and keeps its flag.
@testset "waiting edits: a touch whose cells changed places keeps a flag until both links are made" begin
    (; merged, flags, advice) = touch_case(10)
    split(l) = 16
    k_to_c = merge(Dict(500 + t => 3 for t in 10:13), Dict(300 + t => 6 for t in 10:13))    # 3 goes on as 5, its end is 6
    a_to_k = Dict(300 + t => 4 for t in 2:13)                                               # 4 goes on as 3
    @test flags(split) == ([("touch", [4, 5], true)], 1)
    @test flags(split, k_to_c) == ([("touch", [4, 6], true)], 1)
    @test flags(merged, k_to_c) == ([("touch", [4, 6], false)], 0)              # found by its sizes, now and after
    @test flags(split, a_to_k) == ([("touch", [3, 5], true)], 1)
    @test flags(split, merge(a_to_k, Dict(500 + t => 3 for t in 10:13))) == ([], 0)
    # relinked, outlines not split yet: swapping again would undo what was just done, and the frame is the track's end
    for (move, track, t) in ((k_to_c, 4, 1.0), (Dict(300 + t => 4 for t in 10:13), 3, 9.0))
        i = advice(merged, move)
        @test !occursin("swap", i.advice) && occursin("track $track goes on", i.advice) && i.at_t == t
        @test occursin("8 frame(s) still hold two cells", i.reason)
    end
    # half of 4's size as it was when it ended (16, not the 10 before) has to be given back
    @test flags(k -> k == 305 ? 25 : 16) == ([("touch", [4, 5], false)], 1)
    # 3's side of the split is its cell in the frame where 5 leaves
    @test ("touch", [4, 6], true) in flags(split, merge(k_to_c, Dict(300 + t => 7 for t in 11:13)))[1]
    # both have a cell in that frame: they can't be one cell, so there is nothing to join
    @test isempty(filter(f -> f[2] == [4, 5], flags(split, Dict(310 => 4))[1]))
    # 3 cut where 5 leaves as well: two breaks
    ends = Dict(300 + t => 6 for t in 10:13)
    @test sort(filter(f -> f[1] == "touch", flags(split, ends)[1])) == [("touch", [3, 6], true), ("touch", [4, 5], true)]
end
