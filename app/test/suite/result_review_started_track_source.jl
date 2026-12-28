# RESULT-REVIEW: result-2f836710
# A track started by hand belongs to a track set, so tracking again or deleting the set takes it: the only set of the
# table, or the set of the track it is linked to. Cells of that track keep theirs.
@testset "a track started by hand has a track set" begin
    src(df, ls) = [df.track_source[df.label .== l][1] for l in ls]
    frame(sources) = (df = _te_frame((1, 3:5), (2, 0:5), (0, 1:2)); df[!, "track_source"] = Vector{Union{Missing,String}}(
        [get(sources, l ÷ 100, missing) for l in df.label]); df)
    one = frame(Dict(1 => "whole_seg", 2 => "whole_seg"))
    e = track_edit(one, "track_start"; label = 902)
    @test src(e.frame, [902]) == ["whole_seg"]
    @test isequal(src(e.frame, [901]), [missing])                       # still in no track

    two = frame(Dict(1 => "popA", 2 => "popB"))
    e = track_edit(two, "track_start"; label = 902)
    @test isequal(src(e.frame, [902]), [missing])                       # which one is not known yet
    new = Int(only(e.frame.track_id[e.frame.label .== 902]))
    l = track_edit(e.frame, "track_link"; track_id = new, label = 103)
    @test _te_cells(l.frame, new) == Set([902; 103:105])
    @test src(l.frame, [902; 103:105]) == fill("popA", 4)
    @test src(l.frame, 200:205) == fill("popB", 6)
end
