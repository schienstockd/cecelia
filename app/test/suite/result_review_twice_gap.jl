# RESULT-REVIEW: result-38400147
# The kept track misses frames that the extra one has: removing the extra one loses the cell there, so the flag says so.
@testset "one cell tracked twice, a gap in the kept track: the loss is named" begin
    xy = ["centroid_x", "centroid_y"]
    function flag(gap)
        df = _issue_df([(1, 0, 30, 0.0, 2.0), (2, 5, 20, 15.0, 2.0)])
        df[!, :volume] = fill(100.0, nrow(df))
        df = df[.!((df.track_id .== 1) .& in.(df.centroid_t, Ref(gap))), :]
        only(filter(i -> i.kind == "duplicate", find_track_issues(df, xy)))
    end
    for gap in (10:12, 10:19)
        i = flag(gap)
        @test i.op == Dict{String,Any}("op" => "track.remove", "trackIds" => [2])
        @test i.lost == length(gap) == issue_to_dict(i)["lost"]
        @test occursin("no cell in $(length(gap)) of its frames; they are lost", i.advice)
    end
    @test flag(1:0).lost == 0 && !occursin("lost", flag(1:0).advice)
end
