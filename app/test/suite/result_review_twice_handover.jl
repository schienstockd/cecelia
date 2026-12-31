# RESULT-REVIEW: result-d1f756f9
# A cell in pieces whose track goes on as the other piece's: track 1 has it until t = 24, track 2 from t = 20.
# Removing either would lose 20 frames of the cell, so the flag may not propose it.
@testset "one cell tracked twice, the second track goes on: nothing is lost" begin
    xy = ["centroid_x", "centroid_y"]
    for (n2, later) in ((25, 2), (15, 2))          # as long as track 1, and shorter
        df = _issue_df([(1, 0, 25, 0.0, 2.0), (2, 20, n2, 43.0, 2.0)])
        df[!, :volume] = fill(100.0, nrow(df))
        i = only(filter(i -> i.kind == "duplicate", find_track_issues(df, xy)))
        @test i.op == Dict{String,Any}("op" => "track.split", "trackId" => later, "atT" => 25.0)
        @test i.track_ids == [2, 1] && i.at_t == 25.0 && occursin("link track 1", i.advice)

        df[!, :track_root] = copy(df.track_id); df[!, :track_parent] = copy(df.track_id)
        df[!, :track_generation] = zeros(nrow(df)); df[!, :cell_id] = zeros(nrow(df))
        frames() = Set(df.centroid_t[[!Cecelia._is_untracked(x) for x in df.track_id]])
        before = frames()
        Cecelia.apply_track_ops!(df, [i.op])
        # the overlap is now an extra track within track 1, and the rest starts where track 1 ends
        extra = only(filter(i -> i.kind == "duplicate", find_track_issues(df, xy)))
        @test extra.op["op"] == "track.remove"
        Cecelia.apply_track_ops!(df, [extra.op])
        gap = only(filter(i -> i.kind == "gap", find_track_issues(df, xy)))
        @test gap.op["trackIds"][1] == 1
        Cecelia.apply_track_ops!(df, [gap.op])
        @test frames() == before && length(track_ids_present(df)) == 1
    end
end
