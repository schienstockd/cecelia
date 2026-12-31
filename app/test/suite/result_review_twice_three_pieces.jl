# RESULT-REVIEW: result-af1dde62
# A cell in three pieces whose long track starts after the two others: both short ones are on it, so both are flagged.
@testset "one cell tracked three times, the long track last: every pair counts" begin
    xy = ["centroid_x", "centroid_y"]
    # tracks 2 and 3 lie on either side of track 1, too far apart for a pair of their own
    function pairs(start)
        df = _issue_df([(1, start, 40, 2.0 * start, 2.0), (2, 0, 10 + start, -7.0, 2.0), (3, 0, 12 + start, 7.0, 2.0)])
        df[!, :volume] = fill(100.0, nrow(df))
        n = track_diagnostics(df, xy; max_lag = 3).summary.nDuplicatePairs
        flags = filter(i -> i.kind == "duplicate", find_track_issues(df, xy))
        (n, sort([(i.op["op"], sort(i.track_ids)) for i in flags]))
    end
    # one frame before the long track is given up; six are not
    @test pairs(1) == (2, [("track.remove", [1, 2]), ("track.remove", [1, 3])])
    @test pairs(6) == (2, [("track.split", [1, 2]), ("track.split", [1, 3])])
end
