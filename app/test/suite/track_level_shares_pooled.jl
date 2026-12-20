# RESULT-REVIEW: result-b15f0f82
# clustTracks pools per-track tables across a set with `vcat(...; cols=:union)`. Each image builds its
# `{base}.{level}` share columns from its own levels, so an HMM state that never occurs on image B has no
# column there and B's tracks read `missing` → JSON null → NaN. Clustering leaves NaN rows out, so every
# track of image B dropped out. A level that never occurs is a measured share of 0.

@testset "pooled track shares — a level absent on one image is a 0 share, not missing" begin
    a = DataFrame(uID = ["A", "A"], label = [1, 2], var"speed" = [1.0, 2.0],
                  var"hmm.state.1" = [0.5, 1.0], var"hmm.state.3" = [0.5, 0.0],
                  var"area.mean" = [10.0, 12.0])
    b = DataFrame(uID = ["B", "B"], label = [1, 2], var"speed" = [3.0, 4.0],
                  var"hmm.state.1" = [1.0, 1.0], var"area.mean" = [11.0, 13.0])
    # image C never measured the HMM base (no share column at all): can't compute, stays missing
    c = DataFrame(uID = ["C"], label = [1], var"speed" = [5.0], var"area.mean" = [9.0])
    df = vcat(a, b, c; cols = :union)
    @test all(ismissing, df[3:4, "hmm.state.3"])                 # the precondition the bug needs
    Cecelia.fill_absent_level_shares!(df, Set(["hmm.state", "area"]), Set(["speed"]))
    @test df[3:4, "hmm.state.3"] == [0.0, 0.0]                   # absent level → 0 share
    @test df[1:2, "hmm.state.3"] == [0.5, 0.0]                   # measured values untouched
    @test ismissing(df[5, "hmm.state.1"]) && ismissing(df[5, "hmm.state.3"])   # base not measured
    @test df[!, "area.mean"] == [10.0, 12.0, 11.0, 13.0, 9.0]    # numeric aggregates untouched
    @test df[!, "speed"] == [1.0, 2.0, 3.0, 4.0, 5.0]            # motility untouched
end
