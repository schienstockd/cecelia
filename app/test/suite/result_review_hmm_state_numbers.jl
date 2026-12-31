# RESULT-REVIEW: result-3a776715
# A 2-state fit on speed + angle + a shape measure: state 1 is the slow state, whatever else is modelled and
# in whatever order. Numbered by the measure whose name sorts last, `sphericity` made state 1 the faster one.
@testset "HMM states — state 1 is the slowest whenever speed is modelled" begin
    fx = fixture_for(:cells, :tracked, :movie, :real)
    S, A, Q = "live.cell.speed", "live.cell.angle", "sphericity"
    lp = label_props(fixture_table(fx))
    tc = first(temporal_columns(lp))
    df = lp |> select_cols(["track_id", S, A, Q, tc]) |> as_df
    df = df[.!isnan.(Float64.(df.track_id)), :]
    df[!, "uID"] .= "X"; df[!, "value_name"] .= "B"
    for ms in ([S, A, Q], [Q, A, S], [S, Q], [A, S])
        st = hmm_fit_states(df, ms; num_states = 2, time_col = tc)
        slow, fast = (df[isequal.(st, s), S] for s in 1:2)
        @test sum(slow) / length(slow) < sum(fast) / length(fast)
    end
    # without speed: by the first measure in name order, so the numbers don't follow the pick either
    a, b = (hmm_fit_states(df, ms; num_states = 2, time_col = tc) for ms in ([Q, A], [A, Q]))
    @test isequal(a, b)
    lo, hi = (filter(isfinite, df[isequal.(a, s), A]) for s in 1:2)
    @test sum(lo) / length(lo) < sum(hi) / length(hi)
end
