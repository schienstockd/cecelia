# RESULT-REVIEW: result-0a45ec94
# `/api/gating/summary`'s `raw` (gate_histogram): min / max / quantiles in raw values on a non-linear axis.
# On a log axis every cell at or below the floor maps to one transformed value, so raw numbers taken by
# inverting the transformed summary all read as the floor. They must be the cells' own values: on the
# testpr fixture every `solidity_mesh` is below the default floor of 1.

@testset "API: gating summary raw quantiles are the cells' raw values, not the log floor" begin
  if !api_have_fixture(api_fixture("testpr"))   # MAINT-EXEMPT: the testpr copy every gating API test uses; the property it needs (solidity under 1) is asserted below
    @test_skip "testpr fixture missing"
  else
    dir = mktempdir()
    cp(api_fixture("testpr"), joinpath(dir, "testpr"))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        img = Cecelia.init_object("testpr", "KDIeEm")
        sol = filter(isfinite, Float64.(collect(skipmissing(
            (label_props(img; value_name = "B") |> select_cols(["solidity_mesh"]) |> as_df).solidity_mesh))))
        @test maximum(sol) < 1.0                      # the case: all of it under the log floor
        st, b = api_gating_summary(HTTP.Request("GET", "/x?projectUid=testpr&imageUid=KDIeEm&valueName=B" *
            "&x=solidity_mesh&y=area&pop=root&xt=log&yt=log"))
        @test st == 200
        r = JSON3.read(b).x.raw
        @test r.min ≈ minimum(sol) && r.max ≈ maximum(sol)
        @test r.quantiles[:p50] ≈ Cecelia.quantile(sort(sol), 0.5; sorted = true)
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
  end
end
