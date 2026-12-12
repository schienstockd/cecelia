# RESULT-REVIEW: result-3601f260
# HMM elbow: a state count that holds only `mixed` fits (a run name re-run on a subset) has no
# comparable log-likelihood, so the next K has no gain. Before the fix, the next K's gain was measured
# from the K before it, and the tooltip called a gain over K−2 "+N vs K−1".

@testset "a K of only mixed fits leaves the next K without a gain (result-3601f260)" begin
    rec(run, k, ll; mixed = false, nobs = 100) = Dict{String,Any}(
        "run" => run, "numStates" => k, "logLik" => ll, "nObs" => nobs,
        "modelMeasurements" => ["live.cell.speed"], "pops" => ["T/_tracked"], "mixed" => mixed)
    runs = [rec("k2", 2, -1000.0), rec("k3", 3, -900.0; mixed = true),
            rec("k3", 3, -400.0; mixed = true, nobs = 40), rec("k4", 4, -850.0)]
    pts = only(Cecelia.hmm_fit_curves(runs))["points"]
    gain(k) = [p["gain"] for p in pts if p["k"] == k]
    @test gain(2) == [nothing]
    @test gain(3) == [nothing, nothing]
    @test gain(4) == [nothing]          # not −850 − (−1000): K=2 is not K−1
end
