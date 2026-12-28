# ── Drift QC: motion the trajectory smoothing left in the movie ───────────────
# `_drift_qc_findings` / `_drift_qc_metrics` on a sidecar-shaped Dict (`smoothedAwayRms`, written by
# drift_correct_run.py). The number itself is tested in python/cecelia/tests/test_drift_fast_motion.py.

@testset "drift motion smoothed away" begin
    codes(meta) = [f["code"] for f in Cecelia._drift_qc_findings(meta)[1]]
    src, out = [20, 4, 13, 512, 512], [20, 4, 19, 541, 527]
    good = Dict{String,Any}("dimOrder" => "TCZYX", "shiftAxes" => ["Z", "Y", "X"],
                            "sourceShape" => src, "outputShape" => out,
                            "shifts" => [[0.0, 1.0, 1.0] for _ in 1:20],
                            "residualRms" => 0.39, "residualP90" => 0.5)

    # measured well, then smoothed out of the shifts
    fast = merge(good, Dict("smoothedAwayRms" => 2.8, "smoothSigma" => 6.0))
    @test codes(fast) == ["drift.motion_smoothed"]
    finding = only(Cecelia._drift_qc_findings(fast)[1])
    @test finding["level"] == "warn"
    @test occursin("2.8", finding["short"])
    @test Cecelia._drift_qc_metrics(fast, src, out)["smoothedAwayPx"] == 2.8
    @test "smoothedAwayPx" in Cecelia.COHORT_METRICS["cleanupImages.driftCorrect"]

    # jitter only, and a run without smoothing: nothing to say, no metric for the second
    @test isempty(codes(merge(good, Dict("smoothedAwayRms" => 0.4))))
    @test isempty(codes(good))
    @test !haskey(Cecelia._drift_qc_metrics(good, src, out), "smoothedAwayPx")

    # chain measures no residual, and still gets the warning
    chain = delete!(copy(fast), "residualRms")
    @test codes(chain) == ["drift.motion_smoothed"]

    # a movie that did not register: the smoothing took out bad measurements, so less of it is not the advice
    bad = merge(good, Dict("residualRms" => 24.3, "residualP90" => 12.6, "smoothedAwayRms" => 9.0))
    @test codes(bad) == ["drift.unreliable"]
end
