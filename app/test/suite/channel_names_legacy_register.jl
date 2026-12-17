# RESULT-REVIEW: result-a790aec0
# A `register` output made from legacy images (a 1-channel reference `Ch0`, a 2-channel cycle `Ch0, Ch1`)
# stored `Ch0 (cycle 1), Ch0 (cycle 2), Ch1`: its `Ch1` is off its 0-based position, so it is kept, and it
# is the cycle's channel 1. The cycle itself now reads `CH1, CH2`. A `CH1` pick there (the cycle's channel
# 0) must not resolve, case-insensitively, to the registered image's `Ch1` — the cycle's channel 1.

@testset "a CH<n> pick never matches a kept legacy Ch<n> on a register output" begin
    raw(names) = Dict{String,Any}("imChannelNames" =>
        Dict{String,Any}("default" => names, "_active" => "default"))
    plan = Cecelia._register_channel_plan([1, 2], [0, 0], true)
    reg_names = Cecelia._register_channel_names([["Ch0"], ["Ch0", "Ch1"]], plan)
    @test reg_names == ["Ch0 (cycle 1)", "Ch0 (cycle 2)", "Ch1"]
    reg = ccid_channel_names(raw(reg_names))
    cyc = ccid_channel_names(raw(["Ch0", "Ch1"]))
    @test cyc == ["CH1", "CH2"]
    picked = Cecelia.canonical_channel_columns(["mean_intensity_0"], cyc)     # the cycle's channel 0
    @test picked == ["CH1"]
    vars = ["mean_intensity_0", "mean_intensity_1", "mean_intensity_2",
            "nuc_mean_intensity_0", "nuc_mean_intensity_1", "nuc_mean_intensity_2"]
    for saved in ("CH1", "ch1", "nuc_CH1", "CH1.mean")
        r = Cecelia.resolve_channel_columns([saved], vars, reg)
        @test !any(c -> occursin("intensity_2", c), r.cols)                  # never the cycle's channel 1
        @test [p.why for p in r.problems] == [:absent]
    end
    # the exact-case name still resolves to its own column
    @test Cecelia.resolve_channel_columns(["Ch1"], vars, reg).cols == ["mean_intensity_2"]
    @test Cecelia._legacy_placeholder_shift("CH1", "Ch1") && Cecelia._legacy_placeholder_shift("Ch1", "CH1")
    @test !Cecelia._legacy_placeholder_shift("cd4", "CD4")
end
