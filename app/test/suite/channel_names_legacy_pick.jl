# RESULT-REVIEW: result-a790aec0
# An image whose stored names are the old 0-based placeholders (`Ch0, Ch1, Ch2`) now reads them as
# `CH1, CH2, CH3`. A pick saved on it before then names channel 1 as `Ch1`; matched case-insensitively it
# would land on `CH1` — channel 0 — with no warning. It must be reported, not resolved to the neighbour.

@testset "a saved legacy Ch<n> pick is reported, never shifted onto the neighbouring channel" begin
    raw = Dict{String,Any}("imChannelNames" =>
        Dict{String,Any}("default" => ["Ch0", "Ch1", "Ch2"], "_active" => "default"))
    chans = ccid_channel_names(raw)
    @test chans == ["CH1", "CH2", "CH3"]
    vars = ["mean_intensity_0", "mean_intensity_1", "mean_intensity_2",
            "nuc_mean_intensity_0", "nuc_mean_intensity_1", "nuc_mean_intensity_2"]
    for saved in ("Ch1", "nuc_Ch1", "Ch1.mean")
        r = Cecelia.resolve_channel_columns([saved], vars, chans)
        @test r.cols != ["mean_intensity_0"] && r.cols != ["nuc_mean_intensity_0"] &&
              r.cols != ["mean_intensity_0.mean"]
        @test [p.why for p in r.problems] == [:absent]
    end
    # a new pick on the same image names it as it reads now, and resolves back to the same column
    picked = Cecelia.canonical_channel_columns(["mean_intensity_1"], chans)
    @test Cecelia.resolve_channel_columns(picked, vars, chans).cols == ["mean_intensity_1"]
    # case still doesn't matter for real names, nor for a b2r label picked as such
    @test Cecelia.resolve_channel_columns(["cd4"], ["mean_intensity_0"], ["CD4"]).cols == ["mean_intensity_0"]
    @test Cecelia.resolve_channel_columns(["ch1"], vars, chans).cols == ["mean_intensity_0"]
    # ZEN's own exact-case `Ch1` (its channel 0) still resolves on a ZEN image
    @test Cecelia.resolve_channel_columns(["Ch1"], vars, ["Ch1", "Ch2", "Ch3"]).cols == ["mean_intensity_0"]
    # a gate copied from a ZEN image onto `CH<n>` names: reported as not on that image, not as ambiguous
    m = Cecelia.match_channel_columns(["mean_intensity_0"], ["Ch1", "Ch2"], ["CH1", "CH2"])
    @test [p.why for p in m.problems] == [:absent] && m.cols == ["mean_intensity_0"]
end
