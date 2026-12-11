# RESULT-REVIEW: result-411d22fd
# A legacy CZI stores `Ch0, GFP` (channel 0 an old placeholder, channel 1 renamed); ZEN names its channels
# `Ch1, Ch2`. Channel 0 must not read back as ZEN's exact `Ch1`, or a sibling legacy image's `Ch1` pick
# (its channel 1) silently reads channel 0 here.

@testset "a legacy CZI with one channel renamed never hands its dropped placeholder ZEN's Ch1" begin
    meta = Dict{String,Any}("acquisition" => Dict{String,Any}("channels" => [
        Dict{String,Any}("name" => "Ch1", "order" => 1), Dict{String,Any}("name" => "Ch2", "order" => 2)]))
    raw = Dict{String,Any}("imChannelNames" =>
        Dict{String,Any}("default" => ["Ch0", "GFP"], "_active" => "default"), "meta" => meta)
    chans = ccid_channel_names(raw)
    @test chans == ["CH1", "GFP"]
    # a sibling legacy image's `Ch1` (its channel 1) is reported here, not read from channel 0
    r = Cecelia.resolve_channel_columns(["Ch1"], ["mean_intensity_0", "mean_intensity_1"], chans)
    @test [p.why for p in r.problems] == [:absent]
    @test_throws ErrorException channel_index("Ch1", chans)
end
