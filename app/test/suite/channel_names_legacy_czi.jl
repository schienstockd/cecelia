# RESULT-REVIEW: result-a34ca5d3
# A CZI imported by the old reader stores `Ch0, Ch1` (0-based placeholders) while its acquisition settings
# name the channels `Ch1, Ch2` (ZEN, 1-based). A pick saved on it as `Ch1` meant channel 1. Repaired names
# must not hand `Ch1` to channel 0, or that pick silently reads the neighbouring channel.

@testset "a legacy CZI's repaired names never give a saved Ch<n> pick the neighbouring channel" begin
    meta = Dict{String,Any}("acquisition" => Dict{String,Any}("channels" => [
        Dict{String,Any}("name" => "Ch1", "order" => 1), Dict{String,Any}("name" => "Ch2", "order" => 2)]))
    raw = Dict{String,Any}("imChannelNames" =>
        Dict{String,Any}("default" => ["Ch0", "Ch1"], "_active" => "default"), "meta" => meta)
    chans = ccid_channel_names(raw)
    vars = ["mean_intensity_0", "mean_intensity_1"]
    r = Cecelia.resolve_channel_columns(["Ch1"], vars, chans)
    @test r.cols != ["mean_intensity_0"]                         # never channel 0
    @test r.cols == ["mean_intensity_1"] || [p.why for p in r.problems] == [:absent]
    # a saved `channelSelection` param `Ch1` errors rather than running on channel 0
    @test (try channel_index("Ch1", chans) != 0 catch; true end)
    @test chans == ["CH1", "CH2"]                                # no dropped channel takes ZEN's `Ch<n>`
end
