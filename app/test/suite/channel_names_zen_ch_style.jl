# RESULT-REVIEW: result-54240927
# A ZEN image stored as its own `ChS1, Ch1, Ch2` with no acquisition names: its `Ch1`/`Ch2` sit where the
# old 0-based placeholders did, but they are ZEN's names. Read as `ChS1, CH2, CH3`, a pick of its channel 1
# was named `CH2`, and on a sibling ZEN image that kept `ChS1, Ch1, Ch2` it matched `Ch2` (channel 2).

@testset "a ZEN image keeps its own Ch<n> names without acquisition settings" begin
    raw(names; meta = nothing) = Dict{String,Any}("imChannelNames" =>
        Dict{String,Any}("default" => names, "_active" => "default"), "meta" => meta)
    a = ccid_channel_names(raw(["ChS1", "Ch1", "Ch2"]))
    acq = Dict{String,Any}("acquisition" => Dict{String,Any}("channels" => [
        Dict{String,Any}("name" => n, "order" => i) for (i, n) in enumerate(["ChS1", "Ch1", "Ch2"])]))
    b = ccid_channel_names(raw(["ChS1", "Ch1", "Ch2"]; meta = acq))
    @test a == b == ["ChS1", "Ch1", "Ch2"]
    vars = ["mean_intensity_0", "mean_intensity_1", "mean_intensity_2"]
    picked = Cecelia.canonical_channel_columns(["mean_intensity_1"], a)
    r = Cecelia.resolve_channel_columns(picked, vars, b)
    @test r.cols != ["mean_intensity_2"]                          # never the neighbouring channel
    @test r.cols == ["mean_intensity_1"] || [p.why for p in r.problems] == [:absent]
    # an exact-case name and other case changes still resolve
    @test Cecelia.resolve_channel_columns(["Ch1"], vars, b).cols == ["mean_intensity_1"]
    @test Cecelia.resolve_channel_columns(["chs1"], vars, b).cols == ["mean_intensity_0"]
end
