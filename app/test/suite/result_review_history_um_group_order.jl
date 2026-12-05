# RESULT-REVIEW: result-0c6c8994
# Chain from history on a coastal run whose passes ran out of order: the run log holds them renumbered
# into run order (no `modelsOrder`), so a logged entry meets another position's start. Its µm values
# must be kept or dropped together — dropping only those that happen to match would run one pass at
# the exemplar's scale and the server's at once. Uses `_um_img` from um_scale.jl (included before).
@testset "chain from history never splits a reordered pass across two scales" begin
    task = Cecelia.CoastalSegment()
    for order in (["1", "0"], ["1"])
        p = Dict{String,Any}("modelsOrder" => order, "models" => Dict{String,Any}(
            "0" => Dict{String,Any}("model" => "a"), "1" => Dict{String,Any}("model" => "a")))
        logged = Cecelia._run_log_params(Cecelia.resolve_run_params(task, p, _um_img(0.041)))
        node = Cecelia._history_without_um_defaults("segment.coastal", logged, 0.1)
        # the node as a 2P image runs it
        ran = Cecelia.resolve_run_params(task, node, _um_img(0.33))["models"]
        sim = logged["models"]
        for (ek, e) in ran
            ums = ["seedSize", "seedBlurSigma", "minComponentSize", "embeddingBlurSigma", "mergeMaxDistance", "probBlurSigma"]
            ums = [k for k in ums if haskey(e, k)]
            kept = [k for k in ums if haskey(node["models"][ek], k)]
            # all at the exemplar's values, or none of them
            @test isempty(kept) || sort(kept) == sort(ums)
            isempty(kept) || @test all(k -> e[k] == sim[ek][k], ums)
        end
        # the pass that ran first is the second-pass seed (2.65 at ×1): never paired with the ×1 others
        @test haskey(node["models"]["0"], "seedSize")
    end
    # no group in the params at all: passes through
    @test Cecelia._history_without_um_defaults("segment.coastal", Dict{String,Any}("x" => 1), 0.1) == Dict{String,Any}("x" => 1)
end
