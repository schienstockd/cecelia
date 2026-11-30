# RESULT-REVIEW: result-da6c59b7
# A chain node's group pass whose µm values were left to the server is filled from what an entry under
# its stored KEY starts with (coastal's "1": the second-pass seed), before `_apply_group_order`
# renumbers the passes into run order — so running it first or alone keeps its own seed.
# Uses `_um_img` from um_scale.jl (included just before).
@testset "a pass left to the server keeps its own seed whatever order it runs in" begin
    # result-da6c59b7: coastal's second pass (key "1", seed seedSize 2.65) run first or alone
    for order in (["1", "0"], ["1"])
        p = Dict{String,Any}("modelsOrder" => order, "models" => Dict{String,Any}(
            "0" => Dict{String,Any}("model" => "a"), "1" => Dict{String,Any}("model" => "a")))
        got = Cecelia.resolve_run_params(Cecelia.CoastalSegment(), p, _um_img(0.33))["models"]
        @test got["0"]["seedSize"] == 2.65 && got["0"]["minComponentSize"] == 1.1
        length(order) == 2 && @test got["1"]["seedSize"] == 4.0
    end
end
