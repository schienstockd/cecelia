# RESULT-REVIEW: result-ed0e686e
# RESULT-REVIEW: result-89a721dd
# Cellpose runs whose one model entry sits under different keys, or picked no channel: the sentence never
# names a channel nobody picked. It is left out instead.
@testset "Methods text of a model entry an image lacks names no channel for it" begin
    fn = "segment.cellpose"
    text(ch, spread = Dict{String,Any}()) = Cecelia._mr_methods_text(fn, [Dict{String,Any}("fun" => fn, "valueName" => "default",
        "status" => "done", "taskId" => "t1", "at" => "2026-12-01T10:00:00", "params" => Dict{String,Any}("models" => Dict{String,Any}(
            "0" => Dict{String,Any}("model" => "cpsam_v2", "cellChannels" => ch, "cellDiameter" => 10))))], spread)
    @test occursin("channels GFP;", something(text(Any["GFP"]), ""))
    @test text(Any[]) === nothing
    @test text(Any["GFP"], Dict{String,Any}("models[0].cellChannels" => [(Any["GFP"], 1), (nothing, 1)])) === nothing
end
