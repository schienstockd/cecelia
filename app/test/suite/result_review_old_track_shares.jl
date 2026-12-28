# RESULT-REVIEW: result-efb8ca1b
# Before 0.2.14 a shape measure with few whole-number values entered track clustering as the share of the
# track's cells at each value, not as mean, median, … So the sentence on six values is not for those runs.
@testset "Methods text of an old track clustering does not claim six values per measure" begin
    fn = "clustTracks.cluster"
    text(v) = Cecelia._mr_methods_text(fn, Any[Dict{String,Any}("taskId" => "x", "fun" => fn, "status" => "done",
        "at" => "2026-11-20T12:00:00", "ceceliaVersion" => v,
        "params" => merge(Cecelia._spec_field_by_key(Cecelia._fn_specs(fn), "default"),
                          Dict{String,Any}("popsToCluster" => ["B/qc/_tracked"], "clusterMeasures" => ["euler_number"])))])
    @test occursin("clustered together on euler number", text("0.2.13")) && !occursin("six values", text("0.2.13"))
    @test occursin("six values per track", text("0.2.14"))
end
