# RESULT-REVIEW: result-57789a35
#
# The right side in `higher` but the sentence the wrong way round: it must not become the lead's headline.

@testset "leads: a sentence that contradicts the comparison is refused" begin
    row = Dict{String,Any}("id" => "c1", "key" => "k1", "effect" => 1.0,
        "contrast" => Dict{String,Any}("measure" => "area", "pops" => ["T/qc/P14", "T/qc/OTI"], "groups" => []))
    claims, errors = leads_check_find(Dict("leads" => [Dict("comparison" => "c1", "higher" => "OTI",
        "sentence" => "P14 cells are larger than OTI cells.", "why" => "w")]), Dict("c1" => row))
    @test !isempty(errors) && only(claims)["text"] == "Area is higher in OTI than in P14."
    @test only(claims)["why"] == ""          # written for the other direction
end
