# RESULT-REVIEW: result-847526bb
#
# A population against its own tracked cells: two different sets of cells, so two names, and the reversed answer is
# refused.

@testset "leads: a population and its tracked cells keep two names" begin
    row = Dict{String,Any}("id" => "c1", "key" => "k1", "effect" => 1.0,
        "contrast" => Dict{String,Any}("measure" => "area", "pops" => ["T/qc/_tracked", "T/qc"], "groups" => []))
    a, b = _leads_sides(row["contrast"])
    @test a != b && a == "qc (tracked)" && b == "qc"
    answer(higher, sentence) = leads_check_find(Dict("leads" => [Dict("comparison" => "c1", "higher" => higher, "sentence" => sentence, "why" => "w")]), Dict("c1" => row))
    claims, errors = answer("T/qc/_tracked", "Tracked qc cells are larger than qc cells overall.")
    @test !isempty(errors) && only(claims)["text"] == "Area is higher in qc than in qc (tracked)."
    @test !any(contains("has the higher value; comparison"), answer("T/qc", "x")[2])
end
