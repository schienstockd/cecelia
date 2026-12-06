# RESULT-REVIEW: result-8407508c
#
# An Immunemap image registered before declarations carried `measured` / `uncertainty` (registration
# never refreshes one: a known acquisition is skipped) still counts as measured by its "(timestamps)"
# source. Re-imported over a file with a nominal step, its whole-second measurement must get the same
# rounding bound a new declaration carries — 1 s over the gaps it spans — or the rounded value replaces
# the exact step: 10 frames at a true 1.5 s read back as 13/9 = 1.444 s, every speed ~4% high.
@testset "RESULT-REVIEW result-8407508c: a legacy measured declaration does not override an agreeing step" begin
    legacy(v; extra...) = Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}("value" => v,
        "unit" => "second", "source" => "Immunemap acquisition 1 (timestamps)", (String(k) => x for (k, x) in extra)...))
    step(s) = (zm, src, dir; irregular, nominal, kw...) ->
        (zm["TimeIncrement"] = s; zm["TimeIncrementUnit"] = "second";
         zm["TimeIncrementNominal"] = "Imaris source x"; nominal[] = true; true)
    fill(s, dt; size_t = 10) = (m = Dict{String,Any}("SizeT" => size_t);
        (Cecelia._fill_source_time_increment!(m, dt, "/src.ims", tempdir(); recover = step(s)), m))
    ok, m = fill(1.5, legacy(13 / 9))
    @test ok && m["TimeIncrement"] == 1.5 && haskey(m, "TimeIncrementNominal")
    # a legacy steady-part declaration: the bound is over the steady gaps (here 9 of a 30-frame series)
    ok, m = fill(1.5, legacy(13 / 9; irregular = Dict{String,Any}("steadyFrames" => [20, 29],
                                                              "irregularFrames" => [[0, 20]])); size_t = 30)
    @test ok && m["TimeIncrement"] == 1.5
    @test m["TimeIncrementIrregular"]["frames"] == [[0, 20]]          # the kept step still flags the rest
    # a real disagreement still wins
    ok, m = fill(20.0, legacy(21.3))
    @test ok && m["TimeIncrement"] == 21.3 && haskey(m, "TimeIncrementDeclared")
end
