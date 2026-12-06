# RESULT-REVIEW: result-31b02c6b
#
# Immunemap stamps its frames to the whole second, so a short fast series "measures" an interval a few
# percent off the true one: 10 frames at a true 1.5 s read back as 13/9 = 1.444 s. When the file's
# nominal step agrees with that measurement within its rounding (1 s over the 9 gaps it spans), the
# measurement confirms the step and the step — the exact number — is kept; only a real disagreement
# sets it aside. The Python half (the uncertainty Immunemap declares) is
# python/cecelia/tests/test_immunemap.py → IntervalTest.test_uncertainty_of_whole_second_stamps.
@testset "RESULT-REVIEW result-31b02c6b: whole-second stamps do not override an agreeing nominal step" begin
    decl(v, u) = Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}("value" => v, "unit" => "second",
        "source" => "Immunemap acquisition 1 (timestamps)", "measured" => true, "uncertainty" => u))
    step(s) = (zm, src, dir; irregular, nominal, kw...) ->
        (zm["TimeIncrement"] = s; zm["TimeIncrementUnit"] = "second";
         zm["TimeIncrementNominal"] = "Imaris source x"; nominal[] = true; true)
    fill(s, dt) = (m = Dict{String,Any}("SizeT" => 10);
                   (Cecelia._fill_source_time_increment!(m, dt, "/src.ims", tempdir(); recover = step(s)), m))
    for (true_s, measured) in ((1.5, 13 / 9), (0.5, 5 / 9), (2.6, 24 / 9))
        ok, m = fill(true_s, decl(measured, 1 / 9))
        @test ok && m["TimeIncrement"] == true_s && haskey(m, "TimeIncrementNominal")
        @test !haskey(m, "TimeIncrementDeclared")
    end
    # a measurement that disagrees beyond its rounding still wins over the requested step
    ok, m = fill(20.0, decl(21.3, 1 / 9))
    @test ok && m["TimeIncrement"] == 21.3 && haskey(m, "TimeIncrementDeclared") && !haskey(m, "TimeIncrementNominal")
end
