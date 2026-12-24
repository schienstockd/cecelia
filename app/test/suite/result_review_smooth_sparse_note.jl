# RESULT-REVIEW: result-d08cbb43
# A photon-limited channel so sparse that its smoothed values round back to zero fills few zeros, like a
# dense one. The QC note must not tell that user the input was dense. Fractions as smooth_run.py wrote
# them at the default settings (background 0.05 counts, cells peaking at 2).
@testset "Smoothing QC — a very sparse input is not called dense" begin
    finding = only(Cecelia._smooth_qc_findings(Dict{String,Any}("gain" => 1.0, "clippedVoxels" => 0,
        "zeroFracIn" => Dict{String,Any}("0" => 0.903), "zeroFracOut" => Dict{String,Any}("0" => 0.901))))
    @test finding["code"] == "smooth.no_effect"
    @test !occursin(r"^few empty pixels"i, finding["short"])
    @test occursin("too sparse", finding["long"])
end
