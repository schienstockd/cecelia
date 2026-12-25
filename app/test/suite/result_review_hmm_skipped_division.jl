# RESULT-REVIEW: result-22df6615
# *Normalise* and *Scale* skip a measure that isn't modelled, and a statistic of 0. The Methods text must not
# claim a division that didn't happen.
@testset "HMM states — a skipped Normalise or Scale is not stated as done" begin
    n = 60
    speed = [(isodd(i ÷ 10) ? 1.0 : 5.0) + 0.3sin(3i) for i in 1:n]; speed[25] = 0.0       # its minimum is 0
    df = DataFrame("uID" => "X", "value_name" => "A", "track_id" => 1, "t" => Float64.(1:n),
                   "live.cell.speed" => speed, "live.cell.angle" => [90.0 + 40cos(2i) for i in 1:n])
    ll(; kw...) = hmm_fit_states(df, ["live.cell.speed"]; num_states = 2, time_col = "t", return_fit = true, kw...).fit.logLik
    plain = ll()
    @test ll(normalise = Dict("live.cell.angle" => "max")) == plain
    @test ll(scale_measures = ["live.cell.angle"]) == plain
    @test ll(normalise = Dict("live.cell.speed" => "min")) == plain
    @test ll(normalise = Dict("live.cell.speed" => "max")) != plain
    txt(ps...) = Cecelia._mr_methods_text("behaviour.hmm_states", Any[Dict{String,Any}("taskId" => "x",
        "fun" => "behaviour.hmm_states", "status" => "done", "at" => "2026-12-25T12:00:00",
        "params" => Dict{String,Any}("pops" => ["T/_tracked"], "modelMeasurements" => ["live.cell.speed"], ps...))])
    @test occursin("if it was among these measures and the min was not 0.",
                   txt("normaliseMeasurements" => ["live.cell.speed"], "normaliseTo" => "min"))
    @test occursin("if it was among these measures and varied.", txt("scaleMeasurements" => ["live.cell.angle"]))
end
