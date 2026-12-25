# RESULT-REVIEW: result-e02a2d73
# One very bright cell and *Normalise to* max push the real spread under the fit's fixed 0.001 SD floor, and two
# separate groups merge into one state. The Methods text states the division and the tip no longer promises
# unchanged states; the floor itself is #3398.
@testset "HMM states — Normalise to max can merge states, and the text says it ran" begin
    # 20 tracks of 100 cells, dim (100 ± 10) and brighter (160 ± 10) by turns of 10, and one cell at the
    # 16-bit maximum. Normal noise by Box–Muller on two fixed sequences, so no random stream is involved
    u(i, a) = mod(i * a, 1)
    noise = [10sqrt(-2log(u(i, 0.7548776662))) * cospi(2u(i, 0.5698402910)) for i in 1:2000]
    tid = repeat(1:20; inner = 100); dim = isodd.((0:1999) .÷ 10)
    v = ifelse.(dim, 100.0, 160.0) .+ noise; v[1050] = 65535.0
    df = DataFrame("uID" => "X", "value_name" => "A", "track_id" => tid, "t" => repeat(1.0:100.0, 20), "CD4" => v)
    fit(; kw...) = hmm_fit_states(df, ["CD4"]; num_states = 3, time_col = "t", kw...)
    most(x) = argmax(k -> count(==(k), x), 1:3)
    separate(st) = most(st[dim]) != most(st[.!dim])
    @test separate(fit()) && separate(fit(scale_measures = ["CD4"]))
    @test_broken separate(fit(normalise = Dict("CD4" => "max")))      # #3398
    txt = Cecelia._mr_methods_text("behaviour.hmm_states", Any[Dict{String,Any}("taskId" => "x",
        "fun" => "behaviour.hmm_states", "status" => "done", "at" => "2026-12-25T12:00:00",
        "params" => Dict{String,Any}("pops" => ["T/_tracked"], "modelMeasurements" => ["CD4"],
                                     "normaliseMeasurements" => ["CD4"], "normaliseTo" => "max"))])
    @test occursin(r"each value of cd4 was divided by the max over all pooled cells"i, txt)
    ps = reduce(vcat, get(p, "params", [p]) for p in Cecelia._task_spec(Cecelia.HmmStates())["params"])
    @test !occursin("not the states", only(p["tip"] for p in ps if p["key"] == "normaliseMeasurements"))
end
