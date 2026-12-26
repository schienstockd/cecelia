# RESULT-REVIEW: result-afd53814
# Find leads, *matched* (`_lead_check_matched`, app/src/leads.jl): with a nuisance known for some cells only, what
# matching leaves is compared with the effect in those same cells, not in all of them.

# 8 mice; 20 % of the cells have a track length, drawn alike in both populations; `gap` is the difference among them
function _lead_partly_tracked(gap)
    rng = MersenneTwister(5)
    df = DataFrame(uID = String[], value_name = String[], pop = String[], speed = Float64[], dur = Float64[])
    for m in 1:8, i in 1:400
        b, tracked = iseven(i), i % 10 < 2
        push!(df, ("m$m", "T", b ? "/b" : "/a", 10 + 0.5randn(rng) + (b ? (tracked ? gap : 10.0) : 0.0), tracked ? 5 + 10rand(rng) : NaN))
    end
    names_ = ["uID", "value_name", "pop", "live.cell.speed", "live.track.duration"]
    t = LeadTable(DataFrame(names_ .=> eachcol(df));
                  replicates = Dict("m$m" => "M$m" for m in 1:8), nuisances = ["track length" => "live.track.duration"])
    lead_compare(t, lead_contrast(measure = "live.cell.speed", pops = ["T/a", "T/b"]))
end

@testset "leads: matched compares the same cells when only some have the nuisance" begin
    matched(gap) = only(c for c in _lead_partly_tracked(gap).checks if string(c.check) == "matched")
    ch = matched(8.0)                                     # matching takes nothing away from those cells
    @test string(ch.status) == "passed" && isapprox(ch.numbers["kept"], 1; atol = 0.1) && ch.numbers["share"] ≈ 0.2
    # those cells hardly show the effect, or show the opposite: neither a failure nor a pass
    for gap in (1.0, -1.0)
        ch = matched(gap)
        @test string(ch.status) == "notRun" && occursin("too little to match", ch.note)
    end
end
