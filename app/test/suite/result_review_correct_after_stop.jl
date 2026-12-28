# RESULT-REVIEW: result-2e41c498
# A segment + measure run that stops before it writes masks leaves the hand corrections in place. Corrected again
# since, the masks are newer than that run whoever wrote them: every session counts, and the report asks for a check.
@testset "Methods report: corrections made on after a stopped re-segmentation all count" begin
    ops(op, n) = Dict{String,Any}("valueName" => "B", "labelOps" => JSON3.write(fill(Dict("op" => op), n)))
    seg = Dict{String,Any}("valueName" => "default", "outputValueName" => "B")
    function md(runs)
        proj = create_project!(name = "methods-goes-on-$(rand(1000:9999))")
        s = add_set!(proj; name = "s")
        img = add_image!(s; name = "img")
        mkpath(Cecelia.img_labels_path(img, "B"))                      # newer than every run below
        write(Cecelia.run_log_path(img._dir), JSON3.write([Dict{String,Any}("taskId" => id, "fun" => f, "status" => st,
            "valueName" => p["valueName"], "params" => p, "at" => "2026-12-20T12:0$i:00", "ceceliaVersion" => "0.2.15")
            for (i, (id, f, p, st)) in enumerate(runs)]))
        out = methods_report(proj; set_uid = s.uid)["markdown"]
        rm(proj.root; recursive = true)
        out
    end
    first_, last_ = ("c1", "segment.correct_measures", ops("label.merge", 7), "done"), ("c2", "segment.correct_measures", ops("label.remove", 1), "done")
    made(id, st) = (id, "segment.cellposeMeasure", seg, st)
    for st in ("failed", "cancelled", "interrupted")
        m = md([made("a", "done"), first_, made("b", st), last_])
        @test occursin("corrected by hand: 7 merges and 1 removal", m)
        @test occursin("Check before use", m) && occursin("a segmentation run stopped between these corrections", m)
    end
    # nothing to check without the stopped run, and nothing left of the first session after a finished one
    @test !occursin("Check before use", md([made("a", "done"), first_, last_]))
    m = md([made("a", "done"), first_, made("b", "done"), last_])
    @test occursin("corrected by hand: 1 removal", m) && !occursin("Check before use", m)
end
