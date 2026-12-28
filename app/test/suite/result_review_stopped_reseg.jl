# RESULT-REVIEW: result-94abeba9
# Segment + measure swaps its new masks in before it measures, so a run that stopped may have taken the hand
# corrections with it, or not. The report counts them and asks for a check (the maintainer's decision, 28 Dec 2026):
# a true correction must not vanish from the method.
@testset "Methods report: corrections a stopped segment + measure may have overwritten ask for a check" begin
    merges = JSON3.write([Dict("op" => "label.merge"), Dict("op" => "label.merge")])
    seg = Dict{String,Any}("valueName" => "default", "outputValueName" => "B")
    function md(status; fn = "segment.cellposeMeasure", at = "2026-12-20T12:03:00", store = false)
        proj = create_project!(name = "methods-stopped-$(rand(1000:9999))")
        s = add_set!(proj; name = "s")
        img = add_image!(s; name = "img")
        store && mkpath(Cecelia.img_labels_path(img, "B"))
        runs = [("a", "segment.cellposeMeasure", seg, "done", "2026-12-20T12:01:00"),
                ("c", "segment.correct_measures", Dict{String,Any}("valueName" => "B", "labelOps" => merges), "done", "2026-12-20T12:02:00"),
                ("b", fn, seg, status, at),
                ("m", "segment.measureLabels", Dict{String,Any}("outputValueName" => "B", "intensityValueName" => "default"), "done", at)]
        write(Cecelia.run_log_path(img._dir), JSON3.write([Dict{String,Any}("taskId" => id, "fun" => f, "status" => st,
            "valueName" => get(p, "valueName", "B"), "params" => p, "at" => t, "ceceliaVersion" => "0.2.15") for (id, f, p, st, t) in runs]))
        out = methods_report(proj; set_uid = s.uid)["markdown"]
        rm(proj.root; recursive = true)
        out
    end
    stated(m) = occursin("corrected by hand: 2 merges", m)
    asks(m) = occursin("Check before use", m) && occursin("a segmentation run stopped between these corrections or after them", m)
    m = md("done")
    @test !stated(m) && !asks(m)
    # with or without masks to date: written since the run started, they may be its own, or a copy of the project
    for st in ("failed", "cancelled", "interrupted"), store in (false, true)
        m = md(st; store)
        @test stated(m) && asks(m)
    end
    # masks from before the run are the corrected ones; a single step swaps its masks in at the end, so stopped it wrote none
    for m in (md("failed"; store = true, at = "2999-01-01T00:00:00"), md("failed"; fn = "segment.cellpose"))
        @test stated(m) && !asks(m)
    end
end
