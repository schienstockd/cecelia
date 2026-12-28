# RESULT-REVIEW: result-ece4b34e
# `B` is corrected by hand and deleted, and the analysis goes on with `C`: deleting leaves `B`'s runs in the log,
# and its edits are in no data the report describes.
@testset "Methods report: a deleted label set's corrections are not stated" begin
    fix(vn, op, n) = ("segment.correct_measures", Dict{String,Any}("valueName" => vn, "labelOps" => JSON3.write(fill(Dict("op" => op), n))))
    join_(vn) = ("tracking.correct_measures", Dict{String,Any}("valueName" => vn, "trackOps" => JSON3.write([Dict("op" => "track.join")])))
    seg(vn) = ("segment.cellposeMeasure", Dict{String,Any}("valueName" => "default", "outputValueName" => vn))
    trk(vn) = ("tracking.bayesian_track_measures", Dict{String,Any}("valueName" => vn, "popsToTrack" => String[]))
    function md(held, runs)
        proj = create_project!(name = "methods-deleted-$(rand(1000:9999))")
        s = add_set!(proj; name = "s")
        img = add_image!(s; name = "img")
        for vn in held
            img.labels[vn] = ["$vn.zarr"]
            img.label_props[vn] = "$vn.h5ad"
        end
        save!(img)
        write(Cecelia.run_log_path(img._dir), JSON3.write([Dict{String,Any}("taskId" => "r$i", "fun" => f, "status" => "done",
            "valueName" => p["valueName"], "params" => p, "at" => "2026-12-20T12:0$i:00", "ceceliaVersion" => "0.2.15")
            for (i, (f, p)) in enumerate(runs)]))
        out = methods_report(proj; set_uid = s.uid)["markdown"]
        rm(proj.root; recursive = true)
        out
    end
    runs = [seg("B"), fix("B", "label.merge", 2), trk("B"), join_("B"), seg("C"), trk("C")]
    @test !occursin("corrected by hand", md(["C"], runs))
    m = md(["B", "C"], runs)
    @test occursin("2 merges", m) && occursin("1 join", m)
    # `C`'s own are stated beside the deleted ones
    m = md(["C"], [runs..., fix("C", "label.remove", 1)])
    @test occursin("corrected by hand: 1 removal", m) && !occursin("merge", m)
end
