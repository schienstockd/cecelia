# RESULT-REVIEW: result-385c4692
# `B` and `C` are both corrected by hand, `B` is deleted and `C` takes its name: only `C`'s edits are in the data.
@testset "Methods report: a deleted label set's corrections are not those of the set that took its name" begin
    proj = create_project!(name = "methods-renamed-$(rand(1000:9999))")
    s = add_set!(proj; name = "s")
    img = add_image!(s; name = "img")
    seg(id, out) = (id, "segment.cellposeMeasure", Dict{String,Any}("valueName" => "default", "outputValueName" => out))
    fix(id, vn, op, n) = (id, "segment.correct_measures", Dict{String,Any}("valueName" => vn, "labelOps" => JSON3.write(fill(Dict("op" => op), n))))
    join_(id, vn, op) = (id, "tracking.correct_measures", Dict{String,Any}("valueName" => vn, "trackOps" => JSON3.write([Dict("op" => op)])))
    trk(id, vn) = (id, "tracking.bayesian_track_measures", Dict{String,Any}("valueName" => vn, "popsToTrack" => String[]))
    runs = [seg("sb", "B"), seg("sc", "C"), fix("c1", "B", "label.merge", 7), fix("c2", "C", "label.remove", 1),
            trk("tb", "B"), trk("tc", "C"), join_("j1", "B", "track.join"), join_("j2", "C", "track.split")]
    write(Cecelia.run_log_path(img._dir), JSON3.write([Dict{String,Any}("taskId" => id, "fun" => f, "status" => "done",
        "valueName" => p["valueName"], "params" => p, "at" => "2026-12-20T12:0$i:00", "ceceliaVersion" => "0.2.15")
        for (i, (id, f, p)) in enumerate(runs)]))
    Cecelia._rename_run_log!(img, "C", "B")             # what deleting `B` and renaming `C` to it leaves in the log
    m = methods_report(proj; set_uid = s.uid)["markdown"]
    @test occursin("Segmentation errors were corrected by hand: 1 removal", m) && !occursin("merge", m)
    @test occursin("Tracks were corrected by hand: 1 split", m) && !occursin("1 join", m)
    rm(proj.root; recursive = true)
end
