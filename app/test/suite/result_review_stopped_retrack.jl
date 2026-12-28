# RESULT-REVIEW: result-b4da8d0e
# Track + measures writes its new tracks before it measures, so one that stopped may have replaced the hand edits:
# the report still counts them, and asks for a check.
@testset "Methods report: track corrections a stopped re-track may have replaced ask for a check" begin
    trk(pops) = Dict{String,Any}("valueName" => "B", "popsToTrack" => pops)
    joined = Dict{String,Any}("valueName" => "B", "trackOps" => JSON3.write([Dict("op" => "track.join")]))
    function md(status; pops = String[], first_pops = String[], after = false)
        proj = create_project!(name = "methods-retrack-$(rand(1000:9999))")
        s = add_set!(proj; name = "s")
        img = add_image!(s; name = "img")
        fix  = ("c", "tracking.correct_measures", joined, "done")
        redo = ("b", "tracking.bayesian_track_measures", trk(pops), status)
        runs = [("a", "tracking.bayesian_track_measures", trk(first_pops), "done"), (after ? (redo, fix) : (fix, redo))...,
                ("m", "tracking.track_measures", Dict{String,Any}("valueName" => "B"), "done")]
        write(Cecelia.run_log_path(img._dir), JSON3.write([Dict{String,Any}("taskId" => id, "fun" => f, "status" => st,
            "valueName" => "B", "params" => p, "at" => "2026-12-20T12:0$i:00", "ceceliaVersion" => "0.2.15")
            for (i, (id, f, p, st)) in enumerate(runs)]))
        out = methods_report(proj; set_uid = s.uid)["markdown"]
        rm(proj.root; recursive = true)
        out
    end
    stated(m) = occursin("Tracks were corrected by hand: 1 join", m)
    asks(m) = occursin("Check before use", m) && occursin("a tracking run stopped after some of these corrections", m)
    for st in ("failed", "cancelled", "interrupted")
        m = md(st)
        @test stated(m) && asks(m)
    end
    # finished, it replaced them; stopped before they were made, or tracking another population, it did not
    m = md("done")
    @test !stated(m) && !asks(m)
    m = md("failed"; after = true)
    @test stated(m) && !asks(m)
    m = md("failed"; first_pops = ["B/x"], pops = ["B/y"])
    @test stated(m) && !asks(m)
end

# The cell table tells when it is older than the stopped run: that run wrote no tracks.
@testset "a tracking run that stopped before writing the table leaves no doubt" begin
    ran(at) = Dict{String,Any}("at" => at)
    now_ = mtime(@__FILE__)
    @test  Cecelia._written_before_run(now_, ran("2999-01-01T00:00:00"))
    @test !Cecelia._written_before_run(now_, ran("2000-01-01T00:00:00"))
    @test !Cecelia._written_before_run(0, ran("2999-01-01T00:00:00"))          # no table to tell by
end
