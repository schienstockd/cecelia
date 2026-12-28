# RESULT-REVIEW: result-cf0a02e9
# A chain run's report states the hand corrections that run made, also when a later run overwrote them, and
# never those of a session outside the run.
@testset "Methods report of a chain run states its own corrections" begin
    proj = create_project!(name = "methods-own-$(rand(1000:9999))")
    s = add_set!(proj; name = "s")
    img = add_image!(s; name = "img"); img.status = IMAGE_DONE; save!(img)
    save_chain_template!(proj, ChainTemplate("own",
        [ChainNode(id = "a", fn = "testTasks.image_task", scope = "image", params = Dict{String,Any}())], ChainEdge[]))
    run = run_chain(proj, [img.uid]; chain = "own", on_log = _ -> nothing)
    c1 = only(st.task_id for m in values(run.image_states) for st in values(m))
    # the node's log entry becomes a track correction; the tracks are made again and corrected again after it
    trk(id) = (id, "tracking.bayesian_track_measures", Dict{String,Any}("popsToTrack" => String[]))
    fix(id, op) = (id, "tracking.correct_measures", Dict{String,Any}("trackOps" => JSON3.write([Dict("op" => op)])))
    runs = [trk("t1"), fix(c1, "track.join"), trk("t2"), fix("c2", "track.split")]
    write(Cecelia.run_log_path(img._dir), JSON3.write([Dict{String,Any}("taskId" => id, "fun" => fn, "valueName" => "B",
        "status" => "done", "at" => "2026-12-20T12:0$i:00", "ceceliaVersion" => "0.2.15",
        "params" => merge(Dict{String,Any}("valueName" => "B"), p)) for (i, (id, fn, p)) in enumerate(runs)]))
    own = methods_report(proj; run_id = run.id)["markdown"]
    @test occursin("Tracks were corrected by hand: 1 join", own) && !occursin("1 split", own)
    # the set's report is on what is in the data now
    now = methods_report(proj; set_uid = s.uid)["markdown"]
    @test occursin("Tracks were corrected by hand: 1 split", now) && !occursin("1 join", now)
    rm(proj.root; recursive = true)
end
