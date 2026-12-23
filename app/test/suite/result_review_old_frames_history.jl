# RESULT-REVIEW: result-77bb12e7
# A composite's run logged before its steps' defaults were recorded lacks the settings its caller left
# out. A chain built from that history runs them as the run did: at the old defaults, in frames.
@testset "a chain from an old run that lacks a frame setting runs it at the old default" begin
    proj, imgs = _um_history_project("twoP" => 0.33)
    fn = "tracking.bayesian_track_measures"
    log!(params) = write(Cecelia.run_log_path(imgs["twoP"]._dir), JSON3.write([Dict{String,Any}("fun" => fn,
        "valueName" => "default", "status" => "done", "at" => "2026-08-01T10:00:00", "taskId" => "t1",
        "params" => merge(Dict{String,Any}("valueName" => "default", "popsToTrack" => Any["/qc/frags"]), params))]))
    ran() = begin
        doc = chain_from_history(proj, [imgs["twoP"].uid])["template"]
        n = only(n for n in chain_template_from_raw(doc).nodes if n.fn == fn)
        p = Cecelia.resolve_params_unscoped(Cecelia._task_from_fun_name(fn), n.params; um_scale = 1.0)
        q = Cecelia._at_interval(Cecelia.BayesianTracking(), Cecelia.parse_bayesian_tracking_params(p), p, 2.0)
        (q.maxSearchRadius, q.maxLost, q.minTimepoints, q.timeThresh)
    end
    log!(Dict{String,Any}("maxLost" => 2, "maxSearchRadius" => 20))
    @test ran() == (20.0, 2, 5, 5)
    log!(Dict{String,Any}("distThresh" => 10))                 # it logged none of the four
    @test ran() == (20.0, 3, 5, 5)
    # a run in minutes stays in minutes: radius 80 µm/min × 2 min
    log!(Dict{String,Any}("maxSpeed" => 80, "maxGapMin" => 1, "minDurationMin" => 1, "timeThreshMin" => 1.25))
    @test ran() == (160.0, 1, 3, 1)
    rm(proj.root; recursive = true)
end
