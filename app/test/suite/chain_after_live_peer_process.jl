# RESULT-REVIEW: result-fce0e372
# A sequential sweep running in the OTHER process (the task runner while the chain runs in the backend, or
# the other way round): its next value gets new task ids, which neither this process's `_TASKS` nor the
# click-time `waitFor` ids hold. The wait must still see them — through the peer reader each process
# installs (`set_peer_live_tasks!`) — and hold until the last value is over, on this image and on the
# chain's others. Helpers from chain_after_live.jl.

@testset "Queue after — holds while the other process runs the next sweep value" begin
    proj, (a, b) = _al_project(2)
    # A real `/api/tasks` row, as the peer's endpoint serves it: a live run's `list_tasks` entry through JSON.
    id_1, live_1 = _al_start_live(proj, a; wait_ms = 300)
    row = JSON3.read(JSON3.write(only(r for r in Cecelia.list_tasks() if r.id == id_1)), Dict{String,Any})
    fetch(live_1)                                      # value 1 is over, here and everywhere
    peer_row(uid) = merge(row, Dict{String,Any}("id" => _al_uid(), "status" => "running",
                                                "image_uid" => uid, "image_uids" => [uid]))
    v2_a, v2_b = peer_row(a), peer_row(b)              # value 2, started in the other process
    peer = Ref{Vector{Any}}(Any[v2_a, v2_b])
    Cecelia.set_peer_live_tasks!(() -> peer[])
    try
        t = Threads.@spawn run_chain(proj, [a, b]; template = _al_template(Dict{String,Any}(a => [id_1])),
                                     on_log = _ -> nothing)
        run_id = _al_run_id(proj)
        sleep(Cecelia._AFTER_LIVE_GRACE + 1.0)         # value 1 ended long before; its grace is over
        mid = load_chain_run(proj, run_id)
        @test _al_state(mid, a, "wait") == NODE_RUNNING
        @test _al_state(mid, b, "wait") == NODE_RUNNING
        @test _al_state(mid, b, "next") == NODE_PENDING # the follow-up has not read value 1's output

        # value 2 ends on b but goes on on a: b still holds (a is a peer of its)
        peer[] = Any[v2_a]
        record_task_outcome!(v2_b["id"], "done"; image_uid = b, fun = _AL_FN)
        sleep(Cecelia._AFTER_LIVE_GRACE + 1.0)
        @test _al_state(load_chain_run(proj, run_id), b, "wait") == NODE_RUNNING

        # value 2 fails on a: the outcome the backend banked from the relay is a's
        peer[] = Any[]
        record_task_outcome!(v2_a["id"], "failed"; image_uid = a, fun = _AL_FN)
        run = fetch(t)
        @test _al_state(run, a, "wait") == NODE_FAILED
        @test _al_state(run, a, "next") == NODE_SKIPPED
        @test _al_state(run, b, "wait") == NODE_DONE
        @test _al_state(run, b, "next") == NODE_DONE
    finally
        Cecelia.set_peer_live_tasks!(nothing)
    end
    rm(proj.root; recursive = true)
end

@testset "Queue after — a peer that cannot be read holds nothing" begin
    Cecelia.set_peer_live_tasks!(() -> error("connection refused"))
    try
        @test isempty(Cecelia._peer_live_runs_of(_AL_FN, "any"))
    finally
        Cecelia.set_peer_live_tasks!(nothing)
    end
    # A peer that answered and then misses a read (busy, a GC pause) keeps its last rows until it has
    # been silent for `_PEER_STALE_AFTER`; past that it is gone and holds nothing.
    row   = Dict{String,Any}("id" => "x", "fun_name" => _AL_FN, "status" => "running",
                             "image_uid" => "u", "image_uids" => ["u"])
    calls = Ref(0)
    up    = Ref(true)
    Cecelia.set_peer_live_tasks!(() -> (calls[] += 1; up[] ? Any[row] : error("timeout")))
    try
        t0 = 0.0   # exact float arithmetic: t0 + TTL - t0 == TTL
        @test length(Cecelia._peer_snapshot(; now = t0)) == 1
        @test length(Cecelia._peer_snapshot(; now = t0 + Cecelia._PEER_SNAPSHOT_TTL / 2)) == 1
        @test calls[] == 1                               # within the TTL: not asked again
        @test length(Cecelia._peer_snapshot(; now = t0 + Cecelia._PEER_SNAPSHOT_TTL)) == 1
        @test calls[] == 2                               # at the TTL: asked again
        up[] = false
        @test length(Cecelia._peer_snapshot(; now = t0 + 5)) == 1   # missed one read: still live
        @test isempty(Cecelia._peer_snapshot(; now = t0 + Cecelia._PEER_SNAPSHOT_TTL + Cecelia._PEER_STALE_AFTER))
        # the stale window is measured from the last answer, whatever the clock reads
        Cecelia.set_peer_live_tasks!(() -> (up[] ? Any[row] : error("timeout")))
        up[] = true
        @test length(Cecelia._peer_snapshot(; now = 1000.0)) == 1
        up[] = false
        @test length(Cecelia._peer_snapshot(; now = 1005.0)) == 1   # 5 s silent: still live
    finally
        Cecelia.set_peer_live_tasks!(nothing)
    end
    # A code bug in the reader surfaces instead of reading as "idle"
    Cecelia.set_peer_live_tasks!(() -> no_such_function_here())
    try
        @test_throws UndefVarError Cecelia._peer_snapshot()
    finally
        Cecelia.set_peer_live_tasks!(nothing)
    end
    @test isempty(Cecelia._peer_live_runs_of(_AL_FN, "any"))   # none installed
    # The runner's reader of the backend: reaching it (or not) is the only way it may fail — a refused
    # connection reads as "no peer work" above; a method error would silently do the same forever.
    err = try; Cecelia._backend_live_tasks(); nothing; catch e; e; end
    @test !(err isa MethodError || err isa UndefVarError)
end
