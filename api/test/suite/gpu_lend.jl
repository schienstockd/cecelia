# Lending the GPU (`api/src/gpu_lend.jl`): a movie render broadcasts `gpu:lend`, open viewers free their
# renderer and ack, and `gpu:return` goes out once the LAST lease ends.

@testset "API: gpu lend — viewers ack, return only after the last lease" begin
    cap = Channel{String}(64); key = gensym("test-gpulend")
    lock(_ws_clients_lock) do; _ws_clients[key] = cap; end
    try
        @test _post(api_viewer_gpu_lend_ack, Dict("released"=>true))[1] == 400        # leaseId required
        @test JSON3.read(_post(api_viewer_gpu_lend_ack, Dict("leaseId"=>"stray"))[2]).ok == false
        @test JSON3.read(api_viewer_gpu_lend_get()[2]).lent == false

        # Two "viewers": one frees its GPU, one held none (already lent).
        viewer = @async begin
            f = JSON3.read(take!(cap))
            @test f.type == "gpu:lend" && f.label == "a.mp4"
            _post(api_viewer_gpu_lend_ack, Dict("leaseId"=>String(f.leaseId), "released"=>true))
            _post(api_viewer_gpu_lend_ack, Dict("leaseId"=>String(f.leaseId), "released"=>false))
        end
        logs = String[]
        inner_state = nothing
        r = with_gpu_lent("a.mp4"; on_log = l -> push!(logs, l), wait_s = 5.0, quiet_s = 0.2) do
            wait(viewer)
            # A nested lease (a second render) — no return while the outer one still holds.
            with_gpu_lent("b.mp4"; wait_s = 0.05, quiet_s = 0.01) do
                take!(cap)                                         # b's gpu:lend
                nothing
            end
            inner_state = JSON3.read(api_viewer_gpu_lend_get()[2])
            :rendered
        end
        @test r == :rendered
        @test inner_state.lent == true && inner_state.label == "a.mp4"
        @test any(l -> occursin("1 viewer window freed its GPU memory", l), logs)
        @test JSON3.read(take!(cap)).type == "gpu:return"          # exactly one, after the outer lease
        @test !isready(cap)
        @test JSON3.read(api_viewer_gpu_lend_get()[2]).lent == false
        @test isempty(_GPU_LEND_ACKS)

        # A render that fails still returns the GPU.
        @test_throws ErrorException with_gpu_lent("c.mp4"; wait_s = 0.05) do; error("boom"); end
        take!(cap)                                                 # c's gpu:lend
        @test JSON3.read(take!(cap)).type == "gpu:return"
        # No viewer answers: nothing logged, the render still runs.
        logs2 = String[]
        @test with_gpu_lent(() -> 1, "d.mp4"; on_log = l -> push!(logs2, l), wait_s = 0.05) == 1
        @test isempty(logs2)
    finally
        lock(_ws_clients_lock) do; delete!(_ws_clients, key); end
    end
end
