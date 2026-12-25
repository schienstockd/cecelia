# RESULT-REVIEW: result-fd25f868
# A cell at exactly the same place in two consecutive frames has no direction there, so no turning angle and
# no HMM state, for as long as it stands still and one step more. The Methods text must say so: its state
# shares leave those cells out.
@testset "HMM states — a cell that stands still has no state, and the Methods text says so" begin
    # frames 1–13 without a gap; frames 4–8 at one place, so the steps ending at 5–8 have zero length
    x = [0.0, 2.0, 3.0, 5.0, 5.0, 5.0, 5.0, 5.0, 7.0, 8.0, 10.0, 11.0, 13.0]
    y = [0.0, 1.0, 3.0, 3.0, 3.0, 3.0, 3.0, 3.0, 4.0, 6.0, 6.0, 8.0, 8.0]
    tr = Cecelia.Track(1, collect(0.0:12.0), hcat(x, y), 1.0)
    speed, angle = Cecelia.step_speeds(tr), Cecelia.step_turning_angles(tr)
    @test speed[5:8] == zeros(4)
    df = DataFrame("uID" => "X", "value_name" => "A", "track_id" => 1, "t" => 0.0:12.0,
                   "live.cell.speed" => speed, "live.cell.angle" => angle)
    st = hmm_fit_states(df, ["live.cell.speed", "live.cell.angle"]; num_states = 2, time_col = "t")
    @test findall(ismissing, st) == [1, 2, 5, 6, 7, 8, 9]
    for fn in ("behaviour.hmm_states", "behaviour.hmm")
        txt = Cecelia._mr_methods_text(fn, Any[Dict{String,Any}("taskId" => "x", "fun" => fn, "status" => "done",
            "at" => "2026-12-25T12:00:00", "params" => Dict{String,Any}("pops" => ["T/_tracked"]))])
        @test occursin("where a cell didn't move", txt)
    end
end
