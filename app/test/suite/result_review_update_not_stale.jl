# RESULT-REVIEW: result-a1f1dafb
# *Update measures* measures the table again, as a later *Measure labels* would: the run that measured it before is
# superseded, not stale. Tracks linked before it are.
@testset "update measures — supersedes the measure before it, stales the tracks" begin
    mktempdir() do dir
        c = _update_project(dir)
        trk = Dict{String,Any}("valueName" => "A")
        Cecelia.open_run_log!(c.load(), "tracking.bayesian_tracking", "A", trk; task_id = "trk",
                              inputs = run_provenance("tracking.bayesian_tracking", c.load(), trk).inputs)
        close_run_log!(c.load(), "trk", "done")
        b = c.at(c.table(), 0, 18.5)
        c.edit!("draw", b, [LabelEditRun(14, 12, 10, 0, b)])
        c.ok(c.update!())
        @test [d["run"]["taskId"] for d in stale_outputs_for(c.load()).stale] == ["trk"]
        proj_row = (; fn = "segment.update_measures", params = Dict{String,Any}("valueName" => "A"), at = "2026", uid = "i",
                      legacy = false, taskId = "u", group_keys = Dict{String,Vector{String}}())
        latest, held, skipped = Cecelia._history_latest([proj_row], Cecelia._history_leaves)
        @test isempty(latest) && occursin("hand edits", only(skipped)[2])       # a chain never replays it
    end
end
