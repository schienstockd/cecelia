# RESULT-REVIEW: result-48f34a9d
# Turning angles are missing after a missing frame since track measures of 0.2.15 (#3199). The HMM only reads that
# column, so whether its text may say so depends on the track-measures run, not on the HMM's own version.
@testset "Methods report: HMM states on tracks measured by an older release" begin
    fn = "behaviour.hmm_states"
    hmm = merge(Cecelia._spec_field_by_key(Cecelia._fn_specs(fn), "default"), Dict{String,Any}("pops" => ["B/qc/_tracked"]))
    e(id, f, v, p, t) = Dict{String,Any}("taskId" => id, "fun" => f, "status" => "done", "at" => "2026-12-26T12:0$t:00",
                                         "params" => p, "ceceliaVersion" => v)
    tracks(id, v, t; on = "B", f = "tracking.track_measures") = e(id, f, v, Dict{String,Any}("valueName" => on), t)
    function gaps(runs...)
        proj = create_project!(name = "methods-hmm-$(rand(1000:9999))")
        s = add_set!(proj; name = "s")
        img = add_image!(s; name = "img")
        write(Cecelia.run_log_path(img._dir), JSON3.write([runs..., e("h", fn, "0.2.16", hmm, 9)]))
        m = methods_report(proj; set_uid = s.uid)["markdown"]
        rm(proj.root; recursive = true)
        @test occursin("missing at the start of a track", m)
        occursin("turning angle also after a missing frame", m)
    end
    @test !gaps(tracks("t", "0.2.14", 1))
    @test gaps(tracks("t", "0.2.15", 1))
    @test gaps(tracks("t", "0.2.14", 1), tracks("u", "0.2.15", 2; f = "tracking.bayesian_track_measures"))   # measured again
    @test !gaps(tracks("t", "0.2.14", 1), tracks("u", "0.2.15", 2; on = "C"))      # another segmentation's tracks
    @test !gaps()                                                                 # no such run on record
end
