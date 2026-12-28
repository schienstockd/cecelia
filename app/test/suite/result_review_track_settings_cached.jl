# RESULT-REVIEW: result-6e47fc15
# *Track measures* with *Force recompute* off leaves measures that are there as they are, whatever settings it was given.
# "As last time" then still means the run that made them.
@testset "track settings of a run that measured nothing are not the last ones" begin
    mktempdir() do dir
        c = _tracked_project(dir)                           # measured in 2D, no window
        made = Dict{String,Any}("dims" => "2D", "windowMinutes" => 0.0)
        asked = Dict{String,Any}("valueName" => "A", "dims" => "3D", "windowMinutes" => 5.0, "forceRecompute" => false)
        stamps = Cecelia.file_stamp.((c.h5, c.tracks))
        c.ok(c.run!("tracking.track_measures", asked))
        @test Cecelia.file_stamp.((c.h5, c.tracks)) == stamps
        @test last_track_measure_settings(c.load(), "A") == made
        # a log from before such runs were marked: the measures' own QC tells
        append_run_log!(c.img, "tracking.track_measures", "A", "done", asked)
        @test last_track_measure_settings(c.load(), "A") == made
        # deleting a track set rebuilds with the same
        rebuild = Cecelia._track_measures_rebuild_params(c.load(), "A")
        @test (rebuild["dims"], rebuild["windowMinutes"]) == ("2D", 0.0)
        # the same run made to measure counts
        c.ok(c.run!("tracking.track_measures", merge(asked, Dict{String,Any}("forceRecompute" => true))))
        @test last_track_measure_settings(c.load(), "A") == Dict("dims" => "3D", "windowMinutes" => 5.0)
    end
end
