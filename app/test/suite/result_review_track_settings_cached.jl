# RESULT-REVIEW: result-6e47fc15
# "As last time" means the run that made the measures. With *Force recompute* off, *Track measures* leaves them as they
# are when they were made with the settings it is given, and measures again when they were not (#3495); before that it
# left them whatever it was given, and the run log of such a run still names settings nothing was measured with.
@testset "track settings of a run that measured nothing are not the last ones" begin
    mktempdir() do dir
        c = _tracked_project(dir)                           # measured in 2D, no window
        made = Dict{String,Any}("dims" => "2D", "windowMinutes" => 0.0)
        asked = Dict{String,Any}("valueName" => "A", "dims" => "3D", "windowMinutes" => 5.0, "forceRecompute" => false)
        last_() = last_track_measure_settings(c.load(), "A")
        stamps() = Cecelia.file_stamp.((c.h5, c.tracks))
        # a log from before such runs were marked: the measures' own QC tells
        append_run_log!(c.img, "tracking.track_measures", "A", "done", asked)
        @test last_() == made
        # deleting a track set rebuilds with the same
        rebuild = Cecelia._track_measures_rebuild_params(c.load(), "A")
        @test (rebuild["dims"], rebuild["windowMinutes"]) == ("2D", 0.0)
        # the settings the measures have: nothing is measured, and the last ones stay
        was = stamps()
        c.ok(c.run!("tracking.track_measures", merge(asked, made)))
        @test stamps() == was && last_() == made
        # other settings: measured again, so they are the last ones, also after a run that then finds nothing to do
        c.ok(c.run!("tracking.track_measures", asked))
        @test stamps() != was
        @test last_() == Dict("dims" => "3D", "windowMinutes" => 5.0)
        was = stamps()
        c.ok(c.run!("tracking.track_measures", asked))
        @test stamps() == was && last_() == Dict("dims" => "3D", "windowMinutes" => 5.0)
    end
end
