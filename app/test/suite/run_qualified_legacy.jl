# A segmentation spans more than one run when its plotted images' recorded runs differ — and an image
# whose entry recorded no run (legacy) is a run of its own beside a recorded one: the recorded run names
# its members, and the legacy image is not among them.
@testset "a legacy image beside a recorded run is two runs" begin
    run_of = Dict(("b", "B") => "B@b")
    @test Cecelia._multi_run_segmentations([("a", "B"), ("b", "B")], run_of) == Set(["B"])
    @test isempty(Cecelia._multi_run_segmentations([("b", "B")], run_of))
    # legacy images together cannot be told apart: one run
    @test isempty(Cecelia._multi_run_segmentations([("a", "B"), ("c", "B")], Dict()))
    @test Cecelia._multi_run_segmentations([("a", "B"), ("c", "B")],
                                           Dict(("a", "B") => "B@a", ("c", "B") => "B@c")) == Set(["B"])
    # another segmentation's run is not this one's
    @test isempty(Cecelia._multi_run_segmentations([("a", "B"), ("b", "T")], Dict(("b", "T") => "T@b")))
    # a legacy ID's label does not pass the segmentation name off as a run
    @test Cecelia._run_qualified("1", nothing) == "1 (unrecorded run)"
end
