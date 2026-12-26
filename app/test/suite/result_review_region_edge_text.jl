# RESULT-REVIEW: result-d0d84b4d
# RESULT-REVIEW: result-50c2d81d
# The Methods sentence of `spatialAnalysis.regionEdge` against what the run did: the outline is joined to the
# image border within max(20 µm, one grid step), a step being a fifteenth of the closing radius
# (region_edge_utils.py `_snap_to_frame`), and a run that holds `fillHoles` as a bool ran as on / off.
@testset "regionEdge Methods text: the border distance at a large radius, and a stored bool" begin
    txt(ps...) = Cecelia._mr_methods_text("spatialAnalysis.regionEdge",
        Any[Dict{String,Any}("taskId" => "x", "fun" => "spatialAnalysis.regionEdge", "status" => "done",
                             "at" => "2026-12-25T12:00:00",
                             "params" => Dict{String,Any}("regionPops" => ["B/CD4"], ps...))])
    step = " or one fifteenth of the closing radius, whichever is more, of it."
    @test occursin(step, txt("closeRadius" => 1000)) && occursin(step, txt("closeRadius" => 305))
    @test all(r -> occursin("within about 20 µm of it", txt("closeRadius" => r)) && !occursin(step, txt("closeRadius" => r)), (5, 75, 300))
    @test txt("fillHoles" => true) == txt("fillHoles" => "on")
    @test txt("fillHoles" => false) == txt("fillHoles" => "off")
end
