# RESULT-REVIEW: result-1bb32e15
# A composition across clustering runs labels an unnamed cluster ID by its run (`_run_qualified`). Two
# different runs must never get the same label: a run re-run on a subset of its images ({a,b,c} → {a,b})
# shares its first image with the earlier one, and a shared label pools two runs' clusters into one box.
@testset "run-qualified cluster labels keep two runs apart" begin
    @test Cecelia._run_qualified("1", "B@a,b,c") != Cecelia._run_qualified("1", "B@a,b")
    @test Cecelia._run_qualified("1", "B@a,b") == "1 (run a, b)"
    @test Cecelia._run_qualified("1", "B@KDIeEm") == "1 (run KDIeEm)"   # MAINT-EXEMPT: a uid string, no fixture read
end
