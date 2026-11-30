# RESULT-REVIEW: result-25a855e4
# The viewer and canvas picker show the NEWEST clustering run by default. A run re-run under the same
# name is the newest even while its populations still hold the stamp they were picked on — so the time
# sent with each pop is the run's own `at`, not the pop's stamp.
@testset "cluster_pop_run_at — when the run itself last ran, not when the pop was picked" begin
    td = mktempdir(); lpdir = joinpath(td, "labelProps"); mkpath(lpdir)
    props = joinpath(lpdir, "B.h5ad")
    img = CciaImage(; dir = td); img.label_props = Dict("B" => "B.h5ad", "_active" => "B")
    m = Cecelia.PopulationTree(; pop_type = "clust", value_name = "B")
    add_pop!(m, "T"; filter_measure = "clusters.immune", filter_fun = "in", filter_values = [1])
    add_pop!(m, "qc"; filter_measure = "area", filter_fun = "gt", filter_values = 1)
    m.pops["/T"].run_at = "2026-11-16T10:00:00.000"
    # no clustfeatures entry for the run yet: the pop's own stamp
    @test cluster_pop_run_at(m.pops["/T"], img, "B") == "2026-11-16T10:00:00.000"
    # re-run under the same name: the run's new `at`, though the pop still holds the old one
    Cecelia._write_clust_features!(props, "immune", ["mean_intensity_0"], ["u1"]; at = "2026-11-30T09:00:00.000")
    @test cluster_pop_run_at(m.pops["/T"], img, "B") == "2026-11-30T09:00:00.000"
    @test Cecelia.pop_run_at(m, "/T", img, "B") == "2026-11-30T09:00:00.000"
    @test cluster_pop_run_at(m.pops["/qc"], img, "B") == ""          # not a cluster pop
    m.pops["/T"].run_at = nothing
    @test cluster_pop_run_at(m.pops["/T"], img, "B") == "2026-11-30T09:00:00.000"
end
