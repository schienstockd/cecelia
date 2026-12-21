# Clipped cells at measure time (app/src/qc/clipped_cells.jl): the ceiling comes from the import probe
# (`meta.saturation`, flagged channels only, the `default` store only), the counts from the table's
# `clipped_voxels_<c>` obs columns (written by `measure_utils`, tested in test_measure_clipped_cells.py),
# and one `info` finding per channel names the channel.

@testset "clipped cells — ceilings from the import probe" begin
    meta = Dict{String,Any}("saturation" => Dict{String,Any}("channels" => Any[
        Dict{String,Any}("index" => 0, "saturated" => false, "topValue" => 900),
        Dict{String,Any}("index" => 1, "saturated" => true,  "topValue" => 4095),
        Dict{String,Any}("index" => 2, "saturated" => true)]))          # no topValue → no ceiling
    @test Cecelia.clip_ceilings(meta) == Dict(1 => 4095)
    @test isempty(Cecelia.clip_ceilings(Dict{String,Any}()))          # never probed

    raw = Dict{String,Any}("meta" => meta, "filepath" => Dict{String,Any}(
        "default" => "ccidImage.ome.zarr", "denoised" => "ccidImage_denoised.ome.zarr",
        "_active" => "default"))
    @test Cecelia.measure_clip_ceilings(raw, "ccidImage.ome.zarr") == Dict(1 => 4095)
    # a derived store has other values: the probe's ceiling would count the wrong voxels
    @test isempty(Cecelia.measure_clip_ceilings(raw, "ccidImage_denoised.ome.zarr"))
    @test Cecelia.clip_check_applies(raw, "ccidImage.ome.zarr")
    @test !Cecelia.clip_check_applies(raw, "ccidImage_denoised.ome.zarr")
    unprobed = Dict{String,Any}("filepath" => raw["filepath"])
    @test !Cecelia.clip_check_applies(unprobed, "ccidImage.ome.zarr")
end

@testset "clipped cells — findings by channel name, info only" begin
    fs, m = Cecelia.clipped_cells_qc(Dict(1 => 17, 2 => 0), 2400, ["DAPI", "CD8", "SHG"])
    @test length(fs) == 1                                   # a channel with none clipped: no finding
    f = only(fs)
    @test f["level"] == "info" && f["code"] == "measure.cells_clipped"
    @test f["short"] == "17 of 2400 cells have clipped intensity in CD8"
    @test occursin("CD8", f["long"])
    @test f["detail"]["channel"] == 1 && f["detail"]["column"] == "clipped_voxels_1"
    @test m["maxClippedCellFrac"] ≈ round(17 / 2400, digits = 4)

    # unnamed channel → "Channel <n>" (1-based, as the GUI numbers them)
    fs2, _ = Cecelia.clipped_cells_qc(Dict(0 => 3), 10, String[])
    @test only(fs2)["short"] == "3 of 10 cells have clipped intensity in Channel 1"
    # however many cells clip, never `warn` (no calibrated level: qc/clipped_cells.jl)
    fs3, m3 = Cecelia.clipped_cells_qc(Dict(0 => 10), 10, ["A"])
    @test only(fs3)["level"] == "info" && m3["maxClippedCellFrac"] == 1.0
    # nothing checked → no findings, no metric (absent, not 0)
    fs4, m4 = Cecelia.clipped_cells_qc(Dict{Int,Int}(), 10, ["A"])
    @test isempty(fs4) && isempty(m4)
    # checked (default store, probe ran) but no channel flagged → 0, so the cohort sees every image
    fs5, m5 = Cecelia.clipped_cells_qc(Dict{Int,Int}(), 10, ["A"]; checked = true)
    @test isempty(fs5) && m5["maxClippedCellFrac"] == 0.0
end

@testset "clipped cells — counted from the table's obs columns" begin
    fx = fixture_for(:cells, :real)
    if fx === nothing
        @test_skip "count_clipped_cells (no real cells fixture)"
    else
        props = joinpath(mktempdir(), "B.h5ad"); cp(fixture_table(fx), props)
        @test isempty(Cecelia.count_clipped_cells(label_props(props)))    # not checked
        labs = (label_props(props) |> select_cols(["label"]) |> as_df).label
        n = length(labs)
        # first three cells clipped in channel 2 (one by 7 voxels), none in channel 0
        c2 = [i <= 3 ? (i == 1 ? 7.0 : 1.0) : 0.0 for i in 1:n]
        label_props(props) |> add_obs(DataFrame("label" => labs, "clipped_voxels_2" => c2,
                                                "clipped_voxels_0" => zeros(n))) |> save!
        @test Cecelia.count_clipped_cells(label_props(props)) == Dict(2 => 3, 0 => 0)
    end
end
