# Clipped cells end to end: the label-import fixture project (label_import.jl) → a recorded clipping
# ceiling for channel 1 → `segment.measureLabels` → obs `clipped_voxels_1` + `measure.cells_clipped`.
# The fixture's voxels are 100–999, so a ceiling of 100 puts every voxel of every cell at it: each
# cell's count is its area, and all 12 cells are clipped — known from the construction.

@testset "clipped cells — measureLabels counts and banks them" begin
    mktempdir() do dir
        img, paths = _label_import_project(dir)
        logs = String[]
        @test Cecelia._run_task(Cecelia.ImportLabels(), img,
            Dict{String,Any}("labelsPath" => paths.basePath, "outputValueName" => "clp");
            on_log = l -> push!(logs, l)) !== nothing || error(join(logs, "\n"))
        commit_state!(img) do raw
            raw["meta"] = Dict{String,Any}("saturation" => Dict{String,Any}("channels" => Any[
                Dict{String,Any}("index" => 0, "saturated" => false, "topValue" => 999),
                Dict{String,Any}("index" => 1, "saturated" => true,  "topValue" => 100)]))
        end
        measure(vn) = Cecelia._run_task(Cecelia.MeasureLabels(), img, Dict{String,Any}(
            "outputValueName" => "clp", "intensityValueName" => vn); on_log = l -> push!(logs, l))
        @test measure("default") !== nothing || error(join(logs, "\n"))

        props = joinpath(img._dir, "labelProps", "clp.h5ad")
        lp = label_props(props)
        obs = col_names(lp; data_type = :obs)
        @test "clipped_voxels_1" in obs && !("clipped_voxels_0" in obs)   # flagged channel only
        df = lp |> select_cols(["area", "clipped_voxels_1"]) |> as_df
        @test df.clipped_voxels_1 == df.area                               # every voxel at the ceiling

        qc = read_qc(img, "segment.measureLabels", "clp")
        f = only(x for x in qc["findings"] if x["code"] == "measure.cells_clipped")
        @test f["level"] == "info" && f["detail"]["nCellsClipped"] == 12
        @test startswith(f["short"], "12 of 12 cells have clipped intensity in ")
        @test qc["metrics"]["maxClippedCellFrac"] == 1.0
    end
end
