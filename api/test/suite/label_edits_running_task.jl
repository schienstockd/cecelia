# RESULT-REVIEW: result-4e274cda
#
# A segmentation re-run logs the image version it reads as `valueName` and the mask it replaces as
# `outputValueName`. An edit drawn on that mask meanwhile would be saved against the mask being replaced.

@testset "API: no edit on a mask a running task is replacing" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp = mktempdir(); dirs["projects"] = tmp
    try
        pu, iu = "LBBUSY", "imgAAA"
        root = joinpath(tmp, pu, "1", iu)
        for vn in ("A", "default")
            p = joinpath(root, "labels", "$vn.zarr"); mkpath(p)
            g = zgroup(Zarr.DirectoryStore(p); attrs = Dict("multiscales" => [Dict(
                "axes" => [Dict("name" => a) for a in ("t", "z", "y", "x")], "datasets" => [Dict("path" => "0")])]))
            a = zcreate(UInt32, g, "0", 20, 16, 1, 1; chunks = (16, 16, 1, 1))
            a[:, :, :, :] = zeros(UInt32, 20, 16, 1, 1)
        end
        write_json_atomic(joinpath(root, "ccid.json"), Dict("uid" => iu, "class" => "CciaImage", "name" => "still",
            "labels" => Dict("A" => ["A.zarr"], "default" => ["default.zarr"]),
            "label_props" => Dict("A" => "A.h5ad", "default" => "default.h5ad")))
        draw(vn) = _post(api_label_edits_post, Dict("projectUid" => pu, "imageUid" => iu, "valueName" => vn,
            "action" => "draw", "seq" => 0, "t" => 0, "z" => 0, "points" => [[2, 2], [8, 2], [8, 8], [2, 8]]))
        img = Cecelia.init_object(pu, iu)
        for fn in ("segment.cellpose", "segment.cellposeMeasure", "segment.ridges")
            Cecelia.open_run_log!(img, fn, "default", Dict{String,Any}("valueName" => "default",
                "outputValueName" => "A"); task_id = fn)
            st, b = draw("A")
            @test st == 422 && occursin("Wait for it", JSON3.read(b).error)
            @test_throws "currently running" Cecelia.rename_value_name!(img, "A", "A2")
            Cecelia.close_run_log!(img, fn, "done")
        end
        # a re-measure of A names it as its output only
        Cecelia.open_run_log!(img, "segment.measureLabels", "", Dict{String,Any}("outputValueName" => "A"); task_id = "m")
        @test_throws "currently running" Cecelia.rename_value_name!(img, "A", "A2")
        Cecelia.close_run_log!(img, "m", "done")
        # that run only READ the image version `default`; a mask of the same name is nobody's
        Cecelia.open_run_log!(img, "segment.cellpose", "default", Dict{String,Any}("valueName" => "default",
            "outputValueName" => "A"); task_id = "again")
        @test draw("default")[1] == 200
        Cecelia.close_run_log!(img, "again", "done")
        @test draw("A")[1] == 200
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end
