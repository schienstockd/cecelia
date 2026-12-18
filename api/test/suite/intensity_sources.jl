# RESULT-REVIEW: result-6475dd23
# `intensitySources` on the image payload (`_intensity_sources`, api/src/routes/helpers.jl): which
# version to measure intensities from when the image holds denoised pixels. `cleanupImages.denoise`
# declares `"intensityCalibrated": false`; the taint follows the lineage, and a source counts only as
# the denoise step's own input, untainted and not rewritten since.

function _with_intensity_image(f, runs)
    conf = cecelia_conf()
    dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        proj = create_project!(name = "api-intensity-sources")
        img  = add_image!(add_set!(proj; name = "s"); name = "a")
        img.filepath = Dict("default" => "ccidImage.ome.zarr",
                            "driftCorrected" => "ccidDriftCorrected.ome.zarr",
                            "denoised" => "ccidDenoised.ome.zarr")
        save!(img)
        for (fun, vn, status, params, at) in runs
            append_run_log!(img, fun, vn, status, params; at)
        end
        f(_image_payload(img).intensitySources)
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

const _DRIFT   = "cleanupImages.driftCorrect"
const _DENOISE = "cleanupImages.denoise"

@testset "API: a denoised version names the frames it was made from" begin
    _with_intensity_image([
        (_DRIFT,   "default",        "done",   nothing,              "2026-08-05T10:00:00"),
        (_DENOISE, "driftCorrected", "done",   Dict("model" => "m"), "2026-08-06T10:00:00"),
        # a failed denoise wrote nothing and must not re-point anything
        (_DENOISE, "default",        "failed", Dict("model" => "m"), "2026-08-07T10:00:00"),
    ]) do src
        @test src == Dict("denoised" => "driftCorrected")
    end
end

@testset "API: drift correction AFTER denoising still holds denoised pixels, with no aligned source" begin
    # `default → denoise → denoised → driftCorrect → driftCorrected`: `driftCorrected` is denoised too,
    # and `default` is not drift-corrected, so it does not line up with labels made on either.
    _with_intensity_image([
        (_DENOISE, "default",  "done", Dict("model" => "m"), "2026-08-05T10:00:00"),
        (_DRIFT,   "denoised", "done", nothing,              "2026-08-06T10:00:00"),
    ]) do src
        @test get(src, "driftCorrected", nothing) == ""   # tainted, nothing to measure from instead
        @test get(src, "denoised", nothing) == "default"  # the denoise step's own input still lines up
    end
end

@testset "API: a source rewritten after the denoise run no longer counts" begin
    # re-running drift correction re-registers `driftCorrected`; labels made on `denoised` sit on the
    # old registration, so the rewritten frames are not what the denoised version was made from.
    _with_intensity_image([
        (_DRIFT,   "default",        "done", nothing,              "2026-08-05T10:00:00"),
        (_DENOISE, "driftCorrected", "done", Dict("model" => "m"), "2026-08-06T10:00:00"),
        (_DRIFT,   "default",        "done", nothing,              "2026-08-07T10:00:00"),
    ]) do src
        @test get(src, "denoised", nothing) == ""
    end
    # …and a re-run over itself (`driftCorrect(driftCorrected)`), which records no `replaces` when
    # previous versions are kept, so only when it ran can tell
    _with_intensity_image([
        (_DRIFT,   "default",        "done", nothing,              "2026-08-05T10:00:00"),
        (_DENOISE, "driftCorrected", "done", Dict("model" => "m"), "2026-08-06T10:00:00"),
        (_DRIFT,   "driftCorrected", "done", nothing,              "2026-08-07T10:00:00"),
    ]) do src
        @test get(src, "denoised", nothing) == ""
    end
end

@testset "API: drift correction re-run on its own output stales the denoised version's source" begin
    # `driftCorrect(driftCorrected)` writes `driftCorrected` over its own input: no version edge (a
    # self-edge), so only the run log's recorded `inputs`/`replaces` (`stale_outputs_for`) can tell.
    conf = cecelia_conf()
    dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        img = add_image!(add_set!(create_project!(name = "api-intensity-restale"); name = "s"); name = "a")
        img.filepath = Dict("default" => "ccidImage.ome.zarr",
                            "driftCorrected" => "ccidDriftCorrected.ome.zarr",
                            "denoised" => "ccidDenoised.ome.zarr")
        save!(img)
        n = Ref(0)
        function run!(fn, p)
            tid = "is$(n[] += 1)"
            pv = Cecelia.run_provenance(fn, img, p)
            Cecelia.open_run_log!(img, fn, string(get(p, "valueName", "")), p; task_id = tid,
                                  inputs = pv.inputs, replaces = pv.replaces)
            Cecelia.close_run_log!(img, tid, "done")
            sleep(1.1)   # `at` has one-second resolution; keep the runs in order
        end
        run!(_DRIFT,   Dict{String,Any}("valueName" => "default"))
        run!(_DENOISE, Dict{String,Any}("valueName" => "driftCorrected", "model" => "m"))
        @test _image_payload(img).intensitySources == Dict("denoised" => "driftCorrected")
        run!(_DRIFT,   Dict{String,Any}("valueName" => "driftCorrected"))
        @test _image_payload(img).intensitySources == Dict("denoised" => "")
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end
