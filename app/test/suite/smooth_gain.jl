# Smoothing's brightness factor at measure time (app/src/tasks/segment/smooth_gain.jl), end to end on the label-import
# fixture project (label_import.jl): smooth → measure divides the recorded factor out; an image smoothed
# before the factor was recorded can't be corrected, and measuring it says so.

# Takes the factor off a store, as a version before 0.2.16 left it.
function _forget_gain!(store)
    base = Cecelia.series_base(store)
    meta = first(f for f in joinpath.(base, (".zattrs", "zarr.json")) if isfile(f))
    doc = JSON3.read(read(meta, String), Dict{String,Any})
    foreach(k -> delete!(get(doc, "attributes", doc)["cecelia"], k), ("intensityGain", "intensityGainUnknown"))
    write(meta, JSON3.write(doc))
end

@testset "smoothing's factor — divided out when measured, a warning when unknown" begin
    mktempdir() do dir
        img, paths = _label_import_project(dir)
        logs = String[]
        run!(task, params) = Cecelia._run_task(task, img, Dict{String,Any}(params...); on_log = l -> push!(logs, l)) !==
                             nothing || error(join(logs, "\n"))
        run!(Cecelia.ImportLabels(), ("labelsPath" => paths.basePath, "outputValueName" => "B"))
        smooth = Dict{String,Any}("valueName" => "default", "restoreDynamicRange" => true, "temporalFrames" => 1)
        run!(Cecelia.Smooth(), smooth)
        append_run_log!(img, "cleanupImages.smooth", "default", "done", smooth)

        function measure(vn)
            run!(Cecelia.MeasureLabels(), ("outputValueName" => "B", "intensityValueName" => vn))
            df = label_props(joinpath(img._dir, "labelProps", "B.h5ad")) |> select_cols(["mean_intensity_0"]) |> as_df
            codes = [f["code"] for f in read_qc(img, "segment.measureLabels", "B")["findings"]]
            sum(df.mean_intensity_0) / nrow(df), "measure.smooth_gain_unknown" in codes
        end
        gain = read_qc(img, "cleanupImages.smooth", "smoothed")["smoothing"]["gain"]
        @test gain > 1.2                                   # else dividing by it would show nothing
        plain, warned = measure("default")
        @test !warned
        # flat noise: averaging neighbours keeps its mean
        smoothed, warned = measure("smoothed")
        @test isapprox(smoothed, plain; rtol = 0.03) && !warned

        # as an earlier version left it: the pixels scaled, no factor on the store
        _forget_gain!(joinpath(dir, "0", img.uid, "ccidSmoothed.ome.zarr"))
        old, warned = measure("smoothed")
        @test isapprox(old, plain * gain; rtol = 0.03) && warned
        @test !last(measure("default"))                    # the unsmoothed image has nothing to divide out

        # smoothing that did not brighten needs no factor
        append_run_log!(img, "cleanupImages.smooth", "default", "done", merge(smooth, Dict{String,Any}("restoreDynamicRange" => false)))
        @test !last(measure("smoothed"))
    end
end
