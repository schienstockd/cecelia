# RESULT-REVIEW: result-cd750623
# An image smoothed before its brightness factor was recorded, then smoothed again or registered with another
# cycle: the first factor stays in the pixels, so measuring the new image must warn. Uses
# `_label_import_project` (label_import.jl) and `_forget_gain!` (smooth_gain.jl), included before this file.

@testset "an unrecorded smoothing factor still warns after a second smoothing or a registration" begin
    mktempdir() do dir
        _, paths = _label_import_project(dir)
        proj = create_project!(name = "old-gain-$(rand(1000:9999))")
        try
            s = add_set!(proj; name = "s")
            logs = String[]
            unknown(img, vn, store) = !isempty(Cecelia.smooth_gain_findings(img, vn, joinpath(img_zero_dir(img), store)))
            function image(name)
                img = add_image!(s; name)
                mkpath(img_zero_dir(img))
                cp(paths.imPath, joinpath(img_zero_dir(img), "ccidImage.ome.zarr"))
                commit_state!(img) do raw
                    Cecelia.versioned_set_field!(raw, "filepath", "ccidImage.ome.zarr", "default")
                    Cecelia.versioned_set_field!(raw, "imChannelNames", ["A", "B"], "default")
                end
                Cecelia._load_image(img._dir)
            end
            function smooth!(img, vn)
                p = Dict{String,Any}("valueName" => vn, "restoreDynamicRange" => true, "temporalFrames" => 1)
                Cecelia._run_task(Cecelia.Smooth(), img, p; on_log = l -> push!(logs, l)) === nothing && error(join(logs, "\n"))
                append_run_log!(img, "cleanupImages.smooth", vn, "done", p)
            end
            out = "ccidSmoothed.ome.zarr"

            old, new = image("old"), image("new")
            smooth!(old, "default"); smooth!(new, "default")
            _forget_gain!(joinpath(img_zero_dir(old), out))
            @test unknown(old, "smoothed", out) && !unknown(new, "smoothed", out)
            smooth!(old, "smoothed"); smooth!(new, "smoothed")
            @test unknown(old, "smoothed", out)
            @test !unknown(new, "smoothed", out)           # both its factors are recorded

            # cycles copied from the smoothed version of each: one from before the record, one from after
            function cycle(src, forget)
                c = image("cycle")
                d = joinpath(img_zero_dir(c), "ccidImage.ome.zarr")
                rm(d; recursive = true); cp(joinpath(img_zero_dir(src), out), d)
                forget && _forget_gain!(d)
                commit_state!(c) do raw
                    raw["meta"] = Dict{String,Any}("SizeC" => 2, "copy_source_uid" => src.uid, "copy_source_value_name" => "smoothed")
                end
                Cecelia._load_image(c._dir)
            end
            function registered(imgs...)
                p = Dict{String,Any}("regChannel" => "A", "ignoreSpacing" => false)     # the rescale it does is 3D only
                r = Cecelia._run_task(Cecelia.Register(), CciaImage[imgs...], p;
                                      on_log = l -> push!(logs, l))
                r === nothing && error(join(logs, "\n"))
                Cecelia._load_image(Cecelia.obj_meta_dir(proj.root, r["newImageUid"]))
            end
            @test unknown(registered(cycle(new, false), cycle(old, true)), "default", "ccidRegistered.ome.zarr")
            @test !unknown(registered(cycle(new, false), cycle(new, false)), "default", "ccidRegistered.ome.zarr")
        finally
            rm(proj.root; recursive = true)
        end
    end
end
