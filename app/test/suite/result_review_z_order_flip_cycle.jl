# RESULT-REVIEW: result-743e286a
# Legacy Z flip → denoise of it → Z flip of the denoised version written over the flip's store. The
# flip's store is now flipped twice (acquisition order), the denoised version once (reversed). Neither
# may come back the wrong way round; "unknown" (`nothing`, no ramp inherited) is allowed.

@testset "Z order: a flip of a version made from a legacy flip, written over the flip, is never backwards" begin
    mktempdir() do dir
        flip(axis, input) = Dict{String,Any}("fun" => "editImages.flip", "valueName" => input, "status" => "done",
                                             "params" => Dict{String,Any}("axis" => axis), "at" => "2026-10-01T00:00:00")
        raw = Dict{String,Any}("meta" => Dict{String,Any}())
        versioned_filepath_write!(raw, "default", "img.ome.zarr"; as_new_version = false)
        versioned_filepath_write!(raw, "flipped", "ccidFlipped.ome.zarr"; as_new_version = false)   # legacy Z flip
        versioned_filepath_write!(raw, "denoised", "den.ome.zarr"; as_new_version = false, from = "ccidFlipped.ome.zarr")
        versioned_filepath_write!(raw, "flipped", "ccidFlipped.ome.zarr"; as_new_version = false,
                                  from = "den.ome.zarr", z_flip = true)
        write(joinpath(dir, "runlog.json"), Cecelia.JSON3.write([flip("Z", "default"), flip("Z", "denoised")]))
        @test Cecelia.store_z_reversed(dir, raw["meta"], "ccidFlipped.ome.zarr", "flipped") !== true   # truth: false
        @test Cecelia.store_z_reversed(dir, raw["meta"], "den.ome.zarr", "denoised") !== false        # truth: true
    end
end
