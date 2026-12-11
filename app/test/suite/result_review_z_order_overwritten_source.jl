# RESULT-REVIEW: result-61033f5a
# A version made from an unrecorded (legacy) X flip must not take the Z order of a flip written over that
# store later: the denoised version's planes are in acquisition order, so it must never read reversed.
# The answer may be "unknown" (`nothing`, no ramp inherited) — never the wrong way round.

@testset "Z order: a version made from a legacy flip does not follow a later flip over its source" begin
    mktempdir() do dir
        flip(axis, input) = Dict{String,Any}("fun" => "editImages.flip", "valueName" => input, "status" => "done",
                                             "params" => Dict{String,Any}("axis" => axis), "at" => "2026-10-01T00:00:00")
        raw = Dict{String,Any}("meta" => Dict{String,Any}())
        versioned_filepath_write!(raw, "default", "img.ome.zarr"; as_new_version = false)
        versioned_filepath_write!(raw, "flipped", "ccidFlipped.ome.zarr"; as_new_version = false)   # legacy X flip
        versioned_filepath_write!(raw, "denoised", "den.ome.zarr"; as_new_version = false, from = "ccidFlipped.ome.zarr")
        # a recorded Z flip of `default`, written over the same store
        versioned_filepath_write!(raw, "flipped", "ccidFlipped.ome.zarr"; as_new_version = false,
                                  from = "img.ome.zarr", z_flip = true)
        write(joinpath(dir, "runlog.json"), Cecelia.JSON3.write([flip("X", "default"), flip("Z", "default")]))
        @test Cecelia.store_z_flipped(raw["meta"], "ccidFlipped.ome.zarr")          # the new store: recorded
        @test Cecelia.store_z_reversed(dir, raw["meta"], "den.ome.zarr", "denoised") !== true
    end
end
