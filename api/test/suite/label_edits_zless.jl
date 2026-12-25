# RESULT-REVIEW: result-1b6a4062
#
# A mask with timepoints and no z axis (`segment.ridges` with *Per z-plane* off) drawn over a z-stack:
# the mask is the same on every image plane, so an edit on it shows on every plane too.

@testset "API: edits show on every image plane of a mask without a z axis" begin
    root = mktempdir()
    zp = joinpath(root, "labels", "R.zarr"); mkpath(zp)
    base = zeros(UInt32, 12, 10, 6)                  # x, y, t
    base[3:6, 3:6, 2] .= 7
    g = zgroup(Zarr.DirectoryStore(zp); attrs = Dict("multiscales" => [Dict(
        "axes" => [Dict("name" => a) for a in ("t", "y", "x")], "datasets" => [Dict("path" => "0")])]))
    a = zcreate(UInt32, g, "0", size(base)...; chunks = (8, 8, 1))
    a[:, :, :] = base

    Cecelia.start_label_edits!(root, "R", zp; max_id = 7)
    Cecelia.append_label_edit!(root, "R", Cecelia.load_label_edits(root, "R"); kind = "delete", t = 1, cell = 0,
        planes = [0 => [Cecelia.LabelEditRun(2, y, 4, 7, 0) for y in 2:5]])
    for z in (0, 1, 5), (x, y) in ((nothing, nothing), (3:3, 4:4))
        vol = read_slab(zp, 1, 0; z, x, y)[1]
        @test any(==(7), vol)                          # stored, whatever plane is asked for
        @test all(==(0), overlay_label_edits(vol, zp, "R", 0, 1; z, x, y))
    end
end
