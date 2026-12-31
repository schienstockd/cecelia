# ── CopyImage keeps the OME-XML ───────────────────────────────────────
# An import's `filepath` names the series (`ccidImage.ome.zarr/0`); its OME-XML sits one level up, at
# the store root, and tasks on a copy (segmentation) fail without it. Run on real bioformats2raw
# stores, zarr v2 and v3.
@testset "CopyImage carries the OME-XML of a bioformats2raw image" begin
    # one testset for both: a `@testset for` reseeds the RNG per iteration, so uids would repeat
    for fx in filter(f -> Symbol("image-store") in f.properties && :real in f.properties, registered_fixtures())
        store = joinpath(fx.image_dir, "ccidImage.ome.zarr")
        if !have_fixture(store)
            @test_skip "image-store fixture missing"
            continue
        end
        proj = create_project!(name = "copy-ome-$(fx.uid)")
        s    = add_set!(proj; name = "s")
        img  = add_image!(s; name = "src")
        zero = dirname(Cecelia.img_zero_dir(img))
        mkpath(Cecelia.img_zero_dir(img))
        cp(store, joinpath(Cecelia.img_zero_dir(img), "ccidImage.ome.zarr"))
        commit_state!(img) do raw
            Cecelia.versioned_set_field!(raw, "filepath", joinpath("ccidImage.ome.zarr", "0"), "default")
        end
        copy_of(im) = String(Cecelia._run_task(Cecelia.CopyImage(), im, Dict{String,Any}("toSetUid" => s.uid);
                                               on_log = _ -> nothing)["newImageUid"])
        want = read(joinpath(store, "OME", "METADATA.ome.xml"), String)

        uid1 = copy_of(img)
        out  = joinpath(zero, uid1, "ccidImage.ome.zarr")
        @test Cecelia._ome_xml_file(out) == joinpath(out, "OME", "METADATA.ome.xml")
        @test isfile(joinpath(out, "OME", "METADATA.ome.xml")) && read(joinpath(out, "OME", "METADATA.ome.xml"), String) == want
        @test Cecelia.read_ome_metadata(out) == Cecelia.read_ome_metadata(joinpath(store, "0"))

        # a copy of the copy (a flat store, the XML inside it) keeps it too
        uid2 = copy_of(Cecelia._load_image(joinpath(dirname(img._dir), uid1)))
        xml2 = joinpath(zero, uid2, "ccidImage.ome.zarr", "OME", "METADATA.ome.xml")
        @test isfile(xml2) && read(xml2, String) == want
    end
end

@testset "CopyImage: a store without OME-XML gets none" begin
    mktempdir() do d
        src, dst = mkpath(joinpath(d, "a", "bare")), mkpath(joinpath(d, "b", "dst"))
        @test isnothing(Cecelia._copy_ome_xml(src, dst))
        @test isempty(readdir(dst))
    end
end
