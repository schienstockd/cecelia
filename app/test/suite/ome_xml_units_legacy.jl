# ── OME metadata: per-axis spatial units + the legacy root-level OME-XML sidecar ──────────────
# Own file because ome_qc.jl is review-guarded. Synthetic temp stores (no real data): the functions
# under test are pure readers/writers over a bioformats2raw series layout.
@testset "OME metadata: mixed spatial units, legacy sidecar" begin
    # bioformats2raw series layout: multiscales in `<dir>/0/.zattrs`; OME-XML at `<dir>/<xml_rel>`
    function series_store(dir; axes, scale, units, xml_rel = joinpath("OME", "METADATA.ome.xml"))
        base = joinpath(dir, "0"); mkpath(base)
        ax_objs = map(axes) do a
            o = Dict{String,Any}("name" => a, "type" => a in ("x", "y", "z") ? "space" : "time")
            haskey(units, a) && (o["unit"] = units[a])
            o
        end
        zattrs = Dict{String,Any}("multiscales" => [Dict{String,Any}("axes" => ax_objs,
            "datasets" => [Dict{String,Any}("path" => "0", "coordinateTransformations" =>
                [Dict{String,Any}("type" => "scale", "scale" => scale)])])])
        open(io -> JSON3.write(io, zattrs), joinpath(base, ".zattrs"), "w")
        xml = joinpath(dir, xml_rel); mkpath(dirname(xml))
        write(xml, "<OME><Image><Pixels SizeX=\"4\"><Plane/></Pixels></Image></OME>")
        xml
    end
    zattr_units(dir) = Dict(string(a[:name]) => string(get(a, :unit, ""))
        for a in JSON3.read(read(joinpath(dir, "0", ".zattrs"), String))[:multiscales][1][:axes])
    xml_attr(xml, k) = (m = match(Regex(k * "=\"([^\"]*)\""), read(xml, String)); isnothing(m) ? nothing : m[1])

    # A z in a different unit from x/y: the reader states every PhysicalSize* in the ONE shared
    # `PhysicalSizeUnit`, so the sync that writes that unit onto all three axes (a timelapse import,
    # a resync) cannot relabel 2000 nm as 2000 µm in `.zattrs` and the root OME-XML.
    @testset "z in nm beside x/y in µm survives read → sync" begin
        mktempdir() do d
            xml = series_store(d; axes = ["z", "y", "x"], scale = [2000.0, 0.5, 0.5],
                               units = Dict("x" => "micrometer", "y" => "micrometer", "z" => "nanometer"))
            m = read_ome_metadata(joinpath(d, "0"))
            @test m["PhysicalSizeUnit"] == "micrometer"
            @test m["PhysicalSizeZ"] ≈ 2.0                    # 2000 nm = 2 µm, by definition
            @test m["PhysicalSizeX"] == 0.5
            @test !haskey(m, "PhysicalSizeZUnit")
            Cecelia.sync_zarr_calibration!(joinpath(d, "0"), m)
            m2 = read_ome_metadata(joinpath(d, "0"))
            @test m2["PhysicalSizeZ"] ≈ 2.0 && m2["PhysicalSizeUnit"] == "micrometer"
            @test parse(Float64, xml_attr(xml, "PhysicalSizeZ")) ≈ 2.0
            @test xml_attr(xml, "PhysicalSizeZUnit") == "µm"
        end
    end

    # A unit with no known factor can't be converted: it keeps its value, names its own unit, and the
    # sync writes that unit back onto z rather than the shared one.
    @testset "an unconvertible z unit stays on z" begin
        mktempdir() do d
            series_store(d; axes = ["z", "y", "x"], scale = [3.0, 0.5, 0.5],
                         units = Dict("x" => "micrometer", "y" => "micrometer", "z" => "parsec"))
            m = read_ome_metadata(joinpath(d, "0"))
            @test m["PhysicalSizeZ"] == 3.0 && m["PhysicalSizeZUnit"] == "parsec"
            Cecelia.sync_zarr_calibration!(joinpath(d, "0"), m)
            u = zattr_units(d)
            @test u["z"] == "parsec" && u["x"] == "micrometer"
        end
    end

    # A meta carrying a per-axis unit (resampleZ output, a ccid edit) syncs it onto its own axis.
    @testset "a per-axis unit in meta syncs onto its axis" begin
        mktempdir() do d
            xml = series_store(d; axes = ["z", "y", "x"], scale = [0.6, 0.5, 0.5],
                               units = Dict("x" => "micrometer", "y" => "micrometer", "z" => "micrometer"))
            Cecelia.sync_zarr_calibration!(joinpath(d, "0"), Dict{String,Any}(
                "PhysicalSizeX" => 0.5, "PhysicalSizeZ" => 2000.0,
                "PhysicalSizeUnit" => "micrometer", "PhysicalSizeZUnit" => "nanometer"))
            @test zattr_units(d)["z"] == "nanometer"
            @test xml_attr(xml, "PhysicalSizeZUnit") == "nm"
            @test xml_attr(xml, "PhysicalSizeXUnit") == "µm"
            @test read_ome_metadata(joinpath(d, "0"))["PhysicalSizeZ"] ≈ 2.0   # read back in µm
        end
    end

    # OME's UnitsLength is an enumeration: an axis whose unit has no OME symbol is left out of the XML
    # (written bare, OME would read it in µm). Only THAT axis — the others still land with their unit.
    @testset "an axis unit with no OME symbol leaves only that axis out of the XML" begin
        mktempdir() do d
            xml = series_store(d; axes = ["z", "y", "x"], scale = [0.6, 0.5, 0.5],
                               units = Dict("x" => "micrometer", "y" => "micrometer", "z" => "micrometer"))
            @test_logs (:warn, r"no OME symbol") match_mode = :any Cecelia.sync_zarr_calibration!(
                joinpath(d, "0"), Dict{String,Any}(
                "PhysicalSizeX" => 0.25, "PhysicalSizeZ" => 3.0,
                "PhysicalSizeUnit" => "micrometer", "PhysicalSizeZUnit" => "parsec"))
            @test xml_attr(xml, "PhysicalSizeX") == "0.25" && xml_attr(xml, "PhysicalSizeXUnit") == "µm"
            @test isnothing(xml_attr(xml, "PhysicalSizeZ")) && isnothing(xml_attr(xml, "PhysicalSizeZUnit"))
            @test zattr_units(d)["z"] == "parsec"              # the NGFF half still lands
            # every unit has a symbol, or the unmapped axis carries no value: nothing left out, no warning
            @test_logs Cecelia.sync_zarr_calibration!(joinpath(d, "0"), Dict{String,Any}(
                "PhysicalSizeX" => 0.25, "PhysicalSizeUnit" => "micrometer", "PhysicalSizeZUnit" => "parsec"))
            @test_logs Cecelia.sync_zarr_calibration!(joinpath(d, "0"), Dict{String,Any}(
                "PhysicalSizeX" => 0.25, "PhysicalSizeZ" => 3.0, "PhysicalSizeUnit" => "micrometer"))
        end
        mktempdir() do d                                    # shared unit unknown to OME: no spatial XML
            xml = series_store(d; axes = ["y", "x"], scale = [0.5, 0.5], units = Dict{String,String}())
            Cecelia.sync_zarr_calibration!(joinpath(d, "0"), Dict{String,Any}(
                "PhysicalSizeX" => 1.0, "PhysicalSizeY" => 1.0, "PhysicalSizeUnit" => "furlong",
                "TimeIncrement" => 5.0, "TimeIncrementUnit" => "second"))
            @test isnothing(xml_attr(xml, "PhysicalSizeX")) && isnothing(xml_attr(xml, "PhysicalSizeY"))
            @test xml_attr(xml, "TimeIncrement") == "5.0"
        end
    end

    # A derived image (crop, copy, bin, project, register, resample) copies an axis's value AND its own
    # unit — dropping the unit leaves the value read under the shared one.
    @testset "derived images keep a per-axis unit" begin
        src = Dict{String,Any}("PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5, "PhysicalSizeZ" => 3.0,
                               "PhysicalSizeUnit" => "micrometer", "PhysicalSizeZUnit" => "parsec",
                               "SizeC" => 1, "SizeZ" => 10, "SizeT" => 1, "SizeX" => 100, "SizeY" => 100)
        box = (; x0 = 0, x1 = 50, y0 = 0, y1 = 50, z0 = -1, z1 = -1, t0 = -1, t1 = -1)
        for m in (Cecelia._crop_inherited_meta(src, box), Cecelia._tproj_inherited_meta(src),
                  Cecelia._bin_inherited_meta(src, 2, 2), Cecelia._register_inherited_meta(src, 1),
                  Cecelia._copied_meta(src, "abc", "default"))
            @test get(m, "PhysicalSizeZUnit", nothing) == "parsec"
        end
        @test Cecelia.AXIS_UNIT_META_KEYS == ("PhysicalSizeXUnit", "PhysicalSizeYUnit", "PhysicalSizeZUnit")
    end

    # The import's ImageJ Z fix measures Z in µm: stored in the shared unit (1 µm = 1000 nm), and a
    # per-axis Z unit the reader left for the raw value must not relabel it.
    @testset "ImageJ Z fix: a µm value in the shared unit, no stale Z unit" begin
        m = Dict{String,Any}("PhysicalSizeUnit" => "micrometer", "PhysicalSizeZ" => 3.0,
                             "PhysicalSizeZUnit" => "parsec")
        Cecelia._set_corrected_z_um!(m, 2.0)
        @test m["PhysicalSizeZ"] == 2.0 && !haskey(m, "PhysicalSizeZUnit")
        m = Dict{String,Any}("PhysicalSizeUnit" => "nanometer")
        @test Cecelia._set_corrected_z_um!(m, 2.0)["PhysicalSizeZ"] ≈ 2000.0
        m = Dict{String,Any}("PhysicalSizeUnit" => "furlong")    # no known factor: say µm explicitly
        Cecelia._set_corrected_z_um!(m, 2.0)
        @test m["PhysicalSizeZ"] == 2.0 && m["PhysicalSizeZUnit"] == "micrometer"
    end

    # A metadata edit sends a Z in the shared unit and no per-axis unit: the old Z unit must go, or it
    # relabels the typed value. An axis the edit didn't touch keeps its unit, in ccid and in the sync.
    @testset "metadata edit drops the edited axis's stale unit" begin
        meta = Dict{String,Any}("PhysicalSizeUnit" => "micrometer", "PhysicalSizeZ" => 3.0,
                                "PhysicalSizeZUnit" => "parsec", "PhysicalSizeYUnit" => "parsec",
                                "PhysicalSizeZ_raw" => 1.0)
        sync = Cecelia.apply_calibration_edit!(meta, Dict{String,Any}(
            "PhysicalSizeZ" => 2.0, "PhysicalSizeUnit" => "micrometer", "PhysicalSizeZ_raw" => nothing))
        @test meta["PhysicalSizeZ"] == 2.0 && !haskey(meta, "PhysicalSizeZUnit")
        @test !haskey(meta, "PhysicalSizeZ_raw")                   # a null still deletes
        @test meta["PhysicalSizeYUnit"] == "parsec" && !haskey(sync, "PhysicalSizeYUnit")   # untouched: not synced
        @test sync["PhysicalSizeZ"] == 2.0 && sync["PhysicalSizeZUnit"] == "micrometer"     # in the shared unit
        # an edit that carries its own Z unit keeps it
        Cecelia.apply_calibration_edit!(meta, Dict{String,Any}(
            "PhysicalSizeZ" => 500.0, "PhysicalSizeZUnit" => "nanometer"))
        @test meta["PhysicalSizeZUnit"] == "nanometer"
    end

    # The sync is built from the MERGED meta, never the partial edit: an axis the edit leaves out must
    # not be relabelled with the edit's shared unit (store z = 2000 nm, ccid z = 2 µm → "2000 µm"), and
    # an edited axis always reaches the store with the unit ccid reads it in.
    @testset "metadata edit syncs each touched axis as number + unit from the merged meta" begin
        zattr_scale(dir) = collect(JSON3.read(read(joinpath(dir, "0", ".zattrs"), String))[:multiscales][1][:datasets][1][:coordinateTransformations][1][:scale])
        mktempdir() do d
            series_store(d; axes = ["z", "y", "x"], scale = [2000.0, 0.5, 0.5],
                         units = Dict("z" => "nanometer", "y" => "micrometer", "x" => "micrometer"))
            meta = Dict{String,Any}("PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5, "PhysicalSizeZ" => 2.0,
                                    "PhysicalSizeUnit" => "micrometer")
            # the dialog's X-only edit, which always sends the shared unit
            sync = Cecelia.apply_calibration_edit!(meta, Dict{String,Any}(
                "PhysicalSizeX" => 0.6, "PhysicalSizeUnit" => "micrometer"))
            Cecelia.sync_zarr_calibration!(joinpath(d, "0"), sync)
            u = zattr_units(d); s = zattr_scale(d)
            @test u["z"] == "micrometer" && s[1] == 2.0          # z's number and unit land together
            @test u["x"] == "micrometer" && s[3] == 0.6
        end
        mktempdir() do d
            # a Δt-only edit writes no spatial axis: the store keeps its own z unit
            series_store(d; axes = ["z", "y", "x"], scale = [2000.0, 0.5, 0.5],
                         units = Dict("z" => "nanometer", "y" => "micrometer", "x" => "micrometer"))
            meta = Dict{String,Any}("PhysicalSizeZ" => 2000.0, "PhysicalSizeUnit" => "micrometer",
                                    "TimeIncrement" => 1.0)
            sync = Cecelia.apply_calibration_edit!(meta, Dict{String,Any}("TimeIncrement" => 5.0))
            @test !any(startswith("PhysicalSize"), keys(sync)) && sync["TimeIncrement"] == 5.0
            Cecelia.sync_zarr_calibration!(joinpath(d, "0"), sync)
            @test zattr_units(d)["z"] == "nanometer" && zattr_scale(d)[1] == 2000.0
        end
        # a Z edit sent without `PhysicalSizeUnit`: ccid reads it in the image's shared unit, so the
        # store is told that unit — not left on Z's old one
        meta = Dict{String,Any}("PhysicalSizeZ" => 2000.0, "PhysicalSizeZUnit" => "angstrom",
                                "PhysicalSizeUnit" => "nanometer")
        sync = Cecelia.apply_calibration_edit!(meta, Dict{String,Any}("PhysicalSizeZ" => 300.0))
        @test !haskey(meta, "PhysicalSizeZUnit") && sync["PhysicalSizeZUnit"] == "nanometer"
        # … and with no unit anywhere it is µm to ccid (`length_unit_um(nothing)`), so µm to the store
        meta = Dict{String,Any}("PhysicalSizeZ" => 2000.0, "PhysicalSizeZUnit" => "nanometer")
        sync = Cecelia.apply_calibration_edit!(meta, Dict{String,Any}("PhysicalSizeZ" => 2.0))
        @test sync["PhysicalSizeZ"] == 2.0 && sync["PhysicalSizeZUnit"] == "micrometer"
        # a number stored as text (older ccid) still syncs as that axis's value
        meta = Dict{String,Any}("PhysicalSizeY" => "0.5", "PhysicalSizeUnit" => "micrometer")
        @test Cecelia.apply_calibration_edit!(meta, Dict{String,Any}("PhysicalSizeUnit" => "micrometer"))["PhysicalSizeY"] == 0.5
    end

    # A Z-only copy from an nm reference onto µm targets sends `PhysicalSizeUnit = nm` and no X/Y: the
    # targets' X/Y numbers stay µm (pinned with their own unit), in ccid and in what the store is told.
    @testset "a shared-unit change pins the axes the edit doesn't send" begin
        meta = Dict{String,Any}("PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5, "PhysicalSizeZ" => 3.0,
                                "PhysicalSizeUnit" => "micrometer")
        sync = Cecelia.apply_calibration_edit!(meta, Dict{String,Any}(
            "PhysicalSizeZ" => 2000.0, "PhysicalSizeUnit" => "nm"))
        @test meta["PhysicalSizeUnit"] == "nm" && meta["PhysicalSizeX"] == 0.5
        @test meta["PhysicalSizeXUnit"] == "micrometer" && meta["PhysicalSizeYUnit"] == "micrometer"
        @test !haskey(meta, "PhysicalSizeZUnit")
        @test Cecelia.length_unit_um(Cecelia._meta_axis_length_unit(meta, "X")) * meta["PhysicalSizeX"] == 0.5
        @test Cecelia.length_unit_um(Cecelia._meta_axis_length_unit(meta, "Z")) * meta["PhysicalSizeZ"] ≈ 2.0
        @test !haskey(sync, "PhysicalSizeX") && sync["PhysicalSizeZUnit"] == "nm"   # X/Y: store untouched
        # no shared unit before: the bare X was µm, so it is pinned µm
        meta = Dict{String,Any}("PhysicalSizeX" => 0.5, "PhysicalSizeZ" => 3.0)
        Cecelia.apply_calibration_edit!(meta, Dict{String,Any}("PhysicalSizeZ" => 2000.0, "PhysicalSizeUnit" => "nanometer"))
        @test meta["PhysicalSizeXUnit"] == "micrometer"
        # the same unit under another name relabels nothing, so nothing is pinned
        meta = Dict{String,Any}("PhysicalSizeX" => 0.5, "PhysicalSizeUnit" => "µm")
        Cecelia.apply_calibration_edit!(meta, Dict{String,Any}("PhysicalSizeZ" => 2.0, "PhysicalSizeUnit" => "micrometer"))
        @test !haskey(meta, "PhysicalSizeXUnit")
        # an axis that already has its own unit keeps it
        meta = Dict{String,Any}("PhysicalSizeX" => 0.5, "PhysicalSizeXUnit" => "mm", "PhysicalSizeUnit" => "micrometer")
        Cecelia.apply_calibration_edit!(meta, Dict{String,Any}("PhysicalSizeZ" => 2.0, "PhysicalSizeUnit" => "nm"))
        @test meta["PhysicalSizeXUnit"] == "mm"
        # a legacy unconverted Z (ccid 2000 under µm, store 2000 nm) is converted before the pin, so an
        # X/Y edit from an nm reference leaves Z at 2 µm — not pinned at 2000 µm, out of the repair's reach
        mktempdir() do d
            series_store(d; axes = ["z", "y", "x"], scale = [2000.0, 0.5, 0.5],
                         units = Dict("z" => "nanometer", "y" => "micrometer", "x" => "micrometer"))
            meta = Dict{String,Any}("PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5, "PhysicalSizeZ" => 2000.0,
                                    "PhysicalSizeUnit" => "micrometer")
            fields = Dict{String,Any}("PhysicalSizeX" => 500.0, "PhysicalSizeY" => 500.0, "PhysicalSizeUnit" => "nm")
            @test Cecelia.repair_axes_before_unit_edit!(meta, joinpath(d, "0"), fields) == ["Z"]
            Cecelia.apply_calibration_edit!(meta, fields)
            @test Cecelia.length_unit_um(Cecelia._meta_axis_length_unit(meta, "Z")) * meta["PhysicalSizeZ"] ≈ 2.0
            # no shared-unit change: nothing is pinned, so the edit leaves the repair to resync
            @test isempty(Cecelia.repair_axes_before_unit_edit!(meta, joinpath(d, "0"), Dict{String,Any}("PhysicalSizeX" => 1.0)))
        end
    end

    # The legacy root-level `METADATA.ome.xml` (no `OME/` dir): the same four candidates as Python's
    # `ome_xml_utils.load_ome_xml`, at the path and at its parent; `OME/` wins when both exist.
    @testset "_ome_xml_file finds the legacy root-level sidecar" begin
        mktempdir() do d
            legacy = series_store(d; axes = ["z", "y", "x"], scale = [0.6, 0.5, 0.5],
                                  units = Dict{String,String}(), xml_rel = "METADATA.ome.xml")
            @test Cecelia._ome_xml_file(d) == legacy
            @test Cecelia._ome_xml_file(joinpath(d, "0")) == legacy
            Cecelia.sync_zarr_calibration!(joinpath(d, "0"), Dict{String,Any}("PhysicalSizeZ" => 3.0))
            @test xml_attr(legacy, "PhysicalSizeZ") == "3.0"
            mkpath(joinpath(d, "OME")); write(joinpath(d, "OME", "METADATA.ome.xml"), "<OME/>")
            @test Cecelia._ome_xml_file(d) == joinpath(d, "OME", "METADATA.ome.xml")
        end
    end

    # An image imported before per-axis units: ccid holds the store's raw z (2000, in nm) under the
    # shared µm. Resync replaces it with the converted 2 µm (2000 nm = 2 µm, by definition) instead of
    # keeping it and pushing "2000 µm" onto the store. A value that isn't the raw number is kept.
    @testset "resync converts a legacy unconverted z, keeps a corrected one" begin
        proj = create_project!(name = "legacy-z-$(rand(1000:9999))")
        s = add_set!(proj; name = "set")
        function legacy_img(name, z, units)
            img = add_image!(s; name = name, meta = Dict{String,Any}(
                "PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5, "PhysicalSizeZ" => z,
                "PhysicalSizeUnit" => "micrometer"))
            root = joinpath(img_zero_dir(img), "img.ome.zarr")
            series_store(root; axes = ["z", "y", "x"], scale = [2000.0, 0.5, 0.5], units = units)
            mkpath(joinpath(root, "0", "0"))
            write(joinpath(root, "0", "0", ".zarray"), JSON3.write(Dict("shape" => [10, 8, 8])))
            img.filepath["default"] = "img.ome.zarr"
            img.filepath[VERSIONED_ACTIVE_KEY] = "default"
            save!(img)
            img, root
        end
        nm = Dict("x" => "micrometer", "y" => "micrometer", "z" => "nanometer")
        img, root = legacy_img("legacy", 2000.0, nm)
        @test resync_ome_meta!(init_object(proj.uid, img.uid))
        m = init_object(proj.uid, img.uid).meta
        @test m["PhysicalSizeZ"] ≈ 2.0 && m["PhysicalSizeX"] == 0.5
        @test read_ome_metadata(joinpath(root, "0"))["PhysicalSizeZ"] ≈ 2.0     # the store agrees
        # corrected (ImageJ fix / a person): not the raw number, so fill-only keeps it
        img, _ = legacy_img("corrected", 3.0, nm)
        resync_ome_meta!(init_object(proj.uid, img.uid))
        @test init_object(proj.uid, img.uid).meta["PhysicalSizeZ"] == 3.0
        # every axis already in µm: 2000 µm is what the store says, nothing to convert
        img, _ = legacy_img("all-um", 2000.0, Dict("x" => "micrometer", "y" => "micrometer", "z" => "micrometer"))
        resync_ome_meta!(init_object(proj.uid, img.uid))
        @test init_object(proj.uid, img.uid).meta["PhysicalSizeZ"] == 2000.0
        # pure rule: a per-axis unit on either side means the value is not an unconverted legacy one
        z = Dict{String,Any}("PhysicalSizeZ" => 2.0, "PhysicalSizeUnit" => "micrometer")
        sc = Dict("Z" => (2000.0, "nanometer"))
        mz = Dict{String,Any}("PhysicalSizeZ" => 2000.0, "PhysicalSizeUnit" => "micrometer", "PhysicalSizeZUnit" => "nanometer")
        @test isempty(Cecelia._repair_unconverted_axes!(mz, z, sc)) && mz["PhysicalSizeZ"] == 2000.0
        mz = Dict{String,Any}("PhysicalSizeZ" => 2000.0, "PhysicalSizeUnit" => "nanometer")   # another shared unit
        @test isempty(Cecelia._repair_unconverted_axes!(mz, z, sc))
        legacy() = Dict{String,Any}("PhysicalSizeZ" => 2000.0, "PhysicalSizeUnit" => "micrometer")
        @test Cecelia._repair_unconverted_axes!(legacy(), z, sc) == ["Z"]        # the positive case
        # nothing to compare against: no reader value, no stored value, no store unit, store already µm
        @test isempty(Cecelia._repair_unconverted_axes!(legacy(), Dict{String,Any}("PhysicalSizeUnit" => "micrometer"), sc))
        m0 = Dict{String,Any}("PhysicalSizeUnit" => "micrometer")
        @test isempty(Cecelia._repair_unconverted_axes!(m0, z, sc)) && !haskey(m0, "PhysicalSizeZ")
        @test isempty(Cecelia._repair_unconverted_axes!(legacy(), z, Dict("Z" => (2000.0, nothing))))
        @test isempty(Cecelia._repair_unconverted_axes!(legacy(), z, Dict("Z" => (2000.0, "micrometer"))))
        # a scale with fewer values than axes is not aligned to them: no per-axis reading at all
        mktempdir() do d
            series_store(d; axes = ["z", "y", "x"], scale = [0.5, 0.5], units = nm)
            @test isempty(Cecelia.ngff_spatial_scales(joinpath(d, "0")))
            series_store(d; axes = ["z", "y", "x"], scale = [2000.0, 0.5, 0.5], units = nm)
            @test Cecelia.ngff_spatial_scales(joinpath(d, "0"))["Z"] == (2000.0, "nanometer")
        end
    end

    # NGFF v0.4 (https://ngff.openmicroscopy.org/0.4/#multiscale-md): a dataset's `scale` transform holds
    # one value per axis. A dataset with no `coordinateTransformations` (the v0.1–v0.3 dataset shape,
    # `{"path": "0"}`) has no scale at all, and a scale whose length differs from the axes is not aligned
    # to them — both read as "no scale", never as an error or a misindexed value.
    @testset "_ngff_axes_scale: no scale transform / wrong-length scale → nothing" begin
        ms(json) = first(JSON3.read(json)[:multiscales])
        axes_json = """[{"name":"z","type":"space","unit":"micrometer"},
                        {"name":"Y","type":"space"},{"name":"x","type":"space","unit":"micrometer"}]"""
        no_ct = ms("""{"multiscales":[{"axes":$axes_json,"datasets":[{"path":"0"}]}]}""")
        axes, units, scale = Cecelia._ngff_axes_scale(no_ct)
        @test axes == ["z", "y", "x"] && units == ["micrometer", nothing, "micrometer"]
        @test scale === nothing
        only_translation = ms("""{"multiscales":[{"axes":$axes_json,"datasets":[{"path":"0",
            "coordinateTransformations":[{"type":"translation","translation":[0,0,0]}]}]}]}""")
        @test Cecelia._ngff_axes_scale(only_translation)[3] === nothing
        no_datasets = ms("""{"multiscales":[{"axes":$axes_json}]}""")
        @test Cecelia._ngff_axes_scale(no_datasets)[3] === nothing
        short = ms("""{"multiscales":[{"axes":$axes_json,"datasets":[{"path":"0",
            "coordinateTransformations":[{"type":"scale","scale":[0.5,0.5]}]}]}]}""")
        @test Cecelia._ngff_axes_scale(short)[3] === nothing
        long = ms("""{"multiscales":[{"axes":$axes_json,"datasets":[{"path":"0",
            "coordinateTransformations":[{"type":"scale","scale":[1.0,2.0,0.5,0.5]}]}]}]}""")
        @test Cecelia._ngff_axes_scale(long)[3] === nothing
        aligned = ms("""{"multiscales":[{"axes":$axes_json,"datasets":[{"path":"0",
            "coordinateTransformations":[{"type":"scale","scale":[2,0.5,0.25]}]}]}]}""")
        @test Cecelia._ngff_axes_scale(aligned)[3] == [2.0, 0.5, 0.25]
    end

    # A time-lapse z-stack imported before per-axis units: the import synced its meta into the store,
    # writing the shared µm onto z, so the store now reads z = 2000 micrometer and the repair above has
    # nothing to go on. Resync leaves Z at 2000, so QC must say the unit may be unconverted.
    @testset "legacy time-lapse whose store z was relabelled: QC names the unit" begin
        proj = create_project!(name = "legacy-tl-$(rand(1000:9999))")
        s = add_set!(proj; name = "set")
        img = add_image!(s; name = "legacy-tl", meta = Dict{String,Any}(
            "SizeZ" => 10, "SizeT" => 5, "PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5,
            "PhysicalSizeZ" => 2000.0, "PhysicalSizeUnit" => "micrometer",
            "TimeIncrement" => 30.0, "TimeIncrementUnit" => "second"))
        root = joinpath(img_zero_dir(img), "img.ome.zarr")
        series_store(root; axes = ["t", "z", "y", "x"], scale = [30.0, 2000.0, 0.5, 0.5],
                     units = Dict("t" => "second", "x" => "micrometer", "y" => "micrometer", "z" => "micrometer"))
        mkpath(joinpath(root, "0", "0"))
        write(joinpath(root, "0", "0", ".zarray"), JSON3.write(Dict("shape" => [5, 10, 8, 8])))
        img.filepath["default"] = "img.ome.zarr"
        img.filepath[VERSIONED_ACTIVE_KEY] = "default"
        save!(img)
        @test resync_ome_meta!(init_object(proj.uid, img.uid))
        m = init_object(proj.uid, img.uid).meta
        @test m["PhysicalSizeZ"] == 2000.0                # nothing left to repair it from
        f = Cecelia.metadata_qc_findings(m)
        @test [x["code"] for x in f] == ["metadata.z_spacing_maybe_unconverted"]
        @test f[1]["detail"]["field"] == "z" && f[1]["detail"]["suggested"] ≈ 2.0   # 2000 nm = 2 µm
        # the other way (a mm-scale Z: 0.002 beside 0.5 µm) is a factor of 1/1000
        @test [x["code"] for x in Cecelia.metadata_qc_findings(merge(m, Dict{String,Any}("PhysicalSizeZ" => 0.002)))] ==
              ["metadata.z_spacing_maybe_unconverted"]
        # not a time-lapse (resync repairs those), a ratio (60) that /1000 is no ordinary voxel either, or Z carries
        # its own unit (only a per-axis reader writes one) → the generic unusual-ratio finding
        for extra in (Dict{String,Any}("SizeT" => 1), Dict{String,Any}("PhysicalSizeZ" => 30.0),
                      Dict{String,Any}("PhysicalSizeZUnit" => "micrometer"))
            @test [x["code"] for x in Cecelia.metadata_qc_findings(merge(m, extra))] == ["metadata.z_spacing_unusual"]
        end
    end

    # An axis left in its own unit because it has no known factor: its unit is flagged like the shared
    # one, and the Z ratio isn't computed as if it were µm.
    @testset "QC flags an unconvertible per-axis unit" begin
        f = Cecelia.metadata_qc_findings(Dict{String,Any}("SizeZ" => 10, "PhysicalSizeX" => 0.5,
            "PhysicalSizeY" => 0.5, "PhysicalSizeZ" => 3.0, "PhysicalSizeUnit" => "micrometer",
            "PhysicalSizeZUnit" => "parsec"))
        @test [x["code"] for x in f] == ["metadata.pixel_size_unit_unknown"]
        @test f[1]["detail"]["field"] == "z" && f[1]["short"] == "Voxel depth unit not recognised"
        # a Z ratio of 6000 read as µm would be "unusual" — with an unknown unit it isn't judged
        f = Cecelia.metadata_qc_findings(Dict{String,Any}("SizeZ" => 10, "PhysicalSizeX" => 0.5,
            "PhysicalSizeY" => 0.5, "PhysicalSizeZ" => 3000.0, "PhysicalSizeUnit" => "micrometer",
            "PhysicalSizeZUnit" => "angstrom"))
        @test [x["code"] for x in f] == ["metadata.pixel_size_unit_unknown"]
        fy = Cecelia.metadata_qc_findings(Dict{String,Any}("PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5,
            "PhysicalSizeUnit" => "micrometer", "PhysicalSizeYUnit" => "parsec"))
        @test [(x["code"], x["detail"]["field"]) for x in fy] == [("metadata.pixel_size_unit_unknown", "y")]
        # X in its own unknown unit beside a known shared one; and both unknown → one x finding, not two
        fx = Cecelia.metadata_qc_findings(Dict{String,Any}("PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5,
            "PhysicalSizeUnit" => "micrometer", "PhysicalSizeXUnit" => "parsec"))
        @test [(x["code"], x["detail"]["field"]) for x in fx] == [("metadata.pixel_size_unit_unknown", "x")]
        fx = Cecelia.metadata_qc_findings(Dict{String,Any}("PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5,
            "PhysicalSizeUnit" => "furlong", "PhysicalSizeXUnit" => "parsec"))
        @test [(x["code"], x["detail"]["field"]) for x in fx] == [("metadata.pixel_size_unit_unknown", "x")]
        # a known per-axis unit is fine; one unknown shared unit on both axes still gets the ratio
        @test isempty(Cecelia.metadata_qc_findings(Dict{String,Any}("SizeZ" => 10, "PhysicalSizeX" => 500.0,
            "PhysicalSizeY" => 500.0, "PhysicalSizeZ" => 2.0, "PhysicalSizeUnit" => "nm", "PhysicalSizeZUnit" => "µm")))
        @test "metadata.z_spacing_unusual" in [x["code"] for x in Cecelia.metadata_qc_findings(Dict{String,Any}(
            "SizeZ" => 10, "PhysicalSizeX" => 1.0, "PhysicalSizeY" => 1.0, "PhysicalSizeZ" => 100.0,
            "PhysicalSizeUnit" => "furlong"))]
    end
end
