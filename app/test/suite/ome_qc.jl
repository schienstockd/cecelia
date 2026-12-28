# ── OME metadata, QC framework, process kill, project export ──────────────────
# Extracted from suite.jl (2026-09-16). See suite.jl header for the top-level rule:
# do NOT re-wrap this file in a `begin` block or a single outer @testset — its
# @testset blocks run under the aggregating one that runtests.jl opens.

# ── Physical-size / timing metadata (import review, edit, resync) ──────────────
# All fixtures are synthetic temp zarrs (no real data) — these functions are pure
# readers/writers over BOTH on-disk layouts (CLAUDE.md → OME-ZARR dual-format).
@testset "OME metadata read/edit/resync" begin
    # Build a minimal zarr in either layout, plus optional `.zarray` (shape → SizeC/T/Z) and
    # `OME/METADATA.ome.xml` (planes).
    #   :series (bioformats2raw) — multiscales in `0/.zattrs`, level-0 array at `0/0`
    #   :flat   (create_multiscales) — multiscales at the ROOT `.zattrs`, level-0 array at `0`,
    #           whose own `.zattrs` is `{}`. That empty file is the point: both layouts have a
    #           `0/` child, so only its CONTENT tells them apart.
    function make_zarr(dir; axes, level_scales, units = Dict{String,String}(),
                       shape = nothing, planes = nothing, layout = :series)
        base = layout === :series ? joinpath(dir, "0") : dir
        mkpath(base)
        ax_objs = map(axes) do a
            o = Dict{String,Any}("name" => a,
                "type" => a in ("x", "y", "z") ? "space" : (a == "t" ? "time" : "channel"))
            haskey(units, a) && (o["unit"] = units[a])
            o
        end
        datasets = [Dict{String,Any}("path" => string(i - 1),
                      "coordinateTransformations" =>
                          [Dict{String,Any}("type" => "scale", "scale" => level_scales[i])])
                    for i in eachindex(level_scales)]
        zattrs = Dict{String,Any}("multiscales" =>
            [Dict{String,Any}("axes" => ax_objs, "datasets" => datasets)])
        open(joinpath(base, ".zattrs"), "w") do io; JSON3.write(io, zattrs); end
        if layout === :flat
            mkpath(joinpath(dir, "0"))
            write(joinpath(dir, "0", ".zattrs"), "{}")   # level-0 ARRAY, no multiscales
        end
        if !isnothing(shape)
            mkpath(joinpath(base, "0"))
            open(joinpath(base, "0", ".zarray"), "w") do io
                JSON3.write(io, Dict{String,Any}("shape" => shape))
            end
        end
        if !isnothing(planes)
            mkpath(joinpath(dir, "OME"))
            body = join([
                "<Plane TheZ=\"$(p.z)\" TheT=\"$(p.t)\" DeltaT=\"$(p.dt)\"" *
                (haskey(p, :unit) ? " DeltaTUnit=\"$(p.unit)\"" : "") * "/>"
                for p in planes], "\n")
            open(joinpath(dir, "OME", "METADATA.ome.xml"), "w") do io
                write(io, "<OME><Image><Pixels>$body</Pixels></Image></OME>")
            end
        end
        dir
    end

    # ── _delta_t_fallback: median of successive DeltaT diffs at TheZ=0, unit-converted to s ──
    @testset "_delta_t_fallback" begin
        mktempdir() do d
            make_zarr(d; axes = ["t", "z", "y", "x"], level_scales = [[1.0, 1.0, 0.5, 0.5]],
                      planes = [(z = 0, t = 0, dt = 0.0, unit = "ms"),
                                (z = 0, t = 1, dt = 5000.0, unit = "ms"),
                                (z = 0, t = 2, dt = 10000.0, unit = "ms")])
            @test Cecelia._delta_t_fallback(d) == 5.0            # median of [5, 5] s
        end
        mktempdir() do d
            make_zarr(d; axes = ["t", "y", "x"], level_scales = [[1.0, 0.5, 0.5]],
                      planes = [(z = 0, t = 1, dt = 2.0, unit = "min")])
            @test Cecelia._delta_t_fallback(d) == 120.0          # single interval, TheT=0 anchored at 0
        end
        mktempdir() do d
            make_zarr(d; axes = ["t", "y", "x"], level_scales = [[1.0, 0.5, 0.5]],
                      planes = [(z = 0, t = 1, dt = 30.0)])      # no unit → seconds
            @test Cecelia._delta_t_fallback(d) == 30.0
        end
        # non-self-closing <Plane>…</Plane> (some vendors) — DeltaT is on the opening tag
        mktempdir() do d
            mkpath(joinpath(d, "OME"))
            write(joinpath(d, "OME", "METADATA.ome.xml"),
                  "<OME><Image><Pixels>" *
                  "<Plane TheZ=\"0\" TheT=\"1\" DeltaT=\"3\" DeltaTUnit=\"s\"><Annotation/></Plane>" *
                  "</Pixels></Image></OME>")
            @test Cecelia._delta_t_fallback(d) == 3.0
        end
        # Warm-up outlier at TheT=1: the first interval is longer than the true rate. Median across
        # all successive intervals returns the true 30.26 s, not the 34.69 s the old TheT=1 sampler
        # would have baked in. Matches the c91ICQ LIF that motivated this change.
        mktempdir() do d
            make_zarr(d; axes = ["t", "y", "x"], level_scales = [[1.0, 0.5, 0.5]],
                      planes = [(z = 0, t = 0, dt = 0.0,   unit = "s"),
                                (z = 0, t = 1, dt = 34.69, unit = "s"),
                                (z = 0, t = 2, dt = 64.95, unit = "s"),
                                (z = 0, t = 3, dt = 95.22, unit = "s")])
            r = Cecelia._delta_t_fallback(d)
            @test 30.2 <= r <= 30.3                              # diffs [34.69, 30.26, 30.27] → 30.27
        end
        # A paused acquisition has no single interval: [30, 170, 30] → nothing, not the median 30,
        # which would make every speed across the pause ~5× wrong with no warning (same rule as the
        # Imaris reader, `ims_meta.summarise_gaps`).
        mktempdir() do d
            make_zarr(d; axes = ["t", "y", "x"], level_scales = [[1.0, 0.5, 0.5]],
                      planes = [(z = 0, t = 0, dt = 0.0,   unit = "s"),
                                (z = 0, t = 1, dt = 30.0,  unit = "s"),
                                (z = 0, t = 2, dt = 200.0, unit = "s"),
                                (z = 0, t = 3, dt = 230.0, unit = "s")])
            @test Cecelia._delta_t_fallback(d) === nothing
        end
        # The rule itself: jitter passes, a pause anywhere after the first gap refuses, a long first
        # gap (warm-up) is allowed only when there are later gaps to judge the series by.
        @test Cecelia._uniform_interval([30.0, 30.4, 29.8]) ≈ 30.1     # median of the gaps after the first
        @test Cecelia._uniform_interval([34.69, 30.26, 30.27]) ≈ 30.265
        @test Cecelia._uniform_interval([30.0, 30.0, 30.0, 600.0]) === nothing
        @test Cecelia._uniform_interval([34.69, 30.26]) === nothing    # two gaps: nothing to excuse it by
        @test Cecelia._uniform_interval([12.0]) == 12.0
        @test Cecelia._uniform_interval(Float64[]) === nothing
        # bf2raw wrapper layout: OME/METADATA.ome.xml is at the STORE ROOT, and the caller may pass
        # the series subdir (`.../store/0`) instead — which is what `img_filepath` returns and what
        # the import task's `resolved_zarr` is. Must find the sidecar via `dirname(zarr_path)`.
        mktempdir() do d
            mkpath(joinpath(d, "OME"))
            write(joinpath(d, "OME", "METADATA.ome.xml"),
                  "<OME><Image><Pixels>" *
                  "<Plane TheZ=\"0\" TheT=\"0\" DeltaT=\"0\" DeltaTUnit=\"s\"/>" *
                  "<Plane TheZ=\"0\" TheT=\"1\" DeltaT=\"5\" DeltaTUnit=\"s\"/>" *
                  "</Pixels></Image></OME>")
            mkpath(joinpath(d, "0"))
            @test Cecelia._delta_t_fallback(joinpath(d, "0")) == 5.0
        end
        @test isnothing(Cecelia._delta_t_fallback(joinpath(tempdir(), "nope-$(rand(UInt32))")))
    end

    # ── read_ome_metadata: unit-less-t placeholder is rejected; DeltaT fills the gap ──
    @testset "read_ome_metadata" begin
        # t axis has a scale (1.0) but NO unit → placeholder, must NOT become TimeIncrement=1.0;
        # SizeT>1 so the DeltaT fallback kicks in and supplies the real interval.
        mktempdir() do d
            make_zarr(d; axes = ["t", "z", "y", "x"],
                      level_scales = [[1.0, 0.6, 0.5, 0.5]],
                      units = Dict("x" => "micrometer", "y" => "micrometer", "z" => "micrometer"),
                      shape = [3, 1, 4, 4],
                      planes = [(z = 0, t = 1, dt = 7.0, unit = "s")])
            m = read_ome_metadata(d)
            @test m["SizeT"] == 3
            @test m["PhysicalSizeX"] == 0.5
            @test m["PhysicalSizeZ"] == 0.6
            @test m["PhysicalSizeUnit"] == "micrometer"
            @test m["TimeIncrement"] == 7.0                       # from DeltaT, not the 1.0 placeholder
            @test m["TimeIncrementUnit"] == "second"
        end
        # t axis WITH a unit → trusted verbatim, no fallback needed.
        mktempdir() do d
            make_zarr(d; axes = ["t", "y", "x"], level_scales = [[2.5, 0.5, 0.5]],
                      units = Dict("t" => "second", "x" => "micrometer", "y" => "micrometer"),
                      shape = [4, 8, 8])
            m = read_ome_metadata(d)
            @test m["TimeIncrement"] == 2.5
            @test m["TimeIncrementUnit"] == "second"
        end
    end

    # ── update_ome_scale!: level-0 value set, other levels keep their downsample ratio; units ──
    @testset "update_ome_scale!" begin
        mktempdir() do d
            # z doesn't downsample (0.6, 0.6); x halves per level (0.5, 1.0)
            make_zarr(d; axes = ["z", "y", "x"],
                      level_scales = [[0.6, 0.5, 0.5], [0.6, 1.0, 1.0]])
            update_ome_scale!(d, Dict("z" => 3.0, "x" => 0.65);
                units = Dict("x" => "micrometer", "y" => "micrometer", "z" => "micrometer"))
            z = JSON3.read(read(joinpath(d, "0", ".zattrs"), String))
            dss = z[:multiscales][1][:datasets]
            s0 = dss[1][:coordinateTransformations][1][:scale]
            s1 = dss[2][:coordinateTransformations][1][:scale]
            @test s0[1] == 3.0 && s1[1] == 3.0                   # z ratio 5× applied to both levels
            @test s0[3] == 0.65 && isapprox(s1[3], 1.3)          # x ratio 1.3× preserves downsample
            m = read_ome_metadata(d)
            @test m["PhysicalSizeUnit"] == "micrometer"          # axis unit now round-trips
            @test m["PhysicalSizeZ"] == 3.0
        end
        # unit-only edit (no numeric change) still writes the axis unit
        mktempdir() do d
            make_zarr(d; axes = ["y", "x"], level_scales = [[0.5, 0.5]])
            @test isnothing(get(read_ome_metadata(d), "PhysicalSizeUnit", nothing))
            update_ome_scale!(d, Dict{String,Float64}();
                              units = Dict("x" => "nanometer", "y" => "nanometer"))
            @test read_ome_metadata(d)["PhysicalSizeUnit"] == "nanometer"
        end
    end

    # ── update_ome_xml_pixels!: replace an existing attr, insert a missing one ──
    @testset "update_ome_xml_pixels!" begin
        mktempdir() do d
            mkpath(joinpath(d, "OME"))
            xml_file = joinpath(d, "OME", "METADATA.ome.xml")
            write(xml_file, "<OME><Image><Pixels SizeX=\"4\" PhysicalSizeZ=\"0.6\">" *
                            "<Plane/></Pixels></Image></OME>")
            update_ome_xml_pixels!(d, Dict("PhysicalSizeZ" => "3.0", "TimeIncrement" => "5.0"))
            out = read(xml_file, String)
            @test occursin("PhysicalSizeZ=\"3.0\"", out)         # replaced
            @test !occursin("PhysicalSizeZ=\"0.6\"", out)
            @test occursin("TimeIncrement=\"5.0\"", out)         # inserted
            @test occursin("SizeX=\"4\"", out)                   # untouched
        end
    end

    # ── sync_zarr_calibration!: one translator (meta shape → zarr) for import + editor ──
    @testset "sync_zarr_calibration!" begin
        @test !Cecelia.has_calibration_meta(Dict{String,Any}("SizeC" => 2))
        @test !Cecelia.has_calibration_meta(Dict{String,Any}("PhysicalSizeZ" => nothing))  # null clear
        @test Cecelia.has_calibration_meta(Dict{String,Any}("PhysicalSizeZ" => 3.0))
        mktempdir() do d
            make_zarr(d; axes = ["t", "z", "y", "x"], level_scales = [[1.0, 0.6, 0.5, 0.5]],
                      shape = [3, 1, 4, 4],
                      planes = [(z = 0, t = 1, dt = 0.0, unit = "s")])  # OME/ dir + <Pixels>
            # a meta-shaped correction (as ccid.json / the importer / the editor produce it)
            Cecelia.sync_zarr_calibration!(d, Dict{String,Any}(
                "PhysicalSizeZ" => 3.0, "PhysicalSizeUnit" => "micrometer",
                "TimeIncrement" => 5.0, "TimeIncrementUnit" => "second"))
            # .zattrs now round-trips the corrected spatial value + unit
            m = read_ome_metadata(d)
            @test m["PhysicalSizeZ"] == 3.0
            @test m["PhysicalSizeUnit"] == "micrometer"
            # OME-XML <Pixels> carries the time interval napari reads unconditionally
            xml = read(joinpath(d, "OME", "METADATA.ome.xml"), String)
            @test occursin("TimeIncrement=\"5.0\"", xml)
            @test occursin("TimeIncrementUnit=\"s\"", xml)
        end
    end

    # Regression: the import (`resolved_zarr`) and the metadata editor (`img_filepath(img, "default")`)
    # both pass the SERIES subdir `<store>/0`, while bioformats2raw keeps `OME/` at the store root —
    # so the OME-XML half of every sync was a silent no-op on a real import.
    @testset "sync_zarr_calibration! through the series subdir reaches the root OME-XML" begin
        mktempdir() do d
            make_zarr(d; axes = ["t", "z", "y", "x"], level_scales = [[1.0, 0.6, 0.5, 0.5]],
                      shape = [3, 1, 4, 4], planes = [(z = 0, t = 1, dt = 0.0, unit = "s")])
            @test !isdir(joinpath(d, "0", "OME")) && isfile(joinpath(d, "OME", "METADATA.ome.xml"))
            @test Cecelia._ome_xml_file(joinpath(d, "0")) == joinpath(d, "OME", "METADATA.ome.xml")
            @test Cecelia._ome_xml_file(joinpath(d, "0") * "/") == joinpath(d, "OME", "METADATA.ome.xml")
            Cecelia.sync_zarr_calibration!(joinpath(d, "0"), Dict{String,Any}(
                "PhysicalSizeZ" => 3.0, "PhysicalSizeUnit" => "micrometer",
                "TimeIncrement" => 5.0, "TimeIncrementUnit" => "second"))
            xml = read(joinpath(d, "OME", "METADATA.ome.xml"), String)
            @test occursin("TimeIncrement=\"5.0\"", xml)
            @test occursin("PhysicalSizeZ=\"3.0\"", xml)
            @test read_ome_metadata(joinpath(d, "0"))["PhysicalSizeZ"] == 3.0   # NGFF half unchanged
        end
        mktempdir() do d                                    # no sidecar anywhere: still a no-op
            @test isnothing(Cecelia._ome_xml_file(d))
        end
    end

    # ── flat (create_multiscales) layout: the 8-bit import + crop write one ──
    # Regression: these readers/writers hardcoded the series `0/.zattrs`. For a flat store that
    # path exists too (the level-0 array's own, empty `.zattrs`), so every one of them found no
    # multiscales and returned silently. `sync_zarr_calibration!` then landed its OME-XML half
    # and dropped its NGFF half — a store claiming `TimeIncrement="10.0"` in XML and
    # `t: {unit: second, scale: 1.0}` in NGFF, which napari renders as 1 s/frame.
    @testset "flat layout (create_multiscales)" begin
        mktempdir() do d
            make_zarr(d; layout = :flat, axes = ["t", "z", "y", "x"],
                      level_scales = [[1.0, 5.0, 0.5, 0.5]], shape = [180, 8, 4, 4],
                      units = Dict("t" => "second", "z" => "micrometer",
                                   "y" => "micrometer", "x" => "micrometer"))
            @test Cecelia.series_base(d) == d                       # not the `0/` array
            m = read_ome_metadata(d)
            @test m["SizeT"] == 180 && m["SizeZ"] == 8              # .zarray found at `0/`
            @test m["PhysicalSizeZ"] == 5.0
            @test m["TimeIncrement"] == 1.0                         # the placeholder, pre-sync

            Cecelia.sync_zarr_calibration!(d, Dict{String,Any}(
                "TimeIncrement" => 10.0, "TimeIncrementUnit" => "second"))
            @test read_ome_metadata(d)["TimeIncrement"] == 10.0     # NGFF half now lands
            z = JSON3.read(read(joinpath(d, ".zattrs"), String))
            @test z[:multiscales][1][:datasets][1][:coordinateTransformations][1][:scale][1] == 10.0
            @test read(joinpath(d, "0", ".zattrs"), String) == "{}" # array attrs untouched
        end
        # series layout still resolves to `0/` — the discriminator is the multiscales attr
        mktempdir() do d
            make_zarr(d; axes = ["t", "y", "x"], level_scales = [[2.5, 0.5, 0.5]],
                      units = Dict("t" => "second"))
            @test Cecelia.series_base(d) == joinpath(d, "0")
        end
        @test Cecelia.series_base(joinpath(tempdir(), "nope-$(rand(UInt32))")) isa String
    end

    # A new image written from a padded VERSION (crop of a drift-corrected store) inherits the source
    # IMAGE's SizeZ — 31 over a 35-plane store. `adopt_store_counts!` takes C/T/Z from the written
    # store and leaves calibration + unrelated keys alone.
    @testset "adopt_store_counts!" begin
        mktempdir() do d
            make_zarr(d; layout = :flat, axes = ["t", "c", "z", "y", "x"],
                      level_scales = [[1.0, 1.0, 2.0, 0.5, 0.5]], shape = [181, 4, 35, 468, 467])
            raw = Dict{String,Any}("meta" => Dict{String,Any}(
                "SizeZ" => 31, "SizeT" => 181, "SizeC" => 4, "PhysicalSizeZ" => 2.0,
                "crop_source_uid" => "abc123"))
            adopt_store_counts!(raw, d)
            @test raw["meta"]["SizeZ"] == 35
            @test raw["meta"]["SizeT"] == 181 && raw["meta"]["SizeC"] == 4
            @test raw["meta"]["PhysicalSizeZ"] == 2.0 && raw["meta"]["crop_source_uid"] == "abc123"
        end
        # a store with no readable metadata leaves the inherited counts as they were
        mktempdir() do d
            raw = Dict{String,Any}("meta" => Dict{String,Any}("SizeZ" => 31))
            adopt_store_counts!(raw, d)
            @test raw["meta"]["SizeZ"] == 31
        end
    end

    # ── Cross-language: the Julia and Python calibration stamps must agree ──
    # Calibration lives in two on-disk copies (NGFF `.zattrs`, OME-XML `<Pixels>`) and has two
    # writers that cannot call each other: Python `zarr_utils.write_calibration` (used by every
    # task runner) and Julia `sync_zarr_calibration!` (the importer + metadata editor). Each
    # therefore carries its own unit table and its own idea of which axis gets what. This is the
    # only thing that stops them drifting: same stale store, one stamped by each, byte-compared.
    @testset "calibration writers agree across languages" begin
        pyroot  = joinpath(dirname(dirname(dirname(@__DIR__))), "python")
        # `success` THROWS (IOError ENOENT) when there is no `python` on PATH at all — which is the
        # ordinary case for `julia --project test/runtests.jl` outside the pixi env, and it errored the
        # suite instead of skipping the way the next line intends.
        haspy   = try
            success(pipeline(addenv(`python -c "import ome_types, zarr, dask, cecelia"`,
                                    "PYTHONPATH" => pyroot);
                             stdout = devnull, stderr = devnull))
        catch
            false
        end
        if !haspy
            @test_skip "analysis-env Python (ome_types/zarr/dask) not importable"
        else
            mktempdir() do d
                a, b = joinpath(d, "py.ome.zarr"), joinpath(d, "jl.ome.zarr")
                script = joinpath(d, "fixture.py")
                write(script, """
import sys, numpy as np, dask.array as da, ome_types, zarr
import cecelia.utils.zarr_utils as zu, cecelia.utils.ome_xml_utils as ox
from cecelia.utils.dim_utils import DimUtils
XML = '''<?xml version="1.0" encoding="UTF-8"?>
<OME xmlns="http://www.openmicroscopy.org/Schemas/OME/2016-06">
  <Image ID="Image:0" Name="x"><Pixels ID="Pixels:0" DimensionOrder="XYZCT" Type="uint16"
    SizeT="3" SizeC="2" SizeZ="5" SizeY="4" SizeX="3"
    PhysicalSizeX="0.5" PhysicalSizeXUnit="\\u00b5m" PhysicalSizeY="0.5" PhysicalSizeYUnit="\\u00b5m"
    PhysicalSizeZ="2.0" PhysicalSizeZUnit="\\u00b5m" TimeIncrement="10.0" TimeIncrementUnit="s">
    <Channel ID="Channel:0:0" SamplesPerPixel="1"/><Channel ID="Channel:0:1" SamplesPerPixel="1"/>
    <MetadataOnly/></Pixels></Image></OME>'''
SHAPE = (3, 2, 5, 4, 3)
du = DimUtils(ome_types.from_xml(XML), use_channel_axis=True)
du.calc_image_dimensions(SHAPE)
for p in sys.argv[1:3]:
    zu.create_multiscales(da.from_array(np.zeros(SHAPE, dtype=np.uint16), chunks=SHAPE),
                          p, dim_utils=du, nscales=2)
    # Reproduce the shipped bug on BOTH stores: NGFF t back to the unit-less 1.0 placeholder and a
    # sidecar carrying someone else's numbers, exactly what a half-landed sync left behind.
    g = zarr.open_group(p, mode='a'); ms = g.attrs['multiscales']
    ms[0]['axes'] = [{k: v for k, v in ax.items() if not (ax['name'] == 't' and k == 'unit')}
                     for ax in ms[0]['axes']]
    for ds in ms[0]['datasets']:
        ds['coordinateTransformations'][0]['scale'][0] = 1.0
    g.attrs['multiscales'] = ms
    stale = ome_types.from_xml(XML)
    stale.images[0].pixels.physical_size_z = 99.0
    stale.images[0].pixels.time_increment  = 99.0
    ox.write_ome_xml(p, stale)
zu.write_calibration(sys.argv[1], du)     # the PYTHON stamp, on the first store only
""")
                @test success(pipeline(addenv(`python $script $a $b`, "PYTHONPATH" => pyroot);
                                       stdout = devnull, stderr = devnull))

                # the JULIA stamp, same calibration, on the second store
                Cecelia.sync_zarr_calibration!(b, Dict{String,Any}(
                    "PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5, "PhysicalSizeZ" => 2.0,
                    "PhysicalSizeUnit" => "micrometer",
                    "TimeIncrement" => 10.0, "TimeIncrementUnit" => "second"))

                # NGFF half — identical axes (incl. units) and identical per-level scales.
                # Compared field-by-field, not as raw JSON: the two writers emit the same keys in
                # different ORDER, which is meaningless to every reader.
                za, zb = (JSON3.read(read(joinpath(p, ".zattrs"), String))[:multiscales][1]
                          for p in (a, b))
                axkey(ms) = [(string(get(ax, :name, "")), string(get(ax, :type, "")),
                              string(get(ax, :unit, ""))) for ax in ms[:axes]]
                sckey(ms) = [(string(get(d, :path, "")),
                              collect(Float64, first(d[:coordinateTransformations])[:scale]))
                             for d in ms[:datasets]]
                @test axkey(za) == axkey(zb)
                @test sckey(za) == sckey(zb)
                # …and it is the RIGHT answer, not merely the same wrong one
                @test read_ome_metadata(a)["TimeIncrement"] == 10.0
                @test read_ome_metadata(a)["PhysicalSizeZ"] == 2.0

                # OME-XML half — same <Pixels> calibration attrs from both stamps
                for attr in ("PhysicalSizeX", "PhysicalSizeY", "PhysicalSizeZ",
                             "PhysicalSizeZUnit", "TimeIncrement", "TimeIncrementUnit")
                    vals = map((a, b)) do p
                        tag = match(r"<Pixels\b[^>]*>",
                                    read(joinpath(p, "OME", "METADATA.ome.xml"), String)).match
                        m = match(Regex(attr * "=\"([^\"]*)\""), tag)
                        isnothing(m) ? nothing : m.captures[1]
                    end
                    @test vals[1] == vals[2] != nothing
                end
                @test occursin("TimeIncrement=\"10.0\"",
                               read(joinpath(a, "OME", "METADATA.ome.xml"), String))
            end
        end
    end

    # ── _merge_zarr_meta_into_ccid!: overwrite=true is authoritative; false is fill-only ──
    @testset "merge fill-only vs overwrite" begin
        proj = create_project!(name = "meta-merge-$(rand(1000:9999))")
        s    = add_set!(proj; name = "set")
        # Simulate an ImageJ-corrected image: PhysicalSizeZ + the ccid-only PhysicalSizeZ_raw marker
        img  = add_image!(s; name = "img", meta = Dict{String,Any}(
            "PhysicalSizeZ" => 3.0, "PhysicalSizeZ_raw" => 0.6))

        # Fill-only backfill: existing keys survive, genuinely-missing ones get filled.
        Cecelia._merge_zarr_meta_into_ccid!(img,
            Dict{String,Any}("PhysicalSizeZ" => 0.6, "PhysicalSizeX" => 0.5); overwrite = false)
        r = init_object(proj.uid, img.uid)
        @test r.meta["PhysicalSizeZ"] == 3.0                     # NOT reverted to the raw 0.6
        @test r.meta["PhysicalSizeZ_raw"] == 0.6                 # marker NOT dropped
        @test r.meta["PhysicalSizeX"] == 0.5                     # filled (was absent)

        # Authoritative import merge: clears derived keys, takes the fresh read verbatim.
        Cecelia._merge_zarr_meta_into_ccid!(r,
            Dict{String,Any}("PhysicalSizeZ" => 0.6); overwrite = true)
        r2 = init_object(proj.uid, img.uid)
        @test r2.meta["PhysicalSizeZ"] == 0.6
        @test !haskey(r2.meta, "PhysicalSizeZ_raw")              # zombie marker cleared

        # A re-import whose saturation probe failed (or found a complete last timepoint) passes no
        # `saturation` / `partialTimepoint`: the previous store's records must not survive.
        commit_state!(r2) do raw
            m = Dict{String,Any}(String(k) => v for (k, v) in raw["meta"])
            m["saturation"] = Dict{String,Any}("channels" => [
                Dict{String,Any}("index" => 0, "saturated" => true, "zeroFrac" => 0.9)])
            m["partialTimepoint"] = Dict{String,Any}(
                "t" => 2, "emptyZ" => [1], "sizeZ" => 3, "trimmed" => false)
            raw["meta"] = m
        end
        @test haskey(init_object(proj.uid, img.uid).meta, "saturation")
        # …but a fill-only resync leaves them alone
        Cecelia._merge_zarr_meta_into_ccid!(init_object(proj.uid, img.uid),
            Dict{String,Any}("PhysicalSizeZ" => 0.6); overwrite = false)
        @test haskey(init_object(proj.uid, img.uid).meta, "saturation")
        Cecelia._merge_zarr_meta_into_ccid!(init_object(proj.uid, img.uid),
            Dict{String,Any}("PhysicalSizeZ" => 0.6); overwrite = true)
        r3 = init_object(proj.uid, img.uid)
        @test !haskey(r3.meta, "saturation")
        @test !haskey(r3.meta, "partialTimepoint")
        @test isempty(Cecelia.saturation_qc_findings(r3.meta))
        rm(proj.root; recursive = true)
    end

    # ── A re-import must NOT revert renamed channels ────────────────────────────────────────────
    # bioformats2raw always writes the vendor's own CH1..CHn into the store's omero labels, so the
    # fresh read never reproduces a rename — and saved task params reference channels by name.
    @testset "import keeps renamed channel names" begin
        proj = create_project!(name = "meta-chan-$(rand(1000:9999))")
        s    = add_set!(proj; name = "set")
        img  = add_image!(s; name = "img")

        # First import: nothing stored yet → take the fresh read.
        Cecelia._merge_zarr_meta_into_ccid!(img,
            Dict{String,Any}("SizeC" => 4,
                             "channel_names" => ["CH1", "CH2", "CH3", "CH4"]); overwrite = true)
        r = init_object(proj.uid, img.uid)
        @test channel_names(r) == ["CH1", "CH2", "CH3", "CH4"]

        # The user renames them (the API path).
        set_channel_names!(r, ["SHG", "nuc-GFP", "mem-TOM", "CD169-Kat"]; check_length = false)
        save!(r)

        # Re-import of the same source: same channel count → the renames survive, and the task
        # says so rather than reverting silently.
        logged = String[]
        Cecelia._merge_zarr_meta_into_ccid!(init_object(proj.uid, img.uid),
            Dict{String,Any}("SizeC" => 4,
                             "channel_names" => ["CH1", "CH2", "CH3", "CH4"]);
            overwrite = true, on_log = l -> push!(logged, l))
        r2 = init_object(proj.uid, img.uid)
        @test channel_names(r2) == ["SHG", "nuc-GFP", "mem-TOM", "CD169-Kat"]
        @test any(l -> occursin("Kept the existing channel names", l), logged)

        # A source whose channel count changed: the stored list cannot describe it → take the fresh
        # names (and stay silent, nothing was preserved).
        logged2 = String[]
        Cecelia._merge_zarr_meta_into_ccid!(r2,
            Dict{String,Any}("SizeC" => 2, "channel_names" => ["CH1", "CH2"]);
            overwrite = true, on_log = l -> push!(logged2, l))
        r3 = init_object(proj.uid, img.uid)
        @test channel_names(r3) == ["CH1", "CH2"]
        @test isempty(logged2)

        # Fill-only (resync) never touches channel names at all, whatever the count.
        Cecelia._merge_zarr_meta_into_ccid!(r3,
            Dict{String,Any}("channel_names" => ["nope", "nope2"]); overwrite = false)
        @test channel_names(init_object(proj.uid, img.uid)) == ["CH1", "CH2"]

        rm(proj.root; recursive = true)
    end

    # ── resync_ome_meta! end-to-end: fill-only into ccid, then push the merge back to the zarr ──
    @testset "resync_ome_meta! fill-only" begin
        proj = create_project!(name = "meta-resync-$(rand(1000:9999))")
        s    = add_set!(proj; name = "set")
        img  = add_image!(s; name = "img", meta = Dict{String,Any}(
            "PhysicalSizeZ" => 3.0, "PhysicalSizeZ_raw" => 0.6))   # ImageJ-corrected, ccid-only

        # Register a "default" zarr on disk carrying the RAW (pre-correction) calibration.
        zdir = joinpath(img_zero_dir(img), "img.ome.zarr")
        make_zarr(zdir; axes = ["z", "y", "x"], level_scales = [[0.6, 0.5, 0.5]],
                  units = Dict("x" => "micrometer", "y" => "micrometer", "z" => "micrometer"),
                  shape = [1, 8, 8])
        img.filepath["default"]         = "img.ome.zarr"
        img.filepath[VERSIONED_ACTIVE_KEY] = "default"
        save!(img)

        @test resync_ome_meta!(init_object(proj.uid, img.uid))
        r = init_object(proj.uid, img.uid)
        @test r.meta["PhysicalSizeZ"] == 3.0                     # correction survives resync
        @test r.meta["PhysicalSizeZ_raw"] == 0.6                 # marker survives
        @test r.meta["PhysicalSizeUnit"] == "micrometer"         # genuinely-missing field filled
        @test r.meta["PhysicalSizeX"] == 0.5
        # …and the ccid-only correction is pushed BACK into the store, so the two agree
        @test read_ome_metadata(zdir)["PhysicalSizeZ"] == 3.0
        rm(proj.root; recursive = true)
    end

    # ── resync_ome_meta! reads acquisition settings out of an .oir source (meta["acquisition"]) ──
    # The source is the real FV4000 settings document (test-data/acquisition/) wrapped in filler bytes,
    # the way an .oir stores it after the first frame.
    let oir_doc = normpath(joinpath(test_projects_dir(), "..", "acquisition",
                                    "oir_fv4000_3.2.1_imageProperties.xml"))
        if have_fixture(oir_doc)
            @testset "resync_ome_meta! fills acquisition settings from an .oir source" begin
                proj = create_project!(name = "meta-acq-$(rand(1000:9999))")
                s    = add_set!(proj; name = "set")
                src  = joinpath(proj.root, "source.oir")
                write(src, vcat(rand(UInt8, 4096), read(oir_doc), rand(UInt8, 2048)))
                img  = add_image!(s; name = "img", meta = Dict{String,Any}("ori_path" => src))
                zdir = joinpath(img_zero_dir(img), "img.ome.zarr")
                # The source's own stack: 181 frames × 4 channels × 31 planes (metadata only).
                make_zarr(zdir; axes = ["t", "c", "z", "y", "x"], level_scales = [[15.0, 1.0, 2.0, 0.5, 0.5]],
                          units = Dict("x" => "micrometer", "y" => "micrometer", "z" => "micrometer"),
                          shape = [181, 4, 31, 8, 8])
                img.filepath["default"]            = "img.ome.zarr"
                img.filepath[VERSIONED_ACTIVE_KEY] = "default"
                save!(img)

                @test resync_ome_meta!(init_object(proj.uid, img.uid))
                acq = init_object(proj.uid, img.uid).meta["acquisition"]
                @test acq["system"] == "FV4000"
                @test acq["brightZ"]["enabled"] == true
                @test [p["zFromStartUm"] for p in acq["brightZ"]["points"]] == [0.0, 60.0]
                @test acq["scanner"]["type"] == "Resonant"

                @test acq["readerVersion"] == Cecelia.ACQUISITION_READER_VERSIONS["oir"]
                # A reader still at version 1 (ims) is current, not re-read on every refresh; the .czi
                # reader is at 2 (technology, modes, camera), so a .czi read before it is re-read.
                @test !Cecelia._acquisition_outdated(Dict{String,Any}("source" => "ims", "system" => "LSM 780"))
                @test Cecelia._acquisition_outdated(Dict{String,Any}("source" => "czi", "system" => "LSM 780"))
                # Settings with no `source` predate the .czi reader: an .oir read, so outdated at v1.
                @test Cecelia._acquisition_outdated(Dict{String,Any}("system" => "FV4000"))
                @test acq["channels"][1]["emissionFilter"] == "BA410-455"

                # Settings from an older reader (no readerVersion, no filters) are re-read on resync…
                old = init_object(proj.uid, img.uid)
                stale = Dict{String,Any}("system" => "FV4000", "source" => "oir")
                old.meta["acquisition"] = stale
                save!(old)
                @test Cecelia._acquisition_outdated(stale)
                @test resync_ome_meta!(init_object(proj.uid, img.uid))
                @test init_object(proj.uid, img.uid).meta["acquisition"]["channels"][4]["emissionFilter"] == "ET720/60M"
                # …but with the source gone, the older settings stay and no reason is recorded.
                old = init_object(proj.uid, img.uid)
                old.meta["acquisition"] = stale
                save!(old)
                mv(src, src * ".away")
                @test resync_ome_meta!(init_object(proj.uid, img.uid))
                kept = init_object(proj.uid, img.uid).meta
                @test kept["acquisition"]["system"] == "FV4000" && !haskey(kept["acquisition"], "channels")
                @test !haskey(kept, "acquisitionMissing")
                mv(src * ".away", src)
                @test resync_ome_meta!(init_object(proj.uid, img.uid))   # back to the current reader

                # Fill-only: a second resync keeps what is there, even once the source is gone.
                rm(src)
                @test resync_ome_meta!(init_object(proj.uid, img.uid))
                @test init_object(proj.uid, img.uid).meta["acquisition"]["system"] == "FV4000"

                # A re-import (overwrite) whose read found no settings drops the old source's.
                Cecelia._merge_zarr_meta_into_ccid!(init_object(proj.uid, img.uid),
                    Dict{String,Any}("SizeC" => 1); overwrite = true)
                @test !haskey(init_object(proj.uid, img.uid).meta, "acquisition")

                # A z-projection of it keeps ori_path but not the stack: the per-depth ramp must not
                # be attached to a single plane.
                proj_img = add_image!(s; name = "zproj", meta = Dict{String,Any}("ori_path" => src))
                write(src, vcat(rand(UInt8, 4096), read(oir_doc)))
                pdir = joinpath(img_zero_dir(proj_img), "img.ome.zarr")
                make_zarr(pdir; axes = ["t", "c", "z", "y", "x"], level_scales = [[15.0, 1.0, 2.0, 0.5, 0.5]],
                          units = Dict("x" => "micrometer", "y" => "micrometer", "z" => "micrometer"),
                          shape = [181, 4, 1, 8, 8])
                proj_img.filepath["default"]            = "img.ome.zarr"
                proj_img.filepath[VERSIONED_ACTIVE_KEY] = "default"
                save!(proj_img)
                @test resync_ome_meta!(init_object(proj.uid, proj_img.uid))
                @test !haskey(init_object(proj.uid, proj_img.uid).meta, "acquisition")
                @test init_object(proj.uid, proj_img.uid).meta["acquisitionMissing"]["reason"] == "other-stack"

                # A time-lapse stopped early: the file keeps the planned 181 frames, the store has 60.
                # Same acquisition — attached, with the frames actually acquired.
                short = add_image!(s; name = "short", meta = Dict{String,Any}("ori_path" => src))
                sdir = joinpath(img_zero_dir(short), "img.ome.zarr")
                make_zarr(sdir; axes = ["t", "c", "z", "y", "x"], level_scales = [[15.0, 1.0, 2.0, 0.5, 0.5]],
                          units = Dict("x" => "micrometer", "y" => "micrometer", "z" => "micrometer"),
                          shape = [60, 4, 31, 8, 8])
                short.filepath["default"]            = "img.ome.zarr"
                short.filepath[VERSIONED_ACTIVE_KEY] = "default"
                save!(short)
                @test resync_ome_meta!(init_object(proj.uid, short.uid))
                sm = init_object(proj.uid, short.uid).meta
                @test sm["acquisition"]["timelapse"]["acquired"] == 60
                @test round(Int, sm["acquisition"]["timelapse"]["count"]) == 181
                @test !haskey(sm, "acquisitionMissing")

                # Why not, when not: a format with no reader, and a source that is gone
                zm = Dict{String,Any}("SizeC" => 1)
                @test !Cecelia._recover_acquisition_settings!(zm, "/data/raw.nd2", proj.root)
                @test zm["acquisitionMissing"] == Dict{String,Any}("reason" => "format", "ext" => ".nd2")
                zm = Dict{String,Any}("SizeC" => 1)     # .czi has a reader: past the gate, then gone
                @test !Cecelia._recover_acquisition_settings!(zm, joinpath(proj.root, "gone.czi"), proj.root)
                @test zm["acquisitionMissing"]["reason"] == "source"
                zm = Dict{String,Any}("SizeC" => 1)
                @test !Cecelia._recover_acquisition_settings!(zm, joinpath(proj.root, "gone.oir"), proj.root)
                @test zm["acquisitionMissing"]["reason"] == "source"
                @test_throws ArgumentError Cecelia._acquisition_missing("typo", "/x.oir")
                # a time projection (one frame of 181) is not this stack
                zm = Dict{String,Any}("SizeC" => 4, "SizeZ" => 31, "SizeT" => 1)
                write(src, vcat(rand(UInt8, 4096), read(oir_doc)))
                @test !Cecelia._recover_acquisition_settings!(zm, src, proj.root)
                @test zm["acquisitionMissing"]["reason"] == "other-stack"

                # A registered stack's ori_path is only the reference cycle's file: resync must not
                # attach that one file's settings to every channel.
                write(src, vcat(rand(UInt8, 4096), read(oir_doc)))
                reg = init_object(proj.uid, img.uid)
                reg.meta["register_reference_uid"] = "ref"
                save!(reg)
                @test resync_ome_meta!(init_object(proj.uid, img.uid))
                @test !haskey(init_object(proj.uid, img.uid).meta, "acquisition")
                @test init_object(proj.uid, img.uid).meta["acquisitionMissing"]["reason"] == "registered"
                rm(proj.root; recursive = true)
            end
        else
            @test_skip "acquisition fixture missing"
        end
    end

    # ── resync_ome_meta! repairs a flat store whose NGFF calibration never landed ──
    # The shipped case: the 8-bit import wrote a flat store, `sync_zarr_calibration!` silently
    # skipped its NGFF half, and the store ended up disagreeing with its own OME-XML. ccid.json
    # has the right number, so resync is the repair path — no re-import.
    @testset "resync_ome_meta! repairs a stale flat store" begin
        proj = create_project!(name = "meta-flat-$(rand(1000:9999))")
        s    = add_set!(proj; name = "set")
        img  = add_image!(s; name = "img", meta = Dict{String,Any}(
            "TimeIncrement" => 10.0, "TimeIncrementUnit" => "second",
            "PhysicalSizeUnit" => "micrometer"))

        zdir = joinpath(img_zero_dir(img), "img.ome.zarr")
        make_zarr(zdir; layout = :flat, axes = ["t", "y", "x"],
                  level_scales = [[1.0, 0.5, 0.5]], shape = [180, 8, 8],
                  units = Dict("t" => "second", "x" => "micrometer", "y" => "micrometer"),
                  planes = [(z = 0, t = 1, dt = 0.0, unit = "s")])
        img.filepath["default"]            = "img.ome.zarr"
        img.filepath[VERSIONED_ACTIVE_KEY] = "default"
        save!(img)

        @test read_ome_metadata(zdir)["TimeIncrement"] == 1.0     # stale placeholder, pre-repair
        @test resync_ome_meta!(init_object(proj.uid, img.uid))
        @test read_ome_metadata(zdir)["TimeIncrement"] == 10.0    # NGFF now matches ccid
        @test occursin("TimeIncrement=\"10.0\"",
                       read(joinpath(zdir, "OME", "METADATA.ome.xml"), String))
        @test init_object(proj.uid, img.uid).meta["TimeIncrement"] == 10.0  # ccid untouched
        rm(proj.root; recursive = true)
    end

    # ── ensure_saturation_meta!: an image imported before the probe gets it on first call ──
    # Real integer store (ZARRFMT/ZV2img), copied into a throwaway project — runs the import's own
    # `saturation_run.py`, persists through the fill-only meta write, and does it only once.
    @testset "ensure_saturation_meta! backfills via the import probe" begin
        src = fixture_path("ZARRFMT", "0", "ZV2img", "ccidImage.ome.zarr")
        if !have_fixture(src)
            @test_skip "ZARRFMT fixture missing"
        else
            proj = create_project!(name = "sat-backfill-$(rand(1000:9999))")
            s    = add_set!(proj; name = "set")
            img  = add_image!(s; name = "img", meta = Dict{String,Any}("SizeT" => 1))
            cp(src, joinpath(img_zero_dir(img), "img.ome.zarr"))
            img.filepath["default"]            = "img.ome.zarr"
            img.filepath[VERSIONED_ACTIVE_KEY] = "default"
            save!(img)

            r0 = init_object(proj.uid, img.uid)
            @test !haskey(r0.meta, "saturation")
            @test isempty(Cecelia.img_cleanup_facts(r0)["channels"])   # nothing measured yet
            # probes once and persists
            @test Cecelia.ensure_saturation_meta!(r0)
            r1 = init_object(proj.uid, img.uid)
            @test haskey(r1.meta, "saturation")
            chans = r1.meta["saturation"]["channels"]
            @test !isempty(chans) && all(ch -> haskey(ch, "zeroFrac"), chans)
            # per-plane profile, one entry per depth / per frame
            @test all(ch -> ch["profile"]["byZ"]["p99"] isa AbstractVector, chans)
            @test length(chans[1]["profile"]["byT"]["p99"]) == 3     # the store's 3 frames
            # range and noise floor per channel, from the same histogram
            @test all(ch -> ch["range"]["max"] == ch["topValue"], chans)
            @test all(ch -> length(ch["range"]["hist"]["counts"]) == 32, chans)
            @test all(ch -> haskey(ch["noise"], "snr"), chans)
            # kinds = intensity_utils.FLOOR_KINDS
            @test all(ch -> ch["floor"]["kind"] in ("photon-counted", "clipped", "indeterminate", "none"), chans)
            # the facts line reads it straight back — one entry per probed channel, a number each
            facts = Cecelia.img_cleanup_facts(r1)
            @test length(facts["channels"]) == length(chans)
            @test all(c -> c["zeroPct"] isa Real && c["clippedPct"] isa Real, facts["channels"])
            @test isempty(facts["drift"])                        # drift correction never ran
            @test r1.meta["SizeT"] == 1                          # fill-only: other meta untouched
            @test all(c -> haskey(c, "profile"), facts["channels"])
            # already present → no second probe
            @test !Cecelia.ensure_saturation_meta!(r1)
            # probed before profiles existed → re-probed, the key replaced, other meta kept
            Cecelia.commit_state!(r1) do raw
                m = Dict{String,Any}(String(k) => v for (k, v) in raw["meta"])
                m["saturation"] = Dict{String,Any}("channels" => [
                    Dict{String,Any}(String(k) => v for (k, v) in ch if String(k) ∉ Cecelia.SATURATION_CURRENT_KEYS)
                    for ch in m["saturation"]["channels"]])
                raw["meta"] = m
            end
            r2 = init_object(proj.uid, img.uid)
            @test !haskey(r2.meta["saturation"]["channels"][1], "profile")
            @test Cecelia.ensure_saturation_meta!(r2)
            r3 = init_object(proj.uid, img.uid)
            @test all(k -> haskey(r3.meta["saturation"]["channels"][1], k), Cecelia.SATURATION_CURRENT_KEYS)
            @test r3.meta["SizeT"] == 1
            rm(proj.root; recursive = true)
        end
    end

    # ── a last timepoint the acquisition never finished ────────────────────────────────────────────
    @testset "partial_timepoint_qc_findings — info when dropped, warn when still there" begin
        pt(trimmed) = Dict{String,Any}("partialTimepoint" => Dict{String,Any}(
            "t" => 19, "emptyZ" => collect(14:25), "sizeZ" => 26, "trimmed" => trimmed))
        dropped = Cecelia.partial_timepoint_qc_findings(pt(true))
        @test length(dropped) == 1
        @test dropped[1]["code"] == "import.partial_timepoint_dropped"
        @test dropped[1]["level"] == "info"
        @test occursin("12 of 26", dropped[1]["long"])
        kept = Cecelia.partial_timepoint_qc_findings(pt(false))
        @test kept[1]["code"] == "import.partial_timepoint"
        @test kept[1]["level"] == "warn"
        @test occursin("12 of 26", kept[1]["short"])
        @test kept[1]["detail"]["t"] == 19
        # complete, cleared by a clean re-import (`nothing`), or never checked → nothing to say
        @test isempty(Cecelia.partial_timepoint_qc_findings(Dict{String,Any}()))
        @test isempty(Cecelia.partial_timepoint_qc_findings(Dict{String,Any}("partialTimepoint" => nothing)))
    end

    # ── _apply_partial_timepoint!: the trim on a copy of the real bioformats2raw store ─────────────
    @testset "_apply_partial_timepoint! drops the last timepoint, or keeps it on request" begin
        src = fixture_path("ZARRFMT", "0", "ZV2img", "ccidImage.ome.zarr")
        if !have_fixture(src)
            @test_skip "ZARRFMT fixture missing"
        else
            pt = Dict{String,Any}("t" => 2, "emptyZ" => [1, 2], "sizeZ" => 3)
            for keep in (false, true)
                mktempdir() do tmp
                    store = joinpath(tmp, "img.ome.zarr")
                    cp(src, store)
                    meta = Cecelia.read_ome_metadata(joinpath(store, "0"))
                    @test meta["SizeT"] == 3
                    Cecelia._apply_partial_timepoint!(meta, pt, joinpath(store, "0"), store, tmp, keep)
                    rec = meta["partialTimepoint"]
                    @test rec["emptyZ"] == [1, 2]
                    @test rec["trimmed"] === !keep
                    @test meta["SizeT"] == (keep ? 3 : 2)
                    # the store itself agrees: OME-XML SizeT and the array shape
                    @test Cecelia.read_ome_metadata(joinpath(store, "0"))["SizeT"] == (keep ? 3 : 2)
                    za = JSON3.read(read(joinpath(store, "0", "0", ".zarray"), String))
                    @test za[:shape][1] == (keep ? 3 : 2)
                end
            end
            # a complete last timepoint records nothing (the import merge clears an old record —
            # "merge fill-only vs overwrite")
            meta = Dict{String,Any}("SizeT" => 3)
            Cecelia._apply_partial_timepoint!(meta, nothing, "", "", "", false)
            @test meta == Dict{String,Any}("SizeT" => 3)
        end
    end

    # ── img_cleanup_facts: what get_image_info shows, no verdict (CLEANUP_FACTS_PLAN D1) ────────────
    @testset "img_cleanup_facts — per channel zero/clipped, per drift run the excursion" begin
        proj = create_project!(name = "cleanup-facts-$(rand(1000:9999))")
        s    = add_set!(proj; name = "set")
        sat  = Dict{String,Any}("channels" => [
            # clipped: the detector saw a pile-up → clipped % of SIGNAL voxels
            Dict{String,Any}("index" => 0, "zeroFrac" => 0.93, "saturated" => true, "clippedSignalFrac" => 0.0123),
            # clean: a one-voxel "pile-up" the detector rejected reads 0, not the noise fraction
            Dict{String,Any}("index" => 1, "zeroFrac" => 0.0, "saturated" => false, "clippedSignalFrac" => 3e-6),
            # imported before the sparsity fields: not measured, not 0
            Dict{String,Any}("index" => 2, "saturated" => false)])
        img = add_image!(s; name = "img", meta = Dict{String,Any}("saturation" => sat,
                         "PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5))
        set_channel_names!(img, ["GFP", "CFP"]; check_length = false)
        save!(img)

        f = Cecelia.img_cleanup_facts(img)
        c = f["channels"]
        @test [x["name"] for x in c] == ["GFP", "CFP", "Channel 3"]   # unnamed channel falls back
        @test c[1]["zeroPct"] == 93.0 && c[1]["clippedPct"] == 1.23
        @test c[2]["zeroPct"] == 0.0  && c[2]["clippedPct"] == 0.0
        @test c[3]["zeroPct"] === nothing && c[3]["clippedPct"] === nothing
        @test isempty(f["drift"])

        # a probe stored before `floor` guessed "background clipped at 0" from the zero fraction alone:
        # passed on as what it measured; with `floor`, the probe's own reason passes through
        old_noise = Dict{String,Any}("snr" => nothing, "untestable" => "background clipped at 0")
        @test Cecelia._noise_without_guessed_cause(old_noise, nothing)["untestable"] ==
              "most voxels are 0 (refresh metadata for why)"
        @test Cecelia._noise_without_guessed_cause(old_noise, Dict("kind" => "clipped"))["untestable"] ==
              "background clipped at 0"
        @test Cecelia._noise_without_guessed_cause(nothing, nothing) === nothing

        # one entry per drift output, from its QC sidecar; µm from the pixel size
        write_qc(img, "cleanupImages.driftCorrect", "driftCorrected", Dict{String,Any}[];
                 metrics = Dict{String,Any}("maxDriftPx" => 35.6))
        write_qc(img, "cleanupImages.afCorrect", "afCorrected", Dict{String,Any}[];
                 metrics = Dict{String,Any}("maxDriftPx" => 99.0))      # not a drift run → ignored
        d = only(Cecelia.img_cleanup_facts(img)["drift"])
        @test d["valueName"] == "driftCorrected" && d["maxDriftPx"] == 35.6 && d["maxDriftUm"] == 17.8

        # uncalibrated image: px only, never px relabelled as µm
        img2 = add_image!(s; name = "img2", meta = Dict{String,Any}())
        write_qc(img2, "cleanupImages.driftCorrect", "driftCorrected", Dict{String,Any}[];
                 metrics = Dict{String,Any}("maxDriftPx" => 4.0))
        f2 = Cecelia.img_cleanup_facts(img2)
        @test isempty(f2["channels"])
        @test only(f2["drift"])["maxDriftUm"] === nothing
        rm(proj.root; recursive = true)
    end
end

@testset "QC framework" begin
    # ── The QC copy catalog (app/src/qc/text.jl → QC_TEXT) ────────────────────────────────────
    #
    # QC prose used to live inline in the analysis functions, which made it the least reviewable
    # copy in the app. It now sits in one table; these pin the contract that table has to keep.
    @testset "copy catalog" begin
        @test length(Cecelia.QC_TEXT) > 15

        # Placeholders are filled from keywords, and the emitted `code` is independent of the
        # catalog key — the two cases the `key` argument exists for.
        f = Cecelia.qc_finding("warn", "drift.canvas_expansion";
                               key = "output.canvas_expansion", pct = 42)
        @test f["code"] == "drift.canvas_expansion"
        @test f["short"] == "Output canvas grew +42% in XY"

        # Loud failures, not a user-visible "{channel}".
        @test_throws ErrorException Cecelia.qc_text("no.such.key")
        @test_throws ErrorException Cecelia.qc_text("output.canvas_expansion")  # missing `pct`

        # House style (docs/UI.md): `short` is a fragment, `long` is a sentence. Checked here
        # because the frontend ratchet cannot see Julia strings.
        bad_short = [k for (k, v) in Cecelia.QC_TEXT if occursin(r"[^.]\.$", v.short)]
        @test isempty(bad_short)
        no_period = [k for (k, v) in Cecelia.QC_TEXT if !endswith(v.long, ".")]
        @test isempty(no_period)

        # Every placeholder the catalog uses must be one a caller actually passes; a typo'd
        # `{metrics}` would otherwise only surface when that finding fires in production.
        KNOWN = Set(["channel", "pct", "unit", "dims", "metric", "value", "dir", "median",
                     "count", "min", "tiles", "suggest",
                     # combined findings (multi-channel roll-ups): `n` count, `s` plural suffix,
                     # `channels` comma-joined list — see import.photon_limited
                     "n", "s", "channels", "n_all",
                     # correction staleness: `scope` is "labels" or "tracks" — see
                     # correction.stale_artefacts
                     "scope",
                     # motif discovery (behaviour.motif_discovery) — see qc/text.jl
                     # motif.resolution_choice
                     "resolution", "numClasses", "medianConfidence", "boundaryFraction",
                     # HMM fit (behaviour.hmm_states) — hmm.not_converged
                     "iterations",
                     # claim checks (claim_checks.jl) — `pop` population path, `kind` "segment" /
                     # "tracking", `attr` the unit attribute, `variable` a flattened record key,
                     # `measure` the claim's measure, `n_images` images in scope, `p` a p-value floor
                     "pop", "kind", "attr", "variable", "measure", "n_images", "p", "imgs", "what",
                     # gating QC (qc_gating.jl) — `column` a gate column the image's table lacks
                     "column",
                     # Immunemap download (immunemap_fetch_qc_findings) — the file's and Immunemap's
                     # voxel size — see import.immunemap_spacing
                     "file", "published",
                     # acquisition check (acq_check.jl) — `snr` shot-noise SNR, `base` the movie's
                     # median shared-structure r, `typical` the set's median for a movie out of line
                     "snr", "base", "typical",
                     # its verdict steps (acq.step.*) — `whats` every finding's `what`, listed
                     "whats",
                     # the set's noun, "movie(s)" only when every member is a time-lapse, else
                     # "image(s)" — acq_check.jl, every acq.* finding
                     "item", "items",
                     # tracking several pops in one run (bayesian_tracking `_tracking_qc!`) — the
                     # picked pops that formed no tracks, see tracking.no_tracks_pops
                     "pops",
                     # claim checks over groups of images (claim_checks.jl) — `group` the compared
                     # attribute(s), `design` the experiment design's group or replicate
                     "group", "design",
                     # an interval read from an irregular series' steady part
                     # (metadata.frame_interval_irregular) — the interval, the deviating timepoints
                     "interval", "frames",
                     # a claim made from a lead (claim.lead_same_replicates) — which replicates it shares with it
                     "which",
                     # segmentation sizes (seg.diameter_mismatch) — the Diameter the run was given
                     "given",
                     # a paired test on part of the units (stats.partly_paired) — the units in the plot
                     "total"])
        unknown = [m.captures[1] for (_, v) in Cecelia.QC_TEXT
                   for m in eachmatch(r"\{(\w+)\}", v.short * " " * v.long)
                   if !(m.captures[1] in KNOWN)]
        @test isempty(unknown)

        # The inputs are persisted, not just the output — that's what read-time rendering needs.
        g = Cecelia.qc_finding("info", "hmm.dominant_state"; pct = 91)
        @test g["key"] == "hmm.dominant_state" && g["subs"]["pct"] == 91
    end

    # ── Read-time rendering ───────────────────────────────────────────────────────────────────
    #
    # The point of the catalog: fixing a wording should reach QC that is ALREADY on disk, without
    # re-running the analysis that produced it. (And, later, a locale switch does the same.)
    @testset "findings re-render on read" begin
        img = CciaImage(; dir = mktempdir())
        write_qc(img, "behaviour.hmmStates", "default",
                 [Cecelia.qc_finding("info", "hmm.dominant_state"; pct = 91)])

        @test read_qc(img, "behaviour.hmmStates", "default")["findings"][1]["short"] ==
              "One state holds 91% of cells"

        # Edit the catalog; the banked file on disk is NOT rewritten.
        orig = Cecelia.QC_TEXT["hmm.dominant_state"]
        try
            Cecelia.QC_TEXT["hmm.dominant_state"] =
                (short = "{pct}% of cells in one state", long = orig.long)
            doc = read_qc(img, "behaviour.hmmStates", "default")
            @test doc["findings"][1]["short"] == "91% of cells in one state"
            # Symbol access is what lab_log_context/qc_cohort use — must survive the rebuild.
            @test String(get(doc["findings"][1], :short, "")) == "91% of cells in one state"
            @test get(doc, :funName, "") == "behaviour.hmmStates"
        finally
            Cecelia.QC_TEXT["hmm.dominant_state"] = orig
        end

        # A catalog entry that disappears must fall back to the stored snapshot, not blow up the
        # read — this is a data path shared by every image in the payload.
        saved = Cecelia.QC_TEXT["hmm.dominant_state"]
        try
            delete!(Cecelia.QC_TEXT, "hmm.dominant_state")
            @test read_qc(img, "behaviour.hmmStates", "default")["findings"][1]["short"] ==
                  "One state holds 91% of cells"
        finally
            Cecelia.QC_TEXT["hmm.dominant_state"] = saved
        end
    end

    @testset "pre-catalog sidecars are read unchanged" begin
        # Findings banked before the catalog carry no `key`; they must pass through verbatim.
        img = CciaImage(; dir = mktempdir())
        write_qc(img, "mycat.myTask", "default",
                 [qc_finding("warn", "legacy.code", "Old short", "Old long.")])
        doc = read_qc(img, "mycat.myTask", "default")
        @test doc["findings"][1]["short"] == "Old short"
        @test doc["findings"][1]["long"] == "Old long."
        @test !haskey(doc["findings"][1], :key)
    end

    @testset "sidecar round-trip" begin
        img = CciaImage(; dir = mktempdir())
        f = qc_finding("warn", "demo.code", "short text", "long text"; detail = Dict("k" => 1))
        @test f["level"] == "warn" && f["code"] == "demo.code"

        p = write_qc(img, "cleanupImages.driftCorrect", "driftCorrected", [f];
                     source = Dict("shape" => [1, 2, 3]))
        @test isfile(p)
        @test occursin(joinpath("qc", "cleanupImages.driftCorrect", "driftCorrected.json"), p)

        doc = read_qc(img, "cleanupImages.driftCorrect", "driftCorrected")
        @test length(doc["findings"]) == 1
        @test doc["findings"][1]["code"] == "demo.code"

        all = read_all_qc(img)
        @test haskey(all, "cleanupImages.driftCorrect/driftCorrected")

        # no-value_name → falls back to the default key
        write_qc(img, "some.task", "", Dict{String,Any}[])
        @test isfile(qc_path(img, "some.task", VERSIONED_DEFAULT_VAL))
    end

    @testset "canvas-expansion check" begin
        order = "TCZYX"
        # fHqhyb: XY +42%/+21% → flagged; Z doubling is ignored
        bad = qc_canvas_expansion([94, 4, 13, 512, 512], [94, 4, 26, 728, 618], order)
        @test bad !== nothing && bad["code"] == "output.canvas_expansion"
        # LUkCpP (normal): XY +6%/+3% → not flagged even though Z grew +46%
        @test qc_canvas_expansion([64, 4, 13, 512, 512], [64, 4, 19, 541, 527], order) === nothing
    end

    @testset "drift findings" begin
        base = Dict{String,Any}("dimOrder" => "TCZYX", "shiftAxes" => ["Z", "Y", "X"])
        smooth = [[0.0, 1.0, 1.0] for _ in 1:20]
        spiky  = copy(smooth); spiky[16] = [0.0, 120.0, 90.0]   # jump at frame 16

        # bad ref: canvas ballooned AND a spike → both findings
        meta_bad = merge(base, Dict("sourceShape" => [20, 4, 13, 512, 512],
                                    "outputShape" => [20, 4, 26, 728, 618], "shifts" => spiky))
        fb, _, _ = Cecelia._drift_qc_findings(meta_bad)
        codes = Set(f["code"] for f in fb)
        @test "drift.canvas_expansion" in codes
        @test "drift.jump" in codes
        jump = first(f for f in fb if f["code"] == "drift.jump")
        @test jump["detail"]["atT"] == 15                       # 0-based frame index of the spike

        # good ref: modest canvas, smooth trajectory → no findings
        meta_ok = merge(base, Dict("sourceShape" => [20, 4, 13, 512, 512],
                                   "outputShape" => [20, 4, 19, 541, 527], "shifts" => smooth))
        fo, _, _ = Cecelia._drift_qc_findings(meta_ok)
        @test isempty(fo)

        # A sidecar written before the residual existed carries no `residualRms`. It must not be
        # read as a perfect registration — no finding, and no metric either (a banked 0 would drag
        # the cohort median toward "everything registered").
        @test !haskey(Cecelia._drift_qc_metrics(meta_ok, [20, 4, 13, 512, 512],
                                                [20, 4, 19, 541, 527]), "residualPx")
    end

    @testset "drift reliability findings" begin
        # The registration disagreeing with ITSELF. This is the one check that can tell a broken
        # registration from a movie that genuinely moved a lot — the other two read the trajectory
        # and cannot. Numbers are the measured ones: every movie that registered on this machine
        # sat at 0.13–0.39 px, `4kS67f/fHqhyb` at 24 px.
        base = Dict{String,Any}("dimOrder" => "TCZYX", "shiftAxes" => ["Z", "Y", "X"],
                                "sourceShape" => [20, 4, 13, 512, 512],
                                "outputShape" => [20, 4, 19, 541, 527],
                                "shifts" => [[0.0, 1.0, 1.0] for _ in 1:20])

        good = merge(base, Dict("residualRms" => 0.39, "residualP90" => 0.5,
                                "nPairs" => 57, "nRejected" => 0))
        @test isempty(Cecelia._drift_qc_findings(good)[1])

        bad = merge(base, Dict("residualRms" => 24.3, "residualP90" => 12.6,
                               "nPairs" => 57, "nRejected" => 8))
        fb = Cecelia._drift_qc_findings(bad)[1]
        unrel = first(f for f in fb if f["code"] == "drift.unreliable")
        @test unrel["level"] == "warn"
        @test unrel["detail"]["nRejected"] == 8
        @test occursin("24.3", unrel["short"])

        # Frames no measurement survived for: their position is predicted, and the sidecar says so.
        gappy = merge(good, Dict("interpolated" => [4, 9]))
        fg = Cecelia._drift_qc_findings(gappy)[1]
        interp = first(f for f in fg if f["code"] == "drift.unregistered_frames")
        @test interp["detail"]["frames"] == [4, 9]
        @test occursin("2 frame", interp["short"])

        # Metrics: the cohort-comparable numbers, and only the ones actually measured.
        m = Cecelia._drift_qc_metrics(bad, [20, 4, 13, 512, 512], [20, 4, 19, 541, 527])
        @test m["residualPx"] == 24.3
        @test m["canvasExpansion"] > 1.0
        @test m["framesInterpolated"] == 0
        # everything the cohort pass is told to aggregate must actually be banked, EXCEPT the
        # rigid-only metric (`maxAngleDeg`) — a translation run has no rotation to measure, so its
        # absence here is the "not measured" discipline `residualPx` follows too. The rigid case
        # is exercised in the "drift rigid findings" testset below.
        for k in Cecelia.COHORT_METRICS["cleanupImages.driftCorrect"]
            k in ("maxAngleDeg", "smoothedAwayPx") && continue   # the latter: drift_motion_smoothed.jl
            @test haskey(m, k)
        end
    end

    @testset "drift rigid findings" begin
        # A rigid trajectory carries an `angles` field. Its `interpolated` frames are ones whose
        # rotation exceeded the cap and were predicted from neighbours — a different action for
        # the user than a translation run's lost-lock frames, so a different finding code, and a
        # detail block that names the cap so the QC badge can explain itself without the reader
        # opening the sidecar. `maxAngleDeg` becomes a cohort metric on this run.
        base = Dict{String,Any}("dimOrder" => "TCZYX", "shiftAxes" => ["Y", "X"],
                                "sourceShape" => [20, 4, 1, 512, 512],
                                "outputShape" => [20, 4, 1, 541, 527],
                                "shifts"      => [[0.5, 0.5] for _ in 1:20],
                                "angles"      => [0.05 * t for t in 0:19],
                                "maxAngleDeg" => 0.95,
                                "maxAngleCap" => 5.0)
        # clean rigid run — no interpolated, no findings other than any translation-side ones
        clean = base
        fc, _, _ = Cecelia._drift_qc_findings(clean)
        @test !any(f -> f["code"] == "drift.rotation.capped", fc)

        # capped rigid run — some frames rejected; the finding code names the rigid path and
        # carries the cap value so a reader knows what threshold was hit
        capped = merge(base, Dict("interpolated" => [3, 12],
                                  "maxAngleDeg" => 12.4))
        fk, _, _ = Cecelia._drift_qc_findings(capped)
        cap = first(f for f in fk if f["code"] == "drift.rotation.capped")
        @test cap["level"] == "warn"
        @test cap["detail"]["frames"] == [3, 12]
        @test cap["detail"]["maxAngleCap"] == 5.0
        @test cap["detail"]["maxAngleDeg"] == 12.4
        # a rigid run must NEVER emit the translation-side unregistered_frames code for the same
        # `interpolated` field — the two codes are mutually exclusive by construction
        @test !any(f -> f["code"] == "drift.unregistered_frames", fk)

        # Metrics: the rigid run banks `maxAngleDeg` alongside the translation metrics
        m = Cecelia._drift_qc_metrics(capped, [20, 4, 1, 512, 512], [20, 4, 1, 541, 527])
        @test m["maxAngleDeg"] == 12.4
        @test m["canvasExpansion"] > 1.0
        # And the CATALOG carries the code, so the QC badge can render its message. Same rule the
        # frontend's `qc.ts` checks — a code without a catalog entry becomes a blank pill.
        @test haskey(Cecelia.QC_TEXT, "drift.rotation.capped")
    end

    @testset "OIR companion-file staging" begin
        # REAL Olympus naming: the registered file already ends in _NNNN.oir and companions are
        # EXTENSIONLESS <mainstem>_00001, _00002, … (this is what shipped broken — only the main
        # matched, so bioformats saw a fraction of the timepoints).
        real = ["M1a-res_0001.oir", "M1a-res_0001_00001", "M1a-res_0001_00002", "M1a-res_0001_00045",
                "M1a-res_0002.oir",           # a DIFFERENT acquisition — must NOT be grabbed
                "M1a-res_0001_notes.txt"]     # non-numeric sibling — excluded
        @test Set(Cecelia._companion_files(real, "M1a-res_0001.oir")) ==
              Set(["M1a-res_0001.oir", "M1a-res_0001_00001", "M1a-res_0001_00002", "M1a-res_0001_00045"])

        # extensioned companions (Img.oir + Img_00001.oir …); sibling Img2 / non-numbered excluded
        names = ["Img.oir", "Img_00001.oir", "Img_00002.oir",
                 "Img2.oir", "Img_processed.oir", "Other.oir", "notes.txt"]
        @test Set(Cecelia._companion_files(names, "Img.oir")) ==
              Set(["Img.oir", "Img_00001.oir", "Img_00002.oir"])
        # regex metacharacters in the stem (the `basal+NECA` bug): literal match, no injection
        plus = ["basal+NECA.oir", "basal+NECA_00001", "basal+NECB.oir"]
        @test Set(Cecelia._companion_files(plus, "basal+NECA.oir")) ==
              Set(["basal+NECA.oir", "basal+NECA_00001"])
        # single self-contained file → just itself
        @test Cecelia._companion_files(["a.tif", "b.tif"], "a.tif") == ["a.tif"]

        # chunked yielding copy is byte-identical (incl. a size that isn't a chunk multiple)
        src = tempname(); dst = tempname()
        data = rand(UInt8, 3 * 1024 * 1024 + 777)
        write(src, data)
        copied = Ref(0)
        Cecelia._copy_file_yielding(src, dst; chunk = 1024 * 1024, on_bytes = n -> (copied[] += n))
        @test read(dst) == data
        @test copied[] == length(data)
        rm(src; force = true); rm(dst; force = true)
    end

    @testset "import metrics" begin
        # base import metric — present for EVERY import (from SizeC/SizeZ/SizeT). An odd channel
        # count or dimensionality vs cohort peers means the wrong file was imported.
        bm = Cecelia.import_metrics(Dict{String,Any}("SizeC" => 4, "SizeZ" => 13, "SizeT" => 20))
        @test bm == Dict{String,Any}("nChannels" => 4, "nZ" => 13, "nT" => 20)
        @test Cecelia.import_metrics(Dict{String,Any}()) === nothing

        # partial metadata: only the keys that are present are banked
        @test Cecelia.import_metrics(Dict{String,Any}("SizeC" => 2)) ==
              Dict{String,Any}("nChannels" => 2)

        # JSON3 round-trip — the real path (meta read back from ccid.json has Symbol keys)
        rt     = JSON3.read(JSON3.write(Dict{String,Any}("SizeC" => 4, "SizeZ" => 13)))
        rtmeta = Dict{String,Any}(String(k) => v for (k, v) in rt)
        @test Cecelia.import_metrics(rtmeta)["nChannels"] == 4

    end

    @testset "clipping-at-acquisition findings" begin
        # `sigfrac` is the one the finding gates on — clipped voxels over SIGNAL voxels. `frac` (over
        # ALL voxels) is still banked, so both are set.
        mk(i, sat; top = 4095, frac = 0.0, n = 0, sigfrac = 0.0) =
            Dict{String,Any}("index" => i, "saturated" => sat, "topValue" => top,
                             "topCount" => n, "topFrac" => frac, "clippedSignalFrac" => sigfrac)
        meta = Dict{String,Any}("saturation" => Dict{String,Any}("channels" => [
            mk(0, false; top = 1032, frac = 1.0e-6, sigfrac = 1.0e-5),
            # unmistakably clipped: 2% of this channel's SIGNAL voxels piled at the 12-bit ceiling
            mk(1, true;  top = 4095, frac = 0.00018, n = 534, sigfrac = 0.02),
            mk(2, false; top = 2854, frac = 1.0e-6, sigfrac = 1.0e-5),
        ]))

        fs = Cecelia.saturation_qc_findings(meta)
        @test length(fs) == 1                              # only the clipped channel
        @test fs[1]["code"] == "import.channel_saturated"
        @test fs[1]["level"] == "warn"                     # advisory, never a gate
        @test fs[1]["detail"]["channel"] == 1
        # the effective ceiling is reported because it is NOT the dtype maximum on 12-bit-in-16-bit
        @test fs[1]["detail"]["topValue"] == 4095.0
        # the COUNT is what a reader can judge; the fraction is ~1e-6 and rounds away
        @test fs[1]["detail"]["clippedVoxels"] == 534.0

        @test fs[1]["detail"]["clippedSignalPct"] == 2.0     # reported against SIGNAL, not all voxels

        m = Cecelia.saturation_metrics(meta)
        @test m["nChannelsSaturated"] == 1
        @test m["maxClippedFrac"] == 0.00018
        @test m["maxClippedSignalFrac"] == 0.02

        # the check didn't run (pre-existing image, or a non-integer store) → say nothing at all
        @test isempty(Cecelia.saturation_qc_findings(Dict{String,Any}()))
        @test Cecelia.saturation_metrics(Dict{String,Any}()) === nothing
        @test isempty(Cecelia.saturation_qc_findings(
            Dict{String,Any}("saturation" => Dict{String,Any}())))

        # nothing clipped → no findings, but the metrics still bank (a measured zero is a result, and
        # the cohort needs it to tell "clean" apart from "not checked")
        clean = Dict{String,Any}("saturation" => Dict{String,Any}("channels" => [mk(0, false)]))
        @test isempty(Cecelia.saturation_qc_findings(clean))
        @test Cecelia.saturation_metrics(clean)["nChannelsSaturated"] == 0

        # TRACE clipping: structurally detected but below the smoke-alarm level. Still an `info` finding
        # — the channel did clip, and a clipped channel the user never hears about is how two movies
        # clipping 0.03-0.19% of signal passed import silently. Never `warn`, and the metric still banks
        # it: the cohort comparison is relative.
        trace = Dict{String,Any}("saturation" => Dict{String,Any}("channels" => [
            mk(0, true; top = 4095, frac = 1.4e-6, n = 534, sigfrac = 7.2e-5),
        ]))
        tf = Cecelia.saturation_qc_findings(trace)
        @test length(tf) == 1 && tf[1]["level"] == "info" && tf[1]["code"] == "import.channel_saturated"
        # …worded as an observation, not the warn level's acquisition instruction (same stored code)
        @test tf[1]["key"] == "import.channel_saturated_trace"
        @test tf[1]["long"] != Cecelia.QC_TEXT["import.channel_saturated"].long
        @test !occursin("{", tf[1]["short"] * tf[1]["long"]) && occursin("Channel 0", tf[1]["short"])
        tm = Cecelia.saturation_metrics(trace)
        @test tm["nChannelsSaturated"] == 1
        @test tm["maxClippedFrac"] == 1.4e-6
        @test tm["maxClippedSignalFrac"] == 7.2e-5

        # …and just above the level it does warn
        material = Dict{String,Any}("saturation" => Dict{String,Any}("channels" => [
            mk(0, true; top = 4095, frac = 2.0e-4, n = 75_000, sigfrac = 1.1e-2),
        ]))
        @test only(Cecelia.saturation_qc_findings(material))["level"] == "warn"
        @test only(Cecelia.saturation_qc_findings(material))["long"] == Cecelia.QC_TEXT["import.channel_saturated"].long

        # the ALL-voxel fraction must not be what decides the level: a large all-voxel fraction with
        # trace signal clipping is `info`, not `warn`.
        allvox = Dict{String,Any}("saturation" => Dict{String,Any}("channels" => [
            mk(0, true; top = 4095, frac = 0.5, n = 999, sigfrac = 1.0e-6),
        ]))
        @test only(Cecelia.saturation_qc_findings(allvox))["level"] == "info"

        # a channel with no recorded fraction is not guessed at
        noneframe = Dict{String,Any}("saturation" => Dict{String,Any}("channels" => [
            Dict{String,Any}("index" => 0, "saturated" => true, "topValue" => 4095),
        ]))
        @test isempty(Cecelia.saturation_qc_findings(noneframe))

        # JSON3 round-trip — the real path: persisted ccid meta comes back with Symbol keys
        rt   = JSON3.read(JSON3.write(meta))
        rtm  = Dict{String,Any}(String(k) => v for (k, v) in rt)
        @test length(Cecelia.saturation_qc_findings(rtm)) == 1
        @test Cecelia.saturation_metrics(rtm)["nChannelsSaturated"] == 1

        # the finding renders — a `{channel}` placeholder with no substitution throws (see qc_text)
        @test occursin("1", fs[1]["short"])
    end

    @testset "photon-limited findings + sparsity metrics" begin
        # The mostly-zero channel signal (CORRECTION_QC_PLAN.md Q-M4; per channel: img_cleanup_facts).
        # Feeds off the same meta.saturation.channels dict the clipping finding reads — extended in this change
        # with `zeroFrac` / `signalFrac`. Threshold is a smoke alarm, unvalidated: `zeroFrac >= 0.90`
        # per `_PHOTON_LIMITED_ZERO_FRAC`; below it, silent. Photon-limitation is a scanning-mode
        # property (shared laser/PMT settings), so all sparse channels roll up into ONE finding.
        mk(i; zf = nothing, sf = nothing, sat = false, top = 1000) = begin
            d = Dict{String,Any}("index" => i, "saturated" => sat, "topValue" => top,
                                 "topCount" => 0, "topFrac" => 0.0, "clippedSignalFrac" => 0.0)
            isnothing(zf) || (d["zeroFrac"] = zf)
            isnothing(sf) || (d["signalFrac"] = sf)
            d
        end
        meta = Dict{String,Any}("saturation" => Dict{String,Any}("channels" => [
            mk(0; zf = 0.60, sf = 0.30),                        # dense — silent
            mk(1; zf = 0.93, sf = 0.04),                        # photon-limited — folded in
            mk(2; zf = 0.89, sf = 0.05),                        # just below the threshold — silent
            mk(3; zf = 0.95, sf = 0.03),                        # photon-limited (worst) — folded in
        ]))

        fs = Cecelia.photon_limited_qc_findings(meta)
        @test length(fs) == 1                                   # ONE combined finding, not N
        @test fs[1]["code"] == "import.photon_limited"
        @test fs[1]["level"] == "info"                          # advisory, denoise nudge — not damage
        @test fs[1]["detail"]["channels"] == [1, 3]
        @test fs[1]["detail"]["nChannels"] == 2
        @test fs[1]["detail"]["worstZeroFrac"] == 0.95
        @test fs[1]["detail"]["worstPct"] == 95.0
        @test length(fs[1]["detail"]["perChannel"]) == 2
        @test fs[1]["detail"]["perChannel"][2]["channel"] == 3
        # the finding renders — `{n}`/`{s}`/`{pct}`/`{channels}` placeholders substituted
        @test occursin("2 mostly-zero channels", fs[1]["short"])
        @test occursin("95", fs[1]["short"])
        @test occursin("1, 3", fs[1]["long"])
        @test !occursin("Run Cleanup", fs[1]["long"])      # states the measurement, names no method (D6)

        m = Cecelia.saturation_metrics(meta)
        @test m["maxZeroFrac"] == 0.95                          # the sparsest channel
        @test m["minSignalFrac"] == 0.03                        # its complement view

        # singular grammar when only ONE channel is photon-limited — `s = ""`, plain "channel"
        singular = Dict{String,Any}("saturation" => Dict{String,Any}("channels" => [
            mk(0; zf = 0.60, sf = 0.30), mk(1; zf = 0.92, sf = 0.04),
        ]))
        sfs = Cecelia.photon_limited_qc_findings(singular)
        @test length(sfs) == 1
        @test occursin("1 mostly-zero channel ", sfs[1]["short"])
        @test !occursin("channels", sfs[1]["short"])

        # zero photon-limited channels → no finding at all (not an empty one)
        clean = Dict{String,Any}("saturation" => Dict{String,Any}("channels" => [
            mk(0; zf = 0.50, sf = 0.40), mk(1; zf = 0.30, sf = 0.60),
        ]))
        @test isempty(Cecelia.photon_limited_qc_findings(clean))

        # the check didn't run: sparsity fields absent → sparsity metrics absent (not zero), but the
        # saturation half still reports. Distinguishes "pre-existing image" from "measured zero".
        pre = Dict{String,Any}("saturation" => Dict{String,Any}("channels" => [
            Dict{String,Any}("index" => 0, "saturated" => false, "topValue" => 1000,
                             "topCount" => 0, "topFrac" => 0.0, "clippedSignalFrac" => 0.0),
        ]))
        @test isempty(Cecelia.photon_limited_qc_findings(pre))
        pm = Cecelia.saturation_metrics(pre)
        @test !haskey(pm, "maxZeroFrac")
        @test !haskey(pm, "minSignalFrac")
        @test pm["nChannelsSaturated"] == 0                     # saturation still banks

        # a channel BOTH saturated AND photon-limited fires both findings (rare: dim channel with a
        # hot pixel driven off-scale). Saturation stays per-channel (each channel has its own gain);
        # photon-limitation is one combined finding.
        both_meta = Dict{String,Any}("saturation" => Dict{String,Any}("channels" => [
            merge(mk(0; zf = 0.97, sf = 0.02),
                  Dict{String,Any}("saturated" => true, "topCount" => 400, "topFrac" => 2.0e-4,
                                   "clippedSignalFrac" => 2.0e-2)),
        ]))
        @test length(Cecelia.saturation_qc_findings(both_meta)) == 1
        @test length(Cecelia.photon_limited_qc_findings(both_meta)) == 1

        # JSON3 round-trip — the real path: persisted ccid meta comes back with Symbol keys
        rt   = JSON3.read(JSON3.write(meta))
        rtm  = Dict{String,Any}(String(k) => v for (k, v) in rt)
        rtfs = Cecelia.photon_limited_qc_findings(rtm)
        @test length(rtfs) == 1
        @test rtfs[1]["detail"]["nChannels"] == 2
        @test Cecelia.saturation_metrics(rtm)["maxZeroFrac"] == 0.95

        # cohort metric registration — the new keys are declared for importImages.omezarr
        keys_declared = Cecelia.COHORT_METRICS["importImages.omezarr"]
        @test "maxZeroFrac"   in keys_declared
        @test "minSignalFrac" in keys_declared
    end

    # Pyramid depth QC — synthesised on disk (JSON-only, no pixels) because the function reads the
    # multiscales metadata and the L0 `.zarray`, not the array itself. A flat store here rather than
    # a bf2raw wrapper, so the same test exercises `series_base`'s flat branch.
    @testset "pyramid_qc_findings + pyramid_metrics" begin
        function mkzarr(dir; datasets, l0_shape, l0_chunks, deepest_shape, deepest_chunks)
            mkpath(dir)
            # root `.zgroup` + `.zattrs` with multiscales listing every dataset path
            write(joinpath(dir, ".zgroup"), JSON3.write(Dict("zarr_format" => 2)))
            ms = Dict("multiscales" => [Dict(
                "version"  => "0.4",
                "axes"     => [Dict("name"=>"t","type"=>"time"),   Dict("name"=>"c","type"=>"channel"),
                               Dict("name"=>"z","type"=>"space"),  Dict("name"=>"y","type"=>"space"),
                               Dict("name"=>"x","type"=>"space")],
                "datasets" => [Dict("path" => string(i)) for i in 0:datasets-1],
            )])
            write(joinpath(dir, ".zattrs"), JSON3.write(ms))
            # only the FIRST and LAST datasets get a `.zarray` — those are the two `pyramid_layout` reads
            for (i, sh, ch) in ((0, l0_shape, l0_chunks),
                                (datasets - 1, deepest_shape, deepest_chunks))
                sub = joinpath(dir, string(i)); mkpath(sub)
                write(joinpath(sub, ".zarray"), JSON3.write(Dict(
                    "zarr_format" => 2, "shape" => sh, "chunks" => ch,
                    "dtype" => ">u2", "dimension_separator" => "/",
                    "compressor" => Dict("id"=>"blosc","cname"=>"zstd","clevel"=>3,"shuffle"=>1,"blocksize"=>0),
                    "filters" => nothing, "fill_value" => 0, "order" => "C")))
            end
        end

        # Deep enough: bf2raw-style, deepest 1×1. No finding, metrics banked.
        deep = mktempdir()
        mkzarr(deep;
               datasets = 6,
               l0_shape      = [1, 25, 1, 16898, 20329],
               l0_chunks     = [1, 1, 1, 1024, 1024],
               deepest_shape = [1, 25, 1, 528, 635],
               deepest_chunks= [1, 25, 1, 528, 635])   # capped-to-frame
        @test isempty(Cecelia.pyramid_qc_findings(deep))
        pmm = Cecelia.pyramid_metrics(deep)
        @test pmm["nPyramidLevels"] == 6
        @test pmm["deepestGridTiles"] == 1

        # Too shallow: same L0 but only 2 levels. Deepest = 8449×10164, chunk 1024 → 9×10 = 90 tiles.
        shallow = mktempdir()
        mkzarr(shallow;
               datasets = 2,
               l0_shape      = [1, 25, 1, 16898, 20329],
               l0_chunks     = [1, 1, 1, 1024, 1024],
               deepest_shape = [1, 25, 1, 8449, 10164],
               deepest_chunks= [1, 1, 1, 1024, 1024])
        fs = Cecelia.pyramid_qc_findings(shallow)
        @test length(fs) == 1
        @test fs[1]["code"]  == "import.pyramid_too_shallow"
        @test fs[1]["level"] == "warn"     # advisory, never a gate — the store still works
        @test fs[1]["detail"]["nLevels"]            == 2
        @test fs[1]["detail"]["deepestGridWidth"]   == 10
        @test fs[1]["detail"]["deepestGridHeight"]  == 9
        @test fs[1]["detail"]["deepestGridTiles"]   == 90
        # ceil(log2(20329/1024)) + 1 = 5 + 1 = 6 — enough to collapse to one tile
        @test fs[1]["detail"]["suggestedLevels"]    == 6
        # the placeholders got substituted — `qc_text` would throw otherwise (see the saturation test).
        # "9×10" reads Y×X, matching how the modal renders shape as shape[-2]×shape[-1].
        @test occursin("9×10", fs[1]["short"])
        pms = Cecelia.pyramid_metrics(shallow)
        @test pms["nPyramidLevels"]   == 2
        @test pms["deepestGridTiles"] == 90

        # Missing store / no multiscales → nothing to say. Same posture as saturation when the
        # check didn't run: the finding list is empty and the metrics function returns `nothing`.
        gone = mktempdir(); rm(gone; recursive = true)
        @test isempty(Cecelia.pyramid_qc_findings(gone))
        @test Cecelia.pyramid_metrics(gone) === nothing

        # Small image where the default is fine: L0 already fits in one chunk. No finding, and
        # `suggestedLevels` collapses to the current level count (no re-import would help).
        small = mktempdir()
        mkzarr(small;
               datasets = 1,
               l0_shape      = [1, 2, 1, 256, 256],
               l0_chunks     = [1, 1, 1, 1024, 1024],
               deepest_shape = [1, 2, 1, 256, 256],
               deepest_chunks= [1, 1, 1, 1024, 1024])
        @test isempty(Cecelia.pyramid_qc_findings(small))
        @test Cecelia.pyramid_metrics(small)["nPyramidLevels"] == 1
    end

    # Julia and Python each carry the compressor table — a bioformats2raw command line cannot read a
    # Python constant, and the API serves the list to Settings. Same arrangement as the calibration
    # writers (docs/OBJECTMODEL.md -> *Calibration - three copies, one stamp*): two copies, one contract test.
    @testset "image compressor: the two tables agree" begin
        py = read(joinpath(@__DIR__, "..", "..", "..", "python", "cecelia", "utils", "zarr_utils.py"), String)

        # every Julia choice exists in the Python dict with the SAME cname/clevel/shuffle
        for c in Cecelia.IMAGE_COMPRESSOR_CHOICES
            m = match(Regex("'" * c.name * "': *dict\\(cname='(\\w+)', *clevel=(\\d+), *shuffle='(\\w+)'\\)"), py)
            @test !isnothing(m)
            isnothing(m) && continue
            @test m.captures[1] == c.cname
            @test parse(Int, m.captures[2]) == c.clevel
            @test (m.captures[3] == "shuffle") == c.shuffle
        end

        # ...and neither side has a choice the other lacks
        py_names = Set(String(m.captures[1]) for m in
                       eachmatch(r"'([\w-]+)': +dict\(cname=", py))
        @test py_names == Set(c.name for c in Cecelia.IMAGE_COMPRESSOR_CHOICES)

        # the defaults match, on both sides
        @test occursin("IMAGE_COMPRESSOR_DEFAULT = '$(Cecelia.IMAGE_COMPRESSOR_DEFAULT)'", py)
        @test Cecelia.image_compressor() in [c.name for c in Cecelia.IMAGE_COMPRESSOR_CHOICES]

        # The blosc `shuffle` property is spelled DIFFERENTLY per bioformats2raw version, and each
        # version hard-fails on the other's spelling (0.12.0 swapped jzarr → zarr-java). Detected from
        # the bundled jar; asserted here against synthetic lib dirs so this is hermetic — CI has no
        # bioformats2raw install at all, and that must resolve to the current spelling, not error.
        mktempdir() do d
            legacy = joinpath(d, "legacy"); mkpath(legacy)
            touch(joinpath(legacy, "jzarr-0.4.2.jar"))
            @test Cecelia.bf2raw_shuffle_values(legacy) == ("1", "0")

            modern = joinpath(d, "modern"); mkpath(modern)
            touch(joinpath(modern, "zarr-java-0.1.3.jar"))
            @test Cecelia.bf2raw_shuffle_values(modern) == ("shuffle", "noshuffle")

            # neither jar, and a missing dir → the current spelling (a wrong guess fails loudly)
            empty_dir = joinpath(d, "empty"); mkpath(empty_dir)
            @test Cecelia.bf2raw_shuffle_values(empty_dir) == ("shuffle", "noshuffle")
            @test Cecelia.bf2raw_shuffle_values(joinpath(d, "absent")) == ("shuffle", "noshuffle")
        end
        # NOT the literal "1"/"0": that is the legacy spelling, and hardcoding it here is what would
        # hide the incompatibility. Assert against whatever THIS install wants.
        shuf_on, shuf_off = Cecelia.bf2raw_shuffle_values(Cecelia._bf2raw_lib_dir())
        flags = Cecelia.bf2raw_compression_flags("zstd-shuffle")
        @test flags[1:2] == ["--compression", "blosc"]
        props = Dict(split(flags[i], "=")[1] => split(flags[i], "=")[2] for i in 4:2:length(flags))
        @test props == Dict("cname" => "zstd", "clevel" => "3", "shuffle" => shuf_on)
        @test Dict(split(f, "=")[1] => split(f, "=")[2]
                   for f in Cecelia.bf2raw_compression_flags("zstd")[4:2:end])["shuffle"] == shuf_off
        # `byteshuffle` is the alias 0.12's README documents for byte shuffle, and it is BROKEN
        # upstream (null enum → NPE → every chunk write fails). It must never be emitted.
        @test !any(occursin("byteshuffle", f) for f in flags)

        # an unknown name falls back rather than erroring - a typo in custom.toml must not fail a
        # multi-hour import
        @test Cecelia.bf2raw_compression_flags("nope") ==
              Cecelia.bf2raw_compression_flags(Cecelia.IMAGE_COMPRESSOR_DEFAULT)
        @test_throws ArgumentError Cecelia.set_image_compressor!("nope")
    end

    # Two tables on one Settings page, each varying what the other pins: the compressor rows were all
    # measured in ONE layout, the layout rows all with ONE codec. Neither set of sizes is comparable to
    # the other's without that, so each caption must name the variable it held fixed. Asserted because a
    # caption is exactly the kind of string that gets shortened later by someone who reads it as prose.
    @testset "measured-on captions name the other table's variable" begin
        cmp_cap = Cecelia.IMAGE_COMPRESSOR_MEASURED_ON
        lay_cap = Cecelia.STORE_LAYOUT_MEASURED_ON

        # the compressor was measured in one LAYOUT: format, chunk-key style, and chunk shape
        @test occursin("zarr v", cmp_cap)
        @test occursin("keys", cmp_cap)
        @test occursin("chunks", cmp_cap)

        # ...and the layouts with one CODEC — named, and actually the default the other table serves
        # (derived, not spelled out, so re-measuring under a new default has to update the caption)
        default_cname = first(c.cname for c in Cecelia.IMAGE_COMPRESSOR_CHOICES
                              if c.name == Cecelia.IMAGE_COMPRESSOR_DEFAULT)
        @test occursin(default_cname, lay_cap)

        # both stay one short line — this renders as a field hint, not a paragraph (docs/UI.md)
        for cap in (cmp_cap, lay_cap)
            @test !occursin("\n", cap)
            @test length(cap) <= 90
        end
    end

    @testset "count metrics" begin
        # pure: distinct tracks, mean cells/track, tracked-cell total; untracked = missing/NaN/≤0
        nt, ml, ntc = track_count_metrics([1, 1, 1, 2, 2, 0, -1, NaN, missing, 3])
        @test nt == 3                       # tracks 1, 2, 3
        @test ntc == 6                      # 3 + 2 + 1 cells tracked
        @test ml ≈ 2.0                      # 6 cells / 3 tracks

        # no tracks at all → zeros (drives the "No tracks formed" advisory)
        @test track_count_metrics([0, NaN, missing]) == (0, 0.0, 0)
        @test track_count_metrics(Float64[]) == (0, 0.0, 0)

        # floats round to the nearest track id
        n2, _, c2 = track_count_metrics([1.0, 1.0, 2.0])
        @test (n2, c2) == (2, 3)

        # segment counts → findings: 0 base cells warns; any base count is clean
        f0, p0 = Cecelia.segment_qc_findings(Dict("base" => 0))
        @test p0 == 0 && length(f0) == 1 && f0[1]["code"] == "segment.no_cells"
        fN, pN = Cecelia.segment_qc_findings(Dict("base" => 812, "nuc" => 790))
        @test pN == 812 && isempty(fN)
        # no explicit "base" key → primary falls back to the sole type's count
        _, pf = Cecelia.segment_qc_findings(Dict("nuc" => 5))
        @test pf == 5

        # nucleus-anchored runs: few cells getting a nucleus, nuclei as large as their cells.
        # Bands by definition: unmatched when matched/cells < 0.5 (strict), fill when the median
        # ratio ≥ 0.9; both need ≥ 20 cells / pairs.
        codes(fs) = [f["code"] for f in fs]
        nm(cells, matched, med = nothing) = Dict{String,Any}("nucMatch" => Dict{String,Any}(
            "cells" => cells, "matched" => matched,
            (isnothing(med) ? () : ("areaRatioMedian" => med,))...))
        nucqc(st) = codes(Cecelia.seg_nucleus_qc_findings(Dict("base" => 1), st))
        @test nucqc(nm(85, 2)) == ["seg.nuclei_unmatched"]
        @test isempty(nucqc(nm(85, 74, 0.16)))
        @test isempty(nucqc(nm(40, 20)))                       # exactly half: not "fewer than half"
        @test nucqc(nm(40, 19)) == ["seg.nuclei_unmatched"]
        @test nucqc(nm(20, 0)) == ["seg.nuclei_unmatched"]     # exactly the minimum cell count
        @test isempty(nucqc(nm(19, 0)))                        # one below it
        @test nucqc(nm(85, 80, 0.9)) == ["seg.nuclei_fill_cells"]   # exactly the band
        @test isempty(nucqc(nm(85, 80, 0.89)))
        @test isempty(nucqc(nm(85, 19, 0.97)) ∩ ["seg.nuclei_fill_cells"])  # too few pairs
        # removeUnmatched leaves stored counts equal; nucMatch still sees the cells that were dropped
        @test codes(Cecelia.seg_nucleus_qc_findings(Dict("base" => 2, "nuc" => 2), nm(85, 2))) == ["seg.nuclei_unmatched"]
        # a payload missing a count reads it as 0: no "cells" → nothing to judge; no "matched" → none matched
        @test isempty(codes(Cecelia.seg_nucleus_qc_findings(Dict("base" => 1), Dict{String,Any}("nucMatch" => Dict{String,Any}("matched" => 5)))))
        @test codes(Cecelia.seg_nucleus_qc_findings(Dict("base" => 1), Dict{String,Any}("nucMatch" => Dict{String,Any}("cells" => 30)))) == ["seg.nuclei_unmatched"]
        # no nucMatch → nothing matched, nothing to judge: a cell-only run, or Import labels with
        # matching off, whose few nucleus labels were never matched or dropped
        @test isempty(Cecelia.seg_nucleus_qc_findings(Dict("base" => 85, "nuc" => 2), nothing))
        @test isempty(Cecelia.seg_nucleus_qc_findings(Dict("base" => 85), nothing))
        # the banked runner JSON comes back through JSON3 with Symbol keys
        js = Cecelia.JSON3.read("""{"nucMatch": {"cells": 40, "matched": 40, "areaRatioMedian": 0.95}}""")
        @test codes(Cecelia.seg_nucleus_qc_findings(Dict("base" => 40, "nuc" => 40), js)) == ["seg.nuclei_fill_cells"]

        # ── seg.* shape findings (TASK_DISCOVERY_PLAN P4) on synthetic object stats ──────────────
        # `eqDiameterUm` is 101 percentiles; a linear ramp lo..hi is a uniform size distribution.
        ramp(lo, hi) = collect(range(lo, hi; length = 101))
        st(q; n = 200, fc = nothing) = Dict{String,Any}("eqDiameterUm" => q, "nObjects" => n,
                                                        "frameCounts" => something(fc, Int[]))
        scodes(fs) = [f["code"] for f in fs]
        @test Cecelia._frac_below(ramp(0, 100), 25) ≈ 0.25
        @test Cecelia._frac_below(ramp(0, 100), -1) == 0.0 && Cecelia._frac_below(ramp(0, 100), 101) == 1.0
        @test Cecelia._frac_below(fill(5.0, 101), 5.0) == 0.0   # point mass: nothing is BELOW it
        # sizes around the given diameter → quiet
        @test isempty(Cecelia.seg_object_qc_findings(st(ramp(7, 13)); diameter_um = 10))
        # the whole population over 2× off the given diameter → ONE diameter mismatch naming both sizes,
        # nothing about fragments or merges (a scale-robust model segments fine at a wrong diameter)
        fr = Cecelia.seg_object_qc_findings(st(ramp(1, 6)); diameter_um = 10)
        @test scodes(fr) == ["seg.diameter_mismatch"] && fr[1]["level"] == "info"
        @test occursin("3.5", fr[1]["short"]) && occursin("10", fr[1]["short"]) && fr[1]["detail"]["medianRatio"] < 0.5
        @test scodes(Cecelia.seg_object_qc_findings(st(ramp(20, 40)); diameter_um = 10)) == ["seg.diameter_mismatch"]
        # exactly 2× either way is still "agrees" (the band is strict)
        @test isempty(Cecelia.seg_object_qc_findings(st(fill(20.0, 101)); diameter_um = 10))
        @test isempty(Cecelia.seg_object_qc_findings(st(fill(5.0, 101)); diameter_um = 10))
        # a diameter 1.4× off with an ordinary spread is quiet: tails are judged against the objects'
        # own median (21 µm), not the 15 µm given (BIABench NPC counting: cells ~21 µm at Diameter 15)
        @test isempty(Cecelia.seg_object_qc_findings(st(ramp(12, 30)); diameter_um = 15))
        # median fine but a large tiny tail (≥40% below a third of the median) → fragmented
        tail = vcat(ramp(1, 3)[1:45], ramp(9, 12)[1:56])
        @test scodes(Cecelia.seg_object_qc_findings(st(sort(tail)); diameter_um = 10)) == ["seg.fragmented"]
        # singles ~10 µm plus 20% doublets ~20 µm (> 1.6× the median) → merged, the share in the short
        mg = Cecelia.seg_object_qc_findings(st(vcat(collect(range(8, 12; length = 81)),
                                                    collect(range(18, 22; length = 20)))); diameter_um = 10)
        @test scodes(mg) == ["seg.merged"] && occursin("%", mg[1]["short"]) && occursin("the rest", mg[1]["short"])
        # no diameter (coastal), a non-positive one, or too few objects → no size verdict
        @test isempty(Cecelia.seg_object_qc_findings(st(ramp(1, 6))))
        @test isempty(Cecelia.seg_object_qc_findings(st(ramp(1, 6)); diameter_um = 0))
        @test isempty(Cecelia.seg_object_qc_findings(st(ramp(1, 6); n = 5); diameter_um = 10))
        @test isempty(Cecelia.seg_object_qc_findings(nothing; diameter_um = 10))
        # counts per frame: steady (±5%) quiet; flickering (±40%) fires; too few frames/cells quiet
        steady  = [100, 104, 99, 102, 97, 101, 103]
        flicker = [100, 60, 105, 55, 110, 58, 100]
        @test isempty(Cecelia.seg_object_qc_findings(st(Float64[]; n = 0, fc = steady)))
        un = Cecelia.seg_object_qc_findings(st(Float64[]; n = 0, fc = flicker))
        @test scodes(un) == ["seg.counts_unstable"] && un[1]["detail"]["nFrames"] == 7
        @test isempty(Cecelia.seg_object_qc_findings(st(Float64[]; n = 0, fc = flicker[1:4])))
        @test isempty(Cecelia.seg_object_qc_findings(st(Float64[]; n = 0, fc = [6, 2, 7, 1, 8, 2])))
        # JSON3 (Symbol keys), the shape the runner's file is read back as
        js = JSON3.read(JSON3.write(st(ramp(1, 6))))
        @test scodes(Cecelia.seg_object_qc_findings(js; diameter_um = 10)) == ["seg.diameter_mismatch"]
        # 3D: judged against the GIVEN diameter, never a mismatch — z-stitching slices (median < ½)
        # or chains (most > 1.6×) whole populations, which the 2D rule would excuse as a wrong
        # Diameter (lateral-line runs, QC correctness eval, PR #2649)
        st3(q) = merge(st(q), Dict{String,Any}("is3D" => true))
        f3 = Cecelia.seg_object_qc_findings(st3(ramp(1, 6)); diameter_um = 10)
        @test scodes(f3) == ["seg.fragmented"] && occursin("diameter", f3[1]["short"]) && f3[1]["key"] == "seg.fragmented_3d"
        m3 = Cecelia.seg_object_qc_findings(st3(ramp(20, 40)); diameter_um = 10)
        @test scodes(m3) == ["seg.merged"] && occursin("diameter", m3[1]["short"]) && m3[1]["key"] == "seg.merged_3d"
        @test isempty(Cecelia.seg_object_qc_findings(st3(ramp(7, 13)); diameter_um = 10))
        js3 = JSON3.read(JSON3.write(st3(ramp(20, 40))))
        @test scodes(Cecelia.seg_object_qc_findings(js3; diameter_um = 10)) == ["seg.merged"]

        # seg.seam_cuts: contacts across tile seams vs control lines. Counts from a real 2048 px crop
        # tiled at 512: stitching off (6520 vs 52, ratio ~167) fires; stitched (72 vs 52, ~1.9) is quiet.
        sm(sc, sp, cc, cp) = Dict{String,Any}("seam" => Dict{String,Any}("seamContacts" => sc,
            "seamPixels" => sp, "controlContacts" => cc, "controlPixels" => cp))
        cut = Cecelia.seg_seam_qc_findings(sm(6520, 12288, 52, 16384))
        @test scodes(cut) == ["seg.seam_cuts"] && cut[1]["level"] == "info"
        @test occursin("Tile overlap", cut[1]["long"])
        @test isempty(Cecelia.seg_seam_qc_findings(sm(72, 12288, 52, 16384)))
        @test isempty(Cecelia.seg_seam_qc_findings(sm(10, 12288, 0, 16384)))     # too few to say
        @test scodes(Cecelia.seg_seam_qc_findings(sm(40, 12288, 0, 16384))) == ["seg.seam_cuts"]
        @test isempty(Cecelia.seg_seam_qc_findings(st(ramp(7, 13))))              # untiled: no `seam`
        @test scodes(Cecelia.seg_seam_qc_findings(JSON3.read(JSON3.write(sm(6520, 12288, 52, 16384))))) ==
              ["seg.seam_cuts"]

        # the diameter compared against: the base group's; ambiguous or own-estimate → nothing
        @test Cecelia.seg_given_diameter(Dict("0" => Dict("matchAs" => "base", "cellDiameter" => 12))) == 12.0
        @test Cecelia.seg_given_diameter(Dict("0" => Dict("matchAs" => "base", "cellDiameter" => 12),
                                              "1" => Dict("matchAs" => "nuc", "cellDiameter" => 6))) == 12.0
        @test isnothing(Cecelia.seg_given_diameter(Dict("0" => Dict("matchAs" => "base", "cellDiameter" => 12),
                                                        "1" => Dict("matchAs" => "base", "cellDiameter" => 5))))
        @test isnothing(Cecelia.seg_given_diameter(Dict("0" => Dict("matchAs" => "base", "cellDiameter" => 0))))
        @test isnothing(Cecelia.seg_given_diameter(nothing))
        # no literal stand-in for a missing key: resolve_run_params fills it before a run
        @test isnothing(Cecelia.seg_given_diameter(Dict("0" => Dict("matchAs" => "base"))))

        # end to end through the shared tail: runner file → banked sidecar + `[QC] seg.*` log lines
        let img = CciaImage(; dir = mktempdir()), logs = String[]
            qp = joinpath(img._dir, "segment_counts.json")
            write(qp, JSON3.write(Dict("labelCounts" => Dict("base" => 200),
                                       "objectStats" => st(ramp(1, 6); fc = flicker))))
            Cecelia.bank_segment_qc!(img, "segment.cellpose", "seg", qp; diameter_um = 10.0,
                                     on_log = l -> push!(logs, l))
            doc = read_qc(img, "segment.cellpose", "seg")
            @test sort(scodes(doc["findings"])) == ["seg.counts_unstable", "seg.diameter_mismatch"]
            @test doc["metrics"]["nCells"] == 200 && doc["metrics"]["diameterUm"] == 10.0
            @test count(l -> startswith(l, "[QC] seg."), logs) == 2
            # the runner's `runEnv` comes back from the same parse (→ result → run log `env`);
            # a file without one gives none
            @test isempty(Cecelia.bank_segment_qc!(img, "segment.cellpose", "seg", qp))
            write(qp, JSON3.write(Dict("labelCounts" => Dict("base" => 200),
                                       "runEnv" => Dict("device" => "cuda", "cellpose" => "4.0.6"))))
            @test Cecelia.bank_segment_qc!(img, "segment.cellpose", "seg", qp) ==
                  Dict{String,Any}("device" => "cuda", "cellpose" => "4.0.6")
        end

        # metadata calibration findings (port of the old frontend fieldIssues) — codes + field
        codes(fs) = [f["code"] for f in fs]; fields(fs) = [f["detail"]["field"] for f in fs]
        # clean 3D timelapse with units → nothing
        @test isempty(Cecelia.metadata_qc_findings(Dict("SizeZ"=>10,"SizeT"=>5,
            "PhysicalSizeX"=>0.5,"PhysicalSizeY"=>0.5,"PhysicalSizeZ"=>2.0,"PhysicalSizeUnit"=>"micron",
            "TimeIncrement"=>30.0,"TimeIncrementUnit"=>"second")))
        # NO xy pixel size → pixel_size_unknown, per missing axis, and FIRST (it blocks every task
        # that measures in microns, and `metadata_warning` shows the first finding). This case had no
        # finding at all before 2026-08-21: x/y were read only for their unit and their ratio to z.
        pu = Cecelia.metadata_qc_findings(Dict("SizeT"=>1,"SizeZ"=>1))
        @test codes(pu) == ["metadata.pixel_size_unknown", "metadata.pixel_size_unknown"]
        @test fields(pu) == ["x","y"]
        # a zero is not a measurement
        @test codes(Cecelia.metadata_qc_findings(Dict("PhysicalSizeX"=>0,"PhysicalSizeY"=>0.5,
            "PhysicalSizeUnit"=>"micron"))) == ["metadata.pixel_size_unknown"]
        # z stack, no z spacing → z_spacing_unknown (y is missing here too, so it is flagged as well)
        @test codes(Cecelia.metadata_qc_findings(Dict("SizeZ"=>10,"PhysicalSizeX"=>0.5,"PhysicalSizeUnit"=>"micron"))) ==
              ["metadata.pixel_size_unknown", "metadata.z_spacing_unknown"]
        # auto-corrected z (PhysicalSizeZ_raw marker) → z_spacing_corrected
        @test codes(Cecelia.metadata_qc_findings(Dict("SizeZ"=>10,"PhysicalSizeX"=>0.5,"PhysicalSizeY"=>0.5,
            "PhysicalSizeZ"=>2.0,"PhysicalSizeUnit"=>"micron","PhysicalSizeZ_raw"=>99.0))) ==
              ["metadata.z_spacing_corrected"]
        # unusual z:xy ratio (100:1 > 50) → z_spacing_unusual
        @test codes(Cecelia.metadata_qc_findings(Dict("SizeZ"=>10,"PhysicalSizeX"=>1.0,"PhysicalSizeY"=>1.0,
            "PhysicalSizeZ"=>100.0,"PhysicalSizeUnit"=>"micron"))) == ["metadata.z_spacing_unusual"]
        # timelapse, no interval → frame_interval_unknown; string values coerce
        @test codes(Cecelia.metadata_qc_findings(Dict("SizeT"=>"8","PhysicalSizeX"=>0.5,"PhysicalSizeY"=>0.5,
            "PhysicalSizeUnit"=>"micron"))) == ["metadata.frame_interval_unknown"]
        # interval present, no unit → frame_interval_no_unit
        @test codes(Cecelia.metadata_qc_findings(Dict("SizeT"=>8,"TimeIncrement"=>30.0,
            "PhysicalSizeX"=>0.5,"PhysicalSizeY"=>0.5,"PhysicalSizeUnit"=>"micron"))) ==
              ["metadata.frame_interval_no_unit"]
        # interval read from an irregular series' steady part (TimeIncrementIrregular marker) →
        # frame_interval_irregular, naming the deviating timepoints (VYZ9TQ: a fast start, frames 0–3)
        irr = Cecelia.metadata_qc_findings(Dict("SizeT"=>58,"TimeIncrement"=>5.2593,"TimeIncrementUnit"=>"second",
            "PhysicalSizeX"=>0.5,"PhysicalSizeY"=>0.5,"PhysicalSizeUnit"=>"micron",
            "TimeIncrementIrregular"=>Dict{String,Any}("frames"=>Any[Any[0, 3], Any[40, 41]],
                                                     "steadyFrames"=>Any[3, 57], "spread"=>0.6)))
        @test codes(irr) == ["metadata.frame_interval_irregular"]
        @test irr[1]["detail"]["field"] == "t"
        @test contains(irr[1]["long"], "5.26 s") && contains(irr[1]["long"], "0–3, 40–41")
        # a unit we can't convert → flagged (the accessor would otherwise assume s / µm silently)
        @test codes(Cecelia.metadata_qc_findings(Dict("SizeT"=>8,"TimeIncrement"=>30.0,"TimeIncrementUnit"=>"fortnight",
            "PhysicalSizeX"=>0.5,"PhysicalSizeY"=>0.5,"PhysicalSizeUnit"=>"micron"))) ==
              ["metadata.frame_interval_unit_unknown"]
        @test codes(Cecelia.metadata_qc_findings(Dict("PhysicalSizeX"=>0.5,"PhysicalSizeY"=>0.5,
            "PhysicalSizeUnit"=>"furlong"))) == ["metadata.pixel_size_unit_unknown"]
        # Z ratio is taken in µm per axis: X 500 nm, Z 2 µm is a normal 4:1, not 0.004
        @test isempty(Cecelia.metadata_qc_findings(Dict("SizeZ"=>10,"PhysicalSizeX"=>500.0,"PhysicalSizeY"=>500.0,
            "PhysicalSizeZ"=>2.0,"PhysicalSizeUnit"=>"nm","PhysicalSizeZUnit"=>"µm")))
        # every convertible unit (both spellings) is clean
        for (tu, pu2) in (("ms", "nm"), ("millisecond", "nanometer"), ("min", "mm"), ("hour", "µm"))
            @test isempty(Cecelia.metadata_qc_findings(Dict("SizeT"=>8,"TimeIncrement"=>1.0,"TimeIncrementUnit"=>tu,
                "PhysicalSizeX"=>0.5,"PhysicalSizeY"=>0.5,"PhysicalSizeUnit"=>pu2)))
        end
        # no spatial unit, x+y+z present (2D-safe: SizeZ=1 so no z-spacing case) → three no-unit (x,y,z)
        fu = Cecelia.metadata_qc_findings(Dict("PhysicalSizeX"=>0.5,"PhysicalSizeY"=>0.5,"PhysicalSizeZ"=>2.0))
        @test all(==("metadata.pixel_size_no_unit"), codes(fu)) && fields(fu) == ["x","y","z"]
        # z-spacing case suppresses the z no-unit dup (z already flagged)
        fz = Cecelia.metadata_qc_findings(Dict("SizeZ"=>10,"PhysicalSizeX"=>0.5,"PhysicalSizeY"=>0.5))
        @test codes(fz) == ["metadata.z_spacing_unknown","metadata.pixel_size_no_unit","metadata.pixel_size_no_unit"]
        @test !("metadata.pixel_size_unknown" in codes(fz))    # a size IS recorded; only its unit is not
        @test fields(fz) == ["z","x","y"]     # no second z entry
        # an XY scale the import found with no unit (a TIFF Bio-Formats labelled µm anyway) counts as
        # unit-less for x and y, though the meta carries "micrometer"; unmarked, the same meta is clean
        um = Dict{String,Any}("PhysicalSizeX"=>1.0,"PhysicalSizeY"=>1.0,"PhysicalSizeUnit"=>"micrometer")
        @test isempty(Cecelia.metadata_qc_findings(um))
        fa = Cecelia.metadata_qc_findings(merge(um, Dict{String,Any}(Cecelia.PIXEL_UNIT_ASSUMED_KEY => true)))
        @test codes(fa) == ["metadata.pixel_size_no_unit", "metadata.pixel_size_no_unit"] && fields(fa) == ["x","y"]
        # a calibration edit clears the mark; an edit of something else leaves it
        m = merge(um, Dict{String,Any}(Cecelia.PIXEL_UNIT_ASSUMED_KEY => true))
        Cecelia.apply_calibration_edit!(m, Dict{String,Any}("TimeIncrement" => 5.0))
        @test haskey(m, Cecelia.PIXEL_UNIT_ASSUMED_KEY)
        # result-6e4b713c: a Z-only edit carries the shared unit but enters no XY — still assumed
        Cecelia.apply_calibration_edit!(m, Dict{String,Any}("PhysicalSizeZ" => 2.0, "PhysicalSizeUnit" => "micrometer"))
        @test haskey(m, Cecelia.PIXEL_UNIT_ASSUMED_KEY)
        Cecelia.apply_calibration_edit!(m, Dict{String,Any}("PhysicalSizeX" => 0.645, "PhysicalSizeY" => 0.645))
        @test !haskey(m, Cecelia.PIXEL_UNIT_ASSUMED_KEY)
        # a person entering the frame interval drops its provenance markers (any caller, not only the dialog)
        tm = Dict{String,Any}("TimeIncrement" => 12.5, "TimeIncrementNominal" => "Imaris source x",
                              "TimeIncrementDeclared" => "Immunemap", "TimeIncrementIrregular" => Dict{String,Any}())
        Cecelia.apply_calibration_edit!(tm, Dict{String,Any}("PhysicalSizeX" => 0.5))
        @test haskey(tm, "TimeIncrementNominal")                      # not a time edit: kept
        Cecelia.apply_calibration_edit!(tm, Dict{String,Any}("TimeIncrement" => 20.0))
        @test tm["TimeIncrement"] == 20.0 &&
              !any(k -> haskey(tm, k), ("TimeIncrementNominal", "TimeIncrementDeclared", "TimeIncrementIrregular"))
        @test !("metadata.pixel_size_no_unit" in codes(Cecelia.metadata_qc_findings(m)))

        # severity symbols: shape-distinct (✅/⚠️/❌), NOT same-shape circles; unknown → ""
        @test Cecelia.severity_symbol("ok")   == "✅"
        @test Cecelia.severity_symbol("warn") == "⚠️"
        @test Cecelia.severity_symbol("fail") == "❌"
        @test length(Set(values(Cecelia.SEVERITY_SYMBOLS))) == 3   # distinct glyphs
        @test !("🟢" in values(Cecelia.SEVERITY_SYMBOLS))          # not the colour-blind trap
        @test Cecelia.severity_symbol("bogus") == ""

        # clustering findings (set-scope: total = run clusters; the rest = one image's slice)
        # run collapsed to 1 cluster → warn (regardless of the per-image numbers)
        c1 = Cecelia.cluster_qc_findings(1, 500, 1, 1.0)
        @test length(c1) == 1 && c1[1]["code"] == "clustering.single_cluster" && c1[1]["level"] == "warn"
        # image's cells all in one cluster while the run found several → warn (batch outlier)
        c2 = Cecelia.cluster_qc_findings(6, 400, 1, 1.0)
        @test length(c2) == 1 && c2[1]["code"] == "clustering.image_one_cluster" && c2[1]["level"] == "warn"
        # one cluster dominates this image (≥90%) but not all → info
        c3 = Cecelia.cluster_qc_findings(6, 400, 3, 0.95; unit = "tracks")
        @test length(c3) == 1 && c3[1]["code"] == "clustering.dominant_cluster" && c3[1]["level"] == "info"
        @test occursin("tracks", c3[1]["short"])
        # a healthy spread flags nothing; an empty image (n=0) never flags
        @test isempty(Cecelia.cluster_qc_findings(6, 400, 5, 0.4))
        @test isempty(Cecelia.cluster_qc_findings(6, 0, 0, 0.0))

        # category distribution metrics (HMM states/transitions): skip NaN/missing/nothing
        m1 = Cecelia.category_dist_metrics([1.0, 1.0, 2.0, NaN, missing])
        @test m1.n == 3 && m1.n_distinct == 2 && m1.dominant_frac ≈ 2/3
        ms = Cecelia.category_dist_metrics(["1_2", "1_2", nothing, "2_1"])
        @test ms.n == 3 && ms.n_distinct == 2
        @test Cecelia.category_dist_metrics(Any[NaN, missing, nothing]).n == 0

        # HMM state findings: no decode → warn; single state → warn; ≥95% one state → info; else none
        @test Cecelia.hmm_states_qc_findings(Cecelia.category_dist_metrics(Float64[]))[1]["code"] == "hmm.no_states_decoded"
        @test Cecelia.hmm_states_qc_findings(Cecelia.category_dist_metrics([1.0, 1.0, 1.0]))[1]["code"] == "hmm.single_state"
        fd = Cecelia.hmm_states_qc_findings(Cecelia.category_dist_metrics(vcat(fill(1.0, 96), fill(2.0, 4))))
        @test fd[1]["code"] == "hmm.dominant_state" && fd[1]["level"] == "info"
        @test isempty(Cecelia.hmm_states_qc_findings(Cecelia.category_dist_metrics([1.0, 1.0, 2.0, 2.0])))
        # HMM transitions: only the no-transitions case flags
        @test Cecelia.hmm_transitions_qc_findings(Cecelia.category_dist_metrics(Any[nothing]))[1]["code"] == "hmm.no_transitions"
        @test isempty(Cecelia.hmm_transitions_qc_findings(Cecelia.category_dist_metrics(["1_2", "2_1"])))

        # track measures: auto + low-confidence motion dims → warn; confident/user-set → none
        tm = Cecelia.track_measures_qc_findings(120, "auto", 2, 2, "low", "z ambiguous")
        @test length(tm) == 1 && tm[1]["code"] == "tracking.motion_dims_uncertain" && tm[1]["level"] == "warn"
        @test isempty(Cecelia.track_measures_qc_findings(120, "auto", 3, 3, "high", "clear"))
        @test isempty(Cecelia.track_measures_qc_findings(120, "3D", 3, 2, "low", "user forced"))  # user-set: no flag

        # against the tracked fixture: metrics agree with an independent count of track_id
        h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
        if !have_fixture(h5)
            @test_skip "track_count_metrics fixture (missing)"
        else
            tids = (label_props(h5) |> select_cols(["track_id"]) |> as_df).track_id
            valid = Int.(filter(t -> !isnan(t) && t > 0, tids))
            fnt, fml, fntc = track_count_metrics(tids)
            @test fnt == length(unique(valid))
            @test fntc == length(valid)
            @test fml ≈ length(valid) / length(unique(valid))
        end
    end

    @testset "cohort outliers (robust median/MAD)" begin
        # MAD>0 regime: a clear outlier flags even at n=3 (mean/SD couldn't — max |z| there = 1.15)
        r3 = Cecelia._cohort_outliers(Dict("a"=>800.0,"b"=>810.0,"c"=>100.0))
        @test r3.n == 3 && haskey(r3.outliers, "c") && !haskey(r3.outliers, "a")
        @test r3.median == 800.0 && r3.mad > 0
        @test r3.outliers["c"]["z"] |> abs > 3.5             # modified-z carried for the flag

        # MAD==0 regime — THE qcProbe case [800,800,100]: two identical baselines → MAD 0 (and the
        # old mean-abs-dev fallback missed it). Relative-departure rule flags the 100, not the 800s.
        r0 = Cecelia._cohort_outliers(Dict("a"=>800.0,"b"=>800.0,"c"=>100.0))
        @test r0.mad == 0.0 && haskey(r0.outliers, "c") && !haskey(r0.outliers, "a")
        @test r0.outliers["c"]["relDev"] >= 0.5             # relative departure carried for the flag
        # …but a near-identical value (801 vs 800) is NOT flagged (no magnitude → no false positive)
        @test isempty(Cecelia._cohort_outliers(Dict("a"=>800.0,"b"=>800.0,"c"=>801.0)).outliers)

        # too few to judge (no cohort) → no outliers even with a wild value
        @test isempty(Cecelia._cohort_outliers(Dict("a"=>5.0,"b"=>500.0)).outliers)
        # all identical → nothing flagged (no false positive)
        @test isempty(Cecelia._cohort_outliers(Dict("a"=>3.0,"b"=>3.0,"c"=>3.0)).outliers)
        # a lower explicit threshold is honoured in the MAD>0 regime (more sensitive)
        @test haskey(Cecelia._cohort_outliers(Dict("a"=>800.0,"b"=>810.0,"c"=>100.0), 1.0).outliers, "c")

        # per-image finding from an outlier entry — direction from value vs median; carries detail
        cf = Cecelia._cohort_finding("nCells", Dict{String,Any}("value"=>100.0,"z"=>-5.2), 800.0)
        @test cf["code"] == "cohort.nCells" && cf["level"] == "warn"
        @test cf["detail"]["metric"] == "nCells" && cf["detail"]["value"] == 100.0 && cf["detail"]["z"] == -5.2
        @test occursin("below", cf["long"])
        cf2 = Cecelia._cohort_finding("nTracks", Dict{String,Any}("value"=>900.0,"relDev"=>0.8), 500.0)
        @test occursin("above", cf2["long"]) && cf2["detail"]["relDev"] == 0.8

        # lab-log summary lines + has-outliers predicate (drives whether the check logs at all)
        clean = Dict{String,Any}("funName"=>"segment.cellpose", "nIncluded"=>10,
            "metrics"=>Dict("nCells"=>Dict{String,Any}("median"=>800.0,"outliers"=>Dict{String,Any}())))
        @test !cohort_has_outliers(clean)
        cl = cohort_qc_summary_lines(clean)
        @test length(cl) == 1 && occursin("all 10", cl[1]) && startswith(cl[1], "✅")
        flagged = Dict{String,Any}("funName"=>"segment.cellpose", "nIncluded"=>10,
            "metrics"=>Dict("nCells"=>Dict{String,Any}("median"=>800.0,
                "outliers"=>Dict{String,Any}("j"=>Dict{String,Any}("value"=>100.0,"z"=>-5.2)))))
        @test cohort_has_outliers(flagged)
        fl = cohort_qc_summary_lines(flagged)
        @test startswith(fl[1], "⚠️") && any(l -> occursin("j", l) && occursin("100", l), fl)
    end

    @testset "cohort round-trip (banked metrics → set sidecar)" begin
        set = CciaSet(; dir = mktempdir())
        counts = Dict("a"=>800,"b"=>810,"c"=>790,"d"=>805,"e"=>795,
                      "f"=>808,"g"=>803,"h"=>797,"i"=>802,"j"=>100)
        for (uid, n) in counts
            img = CciaImage(; uid = uid, dir = mktempdir())
            write_qc(img, "segment.measureLabels", "default", Dict{String,Any}[];
                     metrics = Dict{String,Any}("nCells" => n))
            push!(set._images, img); push!(set.image_uids, uid)
        end
        # READ-ONLY path (GET): computes outliers but writes NOTHING (no sidecar, no per-image)
        ro = cohort_qc_for(set, "segment.measureLabels", "default")
        @test haskey(ro["metrics"]["nCells"]["outliers"], "j")
        @test !isfile(cohort_qc_path(set, "segment.measureLabels", "default"))
        @test read_qc(set._images[findfirst(i -> i.uid == "j", set._images)],
                      "cohort.segment.measureLabels", "default") === nothing
        # PERSIST path (the check action): sidecar + per-image findings
        doc = cohort_qc_for!(set, "segment.measureLabels", "default")
        m = doc["metrics"]["nCells"]
        @test m["n"] == 10 && haskey(m["outliers"], "j") && !haskey(m["outliers"], "a")
        @test doc["nIncluded"] == 10
        # sidecar written + re-readable
        @test isfile(cohort_qc_path(set, "segment.measureLabels", "default"))
        @test read_cohort_qc(set, "segment.measureLabels", "default")["nIncluded"] == 10
        @test haskey(read_all_cohort_qc(set), "segment.measureLabels/default")
        # per-image write-back: the outlier (j) gets a cohort finding ON the image. A normal image
        # (a) is NOT written — no empty placeholder (that would put an empty cohort.* doc on every
        # image on every check). Under the cohort.* namespace, merged by read_all_qc.
        byid = Dict(i.uid => i for i in set._images)
        fj = read_qc(byid["j"], "cohort.segment.measureLabels", "default")
        @test fj !== nothing && !isempty(fj["findings"])
        @test fj["findings"][1]["code"] == "cohort.nCells" && fj["findings"][1]["level"] == "warn"
        @test occursin("below", fj["findings"][1]["long"])         # 100 < median 800
        @test read_qc(byid["a"], "cohort.segment.measureLabels", "default") === nothing
        @test haskey(read_all_qc(byid["j"]), "cohort.segment.measureLabels/default")
        # clear-stale: bump the outlier back into range and re-check → j's prior cohort doc is
        # CLEARED (written empty, un-flags), not left as a stale warning
        byid["j"].included = true
        write_qc(byid["j"], "segment.measureLabels", "default", Dict{String,Any}[];
                 metrics = Dict{String,Any}("nCells" => 801))
        cohort_qc_for!(set, "segment.measureLabels", "default")
        fj2 = read_qc(byid["j"], "cohort.segment.measureLabels", "default")
        @test fj2 !== nothing && isempty(fj2["findings"])          # existing doc cleared, not deleted
        # excluded images drop out of the cohort
        set._images[1].included = false                      # exclude one
        @test cohort_qc_for!(set, "segment.measureLabels", "default")["nIncluded"] == 9
        # unknown fun errors (not a metric producer)
        @test_throws ErrorException cohort_qc_for!(set, "not.aTask", "default")
    end

    @testset "cohort value_name discovery (per label set)" begin
        set = CciaSet(; dir = mktempdir())
        # clustering banks per label set: T-tracks tight, B-tracks with one sparse image (c=9)
        for (uid, nT, nB) in [("a", 40, 22), ("b", 39, 24), ("c", 41, 9)]
            img = CciaImage(; uid = uid, dir = mktempdir())
            write_qc(img, "clustTracks.cluster", "T", Dict{String,Any}[];
                     metrics = Dict{String,Any}("nTracks"=>nT, "nClusters"=>4, "largestClusterFrac"=>0.4))
            write_qc(img, "clustTracks.cluster", "B", Dict{String,Any}[];
                     metrics = Dict{String,Any}("nTracks"=>nB, "nClusters"=>3, "largestClusterFrac"=>0.5))
            push!(set._images, img); push!(set.image_uids, uid)
        end
        # discovers the banked label sets (sorted), empty for a fun that banked nothing
        @test cohort_value_names(set, "clustTracks.cluster") == ["B", "T"]
        @test cohort_value_names(set, "segment.cellpose") == String[]
        # per-value_name cohorts: T and B are SEPARATE cohorts
        allc = cohort_qc_for_all(set, "clustTracks.cluster")
        @test Set(keys(allc)) == Set(["B", "T"])
        @test allc["T"]["valueName"] == "T" && allc["B"]["valueName"] == "B"
        # the sparse B image (c) flags in the B cohort, not the T cohort
        @test haskey(allc["B"]["metrics"]["nTracks"]["outliers"], "c")
        @test !haskey(allc["T"]["metrics"]["nTracks"]["outliers"], "c")
        @test !isfile(cohort_qc_path(set, "clustTracks.cluster", "B"))   # read-only wrote nothing
        # persist variant writes each label set's sidecar
        allw = cohort_qc_for_all!(set, "clustTracks.cluster")
        @test isfile(cohort_qc_path(set, "clustTracks.cluster", "B"))
        @test isfile(cohort_qc_path(set, "clustTracks.cluster", "T"))
        @test occursin("(B)", join(cohort_qc_summary_lines(allw["B"])))   # label set named in the summary
    end

    @testset "cluster QC banked per run (suffix, no collision)" begin
        img = CciaImage(; uid = "a", dir = mktempdir())
        qcdir = mktempdir()
        # a cluster_qc.json fixture (what the Python runner writes): two segments T & B
        mkqc(path) = open(path, "w") do io
            JSON3.write(io, Dict("nClusters" => 4, "perSegment" => [
                Dict("uID" => "a", "valueName" => "T", "n" => 40, "nClusters" => 4, "largestClusterFrac" => 0.4),
                Dict("uID" => "a", "valueName" => "B", "n" => 20, "nClusters" => 3, "largestClusterFrac" => 0.5)]))
        end
        p1 = joinpath(qcdir, "run1.json"); mkqc(p1)
        Cecelia.write_cluster_qc!([img], "clustTracks.cluster", p1; unit = "tracks", suffix = "movement")
        p2 = joinpath(qcdir, "run2.json"); mkqc(p2)
        Cecelia.write_cluster_qc!([img], "clustTracks.cluster", p2; unit = "tracks", suffix = "test")
        # BOTH runs retained under composite {labelSet}.{suffix} keys — "test" did NOT overwrite "movement"
        dmov = read_qc(img, "clustTracks.cluster", "T.movement")
        dtst = read_qc(img, "clustTracks.cluster", "T.test")
        @test dmov !== nothing && dtst !== nothing
        @test dmov["metrics"]["nTracks"] == 40 && dmov["runSuffix"] == "movement" && dmov["labelSet"] == "T"
        @test dtst["runSuffix"] == "test"
        # empty suffix ⇒ bank under the bare label set (no trailing dot)
        p3 = joinpath(qcdir, "run3.json"); mkqc(p3)
        Cecelia.write_cluster_qc!([img], "clustPops.cluster", p3; unit = "cells", suffix = "")
        @test read_qc(img, "clustPops.cluster", "T") !== nothing

        set = CciaSet(; dir = mktempdir()); push!(set._images, img); push!(set.image_uids, "a")
        # cohort discovers all (label set × run) value_names
        @test cohort_value_names(set, "clustTracks.cluster") == ["B.movement", "B.test", "T.movement", "T.test"]
        # cohort_runs groups by run (segment/tracking funs bank no run → [])
        crs = cohort_runs(set, "clustTracks.cluster")
        @test Set(r.run for r in crs) == Set(["movement", "test"])
        @test sort(first(r.valueNames for r in crs if r.run == "test")) == ["B.test", "T.test"]  # each run carries its value_names
        @test isempty(cohort_runs(set, "segment.cellpose"))
        # run filter: cohort_qc_for_all!(run="test") persists ONLY the test run's value_names
        allw = cohort_qc_for_all!(set, "clustTracks.cluster"; run = "test")
        @test Set(keys(allw)) == Set(["B.test", "T.test"])
        @test occursin("(T.test)", join(cohort_qc_summary_lines(allw["T.test"])))  # run named in the lab-log line
    end

    @testset "register_cohort_metrics! (custom-module opt-in)" begin
        fun = "customExamples.qcProbeTest"
        @test !haskey(COHORT_METRICS, fun)                       # unknown → cohort errors
        register_cohort_metrics!(fun, ["nCells"])
        @test COHORT_METRICS[fun] == ["nCells"]                  # now a known producer
        register_cohort_metrics!(fun, ["nCells", "nClusters"])   # idempotent overwrite
        @test COHORT_METRICS[fun] == ["nCells", "nClusters"]
        delete!(COHORT_METRICS, fun)                             # don't leak into other testsets
    end

    @testset "board spec expander (MCP board authoring, Phase 2)" begin
        # The expander turns a SEMANTIC spec into a LayoutEntry and refuses anything the project cannot
        # plot. The failure it closes: a bad `tkey` renders an EMPTY panel with NO error, so a board can
        # look authored and show nothing. See docs/todo/MCP_BOARD_AUTHORING_PLAN.md, Phase 2.
        specs = plot_spec_index()
        @test haskey(specs, "track_measures")            # anti-vacuity: the registry actually loaded
        @test length(plot_specs()) >= 5

        # templates: "<cols>x<rows>" only — the named comic plates are a frontend catalogue and stay
        # GUI-only rather than being duplicated server-side
        @test board_template_grid("2x2", 4) == (2, 2)
        @test board_template_grid("3x2", 6) == (3, 2)
        @test board_template_grid("", 4) == (2, 2)       # empty → smallest near-square grid that fits
        @test board_template_grid("", 3) == (2, 2)
        @test board_template_grid("", 1) == (1, 1)
        @test_throws BoardSpecError board_template_grid("comic-banner", 4)
        @test_throws BoardSpecError board_template_grid("9x9", 4)
        # row-major grid areas, the uniform case of plots/layoutTemplates.ts
        @test board_slot_areas(2, 2) == ["1 / 1 / 2 / 2", "1 / 2 / 2 / 3", "2 / 1 / 3 / 2", "2 / 2 / 3 / 3"]

        proj = CciaProject(; uid = "bsp", name = "spec"); proj.root = mktempdir()
        ok(plots; kw...) = expand_board(proj, "B vs T", plots; kw...)

        # A project with no populations still expands a board that references none — pops are optional
        lay = ok([Dict("plot" => "track_measures", "measure" => "live.track.speed", "chart" => "boxplot")])
        @test lay["cols"] == 1 && lay["rows"] == 1
        @test length(lay["contents"]) == 1 && lay["contents"][1] !== nothing
        c = lay["contents"][1]
        @test c["kind"] == "summary" && c["ref"] == "track_measures"
        @test c["state"]["chartType"] == "boxplot" && c["state"]["measure"] == "live.track.speed"
        @test !haskey(c["state"], "vis")        # the panel owns its look — defaultVis() is NOT copied here
        @test !haskey(c["state"], "statUnit")   # nothing said → nothing guessed; the panel fills it

        # unfilled slots stay empty, and the board keeps the requested shape
        lay4 = ok([Dict("plot" => "track_measures"), Dict("plot" => "track_measures")]; template = "2x2")
        @test length(lay4["contents"]) == 4
        @test lay4["contents"][3] === nothing && lay4["contents"][4] === nothing
        @test lay4["activeIndex"] == 0
        # no pops requested → nothing to point the board at, so no scope is forced
        @test lay4["shared"] == Dict{String,Any}()

        # …but when we DO write per-slot `sel`, the board must be told to read it. `shared.scope`
        # defaults to "global" in useSummaryData, and panelSel then takes the board-level `shared.sel`
        # and ignores each slot's own — so an authored board rendered with NO series until the user
        # picked populations by hand. Regression test for exactly that.
        withpops = expand_board(proj, "sel", [Dict("plot" => "track_measures", "pops" => ["B/qc"])];
                                pops = Dict("B/qc" => "live"))
        @test withpops["shared"]["scope"] == "local"
        # A tkey is tagged with the population's OWN family — the same tag the picker puts on it (see
        # plot_population_groups), which is what the frontend builds its tkeys from.
        #
        # This fixture used to say `Dict("B/qc" => "flow")` and expect `live::B/qc`, on the reasoning
        # that "a flow gate is legitimately usable as a live pop". That was a misreading of why the real
        # project stores `live::B/qc/_tracked`: it stores live because the PICKER TAGS those pops live
        # (`load_pop_tree(img, vn, "live")` returns the gate tree, and the derived `_tracked` pops are
        # injected under live). On a TRACKED segmentation a gate is now listed under both flow and live
        # (board_spec_pop_types.jl); an untracked one's gate is flow only. A
        # genuinely flow-tagged population is NOT reachable on track_measures, which offers only
        # live/track/trackclust, and writing `live::` over it would have produced a blank panel.
        @test withpops["contents"][1]["state"]["sel"] == ["live::B/qc"]
        # …and that case is now refused rather than silently mis-tagged
        @test_throws BoardSpecError expand_board(proj, "sel-flow",
            [Dict("plot" => "track_measures", "pops" => ["B/qc"])]; pops = Dict("B/qc" => "flow"))
        # and nothing else is invented in the shared bag — the rest are frontend defaults
        @test collect(keys(withpops["shared"])) == ["scope"]

        # statUnit and imageAgg travel together (utils/statUnitState.ts)
        su = ok([Dict("plot" => "track_measures", "statUnit" => "image")])["contents"][1]["state"]
        @test su["statUnit"] == "image" && su["imageAgg"] == "mean"
        @test ok([Dict("plot" => "track_measures", "statUnit" => "image",
                       "imageAgg" => "median")])["contents"][1]["state"]["imageAgg"] == "median"
        @test ok([Dict("plot" => "track_measures", "statUnit" => "image",
                       "imageAgg" => "sum")])["contents"][1]["state"]["imageAgg"] == "sum"
        # perPop: one of the slot's own populations, stored as the picker keys it ("per nucleus")
        two = Dict("B/qc" => "live", "T/qc" => "live")
        pp = expand_board(proj, "per", [Dict("plot" => "track_measures", "pops" => ["B/qc", "T/qc"],
                                             "perPop" => "T/qc")]; pops = two)
        @test pp["contents"][1]["state"]["perPop"] == "T/qc"
        @test_throws BoardSpecError expand_board(proj, "per-ghost", [Dict("plot" => "track_measures",
            "pops" => ["B/qc", "T/qc"], "perPop" => "X/qc")]; pops = two)          # not one of its pops
        @test_throws BoardSpecError expand_board(proj, "per-alone", [Dict("plot" => "track_measures",
            "pops" => ["T/qc"], "perPop" => "T/qc")]; pops = two)                   # nothing left to divide

        # ── the rejections. Every message must name the offending value AND what was available, because
        # the caller is an agent that can correct itself if told the options.
        @test_throws BoardSpecError ok([])                                    # a board needs a plot
        @test_throws BoardSpecError expand_board(proj, "  ", [Dict("plot" => "track_measures")])
        @test_throws BoardSpecError ok([Dict("measure" => "x")])               # no `plot`
        @test_throws BoardSpecError ok([Dict("plot" => "no_such_plot")])
        @test_throws BoardSpecError ok([Dict("plot" => "track_measures", "chart" => "sankey")])
        @test_throws BoardSpecError ok([Dict("plot" => "track_measures", "measure" => "live.track.nope")])
        @test_throws BoardSpecError ok([Dict("plot" => "track_measures", "statUnit" => "per-cell")])
        @test_throws BoardSpecError ok([Dict("plot" => "track_measures", "statUnit" => "image",
                                             "imageAgg" => "mode")])
        # a population that does not exist would render an empty panel in silence — this is the one
        @test_throws BoardSpecError ok([Dict("plot" => "track_measures", "pops" => ["Ghost/qc"])])

        # ── DERIVED populations must be accepted. `/_tracked` is injected by the picker at query time
        # and is NOT stored in the gating sidecar, so an earlier version of this validator — which
        # walked the persisted populations — rejected "B/qc/_tracked", the population the real project's
        # own boards plot. board_spec_populations now goes through `plot_population_groups`, the same
        # enumerator that fills the picker, so the validator accepts exactly what the GUI offers.
        avail = Dict("B/qc/_tracked" => "live", "T/qc/_tracked" => "live", "B/qc" => "flow")
        d = expand_board(proj, "derived", [Dict("plot" => "track_measures",
                                                "pops" => ["B/qc/_tracked", "T/qc/_tracked"])];
                         pops = avail)["contents"][1]
        @test d["state"]["sel"] == ["live::B/qc/_tracked", "live::T/qc/_tracked"]
        @test d["state"]["popType"] == "live"        # taken from the picker, not guessed
        # …and the tkeys the expander writes must decode back to the pops it was given — read and write
        # describe a board the same way (Decision 2)
        @test [let t = Cecelia._parse_tkey(k); "$(t.valueName)$(t.pop)" end for k in d["state"]["sel"]] ==
              ["B/qc/_tracked", "T/qc/_tracked"]
        # …and a `_tracked` the picker HIDES because it copies a deeper one resolves to that one. Tracking
        # on `/P14qc` makes `P14/_tracked` the same tracks as `P14/P14qc/_tracked`, and the former is
        # what an agent ran clustTracks / the HMM on — the board used to reject it ("no population").
        hid = Dict("P14/P14qc/_tracked" => "live", "P14/P14qc" => "live", "P14/P14qc/B" => "live",
                   "P14/P14qc/B/_tracked" => "live")
        @test board_pop_ref(hid, "P14/_tracked") == "P14/P14qc/_tracked"          # shallowest offered
        @test board_pop_ref(hid, "P14/P14qc/_tracked") == "P14/P14qc/_tracked"    # exact stands
        @test board_pop_ref(hid, "OTI/_tracked") === nothing                      # nothing tracked there
        @test board_pop_ref(hid, "P14/nope") === nothing                          # only derived leaves alias
        @test board_pop_ref(Dict("P14/A/_tracked" => "live", "P14/B/_tracked" => "live"),
                            "P14/_tracked") === nothing                           # two siblings: ambiguous
        dh = expand_board(proj, "hidden-tracked", [Dict("plot" => "track_measures", "pops" => ["P14/_tracked"])];
                          pops = hid)["contents"][1]
        @test dh["state"]["sel"] == ["live::P14/P14qc/_tracked"]
        dv = expand_board(proj, "hidden-tracked-view", [Dict("plot" => "trackPaths", "pops" => ["P14/_tracked"])];
                          pops = hid)["contents"][1]
        @test dv["state"]["sel"] == ["live::P14/P14qc/_tracked"]
        # …and the substitution is REPORTED, per plot, never silent; an exact match reports nothing
        res = Any[]
        expand_board(proj, "hidden-tracked-report",
                     [Dict("plot" => "track_measures", "pops" => ["P14/_tracked", "P14/P14qc"]),
                      Dict("plot" => "trackPaths", "pops" => ["P14/_tracked"])]; pops = hid, resolved_pops = res)
        @test res == [Dict{String,Any}("plot" => 1, "asked" => "P14/_tracked", "stored" => "P14/P14qc/_tracked"),
                      Dict{String,Any}("plot" => 2, "asked" => "P14/_tracked", "stored" => "P14/P14qc/_tracked")]
        # ── popType must REACH the named populations ────────────────────────────────────────────────
        # The panel fetches its list with `plot_pop_types(popType, granularity)` and tags each pop with
        # the family it was found under; a tkey outside that expansion matches nothing and the panel
        # renders empty with no error. So the check is reachability, not membership.
        #
        # Stating the popType the derivation would pick anyway is redundant but fine:
        @test expand_board(proj, "pt-ok", [Dict("plot" => "track_measures", "popType" => "live",
                                                "pops" => ["B/qc/_tracked"])];
                           pops = avail)["contents"][1]["state"]["sel"] == ["live::B/qc/_tracked"]
        # …and "track" is REFUSED even though track_measures offers it. This is the real bug, traced:
        # `plot_pop_types("track", "track") == ["track"]`, track-family pops are gates drawn on per-track
        # measures (`{vn}__tracks.json`), and the project that hit this has none — so the picker returned
        # ZERO populations, all four plots said "Select one or more populations", and nothing errored.
        # A membership check would have passed it: "track" IS in ["live","track","trackclust"].
        e_pt = try expand_board(proj, "pt-bad", [Dict("plot" => "track_measures", "popType" => "track",
                                                     "pops" => ["B/qc/_tracked"])]; pops = avail)
               catch err; err end
        @test e_pt isa BoardSpecError
        @test occursin("track", e_pt.msg) && occursin("live", e_pt.msg)   # names both, so a caller can fix it
        @test occursin("blank", e_pt.msg)                                 # …and says why it matters

        # A CLUSTER board must still work: population_summary's first offered popType is "flow", but
        # trackclust pops are only reachable under "trackclust", so the derivation must walk past the
        # default rather than stamping it. (the "Clustering" board is exactly this shape — an
        # earlier version of this fix, which allowed only the spec's default, would have refused to
        # re-author it.)
        clust = Dict("B/Directed" => "trackclust", "B/Scanning" => "trackclust")
        cl = expand_board(proj, "clust", [Dict("plot" => "population_summary",
                                               "pops" => ["B/Directed", "B/Scanning"])]; pops = clust)
        @test cl["contents"][1]["state"]["popType"] == "trackclust"
        @test cl["contents"][1]["state"]["sel"] == ["trackclust::B/Directed", "trackclust::B/Scanning"]
        # …and explicitly asking for it is accepted, because it reaches them
        @test expand_board(proj, "clust2", [Dict("plot" => "population_summary", "popType" => "trackclust",
                                                 "pops" => ["B/Directed"])];
                           pops = clust)["contents"][1]["state"]["popType"] == "trackclust"
        # a plot that cannot reach the populations at all is refused, naming what it does offer
        e_reach = try expand_board(proj, "unreach", [Dict("plot" => "spatial_interactions",
                                                          "pops" => ["B/Directed"])]; pops = clust)
                  catch err; err end
        @test e_reach isa BoardSpecError && occursin("flow", e_reach.msg)

        # ── compareBy: what makes a board a FIGURE ───────────────────────────────────────────────────
        # Board-level, because useSummaryData destructures compareMode/compareAttr out of the SHARED
        # bag. Without it an authored board sits on the frontend default (single image) — which is how
        # a board built for a 4-mouse experiment came out comparing images, unable to answer the
        # question it was asked.
        one = [Dict("plot" => "track_measures")]
        have = ["Treatment", "Mouse"]   # injected like `pops` — no project on disk needed
        @test !haskey(expand_board(proj, "c0", one)["shared"], "compareMode")   # omitted → untouched
        @test expand_board(proj, "c1", one; compare_by = "per_image", attrs = have)["shared"]["compareMode"] == "per_image"
        @test expand_board(proj, "c2", one; compare_by = "summarised", attrs = have)["shared"]["compareMode"] == "summarised"
        # an attribute name → by_attr
        s_attr = expand_board(proj, "c3", one; compare_by = "Mouse", attrs = have)["shared"]
        @test s_attr["compareMode"] == "by_attr" && s_attr["compareAttr"] == "Mouse"
        @test !haskey(s_attr, "compareAttr2")
        # two combine, in order
        s_two = expand_board(proj, "c4", one; compare_by = "Treatment,Mouse", attrs = have)["shared"]
        @test s_two["compareAttr"] == "Treatment" && s_two["compareAttr2"] == "Mouse"
        # …and an attribute the project does not have is refused, naming the ones it does — grouping by
        # a name nothing carries silently falls back to per-image, i.e. the wrong figure, drawn.
        e_attr = try expand_board(proj, "c5", one; compare_by = "Genotype", attrs = have) catch err; err end
        @test e_attr isa BoardSpecError && occursin("Genotype", e_attr.msg) && occursin("Mouse", e_attr.msg)
        @test_throws BoardSpecError expand_board(proj, "c6", one; compare_by = "Mouse,Treatment,Location", attrs = have)
        # an UNANNOTATED set gets told what to do instead, not just "no such attribute" — this is the
        # common case (nobody annotated the images) and "Available: " with an empty list is a dead end.
        e_none = try expand_board(proj, "c7", one; compare_by = "Mouse", attrs = String[]) catch err; err end
        @test e_none isa BoardSpecError && occursin("per_image", e_none.msg)
        # …and a case slip says so, like channel_indices does for channel names (`mem-TOM`/`mem-Tom`).
        # "not an attribute" next to a list containing what looks like the same word is a dead end.
        e_case = try expand_board(proj, "c8", one; compare_by = "mouse", attrs = have) catch err; err end
        @test e_case isa BoardSpecError && occursin("differs only in case", e_case.msg) &&
              occursin("\"Mouse\"", e_case.msg)
        # more plots than slots
        @test_throws BoardSpecError ok([Dict("plot" => "track_measures") for _ in 1:5]; template = "2x2")

        e = try ok([Dict("plot" => "no_such_plot")]) catch err; err end
        @test e isa BoardSpecError && occursin("no_such_plot", e.msg) && occursin("track_measures", e.msg)

        # ── append_board: ADD-ONLY (Decision 1) ────────────────────────────────────────────────────
        doc = BoardsDoc(3, Any[Dict("id" => 1, "name" => "Track measures")], 1, 1,
                        Dict{String,Any}("tab:1" => Dict("cols" => 1)), true, true)
        doc2, id = append_board(doc, "B vs T", lay)
        @test id == 2 && length(doc2.tabs) == 2
        @test doc2.tabs[1] == doc.tabs[1]                  # the existing board is untouched
        @test haskey(doc2.layouts, "tab:1") && haskey(doc2.layouts, "tab:2")
        @test doc2.next_id == 2 && doc2.version == doc.version   # version is stamped by the writer
        # the user's ACTIVE tab is not stolen — this writes into a project they may have open
        @test doc2.active_id == doc.active_id
        # …but a project with NO boards has no active tab to steal (activeId 0 names nothing): the new
        # board becomes active, or /analysis opens on an empty `tab:0` beside it (#2948)
        doc0, id0 = append_board(BoardsDoc(), "First", lay)
        @test id0 == 1 && doc0.active_id == 1
        # and an activeId left dangling by a removed tab is repaired the same way
        docd, idd = append_board(BoardsDoc(3, Any[Dict("id" => 1, "name" => "A")], 7, 7,
                                           Dict{String,Any}(), true, true), "Next", lay)
        @test docd.active_id == idd
        @test_throws BoardSpecError append_board(doc2, "B vs T", lay)          # duplicate name
        @test_throws BoardSpecError append_board(doc2, "  Track measures ", lay)  # …ignoring whitespace
        # authorship: the route passes `author_stamp()`; the REPL leaves it off
        @test !haskey(doc2.tabs[end], "createdBy")
        by = Dict("profile" => "alice", "via" => "claude", "model" => "claude-opus-5-5")
        docb, _ = append_board(doc2, "Stamped", lay; created_by = by)
        @test docb.tabs[end]["createdBy"] == by

        # ── the name is STORED as it will render (board_display_name) ───────────────────────────────
        # Vue escapes text, so a stored entity displays as the entity — on a tab the authoring tool
        # cannot rename. A real board shipped as "Behaviour &amp; tracking by image" because the agent
        # HTML-escaped the ampersand and nothing repaired it. Repair, don't reject: the intent is
        # unambiguous and an error would spend a round-trip on punctuation.
        @test board_display_name("  Behaviour &amp; tracking  ") == "Behaviour & tracking"
        @test board_display_name("a &lt;b&gt; &quot;c&quot; &#39;d&#39;") == "a <b> \"c\" 'd'"
        @test board_display_name(board_display_name("A &amp; B")) == "A & B"      # idempotent
        # &amp; decodes LAST, so an escaped entity unwinds one level, not two
        @test board_display_name("&amp;lt;not a tag&amp;gt;") == "&lt;not a tag&gt;"
        doc3, _ = append_board(doc2, "Behaviour &amp; tracking", lay)
        @test doc3.tabs[end]["name"] == "Behaviour & tracking"
        # …and the duplicate check sees through the escaping too: the same name twice is still one name
        @test_throws BoardSpecError append_board(doc3, "Behaviour & tracking", lay)
    end

    @testset "board spec expander — board VIEWS (interactive + cluster panels)" begin
        # The views a board hosts besides summary specs, stored as {kind:"interactive", ref, state}. A
        # cluster view must name a run that exists, and one board shows ONE run — the board's
        # useClusterContext reads a single shared.clustPopType/clustSuffix.
        proj = CciaProject(; uid = "bsv", name = "views"); proj.root = mktempdir()
        pops = Dict("Tcells/qc" => "live", "Tcells/qc/_tracked" => "live", "Tcells/qc/P14" => "flow")
        clusters = Dict("clust" => Set(["cells"]), "trackclust" => Set(["movement"]))
        ex(plots; pops = pops, kw...) = expand_board(proj, "stage", plots; pops = pops, clusters = clusters,
                                        image_uids = ["img1", "img2"], kw...)

        lay = ex([Dict("plot" => "clusterMap", "popType" => "trackclust", "suffix" => "movement"),
                  Dict("plot" => "heatmap", "popType" => "trackclust", "suffix" => "movement", "title" => "Heat")])
        @test lay["contents"][1]["kind"] == "interactive" && lay["contents"][1]["ref"] == "clusterMap"
        # the layout is a field: diffusion axes are asked for by name, anything else is refused
        @test ex([Dict("plot" => "clusterMap", "popType" => "trackclust", "suffix" => "movement",
                       "basis" => "diffmap")])["contents"][1]["state"]["basis"] == "diffmap"
        @test_throws BoardSpecError ex([Dict("plot" => "clusterMap", "popType" => "trackclust",
                                             "suffix" => "movement", "basis" => "pca")])
        # the retired view key still authors, and is written as the current one (BOARD_VIEW_ALIASES)
        @test ex([Dict("plot" => "umap", "popType" => "trackclust", "suffix" => "movement")])["contents"][1]["ref"] == "clusterMap"
        @test lay["contents"][1]["state"]["labels"] == true          # the view's own initialState
        @test lay["contents"][2]["state"]["title"] == "Heat"
        @test lay["shared"]["clustPopType"] == "trackclust" && lay["shared"]["clustSuffix"] == "movement"
        # a trackOnly panel defaults to trackclust; and refuses clust
        @test ex([Dict("plot" => "hmmStates", "suffix" => "movement")])["shared"]["clustPopType"] == "trackclust"
        @test_throws BoardSpecError ex([Dict("plot" => "hmmStates", "popType" => "clust", "suffix" => "cells")])
        # a run that does not exist, no suffix, and two runs on one board are all refused
        @test_throws BoardSpecError ex([Dict("plot" => "clusterMap", "suffix" => "nope")])
        @test_throws BoardSpecError ex([Dict("plot" => "clusterMap")])
        @test_throws BoardSpecError ex([Dict("plot" => "clusterMap", "suffix" => "cells"),
                                        Dict("plot" => "heatmap", "popType" => "trackclust", "suffix" => "movement")])

        # track plots take track-family populations, as tkeys, and the board reads them per slot
        tl = ex([Dict("plot" => "trackPaths", "pops" => ["Tcells/qc"], "mode" => "star")])
        @test tl["contents"][1]["state"]["sel"] == ["live::Tcells/qc"]
        @test tl["contents"][1]["state"]["mode"] == "star"
        @test tl["shared"]["scope"] == "local"
        @test_throws BoardSpecError ex([Dict("plot" => "trackPaths", "pops" => ["Tcells/qc/P14"])])   # flow
        @test_throws BoardSpecError ex([Dict("plot" => "trackPaths", "mode" => "spiral")])

        # population positions: any family, one per plot; the family and the frame land in its state
        pp = ex([Dict("plot" => "popPositions", "pops" => ["Tcells/qc/P14"], "frame" => 3)])["contents"][1]["state"]
        @test pp["sel"] == ["flow::Tcells/qc/P14"] && pp["popType"] == "flow" && pp["frame"] == 3
        @test_throws BoardSpecError ex([Dict("plot" => "popPositions", "pops" => ["Tcells/qc", "Tcells/qc/P14"])])
        @test_throws BoardSpecError ex([Dict("plot" => "popPositions", "frame" => -1)])

        # gating strategy: the image must exist; fields map onto the view's own state keys
        g = ex([Dict("plot" => "gatingStrategy", "image" => "img2", "valueName" => "Tcells",
                     "popType" => "live", "pop" => "/qc", "hierarchy" => true)])["contents"][1]["state"]
        @test g["imageUid"] == "img2" && g["valueName"] == "Tcells" && g["rootPop"] == "/qc"
        @test g["popType"] == "live" && g["showHierarchy"] == true
        @test_throws BoardSpecError ex([Dict("plot" => "gatingStrategy", "image" => "nope")])
        # a field the view does not take is named, not dropped
        @test_throws BoardSpecError ex([Dict("plot" => "gatingStrategy", "suffix" => "movement")])
        # board-flagged views nothing in a spec could fill are refused with the reason
        @test_throws BoardSpecError ex([Dict("plot" => "filmstrip")])
        # a figure is named by its file in {project}/figures/; a missing or absent name is refused
        mkpath(joinpath(proj.root, "figures"))
        write(joinpath(proj.root, "figures", "img1_strip.png"), UInt8[0x89])
        @test ex([Dict("plot" => "figure", "name" => "img1_strip.png")])["contents"][1]["state"]["name"] == "img1_strip.png"
        @test_throws BoardSpecError ex([Dict("plot" => "figure", "name" => "nope.png")])
        @test_throws BoardSpecError ex([Dict("plot" => "figure")])
        @test ex([Dict("plot" => "figure", "name" => "x.png")]; figures = ["x.png"])["contents"][1]["ref"] == "figure"
        # a kept analysis: a finished run by name and run, a file optional; anything else refused
        ka = [("tracks", "r1"), ("tracks", "r2"), ("contacts", "r1")]
        a = ex([Dict("plot" => "analysis", "name" => "tracks", "run" => "r2")]; analyses = ka)["contents"][1]
        @test a["ref"] == "analysis" && a["state"]["name"] == "tracks" && a["state"]["run"] == "r2"
        @test ex([Dict("plot" => "analysis", "name" => "tracks", "run" => "r1", "file" => "t.csv")];
                 analyses = ka)["contents"][1]["state"]["file"] == "t.csv"      # files unknown: kept as named
        # with the run's file list known, the file must be one it wrote (a typo would show another file)
        kf = Dict(("tracks", "r1") => ["t.csv", "speed.png"])
        @test ex([Dict("plot" => "analysis", "name" => "tracks", "run" => "r1", "file" => "speed.png")];
                 analyses = kf)["contents"][1]["state"]["file"] == "speed.png"
        @test_throws BoardSpecError ex([Dict("plot" => "analysis", "name" => "tracks", "run" => "r1", "file" => "t.cvs")]; analyses = kf)
        # a file the view never opens (it lists it, then shows another) is refused even when listed
        @test_throws BoardSpecError ex([Dict("plot" => "analysis", "name" => "tracks", "run" => "r1", "file" => "params.json")];
                                       analyses = Dict(("tracks", "r1") => ["params.json", "t.csv"]))
        @test_throws BoardSpecError ex([Dict("plot" => "analysis", "name" => "tracks")]; analyses = ka)
        @test_throws BoardSpecError ex([Dict("plot" => "analysis", "run" => "r1")]; analyses = ka)
        @test_throws BoardSpecError ex([Dict("plot" => "analysis", "name" => "contacts", "run" => "r2")]; analyses = ka)
        @test_throws BoardSpecError ex([Dict("plot" => "analysis", "name" => "tracks", "run" => "r1")]; analyses = Tuple{String,String}[])
        # views and summary specs mix on one board
        mix = ex([Dict("plot" => "hmmStateCards", "valueName" => "Tcells"),
                  Dict("plot" => "track_measures", "measure" => "live.track.speed")])
        @test mix["contents"][1]["ref"] == "hmmStateCards" && mix["contents"][2]["kind"] == "summary"
        @test !haskey(mix["shared"], "clustSuffix")

        # a spec on the legacy single `dataSource.popType` (segmentation_qc: "labels") offers that one
        # family — it used to refuse every population, as if it offered none
        qc = ex([Dict("plot" => "segmentation_qc", "chart" => "count", "pops" => ["Tcells/labels"])];
                pops = Dict("Tcells/labels" => "labels"))
        @test qc["contents"][1]["state"]["sel"] == ["labels::Tcells/labels"]
        @test qc["contents"][1]["state"]["popType"] == "labels"
    end

    @testset "Workbench agent units (WORKBENCH_PLAN P2)" begin
        # The agent's add to a set's Workbench: the board spec's own expansion, limited to what the
        # Workbench shows, appended to a list the browser never writes.
        proj = CciaProject(; uid = "wbu", name = "wb"); proj.root = mktempdir()
        pops = Dict("T/qc/OTI" => "live")
        units = expand_workbench_units(proj, [
            Dict("plot" => "track_measures", "measure" => "live.track.speed", "pops" => ["T/qc/OTI"]),
            Dict("plot" => "runs"),
            Dict("plot" => "trackPaths", "pops" => ["T/qc/OTI"])]; pops = pops)
        @test [u["ref"] for u in units] == ["track_measures", "runs", "trackPaths"]   # caller's order
        @test units[1]["kind"] == "summary" && units[1]["state"]["sel"] == ["live::T/qc/OTI"]
        @test units[2] == Dict("kind" => "interactive", "ref" => "runs", "state" => Dict{String,Any}())
        @test units[3]["kind"] == "interactive" && units[3]["state"]["sel"] == ["live::T/qc/OTI"]

        # not on the Workbench: a clustering view, a view the GUI picks, fields on a set view
        @test_throws BoardSpecError expand_workbench_units(proj, [Dict("plot" => "heatmap", "suffix" => "a")]; pops = pops)
        @test_throws BoardSpecError expand_workbench_units(proj, [Dict("plot" => "filmstrip")]; pops = pops)
        @test_throws BoardSpecError expand_workbench_units(proj, [Dict("plot" => "runs", "pops" => ["T/qc/OTI"])]; pops = pops)
        @test_throws BoardSpecError expand_workbench_units(proj, Any[]; pops = pops)
        # no images unit: the page's own image table lists the set, and the refusal says so
        e = try expand_workbench_units(proj, [Dict("plot" => "images")]; pops = pops) catch err; err end
        @test e isa BoardSpecError && occursin("own image table", e.msg)
        # an error from the board expander names the CALLER's index, not the sub-list's
        e = try expand_workbench_units(proj, [Dict("plot" => "runs"), Dict("plot" => "no_such_plot")]; pops = pops)
            catch err; err end
        @test e isa BoardSpecError && occursin("plots[2]", e.msg) && !occursin("plots[1]", e.msg)

        # the Workbench's own views with fields: one image's population tree, one kept analysis run
        own = expand_workbench_units(proj, [
            Dict("plot" => "populations"),
            Dict("plot" => "populations", "image" => "imgA", "popType" => "track"),
            Dict("plot" => "analysis", "name" => "speeds", "run" => "r1")];
            pops = pops, image_uids = ["imgA"], kept = [("speeds", "r1")])
        @test own[1] == Dict("kind" => "interactive", "ref" => "populations", "state" => Dict{String,Any}())
        @test own[2]["state"] == Dict("imageUid" => "imgA", "popType" => "track")
        @test own[3]["state"] == Dict("name" => "speeds", "run" => "r1")
        bad(p) = expand_workbench_units(proj, [p]; pops = pops, image_uids = ["imgA"], kept = [("speeds", "r1")])
        @test_throws BoardSpecError bad(Dict("plot" => "populations", "image" => "nope"))
        @test_throws BoardSpecError bad(Dict("plot" => "populations", "popType" => "clust"))
        @test_throws BoardSpecError bad(Dict("plot" => "populations", "pops" => ["T/qc/OTI"]))
        @test_throws BoardSpecError bad(Dict("plot" => "analysis", "name" => "speeds"))
        @test_throws BoardSpecError bad(Dict("plot" => "analysis", "name" => "speeds", "run" => "r2"))
        # read from disk: only a finished run (it has its record), and a file it wrote
        kd = joinpath(proj.root, Cecelia.KEPT_ANALYSIS_DIR, "speeds")
        mkpath(joinpath(kd, "r1")); mkpath(joinpath(kd, "r2"))          # r2 has no record: unfinished
        write(joinpath(kd, "r1", Cecelia.KEPT_RUN_RECORD), """{"run":"r1","images":[],"files":["speed.png"]}""")
        disk(p) = expand_workbench_units(proj, [p]; pops = pops)
        @test disk(Dict("plot" => "analysis", "name" => "speeds", "run" => "r1", "file" => "speed.png"))[1]["state"] ==
              Dict("name" => "speeds", "run" => "r1", "file" => "speed.png")
        @test_throws BoardSpecError disk(Dict("plot" => "analysis", "name" => "speeds", "run" => "r2"))
        @test_throws BoardSpecError disk(Dict("plot" => "analysis", "name" => "speeds", "run" => "r1", "file" => "nope.png"))
        # a scratch unit: a figure or table in the project's scratch/, stored relative to it
        sd = joinpath(proj.root, "scratch", "20261214-1200-ab12"); mkpath(sd); write(joinpath(sd, "h.png"), "png")
        sc = expand_workbench_units(proj, [Dict("plot" => "scratch", "file" => joinpath(sd, "h.png"), "title" => "Speeds")]; pops = pops)
        @test sc[1] == Dict("kind" => "interactive", "ref" => "scratch",
                            "state" => Dict{String,Any}("file" => "20261214-1200-ab12/h.png", "title" => "Speeds",
                                                        "sha256" => bytes2hex(Cecelia.SHA.sha256("png"))))
        @test_throws BoardSpecError bad(Dict("plot" => "scratch"))
        @test_throws BoardSpecError bad(Dict("plot" => "scratch", "file" => "20261214-1200-ab12/gone.png"))
        @test_throws BoardSpecError bad(Dict("plot" => "scratch", "file" => "../ccid.json"))
        @test_throws BoardSpecError bad(Dict("plot" => "scratch", "file" => "20261214-1200-ab12/h.png", "pops" => ["T/qc/OTI"]))

        # append-only, stamped, ids unique; an earlier unit is never rewritten
        set = CciaSet(; uid = "wbset", dir = mktempdir())
        @test read_workbench_units(set) == Any[]
        a = append_workbench_units!(set, units[1:2]; created_by = Dict("via" => "claude"))
        b = append_workbench_units!(set, units[3:3])
        have = read_workbench_units(set)
        @test length(have) == 3
        @test [string(u[:id]) for u in have] == vcat([u["id"] for u in a], [u["id"] for u in b])
        @test length(unique(string(u[:id]) for u in have)) == 3
        @test string(have[1][:createdBy][:via]) == "claude" && !haskey(have[3], :createdBy)
        # an add naming a Blackboard thread puts every unit of it in that section (one add = one round)
        c = append_workbench_units!(set, units[1:2]; thread = ("ENTRY1", "s02"))
        have = read_workbench_units(set)
        @test all(string(u[:entry]) == "ENTRY1" && string(u[:section]) == "s02" for u in have[4:5])
        @test all(!haskey(u, :entry) for u in have[1:3])
        @test length(unique(string(u[:at]) for u in have[4:5])) == 1
        # an unreadable list is an error, so an add cannot write over units it could not read
        write(workbench_units_path(set), "{not json")
        @test_throws Exception append_workbench_units!(set, units[1:1])
        @test read(workbench_units_path(set), String) == "{not json"
    end

    @testset "Canvas agent units: a parked or resolved thread keeps its figures (WORKBENCH_ROUNDS Decision 9)" begin
        root = mktempdir(); sd = joinpath(root, "scratch", "s1"); mkpath(sd)
        PNG = UInt8[0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A]
        put(name, bytes) = (write(joinpath(sd, name), bytes); bytes2hex(Cecelia.SHA.sha256(bytes)))
        unit(name, sha) = Dict{String,Any}("kind" => "interactive", "ref" => "scratch",
                                          "state" => Dict{String,Any}("file" => "s1/$name", "sha256" => sha))
        ha = put("a.png", vcat(PNG, UInt8[1])); hb = put("b.png", vcat(PNG, UInt8[2]))
        hc = put("t.csv", Vector{UInt8}("x\n1\n")); hd = put("d.png", vcat(PNG, UInt8[3]))
        hbig = put("big.png", vcat(PNG, zeros(UInt8, 64)))
        set = CciaSet(; uid = "keepset", dir = mktempdir())
        add = append_workbench_units!(set, [unit("a.png", ha), unit("b.png", hb), unit("t.csv", hc), unit("d.png", hd),
                                            unit("big.png", hbig)]; thread = ("E1", "s01"))
        other = append_workbench_units!(set, [unit("a.png", ha)]; thread = ("E2", "s01"))
        loose = append_workbench_units!(set, [unit("a.png", ha)])
        put("b.png", vcat(PNG, UInt8[9]))                      # redrawn under the same name since
        rm(joinpath(sd, "d.png"))                               # swept
        written = Vector{UInt8}[]
        fake(png, u) = (push!(written, png); "cap-$(length(written))")
        keep() = keep_workbench_figures!(root, [set], "E1"; write_capture = fake, max_bytes = 32)
        recs = keep()
        byunit = Dict(r["unitId"] => r for r in recs)
        @test length(recs) == 5                                  # every E1 scratch unit, no other thread's
        @test byunit[add[1]["id"]]["captureId"] == "cap-1" && written == [vcat(PNG, UInt8[1])]   # the bytes added
        @test byunit[add[2]["id"]]["reason"] == "redrawn since it was added"
        @test byunit[add[3]["id"]]["reason"] == "not a picture"
        @test byunit[add[4]["id"]]["reason"] == "gone from scratch"
        @test startswith(byunit[add[5]["id"]]["reason"], "over")
        @test all(r["entryId"] == "E1" for r in recs) && !any(haskey(byunit, u["id"]) for u in vcat(other, loose))
        # add-only: a second keep (reopened, resolved again) copies nothing twice and retries no refusal
        @test isempty(keep()) && length(written) == 1
        # a later add keeps the kept list, and its own E1 unit is kept the next time
        later = append_workbench_units!(set, [unit("a.png", ha)]; thread = ("E1", "s02"))
        @test length(read_workbench_kept(set)) == 5
        @test [r["unitId"] for r in keep()] == [later[1]["id"]]
        @test workbench_kept_captures([set], "E1") == ["cap-1", "cap-2"]
        @test isempty(workbench_kept_captures([set], "E2"))
        @test length(read_workbench_units(set)) == 8             # a keep never touches the units
    end

    @testset "Canvas agent units: a backfill dates its add and links units into a thread (WORKBENCH_ROUNDS Decision 11)" begin
        root = mktempdir(); sd = joinpath(root, "scratch", "s1"); mkpath(sd)
        PNG = UInt8[0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A]
        put(name, bytes) = (write(joinpath(sd, name), bytes); bytes2hex(Cecelia.SHA.sha256(bytes)))
        unit(name, sha) = Dict{String,Any}("kind" => "interactive", "ref" => "scratch",
                                          "state" => Dict{String,Any}("file" => "s1/$name", "sha256" => sha))
        ha = put("a.png", vcat(PNG, UInt8[1])); hb = put("b.png", vcat(PNG, UInt8[2]))
        set = CciaSet(; uid = "linkset", dir = mktempdir())
        loose = append_workbench_units!(set, [unit("a.png", ha)])
        own = append_workbench_units!(set, [unit("b.png", hb)]; thread = ("OLD", "s01"))
        # a backfill add is dated at the call it recovers and marked with it
        bf = append_workbench_units!(set, [unit("b.png", hb)]; at = "2026-12-18T05:31:00.000Z",
                                     backfill = Dict("session" => "sess-1", "call" => 7), thread = ("BF", "s07"))
        @test bf[1]["at"] == "2026-12-18T05:31:00.000Z" && bf[1]["backfill"] == Dict("session" => "sess-1", "call" => 7)
        @test !haskey(loose[1], "backfill")
        # links: the thread a unit gets after it was added; its own entry wins while it exists
        live = Set(["BF", "OLD"]); exists = e -> e in live
        added = link_workbench_units!(set, [(loose[1]["id"], "BF", "s02"), (own[1]["id"], "BF", "s03")]; exists)
        @test [(l["unitId"], l["entryId"], l["section"]) for l in added] ==
              [(loose[1]["id"], "BF", "s02"), (own[1]["id"], "BF", "s03")]
        links = read_workbench_links(set)
        u(i) = read_workbench_units(set)[i]
        @test workbench_unit_thread(u(1), links; exists) == ("BF", "s02")
        @test workbench_unit_thread(u(2), links; exists) == ("OLD", "s01")       # its own entry still exists
        delete!(live, "OLD")
        @test workbench_unit_thread(u(2), links; exists) == ("BF", "s03")        # a deleted entry is no thread
        # a unit already resolving to that section is not linked again; a newer link wins
        @test isempty(link_workbench_units!(set, [(loose[1]["id"], "BF", "s02")]; exists))
        link_workbench_units!(set, [(loose[1]["id"], "BF", "s05")]; exists)
        @test workbench_unit_thread(u(1), read_workbench_links(set); exists) == ("BF", "s05")
        delete!(live, "BF")
        @test workbench_unit_thread(u(1), read_workbench_links(set); exists) === nothing
        push!(live, "BF")
        # an unknown unit is refused before writing
        @test_throws BoardSpecError link_workbench_units!(set, [(loose[1]["id"], "BF", "s09"), ("nope", "BF", "s01")]; exists)
        @test length(read_workbench_links(set)) == 3
        # every writer keeps the others' lists: an add and a keep after links drop none
        append_workbench_units!(set, [unit("a.png", ha)])
        fake(png, u) = "cap-$(u["id"])"
        recs = keep_workbench_figures!(root, [set], "BF"; write_capture = fake, max_bytes = 1 << 20, exists)
        # BF's figures: its own add, and both linked units (OLD is gone, so `own` follows its link)
        @test sort([r["unitId"] for r in recs]) == sort([bf[1]["id"], loose[1]["id"], own[1]["id"]])
        @test length(read_workbench_links(set)) == 3 && length(read_workbench_units(set)) == 4
        @test length(read_workbench_kept(set)) == 3
        # the record is deleted and a re-run relinks into a new one: kept for it too, with the same capture
        delete!(live, "BF"); push!(live, "BF2")
        link_workbench_units!(set, [(loose[1]["id"], "BF2", "s01")]; exists)
        copied = Ref(0)
        again = keep_workbench_figures!(root, [set], "BF2"; write_capture = (png, u) -> (copied[] += 1; "new"),
                                        max_bytes = 1 << 20, exists)
        @test [(r["unitId"], r["captureId"]) for r in again] == [(loose[1]["id"], "cap-$(loose[1]["id"])")]
        @test copied[] == 0 && workbench_kept_captures([set], "BF2") == ["cap-$(loose[1]["id"])"]
    end

    @testset "Canvas agent units: pages and replaces (WORKBENCH_PLAN Step 1)" begin
        proj = CciaProject(; uid = "cvu", name = "cv"); proj.root = mktempdir()
        pops = Dict("T/qc/OTI" => "live")
        # one page test behind the picker and the add: a single page, or a page with its popType subset
        @test spec_on_page(Dict("module" => "segment"), "segment") == (true, nothing)
        @test spec_on_page(Dict("modules" => Dict("phenotype" => ["flow"])), "phenotype") == (true, ["flow"])
        @test spec_on_page(Dict("modules" => Dict("phenotype" => ["flow"])), "segment") == (false, nothing)
        pages = canvas_pages()
        @test pages[1] == "workbench" && "phenotype" in pages && "behaviourAnalysis" in pages && "segment" in pages
        # a module page takes the summary plots its own picker offers, stamped with the page
        u = expand_workbench_units(proj, [Dict("plot" => "track_measures", "measure" => "live.track.speed",
                                               "pops" => ["T/qc/OTI"])]; page = "behaviourAnalysis", pops = pops)
        @test u[1]["kind"] == "summary" && u[1]["page"] == "behaviourAnalysis"
        # the Workbench unit carries no page, as every unit written before pages
        @test !haskey(expand_workbench_units(proj, [Dict("plot" => "runs")]; pops = pops)[1], "page")
        why(page, p) = (try expand_workbench_units(proj, [p]; page, pops = pops); nothing catch e; e end)
        # a plot from another page: refused, naming where it is
        e = why("phenotype", Dict("plot" => "track_measures", "measure" => "live.track.speed", "pops" => ["T/qc/OTI"]))
        @test e isa BoardSpecError && occursin("not offered on the phenotype page", e.msg) && occursin("behaviourAnalysis", e.msg)
        # a view: Workbench only
        e = why("phenotype", Dict("plot" => "runs"))
        @test e isa BoardSpecError && occursin("Workbench", e.msg)
        # a popType the page does not offer for a shared spec (Phenotype: flow / clust, not track)
        e = (try expand_workbench_units(proj, [Dict("plot" => "population_summary", "popType" => "track",
                                                     "pops" => ["T/qc/OTI"])];
                                        page = "phenotype", pops = Dict("T/qc/OTI" => "track")); nothing catch err; err end)
        @test e isa BoardSpecError && occursin("phenotype page offers popType", e.msg)
        # an unknown page lists the pages
        e = why("nowhere", Dict("plot" => "runs"))
        @test e isa BoardSpecError && occursin("Pages: workbench", e.msg)

        # replaces: kept on the unit; checked against this set's units on append
        set = CciaSet(; uid = "cvset", dir = mktempdir())
        a = append_workbench_units!(set, expand_workbench_units(proj, [Dict("plot" => "runs")]; pops = pops))
        b = append_workbench_units!(set, u)                                   # a behaviour unit
        r = expand_workbench_units(proj, [Dict("plot" => "runs", "replaces" => a[1]["id"])]; pops = pops)
        @test r[1]["replaces"] == a[1]["id"] && !haskey(r[1]["state"], "replaces")
        c = append_workbench_units!(set, r)
        @test c[1]["replaces"] == a[1]["id"]
        # replaced twice: refused (the redraw replaces the latest); unknown id; another page's unit
        @test_throws BoardSpecError append_workbench_units!(set, r)
        @test_throws BoardSpecError append_workbench_units!(set,
            expand_workbench_units(proj, [Dict("plot" => "runs", "replaces" => "nope")]; pops = pops))
        e = try append_workbench_units!(set, expand_workbench_units(proj,
                [Dict("plot" => "runs", "replaces" => b[1]["id"])]; pops = pops)); nothing catch err; err end
        @test e isa BoardSpecError && occursin("behaviourAnalysis page", e.msg)
        @test_throws BoardSpecError expand_workbench_units(proj, [Dict("plot" => "runs", "replaces" => 3)]; pops = pops)
        # a redraw naming no populations draws the replaced unit's, with their popType (not the spec's first)
        set2 = CciaSet(; uid = "cvset2", dir = mktempdir())
        bpops = Dict("T/qc/OTI" => "track")
        o = append_workbench_units!(set2, expand_workbench_units(proj, [Dict("plot" => "population_summary",
                "popType" => "track", "pops" => ["T/qc/OTI"])]; page = "behaviourAnalysis", pops = bpops))
        @test o[1]["state"]["popType"] == "track"
        rd = append_workbench_units!(set2, expand_workbench_units(proj, [Dict("plot" => "population_summary",
                "replaces" => o[1]["id"])]; page = "behaviourAnalysis", pops = bpops))
        @test rd[1]["state"]["popType"] == "track" && rd[1]["state"]["sel"] == o[1]["state"]["sel"]
        @test rd[1]["inheritedPops"] === true && !haskey(rd[1], "_inheritPops")
        # naming only the same popType still keeps the populations; another popType does not take them
        same = append_workbench_units!(set2, expand_workbench_units(proj, [Dict("plot" => "population_summary",
                "popType" => "track", "replaces" => rd[1]["id"])]; page = "behaviourAnalysis", pops = bpops))
        @test same[1]["inheritedPops"] === true && same[1]["state"]["sel"] == o[1]["state"]["sel"]
        rd = same
        # one that names them keeps its own
        own_pops = append_workbench_units!(set2, expand_workbench_units(proj, [Dict("plot" => "population_summary",
                "popType" => "track", "pops" => ["T/qc/OTI"], "replaces" => rd[1]["id"])]; page = "behaviourAnalysis", pops = bpops))
        @test !haskey(own_pops[1], "inheritedPops")
        # a redraw is the same plot: a different view or spec in its place is refused
        sd = joinpath(proj.root, "scratch", "s1"); mkpath(sd); write(joinpath(sd, "f.png"), "png")
        e = try append_workbench_units!(set, expand_workbench_units(proj,
                [Dict("plot" => "scratch", "file" => "s1/f.png", "replaces" => c[1]["id"])]; pops = pops)); nothing catch err; err end
        @test e isa BoardSpecError && occursin("same plot", e.msg)
        # per-page reads; a refused append wrote nothing
        @test length(read_workbench_units(set)) == 3
        @test [string(x[:id]) for x in read_workbench_units(set; page = "workbench")] == [a[1]["id"], c[1]["id"]]
        @test [string(x[:id]) for x in read_workbench_units(set; page = "behaviourAnalysis")] == [b[1]["id"]]
        @test read_workbench_units(set; page = "phenotype") == Any[]
    end

    @testset "boards document — one reader, both shapes, versioned writes" begin
        # analysisBoards.json has had two shapes. The tab ARRAY used to sit at `tabs.tabs` (a TabGroup
        # nested under `tabs`) — the collision that made a second parser read `b.tabs` as the array and
        # report NO boards on every project that had them. Both are read; only the flat one is written.
        dir = mktempdir()
        p = boards_doc_path(dir)
        @test endswith(p, joinpath("settings", "analysisBoards.json"))

        d0 = read_boards_doc(p)                                   # no file at all
        @test !d0.present && d0.readable && isempty(d0.tabs) && d0.version == 0

        mkpath(dirname(p))
        legacy = Dict("tabs" => Dict("tabs" => [Dict("id" => 1, "name" => "A")], "activeId" => 1, "nextId" => 2),
                      "layouts" => Dict("tab:1" => Dict("cols" => 2, "rows" => 1)))
        write(p, JSON3.write(legacy))
        d = read_boards_doc(p)
        @test d.present && d.readable
        @test length(d.tabs) == 1 && string(d.tabs[1]["name"]) == "A"
        @test d.active_id == 1 && d.next_id == 2
        @test d.version == 0                                      # no version key → 0, not an error
        @test haskey(d.layouts, "tab:1")                          # String keys, not JSON3 Symbols

        # writing converts to the flat shape and stamps the version
        write_boards_doc(p, d; version = d.version + 1)
        raw = JSON3.read(read(p, String))
        @test raw[:version] == 1
        @test raw[:tabs] isa AbstractVector                        # flat: the array is at the top level
        @test raw[:activeId] == 1 && raw[:nextId] == 2
        d2 = read_boards_doc(p)
        @test d2.version == 1 && length(d2.tabs) == 1 && d2.active_id == 1

        # a file that exists but cannot be parsed is NOT "no boards" — that silence hid the last bug
        write(p, "{not json")
        d3 = @test_logs (:warn,) match_mode=:any read_boards_doc(p)
        @test d3.present && !d3.readable

        # normalise_boards is pure, so the autosave route runs an incoming payload through exactly the
        # same reader as a load from disk
        n = normalise_boards(Dict("version" => 7, "tabs" => [Dict("id" => 2, "name" => "B")],
                                  "activeId" => 2, "nextId" => 3, "layouts" => Dict()))
        @test n.version == 7 && n.active_id == 2 && length(n.tabs) == 1
        @test normalise_boards("not a document").readable == false
        # the payload the client gets always carries the version its next write must echo
        @test boards_doc_payload(n)["version"] == 7
    end

    @testset "board read-back summarises what a board plots" begin
        # The boards file is written by the FRONTEND, so every field here is optional by construction:
        # a board from an older schema must degrade to fewer fields, never throw.
        # See docs/todo/MCP_BOARD_AUTHORING_PLAN.md, Phase 0.
        proj = CciaProject(; uid = "bdP", name = "boards"); proj.root = mktempdir()
        @test board_summaries(proj) == Any[]                       # no file yet

        mkpath(joinpath(proj.root, "settings"))
        bf = joinpath(proj.root, "settings", "analysisBoards.json")
        # The slot shape below is COPIED from a real analysisBoards.json, not hand-authored to match
        # the parser — note `title` inside the `vis` bag, which is where the frontend actually puts it.
        # An invented fixture is what certified both bugs in this file's history.
        _slot(unit) = Dict("kind" => "summary", "ref" => "track_measures",
                           "state" => Dict("specId" => "track_measures", "measure" => "live.track.speed",
                                           "chartType" => "boxplot", "popType" => "live",
                                           "sel" => ["live::B/qc", "live::T/qc"],
                                           "groupBy" => "live.cell.hmm.state.movement",
                                           "statUnit" => unit, "imageAgg" => "mean",
                                           "vis" => Dict("title" => "Speed", "logScale" => false)))
        write(bf, JSON3.write(Dict(
            "tabs" => Dict("tabs" => [Dict("id" => 1, "name" => "Track measures"),
                                      Dict("id" => 4, "name" => "Per image measures"),
                                      Dict("id" => 2, "name" => "Empty board")],
                           "activeId" => 1, "nextId" => 5),
            "layouts" => Dict(
                "tab:1" => Dict("cols" => 2, "rows" => 1, "contents" => [
                    _slot("individual"),
                    nothing,                                        # an empty slot is omitted
                ]),
                "tab:4" => Dict("cols" => 2, "rows" => 1, "contents" => [_slot("image")]),
                # tab 2 has no layout entry at all — a real state (tab created, never filled)
            ))))

        b = board_summaries(proj)
        @test length(b) == 3
        @test b[1]["name"] == "Track measures" && b[1]["cols"] == 2 && b[1]["rows"] == 1
        @test length(b[1]["plots"]) == 1                            # the nothing slot is dropped
        pl = b[1]["plots"][1]
        @test pl["kind"] == "summary" && pl["ref"] == "track_measures"
        @test pl["measure"] == "live.track.speed" && pl["chart"] == "boxplot"
        @test pl["groupBy"] == "live.cell.hmm.state.movement"
        @test pl["pops"] == ["B/qc", "T/qc"]                        # tkeys decoded to valueName/pop
        # the caption comes from state.vis.title — reading state.title returned nothing on every real
        # board, and the old fixture put it there and asserted it worked
        @test pl["title"] == "Speed"

        # THE REGRESSION. These two boards differ ONLY in summary level, and the summary must say so:
        # "Track measures" plots every track, "Per image measures" collapses each image to its mean.
        # While `statUnit` was dropped they serialised identically, and the observer reported a
        # duplicate board that wasn't one — a confident false claim about the user's own work.
        pi = b[2]["plots"][1]
        @test pl["statUnit"] == "individual" && pi["statUnit"] == "image"
        @test pl != pi
        @test pl["imageAgg"] == "mean" && pi["imageAgg"] == "mean"  # the pair travels together
        # a tab with no layout is reported, blank, rather than skipped
        @test b[3]["name"] == "Empty board" && isempty(b[3]["plots"])

        # highlighted pops + the clustered feature list define what a cluster plot SAYS
        write(bf, JSON3.write(Dict(
            "tabs" => Dict("tabs" => [Dict("id" => 1, "name" => "Clustering")]),
            "layouts" => Dict("tab:1" => Dict("cols" => 1, "rows" => 1, "contents" => [
                Dict("kind" => "summary", "ref" => "state_signature",
                     "state" => Dict("specId" => "state_signature", "hl" => ["/Directed", "/Scanning"],
                                     "features" => ["live.track.speed", "live.track.straightness"]))])))))
        pl = board_summaries(proj)[1]["plots"][1]
        @test pl["highlight"] == ["/Directed", "/Scanning"]
        @test pl["features"] == ["live.track.speed", "live.track.straightness"]

        # The pair is copied straight through — no default resolved, no guess about which slots have a
        # summary level. The panel persists it explicitly and clears it when the plot has none
        # (frontend/src/utils/statUnitState.ts), so a slot with no `statUnit` genuinely has no summary
        # level. A board written before that (or an interactive view) simply reports neither.
        write(bf, JSON3.write(Dict(
            "tabs" => Dict("tabs" => [Dict("id" => 1, "name" => "no summary level"),
                                      Dict("id" => 2, "name" => "image-level")]),
            "layouts" => Dict(
                "tab:1" => Dict("contents" => [
                    Dict("kind" => "summary", "ref" => "track_measures",
                         "state" => Dict("measure" => "live.track.speed")),      # neither key present
                    Dict("kind" => "interactive", "ref" => "umap", "state" => Dict())]),
                "tab:2" => Dict("contents" => [
                    Dict("kind" => "summary", "ref" => "track_measures",
                         "state" => Dict("measure" => "live.track.speed",
                                         "statUnit" => "image", "imageAgg" => "median"))])))))
        bb = board_summaries(proj)
        @test !haskey(bb[1]["plots"][1], "statUnit") && !haskey(bb[1]["plots"][1], "imageAgg")
        @test !haskey(bb[1]["plots"][2], "statUnit")     # nothing invented for an interactive view
        @test bb[2]["plots"][1]["statUnit"] == "image" && bb[2]["plots"][1]["imageAgg"] == "median"
        @test bb[1]["plots"][1] != bb[2]["plots"][1]     # distinguishable, which is the point

        # a slot showing its plot type's OWN measure stores none — the summary names it anyway (4kS67f: a
        # speed plot read as "speed not shown on either board")
        write(bf, JSON3.write(Dict(
            "tabs" => Dict("tabs" => [Dict("id" => 1, "name" => "defaults")]),
            "layouts" => Dict("tab:1" => Dict("contents" => [
                Dict("kind" => "summary", "ref" => "track_measures", "state" => Dict("chartType" => "boxplot"))])))))
        @test board_summaries(proj)[1]["plots"][1]["measure"] == "live.track.speed"

        # degradation: a slot with no state, and an unparseable file. The slot was saved under the
        # retired `umap` key, so the reader also reports it under the current one (normalise_boards).
        write(bf, JSON3.write(Dict(
            "tabs" => Dict("tabs" => [Dict("id" => 1, "name" => "bare")]),
            "layouts" => Dict("tab:1" => Dict("contents" => [Dict("kind" => "interactive", "ref" => "umap")])))))
        b = board_summaries(proj)
        @test b[1]["plots"][1]["ref"] == "clusterMap" && !haskey(b[1]["plots"][1], "measure")
        @test b[1]["cols"] == 0                                     # missing grid → 0, not an error
        write(bf, "{not json")
        @test (@test_logs (:warn,) match_mode=:any board_summaries(proj)) == Any[]

        # A top-level `tabs` ARRAY is the CURRENT shape (it was the legacy `tabs.tabs` nesting that this
        # reader used to choke on), so it must read as a real board rather than warn.
        write(bf, JSON3.write(Dict("version" => 4, "tabs" => [Dict("id" => 9, "name" => "flat")],
                                   "activeId" => 9, "nextId" => 10, "layouts" => Dict())))
        fb = board_summaries(proj)
        @test length(fb) == 1 && fb[1]["name"] == "flat" && isempty(fb[1]["plots"])

        # A present-but-unreadable file must WARN, not quietly read as "no boards" — that silence is
        # what hid the `_board_tabs` bug (it read `b.tabs` as the array, a shape the frontend never
        # writes, and reported none on every real project for as long as it existed).
        write(bf, JSON3.write([1, 2, 3]))          # valid JSON, not a document
        @test (@test_logs (:warn,) match_mode=:any board_summaries(proj)) == Any[]

        # ...but the document the autosave writes for a project with NO boards yet (copied from a real
        # one) is not unreadable and must stay quiet — it warned on every observer read. Tabs missing
        # while layouts exist is still the misread signature, and still warns.
        write(bf, JSON3.write(Dict("version" => 1, "tabs" => [], "activeId" => 0, "nextId" => 0,
                                   "layouts" => Dict())))
        @test (@test_logs board_summaries(proj)) == Any[]
        write(bf, JSON3.write(Dict("version" => 1, "tabs" => [],
                                   "layouts" => Dict("tab:1" => Dict("contents" => [])))))
        @test (@test_logs (:warn,) match_mode=:any board_summaries(proj)) == Any[]
    end

    @testset "analysis lineage (Slice A synthesizer)" begin
        proj = CciaProject(; uid = "linP", name = "lineage"); proj.root = mktempdir()
        s = CciaSet(; uid = "linS", dir = mktempdir())
        push!(proj._sets, s); push!(proj.set_uids, s.uid)

        # i1 — full pipeline: import → segment(A,B) → track(A) → cluster(A/movement); A gated (flow)
        i1 = CciaImage(; uid = "i1", dir = mktempdir())
        i1.label_props = Dict("A" => "A.h5ad", "B" => "B.h5ad")
        lp1 = img_label_props_dir(i1); mkpath(lp1)
        touch(img_track_props_path(i1, "A"))                       # A is tracked
        open(joinpath(lp1, "A__tracks.clustfeatures.json"), "w") do f
            JSON3.write(f, Dict("movement" => Dict("features" => ["live.track.speed"], "partOf" => ["i1"])))
        end
        g1 = PopulationTree(; pop_type = "flow", value_name = "A")
        add_pop!(g1, "CD3"; gate = RectangleGate("c1", "c2", 0.0, 1.0, 0.0, 1.0))
        save_pop_tree!(g1, i1)
        append_run_log!(i1, "importImages.omezarr", "default", "done")
        append_run_log!(i1, "segment.cellpose", "A", "done")
        append_run_log!(i1, "segment.cellpose", "B", "done")
        append_run_log!(i1, "tracking.bayesian_tracking", "A", "done")
        append_run_log!(i1, "clustTracks.cluster", "movement", "done")
        push!(s._images, i1); push!(s.image_uids, i1.uid)

        # i2 — partial + excluded: import → segment(A, failed) only
        i2 = CciaImage(; uid = "i2", dir = mktempdir()); i2.included = false
        i2.label_props = Dict("A" => "A.h5ad")
        append_run_log!(i2, "importImages.omezarr", "default", "done")
        append_run_log!(i2, "segment.cellpose", "A", "failed")
        # a tracking run asked for and dropped before dispatch: it wrote nothing, so it is no step
        skip_run_log!(i2, "tracking.bayesian_tracking", "no labels"; value_name = "A")
        push!(s._images, i2); push!(s.image_uids, i2.uid)

        # a wired chain + board tabs (project-level)
        save_chain_template!(proj, ChainTemplate("pipeline",
            [ChainNode(; id = "n1", fn = "segment.cellpose"),
             ChainNode(; id = "n2", fn = "tracking.bayesian_tracking")], ChainEdge[]))
        mkpath(joinpath(proj.root, "settings"))
        open(joinpath(proj.root, "settings", "analysisBoards.json"), "w") do io
            # the REAL persisted shape: `tabs` is a TabGroup ({tabs, activeId, nextId}), not a bare
            # array. This fixture used to be the bare array — written to match a parser that read
            # `b.tabs` as the list — so the test passed while lineage reported no boards on every real
            # project. Keep this mirroring stores/analysisTabs.ts `serialize`.
            JSON3.write(io, Dict("tabs" => Dict(
                "tabs" => [Dict("id" => 1, "name" => "Behaviour"), Dict("id" => 2, "name" => "Counts")],
                "activeId" => 1, "nextId" => 3)))
        end

        lin = analysis_lineage(proj)
        @test lin.projectUid == "linP" && length(lin.images) == 2
        e1 = lin.images[findfirst(e -> e.uid == "i1", lin.images)]
        e2 = lin.images[findfirst(e -> e.uid == "i2", lin.images)]
        # i1 ordered steps + stage mapping, last step's value_name is the run suffix
        @test [st.stage for st in e1.steps] == ["import", "segment", "segment", "track", "cluster"]
        @test e1.steps[end].fun == "clustTracks.cluster" && e1.steps[end].valueName == "movement"
        @test e1.segmentations == ["A", "B"] && e1.tracked == ["A"]
        @test length(e1.clusterRuns) == 1 && e1.clusterRuns[1].suffix == "movement" &&
              e1.clusterRuns[1].valueNames == ["A"]
        @test length(e1.gatedPops) == 1 && e1.gatedPops[1].valueName == "A" && "/CD3" in e1.gatedPops[1].pops
        # i2 partial + excluded + a failed step is surfaced
        @test e2.included == false && isempty(e2.tracked) && isempty(e2.clusterRuns)
        @test any(st -> st.fun == "segment.cellpose" && st.status == "failed", e2.steps)
        # the skipped tracking run is not part of the image's story
        @test [st.fun for st in e2.steps] == ["importImages.omezarr", "segment.cellpose"]
        @test !any(st -> st.status == "skipped", e2.steps)
        # project-level chains + boards
        @test length(lin.chains) == 1 && lin.chains[1].name == "pipeline"
        @test Set(lin.chains[1].tasks) == Set(["segment.cellpose", "tracking.bayesian_tracking"])
        @test lin.boards == ["Behaviour", "Counts"]
        # rollup: pipeline unions run-log steps AND artifact evidence, so i1's gated pop adds a
        # "gate" stage even though gating isn't a task step. i2 diverges (excluded + missing the
        # track/gate/cluster stages the others reached).
        @test lin.rollup.pipeline == ["import", "segment", "track", "gate", "cluster"]
        dv = lin.rollup.divergences[findfirst(d -> d.uid == "i2", lin.rollup.divergences)]
        @test dv.included == false && Set(dv.missingStages) == Set(["track", "gate", "cluster"])
        # artifact-aware stages: a segmentation/track with NO run-log step still counts as reached
        # (it predates the capped run-log window) — the fix for false "missing segment" divergences
        noStep = (; uid = "x", name = "X", included = true, steps = NamedTuple[],
                    segmentations = ["A"], tracked = ["A"], clusterRuns = Any[], gatedPops = Any[])
        @test Set(Cecelia._image_stages(noStep)) == Set(["segment", "track"])
        # a failed/cancelled step never reached its stage: the rollup must flag the image as missing it
        failed = (; uid = "f", name = "F", included = true,
                    steps = [(; stage = "import", status = "done"), (; stage = "segment", status = "failed"),
                             (; stage = "track", status = "cancelled")],
                    segmentations = String[], tracked = String[], clusterRuns = Any[], gatedPops = Any[])
        @test Cecelia._image_stages(failed) == ["import"]
        ok = (; failed..., uid = "o", name = "O", steps = [(; stage = "import", status = "done"),
                                                           (; stage = "segment", status = "done")])
        rf = Cecelia._lineage_rollup([failed, ok])
        @test only(rf.divergences).uid == "f" && only(rf.divergences).missingStages == ["segment"]
        # scoping: one image, one set, unknown → empty
        @test length(analysis_lineage(proj; image_uid = "i1").images) == 1
        @test length(analysis_lineage(proj; set_uid = "linS").images) == 2
        @test isempty(analysis_lineage(proj; image_uid = "nope").images)
    end

    @testset "populations summary (Slice B)" begin
        proj = CciaProject(; uid = "popP", name = "pops"); proj.root = mktempdir()
        s = CciaSet(; uid = "popS", dir = mktempdir())
        push!(proj._sets, s); push!(proj.set_uids, s.uid)
        img = CciaImage(; uid = "i1", dir = mktempdir())
        img.label_props = Dict("A" => "A.h5ad")
        # a flow gate on A (CD3) + a cluster pop filtering clusters.movement
        mf = PopulationTree(; pop_type = "flow", value_name = "A")
        add_pop!(mf, "CD3"; gate = RectangleGate("c1", "c2", 0.0, 1.0, 0.0, 1.0))
        save_pop_tree!(mf, img)
        mc = PopulationTree(; pop_type = "trackclust", value_name = "A")
        add_pop!(mc, "Directed"; filter_measure = "clusters.movement", filter_fun = "in", filter_values = [3])
        save_pop_tree!(mc, img)
        push!(s._images, img); push!(s.image_uids, img.uid)

        out = populations_summary(proj)
        @test out.projectUid == "popP" && length(out.images) == 1
        pops = out.images[1].populations
        @test out.images[1].truncated == false
        cd3 = pops[findfirst(p -> p.name == "CD3", pops)]
        @test cd3.popType == "flow" && cd3.valueName == "A" && cd3.filter === nothing
        @test cd3.gate !== nothing && cd3.gate["kind"] == "rectangle" &&
              cd3.gate["x_channel"] == "c1" && cd3.gate["y_channel"] == "c2"
        dir = pops[findfirst(p -> p.name == "Directed", pops)]
        @test dir.popType == "trackclust" && dir.gate === nothing
        @test dir.filter["measure"] == "clusters.movement" && dir.filter["fun"] == "in" &&
              collect(dir.filter["values"]) == [3]
        # cell-vs-track comes from the pop_type, not the stored `is_track` flag — no GUI/MCP writer sets
        # it, so a real trackclust pop carries `is_track=false` (this map's, too) and was reported as
        # cells, and the measure summary profiled it as phenotype instead of motility
        @test dir.isTrack == true && cd3.isTrack == false
        tg = Cecelia._vn_targets(img, "A", Cecelia._gated_by_value_name(img)["A"])
        @test ("/Directed", "trackclust", "/Directed", :track, "motility") in tg
        @test !any(t -> t[3] == "/Directed" && t[4] === :cell, tg)
        @test ("/CD3", "flow", "/CD3", :cell, "phenotype") in tg
        # scoping mirrors lineage
        @test length(populations_summary(proj; image_uid = "i1").images) == 1
        @test isempty(populations_summary(proj; image_uid = "nope").images)

        # AUTO-SHARED cluster pops are reported for the borrowing segmentation too. Cluster pops are
        # global to a run: the names are authored under ONE co-clustered value_name (A) and every
        # sibling in the run (B) carries the same `clusters.movement` column, so `load_pop_tree` lends
        # them relabeled. The observer used to skip any value_name with no sidecar FILE, so B looked
        # unclustered — and a board authored from that covered half the run's data.
        img.label_props["B"] = "B.h5ad"
        mkpath(Cecelia.img_label_props_dir(img))
        for vn in ("A", "B")      # both segments took part in the `movement` track-clustering run
            write(Cecelia._clustfeatures_path(img_track_props_path(img, vn)),
                  JSON3.write(Dict("clusters.movement" =>
                      Dict("features" => ["live.track.speed"], "partOf" => ["i1"]))))
        end
        shared = populations_summary(proj).images[1].populations
        bdir = shared[findall(p -> p.name == "Directed" && p.valueName == "B", shared)]
        @test length(bdir) == 1 && bdir[1].popType == "trackclust"
        @test bdir[1].filter["measure"] == "clusters.movement"        # the SAME run, not a new definition
        # a segment that is NOT in the run borrows nothing (no clustfeatures sidecar → no pops)
        img.label_props["C"] = "C.h5ad"
        cpops = populations_summary(proj).images[1].populations
        @test isempty(findall(p -> p.valueName == "C", cpops))
    end

    @testset "measure summary (Slice C)" begin
        # pure summary logic (always runs): median/quantiles/mean over finite values, NaN/missing dropped
        s = Cecelia._summarise_measure("x", Any[1.0, 2.0, 3.0, NaN, missing])
        @test s.n == 3 && s.median == 2.0 && s.q25 <= 2.0 <= s.q75    # mean dropped (payload trim)
        @test !hasproperty(s, :mean)
        @test Cecelia._summarise_measure("y", Any[NaN, missing]) === nothing

        # integration over the real KDIeEm B fixture: UNGATED image → the base fallback (all-cells
        # phenotype + tracked motility); then the GATED path, with one flow gate on area whose cell
        # count and median come from the gate's own definition.
        h5  = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
        trk = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B__tracks.h5ad")
        if !have_fixture(h5) || !have_fixture(trk)
            @test_skip "measure summary (fixture missing)"
        else
            td = mktempdir(); mkpath(joinpath(td, "labelProps"))
            cp(h5,  joinpath(td, "labelProps", "B.h5ad"))
            cp(trk, joinpath(td, "labelProps", "B__tracks.h5ad"))
            img = CciaImage(uid = "KDIeEm", dir = td)
            img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"
            proj = CciaProject(; uid = "mP", name = "m"); proj.root = mktempdir()
            st = CciaSet(; uid = "mS", dir = mktempdir()); push!(proj._sets, st); push!(proj.set_uids, st.uid)
            push!(st._images, img); push!(st.image_uids, img.uid)

            out = measure_summary(proj)
            @test length(out.images) == 1
            summ = out.images[1].summaries
            @test !isempty(summ)
            # motility over the tracked base (no channel-name dependence) — the robust anchor
            mi = findfirst(x -> x.kind == "motility", summ)
            @test mi !== nothing
            moti = summ[mi]
            @test moti.n > 0 && any(m -> m.name == "live.track.speed", moti.measures)
            @test all(m -> isfinite(m.median) && m.n > 0, moti.measures)
            # phenotype over all cells: more rows than tracks (cells collapse to tracks)
            pi = findfirst(x -> x.kind == "phenotype", summ)
            @test pi !== nothing && summ[pi].n > moti.n && !isempty(summ[pi].measures)
            # narrowed: motility only, one segmentation — what keeps a set-wide call small enough to
            # reach an assistant (a whole-set call was over the Claude CLI's tool-result limit)
            mot = measure_summary(proj; kind = "motility").images[1].summaries
            @test !isempty(mot) && all(x -> x.kind == "motility", mot)
            @test isempty(measure_summary(proj; value_names = ["nope"]).images[1].summaries)
            @test length(measure_summary(proj; value_names = ["B"]).images[1].summaries) == length(summ)
            @test_throws ArgumentError measure_summary(proj; kind = "morphology")

            # gated: one flow pop, area above a cut between two of B's values → it is what's summarised
            areas = sort(Float64.((label_props(joinpath(td, "labelProps", "B.h5ad")) |>
                                   select_cols(["area"]) |> as_df).area))
            k = length(areas) ÷ 3
            cut = (areas[k] + areas[k + 1]) / 2
            @test areas[k] < cut < areas[k + 1]
            m = PopulationTree(pop_type = "flow", value_name = "B")
            add_pop!(m, "big"; gate = RectangleGate("area", "mean_intensity_0", cut, 1e12, -1e12, 1e12))
            save_pop_tree!(m, img)
            g = measure_summary(proj).images[1].summaries
            @test !any(x -> x.population == "all cells", g)          # gated → the base fallback is gone
            ph = only(filter(x -> x.population == "/big" && x.kind == "phenotype", g))
            big = areas[areas .> cut]
            @test ph.n == length(big) == length(areas) - k
            ar = only(filter(x -> x.name == "area", ph.measures))
            mid = sort(big); nb = length(mid)
            @test ar.median == round(isodd(nb) ? mid[(nb + 1) ÷ 2] : (mid[nb ÷ 2] + mid[nb ÷ 2 + 1]) / 2; sigdigits = 4)
        end
    end

    @testset "behaviour + cluster summary (Slice D)" begin
        # pure category-distribution logic (always runs): fractions, distinct count, cap, null-drop
        d = Cecelia._category_distribution(Any[1.0, 1.0, 1.0, 2.0, NaN, missing, nothing])
        @test d.n == 4 && d.nDistinct == 2
        @test d.top[1].value == "1.0" && d.top[1].n == 3 && d.top[1].fraction == 0.75
        @test d.top[2].value == "2.0" && d.top[2].n == 1
        big = Cecelia._category_distribution(collect(1:100); cap = 5)
        @test big.nDistinct == 100 && length(big.top) == 5   # capped, but distinct count is the true total
        @test Cecelia._category_distribution(Any[NaN, missing, nothing]).n == 0

        # integration over the real KDIeEm B fixture. It carries no HMM state and no cell cluster column,
        # so both are written into the temp copy first: without them the entry loops below run zero
        # times and prove nothing. States and clusters are label-derived, so the expected
        # distributions come from the labels, not from the code under test.
        h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
        if !have_fixture(h5)
            @test_skip "behaviour/cluster summary (fixture missing)"
        else
            td = mktempdir(); mkpath(joinpath(td, "labelProps"))
            cp(h5, joinpath(td, "labelProps", "B.h5ad"))
            p = joinpath(td, "labelProps", "B.h5ad")
            lab = Int.((label_props(p) |> v -> select_cols(v, String[]) |> as_df).label)
            state = [l % 3 == 0 ? missing : Float64(l % 3) for l in lab]     # 0 → undecoded (missing)
            label_props(p) |> v -> add_obs(v, DataFrame("label" => lab,
                "live.cell.hmm.state.speed" => state,
                "clusters.cellA" => [Float64(l % 4) for l in lab])) |> save!
            n_dec = count(l -> l % 3 != 0, lab)
            img = CciaImage(uid = "KDIeEm", dir = td)
            img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"
            proj = CciaProject(; uid = "bP", name = "b"); proj.root = mktempdir()
            st = CciaSet(; uid = "bS", dir = mktempdir()); push!(proj._sets, st); push!(proj.set_uids, st.uid)
            push!(st._images, img); push!(st.image_uids, img.uid)

            b = behaviour_summary(proj); c = cluster_summary(proj)
            @test length(b.images) == 1 && b.images[1].behaviour isa AbstractVector
            @test length(c.images) == 1 && c.images[1].clusters isa AbstractVector
            @test haskey(c, :featuresByRun)   # feature lists hoisted out of per-image entries
            # every behaviour entry is a well-formed distribution
            for e in b.images[1].behaviour
                @test e.kind in ("state", "transitions") && e.n > 0 && !isempty(e.distribution)
                @test all(x -> 0.0 <= x.fraction <= 1.0, e.distribution)
            end
            st_e = only(filter(e -> e.kind == "state", b.images[1].behaviour))
            @test st_e.column == "live.cell.hmm.state.speed" && st_e.n == n_dec && st_e.nStates == 2
            @test Dict(x.value => x.n for x in st_e.distribution) ==
                  Dict("1.0" => count(l -> l % 3 == 1, lab), "2.0" => count(l -> l % 3 == 2, lab))
            cl_e = only(filter(e -> e.suffix == "cellA", c.images[1].clusters))
            @test cl_e.granularity == "cell" && cl_e.nClusters == 4 && cl_e.n == length(lab)
            @test cl_e.largestFrac == round(maximum(k -> count(l -> l % 4 == k, lab), 0:3) / length(lab); digits = 4)
        end
    end

    @testset "cluster summary profiles (what defines each cluster)" begin
        # The profile is the cluster heatmap's matrix, from the heatmap's own aggregation — so an agent
        # reads what the user sees. Fixture: KDIeEm B's track table + its `movement` run sidecar.
        h5  = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
        trk = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B__tracks.h5ad")
        cf  = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B__tracks.clustfeatures.json")
        if !have_fixture(h5) || !have_fixture(trk) || !have_fixture(cf)
            @test_skip "cluster summary profiles (fixture missing)"
        else
            td = mktempdir(); mkpath(joinpath(td, "labelProps"))
            for f in (h5, trk, cf); cp(f, joinpath(td, "labelProps", basename(f))); end
            img = CciaImage(uid = "KDIeEm", dir = td)
            img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"
            proj = CciaProject(; uid = "cP", name = "c"); proj.root = mktempdir()
            st = CciaSet(; uid = "cS", dir = mktempdir()); push!(proj._sets, st); push!(proj.set_uids, st.uid)
            push!(st._images, img); push!(st.image_uids, img.uid)

            # the one partOf reader: recorded list, else (legacy) the own image, else nothing
            @test Cecelia._clustfeatures_part_of(Dict("partOf" => ["a", "b"]), "a") == ["a", "b"]
            @test Cecelia._clustfeatures_part_of(Dict("features" => ["x"]), "a") == ["a"]
            @test isempty(Cecelia._clustfeatures_part_of(nothing))

            c = cluster_summary(proj)
            feats = c.featuresByRun["movement"]
            @test length(c.profiles) == 1                       # one run, once — not per image
            p = only(c.profiles)
            @test p.suffix == "movement" && p.granularity == "track"
            @test p.valueNames == ["B"] && p.imageUids == ["KDIeEm"]
            @test [f.feature for f in p.features] == feats && isempty(p.missingFeatures)
            @test length(p.clusters) == 3 && length(p.n) == 3
            # n agrees with the per-image sizes (the same tracks, counted two ways)
            sizes = only(e for e in c.images[1].clusters if e.suffix == "movement")
            @test sum(p.n) == sizes.n && sort(p.n) == sort([s.n for s in sizes.sizes])
            # z: one value per cluster, z-scored across clusters (each row sums to ~0)
            for f in p.features
                @test length(f.z) == 3
                zs = filter(!isnothing, f.z)
                isempty(zs) || @test abs(sum(zs)) < 0.05        # rounded to 2 dp
            end
            # …and it IS the heatmap's number: the same plot_summary_data call, rounded
            r = plot_summary_data(img, "trackclust", ["root"], "matrix"; granularity = :track,
                                  matrix_mode = "profile", measures = feats,
                                  category = "clusters.movement", zscore = true, cluster_suffix = "movement")
            sp = first(x for x in r["cells"] if x["y"] == "live.track.speed" && x["x"] == p.clusters[1])
            @test p.features[1].z[1] == round(sp["value"]; digits = 2)
            # a stale sidecar (a feature the table no longer has) is reported, not fatal
            open(joinpath(td, "labelProps", "B__tracks.clustfeatures.json"), "w") do io
                JSON3.write(io, Dict("clusters.movement" => Dict("partOf" => ["KDIeEm"], "family" => "clusters",
                                     "features" => vcat(feats, "gone.mean"), "labels" => Dict())))
            end
            @test only(cluster_summary(proj).profiles).missingFeatures == ["gone.mean"]
        end
    end

    @testset "cluster summary: one profile per RUN, not per suffix (fanout-d630dc1a)" begin
        # Two segmentations clustered SEPARATELY under one suffix share it and the images, not clusters:
        # each is its own run. Clustered JOINTLY (one `at`) they are one run. A member re-clustered alone
        # since has left the run. One track table, copied as segmentation T / image M2, with a
        # label-derived run column `clusters.runs` (3 clusters) and its own track measures as features.
        fx = fixture_for(Symbol("track-table"))
        if fx === nothing
            @test_skip "cluster summary runs (fixture missing)"
        else
            lp = joinpath(fx.dir, "labelProps")
            h5, trk = joinpath(lp, "$(fx.value_name).h5ad"), joinpath(lp, "$(fx.value_name)__tracks.h5ad")
            sidecar(dir, vn, part, at, fs) = open(joinpath(dir, "labelProps", "$(vn)__tracks.clustfeatures.json"), "w") do io
                JSON3.write(io, Dict("clusters.runs" => Dict("partOf" => part, "family" => "clusters",
                                     "features" => fs, "labels" => Dict(), "at" => at)))
            end
            function mkimg(uid, vns)
                td = mktempdir(); mkpath(joinpath(td, "labelProps"))
                for vn in vns
                    cp(h5, joinpath(td, "labelProps", "$vn.h5ad"))
                    t = joinpath(td, "labelProps", "$(vn)__tracks.h5ad"); cp(trk, t); chmod(t, 0o644)
                    lab = Int.((label_props(t) |> v -> select_cols(v, String[]) |> as_df).label)
                    label_props(t) |> v -> add_obs(v, DataFrame("label" => lab,
                        "clusters.runs" => [Float64(l % 3) for l in lab])) |> save!
                end
                img = CciaImage(uid = uid, dir = td)
                for vn in vns; img.label_props[vn] = "$vn.h5ad"; end
                img.label_props["_active"] = first(vns)
                img, td
            end
            function mkproj(imgs)
                proj = CciaProject(; uid = "rP", name = "r"); proj.root = mktempdir()
                st = CciaSet(; uid = "rS", dir = mktempdir()); push!(proj._sets, st); push!(proj.set_uids, st.uid)
                for im in imgs; push!(st._images, im); push!(st.image_uids, im.uid); end
                proj
            end
            feats = first(sort(filter(c -> startswith(c, "live.track."),
                                      col_names(label_props(trk)))), 4)
            @test length(feats) == 4

            img, td = mkimg("K1", ["B", "T"]); proj = mkproj([img])
            # SEPARATE runs: own stamps, T on fewer features
            sidecar(td, "B", ["K1"], "2026-01-01T00:00:00", feats)
            sidecar(td, "T", ["K1"], "2026-02-01T00:00:00", feats[1:3])
            c = cluster_summary(proj)
            ntr = only(e for e in c.images[1].clusters if e.valueName == "B" && e.suffix == "runs").n
            @test length(c.profiles) == 2                       # T's run is not dropped behind B's
            pb = only(p for p in c.profiles if p.valueNames == ["B"])
            pt = only(p for p in c.profiles if p.valueNames == ["T"])
            @test [f.feature for f in pt.features] == feats[1:3] && [f.feature for f in pb.features] == feats
            @test sum(pt.n) == ntr && sum(pb.n) == ntr          # each pools ITS segmentation, not both
            # featuresByRun keeps both lists; each per-image entry names its run there
            @test sort(collect(keys(c.featuresByRun))) == sort([pb.run, pt.run]) && pb.run != pt.run
            for e in c.images[1].clusters
                e.suffix == "runs" || continue
                @test c.featuresByRun[e.run] == (e.valueName == "T" ? feats[1:3] : feats)
            end

            # lineage's clusterRuns: a run each, not one suffix over both
            @test [r.valueNames for r in Cecelia._image_cluster_runs(img, ["B", "T"]) if r.suffix == "runs"] == [["B"], ["T"]]

            # JOINT run (one stamp): one run over both segmentations, keyed by its bare suffix as before
            sidecar(td, "B", ["K1"], "2026-03-01T00:00:00", feats)
            sidecar(td, "T", ["K1"], "2026-03-01T00:00:00", feats)
            c = cluster_summary(proj)
            p = only(c.profiles)
            @test p.valueNames == ["B", "T"] && sum(p.n) == 2ntr && p.run == "runs"
            @test collect(keys(c.featuresByRun)) == ["runs"] && !any(e -> haskey(e, :run), c.images[1].clusters)
            @test [r.valueNames for r in Cecelia._image_cluster_runs(img, ["B", "T"]) if r.suffix == "runs"] == [["B", "T"]]

            # a member RE-CLUSTERED alone has left the anchor's run: the anchor's profile does not read it
            a, tda = mkimg("K1", ["B"]); m, tdm = mkimg("M2", ["B"]); proj2 = mkproj([a, m])
            sidecar(tda, "B", ["K1", "M2"], "2026-01-01T00:00:00", feats)
            sidecar(tdm, "B", ["M2"], "2026-02-01T00:00:00", feats)
            c = cluster_summary(proj2)
            @test sort([p.imageUids for p in c.profiles]) == [["K1"], ["M2"]]
            # …while both members still on the run are one run over both images
            sidecar(tdm, "B", ["K1", "M2"], "2026-01-01T00:00:00", feats)
            @test only(cluster_summary(proj2).profiles).imageUids == ["K1", "M2"]

            # ONE TABLE of a joint run re-clustered alone (M2's T): it leaves the run, the rest stays one run
            a, tda = mkimg("K1", ["B", "T"]); m, tdm = mkimg("M2", ["B", "T"]); proj3 = mkproj([a, m])
            for (d, vn) in ((tda, "B"), (tda, "T"), (tdm, "B"))
                sidecar(d, vn, ["K1", "M2"], "2026-01-01T00:00:00", feats)
            end
            sidecar(tdm, "T", ["M2"], "2026-02-01T00:00:00", feats[1:3])
            c = cluster_summary(proj3)
            @test length(c.profiles) == 2                       # not a second, K-only copy of the joint run
            pj = only(p for p in c.profiles if p.imageUids == ["K1", "M2"])
            ps = only(p for p in c.profiles if p.imageUids == ["M2"])
            @test pj.valueNames == ["B", "T"] && sum(pj.n) == 3ntr   # K/B, K/T, M2/B — not M2/T
            @test ps.valueNames == ["T"] && sum(ps.n) == ntr
            m2t = only(e for e in c.images[2].clusters if e.valueName == "T" && e.suffix == "runs")
            @test m2t.run == ps.run && c.featuresByRun[m2t.run] == feats[1:3]
        end
    end

    @testset "chains summary (Slice E)" begin
        proj = CciaProject(; uid = "chP", name = "ch"); proj.root = mktempdir()
        save_chain_template!(proj, ChainTemplate("pipe",
            [ChainNode(; id = "n1", fn = "segment.cellpose"),
             ChainNode(; id = "n2", fn = "tracking.bayesian_tracking")],
            [ChainEdge("n1", "n2")]))
        c = chains_summary(proj)
        @test c.projectUid == "chP" && length(c.templates) == 1
        t = c.templates[1]
        @test t.name == "pipe" && length(t.nodes) == 2 && length(t.edges) == 1
        @test t.nodes[1].fun == "segment.cellpose" && t.nodes[1].scope == "image"   # per-task default
        @test t.edges[1].from == "n1" && t.edges[1].to == "n2"
        @test c.runs isa AbstractVector && isempty(c.runs)   # no runs recorded on disk
    end
end

@testset "ss listener PID parse (_kill_listeners_on_port, Linux)" begin
    # Real `ss -tlnpH` lines: a listener appears once for IPv4 and once for IPv6 → one PID.
    raw = "LISTEN 0 128 127.0.0.1:8080 0.0.0.0:* users:((\"julia\",pid=1044704,fd=24))\n" *
          "LISTEN 0 128 [::1]:8080 [::]:* users:((\"julia\",pid=1044704,fd=25))"
    @test Cecelia._listener_pids_from_ss(raw) == [1044704]
    @test isempty(Cecelia._listener_pids_from_ss(""))                # nothing listening
    two = "users:((\"a\",pid=10,fd=1))\nusers:((\"b\",pid=22,fd=3))"
    @test Cecelia._listener_pids_from_ss(two) == [10, 22]            # distinct PIDs kept, in order
end

# Killing an ALREADY-DEAD process must be a no-op, not a segfault.
#
# This is a crash regression, and the only test in the suite whose failure mode is the whole process
# dying: `_kill_proc_tree` used to read the pid with a bare `ccall(:uv_process_get_pid, …,
# proc.handle)`, and Julia sets `proc.handle = C_NULL` the moment a process is reaped — so the ccall
# dereferenced NULL. It killed a running server (SIGSEGV in the napari-close path during a Restart) and
# took the detached task runner with it. An exited process is the COMMON input here: cancelling a task
# whose Python just finished, and closing a napari bridge that failed to start, both arrive this way.
#
# `Libc.getpid` is the fix — the same read with the iolock held and a `handle != C_NULL` check, raising
# a catchable `UV_ESRCH` instead. Asserting "no crash" cannot be done with `@test_throws`; the
# assertions are that we get here at all, and that the call reports the process as gone.
@testset "killing a dead process is a no-op (_kill_proc_tree)" begin
    proc = run(`$(Base.julia_cmd().exec[1]) --startup-file=no -e "exit()"`; wait = false)
    wait(proc)                                     # reaped → handle closed → C_NULL
    @test !process_running(proc)                   # the precondition the crash needed
    @test_throws Base.IOError Libc.getpid(proc)     # Base's guarded read: catchable, not a segfault
    @test Cecelia._kill_proc_tree(proc) === nothing # …and the caller survives it
    # A LIVE process still gets killed — the guard must not have turned the function into a no-op.
    live = run(`$(Base.julia_cmd().exec[1]) --startup-file=no -e "sleep(30)"`; wait = false)
    @test process_running(live)
    Cecelia._kill_proc_tree(live)
    wait(live)
    @test !process_running(live)
end

# `_kill_tree(pid; grace_sec)`: SIGTERM the tree, wait, then SIGKILL survivors. A shell that traps
# TERM proves the polite signal comes first; one that ignores it proves the deadline holds; its
# backgrounded `sleep` proves the snapshot reaches children the parent left behind.
@testset "_kill_tree grace mode — TERM first, then force survivors" begin
    if Sys.iswindows()
        live = run(`$(Base.julia_cmd().exec[1]) --startup-file=no -e "sleep(30)"`; wait = false)
        pid = Int(Libc.getpid(live))
        Cecelia._kill_tree(pid; grace_sec = 1)
        wait(live)
        @test !process_running(live)
    else
        dir = mktempdir()
        polite, kid = joinpath(dir, "polite"), joinpath(dir, "kid")
        # exits cleanly on TERM, leaving its own `sleep` child running
        p = run(`sh -c "trap 'echo bye > $polite; exit 0' TERM; sleep 30 & echo \$! > $kid; wait"`; wait = false)
        for _ in 1:100; isfile(kid) && break; sleep(0.05); end
        child = parse(Int, strip(read(kid, String)))
        t = @elapsed Cecelia._kill_tree(Int(Libc.getpid(p)); grace_sec = 5)
        wait(p)
        @test read(polite, String) == "bye\n"          # asked first
        @test t < 5                                     # and didn't sit out the whole grace
        @test !Cecelia._pid_alive(child)               # the orphaned grandchild is gone too

        # ignores TERM: the deadline holds and the force pass kills it
        stubborn = run(`sh -c "trap '' TERM; sleep 30"`; wait = false)
        sleep(0.2)
        t = @elapsed Cecelia._kill_tree(Int(Libc.getpid(stubborn)); grace_sec = 0.5)
        wait(stubborn)
        @test !process_running(stubborn)
        @test 0.4 < t < 3
        rm(dir; recursive = true, force = true)
    end
end

# Project export → import round-trip (project_io.jl / jobs.jl). Uses its own CECELIA_DEV_DIR +
# temp projects dir so it never touches the real dev/prod config; restores afterwards. Verifies:
# each .zarr store is packed to ONE .zarr.tar (no unpacked stores in the bundle), the lockfile is
# skipped, re-export/re-import refuse to clobber, and import restores byte-identical stores + uid.
@testset "project export/import" begin
    prev_env = get(ENV, "CECELIA_DEV_DIR", nothing)
    mktempdir() do tmp
        ENV["CECELIA_DEV_DIR"] = tmp
        try
            init_cecelia!()
            projroot = joinpath(tmp, "projects"); mkpath(projroot)
            set_projects_dir!(projroot)
            # exports land BESIDE the projects dir, also when the stored path ends in a separator —
            # the setup screen stores what was typed (on Windows a trailing backslash put them inside)
            for typed in (projroot, projroot * "/", projroot * (Sys.iswindows() ? "\\" : "/"))
                set_projects_dir!(typed)
                @test default_export_dir() == joinpath(tmp, "cecelia_exports")
            end
            set_projects_dir!(projroot)

            proj = create_project!(name = "io-test")
            uid  = proj.uid
            # fake stores + metadata mirroring the 0/ (data) + 1/ (metadata) layout
            d = joinpath(proj.root, "0", "img1", "data.ome.zarr", "0"); mkpath(d)
            write(joinpath(d, "0.0"), "chunk-bytes")
            write(joinpath(dirname(d), ".zattrs"), "{}")
            lab = joinpath(proj.root, "1", "img1", "labels", "labels.zarr"); mkpath(lab)
            write(joinpath(lab, ".zgroup"), "{}")
            lp = joinpath(proj.root, "1", "img1", "labelProps"); mkpath(lp)
            write(joinpath(lp, "base.h5ad"), "hdf-bytes")
            write(joinpath(proj.root, ".cecelia.lock"), "")
            mkpath(joinpath(proj.root, "settings"))
            write(joinpath(proj.root, "settings", "push_target.json"), "{\"token\":\"secret\"}")
            # staging debris from a cancelled run. Matches neither `_is_store_dir` (no `.zarr`
            # suffix) nor the skip list, so the mirror walker used to RECURSE and copy every
            # chunk in as a loose file — gigabytes of unusable bytes in the bundle.
            deb = joinpath(proj.root, "0", "img1", "data.ome.zarr" * Cecelia.STORE_STAGING_SUFFIX, "0")
            mkpath(deb); write(joinpath(deb, "0.0"), "half-written")
            sup = joinpath(proj.root, "1", "img1", "labels",
                           "labels.zarr" * Cecelia.STORE_SUPERSEDED_SUFFIX)
            mkpath(sup); write(joinpath(sup, ".zgroup"), "{}")
            # a notebook with the uid hardcoded — the one place copy/reidentify must rewrite
            mkpath(joinpath(proj.root, "notebooks"))
            write(joinpath(proj.root, "notebooks", "nb.jl"), "proj = load_project(\"$uid\")\n")
            # the agent's scratch space at the project root is exploration, never bundled; a user folder
            # that happens to be called `scratch` deeper in the tree is theirs and goes with the export
            mkpath(joinpath(proj.root, "scratch", "sess01"))
            write(joinpath(proj.root, "scratch", "sess01", "explore.csv"), "a,b\n1,2\n")
            mkpath(joinpath(proj.root, "1", "img1", "scratch"))
            write(joinpath(proj.root, "1", "img1", "scratch", "keep.txt"), "mine")
            # a Workbench figure kept with a resolved thread lives in captures/, so it goes with the export
            # (WORKBENCH_ROUNDS Decision 9) while the scratch file it was copied from does not
            mkpath(joinpath(proj.root, "captures", "cap-20261222T120000-abcdef"))
            write(joinpath(proj.root, "captures", "cap-20261222T120000-abcdef", "frame.png"), "kept-figure")

            out    = joinpath(tmp, "exports")
            bundle = export_project(uid; out_dir = out)
            @test !isempty(bundle) && isdir(bundle)
            @test isfile(joinpath(bundle, "ccbundle.json"))
            @test isfile(joinpath(bundle, "0", "img1", "data.ome.zarr.tar"))
            @test isfile(joinpath(bundle, "1", "img1", "labels", "labels.zarr.tar"))
            @test !any(endswith(n, ".zarr") for (_, ds, _) in walkdir(bundle) for n in ds)  # packed, not unpacked
            @test !ispath(joinpath(bundle, ".cecelia.lock"))                                # lock skipped
            @test !ispath(joinpath(bundle, "settings", "push_target.json"))                 # pairing token skipped
            @test !ispath(joinpath(bundle, "scratch"))                                      # agent scratch skipped
            @test read(joinpath(bundle, "1", "img1", "scratch", "keep.txt"), String) == "mine" # nested `scratch` kept
            @test read(joinpath(bundle, "captures", "cap-20261222T120000-abcdef", "frame.png"), String) == "kept-figure"
            # staging debris excluded entirely — neither packed nor mirrored as loose chunks
            @test !any(any(s -> endswith(n, s), Cecelia.STORE_TMP_SUFFIXES)
                       for (_, ds, _) in walkdir(bundle) for n in ds)
            @test !occursin("half-written",
                            join((read(joinpath(r, f), String) for (r, _, fs) in walkdir(bundle)
                                  for f in fs if filesize(joinpath(r, f)) < 4096), "\n"))
            @test isempty(export_project(uid; out_dir = out))                               # refuses existing bundle

            rm(proj.root; recursive = true)                                                 # drop, then restore from bundle
            @test import_project(bundle) == uid
            tgt = joinpath(projroot, uid)
            @test read(joinpath(tgt, "0", "img1", "data.ome.zarr", "0", "0.0"), String) == "chunk-bytes"
            @test read(joinpath(tgt, "1", "img1", "labelProps", "base.h5ad"), String) == "hdf-bytes"
            @test !any(endswith(n, ".tar") for (_, _, fs) in walkdir(tgt) for n in fs)       # no leftover .tar
            @test isempty(import_project(bundle))                                           # default: refuses existing

            # bundle_info reports the collision the UI prompts on
            bi = Cecelia.bundle_info(bundle)
            @test bi.uid == uid && bi.exists == true

            # copy: new uid, both kept, name suffixed, stores intact
            copy_uid = import_project(bundle; mode = "copy")
            @test copy_uid != uid && !isempty(copy_uid)
            @test isdir(joinpath(projroot, uid)) && isdir(joinpath(projroot, copy_uid))     # both present
            cj = JSON3.read(read(joinpath(projroot, copy_uid, "project.json"), String))
            @test String(cj.uid) == copy_uid && endswith(String(cj.name), "(imported)")
            @test read(joinpath(projroot, copy_uid, "0", "img1", "data.ome.zarr", "0", "0.0"), String) == "chunk-bytes"
            # copy re-identified the notebook's hardcoded load_project (best-effort)
            @test occursin("load_project(\"$copy_uid\")",
                           read(joinpath(projroot, copy_uid, "notebooks", "nb.jl"), String))

            # replace: overwrite the existing uid in place (mutate a file first to prove it's rewritten)
            write(joinpath(tgt, "0", "img1", "data.ome.zarr", "0", "0.0"), "STALE")
            @test import_project(bundle; mode = "replace") == uid
            @test read(joinpath(tgt, "0", "img1", "data.ome.zarr", "0", "0.0"), String) == "chunk-bytes"

            # reidentify_project!: rename in place → dir + project.json + notebook re-identified
            rid = reidentify_project!(uid, "riTEST9")
            @test rid == "riTEST9"
            @test !ispath(joinpath(projroot, uid)) && isdir(joinpath(projroot, "riTEST9"))
            @test String(JSON3.read(read(joinpath(projroot, "riTEST9", "project.json"), String)).uid) == "riTEST9"
            @test occursin("load_project(\"riTEST9\")",
                           read(joinpath(projroot, "riTEST9", "notebooks", "nb.jl"), String))
            @test load_project("riTEST9").uid == "riTEST9"                                   # loads under the new id
        finally
            prev_env === nothing ? delete!(ENV, "CECELIA_DEV_DIR") :
                                   (ENV["CECELIA_DEV_DIR"] = prev_env)
            init_cecelia!()
        end
    end
end

# Security audit F1: a bundle's manifest is its author's text. Its uid becomes a directory under the
# projects dir and each packed path is unpacked then deleted — a `../` or absolute value used to put
# the project (or a Replace) anywhere the user can write. Import must refuse, before touching disk.
@testset "project import refuses a hostile manifest" begin
    prev_env = get(ENV, "CECELIA_DEV_DIR", nothing)
    mktempdir() do tmp
        ENV["CECELIA_DEV_DIR"] = tmp
        try
            init_cecelia!()
            projroot = joinpath(tmp, "projects"); mkpath(projroot)
            set_projects_dir!(projroot)
            function hostile(uid, packed = String[])
                b = mktempdir(tmp)
                write(joinpath(b, Cecelia.BUNDLE_MANIFEST), JSON3.write(Dict(
                    "formatVersion" => Cecelia.BUNDLE_FORMAT_VERSION, "projectUid" => uid,
                    "projectName" => "x", "packedStores" => packed)))
                write(joinpath(b, "project.json"), JSON3.write(Dict("uid" => uid, "name" => "x")))
                b
            end
            escape = joinpath(tmp, "escaped")
            for uid in ("../escaped", escape, "a/b", "", "..")
                b = hostile(uid)
                @test isempty(import_project(b; mode = "replace", on_log = _ -> nothing))
                @test Cecelia.bundle_info(b) === nothing
            end
            @test !ispath(escape) && !ispath(escape * ".import_tmp")
            @test readdir(projroot) == String[]

            for rel in ("../../x.zarr.tar", "/etc/x.zarr.tar", "0/../../x.zarr.tar",
                        "0\\..\\..\\x.zarr.tar", "C:x.zarr.tar", "0/notes.tar", "")
                @test !Cecelia._valid_packed_store(rel)
                @test isempty(import_project(hostile("okUid1", [rel]); on_log = _ -> nothing))
            end
            @test Cecelia._valid_packed_store("0/img1/data.ome.zarr.tar")
            @test Cecelia._valid_packed_store("1/img1/labels/labels.zarr.tar")
            @test readdir(projroot) == String[]

            @test all(Cecelia.valid_uid(Cecelia.gen_uid()) for _ in 1:200)

            # Symlinks: a linked folder in the bundle used to have tar unpack THROUGH it (and the
            # cleanup delete the archive there); links are dropped before the unpack and after it.
            if !Sys.iswindows()
                outside = mkpath(joinpath(tmp, "outside"))
                payload = mkpath(joinpath(tmp, "payload", "x.zarr")); write(joinpath(payload, "0.0"), "c")
                run(`tar -cf $(joinpath(outside, "x.zarr.tar")) -C $(dirname(payload)) x.zarr`)
                b = hostile("symLnk1", ["evil/x.zarr.tar"])
                symlink(outside, joinpath(b, "evil"))
                @test isempty(import_project(b; on_log = _ -> nothing))
                @test isfile(joinpath(outside, "x.zarr.tar"))                 # not unpacked-then-deleted
                @test !ispath(joinpath(outside, "x.zarr"))                     # nothing extracted there
                # a dangling link (a legacy-migrated store from another machine) just doesn't import
                b2 = hostile("symLnk2")
                symlink("/nonexistent/elsewhere", joinpath(b2, "old.zarr"))
                logs = String[]
                @test import_project(b2; on_log = l -> push!(logs, l)) == "symLnk2"
                @test !islink(joinpath(projroot, "symLnk2", "old.zarr")) && !ispath(joinpath(projroot, "symLnk2", "old.zarr"))
                @test any(occursin("dropped 1 symlink", l) for l in logs)
                rm(joinpath(projroot, "symLnk2"); recursive = true)
            end
        finally
            prev_env === nothing ? delete!(ENV, "CECELIA_DEV_DIR") :
                                   (ENV["CECELIA_DEV_DIR"] = prev_env)
            init_cecelia!()
        end
    end
end

# The tar invocation must never hand a Windows drive letter to `-f`. GNU tar reads an archive
# path as `host:path` when a colon precedes any separator, so `-f D:\a\...\x.tar` becomes a
# connection attempt to host `D` and the pack silently produces nothing — which is how `.ccbundle`
# export (the backup mechanism) came to be broken on Windows while every unix path was fine: a unix
# absolute path can NEVER trigger it, because the leading `/` comes before the colon.
#
# That asymmetry is exactly why this needs a PROPERTY test rather than a behaviour test. Running
# tar here would pass on unix no matter what the code does — a test that cannot fail. So assert the
# shape of the command instead: `-f` takes a bare filename, the directory rides on the cwd. Both
# assertions fail against the old absolute-`-f` form on every platform.
@testset "project import — owners localised to this install" begin
    here(n) = n in ("default", "alice")
    @test Cecelia.import_owners(Any[], here, "alice") == String[]            # pre-identity stays open
    @test Cecelia.import_owners(["zoe"], here, "alice") == ["alice"]         # exporter's name unknown here
    @test Cecelia.import_owners(["zoe", "default"], here, "alice") == ["default"]
    @test Cecelia.import_owners(["alice"], here, "bob") == ["alice"]
end

@testset "tar commands keep drive letters out of -f" begin
    pack = Cecelia._tar_pack_cmd(joinpath("D:", "a", "out", "store.zarr.tar"),
                                 joinpath("D:", "proj", "0", "img", "store.zarr"))
    # the flag is the combined `-cf`, so the archive is the token after it
    fidx = findfirst(==("-cf"), pack.exec)
    @test fidx !== nothing
    farg = pack.exec[fidx + 1]
    @test farg == "store.zarr.tar"                      # bare filename…
    @test !occursin(':', farg)                          # …so no drive letter can reach tar
    @test !occursin('/', farg) && !occursin('\\', farg)
    @test pack.dir == joinpath("D:", "a", "out")        # the directory rides on the cwd instead
    # -C is NOT subject to the host:path parse, so it stays absolute
    cidx = findfirst(==("-C"), pack.exec)
    @test cidx !== nothing && pack.exec[cidx + 1] == joinpath("D:", "proj", "0", "img")
    @test pack.exec[end] == "store.zarr"                # the member, relative to -C

    unpack = Cecelia._tar_unpack_cmd(joinpath("D:", "a", "bundle", "0", "img", "store.zarr.tar"))
    uidx = findfirst(==("-xf"), unpack.exec)
    @test uidx !== nothing && unpack.exec[uidx + 1] == "store.zarr.tar"
    @test !occursin(':', unpack.exec[uidx + 1])
    @test unpack.dir == joinpath("D:", "a", "bundle", "0", "img")

    # Plugin install uses the SAME builders in their gzip form, and the drive-letter trap does not
    # care which flag it rode in on — so assert it there too, or the property holds only where it
    # was already tested. Compression comes off the extension, not a caller flag.
    gzpack = Cecelia._tar_pack_cmd(joinpath("C:", "tmp", "p.tar.gz"),
                                   joinpath("C:", "work", "ccia-importTracks-main"))
    gidx = findfirst(==("-czf"), gzpack.exec)
    @test gidx !== nothing && gzpack.exec[gidx + 1] == "p.tar.gz"
    @test !occursin(':', gzpack.exec[gidx + 1])
    @test gzpack.dir == joinpath("C:", "tmp")

    # `into` extracts somewhere other than the archive's own directory. It rides on -C, which is NOT
    # parsed as host:path, so it stays absolute — that is the whole point of the split.
    gzun = Cecelia._tar_unpack_cmd(joinpath("C:", "tmp", "p.tar.gz"); into = joinpath("C:", "out", "payload"))
    xidx = findfirst(==("-xzf"), gzun.exec)
    @test xidx !== nothing && gzun.exec[xidx + 1] == "p.tar.gz"
    @test !occursin(':', gzun.exec[xidx + 1])
    cidx2 = findfirst(==("-C"), gzun.exec)
    @test cidx2 !== nothing && gzun.exec[cidx2 + 1] == joinpath("C:", "out", "payload")
    @test gzun.dir == joinpath("C:", "tmp")
end


@testset "img_physical_sizes converts the stored units (µm, minutes/frame)" begin
    mk(meta) = (img = CciaImage(uid = "U", dir = mktempdir()); merge!(img.meta, meta); img)
    base = Dict{String,Any}("PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5, "PhysicalSizeZ" => 2.0)
    # µm + seconds: the historical case, unchanged
    px, ts = Cecelia.img_physical_sizes(mk(merge(base, Dict("PhysicalSizeUnit" => "micrometer",
                                                             "TimeIncrement" => 30.0, "TimeIncrementUnit" => "second"))))
    @test px == [2.0, 0.5, 0.5] && ts ≈ 0.5
    # nothing recorded → the same historical assumption
    @test Cecelia.img_physical_sizes(mk(merge(base, Dict("TimeIncrement" => 30.0)))) == ([2.0, 0.5, 0.5], 0.5)
    # ms / minutes / hours: the interval is converted, not read as seconds
    @test Cecelia.img_physical_sizes(mk(Dict("TimeIncrement" => 30000.0, "TimeIncrementUnit" => "ms")))[2] ≈ 0.5
    @test Cecelia.img_physical_sizes(mk(Dict("TimeIncrement" => 0.5, "TimeIncrementUnit" => "minute")))[2] ≈ 0.5
    @test Cecelia.img_physical_sizes(mk(Dict("TimeIncrement" => 1.0, "TimeIncrementUnit" => "h")))[2] ≈ 60.0
    # nm / mm pixel sizes → µm; a per-axis unit wins over the shared one
    @test Cecelia.img_physical_sizes(mk(merge(base, Dict("PhysicalSizeUnit" => "nanometer"))))[1] ≈ [0.002, 0.0005, 0.0005]
    @test Cecelia.img_physical_sizes(mk(merge(base, Dict("PhysicalSizeUnit" => "nm", "PhysicalSizeZUnit" => "µm"))))[1] ≈ [2.0, 0.0005, 0.0005]
    # an unknown unit is left as-is (QC flags it)
    @test Cecelia.img_physical_sizes(mk(Dict("TimeIncrement" => 30.0, "TimeIncrementUnit" => "fortnight")))[2] ≈ 0.5
end

# ── Raw source fingerprint: bounded read, named for what it is ──────────────
@testset "source_fingerprint + import_source_fingerprint" begin
    dir = mktempdir()
    small = joinpath(dir, "small.tif"); write(small, rand(UInt8, 1000))
    fp = Cecelia.source_fingerprint(small)
    @test fp["size"] == 1000 && fp["method"] == "sha256-head-tail" && fp["path"] == small
    @test fp["sample"] == bytes2hex(Cecelia.SHA.sha256(read(small)))           # small file: the whole file
    @test endswith(fp["mtime"], "Z")
    @test isempty(Cecelia.source_fingerprint(joinpath(dir, "nope.tif")))

    # A file larger than both samples: only head + tail are read. A mid-file edit is invisible (and
    # documented as such); a head or tail edit, or a size change, moves the fingerprint.
    k = 1024
    big = joinpath(dir, "big.oir"); bytes = rand(UInt8, 5k); write(big, bytes)
    a = Cecelia.source_fingerprint(big; sample_bytes = k)
    @test a["sample"] == bytes2hex(Cecelia.SHA.sha256(vcat(bytes[1:k], bytes[end-k+1:end])))
    mid = copy(bytes); mid[2k] ⊻= 0xff; write(big, mid)
    @test Cecelia.source_fingerprint(big; sample_bytes = k)["sample"] == a["sample"]
    tail = copy(bytes); tail[end] ⊻= 0xff; write(big, tail)
    @test Cecelia.source_fingerprint(big; sample_bytes = k)["sample"] != a["sample"]
    # head and tail overlap (size between 1× and 2× the sample): no byte hashed twice
    ov = joinpath(dir, "ov.bin"); ob = rand(UInt8, k + 10); write(ov, ob)
    @test Cecelia.source_fingerprint(ov; sample_bytes = k)["sample"] == bytes2hex(Cecelia.SHA.sha256(ob))

    # an OIR's companions carry the pixels: counted and sized from stat alone
    write(joinpath(dir, "big_00001"), rand(UInt8, 300)); write(joinpath(dir, "big_00002"), rand(UInt8, 200))
    ifp = Cecelia.import_source_fingerprint(big)
    @test ifp["companions"] == Dict{String,Any}("count" => 2, "bytes" => 500)
    @test !haskey(Cecelia.import_source_fingerprint(small), "companions")
    @test isempty(Cecelia.import_source_fingerprint(joinpath(dir, "nope.tif")))   # never throws

    # a derived image carries the source record with its path
    dst = Cecelia.copy_source_meta!(Dict{String,Any}(), Dict{String,Any}("ori_path" => big,
                                    "oriFingerprint" => ifp, "PhysicalSizeX" => 1.0))
    @test Set(keys(dst)) == Set(["ori_path", "oriFingerprint"])
    @test "oriFingerprint" in Cecelia._COPY_META_KEYS
end

@testset "Import from Immunemap — declared interval + download QC" begin
    # The tier below every interval read from the store or the file: only when there is none.
    meta = Dict{String,Any}("SizeT" => 60)
    dt   = Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}(
        "value" => 30.0, "unit" => "second", "source" => "Immunemap acquisition 309 (timestamps)"))
    @test Cecelia._apply_declared_time_increment!(meta, dt)
    @test meta["TimeIncrement"] == 30.0 && meta["TimeIncrementUnit"] == "second"
    @test meta["TimeIncrementDeclared"] == "Immunemap acquisition 309 (timestamps)"
    @test isempty(filter(f -> f["detail"]["field"] == "t", Cecelia.metadata_qc_findings(meta)))
    # nothing declared, or nonsense declared → nothing applied
    @test !Cecelia._apply_declared_time_increment!(Dict{String,Any}(), Dict{String,Any}())
    @test !Cecelia._apply_declared_time_increment!(Dict{String,Any}(),
        Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}("value" => 0)))
    # a re-import clears the provenance with the interval it describes
    @test "TimeIncrementDeclared" in Cecelia._OME_DERIVED_META_KEYS

    # The tier order, through the one entry point import and resync share. `recover` stands in for
    # the file reader: measured → wins; absent → declared. Irregular → nothing, declared NOT applied:
    # result_review_paused_interval.jl.
    fill(rec; m = Dict{String,Any}("SizeT" => 60)) =
        (Cecelia._fill_source_time_increment!(m, dt, "/src.ims", tempdir(); recover = rec), m)
    measured(zm, src, dir; irregular, kw...) = (zm["TimeIncrement"] = 29.5; true)
    paused(zm, src, dir; irregular, kw...)   = (irregular[] = true; false)
    absent(zm, src, dir; irregular, kw...)   = false
    ok, m = fill(measured); @test ok && m["TimeIncrement"] == 29.5 && !haskey(m, "TimeIncrementDeclared")
    ok, m = fill(absent);   @test ok && m["TimeIncrement"] == 30.0
    ok, m = fill(absent; m = Dict{String,Any}("SizeT" => 1)); @test !ok && !haskey(m, "TimeIncrement")
    ok, m = fill(absent; m = Dict{String,Any}("SizeT" => 60, "TimeIncrement" => 5.0)); @test !ok && m["TimeIncrement"] == 5.0
    # a nominal file step: kept over a declared frame rate, set aside for a declared MEASURED interval
    nominal(zm, src, dir; irregular, nominal, kw...) =
        (zm["TimeIncrement"] = 12.5; zm["TimeIncrementNominal"] = "Imaris source x"; nominal[] = true; true)
    ok, m = fill(nominal); @test ok && m["TimeIncrement"] == 30.0 && !haskey(m, "TimeIncrementNominal")
    rate = Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}("value" => 30.0, "unit" => "second",
        "source" => "Immunemap acquisition 309 (frame rate)", "measured" => false))
    m = Dict{String,Any}("SizeT" => 60)
    @test Cecelia._fill_source_time_increment!(m, rate, "/src.ims", tempdir(); recover = nominal)
    @test m["TimeIncrement"] == 12.5 && m["TimeIncrementNominal"] == "Imaris source x"
    # a measured declaration with no usable value does not discard the nominal step
    bad = Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}("value" => 0, "measured" => true))
    m = Dict{String,Any}("SizeT" => 60)
    @test Cecelia._fill_source_time_increment!(m, bad, "/src.ims", tempdir(); recover = nominal)
    @test m["TimeIncrement"] == 12.5 && haskey(m, "TimeIncrementNominal")
    @test "TimeIncrementNominal" in Cecelia._OME_DERIVED_META_KEYS && "TimeIncrementNominal" in Cecelia.TIME_META_KEYS
    # agreement is within the declared rounding bound: 1/9 s around 13/9 covers 1.5, not 1.6; nothing
    # declared, or a zero bound, agrees with nothing
    within(u) = Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}("value" => 13 / 9, "uncertainty" => u))
    @test Cecelia._declared_agrees(within(1 / 9), 1.5, 10) && !Cecelia._declared_agrees(within(1 / 9), 1.6, 10)
    @test !Cecelia._declared_agrees(Dict{String,Any}(), 1.5, 10)
    @test !Cecelia._declared_agrees(within(0.0), 13 / 9, 10)
    # a legacy declaration (no bound): 1 s over the series' SizeT - 1 gaps, or its steady part's —
    # off by 0.105 s agrees over 9 gaps (bound 0.111 s), not over 10 (0.1 s)
    legacy(; extra...) = Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}("value" => 1.5 - 0.105,
        (String(k) => x for (k, x) in extra)...))
    @test Cecelia._declared_agrees(legacy(), 1.5, 10) && !Cecelia._declared_agrees(legacy(), 1.5, 11)
    steadyp(a, b) = legacy(irregular = Dict{String,Any}("steadyFrames" => [a, b]))
    @test Cecelia._declared_agrees(steadyp(20, 29), 1.5, 60) && !Cecelia._declared_agrees(steadyp(20, 30), 1.5, 60)
    @test !Cecelia._declared_agrees(legacy(), 1.5, 1)                 # one frame: no gaps, no bound
    # two frames = ONE gap: the bound is the whole 1 s stamp resolution, so 0.5 s off agrees
    half_off = Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}("value" => 12.0))
    @test Cecelia._declared_agrees(half_off, 12.5, 2)
    # … as does a steady part one gap long ([4, 5]) inside a longer series
    @test Cecelia._declared_agrees(legacy(irregular = Dict{String,Any}("steadyFrames" => [4, 5])), 1.5, 60)
    # the bound is strict: off by exactly the bound (dyadic values, so no rounding) does not agree —
    # 1 s over one gap, and a declared 0.5 s
    @test !Cecelia._declared_agrees(Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}("value" => 13.5)), 12.5, 2)
    @test !Cecelia._declared_agrees(Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}(
        "value" => 2.0, "uncertainty" => 0.5)), 1.5, 10)
    @test Cecelia._declared_measured(dt) && !Cecelia._declared_measured(rate) &&
          !Cecelia._declared_measured(Dict{String,Any}())
    # no source file at all: straight to the declared tier at import…
    m = Dict{String,Any}("SizeT" => 60)
    @test Cecelia._fill_source_time_increment!(m, dt, "", tempdir(); recover = paused) && m["TimeIncrement"] == 30.0
    # …but never on resync, where a deleted irregular file can no longer veto it (result-fb89585c)
    m = Dict{String,Any}("SizeT" => 60)
    @test !Cecelia._fill_source_time_increment!(m, dt, "", tempdir(); recover = absent, declared = false)
    @test !haskey(m, "TimeIncrement")

    @test isempty(Cecelia.immunemap_fetch_qc_findings(String[], [1.8, 1.8, 4.0], [1.8, 1.8, 4.0]))
    f = Cecelia.immunemap_fetch_qc_findings(["x", "y"], [0.45, 0.45, 4.0], [1.8, 1.8, 4.0])
    @test length(f) == 1 && f[1]["code"] == "import.immunemap_spacing" && f[1]["level"] == "warn"
end
