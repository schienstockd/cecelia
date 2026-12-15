# `_gap_timing` (omezarr/gap_timing.jl — for the OME per-plane DeltaT reader) against the hand-worked table
# `app/test/golden/steady_interval.json`. It is the Julia port of Python's `ims_meta.gap_timing` (the
# Imaris and Immunemap readers); `python/cecelia/tests/test_steady_interval_golden.py` pins the Python to
# the same table, so the two can't drift.

@testset "steady frame interval — Julia port matches the shared golden table" begin
    golden = Cecelia.JSON3.read(read(joinpath(@__DIR__, "..", "golden", "steady_interval.json"), String))
    @test length(golden.cases) > 10
    for c in golden.cases
        got  = Cecelia._gap_timing(Float64[g for g in c.gaps]; resolution = c.resolution)
        want = c.expect
        if want === nothing
            @test got === nothing
            continue
        end
        @testset "$(c.name)" begin
            @test got["uniform"] == want.uniform
            @test isapprox(got["spread"], want.spread; atol = 1e-9)
            @test haskey(got, "TimeIncrement") == haskey(want, :TimeIncrement)
            haskey(want, :TimeIncrement) && @test isapprox(got["TimeIncrement"], want.TimeIncrement; atol = 1e-9)
            @test get(got, "steadyFrames", nothing) == (haskey(want, :steadyFrames) ? collect(Int, want.steadyFrames) : nothing)
            @test get(got, "irregularFrames", nothing) ==
                  (haskey(want, :irregularFrames) ? [collect(Int, r) for r in want.irregularFrames] : nothing)
        end
    end
    # the documented contract of `_summarise_gaps` (and Python's `summarise_gaps`): no gaps or a
    # non-positive median is no interval and NOT uniform — `_steady_interval` reads `[2]` of a sub-run
    @test Cecelia._summarise_gaps(Float64[]) === (nothing, false, nothing)
    @test Cecelia._summarise_gaps([0.0, 0.0]) === (nothing, false, nothing)
    @test Cecelia._summarise_gaps(Float64[]; resolution = 1.0) === (nothing, false, nothing)
end

# `_rounded_uniform` at the edges of its definition, the same hand-worked cases as Python's
# `RoundedUniformTest` (test_ims_meta.py): interval 8, tol 0.25, so the allowed step is exactly [7, 9];
# each true time within its stamp's 1 s band. An edge step, where a band collapses to a point, is steady.
@testset "rounded-stamp uniformity: step bounds and a collapsed band are inclusive" begin
    @test Cecelia._rounded_uniform([10.0, 8.0], 8.0, 0.25, 1.0)    # true 1, 10, 18: first step exactly 9
    @test Cecelia._rounded_uniform([6.0, 8.0], 8.0, 0.25, 1.0)     # true 0, 7, 14: first step exactly 7
    @test !Cecelia._rounded_uniform([10.0, 10.0], 8.0, 0.25, 1.0)  # t2 >= 20 but <= 1 + 9 + 9
    @test !Cecelia._rounded_uniform([6.0, 6.0], 8.0, 0.25, 1.0)    # t2 <= 13 but >= 0 + 7 + 7
end

# The OME reader takes an irregular series' steady interval too (the Imaris reader's rule):
# per-plane DeltaT with a fast start → the steady interval plus the `TimeIncrementIrregular` marker the
# calibration QC, the T-crop re-index and the metadata dialog's clear already read. A uniform series
# (warm-up allowance included) is unchanged; one with no steady part still gets no interval.
@testset "OME DeltaT: an irregular series' steady interval, flagged" begin
    # minimal bioformats2raw layout: multiscales in `0/.zattrs` with a unit-less t axis (bf2raw's
    # placeholder, so the DeltaT fallback runs), level-0 shape for SizeT, planes in OME/METADATA.ome.xml
    function store(dir, secs)
        mkpath(joinpath(dir, "0", "0"))
        axes = [Dict("name" => "t", "type" => "time"), Dict("name" => "y", "type" => "space", "unit" => "micrometer"),
                Dict("name" => "x", "type" => "space", "unit" => "micrometer")]
        write(joinpath(dir, "0", ".zattrs"), Cecelia.JSON3.write(Dict("multiscales" => [Dict("axes" => axes,
            "datasets" => [Dict("path" => "0", "coordinateTransformations" =>
                [Dict("type" => "scale", "scale" => [1.0, 0.5, 0.5])])])])))
        write(joinpath(dir, "0", "0", ".zarray"), Cecelia.JSON3.write(Dict("shape" => [length(secs), 8, 8])))
        mkpath(joinpath(dir, "OME"))
        planes = join(("<Plane TheZ=\"0\" TheT=\"$(t - 1)\" DeltaT=\"$s\" DeltaTUnit=\"s\"/>" for (t, s) in enumerate(secs)))
        write(joinpath(dir, "OME", "METADATA.ome.xml"), "<OME><Image><Pixels>$planes</Pixels></Image></OME>")
        joinpath(dir, "0")
    end
    cal = Dict{String,Any}("PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5, "PhysicalSizeUnit" => "micron")
    mktempdir() do d
        # 3 fast frames 2 s apart, then 20 gaps of 30 s: frames 0–2 deviate
        secs = vcat([0.0, 2.0, 4.0], [4.0 + 30k for k in 1:20])
        m = Cecelia.read_ome_metadata(store(d, secs))
        @test m["TimeIncrement"] == 30.0 && m["TimeIncrementUnit"] == "second"
        irr = m["TimeIncrementIrregular"]
        @test irr["frames"] == [[0, 2]] && irr["steadyFrames"] == [2, 22]
        # the existing consumers, unchanged: QC finding, T-crop re-index, a re-import clears it
        f = Cecelia.metadata_qc_findings(merge(m, cal))
        @test [x["code"] for x in f] == ["metadata.frame_interval_irregular"]
        @test contains(f[1]["long"], "30.0 s") && contains(f[1]["long"], "0–2")
        rt = Cecelia.JSON3.read(Cecelia.JSON3.write(merge(m, cal)), Dict{String,Any})   # as ccid.json reads back
        crop = Cecelia._crop_inherited_meta(rt, (; x0=0, x1=4, y0=0, y1=4, z0=-1, z1=-1, t0=1, t1=10))
        @test crop["TimeIncrementIrregular"]["frames"] == [[0, 1]]
        @test !haskey(Cecelia._crop_inherited_meta(rt, (; x0=0, x1=4, y0=0, y1=4, z0=-1, z1=-1, t0=2, t1=10)),
                      "TimeIncrementIrregular")
        @test "TimeIncrementIrregular" in Cecelia._OME_DERIVED_META_KEYS
    end
    mktempdir() do d
        # uniform with a warm-up first gap (the Leica case): interval as before, no marker
        m = Cecelia.read_ome_metadata(store(d, [0.0, 34.69, 64.95, 95.22]))
        @test 30.2 <= m["TimeIncrement"] <= 30.3 && !haskey(m, "TimeIncrementIrregular")
        @test isempty(Cecelia.metadata_qc_findings(merge(m, cal)))
    end
    mktempdir() do d
        # two rates, half each: no steady part → no interval, no marker (the fallback as before)
        m = Cecelia.read_ome_metadata(store(d, cumsum(vcat([0.0], fill(30.0, 5), fill(60.0, 5)))))
        @test !haskey(m, "TimeIncrement") && !haskey(m, "TimeIncrementIrregular")
    end
end

# Immunemap declares its timestamps' steady interval with the steady part (`timeStepsSteady` →
# `declaredTimeIncrement.irregular`); the import records the same marker.
@testset "Immunemap declared interval from irregular timestamps: flagged" begin
    dt(extra...) = Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}(
        "value" => 30.0, "unit" => "second", "source" => "Immunemap acquisition 309 (timestamps)", extra...))
    cal = Dict{String,Any}("SizeT" => 20, "PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5, "PhysicalSizeUnit" => "micron")
    m = copy(cal); log = String[]
    steady = Cecelia.JSON3.read("""{"steadyFrames": [0, 9], "irregularFrames": [[9, 10]], "spread": 19.0}""")
    @test Cecelia._apply_declared_time_increment!(m, dt("irregular" => steady); on_log = l -> push!(log, l))
    @test m["TimeIncrement"] == 30.0
    @test m["TimeIncrementIrregular"] == Dict{String,Any}("frames" => [[9, 10]], "steadyFrames" => [0, 9], "spread" => 19.0)
    @test any(l -> contains(l, "[WARN] Frame interval irregular") && contains(l, "9–10"), log)
    @test [f["code"] for f in Cecelia.metadata_qc_findings(m)] == ["metadata.frame_interval_irregular"]
    # uniform timestamps: no marker, no warning
    m2 = copy(cal)
    @test Cecelia._apply_declared_time_increment!(m2, dt())
    @test !haskey(m2, "TimeIncrementIrregular") && isempty(Cecelia.metadata_qc_findings(m2))
end

# KNOWN LIMIT (kept; docs/inventory/DATA_ACCESS.md): the OME DeltaT gaps are per frame, so a pause
# spread over planes with no DeltaT is diluted. 30 frames 60 s apart, a 14 s pause between TheT 10
# and 19 with TheT 11–18 missing: 554/9 s per frame, +2.6%, within tol — read as uniform. The same
# pause with every plane stamped is flagged.
@testset "OME DeltaT: KNOWN LIMIT — a pause spread over unstamped planes is not flagged" begin
    function store(dir, theTs, secs)
        mkpath(joinpath(dir, "0", "0"))
        axes = [Dict("name" => "t", "type" => "time"), Dict("name" => "y", "type" => "space", "unit" => "micrometer"),
                Dict("name" => "x", "type" => "space", "unit" => "micrometer")]
        write(joinpath(dir, "0", ".zattrs"), Cecelia.JSON3.write(Dict("multiscales" => [Dict("axes" => axes,
            "datasets" => [Dict("path" => "0", "coordinateTransformations" =>
                [Dict("type" => "scale", "scale" => [1.0, 0.5, 0.5])])])])))
        write(joinpath(dir, "0", "0", ".zarray"), Cecelia.JSON3.write(Dict("shape" => [30, 8, 8])))
        mkpath(joinpath(dir, "OME"))
        planes = join(("<Plane TheZ=\"0\" TheT=\"$t\" DeltaT=\"$s\" DeltaTUnit=\"s\"/>" for (t, s) in zip(theTs, secs)))
        write(joinpath(dir, "OME", "METADATA.ome.xml"), "<OME><Image><Pixels>$planes</Pixels></Image></OME>")
        joinpath(dir, "0")
    end
    sec(t) = 60.0t + (t >= 19 ? 14.0 : 0.0)
    mktempdir() do d
        theTs = [0:10; 19:29]
        m = Cecelia.read_ome_metadata(store(d, theTs, sec.(theTs)))
        @test m["TimeIncrement"] == 60.0 && !haskey(m, "TimeIncrementIrregular")
    end
    mktempdir() do d
        m = Cecelia.read_ome_metadata(store(d, 0:29, sec.(0:29)))
        @test m["TimeIncrement"] == 60.0 && m["TimeIncrementIrregular"]["frames"] == [[18, 19]]
    end
end
