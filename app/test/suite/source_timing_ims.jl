# The source-timing tiers through the REAL Imaris reader (`_recover_ims_time_increment!` → run_py →
# ims_meta.time_increment), not an injected stand-in: what it hands back decides whether the declared
# interval may apply. Miniature `.ims` files come from the Python tests' own writer
# (`python/cecelia/tests/test_ims_meta.py` → `_ims`). Why: docs/todo/TEST_VALUE_PLAN.md → P3.

const _IMS_FIXTURE_PY = raw"""
import cecelia.utils.script_utils as script_utils
from cecelia.tests.test_ims_meta import _ims

p = script_utils.script_params()
s = lambda secs: ['2026-07-29 14:%02d:%02d.000' % divmod(t, 60) for t in secs]
_ims(p['uniform'], stamps=s([0, 30, 60, 90]))
_ims(p['paused'], stamps=s([0, 30, 60, 600, 630]))
# VYZ9TQ's shape: whole-second stamps 2, 3, 2 s apart, then a steady ~5.26 s (5/6 s gaps)
_ims(p['faststart'], stamps=['2025-09-29 01:%02d:%02d' % divmod(t, 60)
                             for t in [0, 2, 5, 7] + [int(7 + 5.26 * k) for k in range(1, 31)]])
_ims(p['nominal'], oir_step='12.5')
_ims(p['lsm'], lsm_interval='20.0')
_ims(p['none'])
"""

@testset "source timing through the real Imaris reader" begin
    dir = mktempdir()
    ims = (uniform = joinpath(dir, "uniform.ims"), paused = joinpath(dir, "paused.ims"),
           nominal = joinpath(dir, "nominal.ims"), none = joinpath(dir, "none.ims"),
           faststart = joinpath(dir, "faststart.ims"), lsm = joinpath(dir, "lsm.ims"))
    script = joinpath(dir, "make_ims.py"); write(script, _IMS_FIXTURE_PY)
    log = String[]
    Cecelia.run_py(script, ims, joinpath(dir, "fixture_tasks"); on_log = l -> push!(log, l)) ||
        error("ims fixture failed:\n" * join(log, "\n"))

    declared(v) = Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}(
        "value" => v, "unit" => "second", "source" => "declared at registration"))
    function fill(src; dt = declared(99.0))
        m = Dict{String,Any}("SizeT" => 5); lines = String[]
        run_dir = mkpath(joinpath(dir, "run", basename(src)))
        ok = Cecelia._fill_source_time_increment!(m, dt, src, run_dir; on_log = l -> push!(lines, l))
        (ok, m, lines, run_dir)
    end

    # measured in the file: it wins over the declared value, in seconds
    ok, m, lines, run_dir = fill(ims.uniform)
    @test ok && m["TimeIncrement"] == 30.0 && m["TimeIncrementUnit"] == "second"
    @test !haskey(m, "TimeIncrementDeclared")
    @test isempty(filter(f -> endswith(f, ".result.json"), readdir(run_dir)))   # the result file is removed

    # a fast start, then steady: the steady part's interval wins over the declared one, flagged with
    # the deviating timepoints for the calibration QC
    ok, m, lines, _ = fill(ims.faststart)
    @test ok && isapprox(m["TimeIncrement"], 5.26; atol = 0.05) && !haskey(m, "TimeIncrementDeclared")
    @test m["TimeIncrementIrregular"]["frames"] == [[0, 3]] && m["TimeIncrementIrregular"]["steadyFrames"] == [3, 33]
    @test any(l -> contains(l, "[WARN] Frame interval irregular") && contains(l, "0–3"), lines)
    @test Cecelia.metadata_qc_findings(merge(m, Dict{String,Any}("PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5,
        "PhysicalSizeUnit" => "micron")))[1]["code"] == "metadata.frame_interval_irregular"

    # paused with no steady majority (2 of 4 gaps): the file's answer is "no single interval" —
    # nothing set, the declared one vetoed and said so
    ok, m, lines, _ = fill(ims.paused)
    @test !ok && !haskey(m, "TimeIncrement")
    @test any(contains("Declared frame interval not applied"), lines)
    # … and with nothing declared there is nothing to veto, so no such warning
    ok, m, lines, _ = fill(ims.paused; dt = Dict{String,Any}())
    @test !ok && !any(contains("Declared frame interval not applied"), lines)

    # only the vendor's nominal step: it beats a declared FRAME RATE, and the log and ccid say it is nominal
    rate(v) = Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}(
        "value" => v, "unit" => "second", "source" => "Immunemap acquisition 1 (frame rate)", "measured" => false))
    ok, m, lines, _ = fill(ims.nominal; dt = rate(99.0))
    @test ok && m["TimeIncrement"] == 12.5 && !haskey(m, "TimeIncrementDeclared")
    @test m["TimeIncrementNominal"] == "Imaris source DataSetInfo/OIR Dataset Size"
    @test any(l -> contains(l, "recovered from the Imaris") && contains(l, ", nominal"), lines)
    ok, m, lines, _ = fill(ims.uniform)
    @test !any(contains(", nominal"), lines) && !haskey(m, "TimeIncrementNominal")

    # … but an interval MEASURED from timestamps (Immunemap) beats the requested step, Olympus or Zeiss
    measured(v) = Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}(
        "value" => v, "unit" => "second", "source" => "Immunemap acquisition 1 (timestamps)", "measured" => true))
    for src in (ims.nominal, ims.lsm)
        ok, m, _, _ = fill(src; dt = measured(21.3))
        @test ok && m["TimeIncrement"] == 21.3 && haskey(m, "TimeIncrementDeclared")
        @test !haskey(m, "TimeIncrementNominal")
    end
    # a declaration registered before `measured` existed: its source names timestamps
    ok, m, _, _ = fill(ims.lsm)                                   # "declared at registration": not measured
    @test ok && m["TimeIncrement"] == 20.0 && haskey(m, "TimeIncrementNominal")
    ok, m, _, _ = fill(ims.lsm; dt = Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}(
        "value" => 21.3, "unit" => "second", "source" => "Immunemap acquisition 1 (timestamps)")))
    @test ok && m["TimeIncrement"] == 21.3
    # resync (no declared tier): the nominal step, marked
    m = Dict{String,Any}("SizeT" => 5)
    @test Cecelia._fill_source_time_increment!(m, measured(21.3), ims.lsm, mkpath(joinpath(dir, "run", "resync"));
                                               declared = false)
    @test m["TimeIncrement"] == 20.0 && m["TimeIncrementNominal"] == "Imaris source DataSetInfo/LSM Dataset Size"

    # Immunemap's timestamps irregular throughout (declared with no value): no single interval exists, so
    # the requested step is kept but every timepoint is marked, and the calibration QC warns
    irr = Dict{String,Any}("declaredTimeIncrement" => Dict{String,Any}(
        "source" => "Immunemap acquisition 1 (timestamps)", "measured" => true, "irregular" => true))
    cal = Dict{String,Any}("PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5, "PhysicalSizeUnit" => "micron")
    for (src, step) in ((ims.nominal, 12.5), (ims.lsm, 20.0))
        ok, m, lines, _ = fill(src; dt = irr)
        @test ok && m["TimeIncrement"] == step && haskey(m, "TimeIncrementNominal")
        marker = get(m, "TimeIncrementIrregular", Dict())
        @test get(marker, "frames", nothing) == [[0, 4]] && isempty(get(marker, "steadyFrames", [0]))
        @test any(l -> startswith(l, "[WARN] Frame interval irregular throughout"), lines)
        fs = Cecelia.metadata_qc_findings(merge(m, cal))
        @test [f["code"] for f in fs] == ["metadata.frame_interval_irregular"]
        @test all(f -> contains(f["long"], "$step s") && !contains(f["long"], "steady"), fs)
        # a crop, and a crop of that crop, stay marked
        box(t0, t1) = (; x0 = 0, x1 = 1, y0 = 0, y1 = 1, z0 = -1, z1 = -1, t0, t1)
        crop = Cecelia._crop_inherited_meta(Cecelia._crop_inherited_meta(m, box(1, 5)), box(0, 3))
        @test get(get(crop, "TimeIncrementIrregular", Dict()), "frames", nothing) == [[0, 2]]
    end
    # the file's own measured stamps still win; a file with no timing gets no interval
    ok, m, _, _ = fill(ims.uniform; dt = irr)
    @test ok && m["TimeIncrement"] == 30.0 && !haskey(m, "TimeIncrementIrregular")
    ok, m, _, _ = fill(ims.none; dt = irr)
    @test !ok && !haskey(m, "TimeIncrement")

    # no timing in the file → the declared tier
    ok, m, _, _ = fill(ims.none)
    @test ok && m["TimeIncrement"] == 99.0 && haskey(m, "TimeIncrementDeclared")
    # not an .ims, or an .ims that isn't there: the file tier has nothing, the declared tier applies
    tif = joinpath(dir, "movie.tif"); write(tif, "x")
    for src in (tif, joinpath(dir, "gone.ims"))
        ok, m, _, _ = fill(src)
        @test ok && m["TimeIncrement"] == 99.0
    end
    # a declared interval under a second is still an interval
    ok, m, _, _ = fill(tif; dt = declared(0.5))
    @test ok && m["TimeIncrement"] == 0.5

    # the reader FAILS (run_py returns false, no result file — here: a dispatched task whose call
    # declares no reads/writes, which run_py refuses): nothing was recovered, so the file tier reports
    # false without throwing and sets nothing, and the declared tier applies. A readable .ims, so only
    # the failed run explains the result.
    m = Dict{String,Any}("SizeT" => 5)
    rec = Base.ScopedValues.with(Cecelia.HPC_DISPATCH => _NoRunnerDispatch()) do
        Cecelia._recover_ims_time_increment!(m, ims.uniform, mkpath(joinpath(dir, "run", "failed")))
    end
    @test rec === false && !haskey(m, "TimeIncrement") && !haskey(m, "TimeIncrementUnit")
    ok, m, lines, run_dir = Base.ScopedValues.with(() -> fill(ims.uniform), Cecelia.HPC_DISPATCH => _NoRunnerDispatch())
    @test ok && m["TimeIncrement"] == 99.0 && haskey(m, "TimeIncrementDeclared")
    @test !any(contains("Declared frame interval not applied"), lines)   # a failed read is not an irregular file
end
