# µm param defaults scale with the image (tasks/task/um_scale.jl) — the server half of the form's
# `scaledDefault`; both pinned to the one table in app/test/golden/um_scaled_defaults.json.
using JSON3

const _UM_GOLDEN = JSON3.read(read(joinpath(pathof(Cecelia) |> dirname, "..", "test", "golden",
                                            "um_scaled_defaults.json"), String))
_um_dict(o) = Dict{String,Any}(String(k) => (v isa JSON3.Object ? _um_dict(v) : v) for (k, v) in o)
function _um_img(px; unit = "micrometer")
    img = CciaImage(; uid = "UM$(rand(1000:9999))", name = "um", dir = "")
    px === nothing || merge!(img.meta, Dict{String,Any}("PhysicalSizeX" => px, "PhysicalSizeY" => px,
                                                        "PhysicalSizeUnit" => unit))
    img
end

@testset "µm factor and scaled default — shared golden table" begin
    for c in _UM_GOLDEN.autoScale
        @test Cecelia.um_auto_scale(c.px) == Float64(c.scale)
    end
    for c in _UM_GOLDEN.defaults
        got = Cecelia._scaled_default(_um_dict(c.param), c.value, Float64(c.scale))
        @test isapprox(got, c.expect; atol = 1e-12) || (@info "scaled default" c.why got; false)
    end
    # the slider step: the 1-2-5 at or above spec step × factor (umRange.ts `niceStep`), whole on an int
    @test Cecelia._nice_step(1.0) == 1.0 && Cecelia._nice_step(0.1) == 0.1 && Cecelia._nice_step(3.0) == 5.0
    # a 2 × 10^k is itself a 1-2-5 value: kept, not bumped to 5 (spec step 10 at ×0.2, 0.2 at ×0.1)
    # (≈ at 0.02: 10.0^-2 is 0.010000000000000002 in Float64; `_scaled_step` rounds to 6 sigdigits)
    @test Cecelia._nice_step(2.0) == 2.0 && Cecelia._nice_step(0.02) ≈ 0.02 && Cecelia._nice_step(20.0) == 20.0
    # niceStep.ts: 1 for a non-positive or non-finite x
    @test Cecelia._nice_step(0.0) == 1.0 && Cecelia._nice_step(-2.0) == 1.0
    @test Cecelia._nice_step(Inf) == 1.0 && Cecelia._nice_step(NaN) == 1.0
    @test Cecelia._scaled_step(Dict{String,Any}("type" => "int", "step" => 10), 0.5) == 5.0
    @test Cecelia._scaled_step(Dict{String,Any}("type" => "int", "step" => 1), 0.1) == 1.0
    # the image read: a zero or negative pixel size is no calibration
    @test Cecelia.img_pixel_size_um(_um_img(0)) === nothing
    @test Cecelia.img_pixel_size_um(_um_img(-0.1)) === nothing
    # the image read: nm converted, uncalibrated → ×1, a batch takes its finest image
    @test Cecelia.um_auto_scale(_um_img(41; unit = "nm")) == 0.1
    @test Cecelia.um_auto_scale(_um_img(nothing)) == 1.0
    @test Cecelia.um_auto_scale([_um_img(0.33), _um_img(0.041)]) == 0.1
end

@testset "a headless run fills µm defaults at the image's scale, never a value it was given" begin
    task = Cecelia.BayesianTracking()
    sim  = Cecelia.resolve_run_params(task, Dict{String,Any}("valueName" => "default"), _um_img(0.041))
    twoP = Cecelia.resolve_run_params(task, Dict{String,Any}("valueName" => "default"), _um_img(0.33))
    # btrack's lengths, SIM ×0.1 vs 2P ×1 (spec defaults: 5, 10, 5, 5, 5)
    @test sim["minSearchRadius"] == 0.5  && twoP["minSearchRadius"] == 5
    @test sim["maxSpeed"] == twoP["maxSpeed"] == 80          # a speed: a property of the cells
    @test sim["distThresh"] == 1.0       && twoP["distThresh"] == 10
    @test sim["lambdaLink"] == 0.5       && twoP["lambdaLink"] == 5
    @test sim["lambdaDist"] == 0.5       && twoP["lambdaDist"] == 5
    @test sim["thetaDist"] == 0.5        && twoP["thetaDist"] == 5
    @test sim["maxGapMin"] == twoP["maxGapMin"] == 1          # a duration, not a length
    # btrack's motion model is not scaled: `accuracy` alone at 0.08 splits tracks (result-75b11829)
    @test sim["accuracy"] == twoP["accuracy"] == 0.8
    # a value the caller (a saved run, a chain node) set is never rescaled
    mine = Cecelia.resolve_run_params(task, Dict{String,Any}("valueName" => "default", "distThresh" => 10,
                                                             "advanced" => Dict{String,Any}("lambdaLink" => 7)),
                                      _um_img(0.041))
    @test mine["distThresh"] == 10 && mine["lambdaLink"] == 7
    @test mine["lambdaDist"] == 0.5
    # the scaled defaults pass the spec
    @test (validate_params(task, sim); true)

    # a group's default entries scale too: cellpose's diameter 10 µm → 1 µm on SIM
    seg = Cecelia.resolve_run_params(Cecelia.CellposeSegment(), Dict{String,Any}(), _um_img(0.041))
    @test seg["models"]["0"]["cellDiameter"] == 1.0
    @test seg["models"]["0"]["normalise"] == 99.9          # not a length
end

@testset "hardMin / hardMax hold on a length param" begin
    p = Dict{String,Any}("key" => "distThresh", "type" => "float", "unit" => "um", "min" => 1, "hardMin" => 1)
    @test_throws ParamValidationError Cecelia._validate_range("distThresh", 0.5, p)
    @test Cecelia._clamp_to_range(0.5, p) == 1
    q = Dict{String,Any}("key" => "cappedUm", "type" => "float", "unit" => "um", "min" => 0.01, "hardMax" => 1)
    @test_throws ParamValidationError Cecelia._validate_range("cappedUm", 2.0, q)
    @test Cecelia._clamp_to_range(2.0, q) == 1
    @test Cecelia._validate_range("cappedUm", 0.5, q) === nothing
end

@testset "a chain's node record leaves an omitted µm default to each image's run" begin
    rec = Cecelia.resolve_params_unscoped(Cecelia.BayesianTracking(), Dict{String,Any}("distThresh" => 3);
                                          um_scale = nothing)
    @test !haskey(rec, "lambdaLink") && !haskey(rec, "minSearchRadius")   # image-dependent: not stated
    @test rec["distThresh"] == 3 && rec["maxGapMin"] == 1                  # set, and not a length
    @test !haskey(Cecelia.resolve_params_unscoped(Cecelia.CellposeSegment(), Dict{String,Any}();
                                                  um_scale = nothing), "models")
end

@testset "a stored group entry missing a µm sub-param gets it at the image's scale" begin
    # a chain node's cellpose entry with the diameter left to the server (result-91916486)
    p = Dict{String,Any}("models" => Dict{String,Any}("0" => Dict{String,Any}("model" => "cyto3")),
                         "valueName" => "default")
    sim  = Cecelia.resolve_run_params(Cecelia.CellposeSegment(), p, _um_img(0.041))
    twoP = Cecelia.resolve_run_params(Cecelia.CellposeSegment(), p, _um_img(0.33))
    @test sim["models"]["0"]["cellDiameter"] == 1.0 && twoP["models"]["0"]["cellDiameter"] == 10
    @test sim["models"]["0"]["model"] == "cyto3"
    set = Dict{String,Any}("models" => Dict{String,Any}("0" => Dict{String,Any}("cellDiameter" => 7)))
    @test Cecelia.resolve_run_params(Cecelia.CellposeSegment(), set, _um_img(0.041))["models"]["0"]["cellDiameter"] == 7
end

@testset "filling entry defaults never mutates the caller's params" begin
    entry = Dict{String,Any}("model" => "cyto3")
    p = Dict{String,Any}("models" => Dict{String,Any}("0" => entry))
    got = Cecelia._apply_group_entry_defaults(Cecelia.CellposeSegment(), p; um_scale = 0.1)
    @test got["models"]["0"]["cellDiameter"] == 1.0
    @test !haskey(entry, "cellDiameter") && p["models"]["0"] === entry
    @test Cecelia._apply_spec_defaults(Cecelia.CellposeSegment(), p; um_scale = 0.1) !== p
end

@testset "a new group entry's start — the form's newEntryDefaults rule" begin
    # child defaults, the group default's first entry at position 0, entryDefaults[min(pos, end)] later;
    # a seed key that is no sub-param is ignored
    child = Dict{String,Any}("dia" => 10, "model" => "cyto3")
    g(first, table) = (; child, first, table)
    # an empty group default (af_correct's afCombinations) or none: the child defaults
    @test Cecelia._hp_entry_defaults(g(Dict{String,Any}(), nothing), 0) == child
    @test Cecelia._hp_entry_defaults(g(nothing, nothing), 0) == child
    # no entryDefaults (cellpose's models), or an empty list: a later entry starts at the child defaults
    @test Cecelia._hp_entry_defaults(g(nothing, nothing), 1) == child
    @test Cecelia._hp_entry_defaults(g(nothing, Any[]), 2) == child
    # a group default whose entry differs from the child defaults: position 0 takes it
    first = Dict{String,Any}("0" => Dict{String,Any}("dia" => 4, "junk" => 1))
    @test Cecelia._hp_entry_defaults(g(first, nothing), 0) == Dict{String,Any}("dia" => 4, "model" => "cyto3")
    # entryDefaults: position 1 takes entry 2 (1-based), a position past the end takes the last
    table = Any[Dict{String,Any}("dia" => 6), Dict{String,Any}("dia" => 3, "model" => "nuclei")]
    @test Cecelia._hp_entry_defaults(g(first, table), 1) == Dict{String,Any}("dia" => 3, "model" => "nuclei")
    @test Cecelia._hp_entry_defaults(g(first, table), 5) == Dict{String,Any}("dia" => 3, "model" => "nuclei")
    @test Cecelia._hp_entry_defaults(g(first, table), 0)["dia"] == 4       # position 0: the group default
end

@testset "a later pass left to the server starts from its position's seed, at the image's scale" begin
    # coastal's second pass seeds seedSize 2.65 (`entryDefaults[1]`); a chain node stored neither pass's
    # lengths (result-804cc41f)
    grp = Dict{String,Any}("0" => Dict{String,Any}("model" => "a"), "1" => Dict{String,Any}("model" => "a"))
    p = Dict{String,Any}("models" => grp)
    sim  = Cecelia.resolve_run_params(Cecelia.CoastalSegment(), p, _um_img(0.041))["models"]
    twoP = Cecelia.resolve_run_params(Cecelia.CoastalSegment(), p, _um_img(0.33))["models"]
    @test twoP["1"]["seedSize"] == 2.65 && twoP["0"]["seedSize"] == 4.0
    @test sim["1"]["seedSize"] == 0.25 && sim["0"]["seedSize"] == 0.4      # 0.265 on the 0.05 step
    @test twoP["1"]["mergeMaxDistance"] == 0.5 && sim["1"]["mergeMaxDistance"] == 0.05
end

@testset "a stored group entry missing a non-µm sub-param gets the spec's, by entry position" begin
    # the runners read entry keys without fallbacks: cellpose's `stitchThreshold` was 0.0 in Python
    # against the spec's 0.2, and coastal's second pass seeds its own thresholds (`entryDefaults[1]`)
    p = Dict{String,Any}("models" => Dict{String,Any}("0" => Dict{String,Any}("model" => "cyto3", "cellDiameter" => 7)))
    m = Cecelia.resolve_run_params(Cecelia.CellposeSegment(), p, _um_img(0.041))["models"]["0"]
    @test m["stitchThreshold"] == 0.2 && m["flowThreshold"] == 1.0 && m["normalise"] == 99.9
    @test m["invert"] === false && m["nucChannels"] == Any[] && m["model"] == "cyto3" && m["cellDiameter"] == 7
    # no image in hand (a chain's node record): the rest is filled, the µm one left to each image
    rec = Cecelia.resolve_params_unscoped(Cecelia.CellposeSegment(),
        Dict{String,Any}("models" => Dict{String,Any}("0" => Dict{String,Any}("model" => "cyto3"))); um_scale = nothing)
    @test rec["models"]["0"]["stitchThreshold"] == 0.2 && !haskey(rec["models"]["0"], "cellDiameter")
    grp = Dict{String,Any}("0" => Dict{String,Any}("model" => "a"), "1" => Dict{String,Any}("model" => "a"))
    c = Cecelia.resolve_run_params(Cecelia.CoastalSegment(), Dict{String,Any}("models" => grp), _um_img(0.33))["models"]
    @test c["0"]["affinityThreshold"] == 0.5 && c["1"]["affinityThreshold"] == 0.8
    @test c["0"]["mergeAffinityThreshold"] == 0.65 && c["1"]["mergeAffinityThreshold"] == 0.9
    @test c["1"]["seedBlurSigma"] == 0.0 && c["1"]["minComponentSize"] == 1.1
    @test c["1"]["maxIter"] == 200 && c["1"]["probWeight"] == 0.3 && c["1"]["stitchThreshold"] == 0.2
    # a value the entry stored is never replaced
    set = Dict{String,Any}("0" => Dict{String,Any}("model" => "a", "affinityThreshold" => 0.1))
    @test Cecelia.resolve_run_params(Cecelia.CoastalSegment(), Dict{String,Any}("models" => set),
                                     _um_img(0.33))["models"]["0"]["affinityThreshold"] == 0.1
    # a renamed sub-param stored under its former spelling keeps that value
    spec = Dict{String,Any}("key" => "models", "type" => "group", "params" => Any[
        Dict{String,Any}("key" => "flowThreshold", "type" => "float", "default" => 1.0, "formerKeys" => ["flowThresh"])])
    got = Cecelia._fill_entry_defaults(spec, Dict{String,Any}("0" => Dict{String,Any}("flowThresh" => 0.4)), 1.0)
    @test got["0"]["flowThreshold"] == 0.4
    # a legacy chain node is filled with its µm values only: the rest stays a run-time spec default
    leg = Cecelia.legacy_um_params(Cecelia.CellposeSegment(),
        Dict{String,Any}("models" => Dict{String,Any}("0" => Dict{String,Any}("model" => "cyto3"))))
    @test leg["models"]["0"]["cellDiameter"] == 10 && !haskey(leg["models"]["0"], "stitchThreshold")
end

@testset "a served spec's µm defaults at a scale — leaves, sections, group entries and seeds" begin
    # expected values are the golden table's rows (cellDiameter 10 → 1, seedSize 4 → 0.4, at ×0.1)
    row(why) = only(filter(c -> c.why == why, _UM_GOLDEN.defaults))
    dia, seed = row("cellpose diameter on SIM"), row("coastal seed size on SIM")
    leaf(c) = merge(_um_dict(c.param), Dict{String,Any}("default" => c.value))
    spec() = Dict{String,Any}("params" => Any[
        Dict{String,Any}("key" => "motion", "type" => "section", "params" => Any[leaf(seed),
            Dict{String,Any}("key" => "maxLost", "type" => "int", "default" => 3)]),
        Dict{String,Any}("key" => "models", "type" => "group", "params" => Any[leaf(dia)],
            "default" => Dict{String,Any}("0" => Dict{String,Any}("cellDiameter" => dia.value, "model" => "cyto3")),
            "entryDefaults" => Any[Dict{String,Any}("cellDiameter" => dia.value)])])
    s = spec(); seen = Base.IdSet{Any}()
    @test Cecelia.scale_spec_defaults!(s, Float64(dia.scale); seen)     # holds a length param
    @test s["params"][1]["params"][1]["default"] ≈ seed.expect          # inside a section
    @test s["params"][1]["params"][2]["default"] == 3                   # not a length
    @test s["params"][2]["params"][1]["default"] ≈ dia.expect           # a group's leaf
    @test s["params"][2]["default"]["0"]["cellDiameter"] ≈ dia.expect   # its default entry
    @test s["params"][2]["default"]["0"]["model"] == "cyto3"
    @test s["params"][2]["entryDefaults"][1]["cellDiameter"] ≈ dia.expect   # a position seed
    # a param dict reached again (a composite's merged params) is scaled once, but still counts
    shared = Dict{String,Any}("params" => s["params"])
    @test Cecelia.scale_spec_defaults!(shared, Float64(dia.scale); seen)
    @test s["params"][1]["params"][1]["default"] ≈ seed.expect
    @test s["params"][2]["default"]["0"]["cellDiameter"] ≈ dia.expect
    # no length param → false, nothing changed
    plain = Dict{String,Any}("params" => Any[Dict{String,Any}("key" => "n", "type" => "int", "default" => 3), "junk"])
    @test !Cecelia.scale_spec_defaults!(plain, 0.1) && plain["params"][1]["default"] == 3
    # ×1 leaves every default as written
    one = spec(); Cecelia.scale_spec_defaults!(one, 1.0)
    @test one["params"][2]["default"]["0"]["cellDiameter"] == dia.value
end

@testset "a composite's steps get their µm defaults at the image's scale" begin
    # its own spec declares no params and its steps run through `_run_task` directly: without this an
    # omitted radius ran at the step handler's ×1 default on SIM data
    bt = Cecelia._task_from_fun_name("tracking.bayesian_track_measures")
    sim = Cecelia.resolve_run_params(bt, Dict{String,Any}("valueName" => "default"), _um_img(0.041))
    @test sim["minSearchRadius"] == 0.5 && sim["distThresh"] == 1.0 && sim["lambdaLink"] == 0.5
    @test !haskey(sim, "maxGapMin")   # only the µm ones: any other key stays the step handler's
    twoP = Cecelia.resolve_run_params(bt, Dict{String,Any}("valueName" => "default"), _um_img(0.33))
    @test twoP["minSearchRadius"] == 5
    @test Cecelia.resolve_run_params(bt, Dict{String,Any}("minSearchRadius" => 9), _um_img(0.041))["minSearchRadius"] == 9
    # a step's group: a stored cellpose entry without a diameter, and no models at all
    cm = Cecelia._task_from_fun_name("segment.cellposeMeasure")
    p = Dict{String,Any}("models" => Dict{String,Any}("0" => Dict{String,Any}("model" => "cyto3")))
    @test Cecelia.resolve_run_params(cm, p, _um_img(0.041))["models"]["0"]["cellDiameter"] == 1.0
    @test Cecelia.resolve_run_params(cm, Dict{String,Any}(), _um_img(0.041))["models"]["0"]["cellDiameter"] == 1.0
    # the chain record still leaves them to each image's run
    @test !haskey(Cecelia.resolve_params_unscoped(bt, Dict{String,Any}(); um_scale = nothing), "minSearchRadius")
end

@testset "a chain saved before µm defaults scaled runs its omitted µm values at ×1" begin
    # the whiteboard stored every top-level default (maxSearchRadius 20) and left section params out
    # (distThresh, lambdaLink): scaling only those would pair a ×1 radius with a ×0.1 threshold
    node(fn, params) = Dict{String,Any}("id" => "n1", "fn" => fn, "scope" => "image", "params" => params,
                                        "barrier_policy" => "all", "resource_pool" => "")
    doc(fn, params; stamp = nothing) = begin
        d = Dict{String,Any}("name" => "c", "nodes" => [node(fn, params)], "edges" => [], "startTargets" => ["n1"])
        stamp === nothing || (d["umScaled"] = stamp)
        d
    end
    sim = _um_img(0.041)
    resolved(t) = (n = only(t.nodes); Cecelia.resolve_run_params(Cecelia._task_from_fun_name(n.fn), n.params, sim))
    stored = Dict{String,Any}("valueName" => "default", "maxSearchRadius" => 20,
                              "advanced" => Dict{String,Any}("lambdaLink" => 7))
    for fn in ("tracking.bayesian_tracking", "tracking.bayesian_track_measures")
        legacy = resolved(chain_template_from_raw(doc(fn, stored)))
        @test legacy["maxSearchRadius"] == 20 && legacy["distThresh"] == 10 && legacy["lambdaDist"] == 5
        @test legacy["lambdaLink"] == 7   # a value nested in its section is the user's, not refilled
        new = resolved(chain_template_from_raw(doc(fn, stored; stamp = true)))
        @test new["maxSearchRadius"] == 20 && new["distThresh"] == 1.0 && new["lambdaDist"] == 0.5
        @test new["lambdaLink"] == 7
    end
    # a legacy cellpose entry keeps its ×1 diameter
    seg = Dict{String,Any}("models" => Dict{String,Any}("0" => Dict{String,Any}("model" => "cyto3")))
    @test resolved(chain_template_from_raw(doc("segment.cellpose", seg)))["models"]["0"]["cellDiameter"] == 10
    @test resolved(chain_template_from_raw(doc("segment.cellpose", seg; stamp = true)))["models"]["0"]["cellDiameter"] == 1.0
    # the stamp is written, so a template read back (a saved file, the run cache) is read as written
    t = chain_template_from_raw(doc("tracking.bayesian_tracking", Dict{String,Any}()); um_scaled = true)
    back = chain_template_from_raw(JSON3.read(Cecelia._template_json(t)))
    @test !haskey(only(back.nodes).params, "distThresh")
    @test resolved(back)["distThresh"] == 1.0
    # the stored params themselves are never mutated by the fill
    @test !haskey(stored, "distThresh")
end
