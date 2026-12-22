# /api/tasks/definitions with images named: µm defaults served at the images' scale (um_scale.jl), as
# the form fills them — what the MCP get_module_params hands an AI building a chain. The scale for the
# SIM pixel size is the shared golden table's row (app/test/golden/um_scaled_defaults.json).

@testset "API: task definitions scale µm defaults to the named images" begin
    golden = JSON3.read(read(joinpath(pathof(Cecelia) |> dirname, "..", "test", "golden",
                                      "um_scaled_defaults.json"), String))
    sim_px = 0.041
    sim_scale = Float64(only(filter(r -> r.px == sim_px, golden.autoScale)).scale)   # 0.1
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    dirs["projects"] = mktempdir()
    cal(px) = Dict{String,Any}("PhysicalSizeX" => px, "PhysicalSizeY" => px, "PhysicalSizeUnit" => "micrometer")
    defs(q) = (r = api_task_definitions(HTTP.Request("GET", "/api/tasks/definitions?" * q)); (r[1], JSON3.read(r[2])))
    spec(d, cat, fn) = only(filter(s -> String(s.fun_name) == fn, collect(d[Symbol(cat)])))
    function leaf(s, key)   # a param anywhere in the spec (sections / groups)
        found = Ref{Any}(nothing)
        walk(ps) = for p in ps
            String(get(p, :key, "")) == key && found[] === nothing && (found[] = p)
            haskey(p, :params) && walk(p.params)
        end
        walk(s.params); found[]
    end
    try
        proj = create_project!(name = "api-um-defs")
        s    = add_set!(proj; name = "sim")
        sim  = add_image!(s; name = "sim", meta = cal(sim_px))
        twoP = add_image!(add_set!(proj; name = "2p"); name = "2p", meta = cal(0.33))

        st, d = defs("category=tracking&projectUid=$(proj.uid)&imageUids=$(sim.uid)")
        @test st == 200
        bt = spec(d, "tracking", "tracking.bayesian_tracking")
        @test bt.umScale == sim_scale
        @test leaf(bt, "minSearchRadius").default == 0.5     # 5 µm × 0.1
        @test leaf(bt, "maxSpeed").default == 80             # a speed does not shrink with the pixel
        @test leaf(bt, "distThresh").default == 1            # 10 µm × 0.1, at hardMin
        @test leaf(bt, "lambdaLink").default == 0.5
        @test leaf(bt, "accuracy").default == 0.8            # btrack's noise multiplier: never scaled
        @test leaf(bt, "maxGapMin").default == 1             # not a length
        # a composite serves its step's params — scaled once, not twice
        @test leaf(spec(d, "tracking", "tracking.bayesian_track_measures"), "minSearchRadius").default == 0.5

        # a group's default entries: cellpose's diameter 10 µm → 1 µm, in the composite too
        st, d = defs("category=segment&projectUid=$(proj.uid)&setUid=$(s.uid)")
        @test st == 200
        cp = spec(d, "segment", "segment.cellpose")
        @test leaf(cp, "models").default["0"].cellDiameter == 1
        @test leaf(spec(d, "segment", "segment.cellposeMeasure"), "models").default["0"].cellDiameter == 1

        # 2P data, and no images at all: the spec as written; only a named scope stamps `umScale`
        st, d = defs("category=tracking&projectUid=$(proj.uid)&imageUids=$(twoP.uid)")
        @test spec(d, "tracking", "tracking.bayesian_tracking").umScale == 1
        @test leaf(spec(d, "tracking", "tracking.bayesian_tracking"), "minSearchRadius").default == 5
        st, d = defs("category=tracking")
        @test !haskey(spec(d, "tracking", "tracking.bayesian_tracking"), :umScale)
        @test leaf(spec(d, "tracking", "tracking.bayesian_tracking"), "minSearchRadius").default == 5

        @test defs("category=tracking&imageUids=$(sim.uid)")[1] == 400                       # no project
        @test defs("category=tracking&projectUid=$(proj.uid)&imageUids=nope")[1] == 404
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end
