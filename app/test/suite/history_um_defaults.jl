# ── History readers and image-scaled µm defaults (tasks/chain/history_params.jl, from_history.jl) ──
# A run logs its params after `resolve_run_params`, which fills an omitted µm param at the image's
# scale (`um_scale.jl`). The Methods table must read that as the default, and a chain built from the
# history must leave it out so the server scales it again for each image.
# Also: the dialog's per-version label (`_history_detail`) reads what the step is keyed by.

function _um_history_project(pxs::Pair{String,Float64}...)
    proj = create_project!(name = "umhist-$(rand(1000:9999))")
    s = add_set!(proj; name = "s")
    imgs = Dict{String,Any}()
    for (name, px) in pxs
        img = add_image!(s; name)
        merge!(img.meta, Dict{String,Any}("PhysicalSizeX" => px, "PhysicalSizeY" => px, "PhysicalSizeUnit" => "micrometer"))
        save!(img)
        imgs[name] = img
    end
    proj, imgs
end

# one done btrack run on `img`, logged as `run_task` logs it: the resolved params
function _um_log_btrack!(img, extra = Dict{String,Any}())
    p = Cecelia.resolve_run_params(Cecelia.BayesianTracking(),
        merge(Dict{String,Any}("valueName" => "default", "popsToTrack" => Any["/qc/frags"]), extra), img)
    e = Dict{String,Any}("fun" => "tracking.bayesian_tracking", "valueName" => "default", "status" => "done",
                         "params" => Cecelia._run_log_params(p), "at" => "2026-11-01T10:00:00", "taskId" => "t$(rand(1000:9999))")
    write(Cecelia.run_log_path(img._dir), JSON3.write([e]))
    p
end

@testset "History params table — a µm param left at its image-scaled default is not changed" begin
    proj, imgs = _um_history_project("sim" => 0.041, "twoP" => 0.33)
    p = _um_log_btrack!(imgs["sim"])
    @test p["distThresh"] == 1.0 && p["maxSearchRadius"] == 2.0   # the SIM fill (spec 10, 20 at ×0.1)
    row = only(r for r in history_params_table(proj, [imgs["sim"].uid]) if r["task"] == "tracking.bayesian_tracking")
    @test !occursin("distThresh", row["changedFromDefault"])
    @test !occursin("maxSearchRadius", row["changedFromDefault"])
    # a value the user set is still reported
    _um_log_btrack!(imgs["sim"], Dict{String,Any}("distThresh" => 3.0))
    row = only(r for r in history_params_table(proj, [imgs["sim"].uid]) if r["task"] == "tracking.bayesian_tracking")
    @test occursin("distThresh=3", row["changedFromDefault"])
    # the same value on a 2P image is not its default (10): changed
    _um_log_btrack!(imgs["twoP"], Dict{String,Any}("distThresh" => 1.0))
    row = only(r for r in history_params_table(proj, [imgs["twoP"].uid]) if r["task"] == "tracking.bayesian_tracking")
    @test occursin("distThresh=1", row["changedFromDefault"])
    # a group's default entry scales too (coastal's `models[0].seedSize`, spec 4.0)
    d = Cecelia._history_param_defaults("segment.coastal"; um_scale = 0.1)
    @test Cecelia._hp_entry_defaults(d["models"], 0)["seedSize"] ==
          Cecelia.resolve_run_params(Cecelia.CoastalSegment(), Dict{String,Any}("models" =>
              Dict{String,Any}("0" => Dict{String,Any}("model" => "a"))), imgs["sim"])["models"]["0"]["seedSize"]
    rm(proj.root; recursive = true)
end

@testset "Chain from history — µm defaults are left for the server to scale per image" begin
    proj, imgs = _um_history_project("sim" => 0.041, "twoP" => 0.33)
    _um_log_btrack!(imgs["sim"]); _um_log_btrack!(imgs["twoP"])
    r = chain_from_history(proj, [imgs["sim"].uid])
    node = only(n for n in r["template"]["nodes"] if n["fn"] == "tracking.bayesian_tracking")
    @test !haskey(node["params"], "distThresh") && !haskey(node["params"], "maxSearchRadius")
    @test node["params"]["maxLost"] == 3                 # a non-µm param stays as it ran
    # a SIM run and a 2P run that both kept the default are not a conflict
    r = chain_from_history(proj, [imgs["sim"].uid, imgs["twoP"].uid])
    @test !any(c -> c["param"] in ("distThresh", "maxSearchRadius"), r["conflicts"])
    # a value the user set stays in the node
    _um_log_btrack!(imgs["sim"], Dict{String,Any}("distThresh" => 3.0))
    node = only(n for n in chain_from_history(proj, [imgs["sim"].uid])["template"]["nodes"] if n["fn"] == "tracking.bayesian_tracking")
    @test node["params"]["distThresh"] == 3.0
    # a group entry's µm sub-params at the entry's scaled start are left out; a set one stays
    res = Cecelia.resolve_run_params(Cecelia.CoastalSegment(), Dict{String,Any}("models" => Dict{String,Any}(
        "0" => Dict{String,Any}("model" => "a"), "1" => Dict{String,Any}("model" => "a", "seedSize" => 7.0))), imgs["sim"])
    got = Cecelia._history_without_um_defaults("segment.coastal", res, 0.1)["models"]
    @test !haskey(got["0"], "seedSize") && got["0"]["model"] == "a" && got["1"]["seedSize"] == 7.0
    rm(proj.root; recursive = true)
end

@testset "Chain from history — a version's label is what it is keyed by" begin
    leaf(t; multiple = false) = (; type = t, ns = "", writes = false, accepts = String[], former = String[],
                                  columns = String[], yields = "", multiple)
    lv = Dict{String,Cecelia._HistoryLeaf}("valueName" => leaf("valueNameSelection"),
                                           "popsToTrack" => leaf("popSelection"; multiple = true))
    step(p) = Cecelia.HistoryStep("s", "tracking.bayesian_tracking", p, "", String[], "", "")
    # the whole segmentation saved as "NONE" or as [] is one value: one label, one fork answer
    none, empty = step(Dict{String,Any}("valueName" => "T", "popsToTrack" => "NONE")),
                  step(Dict{String,Any}("valueName" => "T", "popsToTrack" => Any[]))
    @test Cecelia._history_inputs(none.params, lv) == Cecelia._history_inputs(empty.params, lv)
    @test Cecelia._history_detail(none, lv) == Cecelia._history_detail(empty, lv) == "T"
    @test Cecelia._history_forks(none, lv) == Cecelia._history_forks(empty, lv)
    # the same pops on two label sets are two labels, as they are two keys
    a = step(Dict{String,Any}("valueName" => "Tcells", "popsToTrack" => Any["/qc/frags"]))
    b = step(Dict{String,Any}("valueName" => "Bcells", "popsToTrack" => Any["/qc/frags"]))
    @test Cecelia._history_detail(a, lv) != Cecelia._history_detail(b, lv)
    @test Cecelia._history_detail(a, lv) == "Tcells, /qc/frags"
end

@testset "History param defaults at an image's µm factor — what a run on that image starts from" begin
    sim = _um_img(0.041)
    d = Cecelia._history_param_defaults("tracking.bayesian_tracking"; um_scale = 0.1)
    ran = Cecelia.resolve_run_params(Cecelia.BayesianTracking(), Dict{String,Any}("valueName" => "default"), sim)
    @test d["distThresh"] == ran["distThresh"] == 1.0 && d["maxSearchRadius"] == ran["maxSearchRadius"] == 2.0
    @test d["maxLost"] == 3                                   # not a length: the spec's own
    # a later position's seed (`entryDefaults`) scales too: coastal's second pass, as the server fills it
    c = Cecelia._history_param_defaults("segment.coastal"; um_scale = 0.1)
    filled = Cecelia.resolve_run_params(Cecelia.CoastalSegment(), Dict{String,Any}("models" => Dict{String,Any}(
        "0" => Dict{String,Any}("model" => "a"), "1" => Dict{String,Any}("model" => "a"))), sim)["models"]
    for pos in (0, 1), k in ("seedSize", "minComponentSize")
        @test Cecelia._hp_entry_defaults(c["models"], pos)[k] == filled[string(pos)][k]
    end
    # the registry's spec is left at ×1
    @test Cecelia._history_param_defaults("tracking.bayesian_tracking")["distThresh"] == 10
    # a group key holding no entries, or nothing usable, passes through
    for v in (nothing, "x")
        p = Dict{String,Any}("models" => v, "x" => 1)
        v === nothing && delete!(p, "models")
        @test Cecelia._history_without_um_defaults("segment.coastal", p, 0.1) == p
    end
end
