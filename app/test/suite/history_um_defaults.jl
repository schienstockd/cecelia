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
    @test p["distThresh"] == 1.0 && p["minSearchRadius"] == 0.5   # the SIM fill (spec 10, 5 at ×0.1)
    row = only(r for r in history_params_table(proj, [imgs["sim"].uid]) if r["task"] == "tracking.bayesian_tracking")
    @test !occursin("distThresh", row["changedFromDefault"])
    @test !occursin("minSearchRadius", row["changedFromDefault"])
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
    @test !haskey(node["params"], "distThresh") && !haskey(node["params"], "minSearchRadius")
    @test node["params"]["maxGapMin"] == 1                # a non-µm param stays as it ran
    # a SIM run and a 2P run that both kept the default are not a conflict
    r = chain_from_history(proj, [imgs["sim"].uid, imgs["twoP"].uid])
    @test !any(c -> c["param"] in ("distThresh", "minSearchRadius"), r["conflicts"])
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

@testset "History of runs saved in frames — the old radius default scales, and is not a change" begin
    proj, imgs = _um_history_project("sim" => 0.041, "twoP" => 0.33)
    old = Dict{String,Any}("maxLost" => 3, "minTimepoints" => 5, "timeThresh" => 5, "maxSearchRadius" => Cecelia.OLD_DEFAULT)
    @test _um_log_btrack!(imgs["sim"], old)["maxSearchRadius"] == 2.0
    @test _um_log_btrack!(imgs["twoP"], old)["maxSearchRadius"] == 20
    rows = history_params_table(proj, [imgs["sim"].uid])
    row = only(r for r in rows if r["task"] == "tracking.bayesian_tracking")
    @test !any(k -> occursin(k, row["changedFromDefault"]), ("maxSearchRadius", "maxLost", "minTimepoints", "timeThresh"))
    r = chain_from_history(proj, [imgs["sim"].uid, imgs["twoP"].uid])
    node = only(n for n in r["template"]["nodes"] if n["fn"] == "tracking.bayesian_tracking")
    @test node["params"]["maxSearchRadius"] == Cecelia.OLD_DEFAULT && node["params"]["maxLost"] == 3
    @test !any(c -> c["param"] == "maxSearchRadius", r["conflicts"])
    _um_log_btrack!(imgs["sim"], merge(old, Dict{String,Any}("maxSearchRadius" => 4.0)))
    node = only(n for n in chain_from_history(proj, [imgs["sim"].uid])["template"]["nodes"] if n["fn"] == "tracking.bayesian_tracking")
    @test node["params"]["maxSearchRadius"] == 4.0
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
    @test d["distThresh"] == ran["distThresh"] == 1.0 && d["minSearchRadius"] == ran["minSearchRadius"] == 0.5
    @test d["maxGapMin"] == 1                                 # not a length: the spec's own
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

# A coastal run whose passes ran out of order (`modelsOrder = ["1","0"]`): the server filled each pass
# by its stored key — "1" from the second-pass seed (spec `entryDefaults[1]`: seedSize 2.65,
# minComponentSize 1.1) — and the log holds them renumbered into run order, with the stored keys in
# `groupKeys`. The user set nothing, so the Methods table reports no group param as changed; one they
# did set still is.
@testset "History params table — a reordered group pass is read against its stored key's start" begin
    proj, imgs = _um_history_project("sim" => 0.041)
    img = imgs["sim"]
    function log_coastal!(order, extra0 = Dict{String,Any}(), extra1 = Dict{String,Any}())
        p = Cecelia.resolve_run_params(Cecelia.CoastalSegment(), Dict{String,Any}("valueName" => "default",
            "modelsOrder" => order, "models" => Dict{String,Any}(
                "0" => merge(Dict{String,Any}("model" => "a"), extra0),
                "1" => merge(Dict{String,Any}("model" => "a"), extra1))), img)
        rm(Cecelia.run_log_path(img._dir); force = true)
        Cecelia.append_run_log!(img, "segment.coastal", "default", "done", p; at = "2026-11-01T10:00:00")
        only(r for r in history_params_table(proj, [img.uid]) if r["task"] == "segment.coastal")["changedFromDefault"]
    end
    for order in (["1", "0"], ["1"], ["0", "1"])
        @test !occursin(r"models\[\d\]\.(seedSize|minComponentSize|affinityThreshold)", log_coastal!(order))
    end
    # the second pass with a seedSize the user set, run first: reported under its run position
    @test occursin("models[0].seedSize=7", log_coastal!(["1", "0"], Dict{String,Any}(), Dict{String,Any}("seedSize" => 7.0)))
    # a first pass tuned like the second pass's seed, run second: still read as the first pass
    changed = log_coastal!(["1", "0"], Dict{String,Any}("affinityThreshold" => 0.8))
    @test occursin("models[1].affinityThreshold=0.8", changed)
    @test !occursin(r"models\[\d\]\.(seedSize|minComponentSize)", changed)
    # the log keeps which stored key each logged entry is; an unmoved group logs no note
    e = only(Cecelia.read_run_log(img))
    @test Cecelia.run_log_row(e).group_keys == Dict("models" => ["1", "0"])
    @test !haskey(e["params"], Cecelia.GROUP_KEYS_PARAM)
    log_coastal!(["0", "1"])
    @test !haskey(only(Cecelia.read_run_log(img)), "groupKeys")
    # a run logged before the note existed is read by position, as it always was
    log_coastal!(["1", "0"])
    e = Dict{String,Any}(string(k) => v for (k, v) in only(Cecelia.read_run_log(img)))
    delete!(e, "groupKeys")
    write(Cecelia.run_log_path(img._dir), JSON3.write([e]))
    @test isempty(Cecelia.run_log_row(e).group_keys)
    rm(proj.root; recursive = true)
end

# The note is made where the order is resolved, and survives resolving the result again (a chain's
# recorded node params, the reuse check and the preflight all resolve params that were resolved once).
@testset "group order — the stored keys of a moved group are noted, and kept on a second resolve" begin
    task = Cecelia._fun_name_map()["segment.coastal"]
    three = Dict{String,Any}("models" => Dict{String,Any}(
        "0" => Dict{String,Any}("model" => "a"), "1" => Dict{String,Any}("model" => "b"),
        "2" => Dict{String,Any}("model" => "c")))
    got = Cecelia._apply_group_order(task, merge(copy(three), Dict{String,Any}("modelsOrder" => ["2", "0"])))
    @test got[Cecelia.GROUP_KEYS_PARAM] == Dict("models" => ["2", "0"])
    @test Cecelia._apply_group_order(task, copy(got))[Cecelia.GROUP_KEYS_PARAM] == Dict("models" => ["2", "0"])
    # in order, or a prefix of it: keys unchanged, no note — and a new order replaces an old note
    @test !haskey(Cecelia._apply_group_order(task, merge(copy(three), Dict{String,Any}("modelsOrder" => ["0", "1"]))),
                  Cecelia.GROUP_KEYS_PARAM)
    @test !haskey(Cecelia._apply_group_order(task, merge(copy(got), Dict{String,Any}("modelsOrder" => ["0", "1"]))),
                  Cecelia.GROUP_KEYS_PARAM)
    @test !haskey(Cecelia._apply_group_order(task, copy(three)), Cecelia.GROUP_KEYS_PARAM)
    # what the run logs: the note as its own field, never among the params
    p = Cecelia.resolve_params_unscoped(task, merge(copy(three), Dict{String,Any}("modelsOrder" => ["1", "0"])))
    @test p[Cecelia.GROUP_KEYS_PARAM] == Dict("models" => ["1", "0"])
    @test !haskey(Cecelia._run_log_params(p), Cecelia.GROUP_KEYS_PARAM)
end

# A chain run's recorded `node_params` (`resolve_params_unscoped`, no image yet) keep the note inline;
# the chain-run Methods row reads each pass against its stored key's start too, through JSON as run.json
# stores it. Untouched passes run out of order read as defaults; a pass the user tuned still shows.
@testset "chain-run Methods row — a reordered pass is read against its stored key's start" begin
    task = Cecelia.CoastalSegment()
    row(models) = begin
        np = Cecelia.resolve_params_unscoped(task, Dict{String,Any}("valueName" => "default",
            "modelsOrder" => ["1", "0"], "models" => models); um_scale = nothing)
        np = JSON3.read(JSON3.write(np), Dict{String,Any})
        Cecelia._mr_node_params((; node_params = Dict("x" => np)), (; id = "x", fn = "segment.coastal"))
    end
    seeds = r"models\[\d\]\.(affinityThreshold|mergeAffinityThreshold|seedBlurSigma)"
    @test !occursin(seeds, row(Dict{String,Any}("0" => Dict{String,Any}("model" => "a"),
                                                "1" => Dict{String,Any}("model" => "a"))))
    tuned = row(Dict{String,Any}("0" => Dict{String,Any}("model" => "a"),
                                 "1" => Dict{String,Any}("model" => "a", "affinityThreshold" => 0.5)))
    @test occursin("models[0].affinityThreshold=0.5", tuned)
    @test !occursin(r"models\[1\]\.(affinityThreshold|mergeAffinityThreshold|seedBlurSigma)", tuned)
    @test !occursin("models[0].mergeAffinityThreshold", tuned) && !occursin("_groupKeys", tuned)
end

# A chain node's recorded `node_params` hold a µm key only when the node pinned it (`um_scale = nothing`
# leaves an omitted one out), and each image ran that pin against ITS scaled default — so the chain-run
# Methods row compares at the run's image scales, as `history_params_table` does per image.
@testset "chain-run Methods row — a pinned µm value is read against the run's image scales" begin
    proj, imgs = _um_history_project("sim" => 0.041, "twoP" => 0.33)
    task = Cecelia.BayesianTracking()
    np(extra) = JSON3.read(JSON3.write(Cecelia.resolve_params_unscoped(task,
        merge(Dict{String,Any}("valueName" => "default", "popsToTrack" => Any["/qc/frags"]), extra);
        um_scale = nothing)), Dict{String,Any})
    tpl = ChainTemplate("um-chain", [ChainNode(id = "trk", fn = "tracking.bayesian_tracking", scope = "image",
                                               params = Dict{String,Any}())], ChainEdge[])
    report(uids, extra) = begin
        run = Cecelia.ChainRun("rid", tpl.name, proj.uid, uids, tpl, "hash",
                               Dict{String,Dict{String,Cecelia.ImageNodeState}}(), time(), "", "",
                               joinpath(Cecelia._runs_dir(proj), "rid"), ReentrantLock(),
                               Dict{String,Channel{Nothing}}(), Dict{String,Channel{Nothing}}())
        run.node_params = Dict{String,Any}("trk" => np(extra))
        only(l for l in Cecelia._mr_chain(proj, run, Dict(), Dict(), String[]) if occursin("`tracking.bayesian_tracking`", l))
    end
    sim = Cecelia.um_auto_scale(imgs["sim"])
    @test sim != 1 && Cecelia.um_auto_scale(imgs["twoP"]) == 1
    # 10 is the ×1 default, but SIM images ran 10 against their scaled default (1): changed
    @test occursin("distThresh=10", report([imgs["sim"].uid], Dict{String,Any}("distThresh" => 10.0)))
    # the reverse: 1 on a 2P chain is not its default (10)
    @test occursin("distThresh=1", report([imgs["twoP"].uid], Dict{String,Any}("distThresh" => 1.0)))
    # pinned at the SIM default on SIM images: not changed; on a mixed run it differs for the 2P image
    @test !occursin("distThresh", report([imgs["sim"].uid], Dict{String,Any}("distThresh" => 1.0)))
    @test occursin("distThresh=1", report([imgs["sim"].uid, imgs["twoP"].uid], Dict{String,Any}("distThresh" => 1.0)))
    # an omitted µm param is not in node_params at all, so it is never reported
    @test !occursin(r"distThresh|minSearchRadius", report([imgs["sim"].uid, imgs["twoP"].uid], Dict{String,Any}()))
    # the RO-Crate's per-image description compares at that one image's scale
    @test Cecelia._mr_node_params((; node_params = Dict("x" => np(Dict{String,Any}("distThresh" => 10.0)))),
                                  (; id = "x", fn = "tracking.bayesian_tracking"); um_scales = (sim,)) |>
          s -> occursin("distThresh=10", s)
    rm(proj.root; recursive = true)
end
