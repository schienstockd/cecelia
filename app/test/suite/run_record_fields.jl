# ── Run record fields: the commit, a plugin task's source, and the methods a task cites ────────────
# docs/todo/GALAXY_LESSONS_PLAN.md (L0); app/src/run_log.jl → *What made it*.
# Reuses `_rl_prov_fixture` / `_rl_find` from run_log_provenance.jl (included before this file).

@testset "cecelia_commit reads a dev install's provenance line and stays blank for a release" begin
    sha = "0123456789abcdef0123456789abcdef01234567"
    rel = mktempdir(); write(joinpath(rel, "VERSION"), "0.1.9\n"); write(joinpath(rel, ".cecelia-version"), "0.1.9\n")
    @test Cecelia._read_commit(rel) == ""                              # a release: the tag names the code
    flip = mktempdir(); write(joinpath(flip, "VERSION"), "dev\n")      # a dev-channel apply writes VERSION = dev
    write(joinpath(flip, ".cecelia-version"), "dev @ main $sha\n")
    @test Cecelia._read_commit(flip) == sha
    back = mktempdir(); write(joinpath(back, "VERSION"), "v0.2.0\n")   # dev → stable leaves the old marker
    write(joinpath(back, ".cecelia-version"), "dev @ main $sha\n")
    @test Cecelia._read_commit(back) == ""
    dev = mktempdir(); write(joinpath(dev, ".cecelia-version"), "dev @ feat/x $sha\n")
    @test Cecelia._read_commit(dev) == sha
    odd = mktempdir(); write(joinpath(odd, ".cecelia-version"), "dev @ main unknown\n")   # install.sh's fallback
    @test Cecelia._read_commit(odd) == ""
    @test Cecelia._read_commit(mktempdir()) == ""                      # no marker, no git: nothing, no throw
    # a Revise dev backend reloads code on a `git pull`, so its commit follows HEAD: cached, not for life
    old_c, old_at, old_f = Cecelia._CECELIA_COMMIT[], Cecelia._CECELIA_COMMIT_AT[], Cecelia._COMMIT_FOLLOWS_HEAD[]
    try
        # without Revise (prod, the detached runner) the loaded code never changes: the commit read at start
        # stays, however old the read and even when reuse asks for a fresh one
        Cecelia._COMMIT_FOLLOWS_HEAD[] = false
        Cecelia._CECELIA_COMMIT[] = "loaded"; Cecelia._CECELIA_COMMIT_AT[] = time() - 2 * Cecelia._CECELIA_COMMIT_TTL
        @test Cecelia.cecelia_commit(dev) == "loaded" && Cecelia.cecelia_commit(dev; fresh = true) == "loaded"
        Cecelia._COMMIT_FOLLOWS_HEAD[] = true
        Cecelia._CECELIA_COMMIT[] = "stale"; Cecelia._CECELIA_COMMIT_AT[] = time()
        @test Cecelia.cecelia_commit(dev) == "stale"                   # a fresh read is trusted for a while
        @test Cecelia.cecelia_commit(dev; fresh = true) == sha         # …unless the caller asks for now
        Cecelia._CECELIA_COMMIT[] = "stale"; Cecelia._CECELIA_COMMIT_AT[] = time() - 2 * Cecelia._CECELIA_COMMIT_TTL
        @test Cecelia.cecelia_commit(dev) == sha                       # …and an old read is re-read
    finally
        Cecelia._CECELIA_COMMIT[] = old_c; Cecelia._CECELIA_COMMIT_AT[] = old_at; Cecelia._COMMIT_FOLLOWS_HEAD[] = old_f
    end
    # this checkout: a full SHA (CI and dev both run from a git checkout)
    @test occursin(r"^[0-9a-f]{40}$", Cecelia._read_commit(dirname(pkgdir(Cecelia))))
end

@testset "A run-log entry names the commit and, for a plugin task, the plugin version and ref" begin
    # MAINT-EXEMPT: run-log plumbing; no data property of the image can change what is stamped
    have_fixture(fixture_path("testpr")) || return @test_skip "testpr fixture missing"
    cfg  = mktempdir()
    pdir = joinpath(cfg, "modules", "plugins", "p-cite")
    mkpath(joinpath(pdir, "tracking"))
    write(joinpath(pdir, "plugin.json"), JSON3.write(Dict("name" => "p-cite", "version" => "1.2.3")))
    write(Cecelia.install_record_path(pdir), JSON3.write(Dict("url" => "https://github.com/x/p-cite", "ref" => "v1.2.3")))
    spec = joinpath(pdir, "tracking", "t.json")
    write(spec, JSON3.write(Dict("fun_name" => "x", "label" => "x", "resource_pool" => "cpu",
                                 "scope" => "image", "params" => [])))
    pfn = "plugCite.task$(rand(1000:9999))"; ufn = "userCite.task$(rand(1000:9999))"
    function _as(fn, path, tier, plugin)
        Cecelia._LOADING_SOURCE[] = (; path, tier, plugin)
        try register_task!(fn, _TestCustomTask(); spec = spec) finally Cecelia._LOADING_SOURCE[] = nothing end
    end
    _as(pfn, joinpath(pdir, "tracking", "t.jl"), Cecelia.TIER_PLUGIN, "p-cite")
    _as(ufn, joinpath(cfg, "modules", "tracking", "mine.jl"), Cecelia.TIER_USER, nothing)

    ppath = joinpath(pdir, "tracking", "t.jl")
    write(joinpath(pdir, "tracking", "t_run.py"), "print('v1')\n")
    ps = Cecelia.task_source_stamp(pfn)
    @test ps == Dict{String,Any}("tier" => "plugin", "plugin" => "p-cite", "version" => "1.2.3", "ref" => "v1.2.3",
                                 "sha256" => Cecelia.module_code_hash(Cecelia.module_code_files(pfn, ppath)))
    # a reinstall from a branch keeps version and ref but changes the code: the stamp says so, and reuse
    # (`_reuse_source_same`) no longer matches the earlier run
    write(joinpath(pdir, "tracking", "t_run.py"), "print('v2')\n")
    ps2 = Cecelia.task_source_stamp(pfn)
    @test ps2["version"] == ps["version"] && ps2["sha256"] != ps["sha256"]
    @test !Cecelia._reuse_source_same(ps, ps2) && Cecelia._reuse_source_same(ps2, Cecelia.task_source_stamp(pfn))
    # …and so does one that changes only the plugin's shared `python/` package, which the runner imports
    mkpath(joinpath(pdir, "python", "helpers", "__pycache__"))
    write(joinpath(pdir, "python", "helpers", "__pycache__", "core.cpython-311.py"), "")   # not code anyone wrote
    write(joinpath(pdir, "python", "helpers", "core.py"), "K = 1\n")
    ps3 = Cecelia.task_source_stamp(pfn)
    @test Cecelia.plugins_python_files(dirname(pdir)) == ["@plugins/p-cite/python/helpers/core.py" => joinpath(pdir, "python", "helpers", "core.py")]
    write(joinpath(pdir, "python", "helpers", "core.py"), "K = 2\n")
    ps4 = Cecelia.task_source_stamp(pfn)
    @test ps4["version"] == ps3["version"] && ps4["ref"] == ps3["ref"] && ps4["sha256"] != ps3["sha256"]
    @test !Cecelia._reuse_source_same(ps3, ps4)
    @test Cecelia.plugins_python_files(mktempdir()) == Pair{String,String}[]
    us = Cecelia.task_source_stamp(ufn)
    @test us["tier"] == "hand-dropped" && us["file"] == "mine.jl"   # its code: module_code_record.jl
    @test Cecelia.task_source_stamp("importImages.remove") === nothing    # a built-in: version + commit name it

    dir = _rl_prov_fixture()
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    old_commit = Cecelia._CECELIA_COMMIT[]; old_follows = Cecelia._COMMIT_FOLLOWS_HEAD[]
    sha = "0123456789abcdef0123456789abcdef01234567"
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir   # in memory only — never set_projects_dir
        Cecelia._CECELIA_COMMIT[] = sha; Cecelia._CECELIA_COMMIT_AT[] = time()
        img = init_object("testpr", "KDIeEm")
        # the caller hands the log its `source`, as the scheduler and `run_task_logged!` do
        Cecelia.open_run_log!(img, pfn, "", Dict{String,Any}(); task_id = "cite-p",
                              source = Cecelia.task_source_stamp(pfn))
        Cecelia.open_run_log!(img, "importImages.remove", "", Dict{String,Any}(); task_id = "cite-b",
                              source = Cecelia.task_source_stamp("importImages.remove"))
        ep = _rl_find(img, "cite-p"); eb = _rl_find(img, "cite-b")
        @test ep["ceceliaCommit"] == sha && eb["ceceliaCommit"] == sha
        @test ep["source"]["plugin"] == "p-cite" && ep["source"]["version"] == "1.2.3"
        @test !haskey(eb, "source")
        Cecelia._CECELIA_COMMIT[] = ""; Cecelia._CECELIA_COMMIT_AT[] = time()   # a release: no commit field, not an empty one
        Cecelia.open_run_log!(img, "importImages.remove", "", Dict{String,Any}(); task_id = "cite-r")
        @test !haskey(_rl_find(img, "cite-r"), "ceceliaCommit")
        # under Revise a run opened seconds after a pull runs the pulled code: the stamp (which chain reuse
        # later compares) and an export's provenance name HEAD now, not a commit cached before the pull
        head = Cecelia._read_commit(dirname(pkgdir(Cecelia)))
        Cecelia._COMMIT_FOLLOWS_HEAD[] = true
        Cecelia._CECELIA_COMMIT[] = sha; Cecelia._CECELIA_COMMIT_AT[] = time()
        Cecelia.open_run_log!(img, "importImages.remove", "", Dict{String,Any}(); task_id = "cite-pull")
        @test _rl_find(img, "cite-pull")["ceceliaCommit"] == head != sha
        Cecelia._CECELIA_COMMIT[] = sha; Cecelia._CECELIA_COMMIT_AT[] = time()
        proj = Cecelia.load_project("testpr")   # MAINT-EXEMPT: commit plumbing; no data property changes the stamp
        @test board_export_provenance(proj, [img.uid])["ceceliaCommit"] == head
    finally
        Cecelia._COMMIT_FOLLOWS_HEAD[] = old_follows
        Cecelia._CECELIA_COMMIT[] = old_commit
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        Cecelia._unregister_task!(pfn); Cecelia._unregister_task!(ufn)
    end
end

@testset "task_citations keeps bare DOIs only, and every built-in citation is one" begin
    @test Cecelia.task_citations(Dict{String,Any}("citations" => ["10.1038/s41592-020-01018-x", " 10.7554/eLife.35800 "])) ==
          ["10.1038/s41592-020-01018-x", "10.7554/eLife.35800"]
    @test Cecelia.task_citations(Dict{String,Any}("citations" => ["https://doi.org/10.1/x", "cellpose", 3])) == String[]
    @test Cecelia.task_citations(Dict{String,Any}()) == String[]
    # a method only one setting runs is cited only when the params hold that setting
    cond = Dict{String,Any}("citations" => Any["10.1016/j.celrep.2020.107523",
        Dict{String,Any}("doi" => "10.1038/s41598-019-41695-z", "showIf" => Dict{String,Any}("clusterMethod" => "leiden"))])
    @test Cecelia.task_citations(cond, Dict{String,Any}("clusterMethod" => "leiden")) ==
          ["10.1016/j.celrep.2020.107523", "10.1038/s41598-019-41695-z"]
    @test Cecelia.task_citations(cond, Dict{String,Any}("clusterMethod" => "kmeans")) == ["10.1016/j.celrep.2020.107523"]
    @test Cecelia.task_citations(cond) == ["10.1016/j.celrep.2020.107523"]          # unknown params: not guessed
    # a run whose recorded params omit the setting ran the spec default
    withdflt = merge(cond, Dict{String,Any}("params" => Any[Dict{String,Any}("key" => "clusterMethod", "default" => "leiden")]))
    @test "10.1038/s41598-019-41695-z" in Cecelia.task_citations(withdflt, Dict{String,Any}())
    # the shipped region-clustering spec, as loaded: Leiden only for a Leiden run
    reg = _task_from_fun_name("clustRegions.cluster")
    @test "10.1038/s41598-019-41695-z" in Cecelia.task_citations(reg, Dict{String,Any}("clusterMethod" => "leiden"))
    @test Cecelia.task_citations(reg, Dict{String,Any}("clusterMethod" => "kmeans", "createUmap" => false)) ==
          ["10.1016/j.cell.2018.07.010", "10.1016/j.celrep.2020.107523", "10.2307/1934352"]
    # …and scanpy when it does the clustering or the UMAP, once
    scanpy(m, u) = count(==("10.1186/s13059-017-1382-0"), Cecelia.task_citations(reg, Dict{String,Any}("clusterMethod" => m, "createUmap" => u)))
    @test scanpy("leiden", true) == scanpy("leiden", false) == scanpy("kmeans", true) == 1
    @test scanpy("kmeans", false) == 0
    # Cellpose cites the papers its README asks for, per model of any pass; through the composite too
    v1, v3, v4 = "10.1038/s41592-020-01018-x", "10.1038/s41592-025-02595-5", "10.1038/s41592-026-03283-8"
    # (the measure step cites its own library, so only the Cellpose papers are compared)
    cp(ms...) = intersect(Set([v1, v3, v4]), Cecelia.task_citations(_task_from_fun_name("segment.cellposeMeasure"),
        Dict{String,Any}("models" => Dict{String,Any}(string(i) => Dict{String,Any}("model" => m) for (i, m) in enumerate(ms)))))
    @test cp("cpsam_v2") == cp("cpsam") == cp("my_finetune") == Set([v4])
    @test cp("cyto2") == Set([v1])
    @test cp("cyto3") == Set([v1, v3])
    @test cp("cyto2", "cyto3") == Set([v1, v3])
    # a DINO model cites the Cellpose 4 paper and, as its licence asks, DINOv3
    seg = _task_from_fun_name("segment.cellpose")
    for (m, backend) in ((m, b) for (m, _, b) in Cecelia.BUILTIN_CELLPOSE_MODELS)
        got = Cecelia.task_citations(seg, Dict{String,Any}("models" => Dict{String,Any}("0" => Dict{String,Any}("model" => m))))
        @test ("10.48550/arXiv.2508.10104" in got) == (backend === :dino)
        backend === :dino && @test v4 in got
    end
    seg = _task_from_fun_name("segment.cellpose")
    @test Cecelia.task_citations(seg, Dict{String,Any}()) == [v4]                      # the default model
    @test Cecelia.task_citations(seg, Dict{String,Any}("models" => Dict("0" => Dict("cellDiameter" => 8)))) == [v4]
    # a pass switched off in the order chips did not run (a chain record keeps its stored entry)
    two = Dict{String,Any}("models" => Dict("0" => Dict("model" => "cpsam_v2"), "1" => Dict("model" => "cyto2")))
    @test Cecelia.task_citations(seg, merge(two, Dict{String,Any}("modelsOrder" => ["0"]))) == [v4]
    @test Set(Cecelia.task_citations(seg, two)) == Set([v1, v4])
    @test isempty(Cecelia.task_citations(seg, merge(two, Dict{String,Any}("modelsOrder" => []))))
    # passes that are not a table name no model, so nothing is cited for them
    @test isempty(Cecelia.task_citations(seg, Dict{String,Any}("models" => ["cyto2"])))
    # Farneback flow runs only with a temporal window (`temporalFrames` 1 disables it)
    smooth = _task_from_fun_name("cleanupImages.smooth")
    fb(n) = "10.1007/3-540-45103-X_50" in Cecelia.task_citations(smooth, Dict{String,Any}("temporalStat" => "farneback", "temporalFrames" => n))
    @test fb(3) && !fb(1)
    # every pre-v4 model name the app knows cites the older papers, none the v4 one
    for m in vcat([n for (n, _, b) in Cecelia.BUILTIN_CELLPOSE_MODELS if b === :v3], collect(Cecelia.RETIRED_CELLPOSE_MODELS))
        @test (m, v1 in cp(m), v4 in cp(m)) == (m, true, false)
    end
    # a composite cites its steps: track + measures names btrack
    @test "10.3389/fcomp.2021.734559" in Cecelia.task_citations(_task_from_fun_name("tracking.bayesian_track_measures"))
    @test Cecelia.task_citations(nothing) == String[]
    # a typo in a built-in spec would silently drop its citation from every Methods table
    n = 0
    for (d, _, fs) in walkdir(joinpath(pkgdir(Cecelia), "src", "tasks")), f in fs
        endswith(f, ".json") || continue
        raw = JSON3.read(read(joinpath(d, f), String))
        raw isa AbstractDict || continue                  # a param fragment is an array
        spec = Dict{String,Any}(String(k) => v for (k, v) in raw)
        c = get(spec, "citations", nothing)
        c === nothing && continue
        n += 1
        # every entry parses: a bare DOI, or a conditional one its OWN `showIf` satisfies — entries for
        # different settings of one select (drift: scikit-image vs SimpleITK) never hold together
        for e in c
            # a value that satisfies each condition: the first of a list, a list of the right length for
            # an item-count operator (`{"maxItems": 0}` = nothing picked), else the value itself
            sat(v) = v isa AbstractVector ? first(v) :
                     v isa AbstractDict && (haskey(v, "minItems") || haskey(v, "maxItems")) ?
                         fill(string(get(v, "equals", "x")), Int(get(v, "minItems", 0))) :
                     v isa AbstractDict && haskey(v, "above") ? v["above"] + 1 :
                     v isa AbstractDict && haskey(v, "notIn") ? "none of them" : v
            # a `"group.param"` key is held by one entry of that group
            held(k, v) = (p = split(k, '.'); length(p) == 1 ? k => v :
                          String(p[1]) => Dict{String,Any}("0" => Dict{String,Any}(String(p[2]) => v)))
            when = e isa AbstractDict ? Dict{String,Any}(held(String(k), sat(v)) for (k, v) in e["showIf"]) :
                                        Dict{String,Any}()
            one = merge(spec, Dict{String,Any}("citations" => [e]))
            @test (f, length(Cecelia.task_citations(one, when))) == (f, 1)
        end
    end
    @test n >= 10
end
