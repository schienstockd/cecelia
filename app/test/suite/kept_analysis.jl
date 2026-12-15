# ── Kept analyses: a promoted scratch analysis's run folder, and the write check that guards it ──────
# app/src/tasks/kept_analysis.jl; the module itself is written by mcp/cecelia_mcp/promote.py.

struct _TestKeptAnalysis <: CciaTask end

@testset "A kept analysis's run is a project folder: write check, free name, staged run, never replaced" begin
    # MAINT-EXEMPT: folder bookkeeping; no data property of the image changes where a run is written
    have_fixture(fixture_path("testpr")) || return @test_skip "testpr fixture missing"
    dir = mktempdir(); cp(fixture_path("testpr"), joinpath(dir, "testpr"))
    spec_dir = mktempdir()
    spec = joinpath(spec_dir, "k.json")
    write(spec, JSON3.write(Dict("fun_name" => "x", "label" => "x", "resource_pool" => "cpu", "scope" => "set",
        "params" => [Dict("key" => "run", "type" => "text", "namespace" => "analysis", "default" => "run1")])))
    name = "keptTest$(rand(1000:9999))"
    fn = "analysis.$(name)"
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir   # in memory only — never set_projects_dir
        register_task!(fn, _TestKeptAnalysis(); spec = spec)
        img = init_object("testpr", "KDIeEm")
        proj = img_project_dir(img)
        run1 = Dict{String,Any}("run" => "run1")
        @test Cecelia.kept_analysis_dir(proj, fn, "run1") == joinpath(proj, "analyses", name, "run1")

        # a new run name replaces nothing; its folder existing is what makes it taken — on every image
        @test run_replaces(fn, img, run1) === nothing
        @test !haskey(run_write_check(fn, [img], run1), "replaces")
        mkpath(Cecelia.kept_analysis_dir(proj, fn, "run1"))
        @test run_replaces(fn, img, run1)["ns"] == "analysis"
        chk = run_write_check(fn, [img], run1)
        @test chk["output"] == Dict{String,Any}("name" => "run1", "ns" => "analysis", "into" => false, "key" => "run")
        @test haskey(chk["replaces"], img.uid) && chk["free"] == "run1_2"
        # run1's folder has no record: the check says so, so a refusal can call its tables partial
        @test chk["finished"] == false
        write(joinpath(Cecelia.kept_analysis_dir(proj, fn, "run1"), "_run.json"), "{}")
        @test run_write_check(fn, [img], run1)["finished"] == true
        rm(joinpath(Cecelia.kept_analysis_dir(proj, fn, "run1"), "_run.json"))

        # the run: the code writes into the run's own folder, and its files are listed
        script = joinpath(spec_dir, "k_run.py")
        write(script, """
            import os, json
            from cecelia.utils import script_utils
            p = script_utils.script_params()
            os.makedirs(os.path.join(p['outDir'], 'sub'))
            open(os.path.join(p['outDir'], 'sub', 'part.txt'), 'w', encoding='utf-8').write('x')
            if p['params'].get('fail'):
                raise SystemExit(1)
            open(os.path.join(p['outDir'], 'out.json'), 'w', encoding='utf-8').write(
                json.dumps({'n': len(p['imageUids']), 'run': p['run'], 'outDir': p['outDir']}))
            """)
        res = Cecelia.run_kept_analysis(name, script, [img], Dict{String,Any}("run" => "r2"); on_log = _ -> nothing)
        out = Cecelia.kept_analysis_dir(proj, fn, "r2")
        @test res["files"] == ["out.json", joinpath("sub", "part.txt")] && res["outDir"] == out
        # finished: the record is written last, naming the run, its images and its files
        rec = JSON3.read(read(joinpath(out, "_run.json"), String), Dict{String,Any})
        @test (rec["run"], rec["images"], rec["files"]) == ("r2", [img.uid], ["out.json", joinpath("sub", "part.txt")])
        # the folder the code was given is the one that stays: a path it records in its output is true
        @test JSON3.read(read(joinpath(out, "out.json"), String), Dict{String,Any}) ==
              Dict{String,Any}("n" => 1, "run" => "r2", "outDir" => out)
        # never written over: the same run name is refused before anything runs
        logs = String[]
        @test Cecelia.run_kept_analysis(name, script, [img], Dict{String,Any}("run" => "r2"); on_log = l -> push!(logs, l)) === nothing
        @test any(occursin("never replaced", l) for l in logs) && !any(occursin("never finished", l) for l in logs)
        # a folder with no record is a run the backend never saw finish: refused, and said to be partial
        mkpath(Cecelia.kept_analysis_dir(proj, fn, "r4"))
        empty!(logs)
        @test Cecelia.run_kept_analysis(name, script, [img], Dict{String,Any}("run" => "r4"); on_log = l -> push!(logs, l)) === nothing
        @test any(occursin("never finished", l) for l in logs)
        # a failed run leaves no folder (nor what it wrote below it), so a retry is not "replaces"
        @test Cecelia.run_kept_analysis(name, script, [img], Dict{String,Any}("run" => "r3", "fail" => true);
                                on_log = _ -> nothing) === nothing
        @test !ispath(Cecelia.kept_analysis_dir(proj, fn, "r3"))
        @test run_replaces(fn, img, Dict{String,Any}("run" => "r3")) === nothing
        # the project's kept runs, as GET /api/notebooks lists them: finished ones carry their record
        runs = Dict(r["run"] => r for r in Cecelia.kept_analysis_runs(proj) if r["name"] == name)
        @test sort(collect(keys(runs))) == ["r2", "r4", "run1"]
        @test runs["r2"]["finished"] && runs["r2"]["images"] == [img.uid] && runs["r2"]["outDir"] == out
        @test !runs["r4"]["finished"] && !haskey(runs["r4"], "files")
        @test Cecelia.kept_analysis_runs(mktempdir()) == Dict{String,Any}[]
        # the code a run ran: the run log's source stamp on that run's entry, newest first
        @test !haskey(runs["r2"], "sha256")                                  # no run log entry yet
        logged(run, sha, id, status) = begin
            Cecelia.open_run_log!(img, fn, "", Dict{String,Any}("run" => run); task_id = id,
                                  source = Dict("tier" => "hand-dropped", "sha256" => sha))
            status === nothing || Cecelia.close_run_log!(img, id, status)
        end
        logged("r1", "old", "t1", "done")
        logged("r2", "abc", "t2", "done")
        logged("r9", "zzz", "t3", "done")
        # a later attempt at r2 with edited code is refused (never written over): failed, or still running
        logged("r2", "edited", "t4", "failed")
        logged("r2", "edited2", "t5", nothing)
        runs = Dict(r["run"] => r for r in Cecelia.kept_analysis_runs(proj) if r["name"] == name)
        @test runs["r2"]["sha256"] == "abc"
        @test !haskey(runs["r4"], "sha256")                                  # unfinished: no images to read
        @test Cecelia.kept_run_code_hash(img._dir, name, "nope") === nothing
        # one output file, as the Workbench unit reads it: only what the run's record lists
        @test Cecelia.kept_analysis_file(proj, name, "r2", "out.json") == joinpath(out, "out.json")
        @test Cecelia.kept_analysis_file(proj, name, "r2", joinpath("sub", "part.txt")) == joinpath(out, "sub", "part.txt")
        @test Cecelia.kept_analysis_file(proj, name, "r2", "_run.json") === nothing        # not an output
        @test Cecelia.kept_analysis_file(proj, name, "r4", "out.json") === nothing          # never finished
        @test Cecelia.kept_analysis_file(proj, name, "..", "out.json") === nothing
        @test Cecelia.kept_analysis_file(proj, "..", "r2", "out.json") === nothing
        @test Cecelia.kept_analysis_file(proj, name, "r2", joinpath("..", "r2", "out.json")) === nothing
        # a record that lists a path out of its folder (to a file that exists) or a file never written
        # serves neither: listed is not enough, the file must be inside the run folder AND exist
        r6 = Cecelia.kept_analysis_dir(proj, fn, "r6"); mkpath(r6)
        write(joinpath(r6, "_run.json"), JSON3.write(Dict("run" => "r6", "images" => [img.uid],
              "files" => [joinpath("..", "r2", "out.json"), "missing.csv"])))
        @test isfile(normpath(joinpath(r6, "..", "r2", "out.json")))
        @test Cecelia.kept_analysis_file(proj, name, "r6", joinpath("..", "r2", "out.json")) === nothing
        @test Cecelia.kept_analysis_file(proj, name, "r6", "missing.csv") === nothing
        # a link the run's code made to a file outside its folder: listed (walkdir lists links), not served
        rl = Cecelia.kept_analysis_dir(proj, fn, "rlink"); mkpath(rl)
        outside = joinpath(proj, "outside.csv"); write(outside, "x")
        try symlink(outside, joinpath(rl, "leak.csv")) catch; end
        if islink(joinpath(rl, "leak.csv"))
            write(joinpath(rl, "_run.json"), JSON3.write(Dict("run" => "rlink", "images" => [img.uid], "files" => ["leak.csv"])))
            @test Cecelia.kept_analysis_file(proj, name, "rlink", "leak.csv") === nothing
        else
            @test_skip "symlinks need privileges on this OS"
        end
        # each of name and run must be one plain path segment
        for (n, r) in (("", "r2"), (name, ""), (".", "r2"), (name, "."), (joinpath(name, "r2"), "r2"), (name, joinpath("r2", "sub")),
                       (name, joinpath("r2", ".")))   # resolves to r2's own folder: refused by the segment rule alone
            @test Cecelia.kept_analysis_file(proj, n, r, "out.json") === nothing
        end
        # a name belongs to one project: code promoted from another project does not run here
        other = joinpath(spec_dir, "other_run.py")
        write(other, "# Kept analysis\n# project: someOtherProject\n" * read(script, String))
        empty!(logs)
        @test Cecelia.run_kept_analysis(name, other, [img], Dict{String,Any}("run" => "r7"); on_log = l -> push!(logs, l)) === nothing
        @test any(occursin("project someOtherProject's kept analysis", l) for l in logs)
        @test !ispath(Cecelia.kept_analysis_dir(proj, fn, "r7"))
        # its own project's header runs (as does a script with no header, above)
        mine = joinpath(spec_dir, "mine_run.py")
        write(mine, "# project: $(basename(proj))\n" * read(script, String))
        @test Cecelia.run_kept_analysis(name, mine, [img], Dict{String,Any}("run" => "r8"); on_log = _ -> nothing) isa Dict
        @test Cecelia.kept_analysis_owner(mine) == basename(proj) && Cecelia.kept_analysis_owner(script) == ""
        # the header window is promote.py's `module_owner`: the first 8 lines (`splitlines()[:8]`), so the
        # two sides agree on who owns a script — line 8 counts, line 9 does not
        hdr(n) = (f = joinpath(spec_dir, "hdr$(n).py"); write(f, "#\n"^(n - 1) * "# project: pA\n"); f)
        @test Cecelia.kept_analysis_owner(hdr(8)) == "pA"
        @test Cecelia.kept_analysis_owner(hdr(9)) == ""
        # a run name that is not a plain name never reaches the disk
        @test Cecelia.run_kept_analysis(name, script, [img], Dict{String,Any}("run" => "../x"); on_log = _ -> nothing) === nothing
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        Cecelia._unregister_task!(fn)
    end
end

@testset "Scratch files a canvas may show: inside scratch/ once links are resolved, figures and tables only" begin
    # MAINT-EXEMPT: path fencing on a temp folder; no image data is read
    proj = mktempdir()
    s1 = joinpath(proj, "scratch", "20261214-1200-ab12"); mkpath(s1)
    s2 = joinpath(proj, "scratch", "20261213-0900-cd34"); mkpath(s2)
    write(joinpath(s1, "hist.png"), "png"); write(joinpath(s2, "counts.csv"), "a,b\n1,2\n")
    write(joinpath(s1, "notes.json"), "{}"); write(joinpath(s1, "hist.plot.json"), "{}")
    secret = joinpath(proj, "ccid.csv"); write(secret, "x")   # a project file outside scratch/

    @test Cecelia.scratch_file(proj, "20261214-1200-ab12/hist.png") == realpath(joinpath(s1, "hist.png"))
    @test Cecelia.scratch_file(proj, joinpath(s1, "hist.png")) == realpath(joinpath(s1, "hist.png"))  # as run_scratch replies
    @test Cecelia.scratch_relpath(proj, joinpath(s2, "counts.csv")) == "20261213-0900-cd34/counts.csv"  # another session's
    @test Cecelia.scratch_file(proj, "20261214-1200-ab12/missing.png") === nothing
    @test Cecelia.scratch_file(proj, "20261214-1200-ab12/notes.json") === nothing   # not a figure or table
    @test Cecelia.scratch_file(proj, "20261214-1200-ab12/hist.plot.json") == realpath(joinpath(s1, "hist.plot.json"))  # a plot spec
    @test Cecelia.scratch_file(proj, "../ccid.csv") === nothing
    @test Cecelia.scratch_file(proj, secret) === nothing
    @test Cecelia.scratch_file(proj, "") === nothing
    @test Cecelia.scratch_file(mktempdir(), "x.png") === nothing                  # no scratch/ at all
    # pinned to its content: that version only, so a figure redrawn under its name is refused, however
    # soon after (no mtime clock to outrun)
    h = joinpath(s1, "hist.png"); w = Cecelia._file_sha256(h)
    @test Cecelia.scratch_file(proj, "20261214-1200-ab12/hist.png"; sha256 = w) == realpath(h)
    write(h, "png2")                                                   # redrawn
    @test Cecelia.scratch_file(proj, "20261214-1200-ab12/hist.png"; sha256 = w) === nothing
    @test Cecelia.scratch_file(proj, "20261214-1200-ab12/hist.png") == realpath(h)
    # a link the agent's code made, pointing out of scratch/: refused, though it sits inside lexically
    link = joinpath(s1, "out.csv")
    try symlink(secret, link) catch; end
    if islink(link)
        @test Cecelia.path_inside(joinpath(proj, "scratch"), link)                  # lexical: inside
        @test !Cecelia.path_inside(joinpath(proj, "scratch"), link; resolve = true)
        @test Cecelia.scratch_file(proj, "20261214-1200-ab12/out.csv") === nothing
    else
        @test_skip "symlinks need privileges on this OS"
    end
    # resolve leaves a path that does not exist yet lexical, as before
    @test Cecelia.path_inside(proj, joinpath(proj, "not", "yet"); resolve = true)
    # …also when the root is reached through a link (macOS temp dirs: /var → /private/var)
    real = mktempdir(); via = joinpath(mktempdir(), "via")
    try symlink(real, via) catch end
    if islink(via)
        @test Cecelia.path_inside(via, joinpath(via, "not", "yet"); resolve = true)
        @test !Cecelia.path_inside(via, joinpath(via, "..", "elsewhere"); resolve = true)
    else
        @test_skip "symlinks need privileges on this OS"
    end
end

@testset "A scratch layer the viewer may read: checked session, image and name, inside scratch/" begin
    # MAINT-EXEMPT: path fencing on a temp folder; no image data is read
    proj = mktempdir()
    sess, iu = "20261215-0930-ef56", "GD6gTu"
    good = joinpath(proj, "scratch", sess, "layers", iu, "labels", "blobs.ome.zarr"); mkpath(good)
    @test Cecelia.scratch_layer_store(proj, sess, iu, "labels", "blobs") == (realpath(good), nothing)
    # every part joined onto the path is checked before the disk is touched
    @test first(Cecelia.scratch_layer_store(proj, "..", iu, "labels", "blobs")) === nothing
    @test first(Cecelia.scratch_layer_store(proj, "$sess/../$sess", iu, "labels", "blobs")) === nothing
    @test first(Cecelia.scratch_layer_store(proj, sess, "../x", "labels", "blobs")) === nothing
    @test first(Cecelia.scratch_layer_store(proj, sess, iu, "image", "blobs")) === nothing   # another kind's store
    @test first(Cecelia.scratch_layer_store(proj, sess, iu, "volume", "blobs")) === nothing  # not a layer kind
    # an image layer (S4) sits beside a labels layer of the same name, in its own kind folder
    img_layer = joinpath(proj, "scratch", sess, "layers", iu, "image", "blobs.ome.zarr"); mkpath(img_layer)
    @test Cecelia.scratch_layer_store(proj, sess, iu, "image", "blobs") == (realpath(img_layer), nothing)
    @test Cecelia.scratch_layer_store(proj, sess, iu, "labels", "blobs") == (realpath(good), nothing)
    @test first(Cecelia.scratch_layer_store(proj, sess, iu, "labels", "../../x")) === nothing
    @test first(Cecelia.scratch_layer_store(proj, sess, iu, "labels", "..")) === nothing
    @test first(Cecelia.scratch_layer_store(proj, sess, iu, "labels", "missing")) === nothing
    @test first(Cecelia.scratch_layer_store(proj, sess, "Other1", "labels", "blobs")) === nothing  # another image's
    # a link the agent's code made, pointing a store out of scratch/: refused
    outside = joinpath(proj, "1", iu, "labels", "cells.zarr"); mkpath(outside)
    link = joinpath(dirname(good), "linked.ome.zarr")
    try symlink(outside, link) catch; end
    if islink(link)
        @test isdir(link)
        @test last(Cecelia.scratch_layer_store(proj, sess, iu, "labels", "linked")) == "scratch layer outside scratch/"
    else
        @test_skip "symlinks need privileges on this OS"
    end
end
