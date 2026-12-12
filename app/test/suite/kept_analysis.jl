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
