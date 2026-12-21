# ── A hand-dropped module's run records the code it ran ──────────────────────────────────────────
#
# A hand-dropped module has no version: it is written for one analysis (by the user or by Claude) and
# edited between runs. Its run-log `source` carries the code's hash and the project folder holding a
# copy (`task_source_stamp(fn; bank_in)`, registry.jl); lineage shows it per step, and the methods
# report names it. docs/CUSTOM_MODULES.md → *What a run records*.
# Reuses `_rl_prov_fixture` / `_rl_find` from run_log_provenance.jl (included before this file).

@testset "module_code_hash: same files, same code → same hash; any edit → a new one" begin
    d = mktempdir()
    a = joinpath(d, "m.jl"); b = joinpath(d, "m.json")
    write(a, "x = 1\n"); write(b, "{}")
    h = Cecelia.module_code_hash(["m.jl" => a, "m.json" => b])
    @test occursin(r"^[0-9a-f]{64}$", h)
    @test Cecelia.module_code_hash(["m.jl" => a, "m.json" => b]) == h
    write(a, "x = 2\n")
    @test Cecelia.module_code_hash(["m.jl" => a, "m.json" => b]) != h
    # file names count: the same bytes under another name are different code
    write(a, "x = 1\n")
    @test Cecelia.module_code_hash(["n.jl" => a, "m.json" => b]) != h
end

@testset "a hand-dropped step's run records its code and banks a copy in the project" begin
    cfg = mktempdir()
    cat = joinpath(cfg, "modules", "customX"); mkpath(cat)
    jl = joinpath(cat, "step.jl"); spec = joinpath(cat, "step.json"); py = joinpath(cat, "step_run.py")
    helper = joinpath(cat, "helpers.py")
    pkg = joinpath(cat, "mypkg"); mkpath(pkg); mkpath(joinpath(cat, "__pycache__"))
    pkgf = joinpath(pkg, "x.py")
    write(jl, "# handler v1\n"); write(py, "print('v1')\n"); write(helper, "K = 1\n"); write(pkgf, "Y = 1\n")
    write(joinpath(cat, "__pycache__", "helpers.cpython-311.py"), "")     # not code anyone wrote
    # another module in the same category folder: its runner is its code, not this step's
    write(joinpath(cat, "other.jl"), "# other\n"); other_py = joinpath(cat, "other_run.py"); write(other_py, "O = 1\n")
    nested = joinpath(cat, "sub"); mkpath(nested)                          # a module nested below this one
    write(joinpath(nested, "deep.jl"), "# deep\n"); write(joinpath(nested, "deep_run.py"), "D = 1\n")
    common = joinpath(nested, "common.py"); write(common, "C = 1\n")    # …but this step can import `sub.common`
    mkpath(joinpath(cat, "plugins", "p")); write(joinpath(cat, "plugins", "p", "x_run.py"), "P = 1\n")
    write(spec, JSON3.write(Dict("fun_name" => "x", "label" => "x", "resource_pool" => "cpu",
                                 "scope" => "image", "params" => [])))
    fn = "customX.step$(rand(1000:9999))"
    Cecelia._LOADING_SOURCE[] = (; path = jl, tier = Cecelia.TIER_USER, plugin = nothing)
    try register_task!(fn, _TestCustomTask(); spec = spec) finally Cecelia._LOADING_SOURCE[] = nothing end
    Cecelia._CUSTOM_MODULES_MTIME[jl] = mtime(jl)
    proj = mktempdir()
    try
        named = ["helpers.py" => helper, "mypkg/x.py" => pkgf, "step.jl" => jl, "step.json" => spec, "step_run.py" => py,
                 "sub/common.py" => common]
        @test Cecelia.module_code_files(fn, jl) == named
        s = Cecelia.task_source_stamp(fn; bank_in = proj)
        @test s["tier"] == "hand-dropped" && s["file"] == "step.jl"
        @test s["files"] == first.(named)
        @test s["sha256"] == Cecelia.module_code_hash(named)
        @test !haskey(s, "changedSinceLoad")
        # the copy is in the project, byte for byte, under the hash
        @test s["snapshot"] == joinpath("moduleCode", s["sha256"])
        @test read(joinpath(proj, s["snapshot"], "step_run.py"), String) == "print('v1')\n"
        @test read(joinpath(proj, s["snapshot"], "step.jl"), String) == "# handler v1\n"
        @test read(joinpath(proj, s["snapshot"], "mypkg", "x.py"), String) == "Y = 1\n"
        # the other module's runner changing is not this step's code changing — nor the nested one's
        write(other_py, "O = 2\n"); write(joinpath(nested, "deep_run.py"), "D = 2\n")
        @test Cecelia.task_source_stamp(fn)["sha256"] == s["sha256"]
        @test read(joinpath(proj, s["snapshot"], "sub", "common.py"), String) == "C = 1\n"
        # …but an importable helper in that nested module's folder is this step's code
        write(common, "C = 2\n")
        @test Cecelia.task_source_stamp(fn)["sha256"] != s["sha256"]
        write(common, "C = 1\n")
        # no project named → recorded, nothing banked
        @test !haskey(Cecelia.task_source_stamp(fn), "snapshot")

        # the module is edited after loading: a new hash, a second copy, the first one kept, and the
        # stamp says the Julia half that ran is the loaded one, not this
        write(py, "print('v2')\n"); write(jl, "# handler v2\n")
        Cecelia._CUSTOM_MODULES_MTIME[jl] = mtime(jl) - 10
        s2 = Cecelia.task_source_stamp(fn; bank_in = proj)
        @test s2["sha256"] != s["sha256"]
        @test s2["changedSinceLoad"] == true
        @test read(joinpath(proj, s2["snapshot"], "step_run.py"), String) == "print('v2')\n"
        @test read(joinpath(proj, s["snapshot"], "step_run.py"), String) == "print('v1')\n"
        # a helper the runner imports from its folder is part of the code: editing it alone is new code
        write(helper, "K = 2\n")
        s3 = Cecelia.task_source_stamp(fn; bank_in = proj)
        @test s3["sha256"] != s2["sha256"]
        @test read(joinpath(proj, s3["snapshot"], "helpers.py"), String) == "K = 2\n"
        # …and so is a package below the folder
        write(pkgf, "Y = 2\n")
        s4 = Cecelia.task_source_stamp(fn; bank_in = proj)
        @test s4["sha256"] != s3["sha256"]
        @test read(joinpath(proj, s4["snapshot"], "mypkg", "x.py"), String) == "Y = 2\n"
        # banking the same code again is a no-op
        @test Cecelia.task_source_stamp(fn; bank_in = proj)["snapshot"] == s4["snapshot"]
        @test length(readdir(joinpath(proj, "moduleCode"))) == 4
    finally
        Cecelia._unregister_task!(fn)
        delete!(Cecelia._CUSTOM_MODULES_MTIME, jl)
    end
end

# A symlink the OS refuses (Windows without developer mode) skips the symlink half, not the suite.
_try_symlink(target, link) = try symlink(target, link; dir_target = true); true catch; false end

@testset "a plugin's shared package is hashed whole: extensions, data tables, symlinked folders" begin
    root = joinpath(mktempdir(), "plugins")
    py   = joinpath(root, "p", "python"); pkg = joinpath(py, "helpers"); mkpath(pkg)
    write(joinpath(pkg, "__init__.py"), "K = 1\n")
    ext  = joinpath(pkg, "_fast.cpython-311-x86_64-linux-gnu.so"); write(ext, "ELF v1")
    tbl  = joinpath(pkg, "thresholds.json"); write(tbl, "{\"t\": 1}")
    mkpath(joinpath(pkg, "__pycache__")); write(joinpath(pkg, "__pycache__", "x.cpython-311.pyc"), "bc")
    write(joinpath(pkg, "stale.pyc"), "bc")
    mkpath(joinpath(py, ".git")); write(joinpath(py, ".git", "HEAD"), "ref: main")
    names = first.(Cecelia.plugins_python_files(root))
    @test names == ["@plugins/p/python/helpers/__init__.py",
                    "@plugins/p/python/helpers/_fast.cpython-311-x86_64-linux-gnu.so",
                    "@plugins/p/python/helpers/thresholds.json"]
    h = Cecelia.module_code_hash(Cecelia.plugins_python_files(root))
    write(ext, "ELF v2")                                         # a rebuilt extension, same version
    h2 = Cecelia.module_code_hash(Cecelia.plugins_python_files(root)); @test h2 != h
    write(tbl, "{\"t\": 2}")                                     # a changed lookup table
    @test Cecelia.module_code_hash(Cecelia.plugins_python_files(root)) != h2

    # a package developed in a checkout elsewhere and symlinked in: Python imports through the link
    dev = mktempdir(); write(joinpath(dev, "core.py"), "V = 1\n")
    if _try_symlink(dev, joinpath(py, "devpkg"))
        _try_symlink(dev, joinpath(dev, "loop"))                 # a cycle must end, not recurse forever
        files = Cecelia.plugins_python_files(root)
        @test "@plugins/p/python/devpkg/core.py" in first.(files)
        @test count(n -> endswith(n, "core.py"), first.(files)) == 1
        hs = Cecelia.module_code_hash(files)
        write(joinpath(dev, "core.py"), "V = 2\n")
        @test Cecelia.module_code_hash(Cecelia.plugins_python_files(root)) != hs
    else
        @test_skip "symlinks not permitted here"
    end
end

@testset "a hand-dropped step hashes the plugin packages it can import and its own symlinked folders" begin
    # the module sits in an inner folder that happens to be called `modules`: the plugins its runner
    # imports are still the ones `run_py` puts on PYTHONPATH (`plugins_dir()`), not `<inner>/plugins`
    cfg  = mktempdir()
    cat  = joinpath(cfg, "modules", "lab", "modules", "customY"); mkpath(cat)
    jl   = joinpath(cat, "step.jl"); write(jl, "# h\n")
    write(joinpath(cat, "step_run.py"), "import helpers\n")
    spec = joinpath(cat, "step.json")
    write(spec, JSON3.write(Dict("fun_name" => "x", "label" => "x", "resource_pool" => "cpu",
                                 "scope" => "image", "params" => [])))
    pname = "mcr-plug-$(rand(100000:999999))"                    # a fresh plugin in the hermetic config dir
    proot = joinpath(Cecelia.plugins_dir(), pname)
    @test !ispath(proot)
    hp = joinpath(proot, "python", "helpers"); mkpath(hp)
    @test joinpath(proot, "python") in Cecelia.plugin_python_dirs()   # on the runner's PYTHONPATH
    helper = joinpath(hp, "__init__.py"); write(helper, "K = 1\n")
    # a decoy under the inner `modules/plugins`: not on PYTHONPATH, so it must not stand in for the real one
    mkpath(joinpath(cfg, "modules", "lab", "modules", "plugins", "d", "python"))
    fn = "customY.step$(rand(1000:9999))"
    Cecelia._LOADING_SOURCE[] = (; path = jl, tier = Cecelia.TIER_USER, plugin = nothing)
    try register_task!(fn, _TestCustomTask(); spec = spec) finally Cecelia._LOADING_SOURCE[] = nothing end
    Cecelia._CUSTOM_MODULES_MTIME[jl] = mtime(jl)
    proj = mktempdir()
    try
        s = Cecelia.task_source_stamp(fn; bank_in = proj)
        # the plugin's helper is in the hash, but not in the module's own file list or its banked copy
        @test s["files"] == ["step.jl", "step.json", "step_run.py"]
        @test !isdir(joinpath(proj, s["snapshot"], "@plugins"))
        write(helper, "K = 2\n")                                  # the plugin is reinstalled with a new helper
        s2 = Cecelia.task_source_stamp(fn)
        @test s2["sha256"] != s["sha256"]
        @test !Cecelia._reuse_source_same(s, s2)

        # the module's own package, symlinked from a checkout: its edits are this step's code, and the
        # banked copy holds the code itself, not a link to a file that moves on
        dev = mktempdir(); devf = joinpath(dev, "m.py"); write(devf, "M = 1\n")
        if _try_symlink(dev, joinpath(cat, "mypkg"))
            s3 = Cecelia.task_source_stamp(fn; bank_in = proj)
            @test "mypkg/m.py" in s3["files"]
            banked = joinpath(proj, s3["snapshot"], "mypkg", "m.py")
            @test !islink(banked) && read(banked, String) == "M = 1\n"
            write(devf, "M = 2\n")
            @test Cecelia.task_source_stamp(fn)["sha256"] != s3["sha256"]
            @test read(banked, String) == "M = 1\n"
            # a symlinked FILE is banked as its content too
            lf = joinpath(dev, "single.py"); write(lf, "S = 1\n"); symlink(lf, joinpath(cat, "single.py"))
            s5 = Cecelia.task_source_stamp(fn; bank_in = proj)
            b5 = joinpath(proj, s5["snapshot"], "single.py")
            @test !islink(b5) && read(b5, String) == "S = 1\n"
        else
            @test_skip "symlinks not permitted here"
        end
    finally
        Cecelia._unregister_task!(fn)
        delete!(Cecelia._CUSTOM_MODULES_MTIME, jl)
        rm(proot; recursive = true, force = true)
    end
end

@testset "lineage and the methods report name a step that ran custom code" begin
    src = Dict{String,Any}("tier" => "hand-dropped", "file" => "step.jl", "sha256" => "abcdef1234567890" * "0"^48)
    @test Cecelia.methods_custom_code_phrase([src, src]) == "custom code `step.jl` (sha256 abcdef123456)"
    @test Cecelia.methods_custom_code_phrase([Dict{String,Any}("tier" => "plugin", "plugin" => "p")]) == ""
    @test Cecelia.methods_custom_code_phrase([nothing]) == ""
    @test Cecelia.methods_custom_code_phrase([Dict{String,Any}("tier" => "hand-dropped", "file" => "old.jl")]) ==
          "custom code `old.jl` (code not recorded)"            # a run from before the hash was recorded
    # edited after loading: the hash names the edited file, so the report must not present it as what ran
    @test occursin("may not be what ran",
        Cecelia.methods_custom_code_phrase([merge(src, Dict{String,Any}("changedSinceLoad" => true))]))
    @test !occursin("may not be what ran", Cecelia.methods_custom_code_phrase([src]))

    # MAINT-EXEMPT: run-log plumbing; no data property of the image can change what is recorded
    have_fixture(fixture_path("testpr")) || return @test_skip "testpr fixture missing"
    dir = _rl_prov_fixture()
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir   # in memory only — never set_projects_dir
        img = init_object("testpr", "KDIeEm")
        Cecelia.open_run_log!(img, "customX.step", "", Dict{String,Any}(); task_id = "mcr-c", source = src)
        close_run_log!(img, "mcr-c", "done")
        Cecelia.open_run_log!(img, "importImages.remove", "", Dict{String,Any}(); task_id = "mcr-b")
        close_run_log!(img, "mcr-b", "done")
        steps = Cecelia._run_log_steps(img)
        c = only(s for s in steps if s.fun == "customX.step")
        @test c.code["sha256"] == src["sha256"]
        @test !hasproperty(only(s for s in steps if s.fun == "importImages.remove"), :code)
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
end
