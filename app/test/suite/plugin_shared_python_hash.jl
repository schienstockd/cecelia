# RESULT-REVIEW: result-dd3494c1
# ── A plugin step's code hash covers every plugin's shared `python/` (app/src/tasks/task/registry.jl) ──
# `run_py` puts every installed plugin's `python/` on PYTHONPATH (`_custom_modules_pydirs`), so when two
# plugins ship the same top-level package a step of the second imports the FIRST one's. Editing that
# package changes the code the step runs, so its stamp's `sha256` must change and reuse must not match.

@testset "plugin stamp: another plugin's same-named shared package is part of the step's code" begin
    cfg = mktempdir()
    plugins = joinpath(cfg, "modules", "plugins")
    a = joinpath(plugins, "a-plug"); b = joinpath(plugins, "b-plug")
    for p in (a, b)
        mkpath(joinpath(p, "python", "helpers"))
        write(joinpath(p, "plugin.json"), JSON3.write(Dict("name" => basename(p), "version" => "1.0.0")))
    end
    write(joinpath(a, "python", "helpers", "__init__.py"), "V = 'A'\n")
    write(joinpath(b, "python", "helpers", "__init__.py"), "V = 'B'\n")
    mkpath(joinpath(b, "cat"))
    spec = joinpath(b, "cat", "step.json")
    write(spec, JSON3.write(Dict("fun_name" => "x", "label" => "x", "resource_pool" => "cpu",
                                 "scope" => "image", "params" => [])))
    write(joinpath(b, "cat", "step_run.py"), "import helpers\n")
    fn = "bPlug.step$(rand(1000:9999))"
    Cecelia._LOADING_SOURCE[] = (; path = joinpath(b, "cat", "step.jl"), tier = Cecelia.TIER_PLUGIN, plugin = "b-plug")
    try register_task!(fn, _TestCustomTask(); spec = spec) finally Cecelia._LOADING_SOURCE[] = nothing end
    try
        # the folders hashed are the folders on PYTHONPATH, in its order
        @test Cecelia.plugin_python_dirs(Cecelia._plugin_roots_at(plugins)) ==
              [joinpath(a, "python"), joinpath(b, "python")]
        s1 = Cecelia.task_source_stamp(fn)
        write(joinpath(a, "python", "helpers", "__init__.py"), "V = 'A2'\n")   # what `import helpers` loads
        s2 = Cecelia.task_source_stamp(fn)
        @test s2["version"] == s1["version"] && s2["sha256"] != s1["sha256"]
        @test !Cecelia._reuse_source_same(s1, s2)
        # a category folder named like its plugin is not the plugin: the plugin dir is the one in `plugins/`
        @test Cecelia._plugin_dir_of(joinpath(b, "b-plug", "step.jl"), "b-plug") == b
        @test Cecelia._plugin_dir_of(joinpath(b, "cat", "step.jl"), "b-plug") == b
    finally
        Cecelia._unregister_task!(fn)
    end
end
