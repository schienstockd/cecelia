# ── A repeatable group's defaults belong to its entries ─────────────────────────────────────────────
# Cellpose's `models`, AF correction's `afCombinations`: a sub-param's default copied to the top level was
# logged as a setting, and the Methods table called it changed from default. Uses `_um_history_project`.

const _GDC = (
    (Cecelia.CellposeSegment(), "segment.cellpose", "models", ("model", "matchAs", "cellDiameter", "normalise")),
    (Cecelia.CoastalSegment(), "segment.coastal", "models", ("matchAs", "seedSize")),
    (Cecelia._task_from_fun_name("cleanupImages.afCorrect"), "cleanupImages.afCorrect", "afCombinations",
     ("targetChannel", "channelRoles", "exclusive")))

function _gdc_row(proj, img, fn, params)
    write(Cecelia.run_log_path(img._dir), JSON3.write([Dict{String,Any}("fun" => fn, "valueName" => "default",
        "status" => "done", "params" => Cecelia._run_log_params(params), "at" => "2026-11-01T10:00:00", "taskId" => "t1")]))
    only(r for r in history_params_table(proj, [img.uid]) if r["task"] == fn)
end

@testset "Methods table — untouched settings of a repeatable group are not changed from default" begin
    proj, imgs = _um_history_project("twoP" => 0.33)
    img = imgs["twoP"]
    for (task, fn, group, subs) in _GDC
        # an entry left as the form adds it
        entry = Cecelia._hp_entry_defaults(Cecelia._history_param_defaults(fn)[group], 0)
        given = Dict{String,Any}("valueName" => "default", group => Dict{String,Any}("0" => entry))
        ran = Cecelia.resolve_run_params(task, given, img)
        @test isdisjoint(keys(ran), subs)
        @test all(k -> haskey(ran[group]["0"], k), subs)
        @test _gdc_row(proj, img, fn, ran)["changedFromDefault"] == ""
        # a run logged with the copies, as every run was before
        copies = Dict{String,Any}(k => entry[k] for k in subs)
        @test _gdc_row(proj, img, fn, merge(ran, copies))["changedFromDefault"] == ""
        # a µm default filled into a chain from before they scaled stays in the entry too
        @test isdisjoint(keys(Cecelia.legacy_um_params(task, given)), subs)
    end
    # an entry's own change is still reported, and a setting from before the group existed
    seg = Cecelia.CellposeSegment()
    ran = Cecelia.resolve_run_params(seg, Dict{String,Any}("models" => Dict{String,Any}("0" => Dict{String,Any}("cellDiameter" => 7.5))), img)
    @test _gdc_row(proj, img, "segment.cellpose", ran)["changedFromDefault"] == "models[0].cellDiameter=7.5"
    @test _gdc_row(proj, img, "segment.cellpose", Dict{String,Any}("cellDiameter" => 7.5))["changedFromDefault"] == "cellDiameter=7.5"
    rm(proj.root; recursive = true)
end

# The other readers of a record made before: a chain saved from such a run, its replay, the Models section.
@testset "a repeatable group's copied defaults are read nowhere as settings" begin
    fn = "segment.cellpose"
    proj, imgs = _um_history_project("a" => 0.33)
    img = imgs["a"]
    entry = Cecelia._hp_entry_defaults(Cecelia._history_param_defaults(fn)["models"], 0)
    ran = Cecelia.resolve_run_params(Cecelia.CellposeSegment(), Dict{String,Any}("valueName" => "default",
        "models" => Dict{String,Any}("0" => merge(entry, Dict{String,Any}("model" => "mine")))), img)
    old = merge(ran, Dict{String,Any}("model" => "cpsam_v2", "cellDiameter" => 10))

    t = ChainTemplate("c", [ChainNode(id = "n", fn = fn, scope = "image", params = old)], ChainEdge[])
    done = Dict(img.uid => Dict("n" => Cecelia.ImageNodeState(Cecelia.NODE_DONE, nothing, nothing, nothing)))
    dir = joinpath(Cecelia._runs_dir(proj), "rid"); mkpath(dir)
    run = Cecelia.ChainRun("rid", "c", proj.uid, [img.uid], t, Cecelia._cache_template!(proj, t), done, time(), "", "",
                           Dict{String,String}(), dir, ReentrantLock(), Dict{String,Base.Event}(), Dict{String,Bool}())
    Cecelia._save_run!(run)
    row = only(r for r in Cecelia._history_rows(proj, [img.uid]) if r.fn == fn)
    @test isdisjoint(keys(row.params), ("model", "cellDiameter"))
    @test row.params["models"]["0"]["model"] == "mine"

    # a replay of itself says nothing changed; a real change is still named
    run.node_params = Dict{String,Any}("n" => old)
    lines = String[]
    Cecelia._log_replay_drift(run, run, l -> push!(lines, l))
    @test isempty(lines)
    other = deepcopy(old); other["models"]["0"]["model"] = "yours"
    now = Cecelia.ChainRun("r2", "c", proj.uid, [img.uid], t, "h", done, time(), "", "", Dict{String,String}(), "",
                           ReentrantLock(), Dict{String,Base.Event}(), Dict{String,Bool}())
    now.node_params = Dict{String,Any}("n" => other)
    Cecelia._log_replay_drift(run, now, l -> push!(lines, l))
    @test length(lines) == 1 && occursin("'models'", only(lines))

    rm(dir; recursive = true)   # the newer record would win over the log entry
    write(Cecelia.run_log_path(img._dir), JSON3.write([Dict{String,Any}("fun" => fn, "valueName" => "default",
        "status" => "done", "params" => Cecelia._run_log_params(old), "at" => "2026-11-01T10:00:00", "taskId" => "t1")]))
    md = methods_report(proj; set_uid = only(proj._sets).uid)["markdown"]
    @test occursin("*mine* was not trained", md)
    @test !occursin("*cpsam_v2*", md)
    rm(proj.root; recursive = true)
end

# Which top-level keys count as copies, from a made-up spec: `size` and `old` are also settings of the task.
@testset "only a repeatable group's own sub-params are taken for copies" begin
    P(key, type = "float"; kw...) = Dict{String,Any}("key" => key, "type" => type, (string(k) => v for (k, v) in kw)...)
    specs = [Dict{String,Any}("params" => Any[
        P("size"), P("renamed"; formerKeys = ["old"]), P("gap"; framesKey = "gapFrames"),
        P("plain", "group"; params = Any[P("inPlain")]),
        P("models", "group"; repeatable = true, params = Any[P("model"), P("size"), P("old"), P("gapFrames")])])]
    copies(ps...) = sort(Cecelia._group_default_copies(specs, Dict{String,Any}(ps...)))
    rest = ("model" => "m", "size" => 1, "old" => 2, "gapFrames" => 3, "inPlain" => 4)
    @test copies("models" => Dict("0" => Dict()), rest...) == ["model"]
    # another group's entries do not make `model` a copy: without `models` it is a setting of its own
    @test isempty(copies("plain" => Dict("inPlain" => 4), rest...))
end
