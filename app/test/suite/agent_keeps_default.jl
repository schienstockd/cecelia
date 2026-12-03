# ── A run Claude starts never changes what the user's images open on ──────────────────────────────
#
# The scheduler hands every task `_via` beside `_by` (jobs.jl). A measure run whose `_via` is an AI
# (`run_by_ai`) adds its label set without making it the active one; the user's own measure still
# does. The GUI-mode write check (`run_write_check`) says whether a write into a label set touches
# only a set an AI made (`aiMade`, `output_made_by_ai`). docs/todo/AGENT_GUI_RUNS_PLAN.md.
# Uses `_label_import_project` (label_import.jl).

@testset "run_by_ai reads the scheduler's _via" begin
    @test Cecelia.run_by_ai(Dict{String,Any}("_via" => "claude"))
    @test Cecelia.run_by_ai(Dict{String,Any}("_via" => "kiwi"))
    @test !Cecelia.run_by_ai(Dict{String,Any}("_via" => "app"))
    @test !Cecelia.run_by_ai(Dict{String,Any}())             # a REPL call or a chain node with no caller
    # the scheduler fills `_via` from the asker's caller stamp, beside `_by`
    p = Cecelia._scheduler_params(Dict{String,Any}("x" => 1), "t1", "prof", Dict{String,Any}("via" => "claude"))
    @test p["_via"] == "claude" && p["_by"] == "prof" && p["_task_id"] == "t1" && p["x"] == 1
    @test Cecelia.run_by_ai(p)
    @test Cecelia._scheduler_params(Dict{String,Any}(), "t2", "", Dict{String,Any}())["_via"] == ""
end

@testset "label_props_active_name: the set gating opens a table on" begin
    @test label_props_active_name(Dict{String,Any}("zz" => "a", "aa" => "b", "_active" => "zz")) == "zz"
    d = Dict{String,Any}("aa" => "a", "bb" => "b", "_active" => "gone")                  # stale pointer
    @test label_props_active_name(d) == first(versioned_keys(d))
    @test label_props_active_name(Dict{String,Any}()) == ""
end

@testset "a measure run Claude starts adds its set beside the user's, never as the active one" begin
    mktempdir() do dir
        img, paths = _label_import_project(dir)
        imp(out; extra...) = Cecelia._run_task(Cecelia._task_from_fun_name("segment.importLabelsMeasure"), img,
            Dict{String,Any}("labelsPath" => paths.basePath, "outputValueName" => out,
                             (String(k) => v for (k, v) in extra)...);
            on_log = _ -> nothing)
        active() = get(read_ccid_raw(state_file(img))["label_props"], VERSIONED_ACTIVE_KEY, nothing)

        @test imp("mine") !== nothing
        @test active() == "mine"                                     # the user's run moves it

        @test imp("claudes"; _via = "claude") !== nothing
        lp = read_ccid_raw(state_file(img))["label_props"]
        @test haskey(lp, "claudes")                                  # Claude's set is there…
        @test active() == "mine"                                     # …and the images still open on the user's

        @test imp("mine2") !== nothing
        @test active() == "mine2"                                    # the user's own runs are unchanged

        # a table with no `_active` opens on the loaded image's first set (gating's `_active_vn`): Claude's
        # run pins that one, whatever the key order in the file
        raw = Dict{String,Any}(String(k) => v for (k, v) in read_ccid_raw(state_file(img)))
        mine = raw["label_props"]["mine"]
        write(state_file(img), """{"uID": "impLab", "filepath": {"default": "ccidImage.ome.zarr", "_active": "default"},
            "label_props": {"zzz": "$(mine)", "nuc": "$(mine)", "mine": "$(mine)"}}""")
        # what gating opened on before the run: the field as the image loader builds it (`_load_spaths`)
        opened = label_props_active_name(
            Cecelia._load_spaths(Cecelia.read_state_json(state_file(img); as = Dict{String,Any}), "label_props"))
        @test opened in ("zzz", "nuc", "mine")
        @test imp("claudes2"; _via = "claude") !== nothing
        @test active() == opened
    end
end

@testset "the write check knows a label set Claude made" begin
    mktempdir() do dir
        img, _ = _label_import_project(dir)
        claude = Dict{String,Any}("via" => "claude", "model" => "m", "session" => "s")
        seg(out, caller) = begin
            tid = "akd-$(out)-$(rand(1000:9999))"
            Cecelia.open_run_log!(img, "segment.cellpose", "default",
                                  Dict{String,Any}("valueName" => "default", "outputValueName" => out);
                                  task_id = tid, by = "p", caller)
            close_run_log!(img, tid, "done")
        end
        seg("cl", claude)
        seg("usr", Dict{String,Any}("via" => "app"))
        @test Cecelia.output_made_by_ai(img, "cl", "labels")
        @test !Cecelia.output_made_by_ai(img, "usr", "labels")
        @test !Cecelia.output_made_by_ai(img, "nolog", "labels")    # no record = the user's

        track(vn) = run_write_check("tracking.bayesian_tracking", [img], Dict{String,Any}("valueName" => vn))
        @test get(track("cl"), "aiMade", false) == true
        @test !haskey(track("usr"), "aiMade")
        # the user re-segments Claude's name: the newest maker is the user's, so it is theirs now
        seg("cl", Dict{String,Any}("via" => "app"))
        @test !haskey(track("cl"), "aiMade")
    end
end

@testset "set_active_label_set!: the user accepts Claude's set as the default" begin
    mktempdir() do dir
        img, paths = _label_import_project(dir)
        imp(out; extra...) = Cecelia._run_task(Cecelia._task_from_fun_name("segment.importLabelsMeasure"), img,
            Dict{String,Any}("labelsPath" => paths.basePath, "outputValueName" => out,
                             (String(k) => v for (k, v) in extra)...);
            on_log = _ -> nothing)
        @test imp("mine") !== nothing
        @test imp("claudes"; _via = "claude") !== nothing
        @test label_props_active_name(Cecelia.loaded_label_props(img)) == "mine"
        img.label_props = Cecelia.loaded_label_props(img)            # what the loader would hand the route
        @test set_active_label_set!(img, "claudes") == "claudes"
        # on disk, and as the loader and both readers of "the active set" see it
        @test read_ccid_raw(state_file(img))["label_props"][VERSIONED_ACTIVE_KEY] == "claudes"
        reloaded = Cecelia.loaded_label_props(img)
        @test label_props_active_name(reloaded) == "claudes"
        @test versioned_active(reloaded) == "claudes"
        @test haskey(reloaded, "mine")                                # nothing else moved
        @test img.label_props[VERSIONED_ACTIVE_KEY] == "claudes"      # the caller's object follows
        # only a set with a measurement table can be the default
        @test_throws ErrorException set_active_label_set!(img, "nope")
        @test_throws ErrorException set_active_label_set!(img, "claudes__tracks")
        @test read_ccid_raw(state_file(img))["label_props"][VERSIONED_ACTIVE_KEY] == "claudes"
    end
end

@testset "set_active_label_set!: a companion table is never the default" begin
    mktempdir() do dir
        img, paths = _label_import_project(dir)
        @test Cecelia._run_task(Cecelia._task_from_fun_name("segment.importLabelsMeasure"), img,
            Dict{String,Any}("labelsPath" => paths.basePath, "outputValueName" => "mine"); on_log = _ -> nothing) !== nothing
        # a `__tracks` table registered beside the set (what tracking writes): present, but reserved
        commit_state!(img) do raw
            raw["label_props"] = Dict{String,Any}(String(k) => v for (k, v) in raw["label_props"])
            raw["label_props"]["mine__tracks"] = "mine__tracks.h5ad"
        end
        img.label_props = Cecelia.loaded_label_props(img)
        @test haskey(img.label_props, "mine__tracks")
        @test_throws ErrorException set_active_label_set!(img, "mine__tracks")
        @test read_ccid_raw(state_file(img))["label_props"][VERSIONED_ACTIVE_KEY] == "mine"
    end
end
