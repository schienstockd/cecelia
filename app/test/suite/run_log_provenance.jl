# ── Run log: what a run READ, what it REPLACED, and an archive instead of a silent cap ─────────────
# docs/todo/CECELIA_STRUCTURE_PLAN.md → Record. The run log named the params and outcome but not which
# input version a run read (unless pinned), nor that it overwrote an earlier output — re-runs overwrite
# by design, so the record is the only place that says so. And past RUN_LOG_CAP entries the oldest were
# dropped without a trace. See app/src/run_log.jl → *What it read* / *Archive*.

# A fresh copy of the testpr fixture (image KDIeEm: version `default`, label set `B`), with `default`
# made versioned (v1, v2 — latest v2) and a `smoothed` version for a re-smooth to replace.
function _rl_prov_fixture()
    dir = mktempdir(); cp(fixture_path("testpr"), joinpath(dir, "testpr"))
    ccid = joinpath(dir, "testpr", "1", "KDIeEm", "ccid.json")
    raw = JSON3.read(read(ccid, String), Dict{String,Any})
    raw["filepath"]["default"]  = Dict{String,Any}("v1" => "old.ome.zarr", "v2" => "ccidImage.ome.zarr",
                                                   "_latest" => "v2")
    raw["filepath"]["smoothed"] = "smoothed.ome.zarr"
    write(ccid, JSON3.write(raw))
    dir
end

_rl_find(img, tid) = only(filter(e -> String(get(e, "taskId", "")) == tid, read_run_log(img)))

@testset "Run log names the inputs a run read and the run it replaced" begin
    have_fixture(fixture_path("testpr")) || return @test_skip "testpr fixture missing"
    dir = _rl_prov_fixture()
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    zarr = get!(Cecelia.cecelia_conf(), "zarr", Dict{String,Any}())
    had_kpv = haskey(zarr, "keepPreviousVersion"); old_kpv = get(zarr, "keepPreviousVersion", nothing)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir   # in memory only — never set_projects_dir
        zarr["keepPreviousVersion"] = false                 # in memory only — never set_keep_previous_version!
        img = init_object("testpr", "KDIeEm")

        # an image task: reads the LATEST version of `default`, will overwrite `smoothed` (no run made it)
        p = run_provenance("cleanupImages.smooth", img, Dict{String,Any}("valueName" => "default"))
        @test p.inputs == Any[Dict{String,Any}("param" => "valueName", "name" => "default", "version" => "v2")]
        @test p.replaces == Dict{String,Any}("name" => "smoothed", "version" => "v1")   # predates the log

        # a pinned read records the pin, not `_latest`
        p = run_provenance("cleanupImages.smooth", img, Dict{String,Any}("valueName" => "default", "version" => "v1"))
        @test only(p.inputs)["version"] == "v1" && only(p.inputs)["pinned"] == true

        # an empty picker means "the active one" — the record names it
        @test only(run_provenance("cleanupImages.smooth", img, Dict{String,Any}("valueName" => "")).inputs)["name"] == "default"

        # the entry carries both; the next run names THIS one as what it replaced
        tid1 = "rlp1-$(rand(1000:9999))"
        sp = Dict{String,Any}("valueName" => "default")
        pv = run_provenance("cleanupImages.smooth", img, sp)
        Cecelia.open_run_log!(img, "cleanupImages.smooth", "default", sp; task_id = tid1,
                              inputs = pv.inputs, replaces = pv.replaces)
        close_run_log!(img, tid1, "done")
        e1 = _rl_find(img, tid1)
        @test e1["inputs"][1]["version"] == "v2"
        r = run_replaces("cleanupImages.smooth", img, Dict{String,Any}("valueName" => "default"))
        @test r["taskId"] == tid1 && r["fun"] == "cleanupImages.smooth" && r["at"] == e1["at"]
        # …but a failed run made nothing, so it is never named as the maker
        tid2 = "rlp2-$(rand(1000:9999))"
        Cecelia.open_run_log!(img, "cleanupImages.smooth", "default", Dict{String,Any}("valueName" => "default"); task_id = tid2)
        close_run_log!(img, tid2, "failed")
        @test run_replaces("cleanupImages.smooth", img, Dict{String,Any}("valueName" => "default"))["taskId"] == tid1

        # keepPreviousVersion: an image version is minted beside the old one — nothing is replaced
        zarr["keepPreviousVersion"] = true
        @test run_provenance("cleanupImages.smooth", img, Dict{String,Any}("valueName" => "default")).replaces === nothing
        zarr["keepPreviousVersion"] = false

        # a fixed `default` output is a NEW image (bin, crop, projections) — the source's raw data is
        # not replaced, and an earlier bin is never named as the maker of it
        tb = "rlpb-$(rand(1000:9999))"
        Cecelia.open_run_log!(img, "editImages.bin", "default", Dict{String,Any}("valueName" => "default"); task_id = tb)
        close_run_log!(img, tb, "done")
        @test run_replaces("editImages.bin", img, Dict{String,Any}("valueName" => "default")) === nothing

        # a NEW output replaces nothing
        @test run_replaces("segment.cellposeMeasure", img,
                           Dict{String,Any}("valueName" => "default", "outputValueName" => "fresh")) === nothing
        # a named label set that exists is replaced — label sets overwrite whatever the toggle says
        zarr["keepPreviousVersion"] = true
        r = run_replaces("segment.cellposeMeasure", img, Dict{String,Any}("valueName" => "default", "outputValueName" => "B"))
        @test r["name"] == "B" && r["ns"] == "labels"
        zarr["keepPreviousVersion"] = false

        # a task that writes INTO its input (tracking): the input is the label set, and it replaces the
        # previous tracking of it — not the segmentation that made `B`
        tp = Dict{String,Any}("valueName" => "B")
        p = run_provenance("tracking.bayesian_tracking", img, tp)
        @test only(p.inputs) == Dict{String,Any}("param" => "valueName", "name" => "B", "ns" => "labels", "version" => "v1")
        @test p.replaces === nothing                                    # never tracked
        tid3 = "rlp3-$(rand(1000:9999))"
        Cecelia.open_run_log!(img, "tracking.bayesian_tracking", "B", tp; task_id = tid3)
        close_run_log!(img, tid3, "done")
        r = run_replaces("tracking.bayesian_tracking", img, tp)
        @test r["name"] == "B" && r["ns"] == "labels" && r["taskId"] == tid3

        # the scheduler path itself stamps them (one place, every task): a real run of a test task with
        # no declared inputs gets neither field — absent, not empty
        tid4 = "rlp4-$(rand(1000:9999))"
        @test run_task(Cecelia.TestImageTask(), img, Dict{String,Any}(); task_id = tid4) !== nothing
        e4 = _rl_find(img, tid4)
        @test !haskey(e4, "inputs") && !haskey(e4, "replaces")
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        had_kpv ? (zarr["keepPreviousVersion"] = old_kpv) : delete!(zarr, "keepPreviousVersion")
    end
end

@testset "Scheduler stamps inputs and replaces on the run-log entry" begin
    have_fixture(fixture_path("testpr")) || return @test_skip "testpr fixture missing"
    dir = _rl_prov_fixture()
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        img = init_object("testpr", "KDIeEm")
        # a real task through `run_task`: the handler fails on a channel the image lacks, before any
        # work — but its entry was opened (and stamped) first, which is the point of opening early
        tid = "rlps-$(rand(1000:9999))"
        task = Cecelia._task_from_fun_name("cleanupImages.smooth")
        run_task(task, img, Dict{String,Any}("valueName" => "default", "channels" => ["nope"]); task_id = tid)
        e = _rl_find(img, tid)
        @test String(e["fun"]) == "cleanupImages.smooth"
        @test e["inputs"][1]["name"] == "default" && e["inputs"][1]["version"] == "v2"
        @test e["replaces"]["name"] == "smoothed" && !haskey(e["replaces"], "taskId")
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
end

# A composite whose output name is left out writes its step's default name. The chain pre-flight and the
# write-check already warned about that name (`_will_run_params`); the scheduler's stamp at open must
# record the same name, or the entry has no `replaces` and names no output a later `run_replaces` finds.
@testset "Scheduler records a composite's defaulted output name, as pre-flight warned" begin
    have_fixture(fixture_path("testpr")) || return @test_skip "testpr fixture missing"   # MAINT-EXEMPT: the testpr copy the testsets above use (`_rl_prov_fixture`); the label set it asserts on is registered here
    dir = _rl_prov_fixture()
    ccid = joinpath(dir, "testpr", "1", "KDIeEm", "ccid.json")
    raw = JSON3.read(read(ccid, String), Dict{String,Any})
    # a pixel size, so the segmenter applies; and a label set under the step's default output name
    merge!(get!(raw, "meta", Dict{String,Any}()), Dict{String,Any}("PhysicalSizeX" => "0.5", "PhysicalSizeY" => "0.5"))
    get!(raw, "labels", Dict{String,Any}())["default"] = "default.zarr"
    write(ccid, JSON3.write(raw))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir   # in memory only — never set_projects_dir
        img = init_object("testpr", "KDIeEm")
        fn = "segment.cellposeMeasure"
        task = Cecelia._task_from_fun_name(fn)
        sp = Dict{String,Any}("valueName" => "default")          # `outputValueName` left out
        # what pre-flight / the write-check warn about
        @test run_write_check(fn, [img], sp)["output"]["name"] == "default"
        # a real run through the scheduler: the handler refuses to overwrite `default` (no overwrite
        # flag) before any work, but the entry was opened — and stamped — first
        tid = "rlpc-$(rand(1000:9999))"
        run_task(task, img, copy(sp); task_id = tid)
        e = _rl_find(img, tid)
        @test e["params"]["outputValueName"] == "default"
        @test e["replaces"]["name"] == "default" && e["replaces"]["ns"] == "labels"
        # once it is a finished run, a later run with the name left out names it as the maker
        Cecelia._update_run_log!(img) do entries
            for x in entries
                String(get(x, "taskId", "")) == tid && (x["status"] = "done")
            end
            entries
        end
        r = run_replaces(fn, img, Cecelia._will_run_params(task, sp, img))
        @test r !== nothing && r["taskId"] == tid
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
end

# A later step's output name is what the step before it returns, not its own spec default: the GUI's
# label correction sends `{valueName, labelOps}` (frontend/src/utils/labelOpsRun.ts), `segment.correct`
# rewrites that set in place and hands it to `measureLabels` as `outputValueName`. The record must not
# say the run wrote into a label set called `default`.
@testset "with_step_defaults: a later step's forwarded name is never its spec default" begin
    fn = "segment.correct_measures"
    task = Cecelia._task_from_fun_name(fn)
    p = Cecelia.with_step_defaults(task, Dict{String,Any}("valueName" => "B", "labelOps" => Any[]))
    @test get(p, "outputValueName", "B") == "B"
    @test p["valueName"] == "B"
    name, ns, _ = Cecelia._run_output_identity(fn, p, Cecelia._history_leaves(fn))
    @test name != "default" || ns != "labels"
    # the first step's own default still fills (the cellpose + measure case above)
    q = Cecelia.with_step_defaults(Cecelia._task_from_fun_name("segment.cellposeMeasure"),
                                   Dict{String,Any}("valueName" => "default"))
    @test q["outputValueName"] == "default"
    # `behaviour.hmm`: transitions reads the column the states step produced (threaded as `hmmStates`),
    # so the record never claims its spec default (`[]`)
    h = Cecelia.with_step_defaults(Cecelia._task_from_fun_name("behaviour.hmm"), Dict{String,Any}())
    @test !haskey(h, "hmmStates")
    # the history defaults table (Methods, chain-from-history) takes the same step's default as the
    # stamp: `segment.ridgesMeasure` declares `outputValueName` `ridges` on its first step and `default`
    # on `measureLabels` — a run that left it out records `ridges`, which must read as the default
    rp = Cecelia.with_step_defaults(Cecelia._task_from_fun_name("segment.ridgesMeasure"), Dict{String,Any}())
    @test rp["outputValueName"] == "ridges"
    @test Cecelia._history_param_defaults("segment.ridgesMeasure")["outputValueName"] == rp["outputValueName"]
    @test !haskey(Cecelia._history_param_defaults("behaviour.hmm"), "hmmStates")
end

# docs/todo/AGENT_GUI_RUNS_PLAN.md D3: Claude, starting work in a GUI user's project, asks first what the
# run would write. A region clustering re-run under an existing suffix is the case the chain pre-flight
# does not see (its namespace is not on the image) — `run_replaces` finds it through the run log.
@testset "run_write_check: what a run would write, what it replaces, and a free name" begin
    have_fixture(fixture_path("testpr")) || return @test_skip "testpr fixture missing"   # MAINT-EXEMPT: the testpr copy the testsets above use (`_rl_prov_fixture`); asserts on its label set B
    dir = _rl_prov_fixture()
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    zarr = get!(Cecelia.cecelia_conf(), "zarr", Dict{String,Any}())
    had_kpv = haskey(zarr, "keepPreviousVersion"); old_kpv = get(zarr, "keepPreviousVersion", nothing)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir   # in memory only — never set_projects_dir
        zarr["keepPreviousVersion"] = false
        img = init_object("testpr", "KDIeEm")

        # a new label set: named, nothing replaced, no suggestion
        c = run_write_check("segment.cellposeMeasure", [img],
                            Dict{String,Any}("valueName" => "default", "outputValueName" => "fresh"))
        @test c["output"]["name"] == "fresh" && c["output"]["ns"] == "labels" && c["output"]["into"] == false
        @test c["output"]["key"] == "outputValueName"
        @test !haskey(c, "replaces") && !haskey(c, "free")

        # the image's label set `B`: replaced, and `B_2` is free
        c = run_write_check("segment.cellposeMeasure", [img],
                            Dict{String,Any}("valueName" => "default", "outputValueName" => "B"))
        @test c["replaces"][img.uid]["name"] == "B"
        @test c["free"] == "B_2"

        # a composite leaves its output name out: the step's default (`default`) is a label set it writes
        c = run_write_check("segment.cellposeMeasure", [img], Dict{String,Any}("valueName" => "default"))
        @test c["output"]["name"] == "default" && c["output"]["ns"] == "labels"

        # regions: not on the image, so only the run log can say a suffix is taken
        rp = Dict{String,Any}("valueNameSuffix" => "gBT")
        c = run_write_check("clustRegions.cluster", [img], rp)
        @test c["output"]["name"] == "gBT" && c["output"]["ns"] == "regions" && !haskey(c, "replaces")
        tid = "rwc1-$(rand(1000:9999))"
        Cecelia.open_run_log!(img, "clustRegions.cluster", "default", rp; task_id = tid)
        close_run_log!(img, tid, "done")
        c = run_write_check("clustRegions.cluster", [img], rp)
        @test c["replaces"][img.uid]["taskId"] == tid
        @test c["output"]["key"] == "valueNameSuffix" && c["free"] == "gBT_2"
        # an omitted param takes the spec default, as the run would — the suffix is `default`
        @test run_write_check("clustRegions.cluster", [img], Dict{String,Any}())["output"]["name"] == "default"

        # a write-into (tracking into `B`): the input is the output, so there is no free name to offer
        tp = Dict{String,Any}("valueName" => "B")
        tt = "rwc2-$(rand(1000:9999))"
        Cecelia.open_run_log!(img, "tracking.bayesian_tracking", "B", tp; task_id = tt)
        close_run_log!(img, tt, "done")
        c = run_write_check("tracking.bayesian_tracking", [img], tp)
        @test c["output"]["into"] == true && c["output"]["key"] == "valueName"
        @test haskey(c["replaces"], img.uid) && !haskey(c, "free")

        # an unknown task names nothing
        @test isempty(run_write_check("no.such.task", [img], Dict{String,Any}()))

        # what the GUI-mode rule reads beside the output (mcp/cecelia_mcp/gui_mode.py):
        # a segment + measure composite measures the set it makes (its measure step moves the active
        # label_props); a plain segmentation does not
        seg = Dict{String,Any}("valueName" => "default", "outputValueName" => "fresh")
        @test get(run_write_check("segment.cellposeMeasure", [img], seg), "measures", false) == true
        c = run_write_check("segment.cellpose", [img], seg)
        @test c["output"]["ns"] == "labels" && !haskey(c, "measures")
        # register adds a NEW image; denoise mints a version of this one
        @test run_write_check("editImages.register", [img], Dict{String,Any}())["effect"] == "new-image"
        @test run_write_check("cleanupImages.denoise", [img], Dict{String,Any}())["effect"] == "new-version"
        # a correction rewrites its input in place and declares no output: nothing for a rule to clear
        c = run_write_check("segment.correct", [img], Dict{String,Any}("valueName" => "B"))
        @test !haskey(c, "output") && !haskey(c, "columns")
        # HMM names no output, but declares the column it writes: new on this image, then taken
        hp = Dict{String,Any}("colName" => "rwc$(rand(1000:9999))")
        col = "live.cell.hmm.state.$(hp["colName"])"
        c = run_write_check("behaviour.hmm_states", [img], hp)
        @test !haskey(c, "output") && c["columns"] == [col] && !haskey(c, "columnsTaken")
        lp = label_props(img; value_name = "B")
        lab = (lp |> as_df).label
        label_props(lp.path) |> v -> add_obs(v, DataFrame("label" => lab, col => fill(1.0, length(lab)))) |> save!
        c = run_write_check("behaviour.hmm_states", [img], hp)
        @test c["columnsTaken"][img.uid] == [col]
        # a population named without its set: HMM resolves it against the image's active set (`B`), not
        # the literal `default` a run with no `valueName` param would read — the column is still taken
        c = run_write_check("behaviour.hmm_states", [img], merge(hp, Dict{String,Any}("pops" => ["_tracked"])))
        @test c["columnsTaken"][img.uid] == [col]
        # contacts name no output, and the columns they write depend on the image's populations
        # (`task_written_columns`): declared, new here — then taken once the set has one of them
        cp_ = Dict{String,Any}("popsA" => ["B/a"], "popsB" => ["B/c", "B/d"], "checkContained" => true)
        c = run_write_check("spatialAnalysis.contactsMeshes", [img], cp_)
        @test !haskey(c, "output") && !haskey(c, "columnsTaken")
        @test "flow.cell.contained_by#flow.B_d" in c["columns"] && length(c["columns"]) == 10
        @test run_write_check("spatialAnalysis.cellContacts", [img], cp_)["columns"] ==
              sort(["flow.cell.$(k)#flow.B_$(t)" for k in ("contact", "min_distance", "contact_id") for t in ("c", "d")])
        cc = "flow.cell.contact#flow.B_c"
        label_props(lp.path) |> v -> add_obs(v, DataFrame("label" => lab, cc => fill(1.0, length(lab)))) |> save!
        @test run_write_check("spatialAnalysis.contactsMeshes", [img], cp_)["columnsTaken"][img.uid] == [cc]
        # contacts write into A's segmentation only: the column on `B` is no bar to a run from another set
        for f in ("spatialAnalysis.contactsMeshes", "spatialAnalysis.cellContacts")
            c = run_write_check(f, [img], Dict{String,Any}("popsA" => ["other/a"], "popsB" => ["B/c"]))
            @test cc in c["columns"] && !haskey(c, "columnsTaken")
        end
        # no populations: nothing declared, so an AI run stays refused
        @test !haskey(run_write_check("spatialAnalysis.contactsMeshes", [img], Dict{String,Any}()), "columns")
        # deleting a contacts run (Analysis runs) takes the containment columns too, which a past mesh run
        # may have written, and the approach column derived from them
        @test sort(Cecelia._contact_cols("flow", "flow.B_c")) == sort(["flow.cell.$(k)#flow.B_c" for k in
            ("contact", "min_distance", "contact_id", "contained_by", "contains_n")] ∪ [Cecelia.approach_cell_col("flow", "flow.B_c")])
        # …nor with only one side picked: the run stops before writing (`select both an A and a B population`)
        @test !haskey(run_write_check("spatialAnalysis.contactsMeshes", [img], Dict{String,Any}("popsB" => ["B/c"])), "columns")
        @test !haskey(run_write_check("spatialAnalysis.cellContacts", [img], Dict{String,Any}("popsA" => ["B/a"])), "columns")
        # a name under the pre-registry `outputValueName` spelling, with no writing leaf, is still keyed
        # there; a fixed output no param names has no key (and so no free name is offered)
        @test Cecelia._run_output_key(Dict{String,Any}("outputValueName" => "x"), Dict{String,Any}(), "x") == "outputValueName"
        @test Cecelia._run_output_key(Dict{String,Any}("outputValueName" => "x"), Dict{String,Any}(), "afCorrected") == ""

        # `aiMade`: a write into a label set whose newest maker was an AI run (gui_mode.py lets it run).
        # By definition only for a write INTO a label set: not for a new set or a regions output.
        aimk(out) = (t = "rwc-ai-$(rand(1000:9999))";
                     Cecelia.open_run_log!(img, "segment.cellpose", "default",
                         Dict{String,Any}("valueName" => "default", "outputValueName" => out);
                         task_id = t, caller = Dict{String,Any}("via" => "claude"));
                     close_run_log!(img, t, "done"))
        aimk("aiSet")
        # the image records its default, so a measuring run is not flagged `defaultUnclear`
        @test !haskey(run_write_check("segment.measureLabels", [img], Dict{String,Any}("outputValueName" => "B_2")), "defaultUnclear")
        @test run_write_check("tracking.bayesian_tracking", [img], Dict{String,Any}("valueName" => "aiSet"))["aiMade"] == true
        @test !haskey(run_write_check("tracking.bayesian_tracking", [img], Dict{String,Any}("valueName" => "B")), "aiMade")
        @test !haskey(run_write_check("segment.cellpose", [img],
                          Dict{String,Any}("valueName" => "default", "outputValueName" => "aiSet")), "aiMade")
        @test !haskey(run_write_check("tracking.bayesian_tracking", CciaImage[], Dict{String,Any}("valueName" => "aiSet")), "aiMade")   # no images: nothing to vouch for

        # track measures write INTO the user's tracked set `B`, and say all they write: taken while the set
        # or its per-track table has any of it, clean on tracks nobody has measured
        tm = Dict{String,Any}("valueName" => "B")
        tpath = Cecelia.img_track_props_path(img, "B")
        c = run_write_check("tracking.track_measures", [img], tm)
        @test c["output"]["into"] == true && !haskey(c, "aiMade")
        @test "live.cell.speed" in c["columnsTaken"][img.uid] && "live.track.speed" in c["columnsTaken"][img.uid]
        @test "clusters.movement" in c["columnsTaken"][img.uid]      # a clustering on the table goes with it
        label_props(lp.path) |> drop_obs(["live.cell.speed", "live.cell.angle"]) |> save!
        @test "live.track.speed" in run_write_check("tracking.track_measures", [img], tm)["columnsTaken"][img.uid]
        rm(tpath)
        c = run_write_check("tracking.track_measures", [img], tm)
        @test "live.cell.speed" in c["columns"] && !haskey(c, "columnsTaken")
        # the declared list is ALL the run writes: a real run, window on, adds nothing outside it
        before = Set(col_names(label_props(lp.path); data_type = :obs))
        @test Cecelia._run_task(Cecelia.TrackMeasures(), img, merge(tm, Dict{String,Any}("windowMinutes" => 5.0));
                                on_log = _ -> nothing) !== nothing
        wrote = union(setdiff(Set(col_names(label_props(lp.path); data_type = :obs)), before),
                      filter(startswith("live."), Cecelia.track_table_cols(img, "B")))
        @test "live.cell.speed" in wrote && "live.track.speed" in wrote && wrote ⊆ Set(c["columns"])
        label_props(lp.path) |> drop_obs(collect(setdiff(Set(col_names(label_props(lp.path); data_type = :obs)), before))) |> save!
        rm(tpath)
        # an earlier measure run in the log whose columns are gone (a re-track drops them) replaces nothing,
        # in the write check or the chain pre-flight; with a column still there it does. Tracking declares
        # nothing, so its logged run still counts.
        # (time axis and scale on the copy: the pre-flight skips the step on an image without them)
        merge!(img.meta, Dict{String,Any}("SizeT" => 5, "TimeIncrement" => 15, "TimeIncrementUnit" => "second",
            "PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5, "PhysicalSizeZ" => 2, "PhysicalSizeUnit" => "micrometer"))
        save!(img)
        msgs() = [q["message"] for q in chain_preflight(load_project("testpr"),   # MAINT-EXEMPT: the testpr copy this testset set up above
                  ChainTemplate("tm", [chain_node("tracking.track_measures"; id = "m", params = tm)], ChainEdge[], String[]), [img.uid])]
        for f in ("tracking.track_measures", "tracking.bayesian_tracking")
            t = "rwc-tm-$(rand(1000:9999))"
            Cecelia.open_run_log!(img, f, "B", tm; task_id = t); close_run_log!(img, t, "done")
        end
        @test run_replaces("tracking.track_measures", img, tm) !== nothing
        @test !haskey(run_write_check("tracking.track_measures", [img], tm), "replaces")
        @test !any(contains("replaces the existing"), msgs())
        @test haskey(run_write_check("tracking.bayesian_tracking", [img], tm)["replaces"], img.uid)
        label_props(lp.path) |> v -> add_obs(v, DataFrame("label" => lab, "live.cell.speed" => fill(1.0, length(lab)))) |> save!
        @test haskey(run_write_check("tracking.track_measures", [img], tm)["replaces"], img.uid)
        @test any(contains("replaces the existing 'B'"), msgs())
        label_props(lp.path) |> drop_obs(["live.cell.speed"]) |> save!
        # a windowed column an earlier run left is dropped when the window is off: taken too
        wc = first(Cecelia.WINDOW_CELL_COLS)
        label_props(lp.path) |> v -> add_obs(v, DataFrame("label" => lab, wc => fill(1.0, length(lab)))) |> save!
        @test run_write_check("tracking.track_measures", [img], tm)["columnsTaken"][img.uid] == [wc]
        # tracking itself renumbers tracks, alone or in the composite: it declares nothing here
        for f in ("tracking.bayesian_tracking", "tracking.bayesian_track_measures")
            @test !haskey(run_write_check(f, [img], tm), "columns")
        end

        # motifs: fixed names, so only the set the populations name counts, its per-track table included
        img2 = init_object("testpr", "KDIeEx")   # MAINT-EXEMPT: the second image of the testpr copy this testset set up above
        mp_ = Dict{String,Any}("pops" => ["B/_tracked"])
        c = run_write_check("behaviour.motif_discovery", [img, img2], mp_)
        @test "motif.class" in c["columns"] && !haskey(c, "columnsTaken")
        label_props(lp.path) |> v -> add_obs(v, DataFrame("label" => lab, "motif.distance" => fill(1.0, length(lab)))) |> save!
        @test run_write_check("behaviour.motif_discovery", [img2, img], mp_)["columnsTaken"] == Dict(img.uid => ["motif.distance"])
        @test !haskey(run_write_check("behaviour.motif_discovery", [img], Dict{String,Any}("pops" => ["other/_tracked"])), "columnsTaken")
        # a population named without its set: which set is unknown, so any set counts
        @test haskey(run_write_check("behaviour.motif_discovery", [img], Dict{String,Any}("pops" => ["_tracked"])), "columnsTaken")
        @test !haskey(run_write_check("behaviour.motif_discovery", [img], Dict{String,Any}()), "columns")

        # a lens query scores every image of its region run, so a name taken on one NOT sent is taken
        Cecelia._write_clust_features!(lp.path, "default", ["spatial.comp.B.default"], [img.uid, img2.uid]; family = "regions")
        lq = Dict{String,Any}("valueName" => "B", "regionSuffix" => "default", "lensX" => 1.0, "lensY" => 1.0,
                              "lensR" => 5.0, "outputName" => "crypt")
        c = run_write_check("clustRegions.lensQuery", [img], lq)
        @test c["columns"] == ["spatial.lens.crypt"] && !haskey(c, "columnsTaken")
        lp2 = label_props(img2; value_name = "B"); lab2 = (lp2 |> as_df).label
        label_props(lp2.path) |> v -> add_obs(v, DataFrame("label" => lab2, "spatial.lens.crypt" => fill(1.0, length(lab2)))) |> save!
        @test run_write_check("clustRegions.lensQuery", [img], lq)["columnsTaken"] == Dict(img2.uid => ["spatial.lens.crypt"])
        @test !haskey(run_write_check("clustRegions.lensQuery", [img], merge(lq, Dict{String,Any}("outputName" => "other"))), "columnsTaken")
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        had_kpv ? (zarr["keepPreviousVersion"] = old_kpv) : delete!(zarr, "keepPreviousVersion")
    end
end

@testset "Run log rotates past the cap into an archive instead of dropping" begin
    proj = create_project!(name="runlog-archive-$(rand(1000:9999))")
    img  = add_image!(add_set!(proj; name="s"); name="img")
    cap  = Cecelia.RUN_LOG_CAP

    # the first run that made `keep` — soon to be far older than the cap
    append_run_log!(img, "segment.cellposeMeasure", "default", "done",
                    Dict{String,Any}("outputValueName" => "keep", "diameter" => 17))
    for i in 1:(cap + 10); append_run_log!(img, "x.$i"); end

    live = read_run_log(img)
    @test length(live) == cap                                       # the main file stays capped
    @test live[end]["fun"] == "x.$(cap + 10)"
    arch = read_run_log_archive(img)
    @test length(arch) == 11                                        # …and nothing was dropped
    @test arch[1]["fun"] == "segment.cellposeMeasure" && arch[end]["fun"] == "x.10"
    hist = read_run_log_history(img)
    @test length(hist) == cap + 11 && hist[1]["fun"] == "segment.cellposeMeasure"

    # the reader that answers "what made this name" still finds the rotated-out run
    hit = run_log_params_for_output(img._dir, "segment.cellposeMeasure", "keep")
    @test hit !== nothing && hit["diameter"] == 17

    # a torn last line (a kill mid-append) is skipped, not fatal
    open(io -> print(io, "{\"fun\": \"torn"), run_log_archive_path(img), "a")
    @test length(read_run_log_archive(img)) == 11
    append_run_log!(img, "x.more")                                  # rotation continues past it
    @test any(e -> e["fun"] == "x.11", read_run_log_archive(img))

    # a label-set rename reaches the archive too, `inputs` included — else the archive fallback
    # would answer for a name that no longer exists
    Cecelia.open_run_log!(img, "tracking.bayesian_tracking", "keep", Dict{String,Any}("maxLost" => 1);
                          task_id = "rn", inputs = Any[Dict{String,Any}("param" => "valueName",
                                                       "name" => "keep", "ns" => "labels")])
    for i in 1:cap; append_run_log!(img, "y.$i"); end              # rotate it out
    Cecelia._rename_run_log!(img, "keep", "kept")
    rn = only(filter(e -> get(e, "taskId", "") == "rn", read_run_log_archive(img)))
    @test rn["valueName"] == "kept" && rn["inputs"][1]["name"] == "kept"

    # a reset keeps the archive with the main file — it is history, not output
    @test Cecelia.RUN_LOG_ARCHIVE_FILE in Cecelia.ANALYSIS_KEEP
    rm(proj.root; recursive = true)
end

# ── Staleness from the record: an upstream re-run leaves its downstream outputs stale ──────────────
# `stale_outputs_for` (correction_staleness.jl). A downstream output is stale when its maker read an
# input a later run replaced, directly or through an upstream maker that is itself stale; a maker with
# no recorded inputs is unknown, never stale.
@testset "Run log: an upstream re-run marks downstream outputs stale, with the chain of why" begin
    have_fixture(fixture_path("testpr")) || return @test_skip "testpr fixture missing"
    dir = _rl_prov_fixture()
    ccid = joinpath(dir, "testpr", "1", "KDIeEm", "ccid.json")
    raw = JSON3.read(read(ccid, String), Dict{String,Any})
    raw["filepath"]["afCorrected"] = "af.ome.zarr"
    write(ccid, JSON3.write(raw))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    zarr = get!(Cecelia.cecelia_conf(), "zarr", Dict{String,Any}())
    had_kpv = haskey(zarr, "keepPreviousVersion"); old_kpv = get(zarr, "keepPreviousVersion", nothing)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir   # in memory only — never set_projects_dir
        zarr["keepPreviousVersion"] = false
        img = init_object("testpr", "KDIeEm")
        n = Ref(0)
        # one run through the record as the scheduler writes it; `prov = false` = an entry from before
        # inputs were recorded; `replaces` overrides what run_provenance would say
        function run!(fn, p; prov = true, replaces = :auto)
            tid = "st$(n[] += 1)"
            pv = run_provenance(fn, img, p)
            Cecelia.open_run_log!(img, fn, string(get(p, "valueName", "")), p; task_id = tid,
                                  inputs = prov ? pv.inputs : Any[],
                                  replaces = replaces === :auto ? pv.replaces : replaces)
            close_run_log!(img, tid, "done")
            tid
        end
        stale_names() = Set((d["name"], get(d, "into", false)) for d in stale_outputs_for(img).stale)
        find(name; into = false) = only(filter(d -> d["name"] == name && get(d, "into", false) == into,
                                               stale_outputs_for(img).stale))

        # a legacy run of a task that reads names: unknown, not stale
        run!("cleanupImages.afCorrect", Dict{String,Any}("valueName" => "default"); prov = false)
        @test only(stale_outputs_for(img).unknown)["name"] == "afCorrected"

        sm1  = run!("cleanupImages.smooth", Dict{String,Any}("valueName" => "default"))
        seg1 = run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "smoothed", "outputValueName" => "B"))
        trk  = run!("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B"))
        @test isempty(stale_outputs_for(img).stale)

        # re-smooth: the segmentation read the `smoothed` it replaced; the tracking is stale through it
        sm2 = run!("cleanupImages.smooth", Dict{String,Any}("valueName" => "default"))
        @test stale_names() == Set([("B", false), ("B", true)])
        b = find("B")
        @test b["ns"] == "labels" && b["run"]["taskId"] == seg1
        @test only(b["because"])["read"] == Dict{String,Any}("name" => "smoothed", "version" => "v1")
        @test only(b["because"])["replacedBy"]["taskId"] == sm2
        @test occursin("since replaced by cleanupImages.smooth", b["summary"])
        t = find("B"; into = true)
        @test t["run"]["taskId"] == trk && length(t["because"]) == 2
        @test t["because"][1]["madeBy"]["taskId"] == seg1 && t["because"][2]["replacedBy"]["taskId"] == sm2

        # re-segment: B is current again; the tracking now read a B that was replaced, directly
        seg2 = run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "smoothed", "outputValueName" => "B"))
        @test stale_names() == Set([("B", true)])
        @test only(find("B"; into = true)["because"])["replacedBy"]["taskId"] == seg2
        # …and re-tracking clears it
        run!("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B"))
        @test isempty(stale_outputs_for(img).stale)
        # re-tracking again (nothing upstream changed) does not stale or cloud the track before it: a
        # track run reads the labels, not the earlier tracks it replaces
        run!("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B"))
        run!("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B"))
        @test isempty(stale_outputs_for(img).stale)
        @test !any(d -> d["name"] == "B", stale_outputs_for(img).unknown)

        # a pinned read is stale only when THAT version is replaced
        run!("cleanupImages.afCorrect", Dict{String,Any}("valueName" => "default", "version" => "v1"))
        @test isempty(stale_outputs_for(img).unknown)           # its current maker records inputs now
        run!("cleanupImages.smooth", Dict{String,Any}("valueName" => "default");
             replaces = Dict{String,Any}("name" => "default", "version" => "v2"))
        @test !(("afCorrected", false) in stale_names())
        run!("cleanupImages.smooth", Dict{String,Any}("valueName" => "default");
             replaces = Dict{String,Any}("name" => "default", "version" => "v1"))
        @test ("afCorrected", false) in stale_names()

        # unknown propagates: a tracking that read a label set made by a run from before inputs were
        # recorded is unknown too, not clean
        run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "smoothed", "outputValueName" => "B"); prov = false)
        run!("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B"))
        unk = stale_outputs_for(img).unknown
        @test any(d -> d["name"] == "B" && !haskey(d, "into"), unk)
        @test any(d -> d["name"] == "B" && get(d, "into", false) && occursin("cannot say", d["reason"]), unk)
        # …and once the segmentation is re-run with its inputs recorded, both are known again
        run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "smoothed", "outputValueName" => "B"))
        run!("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B"))
        @test !any(d -> d["name"] == "B", stale_outputs_for(img).unknown)

        # two runs wrote `smoothed` (v1, then a minted v2, so the second records no `replaces`): a
        # segmentation pinned to v1 does not take the v2 maker's word for it. Only v1's maker is stale →
        # the record cannot tell which made the version read: unknown, not clean
        run!("cleanupImages.smooth", Dict{String,Any}("valueName" => "afCorrected"))       # smoothed v1
        run!("cleanupImages.smooth", Dict{String,Any}("valueName" => "default"); replaces = nothing)  # v2
        run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "smoothed", "version" => "v1",
                                                          "outputValueName" => "B"))
        run!("cleanupImages.afCorrect", Dict{String,Any}("valueName" => "default"))      # replaces afCorrected
        @test ("smoothed", false) ∉ stale_names()         # its current maker (v2) read `default` only
        @test ("B", false) ∉ stale_names()
        @test any(d -> d["name"] == "B" && !haskey(d, "into"), stale_outputs_for(img).unknown)

        # a PINNED read whose only logged writer may not have made that version (v1 predates the log;
        # the logged run minted v2): that writer going stale makes the reader unknown, not stale
        Cecelia.cecelia_conf()["dirs"]["projects"] = _rl_prov_fixture()
        img = init_object("testpr", "KDIeEm")
        run!("cleanupImages.smooth", Dict{String,Any}("valueName" => "default"); replaces = nothing)  # smoothed v2
        run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "smoothed", "version" => "v1",
                                                          "outputValueName" => "B"))
        @test isempty(stale_outputs_for(img).stale)
        run!("cleanupImages.smooth", Dict{String,Any}("valueName" => "default", "outputValueName" => "x");
             replaces = Dict{String,Any}("name" => "default", "version" => "v2"))   # `default` v2 replaced
        @test ("B", false) ∉ stale_names()
        @test any(d -> d["name"] == "B", stale_outputs_for(img).unknown)

        # the lineage carries it, per image
        lin = Cecelia._image_lineage(init_object("testpr", "KDIeEm"))
        @test lin.stale == stale_outputs_for(img).stale
        @test lin.staleUnknown isa AbstractVector
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        had_kpv ? (zarr["keepPreviousVersion"] = old_kpv) : delete!(zarr, "keepPreviousVersion")
    end
end
