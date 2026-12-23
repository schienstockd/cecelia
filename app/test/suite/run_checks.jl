# ── A user's check of a result (app/src/run_checks.jl; docs/todo/CHECKED_TICK_PLAN.md, Decision 6) ────
# Which run of an image a tick goes on, and whether it still stands after what ran since.
# Reuses `_rl_prov_fixture` / `_rl_find` from run_log_provenance.jl and `_correct_params` from
# correction_output_name.jl (both included before this file).

# One image to log runs on. `run!` stamps provenance as the scheduler does; `line(name)` is the entry
# `checkable_runs` gives an output, or nothing.
function _with_check_image(f)
    have_fixture(fixture_path("testpr")) || return @test_skip "testpr fixture missing"   # MAINT-EXEMPT: run-log records only
    old  = Cecelia.cecelia_conf()["dirs"]["projects"]
    zarr = get!(Cecelia.cecelia_conf(), "zarr", Dict{String,Any}())
    had_kpv = haskey(zarr, "keepPreviousVersion"); old_kpv = get(zarr, "keepPreviousVersion", nothing)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = _rl_prov_fixture()   # in memory only
        zarr["keepPreviousVersion"] = false
        img = init_object("testpr", "KDIeEm")   # MAINT-EXEMPT: run-log records only; no data property is read
        commit_state!(img) do raw               # outputs the runs below "make"
            fp = Dict{String,Any}(String(k) => v for (k, v) in raw["filepath"])
            foreach(k -> fp[k] = "$k.ome.zarr", ("driftCorrected", "afCorrected"))
            raw["filepath"] = fp
            l = Dict{String,Any}(String(k) => v for (k, v) in raw["labels"])
            l["T"] = ["T.zarr"]; raw["labels"] = l
        end
        ref = Ref(init_object("testpr", "KDIeEm"))   # MAINT-EXEMPT: as above
        n = Ref(0)
        function run!(fn, p; status = "done", unchanged = false, id = "ck$(n[] + 1)")
            n[] += 1                          # every run starts at its own second, a restarted id too
            q  = Cecelia.with_step_defaults(Cecelia._task_from_fun_name(fn), p)
            pv = run_provenance(fn, ref[], q)
            at = "2026-01-01T00:00:$(lpad(n[], 2, '0'))"
            Cecelia.open_run_log!(ref[], fn, string(get(q, "valueName", "")), q; task_id = id, at,
                                  inputs = pv.inputs, replaces = pv.replaces)
            status == "running" || close_run_log!(ref[], id, status; unchanged, at)
            id
        end
        line(name) = (rs = filter(r -> r["name"] == name, checkable_runs(ref[]).runs); isempty(rs) ? nothing : only(rs))
        # `of`: the line as the user saw it, if a run came since
        tick!(name; at = "2026-01-02T00:00:00", of = line(name), checked = true) =
            set_user_check!(ref[]; by = "Sam", task_id = of["taskId"], run_at = of["at"], at, checked)
        f((; img = ref, run!, line, tick!, state = name -> line(name)["state"]))
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        had_kpv ? (zarr["keepPreviousVersion"] = old_kpv) : delete!(zarr, "keepPreviousVersion")
    end
end

_seg_params(vn; from = "smoothed") = Dict{String,Any}("valueName" => from, "outputValueName" => vn)
const _SEG_FN = "segment.cellposeMeasure"

@testset "A user's check and the maintainer's are separate fields on a run" begin
    _with_check_image() do c
        t = c.run!(_SEG_FN, _seg_params("B"))
        @test c.tick!("B")
        e = _rl_find(c.img[], t)
        @test e["userChecked"] == Dict("by" => "Sam", "at" => "2026-01-02T00:00:00") && !haskey(e, "handChecked")
        @test set_hand_check!(c.img[], _SEG_FN; by = "M", task_id = t, run_at = "2026-01-01T00:00:01")
        @test c.tick!("B"; checked = false)
        e = _rl_find(c.img[], t)
        @test haskey(e, "handChecked") && !haskey(e, "userChecked")
        @test c.state("B") == "unchecked"
        @test !set_user_check!(c.img[]; by = "Sam", task_id = "no-such-run", run_at = c.line("B")["at"])
        @test !set_user_check!(c.img[]; by = "Sam", run_at = c.line("B")["at"])
    end
end

@testset "The list has one line per output: the newest run that wrote its pixels" begin
    _with_check_image() do c
        def = Dict{String,Any}("valueName" => "default")
        # Cleanup: the fixed names resolve, and a later function with a new output leaves a tick alone
        c.run!("cleanupImages.driftCorrect", def)
        @test c.tick!("driftCorrected")
        c.run!("cleanupImages.afCorrect", Dict{String,Any}("valueName" => "driftCorrected"))
        l = c.line("driftCorrected")
        @test l["state"] == "checked" && l["by"] == "Sam" && l["checkedAt"] == "2026-01-02T00:00:00"
        @test c.state("afCorrected") == "unchecked"
        @test [r["name"] for r in checkable_runs(c.img[]).runs] == ["afCorrected", "driftCorrected"]   # newest first
        # …and its re-run takes the line, unticked
        again = c.run!("cleanupImages.driftCorrect", def)
        @test c.line("driftCorrected")["taskId"] == again && c.state("driftCorrected") == "unchecked"
        @test c.state("afCorrected") == "inputChanged"

        # two segmentations of one image version are two lines
        c.run!(_SEG_FN, _seg_params("B"; from = "default"))
        c.run!(_SEG_FN, _seg_params("T"; from = "default"))
        @test c.tick!("B")
        @test c.state("B") == "checked" && c.state("T") == "unchecked"
        # overwritten by another function
        r = c.run!("segment.importLabels", Dict{String,Any}("outputValueName" => "B"))
        @test c.line("B")["taskId"] == r && c.line("B")["fun"] == "segment.importLabels" && c.state("B") == "unchecked"
    end
end

@testset "What the list leaves out" begin
    _with_check_image() do c
        seg = c.run!(_SEG_FN, _seg_params("B"; from = "default"))
        c.tick!("B")
        # runs that add to the table, or write another registry under this name, are not the masks'
        c.run!("segment.measureLabels", Dict{String,Any}("outputValueName" => "B", "intensityValueName" => "default"))
        c.run!("tracking.bayesian_track_measures", Dict{String,Any}("valueName" => "B"))
        c.run!("segment.branching", Dict{String,Any}("valueName" => "B", "outputValueName" => "B"))
        c.run!("segment.correct_measures", _correct_params("B"); unchanged = true)
        @test c.line("B")["taskId"] == seg && c.state("B") == "checked"
        # a new image's `default` is not this image's
        c.run!("editImages.bin", Dict{String,Any}("valueName" => "default"))
        res = checkable_runs(c.img[])
        @test [r["name"] for r in res.runs] == ["B"]
        # …but each of them ran, for a page with nothing to tick
        @test issubset(["segment.measureLabels", "segment.branching", "editImages.bin"], res.ran)
        # an output that is gone has no line, and made again it is the new run's
        c.run!(_SEG_FN, _seg_params("T"; from = "default")); c.tick!("T")
        set_t!(on) = (commit_state!(c.img[]) do raw
            l = Dict{String,Any}(String(k) => v for (k, v) in raw["labels"] if String(k) != "T")
            on && (l["T"] = ["T.zarr"]); raw["labels"] = l
        end; c.img[] = init_object("testpr", "KDIeEm"))   # MAINT-EXEMPT: run-log records only
        set_t!(false)
        @test c.line("T") === nothing
        t = c.run!(_SEG_FN, _seg_params("T"; from = "default")); set_t!(true)
        @test c.line("T")["taskId"] == t && c.state("T") == "unchecked"
        # a run only in the archive ran, but cannot be ticked
        entries = read_run_log(c.img[])
        Cecelia._append_run_log_archive!(c.img[]._dir, entries)
        Cecelia.write_json_atomic(run_log_path(c.img[]), Any[])
        res = checkable_runs(c.img[])
        @test isempty(res.runs) && _SEG_FN in res.ran
        @test !set_user_check!(c.img[]; by = "Sam", task_id = t, run_at = "2026-01-01T00:00:01")
    end
end

@testset "A replaced input unticks a line until it is ticked again" begin
    _with_check_image() do c
        smooth() = c.run!("cleanupImages.smooth", Dict{String,Any}("valueName" => "default"))
        smooth(); t = c.run!(_SEG_FN, _seg_params("B"))
        c.tick!("B")
        smooth()
        @test c.state("B") == "inputChanged" && !haskey(c.line("B"), "by")
        @test c.tick!("B")
        @test c.state("B") == "checked" && _rl_find(c.img[], t)["userChecked"]["outOfStep"] === true
        # the correction takes the state of the segmentation it corrected, past a branching run of that name
        c.run!("segment.branching", Dict{String,Any}("valueName" => "B", "outputValueName" => "B"))
        for (fn, form) in (("segment.correct_measures", false), ("segment.correct_measures", true), ("segment.correct", false))
            r = c.run!(fn, _correct_params("B"; form))
            @test c.line("B")["taskId"] == r && c.state("B") == "inputChanged"
        end
        # re-run: a new line, on the new input
        c.run!(_SEG_FN, _seg_params("B"))
        @test c.state("B") == "unchecked"
        r = c.run!("segment.correct_measures", _correct_params("B"))
        @test c.line("B")["taskId"] == r && c.state("B") == "unchecked"
        # restarted from the task list, a run keeps its id: the stale one before it is not this one
        smooth()
        t = c.run!(_SEG_FN, _seg_params("B")); smooth()
        @test c.state("B") == "inputChanged"
        c.run!(_SEG_FN, _seg_params("B"); id = t)
        @test c.state("B") == "unchecked"
    end
end

@testset "A stopped composite unticks the masks it may have written; a single step does not" begin
    _with_check_image() do c
        p = _seg_params("B"; from = "default")
        for st in ("failed", "cancelled", "interrupted")
            t = c.run!(_SEG_FN, p)
            c.tick!("B")
            s = c.run!(_SEG_FN, p; status = st)
            @test c.line("B")["taskId"] == t && c.state("B") == "laterStopped"
            @test c.tick!("B")
            @test c.state("B") == "checked" && _rl_find(c.img[], t)["userChecked"]["stoppedRun"] == s
            c.run!(_SEG_FN, p; status = st)              # a newer one: the tick was not in spite of this
            @test c.state("B") == "laterStopped"
        end
        c.run!(_SEG_FN, p); c.tick!("B")
        c.run!("segment.cellpose", p; status = "failed")
        c.run!("segment.correct", _correct_params("B"); status = "failed")
        c.run!("segment.measureLabels", Dict{String,Any}("outputValueName" => "B"); status = "failed")
        c.run!("tracking.bayesian_track_measures", Dict{String,Any}("valueName" => "B"); status = "failed")
        c.run!(_SEG_FN, _seg_params("T"; from = "default"); status = "failed")
        c.run!("segment.correct_measures", _correct_params("T"); status = "failed")
        @test c.state("B") == "checked"
        @test c.line("T") === nothing                    # no finished run made it
        for form in (false, true)
            c.run!("segment.correct_measures", _correct_params("B"; form); status = "cancelled")
            @test c.state("B") == "laterStopped"
            c.tick!("B")
        end
        # the same task id restarted and stopped again is a newer stop
        s = c.run!(_SEG_FN, p; status = "failed")
        c.tick!("B"; at = "2026-01-01T00:00:59")
        @test c.state("B") == "checked"
        Cecelia.open_run_log!(c.img[], _SEG_FN, "default", p; task_id = s, at = "2026-01-03T00:00:00")
        close_run_log!(c.img[], s, "failed")
        @test c.state("B") == "laterStopped"
    end
end

@testset "A stopped run that was re-making a deleted segmentation counts, though it replaced nothing" begin
    _with_check_image() do c
        t = c.run!(_SEG_FN, _seg_params("T"; from = "default")); c.tick!("T")
        set_labels!(keep) = commit_state!(c.img[]) do raw
            l = Dict{String,Any}(String(k) => v for (k, v) in raw["labels"])
            keep ? (l["T"] = ["T.zarr"]) : delete!(l, "T")
            raw["labels"] = l
        end
        reload!() = c.img[] = init_object("testpr", "KDIeEm")   # MAINT-EXEMPT: run-log records only
        set_labels!(false); reload!()
        s = c.run!(_SEG_FN, _seg_params("T"; from = "default"); status = "interrupted")
        @test !haskey(_rl_find(c.img[], s), "replaces")
        set_labels!(true); reload!()                     # its segment step had registered the masks
        @test c.line("T")["taskId"] == t && c.state("T") == "laterStopped"
    end
end

@testset "An output being written can't be ticked" begin
    _with_check_image() do c
        t = c.run!(_SEG_FN, _seg_params("B"; from = "default"))
        for (fn, p) in ((_SEG_FN, _seg_params("B"; from = "default")), ("segment.correct", _correct_params("B")),
                        ("segment.correct_measures", _correct_params("B")),
                        ("segment.correct_measures", _correct_params("B"; form = true)))
            s = c.run!(fn, p; status = "running")
            @test c.line("B")["active"] === true && !c.tick!("B")
            close_run_log!(c.img[], s, "done"; unchanged = true)
            @test !haskey(c.line("B"), "active")
        end
        c.run!("tracking.bayesian_track_measures", Dict{String,Any}("valueName" => "B"); status = "running")
        @test c.tick!("B") && c.line("B")["taskId"] == t
    end
end

@testset "Lineage carries the checks only when asked" begin
    _with_check_image() do c
        c.run!(_SEG_FN, _seg_params("B"; from = "default")); c.tick!("B")
        plain = Cecelia._image_lineage(c.img[])
        @test !haskey(plain, :checks) && !occursin("Sam", JSON3.write(plain))
        @test only(Cecelia._image_lineage(c.img[]; checks = true).checks.runs)["by"] == "Sam"
    end
end

@testset "A deleted set's run is no reader's maker of the set that took its name" begin
    _with_check_image() do c
        # runB is newer and segmented another version; its set is deleted, then T is renamed to B
        c.run!(_SEG_FN, _seg_params("T"; from = "default"); id = "runT")
        c.run!(_SEG_FN, _seg_params("B"; from = "driftCorrected"); id = "runB")
        Cecelia._rename_run_log!(c.img[], "T", "B")
        @test run_provenance("segment.correct_measures", c.img[], _correct_params("B")).replaces["taskId"] == "runT"
        @test run_log_params_for_output(c.img[]._dir, _SEG_FN, "B")["valueName"] == "default"
        # what runB read has been replaced since; that says nothing about the set now called B
        c.run!("cleanupImages.driftCorrect", Dict{String,Any}("valueName" => "default"))
        @test !any(s -> s["name"] == "B", stale_outputs_for(c.img[]).stale)
        # ... and a chain rebuilt from history replays the run that made it
        proj = load_project("testpr")   # MAINT-EXEMPT: run-log records only
        rows(; kw...) = [r.taskId for r in Cecelia._history_rows(proj, [c.img[].uid]; kw...) if r.fn == _SEG_FN]
        @test rows() == ["runT"] && rows(archive = true) == ["runT", "runB"]
    end
end
