# ── A label correction names the label set it corrected ─────────────────────────────────────────────
# `segment.correct_measures` rewrites `valueName` in place and re-measures THAT set, whatever
# `outputValueName` says: `segment.correct` hands the set on to `measureLabels`. So its record must name
# that set as well — docs/SCHEDULER.md → *What is stale downstream*.
# Reuses `_rl_prov_fixture` / `_rl_find` from run_log_provenance.jl (included before this file).

const _CORRECT_FN = "segment.correct_measures"
# The two shapes such a run's params take: the cockpit's (frontend/src/utils/labelOpsRun.ts), and a chain
# form's, which also sends `measureLabels`' own picker at its default.
_correct_params(vn; form = false) =
    merge(Dict{String,Any}("valueName" => vn, "labelOps" => "[]"),
          form ? Dict{String,Any}("outputValueName" => "default", "intensityValueName" => "default") : Dict{String,Any}())

@testset "A correction with measures is named by the label set it corrected" begin
    task = Cecelia._task_from_fun_name(_CORRECT_FN)
    lv   = Cecelia._history_leaves(_CORRECT_FN)
    for form in (false, true)
        p = _correct_params("B"; form)
        for q in (p, Cecelia.with_step_defaults(task, p))       # as submitted, and as the log stamps it
            @test Cecelia.task_params_name(_CORRECT_FN, q) == "B"
            @test Cecelia.task_output_name(_CORRECT_FN, q) == ""      # it makes no NEW output
            @test Cecelia._run_output_identity(_CORRECT_FN, q, lv) == ("B", "labels", true)
        end
        e = Dict{String,Any}("fun" => _CORRECT_FN, "valueName" => "B", "params" => delete!(copy(p), "valueName"))
        @test run_entry_output_name(e) == "B"
    end
    @test Cecelia.task_writes_into_key(_CORRECT_FN) == "valueName"
    # a blank name is not resolved: today's active set may not be the one the run was on
    @test Cecelia.task_params_name(_CORRECT_FN, Dict{String,Any}("valueName" => "", "outputValueName" => "default")) == ""
    @test Cecelia._run_output_identity(_CORRECT_FN, Dict{String,Any}("valueName" => ""), lv) == ("", "", false)
    # unchanged: a bare correction keeps no identity; `measureLabels` alone answers its own picker, and a
    # composite that MAKES the label set answers the set it makes
    @test Cecelia.task_params_name("segment.correct", _correct_params("B")) == ""
    @test Cecelia._run_output_identity("segment.correct", _correct_params("B"),
                                       Cecelia._history_leaves("segment.correct")) == ("", "", false)
    @test Cecelia.task_output_name("segment.measureLabels", Dict{String,Any}("outputValueName" => "B")) == "B"
    @test Cecelia.task_output_name("segment.cellposeMeasure", Dict{String,Any}("outputValueName" => "B")) == "B"
end

@testset "The unused label-set picker of a saved correction is never read as an input" begin
    lv = Cecelia._history_leaves(_CORRECT_FN)
    saved, cockpit = _correct_params("B"; form = true), _correct_params("B")
    delete!(saved, "intensityValueName")                # a real input, which the cockpit leaves to its default
    # same set corrected = same step, wherever it was run from; not "ran on" a shown `default` set, nor fed by it
    @test Cecelia._history_inputs(saved, lv) == Cecelia._history_inputs(cockpit, lv)
    @test !Cecelia._hp_on_shown(saved, lv, Dict("default" => ["/"]))
    @test Cecelia._hp_on_shown(saved, lv, Dict("B" => ["/"]))
    @test !Cecelia._reads_output(saved, lv, "default", "labels")
    @test Cecelia._reads_output(saved, lv, "B", "labels")
    # the export lists what the run read, for an entry logged with the picker too
    e = Dict{String,Any}("fun" => _CORRECT_FN, "inputs" => Any[
        Dict{String,Any}("param" => k, "name" => v, "ns" => "labels")
        for (k, v) in ("valueName" => "B", "outputValueName" => "default")])
    @test [d["name"] for d in Cecelia.run_entry_inputs(e)] == ["B"]
    # …and no settings table reports it as changed
    flat = Cecelia._hp_flat(saved, Cecelia._history_param_defaults(_CORRECT_FN), lv; fn = _CORRECT_FN)
    @test haskey(flat, "valueName") && !haskey(flat, "outputValueName")
    # alone, or after a step that makes the set, the picker is read as before
    @test haskey(Cecelia._history_leaves("segment.measureLabels"), "outputValueName")
    @test Cecelia._history_leaves("segment.cellposeMeasure")["outputValueName"].writes
end

@testset "Corrections of two label sets of one image are not duplicates of each other" begin
    task = Cecelia._task_from_fun_name(_CORRECT_FN)
    reg(id, p) = Cecelia._register_task!(id, _CORRECT_FN, "io", "dup-img", "", _ -> nothing;
                                         project_uid = "dup-proj", params = p,
                                         output_name = Cecelia.task_params_name(task, p))
    recs = Any[]
    try
        push!(recs, reg("dup-b", _correct_params("B")))
        push!(recs, reg("dup-t", _correct_params("T")))
        @test length(recs) == 2
        @test_throws Cecelia.DuplicateRunError reg("dup-b2", _correct_params("B"; form = true))
    finally
        foreach(Cecelia._deregister_task!, recs)
    end
end

@testset "A correction does not stale the image it was segmented from, and stales the tracks before it" begin
    have_fixture(fixture_path("testpr")) || return @test_skip "testpr fixture missing"
    old  = Cecelia.cecelia_conf()["dirs"]["projects"]
    zarr = get!(Cecelia.cecelia_conf(), "zarr", Dict{String,Any}())
    had_kpv = haskey(zarr, "keepPreviousVersion"); old_kpv = get(zarr, "keepPreviousVersion", nothing)
    try
        zarr["keepPreviousVersion"] = false
        n = Ref(0)
        fresh() = (Cecelia.cecelia_conf()["dirs"]["projects"] = _rl_prov_fixture();   # in memory only
                   init_object("testpr", "KDIeEm"))   # MAINT-EXEMPT: run-log records only; no data property is read
        # `edit!` changes the provenance before it is logged, for an entry written before this was recorded
        function run!(img, fn, p; edit! = identity)
            tid = "cn$(n[] += 1)"
            q   = Cecelia.with_step_defaults(Cecelia._task_from_fun_name(fn), p)     # as the scheduler logs it
            pv  = run_provenance(fn, img, q)
            inp, rep = edit!((pv.inputs, pv.replaces))
            Cecelia.open_run_log!(img, fn, string(get(q, "valueName", "")), q; task_id = tid,
                                  inputs = inp, replaces = rep)
            close_run_log!(img, tid, "done")
            tid
        end
        smooth(img) = run!(img, "cleanupImages.smooth", Dict{String,Any}("valueName" => "default"))
        seg(img)    = run!(img, "segment.cellposeMeasure",
                           Dict{String,Any}("valueName" => "smoothed", "outputValueName" => "B"))
        track(img)  = run!(img, "tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B"))
        staleids(img) = Set(d["run"]["taskId"] for d in stale_outputs_for(img).stale)

        for form in (false, true)
            p = _correct_params("B"; form)
            # smooth → segment → correct → smooth again: the new smooth read the untouched `default`
            img = fresh()
            smooth(img); s = seg(img); c = run!(img, _CORRECT_FN, p)
            @test _rl_find(img, c)["replaces"]["taskId"] == s
            # it reads no label set called `default`: that is only `measureLabels`' unused picker
            @test !any(i -> get(i, "ns", "") == "labels" && i["name"] == "default", _rl_find(img, c)["inputs"])
            sm2 = smooth(img)
            @test !(sm2 in staleids(img))
            @test s in staleids(img)                  # …while what was made from the old smooth IS stale

            # segment → track → correct: the tracks were linked on the labels before the correction
            img = fresh()
            seg(img); t = track(img)
            @test !(t in staleids(img))
            c = run!(img, _CORRECT_FN, p)
            link = only(only(filter(d -> d["run"]["taskId"] == t, stale_outputs_for(img).stale))["because"])
            @test link["replacedBy"]["taskId"] == c
            @test !(track(img) in staleids(img))      # a re-track after it is current

            # a correction logged before it was named right carries no `replaces` (the cockpit), or the
            # wrong set's (a chain form), and may list the unused picker as read: the walk works both out
            img = fresh()
            seg(img); t = track(img)
            wrong = Dict{String,Any}("param" => "outputValueName", "name" => "default", "ns" => "labels")
            c = run!(img, _CORRECT_FN, p; edit! = ((i, _),) ->
                     (vcat(i, Any[wrong]), form ? Dict{String,Any}("name" => "default", "ns" => "labels") : nothing))
            @test t in staleids(img)
            other = run!(img, "segment.importLabels", Dict{String,Any}("outputValueName" => "default");
                         edit! = ((i, _),) -> (i, Dict{String,Any}("name" => "default", "ns" => "labels")))
            @test !(c in staleids(img)) && !(other in staleids(img))
        end
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        had_kpv ? (zarr["keepPreviousVersion"] = old_kpv) : delete!(zarr, "keepPreviousVersion")
    end
end

@testset "A composite that starts with the measure still asks which label set" begin
    # nothing runs before the first step to hand it a set, so its picker is a real one there
    fn = "segment.measureFirstProbe"
    spec = joinpath(mktempdir(), "measureFirstProbe.json")
    write(spec, JSON3.write(Dict("fun_name" => fn, "resource_pool" => "cpu",
                                 "composite" => ["segment.measureLabels", "segment.staleness_report"])))
    register_task!(fn, CompositeTask(fn); spec)
    try
        @test haskey(Cecelia._history_leaves(fn), "outputValueName")
        @test !Cecelia._composite_sets(fn, "outputValueName")
        @test Cecelia._composite_sets(_CORRECT_FN, "outputValueName")
        @test !Cecelia._composite_sets("segment.cellposeMeasure", "outputValueName")   # its segmenter names it
    finally
        Cecelia._unregister_task!(fn)
    end
end
