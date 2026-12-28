# ── A user's check of a result: which outputs can be ticked, and whether a tick still stands ─────────
#
# Run history: reads the run log against the task specs, like run_provenance.jl (the maker of an output)
# and correction_staleness.jl (what an upstream re-run left behind), and builds on both. A tick is
# `userChecked` on the run that made the output (`set_hand_check!`, run_log.jl → *A user's check*); this
# file says which run that is. Design + every rule's why: docs/todo/CHECKED_TICK_PLAN.md → Decision 6.
#
# Only image versions and label sets: for those the log names whose result is on the image now.

"""
What an output's line says. `RUN_CHECK_INPUT_CHANGED` and `RUN_CHECK_LATER_STOPPED` are unchecked too, with
the reason; either can be checked again, and the check records what it was made in spite of.
"""
@enum RunCheckState RUN_CHECK_CHECKED RUN_CHECK_UNCHECKED RUN_CHECK_INPUT_CHANGED RUN_CHECK_LATER_STOPPED

const _RUN_CHECK_STATE_STR = Dict(RUN_CHECK_CHECKED => "checked", RUN_CHECK_UNCHECKED => "unchecked",
                                  RUN_CHECK_INPUT_CHANGED => "inputChanged", RUN_CHECK_LATER_STOPPED => "laterStopped")
Base.string(s::RunCheckState) = _RUN_CHECK_STATE_STR[s]

"""
    run_writes_pixels(fn, params, leaves) -> (name, ns) | nothing

The image version (`ns` "") or label set ("labels") whose PIXELS a run of `fn` with `params` writes: a
plain writer's output, or the set a label correction rewrites (`task_corrected_key`), alone or with
measures. The one test for finished, stopped and running runs. `nothing` for a run that only adds to a
table (tracking, a re-measure), for `segment.branching` (its name is a `branch_labels` one), for a NEW
image's `default` (bin, crop, the projections), and for a name that was left blank.
"""
function run_writes_pixels(fn::AbstractString, params::Dict{String,Any}, leaves)
    leaves === nothing && return nothing
    task = try _task_from_fun_name(String(fn)) catch; nothing end
    task === nothing && return nothing
    name, ns, into = try _run_output_identity(fn, params, leaves) catch; ("", "", false) end
    if isempty(name) || into
        key = task_corrected_key(task)
        isempty(key) && return nothing
        name = strip(string(something(get(params, key, nothing), "")))
        return isempty(name) ? nothing : (String(name), "labels")
    end
    ns == "labels" && return output_registry(task) == "labels" ? (name, ns) : nothing
    (ns == "" && name != VERSIONED_DEFAULT_VAL && !task_makes_new_image(task)) ? (name, ns) : nothing
end

_running_entries(img::CciaImage) =
    [e for e in read_run_log(img) if e isa AbstractDict && _rl_str(e, "status") == RUN_LOG_RUNNING]

# Is run-log entry `e` about segmentation `value_name`: its own name, or what it writes?
function _entry_on_value_name(e, value_name::String)::Bool
    fn, params = _rl_str(e, "fun"), run_log_row(e).params
    lv = _history_leaves(fn)
    _rl_str(e, "valueName") == value_name ||
        (lv !== nothing && first(_run_output_identity(fn, params, lv)) == value_name)
end

"""
    mask_task_running(img, value_name) -> Bool

Is a running task writing the pixels of segmentation `value_name`? An edit drawn meanwhile would belong
to the mask being replaced. Asks what the run writes: a segmentation's `valueName` is the image version
it reads, its mask is `outputValueName`.
"""
mask_task_running(img::CciaImage, value_name::AbstractString)::Bool =
    any(_running_entries(img)) do e
        fn = _rl_str(e, "fun")
        run_writes_pixels(fn, run_log_row(e).params, _history_leaves(fn)) == (value_name, "labels")
    end

# What names a stopped run in `stoppedRun`: its task id, or its start for an entry without one.
_run_check_id(e) = (t = _rl_str(e, "taskId"); isempty(t) ? _rl_str(e, "at") : t)

"""
    checkable_runs(img; staleness = stale_outputs_for(img)) -> (; runs, ran)

`runs`: one entry per image version and label set on `img` that a logged run made, newest first —
`{fun, name, ns, taskId, at, finishedAt?, state, active?, by?, checkedAt?}` for the newest `done` run
that wrote its pixels (`run_writes_pixels`). `state` is a `RunCheckState` as a string; `by` / `checkedAt`
only when it is "checked"; `active` while a run that writes the output is under way (it can't be ticked).
`ran`: every function with a `done` run, archive included, for "ran, but nothing to tick".

A run in the archive is not listed: a check is written to the live log only. Read-only.
"""
function checkable_runs(img::CciaImage; staleness = stale_outputs_for(img))
    archived = read_run_log_archive(img)
    entries  = Any[e for e in vcat(archived, read_run_log(img))]
    n_arch   = length(archived)
    leaves   = Dict{String,Any}()
    ran      = String[]
    made     = Dict{Tuple{String,String},Int}()      # output => its newest writer
    plain    = Dict{Tuple{String,String},Int}()      # …and the newest that made it anew, not corrected it
    stopped  = Dict{Tuple{String,String},Int}()      # …and the newest composite that stopped after that writer
    active   = Set{Tuple{String,String}}()
    for (i, e) in enumerate(entries)
        e isa AbstractDict || continue
        fn, status = _rl_str(e, "fun"), run_entry_status(e)
        status == "done" && !(fn in ran) && push!(ran, fn)
        _rl_get(e, "params", nothing) isa AbstractDict || continue
        run_entry_can_be_maker(e) || continue
        out = run_writes_pixels(fn, run_log_row(e).params, get!(() -> _history_leaves(fn), leaves, fn))
        out === nothing && continue
        if status == "done"
            made[out] = i
            delete!(stopped, out)
            isempty(task_corrected_key(fn)) && (plain[out] = i)
        elseif status == RUN_LOG_RUNNING
            push!(active, out)
        elseif status in ("failed", "cancelled", RUN_LOG_INTERRUPTED) && _task_from_fun_name(fn) isa CompositeTask
            # a composite's masks may already be the stopped run's; a single step swaps its result in at the end
            stopped[out] = i
        end
    end
    runs = Dict{String,Any}[]
    for (out, i) in sort!(collect(made); by = last, rev = true)
        name, ns = out
        (i > n_arch && _run_has_output(img, name, ns) === true) || continue
        e = entries[i]
        # a correction is as current as the segmentation it corrected
        src = get(plain, out, i)
        stale = _stale_run_key(entries[src]) in staleness.out_of_step_runs
        stop = get(stopped, out, 0)
        d = Dict{String,Any}("fun" => _rl_str(e, "fun"), "name" => name, "ns" => ns,
                             "taskId" => _rl_str(e, "taskId"), "at" => _rl_str(e, "at"))
        isempty(_rl_str(e, "finishedAt")) || (d["finishedAt"] = _rl_str(e, "finishedAt"))
        out in active && (d["active"] = true)
        stop == 0 || (d["stoppedRun"] = _run_check_id(entries[stop]))
        stale && (d["outOfStep"] = true)
        uc = _rl_get(e, "userChecked", nothing)
        state = _run_check_state(uc, stale, stop == 0 ? nothing : entries[stop])
        d["state"] = string(state)
        state == RUN_CHECK_CHECKED && (d["by"] = _rl_str(uc, "by"); d["checkedAt"] = _rl_str(uc, "at"))
        push!(runs, d)
    end
    (; runs, ran)
end

# `uc` = the run's `userChecked`, `stop` = the entry of a composite that stopped after it (or nothing).
function _run_check_state(uc, stale::Bool, stop)::RunCheckState
    checked = uc isa AbstractDict
    # a restarted task keeps its id, so a stop that began after the check is a newer one
    stop === nothing || (checked && _rl_str(uc, "stoppedRun") == _run_check_id(stop) &&
                         _rl_str(stop, "at") <= _rl_str(uc, "at")) || return RUN_CHECK_LATER_STOPPED
    !stale || (checked && _rl_get(uc, "outOfStep", false) === true) || return RUN_CHECK_INPUT_CHANGED
    checked ? RUN_CHECK_CHECKED : RUN_CHECK_UNCHECKED
end

"""
    set_user_check!(img; by, run_at, task_id = "", checked = true, at) -> Bool

Check (or uncheck) the result of the run `task_id` started `run_at`, as the user's own act: both, since a
restarted task keeps its id and the user looked at one of its results (`task_id` "" for an entry without). Only a run `checkable_runs` lists, and not while its output is being written: `false`
otherwise. The check records what it was made in spite of (`outOfStep`, `stoppedRun`).
"""
function set_user_check!(img::CciaImage; by::AbstractString, run_at::AbstractString,
                         task_id::AbstractString = "", checked::Bool = true,
                         at::AbstractString = _run_log_now())::Bool
    runs = checkable_runs(img).runs
    i = findfirst(r -> r["taskId"] == task_id && r["at"] == run_at, runs)
    (i === nothing || get(runs[i], "active", false)) && return false
    r = runs[i]
    spite = Dict{String,Any}(k => r[k] for k in ("outOfStep", "stoppedRun") if haskey(r, k))
    set_hand_check!(img, r["fun"]; check = USER_CHECK, by, checked, at, task_id, run_at, spite)
end
