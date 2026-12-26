# Job execution — `_execute_job!` runs one job to completion and posts its result to
# `job.done` **exactly once, unconditionally**. That post is the only contract with a
# blocked `run_task` submitter, so any throw here strands the caller forever; the `finally`
# post + outer `catch` document the failure modes it exists to close.
# `TaskJobTarget` (sum type: `SingleImage` | `MultiImage`) lives here alongside `TaskJob`
# since the executor dispatches on both. `all_images` / `run_task_target` /
# `representative_image` are the uniform accessors the executor + run.jl call.

# ── Task job target ─────────────────────────────────────────────────────────
#
# A job runs against EITHER one image or a whole vector of images at once — a set-scope task like
# `behaviour.hmm` fits jointly across the vector, while every other task takes one. The two-field
# shape (`img::CciaImage` + `imgs::Union{Nothing,Vector{CciaImage}}`) it used to carry made the
# distinction implicit: every read site branched on `isnothing(job.imgs)` and threaded the singleton
# by hand, and a bare `job.imgs` looked like it might return the representative image. Making the
# scope a sum type turns the branch into a dispatch and closes the "which field do I read" hazard.
#
# The representative (log target, status attribution) is the sole image in `SingleImage` or the
# first image of `MultiImage`; `representative_image` returns it uniformly. `MultiImage` refuses an
# empty vector at construction — set-scope tasks never queue with zero images (the empty case is
# caught in `run_task` before a job is built), so an empty vector reaching here is a bug, not a
# state to tolerate.
abstract type TaskJobTarget end

struct SingleImage <: TaskJobTarget
    img::CciaImage
end
struct MultiImage <: TaskJobTarget
    imgs::Vector{CciaImage}
    function MultiImage(imgs::Vector{CciaImage})
        isempty(imgs) && throw(ArgumentError("MultiImage: at least one image required"))
        new(imgs)
    end
end

# The scheduler needs BOTH the whole set (log-target list, applicability re-checks) and the value
# to hand to `_run_task` (one image, or the vector).
all_images(t::SingleImage)::Vector{CciaImage} = CciaImage[t.img]
all_images(t::MultiImage)::Vector{CciaImage}  = t.imgs
# The project a job's images live in (one per job), or `nothing` for a job with none.
_job_project_dir(imgs::AbstractVector{CciaImage}) = isempty(imgs) ? nothing : img_project_dir(first(imgs))
run_task_target(t::SingleImage) = t.img
run_task_target(t::MultiImage)  = t.imgs
representative_image(t::SingleImage)::CciaImage = t.img
representative_image(t::MultiImage)::CciaImage  = first(t.imgs)

struct TaskJob
    id::String
    # The run's own record, carried rather than looked up by id: `task:restart` reuses the id, so a
    # job dequeued after a restart registered would otherwise pick up — and run under — the NEW record.
    rec::TaskRecord
    task::CciaTask
    target::TaskJobTarget       # sum type: SingleImage | MultiImage. representative_image → log/status
    params::Dict{String,Any}
    done::Channel{Any}          # worker posts result here; caller takes
    on_log::Function
    on_progress::Function
    on_process::Function
    on_status_change::Function
    on_hpc::Function            # (stage, job_id) — a cluster run's progress (HPC_PLAN Q4)
end

# The run's env plus `scale` (the scale it computed with, `run_scale_used` — chain reuse compares it) and
# `scaleDefaulted` ({axis: {reason, used}}, see `run_scale_defaults`) when it assumed a scale.
function _run_env_with_scale(env::AbstractDict, d, used = nothing)
    out = used === nothing ? env : merge(env, Dict{String,Any}("scale" => used))
    (d === nothing || isempty(d)) ? out : merge(out, Dict{String,Any}("scaleDefaulted" => d))
end
_run_scale_used_or_nothing(img) = try run_scale_used(img) catch; nothing end

# What the scheduler hands a task beside its own params: its id, the profile that launched it (`_by`) and
# how the asker came in (`_via` from `caller_stamp()`: "claude", "app", or "" when it did not say), which
# `run_by_ai` (run_log.jl) reads. Underscore keys stay out of the run log's params (`_run_log_params`).
_scheduler_params(params::AbstractDict, task_id, by, caller::AbstractDict) =
    merge(params, Dict("_task_id" => task_id, "_by" => by, "_via" => string(get(caller, "via", ""))))

"""
Run one job to completion and post its result to `job.done` — **exactly once, unconditionally**.

That post is the job's only contract with its submitter: `run_task` is blocked in `take!(job.done)`
and nothing else will ever wake it. The dispatcher's `Threads.@spawn` is fire-and-forget, so a throw
escaping this function is *silent* — and costs a permanently blocked submitter plus a `TaskRecord`
stranded at `:running` in `_TASKS`. That leak is invisible from the outside: the pool slot was already
released by the dispatcher's `finally`, so pools read idle while `list_tasks()` (and the task console
and the GUI) keep listing work that finished long ago. Hence the post lives in a `finally`, and the
`catch` exists for a throw in the *error path itself* — the task's own errors are already handled
inline below.
"""
function _execute_job!(job::TaskJob)
    # `job.done` holds 1, so posting twice would block forever — post through this, never `put!`.
    posted = Ref(false)
    post!(result) = (posted[] || (posted[] = true; put!(job.done, result)))

    rec = job.rec
    # What the run USES — peak Python memory, cluster accounting — reported into this by `run_py` and the
    # HPC dispatch while `_run_task` runs, stamped on the run log's `usage` at close (app/src/run_usage.jl).
    usage = RunUsage()
    # Images this run registers with `add_image!` — discarded unless it ends done (`discard_new_images!`).
    new_images = Tuple{CciaSet,String}[]
    discard_unfinished!() = try
        n = discard_new_images!(new_images)
        n > 0 && Base.invokelatest(job.on_log, "[INFO] Removed $n unfinished new image(s) this run had added.")
    catch e
        @warn "discarding unfinished images failed" task_id = job.id exception = e
    end
    # Skip if cancelled while queued
    if rec.status === TASK_CANCELLED
        post!(nothing)
        return
    end
    # target images for the run log — the whole vector on a set-scope job, else the one image
    log_targets = all_images(job.target)
    fun_name    = _fun_name_from_task(job.task)
    # what the run is RECORDED with: its params plus a composite's step defaults (`with_step_defaults`),
    # so an output name left at its default is named in the entry and its `replaces` — as the chain
    # pre-flight and write-check warned. The handler still gets `job.params`.
    log_params  = try with_step_defaults(job.task, job.params) catch; job.params end   # never fail a task over its log
    value_name  = string(get(log_params, "valueName", ""))
    # the run log's `source` (run_log.jl); a hand-dropped module's code is banked in the project
    source      = try task_source_stamp(fun_name; bank_in = _job_project_dir(log_targets)) catch; nothing end
    # Scales this run computes with no recorded value for (`run_scale_defaults`: a 3D image's missing or
    # invalid z step, an unknown unit) and the value it uses instead — the gate only blocks a missing
    # DECLARED scale. Warned in the task log now, stamped on the
    # run log's `env.scaleDefaulted` at close, and banked as QC once the run is done. Never blocks.
    defaulted = Dict{String,Dict{String,Any}}()   # image uid → axis → {reason, used}
    # The scale each target computes with, read now (before the run) — `env.scale`, see `run_scale_used`.
    scale_used = Dict{String,Any}(tgt.uid => _run_scale_used_or_nothing(tgt) for tgt in log_targets)
    try
        need = task_requires_scale(job.task)
        for tgt in log_targets
            d = run_scale_defaults(tgt, need)
            isempty(d) || (defaulted[tgt.uid] = d)
        end
    catch e
        @warn "scale-default check failed" task_id = job.id exception = e
    end
    try
        _set_status!(rec, TASK_RUNNING)
        for (uid, d) in defaulted, (ax, x) in d
            try
                Base.invokelatest(job.on_log, "[WARN] $uid: $ax scale $(x["reason"]) — this run uses " *
                                  "$(x["used"]) $(ax == "t" ? "min/frame" : "µm/px")")
            catch; end
        end
        # OPEN the run-log entry before the work, not after it. An append-on-finish log cannot record
        # a run that never reaches its finish — a killed runner takes its in-flight tasks with it and
        # no Julia code here ever runs again. See run_log.jl's header. Never fail a task over its log.
        # Each entry also names what the run READS (incl. the gates' hashes) and what it REPLACES (`run_provenance`), resolved
        # here — before the work, so the inputs are the versions it will read and the output is still
        # the one it overwrites.
        try
            for tgt in log_targets
                prov = run_provenance(fun_name, tgt, log_params)
                open_run_log!(tgt, fun_name, value_name, log_params; task_id = job.id, pool = rec.pool_name,
                              by = rec.by, caller = rec.caller, inputs = prov.inputs, replaces = prov.replaces,
                              gates = prov.gates, source)
            end
        catch e
            @warn "run-log open failed" task_id = job.id exception = e
        end
        # invokelatest: workers are spawned once at pool init; user-supplied callbacks
        # may be defined in a later world (e.g. in test files or interactive sessions) — and so
        # may the task itself: a custom module or plugin loaded after the pools started (Settings →
        # Custom modules → Reload) defines its `_run_task` method in a newer world than the worker.
        # set-scope job runs _run_task over the whole image vector at once; else single image.
        job_target = run_task_target(job.target)
        result = try
          # The task sizes its own parallelism from this (run_usage.jl); the HPC dispatch rebinds it.
          with_run_cpu_budget(; holds_slot = true) do
          with_run_usage(usage) do
          tracking_new_images(new_images) do   # every image `add_image!` registers lands in new_images
          # On `TARGET_HPC` the handler still runs here; its `run_py` calls go to the cluster
          # (hpc/dispatch.jl). A dispatch that cannot be set up fails the task before it starts.
          _with_run_target(rec, job.task, representative_image(job.target),
                           line -> Base.invokelatest(job.on_log, line),
                           (stage, id) -> Base.invokelatest(job.on_hpc, stage, id)) do
            foreach(finish_label_updates!, log_targets)   # a swap a kill cut short, before this reads the table
            # after the run-log entry above: an edit saved from now on sees this run and is taken back
            for tgt in log_targets
                why = waiting_edits_refusal(tgt, fun_name, log_params)
                why === nothing || (Base.invokelatest(job.on_log, "[ERROR] $why"); return nothing)
            end
            Base.invokelatest(_run_task, job.task, job_target,
                      _scheduler_params(job.params, job.id, rec.by, rec.caller);
                      on_log      = line -> Base.invokelatest(job.on_log, line),
                      on_progress = (n, t) -> Base.invokelatest(job.on_progress, n, t),
                      on_process  = proc -> begin
                          @atomic rec.proc = proc
                          # Race guard: if cancel arrived between :running and now, rec.proc
                          # was nothing when cancel_task! ran, so the kill was skipped. Kill
                          # here now that we hold the process handle.
                          if rec.status === TASK_CANCELLED
                              try; _kill_proc_tree(proc); catch; end
                          end
                          Base.invokelatest(job.on_process, proc)
                      end)
          end
          end
          end
          end
        catch e
            bt = catch_backtrace()
            @warn "Unhandled error in task" task_id = job.id exception = (e, bt)
            # Also tee the crash into the per-image task log (job.on_log appends to
            # {img._dir}/logs/{fun}.log). Without this, a Julia-side failure — e.g. one thrown before the
            # Python subprocess even starts — leaves the task log ending mid-run with no error, invisible
            # to `get_task_log` and to anyone debugging after the fact (the error only went to the console).
            try
                Base.invokelatest(job.on_log, "[ERROR] Task crashed: " * sprint(showerror, e, bt))
            catch; end
            nothing
        end
        final = rec.status === TASK_CANCELLED ? TASK_CANCELLED : isnothing(result) ? TASK_FAILED : TASK_DONE
        _set_status!(rec, final)
        # A cancel kills the subprocess outright, so the task log otherwise just STOPS mid-run and
        # reads exactly like a crash. Say which it was, in the file the user actually opens.
        final === TASK_CANCELLED && try
            Base.invokelatest(job.on_log, "[INFO] Task cancelled — output is incomplete.")
        catch; end
        # A run that is not done leaves no half-made images behind: crop/copy/split… register the new
        # image before writing it, so a cancel or failure would otherwise strand it "pending" in the set.
        final === TASK_DONE || discard_unfinished!()
        # CLOSE each target image's run-log entry — automatic run history for the image table AND the AI
        # observer. Records :done, :failed AND :cancelled (previously cancelled runs were skipped, which
        # is how a killed segmentation left no trace at all — see run_log.jl). Never fail a task over a
        # log write.
        try
            skipped = final === TASK_DONE ? run_skipped(result) : Dict{String,String}()
            for tgt in log_targets
                why = get(skipped, tgt.uid, "")   # a set-scope run that left this image out
                close_run_log!(tgt, job.id, isempty(why) ? string(final) : RUN_LOG_SKIPPED; reason = why,
                               fun_name = fun_name, value_name = value_name, params = log_params,
                               pool = rec.pool_name, by = rec.by, caller = rec.caller,
                               env = _run_env_with_scale(run_env_of(result), get(defaulted, tgt.uid, nothing),
                                                         get(scale_used, tgt.uid, nothing)),
                               usage = run_usage(usage), source,
                               unchanged = final === TASK_DONE && run_unchanged(result))
            end
        catch e
            @warn "run-log close failed" task_id = job.id exception = e
        end
        # QC for the output a finished run made; a re-run with the scale set clears the old warning.
        final === TASK_DONE && try
            for tgt in log_targets
                write_defaulted_scale_qc!(tgt, fun_name, value_name, get(defaulted, tgt.uid, Dict{String,Any}()))
            end
        catch e
            @warn "scale-default QC failed" task_id = job.id exception = e
        end
        post!(result)
    catch e
        # The task's OWN failure is handled inline above, so reaching here means the error path itself
        # threw (a logger that propagates, a callback in an unexpected place, anything added to this
        # window later). Record it as failed — never leave the record at :running — and let the
        # `finally` release the submitter. Logging is guarded because a throwing logger is one of the
        # ways to get here in the first place.
        try
            @error "Scheduler job aborted" task_id = job.id exception = (e, catch_backtrace())
        catch; end
        try; _set_status!(rec, TASK_FAILED); catch; end
        discard_unfinished!()
        # …and close the run-log entry opened above, for the same reason the status is set: an entry
        # left at "running" is indistinguishable from a task still going, and would be reaped as
        # "interrupted" at the next project open rather than reading as the failure it was.
        try
            for tgt in log_targets
                close_run_log!(tgt, job.id, "failed";
                               fun_name = fun_name, value_name = value_name, params = log_params,
                               pool = rec.pool_name, by = rec.by, caller = rec.caller,
                               env = _run_env_with_scale(Dict{String,Any}(), get(defaulted, tgt.uid, nothing),
                                                         get(scale_used, tgt.uid, nothing)),
                               usage = run_usage(usage), source)
            end
        catch; end
    finally
        post!(nothing)   # no-op if the success path already posted
    end
end
