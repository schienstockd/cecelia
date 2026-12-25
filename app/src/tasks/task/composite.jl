# ── CompositeTask — struct + methods + _run_task overloads ──────────────────
# Extracted from tasks/task.jl (2026-09-16). Originally sat in two blocks around
# the sections helpers; reunited here.

# ── Composite task ────────────────────────────────────────────────────────────
# A composite chains multiple sub-tasks sequentially.  Each step's returned
# valueName is injected as the next step's input param.  No .jl file needed for
# composite tasks — they are declared entirely in a JSON spec with a "composite"
# array.  Register one with `register_builtin_task!` in task_registry.jl.
#
# **ADDING A TASK TRAIT? DECIDE HOW IT RECURSES HERE.** A composite's steps run through `_run_task`
# directly, so they never register TaskRecords and are never consulted as tasks in their own right —
# whatever the composite answers IS the answer. Every trait describing a task's behaviour therefore
# needs an explicit `::CompositeTask` method that folds over `_composite_steps(task)`:
#
#   task_requires_axes  → union of the steps' required axes
#   _section_keys       → union of the steps' section param keys
#   live_outputs        → concatenation of the steps' live outputs
#   task_output_name    → the FIRST step that names an output
#   task_params_name    → the FIRST step that names one (output, or the input it writes into)
#   …both stop at a step that rewrites a label set in place (`task_corrected_key`): the rest runs on that set
#
# Forgetting one is SILENT and looks like "the feature doesn't work for the composite" — which is
# exactly how the live preview first shipped broken (the segmentation module page runs
# `segment.cellposeMeasure`, not `segment.cellpose`). The shared half — reading the spec and resolving
# step names — is `_composite_steps`; only the combiner is per-trait, and that part genuinely differs
# (union vs concat), so it stays explicit rather than hidden behind a registry.

struct CompositeTask <: CciaTask
    fun_name::String
end

# Param key under which the image-scope composite executor hands each step its run id.
const COMPOSITE_RUN_ID_KEY = "_compositeRunId"   # `_`: injected, so run logs + methods skip it

const _COMPOSITE_SPEC_PATHS = Dict{String, String}()

# A built-in composite's spec is keyed by name in `_COMPOSITE_SPEC_PATHS`; a custom one (`register_task!`)
# in `_CUSTOM_SPEC_PATHS` under `_custom_spec_key` — built-ins first, as `_spec_path(::CciaTask)` does.
function _spec_path(task::CompositeTask)::Union{String, Nothing}
    p = get(_COMPOSITE_SPEC_PATHS, task.fun_name, nothing)
    p === nothing || return p
    lock(_CUSTOM_TASK_LOCK) do
        get(_CUSTOM_SPEC_PATHS, _custom_spec_key(task.fun_name, task), nothing)
    end
end

# ── Composite step resolution — the ONE place that reads `spec["composite"]` ───
# Six call sites used to re-derive this (the three trait recursions below, `validate_params`, and both
# `_run_task` methods), each re-reading the spec and re-resolving step names, three of them
# byte-identical. Returns empty for a non-composite (no `composite` key), so a caller never has to ask
# "is this a composite" first.
#
# Two forms, because the difference is real:
# * `_composite_steps` resolves to tasks and **skips** a name that doesn't resolve — what every
#   read-only consumer (traits, validation) wants: describe what you can, don't throw while
#   introspecting.
# * `_composite_step_names` returns the declared names. The executor needs those for its progress log
#   AND must **hard-fail** on one that doesn't resolve — a typo in a composite spec has to stop the run,
#   not silently shorten it — so it resolves them itself rather than using the skipping form.
_composite_step_names(task::CciaTask)::Vector{String} = _composite_names_in(_task_spec(task))
_composite_names_in(spec)::Vector{String} =
    isnothing(spec) ? String[] : String[string(s) for s in get(spec, "composite", String[])]

function _composite_steps(task::CciaTask)::Vector{CciaTask}
    out = CciaTask[]
    for step in _composite_step_names(task)
        sub = try _task_from_fun_name(step) catch; nothing end
        isnothing(sub) || push!(out, sub)
    end
    out
end

"""
    with_step_defaults(task, params) -> Dict

`params` (already `resolve_run_params`-resolved) as a run of `task` will actually execute them: for a
composite, whose own spec declares no params, each step's spec defaults added where `params` leaves a key
out (first step wins a shared key) — a name left out falls back to the step handler's own default, which
is the step spec's default; this names it before the run does — except a key an earlier step sets for it
(`_step_default_counts`). Its steps' µm params are already in
`params`, at the image's scale (`_apply_spec_defaults` on a composite). Any other task: `params` itself.
Never mutates `params`. Used for what a run is RECORDED and CHECKED with — the run log's stamp at open
(scheduler/jobs.jl), the chain pre-flight and write-check (`_will_run_params`), chain reuse — never for
what the handler is passed.
"""
with_step_defaults(task::CciaTask, params::Dict{String,Any})::Dict{String,Any} = params
function with_step_defaults(task::CompositeTask, params::Dict{String,Any})::Dict{String,Any}
    p = copy(params)
    for (i, sub) in enumerate(_composite_steps(task)), (k, v) in resolve_params_unscoped(sub, params)
        _step_default_counts(i, k) || continue
        haskey(p, k) || (p[k] = v)
    end
    p
end

# The keys the composite executor forwards from one step's result to the next step's params
# (`_forward_step_names`).
const COMPOSITE_FORWARDED_KEYS = ("valueName", "outputValueName")

# The keys a step BEFORE sets for a later step — the forwarded names, plus the HMM states step's produced
# column, threaded into transitions as `hmmStates` (the set executor below) — so a later step's own spec
# default for one never describes the run: `segment.correct` hands `measureLabels` the label set it
# corrected, not `default`.
const COMPOSITE_STEP_SET_KEYS = (COMPOSITE_FORWARDED_KEYS..., "hmmStates")

# Whether step `i`'s spec default for `k` is one a composite run takes, absent from its params: the
# first step's always, a later step's unless an earlier step sets it. THE rule for which step's default
# counts — `with_step_defaults` (the run-log stamp, pre-flight, reuse) and the history defaults table
# (`_history_param_defaults`: Methods, chain-from-history) both apply it, so the two never disagree.
_step_default_counts(i::Integer, k::AbstractString)::Bool = i == 1 || !(k in COMPOSITE_STEP_SET_KEYS)

# `params` with each `COMPOSITE_FORWARDED_KEYS` name a step returned in `result` set for the next step.
function _forward_step_names(params::Dict{String,Any}, result::AbstractDict)::Dict{String,Any}
    for k in COMPOSITE_FORWARDED_KEYS
        v = get(result, k, nothing)
        isnothing(v) || (params = merge(params, Dict{String,Any}(k => string(v))))
    end
    params
end

# Composite: union the steps' live outputs. This is the overload that MATTERS in practice — the
# segmentation module page runs `segment.cellposeMeasure` (cellpose → measureLabels), not
# `segment.cellpose`, and a composite's steps run via `_run_task` directly, so they never register
# TaskRecords of their own. Without this the composite is the only record there is and it would
# declare nothing, leaving the most common way to start a segmentation with no preview.
#
# Passing the composite's params straight through is correct: composites carry no params of their own,
# so a step's params (`outputValueName`, `models`) already sit at the top level of this same dict —
# the same assumption `_section_keys` and the executor's `cur_params` make.
function live_outputs(task::CompositeTask, params::AbstractDict)::Vector{LiveOutput}
    out = LiveOutput[]
    for sub in _composite_steps(task)
        append!(out, live_outputs(sub, params))
    end
    unique(out)
end

# Composite: previewable if ANY step is. Same reasoning as `live_outputs` above, and the same trap —
# `segment.cellposeMeasure` is what the segmentation page actually runs, so without this the most common
# way to start a segmentation would report itself unpreviewable. `any`, not `all`: the preview shows one
# step's output (the segmentation), and the measurement step that follows has nothing to preview but must
# not veto it.
task_previewable(task::CompositeTask)::Bool =
    any(task_previewable, _composite_steps(task))

# Composite: the effect the user sees is the strongest one across the steps. A composite that runs an
# AF correction and then a drift correction still just adds a version; a composite that ends by
# creating a whole new image should say so. Priority (strongest last): in-place < new-version <
# new-image. A step that declares nothing is skipped (a measurement step in a segment+measure
# composite has no image-output effect and shouldn't blank the segmenter's).
function task_output_effect(task::CompositeTask)::Union{String, Nothing}
    rank = Dict("in-place" => 1, "new-version" => 2, "new-image" => 3)
    best::Union{String, Nothing} = nothing
    best_rank = 0
    for sub in _composite_steps(task)
        e = task_output_effect(sub)
        e === nothing && continue
        r = get(rank, e, 0)
        if r > best_rank
            best = e
            best_rank = r
        end
    end
    best
end

# Composite: the previewable step owns the translation. Params are shared across a composite's steps
# (they sit flat in one dict — see `live_outputs(::CompositeTask, …)`), so the first step that can be
# previewed is the one whose Python will consume them.
function preview_params(task::CompositeTask, params::AbstractDict, img::CciaImage)::AbstractDict
    for sub in _composite_steps(task)
        task_previewable(sub) && return preview_params(sub, params, img)
    end
    params
end

# Composite: the env of the step `preview_params` hands the params to.
function preview_py_env(task::CompositeTask, params::AbstractDict)::Union{Symbol,Nothing}
    for sub in _composite_steps(task)
        task_previewable(sub) && return preview_py_env(sub, params)
    end
    :any
end

# Composite: the FIRST step that names an output. A composite carries no params of its own — the form
# is the union of its steps' (see `api_task_definitions`) — so the name the user typed belongs to a
# step's spec, and the composite writes under it. First, not last: the producing step comes first
# (`cellpose` → `measureLabels`), and a later step that measures ONTO that output names nothing.
#
# This is the trait-recursion trap this section warns about, and it shipped: params banked per output
# name keyed off `task_output_name`, which answered `""` for every composite — so the segmentation
# page, which runs `segment.cellposeMeasure`, banked nothing under `Tcell` no matter how often it ran.
# The frontend was not affected (the definitions route merges composite params before it sees them),
# so the field looked right and only the memory was missing.
function task_output_name(task::CompositeTask, params::Dict{String,Any})::String
    for sub in _composite_steps(task)
        name = task_output_name(sub, params)
        isempty(name) || return name
        # A label correction hands the set it corrected to every step after it (`_forward_step_names`),
        # so a later step's own `outputValueName` names nothing this run writes.
        isempty(task_corrected_key(sub)) || return ""
    end
    ""
end

# Same fold for `task_params_name`: a composite banks under the first step that names one, so
# `tracking.bayesian_track_measures` banks under the segmentation its tracking step writes into, and
# `segment.correct_measures` under the one it corrected.
function task_params_name(task::CompositeTask, params::Dict{String,Any})::String
    for sub in _composite_steps(task)
        name = task_params_name(sub, params)
        isempty(name) || return name
        key = task_corrected_key(sub)
        isempty(key) || return strip(string(something(get(params, key, nothing), "")))
    end
    ""
end

# Same fold for `task_writes_into_key`: the first step that declares one (a composite's own spec never
# does), or the set a correction step rewrote — what the re-measure after it then writes into.
function task_writes_into_key(task::CompositeTask)::String
    for sub in _composite_steps(task)
        key = task_writes_into_key(sub)
        isempty(key) || return key
        key = task_corrected_key(sub)
        isempty(key) || return key
    end
    ""
end

# The first step that rewrites a label set in place.
function task_corrected_key(task::CompositeTask)::String
    for sub in _composite_steps(task)
        key = task_corrected_key(sub)
        isempty(key) || return key
    end
    ""
end

# Composite: union `requires.axes` across the steps (plus the composite's own, if any). So an HMM
# composite (states → transitions) inherits :T from its steps without repeating it in its own JSON.
function task_requires_axes(task::CompositeTask)::Set{Symbol}
    spec = _task_spec(task)
    isnothing(spec) && return Set{Symbol}()
    axes = _axes_from_requires(get(spec, "requires", nothing))
    for sub in _composite_steps(task)
        union!(axes, task_requires_axes(sub))
    end
    axes
end

# Same union, same reason: a composite needs whatever any of its steps needs, so segment+measure
# inherits the segmenter's scale requirement without restating it.
function task_requires_scale(task::CompositeTask)::Set{Symbol}
    spec = _task_spec(task)
    isnothing(spec) && return Set{Symbol}()
    scale = _scale_from_requires(get(spec, "requires", nothing))
    for sub in _composite_steps(task)
        union!(scale, task_requires_scale(sub))
    end
    scale
end

# Override spec caching: CompositeTask type alone is not unique — include fun_name.
function _task_spec(task::CompositeTask)::Union{Dict{String,Any}, Nothing}
    key = _custom_spec_key(task.fun_name, task)   # "CompositeTask:<fun_name>", the custom spec key too
    lock(_SPEC_CACHE_LOCK) do
        haskey(_SPEC_CACHE, key) && return _SPEC_CACHE[key]
        spec_file = _spec_path(task)
        isnothing(spec_file) && return nothing
        isfile(spec_file)    || return nothing
        spec = JSON3.read(read(spec_file, String), Dict{String,Any})
        spec = _resolve_spec_includes(spec, _FRAGMENTS_DIR)
        _SPEC_CACHE[key] = spec
        spec
    end
end

# Composite: clamp through each step's spec (the same walk `validate_params` makes), then its own.
function _clamp_to_spec(task::CompositeTask, params::Dict{String,Any};
                        on_clamp::Function = (key, from, to) -> nothing)::Dict{String,Any}
    for sub in _composite_steps(task)
        params = _clamp_to_spec(sub, params; on_clamp)
    end
    spec = _task_spec(task)
    isnothing(spec) && return params
    _clamp_to_spec_params(get(spec, "params", nothing), params, on_clamp)
end

# Composite: its own spec declares no params, and its steps run through `_run_task` directly — so a µm
# param the caller left out (a chain node, a REPL / MCP call) fell back to the STEP HANDLER's default,
# never scaled to the image. Fill each step's µm params here instead (`_scales_with_image`, first step
# wins a shared key; no composite shares one today), at `um_scale` as for a plain task. Only the µm
# ones: every other omitted key keeps falling back to its own step's handler, as it always has.
function _apply_spec_defaults(task::CompositeTask, params::Dict{String,Any};
                              um_scale::Union{Real,Nothing} = 1.0,
                              only::Function = _ -> true)::Dict{String,Any}
    for sub in _composite_steps(task)
        # a step's settings saved in frames, µm or not (time_params.jl)
        params, _ = _fill_old_frames(_task_spec(sub), params; um_scale, only)
        params = _apply_spec_defaults(sub, params; um_scale, only = p -> _scales_with_image(p) && only(p))
    end
    invoke(_apply_spec_defaults, Tuple{CciaTask,Dict{String,Any}}, task, params; um_scale, only)
end

# Composite: a step's repeatable groups (cellpose `models` in segment + measure) get their entries'
# missing sub-params filled the same way.
function _apply_group_entry_defaults(task::CompositeTask, params::Dict{String,Any};
                                     um_scale::Union{Real,Nothing} = 1.0,
                                     only::Function = _ -> true)::Dict{String,Any}
    for sub in _composite_steps(task)
        params = _apply_group_entry_defaults(sub, params; um_scale, only)
    end
    invoke(_apply_group_entry_defaults, Tuple{CciaTask,Dict{String,Any}}, task, params; um_scale, only)
end

function validate_params(task::CompositeTask, params::Dict{String,Any};
                         extra_options::Set{String} = Set{String}(),
                         in_composite::Bool = false,
                         path_fence::Union{Nothing,Vector{String}} = nothing)
    # An unresolvable step is skipped here (`_composite_steps`) and hard-errors in `_run_task`, where
    # the run can actually be stopped — validation stays about the PARAMS.
    #
    # `in_composite` is the whole point of this method: a step after the first is being validated as part of
    # a composite, so its `hideInComposite` params are the composite's business, not the user's. (The
    # keyword is accepted and forwarded so a composite nested in a composite behaves the same.)
    for (i, sub_task) in enumerate(_composite_steps(task))     # nothing runs before the first to set its params
        validate_params(sub_task, params; extra_options, in_composite = in_composite || i > 1, path_fence)
    end
end

function _run_task(task::CompositeTask, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)
    spec  = _task_spec(task)
    steps = _composite_step_names(task)   # NAMES: needed for the log + the unknown-step error below
    if isempty(steps)
        on_log("[ERROR] Composite task '$(task.fun_name)' has no steps")
        return nothing
    end

    # If the spec defines outputValueName, snapshot ccid.json filepath keys now
    # so we can remove intermediate sub-task entries after the chain completes.
    out_vn_raw = get(spec, "outputValueName", nothing)
    out_vn     = isnothing(out_vn_raw) ? nothing : string(out_vn_raw)
    ccid       = state_file(img)
    pre_keys   = Set{String}()
    if !isnothing(out_vn) && isfile(ccid)
        raw0 = read_ccid_raw(ccid)
        fp0  = get(raw0, "filepath", nothing)
        if fp0 isa AbstractDict
            for k in keys(fp0)
                sk = string(k)
                sk != VERSIONED_ACTIVE_KEY && push!(pre_keys, sk)
            end
        end
    end

    n_steps            = length(steps)
    # One id per composite run, seen by every step: a step that leaves state on disk for a later step
    # of the SAME run stamps it with this and refuses an unstamped or foreign stamp (the correction
    # carry-over — a snapshot an aborted run left behind must not be restored by a later one).
    cur_params         = merge(copy(params),
                               Dict{String,Any}(COMPOSITE_RUN_ID_KEY => gen_uid(16)))
    result             = nothing
    intermediate_files = String[]   # filenames created by non-final steps

    run_env = Dict{String,Any}()
    for (i, step_fun_name) in enumerate(steps)
        on_log("[INFO] Composite step $i/$n_steps: $step_fun_name")
        step_task = try
            _task_to_run(step_fun_name)   # a custom step updated since load is refused, not run old
        catch e
            on_log("[ERROR] Unknown composite step '$step_fun_name': $e")
            return nothing
        end

        # Scale progress: step i maps to the range [(i-1)/n, i/n] of 0..100
        step_on_progress = (done, total) -> begin
            total > 0 || return
            scaled = ((i - 1) * total + done) / (n_steps * total)
            on_progress(round(Int, scaled * 100), 100)
        end

        result = _run_task(step_task, img, cur_params;
                           on_log, on_progress = step_on_progress, on_process)

        isnothing(result) && return nothing   # step failed — abort chain
        merge!(run_env, run_env_of(result))   # a step's run-time facts (device, weights) → the composite's

        # Track intermediate output files (all steps except the last)
        if i < n_steps && result isa AbstractDict
            fn = get(result, "filename", nothing)
            isnothing(fn) || push!(intermediate_files, string(fn))
        end

        # Wire the step's output valueName as the next step's input. Both keys are forwarded —
        # `valueName` (what most tasks read) AND `outputValueName` (what producer-style tasks read,
        # e.g. measureLabels). A step that only sets `valueName` still works; one that also sets
        # `outputValueName` (cellpose, coastal, segment.correct) carries it through so the next
        # step doesn't fall back to `VERSIONED_DEFAULT_VAL` and re-measure the WRONG segmentation.
        if result isa AbstractDict
            cur_params = _forward_step_names(cur_params, result)

            # `skipDownstream` — a step-level "chain complete, no more work needed" signal. Distinct
            # from a failure (`nothing`): the run succeeded, but the remaining steps have nothing to
            # do. Introduced for `segment.correct` in the `segment.correct_measures` composite when
            # every op resolved to a no-op — re-measuring the whole labels store to rebuild an
            # identical h5ad is pure waste (and would fail loudly on any pre-existing shape drift
            # between the labels and image, unrelated to the correction). Any producer task can opt
            # in by returning `"skipDownstream" => true`.
            if get(result, "skipDownstream", false) === true
                remaining = n_steps - i
                if remaining > 0
                    on_log("[INFO] Step '$step_fun_name' signalled skipDownstream — " *
                           "skipping remaining $remaining composite step(s).")
                end
                break
            end
        end
    end

    # Remove intermediate files from disk — they were only needed as inputs to the next step. Through
    # `discard!` like every other project-data delete: off its path at once, the rm of a large OME-ZARR
    # tree in the background rather than holding the task (and its pool slot) until it finishes.
    if !isempty(intermediate_files)
        im_dir   = img_zero_dir(img)
        for fn in intermediate_files
            p = joinpath(im_dir, fn)
            if ispath(p)
                on_log("[INFO] Removing intermediate file: $fn")
                discard!(p)
            end
        end
    end

    # If outputValueName is set: replace all intermediate ccid.json entries with
    # a single canonical entry under out_vn pointing to the last step's file.
    if !isnothing(out_vn) && result isa AbstractDict && isfile(ccid)
        out_filename = string(get(result, "filename", ""))
        if !isempty(out_filename)
            registered = false
            commit_state!(img) do raw2
                fp = get(raw2, "filepath", nothing)
                fp isa AbstractDict || return
                fp2 = Dict{String,Any}(String(k) => v for (k, v) in fp)
                # Remove intermediate entries added by sub-tasks (not in pre-snapshot, not canonical)
                for k in collect(keys(fp2))
                    k == VERSIONED_ACTIVE_KEY && continue
                    k ∈ pre_keys              && continue
                    k == out_vn               && continue
                    delete!(fp2, k)
                end
                raw2["filepath"] = fp2
                versioned_set_field!(raw2, "filepath", out_filename, out_vn)   # a versioned out_vn keeps its vNs
                registered = true
            end
            registered && on_log("[INFO] Composite output registered as '$out_vn' → $out_filename")
            result = Dict{String,Any}("valueName" => out_vn, "filename" => out_filename)
        end
    end

    _with_steps_run_env(result, run_env)
end

# The composite's result carries every step's `runEnv`, merged in step order (a later step's key wins):
# the scheduler stamps the run log's `env` from the result it gets back (`run_env_of`), which is the
# LAST step's — so without this a segment + measure run recorded none of its segmenter's env.
function _with_steps_run_env(result, run_env::Dict{String,Any})
    (result isa AbstractDict && !isempty(run_env)) || return result
    out = Dict{String,Any}(String(k) => v for (k, v) in pairs(result))
    out["runEnv"] = run_env
    out
end

# Set-scope composite: run each step's set-scope form over the whole image vector, in sequence
# (e.g. behaviour.hmm = hmm_states → hmm_transitions, fitted/computed jointly across the set).
# Steps wire `valueName` forward like the image-scope composite, but there is no intermediate-file
# or ccid.json rewriting — set-scope behaviour tasks add obs columns, they don't create value_names.
function _run_task(task::CompositeTask, imgs::Vector{CciaImage}, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)
    steps = _composite_step_names(task)   # NAMES: needed for the log + the unknown-step error below
    if isempty(steps)
        on_log("[ERROR] Composite task '$(task.fun_name)' has no steps")
        return nothing
    end
    n_steps    = length(steps)
    cur_params = copy(params)
    result     = nothing
    for (i, step_fun_name) in enumerate(steps)
        on_log("[INFO] Composite step $i/$n_steps: $step_fun_name")
        step_task = try
            _task_to_run(step_fun_name)   # a custom step updated since load is refused, not run old
        catch e
            on_log("[ERROR] Unknown composite step '$step_fun_name': $e")
            return nothing
        end
        step_on_progress = (done, total) -> begin
            total > 0 || return
            on_progress(round(Int, ((i - 1) * total + done) / (n_steps * total) * 100), 100)
        end
        result = _run_task(step_task, imgs, cur_params;
                           on_log, on_progress = step_on_progress, on_process)
        isnothing(result) && return nothing
        if result isa AbstractDict
            # Same dual-key forwarding as the per-image executor above — see the note there.
            cur_params = _forward_step_names(cur_params, result)
            # Thread an HMM states step's produced column into the next step (transitions) as its
            # `hmmStates` input, so `behaviour.hmm` (states → transitions) chains on a single
            # user-set `colName` without exposing the derived state column in the composite form.
            sc = get(result, "stateColumn", nothing)
            isnothing(sc) || (cur_params = merge(cur_params,
                                                 Dict{String,Any}("hmmStates" => [string(sc)])))
            # `skipDownstream` — mirrors the per-image executor; see the note there.
            if get(result, "skipDownstream", false) === true
                remaining = n_steps - i
                if remaining > 0
                    on_log("[INFO] Step '$step_fun_name' signalled skipDownstream — " *
                           "skipping remaining $remaining composite step(s).")
                end
                break
            end
        end
    end
    result
end
