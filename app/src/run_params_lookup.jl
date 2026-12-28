# ── Params by output name — "pick a name, get its settings back" ────────────────────────────────
#
# The readers behind the module form's restore: what a task was last run with UNDER a given output
# name. The by-name record in `ccid.json` (`meta.funParamsByName`, written by `write_module_fun_params!`,
# model/image.jl) answers first; the run log (run_log.jl) answers for names that predate it. Resolving a
# run's output name reads the task's spec (`task_params_name`), so these sit in run history, above the
# task framework — the stores they read stay in model/ and run records.

"""
    read_module_fun_params(ccid_dir, fun; value_name = "") -> Dict | nothing

Last-used params for task `fun` in `<ccid_dir>/ccid.json`, or `nothing` if absent. `ccid_dir` is an
object metadata dir (`{proj}/1/{uid}/`) — image or set.

With a `value_name`, prefers what was last run UNDER THAT NAME (`meta["funParamsByName"][fun][name]`)
and falls back to the flat last-run blob (`meta["funParams"][fun]`). The fallback is the point: the
first time a name is used there is nothing banked for it, and starting from the last run is a better
default than the task's bare defaults — and is what the form did before this existed.
"""
function read_module_fun_params(ccid_dir::String, fun::String;
                                value_name::AbstractString = "")::Union{Dict{String,Any},Nothing}
    if !isempty(value_name)
        hit = read_module_fun_params_by_name(ccid_dir, fun, value_name)
        isnothing(hit) || return hit
    end
    meta = _read_meta(ccid_dir)
    isnothing(meta) && return nothing
    _fun_params_entry(get(meta, FUN_PARAMS_META_KEY, nothing), fun)
end

"""
    read_module_fun_params_by_name(ccid_dir, fun, value_name) -> Dict | nothing

ONLY what was last run under `value_name` — no fallback to the flat blob.

Separate from the fallback-taking read above because the caller needs to tell the two apart. The form
must REPLACE what the user is looking at when a name has params banked for it, and leave it alone when
it does not: falling back there would quietly discard edits the user had just made, replacing them
with the previous run's. "Nothing banked for this name" and "here are the previous run's params" are
different answers and only one of them is safe to apply.

Answers for names that PREDATE the by-name record too, by falling back to the run log
(`run_log_params_for_output`) — which has always recorded every run's params, and from which the
output name is recoverable. Without that this returns `nothing` for every existing project until each
name is re-run once, which is the same as the feature not working. The by-name blob stays because it
is exact and covers the SET dir (which keeps no run log); the log is the retroactive half.
"""
function read_module_fun_params_by_name(ccid_dir::String, fun::String,
                                        value_name::AbstractString)::Union{Dict{String,Any},Nothing}
    isempty(value_name) && return nothing
    meta = _read_meta(ccid_dir)
    if !isnothing(meta)
        hit = _fun_params_entry(_fun_params_entry(get(meta, FUN_PARAMS_BY_NAME_META_KEY, nothing), fun),
                                String(value_name))
        isnothing(hit) || return _banked_as_ran(ccid_dir, fun, value_name, hit)
    end
    run_log_params_for_output(ccid_dir, fun, value_name)
end

# A banked by-name record with each `absentDefault` param it lacks filled with what the run under the
# name ran with, so a re-run reproduces the output instead of taking today's default. The record lacks
# the key when it predates the param, or when a partial caller (an agent's `task:run`) banked it before
# `fun_params_to_bank` stamped the default the run got — two cases that need opposite answers. So the
# run log answers first (stamped, so exact: this name's newest finished run, `absentDefault` if it
# predates the param too). The set dir keeps no log, so a set's record asks its images' logs (a set run
# logs on each image it ran on) and takes the NEWEST run among them — the one that banked the record,
# whatever order the images are in. Only with no such run anywhere is it the `absentDefault`.
function _banked_as_ran(ccid_dir::String, fun::String, value_name::AbstractString,
                        hit::Dict{String,Any})::Dict{String,Any}
    isempty(hit) && return hit
    task = try _task_from_fun_name(fun) catch; nothing end
    flat = task === nothing ? hit : _flatten_sections(task, hit)   # the form banks a section's values nested
    lacking = [k for k in keys(_absent_param_defaults(fun)) if !haskey(flat, k)]
    # time settings it holds neither in frames nor in minutes
    frames = [_time_keys(p) for sp in _fn_specs(fun) for p in _frames_params(sp) if !_holds_time(flat, p)]
    isempty(lacking) && isempty(frames) && return hit
    best = nothing
    for d in [ccid_dir; set_member_meta_dirs(ccid_dir)]
        h = _run_log_hit_for_output(d, fun, value_name)
        # ISO `at` (yyyy-mm-ddTHH:MM:SS), so string order is time order; ties keep the first
        (isnothing(h) || (!isnothing(best) && h[2] <= best[2])) && continue
        best = h
    end
    logged = isnothing(best) ? Dict{String,Any}() : best[1]
    as_ran = run_params_as_ran(fun, hit)
    out = copy(hit)
    for k in lacking
        out[k] = deepcopy(haskey(logged, k) ? logged[k] : as_ran[k])
    end
    # only the log knows which of the two the run used; with none, the record stays silent
    for ks in frames, k in ks
        haskey(logged, k) && (out[k] = logged[k])
    end
    out
end

"""
    run_log_params_for_output(ccid_dir, fun, value_name) -> Dict | nothing

The params of the most recent run of `fun` that wrote its output under `value_name`, or `nothing`.

**This is what makes "pick a name, get its settings back" work on work that already exists.** Params
are banked per output name in `ccid.json` (`meta.funParamsByName`) only from the run that banks them
onwards — so on every project segmented before that existed, every name resolved to "nothing banked"
and the form restored nothing. Nobody re-runs six segmentations to seed a convenience feature.

The history was already on disk: this log records every run's params, and a run's output name is
recoverable from them (`task_params_name`: the spec's `namespace`, or the input a task writes into). So the by-name record is a
fast index over this, not the only copy — and a name that predates it is found here instead.

Two deliberate choices:
  • **Only a run that finished `"done"` counts.** A failed run's params are "what was tried", not what
    the name was made with. More to the point, the two halves of this feature have to agree on one set
    of names: the picker offers what EXISTS in the namespace, and a failed run wrote nothing — so
    honouring one would restore settings for a name the list will never offer. (It first fell back to
    a failed run when no successful one existed, which is exactly that mismatch.) The alternative —
    offering failed names in the picker — cannot be had cheaply: that list is the image payload's
    per-namespace listing, shared with `valueNameSelection`, where a name that was never written is a
    task that fails on read.
  • **`valueName` is put back.** `_run_log_params` strips it because the entry carries it as its own
    field — but it is a real form param (the INPUT version a task reads), so a record restored
    without it would silently reset which version the task runs on.

The reverse mismatch stays possible and is the harmless direction: a name in the picker with nothing
to restore (written by a different task, or before the run log existed) answers `nothing`, and the
form is left alone rather than overwritten. A run older than `RUN_LOG_CAP` is still found: it was
rotated into the archive, which is searched when the main file has no answer.
"""
function run_log_params_for_output(ccid_dir::AbstractString, fun::AbstractString,
                                   value_name::AbstractString)::Union{Dict{String,Any},Nothing}
    hit = _run_log_hit_for_output(ccid_dir, fun, value_name)
    isnothing(hit) ? nothing : hit[1]
end

# `run_log_params_for_output` with the run's `at` beside its params — `(params, at)` or `nothing` — so a
# caller asking several logs (a set's images) can take the newest run.
function _run_log_hit_for_output(ccid_dir::AbstractString, fun::AbstractString, value_name::AbstractString)
    (isempty(fun) || isempty(value_name)) && return nothing
    entries = read_run_log(ccid_dir)
    isempty(entries) && !isfile(run_log_archive_path(ccid_dir)) && return nothing

    # Resolved once so an entry for a task that no longer exists costs one lookup, not one per entry.
    # The per-entry call stays `task_params_name` rather than its pure `_spec_output_name` half: that
    # would skip the `::CompositeTask` method and answer `""` for exactly the tasks the module pages
    # run. Re-entering `_task_spec` per entry is the price (a cached read, plus a deepcopy + a model-dir
    # scan for a task with dynamic options) and it is paid only while resolving a name.
    task = try
        _task_from_fun_name(String(fun))
    catch
        nothing
    end
    isnothing(task) && return nothing

    hit = _params_for_output_in(entries, task, fun, value_name)
    isnothing(hit) || return hit
    # not in the recent window: the run may have been rotated into the archive (see *Archive*)
    _params_for_output_in(read_run_log_archive(ccid_dir), task, fun, value_name)
end

# A run-log entry's params as the task saw them (`run_log_row`, which puts `valueName` back: for a task
# that writes into its input, tracking, it IS the output name), or `nothing` when the entry carries no
# params field at all. An empty `{}` still counts — a run whose only param was `valueName` logs that.
_run_entry_params(e)::Union{Dict{String,Any},Nothing} =
    _rl_get(e, "params", nothing) isa AbstractDict ? run_log_row(e).params : nothing

"""
    run_entry_output_name(e; tasks = Dict()) -> String

The name a run-log entry's run wrote its output under (`task_params_name` over its params — the same
name `run_log_params_for_output` matches), or `""` when it cannot be told: no params recorded, or a
task that no longer exists. Not the entry's `valueName`, which for most tasks is the INPUT version
read. `tasks` caches the fun → task lookup across a sweep of many entries.
"""
function run_entry_output_name(e; tasks::Dict{String,Any} = Dict{String,Any}())::String
    params = _run_entry_params(e)
    isnothing(params) && return ""
    fun = _rl_str(e, "fun")
    task = get!(tasks, fun) do
        try _task_from_fun_name(fun) catch; nothing end
    end
    isnothing(task) ? "" : task_params_name(task, params)
end

function _params_for_output_in(entries, task, fun::AbstractString, value_name::AbstractString)
    for e in Iterators.reverse(entries)          # newest first — the most recent run under the name
        # legacy entries carry no status and are historical successes (the log was append-on-finish
        # for :done/:failed only — see the header). `running` is skipped with the rest: a run in
        # flight has not written its output yet, so the picker is not offering that name either.
        run_entry_status(e) == "done" || continue
        run_entry_can_be_maker(e) || continue
        _rl_str(e, "fun") == String(fun) || continue
        params = _run_entry_params(e)
        isnothing(params) && continue
        task_params_name(task, params) == String(value_name) || continue
        # what the run ran with: a param added since (`absentDefault`) restores as the old behaviour,
        # never as today's default (the banked by-name blob gets the same, read_module_fun_params_by_name)
        return (run_params_as_ran(fun, params), _rl_str(e, "at"))
    end
    nothing
end

# ── How tracks were measured ──────────────────────────────────────────────────

# The params `vn`'s track measures were last computed with, from whichever run had that step last for
# `vn`: alone, in a composite, or in an *Update measures* that recorded track settings. Never the flat
# last-run blob: that may be another segmentation's run, and rebuilding B with T's `dims` measures B
# differently from how it was measured.
#
# Answers `nothing` when the record is unknowable: no done run for `vn` in the log, but a failed,
# cancelled or still-running one. `funParamsByName` is written at dispatch whatever the outcome, so
# it then holds that run's params, not those of the run that produced the output. An empty Dict means
# no record at all (output older than the log and the by-name record): the task's defaults apply.
#
# A by-name record with no non-legacy log entry for `vn` is ALSO `nothing`, never trusted: the run log
# recorded params before `funParamsByName` existed, so every by-name record was logged with them, and
# one the log cannot vouch for means the log lost it (a corrupt `runlog.json` reads as empty; a
# ccid.json copied without its runlog). The record may then be a failed run's, so the caller falls
# back to the measures QC, which is written only once that run's output is.
const _TRACK_MEASURE_STEP = "tracking.track_measures"
const _TRACK_MEASURE_FUNS = (_TRACK_MEASURE_STEP, "tracking.bayesian_track_measures", "tracking.correct_measures")
function _last_track_measures_params(ccid_dir::AbstractString, vn::AbstractString)::Union{Dict{String,Any},Nothing}
    unfinished = false
    for e in Iterators.reverse(read_run_log_history(ccid_dir))   # newest first, archive included
        r = run_log_row(e)
        update = r.fn in (UPDATE_MEASURES_FUN, UPDATE_TRACKS_FUN)
        (update ? !isempty(string(get(r.params, "dims", ""))) : _TRACK_MEASURE_STEP in _run_step_funs(r.fn)) &&
            task_params_name(r.fn, r.params) == vn || continue
        # a run that found the measures there, or an update that stopped, left them as they were
        (run_entry_unchanged(e) || (update && r.status != "done")) && continue
        r.status == "done" || (unfinished = true; continue)
        r.legacy || return r.params
    end
    unfinished && return nothing
    # a by-name record the log has no entry for: unverifiable (see above), never the flat blob either
    any(f -> !isnothing(read_module_fun_params_by_name(String(ccid_dir), f, vn)), _TRACK_MEASURE_FUNS) &&
        return nothing
    Dict{String,Any}()
end

# …as the measures run's QC banked it, written only once that run's output is.
function _banked_track_measure_settings(img, vn::AbstractString)::Union{Dict{String,Any},Nothing}
    qc = read_qc(img, "tracking.track_measures", vn)
    m  = qc === nothing ? Dict() : get(qc, :metrics, Dict())
    d  = get(m, :motionDims, nothing)
    d in (2, 3) || return nothing
    Dict{String,Any}("dims" => "$(d)D", "windowMinutes" => something(get(m, :windowMinutes, nothing), 0))
end

"""
    last_track_measure_settings(img, value_name) -> Union{Dict{String,Any},Nothing}

`dims` and `windowMinutes` the tracks of `value_name` were last measured with: from the newest run on record with that
step, else from that step's QC. `nothing` when neither says. For a run without *Force recompute* only the QC tells:
until such runs were logged `unchanged`, one that found the measures there and one that made them look the same.
"""
function last_track_measure_settings(img, vn::AbstractString)::Union{Dict{String,Any},Nothing}
    last = _last_track_measures_params(img._dir, vn)
    (last === nothing || isempty(last) || get(last, "forceRecompute", true) === false) &&
        return _banked_track_measure_settings(img, vn)
    Dict{String,Any}("dims" => string(get(last, "dims", "auto")),
                     "windowMinutes" => Float64(something(get(last, "windowMinutes", nothing), 0.0)))
end
