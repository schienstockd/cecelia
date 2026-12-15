# ── Kept analyses: Python an agent explored in scratch, kept as a set-scope module ─────────────────
#
# `promote_scratch` (mcp/cecelia_mcp/promote.py) writes a module triple under
# `<config_dir>/modules/analysis/`: a spec whose one param is `run` (namespace "analysis"), the agent's
# code as `<name>_run.py`, and a FIXED `.jl` that only calls `run_kept_analysis` here. The code a run
# used is recorded like any hand-dropped module's (`task_source_stamp`, a copy in `moduleCode/`).
#
# A run writes `<project>/analyses/<name>/<run>/` (`kept_analysis_dir`), which an export carries (unlike
# `scratch/`). The code writes into that folder itself, not a staging copy, so a path it records in its
# output stays true; a failed run's folder is removed, so a retry under the same name is not "replaces".
# A run that finished writes `_run.json` (`KEPT_RUN_RECORD`) last: a folder without it never finished (the
# backend died mid-run) and its tables are partial.
# docs/CUSTOM_MODULES.md → *Kept analyses*.

"""The file a kept run writes last, when its code exited cleanly: `{run, images, files, at}`."""
const KEPT_RUN_RECORD = "_run.json"

"""The `_run.py` header line naming the project a kept analysis was promoted from (`_OWNER`, promote.py)."""
const KEPT_OWNER_PREFIX = "# project: "

"""
    kept_analysis_owner(script) -> String

The project uid a kept analysis's `_run.py` names in its header (`# project: <uid>`, written by
promote_scratch; `module_owner` in promote.py reads the same line), "" when it names none (written by
hand, or before the header): then any project may run it.
"""
function kept_analysis_owner(script::AbstractString)::String
    isfile(script) || return ""
    for (i, line) in enumerate(eachline(script))
        i > 8 && break
        startswith(line, KEPT_OWNER_PREFIX) && return String(strip(line[length(KEPT_OWNER_PREFIX)+1:end]))
    end
    ""
end

"""
    run_kept_analysis(name, script, imgs, params; on_log, on_progress, on_process) -> Dict | nothing

Run a kept analysis's `_run.py` (`script`, absolute) once over `imgs` with its output folder
`kept_analysis_dir(<project>, "analysis.<name>", params["run"])`. The Python side gets `projectUid`,
`imageUids`, `outDir` (the run's folder) and `params` (`cecelia.scratch.kept.kept_env`). Refuses a
run name whose folder exists: a kept run is never written over. Refuses a run in a project other than the
one `script`'s header names (`kept_analysis_owner`): a name belongs to one project, and its code may name
that project's sets or apply its logic. `nothing` = failed (logged).
"""
function run_kept_analysis(name::AbstractString, script::AbstractString, imgs::Vector{CciaImage},
                           params::Dict{String,Any};
                           on_log::Function = line -> println(line),
                           on_progress::Function = (n, t) -> nothing,
                           on_process::Function = _ -> nothing)
    isempty(imgs) && (on_log("[ERROR] a kept analysis runs on a set: no images given"); return nothing)
    run = strip(string(get(params, "run", "")))
    valid_uid(run) || (on_log("[ERROR] run name $(repr(run)) is not a plain name (letters, digits, - and _)");
                       return nothing)
    proj_dir = img_project_dir(first(imgs))
    owner = kept_analysis_owner(script)
    if !isempty(owner) && owner != basename(proj_dir)
        on_log("[ERROR] $(KEPT_ANALYSIS_NS).$(name) is project $(owner)'s kept analysis, so it does not run on " *
               "project $(basename(proj_dir)): promote the code from this project (promote_scratch) under a new name")
        return nothing
    end
    out = kept_analysis_dir(proj_dir, "$(KEPT_ANALYSIS_NS).$(name)", run)
    if ispath(out)
        done = isfile(joinpath(out, KEPT_RUN_RECORD))
        on_log("[ERROR] $(relpath(out, proj_dir)) exists$(done ? "" : " but never finished (no $(KEPT_RUN_RECORD): its tables are partial)"): " *
               "a kept run is never replaced, pick another run name")
        return nothing
    end
    mkpath(out)
    ok = run_py(String(script),
                (; projectUid = basename(proj_dir), imageUids = [img.uid for img in imgs], outDir = out,
                   params = Dict{String,Any}(k => v for (k, v) in params if k != "run"), run = run),
                task_run_dir(first(imgs)._dir);
                on_log = on_log, on_progress = on_progress, on_process = on_process)
    if !ok
        rm(out; force = true, recursive = true)   # what the failed code left: a retry starts clean
        return nothing
    end
    files = sort!([relpath(joinpath(r, f), out) for (r, _, fs) in walkdir(out) for f in fs])
    write_json_atomic(joinpath(out, KEPT_RUN_RECORD), Dict{String,Any}(
        "run" => run, "images" => [img.uid for img in imgs], "files" => files, "at" => _run_log_now()))
    on_log("[INFO] kept analysis $(name) wrote $(length(files)) file(s) to $(relpath(out, proj_dir))")
    Dict{String,Any}("outDir" => out, "files" => files)
end

"""
    kept_analysis_file(proj_dir, name, run, file) -> Union{String,Nothing}

The path of one output file of a finished kept run, or `nothing`: only a file its `_run.json` lists
(`files`, relative to the run folder) is served, so a name, run or file that walks out of the folder
(`..`, an absolute path) or names something the run did not write is never read.
"""
function kept_analysis_file(proj_dir::AbstractString, name::AbstractString, run::AbstractString,
                            file::AbstractString)::Union{String,Nothing}
    seg_ok(s) = !isempty(s) && s == basename(s) && s ∉ (".", "..")
    (seg_ok(name) && seg_ok(run)) || return nothing
    dir = joinpath(proj_dir, KEPT_ANALYSIS_DIR, name, run)
    rec_path = joinpath(dir, KEPT_RUN_RECORD)
    isfile(rec_path) || return nothing
    rec = try JSON3.read(read(rec_path, String), Dict{String,Any}) catch; return nothing end
    files = get(rec, "files", nothing)
    (files isa AbstractVector && any(f -> f isa AbstractString && f == file, files)) || return nothing
    f = normpath(joinpath(dir, file))
    # resolved: the run's own code wrote the folder, and `walkdir` lists a link it made to a file elsewhere
    (isfile(f) && path_inside(dir, f; resolve = true)) ? f : nothing
end

# The agent's scratch (`<project>/scratch/<session>/`, mcp/cecelia_mcp/scratch.py): files it may show on a
# canvas, marked "scratch, not kept" (docs/todo/SCRATCH_VIEWS_PLAN.md → S1). Shown, never a result.
const SCRATCH_DIR = "scratch"
# `.plot.json`: a declarative plot spec the canvas draws (frontend/src/plots/scratchPlot.ts → S2); a bare `.json` is not shown
const SCRATCH_SHOWN_EXT = (".png", ".svg", ".jpg", ".jpeg", ".csv", ".tsv", ".plot.json")

"""
    scratch_file(proj_dir, file; sha256 = nothing) -> Union{String,Nothing}

The real path of one figure or table in the project's scratch, or `nothing`. `file` is relative to
`<proj_dir>/scratch/` (`<session>/<name>.png`) or absolute, as `run_scratch` replies list them. Any
session's file is allowed. Refused: a missing file, an extension not in `SCRATCH_SHOWN_EXT`, and
anything outside `scratch/` once symlinks are resolved, so a link the agent's code made cannot serve
a file elsewhere on disk. With `sha256` (a unit's, the file's content when it was added), also a file
rewritten since: the agent redraws under one name, and a unit must not show a figure it was not added
for. Content, not mtime: a drive that stores whole seconds would miss a redraw within one.
"""
function scratch_file(proj_dir::AbstractString, file::AbstractString;
                      sha256::Union{AbstractString,Nothing} = nothing)::Union{String,Nothing}
    isempty(file) && return nothing
    root = joinpath(proj_dir, SCRATCH_DIR)
    isdir(root) || return nothing
    f = normpath(isabspath(file) ? file : joinpath(root, file))
    lf = lowercase(f)
    any(e -> endswith(lf, e), SCRATCH_SHOWN_EXT) || return nothing
    (isfile(f) && path_inside(root, f; resolve = true)) || return nothing
    (sha256 === nothing || _file_sha256(f) == sha256) ? realpath(f) : nothing
end

"""
    scratch_relpath(proj_dir, file) -> Union{String,Nothing}

`scratch_file`'s answer relative to the project's scratch folder (`<session>/<name>.png`, `/`
separated), the form a Workbench unit stores so it survives the project moving.
"""
function scratch_relpath(proj_dir::AbstractString, file::AbstractString)::Union{String,Nothing}
    f = scratch_file(proj_dir, file)
    f === nothing ? nothing : replace(relpath(f, realpath(joinpath(proj_dir, SCRATCH_DIR))), '\\' => '/')
end

# An agent's scratch layer for the viewer: `<session>/layers/<imageUid>/<kind>/<name>.ome.zarr`, written
# by the kernel's `show_layer` (cecelia_client.py) with the task preview's writer (SCRATCH_VIEWS_PLAN → S3)
const SCRATCH_LAYER_KINDS = ("labels", "image")   # a mask-slot layer; one channel in place of a source channel

"""
    scratch_layer_store(proj_dir, session, image_uid, kind, name) -> (path, err)

The store of one scratch layer, or `(nothing, reason)`. Every part joined onto the path is checked
first: `session` and `image_uid` with `valid_uid`, `kind` against `SCRATCH_LAYER_KINDS`, `name` with
`value_name_problem`; then the store must exist and sit inside `<proj_dir>/scratch/` once symlinks are
resolved, so a link the agent's code made cannot serve a store elsewhere on disk. Any session's layer
is allowed, as for `scratch_file`.
"""
function scratch_layer_store(proj_dir::AbstractString, session::AbstractString, image_uid::AbstractString,
                             kind::AbstractString, name::AbstractString)
    valid_uid(session) || return (nothing, "invalid scratch session")
    valid_uid(image_uid) || return (nothing, "invalid imageUid")
    kind in SCRATCH_LAYER_KINDS || return (nothing, "unknown layer kind '$kind'")
    value_name_problem(name) === nothing || return (nothing, "invalid layer name")
    root = joinpath(proj_dir, SCRATCH_DIR)
    zp = joinpath(root, session, "layers", image_uid, kind, "$(name).ome.zarr")
    isdir(zp) || return (nothing, "scratch layer not on disk: $(name)")
    path_inside(root, zp; resolve = true) || return (nothing, "scratch layer outside scratch/")
    (realpath(zp), nothing)
end

"""
    kept_run_code_hash(ccid_dir, name, run) -> Union{String,Nothing}

The `sha256` of the code a kept run ran: the run log's `source` stamp (`task_source_stamp`) on the
newest DONE `analysis.<name>` entry whose `run` param is `run`, in one of the run's images — a later
attempt at the same run name is refused (never written over) and logged failed or still running, with
whatever code was there then. `nothing` when the log has no such entry (rotated into the archive past
`RUN_LOG_CAP`, or a run from before stamps).
"""
function kept_run_code_hash(ccid_dir::AbstractString, name::AbstractString, run::AbstractString)
    fn = "$(KEPT_ANALYSIS_NS).$(name)"
    for e in Iterators.reverse(read_run_log(ccid_dir))
        (_rl_str(e, "fun") == fn && run_entry_status(e) == "done") || continue
        p = _rl_get(e, "params", nothing)
        (p isa AbstractDict && string(something(_rl_get(p, "run", nothing), "")) == run) || continue
        src = _rl_get(e, "source", nothing)
        h = src isa AbstractDict ? _rl_get(src, "sha256", nothing) : nothing
        return h isa AbstractString ? String(h) : nothing
    end
    nothing
end

"""
    kept_analysis_runs(proj_dir) -> Vector{Dict}

Every kept analysis run in a project, by name then run: `{name, run, outDir, finished}` plus, for a
finished run, its `_run.json` (`images`, `files`, `at`) and the `sha256` of the code it ran when its
first image's run log stamps one (`kept_run_code_hash`). `finished = false` = no record: the backend
stopped mid-run, so its tables are partial. Read by `GET /api/notebooks` (`keptAnalyses`), so a later
session finds what an earlier one kept.
"""
function kept_analysis_runs(proj_dir::AbstractString)::Vector{Dict{String,Any}}
    root = joinpath(proj_dir, KEPT_ANALYSIS_DIR)
    out = Dict{String,Any}[]
    isdir(root) || return out
    for name in sort(readdir(root)), run in (isdir(joinpath(root, name)) ? sort(readdir(joinpath(root, name))) : String[])
        dir = joinpath(root, name, run)
        isdir(dir) || continue
        rec_path = joinpath(dir, KEPT_RUN_RECORD)
        rec = isfile(rec_path) ? try JSON3.read(read(rec_path, String), Dict{String,Any}) catch; nothing end : nothing
        row = Dict{String,Any}("name" => name, "run" => run, "outDir" => dir, "finished" => rec !== nothing)
        rec === nothing || for k in ("images", "files", "at"); haskey(rec, k) && (row[k] = rec[k]); end
        imgs = get(row, "images", nothing)
        if imgs isa AbstractVector && !isempty(imgs)
            h = kept_run_code_hash(obj_meta_dir(proj_dir, String(first(imgs))), name, run)
            h === nothing || (row["sha256"] = h)
        end
        push!(out, row)
    end
    out
end
