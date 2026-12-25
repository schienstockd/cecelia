# ── label_correction — the journal of hand corrections to a segmentation ────────────────────────────
#
# One file per label set, appended to by every *Update measures* (`app/src/label_update.jl`) and read by
# Methods. Same directory and shape as the tracking journal (`tracking/track_correction.jl`). A project
# corrected in the old cockpit holds its ops here too (`label.merge` / `label.remove` / `label.split`).

using JSON3

# Both correction engines (this one and `tracking/track_correction.jl`) journal into this directory,
# so a future combined-history viewer reads one place. Defined here, the lower of the two layers.
corrections_dir(task_dir::AbstractString) = joinpath(task_dir, "corrections")
label_corrections_path(task_dir::AbstractString, value_name::AbstractString) =
    joinpath(corrections_dir(task_dir), "labels_" * string(value_name) * ".json")

"""
    load_label_corrections(task_dir, value_name) -> Dict

Read the journal (`{"valueName", "entries"}`) or return an empty one when absent. Never throws for a
missing file — an image with no prior corrections is the base case, not an error.
"""
function load_label_corrections(task_dir::AbstractString, value_name::AbstractString)::Dict{String,Any}
    path = label_corrections_path(task_dir, value_name)
    isfile(path) || return Dict{String,Any}("valueName" => String(value_name),
                                            "entries"   => Dict{String,Any}[])
    raw = JSON3.read(read(path, String), Dict{String,Any})
    get!(raw, "valueName", String(value_name))
    get!(raw, "entries", Dict{String,Any}[])
    raw
end

"""
    append_label_corrections!(task_dir, value_name, entries; run_id, by) -> String

Append `entries` to the journal and write it atomically. Each entry is stamped with `seq` (append
order across ALL runs, so replay is deterministic) and `runId` (the correction run that produced
it, so the history can be grouped), plus `by` — the profile that ran it. Returns the path.

Entries are the caller's shape and are not validated here: a journal write follows a successful update.
"""
function append_label_corrections!(task_dir::AbstractString, value_name::AbstractString,
                                   entries::AbstractVector; run_id = nothing, by = "")::String
    doc = load_label_corrections(task_dir, value_name)
    existing = collect(Dict{String,Any}, doc["entries"])
    seq = length(existing)
    for e in entries
        rec = Dict{String,Any}(string(k) => v for (k, v) in pairs(e))
        rec["seq"] = (seq += 1)
        isnothing(run_id) || (rec["runId"] = string(run_id))
        isempty(by) || (rec["by"] = string(by))   # the profile that ran the correction
        push!(existing, rec)
    end
    doc["entries"] = existing
    dir = corrections_dir(task_dir)
    isdir(dir) || mkpath(dir)
    path = label_corrections_path(task_dir, String(value_name))
    write_json_atomic(path, doc)
    path
end
