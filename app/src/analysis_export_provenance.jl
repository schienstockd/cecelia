# ── Board export provenance (docs/ANALYSIS.md → Export) ───────────────────────────────────────────
#
# The record an exported board figure carries (PDF document info / SVG <metadata>): which code, which
# images, which populations (and the gate files that define them), and which runs made what the board
# shows. The figure is what leaves the lab, so it has to say where it came from without the project.
#
# The runs are the board-scoped parameter table's rows (`history_params_table` with the board's
# populations + cluster run) — the same cut the Parameters CSV uses, so the figure and its CSV can never
# name different runs. Read-only. The export time and the board titles are added by the client, which
# assembles one record across boards (`frontend/src/utils/boardProvenance.ts`).

"""
    board_export_provenance(proj, image_uids; pops, cluster_runs) -> Dict

What one board shows, for an exported figure: `ceceliaVersion`, `ceceliaCommit` (`""` for a release), `project` `{uid, name}`, `images`
`[{uid, name}]`, `populations` `[{key, popType, valueName, pop, gateFiles}]` (`gateFiles` = the
project-relative gating sidecars that define the population, one per image that has one — a co-clustered
sibling's when the segmentation borrows its cluster map (`pop_tree_sidecar`); empty for a
`labels` key, which draws the objects themselves) and `runs` — the board-scoped parameter-table rows
as they are (`history_params_table`: step, task, output, relation, images, lastRun, taskIds,
changedFromDefault, conflicts, note), so the client can compare them with the board's frozen snapshot.
`designs` — the experiment design of each set holding these images (`board_designs`), so a figure says
which design it was drawn under and a reader can tell when that design has changed since.
"""
function board_export_provenance(proj::CciaProject, image_uids::Vector{String};
                                 pops::AbstractVector = String[],
                                 cluster_runs::AbstractVector = String[])::Dict{String,Any}
    imgs = CciaImage[]
    for uid in image_uids
        img = try init_object(proj.uid, uid) catch; nothing end
        img isa CciaImage && push!(imgs, img)
    end
    populations = Any[]
    for k in unique(String.(pops))
        t = _parse_tkey(k)
        files = String[]
        if t.popType != "labels" && !isempty(t.valueName)
            for img in imgs
                p = pop_tree_sidecar(img, t.valueName; pop_type = t.popType)
                p === nothing || push!(files, replace(relpath(p, proj.root), '\\' => '/'))
            end
        end
        push!(populations, Dict{String,Any}("key" => k, "popType" => t.popType, "valueName" => t.valueName,
                                            "pop" => t.pop, "gateFiles" => files))
    end
    runs = history_params_table(proj, image_uids; pops = String.(pops), cluster_runs = String.(cluster_runs))
    Dict{String,Any}(
        "ceceliaVersion" => (try cecelia_version() catch; "" end),
        "ceceliaCommit" => (try cecelia_commit(; fresh = true) catch; "" end),   # the code that drew it, not one cached before a pull
        "project" => Dict{String,Any}("uid" => proj.uid, "name" => proj.name),
        "images" => Any[_provenance_image(proj, img) for img in imgs],
        "populations" => populations,
        "runs" => runs,
        "designs" => board_designs(proj, image_uids))
end

# One image in the record: uid, name, and where its data came from when that is recorded
# (`data_source_reply`: the image's own source, else its set's), so a figure of someone else's images
# carries their citation.
function _provenance_image(proj::CciaProject, img::CciaImage)::Dict{String,Any}
    d = Dict{String,Any}("uid" => img.uid, "name" => img.name)
    src = data_source_reply(proj, img)
    src === nothing || (d["dataSource"] = src)
    d
end

"""
    board_designs(proj, image_uids) -> Vector{Dict}

The experiment design of every set that holds one of these images and has a design, in the project's
set order: `{setUid, setName, version, hash, mode, status, group, parents}` (`version` and `hash` from
the set's design history, `experiment_design_version` / `experiment_design_hash`). A figure records it;
a later reader compares the hash with today's to see whether the design changed since
(docs/todo/EXPERIMENT_DESIGN_PLAN.md, T6).
"""
function board_designs(proj::CciaProject, image_uids::AbstractVector)::Vector{Dict{String,Any}}
    want = Set(String.(image_uids))
    out = Dict{String,Any}[]
    for s in sets(proj)
        any(in(want), s.image_uids) || continue
        d = experiment_design(s)
        d === nothing && continue
        push!(out, Dict{String,Any}("setUid" => s.uid, "setName" => s.name,
            "version" => experiment_design_version(s), "hash" => experiment_design_hash(d),
            "mode" => string(d.mode), "status" => string(d.status), "group" => d.group, "parents" => d.parents))
    end
    out
end

"""
    gate_file_edits(proj | project_root, files, since; local_offset) -> Vector{Dict}

For each gating sidecar a board record names (`gateFiles`, project-relative), whether its gate changed
after `since` (a UTC `DateTime`: the figure's export time, or the board's frozen-parameters time). Read
from the append-only gate history beside the sidecar (`gating/popmanager/history.jl`), so a cosmetic
write (colour, show) does not count. One `{file, status, edits, lastAt}` per file, in order:

- `edited`: `edits` history entries after `since`; `lastAt` the newest (`iso_utc`).
- `unchanged`: no history entry after `since`, or no history and the sidecar not written since.
- `unknown`: no history, and the sidecar was written after `since` (a project from before gate
  history, or a cosmetic write: it can't tell which).
- `missing`: the sidecar is gone.
- `invalid`: not a gating sidecar inside this project; never read.

History `at` is local wall time; `local_offset` (local − UTC) converts it, the CURRENT offset, so an
edit across a DST change can be off by an hour.
"""
gate_file_edits(proj::CciaProject, files::AbstractVector, since::DateTime; kw...) =
    gate_file_edits(proj.root, files, since; kw...)
function gate_file_edits(project_root::AbstractString, files::AbstractVector, since::DateTime;
                         local_offset::Dates.Period = round(Dates.now() - Dates.now(Dates.UTC), Dates.Minute))
    root = normpath(project_root)
    out = Dict{String,Any}[]
    for f in String.(files)
        p = normpath(joinpath(root, f))
        ok = startswith(p, rstrip(root, ['/', '\\']) * Base.Filesystem.path_separator) &&
             endswith(p, ".json") && basename(dirname(p)) == "gating"
        if !ok
            push!(out, Dict{String,Any}("file" => f, "status" => "invalid", "edits" => 0, "lastAt" => ""))
            continue
        end
        if !isfile(p)
            push!(out, Dict{String,Any}("file" => f, "status" => "missing", "edits" => 0, "lastAt" => ""))
            continue
        end
        hist = gating_history_file(p)
        after = DateTime[]
        for e in read_jsonl(hist)
            at = try DateTime(string(get(e, "at", get(e, :at, "")))) - local_offset catch; nothing end
            at !== nothing && at > since && push!(after, at)
        end
        status = if !isempty(after)
            "edited"
        elseif isfile(hist) || Dates.unix2datetime(mtime(p)) <= since
            "unchanged"
        else
            "unknown"
        end
        push!(out, Dict{String,Any}("file" => f, "status" => status, "edits" => length(after),
                                    "lastAt" => isempty(after) ? "" : iso_utc(maximum(after))))
    end
    out
end
