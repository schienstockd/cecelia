# The agent's units on a set's summary canvases: the Workbench and every module page's canvas
# (docs/todo/WORKBENCH_PLAN.md → P2, Decisions 6 and 11; Step 1).
#
# The agent ADDS plots to one page's canvas of one named set, as `add_analysis_board` adds a board: create
# only, never a move or remove. A unit may name an earlier unit it `replaces` (a redraw): the open canvas
# then swaps that panel's plot in place, and an unplaced earlier unit is never placed. Each unit carries
# its `page` (absent = the Workbench, as every unit written before pages had none). Each add is appended to `{proj}/1/{setUid}/workbenchUnits.json`,
# a list the browser never writes. It is not the canvas layout (`moduleCanvases.json`), because that
# layout is rewritten whole by the browser's debounced autosave, so a unit written there could be erased
# by a stale tab's next save. The open Workbench places each unit it has not placed yet; from then on
# its position, and the user's remove, live in the layout as for any panel.
#
# A unit is a board slot, `{kind: "summary"|"interactive", ref, state}`, expanded and validated by the
# Analysis board's own expander (`expand_board`), so a plot the agent can put on a board it can put
# here, with the same checks and the same errors. Only the views the Workbench offers are accepted
# (the `workbench` flag in `frontend/src/components/canvas/interactiveViews.ts`).

# Views the Workbench canvas renders (interactiveViews.ts, `workbench: true`) that a spec can name.
# `flowMetrics` is workbench-flagged but needs a model picked in the vault (BOARD_VIEWS_UNSUPPORTED).
const WORKBENCH_BOARD_VIEWS = ("gatingStrategy", "figure", "trackPaths", "trackDiagnostics",
                               "motifCards", "hmmStateCards", "popPositions")
# The Workbench's own views: they show the set itself and take no fields.
const WORKBENCH_SET_VIEWS = ("runs",)
# Views the Workbench no longer has, with why: an add naming one is refused with that reason.
const WORKBENCH_RETIRED_VIEWS = Dict("images" => "the Workbench page lists the set's images in its own image table, where the user selects them")
# The Workbench's own views that take a field or two (`_workbench_own_unit`): one image's population tree
# (`image`, `popType`), one kept analysis run's tables and figures (`name`, `run`, `file`), and one figure or
# table from the agent's scratch, shown as not kept (`file`, `title`; docs/todo/SCRATCH_VIEWS_PLAN.md S1).
const WORKBENCH_OWN_VIEWS = ("populations", "analysis", "scratch")
const _WORKBENCH_OWN_FIELDS = Dict("populations" => ("image", "popType"), "analysis" => ("name", "run", "file"),
                                   "scratch" => ("file", "title"))

# The page a unit goes to: the Workbench, or a module page's summary canvas, named by its module key
# (`segment`, `phenotype`, `behaviourAnalysis`, `spatialAnalysis`, a custom module's category: the
# `module` the plot registry files a spec under). A module page takes its own summary plots only, the ones
# its "+ Plot" picker offers (`GET /api/plots/definitions?module=`); its interactive views stay on the
# Workbench (their per-page lists live only in the frontend's interactiveViews.ts).
const WORKBENCH_PAGE = "workbench"

"""
    canvas_pages() -> Vector{String}

Every page a unit can go to: the Workbench, then each module the plot registry files a spec under.
"""
function canvas_pages()
    pages = String[]
    for spec in plot_specs()
        m = get(spec, "module", nothing)
        m isa AbstractString && !isempty(m) && push!(pages, String(m))
        mods = get(spec, "modules", nothing)
        mods isa AbstractDict && append!(pages, String.(string.(keys(mods))))
    end
    vcat([WORKBENCH_PAGE], sort!(unique!(filter(!=(WORKBENCH_PAGE), pages))))
end

const _WORKBENCH_UNITS_FILE = "workbenchUnits.json"
const _WORKBENCH_UNITS_LOCK = ReentrantLock()   # one read-append-write at a time, across sets

workbench_units_path(s::CciaSet) = joinpath(s._dir, _WORKBENCH_UNITS_FILE)

unit_page(u) = (p = get(u, "page", get(u, :page, nothing)); p isa AbstractString && !isempty(p) ? String(p) : WORKBENCH_PAGE)

"""
    read_workbench_units(s::CciaSet; page = nothing) -> Vector{Any}

The agent's units on this set's canvases, oldest first; with `page`, only that page's (a unit with no
`page` is the Workbench's). Empty when none were added. An unreadable file is an error, not an empty
list: an add must not write over units it could not read.
"""
function read_workbench_units(s::CciaSet; page::Union{AbstractString,Nothing} = nothing)
    all = _read_all_units(s)
    page === nothing ? all : Any[u for u in all if unit_page(u) == page]
end

_read_all_units(s::CciaSet) = _read_units_file(s).units

# The file's three add-only lists: `units` (each one a board slot), `kept` (one record per figure of a
# parked or resolved thread, docs/todo/WORKBENCH_ROUNDS_PLAN.md → Decision 9) and `links` (a unit put in
# a thread after it was added, Decision 11).
const _WORKBENCH_UNIT_LISTS = ("units", "kept", "links")

function _read_units_file(s::CciaSet)
    f = workbench_units_path(s)
    out = (units = Any[], kept = Any[], links = Any[])
    isfile(f) || return out
    d = read_state_json(f)   # names the file when it does not parse
    u = get(d, :units, nothing)
    u isa AbstractVector || error("$(f) has no `units` list")
    append!(out.units, u)
    for k in (:kept, :links)
        v = get(d, k, nothing)
        v isa AbstractVector && append!(out[k], v)
    end
    out
end

"""
    update_workbench_units!(f, s::CciaSet)

The one read-modify-write of a set's `workbenchUnits.json`, under `_WORKBENCH_UNITS_LOCK`: `f(lists)`
gets its lists (`lists.units`, `lists.kept`, `lists.links`, each a `Vector{Any}`), appends to them in
place and returns a result, which this returns once all three are written back. Every writer goes
through here, so no write drops another's records.
"""
function update_workbench_units!(f, s::CciaSet)
    lock(_WORKBENCH_UNITS_LOCK) do
        lists = _read_units_file(s)
        result = f(lists)
        out = Dict{String,Any}("units" => lists.units)
        for k in ("kept", "links")
            isempty(lists[Symbol(k)]) || (out[k] = lists[Symbol(k)])
        end
        write_json_atomic(workbench_units_path(s), out)
        result
    end
end

"""
    read_workbench_kept(s::CciaSet) -> Vector{Any}

The kept-figure records of this set's units, oldest first: `{unitId, entryId, captureId}` for a figure
copied into a capture when its thread was parked or resolved, `{unitId, entryId, reason}` for one that
could not be (gone, redrawn since, not a picture, too large). Empty when none.
"""
read_workbench_kept(s::CciaSet) = _read_units_file(s).kept

"""
    read_workbench_links(s::CciaSet) -> Vector{Any}

The thread links of this set's units, oldest first: `{unitId, entryId, section, at}`, each putting a
unit added before its thread existed into a section of an entry (WORKBENCH_ROUNDS Decision 11).
"""
read_workbench_links(s::CciaSet) = _read_units_file(s).links

"""
    workbench_unit_thread(u, links; exists = _ -> true) -> Union{Nothing,Tuple{String,String}}

A unit's thread `(entryId, section)`: its own `entry` / `section` if `exists(entry)`, else its newest
`links` record whose entry exists; `nothing` when neither does (a deleted entry is no thread).
"""
function workbench_unit_thread(u, links; exists = _ -> true)
    e = _rec(u, "entry")
    !isempty(e) && exists(e) && return (e, _rec(u, "section"))
    id = _rec(u, "id")
    for lk in Iterators.reverse(links)
        _rec(lk, "unitId") == id || continue
        le = _rec(lk, "entryId")
        !isempty(le) && exists(le) && return (le, _rec(lk, "section"))
    end
    nothing
end

"""
    link_workbench_units!(s::CciaSet, links; exists = _ -> true) -> Vector{Dict}

Put units already on this set into a thread: each `(unitId, entryId, section)` becomes a `links` record
with the time it was made, unless the unit already resolves to that section (`workbench_unit_thread`).
Throws `BoardSpecError` naming a unit id this set does not hold, before writing. Returns the records
added (WORKBENCH_ROUNDS Decision 11: units are add-only, so a later thread is a link, not an edit).
"""
function link_workbench_units!(s::CciaSet, links; exists = _ -> true)
    update_workbench_units!(s) do lists
        byid = Dict(_rec(u, "id") => u for u in lists.units)
        at = iso_utc(Dates.now(Dates.UTC))
        new = Dict{String,Any}[]
        for (i, (uid_, entry, section)) in enumerate(links)
            u = get(byid, String(uid_), nothing)
            u === nothing && throw(BoardSpecError("links[$i]: no unit \"$uid_\" on this set"))
            workbench_unit_thread(u, vcat(lists.links, new); exists) == (entry, section) && continue
            push!(new, Dict{String,Any}("unitId" => String(uid_), "entryId" => String(entry),
                                        "section" => String(section), "at" => at))
        end
        append!(lists.links, new)
        new
    end
end

"""
    expand_workbench_units(proj, plots; page = "workbench", pops = nothing, figures = nothing,
                           image_uids = nothing, resolved_pops = nothing) -> Vector{Dict}

Validate and expand the agent's plots into units for `page`, in order. On the Workbench a plot is a
summary plot spec id, one of `WORKBENCH_BOARD_VIEWS` (with the fields the board spec takes) or one of
`WORKBENCH_SET_VIEWS` / `WORKBENCH_OWN_VIEWS`; on a module page only a summary plot that page offers,
with a popType it offers. A plot's `replaces` (an earlier unit's id) is kept on its unit, unchecked
here (`append_workbench_units!` checks it). Throws `BoardSpecError` naming the bad value, before
anything is written. `pops` / `figures` / `image_uids` are injectable for tests, as in `expand_board`;
`kept` too (`[(name, run)]`, the finished kept analysis runs).
"""
function expand_workbench_units(proj::CciaProject, plots; page::AbstractString = WORKBENCH_PAGE,
                                pops = nothing, figures = nothing,
                                image_uids = nothing, resolved_pops = nothing, kept = nothing)
    plots isa AbstractVector || throw(BoardSpecError("`plots` must be a list"))
    isempty(plots) && throw(BoardSpecError("add at least one plot"))
    pages = canvas_pages()
    page in pages || throw(BoardSpecError("no page \"$page\". Pages: $(join(pages, ", "))"))
    specs = plot_spec_index()
    units = Vector{Any}(undef, length(plots))
    replaces = Vector{Any}(nothing, length(plots))
    named_pops = falses(length(plots)); named_pt = falses(length(plots))
    allow_pt = Vector{Any}(nothing, length(plots))
    board = Any[]; at = Int[]
    for (i, p0) in enumerate(plots)
        p0 isa AbstractDict || throw(BoardSpecError("plots[$i] must be an object"))
        r = get(p0, :replaces, get(p0, "replaces", nothing))
        r === nothing || r isa AbstractString || throw(BoardSpecError("plots[$i]: `replaces` must be a unit id (text)"))
        replaces[i] = r
        named_pops[i] = any(k -> string(k) == "pops", keys(p0))
        named_pt[i] = any(k -> string(k) == "popType", keys(p0))
        p = Dict{Any,Any}(k => v for (k, v) in pairs(p0) if string(k) != "replaces")
        key = _bs_str(get(p, :plot, get(p, "plot", get(p, :specId, get(p, "specId", nothing)))))
        key = get(BOARD_VIEW_ALIASES, key, key)
        if page != WORKBENCH_PAGE
            haskey(specs, key) || throw(BoardSpecError(
                "plots[$i]: \"$key\" is not a summary plot. The $page page takes its own summary plots " *
                "only; put views on the Workbench (page \"workbench\")"))
            on, allow = spec_on_page(specs[key], page)
            on || throw(BoardSpecError("plots[$i]: \"$key\" is not offered on the $page page" *
                (begin
                    there = [pg for pg in pages if pg != WORKBENCH_PAGE && spec_on_page(specs[key], pg)[1]]
                    isempty(there) ? "" : "; it is on $(join(there, ", ")) and the Workbench"
                end)))
            allow_pt[i] = allow
            push!(board, p); push!(at, i)
            continue
        end
        if haskey(WORKBENCH_RETIRED_VIEWS, key)
            throw(BoardSpecError("plots[$i]: \"$key\" is not a Workbench unit: $(WORKBENCH_RETIRED_VIEWS[key])"))
        elseif key in WORKBENCH_SET_VIEWS
            extra = setdiff(string.(keys(p)), ("plot", "specId"))
            isempty(extra) || throw(BoardSpecError(
                "plots[$i]: \"$key\" shows the set itself and takes no fields (got $(join(sort(extra), ", ")))"))
            units[i] = Dict{String,Any}("kind" => "interactive", "ref" => key, "state" => Dict{String,Any}())
        elseif key in WORKBENCH_OWN_VIEWS
            units[i] = _workbench_own_unit(proj, key, p, i; image_uids, kept)
        elseif haskey(specs, key) || key in WORKBENCH_BOARD_VIEWS
            push!(board, p); push!(at, i)
        elseif haskey(BOARD_VIEWS, key) || haskey(BOARD_VIEWS_UNSUPPORTED, key)
            throw(BoardSpecError("plots[$i]: \"$key\" is not offered on the Workbench. Views it offers: " *
                                 join((WORKBENCH_BOARD_VIEWS..., WORKBENCH_SET_VIEWS..., WORKBENCH_OWN_VIEWS...), ", ") *
                                 ", and any summary plot (get_plot_catalogue)"))
        else
            push!(board, p); push!(at, i)   # unknown id: the board expander names it and lists the specs
        end
    end
    if !isempty(board)
        # One expansion for every plot, so populations / figures / images are read once. Errors name
        # `plots[j]` of this sub-list; map them back to the caller's index.
        layout = try
            expand_board(proj, "workbench", board; pops = pops, figures = figures,
                         image_uids = image_uids, resolved_pops = resolved_pops)
        catch e
            e isa BoardSpecError || rethrow()
            msg = replace(e.msg, r"plots\[(\d+)\]" => s -> "plots[$(at[parse(Int, s[7:end-1])])]")
            throw(BoardSpecError(msg))
        end
        for (j, i) in enumerate(at)
            units[i] = layout["contents"][j]
        end
    end
    for i in eachindex(units)
        allow = allow_pt[i]
        st = get(units[i], "state", nothing)
        pt = st isa AbstractDict ? get(st, "popType", nothing) : nothing
        inherit = replaces[i] !== nothing && !named_pops[i] && !named_pt[i]   # popType comes from the replaced unit
        (allow === nothing || inherit || !(pt isa AbstractString) || pt in allow) || throw(BoardSpecError(
            "plots[$i]: the $page page offers popType $(join(allow, ", ")) for \"$(units[i]["ref"])\", " *
            "not \"$pt\"; name one of those, or use the Workbench"))
        if page != WORKBENCH_PAGE || replaces[i] !== nothing
            units[i] = Dict{String,Any}(string(k) => v for (k, v) in pairs(units[i]))
            page != WORKBENCH_PAGE && (units[i]["page"] = String(page))
            replaces[i] === nothing || (units[i]["replaces"] = String(replaces[i]))
            # a redraw naming no populations draws the replaced unit's (`append_workbench_units!`)
            # (a summary plot: a view names its population its own way, `pop`, and keeps it)
            (replaces[i] !== nothing && !named_pops[i] && units[i]["kind"] == "summary") &&
                (units[i]["_inheritPops"] = named_pt[i] ? "sel" : "all")
        end
    end
    Any[u for u in units]
end

# A `populations`, `analysis` or `scratch` unit: its fields checked against the project, as panel state.
function _workbench_own_unit(proj::CciaProject, key::AbstractString, p::AbstractDict, i::Integer;
                             image_uids = nothing, kept = nothing)
    field(k) = get(p, Symbol(k), get(p, k, nothing))
    allowed = _WORKBENCH_OWN_FIELDS[key]
    extra = setdiff(string.(keys(p)), ("plot", "specId", allowed...))
    isempty(extra) || throw(BoardSpecError(
        "plots[$i]: \"$key\" takes $(join(allowed, " and ")) (got $(join(sort(extra), ", ")))"))
    state = Dict{String,Any}()
    if key == "populations"
        img = field("image")
        if img !== nothing
            uids = image_uids === nothing ? _project_image_uids(proj) : image_uids
            (img isa AbstractString && img in uids) ||
                throw(BoardSpecError("plots[$i]: image \"$img\" is not an image of this project (list_images)"))
            state["imageUid"] = String(img)
        end
        pt = field("popType")
        if pt !== nothing
            pt in GATING_POP_TYPES || throw(BoardSpecError(
                "plots[$i]: popType \"$pt\" — the Populations unit shows $(join(GATING_POP_TYPES, " or "))"))
            state["popType"] = String(pt)
        end
    elseif key == "scratch"
        file, title = field("file"), field("title")
        file isa AbstractString || throw(BoardSpecError(
            "plots[$i]: \"scratch\" needs `file`, a figure, table or plot spec run_scratch wrote (its scratch_files_created)"))
        rel = scratch_relpath(proj.root, file)
        rel === nothing && throw(BoardSpecError(
            "plots[$i]: \"$file\" is not a figure, table or plot spec in this project's scratch/ " *
            "($(join(SCRATCH_SHOWN_EXT, ", ")); it must exist, and a link out of scratch/ is refused)"))
        state["file"] = rel
        state["sha256"] = _file_sha256(joinpath(proj.root, SCRATCH_DIR, rel))   # this version only
        title === nothing || (title isa AbstractString ? (state["title"] = String(title)) :
                              throw(BoardSpecError("plots[$i]: `title` must be text")))
    else
        state = kept_run_slot_state(kept === nothing ? finished_kept_runs(proj) : kept,
                                    field("name"), field("run"), field("file"), i)
    end
    Dict{String,Any}("kind" => "interactive", "ref" => key, "state" => state)
end

"""
    append_workbench_units!(s::CciaSet, units; created_by = nothing, thread = nothing, at = nothing,
                            backfill = nothing) -> Vector{Dict}

Append expanded units to the set's list, each with a fresh `id`, an `at` time and the `createdBy`
stamp. `thread` (`(entry, section)`, checked by the caller) puts every unit of this add in that
Blackboard entry's section: one add is one round of a thread (docs/todo/WORKBENCH_ROUNDS_PLAN.md →
Decision 3). `at` (ISO-8601 UTC) dates the add instead of now, and `backfill` (`{session, call}`) marks
units a transcript backfill added: both for `workbench_backfill.py` only (Decision 11), never an agent's
add. Never touches an existing unit. A unit's `replaces` must name an earlier unit of the same plot
(`kind` and `ref`) on the same page that no other unit replaces yet (a redraw replaces the latest, so a canvas never has two claims on one
panel); throws `BoardSpecError` otherwise, before writing. Returns the units as written.
"""
function append_workbench_units!(s::CciaSet, units::AbstractVector; created_by = nothing,
                                 thread::Union{Nothing,Tuple{<:AbstractString,<:AbstractString}} = nothing,
                                 at::Union{Nothing,AbstractString} = nothing, backfill = nothing)
    update_workbench_units!(s) do lists
        have = lists.units
        byid = Dict(string(get(u, "id", get(u, :id, ""))) => u for u in have)
        taken = Set(string(r) for u in have for r in (get(u, "replaces", get(u, :replaces, nothing)),) if r !== nothing)
        for (i, u) in enumerate(units)
            r = get(u, "replaces", nothing)
            r === nothing && continue
            old = get(byid, r, nothing)
            old === nothing && throw(BoardSpecError("plots[$i]: `replaces` \"$r\" is not a unit you added to this set"))
            unit_page(old) == unit_page(u) || throw(BoardSpecError(
                "plots[$i]: `replaces` \"$r\" is on the $(unit_page(old)) page, not $(unit_page(u))"))
            ref_of(x) = (string(get(x, "kind", get(x, :kind, ""))), string(get(x, "ref", get(x, :ref, ""))))
            ref_of(old) == ref_of(u) || throw(BoardSpecError(
                "plots[$i]: `replaces` \"$r\" is a $(ref_of(old)[2]), not a $(ref_of(u)[2]); a redraw is the same " *
                "plot (add a different one without `replaces`)"))
            r in taken && throw(BoardSpecError(
                "plots[$i]: unit \"$r\" was already replaced; replace the unit that replaced it"))
            push!(taken, r)
            inh = get(u, "_inheritPops", nothing)
            if inh !== nothing
                # A summary redraw naming no `pops` takes the replaced unit's populations, and its popType
                # unless it names one: the expander gave it the spec's first popType, which may not reach
                # them, and the agent cannot see which panel shows its unit. The populations come over only
                # under the same popType. The open panel then keeps what it draws (`redrawState`).
                ost = get(old, "state", get(old, :state, nothing))
                nst = get(u, "state", nothing)
                if ost isa AbstractDict && nst isa AbstractDict
                    opt = get(ost, "popType", get(ost, :popType, nothing))
                    inh == "all" && opt !== nothing && (nst["popType"] = string(opt))
                    osel = get(ost, "sel", get(ost, :sel, nothing))
                    if opt !== nothing && get(nst, "popType", nothing) == string(opt)
                        u["inheritedPops"] = true   # the open panel keeps what it draws, the user's pick included
                        osel isa AbstractVector && (nst["sel"] = Any[string(x) for x in osel])
                    end
                end
            end
        end
        stamp = at === nothing ? iso_utc(Dates.now(Dates.UTC)) : String(at)   # the one ISO-8601 UTC format (task_outcomes.jl)
        added = Any[]
        for u in units
            d = Dict{String,Any}(string(k) => v for (k, v) in pairs(u) if string(k) != "_inheritPops")
            d["id"] = gen_uid()
            d["at"] = stamp
            created_by === nothing || (d["createdBy"] = created_by)
            thread === nothing || ((d["entry"], d["section"]) = (String(thread[1]), String(thread[2])))
            backfill === nothing || (d["backfill"] = backfill)
            push!(added, d)
        end
        append!(lists.units, added)
        added
    end
end

"""
    keep_workbench_figures!(proj_dir, sets, entry_id; write_capture, max_bytes, exists = _ -> true) -> Vector{Dict}

Keep the figures of a thread being parked or resolved (docs/todo/WORKBENCH_ROUNDS_PLAN.md → Decision 9):
every `scratch` unit of `sets` whose thread is `entry_id` (`workbench_unit_thread`, its own entry or a
link, with `exists` saying which entries are still there) and has no `kept` record yet is copied through
`write_capture(png_bytes, unit) -> captureId` and gets `{unitId, entryId, captureId}`. One that cannot
be gets `{unitId, entryId, reason}`, and keeps it: a file that is gone, or was redrawn since the unit
was added (its `sha256` no longer matches), stays that way. Only a PNG up to `max_bytes` is copied, the
form a capture holds. Returns the records this call added, across the sets.
"""
function keep_workbench_figures!(proj_dir::AbstractString, sets, entry_id::AbstractString;
                                 write_capture, max_bytes::Integer, exists = _ -> true)
    out = Dict{String,Any}[]
    for s in sets
        isfile(workbench_units_path(s)) || continue
        added = update_workbench_units!(s) do lists
            # a record per (unit, entry): a unit relinked after its entry was deleted is kept for its new
            # thread too, reusing the capture it already has rather than copying (or refusing) again
            done = Set((_rec(k, "unitId"), _rec(k, "entryId")) for k in lists.kept)
            captured = Dict(_rec(k, "unitId") => _rec(k, "captureId") for k in lists.kept if !isempty(_rec(k, "captureId")))
            new = Dict{String,Any}[]
            for u in lists.units
                th = workbench_unit_thread(u, lists.links; exists)
                th !== nothing && th[1] == entry_id || continue
                _rec(u, "ref") == "scratch" || continue
                id = _rec(u, "id")
                (isempty(id) || (id, entry_id) in done) && continue
                rec = Dict{String,Any}("unitId" => id, "entryId" => String(entry_id))
                r = haskey(captured, id) ? captured[id] : _keep_one(proj_dir, u, write_capture, max_bytes)
                r isa Tuple ? (rec["reason"] = r[2]) : (rec["captureId"] = r)
                push!(new, rec)
                push!(done, (id, String(entry_id)))
            end
            append!(lists.kept, new)
            new
        end
        append!(out, added)
    end
    out
end

# One unit's figure as a capture id, or `(:not_kept, reason)`.
function _keep_one(proj_dir, u, write_capture, max_bytes)
    st = get(u, "state", get(u, :state, nothing))
    st isa AbstractDict || return (:not_kept, "no scratch file")
    file = string(get(st, "file", get(st, :file, "")))
    h = get(st, "sha256", get(st, :sha256, nothing))
    f = scratch_file(proj_dir, file; sha256 = h isa AbstractString ? String(h) : nothing)
    if f === nothing
        return scratch_file(proj_dir, file) === nothing ? (:not_kept, "gone from scratch") :
                                                          (:not_kept, "redrawn since it was added")
    end
    endswith(lowercase(f), ".png") || return (:not_kept, "not a picture")
    filesize(f) > max_bytes && return (:not_kept, "over $(max_bytes ÷ (1024 * 1024)) MiB")
    id = write_capture(read(f), u)
    id isa AbstractString ? String(id) : (:not_kept, "could not be copied")
end

"""
    workbench_kept_captures(sets, entry_id) -> Vector{String}

The capture ids kept for `entry_id`'s figures across `sets`, oldest first: what the entry's
`attachments` must hold whatever a restore or revise writes (Decision 9).
"""
function workbench_kept_captures(sets, entry_id::AbstractString)
    out = String[]
    for s in sets, k in read_workbench_kept(s)
        _rec(k, "entryId") == entry_id || continue
        c = _rec(k, "captureId")
        isempty(c) || c in out || push!(out, c)
    end
    out
end

# A record's string field, from a fresh Dict (String keys) or a JSON3 read (Symbol keys); "" if absent.
_rec(d, k::String) = (v = get(d, k, get(d, Symbol(k), nothing)); v === nothing ? "" : string(v))
