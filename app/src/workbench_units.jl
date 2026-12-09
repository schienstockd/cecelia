# The agent's units on a set's Workbench (docs/todo/WORKBENCH_PLAN.md → P2, Decisions 6 and 11).
#
# The agent ADDS plots to the Workbench of one named set, as `add_analysis_board` adds a board: create
# only, never a move, change or remove. Each add is appended to `{proj}/1/{setUid}/workbenchUnits.json`,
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
const WORKBENCH_SET_VIEWS = ("images", "runs")

const _WORKBENCH_UNITS_FILE = "workbenchUnits.json"
const _WORKBENCH_UNITS_LOCK = ReentrantLock()   # one read-append-write at a time, across sets

workbench_units_path(s::CciaSet) = joinpath(s._dir, _WORKBENCH_UNITS_FILE)

"""
    read_workbench_units(s::CciaSet) -> Vector{Any}

The agent's units on this set's Workbench, oldest first. Empty when none were added. An unreadable
file is an error, not an empty list: an add must not write over units it could not read.
"""
function read_workbench_units(s::CciaSet)
    f = workbench_units_path(s)
    isfile(f) || return Any[]
    d = read_state_json(f)   # names the file when it does not parse
    u = get(d, :units, nothing)
    u isa AbstractVector || error("$(f) has no `units` list")
    Any[x for x in u]
end

"""
    expand_workbench_units(proj, plots; pops = nothing, figures = nothing, image_uids = nothing,
                           resolved_pops = nothing) -> Vector{Dict}

Validate and expand the agent's plots into Workbench units, in order. A plot is a summary plot spec
id, one of `WORKBENCH_BOARD_VIEWS` (with the fields the board spec takes) or one of
`WORKBENCH_SET_VIEWS`. Throws `BoardSpecError` naming the bad value, before anything is written.
`pops` / `figures` / `image_uids` are injectable for tests, as in `expand_board`.
"""
function expand_workbench_units(proj::CciaProject, plots; pops = nothing, figures = nothing,
                                image_uids = nothing, resolved_pops = nothing)
    plots isa AbstractVector || throw(BoardSpecError("`plots` must be a list"))
    isempty(plots) && throw(BoardSpecError("add at least one plot"))
    specs = plot_spec_index()
    units = Vector{Any}(undef, length(plots))
    board = Any[]; at = Int[]
    for (i, p) in enumerate(plots)
        p isa AbstractDict || throw(BoardSpecError("plots[$i] must be an object"))
        key = _bs_str(get(p, :plot, get(p, "plot", get(p, :specId, get(p, "specId", nothing)))))
        key = get(BOARD_VIEW_ALIASES, key, key)
        if key in WORKBENCH_SET_VIEWS
            extra = setdiff(string.(keys(p)), ("plot", "specId"))
            isempty(extra) || throw(BoardSpecError(
                "plots[$i]: \"$key\" shows the set itself and takes no fields (got $(join(sort(extra), ", ")))"))
            units[i] = Dict{String,Any}("kind" => "interactive", "ref" => key, "state" => Dict{String,Any}())
        elseif haskey(specs, key) || key in WORKBENCH_BOARD_VIEWS
            push!(board, p); push!(at, i)
        elseif haskey(BOARD_VIEWS, key) || haskey(BOARD_VIEWS_UNSUPPORTED, key)
            throw(BoardSpecError("plots[$i]: \"$key\" is not offered on the Workbench. Views it offers: " *
                                 join((WORKBENCH_BOARD_VIEWS..., WORKBENCH_SET_VIEWS...), ", ") *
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
    Any[u for u in units]
end

"""
    append_workbench_units!(s::CciaSet, units; created_by = nothing) -> Vector{Dict}

Append expanded units to the set's list, each with a fresh `id`, an `at` time and the `createdBy`
stamp. Never touches an existing unit. Returns the units as written.
"""
function append_workbench_units!(s::CciaSet, units::AbstractVector; created_by = nothing)
    lock(_WORKBENCH_UNITS_LOCK) do
        have = read_workbench_units(s)
        at = iso_utc(Dates.now(Dates.UTC))   # the one ISO-8601 UTC format (task_outcomes.jl)
        added = Any[]
        for u in units
            d = Dict{String,Any}(string(k) => v for (k, v) in pairs(u))
            d["id"] = gen_uid()
            d["at"] = at
            created_by === nothing || (d["createdBy"] = created_by)
            push!(added, d)
        end
        write_json_atomic(workbench_units_path(s), Dict{String,Any}("units" => vcat(have, added)))
        added
    end
end
