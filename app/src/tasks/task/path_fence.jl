# ── Where a run Claude started may read or write on disk ─────────────────────
#
# A `filePath` / `dirPath` param is a path the backend opens as given: `segment.importLabels` reads its
# `labelsPath`, `exportImages.ome_tiff` creates and writes its `outDir`. From the GUI that is the point —
# the maintainer imports from ~/Downloads. From an agent driving the autonomous MCP server it is a way
# out of the project: an answer key, another run's files. So a run whose caller stamp says Claude
# (`caller["via"] == "claude"`, bound per request from the MCP's `X-Cecelia-Client` header and carried
# on every TaskRequest/ChainRequest — `caller_stamp()`) gets a fence; any other run gets none.
#
# The fence is the run's project folder, plus the default export folder: `outDir` left empty writes
# there anyway, so naming it adds no reach. docs/todo/SYNTHETIC_SCENARIOS_PLAN.md → Decision 4.

"""
    agent_path_fence(caller, project_dir) -> Union{Nothing,Vector{String}}

The folders a run's `filePath` / `dirPath` params must stay inside, or `nothing` (no fence) unless
`caller` — the run's `caller_stamp()` — says Claude started it.
"""
function agent_path_fence(caller::AbstractDict, project_dir::AbstractString)::Union{Nothing,Vector{String}}
    string(get(caller, "via", "")) == "claude" || return nothing
    String[project_dir, default_export_dir()]
end

# `p` made absolute with symlinks resolved as far as it exists — a destination may not exist yet, and a
# link inside the project must not count as inside when it points out of it.
function _resolved_path(p::AbstractString)::String
    head, tail = normpath(abspath(expand_user(p))), String[]
    while !ispath(head)
        up = dirname(head)
        up == head && return normpath(abspath(expand_user(p)))
        pushfirst!(tail, basename(head))
        head = up
    end
    joinpath(realpath(head), tail...)
end

# Refuses `value` for param `key` unless it sits inside a fence folder. Checked BEFORE any existence
# test, so the error does not say whether a path outside the fence exists.
function _check_path_fence(key, value::AbstractString, fence::Union{Nothing,Vector{String}})
    isnothing(fence) && return
    p = _resolved_path(value)
    any(root -> path_inside(_resolved_path(root), p; or_root = true), fence) && return
    throw(ParamValidationError("'$key' is outside this project: $value. A run Claude starts may only " *
                               "use paths under $(join(fence, " or "))."))
end
