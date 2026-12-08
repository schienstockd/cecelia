# ── "Queue after": a chain node that waits for a run already going ────────────
#
# The ad-hoc case a template can't express: segmentation is already running on some images, and the
# user wants clustering to start when it finishes, without waiting by the screen to press Run. The
# runner sends a two-node chain built on the spot (never saved): an `after_live` node for the running
# function, then the follow-up. The barrier, failure propagation, cancel and the run record are the
# chain executor's own, so none of that is re-implemented here.
#
# An `after_live` node starts nothing. Per image it waits for two sets of runs of its `fn`:
#   - the ones queued or running in THIS process (the scheduler's `_TASKS`, the records the duplicate-run
#     guard reads), and
#   - the task ids the asker saw live on that image (`params["waitFor"]`: uid => ids), until each has a
#     banked outcome (`banked_task_outcome`). This covers the run this process cannot see — it is on the
#     task runner while the chain runs in the backend, or the other way round — and the run that ended
#     between the click and this check: both processes bank every task's outcome.
# Then it takes their outcome: any cancelled → NODE_CANCELLED, else any failed → NODE_FAILED, else
# NODE_DONE, so the follow-up is skipped on that image exactly as after an upstream step failed inside
# the chain. An image with nothing to wait for, here or on the chain's other images, is done at once.
#
# Once everything it waits for is over, it holds while a run of `fn` is still going on any OTHER image of
# the chain (local, or an id the asker saw there), then looks again for `grace` seconds: a sequential
# sweep sends its next value only after the previous one has ended on EVERY image, so an image that
# finishes a value early sits idle for as long as the slowest one takes — far longer than any grace — and
# the follow-up belongs after the last value. That includes an image with nothing of its own live at the
# click — it may be the one that finished the current value first. The outcome is still its own runs'
# only (none → done).
#
# "A run of `fn` still going" counts the OTHER process too (`_peer_live_runs_of`). A sweep's next value
# gets new task ids, which neither this process's `_TASKS` nor the click-time `waitFor` ids can hold: with
# the sweep on the runner and the chain in the backend (or the other way round), every image's wait ended
# once value 1 ended everywhere, and the follow-up ran on value 1's output while value 2 overwrote it.
# So each process installs how to read the other's live tasks (`set_peer_live_tasks!`): the backend asks
# the runner, the runner asks the backend. A run found there on this image counts toward the outcome
# when this process banked it (the backend banks every runner outcome it relays).
#
# The node fires NO chain events (`quiet`): the run it waits for already has its own row on the task
# rail; a `chain:node:*` frame under its task id would list that work twice and bank its outcome twice.
# What the node did is in run.json.

const _AFTER_LIVE_GRACE = 2.0   # seconds; a sequential sweep's next value lands well within it

# The runs of `fun` queued or running on `uid` in this process, oldest first.
function _live_runs_of(fun::AbstractString, uid::AbstractString)::Vector{TaskRecord}
    rs = lock(_TASKS_LOCK) do
        TaskRecord[r for r in values(_TASKS)
                   if _is_active(r) && r.fun_name == fun && uid in r.image_uids]
    end
    sort!(rs; by = r -> r.queued_at)
end

# How to read the OTHER process's queued/running tasks: a zero-arg function returning `/api/tasks` rows
# (parsed JSON: "id", "fun_name", "status", "image_uid", "image_uids"), or `nothing` when there is no
# other process. Unset (REPL, tests, a backend with the runner off) → nothing to ask.
const _PEER_LIVE_TASKS   = Ref{Union{Function,Nothing}}(nothing)
const _PEER_SNAPSHOT     = Ref{Tuple{Float64,Float64,Vector{Any}}}((-Inf, -Inf, Any[]))   # (asked, answered, rows)
const _PEER_SNAPSHOT_LOCK = ReentrantLock()
const _PEER_SNAPSHOT_TTL = 0.4   # seconds; every waiting image polls, the peer is asked once per poll
const _PEER_STALE_AFTER  = 30.0  # seconds a peer may fail to answer before its last rows stop counting

"""
    set_peer_live_tasks!(f)

Install how this process reads the other one's live tasks for a "Queue after" wait (see
`chain/after_live.jl`): the API server passes a reader of the runner's `/api/tasks`, the runner one of the
backend's. `nothing` uninstalls.
"""
function set_peer_live_tasks!(f::Union{Function,Nothing})
    _PEER_LIVE_TASKS[] = f
    lock(() -> (_PEER_SNAPSHOT[] = (-Inf, -Inf, Any[])), _PEER_SNAPSHOT_LOCK)
    nothing
end

# The peer's live rows, cached briefly. A read that fails keeps the last rows it answered with for
# `_PEER_STALE_AFTER`: a peer busy with a segmentation or a GC pause can miss a 2 s timeout, and reading
# that as "idle" would end the wait between two sweep values. Past that the peer is taken as gone (the
# runner keeps its queue in memory) and holds nothing — holding on it would stall the chain forever.
# A code bug in the reader (`_is_probe_code_bug`) is rethrown, never read as "idle".
function _peer_snapshot(; now::Float64 = time())::Vector{Any}
    f = _PEER_LIVE_TASKS[]
    isnothing(f) && return Any[]
    lock(_PEER_SNAPSHOT_LOCK) do
        asked, answered, rows = _PEER_SNAPSHOT[]
        now - asked < _PEER_SNAPSHOT_TTL && return rows
        fresh = try
            r = Base.invokelatest(f)
            isnothing(r) ? Any[] : collect(Any, r)
        catch e
            _is_probe_code_bug(e) && rethrow()
            @debug "Queue after: could not read the other process's tasks" exception = e
            nothing
        end
        if !isnothing(fresh)
            answered, rows = now, fresh
        elseif now - answered >= _PEER_STALE_AFTER
            rows = Any[]
        end
        _PEER_SNAPSHOT[] = (now, answered, rows)
        rows
    end
end

_peer_field(t, k::String) = t isa AbstractDict ? get(t, k, get(t, Symbol(k), nothing)) :
                            hasproperty(t, Symbol(k)) ? getproperty(t, Symbol(k)) : nothing

# The ids of the runs of `fun` queued or running on `uid` in the OTHER process.
function _peer_live_runs_of(fun::AbstractString, uid::AbstractString)::Vector{String}
    out = String[]
    for t in _peer_snapshot()
        string(something(_peer_field(t, "fun_name"), "")) == fun || continue
        string(something(_peer_field(t, "status"), "")) in ("queued", "running") || continue
        uids = something(_peer_field(t, "image_uids"), Any[])
        on   = uid in string.(uids) || string(something(_peer_field(t, "image_uid"), "")) == uid
        on && push!(out, string(something(_peer_field(t, "id"), "")))
    end
    out
end

# The task ids the asker saw live on `uid` (`params["waitFor"]`).
function _after_live_expected(params::AbstractDict, uid::AbstractString)::Vector{String}
    w = get(params, "waitFor", nothing)
    w isa AbstractDict || return String[]
    ids = get(w, uid, get(w, Symbol(uid), String[]))
    String[string(i) for i in ids]
end

# The node's outcome from the terminal statuses ("done" | "failed" | "cancelled") it waited for.
function _after_live_status(statuses)::ChainNodeStatus
    any(==("cancelled"), statuses) && return NODE_CANCELLED
    any(==("failed"), statuses)    && return NODE_FAILED
    NODE_DONE
end

"""
Wait for the runs of `node.fn` on `image_uid` (see the header) and record their outcome as the node's.
Polls: a `TaskRecord` has no condition to wait on, and an outcome arrives as a banked row. A chain cancel
stops the WAIT, never the run waited for, which is not the chain's to kill.
"""
function _await_live_runs!(run::ChainRun, node::ChainNode, image_uid::String,
                           effective_params::Dict{String,Any};
                           on_log::Function, is_cancelled::Function, pollint::Real = 0.5,
                           grace::Real = _AFTER_LIVE_GRACE)
    fun      = try _fun_name_from_task(_task_from_fun_name(node.fn)) catch; node.fn end
    expected = _after_live_expected(effective_params, image_uid)
    say(line) = Base.invokelatest(on_log, "[$image_uid/$(node.id)] $line")
    seen     = Dict{String,TaskRecord}()        # local runs, by id
    unseen() = String[i for i in expected if !haskey(seen, i) && isnothing(banked_task_outcome(i))]
    look!()  = (for r in _live_runs_of(fun, image_uid); seen[r.id] = r; end)
    elsewhere = Set{String}()                   # this image's runs found in the other process, by id
    there!() = (ids = _peer_live_runs_of(fun, image_uid); union!(elsewhere, ids); !isempty(ids))
    busy()   = any(_is_active, values(seen)) || !isempty(unseen()) || there!()
    peers    = String[u for u in run.image_uids if u != image_uid]
    peer_ids = unique!(reduce(vcat, (_after_live_expected(effective_params, u) for u in peers); init = String[]))
    peer_busy() = any(u -> !isempty(_live_runs_of(fun, u)) || !isempty(_peer_live_runs_of(fun, u)), peers) ||
                  any(i -> isnothing(banked_task_outcome(i)), peer_ids)
    holding() = busy() || peer_busy()

    look!()
    if !holding()
        isempty(expected) && say("[INFO] Nothing of $(node.fn) running on this image — going on")
    else
        local_ids = [r.id for r in sort!(collect(values(seen)); by = r -> r.queued_at)]
        pending   = unseen()
        _update_node_state!(run, image_uid, node.id; status = NODE_RUNNING, quiet = true,
                            task_id = !isempty(local_ids) ? first(local_ids) :
                                      !isempty(pending)   ? first(pending)   :
                                      !isempty(elsewhere) ? minimum(elsewhere) : nothing)
        say(busy() ? "[INFO] Waiting for $(node.fn) already going on this image" :
                     "[INFO] Waiting for $(node.fn) still going on other images")
        while !is_cancelled()
            while holding() && !is_cancelled()
                sleep(pollint); look!()
            end
            t0 = time()   # a sequential sweep's next value starts only once the previous ends everywhere
            while time() - t0 < grace && !is_cancelled() && !holding()
                sleep(pollint); look!()
            end
            holding() || break
        end
    end
    # an expected id this process never saw and has no outcome for can only be one cut short by a cancel
    statuses = vcat(String[string(r.status) for r in values(seen)],
                    String[something(banked_task_outcome(i), "cancelled") for i in expected if !haskey(seen, i)],
                    String[o for o in (banked_task_outcome(i) for i in elsewhere
                                       if !(i in expected) && !haskey(seen, i)) if !isnothing(o)])
    status = is_cancelled() ? NODE_CANCELLED : _after_live_status(statuses)
    isempty(statuses) || say("[INFO] $(node.fn) finished: $(string(status))")
    _update_node_state!(run, image_uid, node.id; status, quiet = true,
                        params_hash = status == NODE_DONE ? _params_hash(effective_params) : nothing)
    status
end
