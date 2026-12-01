# ── Lend the GPU — open viewers free their VRAM for an offline render ─────────
# A viewer holds its whole cache budget on the GPU (a 12 GB pick is 12 GB resident), and the offline
# movie renderer (`writers/render_animation_run.py`) needs room beside it — with a large cache, more
# than the card has left. So a movie render ASKS for the GPU:
#
#   `gpu:lend {leaseId, label}`  → every viewer window frees its renderer, says so on its canvas
#                                  ("GPU lent to …"), and acks on `/api/viewer/gpu-lend/ack`
#   `gpu:return`                 → the last lease is done; viewers rebuild after a short grace, so a
#                                  batch's next movie finds them still lent instead of mid-rebuild
#
# Leases nest (concurrent renders): `gpu:return` goes out only when the last one ends. A viewer opened
# DURING a lease reads `GET /api/viewer/gpu-lend` and starts lent. Stills are not lent for — one frame,
# and the viewer itself asks for them.

using JSON3

const _GPU_LEND_LOCK = ReentrantLock()
const _GPU_LEASES = Dict{String,String}()          # leaseId → label, oldest first by id
const _GPU_LEND_ACKS = Dict{String,Vector{Bool}}()  # leaseId → one entry per window that acked (true = it freed VRAM)
const _GPU_LEND_SEQ = Threads.Atomic{Int}(0)

# How long a render waits for the viewers' acks. No count of open viewers exists (a main window is a
# WS client too), so: up to `wait_s`, cut short once acks have stopped arriving for `quiet_s`.
const _GPU_LEND_WAIT_S = 1.5
const _GPU_LEND_QUIET_S = 0.3

function _gpu_lend_state()
    lock(_GPU_LEND_LOCK) do
        isempty(_GPU_LEASES) && return (; lent = false, label = "")
        (; lent = true, label = _GPU_LEASES[minimum(keys(_GPU_LEASES))])
    end
end

function _await_gpu_lend_acks(lid::AbstractString, wait_s::Real, quiet_s::Real; poll_s::Real = 0.05)
    deadline = time() + wait_s
    seen, last_change = 0, time()
    while time() < deadline
        n = lock(_GPU_LEND_LOCK) do; length(get(_GPU_LEND_ACKS, lid, Bool[])); end
        n != seen && (seen = n; last_change = time())
        seen > 0 && time() - last_change >= quiet_s && break
        sleep(poll_s)
    end
    lock(_GPU_LEND_LOCK) do; copy(get(_GPU_LEND_ACKS, lid, Bool[])); end
end

"""
    with_gpu_lent(f, label; on_log, wait_s, quiet_s)

Run `f()` with the GPU lent to it: every open viewer frees its renderer first and says so on its canvas
(`label` names the render), and rebuilds once the last lease ends. Logs how many windows gave theirs up.
"""
function with_gpu_lent(f::Function, label::AbstractString; on_log::Function = println,
                       wait_s::Real = _GPU_LEND_WAIT_S, quiet_s::Real = _GPU_LEND_QUIET_S)
    lid = string("gpu-", lpad(Threads.atomic_add!(_GPU_LEND_SEQ, 1), 8, '0'), "-", time_ns())
    lock(_GPU_LEND_LOCK) do
        _GPU_LEASES[lid] = String(label)
        _GPU_LEND_ACKS[lid] = Bool[]
    end
    try
        broadcast_ws(Dict{String,Any}("type" => "gpu:lend", "leaseId" => lid, "label" => String(label)))
        acks = _await_gpu_lend_acks(lid, wait_s, quiet_s)
        freed = count(acks)
        freed > 0 && on_log("[INFO] GPU lent: $(freed) viewer window$(freed == 1 ? "" : "s") freed " *
                            "$(freed == 1 ? "its" : "their") GPU memory for this render — " *
                            "$(freed == 1 ? "it reloads" : "they reload") when it finishes")
        f()
    finally
        last = lock(_GPU_LEND_LOCK) do
            delete!(_GPU_LEASES, lid); delete!(_GPU_LEND_ACKS, lid)
            isempty(_GPU_LEASES)
        end
        last && broadcast_ws(Dict{String,Any}("type" => "gpu:return"))
    end
end

"""
    GET /api/viewer/gpu-lend

Reply: `{ lent, label }` — whether an offline render holds the GPU now, and which. Read by a viewer
window as it opens, so one opened mid-render starts lent rather than taking the memory back.
"""
api_viewer_gpu_lend_get() = (200, JSON3.write(_gpu_lend_state()))

"""
    POST /api/viewer/gpu-lend/ack

Body: `{ leaseId, released }` — a viewer window has given up the GPU for that lease (`released` false
when it held none, e.g. already lent to the previous movie of a batch). Reply `{ ok }`; false for a
lease that has already ended.
"""
function api_viewer_gpu_lend_ack(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    lid = _wstr(body, :leaseId)
    isempty(lid) && return 400, JSON3.write((; error = "leaseId required"))
    released = get(body, :released, false) === true
    ok = lock(_GPU_LEND_LOCK) do
        haskey(_GPU_LEND_ACKS, lid) || return false
        push!(_GPU_LEND_ACKS[lid], released)
        true
    end
    200, JSON3.write((; ok))
end
