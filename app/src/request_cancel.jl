# A request whose client has gone: the browser cancelled it (a newer request replaced it) or closed the
# page. The server binds a check per request (`api/src/server.jl` → `_with_client_watch`), and a long
# read stops at its next `check_request_cancelled()` instead of finishing work no one will receive.
# Outside a request (a task, the REPL, a test) the check is always false. A `ScopedValue`, so it reaches
# the handler's own `Threads.@spawn`s, like `RUN_USAGE` (run_usage.jl).
#
# Check only where stopping leaves nothing half-done: between reads, never between writes.

const REQUEST_CANCELLED = Base.ScopedValues.ScopedValue{Function}(Returns(false))

"""Thrown by `check_request_cancelled` — the request's client has gone; the server answers it with 499."""
struct RequestCancelledError <: Exception end

"""    with_request_cancel(f, cancelled::Function) — run `f` with `cancelled()` as the request's check."""
with_request_cancel(f::Function, cancelled::Function) =
    Base.ScopedValues.with(f, REQUEST_CANCELLED => cancelled)

"""    request_cancelled() -> Bool — has the current request's client gone?"""
request_cancelled()::Bool = REQUEST_CANCELLED[]()

"""    check_request_cancelled() — throw `RequestCancelledError` if the current request's client has gone."""
check_request_cancelled()::Nothing = (request_cancelled() && throw(RequestCancelledError()); nothing)
