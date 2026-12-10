# Stopping work for a client that has gone (`_with_client_watch`, api/src/server.jl): a handler on a
# cancellable route sees `Cecelia.request_cancelled()` turn true when an HTTP/1 client closes the
# connection mid-request, and a keep-alive connection whose requests finish normally still serves the
# next request — the watcher was woken and its read deadline cleared. Exercised over a REAL listener
# and a raw socket, because the watcher reaches HTTP.jl internals (`stream.tracked.conn`) that only a
# real connection has; an HTTP.jl upgrade that moves them fails here, not silently in the app.
using Sockets

# The production order: read the body, then the handler under the watch, then the response.
function _cancel_test_server(work::Function)
    HTTP.listen!("127.0.0.1", 0) do stream
        read(stream)
        path = HTTP.URI(stream.message.target).path
        out = _with_client_watch(work, stream, path)
        HTTP.setstatus(stream, 200)
        HTTP.setheader(stream, "Content-Length" => string(ncodeunits(out)))
        HTTP.startwrite(stream)
        write(stream, out)
    end
end

_raw_post(path) = "POST $path HTTP/1.1\r\nHost: x\r\nContent-Type: application/json\r\nContent-Length: 2\r\n\r\n{}"

# Read one response with a Content-Length body off a raw socket; returns its body.
function _read_raw_response(sock)
    head = ""
    while !endswith(head, "\r\n\r\n")
        eof(sock) && error("the server closed the connection")
        head *= String(read(sock, 1))
    end
    m = match(r"(?i)content-length:\s*(\d+)", head)
    String(read(sock, parse(Int, m.captures[1])))
end

# Poll the request's check for up to `secs`; :cancelled or :timeout.
_wait_cancelled(secs) = () -> begin
    t0 = time()
    while time() - t0 < secs
        Cecelia.request_cancelled() && return "cancelled"
        sleep(0.02)
    end
    "timeout"
end

@testset "client cancel — a handler sees an HTTP/1 client hang up" begin
    seen = Channel{String}(4)
    srv = _cancel_test_server(() -> (r = _wait_cancelled(10)(); put!(seen, r); r))
    try
        sock = Sockets.connect("127.0.0.1", Int(HTTP.port(srv)))
        write(sock, _raw_post("/api/plot_data"))
        sleep(0.3)                                    # the handler is running, the watcher parked
        close(sock)
        t0 = time()
        @test take!(seen) == "cancelled"
        @test time() - t0 < 5                          # seen promptly, not at the 10 s poll limit
    finally
        close(srv)
    end
end

@testset "client cancel — keep-alive requests still work after the watcher stops" begin
    srv = _cancel_test_server(() -> (sleep(0.3); Cecelia.request_cancelled() ? "cancelled" : "done"))
    try
        sock = Sockets.connect("127.0.0.1", Int(HTTP.port(srv)))
        for _ in 1:3                                   # one connection, three requests in turn
            write(sock, _raw_post("/api/plot_data"))
            @test _read_raw_response(sock) == "done"
        end
        close(sock)
    finally
        close(srv)
    end
end

@testset "client cancel — routes off the list are never cancelled" begin
    @test !("/api/gating/pop/add-gate" in _CANCELLABLE_ROUTES)   # a write must not stop halfway
    seen = Channel{String}(4)
    srv = _cancel_test_server(() -> (r = _wait_cancelled(1.5)(); put!(seen, r); r))
    try
        sock = Sockets.connect("127.0.0.1", Int(HTTP.port(srv)))
        write(sock, _raw_post("/api/other"))
        sleep(0.3)
        close(sock)
        @test take!(seen) == "timeout"
    finally
        close(srv)
    end
end

@testset "client cancel — the check: false outside a request, bound per request" begin
    @test !Cecelia.request_cancelled()
    @test Cecelia.with_request_cancel(Cecelia.request_cancelled, () -> true)
    @test_throws Cecelia.RequestCancelledError Cecelia.with_request_cancel(Cecelia.check_request_cancelled, () -> true)
    # the binding reaches a task the handler spawns
    @test Cecelia.with_request_cancel(() -> fetch(Threads.@spawn Cecelia.request_cancelled()), () -> true)
end
