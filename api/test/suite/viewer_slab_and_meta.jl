# Viewer slab + viewer meta (spatial audit LOD + labelDims) testsets — extracted from
# api/test/runtests.jl.
#
# Testsets covering the WebGPU-facing viewer endpoints:
#  - `API: viewer slab (voxels the GPU can upload without a transform)` — read_slab feeds
#    a WebGPU 3D texture directly; response body is copied to VRAM with no reshape.
#  - `API: viewer slab — XY tile + pyramid level (spatial audit Phase 2)`.
#  - `API: viewer meta — per-level shapes (spatial audit LOD)`.
#  - `API: viewer meta — labelDims lets the picker flag masks that dont fit`.
#  - `API: c-blosc runs without its global lock, and parallel reads match serial`.
#  - `API: decoded-chunk cache — …` (equality, eviction, invalidation, bypass, single-flight).
#
# No path expressions to rewrite. Extracted so runtests.jl contains only include lines +
# section-header comments — same shape as app/test/suite/*.jl.

@testset "API: viewer slab (voxels the GPU can upload without a transform)" begin
    # `read_slab` feeds a WebGPU 3D texture directly: the response body is copied to VRAM with no
    # reshape, so its linear order MUST be x-fastest, then y, then z. Every assertion here is about a
    # failure that is SILENT — a transposed or byte-swapped volume renders a plausible-looking image of
    # the wrong thing, and neither the route nor the browser can tell. See docs/todo/WEB_VIEWER_PLAN.md.
    #
    # The pattern is `x + 10y + 100z + 1000c + 10000t`, so every axis has its own decimal digit and any
    # swap between two of them is visible in a single voxel.
    val(x, y, z, c, t) = UInt16(x + 10y + 100z + 1000c + 10000t)
    axes_attr(names) = Dict("multiscales" => [Dict("axes" => [Dict("name" => n) for n in names])])

    # Store declared (t,c,z,y,x) in C-order → Zarr.jl presents it REVERSED, so Julia dims are x,y,z,c,t.
    function make_store(dir, c_axes, jdims, fill!)
        g = zgroup(Zarr.DirectoryStore(dir); attrs = axes_attr(c_axes))
        a = zcreate(UInt16, g, "0", jdims...; chunks = jdims)
        buf = zeros(UInt16, jdims...)
        fill!(buf)
        a[fill(Colon(), length(jdims))...] = buf
        dir
    end

    nt, nc, nz, ny, nx = 2, 2, 3, 4, 5
    mktempdir() do d
        p = make_store(joinpath(d, "std.ome.zarr"), ["t", "c", "z", "y", "x"],
                       (nx, ny, nz, nc, nt),
                       b -> for t in 1:nt, c in 1:nc, z in 1:nz, y in 1:ny, x in 1:nx
                           b[x, y, z, c, t] = val(x, y, z, c, t)
                       end)

        vol, sx, sy, sz = read_slab(p, 0, 1)          # t=0, c=1 (both 0-based)
        @test (sx, sy, sz) == (nx, ny, nz)
        @test vol[1, 1, 1] == val(1, 1, 1, 2, 1)
        @test vol[nx, ny, nz] == val(nx, ny, nz, 2, 1)
        # x and y are DIFFERENT lengths here on purpose — a square frame hides a transpose.
        @test vol[2, 3, 1] == val(2, 3, 1, 2, 1)

        # THE upload contract: the first `nx` elements of the flat body must walk x, not y or z.
        @test vec(vol)[1:nx] == [val(x, 1, 1, 2, 1) for x in 1:nx]
        @test vec(vol)[nx + 1] == val(1, 2, 1, 2, 1)              # then y
        @test vec(vol)[nx * ny + 1] == val(1, 1, 2, 2, 1)         # then z

        # …and the wire bytes are little-endian pairs of exactly that, nothing padded or reordered.
        bytes = with_slab_bytes(copy, vol)
        @test length(bytes) == nx * ny * nz * 2
        @test bytes[1] == UInt8(val(1, 1, 1, 2, 1) % 256)
        @test bytes[2] == UInt8(val(1, 1, 1, 2, 1) ÷ 256)

        # t is honoured (0-based → 1-based) rather than silently always frame 1
        @test read_slab(p, 1, 0)[1][1, 1, 1] == val(1, 1, 1, 1, 2)

        # ── One z plane (the 2D view) ───────────────────────────────────────────────────
        # This is the view a timecourse is actually watched in, and the ONLY one that plays: on Dml3RG a
        # plane timepoint is 8.8 MB against 326 MB, so the whole 181-frame movie is 1.59 GB and fits in
        # VRAM. It shares `read_slab` with the volume deliberately — a scalar z drops the dim exactly as
        # t and c do — so there is no second reader to disagree about axis order.
        pv, px, py, pz = read_slab(p, 0, 1; z = 2)      # 0-based z → the THIRD plane
        @test (px, py, pz) == (nx, ny, 1)               # reports depth 1, not the stack's depth
        @test ndims(pv) == 2
        @test pv[2, 3] == val(2, 3, 3, 2, 1)            # ← the requested plane, not plane 1
        @test vec(pv)[1:nx] == [val(x, 1, 3, 2, 1) for x in 1:nx]   # still x-fastest on the wire
        # z=0 is a real plane, not "no plane" — an absent z means the whole stack and the two must not
        # collapse into each other.
        @test read_slab(p, 0, 0; z = 0)[1][2, 3] == val(2, 3, 1, 1, 1)
        @test size(read_slab(p, 0, 0)[1], 3) == nz      # z omitted → the whole stack
        # Out of range is clamped to a real plane rather than throwing: the slider's bound and the
        # store's depth can disagree for a moment after a version switch.
        @test read_slab(p, 0, 0; z = 999)[1][2, 3] == val(2, 3, nz, 1, 1)
        @test read_slab(p, 0, 0; z = -5)[1][2, 3] == val(2, 3, 1, 1, 1)

        # ── A RANGE of planes (the usable 3D view) ─────────────────────────────────────
        # Every cost here is linear in the plane count, so a few planes out of a deep stack is what
        # makes the volume view interactive: 8 of 37 is 70 MB rather than 326 MB. A range KEEPS the z
        # dim where a scalar drops it — that difference in rank is the whole contract, because the
        # client sizes its texture from it.
        rv, rx, ry, rz = read_slab(p, 0, 1; z = 1:2)    # 0-based → planes 2 and 3
        @test (rx, ry, rz) == (nx, ny, 2)
        @test ndims(rv) == 3
        @test rv[2, 3, 1] == val(2, 3, 2, 2, 1)         # ← starts at the range's low end
        @test rv[2, 3, 2] == val(2, 3, 3, 2, 1)
        @test vec(rv)[1:nx] == [val(x, 1, 2, 2, 1) for x in 1:nx]   # still x-fastest on the wire
        # A one-plane RANGE is not a scalar: same bytes, different rank, and the client's shape guard
        # rejects a slab whose depth disagrees with what it allocated.
        @test ndims(read_slab(p, 0, 1; z = 2:2)[1]) == 3
        @test read_slab(p, 0, 1; z = 2:2)[4] == 1
        @test read_slab(p, 0, 1; z = 2:2)[1][2, 3, 1] == val(2, 3, 3, 2, 1)
        # Clamped at both ends, and a reversed range is read the way round it was meant — these come
        # off a query string, where an out-of-range index is a 500 from inside Zarr.jl.
        @test read_slab(p, 0, 0; z = 0:999)[4] == nz
        @test read_slab(p, 0, 0; z = -5:1)[4] == 2
        # A backwards pair cannot even reach here as a range — `2:0` is normalised to the EMPTY `2:1` by
        # UnitRange's own constructor, which is why the route orders the two integers before building
        # one. An empty range that does arrive reads as the single plane at its start, never as zero
        # planes: a zero-thickness slab renders black (entry and exit distances coincide).
        @test read_slab(p, 0, 0; z = 2:0)[4] == 1
        @test read_slab(p, 0, 0; z = 2:0)[1][2, 3, 1] == val(2, 3, 3, 1, 1)
        @test ndims(read_slab(p, 0, 0; z = 2:0)[1]) == 3     # still a volume, not a plane

        # ── A RANGE of CHANNELS (brick atlas: all channels of one brick in ONE request) ────
        # The brick-atlas 3D viewer wants every channel of a spatial brick in a single response —
        # KILN_BRICK_PLAN.md → Decision 7. Serially at nC=38 measured 273 ms/brick, or ~2.5 s for a
        # 3x3 visible viewport; batched into one request drops to a single round trip. A range KEEPS
        # the c dim as the last axis, so `(x, y, z, c)` — the atlas can upload it as
        # `nc groups of nz consecutive planes` without a copy (KILN_BRICK_PLAN.md → Decision 4).
        rc, cx, cy, cz, cn = read_slab(p, 0, 0:1)
        @test (cx, cy, cz, cn) == (nx, ny, nz, 2)
        @test ndims(rc) == 4
        @test rc[2, 3, 1, 1] == val(2, 3, 1, 1, 1)          # first channel of the range
        @test rc[2, 3, 1, 2] == val(2, 3, 1, 2, 1)          # second channel of the range
        # Wire order stays x-fastest — the atlas uploads the buffer directly, no reshape.
        @test vec(rc)[1:nx] == [val(x, 1, 1, 1, 1) for x in 1:nx]
        # Length-1 RANGE keeps the c dim (rank 4); scalar-c drops it (rank 3). Same contract as z.
        @test read_slab(p, 0, 0:0)[5] == 1
        @test ndims(read_slab(p, 0, 0:0)[1]) == 4           # RANGE at length 1 keeps the dim
        @test ndims(read_slab(p, 0, 0)[1]) == 3             # scalar-c drops it — flat atlas path unchanged
        # Clamped both ends, same shape as z-range. Out-of-range c gets the closest existing channel.
        @test read_slab(p, 0, 0:999)[5] == nc
        @test read_slab(p, 0, -5:1)[5] == 2
        # A backwards pair reads as the single channel at its start (Julia normalises `1:0` to empty;
        # the route orders integers before building the range).
        @test read_slab(p, 0, 2:0)[5] == 1
        # A c-range combined with a z-range keeps both dims: (x, y, z, c), for a 4D brick payload.
        rcz, _, _, rz, rn = read_slab(p, 0, 0:1; z = 1:2)
        @test (rz, rn) == (2, 2)
        @test ndims(rcz) == 4
        @test rcz[2, 3, 1, 1] == val(2, 3, 2, 1, 1)         # first z, first c of the request
        @test rcz[2, 3, 2, 2] == val(2, 3, 3, 2, 1)         # last z, last c
    end

    # A store whose axes are NOT (t,c,z,y,x) must be PERMUTED to (x,y,z), not passed through. This is
    # the whole reason the permute is written out instead of relying on the usual layout: pass-through
    # would put z where x belongs and still render.
    mktempdir() do d
        # C-order (t,c,y,x,z) → Julia dims are z,x,y,c,t
        p = make_store(joinpath(d, "odd.ome.zarr"), ["t", "c", "y", "x", "z"],
                       (nz, nx, ny, nc, nt),
                       b -> for t in 1:nt, c in 1:nc, y in 1:ny, x in 1:nx, z in 1:nz
                           b[z, x, y, c, t] = val(x, y, z, c, t)
                       end)
        vol, sx, sy, sz = read_slab(p, 0, 0)
        @test (sx, sy, sz) == (nx, ny, nz)             # reported as x,y,z whatever the store's order
        @test vol[2, 3, 1] == val(2, 3, 1, 1, 1)       # …and the voxels actually moved
        @test vec(vol)[1:nx] == [val(x, 1, 1, 1, 1) for x in 1:nx]
    end

    # Degenerate ranks: a 2D still and a single-channel stack answer the same shape of question, with
    # the missing axes counting as 1 — not an error, and not a silently dropped dimension.
    mktempdir() do d
        p2 = make_store(joinpath(d, "flat2d.ome.zarr"), ["y", "x"], (nx, ny),
                        b -> for y in 1:ny, x in 1:nx; b[x, y] = val(x, y, 1, 1, 1) end)
        vol, sx, sy, sz = read_slab(p2, 0, 0)
        @test (sx, sy, sz) == (nx, ny, 1)
        @test vol[2, 3] == val(2, 3, 1, 1, 1)
        # an image with no z axis: asking for a plane is a no-op, not an error
        @test read_slab(p2, 0, 0; z = 3)[1][2, 3] == val(2, 3, 1, 1, 1)

        p3 = make_store(joinpath(d, "zyx.ome.zarr"), ["z", "y", "x"], (nx, ny, nz),
                        b -> for z in 1:nz, y in 1:ny, x in 1:nx; b[x, y, z] = val(x, y, z, 1, 1) end)
        @test read_slab(p3, 0, 0)[2:4] == (nx, ny, nz)
    end

    # Big-endian: a raw bioformats2raw store is `>u2` and Zarr.jl hands the bytes back UNSWAPPED, so a
    # slab read with plain `arr[...]` is garbage that renders as saturated noise. `read_slab` must go
    # through `read_native`. Same stamp trick as the byte-order testset above.
    mktempdir() do d
        p = make_store(joinpath(d, "be.ome.zarr"), ["t", "c", "z", "y", "x"],
                       (nx, ny, nz, nc, nt),
                       b -> for t in 1:nt, c in 1:nc, z in 1:nz, y in 1:ny, x in 1:nx
                           b[x, y, z, c, t] = val(x, y, z, c, t)
                       end)
        za = JSON3.read(read(joinpath(p, "0", ".zarray"), String), Dict{String,Any})
        za["dtype"] = ">u2"
        write(joinpath(p, "0", ".zarray"), JSON3.write(za))
        got = read_slab(p, 0, 0)[1]
        @test got[1, 1, 1] == ntoh(val(1, 1, 1, 1, 1))
        @test got[1, 1, 1] != val(1, 1, 1, 1, 1)       # ← fails if read_native was bypassed
    end

    # Cold-start contrast: one spec per channel, sampled from a FIXED (t, z) so playback cannot flicker
    # as the window chases each frame's own distribution (WEB_VIEWER_PLAN.md decision 5).
    mktempdir() do d
        p = make_store(joinpath(d, "c.ome.zarr"), ["t", "c", "z", "y", "x"],
                       (nx, ny, nz, nc, nt),
                       b -> for t in 1:nt, c in 1:nc, z in 1:nz, y in 1:ny, x in 1:nx
                           b[x, y, z, c, t] = val(x, y, z, c, t)
                       end)
        specs = _sampled_specs(p, nc)
        @test length(specs) == nc
        @test all(s -> s[2] >= s[1], specs)
        @test _sampled_specs(p, nc) == specs           # same (t, z) every time, so stable
        # a stack-max still (cards, gate cells) takes its window from the stack's max: a value that
        # rises with z puts that window at or above the mid plane's
        proj = _sampled_specs(p, nc; project = true)
        @test length(proj) == nc
        @test all(i -> proj[i][2] >= specs[i][2], 1:nc)
        @test _sampled_specs(p, nc; project = true) == proj
        # …and every stack render takes the SAME rule through `_render_default_specs`: a render with no
        # z plane (the movie rail's all-Z MIP, the smoke route, the gate-cells still) opens on the
        # stack-max window, a plane render on the mid plane's. No saved props here (cold start).
        noprops = joinpath(d, "no-props.json")
        @test [(s.lo, s.hi) for s in _render_default_specs(noprops, p, nc; max_projection = true)] ==
              [(s.lo, s.hi) for s in resolved_display_specs(proj)]
        @test [(s.lo, s.hi) for s in _render_default_specs(noprops, p, nc; max_projection = false)] ==
              [(s.lo, s.hi) for s in resolved_display_specs(specs)]
    end

    # `resolved_display_specs` is the ONE place a colormap name becomes RGB — the browser must not
    # re-derive napari's palette (a name table missing `bop blue` rendered a channel WHITE).
    mktempdir() do d
        pj = joinpath(d, "props.json")
        write(pj, JSON3.write((; Image = [
            (; contrast_limits = [0.0, 10.0], colormap = "bop blue", visible = true),
            (; contrast_limits = [1.0, 5.0], colormap = "green", visible = false),
        ])))
        r = resolved_display_specs(pj, 2)
        @test length(r) == 2
        @test r[1].lo == 0.0 && r[1].hi == 10.0 && r[1].visible
        @test r[1].lut[end] == (0.12549f0, 0.678431f0, 0.972549f0)   # resolved, not the string
        @test r[2].lut[end] == (0f0, 1f0, 0f0) && r[2].visible == false
        # Props describing FEWER channels than the store has → `nothing`, so the route falls back to
        # sampling instead of indexing off the end or shifting every channel's colour by one.
        @test resolved_display_specs(pj, 3) === nothing
        @test resolved_display_specs(joinpath(d, "absent.json"), 1) === nothing
    end
end

@testset "API: viewer slab — the response is written from the pool, byte-exact under concurrency" begin
    # `try_serve_slab` writes the body from the pool task that read it, as a `Vector` wrapped over the
    # volume's memory (`with_slab_bytes`). Both are about speed (SLAB_READ_PERF_PLAN.md, Phase 5); what
    # can go wrong is silent — a wrapped vector outliving its volume, or two responses interleaving —
    # so this sends real slabs through a real HTTP.jl listener, 16 at a time, and compares every byte.
    vol = reshape(UInt16.(1:(7 * 5 * 3 * 2)), 7, 5, 3, 2)
    meta = (; nx = 7, ny = 5, nz = 3, nc = 2, bpv = 2, read_ms = 0.0, comp_ms = 0.0)
    want = with_slab_bytes(copy, vol)
    @test want == collect(reinterpret(UInt8, vec(vol)))
    @test length(want) == sizeof(vol)
    handler(stream) = fetch(Threads.@spawn begin
        v = copy(vol) .+ UInt16(parse(Int, split(stream.message.target, "=")[2]))
        with_slab_bytes(b -> _write_slab!(stream, b, meta, 0:1, 0, "identity"), v)
        GC.gc(false)                   # a freed volume would show up as wrong bytes, not as an error
    end)
    srv = HTTP.listen!(handler, "127.0.0.1", 0)
    try
        port = HTTP.port(srv)
        rs = fetch.([Threads.@spawn HTTP.get("http://127.0.0.1:$port/s?k=$k") for k in 1:16])
        for (k, r) in enumerate(rs)
            @test r.status == 200
            @test HTTP.header(r, "X-Slab-Shape") == "2,3,5,7"
            @test HTTP.header(r, "Content-Length") == string(sizeof(vol))
            @test r.body == with_slab_bytes(copy, vol .+ UInt16(k))
        end
    finally
        close(srv)
    end
end

# A byte body that records which task wrote it: `write_http_body!` asks `isempty` (→ `size`) on the
# writing task, so `seen[]` is the task that put the response on the socket.
struct _WriterProbe <: AbstractVector{UInt8}
    data::Vector{UInt8}
    seen::Base.RefValue{Union{Task,Nothing}}
end
Base.size(p::_WriterProbe) = (p.seen[] = current_task(); size(p.data))
Base.getindex(p::_WriterProbe, i::Int) = p.data[i]

@testset "API: router responses are written from the pool task, byte-exact under concurrency" begin
    # The same Phase 5 hop as the slab testset above, for every `handle_http` route: the binary gating
    # bodies (plotdata/density/membership) used to be written by the connection's task on HTTP.jl's
    # interactive thread, one response after another. Sent through `handle_stream` itself, 16 at once.
    probes = Dict{Int,Tuple{_WriterProbe,Task}}()
    lk = ReentrantLock()
    route = "/api/__test/writer-probe"
    _GET_ROUTES[route] = (req, _) -> begin
        k = parse(Int, split(req.target, "=")[2])
        p = _WriterProbe(UInt8.(mod.(k .+ (1:200_000), 256)), Ref{Union{Task,Nothing}}(nothing))
        lock(() -> probes[k] = (p, current_task()), lk)
        200, p
    end
    srv = HTTP.listen!(handle_stream, "127.0.0.1", 0)
    try
        port = HTTP.port(srv)
        rs = fetch.([Threads.@spawn HTTP.get("http://127.0.0.1:$port$route?k=$k"; retry = false)
                     for k in 1:16])
        for (k, r) in enumerate(rs)
            p, handler_task = probes[k]
            @test r.status == 200
            @test HTTP.header(r, "Content-Type") == "application/octet-stream"
            @test r.body == p.data
            @test p.seen[] === handler_task      # written by the pool task that ran the handler
        end
    finally
        close(srv)
        delete!(_GET_ROUTES, route)
    end
    # A write that fails in the pool task (client gone) reaches HTTP.jl as the IOError itself, which is
    # what it logs at Debug — wrapped in a TaskFailedException it would log every disconnect as an Error.
    @test_throws Base.IOError _fetch_unwrapped(Threads.@spawn throw(Base.IOError("gone", Base.UV_EPIPE)))
    @test _fetch_unwrapped(Threads.@spawn 1 + 1) == 2
    # Every pool hop that writes the response from the spawned task fetches it unwrapped — a bare
    # `fetch(Threads.@spawn …)` in api/src would turn each client disconnect into an Error log.
    for f in api_src_jl_files()                      # recursive: api/src/routes/ included
        @test (basename(f), occursin(r"\bfetch\(Threads\.@spawn", read(f, String))) == (basename(f), false)
    end
end

# Records the task that writes each byte body while `_BODY_WRITERS[]` is a vector. The file servers
# (`try_serve_movie`'s `_stream_file!` chunks, board assets, static files) write plain byte vectors
# through `write_http_body!`, so a more specific method is the one place their writing task is visible.
const _BODY_WRITERS = Ref{Union{Nothing,Vector{Task}}}(nothing)
const _BODY_WRITERS_LOCK = ReentrantLock()
function Cecelia.write_http_body!(stream::HTTP.Stream, body::AbstractVector{UInt8})
    log = _BODY_WRITERS[]
    log === nothing || lock(() -> push!(log, current_task()), _BODY_WRITERS_LOCK)
    invoke(Cecelia.write_http_body!, Tuple{Any,Any}, stream, body)
end

@testset "API: movie and board-asset bodies are written from the pool task, not the connection's" begin
    # The movie route used to stream its body (up to MOVIE_RANGE_MAX per 206, the whole file chunked
    # for a 200) on the connection's task — HTTP.jl's single `:interactive` thread — so every other
    # response queued behind it (SLAB_READ_PERF_PLAN.md, Phase 5). Sent through `handle_stream`.
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    conns = Task[]
    srv = HTTP.listen!(s -> (lock(() -> push!(conns, current_task()), _BODY_WRITERS_LOCK); handle_stream(s)),
                       "127.0.0.1", 0)
    try
        uid = "TESTMOVIEHOP"; aid = "asset01"
        movie = UInt8.(mod.(1:(300 * 1024), 251))             # > one 64 KB `_stream_file!` chunk
        mkpath(_movies_dir_for_project(uid)); write(joinpath(_movies_dir_for_project(uid), "m.mp4"), movie)
        png = UInt8.(mod.(1:5000, 253))
        mkpath(_board_assets_dir(uid)); write(joinpath(_board_assets_dir(uid), aid * ".png"), png)
        port = HTTP.port(srv)
        base = "http://127.0.0.1:$port"
        _BODY_WRITERS[] = Task[]
        rs = fetch.(vcat(
            [Threads.@spawn HTTP.get("$base/api/movies/file?projectUid=$uid&name=m.mp4"; retry = false) for _ in 1:4],
            [Threads.@spawn HTTP.get("$base/api/movies/file?projectUid=$uid&name=m.mp4";
                                     headers = ["Range" => "bytes=100-"], retry = false) for _ in 1:4],
            [Threads.@spawn HTTP.get("$base/api/board-assets?projectUid=$uid&assetId=$aid"; retry = false) for _ in 1:4]))
        writers = _BODY_WRITERS[]
        for r in rs[1:4];  @test r.status == 200 && r.body == movie;            end
        for r in rs[5:8];  @test r.status == 206 && r.body == movie[101:end];   end
        for r in rs[9:12]; @test r.status == 200 && r.body == png;              end
        @test HTTP.header(rs[5], "Content-Range") == "bytes 100-$(length(movie) - 1)/$(length(movie))"
        @test length(writers) >= 12                       # every response wrote through the probe
        @test isdisjoint(writers, conns)                  # …and none of them from a connection's task
        # a missing movie still falls through to the router's 404 after the hop
        @test HTTP.get("$base/api/movies/file?projectUid=$uid&name=gone.mp4"; status_exception = false,
                       retry = false).status == 404
    finally
        _BODY_WRITERS[] = nothing
        close(srv)
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end

@testset "API: viewer slab — XY tile + pyramid level (spatial audit Phase 2)" begin
    # The pan/zoom viewer's access pattern: a rectangular TILE at a chosen pyramid LEVEL, out of a store
    # too big to slab whole. L0 of `f8gzA2` is 20329×16898 and 687 MB per channel; one 1024² chunk is
    # 2 MB. Same shape guard as the timecourse — the response body copies into a WebGPU 2D texture with
    # no transform, so a silent transpose or a level mismatch would render plausible-looking garbage.
    val(x, y, z, c, t) = UInt16(x + 10y + 100z + 1000c + 10000t)
    axes_ms(names, npaths) = Dict("multiscales" => [Dict(
        "axes"     => [Dict("name" => n) for n in names],
        "datasets" => [Dict("path" => string(i)) for i in 0:npaths-1])])

    # A multi-level FLAT store: `.zattrs` at root lists every level, arrays live at `"0"`, `"1"`, …
    # bioformats2raw's series layout wraps them in `0/` and open_level0 already tested that half — this
    # covers the level-index path, not the layout discrimination it inherits.
    function make_pyramid(dir, c_axes, jdims_per_level, filler)
        g = zgroup(Zarr.DirectoryStore(dir); attrs = axes_ms(c_axes, length(jdims_per_level)))
        for (i, jdims) in enumerate(jdims_per_level)
            a = zcreate(UInt16, g, string(i - 1), jdims...; chunks = jdims)
            buf = zeros(UInt16, jdims...)
            filler(buf, i - 1)
            a[fill(Colon(), length(jdims))...] = buf
        end
        dir
    end

    # 5D flat store, tiny — just enough to prove the axis walking is real. L0 is 8×6 XY; L1 is 4×3.
    nt, nc, nz = 1, 2, 2
    l0_nx, l0_ny = 8, 6
    l1_nx, l1_ny = 4, 3

    mktempdir() do d
        # Stamp values fit UInt16: val() maxes at ~12k for this shape, +30000 per level stays under
        # 65535 while making L0 and L1 obviously different (a bad open_level that returned L0's array
        # would fail these assertions loudly rather than passing on matching voxels).
        lvl_stamp = UInt16(30000)
        p = make_pyramid(joinpath(d, "pyr.ome.zarr"),
                         ["t", "c", "z", "y", "x"],
                         [(l0_nx, l0_ny, nz, nc, nt), (l1_nx, l1_ny, nz, nc, nt)],
                         (buf, lvl) -> for t in 1:size(buf, 5), c in 1:size(buf, 4),
                                          z in 1:size(buf, 3), y in 1:size(buf, 2), x in 1:size(buf, 1)
                             buf[x, y, z, c, t] = UInt16(val(x, y, z, c, t) + lvl_stamp * lvl)
                         end)

        # ── XY range: reads a tile, keeps the axes, clamps to the store ──────────────
        # x=2:4, y=1:2 are 0-BASED — store's 1-based coords are (x=3:5, y=2:3). The stamp uses store
        # coordinates, so the assertions read the returned voxel back in the store's own frame.
        vol, sx, sy, sz = read_slab(p, 0, 0; x = 2:4, y = 1:2)
        @test (sx, sy, sz) == (3, 2, nz)                # 3 wide, 2 tall, full stack
        @test ndims(vol) == 3
        @test vol[1, 1, 1] == val(3, 2, 1, 1, 1)        # tile origin in store coords
        @test vol[3, 2, 1] == val(5, 3, 1, 1, 1)        # tile's far corner
        # x-fastest on the wire even for a subset — the shape guard doesn't check the memory order
        @test vec(vol)[1:sx] == [val(x, 2, 1, 1, 1) for x in 3:5]

        # A whole-plane subset agrees with the untiled read — no accidental resample
        big = read_slab(p, 0, 0)[1]
        @test read_slab(p, 0, 0; x = 0:l0_nx-1, y = 0:l0_ny-1)[1] == big

        # Range CLAMPED to the store's edge, not a 500 from Zarr.jl — a viewport hanging off the frame
        # is a normal state, not a bad request. Same discipline `z` already has.
        clamped = read_slab(p, 0, 0; x = 6:99, y = 0:1)
        @test clamped[2:4] == (2, 2, nz)                # x clamped from 6:99 to 6:7 → 2 wide

        # A backwards pair (`x=5:3`) is what a swapped lo/hi arrives as after the route orders them, so
        # it should never REACH `read_slab` — but if it does, the empty range reads as the single column
        # at its start rather than as zero width. A zero-width tile has no pixels to display.
        @test read_slab(p, 0, 0; x = 5:3)[2] == 1
        @test read_slab(p, 0, 0; x = 5:3)[1][1, 1, 1] == val(6, 1, 1, 1, 1)

        # ── Pyramid level: a different array, not a resampled L0 ─────────────────────
        v0 = read_slab(p, 0, 0; level = 0)
        v1 = read_slab(p, 0, 0; level = 1)
        @test v0[2:4] == (l0_nx, l0_ny, nz)
        @test v1[2:4] == (l1_nx, l1_ny, nz)
        # The stamp said "+30000 per level", so a bad open_level would fail this loudly
        @test v1[1][1, 1, 1] == UInt16(val(1, 1, 1, 1, 1) + lvl_stamp)
        @test v0[1][1, 1, 1] == val(1, 1, 1, 1, 1)

        # XY range on a coarser level maps to that level's coordinates, not L0's — the client thinks in
        # level-space (that is the whole point of picking a level from meta's per-level shapes)
        tile = read_slab(p, 0, 0; level = 1, x = 0:1, y = 0:1)
        @test tile[2:4] == (2, 2, nz)
        @test tile[1][1, 1, 1] == UInt16(val(1, 1, 1, 1, 1) + lvl_stamp)

        # ── The (arr, caxes) form has NO `level`: a caller that pre-opened one array cannot ask a
        # different one, and the type system says so.
        a, ax = open_level(p, 1)
        v1b = read_slab(a, ax, 0, 0)
        @test v1b[2:4] == (l1_nx, l1_ny, nz)
        @test v1b[1] == v1[1]

        # ── HTTP round trip: `try_serve_slab` reads x/xTo/y/yTo/level off the query string ───
        qs(pairs...) = join(("$k=$v" for (k, v) in pairs), "&")
        # Reach the route the way the server does, but without spinning a real HTTP server: a
        # stream-handler takes a plain `HTTP.Stream`, and `IOStream_to_HTTP` is not part of the API — so
        # we just call `read_slab` through the same query-string parsing that `try_serve_slab` applies to
        # a request. The route header assertions (`X-Slab-Shape`, `X-Slab-Level`) belong in an
        # integration test; here the point is that a tile request lands on the same voxels.
        # (The route itself needs a project_uid to resolve, which is set up in the `pyramid QC` fixture.)

        # ── Cold-start contrast reads the COARSEST level that still has `target` px on its long side.
        # Level 0 was read whole and then strided: ~83 GB of decode on a 60-channel PhenoCycler slide.
        # L1's stamp (+30000) makes the level it read visible in the window it returns.
        a1, _ = open_level(p, 1)
        @test _sample_level(p, max(l1_nx, l1_ny))[1] == a1          # L1's long side (4) meets target 4
        @test _sample_level(p, max(l1_nx, l1_ny) + 1)[1] == open_level0(p)[1]   # 5 → only L0 has it
        @test all(s -> s[1] >= lvl_stamp, _sampled_specs(p, nc; target = 4))
        @test all(s -> s[2] < lvl_stamp, _sampled_specs(p, nc; target = 8))
    end

    # A coarse level with a different channel count (or z depth) is not a sample of THIS image's
    # channels — the sampler falls back to level 0 rather than indexing off its end.
    mktempdir() do d
        p = make_pyramid(joinpath(d, "fewer-c.ome.zarr"), ["t", "c", "z", "y", "x"],
                         [(8, 6, 2, 2, 1), (4, 3, 2, 1, 1)], (buf, lvl) -> fill!(buf, UInt16(lvl)))
        @test _sample_level(p, 2)[1] == open_level0(p)[1]
        @test length(_sampled_specs(p, 2; target = 2)) == 2
    end
end

@testset "API: viewer — a mask is read at the exact level, never clamped to its own depth" begin
    # Clamped, a zoomed-out viewer got the mask's full-size L0 for an L1 request — a shape-guard error
    # for the overlay and a wrong cell for a pick. The gap is now a refusal the client can act on.
    mktempdir() do d
        p = joinpath(d, "mask.zarr")
        ds = [Dict("path" => "0"), Dict("path" => "1")]
        g = zgroup(Zarr.DirectoryStore(p); attrs = Dict("multiscales" => [Dict(
            "axes" => [Dict("name" => n) for n in ("y", "x")], "datasets" => ds)]))
        zcreate(UInt32, g, "0", 8, 6; chunks = (8, 6))
        zcreate(UInt32, g, "1", 4, 3; chunks = (4, 3))
        @test label_level(p, 0) == (0, nothing)
        @test label_level(p, 1) == (1, nothing)
        lvl, err = label_level(p, 2)
        @test err == "mask has 2 levels; the view needs level 2"
        @test label_level(p, -1) == (0, nothing)
    end
end

@testset "API: viewer — a running segmentation's missing level is level 0, strided" begin
    # Mid-run a label store has level 0 only (the pyramid is built at the end), so a zoomed-out view of
    # a big scan drew no live preview for the whole run. The live read strides level 0 instead, which
    # must equal the level the run will write: `level0[::2^L, ::2^L]` (zarr_utils.write_label_pyramid).
    mktempdir() do d
        p = joinpath(d, "mask.zarr")
        nx, ny = 11, 7                      # odd on both axes: the strided edge is where it could slip
        ds = [Dict("path" => string(l)) for l in 0:2]
        g = zgroup(Zarr.DirectoryStore(p); attrs = Dict("multiscales" => [Dict(
            "axes" => [Dict("name" => n) for n in ("y", "x")], "datasets" => ds)]))
        a0 = zcreate(UInt32, g, "0", nx, ny; chunks = (4, 4))
        full = UInt32[x + 100 * y for x in 1:nx, y in 1:ny]
        a0[:, :] = full
        # written levels, as the pyramid builder would — only to compare against, then removed
        for l in 1:2
            s = 2^l
            lv = full[1:s:end, 1:s:end]
            al = zcreate(UInt32, g, string(l), size(lv)...; chunks = size(lv))
            al[:, :] = lv
        end
        for l in 1:2, (xr, yr) in ((nothing, nothing), (1:2, 0:1), (1:99, 1:99))
            want = read_slab(p, 0, 0; level = l, x = xr, y = yr)
            got  = read_slab_strided(p, 0, 0, 2^l; x = xr, y = yr)
            @test got[1] == want[1]
            @test got[2:3] == want[2:3]
        end
        # mid-run: the levels are declared but not on disk → stride; a level never declared → none
        rm(joinpath(p, "1"); recursive = true); rm(joinpath(p, "2"); recursive = true)
        @test label_level(p, 1)[2] !== nothing                  # still a 409 for a durable read
        @test live_level_stride(p, 1) == 2
        @test live_level_stride(p, 2) == 4
        @test live_level_stride(p, 3) == 1
        @test live_level_stride(p, 0) == 1
    end
end

@testset "API: viewer meta — per-level shapes (spatial audit LOD)" begin
    # `api_viewer_meta` grew a `levels` field so the CLIENT can pick a pyramid level from its viewport
    # zoom without asking the server. Same store the tile testset builds, exposed through the meta route
    # on a temporary project dir so the API layer is what's under test — not `store_pyramid_levels`,
    # which is covered where it lives.
    axes_ms(names, npaths) = Dict("multiscales" => [Dict(
        "axes"     => [Dict("name" => n) for n in names],
        "datasets" => [Dict("path" => string(i)) for i in 0:npaths-1])])
    conf = cecelia_conf()
    dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        # `resolve_image_version` reads projects_dir()/proj/1/img/ccid.json → `filepath` → the store
        proj = "PYRTST"; img = "IMGTST"
        proj_dir = joinpath(tmp, proj); mkpath(proj_dir)
        img_dir = joinpath(proj_dir, "1", img); mkpath(img_dir)
        state_target = joinpath(img_dir, "ccid.json")
        store_dir = joinpath(proj_dir, "0", img, "ccidImage.ome.zarr"); mkpath(dirname(store_dir))
        # Two-level flat pyramid: L0 8×6×2×2×1, L1 4×3×2×2×1. In Julia dims (x,y,z,c,t).
        # `_sampled_specs` reads a mid-stack plane for contrast, so both arrays need actual chunks on
        # disk — Zarr.jl throws `missing chunks and no fill_value` on a partially-empty store.
        g = zgroup(Zarr.DirectoryStore(store_dir); attrs = axes_ms(["t", "c", "z", "y", "x"], 2))
        a0 = zcreate(UInt16, g, "0", 8, 6, 2, 2, 1; chunks = (4, 4, 1, 1, 1))
        a1 = zcreate(UInt16, g, "1", 4, 3, 2, 2, 1; chunks = (4, 4, 1, 1, 1))
        a0[:, :, :, :, :] = zeros(UInt16, 8, 6, 2, 2, 1)
        a1[:, :, :, :, :] = zeros(UInt16, 4, 3, 2, 2, 1)
        write(state_target,
              JSON3.write(Dict("filepath" => Dict("default" => "ccidImage.ome.zarr",
                                                  "_active" => "default"))))
        st, body = api_viewer_meta(HTTP.Request("GET",
            "/api/viewer/meta?projectUid=$proj&imageUid=$img"))
        @test st == 200
        j = JSON3.read(body)
        @test haskey(j, :levels)
        lv = j[:levels]
        @test length(lv) == 2
        # `nX = shape[-1]`, `nY = shape[-2]` — Y×X reads the way the modal already renders shape
        @test (lv[1][:level], lv[1][:nX], lv[1][:nY]) == (0, 8, 6)
        @test (lv[2][:level], lv[2][:nX], lv[2][:nY]) == (1, 4, 3)
        @test (lv[1][:chunkX], lv[1][:chunkY]) == (4, 4)
        @test (lv[2][:chunkX], lv[2][:chunkY]) == (4, 4)
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: viewer meta — labelDims lets the picker flag masks that don't fit" begin
    # A mask store segmented on a DIFFERENT image version keeps its old spatial dims (drift-expanded
    # / cropped — same class as commit 860da24b). The viewer's overlay path assumes label dims equal
    # image dims at the same level; a mismatch either mis-strides the label texture (silent wrong
    # render — see volumeRenderer.uploadFrame's `bytesPerRow = imageNX * LABEL_BPV`) or trips the
    # frontend shape guard. Meta now carries per-vn L0 dims so the sidebar picker can flag the
    # offending row rather than the user hitting the raw error at fetch time.
    axes_ms(names, npaths) = Dict("multiscales" => [Dict(
        "axes"     => [Dict("name" => n) for n in names],
        "datasets" => [Dict("path" => string(i)) for i in 0:npaths-1])])
    conf = cecelia_conf()
    dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        proj = create_project!(name = "meta-labeldims")
        img  = add_image!(add_set!(proj; name = "s"); name = "a")
        proj_id = proj.uid; img_id = img.uid
        # Image L0 8×6 (Julia dims x, y, z, c, t as elsewhere in this file).
        store_dir = joinpath(tmp, proj_id, "0", img_id, "ccidImage.ome.zarr")
        mkpath(dirname(store_dir))
        g = zgroup(Zarr.DirectoryStore(store_dir); attrs = axes_ms(["t","c","z","y","x"], 1))
        a = zcreate(UInt16, g, "0", 8, 6, 1, 1, 1; chunks = (4, 4, 1, 1, 1))
        a[:, :, :, :, :] = zeros(UInt16, 8, 6, 1, 1, 1)
        # Two label stores under the image's labels/ dir: `matching` 8×6 (fits),
        # `mismatched` 10×6 (nX differs → flagged). Register through `img.labels` + `save!` so the
        # ccid.json is written in the versioned shape the readers expect.
        labels_dir = joinpath(tmp, proj_id, "1", img_id, "labels"); mkpath(labels_dir)
        for (name, nx, ny) in (("matching", 8, 6), ("mismatched", 10, 6))
            lp = joinpath(labels_dir, "$(name).zarr")
            lg = zgroup(Zarr.DirectoryStore(lp);
                        attrs = axes_ms(["t", "c", "z", "y", "x"], 1))
            la = zcreate(UInt32, lg, "0", nx, ny, 1, 1, 1; chunks = (nx, ny, 1, 1, 1))
            la[:, :, :, :, :] = zeros(UInt32, nx, ny, 1, 1, 1)
        end
        img.filepath = Dict("default" => "ccidImage.ome.zarr", "_active" => "default")
        img.labels = Dict("matching" => ["matching.zarr"],
                          "mismatched" => ["mismatched.zarr"])
        save!(img)
        st, body = api_viewer_meta(HTTP.Request("GET",
            "/api/viewer/meta?projectUid=$(proj_id)&imageUid=$(img_id)"))
        @test st == 200
        j = JSON3.read(body)
        @test j[:nX] == 8 && j[:nY] == 6
        @test haskey(j, :labelDims)
        # Both registered stores must be reported. Absence would leave the client unable to check.
        @test haskey(j[:labelDims], :matching)
        @test haskey(j[:labelDims], :mismatched)
        @test (j[:labelDims][:matching][:nX],   j[:labelDims][:matching][:nY])   == (8,  6)
        @test (j[:labelDims][:mismatched][:nX], j[:labelDims][:mismatched][:nY]) == (10, 6)
        @test isempty(j[:labelFiles])     # neither segmentation has a derived file
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: viewer slab — a segmentation's halo / nuc files packed into its mask" begin
    # docs/todo/MASK_FILE_LAYERS_PLAN.md D2: a derived file carries the base's ids, so it rides the
    # base mask as a flag bit — OUT where it reaches past the cell, IN where it overlaps it.
    OUT, IN = LABEL_FILE_OUT_BIT, LABEL_FILE_IN_BIT
    @test OUT == 0x80000000 && IN == 0x40000000 && LABEL_ID_MASK == 0x3fffffff
    base = UInt32[0, 5, 5, 0, 7]
    halo = UInt32[5, 5, 5, 0, 0]          # whole-cell halo of 5, grown one voxel left
    nuc  = UInt16[0, 0, 5, 0, 7]          # a narrower store type composes the same
    m = copy(base)
    compose_label_files!(m, halo)
    @test m == UInt32[5 | OUT, 5 | IN, 5 | IN, 0, 7]
    compose_label_files!(m, nuc)          # a voxel keeps the first flag it got
    @test m == UInt32[5 | OUT, 5 | IN, 5 | IN, 0, 7 | IN]
    @test (m .& LABEL_ID_MASK) == UInt32[5, 5, 5, 0, 7]     # what colour / pick read
    # a halo packs only its part past the cell: a whole-cell halo after a nucleus must not merge the
    # cell into one flagged region, or the nucleus outline vanishes into the halo's
    m = compose_label_files!(copy(base), nuc)
    compose_label_files!(m, halo; inside = !Cecelia.is_halo_file("halo"))
    @test m == UInt32[5 | OUT, 5, 5 | IN, 0, 7 | IN]
    @test !Cecelia.is_halo_file("nuc")
    @test Cecelia.segment_label_files("cells", nothing; halo = true)[end] ==
          "cells_$(Cecelia.HALO_LABEL_SUFFIX).zarr"     # the suffix the writer's mirror names

    axes_ms(names) = Dict("multiscales" => [Dict("axes" => [Dict("name" => n) for n in names],
                                                 "datasets" => [Dict("path" => "0")])])
    conf = cecelia_conf()
    dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        proj = create_project!(name = "mask-files")
        img  = add_image!(add_set!(proj; name = "s"); name = "a")
        labels_dir = joinpath(img._dir, "labels"); mkpath(labels_dir)
        # x-fastest: a 4×1 plane — cell 3 at x=1..2, its halo ring at x=0 and x=3
        for (name, vals) in (("cells", UInt32[0, 3, 3, 0]), ("cells_halo", UInt32[3, 0, 0, 3]))
            lg = zgroup(Zarr.DirectoryStore(joinpath(labels_dir, "$(name).zarr"));
                        attrs = axes_ms(["t", "c", "z", "y", "x"]))
            la = zcreate(UInt32, lg, "0", 4, 1, 1, 1, 1; chunks = (4, 1, 1, 1, 1))
            la[:, :, :, :, :] = reshape(vals, 4, 1, 1, 1, 1)
        end
        img.labels = Dict("cells" => ["cells.zarr", "cells_halo.zarr", "cells_nuc.zarr"])
        save!(img)

        # suffixes off the base stem; a registered file not on disk is left out
        @test img_label_files(img, "cells") == ["halo" => joinpath(labels_dir, "cells_halo.zarr")]
        @test img_label_files(img, "nope") == Pair{String,String}[]
        @test label_file_paths(proj.uid, img.uid, "cells", "halo,nuc,../x") ==
              ["halo" => joinpath(labels_dir, "cells_halo.zarr")]
        @test isempty(label_file_paths(proj.uid, img.uid, "cells", ""))
        # a movie draws the same files as the viewer: all but the hidden ones, a halo outside-only
        @test movie_mask_files(img, "cells", String[]) == [(joinpath(labels_dir, "cells_halo.zarr"), false)]
        @test isempty(movie_mask_files(img, "cells", ["halo"]))
        @test movie_mask(img; value_name = "cells", contour_px = 1, opacity = 1.0, all_cells = true).files ==
              [(joinpath(labels_dir, "cells_halo.zarr"), false)]
        @test isempty(movie_mask(img; value_name = "cells", contour_px = 1, opacity = 1.0, all_cells = true,
                                 files_hidden = ["halo"]).files)

        srv = HTTP.listen!(s -> try_serve_slab(s, s.message.target) ||
                                (HTTP.setstatus(s, 404); HTTP.startwrite(s)), "127.0.0.1", 0)
        try
            get_mask(q) = begin
                r = HTTP.get("http://127.0.0.1:$(HTTP.port(srv))/api/viewer/slab?projectUid=$(proj.uid)" *
                             "&imageUid=$(img.uid)&labels=cells&t=0&c=0&z=0$q"; retry = false)
                reinterpret(UInt32, r.body)
            end
            @test get_mask("") == UInt32[0, 3, 3, 0]                   # no `files` → today's bytes
            @test get_mask("&files=halo") == UInt32[3 | OUT, 3, 3, 3 | OUT]
            @test get_mask("&files=bogus") == UInt32[0, 3, 3, 0]       # unknown suffix → base only
        finally
            close(srv)
        end
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

# The movie rail's frame resolver feeds `record_view_movie`, which with no z draws the stack's MAX. Its
# cold-start window must then come from the max too — it used to take the mid plane while the cards and
# gate-cells stills (the same image, the same projection) took the stack max.
@testset "API: movie frame resolver — a z-max movie takes the stack-max default contrast" begin
    axes_ms(names) = Dict("multiscales" => [Dict("axes" => [Dict("name" => n) for n in names],
                                                 "datasets" => [Dict("path" => "0")])])
    conf = cecelia_conf()
    dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        proj = "MOVTST"; img = "IMGMOV"
        img_dir = joinpath(tmp, proj, "1", img); mkpath(img_dir)
        store = joinpath(tmp, proj, "0", img, "ccidImage.ome.zarr"); mkpath(dirname(store))
        g = zgroup(Zarr.DirectoryStore(store); attrs = axes_ms(["t", "c", "z", "y", "x"]))
        nx, ny, nz = 16, 12, 5
        a = zcreate(UInt16, g, "0", nx, ny, nz, 1, 1; chunks = (nx, ny, 1, 1, 1))
        # signal rises with z, so the stack max is brighter than the mid plane
        a[:, :, :, :, :] = UInt16[100 * z + x + y for x in 1:nx, y in 1:ny, z in 1:nz, c in 1:1, t in 1:1]
        write(joinpath(img_dir, "ccid.json"),
              JSON3.write(Dict("filepath" => Dict("default" => "ccidImage.ome.zarr", "_active" => "default"))))
        zp, _, _, s_max, err = _resolve_frame_for_record(proj, img, nothing; max_projection = true)
        @test err === nothing
        _, _, _, s_mid, _ = _resolve_frame_for_record(proj, img, nothing)
        @test (s_max[1].lo, s_max[1].hi) == let s = _sampled_specs(zp, 1; project = true)[1]; (s[1], s[2]) end
        @test (s_mid[1].lo, s_mid[1].hi) == let s = _sampled_specs(zp, 1)[1]; (s[1], s[2]) end
        @test s_max[1].hi > s_mid[1].hi
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: c-blosc runs without its global lock, and parallel reads match serial" begin
    # Concurrent slab reads only scale if c-blosc skips its process-wide mutex — `enable_blosc_nolock!`
    # sets BLOSC_NOLOCK at load (image_render.jl). `blosc_nolock` reads it back through the C runtime
    # blosc itself uses; on Windows that is msvcrt, which a plain `ENV` write does not reach, so this is
    # the check that the setter landed where blosc looks (docs/todo/SLAB_READ_PERF_PLAN.md, Decision 3).
    @test blosc_nolock()

    # Under NOLOCK every decode goes through `blosc_decompress_ctx`, a context per call. A clean run
    # cannot prove the absence of a race — it catches a change that makes one likely (Decision 4).
    # Runs in a child with real threads: this suite runs on one, where `@spawn` is only cooperative.
    mktempdir() do d
        child = joinpath(@__DIR__, "..", "blosc_parallel_child.jl")
        render = joinpath(@__DIR__, "..", "..", "src", "image_render.jl")
        proj = dirname(Base.active_project())
        out = read(`$(Base.julia_cmd()) -t 4 --project=$proj $child $render $(joinpath(d, "s.zarr"))`, String)
        @test out == "nolock=true mismatches=0"
    end
end

@testset "API: a lock-measuring spike runs in the arm it was launched with" begin
    # image_render.jl's load sets BLOSC_NOLOCK, so a spike that reads the variable after including it
    # always sees "1" and always runs lock-free — its with-lock arm silently becomes a second NOLOCK run.
    # `blosc_lock_as_launched!` is the one way back; a child process, because the arm is set at launch.
    render = joinpath(@__DIR__, "..", "..", "src", "image_render.jl")
    proj = dirname(Base.active_project())
    arm(env) = withenv("BLOSC_NOLOCK" => env) do
        read(`$(Base.julia_cmd()) --project=$proj -e 'include(ARGS[1]); print(blosc_lock_as_launched!(), " ", blosc_nolock())' $render`, String)
    end
    @test arm(nothing) == "false false"   # launched without it: the lock is back, and c-blosc sees that
    @test arm("1") == "true true"

    # Every spike that decodes concurrently states its arm after loading image_render.jl — the launch
    # arm (`blosc_lock_as_launched!`) or NOLOCK on purpose (`enable_blosc_nolock!`) — and none reads the
    # launch arm from ENV, which by then only says what the load set.
    spikes = joinpath(@__DIR__, "..", "..", "..", "docs", "todo", "spike", "webgpu")
    undeclared, env_reads = String[], String[]
    for f in filter(endswith(".jl"), readdir(spikes))
        src = read(joinpath(spikes, f), String)
        inc = findfirst("image_render.jl\"))", src)
        (inc === nothing || !occursin("Threads.@spawn", src)) && continue
        after = src[last(inc):end]
        occursin(r"blosc_lock_as_launched!\(\)|enable_blosc_nolock!\(\)", after) || push!(undeclared, f)
        occursin(r"ENV\s*,\s*\"BLOSC_NOLOCK\"|ENV\[\"BLOSC_NOLOCK\"\]", src) && push!(env_reads, f)
    end
    @test isempty(undeclared)
    @test isempty(env_reads)
end

import Random

@testset "API: decoded-chunk cache — same bytes as an uncached read, bounded, invalidated by a rewrite" begin
    # `read_native` reads through `cached_read` (chunk_cache.jl). Every assertion compares against
    # Zarr.jl's own `arr[idx...]`: a cache that returned a different shape, a transposed block or a
    # stale chunk would still render a plausible image of the wrong thing.
    mk(p, seed) = begin
        a = zcreate(UInt16, zgroup(Zarr.DirectoryStore(p)), "0", 70, 50, 3, 2, 2; chunks = (32, 32, 1, 1, 1))
        a[:, :, :, :, :] = rand(Random.MersenneTwister(seed), UInt16, 70, 50, 3, 2, 2)
        a
    end
    cases = [(1:70, 1:50, 1:3, 1:2, 1), (20:45, 30:50, 2:3, 2, 2), (:, :, 2, 1, 1),
             (69:70, 49:50, 3, 1:2, 2), (5, 7, :, :, 1), (33:33, 1:50, 1, 1, 2)]
    try
        mktempdir() do d
            a = mk(joinpath(d, "s.ome.zarr"), 1)
            chunk_cache_budget!(0)
            ref = [a[c...] for c in cases]
            @test [cached_read(a, c...) for c in cases] == ref        # off: a passthrough
            @test chunk_cache_stats().misses == 0

            chunk_cache_budget!(64 * 2^20)
            m0 = chunk_cache_stats().misses
            cold = [cached_read(a, c...) for c in cases]
            @test cold == ref && typeof.(cold) == typeof.(ref) && size.(cold) == size.(ref)
            m1 = chunk_cache_stats().misses
            @test m1 > m0
            @test [cached_read(a, c...) for c in cases] == ref        # warm: all hits, no new decodes
            @test chunk_cache_stats().misses == m1
            @test read_native(a, 20:45, 30:50, 2:3, 2, 2) == ref[2]  # the real entry point
            @test_throws BoundsError cached_read(a, 1:10, 1:10, 1, 1, 3)

            # bounded: a budget of ~3 chunks holds at most that, and still answers correctly
            chunk_cache_budget!(3 * 32 * 32 * 2)
            @test [cached_read(a, c...) for c in cases] == ref
            st = chunk_cache_stats()
            @test st.bytes <= st.budgetBytes && st.evictions > 0

            # a rewritten store — staged elsewhere and promoted, as every writer does — is never
            # served from the old store's chunks
            chunk_cache_budget!(64 * 2^20)
            @test cached_read(a, :, :, 2, 1, 1) == ref[3]
            sleep(0.01)
            b = mk(joinpath(d, "new.ome.zarr"), 2)
            rm(joinpath(d, "s.ome.zarr"); recursive = true); mv(joinpath(d, "new.ome.zarr"), joinpath(d, "s.ome.zarr"))
            a2 = zopen(joinpath(d, "s.ome.zarr"))["0"]
            @test cached_read(a2, :, :, 2, 1, 1) == a2[:, :, 2, 1, 1] != ref[3]

            # a read that covers whole chunks (a full plane here) goes straight to Zarr.jl: nothing to save
            mf = chunk_cache_stats().misses
            @test cached_read(a2, :, :, 3, 2, 2) == a2[:, :, 3, 2, 2]
            @test chunk_cache_stats().misses == mf

            # a `.partial` store is being filled right now (live=1) — never cached
            p = mk(joinpath(d, "live.zarr.partial"), 3)
            mp = chunk_cache_stats().misses
            @test cached_read(p, :, :, 1, 1, 1) == p[:, :, 1, 1, 1]
            @test chunk_cache_stats().misses == mp
        end
    finally
        chunk_cache_budget!(0)          # global state — leave it off for every other testset
    end

    # Single-flight needs real concurrency, which this single-threaded suite does not have.
    mktempdir() do d
        child = joinpath(@__DIR__, "..", "chunk_cache_child.jl")
        render = joinpath(@__DIR__, "..", "..", "src", "image_render.jl")
        proj = dirname(Base.active_project())
        out = read(`$(Base.julia_cmd()) -t 4 --project=$proj $child $render $(joinpath(d, "s.zarr"))`, String)
        @test out == "misses=48 chunks=48 mismatches=0"
    end
end

# `spaceUnit` labels the viewer's lengths (scale bar, readout, ruler), which are `voxelUm` — already µm
# (`img_physical_sizes` converts by the stored unit). An image stored in nm must not print its µm
# lengths labelled "nm"; only an XY unit with no known factor (left unconverted) keeps its own name.
@testset "API: viewer meta — spaceUnit is the unit voxelUm is in" begin
    @test viewer_space_unit(Dict{String,Any}("PhysicalSizeX" => 500.0, "PhysicalSizeUnit" => "nanometer")) == "µm"
    @test viewer_space_unit(Dict{String,Any}("PhysicalSizeUnit" => "micrometer")) == "µm"
    @test viewer_space_unit(Dict{String,Any}()) == "µm"
    @test viewer_space_unit(Dict{String,Any}("PhysicalSizeUnit" => "furlong")) == "furlong"
    # the X axis's own unit, as `img_physical_sizes` reads it
    @test viewer_space_unit(Dict{String,Any}("PhysicalSizeUnit" => "furlong", "PhysicalSizeXUnit" => "nm",
                                             "PhysicalSizeYUnit" => "nm")) == "µm"
    # a Y left unconverted (no known factor) is not labelled µm either
    @test viewer_space_unit(Dict{String,Any}("PhysicalSizeUnit" => "micrometer", "PhysicalSizeYUnit" => "furlong")) == "furlong"
    # a movie's bar is measured along X alone (µm of X): a Y in an unknown unit does not rename it
    @test viewer_space_unit(Dict{String,Any}("PhysicalSizeUnit" => "micrometer", "PhysicalSizeYUnit" => "furlong");
                            axes = ("X",)) == "µm"
    @test viewer_space_unit(Dict{String,Any}("PhysicalSizeUnit" => "micrometer", "PhysicalSizeXUnit" => "pixel");
                            axes = ("X",)) == "pixel"
end
