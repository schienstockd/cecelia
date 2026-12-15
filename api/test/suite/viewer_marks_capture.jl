# Viewer marks + capture + labels/ids testsets — extracted from api/test/runtests.jl.
#
# Three testsets covering the viewer-adjacent HTTP surface:
#  - `API: viewer/marks — track + cell POST publishes WS frame; list drops expired`
#    (BIDIR_CONTEXT_PLAN Part 3 point-out).
#  - `API: viewer/capture write + list + read round-trip` (BIDIR share-in — capture bag).
#  - `API: labels/ids — cells + tracks enumeration + stride sampling` (viewer data primitive).
#
# No path expressions to rewrite. Extracted so runtests.jl contains only include lines +
# section-header comments — same shape as app/test/suite/*.jl.

@testset "API: viewer/marks — track + cell POST publishes WS frame; list drops expired" begin
    # BIDIR_CONTEXT_PLAN Part 3 (point-out). Every mark takes the same delivery path as `task:status`:
    # HTTP write → in-memory bag → WS broadcast. Frontend reads it and dispatches to the existing
    # setTrackHighlight / setPickHighlight setters (nothing image-render-specific here).
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    _reset_marks!()
    cap = Channel{String}(64); key = gensym("test-marks")
    lock(_ws_clients_lock) do; _ws_clients[key] = cap; end
    drain() = (fs = []; while isready(cap); push!(fs, JSON3.read(take!(cap))); end; fs)
    try
        uid = "TESTMARK"; mkpath(joinpath(tmp, uid))
        # tracks
        t(b) = _post(api_viewer_marks_tracks, b)
        @test t(Dict("imageUid"=>"I", "valueName"=>"v", "trackIds"=>[1]))[1] == 400   # projectUid required
        @test t(Dict("projectUid"=>"NOPE", "imageUid"=>"I", "valueName"=>"v", "trackIds"=>[1]))[1] == 400
        @test t(Dict("projectUid"=>uid, "imageUid"=>"I", "valueName"=>"v"))[1] == 400 # trackIds required
        @test t(Dict("projectUid"=>uid, "imageUid"=>"I", "valueName"=>"v", "trackIds"=>[]))[1] == 400
        drain()

        st, body = t(Dict("projectUid"=>uid, "imageUid"=>"IMG1", "valueName"=>"default",
                          "trackIds"=>[3, 7, 42], "focusId"=>7, "label"=>"two of interest", "ttl_s"=>60))
        @test st == 200
        r = JSON3.read(body)
        @test r.ok == true && startswith(String(r.markerId), "mark-")
        # WS frame — same shape TrackHighlight uses (trackIds), plus the marker envelope.
        frames = drain()
        @test length(frames) == 1
        f = frames[1]
        @test String(f.type) == "viewer:mark"
        @test String(f.kind) == "track"
        @test String(f.imageUid) == "IMG1"
        @test collect(f.trackIds) == [3, 7, 42]
        @test Int(f.focusId) == 7
        @test String(f.label) == "two of interest"

        # cells
        c(b) = _post(api_viewer_marks_cells, b)
        @test c(Dict("projectUid"=>uid, "imageUid"=>"I", "valueName"=>"v"))[1] == 400 # labelIds required
        drain()
        st2, body2 = c(Dict("projectUid"=>uid, "imageUid"=>"IMG1", "valueName"=>"default",
                            "labelIds"=>[101, 202], "focusId"=>101))
        @test st2 == 200
        r2 = JSON3.read(body2)
        f2 = drain()[1]
        @test String(f2.kind) == "cell"
        @test collect(f2.labels) == [101, 202]
        @test Int(f2.focusId) == 101

        # list — both live entries
        st3, body3 = api_viewer_marks_list(HTTP.Request("GET", "/api/viewer/marks?projectUid=$uid"))
        @test st3 == 200
        items = JSON3.read(body3).items
        @test length(items) == 2

        # TTL: a mark with a 1-second TTL is skipped once it's aged past that.
        _reset_marks!()
        st4, body4 = t(Dict("projectUid"=>uid, "imageUid"=>"IMG1", "valueName"=>"default",
                            "trackIds"=>[9], "ttl_s"=>1))
        @test st4 == 200
        # Force-age by rewriting the mark's createdAt via the bag. This is white-box on purpose —
        # sleeping 2s in a testset punishes CI, and the TTL branch is what needs proving.
        lock(_MARKS_LOCK) do
            for (_, m) in _MARKS_BY_PROJECT[uid]
                _MARKS_BY_PROJECT[uid][m.id] = Mark(m.id, m.kind, m.projectUid, m.imageUid,
                    m.valueName, m.ids, m.focusId, m.label, m.createdAt - 10.0, m.ttlSeconds)
            end
        end
        st5, body5 = api_viewer_marks_list(HTTP.Request("GET", "/api/viewer/marks?projectUid=$uid"))
        @test st5 == 200 && isempty(JSON3.read(body5).items)

        # UI marks (PR #5): anchor validation + WS frame carries the anchor string verbatim.
        _reset_marks!(); drain()
        u(b) = _post(api_viewer_marks_ui, b)
        @test u(Dict("projectUid"=>uid))[1] == 400                                       # anchor required
        @test u(Dict("projectUid"=>uid, "anchor"=>""))[1] == 400
        @test u(Dict("projectUid"=>"NOPE", "anchor"=>"viewer.movieSection"))[1] == 404
        stu, bodyu = u(Dict("projectUid"=>uid, "anchor"=>"nav:/segment", "label"=>"look here", "ttl_s"=>90))
        @test stu == 200
        fu = drain()[1]
        @test String(fu.type) == "viewer:mark" && String(fu.kind) == "ui"
        @test String(fu.anchor) == "nav:/segment"
        @test String(fu.label) == "look here"
        @test Int(fu.ttlSeconds) == 90

        # Freeform marks: target MUST be a captureId. live_viewer was removed — a live viewport
        # has no stable pixel frame Claude can author against without asking, so those marks
        # landed off-screen or clipped. The frozen shared frame (via CaptureViewSurface) is now
        # where every freeform mark paints.
        _reset_marks!(); drain()
        f(b) = _post(api_viewer_marks_freeform, b)
        @test f(Dict("projectUid"=>uid, "overlay"=>[Dict("kind"=>"rect")]))[1] == 400   # target required
        @test f(Dict("projectUid"=>uid, "target"=>"other", "overlay"=>[Dict("kind"=>"rect")]))[1] == 400
        @test f(Dict("projectUid"=>uid, "target"=>"live_viewer",
                 "overlay"=>[Dict("kind"=>"rect")]))[1] == 400   # live_viewer no longer accepted
        @test f(Dict("projectUid"=>uid, "target"=>"cap-20260918T175413-a1b2c3"))[1] == 400  # overlay required
        @test f(Dict("projectUid"=>uid, "target"=>"cap-20260918T175413-a1b2c3", "overlay"=>[]))[1] == 400
        # A well-formed captureId is the only valid target now. Unknown overlay kinds stripped.
        stf, bodyf = f(Dict("projectUid"=>uid,
            "target"=>"cap-20260918T175413-a1b2c3",
            "overlay"=>[
                Dict("kind"=>"circle", "geom"=>Dict("cx"=>0.5, "cy"=>0.5, "r"=>0.1)),
                Dict("kind"=>"nope", "geom"=>Dict())                                    # dropped
            ],
            "label"=>"this cell"))
        @test stf == 200
        ff = drain()[1]
        @test String(ff.kind) == "freeform"
        @test String(ff.target) == "cap-20260918T175413-a1b2c3"
        @test length(ff.overlay) == 1
        @test String(ff.overlay[1].kind) == "circle"

        # Plot point-out (PR #4b): family + plotId required, u/v finite in ~0..1, optional cell,
        # WS frame carries payload verbatim so per-family consumers filter by (family, plotId, cell).
        _reset_marks!(); drain()
        p(b) = _post(api_viewer_marks_plot, b)
        @test p(Dict("projectUid"=>uid))[1] == 400                                       # family required
        @test p(Dict("projectUid"=>uid, "family"=>"gate-scatter"))[1] == 400             # plotId required
        @test p(Dict("projectUid"=>uid, "family"=>"gate-scatter", "plotId"=>"pk"))[1] == 400   # u/v required
        @test p(Dict("projectUid"=>uid, "family"=>"gate-scatter", "plotId"=>"pk",
                     "u"=>0.5, "v"=>"nope"))[1] == 400                                   # v must be numeric
        @test p(Dict("projectUid"=>uid, "family"=>"gate-scatter", "plotId"=>"pk",
                     "u"=>0.5, "v"=>1500))[1] == 400                                     # page-off value rejected
        stp, bodyp = p(Dict("projectUid"=>uid, "family"=>"gate-scatter", "plotId"=>"gate:flow:IMG1:default:3",
                            "u"=>0.72, "v"=>0.35, "cell"=>"", "label"=>"outlier", "ttl_s"=>90))
        @test stp == 200
        fp = drain()[1]
        @test String(fp.type) == "viewer:mark" && String(fp.kind) == "plot"
        @test String(fp.family) == "gate-scatter"
        @test String(fp.plotId) == "gate:flow:IMG1:default:3"
        @test Float64(fp.u) == 0.72 && Float64(fp.v) == 0.35
        @test !haskey(fp, :cell)                                                         # omitted when empty
        @test String(fp.label) == "outlier"
        @test Int(fp.ttlSeconds) == 90
        # Multi-cell address: `cell` is carried through for subframe-addressing families.
        stp2, _ = p(Dict("projectUid"=>uid, "family"=>"image-strip", "plotId"=>"strip-abc",
                         "u"=>0.5, "v"=>0.5, "cell"=>"cell=3"))
        @test stp2 == 200
        fp2 = drain()[1]
        @test String(fp2.cell) == "cell=3"
        # A retired family name still lands, as the current one (`umap` → `cluster-map`), so the
        # cluster map's marker filter sees it.
        @test p(Dict("projectUid"=>uid, "family"=>"umap", "plotId"=>"pk", "u"=>0.5, "v"=>0.5))[1] == 200
        @test String(drain()[1].family) == "cluster-map"

        # Multi-source select (LINKED_BRUSHING follow-up): the reverse of the plot-brush emit
        # shape. Body requires kind ∈ {track, cell} + a `sources` array of {imageUid, valueName,
        # pop?, ids}; each source with missing uid/vn or empty ids is silently dropped; the
        # request 400s if nothing survives. `objectKind` on the WS frame drives the frontend's
        # scope choice + which highlight setter fans out per source.
        _reset_marks!(); drain()
        s(b) = _post(api_viewer_marks_select, b)
        @test s(Dict("projectUid"=>uid))[1] == 400                                        # kind required
        @test s(Dict("projectUid"=>uid, "kind"=>"nope",
                     "sources"=>[Dict("imageUid"=>"I","valueName"=>"v","ids"=>[1])]))[1] == 400
        @test s(Dict("projectUid"=>uid, "kind"=>"track"))[1] == 400                       # sources required
        @test s(Dict("projectUid"=>uid, "kind"=>"track", "sources"=>[]))[1] == 400
        @test s(Dict("projectUid"=>uid, "kind"=>"track",
                     "sources"=>[Dict("imageUid"=>"","valueName"=>"v","ids"=>[1])]))[1] == 400
        @test s(Dict("projectUid"=>uid, "kind"=>"track",
                     "sources"=>[Dict("imageUid"=>"I","valueName"=>"v","ids"=>[])]))[1] == 400
        # Happy path — two sources, per-source ids preserved, WS frame carries them verbatim.
        sts, bodys = s(Dict("projectUid"=>uid, "kind"=>"track",
            "sources"=>[
                Dict("imageUid"=>"imgA", "valueName"=>"flowTom", "pop"=>"root/B", "ids"=>[3, 7]),
                Dict("imageUid"=>"imgB", "valueName"=>"flowTom",                     "ids"=>[11]),
            ], "focusId"=>7, "label"=>"fastest few", "ttl_s"=>120))
        @test sts == 200
        rs = JSON3.read(bodys)
        @test rs.ok == true && startswith(String(rs.markerId), "mark-")
        fs = drain()[1]
        @test String(fs.type) == "viewer:mark"
        @test String(fs.kind) == "select" && String(fs.objectKind) == "track"
        @test length(fs.sources) == 2
        @test String(fs.sources[1].imageUid) == "imgA"
        @test String(fs.sources[1].pop) == "root/B"
        @test collect(fs.sources[1].ids) == [3, 7]
        @test String(fs.sources[2].imageUid) == "imgB"
        @test String(fs.sources[2].pop) == ""
        @test collect(fs.sources[2].ids) == [11]
        @test Int(fs.focusId) == 7
        @test String(fs.label) == "fastest few"
        @test Int(fs.ttlSeconds) == 120
    finally
        lock(_ws_clients_lock) do; delete!(_ws_clients, key); end
        _reset_marks!()
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: viewer/scratch-layer — an agent's layer is announced and read only from scratch/" begin
    # SCRATCH_VIEWS_PLAN S3: the kernel writes the store, this route announces it (`viewer:scratchLayer`),
    # and the slab reads it through `scratch=<session>` — fenced to the project's scratch/.
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    cap = Channel{String}(64); key = gensym("test-scratch-layer")
    lock(_ws_clients_lock) do; _ws_clients[key] = cap; end
    drain() = (fs = []; while isready(cap); push!(fs, JSON3.read(take!(cap))); end; fs)
    try
        proj = create_project!(name = "api-scratch-layer")
        img  = add_image!(add_set!(proj; name = "s"); name = "a")
        sess = "20261215-0930-ef56"
        post(b) = _post(api_viewer_scratch_layer, b)
        body(; kw...) = merge(Dict("projectUid" => proj.uid, "imageUid" => img.uid, "session" => sess,
                                   "kind" => "labels", "name" => "blobs"), Dict(String(k) => v for (k, v) in kw))
        # nothing on disk yet: refused, and no frame goes out
        drain()
        @test post(body())[1] == 400
        @test post(body(session = "../x"))[1] == 400
        @test post(body(imageUid = "NOPE"))[1] == 404
        @test post(delete!(body(), "name"))[1] == 400
        @test isempty(drain())
        store = joinpath(tmp, proj.uid, "scratch", sess, "layers", img.uid, "labels", "blobs.ome.zarr")
        mkpath(store)
        st, rb = post(body())
        @test st == 200 && JSON3.read(rb).ok == true
        f = only(drain())
        @test String(f.type) == "viewer:scratchLayer"
        @test (String(f.imageUid), String(f.kind), String(f.name), String(f.session)) == (img.uid, "labels", "blobs", sess)
        # the version it was written on goes out with it (the viewer draws it only over that one); a
        # bad one is refused
        drain()
        @test post(body(valueName = "../x"))[1] == 400
        @test isempty(drain())
        @test post(body(valueName = "default"))[1] == 200
        @test String(only(drain()).valueName) == "default"

        # the slab's resolver: the layer, by its own flag — never the segmentation of the same name
        zp, err = scratch_layer_store_path(proj.uid, img.uid, sess, "labels", "blobs")
        @test err === nothing && zp == realpath(store)
        @test last(scratch_layer_store_path(proj.uid, img.uid, "a/b", "labels", "blobs")) == "invalid scratch session"
        @test last(scratch_layer_store_path(proj.uid, img.uid, sess, "labels", "../blobs")) == "invalid layer name"
        @test last(scratch_layer_store_path(proj.uid, "NOPE", sess, "labels", "blobs")) == "image not found"
        @test first(scratch_layer_store_path(proj.uid, img.uid, sess, "image", "blobs")) === nothing  # by kind
        # a labels layer names no channel
        @test post(body(channel = 0))[1] == 400
        @test isempty(drain())
        # a missing layer is a 409 on the route, like a swept preview
        srv = HTTP.listen!(s -> try_serve_slab(s, s.message.target) ||
                                (HTTP.setstatus(s, 404); HTTP.startwrite(s)), "127.0.0.1", 0)
        try
            r = HTTP.get("http://127.0.0.1:$(HTTP.port(srv))/api/viewer/slab?projectUid=$(proj.uid)" *
                         "&imageUid=$(img.uid)&labels=gone&scratch=$(sess)&t=0";
                         status_exception = false, retry = false)
            @test r.status == 409
        finally
            close(srv)
        end
    finally
        lock(_ws_clients_lock) do; delete!(_ws_clients, key); end
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: viewer/scratch-layer — an image layer replaces one channel, beside a labels layer" begin
    # SCRATCH_VIEWS_PLAN S4: `show_layer(kind="image")` writes one channel-less store; the route announces
    # it with the channel it replaces, and the slab's `scratch=<session>&scratchImage=<name>` reads it in
    # place of that channel only. A labels layer under the same name is a separate store.
    axes_ms(names) = Dict("multiscales" => [Dict("axes" => [Dict("name" => n) for n in names],
                                                 "datasets" => [Dict("path" => "0")])])
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    cap = Channel{String}(64); key = gensym("test-scratch-image")
    lock(_ws_clients_lock) do; _ws_clients[key] = cap; end
    drain() = (fs = []; while isready(cap); push!(fs, JSON3.read(take!(cap))); end; fs)
    try
        proj = create_project!(name = "api-scratch-image")
        img  = add_image!(add_set!(proj; name = "s"); name = "a")
        sess = "20261215-0930-ef56"
        # the image: x-fastest 4×1, one plane, two channels (Julia dims x, y, z, c, t)
        im_store = joinpath(tmp, proj.uid, "0", img.uid, "ccidImage.ome.zarr"); mkpath(dirname(im_store))
        g = zgroup(Zarr.DirectoryStore(im_store); attrs = axes_ms(["t", "c", "z", "y", "x"]))
        a = zcreate(UInt16, g, "0", 4, 1, 1, 2, 1; chunks = (4, 1, 1, 1, 1))
        a[:, :, :, :, :] = reshape(UInt16[1, 2, 3, 4, 10, 20, 30, 40], 4, 1, 1, 2, 1)
        img.filepath = Dict("default" => "ccidImage.ome.zarr", "_active" => "default")
        save!(img)
        # the layer, channel-less as `show_layer` writes it (and as the AF preview's per-channel store)
        layer = joinpath(tmp, proj.uid, "scratch", sess, "layers", img.uid, "image", "blobs.ome.zarr")
        lg = zgroup(Zarr.DirectoryStore(layer); attrs = axes_ms(["t", "z", "y", "x"]))
        la = zcreate(UInt16, lg, "0", 4, 1, 1, 1; chunks = (4, 1, 1, 1))
        la[:, :, :, :] = reshape(UInt16[7, 8, 9, 6], 4, 1, 1, 1)

        post(b) = _post(api_viewer_scratch_layer, b)
        body(; kw...) = merge(Dict{String,Any}("projectUid" => proj.uid, "imageUid" => img.uid, "session" => sess,
                                               "kind" => "image", "name" => "blobs", "valueName" => "default"),
                              Dict{String,Any}(String(k) => v for (k, v) in kw))
        drain()
        @test post(body())[1] == 400                     # no channel: which one it replaces is required
        @test post(body(channel = -1))[1] == 400
        @test post(body(channel = "CD4"))[1] == 400      # the kernel resolves a name; the route takes an index
        @test post(body(channel = true))[1] == 400
        @test post(body(channel = 1, name = "gone"))[1] == 400   # not on disk
        @test isempty(drain())
        st, rb = post(body(channel = 1))
        @test st == 200 && JSON3.read(rb).channel == 1
        f = only(drain())
        @test (String(f.kind), String(f.name), f.channel, String(f.valueName)) == ("image", "blobs", 1, "default")
        @test !haskey(f, :t) && !haskey(f, :z)           # no span sent: drawn on every frame and plane
        # the span written, `[lo, hi)`: broadcast as given, so the viewer draws the layer only there
        @test post(body(channel = 1, t = [2, 2]))[1] == 400
        @test post(body(channel = 1, z = [-1, 1]))[1] == 400
        @test post(body(channel = 1, t = [0.5, 1]))[1] == 400
        @test post(body(channel = 1, z = [0]))[1] == 400
        @test isempty(drain())
        @test post(body(channel = 1, t = [0, 1], z = [0, 1]))[1] == 200
        f = only(drain())
        @test (collect(f.t), collect(f.z)) == ([0, 1], [0, 1])

        @test last(scratch_layer_store_path(proj.uid, img.uid, sess, "image", "blobs")) === nothing
        # no labels layer of that name yet: the kinds are separate stores
        @test first(scratch_layer_store_path(proj.uid, img.uid, sess, "labels", "blobs")) === nothing

        srv = HTTP.listen!(s -> try_serve_slab(s, s.message.target) ||
                                (HTTP.setstatus(s, 404); HTTP.startwrite(s)), "127.0.0.1", 0)
        try
            url(q) = "http://127.0.0.1:$(HTTP.port(srv))/api/viewer/slab?projectUid=$(proj.uid)" *
                     "&imageUid=$(img.uid)&valueName=default&t=0&z=0$q"
            px(q) = reinterpret(UInt16, HTTP.get(url(q); retry = false).body)
            @test px("&c=1") == UInt16[10, 20, 30, 40]                                   # the source
            @test px("&c=1&scratch=$(sess)&scratchImage=blobs") == UInt16[7, 8, 9, 6]   # the layer in its place
            @test px("&c=0") == UInt16[1, 2, 3, 4]                                       # other channels untouched
            r = HTTP.get(url("&c=1&scratch=$(sess)&scratchImage=gone"); status_exception = false, retry = false)
            @test r.status == 409                                                        # swept: draw nothing
            r = HTTP.get(url("&c=1&scratch=..&scratchImage=blobs"); status_exception = false, retry = false)
            @test r.status == 409                                                        # the fence
        finally
            close(srv)
        end
    finally
        lock(_ws_clients_lock) do; delete!(_ws_clients, key); end
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: viewer/capture write + list + read round-trip" begin
    # BIDIR_CONTEXT_PLAN Part 2 (share-in). Envelope lands under <proj>/captures/<id>/{meta.json,
    # frame.png}; list returns newest-first with `address`; read inlines the frame as a data URL.
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    # a 1×1 PNG (base64) — smallest legal payload
    png_b64 = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR4nGNgYGD4DwABBAEAfbLI3wAAAABJRU5ErkJggg=="
    frame_data_url = "data:image/png;base64," * png_b64
    try
        uid = "TESTCAP"; mkpath(joinpath(tmp, uid))
        w(b) = _post(api_viewer_capture, b)
        # guards
        @test w(Dict("frames"=>[Dict("png"=>frame_data_url)]))[1] == 400              # projectUid required
        @test w(Dict("projectUid"=>"NOPE", "frames"=>[Dict("png"=>frame_data_url)]))[1] == 404
        @test w(Dict("projectUid"=>uid))[1] == 400                                     # frames required
        @test w(Dict("projectUid"=>uid, "frames"=>[Dict("png"=>"not-a-png")]))[1] == 400
        @test w(Dict("projectUid"=>uid, "frames"=>[Dict("png"=>"data:image/jpeg;base64,/9j/AA==")]))[1] == 400  # not a PNG

        addr = Dict("projectUid"=>uid, "imageUid"=>"IMG1", "valueName"=>"default", "t"=>3)
        # Overlay mixes: palette-safe colour (magenta), NO colour (older-shape), UNKNOWN kind (dropped),
        # UNKNOWN colour (dropped from the mark's payload, mark itself preserved). Round-trip below
        # asserts what actually landed on disk.
        overlay = [Dict("kind"=>"rect", "geom"=>Dict("x"=>0.1, "y"=>0.1, "w"=>0.2, "h"=>0.2),
                        "color"=>"magenta", "strokeWidth"=>"thick",
                        "rotate"=>45.0),                                   # safelisted rotation — survives
                   Dict("kind"=>"bogus", "geom"=>Dict()),               # unknown kind — dropped
                   Dict("kind"=>"stroke", "geom"=>Dict("pts"=>[[0.0,0.0],[1.0,1.0]]),
                        "label"=>"trail", "color"=>"chartreuse",
                        "strokeWidth"=>"chunky",
                        "rotate"=>9999.0),                                 # unknown preset + out-of-range rotate — both dropped
                   Dict("kind"=>"rect", "geom"=>Dict("x"=>0.5, "y"=>0.5, "w"=>0.1, "h"=>0.1),
                        "color"=>"black",
                        "rotate"=>0.0)]                                    # zero rotation kept off the wire
        st, body = w(Dict("projectUid"=>uid, "surface"=>"viewer_frame", "address"=>addr,
                          "frames"=>[Dict("png"=>frame_data_url)], "overlay"=>overlay))
        @test st == 200
        r = JSON3.read(body)
        @test r.ok == true && !isempty(String(r.captureId))
        cap_id = String(r.captureId)
        @test occursin(r"^cap-[0-9]{8}T[0-9]{6}-[0-9a-f]{6}$", cap_id)
        cap_dir = joinpath(tmp, uid, "captures", cap_id)
        @test isdir(cap_dir) && isfile(joinpath(cap_dir, "meta.json")) && isfile(joinpath(cap_dir, "frame.png"))

        # list — newest first, address preserved, item is the one we just wrote
        st2, body2 = api_viewer_captures_list(HTTP.Request("GET",
            "/api/viewer/captures?projectUid=$uid&limit=5"))
        @test st2 == 200
        items = JSON3.read(body2).items
        @test length(items) == 1
        @test String(items[1].captureId) == cap_id
        @test String(items[1].surface) == "viewer_frame"
        @test String(items[1].address.imageUid) == "IMG1"

        # get — envelope round-trips, unknown overlay kind is dropped, frame is inlined
        st3, body3 = api_viewer_capture_get(HTTP.Request("GET",
            "/api/viewer/capture?projectUid=$uid&captureId=$cap_id"))
        @test st3 == 200
        got = JSON3.read(body3)
        @test String(got.capture.captureId) == cap_id
        @test length(got.capture.overlay) == 3                # bogus kind stripped; black rect added
        @test startswith(String(got.frame), "data:image/png;base64,")
        @test !haskey(got, :capturePath)
        # Colour safelist round-trip. Magenta survived on the rect; chartreuse was dropped from the
        # stroke's payload but the stroke itself survived (frontend resolver falls back to `white`).
        # Black safelisted for canvas-Share white-composite plots.
        @test String(got.capture.overlay[1].kind) == "rect"
        @test String(got.capture.overlay[1].color) == "magenta"
        @test String(got.capture.overlay[1].strokeWidth) == "thick"       # safelisted preset survives
        @test Float64(got.capture.overlay[1].rotate) ≈ 45.0               # in-range rotation round-trips
        @test String(got.capture.overlay[2].kind) == "stroke"
        @test !haskey(got.capture.overlay[2], :color)
        @test !haskey(got.capture.overlay[2], :strokeWidth)               # unknown preset dropped, mark preserved
        @test !haskey(got.capture.overlay[2], :rotate)                    # out-of-range rotate dropped, mark preserved
        @test String(got.capture.overlay[3].kind) == "rect"
        @test String(got.capture.overlay[3].color) == "black"
        @test !haskey(got.capture.overlay[3], :rotate)                    # zero rotation kept off the wire

        # KIWI_CAPTURE_AND_BLACKBOARD_PLAN Decision 5: `noPush=true` suppresses the paired-session
        # push and reports `push="not_requested"`. Default (flag absent) still fires the normal push
        # path — this project has no paired session in test so the outcome is `not_paired`. Absence
        # of the flag must NOT be treated as `true`.
        st_np, body_np = w(Dict("projectUid"=>uid, "surface"=>"viewer_frame", "address"=>addr,
                                "frames"=>[Dict("png"=>frame_data_url)], "noPush"=>true))
        @test st_np == 200
        @test String(JSON3.read(body_np).push) == "not_requested"
        st_dp, body_dp = w(Dict("projectUid"=>uid, "surface"=>"viewer_frame", "address"=>addr,
                                "frames"=>[Dict("png"=>frame_data_url)]))
        @test st_dp == 200
        @test String(JSON3.read(body_dp).push) == "not_paired"

        # guards on the read side
        @test api_viewer_capture_get(HTTP.Request("GET", "/api/viewer/capture"))[1] == 400
        @test api_viewer_capture_get(HTTP.Request("GET", "/api/viewer/capture?projectUid=$uid"))[1] == 400
        @test api_viewer_capture_get(HTTP.Request("GET", "/api/viewer/capture?projectUid=$uid&captureId=nope"))[1] == 400
        @test api_viewer_capture_get(HTTP.Request("GET", "/api/viewer/capture?projectUid=$uid&captureId=cap-20260101T000000-abcdef"))[1] == 404
        @test api_viewer_captures_list(HTTP.Request("GET", "/api/viewer/captures"))[1] == 400
        @test api_viewer_captures_list(HTTP.Request("GET", "/api/viewer/captures?projectUid=NOPE"))[1] == 404

        # Re-annotate lineage (Kiwi PR B). Post a second capture that references the first via
        # `previousCaptureId`; assert (a) the field round-trips into the get envelope and (b) the
        # list response surfaces it, so Kiwi can show a "refined" indicator without a per-row read.
        # Bogus previousCaptureId is silently dropped rather than stored.
        st_re, body_re = w(Dict("projectUid"=>uid, "surface"=>"viewer_frame", "address"=>addr,
                                "frames"=>[Dict("png"=>frame_data_url)], "overlay"=>[],
                                "previousCaptureId"=>cap_id))
        @test st_re == 200
        cap_id2 = String(JSON3.read(body_re).captureId)
        st_r2, body_r2 = api_viewer_capture_get(HTTP.Request("GET",
            "/api/viewer/capture?projectUid=$uid&captureId=$cap_id2"))
        @test st_r2 == 200
        @test String(JSON3.read(body_r2).capture.previousCaptureId) == cap_id
        st_l2, body_l2 = api_viewer_captures_list(HTTP.Request("GET",
            "/api/viewer/captures?projectUid=$uid&limit=5"))
        items_l2 = JSON3.read(body_l2).items
        refined = first(i for i in items_l2 if String(i.captureId) == cap_id2)
        @test String(refined.previousCaptureId) == cap_id
        # Bogus previousCaptureId (not a valid captureId shape) is dropped, not stored.
        st_re2, body_re2 = w(Dict("projectUid"=>uid, "surface"=>"viewer_frame", "address"=>addr,
                                  "frames"=>[Dict("png"=>frame_data_url)], "overlay"=>[],
                                  "previousCaptureId"=>"../../../etc/passwd"))
        @test st_re2 == 200
        cap_id3 = String(JSON3.read(body_re2).captureId)
        st_r3, body_r3 = api_viewer_capture_get(HTTP.Request("GET",
            "/api/viewer/capture?projectUid=$uid&captureId=$cap_id3"))
        @test !haskey(JSON3.read(body_r3).capture, :previousCaptureId)

        # empty list when the project has no captures dir yet
        uid2 = "TESTCAP2"; mkpath(joinpath(tmp, uid2))
        st4, body4 = api_viewer_captures_list(HTTP.Request("GET", "/api/viewer/captures?projectUid=$uid2"))
        @test st4 == 200 && isempty(JSON3.read(body4).items)

        # Multi-panel plot capture: `panels[]` round-trips, malformed entries are dropped, and the
        # list surfaces `panelCount` so Kiwi doesn't have to open the envelope for a glance row.
        panels_in = [
            Dict("panelId"=>"7", "position"=>Dict("x"=>0,   "y"=>0, "w"=>400, "h"=>300),
                 "plotRef"=>Dict("specId"=>"track_measures", "ui"=>Dict("measure"=>"live.track.speed",
                                                                          "chartType"=>"boxplot")),
                 "dataSlice"=>Dict("imageUids"=>["IMG1"], "scope"=>"per_image")),
            Dict("panelId"=>"9", "position"=>Dict("x"=>400, "y"=>0, "w"=>400, "h"=>300),
                 "plotRef"=>Dict("specId"=>"track_measures", "ui"=>Dict("measure"=>"live.track.displacement"))),
            # Malformed: no panelId → dropped. Malformed: non-numeric position → dropped.
            Dict("position"=>Dict("x"=>0, "y"=>300, "w"=>400, "h"=>300)),
            Dict("panelId"=>"11", "position"=>Dict("x"=>"nope", "y"=>0, "w"=>400, "h"=>300)),
        ]
        st_mp, body_mp = w(Dict("projectUid"=>uid, "surface"=>"plot",
                                "address"=>Dict("projectUid"=>uid,
                                                "plotSpec"=>Dict("specId"=>"multi-panel",
                                                                  "params"=>Dict("module"=>"behaviourAnalysis",
                                                                                  "panelCount"=>2))),
                                "panels"=>panels_in,
                                "workspaceOrigin"=>Dict("x"=>240, "y"=>360),
                                "frames"=>[Dict("png"=>frame_data_url)]))
        @test st_mp == 200
        cap_mp = String(JSON3.read(body_mp).captureId)
        st_mpr, body_mpr = api_viewer_capture_get(HTTP.Request("GET",
            "/api/viewer/capture?projectUid=$uid&captureId=$cap_mp"))
        @test st_mpr == 200
        got_mp = JSON3.read(body_mpr).capture
        @test length(got_mp.panels) == 2                              # two malformed entries dropped
        @test String(got_mp.panels[1].panelId) == "7"
        @test got_mp.panels[1].position.x == 0
        @test got_mp.panels[1].position.w == 400
        @test String(got_mp.panels[1].plotRef.specId) == "track_measures"
        @test String(got_mp.panels[1].plotRef.ui.measure) == "live.track.speed"
        @test String(got_mp.panels[2].plotRef.ui.measure) == "live.track.displacement"
        # workspaceOrigin round-trips numerically so a downstream "zoom to source" restores
        # panels at their exact original workspace pixels.
        @test got_mp.workspaceOrigin.x == 240
        @test got_mp.workspaceOrigin.y == 360
        # panelCount surfaces on the list row, not just in the envelope.
        st_lmp, body_lmp = api_viewer_captures_list(HTTP.Request("GET",
            "/api/viewer/captures?projectUid=$uid&limit=10"))
        items_lmp = JSON3.read(body_lmp).items
        row_mp = first(i for i in items_lmp if String(i.captureId) == cap_mp)
        @test row_mp.panelCount == 2

        # A single-plot capture with no `panels[]` field stays clean — no key added, no glitch.
        st_sp, body_sp = w(Dict("projectUid"=>uid, "surface"=>"plot",
                                "address"=>Dict("projectUid"=>uid,
                                                "plotSpec"=>Dict("specId"=>"track_measures")),
                                "frames"=>[Dict("png"=>frame_data_url)]))
        @test st_sp == 200
        cap_sp = String(JSON3.read(body_sp).captureId)
        st_spr, body_spr = api_viewer_capture_get(HTTP.Request("GET",
            "/api/viewer/capture?projectUid=$uid&captureId=$cap_sp"))
        @test !haskey(JSON3.read(body_spr).capture, :panels)
        @test !haskey(JSON3.read(body_spr).capture, :workspaceOrigin)
        # And the list row DOESN'T sprout panelCount for a single-plot capture.
        st_lsp, body_lsp = api_viewer_captures_list(HTTP.Request("GET",
            "/api/viewer/captures?projectUid=$uid&limit=10"))
        row_sp = first(i for i in JSON3.read(body_lsp).items if String(i.captureId) == cap_sp)
        @test !haskey(row_sp, :panelCount)

        # Kiwi capture management — user-driven delete + bulk clear (post-PR #3 follow-up).
        # Delete: round-trip via the handler; idempotent on a second call. Guarded regex/paths.
        del_body(id) = Vector{UInt8}(JSON3.write(Dict("projectUid"=>uid, "captureId"=>id)))
        st_d1, r_d1 = api_viewer_capture_delete(del_body(cap_id))
        @test st_d1 == 200
        @test JSON3.read(r_d1, Dict{String,Any})["deleted"] == true
        @test !isdir(cap_dir)
        st_d2, r_d2 = api_viewer_capture_delete(del_body(cap_id))
        @test st_d2 == 200
        @test JSON3.read(r_d2, Dict{String,Any})["deleted"] == false      # idempotent

        # Delete guards
        @test api_viewer_capture_delete(Vector{UInt8}(JSON3.write(Dict("projectUid"=>uid))))[1] == 400
        @test api_viewer_capture_delete(Vector{UInt8}(JSON3.write(Dict("captureId"=>cap_id))))[1] == 400
        # traversal attempt rejected by the captureId regex, not by path magic
        @test api_viewer_capture_delete(Vector{UInt8}(JSON3.write(Dict("projectUid"=>uid, "captureId"=>"../../etc/passwd"))))[1] == 400

        # Bulk clear — write a couple more captures, then clear all. Count includes the two
        # re-annotate captures written above (cap_id2, cap_id3) which weren't individually deleted,
        # the two multi-panel probes written for the panels[] round-trip (cap_mp, cap_sp), and
        # the two noPush probes (with + without the flag) above.
        # agent_run evidence (AGENT_RUN_REVIEW_PLAN Decision 6): left out of the default list, the
        # only row of `surface=agent_run`, and kept by the bulk clear below.
        st_ar, r_ar = w(Dict("projectUid"=>uid, "surface"=>"agent_run", "noPush"=>true,
                             "frames"=>[Dict("png"=>frame_data_url)]))
        @test st_ar == 200
        ar_id = String(JSON3.read(r_ar).captureId)
        list_ids(q) = [String(r.captureId) for r in JSON3.read(api_viewer_captures_list(HTTP.Request("GET",
            "/api/viewer/captures?projectUid=$uid&limit=100$q"))[2]).items]
        @test !(ar_id in list_ids(""))
        @test list_ids("&surface=agent_run") == [ar_id]
        addr2 = Dict("projectUid"=>uid, "imageUid"=>"IMG2", "t"=>0)
        for _ in 1:3
            w(Dict("projectUid"=>uid, "surface"=>"viewer_frame", "address"=>addr2,
                   "frames"=>[Dict("png"=>frame_data_url)]))
        end
        st_c, r_c = api_viewer_captures_clear(Vector{UInt8}(JSON3.write(Dict("projectUid"=>uid))))
        @test st_c == 200
        @test JSON3.read(r_c, Dict{String,Any})["cleared"] == 9
        @test isdir(joinpath(tmp, uid, "captures", ar_id))
        st_c2, r_c2 = api_viewer_captures_clear(Vector{UInt8}(JSON3.write(Dict("projectUid"=>uid))))
        @test st_c2 == 200
        @test JSON3.read(r_c2, Dict{String,Any})["cleared"] == 0
        # a projectUid naming a directory outside projects_dir() is refused by the handlers themselves
        outside = mktempdir(); mkpath(joinpath(outside, "captures", "keep"))
        ob(d) = Vector{UInt8}(JSON3.write(d))
        @test api_viewer_captures_clear(ob(Dict("projectUid"=>outside)))[1] == 400
        @test api_viewer_capture_delete(ob(Dict("projectUid"=>outside, "captureId"=>"keep")))[1] == 400
        @test api_viewer_capture(ob(Dict("projectUid"=>outside, "surface"=>"viewer_frame", "address"=>addr2,
                                          "frames"=>[Dict("png"=>frame_data_url)])))[1] == 400
        @test readdir(joinpath(outside, "captures")) == ["keep"] && isdir(joinpath(outside, "captures", "keep"))
        rm(outside; recursive = true, force = true)
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: labels/ids — cells + tracks enumeration + stride sampling" begin
    # BIDIR follow-up. Claude's mark_cells / mark_tracks kept renderering nothing because the ids
    # were guessed; this endpoint hands over the real ones. Uses the same `_gating_image` loader
    # every gating endpoint uses, so a valid id here is a valid id there.
    fx = api_fixture("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    if !api_have_fixture(fx)
        @test_skip "labelProps fixture missing"
    else
        dir = mktempdir()
        proj = joinpath(dir, "testpr")
        cp(api_fixture("testpr"), proj)
        old = Cecelia.cecelia_conf()["dirs"]["projects"]
        try
            Cecelia.cecelia_conf()["dirs"]["projects"] = dir
            g(qs) = api_labels_ids(HTTP.Request("GET", "/api/labels/ids?" * qs))

            # Guards
            @test g("")[1] == 400                                          # projectUid required
            @test g("projectUid=testpr")[1] == 400                          # imageUid required
            @test g("projectUid=testpr&imageUid=KDIeEm")[1] == 400          # valueName required
            @test g("projectUid=testpr&imageUid=KDIeEm&valueName=B&kind=nope")[1] == 400  # unknown kind
            @test g("projectUid=NOPE&imageUid=KDIeEm&valueName=B")[1] == 404
            @test g("projectUid=testpr&imageUid=NOPE&valueName=B")[1] == 404

            # Cells — real ids from the fixture. Ask for the FULL population (limit big enough)
            # so subsequent sample/limit checks have a real reference for "first" and "last".
            st, body = g("projectUid=testpr&imageUid=KDIeEm&valueName=B&kind=cells&limit=5000")
            @test st == 200
            r = JSON3.read(body)
            @test String(r.kind) == "cells"
            @test String(r.valueName) == "B"
            @test !isempty(r.ids)
            @test all(x -> x isa Integer, r.ids)
            @test Int(r.total) == length(r.ids)   # full population fetched
            @test r.sampled == false
            @test r.truncated == false

            # Limit is honoured — response ids don't exceed `limit` and `truncated` flips when the
            # population is larger.
            st2, body2 = g("projectUid=testpr&imageUid=KDIeEm&valueName=B&kind=cells&limit=3")
            r2 = JSON3.read(body2)
            @test st2 == 200
            @test length(r2.ids) <= 3
            if Int(r2.total) > 3
                @test r2.truncated == true
                @test r2.sampled == false
            end

            # Sampling — same length as limit, but sampled=true and truncated=false. The stride
            # sample is deterministic and preserves first + last of the FULL population.
            if Int(r.total) > 3
                st3, body3 = g("projectUid=testpr&imageUid=KDIeEm&valueName=B&kind=cells&limit=3&sample=true")
                r3 = JSON3.read(body3)
                @test st3 == 200
                @test length(r3.ids) == 3
                @test r3.sampled == true
                @test r3.truncated == false
                @test Int(r3.ids[1])   == Int(r.ids[1])
                @test Int(r3.ids[end]) == Int(r.ids[end])
            end

            # Tracks — the fixture is tracked (B__tracks.h5ad, 62 tracks): every track id, once.
            st4, body4 = g("projectUid=testpr&imageUid=KDIeEm&valueName=B&kind=tracks")
            @test st4 == 200
            # MAINT-EXEMPT: the expected ids come from the same copied table the route reads
            tids = (label_props(joinpath(dir, "testpr", "1", "KDIeEm", "labelProps", "B.h5ad")) |>
                    v -> select_cols(v, ["track_id"]) |> as_df).track_id
            want = sort(unique(Int[Int(t) for t in tids if !ismissing(t) && t isa Real && isfinite(t) && t >= 0]))
            @test sort(Int.(JSON3.read(body4).ids)) == want
        finally
            Cecelia.cecelia_conf()["dirs"]["projects"] = old
            rm(dir; recursive = true, force = true)
        end
    end
end

