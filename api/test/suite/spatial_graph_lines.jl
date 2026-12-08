# Neighbour-graph lines (`spatialAnalysis.cellNeighbours` → drawn edges) — the viewer route and the movie
# closure read the same `spatial_graph_segments`, so the two draw the same lines.
# Fixtures: `spatialGraph/{net,pooled}.h5ad`, the real graph builder's output over `B.h5ad` frames 0–2
# (test-data/README.md, `make_spatial_graph_fixture.py`): 219 edges per timepoint, 591 pooled.

@testset "API: neighbour-graph lines — edges, frames, look → movie, and the viewer route" begin
    src = api_fixture("testpr", "1", "KDIeEm")
    if !api_have_fixture(joinpath(src, "spatialGraph", "net.h5ad"))
        @test_skip "spatialGraph fixtures (missing)"
    else
        # the look's `spatialGraphs` reach the plan; a config with only a graph still draws overlays
        ov = _overlays_raw_from_config(Dict{String,Any}("spatialGraphs" => Dict("net" => "#00ff00")), false)
        @test ov isa AbstractDict && ov["spatialGraphs"] == Dict("net" => "#00ff00")
        @test overlay_track_plan(ov).spatial_graphs == [("net", "#00ff00")]
        @test plan_draws_lines(overlay_track_plan(ov))
        @test !plan_draws_lines(overlay_track_plan(Dict{String,Any}()))

        conf = cecelia_conf()
        dirs = get!(conf, "dirs", Dict{String,Any}())
        had = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
        dirs["projects"] = mktempdir()
        try
            proj = create_project!(name = "graph-lines")
            img = add_image!(add_set!(proj; name = "s"); name = "im", uid = "grphA")
            # calibrated, z ≠ x: on 1 µm/px the route's "in µm" below could not tell µm from pixels
            merge!(img.meta, Dict("PhysicalSizeX" => "0.5", "PhysicalSizeY" => "0.5", "PhysicalSizeZ" => "2.0"))
            save!(img)
            mkpath(img_label_props_dir(img))
            cp(joinpath(src, "labelProps", "B.h5ad"), img_label_props_path(img, "B"))
            cp(joinpath(src, "spatialGraph"), img_spatial_graph_dir(img))
            @test img_spatial_graph_suffixes(img) == ["knn", "net", "pooled"]

            # each cell's centroid and frame, by label, from its cell table (the definition of where
            # an edge is drawn: centroid to centroid, on the cells' frame)
            lp = label_props(img_label_props_path(img, "B"))
            view_centroid_cols(lp; order = [:x, :y, :z])
            df = as_df(lp; include_x = false, include_obs = false)
            cell = Dict(Int(r.label) => (Float32(r.centroid_x), Float32(r.centroid_y), Float32(r.centroid_z),
                                         round(Int, r.centroid_t)) for r in eachrow(df))

            g = spatial_graph_segments(img, "net")
            s = g.segs
            pairs = Set(zip(g.a_label, g.b_label))
            @test length(pairs) == 219 && g.n_cross_frame == 0 && g.n_unplaced == 0
            @test all(==("B"), g.a_vn) && all(==("B"), g.b_vn)
            for (a, b) in pairs
                ix = [k for k in 1:length(s) if g.a_label[k] == a && g.b_label[k] == b]
                # ≈: a piece's far end is interpolated (`_plane_pieces`), a Float32 ulp off the centroid
                ends = vcat([[s.x0[k], s.y0[k], s.z0[k]] for k in ix], [[s.x1[k], s.y1[k], s.z1[k]] for k in ix])
                at(c) = any(e -> isapprox(e, collect(c[1:3]); atol = 1f-3), ends)
                @test at(cell[a]) && at(cell[b])
                @test all(k -> s.t[k] == cell[a][4] == cell[b][4], ix)
            end
            # a piece lies within the plane it draws on (an edge across planes is split per plane)
            @test all(k -> abs((s.z0[k] + s.z1[k]) / 2 - s.plane[k]) <= 0.5, 1:length(s))
            @test length(s) > length(pairs)                  # 3D cells: some edges cross planes

            # pooled over time: edges joining two frames are counted, not drawn
            gp = spatial_graph_segments(img, "pooled")
            np = length(Set(zip(gp.a_label, gp.b_label)))
            @test gp.n_cross_frame > 0 && np + gp.n_cross_frame == 591
            @test all(k -> cell[gp.a_label[k]][4] == cell[gp.b_label[k]][4] == gp.segs.t[k], 1:length(gp))

            @test spatial_graph_segments(img, "none") === nothing

            # the movie closure: each frame's own edges, static, in the look's colour
            cl = viewer_overlay_closure(img; value_name = "", plan = overlay_track_plan(ov))
            @test cl !== nothing
            # … reading the held graph the viewer route reads (`spatial_graph_frames`), never placing
            # the whole graph again per render
            net_path = img_spatial_graph_path(img, "net")
            @test Cecelia.cache_get(Cecelia._SPATIAL_GRAPH_CACHE, String(net_path), Cecelia._spatial_graph_stamp(img, net_path)) !== nothing
            _, s0 = cl(0)
            n0 = count(==(0), s.t)
            # static, at the graph's own width: t1 = -(1 + width) (`lineWidth` in overlay_quads.wgsl)
            @test length(s0.x0) == n0 && all(==(-(1 + SPATIAL_GRAPH_WIDTH)), s0.t1)
            @test all(c -> c == RGB{N0f8}(0, 1, 0), s0.colour)
            @test s0.plane == Float64.(s.plane[s.t .== 0])
            ovw = _overlays_raw_from_config(Dict{String,Any}("spatialGraphs" => Dict("net" => "#00ff00"),
                                                             "spatialGraphWidth" => 0.5), false)
            @test all(==(-1.5), viewer_overlay_closure(img; value_name = "", plan = overlay_track_plan(ovw))(0)[2].t1)

            # the viewer route: the same lines, in µm; an absent graph is a 404
            q = "/api/viewer/spatial-graphs?projectUid=$(proj.uid)&imageUid=$(img.uid)&suffix=pooled"
            code, body = api_viewer_spatial_graphs(HTTP.Request("GET", q))
            @test code == 200
            j = JSON3.read(body)
            ux = physical_size_for_axis(first(img_physical_sizes(img)), :x)
            @test ux == 0.5
            @test j.nSegments == length(gp) && isapprox(collect(j.x0), gp.segs.x0 .* ux; rtol = 1e-6)   # Float32 µm via JSON
            @test j.nCrossFrame == gp.n_cross_frame && occursin("join two frames", j.note)
            code2, _ = api_viewer_spatial_graphs(HTTP.Request("GET", replace(q, "pooled" => "none")))
            @test code2 == 404

            # with `t`: a window of frames around it — here all three fit, so the whole graph, and
            # the window says which frames it holds
            jt = JSON3.read(last(api_viewer_spatial_graphs(HTTP.Request("GET", q * "&t=1"))))
            @test (jt.tLo, jt.tHi) == (0, 2) && jt.nSegments == jt.nTotal == length(gp)
            @test sort(collect(jt.x0)) ≈ sort(gp.segs.x0 .* Float32(ux))
            @test j.tLo === nothing && j.tHi === nothing          # no `t`: every frame, no window
            @test first(api_viewer_spatial_graphs(HTTP.Request("GET", q * "&t=x"))) == 400
            # held between requests: a second ask slices the same placed graph
            @test spatial_graph_frames(img, "pooled") === spatial_graph_frames(img, "pooled")
            # a segmentation whose table was missing when the graph was first held: its edges were
            # unplaced, and once the table is back they are placed — the hold watches every
            # segmentation the graph names, not only the ones it could place
            img2 = add_image!(add_set!(proj; name = "s2"); name = "im2", uid = "grphB")
            merge!(img2.meta, img.meta); save!(img2)
            cp(joinpath(src, "spatialGraph"), img_spatial_graph_dir(img2))
            q2 = "/api/viewer/spatial-graphs?projectUid=$(proj.uid)&imageUid=$(img2.uid)&suffix=net&t=0"
            j0 = JSON3.read(last(api_viewer_spatial_graphs(HTTP.Request("GET", q2))))
            @test j0.nSegments == 0 && j0.nUnplaced > 0
            mkpath(img_label_props_dir(img2))
            cp(joinpath(src, "labelProps", "B.h5ad"), img_label_props_path(img2, "B"))
            j1 = JSON3.read(last(api_viewer_spatial_graphs(HTTP.Request("GET", q2))))
            @test j1.nSegments > 0 && j1.nUnplaced == 0

            # segmented again after the graph was built (its mask store rewritten): drawn, but flagged —
            # a label may name another cell. Every note that applies is said, cross-frame included.
            @test !spatial_graph_segments(img, "pooled").stale
            sleep(1.1)
            mkpath(img_labels_path(img, "B")); write(joinpath(img_labels_path(img, "B"), ".zgroup"), "{}")
            @test spatial_graph_segments(img, "pooled").stale
            js = JSON3.read(last(api_viewer_spatial_graphs(HTTP.Request("GET", q))))
            @test js.stale && occursin("re-run the graph", js.note) && occursin("join two frames", js.note)
        finally
            had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        end
    end
end

# The window the viewer is sent (`spatial_graph_window`): frames grown out from `t`, after then
# before, while their edges plus the every-frame ones (-1) fit the budget; `t` itself always in.
@testset "neighbour-graph frame window" begin
    by_t = Dict(-1 => [1], 0 => [2, 3], 1 => [4], 2 => [5, 6, 7], 3 => [8])
    # from 1: {-1,1} = 2; frame 2 (+3) would make 5 > 4 → stop after; frame 0 (+2) = 4 fits
    @test spatial_graph_window(by_t, 1, 4) == (0, 1)
    @test spatial_graph_window(by_t, 1, 100) == (0, 3)
    # a frame over budget on its own is still sent, alone
    @test spatial_graph_window(by_t, 2, 1) == (2, 2)
    # a frame with no edges (past the last) still reaches back to the graph's frames
    @test spatial_graph_window(by_t, 5, 100) == (0, 5)
    # every line on every frame (a window grid, a still): no window
    @test spatial_graph_window(Dict(-1 => [1, 2]), 0, 1) === nothing
end

# A FIXED-WINDOW graph (`test-data/graph-cross/win.h5ad`, `make_spatial_graph_fixture.py`: B's frames 0–2,
# 60 µm windows → 30 µm tiles, 17 × 17 over y, x) has no edges: it is drawn as its tile borders, on every
# frame, in voxels — on a 0.5 µm/px image a 30 µm tile is 60 px — and "only between shown populations"
# keeps them, since a border joins no cells. Viewer route and movie read the same `spatial_graph_segments`.
@testset "API: a fixed-window graph is drawn as its tile borders" begin
    win = normpath(joinpath(api_test_projects_dir(), "..", "graph-cross", "win.h5ad"))
    if !api_have_fixture(win)
        @test_skip "graph-cross/win.h5ad fixture (missing)"
    else
        conf = cecelia_conf()
        dirs = get!(conf, "dirs", Dict{String,Any}())
        had = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
        dirs["projects"] = mktempdir()
        try
            proj = create_project!(name = "graph-win")
            img = add_image!(add_set!(proj; name = "s"); name = "im", uid = "grphW")
            merge!(img.meta, Dict("PhysicalSizeX" => "0.5", "PhysicalSizeY" => "0.5", "PhysicalSizeZ" => "2.0"))
            save!(img)
            mkpath(img_spatial_graph_dir(img))
            cp(win, joinpath(img_spatial_graph_dir(img), "win.h5ad"))
            grid = spatial_graph_window_grid(joinpath(img_spatial_graph_dir(img), "win.h5ad"))
            @test grid.tile == 30.0 && grid.window_size == 60.0
            @test grid.axes == ["y", "x"] && grid.shape == [17, 17]
            g = spatial_graph_segments(img, "win")
            s = g.segs
            @test length(s) == (17 + 1) + (17 + 1)            # every tile edge, both directions
            @test all(==(-1), s.t)                            # on every frame
            xs = sort(unique(s.x0[s.x0 .== s.x1]))            # vertical borders, voxels
            @test xs ≈ Float32[k * 30 / 0.5 for k in 0:17]
            @test maximum(s.y1) ≈ 17 * 30 / 0.5               # down to the last tile
            @test length(spatial_graph_between(g, Set{Tuple{String,Int}}())) == length(s)
            # the held graph (viewer route and movies) follows a recalibration, which writes neither the
            # graph file nor a cell table: the borders are placed again at the new µm per voxel
            held(img) = spatial_graph_frames(img, "win").g.segs
            @test sort(unique(held(img).x0)) ≈ Float32[k * 30 / 0.5 for k in 0:17]
            merge!(img.meta, Dict("PhysicalSizeX" => "1.0", "PhysicalSizeY" => "1.0")); save!(img)
            @test sort(unique(held(img).x0)) ≈ Float32[k * 30 / 1.0 for k in 0:17]
            # a cell-to-cell graph has no grid
            net = api_fixture("testpr", "1", "KDIeEm", "spatialGraph", "net.h5ad")   # MAINT-EXEMPT: any cell graph will do; the registry has no graph property
            @test spatial_graph_window_grid(net) === nothing
        finally
            had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        end
    end
end
