# Gating as pictures — `/api/gating/plot-image` (+ the pure `render_gate_plot`) and the
# `/api/gating/cells-image` guards. The cells still itself renders on the offline renderer
# (`offline_renderer_plumbing.jl` covers `render_view_stills`); the fixture has no image store.
using Base64, PNGFiles

@testset "API: gate plot raster — clipping, the browser's look, named gates" begin
    @test all(isapprox.(_clip_segment(-1e9, 0.5, 1e9, 0.5, 0.0, 1.0, 0.0, 1.0), (0.0, 0.5, 1.0, 0.5); atol = 1e-5))
    @test _clip_segment(2.0, 2.0, 3.0, 3.0, 0.0, 1.0, 0.0, 1.0) === nothing
    xv = Float32[0.1, 0.1, 0.9, NaN]; yv = Float32[0.1, 0.1, 0.9, 0.5]
    ticks = [Dict("pos" => 0.0, "label" => "0.0"), Dict("pos" => 1.0, "label" => "2130.0")]
    # a threshold gate spans ±1e9 on its free axis — it must clip, not walk a billion pixels
    gates = [Dict{String,Any}("kind" => "rectangle", "colour" => "#ff0000", "path" => "/hi",
                              "x_min" => 0.5, "x_max" => 1e9, "y_min" => -1e9, "y_max" => 1e9),
             Dict{String,Any}("kind" => "polygon", "colour" => "#ffffff", "path" => "/a/qc",
                              "vertices" => [[0.0, 0.0], [0.4, 0.0], [0.2, 0.4]])]
    img = @timed render_gate_plot(xv, yv, (0.0, 1.0), (0.0, 1.0), ticks, ticks, gates;
                                  xtitle = "gBT-CTV", ytitle = "volume (µm³)")
    @test img.time < 10
    m = img.value
    s = _PLOT_SCALE
    @test size(m) == ((_PLOT_PAD.top + _PLOT_SIDE + _PLOT_PAD.bottom) * s, (_PLOT_PAD.left + _PLOT_SIDE + _PLOT_PAD.right) * s)
    @test m[1, 1] == _PLOT_BG                                     # the panel colour, as on screen
    @test any(==(RGB{N0f8}(1, 0, 0)), m)                          # the red gate is drawn
    @test any(==(_PLOT_TEXT), m)                                  # a white gate is drawn in --cc-text
    @test any(c -> c == _heat_ramp(1.0), m)                       # the densest dots, in the shared heat ramp
    # text is drawn: the x title band and the y title column are not empty
    B = (_PLOT_PAD.top + _PLOT_SIDE) * s
    @test any(!=(_PLOT_BG), m[B + 20s:B + 40s, :])
    @test any(!=(_PLOT_BG), m[:, 1:(_PLOT_PAD.left - 50) * s])
    # tick labels read as the browser formats them
    @test _fmt_tick_label("2130.0") == "2.1k" && _fmt_tick_label("262000.0") == "262k"
    @test _fmt_tick_label("910.64") == "910.64" && _fmt_tick_label("0.0") == "0.0" && _fmt_tick_label("x") == "x"
    @test size(_text_mask("tick", "12"), 2) > size(_text_mask("tick", "1"), 2)
    # density: two coincident points are the max (1.0); a far lone point is lower; NaN / outside → 0
    d = point_densities([0.1, 0.1, 0.9, NaN, 5.0], [0.1, 0.1, 0.9, 0.5, 5.0], (0.0, 1.0), (0.0, 1.0))
    @test d[1] == d[2] ≈ 1.0 && 0 < d[3] < 1 && d[4] == 0 && d[5] == 0
end

@testset "API: gate plot raster — a missed rule's outline is dashed" begin
    # 5 on, 4 off along a 20-px line then on around a corner: dashes at 0–5, 9–14, 18–20 + 0–3 of the next
    d = _dashed([(0.0, 0.0, 20.0, 0.0), (20.0, 0.0, 20.0, 10.0)], 5, 4)
    want = [(0.0, 0.0, 5.0, 0.0), (9.0, 0.0, 14.0, 0.0), (18.0, 0.0, 20.0, 0.0),
            (20.0, 0.0, 20.0, 3.0), (20.0, 7.0, 20.0, 10.0)]
    @test length(d) == length(want) && all(collect(a) ≈ collect(b) for (a, b) in zip(d, want))
    # drawn: a dashed gate leaves gaps in its stroke where a solid one has none
    g = Dict{String,Any}("kind" => "rectangle", "x_min" => 0.2, "x_max" => 0.8, "y_min" => 0.2, "y_max" => 0.8,
                         "path" => "/r", "colour" => "#ff0000")
    red(img) = count(p -> p.r > 0.8 && p.g < 0.3, img)
    solid = render_gate_plot(Float64[], Float64[], (0.0, 1.0), (0.0, 1.0), [], [], [g])
    dashed = render_gate_plot(Float64[], Float64[], (0.0, 1.0), (0.0, 1.0), [], [], [merge(g, Dict("rule_ok" => false))])
    @test 0.4 * red(solid) < red(dashed) < 0.75 * red(solid)
    # a range: only the end whose rule missed is dashed (left end at 0.2, right at 0.8 of the plot width)
    rg = Dict{String,Any}("kind" => "range", "lo" => 0.2, "hi" => 0.8, "path" => "/", "colour" => "#ff0000",
                          "lo_rule_ok" => false, "hi_rule_ok" => true)
    im = render_gate_plot(Float64[], Float64[], (0.0, 1.0), (0.0, 1.0), [], [], [rg])
    W = size(im, 2); left, right = im[:, 1:W ÷ 2], im[:, W ÷ 2 + 1:end]
    @test 0.4 * red(right) < red(left) < 0.75 * red(right)
end

@testset "API: gate plot raster — gate names dodge each other (port of placeChips)" begin
    overlaps(a, b) = abs(a.x - b.x) < (a.w + b.w) / 2 && abs(a.y - b.y) < (a.h + b.h) / 2
    inside(c, W, H) = c.x - c.w / 2 >= 0 && c.x + c.w / 2 <= W && c.y - c.h / 2 >= 0 && c.y + c.h / 2 <= H
    # one chip that fits stays on its anchor; one hanging off the edge is pulled in whole
    @test _place_chips([(x = 50, y = 50, w = 20, h = 10)], 100, 100) == [(x = 50.0, y = 50.0)]
    @test _place_chips([(x = 2, y = 99, w = 60, h = 14)], 200, 100) == [(x = 30.0, y = 93.0)]
    # a quadrant's two top names, each a bit over half the plot wide: no room to part them sideways, so
    # they stack — the same case `chipPlacement.test.ts` pins for the browser
    chips = [(x = 50, y = 50, w = 105, h = 15), (x = 150, y = 50, w = 105, h = 15)]
    pos = _place_chips(chips, 200, 200)
    placed = [merge(c, p) for (c, p) in zip(chips, pos)]
    @test !overlaps(placed[1], placed[2]) && all(c -> inside(c, 200, 200), placed)
    # four labels on nearly one anchor all part, all inside
    chips = [(x = 5 + i, y = 395 - i, w = 110, h = 16) for i in 0:3]
    placed = [merge(c, p) for (c, p) in zip(chips, _place_chips(chips, 360, 400))]
    @test all(c -> inside(c, 360, 400), placed)
    @test !any(overlaps(placed[i], placed[j]) for i in 1:4 for j in i+1:4)
    # and the renderer draws a quadrant with long region names without error
    q(k) = Dict{String,Any}("kind" => "quadrant", "colour" => "#e11d48", "path" => "/CD45RA-Kat+ CD62L-hi+ $k",
                            "centre" => [0.5, 0.5], "arms" => [[1.0, 0.5], [0.5, 1.0], [0.0, 0.5], [0.5, 0.0]],
                            "quadrant" => k, "group" => "g")
    ticks = [Dict("pos" => 0.0, "label" => "0"), Dict("pos" => 1.0, "label" => "1")]
    m = render_gate_plot(Float32[0.2, 0.8], Float32[0.2, 0.8], (0.0, 1.0), (0.0, 1.0), ticks, ticks, [q(k) for k in 1:4])
    @test any(==(RGB{N0f8}(0xe1 / 255, 0x1d / 255, 0x48 / 255)), m)
end

@testset "API: /api/gating/plot-image + cells-image guards" begin
  if !api_have_fixture(api_fixture("testpr"))
    @test_skip "testpr fixture missing"
  else
    dir = mktempdir()
    cp(api_fixture("testpr"), joinpath(dir, "testpr"))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        base = "projectUid=testpr&imageUid=KDIeEm&valueName=B"
        get_(route, q) = route(HTTP.Request("GET", "/x?$base&$q"))
        gate = Dict{String,Any}("kind" => "rectangle", "x_channel" => "mean_intensity_0", "y_channel" => "area",
                                "x_min" => 0.0, "x_max" => 1000.0, "y_min" => 0.0, "y_max" => 1e9)
        _post(api_gating_pop_add, Dict{String,Any}("projectUid" => "testpr", "imageUid" => "KDIeEm",
              "valueName" => "B", "popType" => "flow", "name" => "dim", "gate" => gate, "colour" => "#e11d48"))

        st, b = get_(api_gating_plot_image, "x=mean_intensity_0&y=area")
        @test st == 200
        r = JSON3.read(b)
        png = PNGFiles.load(IOBuffer(base64decode(String(r.png))))
        @test size(png) == ((_PLOT_PAD.top + _PLOT_SIDE + _PLOT_PAD.bottom) * _PLOT_SCALE,
                            (_PLOT_PAD.left + _PLOT_SIDE + _PLOT_PAD.right) * _PLOT_SCALE)
        @test r.n == 1377
        @test length(r.gates) == 1 && r.gates[1].path == "/dim"
        @test r.gates[1].y_max == 1e9                               # stated in full, clipped only in the picture
        @test r.x.extent[1] < r.x.extent[2]

        # logicle axes: the route inverts the Float32 display coords for its extent — once a MethodError
        # in the logicle Taylor helper for low (near-zero) values
        st, b = get_(api_gating_plot_image, "x=mean_intensity_0&y=area&xt=logicle&yt=logicle")
        @test st == 200 && JSON3.read(b).x.transform.kind == "logicle"
        # each gate's `raw` is its geometry in raw values, whatever the plot's axes: the linear 1000 cut
        # stays 1000, while its logicle display coordinate does not
        g1 = only(JSON3.read(b).gates)
        @test g1.raw.x_max ≈ 1000.0 && !(g1.x_max ≈ 1000.0) && g1.raw.kind == "rectangle"

        # a swapped axis pair still draws the gate; a different pair does not
        st, b = get_(api_gating_plot_image, "x=area&y=mean_intensity_0")
        @test length(JSON3.read(b).gates) == 1
        st, b = get_(api_gating_plot_image, "x=mean_intensity_1&y=area")
        @test isempty(JSON3.read(b).gates)
        # the child's own plot: its cells only, nothing gated beneath it yet
        st, b = get_(api_gating_plot_image, "x=mean_intensity_0&y=area&pop=/dim")
        @test st == 200 && JSON3.read(b).n < 1377 && isempty(JSON3.read(b).gates)

        @test get_(api_gating_plot_image, "x=mean_intensity_0&y=area&pop=/nope")[1] == 404
        @test get_(api_gating_plot_image, "x=not_a_column&y=area")[1] == 400
        # the 400 says which column is missing, names near ones and lists what there is
        st, b = get_(api_gating_plot_image, "x=intensity&y=area")
        msg = String(JSON3.read(b).error)
        @test st == 400 && occursin("`intensity` is not a column (near: mean_intensity_0", msg)
        @test occursin("Cell columns: ", msg) && !occursin("`area`", msg)
        tcols = track_table_cols(Cecelia.init_object("testpr", "KDIeEm"), "B")
        if !isempty(tcols)                                           # a per-track column, pointed at its table
            msg = String(JSON3.read(get_(api_gating_plot_image, "x=$(first(tcols))&y=area")[2]).error)
            @test occursin("per-track column", msg)
        end
        # the distribution a gate is chosen from — the same read as the plot, so the same n
        st, b = get_(api_gating_summary, "x=mean_intensity_0&y=area")
        sm = JSON3.read(b)
        @test st == 200 && sm.n == 1377 && sm.x.n == 1377 && length(sm.x.bins) == 30
        @test sum(sum, sm.grid.counts) == 1377 && length(sm.grid.x_edges) == 21
        @test sm.x.transform.kind == "linear"
        @test !haskey(JSON3.read(get_(api_gating_summary, "x=area&y=area")[2]), :grid)   # one axis, no grid
        @test JSON3.read(get_(api_gating_summary, "x=mean_intensity_0&y=area&pop=/dim")[2]).n < 1377
        @test get_(api_gating_summary, "x=mean_intensity_0&y=area&pop=/nope")[1] == 404
        @test get_(api_gating_summary, "x=not_a_column&y=area")[1] == 400
        # a population that exists but holds no cells is an answer (n = 0), not an error
        none = merge(gate, Dict{String,Any}("x_min" => -2.0, "x_max" => -1.0))
        _post(api_gating_pop_add, Dict{String,Any}("projectUid" => "testpr", "imageUid" => "KDIeEm",
              "valueName" => "B", "popType" => "flow", "name" => "none", "gate" => none, "colour" => "#e11d48"))
        st, b = get_(api_gating_summary, "x=mean_intensity_0&y=area&pop=/none")
        @test st == 200 && JSON3.read(b).n == 0
        # a population 404 lists the populations that do exist, the requested leaf name first, so the
        # caller corrects the path in one step instead of guessing again
        msg = String(JSON3.read(get_(api_gating_summary, "x=mean_intensity_0&y=area&pop=/gone/none")[2]).error)
        @test msg == "Population not found: /gone/none — existing: /none, /dim, /Scanning, /Directed, /Meandering"

        @test get_(api_gating_plot_image, "y=area")[1] == 400
        @test get_(api_gating_cells_image, "pop=/nope")[1] == 404
        @test get_(api_gating_cells_image, "pop=/dim")[1] == 404      # the fixture has no label store / zarr
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
  end
end

# The gating plot routes read through the package's `pop_plot_cols` (docs/POPULATION.md → *The
# gate-plot read*); the API adds only the pick selection and the transforms. Pinned on the fixture:
# plotdata returns exactly the package read, the pick selection reaches every plot route on
# cell-grained maps and never on track maps, and a track gate on an aggregate nobody plots evaluates.
@testset "API: gating plot routes are a thin wrapper over pop_plot_cols" begin
  if !api_have_fixture(api_fixture("testpr"))
    @test_skip "testpr fixture missing"
  else
    dir = mktempdir()
    cp(api_fixture("testpr"), joinpath(dir, "testpr"))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        base = "projectUid=testpr&imageUid=KDIeEm&valueName=B"
        get_(route, q) = route(HTTP.Request("GET", "/x?$base&$q"))
        f32(b) = collect(reinterpret(Float32, b))
        rect(x, y, x0, x1, y0, y1) = Dict{String,Any}("kind" => "rectangle", "x_channel" => x, "y_channel" => y,
            "x_min" => x0, "x_max" => x1, "y_min" => y0, "y_max" => y1)
        add(pt, name, gate) = _post(api_gating_pop_add, Dict{String,Any}("projectUid" => "testpr",
            "imageUid" => "KDIeEm", "valueName" => "B", "popType" => pt, "name" => name, "gate" => gate))
        add("flow", "dim", rect("mean_intensity_0", "area", 0.0, 1000.0, 0.0, 1e9))
        add("track", "aggr", rect("mean_intensity_0.mean", "area.mean", 0.0, 1000.0, 0.0, 1e9))
        img = Cecelia.init_object("testpr", "KDIeEm")

        # plotdata (linear) == the package read, label-aligned, for root and a gated pop
        for pop in ("root", "/dim")
            st, b = get_(api_gating_plotdata, "popType=flow&pop=$pop&x=mean_intensity_0&y=area&z=centroid_x&withLabels=1")
            v = pop_plot_cols(img, "flow", pop, ["mean_intensity_0", "area", "centroid_x", "label"]; value_name = "B")
            buf = f32(b)
            @test st == 200 && length(buf) == 4 * length(v[1])
            @test buf[1:4:end] == Float32.(v[1]) && buf[3:4:end] == Float32.(v[3]) && buf[4:4:end] == Float32.(v[4])
        end
        @test length(f32(get_(api_gating_plotdata, "popType=flow&pop=root&x=mean_intensity_0&y=area")[2])) == 2 * 1377
        # missing x/y → no points; a missing colour-by measure → NaN per dot, never fewer dots
        @test isempty(f32(get_(api_gating_plotdata, "popType=flow&pop=root&x=mean_intensity_0&y=nope")[2]))
        z = f32(get_(api_gating_plotdata, "popType=flow&pop=root&x=mean_intensity_0&y=area&z=nope")[2])
        @test length(z) == 3 * 1377 && all(isnan, z[3:3:end])
        # unknown pop → empty plot / n 0, but 404 where the route resolves the pop itself
        @test isempty(f32(get_(api_gating_plotdata, "popType=flow&pop=/nope&x=mean_intensity_0&y=area")[2]))
        @test JSON3.read(get_(api_gating_plotmeta, "popType=flow&pop=/nope&x=mean_intensity_0&y=area")[2]).n == 0
        @test get_(api_gating_stats, "popType=flow&pop=/nope")[1] == 404
        @test get_(api_gating_summary, "popType=flow&pop=/nope&x=mean_intensity_0&y=area")[1] == 404
        @test get_(api_gating_summary, "popType=flow&pop=root&x=nope&y=area")[1] == 400

        # the pick selection: a plot of it is exactly the picked cells, on every cell-grained route
        labs = Int.(pop_plot_cols(img, "flow", "root", ["label"]; value_name = "B")[1])
        pick = labs[3:2:80]
        _set_pick_selection!(img._dir, "B", pick)
        try
            st, b = get_(api_gating_plotdata, "popType=flow&pop=/Pick%20selection&x=mean_intensity_0&y=area&withLabels=1")
            @test Int.(f32(b)[3:3:end]) == pick
            @test JSON3.read(get_(api_gating_plotmeta, "popType=flow&pop=/Pick%20selection&x=mean_intensity_0&y=area")[2]).n == length(pick)
            @test JSON3.read(get_(api_gating_stats, "popType=flow&pop=/Pick%20selection")[2]).count == length(pick)
            @test JSON3.read(get_(api_gating_summary, "popType=flow&pop=/Pick%20selection&x=mean_intensity_0&y=area")[2]).n == length(pick)
            # never on a track map — its labels are track ids — so the track tree doesn't list it either
            @test get_(api_gating_stats, "popType=track&pop=/Pick%20selection")[1] == 404
            @test occursin("Pick selection", String(get_(api_gating_pop_tree, "popType=flow")[2]))
            @test !occursin("Pick selection", String(get_(api_gating_pop_tree, "popType=track")[2]))
            # the NEXT pick keeps the pop's uid: clients key its plot highlight on the uid, and a new uid
            # read as "deleted" and switched the highlight off on every pick after the first
            pick_uid() = only(p.uid for p in JSON3.read(get_(api_gating_pop_tree, "popType=flow")[2]).tree.populations
                              if p.name == "Pick selection")
            u1 = pick_uid()
            _set_pick_selection!(img._dir, "B", labs[4:2:81])
            @test pick_uid() == u1
        finally
            _set_pick_selection!(img._dir, "B", Int[])
        end

        # track: one point per track; a gate on aggregates the axes don't name still evaluates
        tp = track_props(img; value_name = "B", cell_measures = ["mean_intensity_0", "area"])
        keep = (0 .<= tp[!, "mean_intensity_0.mean"] .<= 1000) .& (0 .<= tp[!, "area.mean"] .<= 1e9)
        b = f32(get_(api_gating_plotdata, "popType=track&pop=/aggr&x=live.track.speed&y=live.track.duration&withLabels=1")[2])
        @test Int.(b[3:3:end]) == Int.(tp.label[keep]) && 0 < count(keep) < size(tp, 1)
        @test length(f32(get_(api_gating_plotdata, "popType=track&pop=root&x=live.track.speed&y=live.track.duration")[2])) == 2 * size(tp, 1)
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
  end
end

# A derived `_tracked` set is what tracking makes and tasks take as input (`B/_tracked`,
# `B/dim/_tracked`), so the read routes must find it too. They defaulted to `popType=flow`, whose map
# never carries the derived sets — an unattended agent's gate_stats on `/P14qc/_tracked` 404'd while
# clustTracks accepted the same path. `read_pop_type` is the shared rule: discover from the path when
# no popType is sent, and read a derived leaf asked for under its stored map (`flow`) as `live`.
@testset "API: gating read routes resolve derived _tracked sets" begin
  if !api_have_fixture(api_fixture("testpr"))
    @test_skip "testpr fixture missing"
  else
    dir = mktempdir()
    cp(api_fixture("testpr"), joinpath(dir, "testpr"))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        base = "projectUid=testpr&imageUid=KDIeEm&valueName=B"
        get_(route, q) = route(HTTP.Request("GET", "/x?$base&$q"))
        _post(api_gating_pop_add, Dict{String,Any}("projectUid" => "testpr", "imageUid" => "KDIeEm",
            "valueName" => "B", "popType" => "flow", "name" => "dim",
            "gate" => Dict{String,Any}("kind" => "rectangle", "x_channel" => "mean_intensity_0",
                "y_channel" => "area", "x_min" => 0.0, "x_max" => 1000.0, "y_min" => 0.0, "y_max" => 1e9)))
        img = Cecelia.init_object("testpr", "KDIeEm")
        # the counts the task read gives for the same paths
        want(p) = size(pop_df_multi(img, [p]; value_name = "B"), 1)
        @test read_pop_type(img, "B", "/dim/_tracked") == "live"
        @test read_pop_type(img, "B", "/dim/_tracked", "flow") == "live"     # flow's map + derived = live
        @test read_pop_type(img, "B", "/dim", "flow") == "flow"
        @test read_pop_type(img, "B", "/dim/_tracked", "track") == "track"   # an explicit other type stands
        for (q, p) in (("pop=/_tracked", "/_tracked"), ("pop=/dim/_tracked", "/dim/_tracked"),
                       ("popType=flow&pop=/dim/_tracked", "/dim/_tracked"))
            st, b = get_(api_gating_stats, q)
            @test st == 200
            @test JSON3.read(b).count == want(p) > 0
        end
        # a plain gate with no popType still reads as cells
        @test JSON3.read(get_(api_gating_stats, "pop=/dim")[2]).count == want("/dim")
        @test get_(api_gating_stats, "pop=/nope")[1] == 404
        # membership over a gate AND its tracked subset in one request
        st, b = get_(api_gating_membership, "pops=/dim,/dim/_tracked")
        mem = JSON3.read(b).membership
        @test st == 200 && length(mem[Symbol("/dim/_tracked")]) == want("/dim/_tracked") < length(mem[Symbol("/dim")])
        # the summary a gate is chosen from reads the same set
        st, b = get_(api_gating_summary, "pop=/dim/_tracked&x=mean_intensity_0&y=area")
        @test st == 200 && JSON3.read(b).n == want("/dim/_tracked")
        # …and so do the plot reads (they don't 404 — an unresolved pop was a silently EMPTY plot)
        @test length(collect(reinterpret(Float32, get_(api_gating_plotdata,
            "pop=/dim/_tracked&x=mean_intensity_0&y=area")[2]))) == 2 * want("/dim/_tracked")
        @test JSON3.read(get_(api_gating_plotmeta, "pop=/dim/_tracked&x=mean_intensity_0&y=area")[2]).n ==
              want("/dim/_tracked")
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
  end
end

# The board route REPORTS a population it stored under a different path. A gate holding every cell makes
# `/_tracked` a copy of `/all/_tracked`, so the picker hides it; a board asking for `B/_tracked` is stored
# as `B/all/_tracked` (board_pop_ref) — and the reply says so, per plot. The board enumerates a
# project's SETS, so the tracked fixture table is placed in a real set rather than used as `testpr`.
@testset "API: boards/add reports resolved populations" begin
  h5 = api_fixture("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
  if !api_have_fixture(h5)
    @test_skip "testpr fixture missing"
  else
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp = mktempdir(); dirs["projects"] = tmp
    try
        proj = create_project!(name = "boards-add-resolved")
        img = add_image!(add_set!(proj; name = "s"); name = "i", meta = Dict{String,Any}("ori_path" => "/tmp/x.tif"))
        mkpath(joinpath(img._dir, "labelProps"))
        cp(h5, joinpath(img._dir, "labelProps", "B.h5ad"))
        img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"; save!(img)
        @test _post(api_gating_pop_add, Dict{String,Any}("projectUid" => proj.uid, "imageUid" => img.uid,
            "valueName" => "B", "popType" => "flow", "name" => "all",
            "gate" => Dict{String,Any}("kind" => "rectangle", "x_channel" => "mean_intensity_0",
                "y_channel" => "area", "x_min" => -1e12, "x_max" => 1e12, "y_min" => -1e12, "y_max" => 1e12)))[1] == 200
        # Kiwi's proposal dry run (the same expander) says so too
        kr = _kiwi_resolve_proposedPlot(proj.uid, Dict{String,Any}("kind" => "proposedPlot",
                                        "plot" => "track_measures", "pops" => ["B/_tracked"]))
        @test kr["ok"] == true && kr["detail"] == "draws B/_tracked as B/all/_tracked"
        add(name, pops) = _post(api_boards_add, Dict{String,Any}("projectUid" => proj.uid, "name" => name,
            "plots" => [Dict{String,Any}("plot" => "track_measures", "pops" => pops)]))
        st, b = add("aliased", ["B/_tracked"])
        r = JSON3.read(b)
        @test st == 200
        @test length(r.resolvedPops) == 1
        @test (r.resolvedPops[1].plot, String(r.resolvedPops[1].asked), String(r.resolvedPops[1].stored)) ==
              (1, "B/_tracked", "B/all/_tracked")
        # …and once that board exists, Kiwi finds it under the asked name rather than adding a duplicate
        st, o = kiwi_open_proposed_plot(proj.uid, Dict{String,Any}("kind" => "proposedPlot",
                                        "plot" => "track_measures", "pops" => ["B/_tracked"]))
        @test st == 200 && o["created"] == false && o["board"] == "aliased"
        @test occursin("already on board", _kiwi_resolve_proposedPlot(proj.uid, Dict{String,Any}(
            "kind" => "proposedPlot", "plot" => "track_measures", "pops" => ["B/_tracked"]))["detail"])
        st, b = add("exact", ["B/all/_tracked"])
        @test st == 200 && isempty(JSON3.read(b).resolvedPops)        # nothing substituted → empty, present
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
  end
end

# An unparameterised logicle / asinh axis takes its parameters from the channel's own data (the
# flow-cytometer defaults squash imaging intensities into a sliver); a parameter the caller sends wins,
# and plotmeta reports the full spec so the client draws, fetches and stores gates in that one transform.
@testset "API: data-derived transform parameters (logicle top, asinh cofactor)" begin
    raw = collect(0.0:100.0)
    t = _auto_params(LogicleTransform(), Dict{String,String}(), "x", raw)
    @test t isa LogicleTransform && t.T == 100.0 && t.W == 0.5 && t.M == 4.5
    @test _auto_params(LogicleTransform(), Dict("xT" => "262144"), "x", raw).T == 262144.0   # sent → kept
    a = _auto_params(AsinhTransform(), Dict{String,String}(), "y", raw)
    @test a isa AsinhTransform && a.cofactor ≈ 0.01 * 99.0                                  # 1 % of p99
    @test _auto_params(AsinhTransform(cofactor = 5), Dict("ycof" => "5"), "y", raw).cofactor == 5.0
    @test _auto_params(LogicleTransform(), Dict{String,String}(), "x", [0.0, -1.0]).T == 262144.0   # nothing positive
    @test _auto_params(LinearTransform(), Dict{String,String}(), "x", raw) isa LinearTransform

    if !api_have_fixture(api_fixture("testpr"))
        @test_skip "testpr fixture missing"
    else
        dir = mktempdir()
        cp(api_fixture("testpr"), joinpath(dir, "testpr"))
        old = Cecelia.cecelia_conf()["dirs"]["projects"]
        try
            Cecelia.cecelia_conf()["dirs"]["projects"] = dir
            base = "projectUid=testpr&imageUid=KDIeEm&valueName=B&x=mean_intensity_0&y=area&autoLinear=1"
            meta(q) = JSON3.read(api_gating_plotmeta(HTTP.Request("GET", "/x?$base&$q"))[2])
            img = Cecelia.init_object("testpr", "KDIeEm")
            xmax = maximum(filter(isfinite, _plot_cols_raw(img, "B", "flow", ["mean_intensity_0"], ROOT)[1]))
            m = meta("xt=logicle&yt=asinh")
            @test String(m.xSpec.kind) == "logicle" && m.xSpec.T ≈ xmax
            @test String(m.ySpec.kind) == "asinh" && m.ySpec.cofactor > 0
            m = meta("xt=logicle&xT=262144&xW=0.5&xM=4.5&xA=0&yt=asinh&ycof=7")
            @test m.xSpec.T == 262144.0 && m.ySpec.cofactor == 7.0
            # the picture route (MCP gate_plot) derives the same parameters and says which it used
            pi = JSON3.read(api_gating_plot_image(HTTP.Request("GET", "/x?$base&xt=logicle&yt=linear"))[2])
            @test pi.x.transform.T ≈ xmax
            # the histogram an agent picks cuts from is in the same coordinates…
            sm = JSON3.read(api_gating_summary(HTTP.Request("GET", "/x?$base&xt=logicle&yt=linear"))[2])
            @test sm.x.transform.T ≈ xmax
            # …and a gate it writes without parameters is stored in them, not the cytometer default
            ids = Dict{String,Any}("projectUid" => "testpr", "imageUid" => "KDIeEm", "valueName" => "B")
            st, b = api_gating_pop_add_gate(Vector{UInt8}(JSON3.write(merge(ids, Dict("name" => "bare",
                "gate" => Dict("kind" => "rectangle", "x_channel" => "mean_intensity_0", "y_channel" => "area",
                               "x_transform" => Dict("kind" => "logicle"), "x_min" => 0.1, "x_max" => 0.5,
                               "y_min" => 0, "y_max" => 1e9))))))
            @test st == 200 && JSON3.read(b).gate.x_transform.T ≈ xmax
            st, b = api_gating_pop_add_gate(Vector{UInt8}(JSON3.write(merge(ids, Dict("name" => "explicit",
                "gate" => Dict("kind" => "rectangle", "x_channel" => "mean_intensity_0", "y_channel" => "area",
                               "x_transform" => Dict("kind" => "asinh", "cof" => 150), "x_min" => 0.1, "x_max" => 0.5,
                               "y_min" => 0, "y_max" => 1e9))))))
            @test st == 200 && JSON3.read(b).gate.x_transform.cofactor == 150.0   # sent → kept
            # the general routes (the autonomous add_gate / set_gate) fill a bare transform the same way
            ids2 = merge(ids, Dict{String,Any}("popType" => "flow"))
            bare = Dict{String,Any}("kind" => "rectangle", "x_channel" => "mean_intensity_0", "y_channel" => "area",
                                    "x_transform" => Dict("kind" => "logicle"), "x_min" => 0.1, "x_max" => 0.5,
                                    "y_min" => 0, "y_max" => 1e9)
            @test _post(api_gating_pop_add, merge(ids2, Dict("name" => "gen", "gate" => bare)))[1] == 200
            @test _post(api_gating_pop_set_gate, merge(ids2, Dict("path" => "/gen", "gate" => bare)))[1] == 200
            m = load_pop_tree(img; value_name = "B", pop_type = "flow")
            @test pop_at(m, "/gen").gate.x_transform.T ≈ xmax
            # plotdata sent a bare kind lands in the coordinates plotmeta reported
            buf = reinterpret(Float32, api_gating_plotdata(HTTP.Request("GET", "/x?$base&xt=logicle&yt=linear"))[2])
            full = reinterpret(Float32, api_gating_plotdata(HTTP.Request("GET",
                       "/x?$base&xt=logicle&xT=$(xmax)&xW=0.5&xM=4.5&xA=0&yt=linear"))[2])
            @test buf ≈ full
            # the reported spec reproduces the extent plotmeta drew — plotdata sent it gets the same axes
            m = meta("xt=logicle&yt=linear&x0=1")
            @test m.xExtent[2] >= apply_transform(LogicleTransform(T = m.xSpec.T), xmax) - 1e-6
        finally
            Cecelia.cecelia_conf()["dirs"]["projects"] = old
        end
    end
end

# The example sheet's choices and the cells view's query parsing, pinned without an image store (the
# stills themselves render through `render_view_stills`, covered by offline_renderer_plumbing.jl).
@testset "API: gate examples — which cells, the edge distance, the sheet" begin
    # distance to a rectangle's edge, both axes scaled to the cells' own 1–99 % range (x: 10 units)
    g = RectangleGate("a", "b", 2.0, 8.0, 2.0, 8.0)
    xs = collect(0.0:10.0); ys = [2.0 + 6.0 * (i - 1) / 10 for i in 1:11]   # y spans 6 units → scale 6
    d = _gate_edge_distance(g, xs, ys)
    @test d[3] ≈ 0.0                                  # x = 2, on the left edge
    @test d[2] ≈ 0.1                                  # x = 1: one unit of a 10-unit range outside
    @test d[6] ≈ min(0.3, (ys[6] - 2.0) / 6, (8.0 - ys[6]) / 6)
    poly = PolygonGate("a", "b", [(2.0, 2.0), (8.0, 2.0), (8.0, 8.0), (2.0, 8.0)])
    @test _gate_edge_distance(poly, xs, ys) ≈ d       # the same square as a polygon
    @test isinf(_gate_edge_distance(g, [NaN, 1.0], [1.0, 2.0])[1])
    ins = inside(g, xs, ys)
    # boundary: n per side, nearest first, each from its own side
    p = _example_picks("boundary", 2, ins, d)
    @test [x[1] for x in p] == ["inside", "inside", "outside", "outside"]
    @test all(ins[i] for (s, i, _) in p if s == "inside") && !any(ins[i] for (s, i, _) in p if s == "outside")
    @test issorted([x[3] for x in p if x[1] == "inside"]) && issorted([x[3] for x in p if x[1] == "outside"])
    @test _example_picks("boundary", 2, ins, d; seed = 7) == p     # the nearest band IS n here: no draw
    # random: only inside cells, seeded
    r = _example_picks("random", 3, ins, nothing; seed = 3)
    @test length(r) == 3 && all(ins[i] for (_, i, _) in r) && isequal(r, _example_picks("random", 3, ins, nothing; seed = 3))
    @test isempty(_example_picks("random", 3, falses(4), nothing))

    @test _parse_z("") == (nothing, nothing) && _parse_z("12")[1] == 12:12 && _parse_z("14-10")[1] == 10:14
    @test _parse_z("a")[2] !== nothing
    @test _parse_region("10,20,30,60")[1] == (; x = 10:29, y = 20:59)
    @test _parse_region("30,20,10,60")[2] !== nothing && _parse_region("1,2,3")[2] !== nothing

    # the sheet: a row per side, a pair (raw | outline) per cell, the row's colour as a bar above it
    tile(c) = (io = IOBuffer(); PNGFiles.save(io, fill(c, 10, 10)); take!(io))
    red, blue = RGB{N0f8}(1, 0, 0), RGB{N0f8}(0, 0, 1)
    pr = (raw = tile(red), outline = tile(blue))
    sheet = PNGFiles.load(IOBuffer(_example_sheet([[pr, pr], [pr]], [RGB{N0f8}(0, 1, 0), RGB{N0f8}(1, 0, 1)])))
    @test size(sheet) == (2 * (6 + 10) + 3 * 6, 2 * (2 * 10 + 2) + 3 * 6)
    @test sheet[7, 7] == RGB{N0f8}(0, 1, 0)               # the inside row's bar
    @test sheet[13, 7] == red && sheet[13, 7 + 12] == blue  # raw, then outline
end

@testset "API: gate examples + cells view guards" begin
  if !api_have_fixture(api_fixture("testpr"))
    @test_skip "testpr fixture missing"
  else
    dir = mktempdir()
    cp(api_fixture("testpr"), joinpath(dir, "testpr"))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        base = "projectUid=testpr&imageUid=KDIeEm&valueName=B"
        get_(route, q) = route(HTTP.Request("GET", "/x?$base&$q"))
        @test get_(api_gating_examples, "pop=/nope")[1] == 404
        @test api_gating_examples(HTTP.Request("GET", "/x?projectUid=testpr&imageUid=KDIeEm&valueName=zz&pop=/x"))[1] == 404
        @test get_(api_gating_examples, "parent=root&gate=%7B")[1] == 422            # not JSON
        @test get_(api_gating_examples, "parent=root&gate=%7B%7D")[1] == 422         # not a gate
        @test get_(api_gating_examples, "mode=all&pop=/x")[1] == 422
        @test get_(api_gating_cells_image, "pops=/nope")[1] == 404
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
  end
end

# #3159: the gate views read gates only. A path that is a population of ANOTHER pop type on the same
# segmentation (a cluster pop asked of gate_plot) says so and names what reads it, instead of a
# "not found" that lists only the gates; a path that exists nowhere still gets the ranked flow list.
@testset "API: gate views name a cluster population's pop type in the 404" begin
  fx = fixture_for(:cells)                       # any cell table: the assertions count its own cells
  if fx === nothing
    @test_skip "cell-table fixture missing"
  else
    dir = mktempdir()
    cp(fx.project, joinpath(dir, basename(fx.project)))
    puid, uid, vn = basename(fx.project), fx.uid, fx.value_name
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        img = Cecelia.init_object(puid, uid)
        p = img_label_props_path(img, vn)
        labs = (label_props(p) |> select_cols(["label"]) |> as_df)[!, "label"]
        label_props(p) |> add_obs(Cecelia.DataFrames.DataFrame("label" => labs,
            "clusters.immune" => Float64[mod(l, 5) for l in labs])) |> save!
        cm = Cecelia.PopulationTree(; pop_type = "clust", value_name = vn)
        add_pop!(cm, "CD20 B"; filter_measure = "clusters.immune", filter_fun = "in", filter_values = [1])
        save_pop_tree!(cm, img)
        gate = Dict{String,Any}("kind" => "rectangle", "x_channel" => "mean_intensity_0", "y_channel" => "area",
                                "x_min" => 0.0, "x_max" => 1000.0, "y_min" => 0.0, "y_max" => 1e9)
        _post(api_gating_pop_add, Dict{String,Any}("projectUid" => puid, "imageUid" => uid,
              "valueName" => vn, "popType" => "flow", "name" => "dim", "gate" => gate, "colour" => "#e11d48"))
        base = "projectUid=$puid&imageUid=$uid&valueName=$vn"
        get_(route, q) = route(HTTP.Request("GET", "/x?$base&$q"))
        hint = "Population not found: /CD20 B — it is a clust population and this view reads gates only; " *
               "gate_stats, gate_histogram and gate_cells_view read any type"
        # (gate_cells_view draws any type since #3139 — its own testset below)
        for (route, q) in ((api_gating_plot_image, "x=mean_intensity_0&y=area&pop=/CD20%20B"),
                           (api_gating_examples, "pop=/CD20%20B"))
            st, b = get_(route, q)
            @test st == 404 && String(JSON3.read(b).error) == hint
        end
        # what the hint points at does read it
        st, b = get_(api_gating_stats, "pop=/CD20%20B")
        @test st == 200 && JSON3.read(b).count == count(l -> mod(l, 5) == 1, labs)
        @test get_(api_gating_summary, "x=mean_intensity_0&y=area&pop=/CD20%20B")[1] == 200
        # a path in no map keeps the ranked list of the gates
        msg = String(JSON3.read(get_(api_gating_plot_image, "x=mean_intensity_0&y=area&pop=/gone/dim")[2]).error)
        @test msg == "Population not found: /gone/dim — existing: /dim"
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
  end
end

# #3184: stats, summary (gate_histogram) and membership read any pop type, so a path in no map lists the
# populations of every type — on a label set holding only cluster pops too, where the gates-only list
# said there were none.
@testset "API: a mistyped path on stats, summary and membership lists every type's populations" begin
  fx = fixture_for(:cells)                       # any cell table: the populations are made here
  if fx === nothing
    @test_skip "cell-table fixture missing"
  else
    dir = mktempdir()
    cp(fx.project, joinpath(dir, basename(fx.project)))
    puid, uid, vn = basename(fx.project), fx.uid, fx.value_name
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        img = Cecelia.init_object(puid, uid)
        for pt in Cecelia.POP_TYPE_PROBE_ORDER   # start from an empty map in every type
            save_pop_tree!(Cecelia.PopulationTree(; pop_type = pt, value_name = vn), img)
        end
        p = img_label_props_path(img, vn)
        labs = Int.((label_props(p) |> select_cols(["label"]) |> as_df)[!, "label"])
        label_props(p) |> add_obs(Cecelia.DataFrames.DataFrame("label" => labs,
            "clusters.k" => Float64[mod(l, 2) for l in labs])) |> save!
        cm = Cecelia.PopulationTree(; pop_type = "clust", value_name = vn)
        add_pop!(cm, "odd"; filter_measure = "clusters.k", filter_fun = "in", filter_values = [1])
        save_pop_tree!(cm, img)
        base = "projectUid=$puid&imageUid=$uid&valueName=$vn"
        reply(route, q) = ((st, b) = route(HTTP.Request("GET", "/x?$base&$q"));
                           (st, String(get(JSON3.read(b), :error, ""))))
        reads = ((api_gating_stats, "pop="), (api_gating_summary, "x=label&y=label&pop="),
                 (api_gating_membership, "pops="))
        for (route, q) in reads, pt in ("", "&popType=flow", "&popType=clust")
            @test reply(route, q * "/gone/odd" * pt) == (404, "Population not found: /gone/odd — existing: /odd")
        end
        for (route, q) in reads
            @test reply(route, q * "/odd&popType=flow") == (404,
                "Population not found: /odd under popType flow — it is a clust population; leave popType out to find it")
        end
        # the path is checked before the columns: a mistyped track population's are not in the cell table
        @test reply(api_gating_summary, "x=no_such&y=no_such&pop=/gone/odd") ==
              (404, "Population not found: /gone/odd — existing: /odd")

        gate = Dict{String,Any}("kind" => "rectangle", "x_channel" => "label", "y_channel" => "label",
                                "x_min" => -1.0, "x_max" => 1e9, "y_min" => -1.0, "y_max" => 1e9)
        _post(api_gating_pop_add, Dict{String,Any}("projectUid" => puid, "imageUid" => uid,
              "valueName" => vn, "popType" => "flow", "name" => "all", "gate" => gate, "colour" => "#e11d48"))
        for (route, q) in reads
            @test reply(route, q * "/gone/odd") == (404, "Population not found: /gone/odd — existing: /odd, /all")
        end
        # beside a population of another type, the path in no map is the one reported
        @test reply(api_gating_membership, "pops=/odd,/al") ==
              (404, "Population not found: /al — existing: /all, /odd")
        # and a population that exists is not called missing
        @test reply(api_gating_membership, "pops=/all,/odd") == (404, "/odd is a clust population, and the " *
            "populations asked for are of several types — ask for one type at a time")
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
  end
end

# #3139: gate_cells_view draws ANY population type — the path is looked up across the label set's pop
# types (as gate_stats does), so a cluster pop just made by add_cluster_pops is drawn, alone or beside a
# gate. A `popType` that does not hold the path names the type that does; a path in no map lists the
# populations of every type.
@testset "API: gate_cells_view draws cluster populations" begin
  fx = fixture_for(:cells, Symbol("image-store"), Symbol("label-store"))   # the view renders the image
  if fx === nothing
    @test_skip "image + label store fixture missing"
  else
    dir = mktempdir()
    cp(fx.project, joinpath(dir, basename(fx.project)))
    puid, uid, vn = basename(fx.project), fx.uid, fx.value_name
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        img = Cecelia.init_object(puid, uid)
        p = img_label_props_path(img, vn)
        labs = Int.((label_props(p) |> select_cols(["label"]) |> as_df)[!, "label"])
        label_props(p) |> add_obs(Cecelia.DataFrames.DataFrame("label" => labs,
            "clusters.k" => Float64[mod(l, 2) for l in labs])) |> save!
        cm = Cecelia.PopulationTree(; pop_type = "clust", value_name = vn)
        add_pop!(cm, "odd"; filter_measure = "clusters.k", filter_fun = "in", filter_values = [1],
                 colour = "#0ea5e9")
        save_pop_tree!(cm, img)
        n_odd = count(isodd, labs)
        @test 0 < n_odd < length(labs)
        gate = Dict{String,Any}("kind" => "rectangle", "x_channel" => "label", "y_channel" => "label",
                                "x_min" => -1.0, "x_max" => 1e9, "y_min" => -1.0, "y_max" => 1e9)
        _post(api_gating_pop_add, Dict{String,Any}("projectUid" => puid, "imageUid" => uid,
              "valueName" => vn, "popType" => "flow", "name" => "all", "gate" => gate, "colour" => "#e11d48"))
        base = "projectUid=$puid&imageUid=$uid&valueName=$vn"
        get_(route, q) = route(HTTP.Request("GET", "/x?$base&$q"))

        st, b = get_(api_gating_cells_image, "pop=/odd")
        r = JSON3.read(b)
        @test st == 200
        if st == 200
            @test r.pop == "/odd" && r.parent == "root"
            @test r.inside == n_odd && r.outside == length(labs) - n_odd
            @test !isempty(base64decode(String(r.png)))
        end
        # a gate and a cluster pop side by side, each in its own colour
        st, b = get_(api_gating_cells_image, "pops=/all,/odd")
        @test st == 200
        if st == 200
            ps = JSON3.read(b).pops
            @test [String(x.path) for x in ps] == ["/all", "/odd"]
            @test ps[2].colour == "#0ea5e9" && ps[2].atT == n_odd && ps[1].atT == length(labs)
        end
        # picked before its run was re-run: the picture says so, for that population only
        @test JSON3.read(b).pops[2].stale === nothing
        cm.pops["/odd"].run_at = "2026-12-01T10:00:00.000"; save_pop_tree!(cm, img)
        Cecelia._write_clust_features!(p, "k", String[], [uid]; at = "2026-12-02T10:00:00.000")
        ps = JSON3.read(get_(api_gating_cells_image, "pops=/all,/odd")[2]).pops
        @test ps[1].stale === nothing && ps[2].stale !== nothing
        @test JSON3.read(get_(api_gating_cells_image, "pop=/odd")[2]).stale !== nothing
        # an explicit popType reads that type: right → drawn; wrong → the type that holds it
        @test get_(api_gating_cells_image, "pop=/odd&popType=clust")[1] == 200
        st, b = get_(api_gating_cells_image, "pop=/odd&popType=flow")
        @test st == 404 && String(JSON3.read(b).error) ==
              "Population not found: /odd under popType flow — it is a clust population; leave popType out to find it"
        # a track-grained population is refused, not drawn as the cells whose label equals a track id
        tm = Cecelia.PopulationTree(; pop_type = "trackclust", value_name = vn)
        add_pop!(tm, "slow"; filter_measure = "clusters.t", filter_fun = "in", filter_values = [1])
        save_pop_tree!(tm, img)
        st, b = get_(api_gating_cells_image, "pops=/odd,/slow")
        @test st == 422 && occursin("/slow is a trackclust population", String(JSON3.read(b).error))
        # a path in no map lists every type's populations, not only the gates
        st, b = get_(api_gating_cells_image, "pop=/gone/odd")
        @test st == 404 && String(JSON3.read(b).error) == "Population not found: /gone/odd — existing: /odd, /all, /slow"
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
  end
end
