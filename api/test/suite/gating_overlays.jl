# A layer on a gate plot from another image / segmentation — `/api/gating/plotdata` with refImageUid /
# refValueName, and `/api/gating/plot-image` with `overlays` (+ its 1D `y = histogram` picture).
# docs/POPULATION.md → *Overlays on a gating plot*.
using Base64, PNGFiles

# A multi-image fixture's project, copied (the test rewrites a ccid.json), with the projects dir pointed
# at the copy: f(project uid, base image uid, another image uid, value name).
function _overlay_api_fixture(f)
    fx = fixture_for(:cells, Symbol("multi-image"))
    fx === nothing && return @test_skip "no multi-image fixture"
    other = [r for r in registered_fixtures() if r.project == fx.project && !_is_derived(r) &&
             :cells in r.properties && r.value_name == fx.value_name && r.dir != fx.dir]
    isempty(other) && return @test_skip "no second image with the same segmentation"
    dir = mktempdir()
    cp(fx.project, joinpath(dir, basename(fx.project)))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir            # in memory only
        f(basename(fx.project), basename(fx.dir), basename(first(other).dir), fx.value_name)
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
end

# rewrite an image's registered channel names in its ccid.json (the copy's)
function _ov_ccid_names!(puid, uid, names)
    p = joinpath(projects_dir(), puid, "1", uid, "ccid.json")
    d = JSON3.read(read(p, String), Dict{String,Any})
    d["imChannelNames"] = Dict{String,Any}("default" => names, "_active" => "default")
    write(p, JSON3.write(d))
end

@testset "API: plotdata layer — the same channel NAME on another image, a reason for what can't be drawn" begin
  _overlay_api_fixture() do puid, base, other, vn
    req(s) = HTTP.Request("GET", "/x?projectUid=$puid&$s")
    lin = "xt=linear&yt=linear"
    ref = "refImageUid=$base&refValueName=$vn"
    names = ["ch0", "ch1", "ch2", "ch3"]
    _ov_ccid_names!(puid, base, names)
    _ov_ccid_names!(puid, other, reverse(names))          # ch0 is the other image's LAST channel
    # the base's own segmentation as a layer reads exactly what the base plot reads
    plain = api_gating_plotdata(req("imageUid=$base&valueName=$vn&x=mean_intensity_0&y=area&$lin"))
    @test plain[1] == 200 && !isempty(plain[2])
    @test api_gating_plotdata(req("imageUid=$base&valueName=$vn&x=mean_intensity_0&y=area&$lin&$ref")) == plain
    # another image whose channels run the other way: x reads ITS ch0 (mean_intensity_3), not index 0
    st, b = api_gating_plotdata(req("imageUid=$other&valueName=$vn&x=mean_intensity_0&y=area&$lin&$ref"))
    @test st == 200
    lay = reinterpret(Float32, b)
    oimg = init_object(puid, other)
    want = pop_plot_cols(oimg, "flow", ROOT, ["mean_intensity_3", "area"]; value_name = vn)
    naive = first(pop_plot_cols(oimg, "flow", ROOT, ["mean_intensity_0"]; value_name = vn))
    @test !isempty(want[1]) && Float32.(naive) != Float32.(want[1])   # the order matters on this data
    @test lay[1:2:end] == Float32.(want[1]) && lay[2:2:end] == Float32.(want[2])
    # the same layer with its labels: one per point, the layer's own cells
    st, b = api_gating_plotdata(req("imageUid=$other&valueName=$vn&x=mean_intensity_0&y=area&$lin&$ref&withLabels=1"))
    @test st == 200 && length(reinterpret(Float32, b)) == 3 * length(want[1])
    labs = reinterpret(Float32, b)[3:3:end]

    # cap=<n>: n cells evenly strided, each cell's x, y and label kept together; a cap over the count is all
    n = length(want[1])
    @test n > 5
    keep = round.(Int, range(1, n; length = 5))
    st, b = api_gating_plotdata(req("imageUid=$other&valueName=$vn&x=mean_intensity_0&y=area&$lin&$ref&withLabels=1&cap=5"))
    capped = reinterpret(Float32, b)
    @test st == 200 && length(capped) == 15
    @test capped[1:3:end] == Float32.(want[1][keep]) && capped[2:3:end] == Float32.(want[2][keep])
    @test capped[3:3:end] == labs[keep]
    # one cell each: the smallest image of a pool can have just one
    st, b = api_gating_plotdata(req("imageUid=$other&valueName=$vn&x=mean_intensity_0&y=area&$lin&$ref&withLabels=1&cap=1"))
    @test st == 200 && reinterpret(Float32, b) == Float32[want[1][1], want[2][1], labs[1]]
    @test api_gating_plotdata(req("imageUid=$other&valueName=$vn&x=mean_intensity_0&y=area&$lin&$ref&cap=$(n + 1)"))[2] ==
          api_gating_plotdata(req("imageUid=$other&valueName=$vn&x=mean_intensity_0&y=area&$lin&$ref"))[2]

    # what can't be drawn says why — never an empty layer that reads as 0 cells
    err(s) = (r = api_gating_plotdata(req(s)); (r[1], String(JSON3.read(r[2]).error)))
    st, e = err("imageUid=$other&valueName=$vn&x=mean_intensity_0&y=area&pop=/nope&$lin&$ref")
    @test st == 404 && startswith(e, "Population not found: /nope")
    st, e = err("imageUid=$other&valueName=nope&x=mean_intensity_0&y=area&$lin&$ref")
    @test st == 422 && e == "no segmentation 'nope' on this image"
    st, e = err("imageUid=$other&valueName=$vn&x=no_such_column&y=area&$lin&$ref")
    @test st == 422 && startswith(e, "No values for no_such_column / area on $vn — `no_such_column` is not a column")
    _ov_ccid_names!(puid, other, ["ch3", "ch2", "ch1", "x"])
    st, e = err("imageUid=$other&valueName=$vn&x=mean_intensity_0&y=area&$lin&$ref")
    @test st == 422 && e == "channels don't match — ch0 (mean_intensity_0) not on this image"
    @test err("imageUid=$other&valueName=$vn&x=mean_intensity_0&y=area&$lin&$ref&z=area")[1] == 400
  end
end

@testset "API: plot-image overlays — layers drawn, a skipped one named; the 1D picture" begin
  _overlay_api_fixture() do puid, base, other, vn
    q(s) = HTTP.Request("GET", "/x?projectUid=$puid&imageUid=$base&valueName=$vn&$s")
    ov(xs...) = "overlays=" * HTTP.escapeuri(JSON3.write(collect(xs)))
    names = ["ch0", "ch1", "ch2", "ch3"]
    _ov_ccid_names!(puid, base, names); _ov_ccid_names!(puid, other, names)
    st, b = api_gating_plot_image(q("x=mean_intensity_0&y=area&" * ov(Dict("imageUid" => other, "pop" => "root"),
                                                                        Dict("pop" => "/nope"))))
    @test st == 200
    r = JSON3.read(b)
    @test length(r.layers) == 1 && r.layers[1].imageUid == other && r.layers[1].valueName == vn
    @test r.layers[1].n == length(first(pop_plot_cols(init_object(puid, other), "flow", ROOT, ["area"]; value_name = vn)))
    @test length(r.skipped) == 1 && r.skipped[1].pop == "/nope" && startswith(r.skipped[1].reason, "Population not found")
    # drawn: the layer's colour is in the picture (the base alone is heat-ramp dots)
    png = PNGFiles.load(IOBuffer(base64decode(String(r.png))))
    @test any(==(hex_to_rgb(String(r.layers[1].colour))), png)
    st0, b0 = api_gating_plot_image(q("x=mean_intensity_0&y=area"))
    @test !any(==(hex_to_rgb(String(r.layers[1].colour))), PNGFiles.load(IOBuffer(base64decode(String(JSON3.read(b0).png)))))
    @test api_gating_plot_image(q("x=mean_intensity_0&y=area&overlays=nope"))[1] == 400
    # 1D: counts alone, % of mode with a layer (each source by its own peak)
    st, b = api_gating_plot_image(q("x=area&y=histogram"))
    @test st == 200
    h = JSON3.read(b)
    @test h.scale == "count" && h.y.channel == "histogram" && h.y.title == "count"
    st, b = api_gating_plot_image(q("x=area&y=histogram&" * ov(Dict("imageUid" => other, "pop" => "root"))))
    h = JSON3.read(b)
    @test st == 200 && h.scale == "mode" && h.y.title == "% of mode" && h.y.extent[2] ≈ 108
    @test length(h.layers) == 1
end
end

@testset "API: _hist_view — counts, or each source by its own peak" begin
    v = Float64[0.1, 0.1, 0.1, 0.6]                 # peak 3 in the first bin
    w = Float64[0.6, 0.6, 0.6, 0.6, 0.6, 0.6, 0.1]  # peak 6 in a later bin
    c = _hist_view(v, [w], 0.0, 1.0; scale = "count")
    @test maximum(c.series[1]) == 3 && maximum(c.series[2]) == 6 && c.ymax ≈ 6 * 1.08
    m = _hist_view(v, [w], 0.0, 1.0; scale = "mode")
    @test maximum(m.series[1]) ≈ 100 && maximum(m.series[2]) ≈ 100
    @test sum(m.series[1]) ≈ 100 + 100 / 3 && sum(m.series[2]) ≈ 100 + 100 / 6
    @test sum(_view_hist_counts([NaN, -1.0, 2.0, 0.5], 0.0, 1.0)) == 1      # outside / not finite: not counted
end
