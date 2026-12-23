# ── A layer on a gate plot from another image / segmentation — plan_overlay_columns ──────────────
# docs/POPULATION.md → *Overlays on a gating plot*. The column rule is the copy's (`match_channel_columns`:
# the same channel NAME, whatever its index); the unit rule puts a layer's positions into the BASE tree's
# unit, and refuses where the px side has no pixel size.

_ov_names!(img, v) = (img.im_channel_names = Dict{String,Any}("default" => v, "_active" => "default"); img)

# The calibrated fixture (a temp copy of its project, the projects dir pointed at it): its image and an
# uncalibrated image of the same project — asked for by property, never a stand-in.
function _overlay_cal_fixture(f)
    fx = fixture_for(:cells, :calibrated, Symbol("multi-image"))
    fx === nothing && return @test_skip "no calibrated multi-image fixture"
    other = [r for r in registered_fixtures() if basename(r.project) == basename(fx.project) && !_is_derived(r) &&
             :cells in r.properties && !(:calibrated in r.properties) && basename(r.dir) != basename(fx.dir)]
    isempty(other) && return @test_skip "no uncalibrated image beside the calibrated one"
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dirname(fx.project)   # in memory only
        puid = basename(fx.project)
        f(fx, init_object(puid, basename(fx.dir)), init_object(puid, basename(first(other).dir)))
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
end

@testset "plan_overlay_columns — channels by name, positions in the base tree's unit" begin
    _overlay_cal_fixture() do fx, cal, unc
        vn = fx.value_name
        plan(ref, img, cols; rvn = vn, lvn = vn, rpt = "flow", lpt = "flow") =
            plan_overlay_columns(ref, img; ref_value_name = rvn, ref_pop_type = rpt, value_name = lvn, pop_type = lpt, cols)
        # the layer holds the same markers in reverse order: the base's channel 0 is its channel 3
        _ov_names!(cal, ["CD4", "CD8", "GFP", "TOM"]); _ov_names!(unc, ["TOM", "GFP", "CD8", "cd4"])
        p = plan(cal, unc, ["mean_intensity_0", "area"])
        @test p.skip === nothing && p.cols == ["mean_intensity_3", "area"] && p.scale == [1.0, 1.0]
        # a marker the layer lacks has no right column: a reason, not the column at the same index
        _ov_names!(unc, ["TOM", "GFP", "CD8", "x"])
        @test plan(cal, unc, ["mean_intensity_0", "area"]).skip ==
              "channels don't match — CD4 (mean_intensity_0) not on this image"
        # either image without names: the copy would read the marker by index — a reason instead; a
        # column that is no channel, or a layer on the same image, needs no name
        _ov_names!(unc, String[])
        @test plan(cal, unc, ["mean_intensity_0", "area"]).skip ==
              "no channel names on this image — name its channels to plot it by name"
        @test plan(unc, cal, ["mean_intensity_0", "area"]).skip ==
              "no channel names on the plot's image — name its channels to plot it by name"
        @test plan(cal, unc, ["clipped_voxels_0", "area"]).skip ==
              "no channel names on this image — name its channels to plot it by name"
        @test plan(cal, unc, ["area", "volume"]).skip === nothing
        @test plan(unc, unc, ["mean_intensity_0", "area"]).skip === nothing
        unc.im_channel_names = Dict{String,Any}()                     # none registered at all
        @test plan(cal, unc, ["mean_intensity_0"]).skip ==
              "no channel names on this image — name its channels to plot it by name"
        _ov_names!(unc, ["TOM", "GFP", "CD8", "CD4"])
        # the base's last channel is named (index 3 of 4); one past its names is not
        @test plan(cal, unc, ["mean_intensity_3"]).cols == ["mean_intensity_0"]
        _ov_names!(cal, ["CD4", "CD8"])
        @test plan(cal, unc, ["mean_intensity_2"]).skip ==
              "no channel names on the plot's image — name its channels to plot it by name"
        _ov_names!(cal, ["CD4", "CD8", "GFP", "TOM"])
        # positions: a µm base and an uncalibrated layer (or the reverse) have no common unit
        @test gates_in_um(load_pop_tree(cal; value_name = vn, pop_type = "flow", backfill_save = false))
        @test !gates_in_um(load_pop_tree(unc; value_name = vn, pop_type = "flow", backfill_save = false))
        @test plan(cal, unc, ["centroid_x", "area"]).skip == "no physical pixel size — set it to plot this image on a µm axis"
        @test plan(unc, cal, ["centroid_x", "area"]).skip ==
              "no physical pixel size on the plot's image — its position axes are in px"
        @test plan(cal, unc, ["mean_intensity_0", "area"]).skip === nothing   # no position axis, no unit
        @test plan(cal, cal, ["centroid_x", "centroid_y"]).scale == [1.0, 1.0]
        # a px tree (a position gate drawn before the image had a pixel size) on the calibrated image: its
        # positions × the image's pixel size onto the µm base, and back the other way
        distinct_segmentation!(joinpath(cal._dir, "labelProps"))
        cal.label_props["T"] = "T.h5ad"
        m = load_pop_tree(cal; value_name = "T", pop_type = "flow")
        m.spatial_unit = SPATIAL_UNIT_PX
        add_pop!(m, "pos"; gate = RectangleGate("centroid_x", "centroid_y", -1e9, 1e9, -1e9, 1e9))
        save_pop_tree!(m, cal)
        @test !gates_in_um(load_pop_tree(cal; value_name = "T", pop_type = "flow", backfill_save = false))
        um_x = parse(Float64, fx.meta["PhysicalSizeX"])
        @test plan(cal, cal, ["centroid_x", "mean_intensity_0", "centroid_y"]; lvn = "T").scale ≈ [um_x, 1.0, um_x]
        @test plan(cal, cal, ["centroid_x"]; rvn = "T").scale ≈ [1 / um_x]
        # the base's unit is that of the tree its dots were read in (`ref_pop_type`), not the layer's
        # pop type's: a region layer (a fresh tree, µm) onto the px flow plot is brought back to px
        @test gates_in_um(load_pop_tree(cal; value_name = vn, pop_type = "region", backfill_save = false))
        @test plan(cal, cal, ["centroid_x"]; rvn = "T", lpt = "region").scale ≈ [1 / um_x]
    end
end

# a pooled overlay asks every image for the smallest image's count — which can be 1
@testset "_downsample_keep — an even stride, both ends kept, a cap of 1 keeps the first" begin
    @test Cecelia._downsample_keep(10, 4) == [1, 4, 7, 10]
    @test Cecelia._downsample_keep(10, 1) == [1]
    @test Cecelia._downsample_keep(10, 0) == collect(1:10)
    @test Cecelia._downsample_keep(10, 10) == collect(1:10) == Cecelia._downsample_keep(10, 11)
    @test Cecelia._downsample_keep(0, 3) == Int[]
    @test Cecelia._downsample([5.0, 6.0, 7.0], 1) == [5.0]
    @test Cecelia._downsample_pairs([5.0, 6.0, 7.0], [1, 2, 3], 2) == ([5.0, 7.0], [1, 3])
end
