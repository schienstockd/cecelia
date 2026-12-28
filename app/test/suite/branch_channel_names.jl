# A channel measure on a BRANCH plot is matched across images by channel NAME, as on cell tables
# (summary_channel_measure.jl): the skeleton table stores `mean_intensity_{i}` by each image's own channel
# index, so pooling the raw columns mixes markers when the images order their channels differently.
# Fixture: `skel2__branch.h5ad` (make_skeleton_fixture.py): 6 branches; channel 0 is x + 1 (12, 21, 30 per
# frame, median 21), channel 1 is y + 101 (111, 107, 111, median 111).
@testset "branch plots match channels by name across images" begin
    fx = fixture_for(:cells, :real)
    mk = function (uid, chans)
        img = CciaImage(uid = uid, dir = mktempdir())
        mkpath(img_label_props_dir(img))
        img.im_channel_names = Dict{String,Any}("default" => chans, "_active" => "default")
        cp(joinpath(dirname(fixture_table(fx)), "skel2__branch.h5ad"), img_branch_props_path(img, "SHG"))
        m = load_pop_tree(img; value_name = "SHG", pop_type = "branch")
        add_pop!(m, "SHG"; parent = ROOT)                  # every branch, as the task writes it
        save_pop_tree!(m, img)
        img
    end
    x, y = mk("uX", ["SHG", "CD31"]), mk("uY", ["CD31", "SHG"])
    imgs, uids = [x, y], ["uX", "uY"]
    medians(r) = Dict(s["uID"] => s["median"] for s in r["series"])

    # by name and by raw column (named against the first image), both plot forms
    for meas in ("SHG", "mean_intensity_0")
        for r in (plot_summary_data(imgs, uids, "branch", [("SHG", "/SHG")], "boxplot"; measure = meas),
                  plot_summary_data(imgs, uids, "branch", ["/SHG"], "boxplot"; value_name = "SHG", measure = meas))
            @test medians(r) == Dict("uX" => 21.0, "uY" => 111.0)
        end
        @test only(plot_summary_data(x, "branch", [("SHG", "/SHG")], "boxplot"; measure = meas)["series"])["median"] == 21.0
    end
    # pooled heatmap row: the mean of SHG on both images (21 and 329/3), not of column 0 on both
    mx = plot_summary_data(imgs, uids, "branch", [("SHG", "/SHG")], "matrix"; measures = ["mean_intensity_0"],
                           category = "branch-type", matrix_mode = "profile", scope = :summarised)
    @test mx["yLabels"] == ["SHG"]
    @test only(mx["cells"])["value"] ≈ (21 + 329 / 3) / 2

    # a pooled read without a plot names its columns per image, so one column is one marker
    df = pop_df(imgs, uids, "branch", ["SHG/SHG"]; value_name = "SHG", pop_cols = ["SHG"])
    @test sort(unique(df[df.uID .== "uY", "SHG"])) == [107.0, 111.0]
    @test "CD31" in names(pop_df(y, "branch", ["SHG/SHG"]; value_name = "SHG", pop_cols = ["mean_intensity_0"]))

    # a rename is seen at once, not served from the cache
    x.im_channel_names["default"] = ["CD31", "SHG"]
    @test medians(plot_summary_data(imgs, uids, "branch", [("SHG", "/SHG")], "boxplot"; measure = "SHG"))["uX"] == 111.0
    x.im_channel_names["default"] = ["SHG", "CD31"]

    # an image without the marker is an error naming it
    z = mk("uZ", ["CD4", "CD31"])
    @test_throws "channels don't match across images — uZ/SHG: SHG" plot_summary_data(
        [x, z], ["uX", "uZ"], "branch", [("SHG", "/SHG")], "boxplot"; measure = "SHG")

    # … also when it is the first one, and on cell tables
    @test_throws "channels don't match across images — uZ/SHG: SHG" plot_summary_data(
        [z, x], ["uZ", "uX"], "branch", [("SHG", "/SHG")], "boxplot"; measure = "SHG")
    for img in (z, x)
        cp(fixture_table(fx), joinpath(img_label_props_dir(img), "B.h5ad"))
        img.label_props["B"] = "B.h5ad"
    end
    r = Cecelia.resolve_segment_channel_columns([(z, "B"), (x, "B")], ["SHG", "area"])
    @test only(r.problems) == "uZ/B: SHG not on this image"

    # … and when it is another skeleton on the plot that lacks it, whichever is ticked first
    w = mk("uW", ["SHG", "CD31"])
    cp(joinpath(dirname(fixture_table(fx)), "skel__branch.h5ad"), img_branch_props_path(w, "DCs"))   # channel 0 only
    m = load_pop_tree(w; value_name = "DCs", pop_type = "branch")
    add_pop!(m, "DCs"; parent = ROOT); save_pop_tree!(m, w)
    both = [("SHG", "/SHG"), ("DCs", "/DCs")]
    for t in (both, reverse(both))
        @test_throws "uW/DCs: CD31 not on this image" plot_summary_data(w, "branch", t, "boxplot"; measure = "CD31")
        @test_throws "uW/DCs: CD31 not on this image" plot_summary_data([w], ["uW"], "branch", t, "boxplot"; measure = "CD31")
        @test length(plot_summary_data(w, "branch", t, "boxplot"; measure = "SHG")["series"]) == 2
    end

    # a filter that holds a channel by name is evaluated again after a rename, on both tables
    for (vn, pt, path) in (("SHG", "branch", img_branch_props_path(x, "SHG")), ("B", "flow", img_label_props_path(x, "B")))
        raw = label_props(path) |> select_cols(["mean_intensity_0", "mean_intensity_1"]) |> as_df
        cut = Float64(sort(raw.mean_intensity_0)[end ÷ 2])
        members() = begin
            m = load_pop_tree(x; value_name = vn, pop_type = pt)
            add_pop!(m, "hi"; parent = ROOT, filter_measure = "SHG", filter_fun = "gt", filter_values = cut)
            Cecelia.recompute_cached!(m, x, vn, pt, Cecelia.pop_membership_fetch(x, vn, pt))
            count(m._membership["/hi"])
        end
        n0, n1 = count(>(cut), raw.mean_intensity_0), count(>(cut), raw.mean_intensity_1)
        @test n0 != n1 && members() == n0
        x.im_channel_names["default"] = ["CD31", "SHG"]
        @test members() == n1
        x.im_channel_names["default"] = ["SHG", "CD31"]
    end

    # … and by the viewer's populations, which are cached above that
    m = load_pop_tree(x; value_name = "B", pop_type = "flow")
    raw = label_props(img_label_props_path(x, "B")) |> select_cols(["mean_intensity_0", "mean_intensity_1"]) |> as_df
    cut = Float64(sort(raw.mean_intensity_0)[end ÷ 2])
    add_pop!(m, "hi"; parent = ROOT, filter_measure = "SHG", filter_fun = "gt", filter_values = cut)
    save_pop_tree!(m, x)
    shown() = length(only(p for p in resolve_pops(x, "flow"; value_name = "B") if p.path == "/hi").labels)
    @test shown() == count(>(cut), raw.mean_intensity_0)
    x.im_channel_names["default"] = ["CD31", "SHG"]
    @test shown() == count(>(cut), raw.mean_intensity_1)
    x.im_channel_names["default"] = ["SHG", "CD31"]

    # codes in the same table still plot as categories; a marker with few integer levels stays a number
    q = Cecelia._plot_quantity_set(imgs, "SHG", "SHG", :cell; pop_type = "branch")
    @test "SHG" in q && "mean_intensity_0" in q && !("branch-type" in q)
end
