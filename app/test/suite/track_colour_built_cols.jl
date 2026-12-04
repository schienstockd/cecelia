# RESULT-REVIEW: result-9eeae9d5
#
# A column `track_props` BUILDS is a quantity, whatever its values or name. A category share
# (`clusters.x.1`, the fraction of a track's cells in cluster 1) was sniffed by `_is_categorical_col`, whose
# `clusters.` name rule calls it a code set, so the track colour came back categorical with one legend entry
# per distinct fraction. And `track_numeric_bases` — the override every `track_props` caller passes — keeps a
# small-integer obs base from turning a requested `{base}.mean` into `{base}.{level}` frequencies.

@testset "track_numeric_bases — bases named only through a numeric aggregate" begin
    @test Cecelia.track_numeric_bases(["live.cell.n.mean"], ["live.cell.n"]) == ["live.cell.n"]
    @test Cecelia.track_numeric_bases(["a.sum", "a.sd"], ["a"]) == ["a"]
    # also asked for as a category share → left to the detector
    @test isempty(Cecelia.track_numeric_bases(["a.mean", "a.2"], ["a"]))
    @test isempty(Cecelia.track_numeric_bases(["clusters.x.1"], ["clusters.x"]))
    @test isempty(Cecelia.track_numeric_bases(nothing, ["a"]))
    @test isempty(Cecelia.track_numeric_bases(String[], ["a"]))
end

@testset "track colour by a column track_props builds is numeric" begin
    fx = fixture_for(:cells, :tracked, Symbol("track-table"))
    vn = fx.value_name
    td = mktempdir(); mkpath(joinpath(td, "labelProps"))
    for f in (vn * ".h5ad", vn * "__tracks.h5ad")
        cp(joinpath(fx.dir, "labelProps", f), joinpath(td, "labelProps", f))
    end
    let
        img = CciaImage(uid = fx.uid, dir = td)
        img.label_props[vn] = vn * ".h5ad"; img.label_props["_active"] = vn
        props = img_label_props_path(img, vn)
        lab = Int.((label_props(props) |> as_df).label)
        label_props(props) |> add_obs(DataFrame("label" => lab,
                                                "clusters.x" => Float64.(lab .% 3),
                                                "live.cell.n" => Float64.(lab .% 3))) |> save!
        gs, = track_plot_groups([img], ["u1"]; value_name = vn)
        g = only(gs)

        # a category share: a 0–1 fraction per track, on a numeric scale
        sh = track_group_paths(g; limit = 50, color_by = "clusters.x.1")
        @test sh.color_kind == "numeric"
        @test !isempty(sh.values)
        @test all(v -> v isa Float64 && 0 <= v <= 1, values(sh.values))

        # a `.mean` of a base the detector reads as a code set, through the track-grained pop_df reader
        tp = pop_df(img, "live", [""]; value_name = vn, pop_cols = ["live.cell.n.mean"],
                    granularity = :track)
        @test "live.cell.n.mean" in names(tp)
        @test all(v -> v isa Real && 0 <= v <= 2, skipmissing(tp[!, "live.cell.n.mean"]))

        # …and forcing the base numeric for the OUTPUT must not take the share a GATE names: a track gate
        # on `live.cell.n.1` keeps the same tracks whichever column the caller asks for
        tm = load_pop_tree(img; value_name = vn, pop_type = "track")
        add_pop!(tm, "share"; filter_measure = "live.cell.n.1", filter_fun = "gt", filter_values = 0.3)
        save_pop_tree!(tm, img)
        ids(cols) = Set(Int.(pop_df(img, "track", ["/share"]; value_name = vn, pop_cols = cols,
                                    granularity = :track).label))
        want = ids(["live.cell.n.1"])
        @test !isempty(want)
        @test ids(["live.cell.n.mean"]) == want
    end
end
