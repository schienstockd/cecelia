# A column `track_props` builds is a quantity on a track-grained PLOT too (`_plot_quantity_set`), and a
# base the caller names both as an aggregate (`x.mean`) and as a share (`x.1`) gets both kinds of column
# (`track_both_bases`): a gating tree's columns are fetched in one call, and either override alone left
# one gate's column absent — an empty population, no error.

@testset "track_both_bases — bases named as an aggregate AND a share" begin
    @test Cecelia.track_both_bases(["a.mean", "a.2"], ["a"]) == ["a"]
    @test isempty(Cecelia.track_both_bases(["a.mean"], ["a"]))
    @test isempty(Cecelia.track_both_bases(["a.2"], ["a"]))
    @test isempty(Cecelia.track_both_bases(nothing, ["a"]))
    @test isempty(Cecelia.track_numeric_bases(["a.mean", "a.2"], ["a"]))   # not forced numeric either
end

@testset "a built track column is numeric on a plot; x.mean and x.1 gates of one tree" begin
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

        # a share on a track-grained PLOT: the measure type is numeric, and a composition opt-in does not
        # turn it into category fractions of its own fraction values
        bp = plot_summary_data(img, "live", [""], "boxplot"; value_name = vn, granularity = :track,
                               measure = "clusters.x.1", composition = true)
        @test bp["measureType"] == "numeric"
        @test bp["groupBy"] === nothing
        # a column the track table holds itself is still sniffed (a stored cluster column is a code set)
        @test Cecelia._plot_quantity_set(img, vn, "clusters.x", :track) == Cecelia._var_measure_set(img, vn)
        @test "clusters.x.1" in Cecelia._plot_quantity_set(img, vn, "clusters.x.1", :track)
        @test !("clusters.x.1" in Cecelia._plot_quantity_set(img, vn, "clusters.x.1", :cell))
        # …on a multi-image plot whose FIRST image lacks the base (a run that covered only some images)
        td0 = mktempdir(); mkpath(joinpath(td0, "labelProps"))
        for f in (vn * ".h5ad", vn * "__tracks.h5ad")
            cp(joinpath(fx.dir, "labelProps", f), joinpath(td0, "labelProps", f))
        end
        img0 = CciaImage(uid = "u0", dir = td0)
        img0.label_props[vn] = vn * ".h5ad"; img0.label_props["_active"] = vn
        @test "clusters.x.1" in Cecelia._plot_quantity_set([img0, img], vn, "clusters.x.1", :track)

        # a gate on `x.mean` keeps its members when ANOTHER gate of the same tree names a share of the
        # same base
        tm = load_pop_tree(img; value_name = vn, pop_type = "track")
        add_pop!(tm, "avg"; filter_measure = "live.cell.n.mean", filter_fun = "gt", filter_values = 0.5)
        save_pop_tree!(tm, img)
        avg(cols) = Set(Int.(pop_df(img, "track", ["/avg"]; value_name = vn, pop_cols = cols,
                                    granularity = :track).label))
        share(cols) = Set(Int.(pop_df(img, "track", ["/share"]; value_name = vn, pop_cols = cols,
                                      granularity = :track).label))
        alone = avg(["live.cell.n.mean"])
        @test !isempty(alone)
        tm = load_pop_tree(img; value_name = vn, pop_type = "track")
        add_pop!(tm, "share"; filter_measure = "live.cell.n.1", filter_fun = "gt", filter_values = 0.3)
        save_pop_tree!(tm, img)
        @test avg(["live.cell.n.mean"]) == alone
        @test !isempty(share(["live.cell.n.1"]))
        # …and the per-track table holds both kinds of column for a base asked for both ways
        tp2 = Cecelia.track_props(img; value_name = vn, cell_measures = ["live.cell.n"],
                                  both = Cecelia.track_both_bases(["live.cell.n.mean", "live.cell.n.1"],
                                                                  ["live.cell.n"]))
        @test "live.cell.n.mean" in names(tp2) && "live.cell.n.1" in names(tp2)
        # …but a track clustering run's cards read its features as the RUN did — no override, so on an
        # image where the base is a code set only the shares, as clustTracks clustered them
        # (card_features_as_clustered.jl has the pooled two-image case)
        write(joinpath(td, "labelProps", vn * "__tracks.clustfeatures.json"),
              JSON3.write(Dict("clusters.cc" => Dict("features" => ["live.cell.n.mean", "live.cell.n.1"]))))
        cf, _ = clustering_features_pooled(img, vn, "cc")
        @test all(v -> ismissing(v) || isnan(v), cf[!, "live.cell.n.mean"])
        @test any(v -> v isa Real && isfinite(v), cf[!, "live.cell.n.1"])
    end
end
