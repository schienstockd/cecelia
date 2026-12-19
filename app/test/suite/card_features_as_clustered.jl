# A behaviour card reads a track run's features exactly as the run read them. clustTracks pools through
# `pop_df_multi(...; pop_cols = String[])`, so no base kind is forced: each image decides whether a cell
# base is a code set (`x.1`, `x.2`, …) or a quantity (`x.mean`, …) itself, and a base that reads one way
# here and the other way on a sibling was clustered with NaN for the kind it lacked there. A card read
# that forced `both` gave the medoid real values the clustering never saw — another example track, no
# error.

@testset "cell cards read a pooled run's features per image, as clustTracks did" begin
    fx = fixture_for(:movie, :tracked, Symbol("track-table"), Symbol("multi-image"))
    dir = mktempdir(); cp(fx.project, joinpath(dir, basename(fx.project)))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir   # in memory only — never set_projects_dir
        pu = basename(fx.project)
        # the project's other image (`multi-image`): the second member of the pool
        sib = only(u for u in readdir(dirname(fx.dir)) if u != fx.uid && isfile(joinpath(dirname(fx.dir), u, "ccid.json")))
        a, b = init_object(pu, fx.uid), init_object(pu, sib)
        base = "live.cell.n"
        # image A: a small integer code set; image B: a continuous quantity
        for (im, f) in ((a, l -> Float64(l % 3)), (b, l -> 0.37 * l + 0.1))
            props = img_label_props_path(im, "B")
            lab = Int.((label_props(props) |> as_df).label)
            label_props(props) |> add_obs(DataFrame("label" => lab, base => f.(lab))) |> save!
        end
        # the run's read: per image, no override (what `_pop_df_tracks` does with empty pop_cols)
        run_read(im) = Cecelia.track_props(im; value_name = "B", cell_measures = [base])
        ta, tb = run_read(a), run_read(b)
        @test "$base.1" in names(ta) && !("$base.mean" in names(ta))   # really a code set on A …
        @test "$base.mean" in names(tb) && !("$base.1" in names(tb))   # … and a quantity on B
        feats = String[c for c in unique(vcat(names(ta), names(tb))) if startswith(c, base * ".")]
        for im in (a, b)
            Cecelia._write_clust_features!(img_track_props_path(im, "B"), "movement", feats,
                                           [a.uid, b.uid]; at = "2026-12-01T10:00:00.000")
        end

        df, _ = clustering_features_pooled(a, "B", "movement"; proj_uid = pu)
        # the run's feature matrix: each image's own columns, NaN where that image lacked the column
        for (uid, t) in ((a.uid, ta), (b.uid, tb))
            rows = sort(df[df._uid .== uid, :], :_track_id)
            @test nrow(rows) > 0
            want = Dict(Int(r.track_id) => r for r in eachrow(t))
            for f in feats, r in eachrow(rows)
                v = r[f]
                if f in names(t)
                    w = want[Int(r._track_id)][f]
                    @test (ismissing(w) || isnan(w)) ? (ismissing(v) || isnan(v)) : v ≈ w
                else
                    # fails if: the card forces `both`/`numeric` and A's tracks get `x.mean` the run never saw
                    @test ismissing(v) || isnan(v)
                end
            end
        end
        # …so the card's medoid is the medoid of the matrix the run clustered
        cc = "clusters.movement"
        truth = reduce((x, y) -> vcat(x, y; cols = :union), [begin
            t2 = DataFrame(_track_id = Int.(t.track_id), _uid = fill(uid, nrow(t)), _value_name = fill("B", nrow(t)))
            for f in feats
                t2[!, f] = f in names(t) ? Float64.(coalesce.(t[!, f], NaN)) : fill(NaN, nrow(t))
            end
            t2[!, cc] = [get(Dict(zip(df[df._uid .== uid, :_track_id], df[df._uid .== uid, cc])), i, missing)
                         for i in t2._track_id]
            t2
        end for (uid, t) in ((a.uid, ta), (b.uid, tb))])
        codes = unique(skipmissing(df[!, cc]))
        @test !isempty(codes)
        for c in codes, seed in (0, 1)
            @test medoid_track(df, c; features = feats, cluster_col = cc, seed = seed) ==
                  medoid_track(truth, c; features = feats, cluster_col = cc, seed = seed)
        end
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
end
