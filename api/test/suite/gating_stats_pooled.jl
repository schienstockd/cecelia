# `GET /api/gating/stats` with `imageUids` — a cluster population's count POOLED over the run's images,
# as the cluster page's population manager shows it (one tree mirrored to every image of the run). The
# pooled count is the per-image counts summed, which is also what add-cluster-pops reports for the run;
# pctParent is the summed count over the summed parent count. Without `imageUids` the reply keeps its
# single-image shape.

@testset "API: gating stats pooled over a run's images (imageUids)" begin
  fx = fixture_for(:cells, Symbol("multi-image"))
  if fx === nothing
    @test_skip "multi-image cell-table fixture missing"
  else
    dir = mktempdir()
    cp(fx.project, joinpath(dir, basename(fx.project)))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    empty!(_GATING_HISTORY)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        puid, vn = basename(fx.project), fx.value_name
        a = Cecelia.init_object(puid, fx.uid)
        # the project's other image on the same segmentation — a different cell table (fewer cells)
        set_dir = dirname(a._dir)
        others = [Cecelia.init_object(puid, u) for u in readdir(set_dir) if u != fx.uid &&
                  isfile(joinpath(set_dir, u, "ccid.json"))]
        b = first(o for o in others if o isa Cecelia.CciaImage && haskey(o.label_props, vn))
        # a run spanning both images; the two tables cluster differently, so a count that reads one image
        # twice, or one alone, shows
        for (im, shift) in ((a, 0), (b, 1))
            p = img_label_props_path(im, vn)
            labs = (label_props(p) |> select_cols(["label"]) |> as_df)[!, "label"]
            label_props(p) |> add_obs(Cecelia.DataFrames.DataFrame("label" => labs,
                "clusters.pool" => Float64[mod(l, 7) == 0 ? NaN : mod(l + shift, 5) for l in labs])) |> save!
            Cecelia._write_clust_features!(p, "pool", String["mean_intensity_0"], [a.uid, b.uid];
                                           at = "2026-12-01T10:00:00.000")
        end
        body = Dict{String,Any}("projectUid" => puid, "imageUid" => a.uid, "valueName" => vn,
                                "popType" => "clust", "run" => "pool",
                                "groups" => [Dict("name" => "T", "clusters" => [1, 2])])
        st, rb = handle_http(HTTP.Request("POST", "/api/gating/pop/add-cluster-pops", ["X-Cecelia-Client" => "claude"]),
                             Vector{UInt8}(JSON3.write(body)))
        @test st == 200
        reported = JSON3.read(rb).populations[1].count

        stats(uid, extra = "") = api_gating_stats(HTTP.Request("GET",
            "/x?projectUid=$puid&imageUid=$uid&valueName=$vn&popType=clust&pop=/T$extra"))
        one(uid) = JSON3.read(stats(uid)[2])
        sa, sb = one(a.uid), one(b.uid)
        @test sa.count != sb.count                                   # the images really differ
        # single image: the reply's shape is unchanged
        @test Set(keys(sa)) == Set([:count, :parentCount, :pctParent, :stale])

        st, pb = stats(a.uid, "&imageUids=$(a.uid),$(b.uid)")
        @test st == 200
        p = JSON3.read(pb)
        @test p.count == sa.count + sb.count == reported             # = what add-cluster-pops reports
        @test p.parentCount == sa.parentCount + sb.parentCount
        @test p.pctParent ≈ 100 * p.count / p.parentCount
        @test String.(p.imageUids) == [a.uid, b.uid] && isempty(p.skipped)
        # the primary listed or not, the same images are counted
        @test JSON3.read(stats(a.uid, "&imageUids=$(b.uid)")[2]).count == p.count

        # an image without the population is left out and named, not counted as zero silently
        Cecelia.save_pop_tree!(Cecelia.PopulationTree(; pop_type = "clust", value_name = vn), b)
        q = JSON3.read(stats(a.uid, "&imageUids=$(b.uid)")[2])
        @test q.count == sa.count && String.(q.skipped) == [b.uid]
        @test stats(a.uid, "&imageUids=nope")[1] == 404
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        empty!(_GATING_HISTORY)
    end
  end
end
