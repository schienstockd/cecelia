# Measure along the edge pools one marker: a channel is matched by NAME across the images and segmentations
# read, and one that lacks it is an error, not an image left out of the curve.
@testset "edge profile matches channels by name across images" begin
    fx = fixture_for(:cells, :movie, :tracked)
    if fx === nothing
        @test_skip "tracked movie fixture (missing)"
    else
        src = joinpath(fx.dir, "labelProps", fx.value_name * ".h5ad")
        raw = label_props(src) |> select_cols(["mean_intensity_0", "mean_intensity_1"]) |> as_df
        n_ch = count(c -> startswith(c, "mean_intensity_"), col_names(label_props(src); data_type = :vars))
        # the same table, every cell 5 µm outside the edge, so the one band holds every cell
        function image(uid, chans; vns = ["B"], run = true)
            td = mktempdir(); mkpath(joinpath(td, "labelProps"))
            img = CciaImage(uid = uid, dir = td)
            for vn in vns
                p = joinpath(td, "labelProps", vn * ".h5ad"); cp(src, p)
                img.label_props[vn] = vn * ".h5ad"
                run && (label_props(p) |> add_obs(DataFrame("label" => Int.(raw.label),
                                                            "flow.cell.edge_dist#e" => fill(5.0, nrow(raw)))) |> save!)
            end
            img.label_props["_active"] = first(vns)
            chans === nothing || (img.im_channel_names = Dict{String,Any}("default" =>
                vcat(chans, ["x$i" for i in length(chans)+1:n_ch]), "_active" => "default"))
            img
        end
        edge(imgs, m; vns = ["B"], scope = :per_image) =
            edge_profile_data(imgs, [i.uid for i in imgs], "flow", [(v, "/") for v in vns]; edge = "e", measure = m,
                              band_width = 10.0, weighting = :cell, scope)
        means(r) = Dict(s["uID"] => only(s["edgeBands"])["mean"] for s in r["series"])
        avg(c) = sum(Float64.(raw[!, c])) / nrow(raw)
        c0, c1 = avg("mean_intensity_0"), avg("mean_intensity_1")
        @test !isapprox(c0, c1; rtol = 0.01)

        a, swapped, lacks = image("a", ["CD4", "GFP"]), image("s", ["GFP", "CD4"]), image("l", ["TOM", "GFP"])
        # one marker on both, by name and by a saved panel's raw column, which the first image names
        for m in ("CD4", "mean_intensity_0")
            r = edge([a, swapped], m)
            @test r["measure"] == "CD4" && r["measureType"] == "numeric"
            @test means(r)["a"] ≈ c0 && means(r)["s"] ≈ c1
            pooled = only(only(edge([a, swapped], m; scope = :summarised)["series"])["edgeBands"])
            @test pooled["mean"] ≈ (c0 + c1) / 2 && pooled["n"] == 2nrow(raw)
            # an image without the marker is named
            @test_throws "channels don't match across images — l/B: CD4 not on this image" edge([a, lacks], m)
        end
        # … also when it comes first
        @test_throws "channels don't match across images — l/B: CD4 not on this image" edge([lacks, a], "CD4")

        # an image without the edge run is skipped and counted, so its channels don't matter
        r = edge([a, image("n", ["TOM", "GFP"]; run = false)], "CD4")
        @test r["nSkipped"] == 1 && means(r)["a"] ≈ c0

        # no names on the first image: nothing to match by, every image is read by the column
        r = edge([image("u", nothing), a], "mean_intensity_0")
        @test means(r)["u"] ≈ c0 && means(r)["a"] ≈ c0

        # two segmentations of one image
        @test length(edge([image("t", ["CD4", "GFP"]; vns = ["A", "B"])], "CD4"; vns = ["A", "B"])["series"]) == 2
    end
end
