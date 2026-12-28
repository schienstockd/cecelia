# A whole-number shape measure (`euler_number_mesh`, a handful of levels) is an amount on a plot, also when
# the first image or the first picked segmentation was measured without it (`_var_measure_set`).

@testset "a shape measure stays numeric when the first image or segmentation lacks it" begin
    fx = fixture_for(:cells, :movie, :tracked)
    if fx === nothing
        @test_skip "tracked movie fixture (missing)"
    else
        m, vn = "euler_number_mesh", fx.value_name
        src = joinpath(fx.dir, "labelProps", vn * ".h5ad")
        # the same table with that one measure under another name
        function without(path)
            Cecelia._with_h5(path, "r+") do f
                v = f["var"]; idx = haskey(v, "_index") ? "_index" : read(Cecelia.HDF5.attributes(v)["_index"])
                d = v[idx]; names = String.(read(d))
                @test m in names
                d[:] = replace(names, m => "other")
            end
        end
        function image(uid, tables)
            td = mktempdir(); mkpath(joinpath(td, "labelProps"))
            img = CciaImage(uid = uid, dir = td)
            for (name, has) in tables
                p = joinpath(td, "labelProps", name * ".h5ad"); cp(src, p)
                img.label_props[name] = name * ".h5ad"
                lab = Int.((label_props(p) |> as_df).label)
                label_props(p) |> add_obs(DataFrame("label" => lab, "flow.cell.edge_dist#e" => Float64.(lab .% 40))) |> save!
                has || without(p)
            end
            img.label_props["_active"] = first(first(tables))
            img
        end
        a, b = image("a", ["B" => false]), image("b", ["B" => true])
        two = image("c", ["A" => false, "B" => true])
        kind(imgs, targets) = plot_summary_data(imgs, [i.uid for i in imgs], "flow", targets, "boxplot"; measure = m)["measureType"]
        @test kind([b], [("B", "/")]) == "numeric"
        @test kind([a, b], [("B", "/")]) == "numeric"
        @test kind([two], [("A", "/"), ("B", "/")]) == "numeric"
        @test plot_summary_data(two, "flow", [("A", "/"), ("B", "/")], "boxplot"; measure = m)["measureType"] == "numeric"
        edge(imgs, targets) = edge_profile_data(imgs, [i.uid for i in imgs], "flow", targets; edge = "e", measure = m, band_width = 10.0)
        for (imgs, targets) in (([a, b], [("B", "/")]), ([two], [("A", "/"), ("B", "/")]))
            r = edge(imgs, targets)
            @test r["measureType"] == "numeric" && !isempty(r["series"])
        end
    end
end
