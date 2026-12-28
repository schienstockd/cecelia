# RESULT-REVIEW: result-259cc7d8
# A skeleton called like an image version (`default`) whose channel names are not the active ones: a pooled
# plot of an active channel dropped the image without it, with no error.
@testset "branch plots: a missing channel is an error whatever the skeleton is called" begin
    fx = fixture_for(:cells, :real)
    mk = function (uid, vn, chans)
        img = CciaImage(uid = uid, dir = mktempdir())
        mkpath(img_label_props_dir(img))
        img.im_channel_names = Dict{String,Any}("default" => ["DAPI", "GFP"], "corrected" => chans, "_active" => "corrected")
        cp(joinpath(dirname(fixture_table(fx)), "skel2__branch.h5ad"), img_branch_props_path(img, vn))
        m = load_pop_tree(img; value_name = vn, pop_type = "branch")
        add_pop!(m, vn; parent = ROOT)
        save_pop_tree!(m, img)
        img
    end
    for vn in ("SHG", "default")
        x, z = mk("uX", vn, ["Collagen", "CD31"]), mk("uZ", vn, ["CD4", "CD31"])
        plot(imgs, uids) = plot_summary_data(imgs, uids, "branch", [(vn, "/$vn")], "boxplot"; measure = "Collagen")
        @test_throws "uZ/$vn: Collagen not on this image" plot([x, z], ["uX", "uZ"])
        @test only(plot([x], ["uX"])["series"])["median"] == 21.0
    end
end
