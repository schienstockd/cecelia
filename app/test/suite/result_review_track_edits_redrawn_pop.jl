# RESULT-REVIEW: result-1187b4a9
# Edits on tracks of a deleted population count, also when it is drawn again. Helpers: applied_track_edits.jl, tracking_provenance.jl.
@testset "track edits at risk: edits on tracks of a deleted population count, also when it is drawn again" begin
    if !_have_kdieem_b()
        @test_skip "KDIeEm B fixture missing"
    else
        img = _kdieem_b_img(); props = img_label_props_path(img, "B")
        draw!(m, ns...) = (for n in ns; add_pop!(m, n; filter_measure = "centroid_x", filter_fun = "gte",
                                                 filter_values = 0.0); end; Cecelia.save_pop_tree!(m, img._dir); m)
        old = draw!(Cecelia.PopulationTree(; pop_type = "flow", value_name = "B"), "a", "b")
        uid = pop_uid(old, "/a")
        _stamp_sources!(props, _ -> uid)
        _te_track!(img, "a1", "B/a"); _te_edit!(img, "e1", 2)
        draw!(Cecelia.PopulationTree(; pop_type = "flow", value_name = "B"), "a", "b")
        @test _te_asked(img, "B/a") == 2 && _te_asked(img, "B/b") == 2 && _te_asked(img) == 2
    end
end
