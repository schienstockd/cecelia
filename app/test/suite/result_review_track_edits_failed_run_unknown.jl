# RESULT-REVIEW: result-62ddfeb8
# A failed tracking run doesn't hide that the table's tracks are from a run the log doesn't have.
# Helpers: applied_track_edits.jl, tracking_provenance.jl.
@testset "track edits at risk: a failed run doesn't hide tracks of a run the log doesn't have" begin
    if !_have_kdieem_b()
        @test_skip "KDIeEm B fixture missing"
    else
        for stamped in (false, true)
            img = _kdieem_b_img(); props = img_label_props_path(img, "B")
            m = Cecelia.PopulationTree(; pop_type = "flow", value_name = "B")
            for n in ("a", "b")
                add_pop!(m, n; filter_measure = "centroid_x", filter_fun = "gte", filter_values = 0.0)
            end
            Cecelia.save_pop_tree!(m, img._dir)
            stamped && _stamp_sources!(props, _ -> pop_uid(m, "/a"))
            _te_track!(img, "b1", "B/b"; status = "failed"); _te_edit!(img, "e1", 2)
            @test _te_asked(img, "B/a") == 2 && _te_asked(img) == 2
        end
        # once a finished run has replaced all of them, the edits are gone
        img = _kdieem_b_img(); props = img_label_props_path(img, "B")
        _te_edit!(img, "e1", 2); _te_track!(img, "t1")
        _stamp_sources!(props, _ -> Cecelia.WHOLE_SEG_TRACK_SOURCE)
        @test _te_asked(img, "B/a") == 0 && _te_asked(img) == 0
    end
end
