# RESULT-REVIEW: result-499b71e7
# Find leads (`_lead_group_definition`, app/src/leads/read.jl): a "mostly <child>" population compared between groups
# of images is an open question when its child's gate differs per image. `_lead_project` is in leads.jl.

@testset "leads: a track class whose child is cut differently per image is an open question" begin
    _lead_project() do proj, set
        set_experiment_design!(proj, set, _lead_design_of())
        for (k, img) in enumerate(set._images)
            v = sort(filter(isfinite, Float64.((label_props(img_label_props_path(img, "B")) |> as_df)[!, "live.cell.speed"])))
            m = load_pop_tree(img; value_name = "B")
            add_pop!(m, "all"; filter_measure = "area", filter_fun = "gt", filter_values = 0.0)
            add_pop!(m, "fast"; parent = "/all", filter_measure = "live.cell.speed", filter_fun = "gt",
                     filter_values = v[round(Int, length(v) * (k <= 3 ? 0.4 : 0.5))])
            add_pop!(m, "slow"; parent = "/all", boolean_op = "and", boolean_pops = String[], boolean_not = ["/all/fast"])
            add_pop!(m, "mostly fast"; parent = "/all", track_class_of = "/all/fast")
            save_pop_tree!(m, img)
        end
        for (measure, granularity) in (("live.cell.speed", :cell), ("live.track.speed", :track))
            r = lead_compare(set, lead_contrast(; measure, pops = ["B/all/mostly fast"], groups = ["A", "B"], granularity))
            ch = only(c for c in r.checks if string(c.check) == "definition")
            @test string(ch.status) == "notRun" && occursin("not the same way", ch.note)
        end
    end
end
