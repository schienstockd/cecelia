# RESULT-REVIEW: result-3a1c0f5c
# Find leads: on tracks `P` and `P/_tracked` are the same tracks and share a contrast key
# (`lead_contrast_key`, app/src/leads.jl), so both spellings have to give the same result.
# `_lead_project` is in leads.jl.

@testset "leads: one key, one result, however a tracked population is spelt" begin
    _lead_project() do proj, set
        set_experiment_design!(proj, set, _lead_design_of())
        for img in set._images
            df = label_props(img_label_props_path(img, "B")) |> as_df
            v = sort(filter(isfinite, Float64.(df[!, "live.cell.speed"]))); w = sort(Float64.(df[!, "mean_intensity_2"]))
            m = load_pop_tree(img; value_name = "B")
            add_pop!(m, "fast"; filter_measure = "live.cell.speed", filter_fun = "gt", filter_values = v[length(v) ÷ 2])
            add_pop!(m, "bright"; filter_measure = "mean_intensity_2", filter_fun = "gt", filter_values = w[length(w) ÷ 2])
            save_pop_tree!(m, img)
        end
        cmp(a, b) = lead_compare(set, lead_contrast(measure = "area.mean", pops = ["B/$a", "B/$b"], granularity = :track))
        r, q = cmp("fast", "bright"), cmp("fast/_tracked", "bright")
        @test r.key == q.key
        @test r.effect ≈ q.effect && [v.n for v in r.values] == [v.n for v in q.values]
    end
end
