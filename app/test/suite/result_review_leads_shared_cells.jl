# RESULT-REVIEW: result-9b671fbd
# Find leads (`lead_table`, app/src/leads/read.jl): populations that share cells are each compared on ALL their
# cells, whatever they are called, and a parent keeps its child's cells. `_lead_project` is in leads.jl.

@testset "leads: a population keeps the cells it shares with the other one" begin
    _lead_project() do proj, set
        set_experiment_design!(proj, set, _lead_design_of())
        for img in set._images
            df = label_props(img_label_props_path(img, "B")) |> as_df
            v = sort(filter(isfinite, Float64.(df[!, "live.cell.speed"]))); w = sort(Float64.(df[!, "mean_intensity_2"]))
            m = load_pop_tree(img; value_name = "B")
            for n in ("fast", "afast")
                add_pop!(m, n; filter_measure = "live.cell.speed", filter_fun = "gt", filter_values = v[length(v) ÷ 2])
            end
            add_pop!(m, "bright"; filter_measure = "mean_intensity_2", filter_fun = "gt", filter_values = w[length(w) ÷ 3])
            add_pop!(m, "sub"; parent = "/bright", filter_measure = "live.cell.speed", filter_fun = "gt", filter_values = v[length(v) ÷ 2])
            save_pop_tree!(m, img)
        end
        img = set._images[1]
        alone(p) = mean(pop_df(img, "live", ["/$p"]; value_name = "B", pop_cols = ["area"]).area)
        cmp(a, b) = lead_compare(set, lead_contrast(measure = "area", pops = ["B/$a", "B/$b"]))
        side(r, k) = only(v.value for v in r.values if v.side == k && v.replicate == design_replicates(set._images, set.image_uids, ["Date", "Mouse"])[img.uid])
        r = cmp("fast", "bright")
        @test side(r, 1) ≈ alone("fast") && side(r, 2) ≈ alone("bright")
        @test cmp("afast", "bright").effect ≈ r.effect
        child = cmp("bright", "bright/sub")
        @test side(child, 1) ≈ alone("bright") && side(child, 2) ≈ alone("bright/sub")
    end
end
