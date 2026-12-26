# RESULT-REVIEW: result-78b71d5c
# Find leads (`_lead_group_definition`, app/src/leads/read.jl): between groups of images only a gate that differs, and
# only between the compared images, can make the groups differ by definition. `_lead_project` is in leads.jl.

@testset "leads: only the gate that differs between the compared images counts" begin
    _lead_project() do proj, set
        set_experiment_design!(proj, set, _lead_design_of())
        extra = set._images[6]
        for (k, img) in enumerate(set._images)
            df = label_props(img_label_props_path(img, "B")) |> as_df
            at(col, q) = (w = sort(filter(isfinite, Float64.(df[!, col]))); w[round(Int, length(w) * q)])
            m = load_pop_tree(img; value_name = "B")
            add_pop!(m, "big"; filter_measure = "area", filter_fun = "gt", filter_values = 50.0)
            add_pop!(m, "bright"; parent = "/big", filter_measure = "mean_intensity_2", filter_fun = "gt",
                     filter_values = at("mean_intensity_2", 0.3 + 0.02k))
            save_pop_tree!(m, img)
        end
        definition(measure, pop) = [c for c in lead_compare(set, lead_contrast(; measure, pops = ["B/$pop"], groups = ["A", "B"])).checks
                                    if string(c.check) == "definition"]
        ch = only(definition("area", "big/bright"))
        @test string(ch.status) == "passed" && ch.numbers["definedBy"] == ["ch2"]
        @test string(only(definition("mean_intensity_2", "big/bright")).status) == "notRun"
        # a third panel cut differently is not part of the comparison
        clone = add_image!(set; name = "movie-7")
        cp(joinpath(extra._dir, "labelProps"), joinpath(clone._dir, "labelProps"); force = true)
        clone.label_props = deepcopy(extra.label_props); clone.im_channel_names = deepcopy(extra.im_channel_names)
        clone.meta = deepcopy(extra.meta)
        merge!(clone.attr, Dict("Mouse" => "M7", "Panel" => "C", "Date" => "d1")); save!(clone)
        v = sort(filter(isfinite, Float64.((label_props(img_label_props_path(extra, "B")) |> as_df)[!, "live.cell.speed"])))
        for img in set._images
            m = load_pop_tree(img; value_name = "B")
            add_pop!(m, "fast"; filter_measure = "live.cell.speed", filter_fun = "gt", filter_values = v[length(v) ÷ (img === clone ? 3 : 2)])
            save_pop_tree!(m, img)
        end
        @test isempty(definition("live.cell.speed", "fast"))
    end
end
