# RESULT-REVIEW: result-f49a6e2c
# Find leads (`_lead_group_definition`, app/src/leads/read.jl): a "mostly <child>" population compared between groups
# of images is an open question when the class threshold on its parent differs per image, though every gate is the
# same. `_lead_project` is in leads.jl.

@testset "leads: a track class with another threshold per image is an open question" begin
    _lead_project() do proj, set
        set_experiment_design!(proj, set, _lead_design_of())
        checks = map((0.5, 0.8)) do second
            for (k, img) in enumerate(set._images)
                v = sort(filter(isfinite, Float64.((label_props(img_label_props_path(img, "B")) |> as_df)[!, "live.cell.speed"])))
                m = PopulationTree(pop_type = "flow", value_name = "B")
                add_pop!(m, "all"; filter_measure = "area", filter_fun = "gt", filter_values = 0.0)
                add_pop!(m, "fast"; parent = "/all", filter_measure = "live.cell.speed", filter_fun = "gt",
                         filter_values = v[round(Int, length(v) * 0.4)])
                add_pop!(m, "slow"; parent = "/all", boolean_op = "and", boolean_pops = String[], boolean_not = ["/all/fast"])
                add_pop!(m, "mostly fast"; parent = "/all", track_class_of = "/all/fast")
                m.pops["/all"].track_class = Dict{String,Any}("threshold" => k <= 3 ? 0.5 : second)
                save_pop_tree!(m, img)
            end
            map((("live.cell.speed", :cell), ("live.track.speed", :track))) do (measure, granularity)
                r = lead_compare(set, lead_contrast(; measure, pops = ["B/all/mostly fast"], groups = ["A", "B"], granularity))
                filter(c -> string(c.check) == "definition", r.checks)
            end
        end
        @test all(isempty, checks[1])                        # the same threshold: nothing to ask
        for found in checks[2]
            @test string(only(found).status) == "notRun" && occursin("not the same way", only(found).note)
        end
    end
end
