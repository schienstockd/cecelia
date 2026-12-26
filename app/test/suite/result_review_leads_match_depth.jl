# RESULT-REVIEW: result-97e8c2f8
# Find leads: `lead_match` on `centroid_z` (app/src/leads/read.jl) matches depth in µm like the built-in depth check,
# also across images with different z-steps. `_lead_project` is in leads.jl.

@testset "leads: a depth asked for is matched in µm, like the built-in one" begin
    _lead_project() do proj, set
        set_experiment_design!(proj, set, _lead_design_of())
        for (k, img) in enumerate(set._images)
            step = k <= 3 ? 1.0 : 4.0
            merge!(img.meta, Dict{String,Any}("PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5, "PhysicalSizeZ" => step,
                                              "PhysicalSizeUnit" => "µm", "PhysicalSizeZUnit" => "µm"))
            save!(img)
            p = img_label_props_path(img, "B")
            df = label_props(p) |> as_df
            # speed is the depth in µm and nothing else
            label_props(p) |> add_obs(DataFrame("label" => df.label, "live.cell.speed" => 5 .+ step .* Float64.(df.centroid_z))) |> save!
        end
        @test all(img_is_calibrated, set._images)
        c = lead_contrast(measure = "live.cell.speed", pops = ["B/_tracked"], groups = ["A", "B"])
        builtin = only(ch for ch in lead_compare(set, c).checks if ch.at == "depth")
        asked = lead_match(set, c, "centroid_z")
        @test builtin.status == asked.status && isequal(get(builtin.numbers, "kept", nothing), get(asked.numbers, "kept", nothing))
        @test string(asked.status) != "passed"
    end
end
