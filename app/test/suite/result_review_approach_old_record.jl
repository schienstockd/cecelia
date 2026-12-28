# RESULT-REVIEW: result-322eafc8
# Measures from a version that divided the approach index by the in-plane path: their QC has the same
# `motionDims`, so with Force recompute off the old index was kept.
@testset "track measures: an approach index from an older version is not reused" begin
    fx = fixture_for(:cells, :tracked, :real, Symbol("3d")); vn = fx.value_name
    img = _tm_settings_image(fx)          # track_measures_settings.jl
    path = img_label_props_path(img, vn)
    cells = label_props(path) |> select_cols(["centroid_z"]) |> as_df
    label_props(path) |> add_obs(DataFrame("label" => cells.label,
                                           "live.cell.min_distance#T" => 1000.0 .- 5.0 .* cells.centroid_z)) |> save!
    col = "live.track.approachIndex#T"
    _tm_settings_run(img, vn; dims = "2D")
    right = _tm_settings_col(img, vn, col)
    # what the older version left: its index, and a QC record that knows the dimensions only
    tl = [(Cecelia._collapse_to_2d(t), l)
          for (t, l) in Cecelia._load_tracks_with_labels(path, Cecelia.img_physical_sizes(img)...)]
    old = Cecelia.approach_measures(path, tl).tracks[col]
    label_props(img_track_props_path(img, vn)) |>
        add_obs(DataFrame("label" => [t.id for (t, _) in tl], col => old)) |> save!
    write_qc(img, "tracking.track_measures", vn, Dict{String,Any}[]; metrics = Dict{String,Any}("motionDims" => 2))
    @test !isequal(_tm_settings_col(img, vn, col), right)
    @test !haskey(_tm_settings_run(img, vn; dims = "2D", forceRecompute = false), "cached")
    @test isequal(_tm_settings_col(img, vn, col), right)
end
