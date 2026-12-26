# ── A small tracked cell table with known contents ────────────────────────────────────────────────
# Shared by the package and API suites. Only what a test of labels, timepoints and tracks reads: the obs index,
# numeric obs columns, and centroids. For anything measured, use a fixture (`fixture_for`).

"""
    write_tiny_table(path, cells) -> path

An `.h5ad` with one row per `(label, t, track_id)` of `cells`, track 0 = untracked. `tracked = false` leaves the
track columns out.
"""
function write_tiny_table(path::AbstractString, cells; tracked::Bool = true)
    HDF5 = Cecelia.HDF5
    mkpath(dirname(path)); rm(path; force = true)
    n = length(cells)
    id(c) = c[3] == 0 ? NaN : Float64(c[3])
    cols = tracked ? ["track_id" => id.(cells), "track_parent" => id.(cells), "track_root" => id.(cells),
                      "track_generation" => [c[3] == 0 ? NaN : 0.0 for c in cells]] : []
    HDF5.h5open(path, "w") do f
        f["obs/_index"] = [string(c[1]) for c in cells]
        for (k, v) in cols; f["obs/$k"] = v; end
        HDF5.attrs(f["obs"])["column-order"] = isempty(cols) ? ["none"] : first.(cols)
        f["var/_index"] = ["area"]
        f["X"] = ones(Float32, 1, n)
        f["obsm/spatial"] = zeros(Float32, 2, n)
        f["obsm/temporal"] = Float32[c[2] for _ in 1:1, c in cells]
        f["uns/spatial_cols"] = ["centroid_x", "centroid_y"]
        f["uns/temporal_cols"] = ["centroid_t"]
    end
    path
end
