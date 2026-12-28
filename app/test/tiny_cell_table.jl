# ── A small tracked cell table with known contents ────────────────────────────────────────────────
# Shared by the package and API suites. Only what a test of labels, timepoints and tracks reads: the obs index,
# numeric obs columns, and centroids. For anything measured, use a fixture (`fixture_for`).

"""
    write_tiny_table(path, cells; tracked, place) -> path

An `.h5ad` with one row per `(label, t, track_id)` of `cells`, track 0 = untracked. `tracked = false` leaves the
track columns out. `place`: label → `(x, y, area)`; without it every cell is at 0 with area 1.
"""
function write_tiny_table(path::AbstractString, cells; tracked::Bool = true, place = nothing)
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
        at = [place === nothing ? (0, 0, 1) : place(c[1]) for c in cells]
        f["X"] = Float32[a[3] for _ in 1:1, a in at]
        f["obsm/spatial"] = Float32[a[i] for i in 1:2, a in at]
        f["obsm/temporal"] = Float32[c[2] for _ in 1:1, c in cells]
        f["uns/spatial_cols"] = ["centroid_x", "centroid_y"]
        f["uns/temporal_cols"] = ["centroid_t"]
    end
    path
end
