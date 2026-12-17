# ── Downstream harness: the entry point — a stub image and the plugin's points import ─────────────────
#
# No pixels and no labels: a motility analysis needs an image RECORD (calibration, frame interval, frame
# count) and a table of tracked points. The record carries only the meta keys the pipeline reads —
# `PhysicalSizeX/Y` (`img_physical_sizes`, `task_missing_scale`), `SizeT` (`img_axes`) and
# `TimeIncrement` + unit (the frame interval) — and the points arrive through the in-repo example plugin
# `ccia-importTracks` in "create" mode, the path a user with an external tracker takes, so its µm → pixel
# conversion is under test as well. Same install as `plugins.jl` → "Import tracks with NO segmentation".

const _HARNESS_PLUGIN_SRC = joinpath(dirname(dirname(dirname(pathof(Cecelia)))),
                                     "docs", "examples", "plugins", "ccia-importTracks")

# The loader includes a plugin file once and remembers it; a testset that removed the plugin since then
# leaves that memory behind, and the reinstall would be skipped with the task unregistered. Loading once
# with the directory absent prunes the stale entry first.
function harness_install_plugin!()
    cfg = Cecelia.config_dir()
    dst = joinpath(cfg, "modules", Cecelia.PLUGINS_SUBDIR, "ccia-importTracks")
    rm(dst; recursive = true, force = true)
    load_custom_modules!(; dev_dir = cfg)
    mkpath(dirname(dst)); cp(_HARNESS_PLUGIN_SRC, dst; force = true)
    load_custom_modules!(; dev_dir = cfg)
    _task_from_fun_name("tracking.importCsvTracks")
end

function harness_remove_plugin!()
    cfg = Cecelia.config_dir()
    rm(joinpath(cfg, "modules", Cecelia.PLUGINS_SUBDIR); recursive = true, force = true)
    load_custom_modules!(; dev_dir = cfg)       # prunes: the task unregisters with its file
end

"""A bare image record: calibration and timing in meta, nothing on disk but its ccid.json."""
function harness_image!(set; name::AbstractString, sx::Real, sy::Real, dt_s::Real, n_frames::Int)
    img = add_image!(set; name = name)
    mkpath(img_label_props_dir(img))
    m = img.meta
    m["PhysicalSizeX"] = sx; m["PhysicalSizeY"] = sy
    m["PhysicalSizeXUnit"] = "µm"; m["PhysicalSizeYUnit"] = "µm"
    m["SizeT"] = n_frames; m["SizeZ"] = 1
    m["TimeIncrement"] = dt_s; m["TimeIncrementUnit"] = "s"
    save!(img); save!(set)
    img
end

# Run one task through the scheduler; a failure surfaces its log instead of a bare `nothing`.
function harness_run(fun::AbstractString, img, params::AbstractDict)
    log = String[]
    res = run_task(_task_from_fun_name(fun), img, Dict{String,Any}(params); on_log = l -> push!(log, l))
    res === nothing && error("$fun failed:\n" * join(log, "\n"))
    res
end

"""Import `tracks` as points segmentation `vn` on `img`, then measure them. Returns the per-track table."""
function harness_import_and_measure!(img, tracks::Vector{PlantedTrack}, vn::AbstractString;
                                     order = nothing, dims = "2D")
    csv = tracks_csv(joinpath(mktempdir(), "$(vn).csv"), tracks; order = order)
    harness_run("tracking.importCsvTracks", img, Dict(
        "mode" => "create", "outputValueName" => vn, "csvPath" => csv, "template" => "trackmate"))
    harness_run("tracking.track_measures", img, Dict("valueName" => vn, "dims" => dims))
    harness_track_table(img, vn)
end

const HARNESS_TRACK_COLS = ["live.track.speed", "live.track.duration", "live.track.trackLength",
                            "live.track.displacement", "live.track.straightness",
                            "live.track.meanTurningAngle"]

# One row per track, sorted by track id (`label` on the track table is the track id).
harness_track_table(img, vn) =
    sort!(label_props(img_track_props_path(img, vn)) |> select_cols(HARNESS_TRACK_COLS) |> as_df, :label)

harness_qc_codes(img, vn) =
    [string(f["code"]) for f in something(read_qc(img, "tracking.track_measures", vn),
                                          Dict("findings" => []))["findings"]]

# One row per cell (a detection), sorted by track then frame: `track_id` indexes the planted tracks and
# `centroid_t + 1` the frame within one, so a planted per-frame truth lines up row for row.
harness_cells(img, vn) =
    sort!(label_props(img_label_props_path(img, vn)) |> as_df, [:track_id, :centroid_t])

# What the behaviour module page sends for a 2-state HMM over one points segmentation (spec defaults are
# filled by `run_task`, but a `required` measure list has to be given).
harness_hmm_params(vn; num_states = 2) = Dict{String,Any}(
    "pops" => ["$vn/_tracked"], "modelMeasurements" => ["live.cell.speed", "live.cell.angle"],
    "numStates" => num_states)

"""
Import planted cells (one detection each, frame 0) as points segmentation `vn`, then write the planted
markers onto that same table as obs columns `m01`…`m20` (a points import has no intensities; this is the
plan's `add_obs` route, not a second h5ad writer). Returns the cells sorted by label with `kind` added:
`track_id` is the planted cell's index, so the truth lines up whatever order the rows were imported in.
"""
function harness_marker_cells!(img, field, vn::AbstractString; order = nothing, scale = Dict{Int,Float64}())
    tracks = [PlantedTrack(:cell, reshape(field.xy[i, :], 1, 2), (;)) for i in axes(field.xy, 1)]
    csv = tracks_csv(joinpath(mktempdir(), "$(vn).csv"), tracks; order = order)
    harness_run("tracking.importCsvTracks", img, Dict(
        "mode" => "create", "outputValueName" => vn, "csvPath" => csv, "template" => "trackmate"))
    cells = sort!(label_props(img_label_props_path(img, vn)) |> as_df, :label)
    df = DataFrame("label" => cells.label)
    for j in 1:PLANTED_N_MARK
        df[!, marker_name(j)] = field.M[cells.track_id, j] .* get(scale, j, 1.0)
    end
    label_props(img_label_props_path(img, vn)) |> add_obs(df) |> save!
    cells.kind = field.kind[cells.track_id]
    cells
end

"""A population's members as planted cell indices (`track_id`), sorted."""
harness_pop_ids(img, vn, pop) = sort(Int.(pop_df(img, "flow", [pop]; value_name = vn).track_id))

"""
Import `tracks` as points segmentation `vn` and write each cell's kind as marker `m01` (= `m02`): the
index of `tracks[i].kind` in `kinds`, so a gate on m01 × m02 around `k` selects kind `k`. Returns the
cells sorted by label with `.kind`.
"""
function harness_kind_cells!(img, tracks::Vector{PlantedTrack}, vn::AbstractString, kinds; order = nothing)
    csv = tracks_csv(joinpath(mktempdir(), "$(vn).csv"), tracks; order = order)
    harness_run("tracking.importCsvTracks", img, Dict(
        "mode" => "create", "outputValueName" => vn, "csvPath" => csv, "template" => "trackmate"))
    cells = sort!(label_props(img_label_props_path(img, vn)) |> as_df, :label)
    code = Float64[findfirst(==(tracks[t].kind), kinds) for t in cells.track_id]
    label_props(img_label_props_path(img, vn)) |> add_obs(DataFrame("label" => cells.label, "m01" => code, "m02" => code)) |> save!
    cells.kind = [tracks[t].kind for t in cells.track_id]
    cells
end

"""A gate per kind on `vn`: population `/<kind>` holds the cells whose m01 code is that kind's."""
function harness_kind_gates!(img, vn::AbstractString, kinds)
    m = PopulationTree(pop_type = "flow", value_name = vn)
    for (k, kind) in enumerate(kinds)
        add_pop!(m, string(kind); gate = RectangleGate("m01", "m02", k - 0.5, k + 0.5, k - 0.5, k + 0.5))
    end
    save_pop_tree!(m, img._dir)
end

"""Column `col` of the points table `vn`, indexed by planted cell (`track_id` in `cells`), not by row."""
function harness_by_plant(img, cells, vn::AbstractString, col::AbstractString)
    t = label_props(img_label_props_path(img, vn)) |> select_cols([col]) |> as_df
    of_label = Dict(zip(t.label, t[!, col]))
    out = Vector{Any}(undef, nrow(cells))
    for row in eachrow(cells); out[row.track_id] = of_label[row.label]; end
    out
end
