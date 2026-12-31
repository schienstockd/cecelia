# track_measures.jl — the `tracking.track_measures` task: load the tracks, compute the per-track and
# per-cell measures, write them, bank QC. The measures themselves are defined in docs/TRACKING.md →
# *Track measure definitions*; this file only runs them.

using LinearAlgebra: dot, eigvals, norm
using Statistics: mean, cov, cor, std
using DataFrames: DataFrame

struct TrackMeasures <: CciaTask end
register_builtin_task!("tracking.track_measures", TrackMeasures(); spec = joinpath(@__DIR__, "track_measures.json"))

# Typed shape of what `_run_task(::TrackMeasures, …)` reads from `params`. `dims` is lower-cased at
# parse so the handler's `"auto" | "2d" | "3d"` switch reads one shape.
Base.@kwdef struct TrackMeasuresParams
    valueName::String     = VERSIONED_DEFAULT_VAL
    forceRecompute::Bool  = true
    dims::String          = "auto"      # "auto" | "2d" | "3d"
    windowMinutes::Float64 = 0.0        # tracklet window (tracking/track_windows.jl); 0 = off
end

function parse_track_measures_params(d::AbstractDict)::TrackMeasuresParams
    TrackMeasuresParams(;
        valueName      = string(get(d, "valueName", VERSIONED_DEFAULT_VAL)),
        forceRecompute = Bool(get(d, "forceRecompute", true)),
        dims           = lowercase(strip(string(get(d, "dims", "auto")))),
        windowMinutes  = Float64(something(get(d, "windowMinutes", 0.0), 0.0)))
end

# `Track` (+ its axis order `TRACK_AXES`) lives in tracking/track_types.jl; the per-track measures
# and the per-step values (`step_speeds`, `step_turning_angles`) in tracking/motility/.

"""
Load all tracked cells via the `LabelProps` reader (docs/DATAMODEL.md — the standard
data-access idiom; no raw HDF5 here). Returns `Vector{Tuple{Track, cell_labels::Vector{Int}}}`;
`cell_labels[i]` is the obs integer label for track step i (sorted by time).
Physical-unit conversion is applied: `coords *= pixel_res`, `t *= time_step`.
"""
function _load_tracks_with_labels(props_path::String,
                                   pixel_res::Vector{Float64},
                                   time_step::Float64
                                   )::Vector{Tuple{Track, Vector{Int}}}
    lp = label_props(props_path)

    ("track_id" in col_names(lp; data_type=:obs)) ||
        error("TrackMeasures: no track_id column — run btrack first")

    spatial_cols  = centroid_columns(lp; order=collect(TRACK_AXES))   # present axes, in TRACK_AXES order
    temporal_cols = temporal_columns(lp)
    isempty(temporal_cols) &&
        error("TrackMeasures: no temporal column — tracking needs a timecourse")
    t_col = first(temporal_cols)

    select_cols(lp, vcat(spatial_cols, temporal_cols, ["track_id"]))
    df = as_df(lp; include_x=false, include_obs=true)

    # pixels → µm via the ONE shared conversion (`scale_centroids!`), so this cannot drift from what
    # `pop_df(…; centroids = :physical)` and the spatial tasks compute. Not `pop_df` itself: this wants
    # every cell carrying a `track_id`, which is not a population — no membership to resolve.
    scale_centroids!(df, pixel_res)

    _to_int(x) = x isa Integer ? Int(x) : Int(round(Float64(x)))

    groups = Dict{Int, Vector{Tuple{Float64, Vector{Float64}, Int}}}()
    for row in eachrow(df)
        tid = row.track_id
        (tid isa Number && !isnan(tid)) || continue          # untracked cells: NaN/missing
        # time is scaled here, not by `scale_centroids!` — that leaves `centroid_t` a frame index on
        # purpose (see its docstring); `Track` wants minutes so speed comes out µm/min.
        t_phys = Float64(row[t_col]) * time_step
        coords = [Float64(row[c]) for c in spatial_cols]
        push!(get!(groups, Int(tid), []), (t_phys, coords, _to_int(row.label)))
    end

    map(collect(groups)) do (tid, rows)
        sorted    = sort(rows; by=x -> x[1])
        t_vec     = [r[1] for r in sorted]
        coord_mat = Matrix{Float64}(reduce(hcat, [r[2] for r in sorted])')
        lbls      = [r[3] for r in sorted]
        (Track(tid, t_vec, coord_mat, Float64(time_step)), lbls)
    end
end

# ── Per-track aggregate column names → measure function ───────────────────────────
# These are per-TRACK measures (ONE value per track). They are written to the companion
# per-track h5ad ({value_name}__tracks.h5ad) as X/var, so they are gateable one-point-per-track
# (docs/TRACKING.md). Per-CELL measures (live.cell.*) stay in the cell labelProps obs. We do NOT
# broadcast track measures across the cells of a track — that was the old, redundant design.
const _TRACK_AGG_COLS = [
    "live.track.speed"             => track_speed,
    "live.track.duration"          => track_duration,
    "live.track.trackLength"       => track_length,
    "live.track.displacement"      => track_displacement,
    "live.track.straightness"      => track_straightness,
    "live.track.displacementRatio" => track_displacement_ratio,
    "live.track.outreachRatio"     => track_outreach_ratio,
    "live.track.meanTurningAngle"  => track_mean_turning_angle,
    "live.track.overallAngle"      => track_overall_angle,
    "live.track.asphericity"       => track_asphericity,
]

# obs lineage columns (per-track identity, constant within a track) copied into the track table obs.
const _TRACK_LINEAGE_COLS = ["track_parent", "track_root", "track_state", "track_generation"]

"""True when both measure outputs already exist (per-cell `live.cell.speed` in the cell obs AND the
companion per-track table file), hold the approach columns of every contacts target measured now (but the
`old_scale` ones, which get none), and were computed with these settings: the QC of the run that wrote them
banks the resolved `motionDims`, the `windowMinutes` (absent when off) and the `scale` (`run_scale_used`).
No record of one ⇒ (re)compute."""
function _track_measures_cached(img::CciaImage, value_name::String, dims::Int, window_minutes::Float64,
                                old_scale::Vector{String})::Bool
    track_path = img_track_props_path(img, value_name)
    isfile(track_path) || return false
    obs = col_names(label_props(img_label_props_path(img, value_name)); data_type=:obs)
    "live.cell.speed" in obs || return false
    # a contacts run drops the approach columns it made stale (`drop_stale_approach!`)
    appr = filter(c -> !(c.src in old_scale), approach_columns(obs))
    if !isempty(appr)
        track_obs = col_names(label_props(track_path); data_type=:obs)
        all(c -> c.cell in obs && c.track in track_obs, appr) || return false
    end
    qc = read_qc(img, "tracking.track_measures", value_name)
    m  = qc === nothing ? nothing : get(qc, :metrics, nothing)
    m isa AbstractDict || return false
    get(m, :motionDims, nothing) == dims && same_run_scale(get(qc, :scale, nothing), run_scale_used(img)) &&
        something(get(m, :windowMinutes, nothing), 0) == max(window_minutes, 0.0)
end

# JSON has no NaN literal — map NaN floats to `nothing` (→ JSON null → Python None → np.nan).
_jsonsafe(x::Real) = (x isa AbstractFloat && isnan(x)) ? nothing : x
_jsonsafe(x) = x

"""
Per-track lineage values aligned to `track_ids`, read from the cell obs (one value per track —
lineage is constant within a track, so the first cell of each track wins). Missing columns /
tracks ⇒ `nothing` (→ NaN in the track table).
"""
function _track_lineage(props_path::String, track_ids::Vector{Int})::Dict{String,Vector{Any}}
    have = intersect(_TRACK_LINEAGE_COLS, col_names(label_props(props_path); data_type=:obs))
    out  = Dict{String,Vector{Any}}()
    isempty(have) && return out
    df = label_props(props_path) |> select_cols(vcat("track_id", have)) |> as_df
    first_row = Dict{Int,Int}()
    for (i, t) in enumerate(df.track_id)
        (t isa Number && !isnan(t)) || continue
        ti = Int(t)
        haskey(first_row, ti) || (first_row[ti] = i)
    end
    for c in have
        out[c] = Any[(i = get(first_row, t, 0); i == 0 ? nothing : _jsonsafe(df[i, c]))
                     for t in track_ids]
    end
    out
end

"""
Create the companion per-track h5ad via Python anndata (new-file creation is Python's job,
docs/DATAMODEL.md). Julia computes the measures and hands Python a
per-track table: `trackIds` (obs index), `measureNames` (var), the `X` matrix, and obs `lineage`.
Returns true on a clean subprocess exit.
"""
function _write_track_props(track_path::String, track_ids::Vector{Int},
                            measure_names::Vector{String}, X::Vector{Vector{Any}},
                            lineage::Dict{String,Vector{Any}}, run_dir::String;
                            on_log::Function, on_progress::Function,
                            on_process::Function)::Bool
    run_py("tasks/tracking/track_props_run.py",
        (; outPath = track_path, trackIds = track_ids,
           measureNames = measure_names, X = X, lineage = lineage),
        run_dir;
        on_log = on_log, on_progress = on_progress, on_process = on_process)
end

# ── Motion dimensionality detection (in-plane 2D vs full 3D) ────────────────────────
# Every per-cell and live.track.* measure derives from the SAME step vectors, so 2D-vs-3D is ONE
# decision. A coarse/anisotropic z (thin stacks, few slices) often carries only segmentation jitter
# rather than real migration — and feeding it corrupts turning angle + speed (a fast cell appears to
# reverse; see the diagnostics that motivated this). We detect whether z carries genuine directional
# MOTION (positive lag-1 velocity autocorrelation, 3D turning as persistent as in-plane) and, if not, how
# much of its steps is jitter (`_z_jitter`). The resolved choice feeds step_speeds, step_turning_angles AND
# every _TRACK_AGG_COLS aggregate.

struct MotionDims
    dims::Int            # 2 or 3
    z_used::Bool
    confidence::String   # "high" | "low"
    reason::String
    metrics::Dict{String,Float64}
end

# in-plane: keep the x, y columns (by name, via TRACK_AXES), drop z
_collapse_to_2d(tr::Track)::Track =
    size(tr.coords, 2) <= 2 ? tr :
        Track(tr.id, tr.t, tr.coords[:, _track_axis_cols(size(tr.coords, 2), :x, :y)], tr.frame_interval)

_lag1(prev::Vector{Float64}, next::Vector{Float64})::Float64 =
    length(prev) < 3 ? NaN : cor(prev, next)

# How much of the Z steps is localisation jitter, as a lower bound. Each axis is given as its
# autocorrelations at lag 1 and 2. Independent position error of variance s adds 2s to an axis's step
# variance, -s to the covariance of consecutive steps, and nothing at lag 2 (Berglund 2010,
# doi:10.1103/PhysRevE.82.011917). So of the Z step variance, a part p persists like the in-plane motion, a
# part j is jitter, and the rest is real motion with no direction kept:
#   lag 1: a_z = p*a_xy - j/2        lag 2: a_z = p*a_xy
# Lag 2 gives p, lag 1 then gives j. With p unknown, p = 0 is the lowest it can be. Both estimates are
# lowered by 2 standard errors, and the larger counts. `added` is the jitter over the rest of the squared
# 3D step.
function _z_jitter(xy::NTuple{2,Float64}, z::NTuple{2,Float64}, var_xy, var_z, n_steps)
    se    = 1 / sqrt(n_steps)
    share = 2 * (-z[1] - 2se)
    if xy[1] > 0 && xy[2] > 0 && z[2] > 0
        r     = xy[1] / xy[2]
        share = max(share, 2 * (min(z[2] * r, xy[1]) - z[1] - 2se * hypot(1, r)))
    end
    share = clamp(share, 0.0, 1.0)
    (share = share, added = share * var_z / (var_xy + (1 - share) * var_z))
end

# Pure detector over loaded tracks (physical coords). 2D needs at least half of the Z step variance to
# be jitter AND that jitter to add a fifth to the squared 3D step. Ambiguous or few steps → 3D at low
# confidence. No track of 4 positions → 2D at high confidence, Z not assessed (#3262).
function _detect_motion_dims(tracks)::MotionDims
    isempty(tracks) && return MotionDims(3, true, "low", "no tracks — defaulting to 3D", Dict{String,Float64}())
    d = size(first(tracks).coords, 2)
    d < 3 && return MotionDims(2, false, "high", "no z axis (2D segmentation)",
                               Dict("spatialDims" => Float64(d)))
    ix, iy, iz = (only(_track_axis_cols(d, a)) for a in (:x, :y, :z))
    zp=Float64[]; zn=Float64[]; yp=Float64[]; yn=Float64[]; xp=Float64[]; xn=Float64[]
    c3=Float64[]; c2=Float64[]; zvals=Float64[]
    lag2 = [(Float64[], Float64[]) for _ in 1:3]      # steps two apart, as x, y, z
    for tr in tracks
        P = tr.coords; n = size(P, 1); n < 4 && continue
        append!(zvals, P[:, iz])
        D = [P[k+1, :] .- P[k, :] for k in 1:n-1]
        for k in 1:length(D)-2, (ax, i) in enumerate((ix, iy, iz))
            push!(lag2[ax][1], D[k][i]); push!(lag2[ax][2], D[k+2][i])
        end
        for k in 1:length(D)-1
            a = D[k]; b = D[k+1]
            push!(zp, a[iz]); push!(zn, b[iz]); push!(yp, a[iy]); push!(yn, b[iy]); push!(xp, a[ix]); push!(xn, b[ix])
            na = norm(a); nb = norm(b); (na > 0 && nb > 0) && push!(c3, dot(a, b) / (na * nb))
            a2 = a[[ix, iy]]; b2 = b[[ix, iy]]; na2 = norm(a2); nb2 = norm(b2)
            (na2 > 0 && nb2 > 0) && push!(c2, dot(a2, b2) / (na2 * nb2))
        end
    end
    n_steps = length(zp)
    (n_steps < 1 || std(zvals) < 1e-9) &&
        return MotionDims(2, false, "high", "z is a single plane (no z variation)",
                          Dict("nSteps" => Float64(n_steps)))
    a_z = _lag1(zp, zn); a_y = _lag1(yp, yn); a_x = _lag1(xp, xn)
    a_xy = mean(filter(!isnan, [a_x, a_y]))
    p3 = isempty(c3) ? NaN : mean(c3); p2 = isempty(c2) ? NaN : mean(c2)
    metrics = Dict("nSteps"=>Float64(n_steps), "autocorrX"=>a_x, "autocorrY"=>a_y, "autocorrZ"=>a_z,
                   "persist3D"=>p3, "persist2D"=>p2)
    b_x, b_y, b_z = (_lag1(p, n) for (p, n) in lag2)
    jit = _z_jitter((a_xy, mean(filter(!isnan, [b_x, b_y]))), (a_z, b_z),
                    std(xp)^2 + std(yp)^2, std(zp)^2, length(first(lag2[3])))
    metrics["zJitterShare"] = jit.share; metrics["zJitterAdded"] = jit.added
    n_steps < 50 &&
        return MotionDims(3, true, "low", "too few steps ($n_steps) to assess z — kept 3D; review", metrics)
    if a_z > 0.1 && a_z >= 0.5 * a_xy && !isnan(p3) && !isnan(p2) && p3 >= 0.6 * p2
        return MotionDims(3, true, "high",
            "z shows directional persistence (Δz autocorr $(round(a_z,digits=2)) ≈ in-plane) — full 3D", metrics)
    end
    if jit.share >= 0.5 && jit.added >= 0.2
        return MotionDims(2, false, "high",
            "z reads as jitter (at least $(round(Int, 100 * jit.share))% of its step variance; Δz autocorr " *
            "$(round(a_z,digits=2)), in plane $(round(a_xy,digits=2))) — recommend in-plane (2D)", metrics)
    end
    MotionDims(3, true, "low",
        "z signal ambiguous — kept 3D; review (Δz autocorr $(round(a_z,digits=2)))", metrics)
end

# Cached per h5ad, stamped by its mtime + size and the calibration the tracks were scaled with (a
# re-track or a changed µm/px or frame interval recomputes) — so the run-form preflight and the task
# share one cheap computation per file version. Reads only centroid + track_id (one pass). Written
# from both GET /api/tracking/motion-dims and the track_measures task, so it is the locked, bounded
# `BoundedCache`, and the read runs outside the lock: one slow h5ad does not stall another request.
const _MOTION_DIMS_CACHE = BoundedCache(64)
function detect_motion_dims(props_path::AbstractString, pixel_res, time_step; flush::Bool=false)::MotionDims
    stamp = string(file_stamp(props_path), "|", pixel_res, "|", time_step)
    cached!(_MOTION_DIMS_CACHE, String(props_path); stamp, flush) do
        lp = label_props(String(props_path))
        pre = _motion_dims_from_axes(centroid_columns(lp), "track_id" in col_names(lp; data_type=:obs))
        pre !== nothing && return pre
        tracks = [tr for (tr, _) in _load_tracks_with_labels(String(props_path), pixel_res, time_step)]
        _detect_motion_dims(tracks)
    end::MotionDims
end

# The run form asks BEFORE tracking has run (no `track_id` yet), so answer from the segmentation's
# own axes first: a 2D segmentation is 2D with or without tracks. `nothing` = tracks decide.
function _motion_dims_from_axes(spatial_cols::Vector{String}, tracked::Bool)::Union{MotionDims,Nothing}
    "centroid_z" in spatial_cols ||
        return MotionDims(2, false, "high", "no z axis (2D segmentation)", Dict{String,Float64}())
    tracked || return MotionDims(3, true, "low", "no tracks yet — z is assessed once tracking has run",
                                 Dict{String,Float64}())
    nothing
end

# ── What a run writes (`run_write_check`) ───────────────────────────────────────
# Every column the run writes OR drops: the windowed ones go when the window is off, `live.track.*` in the
# cell table always. The per-track table is rebuilt whole and clusterings on the old one are pruned, so
# whatever it holds now counts too.
function task_written_columns(::TrackMeasures, img, params::AbstractDict)
    vn   = parse_track_measures_params(params).valueName
    cols = String["live.cell.speed", "live.cell.angle", WINDOW_CELL_COLS..., first.(_TRACK_AGG_COLS)..., WINDOW_TRACK_COLS...]
    path = img_label_props_path(img, vn)
    if isfile(path)
        have = col_names(label_props(path); data_type = :obs)
        for a in approach_columns(have)
            push!(cols, a.cell, a.track)
        end
        append!(cols, filter(startswith("live.track."), have))
    end
    sort!(unique!(append!(cols, track_table_cols(img, vn))))
end

# ── Main task entry point ──────────────────────────────────────────────────────

function _run_task(task::TrackMeasures, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)

    p          = parse_track_measures_params(params)
    props_path = img_label_props_path(img, p.valueName)
    track_path = img_track_props_path(img, p.valueName)

    isfile(props_path) || begin
        on_log("[ERROR] No labelProps for valueName='$(p.valueName)': $props_path")
        return nothing
    end

    if !p.forceRecompute &&
       _track_measures_cached(img, p.valueName, _measured_dims(p, detect_motion_dims(props_path, img_physical_sizes(img)...)),
                              p.windowMinutes, old_scale_distances(img, p.valueName))
        on_log("[INFO] Track measures with these settings already exist — skipping (set forceRecompute=true to override)")
        return Dict{String,Any}("valueName" => p.valueName, "cached" => true, "unchanged" => true)
    end

    r = measure_track_files(img, p; props_path, track_path, on_log, on_progress, on_process)
    r === nothing && return nothing
    # The table is new: track clusterings run on the old one are gone with it — drop their sidecar
    # entries, so the runs stop listing this segmentation (and its trackclust pops stop claiming them).
    prune_stale_clustfeatures!(track_path; on_log = on_log)
    prune_stale_cluster_qc!(img, p.valueName; table = :track, on_log = on_log)   # …and their QC
    try
        r.qc === nothing || write_qc(img, "tracking.track_measures", p.valueName, r.qc.findings; metrics = r.qc.metrics, scale = r.qc.scale)
    catch e
        on_log("[QC] could not write track-measures QC: $e")
    end

    on_log("[INFO] Track measures complete.")
    Dict{String,Any}("valueName" => p.valueName, "nTracks" => r.nTracks, "trackProps" => track_path,
                     "dims" => r.dims, "dimsAuto" => r.auto.dims, "dimsReason" => r.auto.reason)
end

# the dimensions to measure in: as asked, else as detected
_measured_dims(p::TrackMeasuresParams, det::MotionDims)::Int = p.dims == "2d" ? 2 : p.dims == "3d" ? 3 : det.dims

"""
    measure_track_files(img, p; props_path, track_path, …) -> (; nTracks, dims, auto, qc) | nothing

Measure the tracks of the cell table `props_path`: per cell into that table, per track into a new `track_path`. Any
two files, so *Update measures* can do it in its working folder; what goes with the image's own (QC, records of track
clusterings) is the caller's. `qc`: `(; findings, metrics, scale)`, `nothing` when it could not be worked out.
"""
function measure_track_files(img::CciaImage, p::TrackMeasuresParams; props_path::String, track_path::String,
                             on_log::Function, on_progress::Function, on_process::Function)
    on_log("[INFO] Reading physical pixel sizes...")
    pixel_res, time_step = img_physical_sizes(img)
    on_log("[INFO] pixel_res=$(round.(pixel_res; digits=4)) µm/px, time_step=$(time_step) min/frame")
    on_progress(1, 5)

    # ── resolve motion dimensionality (2D in-plane vs 3D) — governs ALL motility measures ──
    # `dims` param: "auto" (detect), "2D", or "3D". The run-form preflight shows the auto
    # recommendation; the user may override (e.g. force 3D despite a 2D recommendation).
    det = detect_motion_dims(props_path, pixel_res, time_step)   # cached by mtime
    resolved = _measured_dims(p, det)
    # contacts distances in µm at another pixel size than the tracks: no approach measures from those
    old_scale = old_scale_distances(img, p.valueName)

    on_log("[INFO] Loading tracks from $props_path")
    tracks_with_labels = _load_tracks_with_labels(props_path, pixel_res, time_step)
    if isempty(tracks_with_labels)
        on_log("[ERROR] No tracks found — run btrack first")
        return nothing
    end
    n_tracks = length(tracks_with_labels)
    on_log("[INFO] Computing measures for $n_tracks tracks")
    on_progress(2, 5)

    if p.dims == "auto"
        tag = (resolved == 2 || det.confidence == "low") ? "[WARN]" : "[INFO]"
        on_log("$tag motion dims ($(p.valueName)): auto → $(resolved)D — $(det.reason)")
    else
        on_log("[INFO] motion dims ($(p.valueName)): $(resolved)D (user-set; auto recommends $(det.dims)D — $(det.reason))")
    end
    full_tracks = tracks_with_labels   # every axis: what the approach measures need
    if resolved == 2 && size(first(tracks_with_labels)[1].coords, 2) > 2
        on_log("[INFO] Collapsing tracks to the in-plane (xy) axes for the motility measures")
        tracks_with_labels = [(_collapse_to_2d(tr), lbls) for (tr, lbls) in tracks_with_labels]
    end

    # per-cell (live.cell.*) → keyed by label, written to the CELL obs.
    # per-track (live.track.*) → ONE value per track, written to the track table X/var.
    agg_names  = String[first(p) for p in _TRACK_AGG_COLS]
    rows_label = Int[]
    rows_speed = Float64[]
    rows_angle = Float64[]
    track_ids  = Int[]
    X          = Vector{Vector{Any}}()        # n_tracks × n_measures (JSON-safe; NaN→nothing)

    for (tr, cell_labels) in tracks_with_labels
        speeds = step_speeds(tr)
        angles = step_turning_angles(tr)
        for (i, lbl) in enumerate(cell_labels)
            push!(rows_label, lbl)
            push!(rows_speed, speeds[i])
            push!(rows_angle, angles[i])
        end
        push!(track_ids, tr.id)
        push!(X, Any[_jsonsafe(fn(tr)) for (_, fn) in _TRACK_AGG_COLS])
    end
    # fixed-duration (tracklet) measures, window in minutes (tracking/track_windows.jl)
    win = track_window_measures(tracks_with_labels, p.windowMinutes, time_step)
    span = window_span(p.windowMinutes, time_step)
    if p.windowMinutes > 0
        tag = isapprox(span, p.windowMinutes; rtol = 1e-6) ? "[INFO]" : "[WARN]"
        on_log("$tag Window $(p.windowMinutes) min → $(frames_in(p.windowMinutes, time_step)) frames = $(span) min measured")
    end
    for name in WINDOW_TRACK_COLS
        haskey(win.tracks, name) || continue
        push!(agg_names, name)
        foreach(((row, v),) -> push!(row, _jsonsafe(v)), zip(X, win.tracks[name]))
    end
    # approach toward each contacts target already measured (tracking/track_approach.jl)
    isempty(old_scale) || on_log("[WARN] No approach measures from $(join(old_scale, ", ")): measured at an " *
                                 "earlier pixel size. Re-run the contacts step, then track measures")
    appr = approach_measures(props_path, full_tracks; skip = old_scale)
    on_progress(3, 5)

    # ── per-cell measures → cell obs; drop any stale broadcast live.track.* (old design) ──
    # the QC says which settings the measures on disk have: gone before the first write, so a run that
    # stops half-way leaves no record rather than the wrong one
    _rm_if(qc_path(img, "tracking.track_measures", p.valueName))
    on_log("[INFO] Writing per-cell measures to cell obs...")
    cell_df = DataFrame("label"           => rows_label,
                        "live.cell.speed" => rows_speed,
                        "live.cell.angle" => rows_angle)
    foreach(((name, vals),) -> (cell_df[!, name] = vals), win.cells)    # rows_label order
    foreach(((name, vals),) -> (cell_df[!, name] = vals), appr.cells)   # rows_label order
    # + windowed columns from an earlier run when this run has the window off
    stale = filter(c -> startswith(c, "live.track.") || (c in WINDOW_CELL_COLS && !haskey(win.cells, c)),
                   col_names(label_props(props_path); data_type=:obs))
    isempty(stale) ||
        on_log("[INFO] Removing $(length(stale)) stale broadcast live.track.* columns from cell obs")
    append!(stale, [c.cell for c in approach_columns(old_scale)])
    label_props(props_path) |> drop_obs(stale) |> add_obs(cell_df) |> save!
    on_progress(4, 5)

    # ── per-track table (measures in X/var, lineage in obs) → {vn}__tracks.h5ad via Python ──
    on_log("[INFO] Writing per-track table → $track_path")
    lineage = _track_lineage(props_path, track_ids)
    for (name, vals) in appr.tracks   # per-track obs, so a contacts-run delete can drop it
        lineage[name] = Any[_jsonsafe(v) for v in vals]
    end
    ok = _write_track_props(track_path, track_ids, agg_names, X, lineage, task_run_dir(img._dir);
                            on_log = on_log, on_progress = on_progress,
                            on_process = on_process)
    ok || begin
        on_log("[ERROR] Failed to write per-track table")
        return nothing
    end
    on_progress(5, 5)

    # QC (advisory): bank per-track counts/means + the motion-dims finding. Means over the per-track
    # X (skipping NaN→nothing); omitted when non-finite so a degenerate image is excluded from the
    # cohort rather than polluting it. Never fails the task.
    qc = try
        speed_idx = findfirst(==("live.track.speed"), agg_names)
        disp_idx  = findfirst(==("live.track.displacement"), agg_names)
        _meas_mean(idx) = isnothing(idx) ? NaN : begin
            vs = Float64[Float64(row[idx]) for row in X
                         if row[idx] !== nothing && !(row[idx] isa Real && isnan(row[idx]))]
            isempty(vs) ? NaN : mean(vs)
        end
        ms = _meas_mean(speed_idx); md = _meas_mean(disp_idx)
        metrics = Dict{String,Any}("nTracks" => n_tracks, "motionDims" => resolved)
        wcov = window_coverage(win)
        p.windowMinutes > 0 && (metrics["windowMinutes"] = p.windowMinutes;
                                metrics["windowSpanMinutes"] = span)
        isfinite(wcov.cells) && (metrics["windowCellCoverage"] = round(wcov.cells; digits = 3))
        isnan(ms) || (metrics["meanSpeed"] = round(ms; digits = 4))
        isnan(md) || (metrics["meanDisplacement"] = round(md; digits = 4))
        findings = track_measures_qc_findings(n_tracks, p.dims, resolved, det.dims,
                                              det.confidence, det.reason)
        isempty(old_scale) || push!(findings, qc_finding("warn", "tracking.approach_old_scale";
                                                         detail = Dict{String,Any}("columns" => old_scale)))

        # ── the diagnostic battery, run whether or not anyone opens the plot ──
        # This is what makes the ports routine rather than available: drift, motion kind, persistence
        # and double-tracking are assessed on every measures run and land in the same QC doc as the
        # counts. The Track-page/board "Diagnostics" plot reads the SAME roll-up, so the picture and
        # the finding cannot disagree. Advisory only — every one of these can be correct biology.
        diag = track_diagnostics_for(props_path, pixel_res)
        if diag !== nothing
            append!(findings, track_diagnostic_findings(diag))
            isfinite(diag.summary.msdSlope) && (metrics["msdSlope"] = round(diag.summary.msdSlope; digits = 3))
            metrics["motionKind"] = diag.summary.motionKind
            isfinite(diag.summary.persistenceLag) &&
                (metrics["persistenceLag"] = round(diag.summary.persistenceLag; digits = 2))
            isfinite(diag.summary.furthM) && (metrics["furthM"] = round(diag.summary.furthM; sigdigits = 4))
            isfinite(diag.summary.furthP) && (metrics["furthP"] = round(diag.summary.furthP; digits = 2))
            isfinite(diag.summary.furthSigma) && (metrics["furthSigma"] = round(diag.summary.furthSigma; digits = 3))
            isfinite(diag.summary.durationRho) && (metrics["durationRho"] = round(diag.summary.durationRho; digits = 3))
            isfinite(diag.summary.driftP) && (metrics["driftP"] = round(diag.summary.driftP; sigdigits = 3))
            diag.summary.nDuplicatePairs === nothing ||
                (metrics["nDuplicatePairs"] = diag.summary.nDuplicatePairs)
        end

        (; findings, metrics, scale = run_scale_used(img))
    catch e
        on_log("[QC] could not compute track-measures QC: $e")
        nothing
    end
    (; nTracks = n_tracks, dims = resolved, auto = det, qc)
end
