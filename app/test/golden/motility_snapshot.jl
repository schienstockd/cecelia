# Motility snapshot — the inputs and expected outputs behind the "motility snapshot" testsets
# (`app/test/suite/motility_snapshot.jl`). See docs/todo/MOTILITY_REWRITE_PLAN.md, Decision 2 and P1.2.
#
# Two planted track tables, built here from a fixed linear congruential generator (not Julia's RNG,
# whose stream may change between Julia versions), and every motility output Cecelia computes from
# them, through the public functions only:
#   • `lanes2d` — 2D, contiguous, mostly straight: the shape of the synthetic pipeline movie.
#   • `walks3d` — 3D, with missing frames, stationary steps, persistent and random walks, tracks close
#     to the bottom of the volume, and two planted near-duplicate pairs.
#
# The JSON is the equality target: the inputs are read back from it, so the expected values never
# depend on regenerating the inputs. Regenerate (only when a change to the outputs is intended, and say
# so in the PR) from app/:
#   julia --project -e 'using Cecelia; include("test/golden/motility_snapshot.jl"); write_motility_snapshot()'
# The task snapshot (`motility_task_snapshot.json`, the task run end to end on the committed KDIeEm
# fixture) is written by `write_motility_task_snapshot(fixture_for(:cells, :tracked, :real))`, with
# test/fixture_registry.jl included.

using DataFrames: DataFrame
using JSON3

const MOTILITY_SNAPSHOT_PATH = joinpath(@__DIR__, "motility_snapshot.json")

# ── inputs ───────────────────────────────────────────────────────────────────

mutable struct _Lcg; s::UInt64; end
_next!(g::_Lcg) = (g.s = g.s * 0x5851f42d4c957f2d + 0x14057b7ef767814f; g.s)
_unif!(g::_Lcg) = Float64(_next!(g) >> 11) / Float64(UInt64(1) << 53)          # [0, 1)
_norm!(g::_Lcg) = sqrt(-2 * log(1 - _unif!(g))) * cospi(2 * _unif!(g))          # Box–Muller
_r1(x) = round(x; digits = 1)   # one decimal, so the JSON holds the inputs exactly

"""Rows `(track_id, t, x, y[, z])` of the 2D lane table."""
function _lanes2d_rows()
    g = _Lcg(0x2d2d)
    rows = Vector{Vector{Float64}}()
    for tid in 1:12
        x, y = 5.0 * tid, 3.0 * _unif!(g)
        dx, dy = 1.5 + _unif!(g), 0.2 * _norm!(g)
        for t in 0:9
            push!(rows, [tid, t, _r1(x), _r1(y)])
            x += dx + 0.3 * _norm!(g); y += dy + 0.3 * _norm!(g)
        end
    end
    rows
end

"""Rows `(track_id, t, x, y, z)` of the 3D walk table."""
function _walks3d_rows()
    g = _Lcg(0x3d3d)
    rows = Vector{Vector{Float64}}()
    for tid in 1:24
        n = 8 + Int(floor(14 * _unif!(g)))
        t0 = Int(floor(6 * _unif!(g)))
        x, y = 40 * _unif!(g), 40 * _unif!(g)
        z = tid <= 6 ? 0.5 + 2 * _unif!(g) : 3 + 20 * _unif!(g)   # the first six hug the bottom
        persistent = isodd(tid)
        hx, hy, hz = _norm!(g), _norm!(g), 0.3 * _norm!(g)
        for k in 0:(n - 1)
            t = t0 + k
            # missing frames: every fourth track drops frame 3 and frame 7 of its life
            (tid % 4 == 0 && k in (3, 7)) && continue
            push!(rows, [tid, t, _r1(x), _r1(y), _r1(z)])
            # stationary steps: every fifth track pauses at life steps 2 and 5
            (tid % 5 == 0 && k in (2, 5)) && continue
            if persistent
                x += 1.2 * hx + 0.4 * _norm!(g); y += 1.2 * hy + 0.4 * _norm!(g)
                z += hz + 0.2 * _norm!(g)
            else
                x += 1.5 * _norm!(g); y += 1.5 * _norm!(g); z += 0.6 * _norm!(g)
            end
            z = max(z, 0.0)
        end
    end
    # planted duplicates: tracks 101 and 102 shadow tracks 1 and 3 at a small offset
    for (dup, src, off) in ((101, 1, 0.6), (102, 3, 0.9))
        for r in filter(r -> r[1] == src, rows) |> copy
            push!(rows, [dup, r[2], _r1(r[3] + off), _r1(r[4] - off / 2), r[5]])
        end
    end
    rows
end

# ── outputs ──────────────────────────────────────────────────────────────────

_num(v::Real) = isnan(v) ? nothing : Float64(v)
_nums(v) = Any[_num(x) for x in v]

"""Cell table in the shape the diagnostics read: `label`, `track_id`, `centroid_t` and µm centroids."""
function _snapshot_frame(rows, spatial)
    df = DataFrame(label = collect(1:length(rows)), track_id = [r[1] for r in rows],
                   centroid_t = [r[2] for r in rows])
    for (j, c) in enumerate(spatial)
        df[!, "centroid_$c"] = [r[2 + j] for r in rows]
    end
    df
end

"""`Track`s (sorted by time) plus their cell labels, as the measures task builds them."""
function _snapshot_tracks(df, spatial)
    out = Tuple{Cecelia.Track,Vector{Int}}[]
    for tid in sort(unique(df.track_id))
        sub = df[df.track_id .== tid, :]
        o = sortperm(sub.centroid_t)
        coords = hcat((Float64.(sub[o, "centroid_$c"]) for c in spatial)...)
        # `centroid_t` is in frames here, so the frame interval is 1: a missing frame is a gap
        push!(out, (Cecelia.Track(Int(tid), Float64.(sub.centroid_t[o]), coords, 1.0), Int.(sub.label[o])))
    end
    out
end

"""Every motility output, as JSON-ready values (NaN → nothing)."""
function motility_snapshot_outputs(rows, dims::Int)
    spatial = dims == 3 ? ["x", "y", "z"] : ["x", "y"]
    df = _snapshot_frame(rows, spatial)
    tws = _snapshot_tracks(df, spatial)
    cols = ["centroid_$c" for c in spatial]

    tracks = Dict{String,Any}()
    for (tr, _) in tws
        tracks[string(tr.id)] = Dict{String,Any}(
            "length" => _num(Cecelia.track_length(tr)),
            "duration" => _num(Cecelia.track_duration(tr)),
            "speed" => _num(Cecelia.track_speed(tr)),
            "displacement" => _num(Cecelia.track_displacement(tr)),
            "maxDisplacement" => _num(Cecelia.max_displacement(tr)),
            "straightness" => _num(Cecelia.track_straightness(tr)),
            "displacementRatio" => _num(Cecelia.track_displacement_ratio(tr)),
            "outreachRatio" => _num(Cecelia.track_outreach_ratio(tr)),
            "asphericity" => _num(Cecelia.track_asphericity(tr)),
            "overallAngle" => _num(Cecelia.track_overall_angle(tr)),
            "meanTurningAngle" => _num(Cecelia.track_mean_turning_angle(tr)),
            "stepSpeeds" => _nums(Cecelia.step_speeds(tr)),
            "stepTurningAngles" => _nums(Cecelia.step_turning_angles(tr)))
    end

    win = Cecelia.track_window_measures(tws, 3.0, 1.0)
    windows = Dict{String,Any}("cells" => Dict(k => _nums(v) for (k, v) in win.cells),
                               "tracks" => Dict(k => _nums(v) for (k, v) in win.tracks))

    msd = Cecelia.track_msd(df, cols; max_lag = 8)
    acor = Cecelia.track_autocorrelation(df, cols; max_lag = 8)
    prof = Cecelia.plane_angle_profile(df, cols)
    drift(sp) = let d = Cecelia.drift_test(df, cols[1:2]; step_spacing = sp)
        Dict{String,Any}("p" => _num(d.p), "statistic" => _num(d.statistic), "n" => d.n,
                         "meanStep" => _nums(d.mean_step))
    end
    pairs = Cecelia.analyze_cell_pairs(df, cols)
    dups = Cecelia.find_duplicate_tracks(df, cols; pairs = pairs)
    pdr = Cecelia.track_pair_drift(pairs)
    # the roll-up that reads all of the above, as the QC findings and the plot see it
    diag = Cecelia.track_diagnostics(df, cols)
    summary = Dict{String,Any}(string(k) => (v isa Real && !(v isa Bool) ? _num(v) :
                                             v isa AbstractVector ? _nums(v) : string(v))
                               for (k, v) in Base.pairs(diag.summary))
    findings = sort!([string(f["level"], " ", f["code"]) for f in
                      Cecelia.track_diagnostic_findings(diag)])

    Dict{String,Any}(
        "tracks" => tracks,
        "windows" => windows,
        "msd" => Dict("lag" => _nums(msd.lag), "msd" => _nums(msd.msd), "sem" => _nums(msd.sem),
                      "n" => collect(msd.n)),
        "acor" => Dict("lag" => _nums(acor.lag), "acor" => _nums(acor.acor),
                       "sem" => _nums(acor.sem), "n" => collect(acor.n)),
        "plane" => Dict("distance" => _nums(prof.distance), "angle" => _nums(prof.angle)),
        "drift" => Dict("spacing0" => drift(0), "spacing2" => drift(2), "default" => drift(Cecelia.DRIFT_STEP_SPACING)),
        "pairs" => Dict("track1" => collect(pairs.track1), "track2" => collect(pairs.track2),
                        "angle" => _nums(pairs.angle), "distance" => _nums(pairs.distance),
                        "nShared" => collect(pairs.n_shared)),
        "duplicates" => [Dict("tracks" => collect(i.track_ids), "severity" => _num(i.severity)) for i in dups],
        "pairDrift" => Dict("meanAngleFar" => _num(pdr.mean_angle_far), "nFar" => pdr.n_far,
                            "drifting" => pdr.drifting),
        "summary" => summary,
        "findings" => findings)
end

# ── the task, end to end, on a real tracked movie ─────────────────────────────

const MOTILITY_TASK_SNAPSHOT_PATH = joinpath(@__DIR__, "motility_task_snapshot.json")

# Two runs of `tracking.track_measures`: full 3D, and collapsed to 2D with a trailing window, so the
# loader, the 2D collapse, the per-cell assignment and the per-track aggregates are all pinned.
const MOTILITY_TASK_RUNS = ("3d" => Dict{String,Any}("dims" => "3D", "windowMinutes" => 0.0),
                            "2d_window3" => Dict{String,Any}("dims" => "2D", "windowMinutes" => 3.0))

"""Every `live.*` output of `tracking.track_measures` on the cell table in `lp_dir` (a `labelProps`
directory), run on a temp copy. Cells without a track are left out."""
function motility_task_outputs(lp_dir::AbstractString, vn::AbstractString)
    out = Dict{String,Any}()
    for (name, params) in MOTILITY_TASK_RUNS
        td = mktempdir(); mkpath(joinpath(td, "labelProps"))
        cp(joinpath(lp_dir, "$vn.h5ad"), joinpath(td, "labelProps", "$vn.h5ad"))
        img = Cecelia.CciaImage(uid = "snapshot", dir = td)
        img.label_props[vn] = "$vn.h5ad"; img.label_props["_active"] = vn
        res = Cecelia._run_task(Cecelia.TrackMeasures(), img,
                                merge(Dict{String,Any}("valueName" => vn, "forceRecompute" => true), params))
        res === nothing && error("track_measures failed on the snapshot fixture ($name)")

        trk = Cecelia.img_track_props_path(img, vn)
        tcols = sort!(filter(c -> startswith(c, "live."), Cecelia.col_names(Cecelia.label_props(trk))))
        tdf = Cecelia.label_props(trk) |> Cecelia.select_cols(tcols) |> Cecelia.as_df
        tdf = tdf[sortperm(tdf.label), :]     # the table's row order is not part of the definition
        cell = Cecelia.img_label_props_path(img, vn)
        ccols = sort!(filter(c -> startswith(c, "live.cell."),
                             Cecelia.col_names(Cecelia.label_props(cell); data_type = :obs)))
        cdf = Cecelia.label_props(cell) |> Cecelia.select_cols(vcat(["track_id"], ccols)) |> Cecelia.as_df
        cdf = cdf[[!ismissing(v) && isfinite(Float64(v)) for v in cdf.track_id], :]
        o = sortperm(cdf.label)
        out[name] = Dict{String,Any}(
            "tracks" => Dict{String,Any}("label" => Int.(tdf.label),
                                         (c => _nums(Float64.(tdf[!, c])) for c in tcols)...),
            "cells" => Dict{String,Any}("label" => Int.(cdf.label[o]),
                                        (c => _nums(Float64.(cdf[o, c])) for c in ccols)...))
        rm(td; recursive = true, force = true)
    end
    out
end

"""Write the task snapshot from the CURRENT implementation, on the fixture `fixture_for` returns."""
function write_motility_task_snapshot(fx, path::AbstractString = MOTILITY_TASK_SNAPSHOT_PATH)
    out = Dict{String,Any}("fixture" => fx.uid, "valueName" => fx.value_name,
                           "runs" => motility_task_outputs(joinpath(fx.dir, "labelProps"), fx.value_name))
    Cecelia.write_atomic(io -> JSON3.write(io, out), path)
    path
end

motility_snapshot_inputs() = Dict("lanes2d" => (rows = _lanes2d_rows(), dims = 2),
                                  "walks3d" => (rows = _walks3d_rows(), dims = 3))

"""Write the snapshot JSON from the CURRENT implementation. See the header for when."""
function write_motility_snapshot(path::AbstractString = MOTILITY_SNAPSHOT_PATH)
    out = Dict{String,Any}()
    for (name, inp) in motility_snapshot_inputs()
        out[name] = Dict{String,Any}("dims" => inp.dims, "rows" => inp.rows,
                                     "outputs" => motility_snapshot_outputs(inp.rows, inp.dims))
    end
    Cecelia.write_atomic(io -> JSON3.write(io, out), path)
    path
end
