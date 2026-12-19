# Ported from celltrackR (Wortel et al. 2021, ImmunoInformatics 1–2:100003,
# doi:10.1016/j.immuno.2021.100003; https://github.com/ingewortel/celltrackR), which is GPL-2 only.
# This directory holds ONLY code derived from celltrackR, and is being replaced by a clean-room
# rewrite (docs/todo/MOTILITY_REWRITE_PLAN.md). Do not add to it; do not read it if you are
# implementing the rewrite.
#
# ── Cell-pair angle/distance analysis (celltrackR) ───────────────────────────────
#
# Port of celltrackR's `analyzeCellPairs` (Wortel et al. 2021, ImmunoInformatics,
# doi:10.1016/j.immuno.2021.100003; the analysis itself is Beltman, Marée & de Boer 2009,
# PMID 19834485). Verified against celltrackR 1.2.2's own QC vignette (`doc/QC.Rmd` §2.3, §3.1),
# which is where the two uses and their thresholds come from.
#
# For every PAIR of tracks: the angle between their displacement vectors, and the closest they ever
# come while both exist. One computation, two questions the same numbers answer:
#
#   • **Double tracking** (§3.1) — a pair with a small angle AND a small distance is one cell
#     segmented twice. This is a correction signature `find_track_issues` could not see any other
#     way: both tracks look individually healthy, and only their RELATIONSHIP is wrong.
#   • **Global drift** (§2.3) — across all pairs the mean angle should sit near 90° at every
#     distance. Consistently below it, even for cells far apart, means the whole field is moving
#     together: a stage/tissue drift artefact, not migration. That is a whole-image verdict rather
#     than a per-track fix, so it is reported, never "corrected" here — the fix is
#     `cleanupImages.driftCorrect` upstream.
#
# `distance` is NaN for a pair that never coexists (celltrackR returns NA), and such a pair can never
# be double tracking — you cannot be two places at once if you were never anywhere at the same time.

"""Angle in DEGREES between two vectors; `NaN` if either has no length (a track that never moved)."""
function _vec_angle_deg(u::Vector{Float64}, v::Vector{Float64})::Float64
    nu, nv = sqrt(sum(u .^ 2)), sqrt(sum(v .^ 2))
    (nu == 0 || nv == 0) && return NaN
    rad2deg(acos(clamp(sum(u .* v) / (nu * nv), -1.0, 1.0)))
end

"""
    analyze_cell_pairs(df, spatial) -> DataFrame

`(track1, track2, angle, distance, n_shared)` for every pair of tracks, per celltrackR
`analyzeCellPairs`:

  • `angle`    — degrees between the two tracks' **displacement vectors** (first → last position)
  • `distance` — the **minimum** separation at any timepoint BOTH tracks exist (µm); `NaN` when they
                 never overlap in time, exactly as celltrackR yields `NA`
  • `n_shared` — how many timepoints they share, so a `distance` from a single frame can be told
                 apart from one backed by a whole track

Centroids must already be in µm (`scale_centroids!`). O(tracks²) in the worst case, which is why
`find_track_issues` only runs it when asked.
"""
function analyze_cell_pairs(df::DataFrame, spatial::Vector{String})::DataFrame
    paths = _track_paths(df, spatial)
    ids   = sort!(collect(keys(paths)))
    t1, t2, ang, dst, nsh = Int[], Int[], Float64[], Float64[], Int[]

    # positions keyed by timepoint, per track — so the shared-time scan is a dict lookup
    at_t = Dict(tid => Dict(round(Int, t) => c for (t, c) in p) for (tid, p) in paths)

    for i in 1:length(ids), j in (i + 1):length(ids)
        a, b = ids[i], ids[j]
        pa, pb = paths[a], paths[b]
        disp_a = last(pa)[2] .- first(pa)[2]
        disp_b = last(pb)[2] .- first(pb)[2]

        shared = intersect(keys(at_t[a]), keys(at_t[b]))
        dmin = isempty(shared) ? NaN :
               minimum(_dist(at_t[a][t], at_t[b][t]) for t in shared)

        push!(t1, a); push!(t2, b)
        push!(ang, _vec_angle_deg(disp_a, disp_b))
        push!(dst, dmin); push!(nsh, length(shared))
    end
    DataFrame(track1 = t1, track2 = t2, angle = ang, distance = dst, n_shared = nsh)
end

"""
    find_duplicate_tracks(df, spatial; angle_deg, dist_um, min_shared) -> Vector{TrackIssue}

Pairs of tracks that look like ONE cell segmented twice — small angle between their directions and
never far apart (celltrackR QC.Rmd §3.1). The suggested op removes the SECOND (higher-id) track,
which is the same choice the vignette makes when it drops the duplicate it planted.

Separate from `find_track_issues` because it is O(tracks²) while the rest is linear, and because it
answers a different question — the other signatures look at a track on its own, this one only ever
sees a relationship. Call it when the user asks for a deeper scan.
"""
function find_duplicate_tracks(df::DataFrame, spatial::Vector{String};
                               angle_deg::Real  = TRACK_DUP_ANGLE_DEG,
                               dist_um::Real    = TRACK_DUP_DIST_UM,
                               min_shared::Integer = TRACK_DUP_MIN_SHARED,
                               pairs::Union{Nothing,DataFrame} = nothing)::Vector{TrackIssue}
    isempty(spatial) && return TrackIssue[]
    # `pairs` lets a caller that already ran the O(n²) scan pass it in (see `track_diagnostics`);
    # nothing changes for a caller that doesn't
    pairs = pairs === nothing ? analyze_cell_pairs(df, spatial) : pairs
    paths = _track_paths(df, spatial)
    out = TrackIssue[]
    for r in eachrow(pairs)
        (isnan(r.angle) || isnan(r.distance)) && continue
        (r.angle <= angle_deg && r.distance <= dist_um && r.n_shared >= min_shared) || continue
        keep, drop = minmax(r.track1, r.track2)
        p = paths[drop]
        push!(out, TrackIssue("duplicate",
            Dict{String,Any}("op" => "track.remove", "trackIds" => [drop]),
            [keep, drop], first(p)[1], first(p)[2],
            # closer and more parallel = more certainly the same cell
            (dist_um - r.distance) / dist_um + (angle_deg - r.angle) / angle_deg,
            "moves with track $keep — $(round(r.angle; digits = 1))° apart, " *
            "≤$(round(r.distance; digits = 1)) µm for $(r.n_shared) frames",
            "Likely one cell tracked twice. Check them, then remove track $drop."))
    end
    sort!(out; by = i -> -i.severity)
    out
end

"""
    track_pair_drift(pairs; far_quantile) -> NamedTuple

Whole-image drift verdict from `analyze_cell_pairs` output (celltrackR QC.Rmd §2.3). With no global
directionality the angle between two cells' paths averages ~90° however far apart they are; a mean
well below 90° for the FAR pairs means the whole field is moving together.

Returns `(mean_angle_far, n_far, drifting)`. Only the far pairs are judged: nearby cells can move
alike for real biological reasons (a swarm, a follicle), so they cannot separate drift from
coordination — which is precisely why the vignette reads the plot at large distances.

Advisory only. The fix is `cleanupImages.driftCorrect` on the image, not a track edit, so this never
produces a `TrackIssue`.
"""
function track_pair_drift(pairs::DataFrame; far_quantile::Real = 0.75,
                          angle_thresh::Real = 80.0)
    ok = [(a, d) for (a, d) in zip(pairs.angle, pairs.distance) if !isnan(a) && !isnan(d)]
    isempty(ok) && return (mean_angle_far = NaN, n_far = 0, drifting = false)
    dists = [d for (_, d) in ok]
    cut = quantile(dists, clamp(Float64(far_quantile), 0.0, 1.0))
    far = [a for (a, d) in ok if d >= cut]
    isempty(far) && return (mean_angle_far = NaN, n_far = 0, drifting = false)
    m = mean(far)
    (mean_angle_far = m, n_far = length(far), drifting = m < angle_thresh)
end
