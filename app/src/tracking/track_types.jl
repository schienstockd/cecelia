# track_types.jl — the `Track` struct and its axis order: one track's times and coordinates, which
# the per-track measures, the tracklet windows and the measures task all read.

"""
    is_track_id(t) -> Bool

Whether a cell's `track_id` names a track: a finite number above 0. Untracked cells read `NaN` in the
cell table (docs/TRACKING.md → lineage columns) and `-1` on the overlays route; btrack numbers tracks
from 1. Every read that asks "is this cell tracked" goes through this.
"""
is_track_id(t)::Bool = t isa Real && isfinite(t) && t > 0

# ── Track data structure ───────────────────────────────────────────────────────

struct Track
    id::Int
    t::Vector{Float64}       # physical time (frame_index × time_step)
    coords::Matrix{Float64}  # n_steps × n_dims; physical space (px × pixel_res); columns = TRACK_AXES
    frame_interval::Float64  # time between frames, in t's unit; NaN = unknown (no step is a gap)
end

# Without a frame interval no step can be told to bridge a missing frame: every step counts as one
# frame (docs/TRACKING.md → *Track measure definitions*, Notation).
Track(id::Integer, t::AbstractVector, coords::AbstractMatrix) = Track(Int(id), t, coords, NaN)

# The axis order of `Track.coords` columns (present axes only: a 2D track has x, y). The loader reads
# the centroids in THIS order and every consumer that needs a particular axis looks it up here
# (`_track_axis_cols`) rather than assuming a position.
const TRACK_AXES = (:x, :y, :z)

# Column indices of `axes` in a track with `n_dims` columns (absent axes are skipped).
_track_axis_cols(n_dims::Integer, axes...)::Vector{Int} =
    [i for (i, a) in enumerate(TRACK_AXES[1:n_dims]) if a in axes]

n_steps(tr::Track) = size(tr.coords, 1)
