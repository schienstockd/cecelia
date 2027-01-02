# ── Two cells in one outline ──────────────────────────────────────────────────────────────────────
#
# A tracked cell that is suddenly much bigger than it usually is, as a neighbour disappears: the segmentation put
# both in one outline. `find_track_issues` flags it. Numbers, and why a cut cell can't be found this way:
# docs/validation/runs/2027-01-02-two-cells-in-one.md.

const TRACK_MERGED_SIZE   = 2.5    # × the cell's usual size
const TRACK_MERGED_WINDOW = 4      # frames before and after that say what is usual
const TRACK_MERGED_SIDE   = 2      # cells needed on each side of it in those frames
const TRACK_MERGED_MATCH  = 0.3    # the neighbour's size fits what was gained, within this share of the outline
const TRACK_MERGED_REACH  = 2.0    # × the cell's usual diameter, to the neighbour
const TRACK_MERGED_STAYS  = 0.5    # a cell within this × the neighbour's diameter of its place, and this × its size: still there

"""
    _merged_cells(df, spatial, size_factor; whole) -> Vector{@NamedTuple{track::Int, row::Int, t::Int, ratio::Float64}}

The tracked cells whose outline holds a neighbour too: at least `size_factor` × (0 = off) the median volume of the same
track in the frames around, where a cell of about the gained volume is close by in the frame before or after the ones it is that
big in, and gone in this one. `row` is the cell's in `df`, in µm and with `volume` (none without it). `whole`: see `_twice_tracked`; a
population's cells don't say whether an untracked neighbour is still there, so those don't count then.
"""
function _merged_cells(df::DataFrame, spatial::Vector{String}, size_factor::Real = TRACK_MERGED_SIZE;
                       whole::AbstractDict = Dict{Int,Vector{Int}}())
    out = @NamedTuple{track::Int, row::Int, t::Int, ratio::Float64}[]
    ("volume" in names(df) && size_factor > 0) || return out
    tids   = _track_or_zero.(df[!, :track_id])
    ts     = Int[Int(round(Float64(t))) for t in df[!, :centroid_t]]
    volume = Float64.(coalesce.(df[!, :volume], NaN))
    coords = [Float64.(df[!, Symbol(c)]) for c in spatial]
    apart(r, s) = sqrt(sum((c[r] - c[s])^2 for c in coords))
    by_t = Dict{Int,Vector{Int}}()
    foreach(r -> isfinite(volume[r]) && push!(get!(by_t, ts[r], Int[]), r), eachindex(ts))
    frames = Dict(id => Set(get(whole, id, ts[rs])) for (id, rs) in _rows_in_time(df))
    # the neighbour `q`, seen beside the frames the cell is big in, is not there in the frame of `r`
    function gone(q, r)
        tids[q] == 0 || !(ts[r] in frames[tids[q]]) || return false
        isempty(whole) || return tids[q] != 0
        reach = TRACK_MERGED_STAYS * _cell_diameter(volume[q], length(spatial))
        # nor its cell under another track, or none; a track that has a cell beside `q` too is another cell's
        !any(s -> s != r && apart(s, q) <= reach && volume[s] >= TRACK_MERGED_STAYS * volume[q] &&
                  (tids[s] == 0 || !(ts[q] in frames[tids[s]])), by_t[ts[r]])
    end
    for (id, all_rows) in _rows_in_time(df)
        rs    = filter(r -> isfinite(volume[r]), all_rows)
        usual = fill(NaN, length(rs))                               # NaN: not big, or too little to say
        for (i, r) in enumerate(rs)
            near = [j for j in max(1, i - TRACK_MERGED_WINDOW):min(length(rs), i + TRACK_MERGED_WINDOW)
                    if j != i && abs(ts[rs[j]] - ts[r]) <= TRACK_MERGED_WINDOW]
            (count(<(i), near) >= TRACK_MERGED_SIDE && count(>(i), near) >= TRACK_MERGED_SIDE) || continue
            m = median(volume[rs[j]] for j in near)
            m > 0 && volume[r] >= size_factor * m && (usual[i] = m)
        end
        big(i) = checkbounds(Bool, usual, i) && !isnan(usual[i])
        for i in eachindex(rs)
            big(i) || continue
            r     = rs[i]
            reach = TRACK_MERGED_REACH * _cell_diameter(usual[i], length(spatial))
            swallowed(q, e) = tids[q] != id && apart(q, rs[e]) <= reach &&
                abs(volume[r] - usual[i] - volume[q]) < TRACK_MERGED_MATCH * volume[r] && gone(q, r)
            # the frame before, and while the cell is as big there, the one before that; then the same after
            found = any((-1, 1)) do step
                e = i
                while true
                    any(q -> swallowed(q, e), get(by_t, ts[rs[e]] + step, Int[])) && return true
                    big(e + step) && ts[rs[e + step]] == ts[rs[e]] + step || return false
                    e += step
                end
            end
            found && push!(out, (; track = id, row = r, t = ts[r], ratio = volume[r] / usual[i]))
        end
    end
    sort!(out; by = x -> (x.track, x.t))
end
