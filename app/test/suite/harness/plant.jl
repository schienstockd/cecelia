# ── Downstream harness: planted tracks ───────────────────────────────────────────────────────────────
#
# Track tables whose answer is TRUE BY CONSTRUCTION, the method of `pipeline_golden.jl` carried past
# labels (docs/todo/SYNTHETIC_AUDIT_VERDICT.md section 11). Every generator returns positions in µm,
# frame by frame, plus the value the pipeline must report for it — never a value read back from the code.
#
# The motion kinds follow `scripts/agent_eval/synth/dynamics.py` (persistent walk, park, confined), ported
# rather than called: app tests do not reach into the agent-eval scripts, and each is a few lines.
# Planted so the truth is exact rather than statistical:
# - a persistent walker takes steps of EXACTLY `speed * dt`, so its track speed (length / duration,
#   celltrackR) is `speed` with no sampling error, whatever the headings do;
# - every track has a point-mirrored twin (`with_twins`), so the mean step of the whole field is exactly
#   zero — a field with no drift is planted, not hoped for — and an added drift is exactly the drift.

using Random: AbstractRNG, Xoshiro, randperm
using Statistics: mean

"""One planted track: `xy` is an (n_frames × 2) matrix in µm (x, y); `kind` and `truth` say what it is."""
struct PlantedTrack
    kind::Symbol                     # :walk | :park | :confined
    xy::Matrix{Float64}
    truth::NamedTuple
end

# Constant step length, heading turned by a Gaussian each frame: persistence is `turn_sd` (radians).
function persistent_walk(rng::AbstractRNG, start, n_frames::Int; speed::Real, dt_min::Real,
                         turn_sd::Real = 0.4)
    step = speed * dt_min
    xy = zeros(n_frames, 2); xy[1, :] .= start
    θ = 2π * rand(rng)
    for t in 2:n_frames
        θ += turn_sd * randn(rng)
        xy[t, :] .= xy[t - 1, :] .+ step .* (cos(θ), sin(θ))
    end
    PlantedTrack(:walk, xy, (; speed = Float64(speed)))
end

# Arrested: Gaussian jitter of `jitter_um` around a fixed point. Its measured speed is small but not
# zero (jitter is motion to a track measure); the planted claim is only that it stays under `speed_cap`.
function park(rng::AbstractRNG, start, n_frames::Int; jitter_um::Real = 0.3)
    xy = repeat(collect(Float64.(start))', n_frames) .+ jitter_um .* randn(rng, n_frames, 2)
    PlantedTrack(:park, xy, (; jitter_um = Float64(jitter_um)))
end

# A walk reflected back into a disc of `radius_um`: it can never be displaced more than the diameter.
function confined(rng::AbstractRNG, start, n_frames::Int; radius_um::Real, step_um::Real)
    c = collect(Float64.(start))
    xy = zeros(n_frames, 2); xy[1, :] .= c
    for t in 2:n_frames
        p = xy[t - 1, :] .+ step_um .* randn(rng, 2)
        d = hypot((p .- c)...)
        d > radius_um && (p = c .+ (p .- c) .* ((2radius_um - d) / d))   # reflect off the wall
        xy[t, :] .= p
    end
    PlantedTrack(:confined, xy, (; radius_um = Float64(radius_um)))
end

"""Each track plus its point-mirror about its own start, placed at `offset`: the field's steps sum to zero."""
with_twins(tracks::Vector{PlantedTrack}, offset) =
    vcat(tracks, [PlantedTrack(tr.kind,
                               (tr.xy[1:1, :] .+ collect(Float64.(offset))') .- (tr.xy .- tr.xy[1:1, :]),
                               tr.truth) for tr in tracks])

"""
    plant_field(seed; n_frames, dt_min, n_walk, n_park, n_confined, centre) -> Vector{PlantedTrack}

A mixed field: walkers at speeds drawn from 6–14 µm/min, arrested cells, confined cells, each with its
mirrored twin, all starting within 100 µm of `centre` so no position goes negative over the movie.
"""
function plant_field(seed::Integer; n_frames::Int = 40, dt_min::Real = 0.5, n_walk::Int = 17,
                     n_park::Int = 3, n_confined::Int = 0, centre = (500.0, 500.0))
    rng = Xoshiro(seed)
    near() = centre .+ 100 .* (2 .* rand(rng, 2) .- 1)
    base = vcat([persistent_walk(rng, near(), n_frames; speed = 6 + 8rand(rng), dt_min) for _ in 1:n_walk],
                [park(rng, near(), n_frames) for _ in 1:n_park],
                [confined(rng, near(), n_frames; radius_um = 8.0, step_um = 2.0) for _ in 1:n_confined])
    with_twins(base, (25.0, -25.0))
end

"""Every track moved by `drift_um_per_frame` (x, y) per frame: the drift-only confound."""
add_drift(tracks::Vector{PlantedTrack}, drift) =
    [PlantedTrack(tr.kind, tr.xy .+ (0:size(tr.xy, 1) - 1) .* collect(Float64.(drift))', tr.truth)
     for tr in tracks]

"""Every track rotated by `θ` about `pivot` and then shifted by `shift` (µm): rigid, so no measure changes."""
function rigid_move(tracks::Vector{PlantedTrack}, θ::Real; pivot = (500.0, 500.0), shift = (0.0, 0.0))
    R = [cos(θ) -sin(θ); sin(θ) cos(θ)]
    p, s = collect(Float64.(pivot))', collect(Float64.(shift))'
    [PlantedTrack(tr.kind, ((tr.xy .- p) * R') .+ p .+ s, tr.truth) for tr in tracks]
end

"""
    tracks_csv(path, tracks; order) -> path

The tracks as a TrackMate "spots in tracks" CSV (`TRACK_ID`, `FRAME` 0-based, `POSITION_X/Y` in µm), the
`trackmate` template of the `ccia-importTracks` plugin. Track ids are the 1-based index into `tracks`.
`order` permutes the ROWS (the row-shuffle invariance); the content is the same. A frame at NaN is one
the cell was not detected in, and gets no row.
"""
function tracks_csv(path::AbstractString, tracks::Vector{PlantedTrack}; order = nothing)
    rows = [(i, t - 1, tr.xy[t, 1], tr.xy[t, 2]) for (i, tr) in enumerate(tracks) for t in axes(tr.xy, 1) if isfinite(tr.xy[t, 1])]
    isnothing(order) || (rows = rows[order(length(rows))])
    open(path, "w") do io
        println(io, "TRACK_ID,FRAME,POSITION_X,POSITION_Y")
        for r in rows
            println(io, join(r, ","))
        end
    end
    path
end

# ── Behaviour: tracks whose state at every frame is planted ──────────────────────────────────────────
# The state of frame t is the state of the step INTO frame t (per-cell speed at t is that step), so frame
# 1 has none. Fast = persistent walk at `fast` µm/min; slow = a near-arrested random walk at `slow` µm/min
# with uniform headings. The two are far apart in both speed and turning angle, the measures `hmm_states`
# models by default, so a 2-state fit has one right answer up to the naming of the states.

"""
    switching_walk(rng, start, n_frames; dt_min, switch_at, fast, slow, first) -> PlantedTrack

Alternates fast and slow, starting with `first`, flipping at each frame in `switch_at` (the first frame of
the new state). `truth.state[t]` is `:fast`/`:slow` for t ≥ 2 and `:none` at t = 1.
"""
function switching_walk(rng::AbstractRNG, start, n_frames::Int; dt_min::Real, switch_at,
                        fast::Real = 12.0, slow::Real = 1.0, first::Symbol = :slow)
    state = fill(:none, n_frames)
    cur = first
    for t in 2:n_frames
        t in switch_at && (cur = cur == :fast ? :slow : :fast)
        state[t] = cur
    end
    xy = zeros(n_frames, 2); xy[1, :] .= start
    θ = 2π * rand(rng)
    for t in 2:n_frames
        if state[t] == :fast
            θ += 0.15 * randn(rng); step = fast * dt_min
        else
            θ = 2π * rand(rng);     step = slow * dt_min
        end
        xy[t, :] .= xy[t - 1, :] .+ step .* (cos(θ), sin(θ))
    end
    PlantedTrack(:switch, xy, (; state, switch_at = collect(switch_at)))
end

"""
    plant_switching(seed; n_tracks, n_frames, dt_min, centre) -> Vector{PlantedTrack}

Switching tracks, each with 1–3 flips at random frames at least 6 apart, half starting fast, plus twins.
"""
function plant_switching(seed::Integer; n_tracks::Int = 12, n_frames::Int = 40, dt_min::Real = 0.5,
                         centre = (500.0, 500.0))
    rng = Xoshiro(seed)
    base = map(1:n_tracks) do k
        sw = Int[]
        for _ in 1:(1 + k % 3)
            lo = isempty(sw) ? 6 : last(sw) + 6
            lo > n_frames - 6 && break
            push!(sw, rand(rng, lo:min(lo + 10, n_frames - 6)))
        end
        switching_walk(rng, centre .+ 60 .* (2 .* rand(rng, 2) .- 1), n_frames; dt_min, switch_at = sw,
                       first = isodd(k) ? :fast : :slow)
    end
    with_twins(base, (20.0, -20.0))
end

# ── Phenotypes: cells whose type, markers and place are planted ──────────────────────────────────────
# Four types, each bright on its own block of four markers (1–4, 5–8, 9–12, 13–16) and dim on the rest;
# markers 17–20 are dim noise on every cell. Bright and dim are lognormal around 1000 and 50, so the types
# never overlap on their own markers: a gate on two of them, or a clustering on all 20, has one right
# answer. Types A and B share the left half of the field, C and D the right, so the neighbourhood of a
# cell tells its half — the planted regions.

const PLANTED_TYPES  = (:A, :B, :C, :D)
const PLANTED_SIG    = Dict(:A => 1:4, :B => 5:8, :C => 9:12, :D => 13:16)
const PLANTED_N_MARK = 20
marker_name(j) = "m" * lpad(j, 2, '0')

"""
    plant_phenotypes(seed; n, field_um) -> (; xy, kind, M)

`n` cells: positions in µm (`xy`, n × 2), planted type per cell, and an n × 20 marker matrix. The first
half of the cells sit in the left half of a `field_um` square and are A or B; the rest sit in the right
half and are C or D. A 100 µm gap separates the halves.
"""
function plant_phenotypes(seed::Integer; n::Int = 400, field_um::Real = 1000.0)
    rng = Xoshiro(seed)
    half, gap = field_um / 2, 50.0
    kind = Symbol[]; xy = zeros(n, 2)
    for i in 1:n
        left = i <= n ÷ 2
        push!(kind, left ? rand(rng, (:A, :B)) : rand(rng, (:C, :D)))
        x = gap + (half - 2gap) * rand(rng)
        xy[i, :] = [left ? x : half + x, gap + (field_um - 2gap) * rand(rng)]
    end
    M = [exp(log(j in PLANTED_SIG[kind[i]] ? 1000.0 : 50.0) + 0.25 * randn(rng)) for i in 1:n, j in 1:PLANTED_N_MARK]
    (; xy, kind, M)
end

# ── Groups × replicates: mice whose condition effect is planted ──────────────────────────────────────
# Each mouse is one image of `n_cells` cells. Marker 1 carries a planted condition effect: the mouse's
# level is lognormal around 1000 (sd `mouse_sd` between mice), times `effect` in the second condition.
# Marker 2 carries NO effect, only a wider mouse-to-mouse spread (`null_sd`): the planted null, where
# a test that counts cells as replicates finds a "difference" between any two sets of mice.

"""
    plant_mice(seed; n_mice, n_cells, effect, mouse_sd, null_sd, cell_sd) -> Vector of (; cond, xy, M)

Mice `1:n_mice÷2` are `"ctrl"`, the rest `"drug"`. `M` is n_cells × 20 (markers 3–20 constant).
"""
function plant_mice(seed::Integer; n_mice::Int = 12, n_cells::Int = 60, effect::Real = 2.0,
                    mouse_sd::Real = 0.3, null_sd::Real = 0.5, cell_sd::Real = 0.25)
    rng = Xoshiro(seed)
    map(1:n_mice) do k
        cond = k <= n_mice ÷ 2 ? "ctrl" : "drug"
        lvl1 = 1000.0 * exp(mouse_sd * randn(rng)) * (cond == "drug" ? effect : 1.0)
        lvl2 = 1000.0 * exp(null_sd * randn(rng))
        M = ones(n_cells, PLANTED_N_MARK)
        M[:, 1] = lvl1 .* exp.(cell_sd .* randn(rng, n_cells))
        M[:, 2] = lvl2 .* exp.(cell_sd .* randn(rng, n_cells))
        (; cond, xy = 1000.0 .* rand(rng, n_cells, 2), M)
    end
end

# ── Structure distance over time: a structure that moves, and cells planted at a distance from it ────
# A compact structure (4 cells within 2 µm of its centre) sits at `A` for the first half of the movie
# and at `B` for the second. Around it, at EVERY frame and measured to the structure in THAT frame:
#   :near — 6 tracks 6–11 µm from the centre (≤ 13 µm from a structure cell: the first 15 µm band);
#   :mid  — 6 tracks 21–26 µm from the centre (19–28 µm: the second band);
#   :far  — 6 tracks next to where the structure is in the OTHER half (≥ 400 µm away now). A distance
#           that ignored the frame would find them beside the structure.

const PLANTED_STRUCTURE_KINDS = (:structure, :near, :mid, :far)

"""
    plant_structure(seed; n_frames, A, B) -> Vector{PlantedTrack}

Structure cells first (kind `:structure`), then 6 each of `:near`, `:mid`, `:far`.
"""
function plant_structure(seed::Integer; n_frames::Int = 20, A = (250.0, 500.0), B = (750.0, 500.0))
    rng = Xoshiro(seed)
    centre(t) = collect(t <= n_frames ÷ 2 ? A : B)
    other(t)  = collect(t <= n_frames ÷ 2 ? B : A)
    offs = ([2.0, 0.0], [-2.0, 0.0], [0.0, 2.0], [0.0, -2.0])
    tracks = [PlantedTrack(:structure, permutedims(reduce(hcat, [centre(t) .+ o for t in 1:n_frames])), (;))
              for o in offs]
    around(c, rlo, rhi) = (θ = 2π * rand(rng); c .+ (rlo + (rhi - rlo) * rand(rng)) .* [cos(θ), sin(θ)])
    for (kind, at, rlo, rhi) in ((:near, centre, 6.0, 11.0), (:mid, centre, 21.0, 26.0), (:far, other, 6.0, 11.0))
        for _ in 1:6
            push!(tracks, PlantedTrack(kind, permutedims(reduce(hcat, [around(at(t), rlo, rhi) for t in 1:n_frames])), (;)))
        end
    end
    tracks
end

# ── Cell interactions: contacts, an aggregate and a random layout, on a still ────────────────────────
# One frame, a 1000 µm field:
#   :dc  — 16 cells on a 4 × 4 grid, 200 µm apart (200–800 µm);
#   :tc  — 16 cells, the k-th 6 µm from the k-th DC (the planted contact pairs);
#   :bc  — 16 cells on the grid shifted by (100, 100): ≥ 130 µm from every DC and T cell;
#   :agg — 10 cells within 5 µm of (900, 100): the planted aggregate;
#   :rnd — 40 cells placed uniformly at random (the planted null for a spatial pattern);
#   :bg  — 400 cells placed uniformly at random (the tissue the graph is built over).
# Random cells keep 20 µm away from the planted ones, so no random cell joins a pair or the aggregate;
# background cells also keep 16 µm from every other random cell, or 400 of them form a chance clump of
# five that an aggregate search rightly finds (the random population stays plain uniform).

const PLANTED_INTERACTION_KINDS = (:dc, :tc, :bc, :agg, :rnd, :bg)

"""
    plant_interactions(seed) -> Vector{PlantedTrack}

One-frame tracks, in the order DC 1–16, T 1–16 (T k touches DC k), B 1–16, aggregate, random, background.
"""
function plant_interactions(seed::Integer)
    rng = Xoshiro(seed)
    cell(kind, xy) = PlantedTrack(kind, reshape(Float64.(collect(xy)), 1, 2), (;))
    grid = [(200.0 * i, 200.0 * j) for i in 1:4 for j in 1:4]
    dcs = [cell(:dc, g) for g in grid]
    tcs = [cell(:tc, g .+ 6.0 .* (cos(θ), sin(θ))) for (g, θ) in zip(grid, 2π .* rand(rng, 16))]
    bcs = [cell(:bc, g .+ 100.0) for g in grid]
    aggs = [cell(:agg, (900.0, 100.0) .+ 5.0 * sqrt(rand(rng)) .* (cos(θ), sin(θ))) for θ in 2π .* rand(rng, 10)]
    planted = vcat(dcs, tcs, bcs, aggs)
    away(p, trs, d) = all(tr -> hypot((tr.xy[1, :] .- p)...) > d, trs)
    function scatter(kind, n, spaced)
        out = PlantedTrack[]
        while length(out) < n
            p = 50.0 .+ 900.0 .* rand(rng, 2)
            away(p, planted, 20.0) && away(p, spaced(out), 16.0) && push!(out, cell(kind, p))
        end
        out
    end
    rnd = scatter(:rnd, 40, _ -> PlantedTrack[])
    vcat(planted, rnd, scatter(:bg, 400, out -> vcat(rnd, out)))
end

# ── A region with a known edge ───────────────────────────────────────────────────────────────────────
# A block of cells on a 10 µm grid filling x 200–500, y 200–800 µm (kind :reg), and four probe cells at
# known distances from its boundary: two inside (150 and 60 µm from the nearest side), two outside (60
# and 200 µm from the right side). The probes are not region cells; the edge is the block's.

const PLANTED_REGION_KINDS = (:reg, :probe)
const PLANTED_PROBES = [(350.0, 500.0, true, 150.0), (260.0, 500.0, true, 60.0),
                        (560.0, 500.0, false, 60.0), (700.0, 500.0, false, 200.0)]   # x, y, inside, µm

"""One-frame tracks: the region block first, then the probes in `PLANTED_PROBES` order."""
plant_region_block() =
    vcat([PlantedTrack(:reg, [x y], (;)) for x in 200.0:10.0:500.0 for y in 200.0:10.0:800.0],
         [PlantedTrack(:probe, [x y], (;)) for (x, y) in PLANTED_PROBES])
