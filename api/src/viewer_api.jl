# ── Browser viewer: volume slabs + display metadata ───────────────────────────────
# The server half of the in-browser WebGPU renderer (docs/todo/WEB_VIEWER_PLAN.md). Two routes:
#
#   GET /api/viewer/meta  → JSON: geometry, per-channel contrast + LUT stops
#   GET /api/viewer/slab  → raw voxels of ONE (t, c) volume, ready to `copyBufferToTexture`
#
# WHY A WHOLE (t, c) VOLUME AND NOT CHUNKS. The browser could fetch the store's chunks itself and
# assemble them — that was the obvious design, and it is 4.2x SLOWER than this one. Measured on
# `VJy1Nx` (38 z x 1046 x 1104, chunks 1x1x1x512x512): 1116 present chunks per timepoint took 5270 ms
# over HTTP and stopped improving past concurrency 8, against 737 ms for four assembled slabs. Per-
# request overhead dominates at that count, so the assembly belongs on the side that already has the
# store open. The browser decodes NOTHING — it gets voxels. See NAPARI_WEBGPU_AUDIT.md → G3.
#
# WHAT THE BYTE ORDER OF THE BODY IS, and why it is not negotiable. The body is the volume in
# C-order — x fastest, then y, then z — which is exactly the layout `GPUQueue.writeTexture` /
# `copyBufferToTexture` want for a 3D texture, so the client uploads the response with no transform.
# Zarr.jl hands back a column-major array whose dims are REVERSED (see `axis_dims`), so for the usual
# (t,c,z,y,x) store its linear memory is ALREADY x-fastest and the permute below is a no-op. It is
# still written explicitly, because a store with any other axis order would otherwise transpose
# silently — and a transposed volume renders as plausible-looking garbage, not as an error.
#
# This inherits `image_render.jl`'s SANCTIONED, NARROW carve-out of the one-canonical-reader rule:
# Julia touches the zarr directly (Zarr.jl) for display work only. Colours are NOT re-derived here —
# they come from `resolved_display_specs` in image_render.jl, which is the one place that knows how to
# turn a legacy props file into RGB (a name table there once missed `bop blue` and rendered a channel
# WHITE). Do not add a second palette.

using ChunkCodecLibZstd: ZstdEncodeOptions
using ChunkCodecCore: encode
using PNGFiles

# ── Reading one volume ────────────────────────────────────────────────────────────

"""
    read_slab(zarr_path, t, c; z = nothing, x = nothing, y = nothing, level = 0) -> (vol, nx, ny, nz, nc)

Voxels of timepoint `t`, channel `c` (both 0-based) as an `(x, y, z)` — or `(x, y, z, c)` when `c` is
a range — column-major array. Linear memory is x-fastest, which is what a WebGPU 3D texture takes.
Missing axes count as 1, so a 2D single-channel still answers the same shape of question as a 5D movie.

`z` and `c` (both 0-based) select the depth and channel, and WHICH KIND decides the rank of the answer:

  - an `Int` reads ONE PLANE / one channel and drops the dim, exactly as `t` does → `nz == 1` /
    `nc == 1`;
  - a `UnitRange` reads a SLAB of that many planes / channels and keeps it → an extra output dim.

`c` as a range is what the brick-atlas viewer uses (`docs/todo/KILN_BRICK_PLAN.md` → Decision 7).
Measured cost of ONE brick × 38 channels serially over HTTP was 273 ms on SispLk; batching them
into one request drops the per-request overhead to a single round trip. Scalar `c` is the flat
atlas's path — kept for backward compat, unchanged output shape (`(vol, nx, ny, nz)` destructures
fine because the extra `nc` is on the end).

Measured on `Dml3RG` (37 z, 4 ch, 181 t): a whole timepoint is 326 MB and ~400 ms of server read, one
plane is 8.8 MB and ~13-22 ms. More to the point, the whole 181-timepoint movie is 1.59 GB at one plane
against 59 GB at full depth — so it FITS in a VRAM budget, and the second pass through it is entirely
cache hits. This is the view we use for a timecourse.

The RANGE is what makes the volume view usable: every cost
here is linear in the number of planes, so 8 of 37 is 70 MB rather than 326 MB — a ~0.25 s fetch instead
of ~1 s — and four times as many timepoints fit the same VRAM budget. Structure is usually in a few
planes, so a full-depth MIP is mostly paying for empty stack.

`x`/`y` (0-based `UnitRange`, or `nothing` for the whole axis) carve an XY TILE out of the plane, which
is what makes a big-XY tilescan pan/zoom viewer answerable at all — L0 of `f8gzA2` is 20329×16898 and
687 MB per channel as a whole slab, but a single 1024² chunk is 2 MB. Same shape as `z`'s range: the axis
is KEPT (it is a rectangle, not a column). Clamped to the store, so a viewport that hangs off the edge
of a frame gets a smaller tile back rather than a 500. Combined with `level`, this is the whole
"slippy-map" access pattern the temporal work never needed (spatial audit Phase 2, 2026-08-25).

`level` (0-based) selects the pyramid resolution. Level 0 is the highest resolution (what every caller
before the tile route used, so it stays the default). The client picks the level from the meta route's
per-level shapes — server-side does not know the viewport zoom.

Pixels go through `read_native`, never `arr[...]`: a raw `bioformats2raw` store is big-endian and
Zarr.jl does not swap it (see `image_geometry.jl`).

The `(arr, caxes)` form is for a caller that reads MANY slabs out of one store — a movie sweep asks for
`nT * nC` of them, and re-opening per read is `nT * nC` metadata round trips for a store whose geometry
cannot change mid-sweep. It does not take `level` because the caller has already opened a specific
level; passing a different one would silently disagree with the array in hand.
"""
read_slab(zarr_path::AbstractString, t::Int, c::Union{Int,AbstractUnitRange{Int}};
          z::Union{Int,AbstractUnitRange{Int},Nothing} = nothing,
          x::Union{AbstractUnitRange{Int},Nothing} = nothing,
          y::Union{AbstractUnitRange{Int},Nothing} = nothing,
          level::Int = 0) =
    read_slab(open_level(zarr_path, level)..., t, c; z = z, x = x, y = y)

function read_slab(arr, caxes, t::Int, c::Union{Int,AbstractUnitRange{Int}};
                   z::Union{Int,AbstractUnitRange{Int},Nothing} = nothing,
                   x::Union{AbstractUnitRange{Int},Nothing} = nothing,
                   y::Union{AbstractUnitRange{Int},Nothing} = nothing)
    nd    = ndims(arr)
    dims  = axis_dims(caxes, nd)
    names = caxes_or_fallback(caxes, nd)

    idx = Any[Colon() for _ in 1:nd]
    haskey(dims, "t") && (idx[dims["t"]] = t + 1)      # 0-based → 1-based; scalar, so the dim drops
    # Scalar `c` drops the dim (flat atlas path); range set below with _clamp_range once defined.
    haskey(dims, "c") && c isa Int && (idx[dims["c"]] = c + 1)
    # A scalar z drops the z dim exactly as t and c do, so `kept` below excludes it and `nz` answers 1
    # — one code path serves a plane, a sub-slab and a whole volume rather than three that can disagree.
    # Ranges (x, y, and z-as-range) are CLAMPED to the store rather than trusted: these come off a query
    # string, and an out-of-range index is a 500 from deep inside Zarr.jl instead of an answer. An empty
    # range reads as the single plane/column at its start — that state cannot come from a caller asking
    # for nothing (Julia's `UnitRange` constructor normalises `2:0` to the empty `2:1`), so it is always
    # a lo/hi pair that arrived backwards and the ordering is fixed where the two numbers are still
    # separate (`try_serve_slab`). A zero-thickness slab would render BLACK: entry and exit coincide.
    _clamp_range(v::AbstractUnitRange{Int}, len::Int) = begin
        cl(i) = clamp(i, 0, len - 1) + 1
        lo = cl(first(v))
        lo:max(cl(isempty(v) ? first(v) : last(v)), lo)
    end
    if z !== nothing && haskey(dims, "z")
        nz_all = size(arr, dims["z"])
        idx[dims["z"]] = z isa Int ? clamp(z, 0, nz_all - 1) + 1 : _clamp_range(z, nz_all)
    end
    # `c` as a range: brick-atlas viewer wants all channels for one brick in ONE request. Clamped
    # here so the c handling reads the same as z's. Scalar c was already set above.
    if !(c isa Int) && haskey(dims, "c")
        idx[dims["c"]] = _clamp_range(c, size(arr, dims["c"]))
    end
    y === nothing || !haskey(dims, "y") ||
        (idx[dims["y"]] = _clamp_range(y, size(arr, dims["y"])))
    x === nothing || !haskey(dims, "x") ||
        (idx[dims["x"]] = _clamp_range(x, size(arr, dims["x"])))
    sub = read_native(arr, idx...)

    # Julia dim j carries the C-order axis at position nd-j+1. Scalar indexing dropped t (and c,
    # unless c is a range), so rebuild the surviving names in Julia dim order and permute them to
    # exactly (x, y, z, c). Scalar-c stores end at (x, y, z); range-c stores add c as the last dim
    # — the brick atlas expects channels stacked along z as a single texture, and the client can
    # reinterpret a (x, y, z*nc, 1) view over a (x, y, z, c) buffer without copying (nc groups of
    # nz consecutive planes, cache-friendly), so putting c LAST is the choice that matches Kiln's
    # z-stacked convention (KILN_BRICK_PLAN.md → Decision 4).
    kept = String[names[nd - j + 1] for j in 1:nd if !(idx[j] isa Int)]
    order = Int[]
    for want in ("x", "y", "z", "c")
        k = findfirst(==(want), kept)
        k === nothing || push!(order, k)
    end
    # `order == 1:n` for every store we have (x IS Julia dim 1 there), and `permutedims` copies even
    # for the identity — 87 MB per slab on the real target. Skip it, but keep the general path.
    vol = (ndims(sub) != length(order) || order == collect(1:length(order))) ? sub :
          permutedims(sub, order)
    nx = size(vol, 1)
    ny = ndims(vol) >= 2 ? size(vol, 2) : 1
    nz = ndims(vol) >= 3 ? size(vol, 3) : 1
    nc = ndims(vol) >= 4 ? size(vol, 4) : 1
    vol, nx, ny, nz, nc
end

"""
    with_slab_bytes(f, vol)

Call `f` with `vol`'s voxels as little-endian bytes — a `Vector{UInt8}` over `vol`'s own memory, valid
only inside `f`. `read_native` has already put them in HOST order; this pins the wire format to
little-endian so the client never has to ask. No copy on x86/ARM.

A real `Vector`, not a `reinterpret` view, because HTTP.jl converts any other byte vector to a
`Vector` element by element before writing it — measured, that conversion alone cost a 16-in-flight
brick scrub 30% (docs/todo/SLAB_READ_PERF_PLAN.md, Phase 5). Hence the callback: the wrapped vector
does not keep `vol` alive, so it must not escape.
"""
function with_slab_bytes(f, vol)
    v = vec(vol)
    HOST_IS_LITTLE_ENDIAN || (v = htol.(v))  # a copy, so it is behind the branch, not unconditional
    v isa Array || (v = collect(v))
    GC.@preserve v f(unsafe_wrap(Array, Ptr{UInt8}(pointer(v)), sizeof(v)))
end

# ── Contrast when the viewer has never seen the image ───────────────────────────────

# Percentile contrast from ONE z-plane of timepoint 0, xy-subsampled to ~`target` px per side. The
# viewer's own contrast (the props file) always wins; this is the cold-start answer for an image
# nobody has opened yet, and it is meant to be cheap — which takes reading the COARSEST pyramid level
# that still has `target` px on its long side (`_sample_level`), not level 0. Indexing a Zarr array
# with a stride still decodes every chunk the stride crosses, which at ~216 px on a 512² grid is every
# chunk: on a 60-channel 55440×24960 u8 PhenoCycler slide the level-0 read was 1.38 GB of decode per
# channel (~3 s; ~190 s before the viewer opened), against a 433×195 plane at L7 (0.03 s for all 60).
# The pyramid writers (bioformats2raw's SimpleImageScaler, `write_multiscale_pyramid`) both SUBSAMPLE
# with power-of-two strides — no averaging — so a coarse level holds the same kind of pixels the
# stride took from L0, and a sparse marker's p99 is not smoothed away. A store built elsewhere with an
# AVERAGING downsampler would narrow the window; the thumbnails read coarse levels the same way.
#
# It is sampled from ONE FIXED (t, z) on purpose — decision 5 of WEB_VIEWER_PLAN.md. Contrast computed
# per timepoint makes playback flicker as the window chases each frame's own distribution.
#
# `project = true` is for a caller that draws the WHOLE STACK'S MAX (the card filmstrips, the gate-cells
# view — `render_view_stills` with no `z`): the window then comes from the max over the stack at that
# timepoint (up to `MAX_PROJECT_PLANES` evenly spaced planes), because a max-projection's background is
# well above any one plane's — sampled from the mid plane, the camera noise of a 9-plane stack sat at
# ~20–30% of every ramp and the crops read as a coloured haze.
const MAX_PROJECT_PLANES = 16
"""
    _sample_level(zarr_path, target) -> (array, c_order_axis_names)

The pyramid level `_sampled_specs` reads: the coarsest whose longer XY side is still `>= target`, and
whose t / c / z extents equal level 0's (a writer that also downsampled z would move the mid plane,
and one with fewer channels would index off the end) — else level 0. A store with no readable
multiscales is level 0 only.
"""
function _sample_level(zarr_path::AbstractString, target::Int)
    lvls = try store_pyramid_levels(zarr_path) catch; nothing end
    (lvls === nothing || length(lvls) <= 1) && return open_level0(zarr_path)
    # C-order shapes, X last: everything before the last two dims is t / c / z. A level that differs
    # there is blanked (no shape) so `thumbnail_level` passes over it without shifting the indices.
    lead(l) = length(l.shape) >= 2 ? l.shape[1:end-2] : l.shape
    same = [lead(l) == lead(first(lvls)) ? l : (; l..., shape = Int[]) for l in lvls]
    lvl = thumbnail_level(same, target)
    lvl == 0 ? open_level0(zarr_path) : open_level(zarr_path, lvl)
end

function _sampled_specs(zarr_path::AbstractString, nc::Int; target::Int = 256, project::Bool = false)
    arr, caxes = _sample_level(zarr_path, target)
    nd   = ndims(arr)
    dims = axis_dims(caxes, nd)
    jz   = get(dims, "z", 0)
    nz   = jz == 0 ? 1 : size(arr, jz)
    zs   = jz == 0 ? [0] : !project ? [cld(nz, 2)] :
           unique(round.(Int, range(1, nz; length = min(nz, MAX_PROJECT_PLANES))))
    specs = Tuple{Float64,Float64,Any,Bool}[]
    for c in 0:(nc - 1)
        plane = nothing
        for z in zs
            idx = Any[Colon() for _ in 1:nd]
            haskey(dims, "t") && (idx[dims["t"]] = 1)
            haskey(dims, "c") && (idx[dims["c"]] = c + 1)
            jz != 0 && (idx[jz] = z)
            p = read_native(arr, idx...)
            step = max(1, cld(maximum(size(p)), target))
            step > 1 && (p = p[(1:step:s for s in size(p))...])
            plane = plane === nothing ? p : max.(plane, p)
        end
        push!(specs, percentile_spec(plane, DEFAULT_CMAPS[mod1(c + 1, 4)]))
    end
    specs
end

# The display specs a STACK RENDER takes: the saved viewer props at `props`, else the cold-start sample
# — from the stack's max when the render draws the stack's max (`max_projection`: a movie or still
# with no z plane, i.e. the movie rail's all-Z MIP, the smoke route, the gate-cells still), else from
# the mid plane. One rule, so a movie of a z-max and a card / gate-cells still of the same image open
# on the same window.
function _render_default_specs(props, zp::AbstractString, nc::Int; max_projection::Bool)
    first(_display_specs_with_source(props, zp, nc; max_projection))
end

# Same specs plus where they came from — `"viewer"` (the saved props) or `"sampled"`, the
# `contrastSource` vocabulary of `/api/viewer/meta`.
function _display_specs_with_source(props, zp::AbstractString, nc::Int; max_projection::Bool)
    specs = resolved_display_specs(props, nc)
    specs === nothing || return specs, "viewer"
    resolved_display_specs(_sampled_specs(zp, nc; project = max_projection)), "sampled"
end

# ── GET /api/viewer/meta ──────────────────────────────────────────────────────────
# ?projectUid=&imageUid=&valueName= →
#   {nT, nC, nZ, nX, nY, bytesPerVoxel, slabBytes, contrastSource,
#    voxelUm: [x, y, z], spaceUnit, frameIntervalMin, calibrated: {xy, z, t},
#    channels: [{name, lo, hi, visible, lut: [[r,g,b], ...]}]}
#
# Everything the renderer needs BEFORE it asks for a single voxel: how many slabs exist, how big one
# is (the client sizes its VRAM cache from `slabBytes`), and how to colour each channel. `lut` is a
# black→colour (or white→colour) ramp the client uploads as a small 1D lookup texture; resolving it
# here rather than in TypeScript is what keeps the legacy 30 colormaps from being re-guessed by name (originally the legacy viewer's set).
#
# `frameIntervalMin` and `spaceUnit` (`viewer_space_unit`) are for the on-image overlays (scale bar + elapsed time), which
# are the legacy ones the browser has to match. Both are NULLABLE and that is the point: the interval
# is minutes/frame from `img_physical_sizes`, which defaults a missing value to 1.0 — a real 1 min/frame
# and "no idea" are indistinguishable in the number, so the flag decides and the client falls back to a
# frame index rather than inventing a duration. `calibrated.t` comes from `img_scale_axes`, the same
# image-owned accessor the task gating uses, so the viewer cannot disagree with the rest of the app
# about whether this image has a real timecourse.
#
# `voxelUm` is load-bearing for a 3D view, not a nicety: z spacing is typically 3-10x the xy pitch, so
# a raycast through an unscaled voxel grid renders the stack squashed by that factor. It comes from
# `img_physical_sizes`, the image-owned accessor, and `calibrated` says whether each axis is a REAL
# measurement — that helper defaults a missing axis to 1.0 on purpose, indistinguishable from a genuine
# 1 um/px, so a consumer that displays a scale must ask separately (see its docstring).
# The unit the viewer labels lengths in (`spaceUnit`: scale bar, x readout; `spaceUnitY`: y readout; the
# ruler takes both). Those lengths
# are `voxelUm` — `img_physical_sizes`, already converted to µm — so the label is µm, never the stored
# unit (an image stored in nm would print µm values labelled "nm"). The one exception is an X or Y
# unit with no known factor: `img_physical_sizes` leaves that number as stored, so it keeps its own name.
#
# `axes`: a bar measured along X alone (the viewer's and every movie's, sized from the X pixel size)
# names X's unit only — a Y with an unknown unit says nothing about a bar in µm of X.
function viewer_space_unit(meta::AbstractDict; axes = ("X", "Y"))::String
    for A in axes
        u = Cecelia._meta_axis_length_unit(meta, A)
        (u isa AbstractString && !isempty(strip(u)) && Cecelia.length_unit_um(u) === nothing) && return String(u)
    end
    "µm"
end

function api_viewer_meta(req::HTTP.Request)
    q  = HTTP.queryparams(HTTP.URI(req.target))
    pu = get(q, "projectUid", ""); iu = get(q, "imageUid", "")
    vn = get(q, "valueName", ""); vnn = isempty(vn) ? nothing : vn
    vv = get(q, "version", "");   vvn = isempty(vv) ? nothing : vv
    zp, td, err = resolve_image_version(pu, iu, vnn; version = vvn)
    err === nothing || return 404, JSON3.write((; error = err))
    try
        arr, caxes = open_level0(zp)
        d  = axis_dims(caxes, ndims(arr))
        dim(n) = haskey(d, n) ? size(arr, d[n]) : 1
        nx, ny, nz, nc, nt = dim("x"), dim("y"), dim("z"), dim("c"), dim("t")
        bpv = sizeof(eltype(arr))

        props = _props_path(td, zp)
        specs, src = _display_specs_with_source(props, zp, nc; max_projection = false)

        # One `init_object` for everything it can answer: the display names, the calibration, the
        # frame interval, the unit the scale bar is labelled in, and the IMAGE NAME (for the window
        # title — the client used to carry `name` in the URL query but the server owns it, so meta
        # is the one source and the URL only carries identity: project + image + optional vn).
        names, vox, cal, unit, unit_y, tmin, image_name = try
            img = init_object(pu, iu)
            sizes, ts = img_physical_sizes(img)        # [sz, sy, sx] um/px, minutes/frame
            ax = img_scale_axes(img)
            has_t = :T in ax
            (something(channel_names(img; value_name = vnn), String[]),
             [sizes[3], sizes[2], sizes[1]],           # → [x, y, z], the renderer's axis order
             (; xy = :XY in ax, z = :Z in ax, t = has_t),
             viewer_space_unit(img.meta; axes = ("X",)),   # the bar is X's extent, as the movie's is
             viewer_space_unit(img.meta; axes = ("Y",)),   # a y readout / ruler's dy is Y's
             has_t ? ts : nothing,
             img.name)
        catch
            (String[], [1.0, 1.0, 1.0], (; xy = false, z = false, t = false), nothing, nothing, nothing, "")
        end
        # The set this image belongs to, for per-set viewer prefs (contrast, colour-by, point size).
        # Used to travel in the URL as `set=…`; moved server-side so the URL shrinks to identity.
        # Picks the first set containing the image — an image can, in principle, live in multiple
        # sets, but the URL only ever carried one and the client picks the first one it sees.
        set_uid = try
            proj = load_project(pu)
            s = image_set(proj, iu)
            s === nothing ? "" : s.uid
        catch
            ""
        end
        channels = [(; name = get(names, c, "Channel $(c - 1)"),
                       lo = s.lo, hi = s.hi, visible = s.visible,
                       lut = [[l[1], l[2], l[3]] for l in s.lut])
                    for (c, s) in enumerate(specs)]

        # Which segmentations have a MASK on disk, so the client can offer them without a probe per
        # name. `labels` and `label_props` are independent registries — an imported track set has a
        # measurement table and no mask — so this is not derivable from the overlay payload.
        # `label_dims` reports each mask store's L0 (nX, nY, nZ) so the client can flag a mask that
        # was segmented on a DIFFERENT image version — one whose spatial dims no longer match this
        # image version's. Overlaying such a mask silently mis-strides the label texture (the flat
        # renderer's `writeTexture` uses `bytesPerRow = imageNX * LABEL_BPV`) or trips the
        # frontend's shape guard. `store_pyramid_levels` is metadata-only (JSON on disk); the read
        # is cheap. `nothing` when the store has no readable multiscales — the client leaves those
        # unflagged (a store with no pyramid metadata is already broken in ways the picker can't fix).
        label_names, label_dims = try
            img = init_object(pu, iu)
            names = String[v for v in versioned_keys(img.labels)
                           if !is_reserved_value_name(v) && isdir(img_labels_path(img, v))]
            dims = Dict{String, Any}()
            for v in names
                try
                    ld = label_store_dims(img_labels_path(img, v))
                    ld === nothing || (dims[v] = ld)
                catch
                    # unreadable pyramid → leave this vn out of `label_dims`; the client
                    # treats absence as "cannot check" and does not flag.
                end
            end
            (names, dims)
        catch
            (String[], Dict{String, Any}())
        end
        # A segmentation's derived files (`_halo`, `_nuc`) by suffix — what `files=` on the slab
        # route accepts. Only segmentations that have any.
        label_files = try
            img = init_object(pu, iu)
            Dict{String, Vector{String}}(v => first.(fs) for v in label_names
                                         for fs in (img_label_files(img, v),) if !isempty(fs))
        catch
            Dict{String, Vector{String}}()
        end
        label_revs = try
            img = init_object(pu, iu)
            Dict{String, String}(v => store_rev(img_labels_path(img, v)) for v in label_names)
        catch
            Dict{String, String}()
        end
        # Hand edits are drawn over the stored mask, so their log's position is part of what a mask read answers
        label_edit_seqs = Dict{String, Int}(v => st.seq for v in label_names
            for (st, ours) in (try label_edits_for(img_labels_path(init_object(pu, iu), v), v) catch; (nothing, false) end,)
            if ours)
        # Which VERSIONS this image has, and which one these numbers describe. The viewer window is a
        # pop-out with no project open, so it can look up neither — and without the second field a
        # version picker cannot show what it is already on. `resolve_image_version(.., nothing)` picks
        # the ACTIVE version, the one a task would run against, so this reports that rule's answer
        # rather than introducing a second notion of "active".
        value_names, active_vn = try
            raw = read_ccid_raw(state_file(joinpath(projects_dir(), pu), iu))
            fp  = get(raw, "filepath", nothing)
            fp isa AbstractDict ? (versioned_keys(fp), versioned_active(fp)) : (String[], "")
        catch
            (String[], "")
        end
        # Per-level shape + chunk shape, so the client can pick a pyramid LEVEL from its own viewport
        # zoom without asking the server. `store_pyramid_levels` is the same reader the metadata modal
        # uses (`api_image_stores`), so the two surfaces cannot disagree about what is on disk. `nothing`
        # means the store is not multiscales-shaped or its group metadata is unreadable — the client
        # sees an empty `levels` and falls back to L0 only, which is what a caller before the tile route
        # already did. Shape uses store row-major: `shape[-2]` is nY, `shape[-1]` is nX; a per-level XY
        # pair keeps the client from having to know the store's axis order.
        # Client LOD formula (spatial audit Phase 3): `level = clamp(floor(log2(zoom)), 0, nLevels-1)`,
        # where `zoom = imagePxPerDevicePx`. That formula assumes clean 2× steps — TRUE for every store
        # bioformats2raw or `create_multiscales` writes today — but the SHAPES are also carried here so a
        # non-2× pyramid (a future stitching writer) can be handled without re-encoding this contract:
        # the client computes the actual factor as `L0.nX / L[n].nX` and selects against that instead.
        lvls = try store_pyramid_levels(zp) catch; nothing end
        levels = lvls === nothing ? Any[] :
            [(; level = i - 1, nY = get(l.shape, length(l.shape) - 1, 0),
                nX = get(l.shape, length(l.shape),     0),
                chunkY = get(l.chunks, length(l.chunks) - 1, 0),
                chunkX = get(l.chunks, length(l.chunks),     0))
             for (i, l) in enumerate(lvls)]
        200, JSON3.write((; nT = nt, nC = nc, nZ = nz, nX = nx, nY = ny,
                            name = image_name, setUid = set_uid,
                            labelNames = label_names,
                            labelDims  = label_dims,
                            labelFiles = label_files,
                            # Per-store fingerprints (`store_rev`) — the viewer reloads on a task
                            # done only when the store it shows changed, not on every task.
                            storeRevs  = (; image = store_rev(zp), labels = label_revs),
                            # the edit log's position per hand-edited mask: part of the mask's URL
                            labelEditSeqs = label_edit_seqs,
                            # the segmentations with a CELL TABLE — what populations, tracks and track
                            # clusters draw from, mask or not (`_overlay_segmentations`, the movie's list)
                            cellTableNames = try _overlay_segmentations(init_object(pu, iu)) catch; String[] end,
                            # the skeletons with a branch table — what `/api/viewer/skeletons` draws
                            branchNames = try img_branch_value_names(init_object(pu, iu)) catch; String[] end,
                            # the neighbour graphs (`spatialGraph/{suffix}.h5ad`) — what `/api/viewer/spatial-graphs` draws
                            spatialGraphNames = try img_spatial_graph_suffixes(init_object(pu, iu)) catch; String[] end,
                            # the region boundaries (`regionEdges/{name}.json`) — what `/api/viewer/region-edges` draws
                            regionEdgeNames = try img_region_edge_suffixes(init_object(pu, iu)) catch; String[] end,
                            valueNames = value_names,
                            valueName = vnn === nothing ? active_vn : vn,
                            # The ACTIVE one regardless of what was asked for, so a picker can say
                            # whether the version on screen is the one every task runs against. With
                            # only `valueName` an explicit request echoes itself and the comparison is
                            # impossible.
                            activeValueName = active_vn,
                            # The store the browser viewer is looking at and the image's meta dir.
                            # Body-carried into `/api/preview/run` (P7): the preview API uses these
                            # as source of truth for "what's on screen".
                            zarrPath = zp,
                            taskDir  = td,
                            bytesPerVoxel = bpv, slabBytes = nx * ny * nz * bpv,
                            contrastSource = src, voxelUm = vox, spaceUnit = unit, spaceUnitY = unit_y,
                            frameIntervalMin = tmin, calibrated = cal, channels, levels))
    catch e
        500, JSON3.write((; error = sprint(showerror, e)))
    end
end

# ── GET /api/viewer/slab ──────────────────────────────────────────────────────────
# Served from the STREAM handler, not the route table, because it needs headers of its own —
# `Content-Encoding` and the shape guard. Same idiom as `try_serve_movie`. Returns false when this is
# not a slab request or the image cannot be resolved, and the caller falls through to the 404 path.
#
# ?projectUid=&imageUid=&valueName=&t=&c=&z=&zTo=&x=&xTo=&y=&yTo=&level=&enc=identity|zstd
#     → raw little-endian voxels.
#
# `z` omitted → the whole stack. `z=N` → that ONE plane (the 2D view), which is what makes a timecourse
# playable: 8.8 MB and ~13 ms against 326 MB and ~400 ms on `Dml3RG`. `z=N&zTo=M` → the planes N..M
# inclusive, which is what makes the 3D view usable — every cost is linear in the count.
#
# `x`/`xTo` and `y`/`yTo` carve out an XY TILE at 0-based inclusive `[lo,hi]`, omitted axes stay whole.
# Same pairing as `z`/`zTo` — a range in each field (`x=100:200`) is where "5:5" and "5" quietly diverge,
# so the two ends are separate. `level` (default 0) picks a pyramid resolution: the client asks the meta
# route for the per-level shapes and picks its LOD from those, so the server does not know the
# viewport zoom. All four are clamped to the store, so a viewport hanging off the edge of a frame gets
# a smaller tile back rather than a 500 from deep inside Zarr.jl. (Spatial audit Phase 2, 2026-08-25.)
#
# `zTo` is a separate parameter rather than a `z=lo:hi` string on purpose: the client already had a
# scalar `z`, the two cases mean different RANKS of answer, and parsing a range out of one field is a
# place for `z=5` and `z=5:5` to quietly diverge.
#
# `enc` is the CLIENT's choice and defaults to identity, deliberately — it is not `Accept-Encoding`
# negotiation. A browser always advertises zstd, so negotiating would compress unconditionally, and
# compression measured 195-208 ms per timepoint against a 330 ms read: a third of the server's time
# spent shrinking bytes that a loopback socket moves for free. It is the remote-VM case that wants it,
# and only the client knows which case it is in.
# A slab refusal as a JSON `{error}` with a status, written before any body bytes (see the read-failure
# note in `try_serve_slab`). Returns `true` — the request was handled.
# ── Decoded-chunk cache budget (Settings) ────────────────────────────────────────
# GET → the choice, the choices, what `auto` resolves to on this machine, and the live counters; POST
# sets it and resizes the running cache at once (no restart). See chunk_cache.jl / viewer_cache.jl.
function api_viewer_chunk_cache_get(_req)
    200, JSON3.write((; current = Cecelia.viewer_chunk_cache_setting(),
                        choices = Cecelia.VIEWER_CACHE_CHOICES,
                        autoBytes = Cecelia.viewer_chunk_cache_auto_bytes(),
                        stats = chunk_cache_stats()))
end

function api_viewer_chunk_cache_set(body_bytes)
    data = _parse_body(body_bytes)
    data isa Tuple && return data
    v = string(get(data, :value, ""))
    v in Cecelia.VIEWER_CACHE_CHOICES ||
        return 400, JSON3.write((; error = "value must be one of $(Cecelia.VIEWER_CACHE_CHOICES)"))
    cur = Cecelia.set_viewer_chunk_cache!(v)
    chunk_cache_budget!(Cecelia.viewer_chunk_cache_bytes(cur))
    200, JSON3.write((; current = cur, stats = chunk_cache_stats()))
end

function _slab_json_error(stream::HTTP.Stream, status::Integer, msg)::Bool
    HTTP.setstatus(stream, status)
    HTTP.setheader(stream, "Content-Type" => "application/json")
    HTTP.setheader(stream, "Access-Control-Allow-Origin" => "*")
    HTTP.startwrite(stream)
    write(stream, JSON3.write((; error = msg)))
    true
end

function try_serve_slab(stream::HTTP.Stream, target::AbstractString)::Bool
    q  = HTTP.queryparams(HTTP.URI(target))
    vn = get(q, "valueName", ""); vnn = isempty(vn) ? nothing : vn
    vv = get(q, "version", "");   vvn = isempty(vv) ? nothing : vv
    # `labels=<value_name>` serves the MASK for that segmentation instead of the image. Same reader,
    # same headers, same shape guard — a mask is just another zarr of the same geometry, which is what
    # makes P4 cheap. The dtype differs (label ids, not intensities), and `X-Slab-Bpv` already says so.
    #
    # `preview=1` (P7) retargets a labels request to the scratch preview store the task-preview
    # worker just wrote — `<vn>__preview.ome.zarr` instead of `<vn>.ome.zarr` — riding the same
    # reader and headers as the real labels slab. The preview store is deliberately full-image
    # geometry, so the coordinate math the reader does is identical; only the file path differs.
    #
    # `preview_af=1&sourceChannel=N` (P7.1) is the same idea for an IMAGE channel: the AF worker
    # writes `{img_dir}/{vn}__preview_af_ch{N}.ome.zarr` per corrected channel, and this flag flips
    # the read for that one channel onto that store while the other channels keep coming from the
    # source image. `sourceChannel` is the source-image channel index the corrected store REPLACES —
    # the FE swaps channel-by-channel URLs based on which channels were corrected. `valueName` here
    # is the AF task's `outputValueName` (the write side's target version), NOT `c`.
    #
    # `live=1` retargets a labels request to the STAGING store a running segmentation is filling
    # (`{vn}.zarr.partial` — see `segment_live_outputs`), for the viewer panel's "preview this run while
    # it writes" row. A missing store is a 409, not a 404: the run promoting its store onto the final
    # path between the panel's last task snapshot and this fetch is the ordinary end of a live preview,
    # and 409 is what the viewer already reads as "no mask to draw" rather than as an error.
    # `liveSince` (the task's `started_at`) lets a run that promoted its store but is still going keep
    # showing it — see `live_labels_store_path`.
    #
    # `scratch=<session>` retargets a labels request to an agent's scratch layer
    # (`<project>/scratch/<session>/layers/<imageUid>/labels/<name>.ome.zarr`, written by the kernel's
    # `show_layer` with the preview's writer, so the same full-image geometry). `labels` is then the
    # LAYER's name, not a segmentation — a layer named `cells` never reads the `cells` store. A missing
    # store is a 409, like a swept preview: the viewer drops the layer (SCRATCH_VIEWS_PLAN → S3).
    #
    # `scratch=<session>&scratchImage=<name>` (no `labels`) is the image twin (S4): one channel the agent
    # computed (`show_layer(kind="image")`), at `…/layers/<imageUid>/image/<name>.ome.zarr`, channel-less
    # like the AF preview's per-channel store, so the read for the channel it replaces flips onto it while
    # the other channels keep coming from the image. `c` is then a no-op on the server, as with
    # `preview_af`. A missing store is a 409, like the labels layer.
    scratch_sess   = get(q, "scratch", "")
    scratch_image  = isempty(get(q, "labels", "")) ? get(q, "scratchImage", "") : ""
    preview_labels = get(q, "preview", "") == "1"
    live_labels    = isempty(scratch_sess) && get(q, "live", "") == "1"   # its level-0 striding is for a run's store only
    preview_af     = get(q, "preview_af", "") == "1"
    lbl = get(q, "labels", "")
    file_zps = Pair{String,String}[]
    edited = false            # a registered mask, which pending edits lie on (`overlay_label_edits`)
    if !isempty(lbl)
        if !isempty(scratch_sess)
            zps, serr = scratch_layer_store_path(
                get(q, "projectUid", ""), get(q, "imageUid", ""), scratch_sess, "labels", lbl)
            serr === nothing || return _slab_json_error(stream, 409, serr)
            zp = zps
        elseif live_labels
            zpl, lerr = live_labels_store_path(get(q, "projectUid", ""), get(q, "imageUid", ""), lbl;
                                               live_since = get(q, "liveSince", ""))
            if lerr !== nothing
                return _slab_json_error(stream, 409, lerr)
            end
            zp = zpl
        elseif preview_labels
            zpp, perr = preview_labels_store_path(
                get(q, "projectUid", ""), get(q, "imageUid", ""), lbl)
            # 409 like `live=1`, for the same reason: a stop sweeping the scratch store while a fetch
            # is still in flight is the ordinary end of a preview — the popup viewer only hears that
            # the preview ended through the localStorage bridge — not a mask that failed to load.
            perr === nothing || return _slab_json_error(stream, 409, perr)
            zp = zpp
        else
            zp, lerr = label_store_path(get(q, "projectUid", ""), get(q, "imageUid", ""), lbl)
            lerr === nothing || return false
            edited = true
            # `files=halo,nuc` packs those derived files into the mask as flag bits
            # (`compose_label_files!`). Durable stores only: a preview / live store has no siblings.
            file_zps = label_file_paths(get(q, "projectUid", ""), get(q, "imageUid", ""), lbl,
                                        get(q, "files", ""))
        end
    else
        zp, meta_dir, err = resolve_image_version(get(q, "projectUid", ""), get(q, "imageUid", ""), vnn;
                                                  version = vvn)
        err === nothing || return false
        if !isempty(scratch_sess) && !isempty(scratch_image)
            zpi, serr = scratch_layer_store_path(
                get(q, "projectUid", ""), get(q, "imageUid", ""), scratch_sess, "image", scratch_image)
            serr === nothing || return _slab_json_error(stream, 409, serr)
            zp = zpi
        elseif preview_af
            # `sourceChannel` must be present (the store is per-channel) and `previewValueName` names
            # the AF TASK's `outputValueName` — the same string the worker's `_stage_af_image_store`
            # used. Kept separate from `valueName`: `valueName` is what `resolve_image_version` above
            # just used to find the SOURCE image; `previewValueName` names the AF write, which is
            # usually equal but need not be — a first-run AF task writes an unregistered
            # `outputValueName` that has no image version of its own.
            #
            # The scratch sits at `{img_meta_dir}/{af_vn}__preview_af_ch{N}.ome.zarr` — the SAME
            # `task_dir` the worker knows (`msg['taskDir']`). NOT `dirname(zp)`: the image data
            # lives under `{proj}/0/{uid}` while the meta dir is `{proj}/1/{uid}`, and `zp` here
            # resolves to the data side. `resolve_image_version` returns the meta dir directly, so
            # take it from there rather than reconstruct the path.
            src_ch = tryparse(Int, get(q, "sourceChannel", ""))
            src_ch === nothing && return false
            af_vn = get(q, "previewValueName", "")
            Cecelia.value_name_problem(af_vn) === nothing || return false   # joined onto meta_dir
            zp = joinpath(meta_dir, "$(af_vn)__preview_af_ch$(src_ch).ome.zarr")
            # A stale AF store from a prior preview is swept on cleanup; a missing store here is a
            # normal race (the FE fetched before the worker's promote landed) and 404s so the
            # browser can retry rather than serve the source image and hide the desync.
            isdir(zp) || return false
        end
    end
    t = something(tryparse(Int, get(q, "t", "0")), 0)
    c0 = something(tryparse(Int, get(q, "c", "0")), 0)
    c1 = haskey(q, "cTo") ? tryparse(Int, q["cTo"]) : nothing
    # `cTo` present promotes `c` to a range — the brick-atlas viewer fetches all channels for one
    # brick in one request (KILN_BRICK_PLAN.md → Decision 7). Ordered here, while the two ends
    # are still separate integers, for the same reason as z: Julia normalises a backwards
    # UnitRange to empty. Scalar `c` (no `cTo`) is the flat atlas's path, unchanged.
    c = c1 === nothing ? c0 : min(c0, c1):max(c0, c1)
    z0 = haskey(q, "z") ? tryparse(Int, q["z"]) : nothing
    z1 = haskey(q, "zTo") ? tryparse(Int, q["zTo"]) : nothing
    # `zTo` present promotes the scalar to a range, which is what keeps the z dim (see `read_slab`).
    # Ordered HERE, while the two are still separate integers: `hi:lo` cannot be represented — Julia
    # normalises a backwards `UnitRange` to an empty one — so a swapped pair has to be caught before it
    # becomes a range at all.
    z = z0 === nothing ? nothing :
        (z1 === nothing ? z0 : min(z0, z1):max(z0, z1))
    # x/y always PROMOTE to a range — a single-column tile is not a shape the pan/zoom viewer asks for
    # and `read_slab` for x/y only takes ranges. Absent lo → 0; absent hi → typemax(Int), which
    # `read_slab` clamps to the axis length. Ordered here for the same reason `z` is (a backwards
    # `UnitRange` normalises to empty, so a swapped pair has to be caught before it becomes a range).
    xy_range(lo_key, hi_key) = begin
        lo = haskey(q, lo_key) ? tryparse(Int, q[lo_key]) : nothing
        hi = haskey(q, hi_key) ? tryparse(Int, q[hi_key]) : nothing
        lo === nothing && hi === nothing && return nothing
        lo_i = lo === nothing ? 0            : lo
        hi_i = hi === nothing ? typemax(Int) : hi
        min(lo_i, hi_i):max(lo_i, hi_i)
    end
    xr = xy_range("x", "xTo"); yr = xy_range("y", "yTo")
    # Level defaults to 0 (the highest resolution — every caller before the tile route asks for this).
    # Clamped against the multiscales datasets list so a hand-edited URL cannot reach `open_level`'s
    # KeyError path. `store_pyramid_levels` is metadata-only (JSON on disk); the read is cheap.
    lvl_req = something(tryparse(Int, get(q, "level", "0")), 0)
    level, lvl_err = if isempty(lbl)
        nlvl = something(let l = store_pyramid_levels(zp); l === nothing ? nothing : length(l) end, 1)
        (clamp(lvl_req, 0, nlvl - 1), nothing)
    else
        label_level(zp, lvl_req)
    end
    # A RUNNING segmentation's store has level 0 only — the pyramid is built when the run ends. A
    # zoomed-out view (any big multiplex scan at fit zoom) would get the 409 for the whole run, so the
    # live store answers a level it does not have yet by striding level 0, which is exactly how the
    # pyramid will build it (`live_level_stride`).
    stride = 1
    if lvl_err !== nothing && live_labels
        stride = live_level_stride(zp, lvl_req)
        stride > 1 && ((level, lvl_err) = (lvl_req, nothing))
    end
    if lvl_err !== nothing
        return _slab_json_error(stream, 409, lvl_err)
    end
    enc = get(q, "enc", "identity")

    # A read failure has to arrive as a STATUS, not as an exception. This runs before `startwrite`, so
    # there is still a response to shape — once bytes are on the wire the only thing left is a broken
    # connection, which the client cannot tell from a network blip. An out-of-range `t` or `c` is the
    # ordinary case (a hand-edited URL, a stale slider bound) and answers 400 with the actual bound.
    #
    # The read, the encode AND the response write run on the default thread POOL, not on this
    # connection's task. HTTP.jl runs every handler on its single `:interactive` thread, and
    # `try_serve_slab` is dispatched before `handle_stream`'s own hop — so a blosc decode, a C call that
    # never yields, held that one thread: concurrent brick requests decoded one after another, and every
    # other API call waited behind them. The hop only pays together with BLOSC_NOLOCK (image_render.jl)
    # — under blosc's global lock the pool threads just queue on the mutex
    # (docs/todo/SLAB_READ_PERF_PLAN.md, Decision 1).
    #
    # The WRITE hops too: once reads are cheap (the chunk cache) the response becomes the serial part —
    # HTTP.jl copies the body into its buffer and onto the socket on whichever thread writes, and on the
    # interactive thread every concurrent response took its turn. Writing from the pool thread halved a
    # 16-in-flight brick scrub (Phase 5). Only one task ever touches the stream at a time: this one,
    # while the connection's task waits in `fetch`.
    #
    # Read errors are caught INSIDE the task, before anything is written, so they come back as a
    # status; a failed WRITE (the client went away) propagates — there is no response left to shape —
    # as the IOError itself (`_fetch_unwrapped`), so HTTP.jl logs the disconnect at Debug, not Error.
    r = _fetch_unwrapped(Threads.@spawn begin
        got = try
            t0 = time()
            vol, nx, ny, nz, nc = stride > 1 ?
                read_slab_strided(zp, t, c, stride; z = z, x = xr, y = yr) :
                read_slab(zp, t, c; z = z, x = xr, y = yr, level = level)
            edited && (vol = overlay_label_edits(vol, zp, lbl, level, t; z = z, x = xr, y = yr))
            if !isempty(file_zps)
                vol = UInt32.(vol)
                for (suffix, fz) in file_zps
                    # same box at the same level; a sibling with another geometry is skipped
                    fv = try first(read_slab(fz, t, c; z = z, x = xr, y = yr, level = level)) catch; nothing end
                    fv !== nothing && size(fv) == size(vol) &&
                        compose_label_files!(vol, fv; inside = !Cecelia.is_halo_file(suffix))
                end
            end
            read_ms = round(1000 * (time() - t0); digits = 1)
            comp_ms = 0.0
            zbody = nothing
            if enc == "zstd"
                t1 = time()
                zbody = with_slab_bytes(b -> encode(ZstdEncodeOptions(; compression_level = 1), b), vol)
                comp_ms = round(1000 * (time() - t1); digits = 1)
            end
            (; vol, zbody, nx, ny, nz, nc, bpv = sizeof(eltype(vol)), read_ms, comp_ms)
        catch e
            @error "Slab read failed" zarr = zp t c exception = (e, catch_backtrace())
            e isa BoundsError ? (400, "t/c out of range for this image version") :
                                (500, sprint(showerror, e))
        end
        got isa Tuple && return got
        if got.zbody === nothing
            with_slab_bytes(body -> _write_slab!(stream, body, got, c, level, enc), got.vol)
        else
            _write_slab!(stream, got.zbody, got, c, level, enc)
        end
        nothing
    end)
    r isa Tuple && return _slab_json_error(stream, r...)
    true
end

# The slab's headers and body. `meta` carries the shape and the timings from the read.
function _write_slab!(stream::HTTP.Stream, body::Vector{UInt8}, meta, c, level, enc)
    (; nx, ny, nz, nc, bpv, read_ms, comp_ms) = meta
    HTTP.setheader(stream, "Content-Type"   => "application/octet-stream")
    # X-Slab-Shape: nc,nz,ny,nx when the request has a `cTo` (channels axis is kept), otherwise
    # nz,ny,nx (the legacy scalar-c shape, unchanged for the flat atlas). The client asserts this
    # against `meta`, so a store whose axes are not what we think fails LOUDLY. Silently
    # transposed voxels still render; they just render the wrong thing.
    HTTP.setheader(stream, "X-Slab-Shape"   =>
                   c isa Int ? "$nz,$ny,$nx" : "$nc,$nz,$ny,$nx")
    HTTP.setheader(stream, "X-Slab-Bpv"     => string(bpv))
    # The level actually served after clamping. A hand-edited URL asking level=99 gets the deepest
    # existing level, and the client's cache key needs to match what came back, not what it asked for.
    HTTP.setheader(stream, "X-Slab-Level"   => string(level))
    HTTP.setheader(stream, "X-Server-Read-Ms"     => string(read_ms))
    HTTP.setheader(stream, "X-Server-Compress-Ms" => string(comp_ms))
    HTTP.setheader(stream, "Access-Control-Allow-Origin"   => "*")
    HTTP.setheader(stream, "Access-Control-Expose-Headers" =>
                   "X-Slab-Shape, X-Slab-Bpv, X-Slab-Level, X-Server-Read-Ms, X-Server-Compress-Ms")
    # Slab URLs are content-addressed: every parameter that changes the bytes (t, c, z, zTo, x, xTo,
    # y, yTo, level, enc, labels, files, valueName) is in the query string, so the same URL always returns the
    # same bytes UNTIL the source store is reprocessed. `max-age=3600` lets the browser serve a slab a
    # second time without a round trip — the whole point of a plane switch that returns to a plane you
    # already loaded. Deliberately short: a reprocess would otherwise leave stale bytes cached for the
    # rest of the session (a hard reload clears it either way). Not `immutable` for the same reason.
    HTTP.setheader(stream, "Cache-Control"                 => "private, max-age=3600")
    enc == "zstd" && HTTP.setheader(stream, "Content-Encoding" => "zstd")
    HTTP.setheader(stream, "Content-Length" => string(length(body)))
    HTTP.setstatus(stream, 200)
    HTTP.startwrite(stream)
    write(stream, body)
    nothing
end

# ── Label (segmentation mask) stores ──────────────────────────────────────────────
"""
    compose_label_files!(mask, file) -> mask

Pack one derived label file (a halo, a nucleus) into a base mask in place, as flag bits on the cell
id — the file carries the base's ids, so one u32 can say both which cell and which region
(`docs/todo/MASK_FILE_LAYERS_PLAN.md`, D2):

- file set, base empty → `file_id | LABEL_FILE_OUT_BIT` (the file reaches past the cell: a halo ring)
- file set, base set   → `base_id | LABEL_FILE_IN_BIT` (the file overlaps the cell: a nucleus)

`shaders/label_layers.wgsl` strips both bits for colour, population and pick, and outlines the
flagged region. Several files compose in turn; a voxel keeps the first flag it got.

`inside = false` packs only the part past the cell — for a halo, which is grown FROM the cell, so its
inside repeats the cell (a whole-cell halo would otherwise flag every cell voxel and swallow a
nucleus outline into one region).
"""
function compose_label_files!(mask::AbstractArray{UInt32}, file::AbstractArray; inside::Bool = true)
    flags = LABEL_FILE_IN_BIT | LABEL_FILE_OUT_BIT
    @inbounds for i in eachindex(mask, file)
        f = UInt32(file[i]) & LABEL_ID_MASK
        f == 0 && continue
        b = mask[i]
        (b & flags) != 0 && continue
        inside || b == 0 || continue
        mask[i] = b == 0 ? (f | LABEL_FILE_OUT_BIT) : ((b & LABEL_ID_MASK) | LABEL_FILE_IN_BIT)
    end
    mask
end

"""
    label_file_paths(project_uid, image_uid, value_name, files) -> Vector{Pair{String,String}}

`suffix => store` for the derived files a slab request names — `files` is a comma list of suffixes
(`img_label_files`: `halo`, `nuc`). Unknown suffixes, and files not on disk, are dropped: a stale
toggle draws the base mask, never a 500. Empty for no `files`.
"""
function label_file_paths(project_uid::AbstractString, image_uid::AbstractString,
                          value_name::AbstractString, files::AbstractString)::Vector{Pair{String,String}}
    none = Pair{String,String}[]
    isempty(files) && return none
    want = Set(filter(!isempty, strip.(split(files, ","))))
    isempty(want) && return none
    img, err = _gating_image(project_uid, image_uid)
    err === nothing || return none
    filter(sp -> first(sp) in want, img_label_files(img, value_name))
end

"""
    label_store_path(project_uid, image_uid, value_name) -> (path, err)

The finished label store for one segmentation, through `img_labels_path` — the image-owned accessor —
so this cannot drift from where the tasks write. `err` is a message when the image, the segmentation or
the store on disk is missing; all three are normal states (an unsegmented image has none).

A `labels` value_name can carry SEVERAL files (a base mask and a nuclear one). `img_labels_path` answers
the FIRST, which is the base mask — the one the viewer shows as "(vn) Labels". Serving the others needs the
file to be named, which is a decision for when the client offers them.
"""
function label_store_path(project_uid::AbstractString, image_uid::AbstractString,
                          value_name::AbstractString)
    img, err = _gating_image(project_uid, image_uid)
    err === nothing || return (nothing, "image not found")
    vn = isempty(value_name) ? "" : String(value_name)
    haskey(img.labels, vn) || return (nothing, "no label store named '$vn'")
    zp = img_labels_path(img, vn)
    isdir(zp) || return (nothing, "label store not on disk: $(basename(zp))")
    (zp, nothing)
end

"""
    label_store_dims(label_zp) -> Union{NamedTuple,Nothing}

A mask store's level-0 `(; nX, nY, nZ, nLevels)` from its multiscales metadata (no pixel read);
`nothing` when the store has no readable pyramid. What `api_viewer_meta` reports as `labelDims`, and
what the pick routes compare against the image the viewer is drawing.
"""
function label_store_dims(label_zp::AbstractString)
    lvls = store_pyramid_levels(label_zp)
    (lvls === nothing || isempty(lvls)) && return nothing
    s = first(lvls).shape
    n = length(s)
    n >= 2 || return nothing
    (; nX = s[n], nY = s[n - 1], nZ = n >= 3 ? s[n - 2] : 1, nLevels = length(lvls))
end

"""
    _pick_mask(img, project_uid, image_uid, body) -> (vn, zp, nothing) | (nothing, nothing, (status, json))

The segmentation and mask store a pick (`pick-cell` / `pick-rect`) reads, or the refusal. Two picks
read a mask whose label ids mean nothing in the cell table the selection is written under:

- the ticked mask has NO cell table (`labels` has it, `label_props` doesn't). `_resolve_vn` would fall
  back to the active segmentation and read ITS mask at that pixel — an unrelated cell. Nothing to pick,
  as for a preview mask.
- the mask was segmented on another image version (drift correct, crop): its x/y extent differs from
  the image the viewer draws (`imageNX`/`imageNY`, the meta dims the client renders). `read_slab`
  clamps out-of-range x/y to the edge, so the click would land on a shifted or edge cell. The viewer
  already hides that mask (`labelDimsMismatch`); a client that omits the dims is not checked.

Both refusals are 422 with an `error` the viewer shows; 409 stays "no level at this zoom".
"""
function _pick_mask(img, pu::AbstractString, iu::AbstractString, body::AbstractDict)
    req = _wstr(body, "valueName")
    refuse(msg) = (nothing, nothing, (422, JSON3.write((; error = msg))))
    (!isempty(req) && haskey(img.labels, req) && !haskey(img.label_props, req)) &&
        return refuse("Mask '$req' has no cell table — nothing to pick")
    vn = _resolve_vn(img, req)
    zp, lerr = label_store_path(pu, iu, vn)
    zp === nothing && return (nothing, nothing, (404, JSON3.write((; error = lerr))))
    msg = _mask_version_problem(String(zp), vn, body)
    msg === nothing || return refuse(msg * " — re-segment to pick cells")
    (vn, String(zp), nothing)
end

"""
    _mask_version_problem(label_zp, vn, body) -> Union{String,Nothing}

Why the mask at `label_zp` cannot be read at the viewer's coordinates: it was segmented on another image
version (drift correct, crop), so its x/y extent differs from the image the viewer draws (`imageNX` /
`imageNY` in `body`). `read_slab` clamps out-of-range x/y to the edge, so a read there lands on a shifted
or edge cell. `nothing` when the dims agree or the client sent none.
"""
function _mask_version_problem(label_zp::AbstractString, vn::AbstractString, body::AbstractDict)
    inx, iny = get(body, "imageNX", nothing), get(body, "imageNY", nothing)
    (inx === nothing || iny === nothing) && return nothing
    ld = try label_store_dims(label_zp) catch; nothing end
    (ld === nothing || (ld.nX == _to_int(inx) && ld.nY == _to_int(iny))) && return nothing
    "Mask '$vn' was segmented on another image version " *
        "($(ld.nX)×$(ld.nY) px, this image is $(_to_int(inx))×$(_to_int(iny)))"
end

"""
    label_level(label_zp, lvl_req) -> (level, err)

The level of a MASK store that answers a viewer drawing the image at `lvl_req`. Exact, never clamped
to the mask's own depth: the mask level is read with image-level coordinates, so a clamped read hands a
zoomed-out viewer a full-size mask (a shape-guard failure) and a pick the wrong cell. Every label writer
builds as many levels as its image (`zarr_utils.write_label_pyramid`); `err` names the gap for a store
with fewer, and the caller answers 409 rather than the wrong pixels.
"""
function label_level(label_zp::AbstractString, lvl_req::Integer)
    nlvl = something(let l = store_pyramid_levels(label_zp); l === nothing ? nothing : length(l) end, 1)
    lvl_req < nlvl && return (max(Int(lvl_req), 0), nothing)
    (nlvl - 1, "mask has $nlvl level$(nlvl == 1 ? "" : "s"); the view needs level $lvl_req")
end

"""
    live_level_stride(label_zp, lvl_req) -> Int

The level-0 stride that stands in for pyramid level `lvl_req` of a store a run is still writing: `2^lvl_req`
when the store DECLARES that level (its `.zattrs` lists the whole pyramid from creation) but has not
written it, else 1 (serve nothing new — the caller keeps its 409). Level L of every label pyramid is
`level0[::2^L, ::2^L]` in X/Y (`zarr_utils.write_label_pyramid` → `create_slices_multiscales`), so a
strided read is the level the run will write, pixel for pixel.
"""
function live_level_stride(label_zp::AbstractString, lvl_req::Integer)::Int
    lvl_req > 0 || return 1
    ms = ngff_multiscales(Cecelia.series_base(label_zp))
    isnothing(ms) && return 1
    declared = length(something(get(first(ms), :datasets, nothing), []))
    lvl_req < declared ? 2^Int(lvl_req) : 1
end

"""
    read_slab_strided(zarr_path, t, c, stride; z, x, y) -> (vol, nx, ny, nz, nc)

`read_slab` of a level the store has not written, from level 0: `x`/`y` are in that level's pixels, so
they are scaled up by `stride`, read at full resolution and sampled every `stride`-th pixel in X and Y.
Costs `stride²` times the bytes of a real level read — for the live preview only, where the level
does not exist yet (`live_level_stride`).
"""
function read_slab_strided(zarr_path::AbstractString, t::Int, c::Union{Int,AbstractUnitRange{Int}},
                           stride::Int;
                           z::Union{Int,AbstractUnitRange{Int},Nothing} = nothing,
                           x::Union{AbstractUnitRange{Int},Nothing} = nothing,
                           y::Union{AbstractUnitRange{Int},Nothing} = nothing)
    # saturating: an open-ended range arrives as `typemax(Int)`, which `read_slab` clamps to the store
    up(v) = v === nothing ? nothing :
        (first(v) * stride):(last(v) > typemax(Int) ÷ stride ? typemax(Int) : last(v) * stride)
    vol, _, _, nz, nc = read_slab(zarr_path, t, c; z = z, x = up(x), y = up(y), level = 0)
    idx = ntuple(d -> d <= 2 ? (1:stride:size(vol, d)) : Colon(), ndims(vol))
    sub = vol[idx...]
    sub, size(sub, 1), ndims(sub) >= 2 ? size(sub, 2) : 1, nz, nc
end

"""
    preview_labels_store_path(project_uid, image_uid, value_name) -> (path, err)

The scratch preview labels store for one segmentation. Keyed only on the vn — the worker's convention
is fixed at `<img_labels_dir>/<vn>__preview.ome.zarr`, independent of ccid.json filename registration.

Deliberately NOT `label_store_path`: that helper enforces `haskey(img.labels, vn)`, which excludes a
FIRST-TIME segmentation preview — the exact case preview is most useful for. The scratch store lives
by convention, not by registration.
"""
function preview_labels_store_path(project_uid::AbstractString, image_uid::AbstractString,
                                   value_name::AbstractString)
    img, err = _gating_image(project_uid, image_uid)
    err === nothing || return (nothing, "image not found")
    vn = isempty(value_name) ? "" : String(value_name)
    isempty(vn) && return (nothing, "value_name required")
    # joined onto the labels dir, so it must stay one path component
    Cecelia.value_name_problem(vn) === nothing || return (nothing, "invalid value_name")
    zp = joinpath(img_labels_dir(img), "$(vn)__preview.ome.zarr")
    isdir(zp) || return (nothing, "preview labels store not on disk: $(basename(zp))")
    (zp, nothing)
end

"""
    scratch_layer_store_path(project_uid, image_uid, session, kind, name) -> (path, err)

An agent's scratch layer of `kind` (`"labels"`, `"image"`) for one image (`show_layer` in the scratch
kernel). The image must exist; the path is `Cecelia.scratch_layer_store`'s, which checks the session id
(`valid_uid`), the kind, the name (`value_name_problem`) and that the store resolves inside
`<project>/scratch/`. Chosen by the `scratch` flag, never by matching a segmentation's or a version's name.
"""
function scratch_layer_store_path(project_uid::AbstractString, image_uid::AbstractString,
                                  session::AbstractString, kind::AbstractString, name::AbstractString)
    img, err = _gating_image(project_uid, image_uid)
    err === nothing || return (nothing, "image not found")
    Cecelia.scratch_layer_store(joinpath(projects_dir(), project_uid), session, image_uid, kind, name)
end

"""
    live_labels_store_path(project_uid, image_uid, value_name; live_since = "") -> (path, err)

The staging store a RUNNING segmentation is writing for `value_name` — the base type's store from
`segment_label_files` plus the staging suffix, which is what `segment_live_outputs` declares. Built from
the vn rather than taken from the client, so the query cannot name an arbitrary path; a vn carrying a
path separator is refused for the same reason. Mid-run only level 0 exists (the pyramid is built at
the end); a zoomed-out view is served by striding level 0 (`live_level_stride`).

`live_since` (the task's `started_at`, ISO-8601 UTC) covers a task that keeps running after its
segmentation promoted the store — a composite like `segment.coastalMeasure` measuring for minutes
after its segment step. With the staging store gone, the FINAL store is served if it was written at
or after `live_since` (`store_written_at`): that is this run's output. One written earlier is the
PREVIOUS segmentation — what a re-run's final path holds until it promotes — and stays a 409, as does
any request without `live_since`.
"""
function live_labels_store_path(project_uid::AbstractString, image_uid::AbstractString,
                                value_name::AbstractString; live_since::AbstractString = "")
    vn = String(value_name)
    # joined onto the labels dir, so it must stay one path component
    Cecelia.value_name_problem(vn) === nothing || return (nothing, "invalid value_name")
    img, err = _gating_image(project_uid, image_uid)
    err === nothing || return (nothing, "image not found")
    # the base type's store — `segment_label_files` is the one derivation of label filenames
    base = first(Cecelia.segment_label_files(vn, nothing))
    final = joinpath(img_labels_dir(img), base)
    zp = Cecelia.staging_store_path(final)
    isdir(zp) && return (zp, nothing)
    since = Cecelia.parse_iso_utc(live_since)
    if since !== nothing && isdir(final) &&
       Cecelia.store_written_at(final) >= Dates.datetime2unix(since)
        return (final, nothing)
    end
    (nothing, "no run is writing '$vn'")
end

# ── GET /api/viewer/skeletons ─────────────────────────────────────────────────────
# ?projectUid=&imageUid=&valueName= → {valueName, flat, nSegments, t, plane, type, x0, y0, z0, x1, y1, z1}
#
# A skeleton (`segment.branching`) as line segments, from the polylines its branch table stores
# (`skeleton_segments` — the reader the movie overlay closure uses too, so the viewer and a recording
# draw the same lines). Columnar like `/api/viewer/overlays`, positions in µm, `t` a frame index
# (-1 = every frame), `plane` the plane each draws on (-1 = every plane: Z-flattened on a stack) —
# computed server side so the viewer does not floor µm back into planes and round one low. `type` the
# branch's skan type, which colours the line (`branch_type_colour`). A table written before
# the paths were answers `nSegments = 0` with a note: re-run branching.
const SKELETON_MAX_SEGMENTS = 2_000_000

function api_viewer_skeletons(req::HTTP.Request)
    q  = HTTP.queryparams(HTTP.URI(req.target))
    img, err = _gating_image(get(q, "projectUid", ""), get(q, "imageUid", ""))
    err === nothing || return err
    vn = get(q, "valueName", "")
    isempty(vn) && return 400, JSON3.write((; error = "valueName is required"))
    segs = try
        skeleton_segments(img, vn)
    catch e
        @warn "viewer skeletons: unreadable" value_name = vn exception = e
        return 500, JSON3.write((; error = "could not read the skeleton '$vn': $(sprint(showerror, e))"))
    end
    empty = (; valueName = vn, flat = false, nSegments = 0, t = Int[], plane = Int[], type = Int[], x0 = Float32[], y0 = Float32[],
               z0 = Float32[], x1 = Float32[], y1 = Float32[], z1 = Float32[])
    segs === nothing && return 200, JSON3.write(merge(empty, (; note = "no branch lines; re-run branching")))
    n = length(segs)
    n > SKELETON_MAX_SEGMENTS && return 413, JSON3.write((;
        error = "$n skeleton segments is past the limit of $SKELETON_MAX_SEGMENTS"))
    sz = first(img_physical_sizes(img))
    ux, uy, uz = (Float32(physical_size_for_axis(sz, a)) for a in (:x, :y, :z))
    200, JSON3.write((; valueName = vn, flat = segs.flat, nSegments = n, t = segs.t, plane = segs.plane,
                        type = segs.type, x0 = segs.x0 .* ux, y0 = segs.y0 .* uy, z0 = segs.z0 .* uz,
                        x1 = segs.x1 .* ux, y1 = segs.y1 .* uy, z1 = segs.z1 .* uz))
end

# ── GET /api/viewer/spatial-graphs ────────────────────────────────────────────────
# ?projectUid=&imageUid=&suffix=[&t=] → {suffix, flat, nSegments, nTotal, tLo, tHi, t, plane, x0, y0, z0,
#                                        x1, y1, z1, nCrossFrame, nUnplaced, stale, note?, vns, aVn, aLabel, bVn, bLabel}
#
# A neighbour graph (`spatialAnalysis.cellNeighbours`) as line segments, one per edge, centroid to
# centroid — or, for a fixed-window graph, one per tile border (cells ""/-1, `flat` through a stack) (`spatial_graph_segments` — the reader the movie overlay closure uses too). The skeleton
# route's shape and units: µm, `t` a frame index (-1 = every frame), `plane` computed server side.
# Edges it cannot draw are counted, never dropped silently: `nCrossFrame` (a graph pooled over time
# joining two frames) and `nUnplaced` (a cell no longer in its table); `stale` = a mask store newer
# than the graph, whose labels may name other cells now. `note` says every one that applies.
#
# With `t`: only frames `tLo..tHi` around `t` (plus the every-frame lines), as many as fit in
# `GRAPH_WINDOW_SEGMENTS` (`spatial_graph_window`) — a time-lapse Delaunay graph runs to millions of
# edges, which no one reply carries. The viewer asks again once its frame leaves the window. `tLo`/`tHi`
# null = every frame is in. `nTotal`: the whole graph's edges. The placed graph is held between
# requests (`spatial_graph_frames`), so a new window is a slice, not a re-read.
const GRAPH_WINDOW_SEGMENTS = 200_000

function api_viewer_spatial_graphs(req::HTTP.Request)
    q  = HTTP.queryparams(HTTP.URI(req.target))
    img, err = _gating_image(get(q, "projectUid", ""), get(q, "imageUid", ""))
    err === nothing || return err
    sfx = get(q, "suffix", "")
    isempty(sfx) && return 400, JSON3.write((; error = "suffix is required"))
    tq = get(q, "t", "")
    t = isempty(tq) ? nothing : tryparse(Int, tq)
    !isempty(tq) && (t === nothing || t < 0) && return 400, JSON3.write((; error = "t must be a frame index"))
    f = try
        spatial_graph_frames(img, sfx)
    catch e
        @warn "viewer spatial graph: unreadable" suffix = sfx exception = e
        return 500, JSON3.write((; error = "could not read the neighbour graph '$sfx': $(sprint(showerror, e))"))
    end
    f === nothing && return 404, JSON3.write((; error = "no neighbour graph '$sfx' on this image"))
    g = f.g
    win = t === nothing ? nothing : spatial_graph_window(f.by_t, t, GRAPH_WINDOW_SEGMENTS)
    ix = win === nothing ? (1:length(g)) :
         sort!(reduce(vcat, (get(f.by_t, k, Int[]) for k in (-1, win[1]:win[2]...)); init = Int[]))
    n = length(ix)
    n > SKELETON_MAX_SEGMENTS && return 413, JSON3.write((;
        error = win === nothing ? "$n graph edges is past the limit of $SKELETON_MAX_SEGMENTS" :
                                  "frame $t alone has $n graph edges, past the limit of $SKELETON_MAX_SEGMENTS"))
    s = g.segs
    sz = first(img_physical_sizes(img))
    ux, uy, uz = (Float32(physical_size_for_axis(sz, a)) for a in (:x, :y, :z))
    notes = String[]
    g.n_unplaced > 0 && push!(notes, "$(g.n_unplaced) edges not drawn: cells missing from their table")
    g.stale && push!(notes, "segmented again since the graph was built; re-run the graph")
    g.n_cross_frame > 0 && push!(notes, "$(g.n_cross_frame) edges join two frames and are not drawn")
    note = isempty(notes) ? nothing : join(notes, "; ")
    # each segment's two cells, `(vns[aVn + 1], aLabel)` — what "only between shown populations" matches
    a_vn = g.a_vn[ix]; b_vn = g.b_vn[ix]
    vns = unique(vcat(a_vn, b_vn))
    vix = Dict(v => i - 1 for (i, v) in enumerate(vns))
    200, JSON3.write((; suffix = sfx, flat = s.flat, nSegments = n, nTotal = length(g),
                        tLo = win === nothing ? nothing : win[1], tHi = win === nothing ? nothing : win[2],
                        t = s.t[ix], plane = s.plane[ix],
                        x0 = s.x0[ix] .* ux, y0 = s.y0[ix] .* uy, z0 = s.z0[ix] .* uz,
                        x1 = s.x1[ix] .* ux, y1 = s.y1[ix] .* uy, z1 = s.z1[ix] .* uz,
                        nCrossFrame = g.n_cross_frame, nUnplaced = g.n_unplaced, stale = g.stale, note,
                        vns, aVn = [vix[v] for v in a_vn], aLabel = g.a_label[ix],
                        bVn = [vix[v] for v in b_vn], bLabel = g.b_label[ix]))
end

# ── GET /api/viewer/region-edges ──────────────────────────────────────────────────
# ?projectUid=&imageUid=&suffix= → {suffix, flat, nSegments, t, plane, x0, y0, z0, x1, y1, z1}
#
# A region's boundary (`spatialAnalysis.regionEdge`) as line segments (`region_edge_segments` — the
# reader the movie overlay closure uses too). The skeleton route's shape and units: µm, `t` a frame
# index (-1 = every frame), `plane` computed when the run wrote the lines.
function api_viewer_region_edges(req::HTTP.Request)
    q  = HTTP.queryparams(HTTP.URI(req.target))
    img, err = _gating_image(get(q, "projectUid", ""), get(q, "imageUid", ""))
    err === nothing || return err
    sfx = get(q, "suffix", "")
    isempty(sfx) && return 400, JSON3.write((; error = "suffix is required"))
    s = try
        region_edge_segments(img, sfx)
    catch e
        @warn "viewer region edge: unreadable" suffix = sfx exception = e
        return 500, JSON3.write((; error = "could not read the region edge '$sfx': $(sprint(showerror, e))"))
    end
    # saved, but drawn from a segmentation that no longer has its distances
    s === nothing && sfx in img_region_edge_suffixes(img) && return 404, JSON3.write((;
        error = "the saved outline isn't of the segmentation that has the distances now. Run Distance to region edge again"))
    s === nothing && return 404, JSON3.write((; error = "no region edge '$sfx' on this image"))
    n = length(s)
    n > SKELETON_MAX_SEGMENTS && return 413, JSON3.write((;
        error = "$n boundary segments is past the limit of $SKELETON_MAX_SEGMENTS"))
    sz = first(img_physical_sizes(img))
    ux, uy, uz = (Float32(physical_size_for_axis(sz, a)) for a in (:x, :y, :z))
    200, JSON3.write((; suffix = sfx, flat = s.flat, nSegments = n, t = s.t, plane = s.plane,
                        x0 = s.x0 .* ux, y0 = s.y0 .* uy, z0 = s.z0 .* uz,
                        x1 = s.x1 .* ux, y1 = s.y1 .* uy, z1 = s.z1 .* uz))
end

# ── GET /api/viewer/overlays ──────────────────────────────────────────────────────
# ?projectUid=&imageUid=&valueName=&popType=flow&colourBy=&part= →
#   {nCells, axes, hasT, cells: {label, t, x, y, z, track}, pops: [...],
#    colourColumns: [...], colourBy, values, trackStamp}
# `part=pops` → {pops, valueName, popType} alone (after a gate write; see below).
#
# Everything the browser viewer needs to draw the h5ad-derived overlays the legacy viewer drew: per-cell
# centroids, population membership, track ids, and one optional per-cell column to colour by
# (WEB_VIEWER_PLAN.md → P3).
#
# ONE REQUEST FOR THE WHOLE MOVIE, not one per timepoint, and the measurement is why. The largest cell
# table in the dev projects is 98,610 cells (`WIaUjL/p6t4mC/Tcell`); the typical one is 6,547. At five
# f32 columns that is 2.0 MB and 0.13 MB — comparable to a SINGLE 2D slab (8.8 MB), so the client
# fetches once per (image, value_name) and filters by t locally. That is the whole reason P3 needed no
# caching story of its own, and it was measured before the route was written rather than after.
#
# COLUMNAR, NOT PER-CELL OBJECTS. `{label: [...], x: [...]}` is ~5x smaller as JSON than
# `[{label:…, x:…}, …]` and lands in a `Float32Array` with one pass; a per-cell object array would also
# be ~40% of the parse time on the 98k case. If a dataset ever arrives that makes even this too big, the
# shape is already the one a binary body would have — see the note in the plan.
#
# MEMBERSHIP COMES FROM `resolve_pops`, the same cached resolver that feeds the legacy points layers
# (`api_viewer_show_populations`). Not a second membership path: pop membership is gating-engine
# business, it is cached against the gating-map and h5ad mtimes, and a viewer that computed its own
# would be a second answer to "which cells are in /A" that could disagree with the plots.
#
# Coordinates are in **µm**, through `scale_centroids!` — the one pixel→µm conversion for centroids, so
# the overlay lands in the same space as `extentUm` and nothing has to rescale it. `t` is deliberately
# NOT scaled: it stays a frame index, which is what the client filters on and what the column means on
# disk.
#
# µm COORDINATES GO OUT AS Float32. A Float64 µm value prints as ~18 JSON characters
# ("587.2083129882812"); a Float32 as ~8 ("587.2083"). The client lands them in a `Float32Array`, so
# nothing it could see is lost — and that is why it is Float32 and NOT decimal rounding: rounding to
# 0.01 µm moved z by up to 0.005 µm, and on a z step like 0.6918 µm that pushed ~45% of single-plane
# cells past `zPlaneOf`'s 1e-3 snap and onto the plane below (RESULT-REVIEW result-4f7d8a2c). Float32 is
# also what `/skeletons` and `/spatial-graphs` already send.
#
# THE CAP IS WHOLE-MOVIE CELL ROWS, and it was first set (300k) with no measurement behind it. The first
# real dataset past it (2026-11-23, KiTRYL/xipvLh/Bcells) was 608,144 rows — but 181 frames of ~3,400
# cells, which the viewer draws one frame at a time. Measured on synthetic payloads in this shape (node
# JSON.parse + Float32Array, laptop): 608k rows = 48 MB / 173 ms at Float64, 33 MB / 112 ms at Float32;
# 3M rows = 167 MB / 0.6 s at Float32. Past 3M the one-shot request stops being the right shape (fetch
# per frame, or a binary body) rather than a number to raise again.
const OVERLAY_MAX_CELLS = 3_000_000

# The payload's populations, from the cached resolver. An image with no gating map answers an empty list
# rather than an error — an unsegmented or ungated image is a normal state, not a failure.
# `hasTracks` is a DATA fact ("does this pop hold any tracked cells right now") emitted alongside the
# typed `isTrack` flag ("was this pop authored as a track-family pop"). The WebGPU viewer treats a pop as
# ribbon-drawable when `isTrack || hasTracks` — see MULTI_POP_TRACKING_PLAN.md Decision 2 + P3.
# `uid` carried so the client can pair each pop with its authored `cells.trackSource` rows
# (MULTI_POP_TRACKING_ORPHANS_PLAN.md → attribution).
function _viewer_payload_pops(img, pt, vn)
    try
        [(; path = p.path, name = p.name, colour = p.colour, uid = p.uid, show = p.show,
            isTrack = p.is_track, hasTracks = get(p, :has_tracks, false),
            run = get(p, :run, ""), runAt = get(p, :run_at, ""), labels = p.labels)
         for p in resolve_pops(img, pt; value_name = vn)]
    catch e
        @warn "viewer overlays: populations unavailable" value_name = vn exception = e
        []
    end
end

# `{colours: {value => hex}, groups: [{name, colour}]}` for a cluster column's cluster populations on
# segmentation `vn` (`cluster_pop_colours`; `track` = a track-table column), named as the run names
# them (`Cecelia.cluster_run_names`), or `nothing` when no population claims an id. Groups in the ids'
# order, one per population name.
function _viewer_value_groups(img, column::AbstractString, vn::AbstractString; track::Bool)
    colours = cluster_pop_colours(img, column, vn; track)
    isempty(colours) && return nothing
    pt = Cecelia.cluster_column_pop_type(column, track ? :track : :cell)
    names = Cecelia.cluster_run_names(Cecelia.ClusterNames(), img, vn, pt, column)
    seen = Set{String}(); groups = NamedTuple{(:name, :colour),Tuple{String,String}}[]
    for k in sort(collect(keys(colours)); by = k -> category_sort_key(something(tryparse(Float64, k), k)))
        nm = get(names, k, k)
        nm in seen && continue
        push!(seen, nm); push!(groups, (; name = nm, colour = colours[k]))
    end
    (; colours, groups)
end

function api_viewer_overlays(req::HTTP.Request)
    q  = HTTP.queryparams(HTTP.URI(req.target))
    pu = get(q, "projectUid", ""); iu = get(q, "imageUid", "")
    img, err = _gating_image(pu, iu)
    err === nothing || return err
    _has_label_props(img) ||
        return 200, JSON3.write((; nCells = 0, axes = String[], hasT = false,
                                   cells = (;), pops = [], colourColumns = String[],
                                   colourBy = nothing, values = nothing,
                                   note = "not segmented"))
    vn  = _resolve_vn(img, get(q, "valueName", ""))
    pt  = get(q, "popType", "flow")
    cby = get(q, "colourBy", "")
    # `part=pops`: the populations alone. A gate write changes membership, never the cells — so the
    # viewer, which already holds this (segmentation, pop type)'s cells, asks only for these after
    # one (`utils/viewer/overlayTick.ts`). On a 608k-cell movie that is 12 of 42 MB, and no table read.
    get(q, "part", "") == "pops" &&
        return 200, JSON3.write((; pops = _viewer_payload_pops(img, pt, vn), valueName = vn, popType = pt))

    try
        lp   = label_props(img; value_name = vn)
        obs  = col_names(lp; data_type = :obs)
        # Ask for centroids, the track id, its authoring source, and the colour column in ONE read.
        # `select_cols` pushes the selection into the file, so an unwanted 300-column feature matrix is
        # never materialised. `track_source` (MULTI_POP_TRACKING_ORPHANS_PLAN.md → P1) is what lets the
        # client draw a per-pop ribbon that includes only the cells THIS pop authored, not the cells
        # that happen to share labels with a sibling pop's tracking run — see the payload's
        # `cells.trackSource` field and the frontend `filterPayloadByTrackSource` helper.
        extra = String[]
        ("track_id"     in obs) && push!(extra, "track_id")
        ("track_source" in obs) && push!(extra, "track_source")
        # a result column or a marker by name (`CD4`, `af_CD4`) — whatever the read can resolve
        (!isempty(cby) && !isempty(selectable_cols(lp, [cby]))) && push!(extra, String(cby))
        # …or a track clustering, each cell its track's value (`_add_track_colour_col!`)
        tv = isempty(cby) ? nothing : _track_colour_values(img, vn, cby)
        view_centroid_cols(lp; order = [:x, :y, :z])
        isempty(extra) || select_cols(lp, extra)
        df = _add_track_colour_col!(as_df(lp), tv, cby)
        # which tracks these are, from the same read: the viewer lays waiting edits on them only when the edits were
        # made on the same ones (`_shown_tracks`, track_edits_api.jl). Null when no cell was ever tracked.
        stamp = hasproperty(df, :track_id) && hasproperty(df, :centroid_t) && !isempty(track_ids_present(df)) ? track_stamp(df) : nothing
        # `size(df, 1)` and `hasproperty`, never `nrow`/`names` — `api/` does not import DataFrames, and
        # a test enforces it (those two would dispatch to Base and fail at runtime, not at load).
        n  = size(df, 1)
        has(c) = hasproperty(df, Symbol(c))
        n > OVERLAY_MAX_CELLS && return 413, JSON3.write((;
            error = "$n cells is past the overlay limit of $OVERLAY_MAX_CELLS — " *
                    "the JSON payload would be too large to parse in the browser"))
        scale_centroids!(df, img)                  # pixels → µm, per axis; `centroid_t` untouched

        axes = String[a for a in ("x", "y", "z") if has("centroid_$a")]
        # EVERY COORDINATE ARRAY IS FINITE, and the rows that cannot be are dropped here rather than
        # encoded. There is no sentinel available: JSON has no NaN literal (JSON3 refuses to write one
        # at all), and `null` is worse than useless in a coordinate array because `Float32Array.from`
        # turns it into 0 — a cell drawn at the origin instead of not drawn. A cell with no centroid is
        # not drawable, so it is not sent; `nDropped` says how many, because silently shipping fewer
        # cells than the table holds is the kind of thing that reads as a segmentation problem.
        fin(v) = !ismissing(v) && isfinite(Float64(v))
        need = vcat(String["centroid_$a" for a in axes], has("centroid_t") ? ["centroid_t"] : String[])
        idx = findall(_finite_rows(df, need))
        # Column at a time through the `_col_*` barriers (overlay_author.jl, by `_finite_rows`) — never
        # per-cell `df[i, name]`, which is untyped and looks the column up on every call.
        C(name) = getproperty(df, Symbol(name))
        col(name) = has(name) ? _col_f64(C(name), idx) : Float64[]
        ucol(name) = has(name) ? _col_f32(C(name), idx) : Float32[]   # µm axes only — see the Float32 note above `OVERLAY_MAX_CELLS`
        # "" rather than null for "no track source": one sentinel the client tests, and it stays a
        # String[] so JSON3 serialises it without missings. Both "no track_id column" AND "column
        # present but this cell wasn't authored (missing/NaN/empty)" collapse to "" — the reader rule
        # is the same in both cases (see `filterPayloadByTrackSource`: an empty source is treated as
        # legacy/everyone's, matching Julia's `_pop_has_authored_tracks`).
        ts_col(v::AbstractVector) = String[(x = v[i]; (ismissing(x) || x === nothing) ? "" : String(x)) for i in idx]
        trk_col(v::AbstractVector) = Int[(x = v[i]; (!fin(x) || Float64(x) <= 0) ? -1 : Int(x)) for i in idx]
        cells = (; label = _col_int(C("label"), idx),
                   t     = col("centroid_t"),
                   x     = ucol("centroid_x"), y = ucol("centroid_y"), z = ucol("centroid_z"),
                   # -1 rather than 0/NaN for "not tracked": one sentinel the client tests, and it stays
                   # an integer, so it survives JSON without a float's rounding question.
                   track = has("track_id") ? trk_col(C("track_id")) : Int[],
                   trackSource = has("track_source") ? ts_col(C("track_source")) : String[])

        pops = _viewer_payload_pops(img, pt, vn)

        # A missing colour value IS meaningful — a cell that was not measured — so it is sent as
        # `null` rather than dropped. NaN has to become null too: it is what a float column actually
        # carries for "no value" (`live.cell.speed` on a cell's first frame), and JSON3 throws on it.
        # `colourBy` echoes back only when it was HONOURED, never the name that was asked for. A saved
        # view naming a column that has since gone must come back as "no colour-by" rather than as a
        # colour-by with no values — the client cannot tell those apart from the request.
        used = (!isempty(cby) && has(cby)) ? String(cby) : nothing
        val_col(v::AbstractVector) = Any[(x = v[i]; (ismissing(x) || (x isa Real && !isfinite(Float64(x)))) ?
                                          nothing : x) for i in idx]
        vals = used === nothing ? nothing : val_col(C(used))

        # WHICH KIND OF COLUMN decides how the client colours it — a palette per level, or a ramp over a
        # range — and that question is already answered ONCE, by `_is_categorical_col`. It is not a
        # one-liner: strings are categorical, any fractional value makes a column continuous, a small
        # integer level set is a code set, and there are name carve-outs both ways (`clusters.*` is
        # always categorical however many levels; `min_distance#`/`contact#` are quantities even when
        # stored as 0/1). Re-deriving that in TypeScript would be a second answer that disagrees with
        # the plots about the same column, which is the class of bug this codebase keeps paying for.
        # Reaching for the underscore name is deliberate: same rule, one owner.
        # The levels (categorical) or the range (numeric) the client maps onto — computed here for the
        # same reason, so the legend agrees with what a plot of this column would show. The movie
        # reads a column's scale through the same `_cb_scale_of`.
        scale = used === nothing ? nothing : _cb_scale_of([vals], used; kind_col = df[!, used],
                                                          feature = tv === nothing && !(used in obs))
        # `track`: a track id, each cell its ribbon's colour (`track_id_colour`, the viewer's `trackIdHex`)
        kind = scale === nothing ? nothing : scale.track ? "track" : (scale.continuous ? "numeric" : "categorical")
        levels = kind == "categorical" ? scale.levels : nothing
        range_ = (kind == "numeric" && scale.range !== nothing) ? collect(scale.range) : nothing
        # A cluster column with cluster populations draws the populations' colours (an id in none = no
        # value), as the movie does (`_cb_groups`); `valueGroups` names them for the legend.
        grp = kind == "categorical" ? _viewer_value_groups(img, used, vn; track = tv !== nothing) : nothing
        200, JSON3.write((; nCells = length(idx), nDropped = n - length(idx),
                            axes, hasT = has("centroid_t"), cells, pops,
                            colourColumns = obs, colourBy = used, valueKind = kind,
                            valueLevels = levels, valueRange = range_,
                            valueColours = grp === nothing ? nothing : grp.colours,
                            valueGroups = grp === nothing ? nothing : grp.groups,
                            values = vals, valueName = vn, popType = pt, trackStamp = stamp))
    catch e
        500, JSON3.write((; error = sprint(showerror, e)))
    end
end

# ── GET /api/viewer/pop-types ─────────────────────────────────────────────────────
# ?projectUid=&imageUid= → {popTypes: [...], tracked}: the stored pop types with at least one population
# on any of the image's segmentations, and whether any segmentation has a `track_id` column (the
# cell-track ribbons switch needs both), plus `orphanTracks` — per segmentation, the tracks whose population was
# deleted, by its last path. The "On the image" switches show only these — `/overlays` fetches only
# the types switched ON, so it cannot say which exist. Names only: map files are read, no membership is
# evaluated, so the viewer refetches it with every overlay reload (gate write, task finish).
function api_viewer_pop_types(req::HTTP.Request)
    q  = HTTP.queryparams(HTTP.URI(req.target))
    img, err = _gating_image(get(q, "projectUid", ""), get(q, "imageUid", ""))
    err === nothing || return err
    try
        vns = img_value_names(img)
        present = String[pt for pt in STORED_POP_TYPES if any(vn -> has_stored_pops(img, vn, pt), vns)]
        # `is_tracked` reads only the obs column list; an unreadable table counts as untracked, not
        # as a failed answer.
        tracked = any(vn -> try is_tracked(img; value_name = vn) catch; false end, vns)
        # tracks no population can draw because the one that made them is gone — the Tracks section
        # names it instead of saying "turn tracks on" (`orphan_track_sources`). Cached on the table,
        # so a gate write re-reads only the map.
        orphanTracks = [(; valueName = vn, path = o.path, cells = o.cells)
                        for vn in vns
                        for o in (try orphan_track_sources(img, vn) catch; NamedTuple[] end)]
        200, JSON3.write((; popTypes = present, tracked, orphanTracks))
    catch e
        500, JSON3.write((; error = sprint(showerror, e)))
    end
end

# ── Per-image viewer layer props (PY) ─────────────────────────────────────────────
# The WebGPU viewer's autosaved per-image view state: contrast/colormap per channel, camera, T/Z.
# Written to the SAME file the legacy autosave writes to (`<task_dir>/data/<basename(zarr)>.json`), so
# animation-card snapshots stay portable across the two viewers. Format is a superset of the legacy shape's
# schema: `camera`/`dims`/`layers` mirror what `capture_view_state` writes (so a movie recorder that
# reads the file keeps working), and a `webgpu` sub-block carries the round-trippable native state
# (channel index, orbit-camera pose, mode, zPlane, zRange) that the legacy schema cannot represent.
#
# See docs/todo/VIEWER_CONTROLS_SPLIT_PLAN.md → PY.
_viewer_props_path(task_dir::AbstractString, zarr_path::AbstractString) =
    joinpath(task_dir, "data", basename(zarr_path) * ".json")

# ── GET /api/viewer/props ─────────────────────────────────────────────────────────
# Returns the saved viewState JSON for this image version, or 404 when nothing was saved yet.
function api_viewer_props_get(req::HTTP.Request)
    q  = HTTP.queryparams(HTTP.URI(req.target))
    pu = get(q, "projectUid", ""); iu = get(q, "imageUid", "")
    vn = get(q, "valueName", ""); vnn = isempty(vn) ? nothing : vn
    vv = get(q, "version", "");   vvn = isempty(vv) ? nothing : vv
    zp, td, err = resolve_image_version(pu, iu, vnn; version = vvn)
    err === nothing || return 404, JSON3.write((; error = err))
    p = _viewer_props_path(td, zp)
    isfile(p) || return 404, JSON3.write((; error = "No saved viewer props"))
    try
        200, Cecelia._read_state_text(p)
    catch e
        500, JSON3.write((; error = sprint(showerror, e)))
    end
end

# ── POST /api/viewer/props ────────────────────────────────────────────────────────
# Body: `{projectUid, imageUid, valueName?, viewState}`. Written atomically so a crash mid-write
# leaves the previous save intact (not a truncated file). Called on any relevant viewer state change
# through the frontend's debouncedSave scheduler — one write per settle, not per input event.
function api_viewer_props_post(body_bytes::Vector{UInt8})
    body = JSON3.read(body_bytes, Dict{String,Any})
    pu = _wstr(body, "projectUid")
    iu = _wstr(body, "imageUid")
    vnr = get(body, "valueName", nothing)
    vnn = (vnr === nothing || (vnr isa AbstractString && isempty(vnr))) ? nothing : String(vnr)
    vvr = get(body, "version", nothing)
    vvn = (vvr === nothing || (vvr isa AbstractString && isempty(vvr))) ? nothing : String(vvr)
    zp, td, err = resolve_image_version(pu, iu, vnn; version = vvn)
    err === nothing || return 404, JSON3.write((; error = err))
    vs = get(body, "viewState", nothing)
    vs === nothing && return 400, JSON3.write((; error = "viewState missing"))
    try
        p = _viewer_props_path(td, zp)
        mkpath(dirname(p))
        write_json_atomic(p, vs)
        200, JSON3.write((; ok = true, path = p))
    catch e
        500, JSON3.write((; error = sprint(showerror, e)))
    end
end

# ── POST /api/viewer/pick-cell (P8) ───────────────────────────────────────────────
# Click a cell in the WebGPU viewer → transient population highlighted on the gating plots.
# Writes into the pick-selection registry (`gating_api.jl` → *Pick-selection registry*) which
# feeds the linked-brushing pop — same JSON tree, same broadcast, same colour, no client-side
# gating store changes needed.
#
# Body: {projectUid, imageUid, valueName, popType, t, z, x, y, mode?}
#   x, y are IMAGE PIXEL indices (0-based), computed client-side by `screenToImagePx`.
#   z is the plane the click landed on; t is the current timepoint.
#   mode = 'replace' (default) — the new label REPLACES the current selection. Ergonomic default
#          for pointer picking: click a cell to see it, click another to swap. Multi-select is a
#          shift-click follow-up (`mode='add'` / `mode='toggle'`), not shipped in this pass.
#
# Response: {label, cellUid?, nSelected}. `label = 0` when the click landed on background — the
# response is still 200; the selection is unchanged.
function api_viewer_pick_cell(body_bytes::Vector{UInt8})
    body = JSON3.read(body_bytes, Dict{String,Any})
    pu   = _wstr(body, "projectUid")
    iu   = _wstr(body, "imageUid")
    pt   = _wstr(body, "popType", "flow")
    img, err = _gating_image(pu, iu)
    err === nothing || return err
    # Which mask on disk. `label_store_path` answers the base mask for that segmentation — the
    # same one rendered by the WebGPU viewer's mask slot. `_pick_mask` refuses a mask with no cell
    # table or from another image version.
    vn, zp, perr = _pick_mask(img, pu, iu, body)
    perr === nothing || return perr
    tint = _to_int(get(body, "t", 0))
    zint = _to_int(get(body, "z", 0))
    xint = _to_int(get(body, "x", 0))
    yint = _to_int(get(body, "y", 0))
    # `level` matches the LOD the viewer is DISPLAYING (client sends `slabLevel.value`). Label
    # downsampling is nearest, so reading L0 while the user sees L1 picks a NEIGHBOUR of the visible
    # cell — reads as "the wrong cell was highlighted".
    lvl, lvl_err = label_level(String(zp), _to_int(get(body, "level", 0)))
    lvl_err === nothing || return 409, JSON3.write((; error = lvl_err))
    label = try
        vol, _, _, _ = read_slab(String(zp), tint, 0; z = zint, x = xint:xint, y = yint:yint, level = lvl)
        vol = overlay_label_edits(vol, zp, vn, lvl, tint; z = zint, x = xint:xint, y = yint:yint)
        Int(first(vol))
    catch e
        return 500, JSON3.write((; error = "pick read failed: " * sprint(showerror, e)))
    end
    # Label 0 is background. Report and leave the selection alone — resetting on a background
    # click would surprise the user who missed a cell by one pixel.
    label == 0 && return 200, JSON3.write((; label = 0, nSelected = 0))
    mode = _wstr(body, "mode", "replace")
    cur  = something(_get_pick_selection(img._dir, vn), Int[])
    labs = if mode == "add"
        label in cur ? cur : vcat(cur, label)
    elseif mode == "toggle"
        label in cur ? filter(!=(label), cur) : vcat(cur, label)
    else
        Int[label]
    end
    _set_pick_selection!(img._dir, vn, labs)
    m = load_pop_tree(img; value_name = vn, pop_type = pt)
    _inject_pick_pop!(m, img)
    _broadcast_pop_tree(pu, iu, vn, pt, m, img)
    200, JSON3.write((; label, nSelected = length(labs)))
end

# ── POST /api/viewer/peek (cursor readout) ────────────────────────────────────────
# The viewer's opt-in cursor readout: what is under the pointer, read-only — pick-cell without the
# selection write. Body:
#   projectUid, imageUid, valueName (the IMAGE version drawn), t, z,
#   x, y        — LEVEL-0 pixel: every channel's intensity is read there, so the readout is the stored
#                 value, not the downsampled level on screen;
#   labels      — the mask drawn (optional; omitted for a preview / live mask, which has no cell ids
#                 worth naming yet), read at
#   lx, ly, level — the pixel of the LEVEL the viewer displays, the same discipline as pick-cell, so the
#                 id named is the cell drawn there;
#   imageNX, imageNY — the dims drawn, to refuse a mask from another image version.
# → {values: [one per channel], label: Int | null, labelNote: String | null}. A mask that cannot be read
# here leaves `label` null and says why in `labelNote`; the intensities still answer.
function api_viewer_peek(body_bytes::Vector{UInt8})
    body = JSON3.read(body_bytes, Dict{String,Any})
    pu = _wstr(body, "projectUid")
    iu = _wstr(body, "imageUid")
    vn = _wstr(body, "valueName")
    zp, _, err = resolve_image_version(pu, iu, isempty(vn) ? nothing : vn)
    err === nothing && zp !== nothing || return 404, JSON3.write((; error = something(err, "Image not found")))
    t, z = _to_int(get(body, "t", 0)), _to_int(get(body, "z", 0))
    x, y = _to_int(get(body, "x", 0)), _to_int(get(body, "y", 0))
    values = try
        # every channel at once: `c` as a range is clamped to the store, so 0:typemax reads them all
        vol, _, _, _ = read_slab(String(zp), t, 0:typemax(Int16); z = z, x = x:x, y = y:y, level = 0)
        Float64.(vec(vol))
    catch e
        return 500, JSON3.write((; error = "peek read failed: " * sprint(showerror, e)))
    end
    label, note = _peek_label(pu, iu, body, t, z)
    200, JSON3.write((; values, label, labelNote = note))
end

"""
    _peek_label(project_uid, image_uid, body, t, z) -> (label | nothing, note | nothing)

The cell id of mask `body["labels"]` at the displayed level's pixel (`lx`, `ly`, `level`), or why there
is none to name. Background is `0`, a real answer.
"""
function _peek_label(pu::AbstractString, iu::AbstractString, body::AbstractDict, t::Int, z::Int)
    lvn = _wstr(body, "labels")
    isempty(lvn) && return (nothing, nothing)
    lzp, lerr = label_store_path(pu, iu, lvn)
    lzp === nothing && return (nothing, lerr)
    msg = _mask_version_problem(String(lzp), lvn, body)
    msg === nothing || return (nothing, msg)
    lvl, lvl_err = label_level(String(lzp), _to_int(get(body, "level", 0)))
    lvl_err === nothing || return (nothing, lvl_err)
    lx, ly = _to_int(get(body, "lx", 0)), _to_int(get(body, "ly", 0))
    vol, _, _, _ = read_slab(String(lzp), t, 0; z = z, x = lx:lx, y = ly:ly, level = lvl)
    vol = overlay_label_edits(vol, lzp, lvn, lvl, t; z = z, x = lx:lx, y = ly:ly)
    (Int(first(vol)), nothing)
end

# ── POST /api/viewer/pick-rect (P8 rectangle drag) ────────────────────────────────
# Drag a rectangle in the viewer → all cells whose mask intersects that XY box at (t, z) become the
# transient population. Same registry / broadcast path as `api_viewer_pick_cell`, so the two share
# the linked-brushing pop and can compose (a rect drag then a shift+click adds one more cell).
#
# Body: {projectUid, imageUid, valueName, popType, t, z, x1, y1, x2, y2, mode?, zLo?, zHi?}
#   (x1, y1) / (x2, y2) are the low/high corners in IMAGE PIXEL coords (client normalises before
#   POST). z is the plane the rect was drawn on. When BOTH `zLo` and `zHi` are supplied (`slice`
#   scope in the gating store's cell-selection tools), the read spans that inclusive z-range
#   instead of a single plane — the multi-plane path CellSelectionTools' "Z ±N" writes into. When
#   they are absent, the reader reads one plane (`z`), same as before.
#   mode = 'replace' | 'add' | 'toggle' (as pick-cell).
#
# Reads the mask over the rect in ONE `read_slab` call — same reader the pixel path uses, so the
# rect obeys the same axis + level conventions. Labels are dedup'd server-side (a cell straddling
# many voxels contributes one label).
function api_viewer_pick_rect(body_bytes::Vector{UInt8})
    body = JSON3.read(body_bytes, Dict{String,Any})
    pu   = _wstr(body, "projectUid")
    iu   = _wstr(body, "imageUid")
    pt   = _wstr(body, "popType", "flow")
    img, err = _gating_image(pu, iu)
    err === nothing || return err
    vn, zp, perr = _pick_mask(img, pu, iu, body)   # see `api_viewer_pick_cell`
    perr === nothing || return perr
    tint = _to_int(get(body, "t", 0))
    zint = _to_int(get(body, "z", 0))
    x1   = _to_int(get(body, "x1", 0));  x2 = _to_int(get(body, "x2", 0))
    y1   = _to_int(get(body, "y1", 0));  y2 = _to_int(get(body, "y2", 0))
    # Normalise (client should already have done this, but a rect drawn from lower-right can arrive
    # inverted through JSON coercion / a client bug — one dedupe here is cheaper than debugging a
    # store read that returned zero rows).
    xlo = min(x1, x2); xhi = max(x1, x2)
    ylo = min(y1, y2); yhi = max(y1, y2)
    # `level` matches the LOD the viewer is DISPLAYING — see the pick-cell endpoint's note.
    lvl, lvl_err = label_level(String(zp), _to_int(get(body, "level", 0)))
    lvl_err === nothing || return 409, JSON3.write((; error = lvl_err))
    # Z range: an Int for one plane, or a UnitRange for `slice ± N`. Clamp to `[0, nZ - 1]` after
    # reading the store's z dim — a stale client sending a range past the top of the stack would
    # otherwise land on `read_slab`'s error path. `nZ` is available via `open_level` here but we
    # avoid opening twice: `read_slab` handles clipping when the range is inside; a caller-provided
    # range that goes negative or wraps is caller-side wrong and returns no rows either way.
    zsel_raw = get(body, "zLo", nothing)
    zsel = if zsel_raw !== nothing && get(body, "zHi", nothing) !== nothing
        zlo = _to_int(zsel_raw); zhi = _to_int(get(body, "zHi", 0))
        zlo <= zhi ? (zlo:zhi) : (zhi:zlo)
    else
        zint
    end
    labels_uniq = try
        vol, _, _, _ = read_slab(String(zp), tint, 0; z = zsel, x = xlo:xhi, y = ylo:yhi, level = lvl)
        vol = overlay_label_edits(vol, zp, vn, lvl, tint; z = zsel, x = xlo:xhi, y = ylo:yhi)
        # `vol` is `(x, y, z)` column-major, one voxel per pixel of the rect (z drops when `zsel` is
        # an Int; stays as a dim when `zsel` is a range). Flatten + unique + drop 0 (background).
        # Keep as Int for JSON.
        Int[Int(l) for l in unique(vec(vol)) if l != 0]
    catch e
        return 500, JSON3.write((; error = "rect read failed: " * sprint(showerror, e)))
    end
    mode = _wstr(body, "mode", "replace")
    cur  = something(_get_pick_selection(img._dir, vn), Int[])
    labs = if mode == "add"
        collect(union(Set(cur), Set(labels_uniq)))
    elseif mode == "toggle"
        s = Set(cur); for l in labels_uniq; l in s ? delete!(s, l) : push!(s, l); end
        collect(s)
    else
        labels_uniq
    end
    _set_pick_selection!(img._dir, vn, labs)
    m = load_pop_tree(img; value_name = vn, pop_type = pt)
    _inject_pick_pop!(m, img)
    _broadcast_pop_tree(pu, iu, vn, pt, m, img)
    200, JSON3.write((; nLabels = length(labels_uniq), nSelected = length(labs)))
end

# ── POST /api/viewer/overlay-legend (P9) ──────────────────────────────────────────
# Legend content for a captured viewState (analysis-board strip + movie title card). Replaces
# `/api/viewer/overlay-legend` — the computation itself is pure Julia (walks pop trees, resolves
# colour-by categories against populations), no viewer canvas required, so this reuses the same
# `overlay_legend_content` the legacy route did.
#
# Body: `{projectUid, imageUid, colourBy?, overlayPops?, colourOverrides?}`
#   overlayPops = `[{valueName, popType, path, colour?}, …]` parsed from the snapshot's overlay layer
#   names; `colour` (track layers) = what the tails are drawn in, null when by track id / speed.
# Response: `{ok, colourBy, populations}` — same shape captureViewLegend consumes.
function api_viewer_overlay_legend(body_bytes::Vector{UInt8})
    data = _parse_body(body_bytes)
    data isa Tuple && return data
    project_uid = _wstr(data, :projectUid)
    image_uid   = _wstr(data, :imageUid)
    column      = _wstr(data, :colourBy)
    img, err = _gating_image(project_uid, image_uid)
    err === nothing || return err
    # the colour-by slots pool over the segmentations the capture DREW (the viewer's
    # `pooledColourScale` over its pop layers), as the movie path does — not every segmentation
    ops = get(data, :overlayPops, nothing)
    content = overlay_legend_content(img, column, ops, get(data, :colourOverrides, nothing);
                                     value_names = legend_drawn_segmentations(ops))
    200, JSON3.write((; ok = true, colourBy = content.colourBy, populations = content.populations))
end

# The segmentations a captured view's pop POINT layers draw (`overlayPops[].valueName`), or `nothing`
# when it names none — `overlay_legend_content` then pools over every segmentation. A ribbon entry is
# skipped — the viewer's `drawnColourScale` pools its point layers with a pop drawn only, so a ribbon's segmentation adds
# no levels there. A ribbon is told by its pop type: a track-grained one (`track` — cell-track and
# whole-segmentation `_tracked` ribbons — or `trackclust`), never a point layer's type.
_legend_is_ribbon(pp) = is_track_grained(_wstr_any(pp, :popType, "popType"))
function legend_drawn_segmentations(overlay_pops)::Union{Nothing,Vector{String}}
    overlay_pops isa AbstractVector || return nothing
    vns = unique(String[v for v in (_wstr_any(pp, :valueName, "valueName") for pp in overlay_pops
                                    if pp isa AbstractDict && !_legend_is_ribbon(pp)) if !isempty(v)])
    isempty(vns) ? nothing : vns
end

# ── POST /api/viewer/pick-set ────────────────────────────────────────────────────
# Overwrite the transient pick selection with an EXPLICIT label list. Complementary to pick-cell
# (add/toggle/replace one clicked cell) and pick-clear (empty it); this exists so a UI can drop
# ONE id from a multi-pick without re-picking the survivors (the correction cockpit's chip-strip
# → x-icon click). Body: {projectUid, imageUid, valueName?, popType?, labels: [int, ...]}.
# `labels=[]` behaves like pick-clear. Same broadcast path.
function api_viewer_pick_set(body_bytes::Vector{UInt8})
    body = JSON3.read(body_bytes, Dict{String,Any})
    pu   = _wstr(body, "projectUid")
    iu   = _wstr(body, "imageUid")
    pt   = _wstr(body, "popType", "flow")
    img, err = _gating_image(pu, iu)
    err === nothing || return err
    vn   = _resolve_vn(img, _wstr(body, "valueName"))
    raw  = get(body, "labels", Any[])
    raw isa AbstractVector || return 400, JSON3.write((; error = "labels must be an array"))
    # Cap the list. A cockpit click strip won't approach this; anything larger is a client bug
    # or a probe, and we don't want to broadcast a million-entry pop tree because a POST asked us
    # to. `pick-rect` already caps its rectangle read by pixels, so this is the analogue for the
    # explicit-list path.
    length(raw) > 50_000 && return 400, JSON3.write((; error = "too many labels (max 50000)"))
    labs = Int[]
    for x in raw
        v = try; Int(x); catch; nothing; end
        (v === nothing || v <= 0) && continue    # 0 is background; skip silently — matches pick-cell
        v in labs || push!(labs, v)
    end
    _set_pick_selection!(img._dir, vn, labs)
    m = load_pop_tree(img; value_name = vn, pop_type = pt)
    _inject_pick_pop!(m, img)
    _broadcast_pop_tree(pu, iu, vn, pt, m, img)
    200, JSON3.write((; nSelected = length(labs)))
end

# ── POST /api/viewer/pick-clear (P9) ──────────────────────────────────────────────
# Empty the transient cell-selection pop for (image, valueName, popType). Same registry /
# broadcast path as pick-cell / pick-rect (they all `_set_pick_selection!` + `_inject_pick_pop!`
# + broadcast); clearing is `_set_pick_selection!` with an empty label list.
#
# Body: {projectUid, imageUid, valueName?, popType?} — same shape as pick-cell / pick-rect so a
# frontend caller can reuse its existing body builder. Response: {nSelected: 0}.
function api_viewer_pick_clear(body_bytes::Vector{UInt8})
    body = JSON3.read(body_bytes, Dict{String,Any})
    pu   = _wstr(body, "projectUid")
    iu   = _wstr(body, "imageUid")
    pt   = _wstr(body, "popType", "flow")
    img, err = _gating_image(pu, iu)
    err === nothing || return err
    vn   = _resolve_vn(img, _wstr(body, "valueName"))
    _set_pick_selection!(img._dir, vn, Int[])
    m = load_pop_tree(img; value_name = vn, pop_type = pt)
    _inject_pick_pop!(m, img)                               # no-op now (selection gone)
    _broadcast_pop_tree(pu, iu, vn, pt, m, img)
    200, JSON3.write((; nSelected = 0))
end

# ── Shared: request-overlay dict → what `record_view_movie` draws ─────────────────
#
# Every offline-renderer entry point — the smoke route below AND the movie rail (`run_single_offline` /
# `run_batch_offline` in `movie_rail.jl`) — reads the SAME overlay/mask spec off the request and hands
# it to the SAME authors. One mapping, so a movie recorded from the record button and a movie
# recorded from `/api/viewer/record-test` speak the same language.
#
# `img_err` is `_gating_image`'s error string (or `nothing`). Returns `(; overlays3d_for, mask, style,
# ov_diag, mask_diag)`:
#   - `overlays3d_for`: `t -> (points, segments)` in native voxel coordinates (`build_overlays3d_for`),
#     which the shader projects with its own camera; `nothing` = none.
#   - `mask`: a `MovieMask` (`movie_mask`) or `nothing`.
#   - `style`: point size / border, tail width, and the viewer's z tolerances (`pointZTol`, `trackZTol`).
# `ov_diag` / `mask_diag` carry the smoke test's diagnostic breadcrumbs; with `tally = true` the
# overlay closure additionally counts points/segments/frames into refs under `ov_diag["_tally"]`.
function _resolve_movie_overlays_mask(img, img_err, arr, caxes, ov_raw, vnn;
                                      mask_value_name::Union{Nothing,AbstractString} = nothing,
                                      tally::Bool = false,
                                      on_log::Union{Nothing,Function} = nothing)
    ov_diag = Dict{String,Any}("requested" => ov_raw !== nothing, "reason" => "")
    mask_diag = Dict{String,Any}("requested" => false, "reason" => "")
    overlays3d_for = nothing
    mask = nothing
    style = movie_overlay_style()
    if !(ov_raw isa AbstractDict)
        return (; overlays3d_for, mask, style, ov_diag, mask_diag)
    end
    # `ov_raw` reaches us as either symbol- OR string-keyed depending on the caller:
    # `_overlays_raw_from_config` (`movie_rail.jl`) builds a `Dict{String,Any}`, while
    # `record-test`'s smoke route parses JSON via JSON3 which yields symbol keys. Before this helper,
    # every string-keyed field silently missed and returned the default — a `look`-derived movie
    # config would read `showPopulations=true, showMask=false, allCellsColour="#9ca3af"` regardless
    # of what the caller set. Reported 2026-08-31: cpSAM-vs-flowTom rendered pop dots on flowTom
    # (has flow pops) and nothing on cpSAM (no flow pops), with the compare-grid rainbow outline
    # never rendering because `showMask` was silently false. Try both key shapes; symbols first
    # since JSON3 keys arrive that way.
    _ov(d, k::Symbol, default) = begin
        v = get(d, k, nothing)
        v === nothing || return v
        get(d, String(k), default)
    end
    ov_vn = String(_ov(ov_raw, :valueName, ""))
    # If the overlay caller did not name a segmentation, fall back to the ONE saved for the
    # frame (`vnn`) — a movie of the active segmentation is the expected case.
    ov_vn = isempty(ov_vn) ? something(vnn, "") : ov_vn
    ov_pt = String(_ov(ov_raw, :popType, "flow"))
    ov_paths_raw = _ov(ov_raw, :popPaths, nothing)
    ov_paths = ov_paths_raw isa AbstractVector ?
               String[String(p) for p in ov_paths_raw] : nothing
    # `showPopulations` gates the pop-dot build. Absent = true, so `record-test`'s smoke overlays
    # block (which never carried this field) keeps painting pops the way it always has. A
    # `look`-derived dict from `_overlays_raw_from_config` sets it explicitly, so a movie that only
    # asked for a mask stops leaking pop dots the user didn't select (reported).
    show_pops = Bool(_ov(ov_raw, :showPopulations, true))
    # `tailLength` in FRAMES — the legacy `tail_length`, default 30, `0` hides tracks entirely.
    # Matches the browser's `viewerTailLength` setting.
    tail_length      = Int(_ov(ov_raw, :tailLength, 30))
    # The track kinds (per-segmentation, cell-track, trackclust) — `overlay_track_plan`, which also
    # reads the legacy `allTracks` / `includeTracks` / `trackSources` keys of the smoke route.
    plan = overlay_track_plan(ov_raw)
    # cell-track ribbons ride on the pops — without them they are nothing to draw
    any_tracks = !isempty(plan.segs) || (plan.gated && show_pops) || plan.trackclust || plan_draws_lines(plan)
    # The modes the browser's viewer setting exposes (`TRACK_COLOR_MODES`, from `palettes.json`).
    track_color_mode = String(_ov(ov_raw, :trackColorMode, "track"))
    style = movie_overlay_style(k -> _ov(ov_raw, Symbol(k), nothing))
    mask_contour_px = 1
    ov_diag["valueName"] = ov_vn
    ov_diag["popType"]   = ov_pt
    ov_diag["trackSegs"] = [first(x) for x in plan.segs]
    # `showMask` decides the mask half INDEPENDENTLY of `showPopulations` / `allTracks`, so a
    # mask-only render (the compare grid) still draws its mask.
    show_mask = Bool(_ov(ov_raw, :showMask, false))
    all_cells = Bool(_ov(ov_raw, :allCells, false))
    # The mask's segmentation is the one the viewer SHOWS (the request's `labelValueNames`), not the
    # pops' — those are different segmentations as often as not (mask P14, pop manager on OTI).
    mask_vn = something(mask_value_name, String(_ov(ov_raw, :maskValueName, "")))
    isempty(mask_vn) && (mask_vn = ov_vn)
    # its pops as the viewer's *Colour* mask picks them (`mask_pop_scope`)
    mask_scope = mask_pop_scope(plan, ov_vn, mask_vn, ov_pt, ov_paths, all_cells)
    all_cells = mask_scope.all_cells
    mask_diag["requested"] = show_mask
    if img_err !== nothing
        ov_diag["reason"] = "gating image lookup failed"
    elseif isempty(ov_vn) && !(plan.trackclust || plan.pop_all_segs || plan_draws_lines(plan) ||
                               any(x -> !isempty(first(x)), plan.segs))
        ov_diag["reason"] = "no valueName resolved"
    elseif !_has_label_props(img)
        ov_diag["reason"] = "image has no labelProps"
    elseif !(show_pops || any_tracks || show_mask)
        # No overlay type asked for — skip the pop-dot / track / mask build entirely.
        ov_diag["reason"] = "no overlay type requested (no pops, tracks or mask)"
    else
        d = axis_dims(caxes, ndims(arr))
        H = haskey(d, "y") ? size(arr, d["y"]) : 0
        W = haskey(d, "x") ? size(arr, d["x"]) : 0
        ov_diag["frameH"] = H; ov_diag["frameW"] = W
        if H == 0 || W == 0
            ov_diag["reason"] = "could not resolve y/x axes from caxes ($(caxes))"
        else
            if show_pops || any_tracks
                cb_raw = _ov(ov_raw, :colourBy, nothing)
                cb = (cb_raw === nothing || isempty(String(cb_raw))) ? nothing : String(cb_raw)
                co_raw = _ov(ov_raw, :colourOverrides, nothing)
                inner = try
                    viewer_overlay_closure(img; value_name = ov_vn, pop_type = ov_pt, plan = plan,
                                           show_pops = show_pops, pops_filter = ov_paths,
                                           tail_length = tail_length, track_color_mode = track_color_mode,
                                           colour_by = cb,
                                           colour_overrides = co_raw isa AbstractDict ? co_raw : nothing)
                catch e
                    ov_diag["reason"] = "author threw: $(sprint(showerror, e))"
                    @warn "movie overlays: author failed" value_name = ov_vn pop_type = ov_pt exception = e
                    nothing
                end
                inner === nothing && isempty(ov_diag["reason"]) && (ov_diag["reason"] = "nothing to draw")
            else
                inner = nothing
                ov_diag["reason"] = "no overlay type requested (no pops or tracks)"
            end
            # Shared inner → overlays3d_for wrap. `inner` is set by either the multi-source or the
            # single-source branch above; either way, the tally wrapper and the "ok" reason belong
            # at ONE writeback so the diagnostic surface stays uniform across branches.
            if inner !== nothing
                if tally
                    pts_seen = Ref(0); segs_seen = Ref(0); frames_touched = Ref(0)
                    overlays3d_for = function(t::Int)
                        p, s = inner(t)
                        p === nothing || (pts_seen[]  += length(p.x))
                        s === nothing || (segs_seen[] += length(s.x0))
                        frames_touched[] += 1
                        (p, s)
                    end
                    ov_diag["_tally"] = (pts_seen, segs_seen, frames_touched)
                else
                    overlays3d_for = inner
                end
                isempty(ov_diag["reason"]) && (ov_diag["reason"] = "ok")
            end
            # ── Optional mask. Same pops_filter, same `allTracks/allCells` split (`allCells` is the
            # mask counterpart). `showMask` is the gate — off by default because it costs one
            # label-store read per frame.
            # A segmentation made on another version of this image (different pixel grid) can't be
            # drawn over this one — skip the mask, keep recording, say why. See
            # `label_geometry_mismatch`.
            if show_mask && !mask_fits_frame(img, mask_vn, arr, caxes; on_log = on_log)
                show_mask = false
                mask_diag["reason"] = "segmented on another version of this image (geometry mismatch)"
            end
            if show_mask
                all_cells_col = String(_ov(ov_raw, :allCellsColour, OVERLAY_GREY))
                mask_contour_px = Int(_ov(ov_raw, :maskContourPx, mask_contour_px))
                # colourBy / colourOverrides ride on `ov_raw` (from `_overlays_raw_from_config`) —
                # the mask takes them only when asked (`maskColourBy`: the batch's `colourLabels`);
                # else the per-id palette, as the viewer's mask. Absent (a prebuilt dict) = asked.
                cb_raw_v = Bool(_ov(ov_raw, :maskColourBy, true)) ? _ov(ov_raw, :colourBy, nothing) : nothing
                mask_cb = (cb_raw_v isa AbstractString && !isempty(String(cb_raw_v))) ?
                            String(cb_raw_v) : nothing
                co_raw_v = _ov(ov_raw, :colourOverrides, nothing)
                mask_co = co_raw_v isa AbstractDict ? co_raw_v : nothing
                mask = movie_mask(img; value_name = mask_vn, contour_px = mask_contour_px,
                                  opacity = style.mask_opacity, pop_type = ov_pt,
                                  pop_types = mask_scope.pop_types,
                                  pops_filter = mask_scope.pops_filter, pop_eyes = mask_scope.pop_eyes,
                                  all_cells = all_cells,
                                  all_cells_colour = all_cells_col,
                                  colour_by = mask_cb, colour_overrides = mask_co,
                                  scale_vns = dot_segmentations(img, plan, ov_vn, show_pops; pop_type = ov_pt),
                                  files_hidden = get(mask_files_hidden(_ov(ov_raw, :maskFilesHidden, nothing)),
                                                     mask_vn, String[]))
                if mask === nothing
                    mask_diag["reason"] = "no label store, or its colours could not be resolved"
                else
                    mask_diag["ids"] = mask.colours isa ViewerPalette ? "palette" : length(mask.colours)
                    isempty(mask_diag["reason"]) && (mask_diag["reason"] = "ok")
                    mask_diag["allCells"] = all_cells
                end
            end
        end
    end
    (; overlays3d_for, mask, style, ov_diag, mask_diag)
end

# ── POST /api/viewer/record-test ──────────────────────────────────────────────────
#
# A SMOKE-TEST route that produces an mp4 through the offline renderer so the pipeline can be
# eyeballed independently of the movie rail (`handle_movie_record` → `run_single_offline` and its
# siblings in `movie_rail.jl`). Blocking, not rail-integrated — the record runs on the request thread,
# cancellation is not offered and progress is not streamed. Kept out of the parity checklist because
# the movie rail already exercises the same wiring end-to-end.
#
# What it exercises:
#   * `resolve_image_version` → same active-vs-explicit rule the meta route uses,
#   * `resolved_display_specs` from the SAVED viewer props (sampled fallback), so the mp4's colours
#     match what the browser drew,
#   * `record_view_movie` end-to-end (the shared renderer, `writers/render_animation_run.py`),
#   * optional `title_card` — passes through to the shared prepend helper.
#
# `maxFrames` caps the sweep (default 30 — a smoke test should not wait minutes). `overlays` is the
# resolver's own shape (`_resolve_movie_overlays_mask`), not a batch config or a look — those go through
# `_overlays_raw_from_config` first, which is also what turns a look's `trackSources` map into the list.
#
# `POST /api/viewer/record-test` — body: `{ projectUid, imageUid, valueName?, ts?: [start, end],
# z?: int, titleCard?, maxFrames?: 30, overlays?: { popType?: "flow", valueName?, popPaths?: [...],
# pointSizePx?: 6, segmentWidthPx?: 2, tailLength?: 30, includeTracks?: true,
# allTracks?: false, allTracksColour?: "#9ca3af", trackSources?: [{valueName, colour}],
# trackColorMode?: "track",
# showMask?: false, allCells?: false, allCellsColour?: "#9ca3af", maskContourPx?: 1 } }`
# — response: `{ ok, path, filename, frames, width, height, overlays: {...}, mask: {...} }`.
function api_viewer_record_test(body_bytes::Vector{UInt8})
    data = try JSON3.read(String(body_bytes)) catch; nothing end
    data === nothing && return 400, JSON3.write((; error = "invalid JSON body"))
    pu = _wstr(data, :projectUid)
    iu = _wstr(data, :imageUid)
    (isempty(pu) || isempty(iu)) &&
        return 400, JSON3.write((; error = "projectUid and imageUid required"))
    vn_raw = get(data, :valueName, nothing)
    vnn = (vn_raw === nothing || String(vn_raw) == "") ? nothing : String(vn_raw)
    vv_raw = get(data, :version, nothing)
    vvn = (vv_raw === nothing || String(vv_raw) == "") ? nothing : String(vv_raw)
    zp, td, err = resolve_image_version(pu, iu, vnn; version = vvn)
    err === nothing || return 404, JSON3.write((; error = err))
    # Specs — saved viewer props if present, else sampled. Sampled has the frame-flicker property
    # (decision 5), so a movie without saved props is louder than one with them; the test is a smoke
    # check, so this is a live limitation to flag not a defect to fix here.
    arr, caxes = open_level0(zp)
    nc  = try
        d = axis_dims(caxes, ndims(arr))
        haskey(d, "c") ? size(arr, d["c"]) : 1
    catch; 1 end
    z_raw = get(data, :z, nothing)
    z = z_raw === nothing ? nothing : Int(z_raw)
    # no `z` = the stack's max, and so is the cold-start window
    specs = _render_default_specs(_props_path(td, zp), zp, nc; max_projection = z === nothing)
    # Timepoint range. `ts = [start, end]` inclusive, both 0-based to match the browser's slab route;
    # missing = all frames. Capped by `maxFrames` so a 200-frame movie is not the default surprise.
    ts_raw = get(data, :ts, nothing)
    ts = if ts_raw isa AbstractVector && length(ts_raw) == 2
        collect(Int(ts_raw[1]):Int(ts_raw[2]))
    else
        nothing
    end
    max_frames = Int(get(data, :maxFrames, 30))
    if ts !== nothing && length(ts) > max_frames
        ts = ts[1:max_frames]
    end
    tc_raw = get(data, :titleCard, nothing)
    title_card = tc_raw isa AbstractDict ? Dict{String,Any}(String(k) => v for (k, v) in tc_raw) : nothing

    # Optional P3 overlays + P4 masks. Whole request-dict → closure mapping lives in
    # `_resolve_movie_overlays_mask` so the smoke route and the movie rail share ONE reader.
    # `tally = true` wraps the returned closures in per-frame counters so the smoke response can
    # report "did any point/segment/mask actually land in a frame?" — the movie rail asks with
    # `tally = false`.
    ov_raw = get(data, :overlays, nothing)
    img, gerr = _gating_image(pu, iu)
    ov = _resolve_movie_overlays_mask(img, gerr, arr, caxes, ov_raw, vnn; tally = true)
    ov_diag   = ov.ov_diag
    mask_diag = ov.mask_diag

    # Filename picked here rather than by the caller: `_valid_movie_name` is what `/api/movies` filters
    # by, so a smoke movie has to sort with the others without a slash or a dot-tmp fragment.
    filename = "smoketest_" * iu * ".mp4"
    out_dir  = _movies_dir_for_project(pu)
    mkpath(out_dir)
    out_path = joinpath(out_dir, filename)
    result = try
        record_view_movie(zp, out_path; ts = ts, channels = 0:(nc - 1), specs = specs,
                          z = z, title_card = title_card,
                          overlays3d_for = ov.overlays3d_for, mask = ov.mask, style = ov.style)
    catch e
        return 500, JSON3.write((; error = sprint(showerror, e)))
    end
    # Bank it into the registry so it shows up on /movies with a producer tag — the same one-line
    # write the batch/animation paths do, so `startedAt`/`imageUid` are set. No config kind: this is a
    # smoke test, not something the movie editor should try to reopen for edit.
    register_movie!(pu, filename; produced_by = "smoketest", image_uid = iu)
    # Fold the tally back into the diagnostic block before returning — the Ref values are read
    # AFTER the sweep completes, so a caller can see how many points/segments the author actually
    # emitted across the whole movie.
    if haskey(ov_diag, "_tally")
        pts_ref, segs_ref, frames_ref = ov_diag["_tally"]
        ov_diag["pointsDrawn"]   = pts_ref[]
        ov_diag["segmentsDrawn"] = segs_ref[]
        ov_diag["framesCalled"]  = frames_ref[]
        delete!(ov_diag, "_tally")
    end
    200, JSON3.write((; ok = true, path = result.path, filename = filename,
                        frames = result.frames, width = result.width, height = result.height,
                        overlays = ov_diag, mask = mask_diag))
end

# ── POST /api/viewer/thumbnail ────────────────────────────────────────────────────
#
# Render ONE frame from a captured viewState — the browser-viewer counterpart of the legacy screenshot
# endpoint (`/api/viewer/screenshot`) that the animation module page has been using to author
# keyframes. It is the keyframe movie's frame of that state (`render_view_state_still`, the viewer's
# shader, 2D or 3D), so a keyframe strip looks like the mp4 it will produce.
#
# **Channels only.** No overlays / no mask: the thumbnail identifies a keyframe in the timeline strip.
# `render_view_state_still` takes the movie's overlay context, so adding them is passing it here.
#
# The PNG lands as a sidecar board asset — same storage the legacy screenshot used, so the animation
# panel's existing display + delete paths (`/api/board-assets/delete`, sidecar `<id>.png` under
# `settings/board-assets/`) work unchanged.
#
# `POST /api/viewer/thumbnail` — body: `{ projectUid, imageUid, valueName?, viewState }`,
# response: `{ ok, assetId, imageUid, width, height }`.
function api_viewer_thumbnail(body_bytes::Vector{UInt8})
    data = try JSON3.read(String(body_bytes)) catch; nothing end
    data === nothing && return 400, JSON3.write((; error = "invalid JSON body"))
    pu = _wstr(data, :projectUid)
    iu = _wstr(data, :imageUid)
    (isempty(pu) || isempty(iu)) &&
        return 400, JSON3.write((; error = "projectUid and imageUid required"))
    vn_raw = get(data, :viewState, nothing)
    (vn_raw isa AbstractDict) ||
        return 400, JSON3.write((; error = "viewState (object) required"))
    vs_dict = vn_raw
    val_raw = get(data, :valueName, nothing)
    vnn = (val_raw === nothing || String(val_raw) == "") ? nothing : String(val_raw)
    vv_raw = get(data, :version, nothing)
    vvn = (vv_raw === nothing || String(vv_raw) == "") ? nothing : String(vv_raw)
    zp, td, err = resolve_image_version(pu, iu, vnn; version = vvn)
    err === nothing || return 404, JSON3.write((; error = err))
    arr, caxes = open_level0(zp)
    d = axis_dims(caxes, ndims(arr))
    nc = haskey(d, "c") ? size(arr, d["c"]) : 1
    props = _props_path(td, zp)
    specs = resolved_display_specs(props, nc)
    specs === nothing && (specs = resolved_display_specs(_sampled_specs(zp, nc)))
    chan_names = String[]; z_aniso = 1.0
    try
        img, ierr = _gating_image(pu, iu)
        if ierr === nothing
            chan_names = something(channel_names(img; value_name = vnn), String[])
            pxsz, _ = img_physical_sizes(img)
            z_aniso = _z_aniso(pxsz)
        end
    catch
    end
    # The keyframe movie's frame of this view state — 2D or 3D, at the canvas it was captured on
    # (the snapshot's `canvas`, else 512).
    tmp = tempname() * ".png"
    res = try
        render_view_state_still(zp, tmp, vs_dict, chan_names; default_specs = specs, z_aniso = z_aniso,
                                task_dir = mktempdir(), on_log = _ -> nothing)
    catch e
        isfile(tmp) && rm(tmp; force = true)
        return 500, JSON3.write((; error = "render failed: $(sprint(showerror, e))"))
    end
    try
        asset_id = _save_board_asset_file(pu, tmp)
        return 200, JSON3.write((; ok = true, assetId = asset_id, imageUid = iu,
                                    width = res.width, height = res.height))
    catch e
        return 500, JSON3.write((; error = "png/save failed: $(sprint(showerror, e))"))
    finally
        isfile(tmp) && rm(tmp; force = true)
    end
end
