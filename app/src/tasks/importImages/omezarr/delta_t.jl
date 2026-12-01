# ── OME-XML per-plane DeltaT: the frame interval when the store has none ──────────────────────
# `_ome_xml_file` (the one OME-XML sidecar lookup, shared with the writer `update_ome_xml_pixels!`),
# `_uniform_interval` and `_delta_t_fallback`, which `read_ome_metadata` (reader.jl) calls when the
# NGFF t axis carries no unit. A non-uniform series falls to `_gap_timing` (gap_timing.jl).

"""
    _ome_xml_file(zarr_path) -> Union{String,Nothing}

The store's `OME/METADATA.ome.xml` sidecar, or `nothing`. It lives at the STORE ROOT, not at the
series subdir the multiscales sit in: bioformats2raw writes `<store>/OME/METADATA.ome.xml` and puts
the multiscales in `<store>/0/` (or `<store>/N/` for a series pick), and callers pass either — the
import's `resolved_zarr` and `img_filepath(img, "default")` are both the series subdir. Probes the
given path first (store root, or a flat store), then its parent; at each, `OME/METADATA.ome.xml`
then the legacy root-level `METADATA.ome.xml` — the same four candidates, in the same order, as
Python's `load_ome_xml`. The ONE lookup for reads and writes
(`_delta_t_fallback`, `update_ome_xml_pixels!`); Python's twin is `ome_xml_utils.load_ome_xml`.
Without the parent probe the writer silently skipped every bioformats2raw import and metadata edit.
"""
function _ome_xml_file(zarr_path::AbstractString)::Union{String,Nothing}
    path = rstrip(zarr_path, ['/', '\\'])
    for root in (path, dirname(path))
        # the legacy layout keeps the XML at the root with no `OME/` dir — Python reads it too
        for f in (joinpath(root, "OME", "METADATA.ome.xml"), joinpath(root, "METADATA.ome.xml"))
            isfile(f) && return f
        end
    end
    nothing
end

"""
Fallback for the time interval when there's no top-level NGFF `t`-axis scale: many OME-XML
sources (including ones bioformats2raw converts) carry no single `TimeIncrement` on `Pixels`,
only per-`Plane` `DeltaT` — the elapsed seconds since T=0 for each frame. Scrapes
bioformats2raw's `OME/METADATA.ome.xml` sidecar with a plain regex (ports the same idea as the old
R `cciaImage.R::omeXMLTimelapseInfo` crutch; no XML dependency, see `image.jl` header note).
Returns the interval from successive `TheZ="0"` planes by `_uniform_interval`: their median, as long
as the series really has one. An irregular series (a fast start, a pause, a rate change) gives its
steady part's interval instead (`_gap_timing`, the port of `ims_meta.gap_timing`), and `irregular[]`
is set to its `TimeIncrementIrregular` marker (the deviating 0-based frames) for the caller to record.
`nothing` if the file/tag isn't there, there aren't enough planes, or the gaps have no steady part
(random gaps, two equal halves at different rates) — then the image says it has no interval rather
than carrying one that is wrong.

Uses the median rather than a single sample: a Leica LIF from a working microscope showed the
first interval at 34.69 s (a scanner warm-up) while every other interval clustered at 30.26 s. The
old logic sampled `TheT="1"` alone and would have baked in the outlier.
"""
# Fractional tolerance on a frame gap — the Julia twin of `ims_meta.UNIFORM_TOL` (Python): clock
# jitter passes, a pause does not.
const DELTA_T_UNIFORM_TOL = 0.05
# How much LONGER the first gap may run (scanner warm-up). The case that set it was +15%; a first gap
# beyond this is a pause, not a warm-up, and a shorter-than-normal one is never excused.
const DELTA_T_WARMUP_TOL = 0.25

"""
    _uniform_interval(diffs; tol = DELTA_T_UNIFORM_TOL) -> Union{Float64,Nothing}

The median of `diffs` when the series has a single frame interval, else `nothing`. The same rule as
the Imaris reader (`ims_meta.summarise_gaps`): an irregular series — a paused acquisition — is never
given its median, which would make every speed across the pause wrong with no warning; the caller
(`_delta_t_fallback`) then takes its steady part's interval, flagged (`_gap_timing`). One
allowance: with three or more gaps the FIRST may run up to `warmup` longer than the rest, because a
scanner warm-up lengthens it (the Leica case below, +15%) without the series being irregular. The
interval is the median of the later gaps. Pure.
"""
function _uniform_interval(diffs::AbstractVector{<:Real}; tol::Real = DELTA_T_UNIFORM_TOL,
                           warmup::Real = DELTA_T_WARMUP_TOL)
    isempty(diffs) && return nothing
    rest = length(diffs) > 2 ? diffs[2:end] : diffs
    med  = median(rest)
    med > 0 || return nothing
    all(g -> abs(g - med) / med <= tol, rest) || return nothing
    first_ok = length(diffs) <= 2 || -tol <= (diffs[1] - med) / med <= warmup
    first_ok ? Float64(med) : nothing
end

function _delta_t_fallback(zarr_path::String; irregular::Ref = Ref{Any}(nothing))::Union{Float64,Nothing}
    xml_file = _ome_xml_file(zarr_path)
    isnothing(xml_file) && return nothing
    try
        xml = read(xml_file, String)
        # Elapsed seconds since T=0, keyed by TheT. Match the <Plane …> opening tag whether
        # self-closing (`/>`, bioformats2raw) or not (`>…</Plane>`, some vendors) — the DeltaT
        # attribute is on the opening tag either way.
        deltas = Dict{Int,Float64}()
        for m in eachmatch(r"<Plane\b[^>]*?>", xml)
            tag = m.match
            occursin(r"TheZ=\"0\"", tag) || continue
            tm = match(r"TheT=\"(\d+)\"", tag)
            isnothing(tm) && continue
            dm = match(r"DeltaT=\"([-\d.eE+]+)\"", tag)
            isnothing(dm) && continue
            value = parse(Float64, dm.captures[1])
            um    = match(r"DeltaTUnit=\"([a-zA-Z]+)\"", tag)
            unit  = isnothing(um) ? "s" : lowercase(um.captures[1])
            secs  = unit == "ms" ? value / 1000 : (unit == "min" ? value * 60 : value)
            deltas[parse(Int, tm.captures[1])] = secs
        end
        isempty(deltas) && return nothing
        # OME's implicit anchor: DeltaT is elapsed time since the first plane, so TheT=0 → 0 s.
        # Add it explicitly so a file that only carries TheT>=1 still yields an interval (matches
        # the previous behaviour for the "single TheT=1" case).
        get!(deltas, 0, 0.0)
        ts = sort!(collect(keys(deltas)))
        length(ts) < 2 && return nothing
        # Per FRAME: a timepoint with no stamp leaves a gap spanning two frames, which is two
        # intervals, not a slowdown.
        diffs = Float64[(deltas[ts[i+1]] - deltas[ts[i]]) / (ts[i+1] - ts[i]) for i in 1:length(ts)-1]
        dt = _uniform_interval(diffs)
        isnothing(dt) || return dt
        # Not uniform: the steady part's interval, with the deviating frames for the QC to flag —
        # gap `k` runs from stamped plane `k` to `k + 1`, so its frames are those planes' TheT.
        timing = _gap_timing(diffs)
        if !isnothing(timing) && haskey(timing, "TimeIncrement")
            irr = _irregular_marker(timing)
            theT(r) = [ts[r[1] + 1], ts[r[2] + 1]]
            irr["frames"] = [theT(r) for r in irr["frames"]]
            irr["steadyFrames"] = theT(irr["steadyFrames"])
            irregular[] = irr
            return Float64(timing["TimeIncrement"])
        end
        @warn "Per-plane DeltaT gaps are irregular — no single frame interval recorded" zarr_path gaps = extrema(diffs)
        return nothing
    catch e
        @warn "Could not read OME-XML for DeltaT fallback" zarr_path exception = e
    end
    nothing
end
