# QC framework — general "we processed this, but the output looks off" findings.
#
# Convention (docs/todo/QC_PLAN.md): one JSON per (task, output) at
#   1/{uid}/qc/{funName}/{valueName}.json
# with a generic `findings` list the GUI renders verbatim (badge + tooltip on the image, the
# MetadataPanel, and the chain whiteboard node). QC is ADVISORY — it never fails or gates a task.
# The backend (this layer + each task) computes findings so thresholds live in one place; the GUI
# only renders. This file is image-owned (like img_physical_sizes / pop_df) — any task emits QC the
# same way via `write_qc`, rather than each task hand-rolling its own sidecar.

const QC_DIRNAME = "qc"

# Colour-blind-safe severity symbols for lab-log entries — SHAPE-DISTINCT glyphs (✅ check / ⚠️
# triangle / ❌ cross), NOT the same-shape circles 🟢🟡🔴 (which differ only in hue and are unreadable
# under red-green colour blindness). Mirrors the frontend severity model (frontend/src/lib/severity.ts):
# ok / warn / fail. See docs/todo/QC_OBSERVER_PLAN.md.
const SEVERITY_SYMBOLS = Dict("ok" => "✅", "warn" => "⚠️", "fail" => "❌")
severity_symbol(sev::AbstractString)::String = get(SEVERITY_SYMBOLS, string(sev), "")

qc_root(img::CciaImage) = joinpath(img._dir, QC_DIRNAME)
qc_fun_dir(img::CciaImage, fun_name::AbstractString) = joinpath(qc_root(img), string(fun_name))
# A task with no output value_name falls back to the default versioned key so there's always a key.
_qc_vn(value_name::AbstractString) = isempty(value_name) ? VERSIONED_DEFAULT_VAL : string(value_name)
qc_path(img::CciaImage, fun_name::AbstractString, value_name::AbstractString = VERSIONED_DEFAULT_VAL) =
    joinpath(qc_fun_dir(img, fun_name), _qc_vn(value_name) * ".json")

# One finding. `level ∈ ("info","warn")` — "error" is reserved (QC never blocks). `code` is a stable
# kebab/dotted slug (e.g. "drift.canvas_expansion") so the GUI can key styling/help off it.
function qc_finding(level::AbstractString, code::AbstractString,
                    short::AbstractString, long::AbstractString; detail = nothing)
    f = Dict{String,Any}("level" => string(level), "code" => string(code),
                         "short" => string(short), "long" => string(long))
    isnothing(detail) || (f["detail"] = detail)
    f
end

# The QC copy catalog — every user-facing QC string, in one table. Extracted to its own file so
# the wording can be reviewed as a set without wading past the helpers. Rendering (`qc_text` and
# the code that reads QC files back) stays here.
include(joinpath(@__DIR__, "qc", "text.jl"))
include(joinpath(@__DIR__, "qc", "profile.jl"))   # depth / time findings from the import profile
include(joinpath(@__DIR__, "qc", "segment.jl"))   # what every segmenter banks (`bank_segment_qc!`)
include(joinpath(@__DIR__, "qc", "cohort_run_setup.jl"))   # cohort QC: same-named runs set up differently (filled by the plots)
include(joinpath(@__DIR__, "qc", "run_qc_prune.jl"))   # the QC of runs whose columns are gone (`prune_stale_run_qc!`)
include(joinpath(@__DIR__, "qc", "clipped_cells.jl"))   # cells with clipped voxels, at measure time

"""
    qc_text(key; subs...) -> (short, long)

The catalog entry for `key`, with every `{name}` placeholder replaced by the matching keyword.

Throws on an unknown key, and on a placeholder with no substitution — a QC finding that renders
`"Channel {channel} is flat"` to a user is worse than one that fails loudly in the task's test.
"""
function qc_text(key::AbstractString; subs...)
    haskey(QC_TEXT, key) || error("Unknown QC text key: \"$key\". Add it to QC_TEXT in app/src/qc/text.jl.")
    entry = QC_TEXT[key]
    fill(s) = replace(s, r"\{(\w+)\}" => m -> begin
        name = Symbol(match(r"\{(\w+)\}", m)[1])
        haskey(subs, name) || error("QC text \"$key\" needs a `$name` substitution.")
        string(subs[name])
    end)
    (short = fill(entry.short), long = fill(entry.long))
end

"""Shortest excitation that still means multiphoton — the readers' and the frontend's rule
(`MULTIPHOTON_MIN_NM`, frontend/src/utils/acquisitionLightPath.ts)."""
const MULTIPHOTON_MIN_NM = 680

"""
    acquisition_technology(meta) -> Union{String,Nothing}

The image's imaging technology: what its settings reader recorded (`meta["acquisition"]["technology"]`:
two-photon, confocal, airyscan, widefield), else — settings read before readers recorded it — a laser
line in the near infrared means two-photon, else `nothing`. The Julia twin of the frontend's
`acquisitionTechnology`.
"""
function acquisition_technology(meta::AbstractDict)::Union{String,Nothing}
    acq = get(meta, "acquisition", nothing)
    acq isa AbstractDict || return nothing
    t = get(acq, "technology", nothing)
    t isa AbstractString && !isempty(t) && return String(t)
    wl = [get(l, "wavelengthNm", nothing) for l in something(get(acq, "lasers", nothing), Any[]) if l isa AbstractDict]
    any(w -> w isa Real && w >= MULTIPHOTON_MIN_NM, wl) ? "two-photon" : nothing
end

"""
    qc_technology_key(key, technology) -> String

`"\$key@\$technology"` when the catalog words that finding for the technology (a camera's advice names
exposure and gain, not laser power and HV), else `key`. docs/todo/MICROSCOPE_PROFILES_PLAN.md → P3.
"""
qc_technology_key(key::AbstractString, technology) =
    technology isa AbstractString && haskey(QC_TEXT, "$key@$technology") ? "$key@$technology" : String(key)

"""
    qc_finding(level, code; key = code, detail = nothing, subs...) -> Dict

A finding whose text comes from [`QC_TEXT`](@ref) rather than the call site. `key` defaults to
`code` and is only passed separately where one code carries more than one wording (see the note on
the catalog). This is the form new code should use; the four-argument method above stays for
custom modules, which have no entry in the catalog.
"""
function qc_finding(level::AbstractString, code::AbstractString; key::AbstractString = code,
                    detail = nothing, subs...)
    t = qc_text(key; subs...)
    f = qc_finding(level, code, t.short, t.long; detail = detail)
    # Carry the INPUTS, not just the output. `short`/`long` are still written — as a snapshot, so a
    # sidecar stays readable and survives a catalog entry being renamed away — but `key` + `subs` are
    # what the read path re-renders from. See `_qc_hydrate`.
    f["key"] = String(key)
    isempty(subs) || (f["subs"] = Dict{String,Any}(String(k) => v for (k, v) in pairs(subs)))
    f
end

# ── Read-time rendering ───────────────────────────────────────────────────────────────────────────
#
# QC findings are PERSISTED, so text rendered at emit time is frozen: fixing a clumsy warning used to
# mean re-running the analysis that produced it, and a language switch could never reach anything
# already banked. So the catalog is applied on the way OUT instead — `key` + `subs` are the stored
# truth and the prose is rebuilt per read.
#
# Constraints this has to respect:
#  - NEVER throw. This is a data path; a bad or missing catalog entry must degrade to the stored
#    snapshot, not break the image payload for every image in the set.
#  - Preserve JSON3 access semantics. Callers read these docs with Symbol keys (`get(f, :short)` in
#    lab_log_context/qc_cohort) AND String keys (`doc["findings"]` in the tests). A plain Dict
#    supports only one, so the rebuild is re-parsed back into a JSON3 object.
#  - Cost nothing for old data. A pre-catalog sidecar carries no `key`, so it short-circuits before
#    any allocation — which is also why this is safe to leave in the per-image payload path.
function _qc_hydrate_finding(f)
    f isa AbstractDict || return f
    k = get(f, :key, nothing)
    (k isa AbstractString && haskey(QC_TEXT, String(k))) || return f
    subs = get(f, :subs, nothing)
    kw = subs isa AbstractDict ? [Symbol(sk) => sv for (sk, sv) in pairs(subs)] : Pair{Symbol,Any}[]
    t = try
        qc_text(String(k); kw...)
    catch
        return f          # entry changed shape / a sub is missing → keep the snapshot
    end
    d = Dict{String,Any}(String(kk) => vv for (kk, vv) in pairs(f))
    d["short"] = t.short; d["long"] = t.long
    d
end

function _qc_hydrate(doc)
    doc === nothing && return nothing
    fs = get(doc, :findings, nothing)
    fs isa AbstractVector || return doc
    any(f -> f isa AbstractDict && haskey(f, :key), fs) || return doc   # old sidecar → untouched
    d = Dict{String,Any}(String(k) => v for (k, v) in pairs(doc))
    d["findings"] = [_qc_hydrate_finding(f) for f in fs]
    JSON3.read(JSON3.write(d))                                          # keep Symbol+String access
end

# Write (or clear) an image's QC for one (task, output). `findings` empty ⇒ still writes the file with
# an empty list, so a clean re-run overwrites a previous warning rather than leaving it stale.
function write_qc(img::CciaImage, fun_name::AbstractString, value_name::AbstractString,
                  findings::AbstractVector; source = nothing, output = nothing, extras...)
    dir = qc_fun_dir(img, fun_name); mkpath(dir)
    doc = Dict{String,Any}("funName" => string(fun_name), "valueName" => _qc_vn(value_name),
                           "findings" => collect(findings))
    isnothing(source) || (doc["source"] = source)
    isnothing(output) || (doc["output"] = output)
    for (k, v) in extras; doc[string(k)] = v; end
    path = qc_path(img, fun_name, value_name)
    write_json_atomic(path, doc)
    path
end

# The one QC file read — parse + apply the catalog (`_qc_hydrate`). Both readers below go through it
# so finding text can never be stale on one path and current on another.
_read_qc_file(path::AbstractString) = _qc_hydrate(JSON3.read(read(path, String)))

read_qc(img::CciaImage, fun_name::AbstractString, value_name::AbstractString = VERSIONED_DEFAULT_VAL) =
    (p = qc_path(img, fun_name, value_name); isfile(p) ? _read_qc_file(p) : nothing)

# All QC docs for an image, keyed "funName/valueName" → parsed doc. Powers the API image payload.
function read_all_qc(img::CciaImage)
    root = qc_root(img); out = Dict{String,Any}()
    isdir(root) || return out
    for fun in readdir(root)
        fdir = joinpath(root, fun); isdir(fdir) || continue
        for f in readdir(fdir)
            endswith(f, ".json") || continue
            out[string(fun, "/", chopsuffix(f, ".json"))] = _read_qc_file(joinpath(fdir, f))
        end
    end
    out
end

# All QC docs for an image AS THE USER SEES THEM: the persisted sidecars (read_all_qc) PLUS a computed
# calibration fallback for images imported before metadata QC was banked — so the flag here matches the
# image table's indicator. Persisted wins when present. ONE source for the API image payload, the
# session briefing, and any severity roll-up (don't re-merge these two elsewhere).
function all_qc_docs(img::CciaImage)
    docs = read_all_qc(img)
    key  = "importImages.omezarr/" * VERSIONED_DEFAULT_VAL
    if !haskey(docs, key)
        docs[key] = Dict{String,Any}("funName" => "importImages.omezarr",
            "valueName" => VERSIONED_DEFAULT_VAL, "findings" => metadata_qc_findings(img.meta))
    end
    docs
end

# ── Image calibration QC (metadata warnings) ─────────────────────────────────────
# The image's physical-size/timing calibration is a QC concern like any other: missing or
# untrustworthy values get advisory `warn` findings under `importImages.omezarr`, so ONE source
# (qc.jl) drives the image-table indicator, the whiteboard, the lab log and MCP — instead of the
# frontend re-deriving them from the payload (the old `imageMetadataWarnings.ts fieldIssues`, now
# retired). Each finding carries `detail.field ∈ {x,y,z,t}` so the physical-size fix dialog keeps its
# per-field highlight. Findings are RECOMPUTED wherever calibration changes (import / resync /
# metadata edit) via `write_metadata_qc!`, so a fixed image clears its warning. See QC_OBSERVER_PLAN.

# Z-step vs XY pixel-size sanity band — a ratio outside this is far more likely a unit-conversion bug
# (e.g. an ImageJ TIFF calibrated in inch) than a real voxel geometry. Mirrors imageMetadataWarnings.ts.
const _Z_RATIO_MIN = 0.02
const _Z_RATIO_MAX = 50

# Level at which a clipping finding becomes `warn` (below it, detected clipping is `info`), as a
# fraction of the channel's SIGNAL voxels (those above the derived background) — see `intensity_utils.saturation_stats`, which reports both denominators.
#
# **This is a smoke alarm, not a calibrated threshold, and it cannot be calibrated from the data in
# hand.** The number was re-derived rather than guessed once: measured over all 36 channels of the nine
# `kSUFux` movies, the four that clip hold 3.9-7.2e-5 of their SIGNAL voxels at the ceiling (1.1-1.4e-6
# of all voxels — the all-voxel figure is diluted by ~95% empty frame, which is why no threshold on it
# could be argued about). Against signal the worst case is 0.007%. So that session contains no MATERIAL
# clipping at all, on either denominator, and any level between the observed trace and 1% would be
# separating "trace" from "nothing" rather than "material" from "trace".
#
# 1% of signal voxels was therefore set ~140x above anything acquired at the time: it exists to
# catch unmistakable damage — a channel driven far into saturation. It is NOT a claim about where
# clipping starts to matter. A later session clipped 0.03-0.19% of signal — real, but still below this
# level — so detected clipping is now always reported (`info`), and this level only decides `warn`.
#
# The number a user can act on is not a voxel fraction at all: it is how many CELLS have clipped voxels,
# which needs labels and so belongs at measure time — `segment.measureLabels` counts them per channel
# (`measure.cells_clipped`, qc/clipped_cells.jl), at this probe's ceiling.
#
# The metrics are banked regardless of this level, and that is the point of the split: trace-level
# counts are still worth having because the cohort comparison is RELATIVE, so it surfaces an image
# clipping far more than its session peers without anyone choosing an absolute level.
const _SATURATION_WARN_SIGNAL_FRAC = 1e-2

# Level at which a channel is called PHOTON-LIMITED, expressed as the exact-zero fraction of its
# voxels. Structural (needs no metadata), computed at import from the same histogram pass as
# `saturation_stats`. Raises `import.photon_limited`; the per-channel numbers are `img_cleanup_facts`.
#
# **Unvalidated placeholder — calibrated on the dev movies, not on a ground-truth cohort.** SMOOTHING_
# PLAN.md measured `zeroFracIn` on `zolIMa/Dml3RG` — a resonance-scanner acquisition that needed
# denoise — as 91-96% for the three fluorescent channels and untouched for SHG. 0.90 sits at the
# lower end of that band and is deliberately CONSERVATIVE: it will fire on unmistakably sparse
# channels and stay silent on marginal ones. The threshold is a smoke alarm, same posture as
# `_SATURATION_WARN_SIGNAL_FRAC` above — it exists to catch clear photon-limitation, not to draw the
# line between "photon-limited" and "just dim". The number a user can act on ("this channel needs
# denoise") comes from the plan engine reading `zeroFrac` / `signalFrac` directly — this finding is
# only the advisory nudge at import time.
#
# A channel that is BOTH saturated and photon-limited (high zeroFrac + a piled top bin) is rare in
# practice but real (e.g. a dim channel with one hot pixel driven off scale) — the two findings can
# coexist on the same channel, and the plan engine decides which correction dominates.
const _PHOTON_LIMITED_ZERO_FRAC = 0.90

_cal_num(v) = v === nothing ? nothing : (v isa Real ? Float64(v) : tryparse(Float64, string(v)))
_cal_int(v, default::Int) = (n = _cal_num(v); n === nothing ? default : round(Int, n))
_cal_txt(v) = (v === nothing || (v isa AbstractString && isempty(v))) ? nothing : string(v)

"""
    _frame_ranges_text(ranges) -> String

0-based `[first, last]` frame ranges as `"0–3, 50–52"` — the wording of the irregular-interval log line
and QC finding (`metadata.frame_interval_irregular`).
"""
_frame_ranges_text(ranges) = join(("$(r[1])–$(r[2])" for r in ranges), ", ")

# A time-lapse z-stack imported before per-axis units: the import synced its ccid meta into the store,
# writing the shared unit onto z, so a z read in nm (2000) is now 2000 µm in both ccid and the store
# and `_repair_unconverted_axes!` can no longer tell. The factor (1000 or 1/1000, a nm/mm Z beside µm
# XY) whose removal turns an out-of-band Z/X ratio into an ordinary voxel shape (`_Z_RATIO_TYPICAL`,
# narrower than the sanity band: the band is 2500× wide, so it alone would blame a unit for almost any
# odd ratio); `nothing` when no such factor, or Z carries its own unit (a per-axis reader wrote it).
const _Z_RATIO_TYPICAL = (0.2, 20.0)
function _legacy_unconverted_z_factor(meta, size_z, size_t, ratio)
    (size_t > 1 && size_z > 1 && !haskey(meta, "PhysicalSizeZUnit")) || return nothing
    for f in (1e3, 1e-3)
        _Z_RATIO_TYPICAL[1] <= ratio / f <= _Z_RATIO_TYPICAL[2] && return f
    end
    nothing
end

"""
    metadata_qc_findings(meta) -> Vector

Advisory calibration findings for one image, from its `meta` dict (String keys: `SizeZ`/`SizeT`,
`PhysicalSizeX/Y/Z`, `PhysicalSizeUnit`, `PhysicalSizeZ_raw` presence = auto-corrected,
`TimeIncrement`/`TimeIncrementUnit`, `TimeIncrementIrregular` presence = read from an irregular
series' steady part). PURE → unit-tested. Faithful port of the old frontend `fieldIssues`: missing Z
spacing / auto-corrected Z / unusual Z ratio (`metadata.z_spacing_maybe_unconverted` when it is a
legacy time-lapse import's unconverted nm/mm Z, `_legacy_unconverted_z_factor`) / missing frame
interval / unit-less interval / irregular interval / unit-less pixel size. All `warn`; each carries `detail.field`.
"""
function metadata_qc_findings(meta::AbstractDict)
    size_z    = _cal_int(get(meta, "SizeZ", nothing), 1)
    size_t    = _cal_int(get(meta, "SizeT", nothing), 1)
    phys_x    = _cal_num(get(meta, "PhysicalSizeX", nothing))
    phys_z    = _cal_num(get(meta, "PhysicalSizeZ", nothing))
    phys_y    = _cal_num(get(meta, "PhysicalSizeY", nothing))
    phys_unit = _cal_txt(get(meta, "PhysicalSizeUnit", nothing))
    t_incr    = _cal_num(get(meta, "TimeIncrement", nothing))
    t_unit    = _cal_txt(get(meta, "TimeIncrementUnit", nothing))
    z_corr    = haskey(meta, "PhysicalSizeZ_raw")

    fs = Dict{String,Any}[]
    # `key` defaults to the code; the z-axis unit case is the one place they differ.
    mf(code, field; key = code) =
        push!(fs, qc_finding("warn", code; key = key, detail = Dict{String,Any}("field" => field)))

    # XY pixel size — FIRST, because it is the one that blocks rather than merely warns: every task
    # declaring `requires.scale` refuses an image without it (`task_missing_scale`), and
    # `metadata_warning` on the frontend shows the first finding. It was also the one case this
    # function did not cover at all: it read PhysicalSizeX/Y only to check their unit and their ratio
    # to z, so an image with NO pixel size got no finding — the most severe state was the silent one.
    # A zero counts as absent: 0 µm/px is not a measurement.
    for (v, field) in ((phys_x, "x"), (phys_y, "y"))
        (v === nothing || v <= 0) && mf("metadata.pixel_size_unknown", field)
    end

    # Z spacing — the first applicable case only (mirrors the frontend if/elseif chain)
    if size_z > 1 && phys_z === nothing
        mf("metadata.z_spacing_unknown", "z")
    elseif z_corr
        mf("metadata.z_spacing_corrected", "z")
    elseif phys_z !== nothing && phys_x !== nothing && phys_x > 0
        # each axis in µm first: Z may carry its own unit (PhysicalSizeZUnit), e.g. X in nm, Z in µm.
        # An unknown factor makes the ratio meaningless unless both axes share that unit; the unknown
        # unit is flagged below instead.
        if _axes_um_comparable(meta, "X", "Z")
            um(ax) = something(length_unit_um(_meta_axis_length_unit(meta, ax)), 1.0)
            ratio = (phys_z * um("Z")) / (phys_x * um("X"))
            if ratio < _Z_RATIO_MIN || ratio > _Z_RATIO_MAX
                f = _legacy_unconverted_z_factor(meta, size_z, size_t, ratio)
                isnothing(f) ? mf("metadata.z_spacing_unusual", "z") :
                    push!(fs, qc_finding("warn", "metadata.z_spacing_maybe_unconverted";
                                         detail = Dict{String,Any}("field" => "z", "factor" => f,
                                                                   "suggested" => phys_z / f)))
            end
        end
    end

    # frame interval
    if size_t > 1 && t_incr === nothing
        mf("metadata.frame_interval_unknown", "t")
    elseif t_incr !== nothing && t_unit === nothing
        mf("metadata.frame_interval_no_unit", "t")
    elseif t_incr !== nothing && time_unit_seconds(t_unit) === nothing
        mf("metadata.frame_interval_unit_unknown", "t")
    elseif size_t > 1 && t_incr !== nothing &&
           (irr = get(meta, "TimeIncrementIrregular", nothing)) isa AbstractDict
        # Read from an irregular series' steady part (`_recover_ims_time_increment!`): say which
        # timepoints don't run at it. No steady part left: it holds for none of them. Cleared when a
        # human re-enters the interval.
        steady = something(get(irr, "steadyFrames", nothing), [])
        push!(fs, qc_finding("warn", "metadata.frame_interval_irregular";
                             key = isempty(steady) ? "metadata.frame_interval_irregular_throughout" :
                                                     "metadata.frame_interval_irregular",
                             interval = string(round(t_incr * time_unit_seconds(t_unit); sigdigits = 3), " s"),
                             frames = _frame_ranges_text(something(get(irr, "frames", nothing), [])),
                             detail = Dict{String,Any}("field" => "t", "frames" => get(irr, "frames", []),
                                                       "steadyFrames" => steady)))
    end

    # spatial unit — one PhysicalSizeUnit covers x/y/z; flag whichever axes carry a value. A unit the
    # import only assumed (`PIXEL_UNIT_ASSUMED_KEY`: a TIFF scale with no unit) counts as none for XY.
    if phys_unit !== nothing && get(meta, PIXEL_UNIT_ASSUMED_KEY, false) === true
        phys_x !== nothing && mf("metadata.pixel_size_no_unit", "x")
        phys_y !== nothing && mf("metadata.pixel_size_no_unit", "y")
    elseif phys_unit === nothing
        phys_x !== nothing && mf("metadata.pixel_size_no_unit", "x")
        phys_y !== nothing && mf("metadata.pixel_size_no_unit", "y")
        (phys_z !== nothing && !any(f -> f["detail"]["field"] == "z", fs)) &&
            mf("metadata.pixel_size_no_unit", "z"; key = "metadata.voxel_depth_no_unit")
    elseif phys_x !== nothing && length_unit_um(phys_unit) === nothing
        mf("metadata.pixel_size_unit_unknown", "x")
    end
    # an axis the import couldn't convert keeps its own unit (`PhysicalSize{Y,Z}Unit`); an unknown one
    # is read as µm by `img_physical_sizes`, so flag it like the shared unit
    for (A, v, field, key) in (("X", phys_x, "x", "metadata.pixel_size_unit_unknown"),
                               ("Y", phys_y, "y", "metadata.pixel_size_unit_unknown"),
                               ("Z", phys_z, "z", "metadata.voxel_depth_unit_unknown"))
        own = _cal_txt(get(meta, "PhysicalSize$(A)Unit", nothing))
        (v !== nothing && own !== nothing && length_unit_um(own) === nothing) || continue
        any(f -> f["code"] == "metadata.pixel_size_unit_unknown" && f["detail"]["field"] == field, fs) ||
            mf("metadata.pixel_size_unit_unknown", field; key = key)
    end
    fs
end

"""
    import_metrics(meta) -> Union{Dict,Nothing}

Objective, cohort-comparable metrics EVERY import produces: channel/Z/T counts (`nChannels`/`nZ`/`nT`)
from the OME metadata (`SizeC`/`SizeZ`/`SizeT`). An image whose channel count or dimensionality
differs from its cohort peers is an outlier (wrong file imported / acquisition misconfigured).
`nothing` only for pre-metadata images carrying none of these keys. This is the base import metric
the QC convention requires of every result-producing task (MODULES.md → QC).
"""
function import_metrics(meta::AbstractDict)
    d = Dict{String,Any}()
    for (key, name) in (("SizeC", "nChannels"), ("SizeZ", "nZ"), ("SizeT", "nT"))
        v = _cal_int(get(meta, key, nothing), -1)
        v >= 0 && (d[name] = v)
    end
    isempty(d) ? nothing : d
end

"""
    saturation_qc_findings(meta) -> Vector

One finding per channel that clipped at acquisition — detected by `intensity_utils.is_saturated`:
`warn` with at least `_SATURATION_WARN_SIGNAL_FRAC` of its signal voxels at the ceiling, `info` below.
From the persisted `meta["saturation"]` (written by `ImportOmezarr`, which checks every import).
PURE → unit-tested. Empty when the check didn't run (an image imported before it existed, or a
non-integer store).

Advisory, like all QC — but this is the one import finding a user can only act on *before* the
experiment: clipped values are gone, so no correction, threshold or rescale recovers them. Hence the
imperative long text points at the acquisition, not at a parameter — except at an 8-bit file's own
ceiling with no 8-bit detector on record (`_clipped_at_export_ceiling`), where it points at the
original file: an export rescaled to 8 bits clips there whatever the detector did; and at `info`
(`import.channel_saturated_trace`), where a few hundred clipped voxels are an observation, not a
reason to change the acquisition.

Detection lives in `intensity_utils.is_saturated` and is structural (a pile-up in the brightest
occupied bin), so it holds for a 12-bit sensor stored in 16-bit words — where the obvious
"fraction at the dtype maximum" test reads 0 on visibly clipped data.
"""
function saturation_qc_findings(meta::AbstractDict)
    fs = Dict{String,Any}[]
    for ch in _saturation_channels(meta)
        get(ch, "saturated", false) === true || continue
        # Detected = a finding. `warn` only when unmistakable (see _SATURATION_WARN_SIGNAL_FRAC); below
        # that it is `info`: still clipped, still unrecoverable, still worth seeing on the channel — a
        # trace pile-up hidden from the user is a clipped channel they never hear about. Normalised by
        # SIGNAL voxels, not all voxels.
        frac = _cal_num(get(ch, "clippedSignalFrac", nothing))
        isnothing(frac) && continue
        level = channel_clipped_heavily(ch) ? "warn" : "info"
        i = _cal_int(get(ch, "index", nothing), 0)
        export_ceiling = _clipped_at_export_ceiling(meta, ch, i)
        push!(fs, qc_finding(level, "import.channel_saturated"; channel = i,
            key = export_ceiling ? "import.channel_saturated_export" :
                  level == "info" ? "import.channel_saturated_trace" : "import.channel_saturated",
            # the COUNT plus the SIGNAL-relative percentage. Not the all-voxel fraction: measured on a
            # real session that is ~1e-6, which rounds to "0.0001%" and says more about how much blank
            # frame there is than about the clipping.
            detail = Dict{String,Any}("channel"        => i,
                                      "topValue"       => _cal_num(get(ch, "topValue", nothing)),
                                      "clippedVoxels"  => _cal_num(get(ch, "topCount", nothing)),
                                      "clippedSignalPct" => round(frac * 100, digits = 3),
                                      "exportCeiling"  => export_ceiling)))
    end
    fs
end

"""
    _clipped_at_export_ceiling(meta, ch, i) -> Bool

Whether channel `i`'s pile-up sits at an 8-bit file's own ceiling (stored in 8 bits, top value 255)
and the source's settings do not record an 8-bit detector for it. A file rescaled to 8 bits on export
(Imaris, Fiji "Save as 8-bit", a data portal) clips there whatever the detector did, so the gain advice
would be a guess: the original acquisition file is what shows detector clipping. A recorded
`bitDepth` of 8 (an LSM that acquired in 8 bits) is the detector's own ceiling and keeps the gain
advice; an unrecorded one (no settings read, or a reader without detector bits) counts as an export.
"""
function _clipped_at_export_ceiling(meta::AbstractDict, ch::AbstractDict, i::Int)::Bool
    _cal_int(get(ch, "containerBits", nothing), 0) == 8 || return false
    _cal_int(get(ch, "topValue", nothing), -1) == 255 || return false
    acq = get(meta, "acquisition", nothing)
    acq isa AbstractDict || return true
    chans = get(Dict{String,Any}(String(k) => v for (k, v) in acq), "channels", nothing)
    chans isa AbstractVector || return true
    for c in chans
        c isa AbstractDict || continue
        c = Dict{String,Any}(String(k) => v for (k, v) in c)
        _cal_int(get(c, "order", nothing), 0) == i + 1 || continue      # `order` is 1-based
        return _cal_int(get(c, "bitDepth", nothing), 0) != 8
    end
    true
end

"""
    export_ceiling_channels(meta) -> Vector{Int}

The 0-based channels whose import probe tops out at an 8-bit export's ceiling
(`_clipped_at_export_ceiling`): for the tasks downstream of import that report clipping (denoise's
saturation gate, AF correction's saturated input), so none of them gives gain advice there either.
`meta` is the image's `meta` — String or Symbol keys.
"""
function export_ceiling_channels(meta::AbstractDict)::Vector{Int}
    m = Dict{String,Any}(String(k) => v for (k, v) in meta)
    out = Int[]
    for ch in _saturation_channels(m)
        i = _cal_int(get(ch, "index", nothing), -1)
        i >= 0 && _clipped_at_export_ceiling(m, ch, i) && push!(out, i)
    end
    out
end

"""
    partial_timepoint_qc_findings(meta) -> Vector

Zero or one finding from `meta["partialTimepoint"]` — a last timepoint the acquisition stopped before
finishing (written by `ImportOmezarr` via `_apply_partial_timepoint!`). `info` when the import dropped
it, `warn` when it is still in the store (kept on request, a failed trim, or an image imported before
the check: `ensure_saturation_meta!` records it without trimming). PURE → unit-tested.
"""
function partial_timepoint_qc_findings(meta::AbstractDict)
    pt = get(meta, "partialTimepoint", nothing)
    pt isa AbstractDict || return Dict{String,Any}[]
    pt = Dict{String,Any}(String(k) => v for (k, v) in pt)
    n  = length(something(get(pt, "emptyZ", nothing), []))
    nz = _cal_int(get(pt, "sizeZ", nothing), 0)
    detail = Dict{String,Any}("t" => _cal_int(get(pt, "t", nothing), 0), "emptyZ" => get(pt, "emptyZ", []),
                              "sizeZ" => nz)
    get(pt, "trimmed", false) === true ?
        [qc_finding("info", "import.partial_timepoint_dropped"; n = n, count = nz, detail = detail)] :
        [qc_finding("warn", "import.partial_timepoint"; n = n, count = nz, detail = detail)]
end

"""
    photon_limited_qc_findings(meta) -> Vector

Zero or one `info` finding summarising every photon-limited channel — `zeroFrac >=
_PHOTON_LIMITED_ZERO_FRAC` per the same `meta["saturation"]["channels"]` block the saturation
finding reads. Photon-limitation is a **scanning-mode property** (laser power / PMT gain / dwell
time are set once for the acquisition), so a per-channel finding would be N copies of the same
observation — one combined finding matches the mental model and cuts the QC noise. Detail carries
the per-channel breakdown. The text states the measurement, not a method (CLEANUP_FACTS_PLAN D6);
the per-channel numbers for every channel, under the cutoff too, are `img_cleanup_facts`.

PURE → unit-tested. Empty when the check didn't run (an image imported before the sparsity fields
existed, or a non-integer store where `saturation_stats` was never computed) OR when no channel is
photon-limited.
"""
function photon_limited_qc_findings(meta::AbstractDict)
    hits = Tuple{Int,Float64,Union{Float64,Nothing}}[]
    for ch in _saturation_channels(meta)
        channel_photon_limited(ch) === true || continue
        zf = _cal_num(get(ch, "zeroFrac", nothing))
        i  = _cal_int(get(ch, "index", nothing), 0)
        sf = _cal_num(get(ch, "signalFrac", nothing))
        push!(hits, (i, zf, sf))
    end
    isempty(hits) && return Dict{String,Any}[]
    channels    = [h[1] for h in hits]
    worst_zf    = maximum(h[2] for h in hits)
    worst_pct   = round(worst_zf * 100, digits = 1)
    n           = length(hits)
    ch_list_str = join(channels, ", ")
    per_ch      = [Dict{String,Any}("channel"    => h[1],
                                    "zeroFrac"   => h[2],
                                    "signalFrac" => h[3]) for h in hits]
    [qc_finding("info", "import.photon_limited";
                n = n, s = (n == 1 ? "" : "s"), pct = worst_pct, channels = ch_list_str,
                detail = Dict{String,Any}("channels"      => channels,
                                          "nChannels"     => n,
                                          "worstZeroFrac" => worst_zf,
                                          "worstPct"      => worst_pct,
                                          "perChannel"    => per_ch))]
end

"""
    pyramid_layout(zarr_path) -> Union{NamedTuple,Nothing}

Layout facts a pyramid QC finding needs: `(nLevels, l0XY, l0ChunkXY, deepestGridXY, suggestedLevels)`.
`nothing` when the store carries no readable multiscales metadata.

`suggestedLevels` is the smallest `N` that would collapse the deepest level to one chunk given the
L0 XY and chunk size — `1 + ceil(log2(max(w, h) / chunk))`, or 1 when the store already fits.
`deepestGridXY` is the actual XY tile count at the deepest level as written on disk (bf2raw caps
chunks to the frame, so this can be 1×1 even when the maths says more levels would help).

Pure metadata read — no pixels — and read STRUCTURALLY through `series_base` / `ngff_multiscales`
so it works for both bf2raw and flat `create_multiscales` stores.
"""
function pyramid_layout(zarr_path::AbstractString)
    isdir(zarr_path) || return nothing
    base = try series_base(zarr_path) catch; return nothing end
    ms   = try ngff_multiscales(base)  catch; return nothing end
    isnothing(ms) && return nothing
    datasets = get(first(ms), :datasets, nothing)
    (isnothing(datasets) || isempty(datasets)) && return nothing

    # L0 shape + chunks. Both are XY-only for this finding — T/C/Z stay at 1 across every level and
    # do not enter the "how many tiles cover a frame" question the pyramid depth is being scored on.
    l0_path = joinpath(base, string(get(first(datasets), :path, "0")))
    path_inside(base, l0_path) || return nothing            # `.zattrs` may not point outside (audit F15)
    l0_meta = try zarr_array_meta(l0_path) catch; nothing end
    isnothing(l0_meta) && return nothing
    l0_shape = collect(Int, get(l0_meta, :shape, Int[]))
    l0_chunk = _pyramid_chunk_shape(l0_meta)
    (length(l0_shape) < 2 || length(l0_chunk) < 2) && return nothing
    # Y then X, matching NGFF row-major axis order and how storeLevelRows on the frontend renders it
    # (shape[-2] then shape[-1]) — the finding text and the modal have to say the same thing.
    l0h, l0w = l0_shape[end-1], l0_shape[end]
    ch,  cw  = l0_chunk[end-1], l0_chunk[end]
    (cw <= 0 || ch <= 0) && return nothing

    # Deepest level's actual chunk grid, computed from what is on disk rather than assumed 2× per
    # step. bf2raw's cap-to-frame keeps deepest at 1×1 even when levels are short (see FtGoJO);
    # a re-tiling writer might not.
    deep_path = joinpath(base, string(get(last(datasets), :path, "0")))
    path_inside(base, deep_path) || return nothing          # (audit F15, as L0 above)
    deep_meta = try zarr_array_meta(deep_path)
                catch; nothing end
    deep_shape = isnothing(deep_meta) ? Int[] : collect(Int, get(deep_meta, :shape, Int[]))
    deep_chunk = isnothing(deep_meta) ? Int[] : _pyramid_chunk_shape(deep_meta)
    (length(deep_shape) < 2 || length(deep_chunk) < 2) && return nothing
    gh = deep_chunk[end-1] > 0 ? cld(deep_shape[end-1], deep_chunk[end-1]) : 1
    gw = deep_chunk[end]   > 0 ? cld(deep_shape[end],   deep_chunk[end])   : 1

    # `suggestedLevels` — how deep the pyramid WOULD have to be to end at one tile. Uses L0 chunk
    # (which is the tile-serving unit anyone will decide the LOD off) rather than the store's
    # smallest chunk. `+ 1` because "one level" IS L0 alone; "two levels" adds one 2× downsample.
    dim_max = max(l0w, l0h); chunk_max = max(cw, ch)
    suggested = dim_max <= chunk_max ? length(datasets) :
                Int(ceil(log2(dim_max / chunk_max))) + 1
    (; nLevels = length(datasets), l0YX = (l0h, l0w), l0ChunkYX = (ch, cw),
       deepestGridYX = (gh, gw), suggestedLevels = suggested)
end

# XY chunk shape from a `.zarray` (v2) or `zarr.json` (v3). Local mirror of the api-side helper —
# duplicated deliberately, so app-side QC doesn't depend on the api package loading first.
function _pyramid_chunk_shape(meta)
    haskey(meta, :chunks) && return collect(Int, meta[:chunks])
    grid = get(meta, :chunk_grid, nothing)
    isnothing(grid) && return Int[]
    cfg = get(grid, :configuration, nothing)
    isnothing(cfg) && return Int[]
    collect(Int, get(cfg, :chunk_shape, Int[]))
end

"""
    pyramid_qc_findings(zarr_path) -> Vector

`warn` when the pyramid didn't go deep enough for this image — i.e. the deepest level still
has more than one tile per axis, so no zoomed-out view fetches the whole frame in one request.
Empty when the store has no multiscales, or when the deepest level is already 1×1.

Advisory: the store still works at full resolution; it just means low-zoom viewport paints
stay per-tile fetches.
"""
function pyramid_qc_findings(zarr_path::AbstractString)
    layout = pyramid_layout(zarr_path)
    isnothing(layout) && return Dict{String,Any}[]
    gh, gw = layout.deepestGridYX
    (gw <= 1 && gh <= 1) && return Dict{String,Any}[]
    tiles = gw * gh
    [qc_finding("warn", "import.pyramid_too_shallow";
                tiles = "$(gh)×$(gw)", suggest = layout.suggestedLevels,
                detail = Dict{String,Any}(
                    "nLevels"           => layout.nLevels,
                    "suggestedLevels"   => layout.suggestedLevels,
                    "l0Height"          => layout.l0YX[1],
                    "l0Width"           => layout.l0YX[2],
                    "chunkHeight"       => layout.l0ChunkYX[1],
                    "chunkWidth"        => layout.l0ChunkYX[2],
                    "deepestGridHeight" => gh,
                    "deepestGridWidth"  => gw,
                    "deepestGridTiles"  => tiles))]
end

"""
    pyramid_metrics(zarr_path) -> Union{Dict,Nothing}

Cohort-comparable pyramid layout: `nPyramidLevels` and `deepestGridTiles` (the tile count at the
deepest level). Peers imported the same way usually agree on both; a lone outlier is either a
re-import at a different setting or a chunk-shape difference worth noticing.
"""
function pyramid_metrics(zarr_path::AbstractString)
    layout = pyramid_layout(zarr_path)
    isnothing(layout) && return nothing
    Dict{String,Any}("nPyramidLevels"   => layout.nLevels,
                     "deepestGridTiles" => layout.deepestGridYX[1] * layout.deepestGridYX[2])
end

# `meta["saturation"]["channels"]`, normalised to String-keyed Dicts. JSON3 hands back Symbol keys
# (CLAUDE.md → JSON3 gotcha), and this is read from the persisted ccid on every QC recompute.
function _saturation_channels(meta::AbstractDict)::Vector{Dict{String,Any}}
    s = get(meta, "saturation", nothing)
    s isa AbstractDict || return Dict{String,Any}[]
    chans = get(Dict{String,Any}(String(k) => v for (k, v) in s), "channels", nothing)
    chans isa AbstractVector || return Dict{String,Any}[]
    out = Dict{String,Any}[]
    for ch in chans
        ch isa AbstractDict && push!(out, Dict{String,Any}(String(k) => v for (k, v) in ch))
    end
    out
end

"""
    channel_photon_limited(ch) -> Union{Bool,Nothing}

The per-channel rule behind `import.photon_limited`: `zeroFrac >= _PHOTON_LIMITED_ZERO_FRAC`. `ch` is
one entry of [`_saturation_channels`](@ref). `nothing` when the probe has no zero fraction for it.
"""
function channel_photon_limited(ch::AbstractDict)::Union{Bool,Nothing}
    zf = _cal_num(get(ch, "zeroFrac", nothing))
    isnothing(zf) ? nothing : zf >= _PHOTON_LIMITED_ZERO_FRAC
end

"""
    channel_clipped_heavily(ch) -> Bool

Whether one entry of [`_saturation_channels`](@ref) is clipped at the level `saturation_qc_findings`
raises as `warn`: flagged `saturated` with at least `_SATURATION_WARN_SIGNAL_FRAC` of its signal voxels
at the ceiling. A trace pile-up below that level is `info` at import ("usually harmless"), so a task
downstream must not refuse or drop the channel for it. `saturation_qc_findings` takes its level from
here. One case differs on purpose: a flagged channel with no `clippedSignalFrac` (a probe from before
the field) gets no import finding, since there is no number to show, but counts as heavy here. There
is no number to call it a trace either, so a gate keeps refusing it as it did before the split.
`ensure_saturation_meta!` re-probes such an image before the denoise gate reads it.
"""
function channel_clipped_heavily(ch::AbstractDict)::Bool
    get(ch, "saturated", false) === true || return false
    frac = _cal_num(get(ch, "clippedSignalFrac", nothing))
    isnothing(frac) || frac >= _SATURATION_WARN_SIGNAL_FRAC
end

"""
    saturation_log_line(meta) -> Union{String,Nothing}

The import run-log line for clipped channels, at the level `saturation_qc_findings` gives them:
`[WARN]` when any channel is clipped heavily ([`channel_clipped_heavily`](@ref)), `[INFO]` when the
only clipping is trace pile-ups, `nothing` when no channel is flagged. Pure.
"""
function saturation_log_line(meta::AbstractDict)::Union{String,Nothing}
    chans = [ch for ch in _saturation_channels(meta) if get(ch, "saturated", false) === true]
    isempty(chans) && return nothing
    heavy = count(channel_clipped_heavily, chans)
    heavy > 0 && return "[WARN] $heavy channel(s) clipped at acquisition — see QC"
    "[INFO] $(length(chans)) channel(s) with a few clipped voxels (usually harmless) — see QC"
end

"""
    channel_signal_flags(meta, wanted) -> NamedTuple

The two import facts a cleanup task's channel pick depends on, for the `wanted` 0-based channel
indices: `saturated` (the channels the denoise gate refuses — clipped at `warn` level,
[`channel_clipped_heavily`](@ref); a trace pile-up is not in it), `photonLimited` and
`notPhotonLimited` (the `import.photon_limited` rule). A channel the probe has no number for is in
neither photon list. Each list is sorted. Pure.
"""
function channel_signal_flags(meta::AbstractDict, wanted::AbstractVector{<:Integer})
    sat, pl, npl = Int[], Int[], Int[]
    for ch in _saturation_channels(meta)
        idx = get(ch, "index", nothing)
        idx isa Integer && Int(idx) in wanted || continue
        channel_clipped_heavily(ch) && push!(sat, Int(idx))
        p = channel_photon_limited(ch)
        p === true  && push!(pl, Int(idx))
        p === false && push!(npl, Int(idx))
    end
    (saturated = sort!(sat), photonLimited = sort!(pl), notPhotonLimited = sort!(npl))
end

"""
    saturation_metrics(meta) -> Union{Dict,Nothing}

Cohort-comparable saturation counts: `nChannelsSaturated`, plus the worst channel's clipped fraction
against its SIGNAL voxels (`maxClippedSignalFrac` — the one to compare, since it does not move with how
much empty frame an acquisition contains) and against all voxels (`maxClippedFrac`, kept because it is
already banked). `nothing` when the check didn't run.

Cohort-comparable because both describe the ACQUISITION, not a parameter anyone typed — so an image
clipping far more than its session peers is a real gain/expression difference. Measured across nine
movies from one session, 4 had a clipped channel and 5 did not, which is exactly the spread an
outlier flag should surface.
"""
function saturation_metrics(meta::AbstractDict)
    chans = _saturation_channels(meta)
    isempty(chans) && return nothing
    n = 0; worst = 0.0; worst_sig = 0.0
    # Sparsity across channels (CORRECTION_QC_PLAN Q-M4). `maxZeroFrac`
    # surfaces the sparsest channel in the image (a cohort outlier is a channel that is much sparser
    # than its peers — e.g. one acquired on the resonance scanner while the rest were galvo).
    # `minSignalFrac` is the complement view — the channel with the least above-background
    # population. Both zero when no channel has the sparsity fields (image imported before they
    # existed) — a legitimate absent-signal case, same posture as `nChannelsSaturated == 0`.
    max_zero = 0.0; min_sig = Inf; has_sparsity = false
    for ch in chans
        get(ch, "saturated", false) === true && (n += 1)
        v = _cal_num(get(ch, "topFrac", nothing))
        isnothing(v) || (worst = max(worst, v))
        vs = _cal_num(get(ch, "clippedSignalFrac", nothing))
        isnothing(vs) || (worst_sig = max(worst_sig, vs))
        zf = _cal_num(get(ch, "zeroFrac", nothing))
        if !isnothing(zf)
            has_sparsity = true
            max_zero = max(max_zero, zf)
        end
        sf = _cal_num(get(ch, "signalFrac", nothing))
        isnothing(sf) || (min_sig = min(min_sig, sf))
    end
    # `maxClippedSignalFrac` is the cohort-interesting one — it does not move with how much empty frame
    # an acquisition happens to contain. `maxClippedFrac` stays because it is already banked.
    out = Dict{String,Any}("nChannelsSaturated" => n, "maxClippedFrac" => worst,
                           "maxClippedSignalFrac" => worst_sig)
    if has_sparsity
        out["maxZeroFrac"]   = max_zero
        out["minSignalFrac"] = isfinite(min_sig) ? min_sig : 0.0
    end
    out
end

"""A probe stored before `floor` existed said "background clipped at 0" from the zero fraction alone, a
cause it could not know (photon-counted zeros read the same). Pass what it measured instead until
`ensure_saturation_meta!` re-probes it; a probe with `floor` passes through unchanged."""
function _noise_without_guessed_cause(noise, floor)
    (noise isa AbstractDict && isnothing(floor)) || return noise
    n = Dict{String,Any}(String(k) => v for (k, v) in noise)
    get(n, "untestable", nothing) == "background clipped at 0" &&
        (n["untestable"] = "most voxels are 0 (refresh metadata for why)")
    n
end

"""
    img_cleanup_facts(img) -> Dict

What was measured about an image that bears on Cleanup, with no verdict attached
(docs/todo/CLEANUP_FACTS_PLAN.md Decision 1). Two lists:

- `channels`: one entry per channel in `meta["saturation"]` — `index`, `name`, `zeroPct` (voxels
  that are exactly 0, % of all voxels) and `clippedPct` (voxels piled up at the top value, % of
  SIGNAL voxels; 0 when the structural detector found no pile-up). Either is `nothing` when the
  image was imported before that field existed.
- `drift`: one entry per drift-correction output — `valueName`, `maxDriftPx` (the XY excursion the
  run measured) and `maxDriftUm` (`nothing` when the image has no physical pixel size).
- `sharedStructure`: the import probe's signal pass (`data_path.measure_signal`) — channel pairs that
  show the same structure. No drift before correction: the probe doesn't estimate it (the drift
  correction task does, and its runs are `drift` above).

No cutoff and no "do this": the task text (`useWhen` / `notWhen`) says what each method needs, the
reader matches the two. The MCP's `get_image_info` reads this from the image payload — there is no
separate agent tool (Decision 5) and no GUI surface. Cheap enough for a payload: the
meta is in memory and the drift numbers are one small sidecar read per drift run.
"""
function img_cleanup_facts(img::CciaImage)::Dict{String,Any}
    names = something(channel_names(img), String[])
    channels = Dict{String,Any}[]
    for ch in _saturation_channels(img.meta)
        i  = _cal_int(get(ch, "index", nothing), length(channels))
        zf = _cal_num(get(ch, "zeroFrac", nothing))
        cf = _cal_num(get(ch, "clippedSignalFrac", nothing))
        clipped = get(ch, "saturated", false) === true ? cf : (isnothing(cf) ? nothing : 0.0)
        push!(channels, Dict{String,Any}(
            "index"      => i,
            "name"       => i + 1 <= length(names) ? names[i + 1] : "Channel $(i + 1)",
            "zeroPct"    => isnothing(zf) ? nothing : round(zf * 100, digits = 1),
            "clippedPct" => isnothing(clipped) ? nothing : round(clipped * 100, digits = 3),
            # Where in the stack, from the same probe: per depth / per frame p50, p99, zero fraction
            # and voxels at the channel ceiling (`intensity_utils.PlaneProfile`). Absent on images
            # probed before it existed until `ensure_saturation_meta!` re-probes them.
            "profile"    => get(ch, "profile", nothing),
            # What landed in the file (`data_path.measure_store`): store dtype bits, p1/p50/p99.9/max
            # of non-zero voxels + a 32-bin histogram, what the exact zeros are (photon-counted vs a
            # background clipped at 0, with photons per voxel), and the noise floor / SNR or why it
            # can't be measured. Same absence rule as `profile`.
            "containerBits" => get(ch, "containerBits", nothing),
            "topValue"      => get(ch, "topValue", nothing),
            "saturated"     => get(ch, "saturated", nothing),
            "range"         => get(ch, "range", nothing),
            "floor"         => get(ch, "floor", nothing),
            "noise"         => _noise_without_guessed_cause(get(ch, "noise", nothing), get(ch, "floor", nothing)),
            # Grey levels per photon from the image's own noise, and photons on the channel's objects
            # and at its ceiling (`photon_utils`, docs/todo/ACQUISITION_TEST_CHECK_PLAN.md).
            "photons"       => get(ch, "photons", nothing)))
    end
    um_per_px = img_is_calibrated(img) ? img_physical_sizes(img)[1][3] : nothing
    drift = Dict{String,Any}[]
    dir = qc_fun_dir(img, "cleanupImages.driftCorrect")      # only this task's sidecars, not all QC
    for f in (isdir(dir) ? sort(readdir(dir)) : String[])
        endswith(f, ".json") || continue
        doc = _read_qc_file(joinpath(dir, f))
        m  = get(doc, :metrics, nothing)
        px = m isa AbstractDict ? _cal_num(get(m, :maxDriftPx, nothing)) : nothing
        isnothing(px) && continue
        push!(drift, Dict{String,Any}(
            "valueName"  => String(get(doc, :valueName, chopsuffix(f, ".json"))),
            "maxDriftPx" => px,
            "maxDriftUm" => isnothing(um_per_px) ? nothing : round(px * um_per_px, digits = 1)))
    end
    sat = get(img.meta, "saturation", nothing)
    sat = sat isa AbstractDict ? Dict{String,Any}(String(k) => v for (k, v) in sat) : Dict{String,Any}()
    Dict{String,Any}("channels" => channels, "drift" => drift,
                     # the import probe's own read of the raw movie: channel pairs showing the same
                     # structure (Pearson r on smoothed voxels)
                     "sharedStructure" => get(sat, "sharedStructure", nothing),
                     # a slide scan's tissue (`tissue_utils`): share of the plane, and how many of the
                     # signal pass's patches sat on it
                     "tissue" => get(sat, "tissue", nothing))
end

# Compute + persist an image's import QC. Re-reads the PERSISTED ccid meta (not the possibly stale
# in-memory `img.meta`) so it's correct from any call site — import, resync, metadata edit. Writes
# even when clean (empty findings), so a fixed image overwrites its stale warning. Recomputed from
# persisted meta, so findings and metrics never diverge.
function write_metadata_qc!(img::CciaImage)
    ccid = state_file(img)
    isfile(ccid) || return
    raw      = read_ccid_raw(ccid)
    meta     = Dict{String,Any}(String(k) => v for (k, v) in get(raw, "meta", Dict{String,Any}()))
    # Pyramid depth is a store fact, not a meta fact — SizeX/SizeY were deliberately kept off `meta`
    # (see `read_ome_metadata`, and its comment about the extent being per-version). So the pyramid
    # QC reads the default store directly. Absent path (registered filepath missing) reports no
    # findings and no metrics, same as saturation when the check didn't run.
    zp = img_filepath(img, VERSIONED_DEFAULT_VAL)
    findings = vcat(metadata_qc_findings(meta), saturation_qc_findings(meta),
                    photon_limited_qc_findings(meta), partial_timepoint_qc_findings(meta),
                    profile_qc_findings(meta),
                    isnothing(zp) ? Dict{String,Any}[] : pyramid_qc_findings(zp))

    metrics = import_metrics(meta)
    sm      = saturation_metrics(meta)
    isnothing(sm) || (metrics = merge(isnothing(metrics) ? Dict{String,Any}() : metrics, sm))
    prm     = profile_metrics(meta)
    isnothing(prm) || (metrics = merge(isnothing(metrics) ? Dict{String,Any}() : metrics, prm))
    pm      = isnothing(zp) ? nothing : pyramid_metrics(zp)
    isnothing(pm) || (metrics = merge(isnothing(metrics) ? Dict{String,Any}() : metrics, pm))

    if isnothing(metrics)
        write_qc(img, "importImages.omezarr", VERSIONED_DEFAULT_VAL, findings)
    else
        write_qc(img, "importImages.omezarr", VERSIONED_DEFAULT_VAL, findings; metrics = metrics)
    end
end

# ── The raw source still the one imported? ──────────────────────────────────────
# Import banks `meta.oriFingerprint` (`import_source_fingerprint`); this re-takes it — the same bounded
# read (≤ 2 × sampleBytes, plus `stat` of OIR companions) — and says when the file at `ori_path` is gone
# or no longer the one imported. Under `source.importImages.omezarr`, beside the import's own doc (which
# `write_metadata_qc!` rewrites whole), refreshed by `resync_ome_meta!`. Advisory: nothing is blocked.
const SOURCE_QC_FUN = "source.importImages.omezarr"

"""
    source_fingerprint_findings(recorded, current) -> Vector

Compare the import's `recorded` fingerprint with one taken now (`current`, empty = no file there).
`source.missing` (`info` — raw files often live on a drive that is not always attached) when there is
no file; `source.changed` (`warn`) when `size`, `sample` or the companions' `count`/`bytes` differ.
`mtime` is not compared: a plain copy moves it. Nothing when nothing was recorded. PURE — unit-tested.
"""
function source_fingerprint_findings(recorded::AbstractDict, current::AbstractDict)
    rec = Dict{String,Any}(String(k) => v for (k, v) in recorded)
    isempty(rec) && return Dict{String,Any}[]
    path = string(get(rec, "path", ""))
    isempty(current) &&
        return [qc_finding("info", "source.missing"; detail = Dict{String,Any}("path" => path))]
    cur = Dict{String,Any}(String(k) => v for (k, v) in current)
    comp(d) = (c = get(d, "companions", nothing);
               c isa AbstractDict ? (get(c, "count", get(c, :count, nothing)), get(c, "bytes", get(c, :bytes, nothing))) : nothing)
    differs = String[]
    for k in ("size", "sample")
        string(get(rec, k, "")) == string(get(cur, k, "")) || push!(differs, k)
    end
    comp(rec) == comp(cur) || push!(differs, "companions")
    isempty(differs) && return Dict{String,Any}[]
    [qc_finding("warn", "source.changed"; detail = Dict{String,Any}("path" => path, "differs" => differs))]
end

"""
    write_source_qc!(img) -> path | nothing

Re-fingerprint `img`'s raw source at `meta.ori_path` with the method and sample size the import
recorded, and bank `source_fingerprint_findings` under `SOURCE_QC_FUN`. Writes only when there is a
finding or to CLEAR an earlier one; nothing for an image imported before fingerprints were recorded.
Never throws.
"""
function write_source_qc!(img::CciaImage)
    try
        rec = get(img.meta, "oriFingerprint", nothing)
        (rec isa AbstractDict && !isempty(rec)) || return nothing
        path = string(get(img.meta, "ori_path", get(rec, "path", "")))
        isempty(path) && return nothing
        n = get(rec, "sampleBytes", SOURCE_FINGERPRINT_SAMPLE)
        cur = isfile(path) ? import_source_fingerprint(path; sample_bytes = n isa Integer ? n : SOURCE_FINGERPRINT_SAMPLE) :
                             Dict{String,Any}()
        findings = source_fingerprint_findings(merge(Dict{String,Any}(String(k) => v for (k, v) in rec),
                                                     Dict{String,Any}("path" => path)), cur)
        (isempty(findings) && !isfile(qc_path(img, SOURCE_QC_FUN))) && return nothing
        write_qc(img, SOURCE_QC_FUN, VERSIONED_DEFAULT_VAL, findings)
    catch e
        @warn "raw source check failed" uid = img.uid exception = e
        nothing
    end
end

# ── A run that computed with an assumed scale ────────────────────────────────────
# Import QC says the image lacks a scale; these say a RUN used the fallback — banked on the run, so the
# warning sits next to the numbers it affects. Under `calibration.{fun}`, beside the task's own
# `{fun}` doc (the `cohort.{fun}` pattern), so neither overwrites the other.

const _DEFAULTED_SCALE_KEYS = Dict(
    "xy" => "calibration.xy_assumed", "z" => "calibration.z_assumed", "t" => "calibration.t_assumed")
const _DEFAULTED_UNIT_KEYS = Dict(
    "xy" => "calibration.length_unit_assumed", "z" => "calibration.length_unit_assumed",
    "t" => "calibration.time_unit_assumed")

"""
    defaulted_scale_qc_findings(defaulted) -> Vector

One `warn` per axis in `defaulted` (`run_scale_defaults`'s `{axis: {reason, used}}`), each with
`detail.field` (`xy`/`z`/`t`), `detail.reason` and `detail.used` (the value the run computed with —
µm/px or min/frame). PURE — unit-tested. Advisory: the run has already happened.
"""
function defaulted_scale_qc_findings(defaulted::AbstractDict)
    fs = Dict{String,Any}[]
    for ax in ("xy", "z", "t")
        x = get(defaulted, ax, nothing)
        x isa AbstractDict || continue
        reason = string(get(x, "reason", ""))
        key = get(reason == "unknownUnit" ? _DEFAULTED_UNIT_KEYS : _DEFAULTED_SCALE_KEYS, ax, nothing)
        isnothing(key) && continue
        used = get(x, "used", nothing)
        detail = Dict{String,Any}("field" => ax, "reason" => reason, "used" => used)
        push!(fs, reason == "unknownUnit" ? qc_finding("warn", key; detail = detail) :
                  qc_finding("warn", key; detail = detail,
                             value = used isa Real ? round(used; sigdigits = 3) : string(used),
                             unit = ax == "t" ? "min/frame" : "µm"))
    end
    fs
end

"""
    write_defaulted_scale_qc!(img, fun_name, value_name, defaulted)

Bank `defaulted_scale_qc_findings` under `calibration.{fun_name}`. Writes only when there is a finding
or to CLEAR an earlier one (a re-run after the scale was set un-flags), never an empty placeholder.
"""
function write_defaulted_scale_qc!(img::CciaImage, fun_name::AbstractString,
                                   value_name::AbstractString, defaulted::AbstractDict)
    fun = "calibration." * string(fun_name)
    findings = defaulted_scale_qc_findings(defaulted)
    (isempty(findings) && !isfile(qc_path(img, fun, value_name))) && return nothing
    write_qc(img, fun, value_name, findings)
end

# ── Objective count metrics (QC banking) ─────────────────────────────────────────
# Tasks bank objective counts (cells measured, tracks + mean length) into the qc/ sidecar so future
# cohort stats can flag anomalies (a run that produced 10× fewer cells/tracks than usual). There is
# no cohort threshold yet, so a count is recorded as a METRIC (the doc's `metrics` field) — the
# bankable datum — with an advisory `finding` only for the unambiguous "produced nothing" case.

"""
    track_count_metrics(track_ids) -> (n_tracks, mean_length, n_tracked_cells)

From a per-cell `track_id` vector, count distinct tracks, mean cells-per-track, and total tracked
cells. Untracked cells (`missing`/`nothing`/`NaN`/`≤ 0`) are ignored — `is_track_id`, the "tracked"
convention used across gating/pop_df. Pure (no I/O) so it's unit-tested directly.
"""
function track_count_metrics(track_ids)
    counts = Dict{Int,Int}()
    for t in track_ids
        is_track_id(t) || continue
        ti = t isa Integer ? Int(t) : Int(round(t))
        ti > 0 || continue
        counts[ti] = get(counts, ti, 0) + 1
    end
    n_tracks = length(counts)
    n_cells  = sum(values(counts); init = 0)
    mean_len = n_tracks == 0 ? 0.0 : n_cells / n_tracks
    (n_tracks, mean_len, n_cells)
end

"""
    track_qc_counts(track_ids) -> Dict("nTracks", "meanTrackLength", "nTrackedCells")

`track_count_metrics` as the dict `tracking.bayesian_tracking` banks: its cohort `metrics` (the whole
table) and its `run` counts (one run's sources) share the shape.
"""
function track_qc_counts(track_ids)
    n, len, c = track_count_metrics(track_ids)
    Dict{String,Any}("nTracks" => n, "meanTrackLength" => round(len, digits = 2), "nTrackedCells" => c)
end

# One HMM state holding ≥ this fraction of an image's cells is flagged as dominant. (Clustering uses
# its own _CLUSTER_DOMINANT_FRAC — a single cluster is a weaker signal than a single behavioural
# state, so the thresholds differ.) See hmm_states_qc_findings.
const _DOMINANT_FRAC = 0.95

"""
    category_dist_metrics(vals) -> (; n, n_distinct, dominant_frac)

Distribution stats for one image's categorical/state column (PURE → unit-tested). Counts the valid
entries (skips `nothing`/`missing`/`NaN`), the number of distinct values, and the fraction in the
single most common value (dominance). Shared by HMM states (numeric state codes) + HMM transitions
(string labels) — an image whose cells collapse into one state/transition is a QC signal.
"""
function category_dist_metrics(vals)
    counts = Dict{Any,Int}(); n = 0
    for v in vals
        (v === nothing || ismissing(v)) && continue
        (v isa Real && isnan(v)) && continue
        counts[v] = get(counts, v, 0) + 1; n += 1
    end
    n == 0 && return (; n = 0, n_distinct = 0, dominant_frac = 0.0)
    (; n = n, n_distinct = length(counts), dominant_frac = maximum(values(counts)) / n)
end

"""
    hmm_states_qc_findings(m; fit = nothing) -> Vector

Advisory findings for one image's HMM state assignment, from `category_dist_metrics` `m` and the
set-wide `fit` (`hmm_fit_stats`, optional) (PURE → unit-tested). Most-severe first:
  • no cells decoded (`n == 0`) ⇒ warn (tracks too short / measurements incomplete).
  • all decoded cells in one state (`n_distinct ≤ 1`) ⇒ warn (image didn't switch states — check
    it's the same acquisition/measurements, or the model has too few states).
  • one state holds ≥ `_DOMINANT_FRAC` of cells ⇒ info (check it's really this uniform).
  • the shared fit used every Baum–Welch iteration without meeting its own stopping rule ⇒ warn,
    listed first: every state above comes from that unfinished fit.
"""
function hmm_states_qc_findings(m; fit = nothing)
    findings = Dict{String,Any}[]
    if m.n == 0
        push!(findings, qc_finding("warn", "hmm.no_states_decoded"))
    elseif m.n_distinct <= 1
        push!(findings, qc_finding("warn", "hmm.single_state"))
    elseif m.dominant_frac >= _DOMINANT_FRAC
        push!(findings, qc_finding("info", "hmm.dominant_state";
            pct = round(Int, 100 * m.dominant_frac),
            detail = Dict{String,Any}("dominantStateFrac" => round(m.dominant_frac; digits = 3))))
    end
    if fit !== nothing && !fit.converged
        pushfirst!(findings, qc_finding("warn", "hmm.not_converged"; iterations = fit.iterations))
    end
    findings
end

"""
    hmm_transitions_qc_findings(m) -> Vector

Advisory finding for one image's HMM transitions, from `category_dist_metrics` `m` (PURE). Only the
unambiguous "no transitions" case flags (warn) — transition dominance isn't clearly actionable.
"""
function hmm_transitions_qc_findings(m)
    m.n == 0 ? [qc_finding("warn", "hmm.no_transitions")] : Dict{String,Any}[]
end

"""
    track_measures_qc_findings(n_tracks, dims_param, resolved_dims, auto_dims, confidence, reason) -> Vector

Advisory findings for a track-measures run (PURE → unit-tested). Surfaces the motion-dimensionality
call the task already computes: when `dims_param == "auto"` and the detector's `confidence` is "low",
the z axis couldn't be classified as migration vs jitter — feeding an ambiguous z corrupts turning
angle + speed (see track_measures.jl `_detect_motion_dims`), so it's flagged for review. A confident
auto call (or a user-set dims) flags nothing. `reason` is carried into the finding detail.
"""
function track_measures_qc_findings(n_tracks::Integer, dims_param::AbstractString,
                                    resolved_dims::Integer, auto_dims::Integer,
                                    confidence::AbstractString, reason::AbstractString = "")
    (lowercase(strip(String(dims_param))) == "auto" && String(confidence) == "low") ?
        [qc_finding("warn", "tracking.motion_dims_uncertain"; dims = resolved_dims,
            detail = Dict{String,Any}("resolvedDims" => Int(resolved_dims),
                                      "autoDims" => Int(auto_dims), "reason" => String(reason)))] :
        Dict{String,Any}[]
end

# QC thresholds for a clustering run (clustPops/clustTracks). A single dominant cluster holding this
# fraction of an image's points is one large group, or hides a rare one (resolution too low / features don't
# separate). See cluster_qc_findings.
const _CLUSTER_DOMINANT_FRAC = 0.9

"""
    cluster_qc_findings(n_clusters_total, n_here, n_clusters_here, largest_frac; unit="cells")

Advisory findings for ONE image's slice of a set-wide clustering run (PURE → unit-tested). The run
clusters all images together, so `n_clusters_total` is the run's cluster count; `n_here` /
`n_clusters_here` / `largest_frac` describe how THIS image's points landed. Degenerate patterns,
most-severe first:
  • run collapsed to ≤ 1 cluster ⇒ warn (resolution too low / features don't separate).
  • this image's points all fell into one cluster while the run found several ⇒ warn (the image
    separated from the cohort — a batch/normalisation outlier).
  • one cluster holds ≥ `_CLUSTER_DOMINANT_FRAC` of this image's points ⇒ info (they may be that
    uniform, or a rare group is hidden in it: compare a run that gives more clusters).
`unit` is "cells" (clustPops) or "tracks" (clustTracks) for the message. Returns a findings vector.
"""
function cluster_qc_findings(n_clusters_total::Integer, n_here::Integer, n_clusters_here::Integer,
                             largest_frac::Real; unit::AbstractString = "cells")
    findings = Dict{String,Any}[]
    if n_clusters_total <= 1
        push!(findings, qc_finding("warn", "clustering.single_cluster"))
    elseif n_here > 0 && n_clusters_here <= 1
        push!(findings, qc_finding("warn", "clustering.image_one_cluster"; unit = unit))
    elseif n_here > 0 && largest_frac >= _CLUSTER_DOMINANT_FRAC
        push!(findings, qc_finding("info", "clustering.dominant_cluster";
            pct = round(Int, 100 * largest_frac), unit = unit,
            detail = Dict{String,Any}("largestClusterFrac" => round(largest_frac; digits = 3))))
    end
    findings
end

# The seed every clustering task (clustPops / clustTracks / clustRegions / motif discovery) hands its runner
# (Leiden / UMAP / k-means): fixed, named so the runner and the run log's `env.seed` agree.
const _CLUSTER_SEED = 0

"""
    _cluster_run_env(qc_out_path) -> Dict{String,Any}

The run log's `env` for a clustering task (cell, track or region): the `runEnv` the runner wrote into
its QC sidecar (`device` — the path that actually ran, since `find_populations(backend="auto")` falls
back from the GPU silently) plus the `seed` Julia handed it. A runner that reports no device (region
k-means) still records the seed.
"""
_cluster_run_env(qc_out_path::AbstractString) =
    merge(read_run_env(qc_out_path), Dict{String,Any}("seed" => _CLUSTER_SEED))

"""
    unclustered_images(imgs, segments, pops; unit = "cells", on_log) -> Dict{String,String}

The images of a pooled clustering run (clustPops / clustTracks / clustRegions) that contributed no segment — no
`unit` in `pops` there (e.g. never tracked) — each with the reason, as the task's `"skipped"` result
(`run_skipped`): the run log then counts them as skipped, not as clustered. Logs one `[WARN]` naming them.
"""
function unclustered_images(imgs::AbstractVector, segments::AbstractVector, pops::AbstractVector;
                            unit::AbstractString = "cells", on_log::Function = _ -> nothing)::Dict{String,String}
    covered = Set(string(s["uID"]) for s in segments)
    left = [img for img in imgs if !(img.uid in covered)]
    isempty(left) && return Dict{String,String}()
    why = "no $unit in $(join(pops, ", "))"
    on_log("[WARN] $(length(left)) of $(length(imgs)) image(s) skipped — $why: " *
           join((isempty(img.name) ? img.uid : img.name for img in left), ", "))
    Dict{String,String}(img.uid => why for img in left)
end

# `unclustered_images` for a set-scope task that works on the pooled cell frame itself (`pop_df_multi`, one
# `uID` per row) and builds no segments: HMM states, HMM transitions, motif discovery.
unpooled_images(imgs::AbstractVector, df, pops::AbstractVector; on_log::Function = _ -> nothing) =
    unclustered_images(imgs, [Dict("uID" => u) for u in unique(df.uID)], pops; unit = "cells", on_log)

# The images a pooled run worked on, for its record's `partOf`: those with a cell that has a number in all of
# `cols`. The pool stacks by union, so an image never measured is in `df` with every value missing. Such an
# image is not `skipped`: the run empties its columns, so an earlier run's values never stand beside the new ones.
function contributing_uids(uids::AbstractVector{String}, df, cols::AbstractVector;
                           on_log::Function = _ -> nothing)::Vector{String}
    usable = trues(length(df.uID))
    for c in cols; usable .&= (v -> v isa Number && isfinite(v)).(df[!, c]); end
    left = setdiff(unique(df.uID), df.uID[usable])
    isempty(left) || on_log("[WARN] $(length(left)) image(s) have no cell with a value for " *
                            "$(join(cols, ", ")), so they get empty results: $(join(left, ", "))")
    [uid for uid in uids if uid in df.uID && !(uid in left)]
end

# Bank a clustering run's QC from the per-segment JSON its Python runner wrote (see
# clustering_utils.split_back_and_write → qcOutPath). Shared by clustPops + clustTracks (both are
# set-scope, cluster all images at once, and write one QC doc per (image, segmentation) keyed by the
# segmentation value_name). `unit` = "cells" (clustPops) or "tracks" (clustTracks) — drives the
# banked count key (nCells/nTracks) and the finding wording. Best-effort; never fails the task.
# `image_findings` (uID → findings) appends per-IMAGE findings to every segment doc of that image — how
# clustRegions carries its input neighbour graph's QC (`_region_graph_findings`) into the run's own QC.
# `image_metrics` (uID → metrics) likewise adds per-IMAGE numbers to every segment doc's metrics — the
# region run's blend QC (`_region_blend_metrics`). Both default empty: clustPops/clustTracks pass neither.
function write_cluster_qc!(imgs::AbstractVector, fun_name::AbstractString, qc_out_path::AbstractString;
                           unit::AbstractString = "cells", suffix::AbstractString = "",
                           image_findings::AbstractDict = Dict{String,Any}(),
                           image_metrics::AbstractDict = Dict{String,Any}(),
                           on_log::Function = _ -> nothing)
    isfile(qc_out_path) || return
    img_by_uid = Dict(img.uid => img for img in imgs)
    count_key = unit == "tracks" ? "nTracks" : "nCells"
    try
        qc    = JSON3.read(read(qc_out_path, String))
        total = Int(get(qc, :nClusters, 0))
        segs  = get(qc, :perSegment, ())
        for seg in segs
            uid = string(get(seg, :uID, "")); vn = string(get(seg, :valueName, ""))
            img = get(img_by_uid, uid, nothing); img === nothing && continue
            n    = Int(get(seg, :n, 0))
            nc   = Int(get(seg, :nClusters, 0))
            frac = Float64(get(seg, :largestClusterFrac, 0.0))
            findings = cluster_qc_findings(total, n, nc, frac; unit = unit)
            append!(findings, get(image_findings, uid, Dict{String,Any}[]))
            # Bank per (LABEL SET × RUN): a clustering run is identified by its suffix (e.g. "movement"
            # /"test"), and the same label set (vn, e.g. "T"/"B") can be clustered by many runs. Keying
            # QC under the label set alone made a later run OVERWRITE an earlier one — the cohort could
            # then only ever judge the newest. Bank under the composite `{labelSet}.{suffix}` so every
            # run's QC is retained and cohort-checkable independently (the button's run selector picks
            # one). `runSuffix`/`labelSet` are stored explicitly so callers group by run without parsing
            # the composite key (a label set could itself contain a dot). See project_cluster_pop_scoping.
            qc_vn = isempty(suffix) ? vn : string(vn, ".", suffix)
            metrics = Dict{String,Any}(count_key => n, "nClusters" => nc,
                "largestClusterFrac" => round(frac; digits = 4), "nClustersTotal" => total)
            merge!(metrics, get(image_metrics, uid, Dict{String,Any}()))
            write_qc(img, fun_name, qc_vn, findings;
                     runSuffix = string(suffix), labelSet = vn, metrics = metrics)
        end
        on_log("[QC] $total cluster(s) over $(length(segs)) segment(s).")
    catch e
        on_log("[QC] could not compute cluster QC: $e")
    end
end

# Reusable spatial check — flag an output whose XY canvas grew abnormally vs its source. Shapes are in
# `dim_order` (e.g. "TCZYX"). Generic across any spatially-transforming task (drift/AF correction, …);
# returns a finding or `nothing`. Default threshold 25% (normal drift expands XY ≤~15%).
function qc_canvas_expansion(source_shape, output_shape, dim_order::AbstractString;
                             threshold_pct::Real = 25, code::AbstractString = "output.canvas_expansion")
    order = collect(dim_order)
    yi = findfirst(==('Y'), order); xi = findfirst(==('X'), order)
    (isnothing(yi) || isnothing(xi)) && return nothing
    pct(i) = source_shape[i] > 0 ? 100 * (output_shape[i] - source_shape[i]) / source_shape[i] : 0.0
    ye, xe = pct(yi), pct(xi); m = max(ye, xe)
    m > threshold_pct || return nothing
    # The `code` varies by caller (drift.canvas_expansion), so the catalog key is pinned.
    qc_finding("warn", code; key = "output.canvas_expansion", pct = round(Int, m),
        detail = Dict{String,Any}("yExpansionPct" => round(ye, digits = 1),
                                  "xExpansionPct" => round(xe, digits = 1)))
end
