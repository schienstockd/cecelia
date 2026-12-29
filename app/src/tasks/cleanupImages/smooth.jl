struct Smooth <: CciaTask end
register_builtin_task!("cleanupImages.smooth", Smooth(); spec = joinpath(@__DIR__, "smooth.json"))

task_output_effect(::Smooth) = "new-version"

# Typed shape of what `_run_task(::Smooth, …)` reads from `params`. One authoritative statement of
# the task's contract with its inbound bag, so a rename in the spec that isn't mirrored here becomes
# a type error at parse rather than a silent default at the read site. Defaults mirror the spec JSON
# and the fall-back rules in the block below (e.g. `temporalFrames = 1` when the T axis is guarded off).
Base.@kwdef struct SmoothParams
    valueName::String              = VERSIONED_DEFAULT_VAL
    channels::Any                  = nothing   # names or nothing; resolved via channel_indices
    spatialMethod::String          = "gaussian"
    spatialSigma::Float64          = 1.0
    bilateralColor::Float64        = 10.0
    bilateralReach::Float64        = 3.0
    bilateralPolish::Float64       = 0.6
    temporalFrames::Int            = 1
    temporalStat::String           = "median"
    farnebackMaxShiftPx::Float64   = 8.0
    restoreDynamicRange::Bool      = true
    version::Union{String,Nothing} = nothing   # P3 chain-pinning (docs/todo/VN_VERSIONING_PLAN.md)
end

function parse_smooth_params(d::AbstractDict)::SmoothParams
    SmoothParams(;
        valueName            = string(get(d, "valueName", VERSIONED_DEFAULT_VAL)),
        channels             = get(d, "channels", nothing),
        spatialMethod        = string(get(d, "spatialMethod", "gaussian")),
        spatialSigma         = Float64(get(d, "spatialSigma", 1.0)),
        bilateralColor       = Float64(get(d, "bilateralColor", 10.0)),
        bilateralReach       = Float64(get(d, "bilateralReach", 3.0)),
        bilateralPolish      = Float64(get(d, "bilateralPolish", 0.6)),
        temporalFrames       = Int(get(d, "temporalFrames", 1)),
        temporalStat         = string(get(d, "temporalStat", "median")),
        farnebackMaxShiftPx  = Float64(get(d, "farnebackMaxShiftPx", 8.0)),
        restoreDynamicRange  = Bool(get(d, "restoreDynamicRange", true)),
        version = parse_version_pin(d))
end

# The compute half of the Python contract — what `smooth_utils` needs — shared by the run and the
# preview so the two cannot drift: the run adds only its paths. `restoreDynamicRange` is the spec's
# name for what the runner calls `restoreGain`.
_smooth_compute_params(p::SmoothParams, channel_idx::Vector{Int}) =
    (; channels = channel_idx, spatialMethod = p.spatialMethod, spatialSigma = p.spatialSigma,
       bilateralColor = p.bilateralColor, bilateralReach = p.bilateralReach,
       bilateralPolish = p.bilateralPolish, temporalFrames = p.temporalFrames,
       temporalStat = p.temporalStat, farnebackMaxShiftPx = p.farnebackMaxShiftPx,
       restoreGain = p.restoreDynamicRange)

# Smoothing is previewable (CLEANUP_FACTS_PLAN D2): the worker's `_preview_smooth` runs the run's
# `smooth_utils` compute over the visible tile at the current timepoint. The preview sends the
# FRONTEND's params — channel NAMES, the spec's param names — so this is the same translation the run
# does, through the same helper.
task_previewable(::Smooth) = true

function preview_params(::Smooth, params::AbstractDict, img::CciaImage)::Dict{String,Any}
    p = parse_smooth_params(params)
    idx = channel_indices(p.channels, ccid_channel_names(read_ccid_raw(state_file(img)));
                          what = "channels")
    Dict{String,Any}(String(k) => v for (k, v) in pairs(_smooth_compute_params(p, idx)))
end

# QC from the persisted smoothing stats. The failure modes here are quiet ones — the task always
# "succeeds", it just may not have helped:
#  • not run on aligned data — the temporal statistic compares the same pixel across frames, so on an
#    un-drift-corrected movie it medians across different tissue. Detectable only by provenance, so
#    it is checked in the task body, not here.
#  • gain clipping — restoring dynamic range pushed voxels past the dtype maximum, i.e. the bright
#    end is now flat and any ratio computed there is wrong.
#  • no effect — the zero fraction barely moved, which means either
#    few zeros to begin with (not photon-limited; the filter still blurred it, which this does not measure)
#    or an input so sparse that the smoothed values round back to zero.
function _smooth_qc_findings(meta)
    findings = Dict{String,Any}[]

    clipped = get(meta, "clippedVoxels", 0)
    if clipped isa Number && clipped > 0
        push!(findings, qc_finding("warn", "smooth.gain_clipped";
            value = Int(clipped),
            detail = Dict{String,Any}("clippedVoxels" => Int(clipped),
                                      "gain" => get(meta, "gain", 1.0))))
    end

    zin  = get(meta, "zeroFracIn", Dict())
    zout = get(meta, "zeroFracOut", Dict())
    if !isempty(zin)
        drops = [Float64(get(zin, k, 0.0)) - Float64(get(zout, k, 0.0)) for k in keys(zin)]
        # Photon-limited input starts at 85-95% zeros and lands near 5%, so a drop under 5 points
        # means few zeros were filled: there were few, or the result rounded back to zero.
        if maximum(drops) < 0.05
            push!(findings, qc_finding("info", "smooth.no_effect";
                detail = Dict{String,Any}("zeroFracIn" => zin, "zeroFracOut" => zout)))
        end
    end
    findings
end

# The objective numbers this task produces, reduced to scalars for `write_qc`'s `metrics`. The
# per-channel dicts stay in the `smoothing` block; the WORST channel is the summary — a step that
# filled one channel and left another sparse is the case worth seeing.
#
# Deliberately NOT in COHORT_METRICS. `zeroFracIn` looks like an acquisition property (how
# photon-limited the movie was), which is what makes AF's `saturatedFrac` cohort-comparable — but
# this task's input is the DRIFT-CORRECTED store, and drift correction pads the canvas with zeros by
# however far the movie moved. So a bigger `zeroFracIn` here can just mean more drift, and the cohort
# outlier detector would be ranking images by shake. `gain` inherits the same confound (it is
# estimated from percentiles of that padded volume) and additionally depends on sigma/frames, so it
# is only comparable at fixed params. Neither number is trustworthy across a set; per-image is honest.
function _smooth_metrics(meta)
    zin  = get(meta, "zeroFracIn", Dict())
    zout = get(meta, "zeroFracOut", Dict())
    m = Dict{String,Any}(
        "gain"          => Float64(get(meta, "gain", 1.0)),
        "clippedVoxels" => Int(get(meta, "clippedVoxels", 0)))
    isempty(zin)  || (m["zeroFracInMax"]  = maximum(Float64(v) for v in values(zin)))
    isempty(zout) || (m["zeroFracOutMax"] = maximum(Float64(v) for v in values(zout)))
    m
end

function _run_task(task::Smooth, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)
    p          = parse_smooth_params(params)
    ccid       = state_file(img)
    raw        = read_ccid_raw(ccid)

    filename = versioned_get_field_at(raw, "filepath", p.valueName; version = p.version)
    if isnothing(filename)
        on_log("[ERROR] No filepath for valueName='$(p.valueName)'")
        return nothing
    end

    im_path        = joinpath(img_zero_dir(img), string(filename))
    out_value_name = _spec_output_value_name(task, "smoothed")
    out_filename   = "ccidSmoothed.ome.zarr"
    im_output_path, store_rel, as_new_version =
        plan_versioned_target(img, out_value_name, out_filename)
    as_new_version && mkpath(dirname(im_output_path))

    if !ispath(im_path)
        on_log("[ERROR] Input image not found: $im_path")
        return nothing
    end

    # The temporal statistic compares the SAME pixel across t-1, t, t+1. Before drift correction that
    # pixel is not the same tissue, so the median runs across different structures and smears them.
    # We cannot verify alignment from the pixels, but the value name says which version this is —
    # so say something rather than silently produce a smeared store. Skipped when the image carries
    # no T axis — the temporal statistic is guarded off by the spec, so drift correction is not a
    # prerequisite this run cares about.
    has_t = :T in img_axes(img)
    if has_t && !occursin("rift", p.valueName) && !occursin("rift", string(filename))
        on_log("[WARN] '$(p.valueName)' does not look drift-corrected. The temporal statistic compares the " *
               "same pixel across frames, so run drift correction first or the statistic mixes tissue.")
    end

    # `ccid_channel_names(raw)` — the DEFAULT version, where channel names are stored; a derived
    # version ("driftCorrected") has none of its own. Same lookup as `channel_names`, which feeds the
    # picker. Same call as drift_correct.jl.
    ch_names = ccid_channel_names(raw)
    channel_idx = channel_indices(p.channels, ch_names; what = "channels")
    if isempty(channel_idx)
        on_log("[INFO] No channels selected — smoothing all of them. Leave structural channels " *
               "(SHG/THG) out if they are not cells.")
    end

    # Spatial sigma 0 with a temporal window is the one combination measured to be WORSE than doing
    # nothing: at single-digit photon counts a median over 3 mostly-zero samples is zero (8.5% of the
    # reference channel's signal kept, against 15.4% for no smoothing at all). Guard it explicitly —
    # the ordering invariant lives in coastal.smooth, but this is where the GUI can produce it.
    # Only relevant to the gaussian arm; bilateral_vst has its own "reach" knob.
    if p.spatialMethod == "gaussian" && p.spatialSigma <= 0 && p.temporalFrames > 2
        on_log("[WARN] Spatial sigma 0 with a temporal window keeps LESS signal than no smoothing " *
               "on photon-limited data. Use sigma >= 1 unless you know the input is dense.")
    end

    on_log("[INFO] Input:    $im_path")
    on_log("[INFO] Output:   $im_output_path")
    on_log("[INFO] Channels: $(isempty(channel_idx) ? "all" : channel_idx)")
    if p.spatialMethod == "bilateral_vst"
        on_log("[INFO] spatial=bilateral_vst color=$(p.bilateralColor) reach=$(p.bilateralReach) " *
               "polish=$(p.bilateralPolish) frames=$(p.temporalFrames) stat=$(p.temporalStat)")
    else
        on_log("[INFO] spatial=gaussian sigma=$(p.spatialSigma) " *
               "frames=$(p.temporalFrames) stat=$(p.temporalStat)")
    end

    qc_out_path = joinpath(task_run_dir(img._dir), "smooth_stats.json")

    ok = run_py("tasks/cleanupImages/smooth_run.py",
        (; imPath = im_path, imOutputPath = im_output_path, qcOutPath = qc_out_path,
           sourceGainUnrecorded = smooth_gain_unrecorded(img, p.valueName, im_path),
           _smooth_compute_params(p, channel_idx)...),
        task_run_dir(img._dir);
        on_log = on_log, on_progress = on_progress, on_process = on_process)
    ok || return nothing

    on_log("[INFO] Smoothing complete.")

    if isfile(qc_out_path)
        try
            qmeta = JSON3.read(read(qc_out_path, String))
            findings = _smooth_qc_findings(qmeta)
            write_qc(img, "cleanupImages.smooth", out_value_name, findings;
                     metrics = _smooth_metrics(qmeta),
                     source = Dict{String,Any}("shape" => collect(Int, qmeta["shape"])),
                     output = Dict{String,Any}("shape" => collect(Int, qmeta["shape"])),
                     smoothing = Dict{String,Any}(
                         "gain"           => get(qmeta, "gain", 1.0),
                         "channels"       => get(qmeta, "channels", Int[]),
                         "spatialMethod"  => get(qmeta, "spatialMethod", p.spatialMethod),
                         "spatialSigma"   => get(qmeta, "spatialSigma", p.spatialSigma),
                         "bilateralColor"  => get(qmeta, "bilateralColor", p.bilateralColor),
                         "bilateralReach"  => get(qmeta, "bilateralReach", p.bilateralReach),
                         "bilateralPolish" => get(qmeta, "bilateralPolish", p.bilateralPolish),
                         "temporalFrames"  => get(qmeta, "temporalFrames", p.temporalFrames),
                         "temporalStat"   => get(qmeta, "temporalStat", p.temporalStat),
                         "zeroFracIn"     => get(qmeta, "zeroFracIn", Dict()),
                         "zeroFracOut"    => get(qmeta, "zeroFracOut", Dict())))
            isempty(findings) || on_log("[QC] $(length(findings)) finding(s) — see the image's QC badge.")
        catch e
            on_log("[QC] could not compute smoothing QC: $e")
        end
    end

    commit_state!(img) do raw
        versioned_filepath_write!(raw, out_value_name, store_rel; as_new_version = as_new_version, from = string(filename))
    end

    Dict{String,Any}("valueName" => out_value_name, "filename" => store_rel)
end
