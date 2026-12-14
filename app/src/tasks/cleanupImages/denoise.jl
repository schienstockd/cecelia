struct Denoise <: CciaTask end
register_builtin_task!("cleanupImages.denoise", Denoise(); spec = joinpath(@__DIR__, "denoise.json"))

task_output_effect(::Denoise) = "new-version"

# Findings recorded by the Python runner in `denoise_stats.json`. The runner writes at least:
#   channelsRun     - the channels the model actually ran on (post gate)
#   channelsSkipped - channels the saturation gate refused
#   inputFrames     - the mirror-pad width baked into the model (`SUPPORT.in_channels`)
#   perChannelMinMax - {chan: {inMin, inMax, outMin, outMax}} for a sanity check
#   mode            - "pooled" | "perChannel", so the collapse check only fires on pooled runs
# `skipped` is a warn: the user asked for denoise on a channel that will not benefit AND was
# refused, so the output store is intentionally NOT what they asked for.
#
# `denoise.channel_collapsed` fires when ONE channel's `outMax/inMax` ratio is < 0.5× the median
# of the others in the same pooled run — the collapse signature seen on `x4E5HU`'s CD169-Kat
# (2026-09-07). Only for pooled: a perChannel bundle trains each channel independently, so a
# within-run cohort comparison is meaningless. See SUPPORT_PERCHANNEL_PLAN.md → D4(b).
const _COLLAPSE_RATIO_FACTOR = 0.5

# Typed shape of what `_run_task(::Denoise, …)` reads from `params`.
Base.@kwdef struct DenoiseParams
    valueName::String = VERSIONED_DEFAULT_VAL
    model::String     = ""       # stem or filename; resolved via denoise_model_resolve
    channels::Any     = nothing  # channel name(s); resolved via channel_indices
    batchSize::Int    = 2
    version::Union{String,Nothing} = nothing   # P3 chain-pinning (docs/todo/VN_VERSIONING_PLAN.md)
end

function parse_denoise_params(d::AbstractDict)::DenoiseParams
    DenoiseParams(;
        valueName = string(get(d, "valueName", VERSIONED_DEFAULT_VAL)),
        model     = string(get(d, "model", "")),
        channels  = get(d, "channels", nothing),
        batchSize = Int(get(d, "batchSize", 2)),
        version = parse_version_pin(d))
end

# `export_channels`: the image's `export_ceiling_channels` — when every skipped channel is at an 8-bit
# export's ceiling, the text points at the original file instead of the gain.
function _denoise_qc_findings(meta; export_channels::Vector{Int} = Int[])
    findings = Dict{String,Any}[]
    skipped = collect(Int, get(meta, "channelsSkipped", Int[]))
    if !isempty(skipped)
        from_export = all(in(export_channels), skipped)
        push!(findings, qc_finding("warn", "denoise.channel_saturated";
            key = from_export ? "denoise.channel_saturated_export" : "denoise.channel_saturated",
            value = length(skipped),
            detail = Dict{String,Any}("channels" => skipped,
                                      "reason" => "at sensor ceiling — denoise on saturated data is a no-op")))
    end

    if string(get(meta, "mode", "pooled")) == "pooled"
        pcmm = get(meta, "perChannelMinMax", nothing)
        pcmm isa AbstractDict || return findings
        ratios = Tuple{String,Float64}[]
        for (k, v) in pcmm
            v isa AbstractDict || continue
            in_max  = Float64(get(v, :inMax,  get(v, "inMax",  NaN)))
            out_max = Float64(get(v, :outMax, get(v, "outMax", NaN)))
            (isfinite(in_max) && in_max > 0 && isfinite(out_max)) || continue
            push!(ratios, (string(k), out_max / in_max))
        end
        if length(ratios) >= 2
            sort!(ratios; by = last)
            worst_ch, worst_ratio = ratios[1]
            others = [r for (_, r) in ratios[2:end]]
            med_others = length(others) >= 2 ? sort(others)[cld(length(others), 2)] : first(others)
            if worst_ratio < _COLLAPSE_RATIO_FACTOR * med_others && med_others > 0
                factor = round(med_others / max(worst_ratio, 1e-9), digits = 1)
                push!(findings, qc_finding("warn", "denoise.channel_collapsed";
                    channel = worst_ch,
                    value   = factor,
                    detail  = Dict{String,Any}("channel"       => worst_ch,
                                               "collapseRatio" => worst_ratio,
                                               "cohortMedian"  => med_others)))
            end
        end
    end
    findings
end

# The saturation gate (DENOISE_INTEGRATION_PLAN.md D6). Reads `meta.saturation.channels` — the
# same block `saturation_qc_findings` reads. Returns the user-selected channels clipped at the level
# import raises as `warn` (`channel_clipped_heavily`); a trace pile-up, `info` at import, is denoised
# like any other channel. The handler logs and the runner refuses in one direction.
_denoise_saturated_channels(meta::AbstractDict, wanted::Vector{Int})::Vector{Int} =
    channel_signal_flags(meta, wanted).saturated

function _run_task(task::Denoise, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)
    p          = parse_denoise_params(params)
    ccid       = state_file(img)
    raw        = read_ccid_raw(ccid)

    filename = versioned_get_field_at(raw, "filepath", p.valueName; version = p.version)
    if isnothing(filename)
        on_log("[ERROR] No filepath for valueName='$(p.valueName)'")
        return nothing
    end

    im_path        = joinpath(img_zero_dir(img), string(filename))
    out_value_name = _spec_output_value_name(task, "denoised")
    out_filename   = "ccidDenoised.ome.zarr"
    im_output_path, store_rel, as_new_version =
        plan_versioned_target(img, out_value_name, out_filename)
    as_new_version && mkpath(dirname(im_output_path))

    if !ispath(im_path)
        on_log("[ERROR] Input image not found: $im_path")
        return nothing
    end

    # Model is a stem-or-filename; the manifest resolves the architecture. A missing model here is a
    # user-visible error — the runner can't infer the network shape without one. The resolver picks
    # between pooled (single `.pt`) and perChannel (bundle folder); either lands the runner with the
    # weights + arch it needs. See SUPPORT_PERCHANNEL_PLAN.md → D3.
    if isempty(strip(p.model))
        on_log("[ERROR] No denoise model selected. Train one on the Model Training page, then pick it here.")
        return nothing
    end
    resolved = denoise_model_resolve(p.model)
    if isnothing(resolved)
        on_log("[ERROR] Model '$(p.model)' not found in $(denoise_models_dir())")
        return nothing
    end
    if resolved.kind === :pooled && isempty(resolved.manifest)
        on_log("[ERROR] Model '$(p.model)' has no manifest sidecar. " *
               "SUPPORT does not encode its architecture in the checkpoint; without the manifest " *
               "the runner cannot rebuild the network. Retrain via the Model Training page.")
        return nothing
    end
    ch_names = ccid_channel_names(raw)
    channel_idx = channel_indices(p.channels, ch_names; what = "channels")
    if isempty(channel_idx)
        on_log("[ERROR] Pick at least one channel to denoise — SUPPORT is per-channel.")
        return nothing
    end

    # Saturation gate (D6). Reads the `meta.saturation` block written at import time. If ALL
    # requested channels are saturated, refuse the run entirely (there is nothing left to denoise);
    # otherwise drop the saturated ones and continue with the rest, and let the QC finding say so.
    # An image imported before that block existed gets it now (the import's probe, once).
    # (its own progress follows; the process handle so cancel reaches the probe)
    ensure_saturation_meta!(img; on_log = on_log, on_process = on_process) && (raw = read_ccid_raw(ccid))
    meta = Dict{String,Any}(String(k) => v for (k, v) in get(raw, "meta", Dict{String,Any}()))
    saturated = _denoise_saturated_channels(meta, channel_idx)
    if !isempty(saturated)
        if length(saturated) == length(channel_idx)
            action = all(in(export_ceiling_channels(meta)), saturated) ?
                "Uncheck those channels; this 8-bit file looks like a rescaled export, so judge detector " *
                "clipping on the original acquisition file." :
                "Uncheck those channels or re-acquire at lower gain."
            on_log("[ERROR] Every selected channel ($(channel_idx)) is at the sensor ceiling — " *
                   "SUPPORT/DeepCAD-RT-family denoisers assume shot noise and do nothing on saturated data. " *
                   action)
            return nothing
        else
            keep = [c for c in channel_idx if !(c in saturated)]
            on_log("[WARN] Dropping saturated channels $(saturated); denoising $(keep). " *
                   "(Saturated data is a no-op for shot-noise denoisers.)")
            channel_idx = keep
        end
    end

    on_log("[INFO] Input:    $im_path")
    on_log("[INFO] Output:   $im_output_path")
    on_log("[INFO] Model:    $(resolved.rootPath) ($(resolved.kind))")
    on_log("[INFO] Channels: $(channel_idx)")
    on_log("[INFO] Skipped (saturated): $(saturated)")

    qc_out_path = joinpath(task_run_dir(img._dir), "denoise_stats.json")

    # PerChannel dispatch: for each requested channel index, look up the sub-model by CHANNEL NAME
    # in the bundle. A channel the user asks for that the bundle does not cover is a hard error —
    # silently substituting a pooled or nearby model would defeat the point of the bundle.
    per_channel_models = Dict{String,Any}()
    if resolved.kind === :perChannel
        for c in channel_idx
            nm = String(ch_names[c + 1])
            if !haskey(resolved.perChannel, nm)
                covered = sort!(collect(keys(resolved.perChannel)))
                on_log("[ERROR] Model '$(model_field)' does not cover channel '$(nm)'. " *
                       "The bundle contains: $(join(covered, ", ")). " *
                       "Retrain the bundle including '$(nm)', or pick a different model.")
                return nothing
            end
            e = resolved.perChannel[nm]
            # Field key spelled `subManifest` (not `manifest`) so the api/test lint scanning for
            # sysimage-stamp field literals doesn't trip on this unrelated dictionary key.
            per_channel_models[string(c)] = Dict{String,Any}(
                "ptPath"      => e.ptPath,
                "subManifest" => e.manifest,
                "name"        => nm)
        end
    end

    # The temporal window, read once here for the picked channels and handed to the runner, so the
    # model advisory, this refusal and the runner use one number (denoise_advisory.jl).
    window = denoise_input_frames(resolved, [String(ch_names[c + 1]) for c in channel_idx])
    size_t = something(meta_int(img.meta, "SizeT"), 0)
    if denoise_short_movie(window, size_t)
        on_log("[ERROR] Movie has $size_t timepoints but the model needs at least $window. " *
               "Pick a longer movie or a model trained with a smaller window.")
        return nothing
    end

    ok = run_py("tasks/cleanupImages/denoise_run.py",
        (; imPath        = im_path,
           imOutputPath  = im_output_path,
           modelPath     = resolved.kind === :pooled ? resolved.rootPath : "",
           manifest      = resolved.kind === :pooled ? resolved.manifest : Dict{String,Any}(),
           mode          = string(resolved.kind),
           perChannelModels = per_channel_models,
           channels      = channel_idx,
           channelsSkipped = saturated,
           inputFrames   = window,
           batchSize     = p.batchSize,
           qcOutPath     = qc_out_path),
        task_run_dir(img._dir);
        on_log = on_log, on_progress = on_progress, on_process = on_process)
    ok || return nothing

    on_log("[INFO] Denoise complete.")

    if isfile(qc_out_path)
        try
            qmeta = JSON3.read(read(qc_out_path, String))
            findings = _denoise_qc_findings(qmeta; export_channels = export_ceiling_channels(meta))
            write_qc(img, "cleanupImages.denoise", out_value_name, findings;
                     metrics = Dict{String,Any}(
                         "channelsRun"     => length(get(qmeta, "channelsRun", Int[])),
                         "channelsSkipped" => length(get(qmeta, "channelsSkipped", Int[])),
                         "inputFrames"     => get(qmeta, "inputFrames", 0)),
                     source = Dict{String,Any}("shape" => collect(Int, qmeta["shape"])),
                     output = Dict{String,Any}("shape" => collect(Int, qmeta["shape"])),
                     denoise = Dict{String,Any}(
                         "model"           => basename(resolved.rootPath),
                         "mode"            => string(resolved.kind),
                         "channelsRun"     => get(qmeta, "channelsRun", Int[]),
                         "channelsSkipped" => get(qmeta, "channelsSkipped", Int[]),
                         "inputFrames"     => get(qmeta, "inputFrames", 0),
                         "perChannelMinMax" => get(qmeta, "perChannelMinMax", Dict())))
            isempty(findings) || on_log("[QC] $(length(findings)) finding(s) — see the image's QC badge.")
        catch e
            on_log("[QC] could not compute denoise QC: $e")
        end
    end

    commit_state!(img) do raw
        versioned_filepath_write!(raw, out_value_name, store_rel; as_new_version = as_new_version, from = string(filename))
    end

    Dict{String,Any}("valueName" => out_value_name, "filename" => store_rel)
end
