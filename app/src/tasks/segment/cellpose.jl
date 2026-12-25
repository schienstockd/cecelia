struct CellposeSegment <: CciaTask end
register_builtin_task!("segment.cellpose", CellposeSegment(); spec = joinpath(@__DIR__, "cellpose.json"))

# Typed shape of what `_run_task(::CellposeSegment, …)` reads from `params`. `models` stays a
# bag here (parsed separately by `cellpose_models_for_python`, which needs the image's channel
# names to resolve NAMES → 0-based indices for Python).
Base.@kwdef struct CellposeSegmentParams
    valueName::String            = VERSIONED_DEFAULT_VAL
    outputValueName::String      = VERSIONED_DEFAULT_VAL
    blockSize::String            = "auto"   # px or "auto" — resolved by the Python runner
    overlap::String              = "auto"   # px or "auto" (1.5 cell sizes)
    labelOverlap::Float64        = 0.25
    matchThreshold::Float64      = 0.5
    removeUnmatched::Bool        = false
    minCellSize::Float64         = 0.0
    cellSizeMax::Float64         = 0.0
    labelSmoothing::Float64      = 0.0
    labelExpansion::Float64      = 0.0
    labelErosion::Float64        = 0.0
    haloSize::Float64            = 0.0
    haloWholeCell::Bool          = false
    clearTouchingBorder::Bool    = false
    clearDepth::Bool             = false
    normaliseToWhole::Bool       = true
    overwrite::Bool              = false
    version::Union{String,Nothing} = nothing   # P3 chain-pinning (docs/todo/VN_VERSIONING_PLAN.md)
end

function parse_cellpose_segment_params(d::AbstractDict)::CellposeSegmentParams
    CellposeSegmentParams(;
        valueName           = string(get(d, "valueName", VERSIONED_DEFAULT_VAL)),
        outputValueName     = string(get(d, "outputValueName", VERSIONED_DEFAULT_VAL)),
        blockSize           = tiling_param(get(d, "blockSize", "auto")),
        overlap             = tiling_param(get(d, "overlap", "auto")),
        labelOverlap        = Float64(get(d, "labelOverlap", 0.25)),
        matchThreshold      = Float64(get(d, "matchThreshold", 0.5)),
        removeUnmatched     = Bool(get(d, "removeUnmatched", false)),
        minCellSize         = Float64(get(d, "minCellSize", 0.0)),
        cellSizeMax         = Float64(get(d, "cellSizeMax", 0.0)),
        labelSmoothing      = Float64(get(d, "labelSmoothing", 0.0)),
        labelExpansion      = Float64(get(d, "labelExpansion", 0.0)),
        labelErosion        = Float64(get(d, "labelErosion", 0.0)),
        haloSize            = Float64(get(d, "haloSize", 0.0)),
        haloWholeCell       = Bool(get(d, "haloWholeCell", false)),
        clearTouchingBorder = Bool(get(d, "clearTouchingBorder", false)),
        clearDepth          = Bool(get(d, "clearDepth", false)),
        normaliseToWhole    = Bool(get(d, "normaliseToWhole", true)),
        overwrite           = Bool(get(d, "overwrite", false)),
        version = parse_version_pin(d))
end

# Cellpose model options are enumerated at runtime — the built-ins plus any file dropped
# into `<install>/models/cellposeModels/` (bundled, populated by install.sh / `pixi run
# models-fetch`) or `<config_dir>/models/cellposeModels/` (user drop-in slot, mirrors the
# custom-modules convention). A newly-added checkpoint appears in the picker AND passes
# `validate_params` without a server restart. See docs/SEGMENTATION.md → *Custom cellpose
# checkpoints*, and `list_cellpose_models` in `app/src/config.jl`.


# Cellpose streams into label stores created at full shape up front (SegmentationUtils), so a run can
# be watched in napari before it finishes. One line, because nothing about that is cellpose-specific —
# see `segment_live_outputs` in segmentation.jl and `live_outputs` in task.jl.
live_outputs(::CellposeSegment, params::AbstractDict) = segment_live_outputs(params)

# The task preview runs this task's own compute over the visible region — the worker calls
# `CellposeUtils.predict_slice`, the same method the full run uses. See `task_previewable` in task.jl.
task_previewable(::CellposeSegment) = true

# Cellpose's built-in model names live in `config.jl` (`BUILTIN_CELLPOSE_MODELS`, one copy —
# `list_cellpose_models` builds the picker from the same tuple). Anything outside that set is treated
# as a *custom* checkpoint name and resolved via `cellpose_model_path` into a file path the Python
# runner loads with `CellposeModel(pretrained_model=<path>)` — see `cellpose_utils.py::_get_model`
# (its `os.path.isfile` branch is the pickup point). See docs/SEGMENTATION.md → *Custom cellpose
# checkpoints*.
_builtin_cellpose_names() = (first(m) for m in BUILTIN_CELLPOSE_MODELS)

"""
    cellpose_models_for_python(params, raw; on_log) -> Dict

The `models` bag as the PYTHON side needs it: channel names resolved to 0-based indices, and a custom
model name resolved to its checkpoint path. Raises `ErrorException` with a user-facing message when a
custom checkpoint is missing — cellpose would otherwise fail deep inside the runner with a far less
useful one.

**Shared by the run and the task preview, and it has to be.** The frontend sends channel NAMES
(`"CH3"`) and a bare model name; Python expects indices and a path. This translation used to live inline
in `_run_task`, so the preview — which sends the frontend's params straight to the worker — hit
`ValueError: invalid literal for int() with base 10: 'CH3'`, and a custom model would have failed the
same way one step later. "The preview calls the same `predict_slice`" is only true of the compute; the
params reaching it are the task's to prepare, so preparing them is a task-level hook
(`preview_params`), not something the worker or the API can reasonably guess at.

`raw` is the image's ccid dict. Channel names come from the **default** version deliberately: a
corrected variant inherits them by versioned fallback and may carry no list of its own.
"""
function cellpose_models_for_python(params::AbstractDict, raw::AbstractDict;
                                    on_log::Function = _ -> nothing)::Dict{String,Any}
    ch_names = ccid_channel_names(raw)

    models_json = get(params, "models", nothing)
    out = Dict{String,Any}()
    isnothing(models_json) && return out

    for (k, v) in models_json
        m = Dict{String,Any}(String(ck) => cv for (ck, cv) in v)
        for field in ("cellChannels", "nucChannels")
            # one resolver (model/image.jl): already-resolved indices pass through, so a REPL/test
            # caller or a re-translated chain dict is idempotent; an unmatched name raises
            m[field] = channel_indices(get(m, field, []), ch_names; what = field)
        end
        model_name = String(get(m, "model", ""))
        # A Cellpose 3 model name is REJECTED, never passed through: cellpose 4 answers an unknown
        # `pretrained_model` with a log warning and `cpsam_v2`, so letting one through would silently
        # return a different segmentation. See RETIRED_CELLPOSE_MODELS in config.jl.
        if model_name in RETIRED_CELLPOSE_MODELS
            error("Cellpose model '$model_name' no longer exists: cellpose 4 replaced the " *
                  "cyto/nuclei zoo with one model. Select '$(first(first(BUILTIN_CELLPOSE_MODELS)))' " *
                  "and re-check the cell diameter. Results will not match the old run.")
        end
        if !isempty(model_name) && !(model_name in _builtin_cellpose_names()) && !isfile(model_name)
            path = cellpose_model_path(model_name)
            isnothing(path) && error(
                "Custom cellpose model '$model_name' not found at " *
                "$(joinpath(cellpose_models_dir(), model_name)). Place the checkpoint there or " *
                "select a built-in model. Note it must be a cellpose 4 checkpoint — a v3 file is " *
                "rejected on load.")
            on_log("[INFO] Custom model: $model_name → $path")
            m["model"] = path
        end
        out[String(k)] = m
    end
    out
end

"""
    cellpose_py_env(models) -> Union{Symbol,Nothing}

The pixi env a `models` bag has to run in: `:cellpose_v3` when its models are cellpose 3 built-ins,
`:cellpose_dino` when any is a DINO model, `nothing` (the default env, cellpose 4) otherwise. The dino
env is the default one plus `dinov3`, so it also runs the other cellpose 4 models of the bag. Raises
when the bag mixes cellpose 3 with anything else — one Python process imports one cellpose.

**Shared by the run and the preview, and it has to be:** a v3 name must never reach cellpose 4, which
answers an unknown name with a log line and `cpsam_v2`. Works on the frontend's bag or the translated
one — a custom name resolved to a path is v4 either way.
"""
function cellpose_py_env(models)::Union{Symbol,Nothing}
    models isa AbstractDict || return nothing
    backends = unique(cellpose_model_backend(String(get(m, "model", ""))) for (_, m) in models)
    :v3 in backends && length(backends) > 1 &&
        error("Cannot mix cellpose v3 and v4 models in one segmentation: $(join(backends, ", ")).")
    _CELLPOSE_ENVS[:v3 in backends ? :v3 : :dino in backends ? :dino : :v4]
end

# Which env the preview worker must run in for this task's params — see `preview_py_env` (spec.jl).
# Once the dino env is installed it previews every cellpose 4 model: the package versions are the
# default env's (one `solve-group` in pixi.toml), so the result is the run's, and comparing `cpsam_v2`
# with a DINO model then never restarts the worker, which would lose the reference it matches against.
function preview_py_env(::CellposeSegment, params::AbstractDict)
    env = cellpose_py_env(get(params, "models", nothing))
    env === nothing && _cellpose_env_installed(:dino) ? :cellpose_dino : env
end

# The preview sends the FRONTEND's params, so they need the same preparation the run does before
# Python sees them (see `cellpose_models_for_python`). Without this the worker gets channel names where
# it expects indices.
function preview_params(::CellposeSegment, params::AbstractDict, img::CciaImage)::Dict{String,Any}
    out = Dict{String,Any}(String(k) => v for (k, v) in params)
    out["models"] = cellpose_models_for_python(params, read_ccid_raw(state_file(img)))
    out
end

function _run_task(task::CellposeSegment, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)

    p    = parse_cellpose_segment_params(params)
    ccid = state_file(img)
    raw  = read_ccid_raw(ccid)
    assert_unversioned_field(raw, "labels", p.outputValueName)   # before the runner overwrites it
    assert_labels_free(img, p.outputValueName; overwrite = p.overwrite, raw = raw, on_log = on_log) ||
        return nothing

    # Resolve input image path
    filename = versioned_get_field_at(raw, "filepath", p.valueName; version = p.version)
    if isnothing(filename)
        on_log("[ERROR] No filepath for valueName='$(p.valueName)'")
        return nothing
    end

    im_path  = joinpath(img_zero_dir(img), string(filename))
    task_dir = img._dir

    if !ispath(im_path)
        on_log("[ERROR] Input image not found: $im_path")
        return nothing
    end

    models_converted = try
        cellpose_models_for_python(params, raw; on_log = on_log)
    catch e
        on_log("[ERROR] $(e isa ErrorException ? e.msg : sprint(showerror, e))")
        return nothing
    end

    # Pick the interpreter env from the model backend. Mixed v3+v4 in one task is refused up front
    # — one task = one env — because there is no sensible "compose two cellpose versions" story.
    # The v3 env is opt-in and Mac-only; on any other platform a v3 pick fails via run_py's env
    # guard with a message pointing at the install action. See docs/todo/CELLPOSE_V3_OPTIN_PLAN.md.
    py_env = try
        cellpose_py_env(models_converted)
    catch e
        on_log("[ERROR] $(e isa ErrorException ? e.msg : sprint(showerror, e))")
        return nothing
    end

    on_log("[INFO] Input:  $im_path")
    on_log("[INFO] Output: $(joinpath(task_dir, "labels", p.outputValueName)).zarr")
    on_log("[INFO] Models: $(length(models_converted))" *
           (isnothing(py_env) ? "" : "  ($(pixi_env_name(py_env)) env)"))

    qc_out_path = joinpath(task_run_dir(task_dir), "segment_counts.json")
    # The zarr filenames the runner writes — the same derivation the live-preview declaration uses, so
    # the two can't disagree — and, with the model files, the run's I/O declaration (HPC dispatch).
    label_files = segment_label_files(p.outputValueName, models_converted; halo = p.haloSize > 0)

    ok = run_py("tasks/segment/cellpose_run.py",
        (; imPath              = im_path,
           taskDir             = task_dir,
           outputValueName     = p.outputValueName,
           qcOutPath           = qc_out_path,
           models              = models_converted,
           blockSize           = p.blockSize,
           overlap             = p.overlap,
           labelOverlap        = p.labelOverlap,
           matchThreshold      = p.matchThreshold,
           removeUnmatched     = p.removeUnmatched,
           minCellSize         = p.minCellSize,
           cellSizeMax         = p.cellSizeMax,
           labelSmoothing      = p.labelSmoothing,
           labelExpansion      = p.labelExpansion,
           labelErosion        = p.labelErosion,
           haloSize            = p.haloSize,
           haloWholeCell       = p.haloWholeCell,
           clearTouchingBorder = p.clearTouchingBorder,
           clearDepth          = p.clearDepth,
           normaliseToWhole    = p.normaliseToWhole),
        task_run_dir(task_dir);
        reads  = vcat([im_path], segment_model_reads(models_converted)),
        writes = vcat([joinpath(task_dir, "labels", f) for f in label_files], [qc_out_path]),
        on_log = on_log, on_progress = on_progress, on_process = on_process,
        env = py_env)
    ok || return nothing

    on_log("[INFO] Segmentation complete.")

    # Register the stores in ccid.json, which is what makes the set appear in every `labels` picker
    # (segmentation.jl).
    register_label_files!(img, p.outputValueName, label_files)

    # QC (advisory): the per-type cell count every segmenter banks, plus the `seg.*` shape findings
    # (`bank_segment_qc!`, qc/segment.jl).
    run_env = bank_segment_qc!(img, "segment.cellpose", p.outputValueName, qc_out_path;
                               diameter_um = seg_given_diameter(models_converted), on_log = on_log)

    merge!(run_env, segment_model_weights_env(models_converted))   # custom weights, by fingerprint

    Dict{String,Any}("outputValueName"  => p.outputValueName,
                     "labelValueName"   => p.outputValueName,
                     "labelFiles"       => label_files,
                     "runEnv"           => run_env)   # device + cellpose version → run log `env`
end
