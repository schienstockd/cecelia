struct Branching <: CciaTask end
register_builtin_task!("segment.branching", Branching(); spec = joinpath(@__DIR__, "branching.json"))

# Typed shape of what `_run_task(::Branching, …)` reads from `params`. `fibreChannels` stays a bag
# here (resolved via `channel_indices` inside the handler; the image's channel names live there,
# not in the parser).
Base.@kwdef struct BranchingParams
    valueName::String              = VERSIONED_DEFAULT_VAL
    outputValueName::String        = VERSIONED_DEFAULT_VAL
    refPops::String                = "NONE"
    calcAnisotropy::Bool           = false
    fibreChannels::Any             = Any[]
    intensityChannels::Any         = Any[]   # channel NAMES; resolved like fibreChannels
    anisotropySource::String       = "skeleton"
    structureTensorSigmaUm::Float64 = 7.0
    anisotropyBoxUm::Float64       = 5.0
    preDilationSize::Int           = 2
    postDilationSize::Int          = 2
    pathTolerance::Float64         = 0.5
    useBorders::Bool               = false
    flattenBranching::Bool         = false
    integrateTime::Bool            = false
    integrateTimeMode::String      = "max"
    calcFlattened::Bool            = false
    overwrite::Bool                = false
    version::Union{String,Nothing} = nothing   # P3 chain-pinning (docs/todo/VN_VERSIONING_PLAN.md)
end

function parse_branching_params(d::AbstractDict)::BranchingParams
    BranchingParams(;
        valueName              = string(get(d, "valueName", VERSIONED_DEFAULT_VAL)),
        outputValueName        = string(get(d, "outputValueName", VERSIONED_DEFAULT_VAL)),
        refPops                = string(get(d, "refPops", "NONE")),
        calcAnisotropy         = Bool(get(d, "calcAnisotropy", false)),
        fibreChannels          = get(d, "fibreChannels", Any[]),
        intensityChannels      = get(d, "intensityChannels", Any[]),
        anisotropySource       = string(get(d, "anisotropySource", "skeleton")),
        structureTensorSigmaUm = Float64(get(d, "structureTensorSigmaUm", 7.0)),
        anisotropyBoxUm        = Float64(get(d, "anisotropyBoxUm", 5.0)),
        preDilationSize        = Int(get(d, "preDilationSize", 2)),
        postDilationSize       = Int(get(d, "postDilationSize", 2)),
        pathTolerance          = Float64(get(d, "pathTolerance", 0.5)),
        useBorders             = Bool(get(d, "useBorders", false)),
        flattenBranching       = Bool(get(d, "flattenBranching", false)),
        integrateTime          = Bool(get(d, "integrateTime", false)),
        integrateTimeMode      = string(get(d, "integrateTimeMode", "max")),
        calcFlattened          = Bool(get(d, "calcFlattened", false)),
        overwrite              = Bool(get(d, "overwrite", false)),
        version = parse_version_pin(d))
end

# skan branch-type codes → semantic pop names (BRANCHING_PLAN Decision 3). Stable + documented
# in skan (see https://skeleton-analysis.org/stable/getting_started/quickstart.html): 0 = a lone
# segment with two termini, 1 = one junction + one endpoint, 2 = two junctions, 3 = a closed loop.
const _BRANCH_TYPE_POP_NAME = Dict{Int,String}(
    0 => "endpoint-to-endpoint",
    1 => "endpoint-to-junction",
    2 => "junction-to-junction",
    3 => "isolated-cycle",
)

_branch_type_pop_name(bt::Integer) = get(_BRANCH_TYPE_POP_NAME, Int(bt), "branch-type-$(bt)")

"""
    _ensure_branch_type_pops!(img, value_name, branch_types) -> Vector{String}

The branch-type populations of one skeleton, as a hierarchy: a parent pop named after the skeleton
(`/SHG` — every branch, no filter of its own) holding one `branch-type == code` filter pop per code
present (`/SHG/endpoint-to-junction`, …). They used to land flat at the map's root, four unrelated
rows in a picker; grouped, the four read as the parts of one network.

Idempotent: the parent is created once and never redefined (a user may recolour or rename its
children's siblings), each child is replaced by `ensure_filter_pop!`. Root-level branch-type pops a
run before this change created are removed — only when they are exactly the auto-created filter
(same name, `branch-type == code`, no children), so a pop a user drew or gated under is kept. Returns the
created child paths.
"""
function _ensure_branch_type_pops!(img::CciaImage, value_name::AbstractString, branch_types)::Vector{String}
    isempty(branch_types) && return String[]
    parent = "/" * String(value_name)
    with_pop_tree_lock() do        # reentrant: ensure_filter_pop! takes it again below
        m = load_pop_tree(img; value_name = value_name, pop_type = "branch")
        changed = false
        for bt in 0:3
            old = "/" * _branch_type_pop_name(bt)
            has_pop(m, old) || continue
            q = m.pops[old]
            (q.filter_measure == "branch-type" && q.filter_values == bt) || continue
            any(k -> startswith(k, old * "/"), keys(m.pops)) && continue   # the user built on it
            del_pop!(m, old); changed = true
        end
        if !has_pop(m, parent)
            add_pop!(m, String(value_name); parent = ROOT, colour = "#7c93b8"); changed = true
        end
        changed && save_pop_tree!(m, img)
        String[only(ensure_filter_pop!(img, "branch", value_name, [parent], _branch_type_pop_name(bt);
                                       filter_measure = "branch-type", filter_fun = "eq",
                                       filter_values = bt))
               for bt in branch_types]
    end
end

# Pure QC helper: objective branch count → advisory finding for the empty-skeleton case
# (unambiguous failure mode: over-eroded input or an empty ref population).
function _branching_qc_findings(n_branches::Integer)
    n_branches == 0 ? [qc_finding("warn", "branching.no_branches")] : Dict{String,Any}[]
end

# ── Anisotropy scale params are in µm; the compute is in PIXELS ────────────────────────────────
# The user sets a physical scale, because that is the thing with meaning — a fibre is ~2 µm thick
# whatever the objective, whereas "12 px" means something different on every image. It also makes
# the readout comparable across a cohort with mixed calibration, which px never was.
#
# Conversion happens HERE, not in Python: the Julia handler is what holds the image and therefore
# its calibration. Python keeps working in array space, which is the only space its arrays have.

"""Smallest usable box, in pixels. Below ~3 px a box holds too few pixels to pool and the grid
stops being a spatial summary — it just resamples noise."""
const _ANISO_MIN_BOX_PX = 3
const _ANISO_MIN_SIGMA_PX = 0.5

"""
    _um_to_px(value_um, um_per_px; minimum_px) -> (px, clamped)

Physical → pixel, rounded to whole pixels for the box grid. Returns the clamp flag so the caller can
say so out loud rather than silently substituting a different setting than the user asked for.
"""
function _um_to_px(value_um::Real, um_per_px::Real; minimum_px::Real)
    um_per_px > 0 || error("_um_to_px: non-positive µm/px ($um_per_px)")
    raw = Float64(value_um) / Float64(um_per_px)
    px = max(raw, Float64(minimum_px))
    (px, px > raw)
end

"""
    _aniso_grid_bytes(n_boxes, n_frames) -> Int

Size of the stored `orientation_*` block for a grid the run ACTUALLY produced (the runner reports
its shape; nothing here guesses from the box size). The five grids carry 10 float32 per box —
2 coords + 2 eigenvalues + 4 eigenvector components + length + coherence — so 40 bytes per box per
frame. This is the whole reason a small box is expensive: boxes scale as 1/box², so halving the box
quadruples the file.
"""
_aniso_grid_bytes(n_boxes::Integer, n_frames::Integer) = Int(n_boxes) * 40 * max(1, Int(n_frames))

"""Advisory finding when the orientation grid would dominate the sidecar. Never a gate — a fine grid
is a legitimate choice, the user just deserves to know what it costs before finding a 300 MB file."""
const _ANISO_SIDECAR_WARN_BYTES = 100_000_000

function _aniso_grid_findings(bytes::Integer, n_boxes::Integer, box_um::Real)
    bytes < _ANISO_SIDECAR_WARN_BYTES ? Dict{String,Any}[] :
        # the size goes in `detail`, not the prose — the catalog's rule, and it keeps the
        # placeholder allow-list (asserted in runtests) tight.
        [qc_finding("warn", "branching.aniso_grid_large";
                    detail = "$(round(Int, bytes / 1e6)) MB · $(n_boxes) boxes/frame " *
                             "at $(round(box_um, digits = 2)) µm")]
end

# A `refPops` ref → its member CELL labels, or (nothing, why). The single-mode picker offers only the
# segmentation's cell gates (`accepts: ["live"]`), but resolution goes through `pop_df_multi`, the
# mixed-type accessor, so a REPL/chain ref of any pop type (a cluster, a `_tracked` subset, a per-track
# gate's cells) resolves too; the map probe only tells "no such population" apart from an empty one.
function _ref_pop_cell_labels(img::CciaImage, ref::AbstractString, default_vn::AbstractString)
    vn, path = _split_pop_ref(ref, default_vn)
    pt = resolve_pop_type(img, vn, path)
    m = try; _read_pop_tree(img, vn, pt; derived_paths = [path]); catch; nothing; end
    (m !== nothing && (is_root(path) || has_pop(m, path))) ||
        return (nothing, "Population not found for refPops='$ref' (value_name=$vn, pop_type=$pt)")
    df = pop_df_multi(img, [ref]; value_name = default_vn, pop_cols = ["label"], restrict_to = vn)
    (nrow(df) == 0 ? Int[] : unique(collect(Int, df.label)), nothing)
end

function _run_task(task::Branching, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)

    p = parse_branching_params(params)
    ccid = state_file(img)
    raw  = read_ccid_raw(ccid)
    assert_unversioned_field(raw, "branch_labels", p.outputValueName)   # before the runner overwrites it
    assert_labels_free(img, p.outputValueName; field = output_registry(task), overwrite = p.overwrite,
                       raw = raw, on_log = on_log) || return nothing

    # Channel names → 0-based indices for fibreChannels (Phase 3 anisotropy input). Read the
    # ACTIVE image version's channel names (nothing → `_active`; falls back to `default`) so a
    # corrected image with extra/renamed channels resolves correctly.
    ch_names = ccid_channel_names(raw, nothing)          # nothing → the ACTIVE version
    fibre_indices = channel_indices(p.fibreChannels, ch_names; what = "fibreChannels")
    # Per-branch channel means (`mean_intensity_{i}` in the branch sidecar), kept inside the sidecar
    # contract rather than routing the skeleton through measureLabels (BRANCHING_PLAN Decisions 5 + 6).
    intensity_indices = channel_indices(p.intensityChannels, ch_names; what = "intensityChannels")
    # Only `anisotropySource="channel"` reads raw pixels; "skeleton"/"mask" work off the labels, so
    # an empty fibreChannels is only a problem for the channel source.
    if p.calcAnisotropy && p.anisotropySource == "channel" && isempty(fibre_indices)
        on_log("[WARN] anisotropySource=channel but fibreChannels resolved to []; anisotropy will not be computed.")
    end
    run_anisotropy = p.calcAnisotropy && (p.anisotropySource != "channel" || !isempty(fibre_indices))

    # ── µm → px for the two anisotropy scales ──────────────────────────────────────────────────
    # In-plane resolution: the box grid and the tensor smoothing both act on Y/X. `:x` by name, never
    # by position (docs/todo/CENTROID_AXES_PLAN.md). Absent calibration returns 1.0, i.e. the µm
    # numbers land as pixels — silently, which is why it is a QC finding rather than a log line.
    um_per_px = physical_size_for_axis(img, :x)
    uncalibrated = !img_is_calibrated(img) || !(um_per_px > 0) || um_per_px == 1.0   # incl. an assumed unit
    um_per_px = um_per_px > 0 ? um_per_px : 1.0
    sigma_um = p.structureTensorSigmaUm
    box_um   = p.anisotropyBoxUm
    st_sigma_px, sigma_clamped = _um_to_px(sigma_um, um_per_px; minimum_px = _ANISO_MIN_SIGMA_PX)
    box_px_f,    box_clamped   = _um_to_px(box_um,   um_per_px; minimum_px = _ANISO_MIN_BOX_PX)
    box_px = round(Int, box_px_f)
    if run_anisotropy
        on_log("[ANISO] $(um_per_px) µm/px → smoothing $(sigma_um) µm = " *
               "$(round(st_sigma_px, digits = 1)) px, grid box $(box_um) µm = $(box_px) px")
        (sigma_clamped || box_clamped) &&
            on_log("[WARN] a scale was below the usable pixel minimum and was clamped — " *
                   "this image's resolution cannot resolve what you asked for")
        uncalibrated &&
            on_log("[WARN] no pixel size on this image; the µm scales were used as PIXELS")
    end

    # Resolve input image path. Note: `value_name` here is the SEGMENTATION name (e.g. "SHG"),
    # which lives in `img.labels`. Image versions (`default`, drift-corrected, af-corrected, …)
    # are a DIFFERENT namespace — keyed under `filepath` — and there is no correspondence between
    # a segmentation's value_name and any image version. So resolve the raw image via the ACTIVE
    # image version (`nothing` → `_active` → falls back to `default`); anisotropy reads the raw
    # pixels off that store, and OME-XML for physical scale comes from the same file.
    filename = versioned_get_field_at(raw, "filepath", nothing; version = p.version)
    if isnothing(filename)
        on_log("[ERROR] No image filepath registered on this image — nothing to skeletonise against.")
        return nothing
    end
    im_path = joinpath(img_zero_dir(img), string(filename))

    # Resolve input labels zarr — a segmentation the user chose from `img.labels`. `unversion_value`
    # unwraps the inner-axis versioned entry (P2) to the leaf Vector{String}; on legacy shape it's
    # the identity, so this stays a no-op today.
    label_files = unversion_value(get(img.labels, p.valueName, nothing))
    if isnothing(label_files) || isempty(label_files)
        on_log("[ERROR] No labels registered for valueName='$(p.valueName)'")
        return nothing
    end
    labels_path = joinpath(img._dir, "labels", first(label_files))
    if !ispath(labels_path)
        on_log("[ERROR] Input labels not found: $labels_path")
        return nothing
    end

    # Resolve refPops in Julia (Decision 7): Python receives a plain list of label IDs, never a
    # pop tree. resolve_pop_type discovers which map to load (any pop type a ref names).
    label_ids = nothing
    if p.refPops != "NONE"
        label_ids, err = _ref_pop_cell_labels(img, p.refPops, p.valueName)
        err === nothing || (on_log("[ERROR] $err"); return nothing)
        on_log("[INFO] Restricting to $(length(label_ids)) label(s) from population '$(p.refPops)'")
        if isempty(label_ids)
            on_log("[ERROR] Population '$(p.refPops)' is empty — nothing to skeletonise")
            return nothing
        end
    end

    task_dir       = img._dir
    branch_zarr    = "$(p.outputValueName).zarr"
    branch_lbl_dir = img_branch_labels_dir(img)
    branch_lbl_out = joinpath(branch_lbl_dir, branch_zarr)
    branch_props   = img_branch_props_path(img, p.outputValueName)
    qc_out_path    = joinpath(task_run_dir(task_dir), "branching_counts.json")

    isdir(branch_lbl_dir) || mkpath(branch_lbl_dir)

    on_log("[INFO] Input labels:  $labels_path")
    on_log("[INFO] Branch labels: $branch_lbl_out")
    on_log("[INFO] Branch props:  $branch_props")

    ok = run_py("tasks/segment/branching_run.py",
        (; imPath              = im_path,
           labelsPath           = labels_path,
           branchLabelsOutPath  = branch_lbl_out,
           branchPropsOutPath   = branch_props,
           qcOutPath            = qc_out_path,
           labelIds             = something(label_ids, Int[]),
           preDilationSize      = p.preDilationSize,
           postDilationSize     = p.postDilationSize,
           pathTolerance        = p.pathTolerance,
           useBorders           = p.useBorders,
           flattenBranching     = p.flattenBranching,
           integrateTime        = p.integrateTime,
           integrateTimeMode    = p.integrateTimeMode,
           calcAnisotropy       = run_anisotropy,
           calcFlattened        = p.calcFlattened,
           anisotropySource     = p.anisotropySource,
           fibreChannels        = fibre_indices,
           intensityChannels    = intensity_indices,
           # Python works in ARRAY space; the µm→px conversion happened above, where the image's
           # calibration lives. The µm values ride along so the runner can record what was asked.
           structureTensorSigma = st_sigma_px,
           anisotropyBoxSize    = box_px,
           structureTensorSigmaUm = sigma_um,
           anisotropyBoxUm        = box_um,
           umPerPx                = um_per_px),
        task_run_dir(task_dir);
        on_log = on_log, on_progress = on_progress, on_process = on_process)
    ok || return nothing

    # Register the branch labels zarr in ccid.json under `branch_labels` — NOT `labels`. Decision 6:
    # branch labels get their own registry so the generic labels picker never lists them.
    commit_state!(img) do raw
        unversioned_set_field!(raw, "branch_labels", [branch_zarr], p.outputValueName; set_active = false)
    end

    # QC (advisory): objective branch count + zero-branches warning
    n_branches = 0
    branch_types = Int[]
    if isfile(qc_out_path)
        try
            qmeta = JSON3.read(read(qc_out_path, String))
            n_branches = Int(get(qmeta, :nBranches, 0))
            n_skeletons = Int(get(qmeta, :nSkeletons, 0))
            mean_branch_length = Float64(get(qmeta, :meanBranchLength, 0.0))
            branch_types = Int[Int(x) for x in get(qmeta, :branchTypes, Int[])]
            findings = _branching_qc_findings(n_branches)
            isempty(intensity_indices) ||
                append!(findings, smooth_gain_findings(img, versioned_active(img.filepath), im_path))
            metrics = Dict{String,Any}("nBranches"        => n_branches,
                                       "nSkeletons"       => n_skeletons,
                                       "meanBranchLength" => mean_branch_length)
            # Only bank `anisotropy` when the pass actually ran — otherwise a structural 0.0 would
            # enter the cohort stats and make every image that skipped it look like an outlier.
            if run_anisotropy
                metrics["anisotropy"] = Float64(get(qmeta, :anisotropy, 0.0))
                on_log("[QC] anisotropy $(round(metrics["anisotropy"], digits = 3)) (1 = non-uniform).")
                # What the chosen grid box actually cost, from the grid the runner produced -- not an
                # estimate. This is the number that makes "how fine should I go?" answerable at all.
                n_boxes  = Int(get(qmeta, :anisoBoxes, 0))
                n_frames = Int(get(qmeta, :anisoFrames, 0))
                if n_boxes > 0
                    bytes = _aniso_grid_bytes(n_boxes, n_frames)
                    on_log("[ANISO] grid $(n_boxes) boxes x $(n_frames) frame(s) = " *
                           "$(round(bytes / 1e6, digits = 1)) MB stored")
                    append!(findings, _aniso_grid_findings(bytes, n_boxes, box_um))
                end
                uncalibrated && push!(findings, qc_finding("warn", "branching.uncalibrated"))
            end
            write_qc(img, "segment.branching", p.outputValueName, findings; metrics = metrics)
            on_log("[QC] $n_branches branch(es) across $n_skeletons skeleton(s).")
        catch e
            on_log("[QC] could not compute branching QC: $e")
        end
    end

    # Decision 3: one filter pop per unique branch-type, as children of ONE parent pop.
    created = _ensure_branch_type_pops!(img, p.outputValueName, branch_types)
    isempty(created) || on_log("[INFO] Auto-created $(length(created)) branch-type population(s) under /$(p.outputValueName).")

    Dict{String,Any}("outputValueName" => p.outputValueName,
                     "branchLabelFile" => branch_zarr,
                     "branchPropsFile" => "$(p.outputValueName)$(BRANCH_PROPS_SUFFIX).h5ad",
                     "nBranches"       => n_branches,
                     "branchTypes"     => branch_types)
end
