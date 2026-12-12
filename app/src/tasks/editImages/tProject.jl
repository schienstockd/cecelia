struct TProject <: CciaTask end
register_builtin_task!("editImages.tProject", TProject(); spec = joinpath(@__DIR__, "tProject.json"))

task_output_effect(::TProject) = "new-image"

Base.@kwdef struct TProjectParams
    valueName::String = VERSIONED_DEFAULT_VAL
    op::String        = "mean"
    version::Union{String,Nothing} = nothing   # P3 chain-pinning (docs/todo/VN_VERSIONING_PLAN.md)
end

function parse_t_project_params(d::AbstractDict)::TProjectParams
    TProjectParams(;
        valueName = string(get(d, "valueName", VERSIONED_DEFAULT_VAL)),
        op        = string(get(d, "op", "mean")),
        version = parse_version_pin(d))
end

# Pure: the meta a T-projection inherits from its SOURCE image. T is collapsed to a single frame,
# so SizeT becomes 1; every other calibration field carries over unchanged (X/Y/Z pixel size + unit,
# frame interval, channels). Mirrors `_zproj_inherited_meta` — kept out of `_run_task` so it's
# unit-testable without a project/zarr on disk. `TimeIncrement*` are STILL carried: they describe
# the SOURCE's inter-frame spacing, which stays a fact about the projection's provenance even when
# the projection itself only has one frame.
function _tproj_inherited_meta(src_meta::AbstractDict)::Dict{String,Any}
    out = Dict{String,Any}()
    for k in ("PhysicalSizeX", "PhysicalSizeY", "PhysicalSizeZ", "PhysicalSizeUnit",
              CALIBRATION_UNIT_META_KEYS..., "PhysicalSizeZ_raw", TIME_META_KEYS..., "SizeC", "SizeZ")
        haskey(src_meta, k) && (out[k] = src_meta[k])
    end
    out["SizeT"] = 1
    out
end

# Collapse the T axis with an ImageJ-style statistic (max/mean/median/sum/min/std) and register the
# result as a NEW image in the same set. A T-projection changes extent (SizeT shrinks to 1), so it
# cannot be a version of the source — same reasoning as crop's `add_image!` path. The task's `requires`
# gate blocks it on a still image at the module page. Same read→transform→write pattern as
# `zProject.jl`; the actual per-pixel reduction lives in the Python runner.
# QC-EXEMPT: a projection is a deterministic reduction with no measurement output. Its extent is a
# correctness property of the op itself; the new image gets its own calibration QC on import.
function _run_task(task::TProject, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)
    p          = parse_t_project_params(params)
    ccid       = state_file(img)
    raw        = read_ccid_raw(ccid)

    filename = versioned_get_field_at(raw, "filepath", p.valueName; version = p.version)
    if isnothing(filename)
        on_log("[ERROR] No filepath for valueName='$(p.valueName)'")
        return nothing
    end

    proj_dir = img_project_dir(img)
    proj_uid = basename(proj_dir)
    im_path  = joinpath(img_zero_dir(img), string(filename))
    if !ispath(im_path)
        on_log("[ERROR] Input image not found: $im_path")
        return nothing
    end

    proj    = load_project(proj_uid)
    set_idx = image_set_index(proj, img)
    if isnothing(set_idx)
        on_log("[ERROR] Could not find the set containing image $(img.uid)")
        return nothing
    end
    s = proj._sets[set_idx]

    src_meta  = Dict{String,Any}(String(k) => v for (k, v) in get(raw, "meta", Dict{String,Any}()))
    z_flipped = store_z_reversed(img._dir, src_meta, string(filename), p.valueName; on_log)   # made from a Z-flipped version
    proj_meta = Dict{String,Any}(
        "tproj_source_uid"        => img.uid,
        "tproj_source_value_name" => p.valueName,
        "tproj_op"                => p.op)
    merge!(proj_meta, _tproj_inherited_meta(src_meta))
    copy_source_meta!(proj_meta, src_meta; z_flipped)
    inherit_data_source!(proj_meta, proj, img, s)

    new_img = add_image!(s; name = derived_image_name(proj, img.name, "t-$(p.op)"), meta = proj_meta, attr = img.attr)

    out_filename = "ccidImage.ome.zarr"
    im_out_path  = joinpath(obj_zero_dir(proj_dir, new_img.uid), out_filename)
    on_log("[INFO] T-project source: $im_path (op='$(p.op)')")
    on_log("[INFO] New image:        $(new_img.uid) → $im_out_path")

    ok = run_py("tasks/editImages/tProject_run.py",
        (; imPath = im_path, imOutPath = im_out_path, op = p.op),
        task_run_dir(img._dir);
        on_log = on_log, on_progress = on_progress, on_process = on_process)
    ok || return nothing

    ch_names = inherited_channel_names(raw)
    commit_state!(new_img) do raw2
        versioned_set_field!(raw2, "filepath", out_filename, VERSIONED_DEFAULT_VAL)
        isnothing(ch_names) || versioned_set_field!(raw2, "imChannelNames", ch_names, VERSIONED_DEFAULT_VAL)
        raw2["status"] = "done"
        adopt_store_counts!(raw2, im_out_path)   # the written store, not the source image, sizes C/T/Z
    end

    src_sidecar = joinpath(img._dir, "data", basename(string(filename)) * ".json")
    if isfile(src_sidecar)
        dst_dir = joinpath(new_img._dir, "data"); mkpath(dst_dir)
        cp(src_sidecar, joinpath(dst_dir, out_filename * ".json"); force = true)
        on_log("[INFO] Carried napari colours to the projection")
    end

    on_log("[INFO] T-projection complete → new image $(new_img.uid)")
    Dict{String,Any}("newImageUid" => new_img.uid, "newImageName" => new_img.name, "setUid" => s.uid)
end
