struct Flip <: CciaTask end
register_builtin_task!("editImages.flip", Flip(); spec = joinpath(@__DIR__, "flip.json"))

task_output_effect(::Flip) = "new-version"

Base.@kwdef struct FlipParams
    valueName::String = VERSIONED_DEFAULT_VAL
    axis::String      = "Y"
    version::Union{String,Nothing} = nothing   # P3 chain-pinning (docs/todo/VN_VERSIONING_PLAN.md)
end

function parse_flip_params(d::AbstractDict)::FlipParams
    FlipParams(;
        valueName = string(get(d, "valueName", VERSIONED_DEFAULT_VAL)),
        axis      = uppercase(string(get(d, "axis", "Y"))),
        version = parse_version_pin(d))
end

# Flip an image along one axis (X / Y / Z) and register the result as a NEW VERSION on the same
# image. Dims are preserved but the content is MIRRORED: an object at x sits at W-1-x on the flipped
# version. Labels are not touched — existing segmentations (and their populations, gates, tracks)
# stay in the SOURCE version's coordinates and do NOT line up on the flipped one; segment after
# flipping. (Same reason `flip_run.py` drops the valid-region box.) A Z flip is recorded on the new
# store (`z_flip`, `store_z_flipped`): the image's acquisition settings stay as acquired, and a crop,
# copy or bin of this version gets them mirrored. Same versioned-in-place pattern
# as af_correct / drift_correct / smooth (`versioned_set_field!` on the same image under an output
# value_name), NOT a new image (a rotation of 90° / 270° would swap X↔Y and become a new-image /
# editImages task).
# QC-EXEMPT: a flip is a deterministic geometric op with no measurement output and no numeric signal
# to score — the sanctioned "no objective signal" case.
function _run_task(task::Flip, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)
    p = parse_flip_params(params)
    if !(p.axis in ("X", "Y", "Z"))
        on_log("[ERROR] axis must be X, Y or Z (got '$(p.axis)')")
        return nothing
    end
    ccid       = state_file(img)
    raw        = read_ccid_raw(ccid)

    filename = versioned_get_field_at(raw, "filepath", p.valueName; version = p.version)
    if isnothing(filename)
        on_log("[ERROR] No filepath for valueName='$(p.valueName)'")
        return nothing
    end

    im_path  = joinpath(img_zero_dir(img), string(filename))
    if !ispath(im_path)
        on_log("[ERROR] Input image not found: $im_path")
        return nothing
    end

    out_value_name = _spec_output_value_name(task, "flipped")
    out_filename   = FLIP_STORE_FILENAME
    # Shared writer planner — flat overwrite when the toggle is off, next `vN` subdir sibling when
    # it's on. `store_rel` records ccid.json's path.
    im_out_path, store_rel, as_new_version =
        plan_versioned_target(img, out_value_name, out_filename)
    as_new_version && mkpath(dirname(im_out_path))

    on_log("[INFO] Flip source: $im_path (axis=$(p.axis))")
    on_log("[INFO] Output:      $im_out_path (valueName='$out_value_name')")

    ok = run_py("tasks/editImages/flip_run.py",
        (; imPath = im_path, imOutPath = im_out_path, axis = p.axis),
        task_run_dir(img._dir);
        on_log = on_log, on_progress = on_progress, on_process = on_process)
    ok || return nothing

    commit_state!(img) do raw2
        versioned_filepath_write!(raw2, out_value_name, store_rel; as_new_version = as_new_version,
            from = string(filename), z_flip = p.axis == "Z")
    end

    on_log("[INFO] Flip complete → version '$out_value_name'")
    Dict{String,Any}("valueName" => out_value_name, "filename" => store_rel)
end

"""
    store_z_reversed(img_dir, meta, rel_path, value_name; on_log) -> Union{Bool,Nothing}

Whether store `rel_path` — version `value_name` of the image in `img_dir`, whose `meta` this is — runs
Z-reversed against the image's settings; `nothing` when that can't be known, and `on_log` says so. A
store with the record (`store_z_flipped`) is reversed. A flip's store without one (`is_flip_store`) is
an X/Y flip or a Z flip made before the record existed, told apart by the image's logged flips
(`flip_runs`; every flip writes the one output name): all Z, none of them a flip of a flip's output →
reversed; none Z → not; anything else → `nothing` (a Z flip of a flipped version undoes one). A store
made from an unrecorded one (`store_z_unknown`) is not reversed only when the image had no Z flip at
all. Any other store is not reversed. What a crop, copy, bin, split or projection asks before it
inherits the source's depth-ordered settings (`inherited_acquisition(…; z_flipped)`).
"""
function store_z_reversed(img_dir::AbstractString, meta, rel_path, value_name::AbstractString;
                          on_log::Function = _ -> nothing)::Union{Bool,Nothing}
    store_z_flipped(meta, rel_path) && return true
    unknown = store_z_unknown(meta, rel_path)
    (unknown || is_flip_store(rel_path)) || return false
    runs = flip_runs(img_dir)
    z = filter(r -> r.axis == "Z", runs)
    !isempty(runs) && isempty(z) && return false
    out = _spec_output_value_name(Flip(), "flipped")
    !unknown && !isempty(z) && length(z) == length(runs) && !any(r -> r.input == out, z) && return true
    on_log("[WARN] Version '$value_name' comes from a flip with no record of its axis: its planes may " *
           "run reversed, so depth-ordered settings (Bright Z) are not inherited")
    nothing
end

"""`(; axis, input)` of every flip that finished on the image in `img_dir` (`parse_flip_params`), from its
run log, archive included: the axis it reversed and the version it read."""
function flip_runs(img_dir::AbstractString)
    runs = NamedTuple{(:axis, :input),Tuple{String,String}}[]
    for e in read_run_log_history(img_dir)
        (_rl_str(e, "fun") == "editImages.flip" && run_entry_status(e) == "done" && !run_entry_unchanged(e)) || continue
        p = _rl_get(e, "params", Dict())
        params = Dict{String,Any}(String(k) => v for (k, v) in (p isa AbstractDict ? p : Dict()))
        push!(runs, (; axis = parse_flip_params(params).axis, input = _rl_str(e, "valueName")))
    end
    runs
end
