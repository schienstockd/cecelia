struct CopyImage <: CciaTask end
register_builtin_task!("editImages.copyImage", CopyImage(); spec = joinpath(@__DIR__, "copyImage.json"))

task_output_effect(::CopyImage) = "new-image"

# Typed shape of what `_run_task(::CopyImage, …)` reads from `params`. Provide exactly one of
# `toSetUid` (existing set) OR `newSetName` (create/resolve by name); both empty is an error.
Base.@kwdef struct CopyImageParams
    valueName::String  = VERSIONED_DEFAULT_VAL
    toSetUid::String   = ""
    newSetName::String = ""
    version::Union{String,Nothing} = nothing   # P3 chain-pinning (docs/todo/VN_VERSIONING_PLAN.md)
end

function parse_copy_image_params(d::AbstractDict)::CopyImageParams
    CopyImageParams(;
        valueName  = string(get(d, "valueName", VERSIONED_DEFAULT_VAL)),
        toSetUid   = string(get(d, "toSetUid", "")),
        newSetName = strip(string(get(d, "newSetName", ""))),
        version = parse_version_pin(d))
end

# Pure: the meta a copy inherits from its SOURCE image. A copy is a faithful duplicate of ONE version,
# so every calibration field carries over UNCHANGED (unlike a crop, which shrinks SizeZ/SizeT) — plus
# source provenance (`SOURCE_META_KEYS`: same underlying acquisition) and a `copy_source_*` breadcrumb. Non-calibration
# keys (e.g. a source `crop_box`) stay behind. Kept out of `_run_task` so it's unit-testable without a
# project/zarr on disk (mirrors `_crop_inherited_meta`).
const _COPY_META_KEYS = ("SizeC", "SizeZ", "SizeT",
                         "PhysicalSizeX", "PhysicalSizeY", "PhysicalSizeZ", "PhysicalSizeZ_raw",
                         "PhysicalSizeUnit", CALIBRATION_UNIT_META_KEYS..., TIME_META_KEYS..., SOURCE_META_KEYS...)
function _copied_meta(src_meta::AbstractDict, src_uid::AbstractString,
                      value_name::AbstractString)::Dict{String,Any}
    out = Dict{String,Any}("copy_source_uid" => src_uid, "copy_source_value_name" => value_name)
    for k in _COPY_META_KEYS
        haskey(src_meta, k) && (out[k] = src_meta[k])
    end
    out
end

# Copy a directory tree (an OME-ZARR store) VERBATIM, file by file, reporting progress. Deliberately a
# plain filesystem copy — NOT a `zarr_utils` read→`create_multiscales` re-write — because a copy must
# preserve the store byte-for-byte: whichever layout it is (bioformats2raw nested `0/` wrapper vs flat
# `create_multiscales` root) and every pyramid level (the OME-XML: `_copy_ome_xml`). A re-encode
# would silently normalise the layout and drop levels. This never parses the zarr, so the "go through
# zarr_utils" rule (which is about reading image geometry) doesn't apply. Cross-platform via joinpath.
function _copy_tree_with_progress(src::AbstractString, dst::AbstractString;
                                  on_progress::Function = (n, t) -> nothing,
                                  on_log::Function      = _ -> nothing)
    files = String[]
    for (root, _dirs, fs) in walkdir(src), f in fs
        push!(files, joinpath(root, f))
    end
    total = length(files)
    mkpath(dst)
    on_progress(0, total)
    for (i, f) in enumerate(files)
        out = joinpath(dst, relpath(f, src))
        mkpath(dirname(out))
        cp(f, out; force = true, follow_symlinks = false)
        (i % 50 == 0 || i == total) && on_progress(i, total)
    end
    on_log("[INFO] Copied $total file(s)")
    total
end

# Give the copy at `dst` the OME-XML of the store at `src`. A bioformats2raw version's `filepath` names a
# series (`ccidImage.ome.zarr/0`) and its OME-XML sits at the store root, one level up, so copying the
# tree misses it. Only the XML: the root's `OME/` group lists the series, which a flat copy doesn't have.
function _copy_ome_xml(src::AbstractString, dst::AbstractString)
    xml = _ome_xml_file(src)
    (isnothing(xml) || !isnothing(_ome_xml_file(dst))) && return nothing
    out = joinpath(dst, "OME", "METADATA.ome.xml")
    mkpath(dirname(out))
    cp(xml, out)
    out
end

# Copy one image VERSION into a NEW image (new uid), in a destination set (existing or freshly created),
# WITHIN the same project. It's a re-import shortcut: the chosen version's zarr becomes the new image's
# `default`, all derived data (labels/populations/gating/segmentations) is DROPPED, and calibration +
# channel names carry over — so the user can re-run a pipeline from a clean copy without re-importing
# from the microscope file. Combines `move_image!`'s destination-set resolution with `cropImage`'s
# `add_image!` + fresh-ccid registration. Params: `valueName` (source version), and exactly one of
# `toSetUid` (existing set) / `newSetName` (create it).
function _run_task(task::CopyImage, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)
    p          = parse_copy_image_params(params)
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
        on_log("[ERROR] Source image not found: $im_path")
        return nothing
    end

    # load the project so we can resolve/create the destination set + register the new image into it
    proj = load_project(proj_uid)

    # destination: an existing set (toSetUid) OR a new one (newSetName). Mirrors ImageTable's move picker.
    local dest::CciaSet
    if !isempty(p.toSetUid)
        di = findfirst(s -> s.uid == p.toSetUid, proj._sets)
        if isnothing(di)
            on_log("[ERROR] Destination set not found: $(p.toSetUid)")
            return nothing
        end
        dest = proj._sets[di]
    elseif !isempty(p.newSetName)
        # RESOLVE-or-create, the shape `api_images_move` already uses: a set that already carries this
        # name is the set the user meant, not a reason to make a second one with the same label. This
        # used to `add_set!` unconditionally, so copying into "New set: Day 3" when a "Day 3" existed
        # produced two indistinguishable sets with the copy in the new one. `add_set!` now refuses a
        # duplicate outright, which would have turned that into a failed task — reusing is what the
        # caller wanted either way.
        existing = findfirst(s -> s.name == p.newSetName, proj._sets)
        if isnothing(existing)
            dest = add_set!(proj; name = String(p.newSetName))
            on_log("[INFO] Created set '$(dest.name)' ($(dest.uid))")
        else
            dest = proj._sets[existing]
            on_log("[INFO] Using existing set '$(dest.name)' ($(dest.uid))")
        end
    else
        on_log("[ERROR] copyImage: provide either toSetUid or newSetName")
        return nothing
    end

    # carry the source version's calibration + provenance onto the copy (else the metadata dialog shows
    # "—"); same source→new pattern as cropImage, minus the extent change.
    src_meta  = Dict{String,Any}(String(k) => v for (k, v) in get(raw, "meta", Dict{String,Any}()))
    copy_meta = _copied_meta(src_meta, img.uid, p.valueName)
    z_flipped = store_z_reversed(img._dir, src_meta, string(filename), p.valueName; on_log)   # made from a Z-flipped version
    copy_source_meta!(copy_meta, src_meta; z_flipped)
    inherit_data_source!(copy_meta, proj, img, dest)
    # the source's microscope settings, when they describe the copied version (a copy of a crop can't
    # re-derive them from `ori_path`; a drift-corrected version is padded in Z)
    merge!(copy_meta, inherited_acquisition(src_meta, read_ome_metadata(String(im_path)); z_flipped))

    # register a NEW image in the destination set (new uid + {proj}/0|1/{uid} dirs, appended to manifest)
    new_img = add_image!(dest; name = derived_image_name(proj, img.name, "copy"), meta = copy_meta, attr = img.attr)

    # No task subdirs are created for the new image (mirrors the import route / cropImage): each is made
    # by whoever writes into it. The `data/` sidecar copy below makes its own, which is why it still works.

    out_filename = "ccidImage.ome.zarr"
    im_out_path  = joinpath(obj_zero_dir(proj_dir, new_img.uid), out_filename)
    on_log("[INFO] Copy source: $im_path (version '$(p.valueName)')")
    on_log("[INFO] New image:   $(new_img.uid) → $im_out_path")

    # verbatim recursive copy of the chosen version's zarr → the new image's default zarr
    _copy_tree_with_progress(im_path, im_out_path; on_progress = on_progress, on_log = on_log)
    _copy_ome_xml(im_path, im_out_path)

    # register the copied zarr as `default` + carry the source channel names onto the new image's ccid.
    # Derived data is intentionally NOT carried — a copy starts clean (drop labels/pops/gating).
    #
    # `channel_names`, not the raw versioned field: names are typically registered only under
    # `default` while a processed version carries none of its own, so reading `value_name` directly
    # returned `nothing` and copying a corrected version produced an image with NO channel names at
    # all. The fallback to the active version is exactly what that helper is for.
    ch_names = channel_names(img; value_name = p.valueName)
    commit_state!(new_img) do raw2
        versioned_set_field!(raw2, "filepath", out_filename, VERSIONED_DEFAULT_VAL)
        isnothing(ch_names) || versioned_set_field!(raw2, "imChannelNames", ch_names, VERSIONED_DEFAULT_VAL)
        raw2["status"] = "done"   # a copy is a complete image (zarr written) — imported, not 'pending'
        adopt_store_counts!(raw2, im_out_path)   # the written store, not the source image, sizes C/T/Z
    end

    # carry the source version's napari layer-props sidecar (per-channel colormap/contrast) so the copy
    # opens with the same colours. Best-effort (only if the source was opened with autosave). Same 1:1
    # channel mapping as cropImage — a copy keeps all channels in order.
    src_sidecar = joinpath(img._dir, "data", basename(string(filename)) * ".json")
    if isfile(src_sidecar)
        dst_dir = joinpath(new_img._dir, "data"); mkpath(dst_dir)
        cp(src_sidecar, joinpath(dst_dir, out_filename * ".json"); force = true)
        on_log("[INFO] Carried napari colours to the copy")
    end

    # QC-EXEMPT: a copy is a byte-for-byte duplication with no objective signal to score (no
    # segmentation/measurement output) — the sanctioned "genuinely no objective signal" exemption.
    on_log("[INFO] Copy complete → new image $(new_img.uid) in set '$(dest.name)'")
    Dict{String,Any}("newImageUid"  => new_img.uid, "newImageName" => new_img.name,
                     "setUid"       => dest.uid,    "setName"      => dest.name)
end
