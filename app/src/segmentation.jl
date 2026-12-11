# ── Segmentation label-store conventions (algorithm-agnostic) ─────────────────
#
# The Julia-side counterpart to `python/cecelia/utils/segmentation_utils.py`. On the Python side the
# algorithm is already a swappable detail: `SegmentationUtils` owns the tiled T × XY loop, global
# label IDs, seam stitching, post-processing, nuc↔cyto matching and the label-zarr writing, and a
# concrete backend only implements `predict_slice` (`CellposeUtils`, `CoastalUtils`; "cellpose, optical flow, etc."
# per its own docstring). This file is the same idea for the Julia handler: everything a segmentation
# task does with its label output that is NOT specific to one algorithm lives here, so a second
# backend adds a `_run_task` + its own param resolution and nothing else.
#
# What stays in the task's own `.jl`: resolving the input image, translating params into the backend's
# arguments, and any model/checkpoint lookup (e.g. `cellpose_model_path`, `BUILTIN_CELLPOSE_MODELS`).
# What lives here: the output filename convention, registering the result in `ccid.json`, the live
# preview declaration. The QC findings every segmenter banks live with the QC layer (qc/segment.jl).
#
# See docs/SEGMENTATION.md.

"""The suffix of a segmentation's halo store (`{vn}_halo.zarr`) — named once, here, for the writer's
mirror (`segment_label_files`) and the readers that treat a halo differently (the viewer packs only its
part past the cell, `compose_label_files!`)."""
const HALO_LABEL_SUFFIX = "halo"
is_halo_file(suffix::AbstractString) = suffix == HALO_LABEL_SUFFIX

"""
    correction_sibling_stores(img, value_name) -> Vector{@NamedTuple{path::String, derived::Bool}}

The stores a label correction rewrites beside the base: every derived label file of the segmentation
(`img_label_files`) as `(; path, derived)`, `derived` for a halo (grown from the base, so each pixel
follows its nearest base pixel) and not for a matched store (a nucleus, which goes whole to one cell).
The correction runner's `siblings` param (`correct_run.py` → `label_sibling_utils`).
"""
correction_sibling_stores(img::CciaImage, value_name::AbstractString) =
    @NamedTuple{path::String, derived::Bool}[(; path, derived = is_halo_file(suffix))
                                             for (suffix, path) in img_label_files(img, value_name)]

"""
    segment_label_files(out_value_name, models; halo = false) -> Vector{String}

The label zarr filenames a segmentation run writes for `out_value_name`: the primary `base` type
becomes `{vn}.zarr`, every other `matchAs` type gets a `{vn}_{ma}.zarr` sibling, and a run with a
halo (`haloSize > 0`) adds `{vn}_halo.zarr` — grown from the primary labels, same ids.

This mirrors `_store_path` in `segmentation_utils.py` — the writer — and is the ONE derivation shared
by the post-run `ccid.json` registration and the live-preview declaration, so a preview can never
name a different file than the run actually produces. `models` is the raw param value: a
`JSON3.Object` from the WS, a `Dict` from the REPL, or `nothing` (treated as a single `base` model).
"""
function segment_label_files(out_value_name::AbstractString, models; halo::Bool = false)::Vector{String}
    match_as = models isa AbstractDict ?
        unique([string(get(m, "matchAs", "base")) for (_, m) in models if m isa AbstractDict]) :
        String["base"]
    isempty(match_as) && (match_as = String["base"])
    vcat(["$(out_value_name).zarr"],
         ["$(out_value_name)_$(ma).zarr" for ma in match_as if ma != "base"],
         halo ? ["$(out_value_name)_$(HALO_LABEL_SUFFIX).zarr"] : String[])
end

"""
    segment_model_reads(models; manifests = false) -> Vector{String}

The model files a segmenter's runner reads, for its `run_py` `reads` declaration (HPC dispatch): every
model given as a path (a custom checkpoint; a built-in is a name and needs no file), plus, with
`manifests`, the `<name>.json` beside it (coastal reads its training manifest from there).
"""
function segment_model_reads(models; manifests::Bool = false)::Vector{String}
    out = String[]
    models isa AbstractDict || return out
    for (_, m) in models
        m isa AbstractDict || continue
        p = string(get(m, "model", ""))
        isabspath(p) || continue
        push!(out, p)
        j = splitext(p)[1] * ".json"
        manifests && isfile(j) && push!(out, j)
    end
    unique(out)
end

"""
    segment_model_weights_env(models) -> Dict{String,Any}

The run log `env` entry pinning a run's custom weights: `{"modelWeights" => [fingerprint…]}`, one
`source_fingerprint` per model file `segment_model_reads` names (a custom cellpose checkpoint, every
coastal model), or an empty Dict when there is none. A built-in cellpose model is a name, already pinned
by name + the `cellpose` version in `env`, and gets nothing. A file that cannot be read is left out.
"""
function segment_model_weights_env(models)::Dict{String,Any}
    fps = Any[]
    for p in segment_model_reads(models)
        fp = try source_fingerprint(p) catch; Dict{String,Any}() end
        isempty(fp) || push!(fps, fp)
    end
    isempty(fps) ? Dict{String,Any}() : Dict{String,Any}("modelWeights" => fps)
end

"""
    segment_live_outputs(params) -> Vector{LiveOutput}

The `live_outputs` declaration for any segmentation backend that streams through
`SegmentationUtils`: its label stores are created at full shape before the first frame and filled one
timepoint at a time, so a viewer can show them mid-run. Each segmentation task opts in with a
one-line overload — deliberately per-task rather than inherited, because writing-as-you-go is a
property of the backend, not of segmentation (`segment.branching` assembles its store in RAM and
writes it once at the end, so it has nothing to watch and correctly declares nothing).

    live_outputs(::MySegment, params::AbstractDict) = segment_live_outputs(params)

The declared `files` are the STAGING stores (`{vn}.zarr.partial`), not the final ones. A run writes
through `zarr_utils.staged_store`, so while it is going the final path either doesn't exist yet or —
on a re-run — still holds the PREVIOUS segmentation, and a preview aimed there would quietly show the
old labels while the new ones are being computed. `value_name` is carried separately so the viewer
still names the layer `({vn})`, which is what the recolour and layer-eviction logic match on.
"""
function segment_live_outputs(params::AbstractDict)::Vector{LiveOutput}
    out_value_name = string(get(params, "outputValueName", VERSIONED_DEFAULT_VAL))
    label_files = segment_label_files(out_value_name, get(params, "models", nothing);
                                      halo = Float64(get(params, "haloSize", 0.0)) > 0)
    LiveOutput[(kind = "labels", value_name = out_value_name,
                files = staging_store_path.(label_files))]
end

"""
    register_label_files!(img, out_value_name, label_files)

Record a completed run's label zarrs in the image's `ccid.json` `labels` dict
(`{value_name => [filename, …]}`). This is what makes the set appear in every `labels` picker, and
it happens only on success — which is exactly why an in-progress store needs `live_outputs` to be
discoverable at all.

Rewrites `ccid.json` in place rather than going through `save!`, because the running task holds a
`CciaImage` loaded before the run and saving the whole object would clobber any field a
concurrently-running task on the same image has since written.

Goes through `commit_state!` (`model/project.jl`), which does that read-modify-write **inside the
image's transaction** — the completion of the same thought. Rewriting in place instead of `save!`
narrows the clobber to one field, but two concurrent registrations still both read the old `labels`
dict and the second write drops the first's entry; the transaction is what makes registering an output
atomic against a concurrent registration. It also gets `write_json_atomic` (so a write killed
mid-flight can't leave a half-written `ccid.json` — with no per-image guard in `_load_set`, ONE such
file makes the WHOLE project fail to open, every other image intact but unreachable; see #420) and
`state_file`, so the filename is never joined at a call site.
"""
function register_label_files!(img::CciaImage, out_value_name::AbstractString,
                              label_files::Vector{String})
    commit_state!(img) do raw
        unversioned_set_field!(raw, "labels", label_files, String(out_value_name); set_active = false)
    end
    label_files
end

# The label registries a writer can claim a name in: the ccid.json field, the noun its refusal uses,
# and every file a run under `vn` writes for it. ONE table, so a new registry is a row here, not a
# second guard. `labels` covers both `matchAs` roles and the halo; `branch_labels` (segment.branching) its skeleton
# store and the per-branch table pops are built on.
const LABEL_REGISTRIES = Dict{String,NamedTuple{(:noun, :paths),Tuple{String,Function}}}(
    "labels" => (noun = "Labels", paths = (img, vn) -> [joinpath(img_labels_dir(img), f)
        for f in segment_label_files(vn, Dict("0" => Dict("matchAs" => "base"),
                                              "1" => Dict("matchAs" => "nuc")); halo = true)]),
    "branch_labels" => (noun = "Branches", paths = (img, vn) ->
        [joinpath(img_branch_labels_dir(img), "$(vn).zarr"), img_branch_props_path(img, vn)]),
)

# Is `vn` claimed in `field`: registered there, or one of the files a run would write is on disk.
function _label_name_taken(img::CciaImage, raw::AbstractDict, vn::AbstractString, field::AbstractString)::Bool
    registered = get(raw, field, Dict{String,Any}())
    (registered isa AbstractDict && haskey(registered, vn)) ||
        any(ispath, LABEL_REGISTRIES[field].paths(img, vn))
end

"""
    free_label_name(img, raw, out_value_name; field = "labels") -> String

The first of `{vn}_2`, `{vn}_3`, … that is free in `field` — registry and disk both — so a refusal
can name a concrete alternative rather than only the toggle.
"""
function free_label_name(img::CciaImage, raw::AbstractDict, out_value_name::AbstractString;
                         field::AbstractString = "labels")::String
    n = 2
    while _label_name_taken(img, raw, "$(out_value_name)_$(n)", field)
        n += 1
    end
    "$(out_value_name)_$(n)"
end

"""
    labels_taken(img, raw, out_value_name; field = "labels") -> Union{Nothing,String}

Why `out_value_name` is already taken in `field` on `img`, or `nothing`. The message is the one every
label writer shows, and it names a free alternative FIRST: the toggle replaces the user's data, so
the obvious next step — for a person or an agent — should be the name that does not.
"""
function labels_taken(img::CciaImage, raw::AbstractDict, out_value_name::AbstractString;
                      field::AbstractString = "labels")::Union{Nothing,String}
    _label_name_taken(img, raw, out_value_name, field) || return nothing
    alt = free_label_name(img, raw, out_value_name; field = field)
    "$(LABEL_REGISTRIES[field].noun) '$out_value_name' already exist — use '$alt', " *
        "or tick Overwrite existing to replace them"
end

"""
    assert_labels_free(img, out_value_name; field, overwrite, raw, on_log) -> Bool

The guard every label writer (cellpose, coastal, ridges, label import, and branching with
`field = "branch_labels"`) calls FIRST, before it reads or writes anything: `false` — with the reason
logged as `[ERROR]` — when `out_value_name` is already taken in `field` on `img` and `overwrite` is
off. The handler then returns `nothing`, so a composite stops before Measure labels too. Output names
default to `default`, the name an image's segmentation most likely already has, so a re-run used to
replace it — and orphan the measures and pops built on it — silently. `overwrite` is the spec's
shared "Overwrite existing" toggle (`fragments/overwriteLabels.json`).
"""
function assert_labels_free(img::CciaImage, out_value_name::AbstractString;
                            field::AbstractString = "labels",
                            overwrite::Bool = false,
                            raw::AbstractDict = read_ccid_raw(state_file(img)),
                            on_log::Function = _ -> nothing)::Bool
    overwrite && return true
    why = labels_taken(img, raw, out_value_name; field = field)
    isnothing(why) && return true
    on_log("[ERROR] $why")
    false
end

"""
    seg_given_diameter(models) -> Union{Nothing,Float64}

The cell diameter (µm) the size findings compare against: the `cellDiameter` of the `base` model
group(s). `nothing` when there is none to compare with — no base group, a diameter ≤ 0 (cellpose's
own-estimate mode), or stacked base passes that disagree (a second pass with a smaller diameter is
deliberately finding smaller things, so "smaller than the diameter" would be the design, not a fault).
A base group without the key gives `nothing` too: `resolve_run_params` fills it at the image's µm
scale before a run, and the runner refuses a group without one (`cellpose_utils.py`), so there is no
default to guess here.
"""
function seg_given_diameter(models)::Union{Nothing,Float64}
    models isa AbstractDict || return nothing
    ds = Float64[]
    for (_, m) in models
        m isa AbstractDict || continue
        String(get(m, "matchAs", "base")) == "base" || continue
        d = get(m, "cellDiameter", nothing)
        d isa Real || return nothing
        push!(ds, Float64(d))
    end
    (isempty(ds) || length(unique(ds)) > 1 || ds[1] <= 0) && return nothing
    ds[1]
end
