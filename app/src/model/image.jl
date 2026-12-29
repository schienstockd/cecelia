using JSON3

# Versioned path-dict access (active entry, list value names, …) goes through the shared
# `versioned_*` helpers in helpers.jl — one family for both the String→String path dicts here and
# the Any/JSON3 raw ccid.json dicts. Don't add a second variant.

# ── CciaImage ──────────────────────────────────────────────────────────────────

# Image lifecycle. The lowercase name is the on-disk (ccid.json) and on-wire (API image payloads)
# form via `Base.string(::ImageStatus)`; `parse_image_status` reads it back.
@enum ImageStatus IMAGE_PENDING IMAGE_CONVERTING IMAGE_DONE IMAGE_FAILED
const _IMAGE_STATUS_STR = Dict(
    IMAGE_PENDING    => "pending",
    IMAGE_CONVERTING => "converting",
    IMAGE_DONE       => "done",
    IMAGE_FAILED     => "failed",
)
const _IMAGE_STATUS_PARSE = Dict(v => k for (k, v) in _IMAGE_STATUS_STR)
Base.string(s::ImageStatus) = _IMAGE_STATUS_STR[s]
parse_image_status(s::AbstractString)::ImageStatus = _IMAGE_STATUS_PARSE[s]

# The user's rating of an image: not rated, the star ("I like this one"), or keep-but-read-with-care.
# Same shape as ImageStatus — the string is the ccid.json / API form; `parse_image_rating` reads it
# back and refuses anything else.
@enum ImageRating RATING_NONE RATING_GOOD RATING_CAUTION
const _IMAGE_RATING_STR = Dict(
    RATING_NONE    => "",
    RATING_GOOD    => "good",
    RATING_CAUTION => "caution",
)
const _IMAGE_RATING_PARSE = Dict(v => k for (k, v) in _IMAGE_RATING_STR)
Base.string(r::ImageRating) = _IMAGE_RATING_STR[r]

mutable struct CciaImage
    uid::String
    name::String
    status::ImageStatus               # see @enum ImageStatus above
    # Value-name → filename (legacy) OR versioned entry (inner axis, `v1`/`v2`/…/`_latest`). Union
    # value type carries both shapes so a task that writes v2 can widen an entry in place without
    # a schema migration; the readers (`img_filepath`, `resolve_image_version`) unwrap either shape
    # via `unversion_value`. See `docs/todo/VN_VERSIONING_PLAN.md` — P2 lands the writer path.
    filepath::Dict{String,Union{String,Dict{String,Any}}}
    # `labels[vn]` is a Vector{String} (base + nuc + …) legacy-shape, or a versioned entry whose
    # inner values are those Vectors — same two-axis shape as `filepath`.
    labels::Dict{String,Union{Vector{String},Dict{String,Any}}}
    label_props::Dict{String,Union{String,Dict{String,Any}}}
    # Skeleton (branch) label sets — a separate registry from `labels`. Branch labels are a different
    # granularity (paths/edges, not cell regions), so they get their own field to keep the generic
    # `labels` picker (measure/track/segment dropdowns) unpolluted. See docs/todo/BRANCHING_PLAN.md
    # Decision 6. Files live at `{proj}/1/{uid}/branchLabels/{filename}.zarr` (mirrors `labels/`).
    branch_labels::Dict{String,Union{Vector{String},Dict{String,Any}}}
    # Versioned channel-name registry: each real entry is `value_name => [names]`, plus one
    # `_active => value_name` String sentinel written by `versioned_set!`. The union type documents
    # the two shapes actually stored and closes the `Any` escape hatch — a stray write of anything
    # else now errors at the field, not later at a `String(...)` call. `channel_names(img)` reads
    # via the sentinel when no explicit `value_name` is given, so the sentinel is load-bearing.
    im_channel_names::Dict{String,Union{Vector{String},String}}
    attr::Dict{String,String}         # user-defined metadata attributes
    meta::Dict{String,Any}
    # Include/exclude an image from further processing & analysis (the systematic successor to the
    # old R app's Include=Y/N metadata keyword). Excluded images are greyed (not hidden) in the GUI,
    # can't be checkbox-selected for a run, and are hard-skipped by the task/chain runners even if
    # somehow selected. `note` is a free-text reason the user can leave (why it was excluded).
    included::Bool
    note::String
    # The user's rating of the image — "" (not rated), "good" (the star: "I like this one") or
    # "caution" (keep it, but read it with care — the step between a star and excluding it). ANY
    # number of images in a set can carry either, and nothing downstream reads it: it does not affect
    # selection, runs, or processing. It exists so a long import can be narrowed to the handful worth
    # looking at (the Scored row filter) and so a doubtful image says so wherever it is listed. One
    # field, not a second Bool beside `starred`, because the states are exclusive. Legacy ccid.jsons
    # carry `starred: true`, read as RATING_GOOD.
    rating::ImageRating
    _dir::String                      # {proj}/1/{uid}/ — runtime only
end

function CciaImage(; uid=gen_uid(), name="", status::ImageStatus=IMAGE_PENDING, dir="")
    CciaImage(uid, name, status,
              Dict{String,Union{String,Dict{String,Any}}}(),
              Dict{String,Union{Vector{String},Dict{String,Any}}}(),
              Dict{String,Union{String,Dict{String,Any}}}(),
              Dict{String,Union{Vector{String},Dict{String,Any}}}(),  # branch_labels (Decision 6)
              Dict{String,Union{Vector{String},String}}(),   # im_channel_names (versioned)
              Dict{String,String}(), Dict{String,Any}(),
              true, "", RATING_NONE,              # included (default), note, rating
              dir)
end

"""Image data directory — {proj}/0/{uid}/"""
img_zero_dir(img::CciaImage)::String = obj_zero_dir(img_project_dir(img), img.uid)

"""Project directory this image lives in — `{projects_dir}/{proj_uid}/` (`img._dir` is `{proj}/1/{uid}/`)."""
img_project_dir(img::CciaImage)::String = dirname(dirname(img._dir))

"""
Project uid this image belongs to. The uid IS the project directory's name (see
`docs/OBJECTMODEL.md`), so it is read off the path rather than stored on the image — an image that
was copied into another project belongs to that project, whatever any baked-in value would say.
"""
img_project_uid(img::CciaImage)::String = basename(img_project_dir(img))

"""
    vault_origin_stamp(img, by = "") -> Dict{String,Any}

Who trained a model and in which project: `{createdBy = {profile}, project = {uid, name}}`, for a
training runner to merge into the manifest it writes. `img` is the run's first image, so the project
is wherever the training set lives. `by` is the launcher the scheduler hands a task as
`params["_by"]` — not `author_stamp()`, which inside a pool worker is whoever is active when the job
RUNS, and that need not be who queued it. Empty (a bare `_run_task` call) falls back to the active
profile. No `via`: the scheduler carries only the profile.

Why it exists: the vaults are per install, NOT per project. One person in one project never notices.
On a shared machine every user's models from every project land in one list, and the manager uses
these fields to show only yours from the open project by default (`frontend/src/utils/vaultScope.ts`).
The project NAME is recorded next to the uid because the vault outlives projects — a deleted or
re-identified project still has a readable name in the list.
"""
function vault_origin_stamp(img::CciaImage, by::AbstractString = "")::Dict{String,Any}
    # a missing name is not worth failing a finished training run over — the uid still scopes it
    name = try
        string(get(read_state_json(joinpath(img_project_dir(img), "project.json")), :name, ""))
    catch
        ""
    end
    Dict{String,Any}("createdBy" => Dict{String,Any}("profile" => isempty(by) ? active_profile_name() : by),
                     "project"   => Dict{String,Any}("uid" => img_project_uid(img), "name" => name))
end

"""
Absolute path to the active (or named) filepath value_name, at the specified `version` (defaults to
`_latest` on new-shape entries; unchanged on legacy bare-scalar entries). See
`docs/todo/VN_VERSIONING_PLAN.md` for the two-axis versioning model.
"""
function img_filepath(img::CciaImage, name::Union{String,Nothing}=nothing;
                      version::Union{String,Nothing}=nothing)::Union{String,Nothing}
    inner = isnothing(name) ? versioned_get(img.filepath) : get(img.filepath, name, nothing)
    filename = unversion_value(inner, version)
    isnothing(filename) ? nothing : joinpath(img_zero_dir(img), filename)
end

"""
Whether the image is included in further processing & analysis (default `true`). Excluded images
(`included == false`) are advisory-greyed in the GUI and hard-skipped by the task/chain runners.
Image-owned accessor so run-dispatch code asks the model, not the raw field.
"""
image_included(img::CciaImage)::Bool = img.included

"""
    parse_image_rating(x) -> ImageRating

A rating from its string form (`""` / `"good"` / `"caution"`; `nothing` = not rated), or an
`ArgumentError` for anything else — so a stray value fails at the route instead of rendering as an
unknown state.
"""
function parse_image_rating(x)::ImageRating
    x === nothing && return RATING_NONE
    r = x isa AbstractString ? get(_IMAGE_RATING_PARSE, String(x), nothing) : nothing
    isnothing(r) && throw(ArgumentError(
        "rating must be one of $(join(repr.(sort(collect(values(_IMAGE_RATING_STR)))), ", ")), got $(repr(x))"))
    r
end

# The reason recorded when a run drops an excluded image before dispatch — in the chain run record
# (run.json `excluded_images`) or the image's own run log (`skip_run_log!`).
const IMAGE_EXCLUDED_REASON = "image excluded from further processing"

"""The image's labelProps directory — `{proj}/1/{uid}/labelProps`."""
img_label_props_dir(img::CciaImage)::String = joinpath(img._dir, "labelProps")

"""
Absolute path to a labelProps `.h5ad` for a value_name (mirrors R `imLabelPropsFilepath`).
Uses the registered filename when present, else the conventional `{value_name}.h5ad`. This is
the single owner of the labelProps path convention — readers (`label_props`) and tasks
(segmentation/tracking) resolve here rather than joining `"labelProps"` inline.
"""
function img_label_props_path(img::CciaImage, value_name::AbstractString="default";
                                version::Union{String,Nothing}=nothing)::String
    entry = get(img.label_props, String(value_name), nothing)
    filename = unversion_value(entry, version)
    isnothing(filename) && (filename = "$(value_name).h5ad")
    joinpath(img_label_props_dir(img), filename)
end

"""The image's labels directory — `{proj}/1/{uid}/labels`. Cell-segmentation label zarrs live here
(the `branchLabels/` sibling below holds skeleton labels)."""
img_labels_dir(img::CciaImage)::String = joinpath(img._dir, "labels")

"""
Absolute path to a segmentation labels zarr for a value_name — resolves the registered filename
from `img.labels`, falling back to the conventional `{value_name}.zarr` when the value_name isn't
registered yet (registration happens only on success, so an unregistered name is normal).

This is where a FINISHED store lives. It is **not** where a run in progress is writing: that goes to
a staging sibling and is renamed here on completion (`zarr_utils.staged_store`), which is why
cancelling a re-run can no longer truncate a registered set. Use `staging_store_path` for the
in-progress path — `segment_live_outputs` is the caller that needs it.

Image-owned + pop_type-neutral, exactly like `img_label_props_path`; a `labels` value_name can carry
SEVERAL files (base + nuc), so use `img.labels[vn]` directly when you need all of them.
"""
function img_labels_path(img::CciaImage, value_name::AbstractString="default";
                          version::Union{String,Nothing}=nothing)::String
    entry = get(img.labels, String(value_name), nothing)
    filenames = unversion_value(entry, version)
    filename = (isnothing(filenames) || isempty(filenames)) ? "$(value_name).zarr" : first(filenames)
    joinpath(img_labels_dir(img), filename)
end

"""
    img_label_files(img, value_name) -> Vector{Pair{String,String}}

A segmentation's DERIVED label files — every registered file after the base — as `suffix => path`,
on disk only. The suffix is the file's stem after the base file's stem and `_` (`cells_halo.zarr` →
`halo`, `labels_cyto.zarr` → `cyto`), else the whole stem; it is how the viewer names a file
(`/api/viewer/slab?files=`), so a client never sends a path. They carry the base's cell ids
(`docs/SEGMENTATION.md` → *Label type convention*, *Halo*). Empty for an unregistered value_name.
"""
function img_label_files(img::CciaImage, value_name::AbstractString)::Vector{Pair{String,String}}
    filenames = unversion_value(get(img.labels, String(value_name), nothing))
    (filenames isa AbstractVector && length(filenames) > 1) || return Pair{String,String}[]
    stem(f) = replace(String(f), r"\.zarr$" => "")
    base = stem(first(filenames)) * "_"
    out = Pair{String,String}[]
    for f in filenames[2:end]
        s = stem(f)
        suffix = startswith(s, base) && ncodeunits(s) > ncodeunits(base) ? String(chopprefix(s, base)) : s
        path = joinpath(img_labels_dir(img), String(f))
        isdir(path) && push!(out, suffix => path)
    end
    out
end

"""
    img_spatial_graph_path(img, suffix) -> String
    img_spatial_graph_suffixes(img)     -> Vector{String}

The spatial neighbour graph `spatialAnalysis.cellNeighbours` persists per run:
`{img._dir}/spatialGraph/{suffix}.h5ad`. The graph is POP-AGNOSTIC and pools across segmentations, so —
unlike labelProps — it is keyed by RUN suffix, not by value_name (a `{vn}.spatial.h5ad` next to the cell
table could not represent a cross-segmentation graph, which is why it was replaced). Discovery is by
listing the directory, the same convention as the `spatialStats/{suffix}.json` sidecars — no ccid.json
registration needed. Image-owned + pop_type-neutral, like `img_label_props_path`.
"""
img_spatial_graph_dir(img::CciaImage)::String = joinpath(img._dir, "spatialGraph")
img_spatial_graph_path(img::CciaImage, suffix::AbstractString)::String =
    joinpath(img_spatial_graph_dir(img), "$(suffix).h5ad")
function img_spatial_graph_suffixes(img::CciaImage)::Vector{String}
    d = img_spatial_graph_dir(img)
    isdir(d) || return String[]
    sort!(String[f[1:prevind(f, end, 5)] for f in readdir(d) if endswith(f, ".h5ad")])
end

"""
    img_stats_suffixes(img) -> Vector{String}

The interaction-stats runs on this image — the `statsSuffix` values already used
(`{img._dir}/spatialStats/{suffix}.json`). Listed from disk, the same convention as the neighbour
graphs above; no ccid.json registration.

`img_stats_dir`/`img_stats_path` own the path convention: the writer (`spatialAnalysis.neighbourStats`)
and the reader (`ai/spatial.jl`) both joined `"spatialStats"` inline, which is two places to keep in
step and was about to become three.
"""
img_stats_dir(img::CciaImage)::String = joinpath(img._dir, "spatialStats")
img_stats_path(img::CciaImage, suffix::AbstractString)::String =
    joinpath(img_stats_dir(img), "$(suffix).json")
function img_stats_suffixes(img::CciaImage)::Vector{String}
    d = img_stats_dir(img)
    isdir(d) || return String[]
    sort!(String[f[1:prevind(f, end, 5)] for f in readdir(d) if endswith(f, ".json")])
end

"""
    img_pattern_path(img, suffix) / img_pattern_suffixes(img)

Spatial-pattern runs (`spatialAnalysis.spatialPattern`): `{img._dir}/spatialPattern/{suffix}.json`, one
flat record per target population (docs/todo/SPATIAL_PATTERN_PLAN.md Decision 5). A directory of its
own, not `spatialStats/`: every `.json` there is read as an interaction run. Listed from disk like the
graphs and stats above; no ccid.json registration.
"""
img_pattern_dir(img::CciaImage)::String = joinpath(img._dir, "spatialPattern")
img_pattern_path(img::CciaImage, suffix::AbstractString)::String =
    joinpath(img_pattern_dir(img), "$(suffix).json")
function img_pattern_suffixes(img::CciaImage)::Vector{String}
    d = img_pattern_dir(img)
    isdir(d) || return String[]
    sort!(String[f[1:prevind(f, end, 5)] for f in readdir(d) if endswith(f, ".json")])
end

"""
    img_proximity_path(img, suffix) / img_proximity_suffixes(img)

Proximity-profile runs (`spatialAnalysis.proximityProfile`): `{img._dir}/proximity/{suffix}.json`, one
record per (population, distance band) around a structure. Listed from disk like the pattern runs
above; no ccid.json registration.
"""
img_proximity_dir(img::CciaImage)::String = joinpath(img._dir, "proximity")
img_proximity_path(img::CciaImage, suffix::AbstractString)::String =
    joinpath(img_proximity_dir(img), "$(suffix).json")
function img_proximity_suffixes(img::CciaImage)::Vector{String}
    d = img_proximity_dir(img)
    isdir(d) || return String[]
    sort!(String[f[1:prevind(f, end, 5)] for f in readdir(d) if endswith(f, ".json")])
end

"""
    img_region_edge_path(img, value_name, name) / img_region_edge_suffixes(img)

Region-edge runs (`spatialAnalysis.regionEdge`), saved per segmentation as their distances are:
`{img._dir}/regionEdges/{value_name}/{name}.json`, the region's boundary lines (native pixels, per frame
and plane) that the viewer and recordings draw (`region_edge_lines.jl`), and `{name}.h5`
(`img_region_edge_mask_path`), the shape itself on the grid it was measured on (`region_edge_shape`).
The per-cell distances live in the cell table. Listed from disk like the proximity runs above; no
ccid.json registration. A value name of `""` is the folder itself, where runs were saved before they were
kept per segmentation: such a file doesn't say whose it is (`region_edge_shape`).
"""
img_region_edge_dir(img::CciaImage, value_name::AbstractString = "")::String =
    isempty(value_name) ? joinpath(img._dir, "regionEdges") : joinpath(img._dir, "regionEdges", value_name)
img_region_edge_path(img::CciaImage, value_name::AbstractString, name::AbstractString)::String =
    joinpath(img_region_edge_dir(img, value_name), "$(name).json")
# the run's shape on its measuring grid, per frame (`region_edge_shape`; written by `region_edge_run.py`)
img_region_edge_mask_path(img::CciaImage, value_name::AbstractString, name::AbstractString)::String =
    joinpath(img_region_edge_dir(img, value_name), "$(name).h5")
# the folders region-edge runs are in: one per segmentation, plus `""`
function img_region_edge_folders(img::CciaImage)::Vector{String}
    d = img_region_edge_dir(img)
    isdir(d) || return String[]
    vcat("", filter(f -> isdir(joinpath(d, f)), readdir(d)))
end
function img_region_edge_suffixes(img::CciaImage)::Vector{String}
    sort!(unique(String[f[1:prevind(f, end, 5)] for vn in img_region_edge_folders(img)
                        for f in readdir(img_region_edge_dir(img, vn)) if endswith(f, ".json")]))
end

"""
    img_rois_path(img, suffix) / img_roi_reviews_path(img, suffix) / img_rois_suffixes(img)

ROI auto-discovery (`docs/todo/ROI_TRIAGE_PLAN.md`): the ROI SET a `spatialAnalysis.roiDiscovery`
run writes (`rois/{suffix}.json`, recomputable output) and the REVIEWS of it (`roiReviews/{suffix}.json`
— labels, notes and their history, written by `/api/rois/review`). Two directories on purpose
(Decision 6): a re-run replaces the set and never touches a review, and a review is user work that an
analysis reset keeps (`ANALYSIS_KEEP`), like the gates. Suffixes are listed from disk, as for stats.
"""
img_rois_dir(img::CciaImage)::String = joinpath(img._dir, "rois")
img_rois_path(img::CciaImage, suffix::AbstractString)::String =
    joinpath(img_rois_dir(img), "$(suffix).json")
img_roi_reviews_path(img::CciaImage, suffix::AbstractString)::String =
    joinpath(img._dir, "roiReviews", "$(suffix).json")
function img_rois_suffixes(img::CciaImage)::Vector{String}
    d = img_rois_dir(img)
    isdir(d) || return String[]
    sort!(String[f[1:prevind(f, end, 5)] for f in readdir(d) if endswith(f, ".json")])
end

"""
    img_cluster_suffixes(img[, value_name]; family = "clusters") -> Vector{String}

The clustering runs recorded for one segmentation — the `valueNameSuffix` values already used.
`family` is `"clusters"` (clustPops/clustTracks) or `"regions"` (clustRegions); a run of each can
share a suffix without clobbering, so they are listed separately.

**Image-owned accessor over the canonical sidecar reader, not a second reader.** The manifest
(`{props}.clustfeatures.json`) has three historical layouts and `_clustfeatures_suffixes`
(`gating/population_manager.jl`) is the one place that knows them — INVENTORY.md says so. What was
missing was an accessor hanging off the IMAGE, like the graph/track/branch ones, so a caller does not
have to know that a clustering run is addressed by a label-props path.

Unlike its siblings this is per **(image, value_name)**: a clustering belongs to a segmentation, not
to an image (VALUE_NAME_INPUT_PLAN → D6).
"""
function img_cluster_suffixes(img::CciaImage, value_name::AbstractString = "";
                              family::AbstractString = "clusters")::Vector{String}
    vn = isempty(value_name) ? resolve_value_name(img) : String(value_name)
    sort!(collect(_clustfeatures_suffixes(img_label_props_path(img, vn); family = family)))
end

# Generic value_name checks over a versioned property field (default `label_props` = the segmentations).
# It's just "does this versioned field carry this value_name" — reusable wherever a feature must know
# whether an image has a given value_name before acting on it (e.g. copying gating across images).
"""
    img_value_names(img::CciaImage; field = :label_props) -> Vector{String}

The value_names on an image for a versioned field — by default the segmentation names (the keys of the
`label_props` field). These are the `value_name`s you pass to `pop_df` / `label_props` / `track_props`.
"""
img_value_names(img::CciaImage; field::Symbol = :label_props)::Vector{String} =
    versioned_keys(getfield(img, field))
img_has_value_name(img::CciaImage, value_name::AbstractString; field::Symbol = :label_props)::Bool =
    String(value_name) in img_value_names(img; field = field)

"""
    resolve_value_name(img, value_name = nothing) -> String

The segmentation to act on: the caller's `value_name` when given, else the image's **active** one.
Every accessor that takes an optional `value_name` resolves it here.

This is the `defaultOnly = TRUE` half of R's `valueNames(x, valueType, defaultOnly)` on `cciaImage`;
`img_value_names` is the list half.

R took the field as a parameter (`x`) because in R **every** registry was versioned with an active
key. This port is narrower, and by *type* rather than by decision: `filepath`, `label_props` and
`imChannelNames` map to values that can carry an `_active` `String` entry (`filepath`/`label_props`
are `Dict{String,String}`; `im_channel_names` is `Dict{String,Union{Vector{String},String}}`), but
`labels` and `branch_labels` are `Dict{String,Vector{String}}` — a `String` active marker does not
fit the value type at all. So they carry no active pointer, and this resolver is `label_props`-only rather than
field-parameterised; a generic version would silently return `"default"` for them (or stringify a
vector). Today that works out because a segmentation's label store and props table share one
value_name, so `label_props`' pointer serves both, and branch labels — which can exist with no
`label_props` entry — are enumerated from disk by `img_branch_value_names` instead. Making `labels`
genuinely versioned would be a `ccid.json` shape change, not a refactor.

R's third parameter, `valueType`, has no counterpart on purpose. It regex-matched a `.cl`/`.branch`
**suffix** on the name (its own comment: *"TODO this should be better"*); the port replaced that with
separate registries — branch labels live in `branch_labels` and are enumerated from disk by
`img_branch_value_names` (see Decision 6 there for why that distinction is load-bearing).

Nine call sites used to spell this out inline as
`something(value_name, get(img.label_props, "_active", "default"))` — hardcoding both the `_active`
key and the `"default"` fallback that `VERSIONED_ACTIVE_KEY`/`VERSIONED_DEFAULT_VAL` exist to name,
and re-deriving `versioned_active` by hand. Image-owned and pop_type-neutral, so it lives here rather
than in gating, where most of the copies had accumulated.
"""
resolve_value_name(img::CciaImage, value_name = nothing)::String =
    something(value_name, versioned_active(img.label_props))

"""
    resolve_version(img, field, value_name = nothing) -> String

Companion to `resolve_value_name`, for the inner version axis. Returns the `version` string
(`v1`, `v2`, …) for the entry `img.<field>[value_name]`, falling back to `LATEST_DEFAULT_VAL`
(`v1`) on legacy bare-scalar entries. Pass `field` as one of `:filepath`, `:label_props`,
`:labels`, `:branch_labels`. Callers that need to pin a chain input to a concrete version at plan
time (D3) or record what version a run consumed use this; ordinary readers get the same value
implicitly through `img_*_path(...; version=nothing)`. See `docs/todo/VN_VERSIONING_PLAN.md`.
"""
function resolve_version(img::CciaImage, field::Symbol,
                         value_name::Union{AbstractString,Nothing} = nothing)::String
    vn = resolve_value_name(img, value_name)
    dict = getfield(img, field)
    entry = get(dict, vn, nothing)
    is_versioned_entry(entry) ? version_latest(entry) : LATEST_DEFAULT_VAL
end

# Per-track table suffix. A tracked segmentation gets a companion `.h5ad` holding ONE row per
# track (track measures in X/var, lineage in obs) alongside the per-cell labelProps. The double
# underscore keeps it distinct from a segmentation literally named "{x}_tracks" and marks the
# name as reserved (a user segmentation may not end in `__tracks`).
const TRACK_PROPS_SUFFIX = "__tracks"

"""
Absolute path to the per-track labelProps `.h5ad` for a value_name:
`labelProps/{value_name}__tracks.h5ad`. Written by `tracking.track_measures` (one row per
`track_id`; measures in X/var so they are gateable, lineage in obs). Distinct from the per-cell
`img_label_props_path` so the cell table stays normalised (no broadcast track columns).
"""
img_track_props_path(img::CciaImage, value_name::AbstractString="default")::String =
    joinpath(img_label_props_dir(img), "$(value_name)$(TRACK_PROPS_SUFFIX).h5ad")

"""
    img_track_value_names(img) -> Vector{String}

The value_names that have a per-track table, from the `{vn}__tracks.h5ad` sidecars on disk. Sorted;
empty when tracking never measured. The exact twin of `img_branch_value_names` — same directory, same
reserved-suffix convention.

**The sidecar is the source, not the run log.** "Has this image been tracked" cannot be answered from
`runLog` (a project migrated from the R version, or tracked before the run log existed, carries no
`tracking.*` entry at all while its tracks sit right there on disk), and `label_props` holds only the
per-CELL tables so it looks identical whether or not tracking ran. This is also STRICTLY stronger than
`is_tracked` (which only asks whether `track_id` reached obs): the sidecar means the track measures
landed, which is what every track-grained consumer — `track_props`, `clustTracks.cluster`, the
behaviour HMM — actually needs. Cheap enough for a payload: one `readdir`, no HDF5 open.
"""
function img_track_value_names(img::CciaImage)::Vector{String}
    dir = img_label_props_dir(img)
    isdir(dir) || return String[]
    suffix = TRACK_PROPS_SUFFIX * ".h5ad"
    sort!(String[String(chopsuffix(f, suffix)) for f in readdir(dir) if endswith(f, suffix)])
end

# Per-branch (skeleton) table suffix. A skeletonised segmentation gets a companion `.h5ad` holding
# ONE row per branch path (branch measures in X/var — length, tortuosity, branch-type; endpoints
# in obs). Lives beside the per-cell labelProps. Same double-underscore convention as tracks; the
# name `{x}__branch` is reserved. See docs/todo/BRANCHING_PLAN.md Decision 1.
const BRANCH_PROPS_SUFFIX = "__branch"

"""
Absolute path to the per-branch labelProps `.h5ad` for a value_name:
`labelProps/{value_name}__branch.h5ad`. Written by `segment.branching` (one row per skeleton
path). Distinct from the per-cell `img_label_props_path` so the cell table stays normalised (no
branch columns leak into cell tables), and from `img_track_props_path` so the branch pop type
routes to its own sidecar (docs/POPULATION.md).
"""
img_branch_props_path(img::CciaImage, value_name::AbstractString="default")::String =
    joinpath(img_label_props_dir(img), "$(value_name)$(BRANCH_PROPS_SUFFIX).h5ad")

"""
    img_branch_value_names(img) -> Vector{String}

The value_names that have a branch table, from the `{vn}__branch.h5ad` sidecars on disk. Sorted;
empty when branching never ran.

**These are NOT the `label_props` value_names**, and that difference is load-bearing. Branching
runs on a *segmentation* (`img.labels`), which need not have a per-cell measurement table — an SHG
collagen mask is skeletonised but never measured, so it appears in `labels` and `branch_labels`
while `label_props` holds only the measured cell segmentations. Enumerating branch populations
from `label_props` therefore finds nothing at all: it looks for `B__branch` / `T__branch` and
misses the `SHG__branch` that actually exists. A single image can carry several
(`SHG__branch` + `DCs__branch` — collagen and a dendritic-cell network, as in
`behaviourUbiTom3P.Rmd`), so this is the plural case, not an edge case.

The sidecar is the right source because it is exactly what `pop_df(img, "branch", …)` reads.
"""
function img_branch_value_names(img::CciaImage)::Vector{String}
    dir = img_label_props_dir(img)
    isdir(dir) || return String[]
    suffix = BRANCH_PROPS_SUFFIX * ".h5ad"
    sort!(String[String(chopsuffix(f, suffix)) for f in readdir(dir) if endswith(f, suffix)])
end

"""The image's branch-labels directory — `{proj}/1/{uid}/branchLabels`. Skeleton label zarrs live
here (mirrors the `labels/` directory for cell segmentations). Separate on-disk directory so the
generic `labels` scan never picks up branch label sets. See BRANCHING_PLAN.md Decision 6."""
img_branch_labels_dir(img::CciaImage)::String = joinpath(img._dir, "branchLabels")

"""
Absolute path to a branch labels zarr for a value_name — resolves the registered filename from
`img.branch_labels` (mirrors `img_labels_path`/`img_label_props_path`). Falls back to
`{value_name}.zarr` if the value_name isn't registered yet (write path).
"""
function img_branch_labels_path(img::CciaImage, value_name::AbstractString="default";
                                 version::Union{String,Nothing}=nothing)::String
    entry = get(img.branch_labels, String(value_name), nothing)
    filenames = unversion_value(entry, version)
    filename = (isnothing(filenames) || isempty(filenames)) ? "$(value_name).zarr" : first(filenames)
    joinpath(img_branch_labels_dir(img), filename)
end

"""True if a value_name uses one of the reserved suffixes (`__tracks`, `__branch`) — not allowed
for a user-created segmentation (each names a companion sidecar for `{base}`)."""
is_reserved_value_name(value_name::AbstractString) =
    endswith(String(value_name), TRACK_PROPS_SUFFIX) ||
    endswith(String(value_name), BRANCH_PROPS_SUFFIX)

# ── Channel names ──────────────────────────────────────────────────────────────

"""
Set channel names, validating against SizeC from OME metadata.
Stored as a top-level versioned field (`imChannelNames`) — the same on-disk
convention used by tasks and the API — so `versioned_get_field`/`versioned_set_field!`
readers see them. value_name allows storing multiple sets (e.g. per population).
"""
function set_channel_names!(img::CciaImage, names::Vector{String};
                             value_name::String="default",
                             check_length::Bool=true)::CciaImage
    if check_length
        size_c = something(meta_int(img.meta, "SizeC"), 0)
        if size_c > 0 && length(names) != size_c
            error("Expected $size_c channel names (SizeC), got $(length(names))")
        end
    end
    versioned_set!(img.im_channel_names,
                   unique_channel_names(names; fallback = acquisition_channel_names(img.meta)), value_name)
    img
end

"""
    unique_channel_names(names; fallback = String[]) -> Vector{String}

Every channel a name, and no two the same. Channels are looked up BY NAME everywhere — the viewer's
per-channel contrast/colour in a view state, gating columns, task params — so a blank or repeated
name makes two channels one.

A blank takes the image's own name for that channel when it has one (`fallback`, by channel —
`acquisition_channel_names`), else `CH<n>`, 1-based: bioformats2raw's own label, so an unnamed
channel lines up with the same channel of a store labelled that way rather than with the next one
(the name resolver compares case-insensitively — a 0-based `Ch1` would be another image's `CH1`,
a different channel). A fallback also never lands on a real name in another case. A real name repeated
EXACTLY gets `_2`, `_3`, … — names differing only in case (`CD4` / `cd4`) are left alone: the resolver
reports those as ambiguous rather than picking one, and renaming one would pick for it.
Real names are placed first and the first holder of each keeps it, so a filled-in blank never takes a
name a later channel already has — a lookup that resolved before still resolves to the same channel.
"""
function unique_channel_names(names::AbstractVector;
                              fallback::AbstractVector = String[])::Vector{String}
    clean(x) = String(strip(string(something(x, ""))))
    given = [clean(n) for n in names]
    out = fill("", length(given)); exact = Set{String}(); folded = Set{String}()
    claim!(i, base, taken, key) = begin
        name = base; k = 2
        while key(name) in taken
            name = "$(base)_$k"; k += 1
        end
        out[i] = name; push!(exact, name); push!(folded, lowercase(name))
    end
    for (i, n) in enumerate(given)          # real names first: their holders keep them
        isempty(n) || claim!(i, n, exact, identity)
    end
    for (i, n) in enumerate(given)          # then the blanks, around them in any case
        isempty(n) || continue
        fb = i <= length(fallback) ? clean(fallback[i]) : ""
        claim!(i, isempty(fb) ? "CH$i" : fb, folded, lowercase)
    end
    out
end

"""
    acquisition_channel_names(meta) -> Vector{String}

The channel names the source file's acquisition settings give (`meta["acquisition"]["channels"]`,
placed by their 1-based `order`), `""` where it names none. What `unique_channel_names` falls back
to for a channel the store left unlabelled — a .lif's Blue/Green/Red when its OME labels are blank.
"""
function acquisition_channel_names(meta)::Vector{String}
    _g(d, k) = d isa AbstractDict ? get(d, k, get(d, Symbol(k), nothing)) : nothing
    chs = _g(_g(meta, "acquisition"), "channels")
    chs isa AbstractVector || return String[]
    out = String[]
    for c in chs
        o = _g(c, "order"); nm = _g(c, "name")
        (o isa Real && o >= 1 && nm isa AbstractString) || continue
        i = Int(o)
        length(out) < i && append!(out, fill("", i - length(out)))
        out[i] = String(nm)
    end
    out
end

"""
Return channel names for a value_name (defaults to the active version). Channel names are
often stored only under a base version (e.g. `default`) while labelProps use other value_names
(e.g. `B`), so an explicit value_name with no own entry falls back to the active version.
"""
function channel_names(img::CciaImage; value_name=nothing)::Union{Vector{String},Nothing}
    isempty(img.im_channel_names) && return nothing
    _versioned_channel_names(img.im_channel_names, value_name; meta = img.meta)
end

# The one lookup behind both `channel_names` (a loaded image) and `ccid_channel_names` (a raw
# ccid.json dict): the version's own names, else the active version's (`nothing` → active). Two
# copies of this rule once disagreed — the raw one had no fallback — so a handler could report
# "(none registered)" for a channel the picker was listing.
# Names stored before `unique_channel_names` was the rule (blank / repeated) are repaired here, on read,
# from the image's `meta` — so every reader sees what an import today would have written.
function _versioned_channel_names(d::AbstractDict, value_name; meta = nothing)::Union{Vector{String},Nothing}
    v = versioned_get(d, value_name)
    isnothing(v) && !isnothing(value_name) && (v = versioned_get(d, nothing))
    v isa AbstractVector ? _read_channel_names(v, meta) : nothing
end

# Stored names as every reader sees them: legacy placeholders dropped, then blanks/repeats repaired.
function _read_channel_names(v::AbstractVector, meta)::Vector{String}
    acq = acquisition_channel_names(meta)
    kept = drop_legacy_channel_placeholders(v; acquisition = acq)
    # a dropped placeholder's spelling still sits in picks saved on this image or its legacy siblings
    # (`Ch1` = channel 1), so no channel may take a `Ch<n>` back from the acquisition settings exactly
    # (ZEN names channel 0 `Ch1`): a dropped channel never does, nor any channel a dropped spelling's.
    # It gets `CH<i>`, which the resolver refuses for a saved `Ch1` (`_legacy_placeholder_shift`)
    was_dropped(i) = kept[i] == "" && v[i] isa AbstractString && !isempty(v[i])
    dropped = Set(String(v[i]) for i in eachindex(v) if was_dropped(i))
    fb = [n in dropped || (i <= length(v) && was_dropped(i) && occursin(r"^Ch\d+$", n)) ? "" : n
          for (i, n) in enumerate(acq)]
    unique_channel_names(kept; fallback = fb)
end

"""
    drop_legacy_channel_placeholders(names; acquisition = String[]) -> Vector

`names` with the omezarr reader's OLD default for an unlabelled channel blanked: the name at 1-based
position `i` that is exactly `"Ch\$(i-1)"` (0-based). The read then names that channel as an import
today would (`unique_channel_names`: the acquisition name, else `CH<i>`).

Identified by provenance — the old default's exact spelling AT its 0-based position — not by spelling
alone: Zeiss ZEN names channel 0 `Ch1`, bioformats2raw `CH1`, and the resolver compares names
case-insensitively, so a kept legacy `Ch1` (channel 1) would silently resolve to another image's
channel 0. A name the acquisition settings give that same channel is real (a ZEN `ChS1, Ch1`
pair keeps its `Ch1`), and so is any name not at its legacy position (`["Ch1", "Ch2"]` from ZEN). A
list holding another ZEN detector name (`ChS1`, `ChA`, a `Ch<n>` off its legacy position) is ZEN's
own naming throughout, so its `Ch1, Ch2` stay real even with no acquisition settings to say so — the old
reader never wrote a `Ch…` name other than its placeholders.
"""
function drop_legacy_channel_placeholders(names::AbstractVector;
                                          acquisition::AbstractVector = String[])
    out = collect(Any, names)
    zen = any(enumerate(out)) do (i, n)
        # a detector name — `ChS1`, `ChA`, `Ch3` — not any word that starts so (`Cherry`, `ChR2`)
        n isa AbstractString && occursin(r"^Ch(?:S\d+|[A-Z]|\d+)$", n) && String(n) != "Ch$(i - 1)"
    end
    zen && return out
    for (i, n) in enumerate(out)
        n isa AbstractString || continue
        String(n) == "Ch$(i - 1)" || continue
        i <= length(acquisition) && String(acquisition[i]) == String(n) && continue
        out[i] = ""
    end
    out
end

# ── Channel name → 0-based index ──────────────────────────────────────────────
#
# THE ONE resolver for "a `channelSelection` param holds names; Python wants indices". Six task
# handlers had hand-rolled `findfirst(==(String(ch)), ch_names)` — `cellpose_correct`, `drift_correct`,
# `af_correct` (twice), `segment/cellpose`, `segment/branching` — and they had drifted into three
# different behaviours, every one of them silently wrong:
#
#   * an already-resolved INDEX crashed four of them (`String(::Int64)` → MethodError), because a REPL
#     caller, a test, or a re-translated chain dict hands back what the first pass produced;
#   * an unmatched NAME was silently DROPPED by five — so a stale name in a saved chain quietly
#     segmented on the wrong channels, or on none;
#   * and `drift_correct` silently fell back to index 0, which on a resonance-scanner movie means
#     registering the whole timelapse against SHG at 99.5% zeros. Measured on `zolIMa/2h06xA`: the
#     reference channel is worth ~2x in shift jitter (Y sd 1.86 px on CD169-Kat vs 0.93 on mem-TOM),
#     so picking it by accident is not a small error.
#
# So: idempotent on integers, and an unmatched name RAISES with the available names. That is a
# deliberate behaviour change from silent-drop — a channel the user named and we could not find is
# not a thing to guess about. The Python counterpart is `script_utils.channel_indices`, which catches
# the mirror-image failure (a NAME arriving where an index was due, i.e. this never ran).

"""
    channel_index(ch, ch_names; what="channel") -> Int

Resolve one channel to its **0-based** index. `ch` may be a name (looked up in `ch_names`) or an
already-resolved `Integer`, which passes through — so translating twice is a no-op.

Raises when a name is not among `ch_names`, naming what was available.
"""
function channel_index(ch, ch_names::AbstractVector{<:AbstractString};
                       what::AbstractString = "channel")::Int
    ch isa Integer && return Int(ch)
    name = String(ch)
    idx = findfirst(==(name), ch_names)
    if isnothing(idx)
        # Case-only differences are the common real cause and the match stays EXACT anyway: two images
        # from the same experiment shipped `mem-TOM` and `mem-Tom`, so a chain built on one would fail
        # on the other. Naming the near match makes that a five-second fix instead of a puzzle — but it
        # is a hint, not a silent coercion. Guessing which channel was meant is what this resolver exists
        # to stop doing.
        near = findfirst(n -> lowercase(n) == lowercase(name), ch_names)
        # …except `Ch<n>`: the old reader's 0-based placeholder (`Ch1` = channel 1, now `CH2` —
        # `drop_legacy_channel_placeholders`) or ZEN's 1-based name (`Ch1` = channel 0). The string can't
        # say which, so name both rather than steer to the case twin, which is only right for ZEN
        old = match(r"^Ch(\d+)$", name)
        n = isnothing(old) ? 0 : parse(Int, old[1])
        hint = if n >= 1 && n + 1 <= length(ch_names)
            ". '$name' is either an old 0-based name for channel $n (now '$(ch_names[n + 1])') or " *
            "Zeiss's name for channel $(n - 1) (now '$(ch_names[n])') — pick the one it meant"
        elseif name == "Ch0" && !isempty(ch_names)
            ". 'Ch0' is an old 0-based name for channel 0, now '$(ch_names[1])'"
        elseif !isnothing(near)
            ". Did you mean '$(ch_names[near])'? (differs only in case)"
        else
            ""
        end
        error("$what: no channel named '$name' in this image. Available: " *
              (isempty(ch_names) ? "(none registered)" : join(ch_names, ", ")) * hint *
              ". Channel names are per image version — a saved chain may name a channel this version " *
              "does not have.")
    end
    idx - 1
end

"""
    channel_indices(chs, ch_names; what="channels", unique_only=true) -> Vector{Int}

`channel_index` over a collection, preserving order. Deduplicates by default: a channel named twice
would otherwise be counted twice, which for the AF weight squares its term into the denominator a
second time. Pass `unique_only=false` where multiplicity is meaningful.

A `nothing` or empty input gives `Int[]` — "no channels selected" is a legitimate state that each
task judges for itself (branching only needs `fibreChannels` for `anisotropySource="channel"`).
"""
function channel_indices(chs, ch_names::AbstractVector{<:AbstractString};
                         what::AbstractString = "channels",
                         unique_only::Bool = true)::Vector{Int}
    isnothing(chs) && return Int[]
    seq = chs isa AbstractVector ? chs : [chs]
    out = Int[channel_index(c, ch_names; what = what) for c in seq]
    unique_only ? unique(out) : out
end

"""
    ccid_channel_names(raw, value_name=VERSIONED_DEFAULT_VAL) -> Vector{String}

Channel names straight off a `ccid.json` dict, for a task handler that has `raw` rather than a loaded
`CciaImage` — the same lookup as `channel_names(img; value_name)`, fallback to the active version
included, so a handler and the picker (fed by `channel_names`) cannot disagree. `nothing` for
`value_name` means the ACTIVE version (what `segment/branching` wants — a corrected image with
renamed channels). Empty, not `nothing`, when none are registered.
"""
function ccid_channel_names(raw::AbstractDict,
                            value_name = VERSIONED_DEFAULT_VAL)::Vector{String}
    d = get(raw, "imChannelNames", get(raw, :imChannelNames, nothing))   # JSON3 may give Symbol keys
    meta = get(raw, "meta", get(raw, :meta, nothing))
    d isa AbstractVector && return _read_channel_names(d, meta)          # legacy: unversioned list
    d isa AbstractDict || return String[]
    something(_versioned_channel_names(d, value_name; meta = meta), String[])
end

"""
    inherited_channel_names(raw) -> Union{Vector{String},Nothing}

The names an image derived from `raw` (a projection, resample, crop, bin) is given: the source's names
as READ (`ccid_channel_names`, repaired from its acquisition settings), not as stored — a derived image
need not carry those settings over, so stored blanks would read as `CH<n>` on it while its source reads
them as `Blue`, and a pick on one would not resolve on the other. `nothing` when the source has none.
"""
function inherited_channel_names(raw::AbstractDict)::Union{Vector{String},Nothing}
    n = ccid_channel_names(raw)
    isempty(n) ? nothing : n
end

# ── State file — the object owns its own path ─────────────────────────────────
# Ported from the old R `reactivePersistentObject.R`, where the state file was private to the object
# (`private$getStateFile()`) and everything — save, load, and the `.lock` — derived from it. That
# encapsulation was lost in the port: 20+ call sites each re-derived `joinpath(obj._dir, STATE_FILENAME)`
# and threaded the string around, and `_lock_path` invented its OWN name (`.cecelia.lock`) instead of
# deriving from the state file, which is why per-image locking had no mechanism to hang off.
#
# So: ask for the state file, never build the path. `state_file` is the single derivation — one generic
# with a method per form a caller actually has (loaded object / metadata dir / project dir + uid), so
# the API layer answering from raw uids uses the same helper rather than re-spelling `1/` + the
# filename. The lockfile is `state_file(obj) * ".lock"`, exactly as in R. `STATE_FILENAME` is exported
# only so an out-of-tree caller can recognise the file; in-tree, call `state_file`.
const STATE_FILENAME = "ccid.json"

"""
    obj_meta_dir(proj_dir, obj_uid) -> String

An object's metadata directory — `{proj_dir}/1/{obj_uid}/`. The `1/` (metadata) vs `0/` (image data)
split is layout knowledge that belongs here, next to its `0/` counterpart `img_zero_dir`, not spelled
out at each call site.
"""
obj_meta_dir(proj_dir::AbstractString, obj_uid::AbstractString)::String =
    joinpath(proj_dir, "1", obj_uid)

"""
    obj_zero_dir(proj_dir, obj_uid) -> String

An image's data directory — `{proj_dir}/0/{obj_uid}/` — by uid, for an image not loaded yet (the
output of a task that makes a new image). A loaded image asks `img_zero_dir(img)`.
"""
obj_zero_dir(proj_dir::AbstractString, obj_uid::AbstractString)::String =
    joinpath(proj_dir, "0", obj_uid)

"""
    state_file(obj)                  -> String   # a loaded image / set / project
    state_file(meta_dir)             -> String   # a metadata dir already in hand
    state_file(proj_dir, obj_uid)    -> String   # by uid, without loading the object

Absolute path of an object's persisted state — `ccid.json` for an image/set, `project.json` for a
project. THE way to locate it, in whichever form the caller has: never join the filename or the `1/`
segment yourself.

The object form is preferred where an object is loaded (the R `getStateFile` encapsulation); the uid
form exists because the API layer routinely answers a request from raw uids without paying to load
the object.
"""
state_file(img::CciaImage)::String = joinpath(img._dir, STATE_FILENAME)
state_file(meta_dir::AbstractString)::String = joinpath(meta_dir, STATE_FILENAME)
state_file(proj_dir::AbstractString, obj_uid::AbstractString)::String =
    state_file(obj_meta_dir(proj_dir, obj_uid))

function save!(img::CciaImage)
    d = Dict{String,Any}(
        "class"          => "CciaImage",
        "uid"            => img.uid,
        "name"           => img.name,
        "status"         => string(img.status),
        "filepath"       => img.filepath,
        "labels"         => img.labels,
        "branch_labels"  => img.branch_labels,
        "label_props"    => img.label_props,
        "imChannelNames" => img.im_channel_names,
        "attr"           => img.attr,
        "meta"           => img.meta,
        "included"       => img.included,
        "note"           => img.note,
        "rating"         => string(img.rating),
    )
    write_json_atomic(state_file(img), d)
end

# ── Per-task param memory (funParams) ───────────────────────────────────────────
# Mirrors the old R `saveModuleFunParams`/`moduleFunParams`: the last-used params for a task are
# remembered in the object's ccid.json under `meta["funParams"][fun_name]`. At dispatch, whatever the
# run's outcome, they are saved to each processed IMAGE AND to the SET (the shared last-used
# default); the module-page form is populated image → set → task-defaults. A FORM DEFAULT, not a
# record: a failed run's params land here too. What produced an output is the run log's latest
# `done` run (`run_log_params_for_output`).
#
# This is a targeted read-modify-write of ccid.json (same idiom a task uses to register its output
# filepath) rather than load-object → save! — deliberately **dir-based** so remembering a param blob
# on the set never has to load all of the set's images (`save!(::CciaSet)` cascades to every child).
const FUN_PARAMS_META_KEY = "funParams"

# Params remembered PER OUTPUT NAME, alongside (never instead of) the flat last-run blob above.
#
# One blob per task is wrong the moment a task is run twice under different names: segmenting `Tcell`
# and then `Neutrophil` left the form showing the Neutrophil settings, so re-running Tcell meant
# re-entering every model parameter by hand. That is the problem this exists for.
#
# A SEPARATE meta key rather than nesting inside `funParams[fun]`, because the two answer different
# questions and mixing them would make the flat blob ambiguous — is a key a param, or a name? Old
# entries keep working untouched and there is no migration: a task/name pair with nothing banked falls
# back to the flat blob, which is exactly today's behaviour.
const FUN_PARAMS_BY_NAME_META_KEY = "funParamsByName"

# The readers (`read_module_fun_params`, `read_module_fun_params_by_name`) live in run_params_lookup.jl:
# a name with nothing banked falls back to the run log, which resolves names off the task specs.

function _read_meta(ccid_dir::String)
    path = state_file(ccid_dir)
    isfile(path) || return nothing
    meta = get(JSON3.read(read(path, String), Dict{String,Any}), "meta", nothing)
    meta isa AbstractDict ? meta : nothing
end

# one level of `{key => Dict}` lookup, String-keyed (JSON3 hands back Symbols — CLAUDE.md)
function _fun_params_entry(bag, key)::Union{Dict{String,Any},Nothing}
    v = bag isa AbstractDict ? get(bag, key, nothing) : nothing
    v isa AbstractDict ? Dict{String,Any}(String(k) => vv for (k, vv) in v) : nothing
end

"""
    write_module_fun_params!(ccid_dir, fun, params; value_name = "")

Remember `params` as the last-used params for task `fun` in `<ccid_dir>/ccid.json`, preserving every
other field. No-op if the file is absent.

Writes the flat blob (`meta["funParams"][fun]`) ALWAYS, and additionally under the output name when
one is given (`meta["funParamsByName"][fun][name]`). Both, deliberately: the flat one is what a NEW
name falls back to, so it has to keep tracking the most recent run whatever it was called.
"""
function write_module_fun_params!(ccid_dir::String, fun::String, params::AbstractDict;
                                  value_name::AbstractString = "")
    path = state_file(ccid_dir)
    isfile(path) || return nothing
    raw  = Dict{String,Any}(String(k) => v for (k, v) in JSON3.read(read(path, String), Dict{String,Any}))
    meta = Dict{String,Any}(String(k) => v for (k, v) in get(raw, "meta", Dict{String,Any}()))
    clean = Dict{String,Any}(String(k) => v for (k, v) in params)

    fp = Dict{String,Any}(String(k) => v for (k, v) in get(meta, FUN_PARAMS_META_KEY, Dict{String,Any}()))
    fp[fun] = clean
    meta[FUN_PARAMS_META_KEY] = fp

    if !isempty(value_name)
        byn = Dict{String,Any}(String(k) => v
                               for (k, v) in get(meta, FUN_PARAMS_BY_NAME_META_KEY, Dict{String,Any}()))
        per_fun = Dict{String,Any}(String(k) => v
                                   for (k, v) in get(byn, fun, Dict{String,Any}()))
        per_fun[String(value_name)] = clean
        byn[fun] = per_fun
        meta[FUN_PARAMS_BY_NAME_META_KEY] = byn
    end

    raw["meta"] = meta
    write_json_atomic(path, raw)
    nothing
end

"""
Physical pixel sizes for the image, read from `img.meta`.
Returns `(pixel_res, time_step)` where `pixel_res` is a `Vector{Float64}` of µm/px per
spatial axis in skimage order (z, y, x for 3-D), and `time_step` is **minutes/frame** — both
converted from the stored unit (`PhysicalSizeUnit`/`PhysicalSize{X,Y,Z}Unit`, `TimeIncrementUnit`).
Mirrors `cciaImage\$omeXMLPixelRes()` / `omeXMLTimelapseInfo()` from the old R version — which
reports the interval in minutes (`TimeIncrement / 60`), so track speed comes out in **µm/min**
(the celltrackR / T-cell convention, ~10 µm/min) rather than µm/s.

The values are persisted into `meta` at import time (the omezarr import reads them from the
OME-XML via `ome_types`/`dim_utils`); this accessor is pure-Julia and does no Python/XML I/O.
Any axis (or the time step) absent from `meta` falls back to `1.0`, which nothing downstream
can tell from a recorded 1 µm: with no Z size alone, every 3D distance is distorted (`img_defaulted_scale`).
"""
function img_physical_sizes(img::CciaImage)::Tuple{Vector{Float64}, Float64}
    m = img.meta
    getf(key) = begin
        v = get(m, key, nothing)
        (isnothing(v) || v == "") ? 1.0 : something(tryparse_f64(v), 1.0)
    end
    # The stored value is in the stored unit: a pixel size in nm or a frame interval in ms read as
    # µm / s makes every speed and distance 1000× off with no signal. Convert by the unit; an absent
    # unit keeps the historical assumption (µm, s), and an unknown one is left as-is and flagged by
    # `metadata_qc_findings`.
    lf(axis) = something(length_unit_um(_meta_axis_length_unit(m, axis)), 1.0)
    sx = getf("PhysicalSizeX") * lf("X")
    sy = getf("PhysicalSizeY") * lf("Y")
    sz = getf("PhysicalSizeZ") * lf("Z")
    # Report minutes/frame so speed is µm/min, matching the old R omeXMLTimelapseInfo.
    # Absent/blank → 1.0 min/frame fallback (parity with R interval=1).
    tiv = get(m, "TimeIncrement", nothing)
    secs = something(time_unit_seconds(get(m, "TimeIncrementUnit", nothing)), 1.0)
    ts = (isnothing(tiv) || tiv == "") ? 1.0 : something(tryparse_f64(tiv), 60.0) * secs / 60.0
    ([sz, sy, sx], ts)   # skimage order: z, y, x
end

"""
    frames_in(minutes, time_step) -> Int

Whole frame intervals that fit in `minutes` at `time_step` min/frame — rounded DOWN (`0` when none
fits, or when `time_step` is not positive). The one minutes→frames rule: the tracklet window
(`window_span`) and every time param (`time_param_frames`, tasks/task/time_params.jl) use it.
"""
frames_in(minutes::Real, time_step::Real)::Int =
    time_step > 0 && minutes > 0 ? floor(Int, minutes / time_step + 1e-9) : 0

# Unit name → factor to the unit the measures are reported in. Both the NGFF names the import writes
# ("micrometer", "second") and the OME-XML abbreviations ("µm", "ms") appear in `meta`.
const _LENGTH_UNIT_UM = Dict(
    "µm" => 1.0, "um" => 1.0, "micrometer" => 1.0, "micrometre" => 1.0, "micron" => 1.0, "microns" => 1.0,
    "nm" => 1e-3, "nanometer" => 1e-3, "nanometre" => 1e-3, "mm" => 1e3, "millimeter" => 1e3, "millimetre" => 1e3)
const _TIME_UNIT_S = Dict(
    "s" => 1.0, "sec" => 1.0, "second" => 1.0, "ms" => 1e-3, "millisecond" => 1e-3,
    "min" => 60.0, "minute" => 60.0, "h" => 3600.0, "hour" => 3600.0)

_unit_key(u) = (u === nothing || u == "") ? nothing : lowercase(strip(String(u)))

"""`length_unit_um(unit)` → µm per `unit`; `1.0` when no unit is recorded; `nothing` when it isn't one we know."""
length_unit_um(u) = (k = _unit_key(u); k === nothing ? 1.0 : get(_LENGTH_UNIT_UM, k, nothing))

"""`time_unit_seconds(unit)` → seconds per `unit`; `1.0` when no unit is recorded; `nothing` when unknown."""
time_unit_seconds(u) = (k = _unit_key(u); k === nothing ? 1.0 : get(_TIME_UNIT_S, k, nothing))

# Per-axis length units: present only for an axis the reader couldn't convert into the shared unit.
# A writer that copies an axis's PhysicalSize* copies these too, or the value is read in the wrong unit.
const AXIS_UNIT_META_KEYS = ("PhysicalSizeXUnit", "PhysicalSizeYUnit", "PhysicalSizeZUnit")
# Set by the import when the source TIFF's XY scale has no unit and Bio-Formats labelled it µm
# anyway; cleared by a calibration edit. `metadata_qc_findings` then treats the unit as missing.
const PIXEL_UNIT_ASSUMED_KEY = "PhysicalSizeUnitAssumed"
# Every key that qualifies a stored size's unit: copy these WITH `PhysicalSize*` whenever a derived
# image inherits its calibration, or the copy's sizes read in the wrong (or an unflagged) unit.
const CALIBRATION_UNIT_META_KEYS = (AXIS_UNIT_META_KEYS..., PIXEL_UNIT_ASSUMED_KEY)

# a per-axis unit (PhysicalSizeXUnit) when the meta has one, else the shared PhysicalSizeUnit
_meta_axis_length_unit(m, axis) = something(get(m, "PhysicalSize$(axis)Unit", nothing), get(m, "PhysicalSizeUnit", nothing), Some(nothing))

# Two length-unit names for the same unit: same name, or both known with the same µm factor.
_same_length_unit(a, b) = _unit_key(a) == _unit_key(b) ||
    (fa = length_unit_um(a); fb = length_unit_um(b); !isnothing(fa) && fa == fb)

# Whether a ratio of two axes' sizes means anything: both units convert to µm, or both are the same
# unit. An unknown factor read as 1 makes a ratio between different units off by that factor.
function _axes_um_comparable(m, a, b)
    ua, ub = _meta_axis_length_unit(m, a), _meta_axis_length_unit(m, b)
    !(isnothing(length_unit_um(ua)) || isnothing(length_unit_um(ub))) || _unit_key(ua) == _unit_key(ub)
end

"""
    img_is_calibrated(img) -> Bool

Whether the image carries a real physical pixel size (`PhysicalSizeX` **and** `PhysicalSizeY` present
and > 0, with a unit the source really recorded). `PhysicalSizeZ` is not required — a 2D image
legitimately has none. A size whose unit the import only assumed (`PIXEL_UNIT_ASSUMED_KEY`: a TIFF
with ResolutionUnit NONE, its number labelled µm by Bio-Formats) is not calibrated — that number is
pixels per pixel, the case this gate exists to stop; a calibration edit clears the mark.

The companion to `img_physical_sizes`, which defaults a missing axis to `1.0`. That default is deliberately indistinguishable from a genuine 1 µm/px, so any
consumer that *reports* µm (rather than just computing) needs this to tell "uncalibrated" from
"calibrated at 1.0" — `pop_df(…; centroids = :physical)` uses it to warn instead of relabelling pixels
as microns. (`api_images_meta_get` keeps the same distinction for the UI by reading `meta` raw.)
"""
img_is_calibrated(img::CciaImage)::Bool =
    img_xy_size_recorded(img) && get(img.meta, PIXEL_UNIT_ASSUMED_KEY, false) !== true

"""`PhysicalSizeX` and `PhysicalSizeY` present and > 0, whatever their unit — `img_is_calibrated` minus the
assumed-unit rule. For a reader that must keep using an assumed scale something was already built on
(a gating map drawn in µm), never to decide whether µm may be used."""
img_xy_size_recorded(img::CciaImage)::Bool =
    _meta_positive(img, "PhysicalSizeX") && _meta_positive(img, "PhysicalSizeY")

"""One `meta` key, present and parseable and > 0. The definition of "recorded" for a scale — a
blank, an unparseable string and a zero are the same thing here, and 0 µm/px is not a measurement."""
function _meta_positive(img::CciaImage, key::AbstractString)::Bool
    v = get(img.meta, key, nothing)
    (isnothing(v) || v == "") && return false
    p = tryparse_f64(v)
    !isnothing(p) && p > 0
end

"""
    img_scale_axes(img) -> Set{Symbol}

Which physical scales the image actually RECORDS — a subset of `{:XY, :Z, :T}`. `:XY` needs both
`PhysicalSizeX` and `PhysicalSizeY` (i.e. [`img_is_calibrated`](@ref)), `:Z` needs `PhysicalSizeZ`,
`:T` needs `TimeIncrement`.

The companion to [`img_axes`](@ref), and the canonical predicate for the task gate's `requires.scale`
(see `task_applies` in `tasks/task.jl`) — as with axes, don't hand-roll the `meta` lookup in a task.

**Recorded, not required.** This says what the file carries; whether the absence MATTERS is the
task's declaration and depends on the image's own axes — a 2D image needs no `:Z` scale and a static
one needs no `:T`. `task_missing_scale` does that intersection.

Why it is a gate at all: `img_physical_sizes` falls back to `1.0` for anything absent, and that
default is deliberately indistinguishable from a genuine 1 µm/px — so a task computing in µm on an
uncalibrated image produces numbers that look like microns and are pixels. The user-facing fix is the
metadata editor; the gate is what sends them there instead of letting the run happen.
"""
function img_scale_axes(img::CciaImage)::Set{Symbol}
    out = Set{Symbol}()
    img_is_calibrated(img) && push!(out, :XY)
    _meta_positive(img, "PhysicalSizeZ") && push!(out, :Z)
    _meta_positive(img, "TimeIncrement") && push!(out, :T)
    out
end

"""
    img_defaulted_scale(img, need::Set{Symbol}) -> Dict{String,String}

Which scales a run needing `need` (a task's `requires.scale`, codes `:XY`/`:Z`/`:T`) will compute with
something other than a recorded value — axis (`"xy"`/`"z"`/`"t"`) → `"missing"` (no value), `"invalid"`
(a value `img_scale_axes` does not accept: zero, negative, unparseable) or `"unknownUnit"` (a unit the
converter does not know, so the number is used as if in µm / seconds). Empty = nothing assumed. What the
run then actually USES is `img_physical_sizes`'s answer — see `run_scale_defaults`.

The gate (`task_missing_scale`) blocks a missing DECLARED scale, so on a run that got past it this
reports what the gate does not cover, without blocking: a 3D image's z step (no task declares `:Z`,
and every spatial task on a z-stack computes with one) and a unit the converter does not know. Only
axes the image carries count — a 2D image assumes no z, a static one no interval. An absent unit is
not reported: OME defines it as µm / s, which is what `img_physical_sizes` reads it as.
"""
function img_defaulted_scale(img::CciaImage, need::Set{Symbol})::Dict{String,String}
    out = Dict{String,String}()
    isempty(need) && return out
    m, axes, have = img.meta, img_axes(img), img_scale_axes(img)
    absent(keys...) = any(k -> (v = get(m, k, nothing); isnothing(v) || v == ""), keys)
    # recorded and positive yet not `have`: only an assumed unit (`img_is_calibrated`) — used as µm
    bad(keys...) = absent(keys...) ? "missing" :
                   all(k -> _meta_positive(img, k), keys) ? "unknownUnit" : "invalid"
    if :XY ∈ need || :Z ∈ need
        if :XY ∉ have
            out["xy"] = bad("PhysicalSizeX", "PhysicalSizeY")
        elseif any(a -> length_unit_um(_meta_axis_length_unit(m, a)) === nothing, ("X", "Y"))
            out["xy"] = "unknownUnit"
        end
        if :Z ∈ axes
            if :Z ∉ have
                out["z"] = bad("PhysicalSizeZ")
            elseif length_unit_um(_meta_axis_length_unit(m, "Z")) === nothing
                out["z"] = "unknownUnit"
            end
        end
    end
    if :T ∈ need && :T ∈ axes
        if :T ∉ have
            out["t"] = bad("TimeIncrement")
        elseif time_unit_seconds(get(m, "TimeIncrementUnit", nothing)) === nothing
            out["t"] = "unknownUnit"
        end
    end
    out
end

"""
    run_scale_defaults(img, need) -> Dict{String,Any}

`img_defaulted_scale` with the value the run will really compute with beside each reason —
`{axis: {"reason", "used"}}`, `used` from `img_physical_sizes` (µm/px for xy — x; z; min/frame for t).
Not always 1.0: a missing z with a nm unit is 0.001 µm, a zero stays 0. This is what the scheduler
records, so the record names the number the result was made with.
"""
function run_scale_defaults(img::CciaImage, need::Set{Symbol})::Dict{String,Any}
    d = img_defaulted_scale(img, need)
    isempty(d) && return Dict{String,Any}()
    u = run_scale_used(img)
    used = Dict("xy" => u["x"], "z" => u["z"], "t" => u["t"])
    Dict{String,Any}(ax => Dict{String,Any}("reason" => r, "used" => used[ax]) for (ax, r) in d)
end

"""
    run_scale_used(img) -> Dict{String,Any}

The scale a run on `img` computes with — `img_physical_sizes`'s answer as `{x, y, z (µm), t (min/frame)}`,
recorded or defaulted alike. Stamped on every run-log entry's `env.scale`, so chain reuse
(`tasks/chain/reuse.jl`) sees a calibration corrected from one recorded value to another.
"""
function run_scale_used(img::CciaImage)::Dict{String,Any}
    (sz, sy, sx), ts = img_physical_sizes(img)
    Dict{String,Any}("x" => sx, "y" => sy, "z" => sz, "t" => ts)
end

"""
    same_run_scale(was, now) -> Bool

Whether the scale a run recorded (`run_scale_used`, back from JSON) is `now`, another `run_scale_used`.
A record without one (written before it was stamped) never matches.
"""
function same_run_scale(was, now::AbstractDict)::Bool
    was isa AbstractDict || return false
    all(("x", "y", "z", "t")) do k
        a, b = _rl_get(was, k, nothing), get(now, k, nothing)
        a isa Real && b isa Real && isapprox(Float64(a), Float64(b); rtol = 1e-9)
    end
end

"""The `meta` keys that say which raw file an image came from: `ori_path` and its `oriFingerprint`
(`source_fingerprint`, banked at import), and the image's own `data_source` (who published the data,
`data_source.jl`). A derived image (crop, bin, projection, copy, registration) comes from the same
acquisition, so it carries them — `copy_source_meta!` is the one place that does. A source recorded
on the SET reaches a derived image through `inherit_data_source!`, since the derived image may land
in another set."""
const SOURCE_META_KEYS = ("ori_path", "oriFingerprint", "data_source")

"""The `meta` keys that make up an image's frame interval: the value, its unit, where it came from
when it was declared rather than read (`TimeIncrementDeclared`, Immunemap) or read as the vendor's
nominal step rather than measured (`TimeIncrementNominal`), and the timepoints that
don't run at it when it was read from an irregular series' steady part (`TimeIncrementIrregular`). A
derived image that keeps the source's timing carries them all, so the interval never arrives without
its provenance — splat this into an inherited-meta key list instead of naming `TimeIncrement*` by hand.
A T-crop re-indexes the irregular frames (`crop_irregular_frames`)."""
const TIME_META_KEYS = ("TimeIncrement", "TimeIncrementUnit", "TimeIncrementDeclared", "TimeIncrementNominal",
                        "TimeIncrementIrregular")

"""
    crop_irregular_frames(irr, t0, t1) -> Union{Dict,Nothing}

`TimeIncrementIrregular` for a crop keeping frames `t0:t1-1` (half-open): every 0-based `[first, last]`
range clipped to the kept frames and shifted to start at 0. `nothing` when no deviating gap is left —
the crop removed them, so there is nothing to flag. Pure.
"""
function crop_irregular_frames(irr::AbstractDict, t0::Integer, t1::Integer)
    clip(r) = (a = max(Int(r[1]), t0); b = min(Int(r[2]), t1 - 1); a < b ? [a - t0, b - t0] : nothing)
    frames = filter(!isnothing, [clip(r) for r in something(get(irr, "frames", nothing), [])])
    isempty(frames) && return nothing
    out = Dict{String,Any}(String(k) => v for (k, v) in irr)
    out["frames"] = frames
    steady = get(irr, "steadyFrames", nothing)
    # empty = no steady part (irregular throughout, or an earlier crop removed it)
    steady === nothing || (out["steadyFrames"] = isempty(steady) ? Int[] : something(clip(steady), Int[]))
    out
end

"""The `meta` flag saying an image's planes run the REVERSE of its `ori_path` file's: it was derived from
a Z-flipped version (`store_z_flipped`). A settings re-read from that file is mirrored in Z for it
(`_recover_acquisition_settings!`). `true`, or `ORI_Z_UNKNOWN` when derived from a version whose order
is not known (`store_z_reversed`); absent = the file's order. Set by `copy_source_meta!`."""
const ORI_Z_REVERSED_KEY = "oriZReversed"
"""`ORI_Z_REVERSED_KEY`'s value when the image's Z order against its file is not known."""
const ORI_Z_UNKNOWN = "unknown"

"""Read `ORI_Z_REVERSED_KEY` from an image's `meta`: `true`, `false` (absent), or `nothing` (`ORI_Z_UNKNOWN`)."""
function ori_z_reversed(meta::AbstractDict)::Union{Bool,Nothing}
    v = get(meta, ORI_Z_REVERSED_KEY, get(meta, Symbol(ORI_Z_REVERSED_KEY), false))
    v === true ? true : v == ORI_Z_UNKNOWN ? nothing : false
end

"""`a ⊻ b` for Z orders that may be unknown (`nothing`): unknown if either is."""
z_order_xor(a::Union{Bool,Nothing}, b::Union{Bool,Nothing})::Union{Bool,Nothing} =
    (isnothing(a) || isnothing(b)) ? nothing : a ⊻ b

"""
    copy_source_meta!(dst, src; z_flipped = false) -> dst

Carry `SOURCE_META_KEYS` from a source image's `meta` to a new image derived from it, and whether the
new image runs Z-reversed against that file (`ORI_Z_REVERSED_KEY`): the source's own flag, turned
again when the version it was made from is Z-flipped (`z_flipped`, `store_z_reversed`), and
`ORI_Z_UNKNOWN` when either is unknown.
"""
function copy_source_meta!(dst::AbstractDict, src::AbstractDict; z_flipped::Union{Bool,Nothing} = false)
    for k in SOURCE_META_KEYS
        haskey(src, k) && (dst[k] = src[k])
    end
    rev = z_order_xor(ori_z_reversed(src), z_flipped)
    rev === false ? delete!(dst, ORI_Z_REVERSED_KEY) :
                    (dst[ORI_Z_REVERSED_KEY] = something(rev, ORI_Z_UNKNOWN))
    dst
end

"""
    physical_size_for_axis(img_or_sizes, axis::Symbol) -> Float64

Physical pixel size (µm/px) for ONE spatial axis (`:x`/`:y`/`:z`). Explicit per-axis lookup so a
consumer maps a `centroid_{axis}` column to its resolution BY NAME, never by tail position — the fix
for the silent 2D mis-scaling (docs/todo/CENTROID_AXES_PLAN.md). `img_or_sizes` is a `CciaImage` or the
`[sz, sy, sx]` vector from `img_physical_sizes`. Absent metadata → 1.0 (pixel space)."""
function physical_size_for_axis(sizes::AbstractVector{<:Real}, axis::Symbol)::Float64
    axis === :z ? Float64(sizes[1]) :
    axis === :y ? Float64(sizes[2]) :
    axis === :x ? Float64(sizes[3]) :
        error("physical_size_for_axis: axis must be :x/:y/:z (got :$axis)")
end
physical_size_for_axis(img::CciaImage, axis::Symbol)::Float64 =
    physical_size_for_axis(first(img_physical_sizes(img)), axis)

"""
    img_axes(img) -> Set{Symbol}

The set of non-trivial axes the image carries — a subset of `{:T, :Z, :C, :Y, :X}`. Read from
`img.meta` (persisted at import from OME-XML via `Size*`), so no zarr/XML I/O. `:X`/`:Y` are always
present; `:T`/`:Z`/`:C` present iff the corresponding size is > 1.

Canonical predicate for task-level applicability gates (`requires.axes` in the task JSON,
`task_applies` in `tasks/task.jl`) — don't hand-roll `SizeT > 1` in a task. `TimeIncrement` is
honoured as a fallback signal for T on projects imported before `SizeT` was persisted.
"""
function img_axes(img::CciaImage)::Set{Symbol}
    m = img.meta
    axes = Set{Symbol}((:X, :Y))
    geti(key) = begin
        v = get(m, key, nothing)
        (isnothing(v) || v == "") ? 1 : something(tryparse_i(v), 1)
    end
    geti("SizeT") > 1 && push!(axes, :T)
    geti("SizeZ") > 1 && push!(axes, :Z)
    geti("SizeC") > 1 && push!(axes, :C)
    # Fallback: pre-SizeT imports still carry TimeIncrement when the source was a timelapse.
    if :T ∉ axes
        tiv = get(m, "TimeIncrement", nothing)
        (!isnothing(tiv) && tiv != "" && !isnothing(tryparse_f64(tiv))) && push!(axes, :T)
    end
    axes
end

"""Does the image have a T (time) axis? See `img_axes`."""
img_has_time(img::CciaImage)::Bool = :T ∈ img_axes(img)

tryparse_i(v::Integer) = Int(v)
tryparse_i(v::Real) = isfinite(v) ? Int(round(v)) : nothing
tryparse_i(v::AbstractString) = tryparse(Int, v)
tryparse_i(::Any) = nothing

tryparse_f64(v::Real) = Float64(v)
tryparse_f64(v::AbstractString) = tryparse(Float64, v)
tryparse_f64(::Any) = nothing

# ── img.meta typed accessors ──────────────────────────────────────────────
#
# `img.meta` is an open Dict{String,Any} that captures OME-XML metadata verbatim at import (SizeC/T/Z
# as strings, PhysicalSize* as strings or numbers depending on the source, ori_path as a String, plus
# whatever extras the loader recorded). Every call site that reads a KNOWN-TYPE key used to hand-roll
# its own parse: `parse(Int, string(get(meta, "SizeC", "0")))` in image.jl, `tryparse_i(get(...))` in
# opticalFlow, `Int(get(meta, "SizeZ", 0))` in importImages/omezarr (which errors on a String), and
# a private `_meta_int`/`_meta_float`/`_meta_str` family in api/src/routes/helpers.jl. Three of those
# handle "missing" differently, and one (the `Int(...)` cast) crashes on the ordinary String case.
#
# These are the ONE way: `nothing` on missing/malformed, the parsed value on the happy path. Ancient
# `Int(get(img.meta, k, 0))` is a bug — the meta bag can legitimately hold Strings — swap it for
# `something(meta_int(img.meta, k), 0)` if you need a fallback.
"""Read `key` from an `img.meta` bag as an `Int`, or `nothing` if missing / unparseable / non-numeric."""
meta_int(meta::AbstractDict, key::AbstractString)::Union{Int,Nothing} =
    tryparse_i(get(meta, String(key), nothing))
"""Read `key` from an `img.meta` bag as a `Float64`, or `nothing` if missing / unparseable / non-numeric."""
meta_float(meta::AbstractDict, key::AbstractString)::Union{Float64,Nothing} =
    tryparse_f64(get(meta, String(key), nothing))
"""Read `key` from an `img.meta` bag as a `String`, or `nothing` if the key is absent."""
function meta_str(meta::AbstractDict, key::AbstractString)::Union{String,Nothing}
    v = get(meta, String(key), nothing)
    isnothing(v) ? nothing : string(v)
end

# Where each editImages task that mints an image records its source (`<task>_source_uid` in the new
# image's meta). A new task that makes an image from another adds its key here. The acquisition resync
# reads crop/copy/bin itself (`_derived_acquisition_source`), because it needs the version and box too.
const DERIVED_SOURCE_UID_KEYS = ("crop_source_uid", "copy_source_uid", "bin_source_uid", "zproj_source_uid",
                                 "tproj_source_uid", "resampleZ_source_uid")

"""
    derived_source_uid(meta) -> String | nothing

The image an image was made from — a crop, split, copy, bin, projection, z-resample, or the first
cycle of a registration (`register_source_uids`) — or `nothing` for an imported image.
"""
function derived_source_uid(meta::AbstractDict)::Union{String,Nothing}
    for k in DERIVED_SOURCE_UID_KEYS
        v = meta_str(meta, k)
        isnothing(v) || isempty(v) || return v
    end
    reg = get(meta, "register_source_uids", nothing)
    reg isa AbstractVector && !isempty(reg) ? string(first(reg)) : nothing
end

"""
    derived_sources(meta) -> Vector{(; uid, value_name)}

Every source image AND version an image's pixels were made from: the one source of a crop, split,
copy, bin, projection or z-resample (its `<task>_source_value_name`, `default` when not recorded), or
each cycle of a registration (which reads `default`). Empty for an imported image. The new image's
pixels sit in its own `default`.
"""
function derived_sources(meta::AbstractDict)::Vector{NamedTuple{(:uid, :value_name),Tuple{String,String}}}
    out = NamedTuple{(:uid, :value_name),Tuple{String,String}}[]
    for k in DERIVED_SOURCE_UID_KEYS
        uid = meta_str(meta, k)
        (isnothing(uid) || isempty(uid)) && continue
        vn = meta_str(meta, replace(k, r"_uid$" => "_value_name"))
        push!(out, (uid = uid, value_name = (isnothing(vn) || isempty(vn)) ? VERSIONED_DEFAULT_VAL : vn))
        return out
    end
    reg = get(meta, "register_source_uids", nothing)
    reg isa AbstractVector && for u in reg
        isempty(string(u)) || push!(out, (uid = string(u), value_name = VERSIONED_DEFAULT_VAL))
    end
    out
end

"""
Task subdirs images used to be given at import that **no writer in the codebase has**. Ported over
from the R version (`cciaImageCollection.R` created the same set) and pre-created ever since, so every
image carried eight empty directories for features that either moved or never existed here:

  • `log`   — the scheduler tees to `logs/` (`_wrap_log_with_file`); `log/` never held anything.
  • `mesh`  — meshes are rebuilt per timepoint in Python and never persisted (`mesh_utils.py`).
  • `models` — model vaults are config-scoped, not image-scoped (`cellpose_models_dir`,
    `coastal_models_dir`); a flow model belongs to a SET, and there is one per set, not per image.
  • `populations` — populations live in `gating/{value_name}.json` (docs/POPULATION.md).
  • `stats`, `shapes`, `out`, `cl` — nothing joins `img._dir` with any of these, in Julia or Python.

Nothing creates these any more, so this clears the ones already on disk.

**Live directory names are deliberately absent**, even though an image imported before this change
carries empty `labels/`, `labelProps/`, `data/` and `tasks/` too. Removing one of those would race a
task that has just made it and is about to write in — the empty directory is harmless, and it fills in
the first time that step runs.
"""
const _DEAD_TASK_DIRS = ("log", "mesh", "models", "populations", "stats", "shapes", "out", "cl")

# Same idea as the legacy `kind` field below — an image carrying the old shape is quietly brought up to
# date when it loads, rather than needing a data patch for a handful of empty directories. ONLY if
# empty: a dir with anything in it is someone's data, whatever we think we know about who wrote it.
function _drop_dead_task_dirs(dir::String)
    for sub in _DEAD_TASK_DIRS
        p = joinpath(dir, sub)
        try
            isdir(p) && isempty(readdir(p)) && rm(p)
        catch e
            @debug "Could not remove legacy task dir" path = p exception = e
        end
    end
end

# Load a `spaths` field (filepath / label_props) from the state dict `d` as `read_state_json(…; as =
# Dict{String,Any})` gives it. A value_name entry is either a legacy String or a versioned entry — a Dict
# with `_latest` — whose inner values are Strings. The two shapes cohabit under `Union{String,
# Dict{String,Any}}` so mid-migration projects (some entries upgraded to v2, others not) roundtrip in one
# go. See `docs/todo/VN_VERSIONING_PLAN.md`. Also read by a writer that must see a field exactly as the
# loaded image does — its key order included (`measure_labels.jl`'s pin).
_spath_entry(v) = v isa AbstractDict ?
    Dict{String,Any}(String(k) => (vv isa AbstractDict ?
                                      Dict{String,Any}(String(kk) => string(vvv)
                                                       for (kk, vvv) in vv) :
                                      string(vv))
                     for (k, vv) in v) :
    string(v)
_load_spaths(d::AbstractDict, key::AbstractString) = Dict{String,Union{String,Dict{String,Any}}}(
    string(k) => _spath_entry(v) for (k, v) in get(d, key, Dict{String,Any}()))

# `label_props` of `img` as the loader builds it, read fresh from its state file.
loaded_label_props(img) = _load_spaths(read_state_json(state_file(img); as = Dict{String,Any}), "label_props")

"""
    set_active_label_set!(img, value_name) -> String

Make `value_name` the label set the image opens on: gating, the viewer and every `value_name`
fallback (`label_props._active`). The user's accept step for a set Claude added beside theirs, which
never moves it itself (`run_by_ai`). Errors unless `value_name` has a measurement table on this image.
"""
function set_active_label_set!(img::CciaImage, value_name::AbstractString)::String
    vn = String(value_name)
    (is_reserved_value_name(vn) || !haskey(img.label_props, vn)) &&
        error("No measured label set '$(vn)' on this image")
    commit_state!(img) do raw
        lp = get(raw, "label_props", nothing)
        lp isa AbstractDict && haskey(lp, vn) ||
            error("No measured label set '$(vn)' on this image")
        raw["label_props"] = Dict{String,Any}(String(k) => v for (k, v) in lp)
        raw["label_props"][VERSIONED_ACTIVE_KEY] = vn
    end
    img.label_props[VERSIONED_ACTIVE_KEY] = vn
    vn
end

function _load_image(dir::String)::CciaImage
    d = read_state_json(state_file(dir); as = Dict{String,Any})
    _drop_dead_task_dirs(dir)
    to_spaths(key) = _load_spaths(d, key)
    # Labels: same two-shape story, but the leaf is a Vector{String} (labels.zarr + labels_cyto.zarr).
    _labels_entry(v) = v isa AbstractDict && haskey(v, LATEST_ACTIVE_KEY) ?
        # versioned entry — inner values are Vector{String}
        Dict{String,Any}(String(k) =>
                          (vv isa AbstractVector ? collect(String, vv) :
                           vv isa AbstractString ? String(vv) : vv)
                         for (k, vv) in v) :
        # legacy: a Vector or a stray scalar
        (v isa AbstractVector ? collect(String, v) : [string(v)])
    to_labels(key) = Dict{String,Union{Vector{String},Dict{String,Any}}}(
        string(k) => _labels_entry(v) for (k, v) in get(d, key, Dict{String,Any}()))
    # im_channel_names: `Vector{String}` per real version, `String` for the `_active` sentinel.
    # Construct the tight union type directly so a stray value shape (e.g. an Int leaking in from
    # a hand-edited ccid.json) fails here rather than later at a `String(...)` call.
    icn = Dict{String,Union{Vector{String},String}}(
        string(k) => (v isa AbstractString ? String(v) : String[String(x) for x in v])
        for (k, v) in get(d, "imChannelNames", Dict{String,Any}()))
    # Legacy `kind` field silently ignored — project-wide static/live/flow distinction was dropped
    # in favour of per-image axis gating (see Cecelia.task_applies). Legacy ccid.jsons round-trip
    # into memory without kind; next save! strips it from disk.
    CciaImage(
        d["uid"], d["name"], parse_image_status(String(get(d, "status", "pending"))),
        to_spaths("filepath"), to_labels("labels"), to_spaths("label_props"),
        to_labels("branch_labels"),                              # legacy images: absent → empty
        icn,
        to_spaths("attr"),
        Dict{String,Any}(get(d, "meta", Dict{String,Any}())),
        # Legacy images (pre-inclusion) have none of these → included, no note, not rated. Before
        # `rating` there was only the star (`starred: true`), which is the "good" rating.
        Bool(get(d, "included", true)), String(get(d, "note", "")),
        # An unknown value reads as not rated: a hand-edit must not make the image unloadable.
        haskey(d, "rating") ? get(_IMAGE_RATING_PARSE, string(d["rating"]), RATING_NONE) :
            (get(d, "starred", false) === true ? RATING_GOOD : RATING_NONE),
        dir,
    )
end
