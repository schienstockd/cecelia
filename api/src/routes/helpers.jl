# ── Internal helpers ──────────────────────────────────────────────────────────
# Project listing reads project.json directly (lightweight discovery, no object
# graph). Image/set payloads are sourced from the model (CciaImage/CciaSet) so
# ccid.json parsing lives in one place; the API only shapes the response.

# A comma-separated query param as a list, items trimmed, empties dropped: `pops=B/qc, T/qc` →
# ["B/qc", "T/qc"]; absent → []. The one parse for list-valued query params.
# An item may itself hold a comma (a population named "Lymphoid, mixed"): the client writes it as `%2C`
# and a literal `%` as `%25` (`queryList`, frontend/src/utils/api.ts), decoded here AFTER the split.
_query_list(q::AbstractDict, key::AbstractString)::Vector{String} =
    String[_query_item(strip(x)) for x in split(get(q, key, ""), ',') if !isempty(strip(x))]
_query_item(x::AbstractString)::String = replace(String(x), r"%(2C|25)"i => m -> uppercase(m) == "%2C" ? "," : "%")

# ── Typed request-body boundary ───────────────────────────────────────────────
#
# The route setters used to inline `data = JSON3.read(body_bytes)` (or a per-handler
# `try JSON3.read(...) catch return 400 ...` block copied 40+ times). Two silent problems
# came with the direct read: a MALFORMED body threw and the server responded 500 rather than
# 400 (the client had no way to tell "my JSON was bad" from "your server crashed"), and the
# per-handler try/catch drifted (different messages, different empty-body handling, some paths
# had no catch at all). `_parse_body` is the ONE boundary — every setter runs through it —
# so a malformed body is a uniform 400 everywhere and empty-body policy is a keyword, not a
# per-file convention.
#
# Returns either the parsed JSON3.Object / Dict, OR the (status, response) tuple every setter
# already speaks. Handlers do:
#
#     data = _parse_body(body_bytes)
#     data isa Tuple && return data
#     name = _wstr(data, :name)
#     ...
#
# Same shape as `_wstr` / `_wbool` (sockets.jl) — a route boundary helper that produces
# already-typed values so callers do not re-derive them. The catch is deliberately broad: any
# JSON parse failure is a client error, not a server one, and the specific message
# (`JSON3.JSONError` vs `Base.ArgumentError`) never reached a user in the old paths either.
function _parse_body(body_bytes::Vector{UInt8}; allow_empty::Bool = false)
    if isempty(body_bytes)
        allow_empty && return Dict{String,Any}()
        return 400, JSON3.write((; error = "Invalid JSON body"))
    end
    try
        JSON3.read(String(body_bytes))
    catch
        400, JSON3.write((; error = "Invalid JSON body"))
    end
end

# Typed field getters — same null-tolerance contract as `_wstr` / `_wbool` (sockets.jl):
# missing key OR explicit JSON `null` fall back to `default`; anything else is coerced. Their
# absence is why several setters used `Int(get(data, :limit, 0))` and `[String(u) for u in
# get(data, :imageUids, [])]` inline — patterns that CRASH on a client sending `null`
# (`Int(nothing)` / iterating `nothing`) rather than falling back cleanly. Centralised here so a
# handler asking for an Int or a Vector{String} gets the same null-tolerance the String and Bool
# getters already have.
_wint(data, key::Symbol, default::Integer = 0)::Int =
    (v = get(data, key, nothing); v === nothing ? Int(default) : Int(v))
_wint(data, key::AbstractString, default::Integer = 0)::Int =
    (v = get(data, key, nothing); v === nothing ? Int(default) : Int(v))

# A Vector{String} field. `null`, missing, and `[]` all read as an empty vector — never
# `Nothing`, so callers never need a `something(..., String[])` wrapper.
_wvec_str(data, key::Symbol)::Vector{String} =
    (v = get(data, key, nothing); v === nothing ? String[] : String[string(x) for x in v])
_wvec_str(data, key::AbstractString)::Vector{String} =
    (v = get(data, key, nothing); v === nothing ? String[] : String[string(x) for x in v])

# Why a request's value name can't be joined onto a directory, or `nothing` if it can: it must be one
# non-empty path component (no `/` or `\`, not `.`/`..`). Routes that WRITE or DELETE at a path built
# from a client vn (cohort check sidecar, preview scratch store) refuse with a 400 instead. Same rule as
# `Cecelia.value_name_problem` (#1510) — switch to it once that lands.
function _value_name_problem(v::AbstractString)::Union{Nothing,String}
    isempty(v) && return "cannot be empty"
    (occursin('/', v) || occursin('\\', v)) && return "cannot contain a path separator"
    (v == "." || v == "..") && return "is not a usable name"
    nothing
end

# The 400 for a value name that fails `_value_name_problem`, or `nothing` when it is usable.
_value_name_400(v::AbstractString) =
    (p = _value_name_problem(v); p === nothing ? nothing :
        (400, JSON3.write((; error = "valueName $p", code = "invalid-value-name"))))

function _scan_projects_raw()::Vector{Dict{String,Any}}
    isdir(projects_dir()) || return Dict{String,Any}[]
    projects = Dict{String,Any}[]
    for entry in readdir(projects_dir(); join=true)
        isdir(entry) || continue
        meta_file = joinpath(entry, "project.json")
        isfile(meta_file) || continue
        try
            raw  = JSON3.read(read(meta_file, String))
            proj = Dict{String,Any}(String(k) => v for (k, v) in raw)
            proj["path"] = entry
            proj["nSets"], proj["nImages"] = _project_counts(entry, proj)
            # `type` and `kind` are legacy — project-wide static/live/flow distinction was dropped
            # in favour of per-image axis gating (Cecelia.task_applies). Fields kept for on-disk
            # round-trip only; not surfaced by the frontend.
            push!(projects, proj)
        catch e
            @warn "Skipping malformed project" dir=entry exception=e
        end
    end
    # Ordered by THIS profile's opens, not the install's (see `overlay_profile_recents!`).
    overlay_profile_recents!(projects, read_profile_recents())
end

# Set and image counts for the Welcome page's recent list ("T cells · 2 sets, 17 images"). Read from
# the manifests alone — `project.json`'s `set_uids`, each set's `1/{set_uid}/ccid.json` `image_uids` —
# so listing every project never loads an image. A missing or unreadable set manifest counts no images.
function _project_counts(dir::AbstractString, raw::AbstractDict)::Tuple{Int,Int}
    set_uids = get(raw, "set_uids", nothing)
    set_uids isa AbstractVector || return (0, 0)
    n_images = 0
    for su in set_uids
        f = state_file(dir, string(su))
        isfile(f) || continue
        try
            uids = get(read_ccid_raw(f), "image_uids", nothing)
            uids isa AbstractVector && (n_images += length(uids))
        catch
            # a half-written manifest: the set still counts, its images do not
        end
    end
    (length(set_uids), n_images)
end

# `meta_int` / `meta_float` / `meta_str` (`app/src/model/image.jl`) are the ONE way to read a
# typed value out of an `img.meta` bag — see the docstring block there for the drift they exist to
# close. The three private wrappers this file used to carry moved into the package and are exported.

# QC docs for the payload — persisted sidecars + the computed calibration fallback (see all_qc_docs).
# ONE canonical merge in the package (Cecelia.all_qc_docs), shared with the observer session briefing,
# so the table indicator and the briefing's flagged-list can never diverge.
_image_qc_payload(img::CciaImage) = Cecelia.all_qc_docs(img)

# Meta keys already surfaced as first-class payload fields (below) or internal bookkeeping — excluded
# from `extraMeta` so the image-info dialog's "other metadata" section shows only genuinely-extra
# keys, never a duplicate of a field we already render or noise like funParams / display colormaps.
const _SURFACED_META_KEYS = Set([
    "SizeC", "SizeT", "SizeZ",
    "PhysicalSizeX", "PhysicalSizeY", "PhysicalSizeZ", "PhysicalSizeUnit", "PhysicalSizeZ_raw",
    "TimeIncrement", "TimeIncrementUnit",
    "ori_path", "channel_names", "channel_colormaps", "funParams",
    "crop_source_uid", "crop_source_value_name", "crop_box",   # → cropSource
    "acquisition", "acquisitionMissing",                         # → acquisition / acquisitionMissing
])

# Any scalar meta key not already surfaced as a field and not internal — rendered verbatim in the
# image-info dialog. Nested dicts/vectors are skipped (they'd be funParams-style noise, not metadata).
function _extra_meta(meta::AbstractDict)
    out = Dict{String,Any}()
    for (k, v) in meta
        ks = string(k)
        (ks in _SURFACED_META_KEYS || v isa AbstractDict || v isa AbstractVector) && continue
        out[ks] = v
    end
    out
end

# A crop's provenance as `cropSource` = {uid, valueName, box: {x0,x1,y0,y1,z0,z1,t0,t1}} (`-1` = axis
# kept whole), or `nothing` for an image that isn't a crop. The box offset is what maps a crop's
# coordinates back into the source — read through the package's `crop_source` accessor.
function _crop_source_payload(meta::AbstractDict)
    cs = crop_source(meta)
    isnothing(cs) && return nothing
    box = NamedTuple{fieldnames(Cecelia.CropBox)}(Tuple(getfield(cs.box, f) for f in fieldnames(Cecelia.CropBox)))
    (; uid = cs.uid, valueName = cs.value_name, box)
end

# Enrich the per-image run log with each entry's OUTPUT value name — the STORED IMAGE VERSION it
# wrote — so the frontend can draw a lineage (`inputValueName → outputValueName`) without
# replicating spec lookup in TypeScript. The input name is already the entry's `valueName` field.
#
# Output-name resolution has TWO paths in the package and this has to try both, in order:
#   1. `task_output_name(fun, params)` — for tasks whose output is a USER-SET param carrying a
#      `namespace` (e.g. `editImages.cropImage` → `outputValueName`).
#   2. `_spec_output_value_name(task, "")` — for tasks with a spec-declared TOP-LEVEL
#      `outputValueName` (all the `cleanupImages.*` and most `editImages.*` — `driftCorrect` →
#      `driftCorrected`, `smooth` → `smoothed`, …). This is what the handlers themselves call
#      (see `_spec_output_value_name` in `app/src/tasks/task.jl` and the callsites in
#      `app/src/tasks/cleanupImages/*.jl`).
#
# `outputValueName` is only added for tasks that declare `task_output_effect(task) == "new-version"`
# — the ones that write a new version INTO THIS image. Two other kinds also carry an
# `outputValueName` and must not contribute an edge:
#   - `"new-image"` tasks (crop, copy, bin, z/t-project, resampleZ, register) name the version in
#     the NEW image they create (`default`), not in the source. A crop of `driftCorrected` would
#     otherwise claim this image's `default` came from `driftCorrected` and, with the real
#     `driftCorrect` edge, close a cycle with no root — hiding the whole tree.
#   - segment / tracking / measure tasks name a LABELS/TRACKS output; they declare no effect.
#
# Wrapped per-entry so a removed task doesn't fail the payload.
function _fun_writes_image_version(task)
    Cecelia.task_output_effect(task) == "new-version"
end

function _enriched_run_log(img::CciaImage)
    entries = read_run_log(img)
    out = Vector{Any}(undef, length(entries))
    for (i, e) in pairs(entries)
        d = Dict{String,Any}(String(k) => v for (k, v) in pairs(e))
        fun = String(get(d, "fun", ""))
        # as the run ran them, like task history: a param added since reads as its `absentDefault`
        # rather than being absent, which an agent would fill with today's default
        p = get(d, "params", nothing)
        p isa AbstractDict && (d["params"] = Cecelia.run_params_as_ran(fun, p))
        try
            task = Cecelia._task_from_fun_name(fun)
            if _fun_writes_image_version(task)
                params = p isa AbstractDict ? Dict{String,Any}(String(k) => v for (k, v) in p) : Dict{String,Any}()
                name = Cecelia.task_output_name(fun, params)
                isempty(name) && (name = Cecelia._spec_output_value_name(task, ""))
                isempty(name) || (d["outputValueName"] = name)
            end
        catch
            # unknown fun (a removed task) / spec load failure — leave outputValueName absent
        end
        out[i] = d
    end
    out
end

# ── Which version to measure intensities from, per version that changes them ──────────────────────
# A task whose spec declares `"intensityCalibrated": false` writes a version whose pixel values are
# not the acquisition's: SUPPORT denoising (`cleanupImages.denoise`) suppresses dim signal and its
# scale depends on the frame it was given (measured: docs/ai-assist/EXTERNAL_AUDITS.md → CAREamics
# row). Segmenting on it is fine; measuring intensities on it is not.
#
# Returns every version that holds such pixels → the version to measure intensities from instead, or
# "" when no stored version both keeps the acquisition's values and lines up with it. The taint
# follows the lineage: `default → denoise → denoised → driftCorrect → driftCorrected` leaves
# `driftCorrected` denoised too, and `default` is not aligned with it, so it gets "". A source counts
# only as the DIRECT input of the uncalibrated step, untainted itself, and not rewritten since — then it
# is the same frames the denoised version was made from. Rewritten = the denoised version is reported
# stale (`stale_out()`, the canonical detector `stale_outputs_for`, asked only when a candidate exists),
# or any run wrote the source after the denoise — a re-run over itself too, which records no `replaces`
# when previous versions are kept, and runs logged before `inputs` were recorded.
# Version edges are the enriched run log's (`_enriched_run_log`): done runs that wrote something (not
# `unchanged`), the most recent winning an output — `frontend/src/utils/versionLineage.ts` keeps
# `unchanged` runs, so the lineage dialog may name a maker this skips. The measure form preselects the
# source for its intensity image (`preferCalibrated` on `measure_labels.json`).
#
# `inherited`: versions of this image whose pixels were made from denoised pixels in ANOTHER image (a
# crop, copy, bin, projection, z-resample or registration of a denoised version — `_inherited_taint`).
# They are tainted with no edge here, and their calibrated counterpart lives in the other image, not
# aligned with this one, so they get "".
function _intensity_sources(entries::AbstractVector, versions;
                            stale_out::Function = () -> Set{String}(),
                            inherited::AbstractSet = Set{String}())::Dict{String,String}
    known = Set{String}(String(v) for v in versions)
    edges = Dict{String,NamedTuple{(:parent, :fun, :at),NTuple{3,String}}}()   # child → its maker
    written = Dict{String,String}()   # version → when a run last wrote it, a re-run over itself included
    for e in entries
        e isa AbstractDict || continue
        (Cecelia.run_entry_status(e) == "done" && !Cecelia.run_entry_unchanged(e)) || continue
        child  = strip(string(something(get(e, "outputValueName", nothing), "")))
        parent = strip(string(something(get(e, "valueName", nothing), "")))
        isempty(child) || (written[String(child)] = max(get(written, String(child), ""), string(get(e, "at", ""))))
        (isempty(child) || isempty(parent) || child == parent || !(child in known)) && continue
        edges[child] = (parent = String(parent), fun = string(get(e, "fun", "")), at = string(get(e, "at", "")))
    end
    uncal = Dict{String,Bool}()
    is_uncal(fun) = get!(uncal, fun) do
        spec = try Cecelia._task_spec(Cecelia._task_from_fun_name(fun)) catch; nothing end
        spec isa AbstractDict && get(spec, "intensityCalibrated", true) === false
    end
    tainted = Dict{String,Bool}()
    function is_tainted(v, seen = Set{String}())
        haskey(tainted, v) && return tainted[v]
        v in inherited && return (tainted[v] = true)
        (v in seen || !haskey(edges, v)) && return false
        push!(seen, v)
        tainted[v] = is_uncal(edges[v].fun) || is_tainted(edges[v].parent, seen)
    end
    out = Dict{String,String}()
    stale = Ref{Union{Nothing,Set{String}}}(nothing)
    stale_set() = (stale[] === nothing && (stale[] = stale_out()); stale[])
    for v in keys(edges)
        is_tainted(v) || continue
        e = edges[v]; src = e.parent
        aligned = is_uncal(e.fun) && src in known && !is_tainted(src) &&
                  get(written, src, "") <= e.at &&
                  !(v in stale_set())
        out[v] = aligned ? src : ""
    end
    for v in inherited
        String(v) in known && (out[String(v)] = "")
    end
    out
end

# The versions of `img` made from denoised pixels in another image (`inherited` above): its `default`,
# where a crop / copy / bin / projection / z-resample / registration writes, when any source VERSION it
# was made from (`derived_sources`) holds denoised pixels there — judged by that image's own
# `_intensity_sources`, so a crop of a crop of a denoised version counts too. `seen` (the images on this
# path only — two registration cycles may share a source) stops a cycle; a deleted source IMAGE counts
# as clean (nothing left to judge it by), a deleted source VERSION does not (its run log is kept).
function _inherited_taint(img::CciaImage, seen::Set{String} = Set{String}())::Set{String}
    push!(seen, img.uid)
    proj_dir = img_project_dir(img)
    for ds in derived_sources(img.meta)
        ds.uid in seen && continue
        src_dir = obj_meta_dir(proj_dir, ds.uid)
        isfile(state_file(src_dir)) || continue
        src = try Cecelia._load_image(src_dir) catch; continue end
        # the version it was made from existed then, even if removed from the source since
        # (`remove_image_version!` keeps the run log, so its denoise edge is still there to follow)
        versions = push!([String(k) for k in keys(src.filepath) if k != VERSIONED_ACTIVE_KEY], ds.value_name)
        haskey(_intensity_sources(_enriched_run_log(src), versions;
                                  inherited = _inherited_taint(src, copy(seen))), ds.value_name) &&
            return Set{String}([VERSIONED_DEFAULT_VAL])
    end
    Set{String}()
end

# Image versions `stale_outputs_for` reports stale (an input it read was replaced since). Image versions
# carry no namespace there (`_run_output_identity`); label sets and track sets do.
_stale_image_versions(img::CciaImage)::Set{String} =
    try Set{String}(string(d["name"]) for d in Cecelia.stale_outputs_for(img).stale if isempty(string(get(d, "ns", ""))))
    catch; Set{String}() end

# Frontend-shaped payload for one image, sourced from the model. Response shaping
# (camelCase, field selection) is the API's job; data access goes through CciaImage
# so ccid.json parsing has a single home.
function _image_payload(img::CciaImage)
    # Per-value_name filename for the payload — unwrap the inner version axis to a leaf String so
    # a versioned entry (`{ "v1": "…", "_latest": "v1" }`) presents as a scalar filename here. The
    # frontend consumes one filename per value_name; version choice is a separate UI concern (P6).
    fps = Dict{String,String}()
    for (k, v) in img.filepath
        k == VERSIONED_ACTIVE_KEY && continue
        leaf = unversion_value(v)
        leaf isa AbstractString && (fps[String(k)] = String(leaf))
    end
    # Lenient (no write-back): surface the default zarr if present but unregistered (legacy data).
    if isempty(fps) && isdir(joinpath(img_zero_dir(img), "ccidImage.ome.zarr"))
        fps["default"] = "ccidImage.ome.zarr"
    end
    active_vn = versioned_active(img.filepath)
    run_log   = _enriched_run_log(img)
    active_fn = something(unversion_value(versioned_get(img.filepath)), get(fps, VERSIONED_DEFAULT_VAL, ""))
    ch        = channel_names(img)
    (;
        uid             = img.uid,
        name            = img.name,
        status          = string(img.status),
        sizeC           = meta_int(img.meta, "SizeC"),
        sizeT           = meta_int(img.meta, "SizeT"),
        sizeZ           = meta_int(img.meta, "SizeZ"),
        # Raw/nullable — NOT img_physical_sizes' 1.0-default-for-computation fallback. The UI
        # needs to tell "genuinely missing" apart from "explicitly confirmed 1.0".
        physicalSizeX     = meta_float(img.meta, "PhysicalSizeX"),
        physicalSizeY     = meta_float(img.meta, "PhysicalSizeY"),
        physicalSizeZ     = meta_float(img.meta, "PhysicalSizeZ"),
        physicalSizeUnit  = meta_str(img.meta, "PhysicalSizeUnit"),
        # set when the ImageJ-TIFF Z-spacing auto-fix overrode bioformats2raw's value at import
        # (see omezarr.jl) — the corrected number is still only as good as the source file's own
        # ImageJ tag, so the frontend keeps flagging it for the user to confirm, not just silently
        # trusting it because the ratio now looks plausible.
        physicalSizeZCorrected = haskey(img.meta, "PhysicalSizeZ_raw"),
        timeIncrement     = meta_float(img.meta, "TimeIncrement"),
        timeIncrementUnit = meta_str(img.meta, "TimeIncrementUnit"),
        channelNames    = isnothing(ch) ? String[] : ch,
        # Original source file location (before OME-Zarr conversion), kept in meta as `ori_path`.
        # The image-info dialog surfaces it so users can trace a converted image back to its raw file.
        oriPath         = meta_str(img.meta, "ori_path"),
        # Any other meta the dialog can show generically (see _extra_meta) — empty for most images.
        extraMeta       = _extra_meta(img.meta),
        cropSource      = _crop_source_payload(img.meta),
        # the image this one was made from (crop, copy, projection, bin, registration), or nothing.
        # Attribute rules read it (`utils/attrRules.ts`): a derived image carries its source's attributes.
        derivedFrom     = derived_source_uid(img.meta),
        filepath        = active_fn,
        activeValueName = active_vn,
        filepaths       = fps,
        labels          = img.labels,
        # Value names that have a MEASUREMENT TABLE but not necessarily a mask. `labels` and
        # `label_props` are two independent registries (see model/image.jl) written by two different
        # tasks, and a directly-imported track set registers only the second: there are no mask pixels
        # to register. Without this the client could not tell such a set exists at all — it had no
        # viewer row, so no tracks toggle, while gating and the observer listed it happily.
        labelPropsNames = [v for v in versioned_keys(img.label_props) if !is_reserved_value_name(v)],
        # The label set the image opens on (gating, viewer, `value_name` fallbacks); "" when no `_active`
        # is recorded and those readers disagree (`label_props_active_pin`), so the user can star either.
        activeLabelSet  = first(label_props_active_pin(img.label_props)),
        # Skeleton labels written by segment.branching — kept separate from `labels` on purpose
        # so the generic labels picker (measure / segment / tracking) never lists them
        # (BRANCHING_PLAN Decision 6). The Viewer surfaces them as a separate toggle.
        branchLabels    = img.branch_labels,
        # Spatial neighbour graphs built by spatialAnalysis.cellNeighbours, keyed by RUN suffix (the
        # graph pools across segmentations, so it is not a value_name — see img_spatial_graph_suffixes).
        # Surfaced as a versioned-style dict so a `valueNameSelection` with `field: "spatialGraphs"`
        # offers the graphs present on ALL selected images — which is exactly the set a pooled analysis
        # can run over. Discovered by listing spatialGraph/, not registered in ccid.json.
        spatialGraphs   = Dict{String,Any}(s => "$(s).h5ad" for s in img_spatial_graph_suffixes(img)),
        # Which segmentations have MEASURED tracks, from the `{vn}__tracks.h5ad` sidecars on disk —
        # the same listing convention as spatialGraphs, not a ccid.json registration. Surfaced so the
        # client can answer "is this image tracked" from data it already holds: the run log cannot (a
        # migrated project has tracks and no `tracking.*` entry), and `labels`/`label_props` look
        # identical tracked or not. One readdir per image, no HDF5 open.
        trackValueNames = img_track_value_names(img),
        # Which segmentations have cell gates (a population below the root), from `gating/{vn}.json` —
        # the sidebar's flow rail counts an image as gated from it (FLOW_RAIL_PLAN decision G). The run
        # log cannot say: gating is not a task.
        gatedValueNames = img_gated_value_names(img),
        # Interaction-stats runs (spatialAnalysis.neighbourStats), keyed by run suffix — same listing
        # convention as spatialGraphs above. Feeds the `stats` namespace of a `valueNameInput`.
        statsSuffixes   = img_stats_suffixes(img),
        # Spatial-pattern runs (spatialAnalysis.spatialPattern) — the `patterns` namespace.
        patternSuffixes = img_pattern_suffixes(img),
        # Proximity-profile runs (spatialAnalysis.proximityProfile) — the `proximity` namespace.
        proximitySuffixes = img_proximity_suffixes(img),
        # Region-edge runs (spatialAnalysis.regionEdge) — the `regionEdges` namespace + the viewer's
        # boundary-line list.
        regionEdgeSuffixes = img_region_edge_suffixes(img),
        # ROI sets (spatialAnalysis.roiDiscovery) — the `rois` namespace + the viewer's ROI list.
        roiSuffixes     = img_rois_suffixes(img),
        # Clustering runs recorded for the ACTIVE segmentation, split by family so a `clusters.immune`
        # and a `regions.immune` can coexist. Per (image, value_name) rather than per image — a
        # clustering belongs to a segmentation (VALUE_NAME_INPUT_PLAN → D6) — so this is the active
        # one's list; switching segmentation re-fetches the payload anyway.
        clusterSuffixes = img_cluster_suffixes(img; family = "clusters"),
        regionSuffixes  = img_cluster_suffixes(img; family = "regions"),
        attr            = img.attr,
        # Include/exclude in further processing (default true). Excluded images are greyed in the
        # GUI, unselectable for runs, and hard-skipped by the runners; `note` is the optional reason.
        included        = img.included,
        note            = img.note,
        # The user's rating: "" / "good" (the star) / "caution" (read with care). Drives the rating
        # button and the Scored row filter, nothing else (no effect on selection, runs, or
        # processing). See model/image.jl → `rating`.
        rating          = string(img.rating),
        # QC findings per "funName/valueName" (docs/todo/QC_PLAN.md) — advisory "output looks off"
        # flags the GUI renders as a badge + tooltip. Includes the live calibration fallback so
        # pre-migration images still surface metadata warnings (see _image_qc_payload).
        qc              = _image_qc_payload(img),
        # What was measured that bears on Cleanup — per channel zero / clipped %, per drift run the
        # excursion — with no verdict (CLEANUP_FACTS_PLAN D1). The MCP's get_image_info reads it from
        # here (D5); the GUI shows the per-depth / per-frame profile in the metadata dialog's light-path
        # diagram (frontend/src/utils/acquisitionLightPath.ts).
        cleanupFacts    = Cecelia.img_cleanup_facts(img),
        # The source file's acquisition settings that Bio-Formats drops (laser power and Bright Z ramp,
        # scan timing, detector settings, channel→laser/detector), read at import or on Refresh
        # metadata (`_recover_acquisition_settings!`). `nothing` for formats without a reader.
        acquisition     = get(img.meta, "acquisition", nothing),
        # Why there are none (`ACQUISITION_MISSING`: format / source / unread / other-stack), so the
        # dialog can say so — or `nothing` when settings exist or were never looked for.
        acquisitionMissing = haskey(img.meta, "acquisition") ? nothing : get(img.meta, "acquisitionMissing", nothing),
        # automatic provenance: which task functions ran on this image + when ({fun, valueName, at});
        # the image table shows it in a cog popover after the uid. Appended by the scheduler on success.
        runLog          = run_log,
        # version holding denoised pixels → the version to measure intensities from, "" = none lines up
        # (a crop / projection / bin of a denoised version holds denoised pixels too: `_inherited_taint`)
        intensitySources = _intensity_sources(run_log, keys(fps); stale_out = () -> _stale_image_versions(img),
                                              inherited = _inherited_taint(img)),
    )
end

# `recipe`: the processing recipe the set follows (GUI_CLARITY_PLAN Decision 13), or `nothing`.
# `attrRules`: how its image attributes are derived (`set_attr_rules!`, `utils/attrRules.ts`).
_set_payload(s::CciaSet) = (; uid=s.uid, name=s.name, recipe=get(s.meta, "recipe", nothing),
                              attrRules=attr_rules(s), images=[_image_payload(i) for i in s._images])
