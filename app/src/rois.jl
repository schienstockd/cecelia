# ── ROI sets + their reviews (docs/todo/ROI_TRIAGE_PLAN.md §5, §7) ─────────────────────────────
#
# A ROI set (`rois/{suffix}.json`) is task output, read-only here. Its reviews
# (`roiReviews/{suffix}.json`) are the shared surface the person and Claude both write through
# `POST /api/rois/review`. Everything that decides what a write may do lives in `apply_roi_review!`,
# a pure function over the reviews dict, so the guard rules are unit-tested without a server:
#
# - Claude (`by.via == "claude"`) PROPOSES: it may set `claudeLabel`, flag an undecided ROI, and undo
#   its own changes. It may not accept, reject, set the person's label or note, or clear a flag a
#   person set (Decision 7; the Blackboard section-verdict rule).
# - Every change appends `{at, by, field, from, to}` to the ROI's history; `undo` reverts the latest
#   one the caller may revert. Nothing is ever deleted (an orphaned review stays on disk).

using Dates: now

const ROI_STATUSES = ("pending", "accepted", "rejected", "flagged")
const ROI_NOTE_MAX = 2048
const ROI_REASON_MAX = 500

# Review labels a "Find ROIs" run offers (`reviewLabels` on spatialAnalysis.roiDiscovery): the default
# set and the caps `roi_review_labels` applies.
const ROI_LABELS_DEFAULT = "of interest, artefact, unsure"
const ROI_LABELS_MAX = 12
const ROI_LABEL_MAX_CHARS = 40

"""
    roi_review_labels(text) -> Vector{String}

The comma-separated review labels of a "Find ROIs" run, trimmed, de-duplicated, in order; at most
$(ROI_LABELS_MAX), each at most $(ROI_LABEL_MAX_CHARS) characters (longer ones are cut).
"""
function roi_review_labels(text::AbstractString)::Vector{String}
    out = String[]
    for raw in split(text, ",")
        l = first(strip(raw), ROI_LABEL_MAX_CHARS)
        (isempty(l) || l in out) && continue
        push!(out, String(l))
        length(out) == ROI_LABELS_MAX && break
    end
    out
end

# One lock for every reviews file: writes are rare (a click, a label) and a per-path lock table would
# be more machinery than the contention warrants.
const _ROI_REVIEWS_LOCK = ReentrantLock()

"""
    load_roi_set(img, suffix) -> Dict or nothing

The ROI set a `spatialAnalysis.roiDiscovery` run wrote, or `nothing` when there is none.
"""
function load_roi_set(img::CciaImage, suffix::AbstractString)
    p = img_rois_path(img, suffix)
    isfile(p) ? read_state_json(p; as = Dict{String,Any}) : nothing
end

"""
    roi_suffixes_on(img, value_name) -> Vector{String}

The ROI sets scored on ONE segmentation (their recorded `valueName`) — what a rename rewrites, a
label delete removes and a label correction marks stale. An unreadable set is skipped, not fatal: all
three callers act on many artefacts and one bad sidecar must not stop the rest.
"""
function roi_suffixes_on(img::CciaImage, value_name::AbstractString)::Vector{String}
    filter(img_rois_suffixes(img)) do suffix
        set = try
            load_roi_set(img, suffix)
        catch
            nothing
        end
        set isa AbstractDict && get(set, "valueName", nothing) == value_name
    end
end

"""
    load_roi_reviews(img, suffix) -> Dict{String,Any}

The reviews of one ROI set, keyed by ROI id — empty when none were written yet.
"""
function load_roi_reviews(img::CciaImage, suffix::AbstractString)::Dict{String,Any}
    p = img_roi_reviews_path(img, suffix)
    isfile(p) || return Dict{String,Any}()
    doc = read_state_json(p; as = Dict{String,Any})
    r = get(doc, "reviews", nothing)
    r isa AbstractDict ? Dict{String,Any}(String(k) => v for (k, v) in r) : Dict{String,Any}()
end

function save_roi_reviews!(img::CciaImage, suffix::AbstractString, reviews::AbstractDict)
    p = img_roi_reviews_path(img, suffix)
    mkpath(dirname(p))
    write_json_atomic(p, Dict{String,Any}("version" => 1, "reviews" => reviews))
end

"""
    roi_status(review) -> String

What the list shows: the stored status, except an undecided ROI Claude has labelled reads
`claude-labelled` — derived, so no write ever has to keep the two in step.
"""
function roi_status(review)::String
    review isa AbstractDict || return "pending"
    s = String(get(review, "status", "pending"))
    s == "pending" && get(review, "claudeLabel", nothing) isa AbstractDict ? "claude-labelled" : s
end

_by_claude(by) = by isa AbstractDict && get(by, "via", "") == "claude"

_roi_labels(roi) = Set{Int}(Int(o["label"]) for o in get(roi, "objects", Any[]) if haskey(o, "label"))

"""
    roi_set_labels(set) -> Vector{String}

The review labels a ROI set offers — chosen on the "Find ROIs" run that made it (`reviewLabels`), so
review fits the question that run asked; the task default for a set that recorded none.
"""
function roi_set_labels(set)::Vector{String}
    l = set isa AbstractDict ? get(set, "labels", nothing) : nothing
    l isa AbstractVector && !isempty(l) ? String[string(x) for x in l] : roi_review_labels(ROI_LABELS_DEFAULT)
end

# Validate Claude's structured label against the ROI it is about and the set's labels (plan §4: ids
# and frames that are not in the ROI are hallucinations, refused rather than stored).
function _validate_claude_label(cl, roi, labels)::Union{Nothing,String}
    cl isa AbstractDict || return "claudeLabel must be an object"
    t = String(get(cl, "label", ""))
    t in labels || return "claudeLabel.label must be one of $(join(labels, ", "))"
    c = get(cl, "confidence", nothing)
    (c isa Real && 0 <= c <= 1) || return "claudeLabel.confidence must be a number in [0, 1]"
    reason = String(get(cl, "reason", ""))
    isempty(strip(reason)) && return "claudeLabel.reason required"
    length(reason) > ROI_REASON_MAX && return "claudeLabel.reason exceeds $ROI_REASON_MAX characters"
    ids = get(cl, "objectIds", Any[])
    ids isa AbstractVector || return "claudeLabel.objectIds must be a list"
    known = _roi_labels(roi)
    bad = [i for i in ids if !(i isa Integer) || !(Int(i) in known)]
    isempty(bad) || return "claudeLabel.objectIds not in this ROI: $(join(string.(bad), ", "))"
    frames = get(cl, "frames", Any[])
    frames isa AbstractVector || return "claudeLabel.frames must be a list"
    t0, t1 = Int(get(roi, "t0", 0)), Int(get(roi, "t1", 0))
    badf = [f for f in frames if !(f isa Integer) || !(t0 <= f <= t1)]
    isempty(badf) || return "claudeLabel.frames outside $(t0)–$(t1): $(join(string.(badf), ", "))"
    nothing
end

function _set_field!(rev::AbstractDict, field::String, value, by, at)
    from = get(rev, field, nothing)
    from == value && return false
    value === nothing ? delete!(rev, field) : (rev[field] = value)
    push!(get!(rev, "history", Any[]),
          Dict{String,Any}("at" => at, "by" => by, "field" => field, "from" => from, "to" => value))
    true
end

"""
    apply_roi_review!(reviews, roi, change, by; labels, at) -> (status::Int, error::Union{String,Nothing})

Apply one review write to `reviews` (mutated in place) for the ROI dict `roi`. `change` may carry
`status`, `userLabel`, `note`, `claudeLabel`, or `undo = true` (alone). `labels` are the set's review
labels (`roi_set_labels`) a label must be one of. `by` is the caller's `author_stamp()`. Returns
`(200, nothing)` on success — including a no-op — else a 400/409 status and the reason. Nothing is
written to disk here.
"""
function apply_roi_review!(reviews::AbstractDict, roi::AbstractDict, change::AbstractDict, by::AbstractDict;
                           labels::AbstractVector{<:AbstractString} = roi_review_labels(ROI_LABELS_DEFAULT),
                           at::String = string(now()))
    id = String(roi["id"])
    rev = get!(reviews, id, Dict{String,Any}("status" => "pending"))
    claude = _by_claude(by)

    if get(change, "undo", false) === true
        hist = get(rev, "history", Any[])
        isempty(hist) && return (409, "nothing to undo")
        h = hist[end]
        # Claude may only revert its OWN latest change — reaching past a person's later edit would
        # overwrite it. A person may revert anything.
        claude && !_by_claude(get(h, "by", nothing)) &&
            return (409, "the latest change is a person's; Claude cannot undo it")
        field = String(h["field"])
        _set_field!(rev, field, get(h, "from", nothing), by, at)
        return (200, nothing)
    end

    status = get(change, "status", nothing)
    if status !== nothing
        status = String(status)
        status in ROI_STATUSES || return (400, "status must be one of $(join(ROI_STATUSES, ", "))")
        if claude
            status == "flagged" || return (409, "Claude may flag an ROI, not accept, reject or reset it")
            get(rev, "status", "pending") in ("accepted", "rejected") &&
                return (409, "a person already decided this ROI")
        end
    end
    if claude && (haskey(change, "userLabel") || haskey(change, "note"))
        return (409, "the label and note are the person's; Claude writes claudeLabel")
    end
    if haskey(change, "userLabel")
        ul = String(something(change["userLabel"], ""))
        isempty(ul) || ul in labels || return (400, "userLabel must be one of $(join(labels, ", ")) or empty")
    end
    if haskey(change, "note")
        length(String(something(change["note"], ""))) > ROI_NOTE_MAX &&
            return (400, "note exceeds $ROI_NOTE_MAX characters")
    end
    cl = get(change, "claudeLabel", nothing)
    if cl !== nothing
        err = _validate_claude_label(cl, roi, labels)
        err === nothing || return (400, err)
    end

    status === nothing || _set_field!(rev, "status", status, by, at)
    if haskey(change, "userLabel")
        ul = String(something(change["userLabel"], ""))
        _set_field!(rev, "userLabel", isempty(ul) ? nothing : ul, by, at)
    end
    if haskey(change, "note")
        n = String(strip(String(something(change["note"], ""))))
        _set_field!(rev, "note", isempty(n) ? nothing : n, by, at)
    end
    if cl !== nothing
        stored = Dict{String,Any}(String(k) => v for (k, v) in cl)
        stored["by"] = by
        stored["at"] = at
        _set_field!(rev, "claudeLabel", stored, by, at)
    end
    (200, nothing)
end

"""
    roi_review!(img, suffix, roi_id, change, by) -> (status, error_or_review)

Load → `apply_roi_review!` → save, under the reviews lock. 404 when the set or the ROI is missing.
"""
function roi_review!(img::CciaImage, suffix::AbstractString, roi_id::AbstractString,
                     change::AbstractDict, by::AbstractDict)
    set = load_roi_set(img, suffix)
    set === nothing && return (404, "no ROI set $(suffix)")
    k = findfirst(r -> String(get(r, "id", "")) == roi_id, get(set, "rois", Any[]))
    k === nothing && return (404, "no ROI $(roi_id) in $(suffix)")
    lock(_ROI_REVIEWS_LOCK) do
        reviews = load_roi_reviews(img, suffix)
        st, err = apply_roi_review!(reviews, set["rois"][k], change, by; labels = roi_set_labels(set))
        st == 200 || return (st, err)
        save_roi_reviews!(img, suffix, reviews)
        (200, reviews[String(roi_id)])
    end
end

"""
    roi_list_payload(img, suffix; objects = false) -> Dict

The ROI set merged with its reviews, for the viewer's list and MCP: each ROI carries `review` +
derived `status`; object tables are reduced to `objectLabels` unless `objects = true`. Reviews whose
ROI no longer exists (a re-run with other params) come back under `orphaned`, never dropped.
"""
function roi_list_payload(img::CciaImage, suffix::AbstractString; objects::Bool = false)
    set = load_roi_set(img, suffix)
    reviews = load_roi_reviews(img, suffix)
    out = Dict{String,Any}("suffix" => suffix, "suffixes" => img_rois_suffixes(img))
    set === nothing && return merge(out, Dict{String,Any}("rois" => Any[], "orphaned" => reviews))
    ids = Set{String}()
    rows = Any[]
    for r in get(set, "rois", Any[])
        row = Dict{String,Any}(String(k) => v for (k, v) in r)
        id = String(row["id"])
        push!(ids, id)
        rev = get(reviews, id, nothing)
        row["review"] = rev
        row["status"] = roi_status(rev)
        objs = get(row, "objects", Any[])
        row["objectLabels"] = [Int(o["label"]) for o in objs if haskey(o, "label")]
        objects || delete!(row, "objects")
        push!(rows, row)
    end
    for k in ("version", "generatedAt", "params", "geometry", "valueName", "rankBy", "madeBy", "note")
        haskey(set, k) && (out[k] = set[k])
    end
    out["labels"] = roi_set_labels(set)
    out["rois"] = rows
    out["orphaned"] = Dict{String,Any}(k => v for (k, v) in reviews if !(k in ids))
    out
end

# ── ROI sets Claude adds (docs/todo/ROI_TRIAGE_PLAN.md §7 → *Claude's ROI sets*) ─────────────────
#
# A "Find ROIs" run is not the only way to a list worth stepping through: Claude, looking at the
# data another way (a fragmentation detector in scratch, a table of tracks), ends with candidate
# events — an image, frames, a place, the object ids. `add_roi_set!` writes those as an ROI set of
# the same shape, so the person reviews them in the viewer's ROI list (accept / reject, labels,
# keys) and records them with *View | ROIs*, exactly like a run's set. Rules:
#
# - Claude names objects by label id; their frames and places come from the segmentation's own table
#   (`label_props`), so an id that is not there is refused, never stored.
# - The set records who made it (`madeBy`); it never overwrites an existing set — a taken name gets
#   `_001`, `_002`, … — except Claude's own (`replace = true`), whose reviews stay keyed by ROI id.

const ROI_ADD_MAX_ROIS = 500
const ROI_ADD_MAX_OBJECTS = 500
const ROI_SET_NOTE_MAX = 2048
# Padding about an ROI's objects when no box is given, in L0 pixels (xy) and planes (z): a box is
# judged by what surrounds it, and the movies widen it further (`ROI_CONTEXT_MIN_PX`).
const ROI_ADD_PAD_XY = 10
const ROI_ADD_PAD_Z = 1
const _ROI_SUFFIX_RE = r"^[A-Za-z0-9][A-Za-z0-9_.-]{0,63}$"
# An image size the import did not record: nothing is clamped to it (a guess of 1 frame would pin
# every ROI to frame 0), and a box with no planes given gets plane 0 only.
const _ROI_SIZE_UNKNOWN = Int(typemax(Int32))

"""
    roi_id(t0, t1, box) -> String

Stable ROI id from the time window and box — the Python `roi_utils.roi_id`, so a set Claude adds and
a run's set name the same ROI the same way, and a replaced set keeps the reviews of unchanged ROIs.
"""
function roi_id(t0::Integer, t1::Integer, box::AbstractDict)::String
    key = "$(Int(t0)):$(Int(t1)):" * join((string(Int(box[k])) for k in ("x0", "x1", "y0", "y1", "z0", "z1")), ":")
    "r" * bytes2hex(SHA.sha1(key))[1:8]
end

"""Is `s` a usable ROI set name (a file stem: letters, digits, `_ . -`, ≤ 64 characters)?"""
roi_suffix_ok(s::AbstractString)::Bool = occursin(_ROI_SUFFIX_RE, s)

"""
    roi_free_suffix(taken, want) -> String

`want`, or the first `want_001`, `want_002`, … not in `taken` — `numbered_name`, the movies' and
figures' never-overwrite rule.
"""
roi_free_suffix(taken, want::AbstractString)::String = numbered_name(want, in(taken))

"""
    roi_shape_covering(shape, centroids) -> NamedTuple

`shape` widened on each axis to hold every object in `centroids` (label → `(; t, z, y, x)`): the
segmentation's own table proves those frames and planes exist, so a size recorded too small (the
import's `SizeZ` can be under the store's) never clamps an object out of its own ROI.
"""
function roi_shape_covering(shape, centroids::AbstractDict)
    isempty(centroids) && return shape
    top(k) = maximum(floor(Int, getfield(c, k)) for c in values(centroids)) + 1
    (t = max(shape.t, top(:t)), z = max(shape.z, top(:z)), y = max(shape.y, top(:y)), x = max(shape.x, top(:x)))
end

_roi_last_plane(shape) = shape.z == _ROI_SIZE_UNKNOWN ? 0 : shape.z - 1
_roi_num(v) = v isa Real && isfinite(v) ? Float64(v) : nothing
_roi_int(v) = v isa Integer ? Int(v) : (v isa Real && isfinite(v) && isinteger(v) ? Int(v) : nothing)

"""
    build_roi_set(rois_in, centroids, shape; suffix, value_name, labels, note, by, at) -> (status, set_or_error)

Turn Claude's candidates into an ROI set (`rois/{suffix}.json` shape). Pure: `centroids` maps each
object label it names to `(; t, z, y, x)` in L0 pixels (from the segmentation's table), `shape` is
`(; t, z, y, x)` in pixels. Each candidate in `rois_in` gives any of:

- `objects`: label ids — their frames and places; refused (400) when an id is not in `centroids`
- `t0`, `t1`: the frames (default: the objects' first and last frame)
- `box`: `{x0, x1, y0, y1, z0, z1}` inclusive L0 pixels, or `center` `{x, y, z}` + `radius` (px);
  default: the objects' centroids padded by $(ROI_ADD_PAD_XY) px ($(ROI_ADD_PAD_Z) plane)
- `reason`: why it is a candidate (≤ $(ROI_REASON_MAX) characters), shown on the row
- `score`: Claude's ranking number (default: none — ranked in the order given)

Everything is clamped to `shape`. The order given is the rank. Returns `(200, set)`, else a 400 and
the reason, naming the candidate (1-based) at fault.
"""
function build_roi_set(rois_in::AbstractVector, centroids::AbstractDict, shape;
                       suffix::AbstractString, value_name::AbstractString = "",
                       labels::AbstractVector{<:AbstractString} = roi_review_labels(ROI_LABELS_DEFAULT),
                       note::AbstractString = "", by::AbstractDict = Dict{String,Any}(),
                       at::String = string(now()))
    isempty(rois_in) && return (400, "rois: give at least one ROI")
    length(rois_in) > ROI_ADD_MAX_ROIS && return (400, "rois: at most $(ROI_ADD_MAX_ROIS) ROIs in one set")
    length(note) > ROI_SET_NOTE_MAX && return (400, "note exceeds $(ROI_SET_NOTE_MAX) characters")
    shape = roi_shape_covering(shape, centroids)
    clampi(v, n) = clamp(v, 0, max(0, n - 1))
    out = Any[]
    seen = Set{String}()
    for (i, r) in enumerate(rois_in)
        at_i = "rois[$(i)]"
        r isa AbstractDict || return (400, "$(at_i) must be an object")
        rg(k) = get(r, k, get(r, Symbol(k), nothing))
        ids_in = something(rg("objects"), Any[])
        ids_in isa AbstractVector || return (400, "$(at_i).objects must be a list of label ids")
        length(ids_in) > ROI_ADD_MAX_OBJECTS && return (400, "$(at_i).objects: at most $(ROI_ADD_MAX_OBJECTS)")
        ids = Int[]
        for o in ids_in
            l = _roi_int(o)
            l === nothing && return (400, "$(at_i).objects must be label ids (integers)")
            push!(ids, l)
        end
        !isempty(ids) && isempty(value_name) && return (400, "valueName required to name objects")
        missing_ids = [l for l in ids if !haskey(centroids, l)]
        isempty(missing_ids) ||
            return (400, "$(at_i).objects not in $(value_name): $(join(string.(missing_ids), ", "))")
        objs = [(label = l, c = centroids[l]) for l in ids]

        t0, t1 = _roi_int(rg("t0")), _roi_int(rg("t1"))
        if isempty(objs)
            t0 === nothing && return (400, "$(at_i): give t0 (and t1) or objects")
            t1 === nothing && (t1 = t0)
        else
            ts = [Int(round(o.c.t)) for o in objs]
            t0 === nothing && (t0 = minimum(ts))
            t1 === nothing && (t1 = maximum(ts))
        end
        t0 > t1 && return (400, "$(at_i): t0 > t1")
        t0, t1 = clampi(t0, shape.t), clampi(t1, shape.t)

        box = rg("box"); center = rg("center")
        bx = if box isa AbstractDict
            bg(k) = _roi_num(get(box, k, get(box, Symbol(k), nothing)))
            vals = Dict(k => bg(k) for k in ("x0", "x1", "y0", "y1"))
            any(isnothing, values(vals)) && return (400, "$(at_i).box needs x0, x1, y0, y1 (z0, z1 optional)")
            z0 = something(bg("z0"), 0.0); z1 = something(bg("z1"), Float64(_roi_last_plane(shape)))
            (x0 = vals["x0"], x1 = vals["x1"], y0 = vals["y0"], y1 = vals["y1"], z0 = z0, z1 = z1)
        elseif center isa AbstractDict
            cg(k) = _roi_num(get(center, k, get(center, Symbol(k), nothing)))
            cx, cy = cg("x"), cg("y")
            (cx === nothing || cy === nothing) && return (400, "$(at_i).center needs x and y")
            rad = something(_roi_num(rg("radius")), 16.0)
            rad > 0 || return (400, "$(at_i).radius must be positive")
            cz = cg("z")
            (x0 = cx - rad, x1 = cx + rad, y0 = cy - rad, y1 = cy + rad,
             z0 = cz === nothing ? 0.0 : cz - ROI_ADD_PAD_Z, z1 = cz === nothing ? Float64(_roi_last_plane(shape)) : cz + ROI_ADD_PAD_Z)
        elseif !isempty(objs)
            xs = [o.c.x for o in objs]; ys = [o.c.y for o in objs]; zs = [o.c.z for o in objs]
            (x0 = minimum(xs) - ROI_ADD_PAD_XY, x1 = maximum(xs) + ROI_ADD_PAD_XY,
             y0 = minimum(ys) - ROI_ADD_PAD_XY, y1 = maximum(ys) + ROI_ADD_PAD_XY,
             z0 = minimum(zs) - ROI_ADD_PAD_Z, z1 = maximum(zs) + ROI_ADD_PAD_Z)
        else
            return (400, "$(at_i): give a box, a center, or objects")
        end
        b = Dict{String,Any}("x0" => clampi(floor(Int, bx.x0), shape.x), "x1" => clampi(ceil(Int, bx.x1), shape.x),
                             "y0" => clampi(floor(Int, bx.y0), shape.y), "y1" => clampi(ceil(Int, bx.y1), shape.y),
                             "z0" => clampi(floor(Int, bx.z0), shape.z), "z1" => clampi(ceil(Int, bx.z1), shape.z))
        (b["x0"] > b["x1"] || b["y0"] > b["y1"] || b["z0"] > b["z1"]) && return (400, "$(at_i).box is inverted")

        reason = String(strip(String(something(rg("reason"), ""))))
        length(reason) > ROI_REASON_MAX && return (400, "$(at_i).reason exceeds $(ROI_REASON_MAX) characters")
        score = rg("score")
        score === nothing || _roi_num(score) !== nothing || return (400, "$(at_i).score must be a number")

        id = roi_id(t0, t1, b)
        id in seen && return (400, "$(at_i) repeats an earlier ROI (same frames and box)")
        push!(seen, id)
        cen = isempty(objs) ?
            Dict{String,Any}("t" => (t0 + t1) / 2, "z" => (b["z0"] + b["z1"]) / 2,
                             "y" => (b["y0"] + b["y1"]) / 2, "x" => (b["x0"] + b["x1"]) / 2) :
            Dict{String,Any}(k => sum(getfield(o.c, Symbol(k)) for o in objs) / length(objs) for k in ("t", "z", "y", "x"))
        row = Dict{String,Any}(
            "id" => id, "rank" => i, "site" => i, "score" => score === nothing ? 0.0 : Float64(score),
            "t0" => t0, "t1" => t1, "box" => b, "centroid" => cen,
            "nObjects" => length(objs), "nFrames" => isempty(objs) ? t1 - t0 + 1 : length(unique(round(Int, o.c.t) for o in objs)),
            "objects" => [Dict{String,Any}("label" => o.label, "t" => round(Int, o.c.t), "x" => o.c.x,
                                           "y" => o.c.y, "z" => o.c.z) for o in objs])
        isempty(reason) || (row["reason"] = reason)
        push!(out, row)
    end
    set = Dict{String,Any}(
        "version" => 2, "suffix" => String(suffix), "valueName" => String(value_name), "generatedAt" => at,
        "params" => Dict{String,Any}(), "labels" => collect(String, labels), "rankBy" => String[],
        "madeBy" => by, "rois" => out)
    isempty(strip(note)) || (set["note"] = String(strip(note)))
    (200, set)
end

# Does a replaced ROI show the person what they reviewed: the same objects and the same reason?
_roi_same_content(a, b)::Bool = _roi_labels(a) == _roi_labels(b) && get(a, "reason", "") == get(b, "reason", "")

"""
    roi_person_reviewed(reviews, keep_ids) -> Vector{String}

The ROI ids, not in `keep_ids`, whose review carries a change a person made (any history entry not by
Claude) — what replacing a set without them would orphan from the person's list. Sorted.
"""
function roi_person_reviewed(reviews::AbstractDict, keep_ids)::Vector{String}
    sort!([String(id) for (id, rev) in reviews
           if !(String(id) in keep_ids) && rev isa AbstractDict &&
              any(h -> !_by_claude(get(h, "by", nothing)), get(rev, "history", Any[]))])
end

"""
    roi_set_claude_made(set) -> Bool

Was this ROI set added by Claude (`madeBy.via == "claude"`)? A "Find ROIs" run's set has no `madeBy`.
"""
roi_set_claude_made(set)::Bool = set isa AbstractDict && _by_claude(get(set, "madeBy", nothing))

# The image's size in L0 pixels per axis: the label store's x/y/z when the caller read them
# (`store_dims`, `(; nX, nY, nZ)` — the store wins, the import's meta can disagree on SizeZ), else the
# import's `Size*` meta (as `img_axes` reads it); an axis neither records is `_ROI_SIZE_UNKNOWN`, so
# nothing is clamped on a guess.
function _roi_image_shape(img::CciaImage, store_dims = nothing)
    g(k) = (v = get(img.meta, k, nothing); something(v === nothing || v == "" ? nothing : tryparse_i(v), _ROI_SIZE_UNKNOWN))
    store_dims === nothing && return (t = g("SizeT"), z = g("SizeZ"), y = g("SizeY"), x = g("SizeX"))
    (t = g("SizeT"), z = Int(store_dims.nZ), y = Int(store_dims.nY), x = Int(store_dims.nX))
end

# Object label → (; t, z, y, x) L0 pixels, for the labels asked, from the segmentation's table.
function _roi_object_centroids(img::CciaImage, value_name::AbstractString, labels::AbstractVector{<:Integer})
    out = Dict{Int,NamedTuple{(:t, :z, :y, :x),NTuple{4,Float64}}}()
    isempty(labels) && return out
    df = label_props(img; value_name = value_name) |> view_centroid_cols |> lp -> filter_rows(lp, unique(labels)) |> as_df
    col(n) = n in names(df) ? Float64.(coalesce.(df[!, n], NaN)) : zeros(nrow(df))
    t, z, y, x = col("centroid_t"), col("centroid_z"), col("centroid_y"), col("centroid_x")
    for (k, l) in enumerate(Int.(df.label))
        all(isfinite, (t[k], z[k], y[k], x[k])) && (out[l] = (t = t[k], z = z[k], y = y[k], x = x[k]))
    end
    out
end

"""
    add_roi_set!(img, name, rois_in, by; value_name, labels, note, replace, store_dims) -> (status, payload_or_error)

Write Claude's candidates as the ROI set `name` (see `build_roi_set`): a taken name gets `_001`, …;
`store_dims` is the segmentation store's `(; nX, nY, nZ)` when the caller could read it;
`replace = true` overwrites the set `name` only when Claude made it (else 409). Returns
`(200, (; suffix, nRois, replaced))`; 400 on a bad candidate, 404 on an unknown segmentation.
"""
function add_roi_set!(img::CciaImage, name::AbstractString, rois_in::AbstractVector, by::AbstractDict;
                      value_name::AbstractString = "", labels::AbstractVector = String[],
                      note::AbstractString = "", replace::Bool = false, store_dims = nothing)
    roi_suffix_ok(name) || return (400, "name must be letters, digits, _ . - (≤ 64 characters)")
    !isempty(value_name) && !haskey(img.labels, value_name) && return (404, "no segmentation $(value_name) on this image")
    labs = isempty(labels) ? roi_review_labels(ROI_LABELS_DEFAULT) : roi_review_labels(join(string.(labels), ","))
    ids = Int[]
    for r in rois_in
        r isa AbstractDict || continue
        os = get(r, "objects", get(r, :objects, nothing))
        os isa AbstractVector && append!(ids, [Int(o) for o in os if _roi_int(o) !== nothing])
    end
    cents = isempty(ids) || isempty(value_name) ? Dict{Int,Any}() : _roi_object_centroids(img, value_name, ids)
    lock(_ROI_REVIEWS_LOCK) do
        taken = img_rois_suffixes(img)
        replaced = false
        suffix = if replace && name in taken
            roi_set_claude_made(load_roi_set(img, name)) && _by_claude(by) ||
                return (409, "the ROI set $(name) is not one Claude made; add a new one instead")
            replaced = true
            String(name)
        else
            roi_free_suffix(taken, name)
        end
        shape = roi_shape_covering(_roi_image_shape(img, store_dims), cents)
        st, set = build_roi_set(rois_in, cents, shape; suffix = suffix, value_name = value_name,
                                labels = labs, note = note, by = by)
        st == 200 || return (st, set)
        if replaced
            # an id hashes the frames and box, so a moved ROI is a new one: refuse to orphan a verdict
            # the person gave (their decision, label or note) rather than drop it from their list — or
            # to keep it on an ROI whose objects or reason changed under it
            old = something(load_roi_set(img, suffix), Dict{String,Any}())
            old_rows = Dict(String(r["id"]) => r for r in get(old, "rois", Any[]))
            # label ids mean nothing across segmentations: another valueName changes every ROI's objects
            same_seg = get(old, "valueName", "") == value_name
            ids = Set(String(r["id"]) for r in set["rois"]
                      if !haskey(old_rows, String(r["id"])) || (same_seg && _roi_same_content(old_rows[String(r["id"])], r)))
            lost = roi_person_reviewed(load_roi_reviews(img, suffix), ids)
            isempty(lost) || return (409, "replacing $(suffix) would drop or change the person's reviewed ROI " *
                "$(join(lost, ", ")); keep those ROIs as they are (frames, box, objects, reason), or add a new set")
        end
        sizes, min_per_frame = img_physical_sizes(img)
        set["geometry"] = Dict{String,Any}(
            "shape" => Dict{String,Any}(String(k) => v for (k, v) in pairs(shape) if v != _ROI_SIZE_UNKNOWN),
            "umPerPx" => Dict{String,Any}("z" => sizes[1], "y" => sizes[2], "x" => sizes[3]),
            "frameIntervalS" => min_per_frame * 60)
        p = img_rois_path(img, suffix)
        mkpath(dirname(p))
        write_json_atomic(p, set)
        (200, (; suffix, nRois = length(set["rois"]), replaced))
    end
end
