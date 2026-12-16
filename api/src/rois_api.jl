# ── ROI list routes (docs/todo/ROI_TRIAGE_PLAN.md §7) ─────────────────────────────────────────
# The viewer's ROI section and (P2) the MCP `roi_*` tools read and write ONE surface: the ROI set a
# `spatialAnalysis.roiDiscovery` run wrote, merged with its reviews. Thin handlers — the guard rules
# (what Claude may write, history, undo) live in `app/src/rois.jl::apply_roi_review!`.

using JSON3

# The ROI suffix to show: the asked-for one, else `default` when it exists, else the first on disk.
function _rois_suffix(img::CciaImage, asked::AbstractString)::String
    isempty(asked) || return String(asked)
    have = img_rois_suffixes(img)
    ("default" in have || isempty(have)) ? "default" : first(have)
end

"""
    GET /api/rois?projectUid&imageUid[&suffix][&objects=1]

Reply: `roi_list_payload` — `{suffix, suffixes, rois:[{id, rank, score, type, t0, t1, box, centroid,
nObjects, cues, objectLabels, review, status, objects?}], orphaned, params, geometry, generatedAt}`.
No ROI set yet → `rois: []` with the `suffixes` that do exist (none → run "Find ROIs" first).
"""
function api_rois_list(req::HTTP.Request)
    q = HTTP.queryparams(HTTP.URI(req.target))
    img, err = _gating_image(get(q, "projectUid", ""), get(q, "imageUid", ""))
    err === nothing || return err
    # the viewer's remembered set is per browser, not per image: one this image lacks falls back to its
    # own default, so an image whose only set is another name (e.g. one Claude added) still lists it
    asked = get(q, "suffix", "")
    suffix = _rois_suffix(img, asked in img_rois_suffixes(img) ? asked : "")
    200, JSON3.write(roi_list_payload(img, suffix; objects = get(q, "objects", "") in ("1", "true")))
end

"""
    POST /api/rois/review

Body: `{ projectUid, imageUid, suffix, roiId, status?, userLabel?, note?, claudeLabel?, undo? }`
Reply: `{ ok: true, roiId, review }`; 400 on a bad value, 404 for an unknown set/ROI, 409 when the
caller may not make this change (a call from Claude — `X-Cecelia-Client: claude` — proposes: it can
set `claudeLabel` and flag, never accept/reject or touch the person's label/note). Every change is
attributed (`author_stamp()`) and appended to the ROI's history; `undo: true` reverts the latest.
Broadcasts `rois:changed` so every open list refreshes.
"""
function api_rois_review(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    pu, iu = _wstr(body, :projectUid), _wstr(body, :imageUid)
    img, err = _gating_image(pu, iu)
    err === nothing || return err
    roi_id = _wstr(body, :roiId)
    isempty(roi_id) && return _gerr(400, "roiId required")
    suffix = _rois_suffix(img, _wstr(body, :suffix))
    change = Dict{String,Any}()
    for k in ("status", "userLabel", "note", "claudeLabel", "undo")
        haskey(body, Symbol(k)) || continue
        v = body[Symbol(k)]
        change[k] = v isa AbstractDict ? JSON3.read(JSON3.write(v), Dict{String,Any}) :
                    v isa AbstractVector ? collect(v) : v
    end
    isempty(change) && return _gerr(400, "nothing to change")
    st, out = roi_review!(img, suffix, roi_id, change, author_stamp())
    st == 200 || return _gerr(st, out)
    broadcast_ws(Dict{String,Any}("type" => "rois:changed", "projectUid" => pu,
                                  "imageUid" => iu, "suffix" => suffix, "roiId" => roi_id))
    200, JSON3.write((; ok = true, roiId = roi_id, review = out))
end

"""
    POST /api/rois/add

Body: `{ projectUid, imageUid, name, valueName?, rois: [{objects?, t0?, t1?, box? | center? + radius?,
reason?, score?}], labels?, note?, replace? }` — candidates Claude found another way, written as an
ROI set the viewer's ROI list reviews like a "Find ROIs" run's (`app/src/rois.jl::add_roi_set!`).
Reply: `{ ok, suffix, nRois, replaced }` — `suffix` is the name used (a taken one gets `_001`, …).
400 on a bad candidate (named), 404 on an unknown image or segmentation, 409 on `replace` of a set
Claude did not make. Broadcasts `rois:changed` so an open list picks the new set up.
"""
function api_rois_add(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    pu, iu = _wstr(body, :projectUid), _wstr(body, :imageUid)
    img, err = _gating_image(pu, iu)
    err === nothing || return err
    rois = get(body, :rois, nothing)
    rois isa AbstractVector || return _gerr(400, "rois must be a list")
    rois_in = [r isa AbstractDict ? JSON3.read(JSON3.write(r), Dict{String,Any}) : r for r in rois]
    labels = get(body, :labels, nothing)
    labels = labels isa AbstractVector ? String[string(x) for x in labels] : String[]
    vn = _wstr(body, :valueName)
    # the segmentation store's own x/y/z (metadata only): the import's SizeZ can be short of it
    dims = isempty(vn) || !haskey(img.labels, vn) ? nothing :
           try label_store_dims(img_labels_path(img, vn)) catch; nothing end
    st, out = try
        add_roi_set!(img, _wstr(body, :name, "claude"), rois_in, author_stamp();
                     value_name = vn, labels = labels, note = _wstr(body, :note),
                     replace = get(body, :replace, false) === true, store_dims = dims)
    catch e
        (500, "could not add the ROI set: $(sprint(showerror, e))")
    end
    st == 200 || return _gerr(st, out)
    broadcast_ws(Dict{String,Any}("type" => "rois:changed", "projectUid" => pu,
                                  "imageUid" => iu, "suffix" => out.suffix))
    200, JSON3.write((; ok = true, out...))
end
