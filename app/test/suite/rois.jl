# ROI discovery + reviews (docs/todo/ROI_TRIAGE_PLAN.md): the task's params, review labels and QC,
# and the review guard rules behind POST /api/rois/review — who may write what, history, undo, orphans.

const _ROI_PERSON = Dict{String,Any}("profile" => "alice", "via" => "app")
const _ROI_CLAUDE = Dict{String,Any}("profile" => "alice", "via" => "claude")
_roi_fixture() = Dict{String,Any}("id" => "r00000001", "t0" => 10, "t1" => 20,
    "objects" => Any[Dict{String,Any}("label" => 5), Dict{String,Any}("label" => 7)])
const _ROI_LABELS = ["engulfment", "debris", "unsure"]
_roi_claude_label(; kw...) = merge(Dict{String,Any}("label" => "engulfment", "confidence" => 0.8,
    "reason" => "fragment inside the CD169 process", "objectIds" => [5], "frames" => [12]), Dict{String,Any}(String(k) => v for (k, v) in kw))

@testset "roiDiscovery params, review labels and QC" begin
    p = Cecelia.parse_roi_discovery_params(Dict{String,Any}())
    @test p.minObjects == 20 && p.maxRois == 50 && p.roisSuffix == "default" && isempty(p.rankBy)
    @test roi_review_labels(p.reviewLabels) == ["of interest", "artefact", "unsure"]
    @test roi_review_labels(" a, b ,, a,c ") == ["a", "b", "c"]               # trimmed, de-duplicated
    @test length(roi_review_labels(join(string.(1:30), ","))) == Cecelia.ROI_LABELS_MAX
    @test roi_set_labels(Dict{String,Any}("labels" => ["x"])) == ["x"]
    @test roi_set_labels(Dict{String,Any}()) == roi_review_labels(Cecelia.ROI_LABELS_DEFAULT)

    good = Dict{String,Any}("pops" => ["B/qc/frags"], "roisSuffix" => "frags")
    @test begin validate_params(RoiDiscovery(), good); true end
    @test_throws ParamValidationError validate_params(RoiDiscovery(), merge(good, Dict{String,Any}("minObjects" => 1)))
    @test_throws ParamValidationError validate_params(RoiDiscovery(), Dict{String,Any}("roisSuffix" => "x"))

    codes(f) = Set(String(x["code"]) for x in f)
    @test codes(Cecelia._roi_discovery_findings(0, 0)) == Set(["rois.no_objects"])
    @test codes(Cecelia._roi_discovery_findings(100, 0)) == Set(["rois.none_found"])
    @test isempty(Cecelia._roi_discovery_findings(100, 5))
end

@testset "ROI review: the person decides, Claude proposes" begin
    roi = _roi_fixture()
    rv = Dict{String,Any}()
    # Claude labels and flags; it cannot accept, reject, or write the person's fields
    @test apply_roi_review!(rv, roi, Dict{String,Any}("claudeLabel" => _roi_claude_label()), _ROI_CLAUDE; labels = _ROI_LABELS)[1] == 200
    @test roi_status(rv["r00000001"]) == "claude-labelled"
    @test rv["r00000001"]["claudeLabel"]["by"]["via"] == "claude"
    @test apply_roi_review!(rv, roi, Dict{String,Any}("status" => "accepted"), _ROI_CLAUDE)[1] == 409
    @test apply_roi_review!(rv, roi, Dict{String,Any}("status" => "rejected"), _ROI_CLAUDE)[1] == 409
    @test apply_roi_review!(rv, roi, Dict{String,Any}("userLabel" => "debris"), _ROI_CLAUDE; labels = _ROI_LABELS)[1] == 409
    @test apply_roi_review!(rv, roi, Dict{String,Any}("note" => "x"), _ROI_CLAUDE)[1] == 409
    @test apply_roi_review!(rv, roi, Dict{String,Any}("status" => "flagged"), _ROI_CLAUDE)[1] == 200
    # the person accepts; Claude can no longer flag it
    @test apply_roi_review!(rv, roi, Dict{String,Any}("status" => "accepted", "userLabel" => "engulfment"), _ROI_PERSON; labels = _ROI_LABELS)[1] == 200
    @test roi_status(rv["r00000001"]) == "accepted"
    @test apply_roi_review!(rv, roi, Dict{String,Any}("status" => "flagged"), _ROI_CLAUDE)[1] == 409
    # every change is attributed history
    hist = rv["r00000001"]["history"]
    @test [h["field"] for h in hist] == ["claudeLabel", "status", "status", "userLabel"]
    @test hist[end]["by"]["via"] == "app"
end

@testset "ROI review: hallucinated ids / frames and bad values are refused" begin
    roi = _roi_fixture(); rv = Dict{String,Any}()
    bad(cl) = apply_roi_review!(rv, roi, Dict{String,Any}("claudeLabel" => cl), _ROI_CLAUDE; labels = _ROI_LABELS)[1]
    @test bad(_roi_claude_label(objectIds = [5, 99])) == 400     # 99 is not in this ROI
    @test bad(_roi_claude_label(frames = [25])) == 400           # outside t0..t1
    @test bad(_roi_claude_label(label = "cat")) == 400           # not one of the set's labels
    @test bad(_roi_claude_label(confidence = 1.5)) == 400
    @test bad(_roi_claude_label(reason = " ")) == 400
    @test apply_roi_review!(rv, roi, Dict{String,Any}("status" => "done"), _ROI_PERSON)[1] == 400
    @test apply_roi_review!(rv, roi, Dict{String,Any}("userLabel" => "cat"), _ROI_PERSON; labels = _ROI_LABELS)[1] == 400
    @test apply_roi_review!(rv, roi, Dict{String,Any}("userLabel" => "debris"), _ROI_PERSON; labels = _ROI_LABELS)[1] == 200
    @test apply_roi_review!(rv, roi, Dict{String,Any}("note" => repeat("x", 3000)), _ROI_PERSON)[1] == 400
    @test !haskey(get(rv, "r00000001", Dict()), "claudeLabel")   # nothing stored by a refused write
end

@testset "ROI review: undo is reversible and Claude can only undo its own latest change" begin
    roi = _roi_fixture(); rv = Dict{String,Any}()
    @test apply_roi_review!(rv, roi, Dict{String,Any}("undo" => true), _ROI_PERSON)[1] == 409   # empty
    apply_roi_review!(rv, roi, Dict{String,Any}("status" => "flagged"), _ROI_CLAUDE)
    apply_roi_review!(rv, roi, Dict{String,Any}("note" => "check z"), _ROI_PERSON)
    # the latest change is the person's → Claude may not reach past it
    @test apply_roi_review!(rv, roi, Dict{String,Any}("undo" => true), _ROI_CLAUDE)[1] == 409
    @test apply_roi_review!(rv, roi, Dict{String,Any}("undo" => true), _ROI_PERSON)[1] == 200
    @test !haskey(rv["r00000001"], "note")
    @test rv["r00000001"]["history"][end]["field"] == "note"     # the undo is itself recorded
    @test rv["r00000001"]["status"] == "flagged"
end

@testset "ROI list payload: reviews merge by id, orphans are kept" begin
    proj = create_project!(name = "rois-test-$(rand(1000:9999))")
    s = add_set!(proj; name = "s"); img = add_image!(s; name = "a"); save!(img)
    try
        mkpath(img_rois_dir(img))
        set = Dict{String,Any}("version" => 2, "labels" => _ROI_LABELS,
                               "rois" => Any[merge(_roi_fixture(), Dict{String,Any}("rank" => 1))])
        write_json_atomic(img_rois_path(img, "default"), set)
        @test roi_review!(img, "default", "r00000001", Dict{String,Any}("status" => "rejected"), _ROI_PERSON)[1] == 200
        @test roi_review!(img, "default", "rNOPE", Dict{String,Any}("status" => "rejected"), _ROI_PERSON)[1] == 404
        @test roi_review!(img, "missing", "r00000001", Dict{String,Any}("status" => "rejected"), _ROI_PERSON)[1] == 404
        out = roi_list_payload(img, "default")
        @test out["rois"][1]["status"] == "rejected"
        @test out["labels"] == _ROI_LABELS
        # a label is checked against THIS set's labels
        @test roi_review!(img, "default", "r00000001", Dict{String,Any}("userLabel" => "debris"), _ROI_PERSON)[1] == 200
        @test roi_review!(img, "default", "r00000001", Dict{String,Any}("userLabel" => "artefact"), _ROI_PERSON)[1] == 400
        @test out["rois"][1]["objectLabels"] == [5, 7]
        @test !haskey(out["rois"][1], "objects")
        @test haskey(roi_list_payload(img, "default"; objects = true)["rois"][1], "objects")
        @test isempty(out["orphaned"])
        # a re-run with other params writes other ids; the old review is reported, not dropped
        write_json_atomic(img_rois_path(img, "default"),
                          Dict{String,Any}("rois" => Any[merge(_roi_fixture(), Dict{String,Any}("id" => "r00000002"))]))
        out2 = roi_list_payload(img, "default")
        @test out2["rois"][1]["status"] == "pending"
        @test haskey(out2["orphaned"], "r00000001")
        @test isfile(img_roi_reviews_path(img, "default"))
    finally
        rm(proj.root; recursive = true, force = true)
    end
end

# ── ROI sets Claude adds (add_roi_set!, build_roi_set) ────────────────────────────────────────────
const _ROI_SHAPE = (t = 50, z = 10, y = 100, x = 100)
_roi_cents() = Dict(11 => (t = 20.0, z = 4.0, y = 30.0, x = 40.0), 12 => (t = 22.0, z = 5.0, y = 34.0, x = 46.0))

@testset "Claude ROI set: ids match the Python roi_id" begin
    # golden: python/cecelia/utils/roi_utils.py::roi_id(2, 5, box) — sha1 of "2:5:1:2:3:4:0:1"
    box = Dict("x0" => 1, "x1" => 2, "y0" => 3, "y1" => 4, "z0" => 0, "z1" => 1)
    @test Cecelia.roi_id(2, 5, box) == "r26029778"
end

@testset "Claude ROI set: built from object ids, boxes and centres" begin
    st, set = build_roi_set(Any[Dict{String,Any}("objects" => [11, 12], "reason" => "pieces split off"),
                                Dict{String,Any}("t0" => 3, "t1" => 60, "center" => Dict("x" => 5, "y" => 95), "radius" => 10),
                                Dict{String,Any}("t0" => 7, "box" => Dict("x0" => 10, "x1" => 20, "y0" => 10, "y1" => 20))],
                            _roi_cents(), _ROI_SHAPE; suffix = "frag", value_name = "cells", labels = ["real", "flicker"],
                            by = _ROI_CLAUDE)
    @test st == 200
    r1, r2, r3 = set["rois"]
    # objects: frames from their own table, box = their centroids padded 10 px / 1 plane
    @test (r1["t0"], r1["t1"]) == (20, 22) && r1["nObjects"] == 2 && r1["rank"] == 1
    @test r1["box"] == Dict("x0" => 30, "x1" => 56, "y0" => 20, "y1" => 44, "z0" => 3, "z1" => 6)
    @test [o["label"] for o in r1["objects"]] == [11, 12] && r1["reason"] == "pieces split off"
    @test r1["id"] == Cecelia.roi_id(20, 22, r1["box"])
    # a centre near the edge and frames past the end are clamped to the image
    @test r2["box"]["x0"] == 0 && r2["box"]["y1"] == 99 && r2["t1"] == 49 && r2["box"]["z1"] == 9
    @test (r3["t0"], r3["t1"]) == (7, 7) && r3["nObjects"] == 0 && (r3["box"]["z0"], r3["box"]["z1"]) == (0, 9)
    @test set["labels"] == ["real", "flicker"] && set["madeBy"]["via"] == "claude" && set["valueName"] == "cells"
    # a centre with a plane: that plane ± 1; a one-pixel-wide box is a box, not an inverted one
    st, s2 = build_roi_set(Any[Dict{String,Any}("t0" => 1, "center" => Dict("x" => 50, "y" => 50, "z" => 4), "radius" => 3),
                               Dict{String,Any}("t0" => 1, "box" => Dict("x0" => 10, "x1" => 10, "y0" => 10, "y1" => 12))],
                           _roi_cents(), _ROI_SHAPE; suffix = "c")
    @test st == 200 && (s2["rois"][1]["box"]["z0"], s2["rois"][1]["box"]["z1"]) == (3, 5)
    @test s2["rois"][1]["box"]["x0"] == 47 && s2["rois"][1]["box"]["x1"] == 53 && s2["rois"][1]["box"]["y1"] == 53
    @test s2["rois"][2]["centroid"]["x"] == 10 && s2["rois"][2]["centroid"]["y"] == 11   # a box's middle
    @test (s2["rois"][2]["box"]["x0"], s2["rois"][2]["box"]["x1"]) == (10, 10)
    @test roi_set_claude_made(set) && !roi_set_claude_made(Dict{String,Any}("rois" => Any[]))
end

@testset "Claude ROI set: stray ids and bad candidates are refused" begin
    b(r; vn = "cells") = build_roi_set(Any[r], _roi_cents(), _ROI_SHAPE; suffix = "x", value_name = vn)
    st, msg = b(Dict{String,Any}("objects" => [11, 99]))
    @test st == 400 && occursin("99", msg) && occursin("rois[1]", msg)
    @test b(Dict{String,Any}("objects" => [11]); vn = "")[1] == 400                 # ids need a segmentation
    @test b(Dict{String,Any}("reason" => "nowhere"))[1] == 400                      # no place at all
    @test b(Dict{String,Any}("t0" => 9, "t1" => 3, "center" => Dict("x" => 1, "y" => 1)))[1] == 400
    @test b(Dict{String,Any}("objects" => [11], "reason" => "x"^(Cecelia.ROI_REASON_MAX + 1)))[1] == 400
    @test build_roi_set(Any[], _roi_cents(), _ROI_SHAPE; suffix = "x")[1] == 400
    @test b(Dict{String,Any}("t0" => 1, "center" => Dict("x" => 5, "y" => 5), "radius" => 0))[1] == 400
    @test b(Dict{String,Any}("t0" => 1, "box" => Dict("x0" => 9, "x1" => 3, "y0" => 1, "y1" => 4)))[1] == 400   # x alone inverted
    two = Dict{String,Any}("objects" => [11])
    @test build_roi_set(Any[two, two], _roi_cents(), _ROI_SHAPE; suffix = "x", value_name = "cells")[1] == 400
end

@testset "Claude ROI set: names never overwrite, replace only Claude's own" begin
    @test roi_free_suffix(["a"], "b") == "b"
    @test roi_free_suffix(["a", "a_001"], "a") == "a_002"
    @test roi_suffix_ok("frag_events-1") && !roi_suffix_ok("../x") && !roi_suffix_ok("")
    proj = create_project!(name = "rois-add-$(rand(1000:9999))")
    s = add_set!(proj; name = "s"); img = add_image!(s; name = "a")
    img.meta["SizeT"] = "50"; img.meta["SizeZ"] = "10"; img.meta["SizeY"] = "100"; img.meta["SizeX"] = "100"
    save!(img)
    try
        cand = Any[Dict{String,Any}("t0" => 5, "t1" => 9, "center" => Dict("x" => 50, "y" => 50), "reason" => "a split")]
        st, out = add_roi_set!(img, "frag", cand, _ROI_CLAUDE)
        @test st == 200 && out.suffix == "frag" && out.nRois == 1 && !out.replaced
        # the viewer list reads it like a run's set, with the reason and the maker
        pl = roi_list_payload(img, "frag")
        @test pl["rois"][1]["reason"] == "a split" && pl["madeBy"]["via"] == "claude"
        @test pl["geometry"]["shape"]["t"] == 50
        # a taken name gets a new one; the first set is untouched
        @test add_roi_set!(img, "frag", cand, _ROI_CLAUDE)[2].suffix == "frag_001"
        # the person reviews; Claude replaces its own set and the review of the unchanged ROI stays
        rid = pl["rois"][1]["id"]
        @test roi_review!(img, "frag", rid, Dict{String,Any}("status" => "accepted"), _ROI_PERSON)[1] == 200
        st, out = add_roi_set!(img, "frag", cand, _ROI_CLAUDE; replace = true)
        @test st == 200 && out.replaced && out.suffix == "frag"
        @test roi_list_payload(img, "frag")["rois"][1]["status"] == "accepted"
        # …but a replace that moves the reviewed ROI (new frames → new id) would orphan the verdict: refused
        moved = Any[Dict{String,Any}("t0" => 4, "t1" => 12, "center" => Dict("x" => 50, "y" => 50))]
        st, msg = add_roi_set!(img, "frag", moved, _ROI_CLAUDE; replace = true)
        @test st == 409 && occursin(rid, msg)
        @test roi_list_payload(img, "frag")["rois"][1]["id"] == rid                  # the set is unchanged
        # same frames and box (same id) but another reason: the verdict would sit on what they never saw
        reworded = Any[merge(cand[1], Dict{String,Any}("reason" => "a merge, not a split"))]
        @test add_roi_set!(img, "frag", reworded, _ROI_CLAUDE; replace = true)[1] == 409
        # same frames, box and reason on another segmentation: the outlines would be other objects
        @test add_roi_set!(img, "frag", cand, _ROI_CLAUDE; replace = true, value_name = "")[1] == 200   # unchanged: fine
        img.labels["nuclei"] = ["nuclei.zarr"]
        @test add_roi_set!(img, "frag", cand, _ROI_CLAUDE; replace = true, value_name = "nuclei")[1] == 409
        # Claude's own label on an ROI is not a person's verdict: that one may move
        rid2 = roi_list_payload(img, "frag_001")["rois"][1]["id"]
        @test roi_review!(img, "frag_001", rid2, Dict{String,Any}("claudeLabel" => Dict{String,Any}(
            "label" => "artefact", "confidence" => 0.5, "reason" => "r")), _ROI_CLAUDE)[1] == 200
        @test add_roi_set!(img, "frag_001", moved, _ROI_CLAUDE; replace = true)[1] == 200
        # a run's set (no madeBy) is never replaced, and a person's call cannot replace Claude's
        write_json_atomic(img_rois_path(img, "run"), Dict{String,Any}("rois" => Any[]))
        @test add_roi_set!(img, "run", cand, _ROI_CLAUDE; replace = true)[1] == 409
        @test add_roi_set!(img, "frag", cand, _ROI_PERSON; replace = true)[1] == 409
        @test add_roi_set!(img, "../x", cand, _ROI_CLAUDE)[1] == 400
        @test add_roi_set!(img, "x", Any[Dict{String,Any}("objects" => [1])], _ROI_CLAUDE)[1] == 400   # ids, no segmentation
        @test add_roi_set!(img, "x", Any[Dict{String,Any}("objects" => [1])], _ROI_CLAUDE; value_name = "nope")[1] == 404
    finally
        rm(proj.root; recursive = true, force = true)
    end
end

@testset "Claude ROI set: objects are placed from the segmentation's own table" begin
    fx = fixture_for(:cells, :movie)
    td = mktempdir(); mkpath(joinpath(td, "labelProps"))
    cp(fixture_table(fx), joinpath(td, "labelProps", "T.h5ad"))
    img = CciaImage(; uid = "roiAddT", dir = td)
    img.label_props = Dict{String,Any}("T" => "T.h5ad", "_active" => "T")
    img.labels["T"] = ["T.zarr"]   # a registered segmentation (add_roi_set! checks the name)
    df = label_props(img; value_name = "T") |> view_centroid_cols |> as_df
    a, b = Int(df.label[1]), Int(df.label[end])
    st, out = add_roi_set!(img, "ev", Any[Dict{String,Any}("objects" => [a, b])], _ROI_CLAUDE; value_name = "T")
    @test st == 200
    r = roi_list_payload(img, "ev"; objects = true)["rois"][1]
    @test r["objectLabels"] == [a, b]
    want_t = sort(round.(Int, [df.centroid_t[1], df.centroid_t[end]]))
    @test (r["t0"], r["t1"]) == (want_t[1], want_t[2])
    @test r["objects"][1]["x"] ≈ df.centroid_x[1] && r["objects"][2]["y"] ≈ df.centroid_y[end]
    @test r["box"]["x0"] <= floor(Int, min(df.centroid_x[1], df.centroid_x[end]))
    stray = maximum(df.label) + 1000
    st, msg = add_roi_set!(img, "ev2", Any[Dict{String,Any}("objects" => [a, stray])], _ROI_CLAUDE; value_name = "T")
    @test st == 400 && occursin(string(stray), msg)
end
