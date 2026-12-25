# ── Adding / removing a member never writes back a stale sibling ─────────────
# `add_image!` / `delete_image!` / `add_set!` / `delete_set!` used to persist through a full `save!`,
# which also re-wrote every image the in-memory set held — dropping whatever a task had committed to a
# sibling since it was loaded (the import's filepath + calibration, a segmentation's labels).
@testset "manifest adds/removes keep sibling task output" begin
    proj = create_project!(name="manifest-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    a    = add_image!(s; name="a")
    Cecelia.commit_state!(a) do raw          # a task's output, committed behind the loaded object's back
        raw["filepath"] = Dict{String,Any}("default" => "x.ome.zarr", "_active" => "default")
        raw["meta"]     = Dict{String,Any}("PhysicalSizeX" => 0.8)
    end
    kept() = (r = init_object(proj.uid, a.uid); r.filepath["default"] == "x.ome.zarr" &&
                                                 r.meta["PhysicalSizeX"] == 0.8)
    b = add_image!(s; name="b")
    @test kept()
    delete_image!(s, b.uid)
    @test kept()
    s2 = add_set!(proj; name="s2")
    @test kept()
    delete_set!(proj, s2.uid)
    @test kept()
    s3 = add_set!(proj; name="s3")
    move_image!(proj, a.uid, s.uid, s3.uid)
    @test kept()
    move_image!(proj, a.uid, s3.uid, s.uid)
    delete_set!(proj, s3.uid)
    # the manifests on disk still say exactly what the objects say
    p2 = load_project(proj.uid)
    @test p2.set_uids == [s.uid]
    @test only(sets(p2)).image_uids == [a.uid]

    rm(proj.root; recursive=true)
end

# ── Legacy `kind` on disk is silently ignored ────────────────────────────────
# Guards the on-disk contract: a pre-existing ccid.json/project.json with a `kind` key must load
# cleanly (no field on the struct) and the next save! must strip it. Project-wide static/live/flow
# distinction was dropped in favour of per-image axis gating (Cecelia.task_applies).
@testset "Legacy `kind` on disk — ignored + stripped" begin
    proj = create_project!(name="legacy-kind-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")

    # Inject legacy `kind` back into every ccid.json / project.json on disk
    for f in (joinpath(proj.root, "project.json"),
              joinpath(s._dir, "ccid.json"),
              joinpath(img._dir, "ccid.json"))
        raw = Dict{String,Any}(String(k) => v for (k, v) in JSON3.read(read(f, String)))
        raw["kind"] = "live"
        open(f, "w") do io; JSON3.pretty(io, raw); end
    end

    # Load — must not error, must not surface `kind` as a struct field
    loaded = load_project(proj.uid)
    @test !hasfield(typeof(loaded), :kind)
    r_img = init_object(proj.uid, img.uid)
    @test r_img isa CciaImage
    @test !hasfield(typeof(r_img), :kind)

    # save! strips `kind` from disk
    save!(loaded)
    for f in (joinpath(proj.root, "project.json"),
              joinpath(s._dir, "ccid.json"),
              joinpath(img._dir, "ccid.json"))
        raw = JSON3.read(read(f, String))
        @test !haskey(raw, :kind)
    end
    rm(proj.root; recursive=true)
end

# ── Image round-trip (status + attr) ────────────────────────────────────────
# Regression guard: save!(img) must persist status and attr, not silently drop them.
@testset "Image status/attr round-trip" begin
    proj = create_project!(name="rt-test-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")
    img.status = IMAGE_DONE
    img.attr["condition"] = "treated"
    save!(img)
    r = init_object(proj.uid, img.uid)
    @test r isa CciaImage
    @test r.status == IMAGE_DONE
    @test get(r.attr, "condition", "") == "treated"
    rm(proj.root; recursive=true)
end

# ── Task subdirs: none pre-created, dead ones cleared on load ───────────────
# An image folder holds only what has actually run — every writer makes its own directory, so nothing
# is created up front (the `[dirs.tasks]` pre-create table is gone). The eight names no writer in the
# codebase uses are shed when an old image loads — ONLY if empty, and never a name a live writer uses.
@testset "New image gets no task subdirs" begin
    proj = create_project!(name="nodirs-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")
    # ccid.json and nothing else — the image dir describes what has run, and nothing has
    @test readdir(img._dir) == ["ccid.json"]
    @test !isdir(joinpath(img._dir, "labels"))
    rm(proj.root; recursive=true)
end

@testset "Legacy task subdirs dropped on load" begin
    proj = create_project!(name="deaddir-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")
    live = ("logs", "labels", "labelProps", "data", "tasks")
    for sub in (Cecelia._DEAD_TASK_DIRS..., live...); mkpath(joinpath(img._dir, sub)); end
    init_object(proj.uid, img.uid)
    for sub in Cecelia._DEAD_TASK_DIRS
        @test !isdir(joinpath(img._dir, sub))
    end
    # a live name is never shed, even when empty — removing one would race the task that just made it
    for sub in live
        @test isdir(joinpath(img._dir, sub))
    end

    # a non-empty one is somebody's data, whatever we think wrote it
    mkpath(joinpath(img._dir, "mesh"))
    write(joinpath(img._dir, "mesh", "keep.txt"), "x")
    init_object(proj.uid, img.uid)
    @test isfile(joinpath(img._dir, "mesh", "keep.txt"))
    rm(proj.root; recursive=true)
end

# The one name that survived `[dirs.tasks]`, now a constant rather than a config lookup.
# Build the base with `joinpath` and reuse it on both sides: a literal "/x/y" keeps its forward
# slashes on Windows while `joinpath` appends a backslash, so hardcoding either separator asserts
# the platform rather than the behaviour.
@testset "task_run_dir is <base>/tasks" begin
    base = joinpath("x", "y")
    @test Cecelia.task_run_dir(base) == joinpath(base, "tasks")
    @test basename(Cecelia.task_run_dir(base)) == "tasks"
end

# ── Branch labels round-trip (BRANCHING_PLAN.md Decision 6) ──────────────────
# Skeleton (branch) label sets live in a dedicated `branch_labels` field, NOT in the generic
# `labels` dict, so the labels/measure/tracking pickers never see branch labels. Guards: the
# field survives save!/init_object, its accessor resolves the disk path from branchLabels/,
# and a legacy ccid.json without the key still loads (defaults to empty).
@testset "Branch labels round-trip" begin
    proj = create_project!(name="branch-rt-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")
    @test isempty(img.branch_labels)
    img.branch_labels["stroma"] = ["stroma.zarr"]
    save!(img)
    r = init_object(proj.uid, img.uid)
    @test r isa CciaImage
    @test r.branch_labels["stroma"] == ["stroma.zarr"]
    @test img_branch_labels_dir(r) == joinpath(r._dir, "branchLabels")
    @test img_branch_labels_path(r, "stroma") == joinpath(r._dir, "branchLabels", "stroma.zarr")
    # unregistered value_name falls back to {value_name}.zarr (write path)
    @test img_branch_labels_path(r, "shg") == joinpath(r._dir, "branchLabels", "shg.zarr")

    # legacy ccid.json (no branch_labels key) → empty
    ccid = joinpath(r._dir, "ccid.json")
    raw  = Dict{String,Any}(String(k) => v for (k, v) in JSON3.read(read(ccid, String)))
    delete!(raw, "branch_labels")
    open(ccid, "w") do io; JSON3.write(io, raw); end
    legacy = init_object(proj.uid, img.uid)
    @test isempty(legacy.branch_labels)
    rm(proj.root; recursive=true)
end

# ── resolve_version — inner-axis companion to resolve_value_name ─────────────
# Legacy shape (bare scalar / vector at the value_name key) always resolves to `v1`.
# Struct field types are not widened in P1b, so today every real project resolves this way;
# the new-shape branch is exercised via unit tests in labelprops.jl (`unversion_value`). End-to-end
# proof through a real struct happens in P2 when writers start producing versioned entries.
# See docs/todo/VN_VERSIONING_PLAN.md.
@testset "resolve_version — legacy always resolves to v1" begin
    proj = create_project!(name="resolve-ver-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")
    img.filepath["default"] = "ccidImage.ome.zarr"
    img.filepath[VERSIONED_ACTIVE_KEY] = "default"
    img.label_props["default"] = "default.h5ad"
    img.label_props[VERSIONED_ACTIVE_KEY] = "default"
    img.labels["default"] = ["labels.zarr"]

    @test resolve_version(img, :filepath) == LATEST_DEFAULT_VAL
    @test resolve_version(img, :label_props) == LATEST_DEFAULT_VAL
    @test resolve_version(img, :labels) == LATEST_DEFAULT_VAL
    @test resolve_version(img, :filepath, "default") == LATEST_DEFAULT_VAL
    # Missing value_name entry still resolves to v1 (the default), not an error.
    @test resolve_version(img, :filepath, "nonexistent") == LATEST_DEFAULT_VAL
    rm(proj.root; recursive=true)
end

# ── img_*_path helpers ignore the `version` kwarg on legacy shape ────────────
# Backward-compat verification: passing an explicit `version` on today's data must not change the
# result (the entry is a bare scalar, so `unversion_value` returns it unchanged either way).
@testset "img_*_path — legacy shape, version kwarg is a no-op" begin
    proj = create_project!(name="ver-noop-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")
    img.filepath["default"] = "ccidImage.ome.zarr"
    img.filepath[VERSIONED_ACTIVE_KEY] = "default"
    img.label_props["default"] = "default.h5ad"
    img.label_props[VERSIONED_ACTIVE_KEY] = "default"
    img.labels["default"] = ["labels.zarr"]
    img.branch_labels["stroma"] = ["stroma.zarr"]

    for ver in (nothing, "v1", "v99")
        @test img_filepath(img; version = ver) == joinpath(img_zero_dir(img), "ccidImage.ome.zarr")
        @test img_label_props_path(img, "default"; version = ver) ==
              joinpath(img_label_props_dir(img), "default.h5ad")
        @test img_labels_path(img, "default"; version = ver) ==
              joinpath(img_labels_dir(img), "labels.zarr")
        @test img_branch_labels_path(img, "stroma"; version = ver) ==
              joinpath(img_branch_labels_dir(img), "stroma.zarr")
    end
    rm(proj.root; recursive=true)
end

# ── Reserved value_name suffixes ─────────────────────────────────────────────
# __tracks and __branch are companion-table markers, not legal user segmentation names.
@testset "Reserved value_name suffixes" begin
    @test  is_reserved_value_name("stroma__tracks")
    @test  is_reserved_value_name("stroma__branch")
    @test !is_reserved_value_name("stroma")
    @test !is_reserved_value_name("stroma.branch")   # dot-suffix is the old R convention; not reserved
end

# ── Per-image user flags (included / note / rating) round-trip ───────────────
# Guards: new images default to included + not rated; the flags survive save!/init_object; and a
# legacy ccid.json with none of the keys loads as included (the accessor never sees a missing field).
@testset "Image included/note/rating round-trip" begin
    proj = create_project!(name="incl-test-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")
    @test image_included(img)                 # default: included
    @test img.note == ""
    @test img.rating == RATING_NONE           # default: not rated

    img.included = false
    img.note = "bad drift reference channel"
    img.rating = RATING_CAUTION
    save!(img)
    r = init_object(proj.uid, img.uid)
    @test r isa CciaImage
    @test !image_included(r)
    @test r.note == "bad drift reference channel"
    @test r.rating == RATING_CAUTION

    # legacy file (none of the keys) → included, empty note, not rated
    ccid = joinpath(r._dir, "ccid.json")
    raw  = Dict{String,Any}(String(k) => v for (k, v) in JSON3.read(read(ccid, String)))
    delete!(raw, "included"); delete!(raw, "note"); delete!(raw, "rating")
    open(ccid, "w") do io; JSON3.write(io, raw); end
    legacy = init_object(proj.uid, img.uid)
    @test image_included(legacy)
    @test legacy.note == ""
    @test legacy.rating == RATING_NONE
    rm(proj.root; recursive=true)
end

# ── Per-task param memory (funParams) — R moduleFunParams parity ─────────────
# Last-used params are remembered in ccid.json under meta["funParams"][fun], per image and per
# set. Guards: round-trips through save!/init_object, per-fun keys don't clobber, set-level too.
@testset "funParams per-object memory" begin
    proj = create_project!(name="fp-test-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")
    save!(img)

    @test read_module_fun_params(img._dir, "cleanupImages.driftCorrect") === nothing  # absent

    p = Dict{String,Any}("valueName" => "driftCorrected", "driftChannel" => ["DAPI"])
    write_module_fun_params!(img._dir, "cleanupImages.driftCorrect", p)
    got = read_module_fun_params(img._dir, "cleanupImages.driftCorrect")
    @test !isnothing(got)
    @test got["valueName"] == "driftCorrected"
    @test got["driftChannel"] == ["DAPI"]

    # init_object loads funParams into the object's meta; a load-modify-save then preserves them
    # (the loaded object carries funParams, so save! doesn't drop them — unlike a stale object).
    r = init_object(proj.uid, img.uid)
    @test haskey(r.meta, "funParams")
    r.status = IMAGE_DONE; save!(r)
    r2 = init_object(proj.uid, img.uid)
    @test r2.status == IMAGE_DONE
    @test read_module_fun_params(r2._dir, "cleanupImages.driftCorrect")["valueName"] == "driftCorrected"

    # a second task's params coexist under its own key (no clobber)
    write_module_fun_params!(img._dir, "cleanupImages.smooth",
                             Dict{String,Any}("valueName" => "default"))
    @test read_module_fun_params(img._dir, "cleanupImages.driftCorrect")["valueName"] == "driftCorrected"
    @test read_module_fun_params(img._dir, "cleanupImages.smooth")["valueName"] == "default"

    # set-level memory uses the same dir-based mechanism on the set's ccid.json
    write_module_fun_params!(s._dir, "cleanupImages.driftCorrect",
                             Dict{String,Any}("valueName" => "setDefault"))
    @test read_module_fun_params(s._dir, "cleanupImages.driftCorrect")["valueName"] == "setDefault"

    rm(proj.root; recursive=true)
end

# One blob per TASK is wrong the moment a task runs twice under different names: segmenting `Tcell`
# and then `Neutrophil` left the form showing Neutrophil's settings, so re-running Tcell meant
# re-entering every model parameter. Params are now ALSO banked per output name.
@testset "funParams remembered per output name" begin
    proj = create_project!(name="fpn-test-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")
    save!(img)
    fun = "segment.cellpose"

    tcell = Dict{String,Any}("outputValueName" => "Tcell", "cellDiameter" => 8)
    neutr = Dict{String,Any}("outputValueName" => "Neutrophil", "cellDiameter" => 15)
    write_module_fun_params!(img._dir, fun, tcell; value_name = "Tcell")
    write_module_fun_params!(img._dir, fun, neutr; value_name = "Neutrophil")

    # each name keeps its OWN params — the whole point
    @test read_module_fun_params(img._dir, fun; value_name = "Tcell")["cellDiameter"] == 8
    @test read_module_fun_params(img._dir, fun; value_name = "Neutrophil")["cellDiameter"] == 15

    # the flat blob still tracks the most recent run whatever it was called, because that is what a
    # NEW name falls back to — and falling back to bare task defaults would be a worse starting point
    @test read_module_fun_params(img._dir, fun)["cellDiameter"] == 15
    @test read_module_fun_params(img._dir, fun; value_name = "Macrophage")["cellDiameter"] == 15

    # …but the by-name reader does NOT fall back. The form needs the two answers distinguishable:
    # "nothing banked for this name" must not overwrite a form the user has just edited.
    @test read_module_fun_params_by_name(img._dir, fun, "Macrophage") === nothing
    @test read_module_fun_params_by_name(img._dir, fun, "Tcell")["cellDiameter"] == 8
    @test read_module_fun_params_by_name(img._dir, fun, "") === nothing

    # a task with no name banked is untouched by any of this (the pre-existing path)
    write_module_fun_params!(img._dir, "cleanupImages.smooth", Dict{String,Any}("spatialSigma" => 2))
    @test read_module_fun_params(img._dir, "cleanupImages.smooth")["spatialSigma"] == 2
    @test read_module_fun_params_by_name(img._dir, "cleanupImages.smooth", "Tcell") === nothing

    # survives the object round-trip, like funParams above
    r = init_object(proj.uid, img.uid)
    r.status = IMAGE_DONE; save!(r)
    @test read_module_fun_params_by_name(init_object(proj.uid, img.uid)._dir, fun, "Tcell")["cellDiameter"] == 8

    rm(proj.root; recursive=true)
end

# Banking params per name only helps runs made AFTER it existed — which on every real project is
# none of them, so every name resolved to "nothing banked" and the form restored nothing. The run log
# already held each run's params and the output name is recoverable from them, so names that predate
# the by-name record are answered from there.
@testset "funParams by name fall back to the run log" begin
    proj = create_project!(name="fpl-test-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")
    save!(img)
    fun = "segment.cellpose"

    # the history a project already has: two names segmented, nothing banked by name
    append_run_log!(img, fun, "corrected", "done",
                    Dict{String,Any}("outputValueName" => "Tcell", "cellDiameter" => 8))
    append_run_log!(img, fun, "corrected", "done",
                    Dict{String,Any}("outputValueName" => "Neutrophil", "cellDiameter" => 15))
    @test isnothing(read_module_fun_params_by_name(img._dir, fun, "Macrophage"))
    @test read_module_fun_params_by_name(img._dir, fun, "Tcell")["cellDiameter"] == 8
    @test read_module_fun_params_by_name(img._dir, fun, "Neutrophil")["cellDiameter"] == 15

    # the INPUT version comes back too. `_run_log_params` strips `valueName` (the entry carries it as
    # its own field), and a record restored without it silently resets which version the task runs on.
    @test read_module_fun_params_by_name(img._dir, fun, "Tcell")["valueName"] == "corrected"

    # the newest run under a name wins — this is "the settings it was last segmented with"
    append_run_log!(img, fun, "corrected", "done",
                    Dict{String,Any}("outputValueName" => "Tcell", "cellDiameter" => 11))
    @test read_module_fun_params_by_name(img._dir, fun, "Tcell")["cellDiameter"] == 11

    # …and only among runs that SUCCEEDED — a later failure does not become the name's settings
    append_run_log!(img, fun, "corrected", "failed",
                    Dict{String,Any}("outputValueName" => "Tcell", "cellDiameter" => 99))
    @test read_module_fun_params_by_name(img._dir, fun, "Tcell")["cellDiameter"] == 11

    # A name that ONLY ever failed restores nothing, rather than falling back to the failed run. The
    # two halves have to agree on one set of names: the picker offers what exists in the namespace,
    # and a failed run wrote nothing there — so restoring for it would answer for a name the list can
    # never offer. Same for a run still in flight, which has not written its output yet.
    append_run_log!(img, fun, "corrected", "failed",
                    Dict{String,Any}("outputValueName" => "Bcell", "cellDiameter" => 4))
    @test isnothing(read_module_fun_params_by_name(img._dir, fun, "Bcell"))
    append_run_log!(img, fun, "corrected", Cecelia.RUN_LOG_RUNNING,
                    Dict{String,Any}("outputValueName" => "Eos", "cellDiameter" => 5))
    @test isnothing(read_module_fun_params_by_name(img._dir, fun, "Eos"))

    # a name is matched through the SPEC's `namespace`, not by a key called `outputValueName` — the
    # run log records six different spellings depending on the task
    append_run_log!(img, "clustPops.cluster", "", "done",
                    Dict{String,Any}("valueNameSuffix" => "immune", "resolution" => 0.6))
    @test read_module_fun_params_by_name(img._dir, "clustPops.cluster", "immune")["resolution"] == 0.6

    # …and through a COMPOSITE's steps. This is what the segmentation page runs, so a log full of
    # `segment.cellposeMeasure` entries is the realistic case, not the plain-task one above.
    append_run_log!(img, "segment.cellposeMeasure", "afCorrected", "done",
                    Dict{String,Any}("outputValueName" => "Podocyte", "cellDiameter" => 6))
    got = read_module_fun_params_by_name(img._dir, "segment.cellposeMeasure", "Podocyte")
    @test !isnothing(got) && got["cellDiameter"] == 6 && got["valueName"] == "afCorrected"

    # another task's run under the same name is not this task's params
    @test isnothing(read_module_fun_params_by_name(img._dir, "cleanupImages.smooth", "Tcell"))

    # a banked record still wins — it is the exact answer, the log is the retroactive half
    write_module_fun_params!(img._dir, fun, Dict{String,Any}(
        "outputValueName" => "Tcell", "cellDiameter" => 3); value_name = "Tcell")
    @test read_module_fun_params_by_name(img._dir, fun, "Tcell")["cellDiameter"] == 3

    # the SET dir keeps no run log, so it answers from the banked record only — no crash, no guess
    @test isnothing(read_module_fun_params_by_name(s._dir, fun, "Tcell"))

    rm(proj.root; recursive=true)
end

# The namespaces a `valueNameInput` suggests from need an IMAGE-owned accessor, like the graph/track
# /branch ones — `INVENTORY.md`'s rule, and the reason `_clustfeatures_suffixes` (which takes a
# label-props PATH and owns the sidecar's three historical layouts) is WRAPPED here rather than moved.
@testset "image accessors for the suggestion namespaces" begin
    proj = create_project!(name="ns-test-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")
    save!(img)

    # nothing on disk → empty, never an error: an image with no stats/clustering is the normal case
    @test img_stats_suffixes(img) == String[]
    @test img_cluster_suffixes(img) == String[]

    # stats are listed from spatialStats/{suffix}.json, and the PATH helper is the one speller —
    # the writer (neighbourStats.jl) and reader (ai/spatial.jl) both used to join it inline
    mkpath(img_stats_dir(img))
    write(img_stats_path(img, "contacts"), "{}")
    write(img_stats_path(img, "aggregates"), "{}")
    write(joinpath(img_stats_dir(img), "notes.txt"), "x")     # not a .json → not a run
    @test img_stats_suffixes(img) == ["aggregates", "contacts"]

    # ROI sets list from rois/{suffix}.json; their reviews live in a SIBLING dir (user work, kept by an
    # analysis reset) and never show up as a set
    @test img_rois_suffixes(img) == String[]
    mkpath(img_rois_dir(img))
    write(img_rois_path(img, "frags"), "{}")
    mkpath(dirname(img_roi_reviews_path(img, "frags")))
    write(img_roi_reviews_path(img, "frags"), "{}")
    @test img_rois_suffixes(img) == ["frags"]
    @test dirname(img_roi_reviews_path(img, "frags")) != img_rois_dir(img)

    # clustering runs come from the clustfeatures manifest beside the label props, per SEGMENTATION,
    # and the two families are listed separately so `clusters.immune` and `regions.immune` coexist
    mkpath(img_label_props_dir(img))
    props = img_label_props_path(img, "default")
    write(Cecelia._clustfeatures_path(props),
          """{"clusters.immune": {"features": ["a"]}, "regions.niches": {"features": ["b"]}}""")
    @test img_cluster_suffixes(img, "default"; family="clusters") == ["immune"]
    @test img_cluster_suffixes(img, "default"; family="regions")  == ["niches"]

    # a different segmentation has its own manifest — this is per (image, value_name), not per image
    @test img_cluster_suffixes(img, "other"; family="clusters") == String[]

    rm(proj.root; recursive=true)
end

# `task_output_name` is the Julia twin of `taskOutput` (frontend/src/utils/taskOutput.ts) — the name a
# run writes under, resolved from the spec's `namespace` because SIX different keys can carry it. The
# two cannot call each other, so the SPECS are the shared contract and each side is pinned against
# them (the TS half is `taskOutput.test.ts`). Same arrangement as the calibration writers.
@testset "task_output_name agrees with the frontend rule" begin
    # a `valueNameInput` param, found by its declared namespace and not by its key
    @test Cecelia.task_output_name("segment.cellpose",
                           Dict{String,Any}("outputValueName" => "Tcell")) == "Tcell"
    @test Cecelia.task_output_name("spatialAnalysis.cellNeighbours",
                           Dict{String,Any}("graphSuffix" => "pooled")) == "pooled"

    # falls back to the param's DEFAULT when the form has not set one — the same name the run will use
    @test Cecelia.task_output_name("segment.cellpose", Dict{String,Any}()) == "default"

    # whitespace is not a name; an unknown fun_name is not this function's error to raise
    @test Cecelia.task_output_name("segment.cellpose", Dict{String,Any}("outputValueName" => "  ")) == ""
    @test Cecelia.task_output_name("no.such.task", Dict{String,Any}("outputValueName" => "x")) == ""

    # a task that names no output of its own reports "", never a guess
    @test Cecelia.task_output_name("importImages.omezarr", Dict{String,Any}()) == ""

    # a RENAMED namespaced param (`formerKeys`): saved params that never went through
    # `_apply_spec_defaults` carry only the old key, and must still resolve to the saved name — not the
    # default — as `savedValueFor` does on the frontend. The current key wins when both are present.
    renamed = [Dict{String,Any}("key" => "valueName", "type" => "valueNameInput",
                                "namespace" => "clusters", "default" => "default",
                                "formerKeys" => ["clusterName"])]
    @test Cecelia._spec_output_name(renamed, Dict{String,Any}("clusterName" => "immune")) == "immune"
    @test Cecelia._spec_output_name(renamed, Dict{String,Any}("clusterName" => "old",
                                                              "valueName" => "new")) == "new"
    @test Cecelia._spec_output_name(renamed, Dict{String,Any}()) == "default"
    sectioned = [Dict{String,Any}("key" => "sec", "type" => "section", "params" => renamed)]
    @test Cecelia._spec_output_name(sectioned, Dict{String,Any}("clusterName" => "immune")) == "immune"
    # the shared lookup, also used for a chain's produced model names (`_chain_produced_names`)
    model = Dict{String,Any}("key" => "modelName", "namespace" => "models", "default" => "",
                             "formerKeys" => ["flowModel"])
    @test Cecelia._saved_value_for(model, "modelName", Dict{String,Any}("flowModel" => "cytoFg")) == "cytoFg"
    @test Cecelia._saved_value_for(model, "modelName", Dict{String,Any}()) == ""
    # the same lookup in chain history: a run saved under the former key keeps its output namespace
    # (it used to come back "" — a correct name in no namespace)
    hl = Dict{String,Cecelia._HistoryLeaf}("renamedSuffix" =>
        (; type = "valueNameInput", ns = "clusters", writes = true, accepts = String[],
           former = ["valueNameSuffix"], columns = String[], yields = "", multiple = false))
    @test Cecelia._history_output("clustPops.cluster", Dict{String,Any}("valueNameSuffix" => "immune"), hl) ==
          ("immune", "clusters")
    # and the leaves carry the spec's `formerKeys`
    leaves = Cecelia._spec_leaf_params!(Dict{String,Cecelia._HistoryLeaf}(),
        Dict{String,Any}("params" => renamed))
    @test leaves["valueName"].former == ["clusterName"]
    # `_apply_spec_defaults` resolves through the same `_stored_key`: current key wins, then a former one
    @test Cecelia._stored_key("valueName", ["clusterName"], Dict{String,Any}("clusterName" => 1)) == "clusterName"
    @test Cecelia._stored_key("valueName", ["clusterName"],
                              Dict{String,Any}("clusterName" => 1, "valueName" => 2)) == "valueName"
    @test Cecelia._stored_key("valueName", nothing, Dict{String,Any}()) === nothing
    let ct = Cecelia._task_from_fun_name("clustPops.cluster")     # real spec: createUmap ← mergeUmap
        @test Cecelia._apply_spec_defaults(ct, Dict{String,Any}("mergeUmap" => false))["createUmap"] === false
        @test Cecelia._apply_spec_defaults(ct, Dict{String,Any}("mergeUmap" => false,
                                                                "createUmap" => true))["createUmap"] === true
    end

    # EVERY spec carrying a valueNameInput resolves through it — so flipping another task's param
    # (Phase 3: clustering, stats, models) cannot silently fail to be remembered per name
    for (fun, task) in Cecelia._fun_name_map()
        spec = Cecelia._task_spec(task)
        isnothing(spec) && continue
        vni = String[]
        each_spec_param(get(spec, "params", [])) do p, _gk
            String(something(spec_get(p, "type", ""), "")) == "valueNameInput" &&
                push!(vni, String(something(spec_get(p, "key", ""), "")))
        end
        isempty(vni) && continue
        k = first(vni)
        @test Cecelia.task_output_name(fun, Dict{String,Any}(k => "probe-name")) == "probe-name"
    end

    # …and every COMPOSITE resolves its steps' name. The loop above cannot see them: a composite spec
    # declares no params of its own, so it carries no `valueNameInput` to probe and was skipped —
    # while being what the module pages actually run (`segment.cellposeMeasure`, not `segment.cellpose`).
    # That is the trait-recursion trap task.jl warns about, and it shipped once: params banked per
    # output name keyed off this function, so no segmentation started from a module page was ever
    # remembered under its name. The frontend was fine, because `api_task_definitions` merges a
    # composite's step params before it ever sees them — which is what made it silent.
    composites = 0
    for (fun, task) in Cecelia._fun_name_map()
        task isa Cecelia.CompositeTask || continue
        keys_ = String[]
        for sub in Cecelia._composite_steps(task)
            spec = Cecelia._task_spec(sub)
            isnothing(spec) && continue
            each_spec_param(get(spec, "params", [])) do p, _gk
                String(something(spec_get(p, "type", ""), "")) == "valueNameInput" &&
                    push!(keys_, String(something(spec_get(p, "key", ""), "")))
            end
        end
        isempty(keys_) && continue
        composites += 1
        @test Cecelia.task_output_name(fun, Dict{String,Any}(first(keys_) => "probe-name")) == "probe-name"
    end
    @test composites > 0        # the loop above must not pass by finding nothing to check
end

# `task_params_name` — the name a run's params are banked under. The output name, or for a task that
# writes INTO its input (`writesInto`, tracking) that input. Frontend twin: `taskParamsName`.
@testset "task_params_name: output name, else the input a task writes into" begin
    # an output-naming task is unchanged
    @test Cecelia.task_params_name("segment.cellpose", Dict{String,Any}("outputValueName" => "Tcell")) == "Tcell"
    # tracking names no output but writes into the segmentation it reads
    @test Cecelia.task_output_name("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B")) == ""
    @test Cecelia.task_params_name("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B")) == "B"
    @test Cecelia.task_params_name("tracking.track_measures", Dict{String,Any}("valueName" => "T")) == "T"
    # …and so does the composite the tracking page runs (the trait-recursion trap)
    @test Cecelia.task_params_name("tracking.bayesian_track_measures", Dict{String,Any}("valueName" => "B")) == "B"
    # an image task reads a valueName but writes a NEW image: it must not bank under its input
    @test Cecelia.task_params_name("cleanupImages.driftCorrect", Dict{String,Any}("valueName" => "default")) == ""
    @test Cecelia.task_params_name("no.such.task", Dict{String,Any}("valueName" => "B")) == ""

    # every `writesInto` / `rewritesInPlace` names a real param of its spec
    for (fun, task) in Cecelia._fun_name_map()
        spec = Cecelia._task_spec(task)
        isnothing(spec) && continue
        keys_ = String[]
        each_spec_param(get(spec, "params", [])) do p, _gk
            push!(keys_, String(something(spec_get(p, "key", ""), "")))
        end
        for k in ("writesInto", "rewritesInPlace")
            haskey(spec, k) && @test String(spec[k]) in keys_
        end
    end
    @test Cecelia.task_rewrites_in_place_key("segment.correct") == "valueName"
    @test Cecelia.task_rewrites_in_place_key("segment.correct_measures") == ""   # composites don't fold
    @test Cecelia.task_rewrites_in_place_key("tracking.bayesian_tracking") == ""
end

# The bug this fixes: B and T tracked on one image, T last. The run log answers B's tracking params
# by name (it answered `nothing` for every tracking run before), so the form and `_tracks_delete!`
# stop reading T's settings for B.
@testset "run_log_params_for_output finds tracking runs per segmentation" begin
    proj = create_project!(name="trk-params-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")
    save!(img)
    fun = "tracking.bayesian_tracking"
    append_run_log!(img, fun, "B", "done", Dict{String,Any}("valueName" => "B", "maxSearchRadius" => 20))
    append_run_log!(img, fun, "T", "done", Dict{String,Any}("valueName" => "T", "maxSearchRadius" => 35))
    b = run_log_params_for_output(img._dir, fun, "B")
    @test !isnothing(b) && b["maxSearchRadius"] == 20 && b["valueName"] == "B"
    @test run_log_params_for_output(img._dir, fun, "T")["maxSearchRadius"] == 35
    # a later run on B that wrote nothing (logged `unchanged`) did not produce B's output
    Cecelia.open_run_log!(img, fun, "B", Dict{String,Any}("valueName" => "B", "maxSearchRadius" => 99);
                          task_id = "noop-b")
    close_run_log!(img, "noop-b", "done"; unchanged = true)
    @test run_log_params_for_output(img._dir, fun, "B")["maxSearchRadius"] == 20
    # the form and `_tracks_delete!` read through this — B's record, not "the last run" (T's)
    @test read_module_fun_params(img._dir, fun; value_name = "B")["maxSearchRadius"] == 20

    # deleting a B track set rebuilds B's measures with B's own `dims`: B re-measured standalone in 2D,
    # then T tracked with the composite in auto. The composite's flat last-run blob is T's and must
    # not be what B is rebuilt with.
    append_run_log!(img, "tracking.track_measures", "B", "done", Dict{String,Any}("valueName" => "B", "dims" => "2D"))
    write_module_fun_params!(img._dir, "tracking.bayesian_track_measures",
                             Dict{String,Any}("valueName" => "T", "dims" => "auto"))
    append_run_log!(img, "tracking.bayesian_track_measures", "T", "done",
                    Dict{String,Any}("valueName" => "T", "dims" => "auto"))
    @test Cecelia._last_track_measures_params(img._dir, "B")["dims"] == "2D"
    @test Cecelia._last_track_measures_params(img._dir, "T")["dims"] == "auto"
    @test isempty(Cecelia._last_track_measures_params(img._dir, "nuc"))
    rm(proj.root; recursive=true)
end

# A history row names what its run wrote — the name the lookup above matches, never the `valueName`
# (the input read) — and answers "" when it cannot be told rather than guessing.
@testset "run_entry_output_name: what a run-log entry wrote" begin
    e(fun, vn, p) = Dict{String,Any}("fun" => fun, "valueName" => vn, "params" => p)
    @test run_entry_output_name(e("segment.cellpose", "denoised",
                                  Dict{String,Any}("outputValueName" => "Bcells"))) == "Bcells"
    @test run_entry_output_name(e("tracking.bayesian_tracking", "B", Dict{String,Any}())) == "B"
    @test run_entry_output_name(Dict{String,Any}("fun" => "segment.cellpose", "valueName" => "x")) == ""
    @test run_entry_output_name(e("no.such.task", "B", Dict{String,Any}())) == ""
    # the cache answers the same as a fresh lookup
    tasks = Dict{String,Any}()
    @test run_entry_output_name(e("tracking.bayesian_tracking", "T", Dict{String,Any}()); tasks) == "T"
    @test run_entry_output_name(e("tracking.bayesian_tracking", "B", Dict{String,Any}()); tasks) == "B"
end

# A failed run never counts as having produced something. `nuc`'s measures predate the run log; a
# later 3D re-measure FAILED, but dispatch had already written its params into `funParamsByName`.
# Rebuilding with that `dims` measures the surviving tracks in 3D when the table on disk is 2D.
@testset "_tracks_delete! rebuild params ignore a failed run's by-name params" begin
    proj = create_project!(name="trk-dims-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")
    save!(img)
    fun = "tracking.track_measures"
    # a by-name record with no log entry: the log lost it (corrupt runlog.json reads as empty, or a
    # ccid.json copied without its runlog) — it may be a failed run's, so it is unknowable, not the record
    write_module_fun_params!(img._dir, fun, Dict{String,Any}("valueName" => "nuc", "dims" => "3D");
                             value_name = "nuc")
    @test Cecelia._last_track_measures_params(img._dir, "nuc") === nothing
    write(Cecelia.run_log_path(img._dir), "{not json")                 # corrupt log, same answer
    @test Cecelia._last_track_measures_params(img._dir, "nuc") === nothing
    rm(Cecelia.run_log_path(img._dir))
    # a failed run overwrites the by-name record at dispatch and logs `failed`
    write_module_fun_params!(img._dir, fun, Dict{String,Any}("valueName" => "nuc", "dims" => "3D");
                             value_name = "nuc")
    append_run_log!(img, fun, "nuc", "failed", Dict{String,Any}("valueName" => "nuc", "dims" => "3D"))
    @test Cecelia._last_track_measures_params(img._dir, "nuc") === nothing
    rb(vn) = Cecelia._track_measures_rebuild_params(img, vn)
    @test rb("nuc") === nothing                                        # unknowable → delete refuses
    # the measures run's QC banked what the table on disk was computed with
    write_qc(img, fun, "nuc", Any[]; metrics = Dict{String,Any}("motionDims" => 2, "windowMinutes" => 10.0))
    @test rb("nuc")["dims"] == "2D" && rb("nuc")["windowMinutes"] == 10.0
    write_qc(img, fun, "nuc", Any[]; metrics = Dict{String,Any}("motionDims" => 2))   # window off
    @test rb("nuc")["windowMinutes"] == 0
    # a done run after the failure is the record again — window included, not dropped to the default
    append_run_log!(img, fun, "nuc", "done",
                    Dict{String,Any}("valueName" => "nuc", "dims" => "3D", "windowMinutes" => 5.0))
    @test rb("nuc")["dims"] == "3D" && rb("nuc")["windowMinutes"] == 5.0 && rb("nuc")["valueName"] == "nuc"
    rm(proj.root; recursive=true)
end

# ── Channel names use the versioned convention ──────────────────────────────
# Regression guard: channel names were stored unversioned under meta, where the
# task/API readers (which use top-level versioned imChannelNames) never saw them.
@testset "Channel names versioned round-trip" begin
    proj = create_project!(name="cn-test-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")

    set_channel_names!(img, ["DAPI", "GFP"]; check_length=false)
    save!(img)

    # model accessor round-trips through save!/load
    r = init_object(proj.uid, img.uid)
    @test channel_names(r) == ["DAPI", "GFP"]

    # on-disk: top-level versioned imChannelNames (the shape tasks/API use), not under meta
    raw = JSON3.read(read(joinpath(img._dir, "ccid.json"), String), Dict{String,Any})
    @test haskey(raw, "imChannelNames")
    @test !haskey(Dict{String,Any}(get(raw, "meta", Dict())), "imChannelNames")
    @test versioned_active(raw["imChannelNames"]) == "default"
    # readable via the exact helper tasks/API use
    @test collect(String, versioned_get_field(raw, "imChannelNames")) == ["DAPI", "GFP"]

    rm(proj.root; recursive=true)
end

# Channels are looked up BY NAME (view states, gating, task params), so a blank or repeated name makes
# two channels one. Names are made unique where written AND where read (images already on disk).
@testset "Channel names are never blank or repeated" begin
    @test unique_channel_names(["", "", ""]) == ["CH1", "CH2", "CH3"]
    @test unique_channel_names(["CD4", " ", "cd4", "CD4"]) == ["CD4", "CH2", "cd4", "CD4_2"]  # case: the resolver's call
    @test unique_channel_names(["ch2", ""]) == ["ch2", "CH2_2"]     # a fallback avoids a real name in any case
    @test unique_channel_names(["CH2", ""]) == ["CH2", "CH2_2"]     # a fallback never steals a real name
    @test unique_channel_names(["DAPI", "GFP"]) == ["DAPI", "GFP"]  # good names untouched
    # a blank takes the image's own name for that channel first (a .lif's acquisition settings)
    @test unique_channel_names(["", "", "SHG"]; fallback = ["Blue", ""]) == ["Blue", "CH2", "SHG"]

    # the acquisition settings place names by their 1-based `order`, not list position
    meta = Dict{String,Any}("acquisition" => Dict{String,Any}("channels" => [
        Dict{String,Any}("name" => "Red", "order" => 3), Dict{String,Any}("name" => "Blue", "order" => 1)]))
    @test acquisition_channel_names(meta) == ["Blue", "", "Red"]
    @test acquisition_channel_names(nothing) == String[]
    # the import writes them: a store with blank labels lands named, not blank
    r0 = Dict{String,Any}()
    @test Cecelia._merge_channel_names!(r0, ["", "", ""]; meta = meta) === :set
    @test collect(String, versioned_get_field(r0, "imChannelNames", VERSIONED_DEFAULT_VAL)) == ["Blue", "CH2", "Red"]

    proj = create_project!(name="cn-uniq-$(rand(1000:9999))")
    img  = add_image!(add_set!(proj; name="s"); name="img")
    set_channel_names!(img, ["GFP", "GFP"]; check_length=false)     # a rename repeating a name
    @test channel_names(img) == ["GFP", "GFP_2"]
    # an image imported before the rule: blank names straight on disk, repaired on read from its meta
    raw = Dict{String,Any}("imChannelNames" => Dict{String,Any}("default" => ["", "", ""], "_active" => "default"))
    @test ccid_channel_names(raw) == ["CH1", "CH2", "CH3"]
    raw["meta"] = meta
    @test ccid_channel_names(raw) == ["Blue", "CH2", "Red"]
    # a derived image (projection, crop, …) is given the names as READ, so it matches its source even
    # without the source's acquisition settings
    @test inherited_channel_names(raw) == ["Blue", "CH2", "Red"]
    @test inherited_channel_names(Dict{String,Any}()) === nothing

    # The omezarr reader's OLD default for an unlabelled channel was 0-based `Ch$(i-1)`; Zeiss ZEN names
    # channel 0 `Ch1` and bioformats2raw `CH1`, and the resolver ignores case — so a kept legacy `Ch1`
    # (channel 1) silently read another image's channel 0. Read as an import today would name it.
    legacy(names; m = nothing) = ccid_channel_names(Dict{String,Any}(
        "imChannelNames" => Dict{String,Any}("default" => names, "_active" => "default"), "meta" => m))
    zen(names...) = Dict{String,Any}("acquisition" => Dict{String,Any}("channels" =>
        [Dict{String,Any}("name" => n, "order" => i) for (i, n) in enumerate(names)]))
    @test legacy(["Ch0", "Ch1", "Ch2"]) == ["CH1", "CH2", "CH3"]
    @test legacy(["DAPI", "Ch1", "CD4"]) == ["DAPI", "CH2", "CD4"]            # one unlabelled channel
    @test legacy(["Ch0", "Ch1"]; m = zen("Ch1", "Ch2")) == ["CH1", "CH2"]    # a CZI: never ZEN's `Ch<n>` for a dropped one
    @test legacy(["Ch1", "Ch2", "Ch3"]) == ["Ch1", "Ch2", "Ch3"]             # ZEN's 1-based names are real
    @test legacy(["ChS1", "Ch1"]; m = zen("ChS1", "Ch1")) == ["ChS1", "Ch1"] # the acquisition gives it: real
    @test legacy(["Ch1", "Ch0"]) == ["Ch1", "Ch0"]                           # not at its legacy position
    @test legacy(["ChS1", "Ch1", "Ch2"]) == ["ChS1", "Ch1", "Ch2"]           # ZEN's own naming, no acquisition
    @test legacy(["DAPI", "Ch1", "Cherry"]) == ["DAPI", "CH2", "Cherry"]     # a stain named Ch… is no detector
    @test legacy(["ChR2", "Ch1"]) == ["ChR2", "CH2"]
    # the helper itself: a name the acquisition gives that channel is real, up to its last channel
    @test drop_legacy_channel_placeholders(["ChS1", "Ch1"]; acquisition = ["ChS1", "Ch1"]) == ["ChS1", "Ch1"]
    @test drop_legacy_channel_placeholders(["Ch0", "Ch1"]; acquisition = ["Ch1"]) == ["", ""]
    @test legacy(["Ch0", "Ch1"]) == ["CH1", "CH2"]                           # legacy list (unversioned) too
    @test ccid_channel_names(Dict{String,Any}("imChannelNames" => ["Ch0", "Ch1"])) == ["CH1", "CH2"]
    # a saved `channelSelection` `Ch1` on those names errors, and the hint never steers to `CH1` alone
    # (channel 0 — right only for a ZEN pick): it names channel 1's `CH2` too
    msg(ch) = try channel_index(ch, ["CH1", "CH2", "CH3"]); "" catch e; sprint(showerror, e) end
    @test occursin("channel 1 (now 'CH2')", msg("Ch1")) && !occursin("Did you mean 'CH1'", msg("Ch1"))
    @test occursin("channel 0, now 'CH1'", msg("Ch0"))
    @test occursin("Did you mean 'CD4'", (try channel_index("cd4", ["CD4"]) catch e; sprint(showerror, e) end))
    # a column picked on the legacy image's channel 1 resolves to channel 1 on a CZI image, not channel 0
    old_chans = legacy(["Ch0", "Ch1", "Ch2"])
    picked = Cecelia.canonical_channel_columns(["mean_intensity_1"], old_chans)
    czi_vars = ["mean_intensity_0", "mean_intensity_1", "mean_intensity_2"]
    # on a ZEN image its `CH2` matches `Ch2` only in another case — and a kept `Ch<n>` may be a legacy
    # placeholder off its position (a register output), so it is reported, never read from channel 0
    r = Cecelia.resolve_channel_columns(picked, czi_vars, ["Ch1", "Ch2", "Ch3"])
    @test r.cols != ["mean_intensity_0"] && [p.why for p in r.problems] == [:absent]
    @test Cecelia.resolve_channel_columns(picked, czi_vars, ["CH1", "CH2", "CH3"]).cols == ["mean_intensity_1"]
    img.meta = merge(img.meta, meta)
    versioned_set!(img.im_channel_names, ["", "", ""], "default")   # as stored on disk, bypassing the setter
    @test channel_names(img) == ["Blue", "CH2", "Red"]
    rm(proj.root; recursive=true)
end

# read_ccid_raw is the one ccid.json read+Symbol-key-normalize helper (used by the api layer).
# versioned_get is the single active-value accessor for both String→String path dicts and the
# Any/JSON3 raw dicts (replaced the removed image.jl `active`).
@testset "read_ccid_raw + versioned_get on path dicts" begin
    mktempdir() do d
        p = joinpath(d, "ccid.json")
        write(p, """{"filepath":{"default":"x.ome.zarr","_active":"default"},"class":"CciaImage"}""")
        raw = read_ccid_raw(p)
        @test raw isa Dict{String,Any}
        @test all(k -> k isa String, keys(raw))
        @test raw["class"] == "CciaImage"
        # readable via the exact helper the api/tasks use (nothing → active entry)
        @test versioned_get_field(raw, "filepath") == "x.ome.zarr"
    end
    # versioned_get on a concrete String→String versioned dict (the img.filepath / img.label_props shape)
    d = Dict{String,String}("default" => "a.zarr", "v2" => "b.zarr", "_active" => "v2")
    @test versioned_get(d) == "b.zarr"                 # active entry
    @test sort(versioned_keys(d)) == ["default", "v2"] # excludes _active
end

# ── P2 infra: widened CciaImage fields carry versioned entries roundtripped through ccid.json.
# The value type of `filepath` / `label_props` is `Union{String, Dict{String,Any}}` (and the labels
# fields carry `Union{Vector{String}, Dict{String,Any}}`) so a partially-migrated project — some
# value_names still on the legacy scalar shape, others already versioned — loads cleanly and saves
# back with the same shape. No writer has produced a versioned entry yet; this test builds one on
# disk directly, which is what P2's first writer will otherwise land as. See
# `docs/todo/VN_VERSIONING_PLAN.md` — P2 (writer path).
@testset "CciaImage widened fields — versioned entry roundtrips through ccid.json" begin
    mktempdir() do d
        p = joinpath(d, "ccid.json")
        # Mixed on-disk shape: `default` versioned (two versions), `dtype` legacy scalar. Same
        # story for label_props. Labels/branch_labels also mixed.
        write(p, """{"class":"CciaImage","uid":"IMG","name":"n","status":"done",
                      "filepath":{"default":{"v1":"a.zarr","v2":"b.zarr","_latest":"v2"},
                                  "dtype":"legacy.zarr","_active":"default"},
                      "label_props":{"default":{"v1":"a.h5ad","_latest":"v1"},
                                     "gated":"g.h5ad"},
                      "labels":{"default":{"v1":["a.zarr","a_nuc.zarr"],"_latest":"v1"},
                                "bare":["b.zarr"]},
                      "branch_labels":{"skel":{"v1":["s.zarr"],"_latest":"v1"}}
                    }""")
        # `read_ccid_raw` normalises only the top-level keys — nested values arrive as JSON3.Object
        # with Symbol keys (see the JSON3 gotcha in app/CLAUDE.md). For deep mutation (the writer
        # path), go through `json_native` on the JSON3 tree directly. This is the canonical
        # deep-normalise pattern for `versioned_upgrade_entry!` / `version_write!` callers.
        raw = json_native(JSON3.read(read(p, String)))

        # Loaded through the same code path CciaImage uses on init — verify the composer sees the
        # right shape end-to-end.
        @test versioned_get_field_at(raw, "filepath") == "b.zarr"             # active→_latest
        @test versioned_get_field_at(raw, "filepath", "default"; version = "v1") == "a.zarr"
        @test versioned_get_field_at(raw, "filepath", "dtype") == "legacy.zarr"
        @test versioned_get_field_at(raw, "label_props", "default") == "a.h5ad"
        @test versioned_get_field_at(raw, "label_props", "gated") == "g.h5ad"
        @test versioned_get_field_at(raw, "labels", "default") == ["a.zarr", "a_nuc.zarr"]
        @test versioned_get_field_at(raw, "labels", "bare") == ["b.zarr"]

        # Field-type ratchet: version_write! composes with an upgraded outer entry — this is
        # exactly the code path a P2 writer will take on the first v2 write.
        entry = versioned_upgrade_entry!(raw["label_props"], "gated")
        @test entry["v1"] == "g.h5ad"
        version_write!(entry, "g_v2.h5ad")
        @test raw["label_props"]["gated"]["v2"] == "g_v2.h5ad"
        @test versioned_get_field_at(raw, "label_props", "gated") == "g_v2.h5ad"
    end
end

# The flat-path label writers (measure_labels → label_props, segmentation → labels, branching →
# branch_labels) write `<value_name>.<ext>`; on a versioned target `versioned_set_field!` would point
# `_latest` at v1's path and orphan the vN store. They must refuse instead of clobbering.
@testset "flat-path label writers refuse a versioned entry" begin
    seeded() = Dict{String,Any}(
        "label_props" => Dict{String,Any}(
            "default" => Dict{String,Any}("v1" => "default.h5ad", "v2" => "v2/default.h5ad", "_latest" => "v2"),
            "flat"    => "flat.h5ad", "_active" => "default"))
    raw = seeded()
    @test_throws ArgumentError unversioned_set_field!(raw, "label_props", "default.h5ad", "default")
    @test raw == seeded()                                         # nothing clobbered
    err = try; assert_unversioned_field(raw, "label_props", "default"); catch e; e; end
    @test occursin("label_props", err.msg) && occursin("default", err.msg)
    # legacy flat entries and new value_names still write as before
    unversioned_set_field!(raw, "label_props", "flat2.h5ad", "flat")
    @test raw["label_props"]["flat"] == "flat2.h5ad"
    unversioned_set_field!(raw, "labels", ["new.zarr"], "new"; set_active = false)
    @test raw["labels"]["new"] == ["new.zarr"]

    # The real writer: measure_labels refuses before running anything and leaves ccid.json intact.
    mktempdir() do dir
        img_dir = joinpath(dir, "1", "uid1"); mkpath(img_dir)
        img = CciaImage(; uid = "uid1", name = "n", dir = img_dir)
        write(state_file(img), JSON3.write(seeded()))
        before = read(state_file(img), String)
        @test_throws ArgumentError Cecelia._run_task(Cecelia.MeasureLabels(), img,
            Dict{String,Any}("outputValueName" => "default"); on_log = _ -> nothing)
        @test read(state_file(img), String) == before
    end
end

@testset "CciaImage load path — widened field types accept a versioned Dict entry" begin
    # Build an image on disk with a versioned filepath entry, then load through the model. This
    # verifies both the widened struct field types AND the `to_spaths`/`to_labels` load helpers.
    proj = create_project!(name="widen-test-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")

    # Hand-write a mixed-shape ccid.json — some value_names versioned, some legacy — the way a
    # partially-migrated project sits on disk.
    ccid = joinpath(img._dir, "ccid.json")
    raw  = JSON3.read(read(ccid, String), Dict{String,Any})
    raw["filepath"] = Dict{String,Any}(
        "default"            => Dict{String,Any}("v1" => "a.zarr", "v2" => "b.zarr",
                                                 LATEST_ACTIVE_KEY => "v2"),
        "dtype"              => "legacy.zarr",
        VERSIONED_ACTIVE_KEY => "default",
    )
    raw["label_props"] = Dict{String,Any}(
        "default"            => Dict{String,Any}("v1" => "a.h5ad", LATEST_ACTIVE_KEY => "v1"),
        VERSIONED_ACTIVE_KEY => "default",
    )
    raw["labels"] = Dict{String,Any}(
        "default" => Dict{String,Any}("v1" => ["a.zarr", "a_nuc.zarr"],
                                      LATEST_ACTIVE_KEY => "v1"),
    )
    raw["branch_labels"] = Dict{String,Any}(
        "skel" => Dict{String,Any}("v1" => ["s.zarr"], LATEST_ACTIVE_KEY => "v1"),
    )
    write(ccid, JSON3.write(raw))

    # Load through the ordinary path — the widened field type must accept the Dict entry.
    r = init_object(proj.uid, img.uid)
    @test r.filepath["default"] isa AbstractDict
    @test r.filepath["dtype"] == "legacy.zarr"
    @test r.label_props["default"] isa AbstractDict
    @test r.labels["default"] isa AbstractDict
    @test r.branch_labels["skel"] isa AbstractDict

    # Readers unwrap the version axis — `img_filepath` returns the leaf.
    @test endswith(img_filepath(r, "default"), joinpath("0", img.uid, "b.zarr"))
    @test endswith(img_filepath(r, "default"; version = "v1"), joinpath("0", img.uid, "a.zarr"))
    @test endswith(img_filepath(r, "dtype"), joinpath("0", img.uid, "legacy.zarr"))
    @test endswith(img_label_props_path(r, "default"), joinpath("labelProps", "a.h5ad"))
    @test endswith(img_labels_path(r, "default"), joinpath("labels", "a.zarr"))
    @test endswith(img_branch_labels_path(r, "skel"), joinpath("branchLabels", "s.zarr"))

    # Save back — the union type must serialise cleanly. Then re-load and re-check to prove the
    # roundtrip is stable (no shape drift, no loss on the second load).
    save!(r)
    r2 = init_object(proj.uid, img.uid)
    @test r2.filepath["default"] isa AbstractDict
    @test r2.filepath["default"][LATEST_ACTIVE_KEY] == "v2"
    @test r2.filepath["default"]["v1"] == "a.zarr"
    @test r2.filepath["default"]["v2"] == "b.zarr"
    @test r2.filepath["dtype"] == "legacy.zarr"

    rm(proj.root; recursive=true)
end

# ── Destructive ops ──────────────────────────────────────────────────────────
@testset "delete_image! / delete_set!" begin
    proj = create_project!(name="del-test-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    a    = add_image!(s; name="a")
    b    = add_image!(s; name="b")

    delete_image!(s, b.uid)
    @test !(b.uid in s.image_uids)
    @test !isdir(joinpath(proj.root, "0", b.uid))
    @test !isdir(joinpath(proj.root, "1", b.uid))
    @test !(b.uid in init_object(proj.uid, s.uid).image_uids)   # persisted

    set_uid = s.uid
    delete_set!(proj, set_uid)
    @test !(set_uid in proj.set_uids)
    @test !isdir(joinpath(proj.root, "1", set_uid))
    @test !isdir(joinpath(proj.root, "1", a.uid))               # member removed too
    @test !(set_uid in load_project(proj.uid).set_uids)         # persisted

    rm(proj.root; recursive=true)
end

# discard!: off its path at once, rm in the background; the startup sweep clears leftovers. Every
# project-data delete (project, set, image, replace-import) goes through it.
@testset "discard! — move aside, rm in the background" begin
    root = Cecelia.discard_root()
    _drained() = !isdir(root) || isempty(readdir(root))
    @test timedwait(_drained, 30.0) === :ok                      # nothing pending from earlier tests

    d = mktempdir(Cecelia.projects_dir())
    mkpath(joinpath(d, "a", "b")); write(joinpath(d, "a", "b", "0.0"), "x")
    discard!(d)
    @test !ispath(d)                                             # gone from its path when it returns
    @test timedwait(_drained, 30.0) === :ok                      # and from disk shortly after
    @test discard!(d) === nothing                                # missing path → no-op

    # move_aside keeps the tree for a caller that may restore it (replace-import)
    k = mktempdir(Cecelia.projects_dir()); write(joinpath(k, "f"), "keep")
    moved = move_aside(k)
    @test moved !== nothing && !ispath(k) && read(joinpath(moved, "f"), String) == "keep"
    mv(moved, k); @test read(joinpath(k, "f"), String) == "keep"
    rm(k; recursive = true)

    # a delete a stopped server left half-done is finished by the startup sweep
    stale = joinpath(root, "left-over"); mkpath(joinpath(stale, "x"))
    sweep_discarded!()
    @test !ispath(stale)
end

# with_prior_aside: a rewrite keeps the old tree until it has succeeded, and never deletes it in place.
@testset "with_prior_aside — old tree back on failure, discarded on success" begin
    root = Cecelia.discard_root()
    _drained() = !isdir(root) || isempty(readdir(root))
    @test timedwait(_drained, 30.0) === :ok
    base = mktempdir(Cecelia.projects_dir())
    p = joinpath(base, "store.zarr")
    _fill(tag) = (mkpath(joinpath(p, "0")); write(joinpath(p, "0", "c"), tag))
    _tag() = read(joinpath(p, "0", "c"), String)

    _fill("old")
    @test with_prior_aside(() -> (@test !ispath(p); _fill("half"); nothing), p) === nothing
    @test _tag() == "old"                                         # failed → the old one is back
    @test with_prior_aside(() -> (_fill("half"); false), p) === false
    @test _tag() == "old"
    @test_throws ErrorException with_prior_aside(() -> (_fill("half"); error("boom")), p)
    @test _tag() == "old"                                         # a throw restores too
    @test with_prior_aside(() -> (_fill("new"); true), p) === true
    @test _tag() == "new"                                         # succeeded → the new one stays…
    @test timedwait(_drained, 30.0) === :ok                       # …and the old one is gone from disk
    rm(p; recursive = true)
    @test with_prior_aside(() -> (_fill("first"); true), p) && _tag() == "first"   # nothing to set aside
    rm(base; recursive = true)
end

# ── Boundary contract: run a REAL module function end-to-end, no api/ ───────
# The whole suite loads only `using Cecelia` (api/ is not on the path). This runs
# an actual task (RemoveImage — real ccid.json + disk work, no external binary) to
# completion through the public `run_task` entrypoint. Catches coupling creeping back.
@testset "Boundary contract — real module fn end-to-end" begin
    proj = create_project!(name="bc-test-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="img")

    # register a real on-disk image version
    zarr = joinpath(img_zero_dir(img), "ccidImage.ome.zarr")
    mkpath(zarr)
    img.filepath["default"] = "ccidImage.ome.zarr"
    img.filepath["_active"] = "default"
    img.status = IMAGE_DONE
    save!(img)

    logs = String[]
    result = run_task(RemoveImage(), img,
        Dict{String,Any}("valueName"=>"default", "newDefault"=>"default");
        on_log = l -> push!(logs, l))

    @test result isa Dict
    @test result["removedValue"] == "default"
    @test result["cleared"] == true          # primary removal clears dims/status
    @test !isdir(zarr)                        # file actually deleted from disk
    @test !isempty(logs)                      # on_log callback fired (no WS needed)

    reloaded = init_object(proj.uid, img.uid)
    @test reloaded.status == IMAGE_PENDING        # primary removal reset status
    @test !haskey(reloaded.filepath, "default")  # version entry gone
    rm(proj.root; recursive=true)
end

# ── Storage reclaim — free every non-active image version, keep the active one ───────
@testset "Storage reclaim" begin
    # _path_bytes is the ONE "how big is this on disk" answer, shared by storage accounting, version
    # removal and the image-metadata modal — a directory is walked, a plain file is stat'd, and
    # anything absent is 0 rather than an error (a caller listing versions must not throw on a store
    # that isn't there).
    mktempdir() do d
        f = joinpath(d, "one.bin"); write(f, rand(UInt8, 4096))
        sub = joinpath(d, "store"); mkpath(joinpath(sub, "0"))
        write(joinpath(sub, "0", "chunk"), rand(UInt8, 8192))
        @test Cecelia._path_bytes(f) >= 4096                     # file: at least its bytes
        @test Cecelia._path_bytes(sub) >= 8192                   # dir: walked, not stat'd (a dir stat is ~4 KB)
        @test Cecelia._path_bytes(joinpath(d, "nope")) == 0      # absent, not an error
    end

    # pure policy: everything except the active version
    @test Set(Cecelia.reclaimable_versions(Dict{String,Any}(
        "default"=>"a", "afCorrected"=>"b", "driftCorrected"=>"c", "_active"=>"driftCorrected"))) ==
        Set(["default", "afCorrected"])
    @test isempty(Cecelia.reclaimable_versions(Dict{String,Any}(  # only the active version present
        "default"=>"a", "_active"=>"default")))
    # active is the original, but a leftover corrected variant is still freeable (NEW vs default-only)
    @test Cecelia.reclaimable_versions(Dict{String,Any}(
        "default"=>"a", "afCorrected"=>"b", "_active"=>"default")) == ["afCorrected"]

    _mk_ver!(img, fn) = (d = joinpath(img_zero_dir(img), fn); mkpath(d);
                         write(joinpath(d, "chunk"), rand(UInt8, 2048)); fn)

    proj = create_project!(name="stor-test-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")

    # imgA: original + af + drift, drift active → reclaim frees default AND af, keeps drift
    a = add_image!(s; name="a")
    _mk_ver!(a, "import.ome.zarr"); _mk_ver!(a, "af.ome.zarr"); _mk_ver!(a, "drift.ome.zarr")
    a.filepath = Dict("default"=>"import.ome.zarr", "afCorrected"=>"af.ome.zarr",
                      "driftCorrected"=>"drift.ome.zarr", "_active"=>"driftCorrected")
    a.im_channel_names = Dict{String,Union{Vector{String},String}}("default"=>["ch0","ch1"], "_active"=>"default")
    a.meta = Dict{String,Any}("SizeC"=>2, "SizeT"=>1, "SizeZ"=>5)
    a.status = IMAGE_DONE; save!(a)

    # imgB: original only, active default → nothing to reclaim
    b = add_image!(s; name="b")
    _mk_ver!(b, "import.ome.zarr")
    b.filepath = Dict("default"=>"import.ome.zarr", "_active"=>"default")
    b.status = IMAGE_DONE; save!(b)

    # safe-primary unit: removing default while other versions remain must NOT un-import
    freed, cleared = remove_image_version!(a, "default", "driftCorrected")
    @test freed > 0 && cleared == false
    # restore default for the batch reclaim below
    _mk_ver!(a, "import.ome.zarr")
    ra0 = init_object(proj.uid, a.uid); ra0.filepath["default"] = "import.ome.zarr"; save!(ra0)

    # reclaim_inactive! frees ALL non-active (default + af), keeps drift; imgB skipped
    tot, reclaimed = reclaim_inactive!(proj.uid, [a.uid, b.uid])
    @test reclaimed == [a.uid]
    @test tot > 0
    @test !isdir(joinpath(img_zero_dir(a), "import.ome.zarr"))    # original gone
    @test !isdir(joinpath(img_zero_dir(a), "af.ome.zarr"))        # intermediate gone
    @test  isdir(joinpath(img_zero_dir(a), "drift.ome.zarr"))     # active kept
    @test  isdir(joinpath(img_zero_dir(b), "import.ome.zarr"))    # b untouched

    ra = init_object(proj.uid, a.uid)
    @test ra.status == IMAGE_DONE                                     # NOT un-imported
    @test ra.filepath["_active"] == "driftCorrected"
    @test collect(keys(filter(kv -> kv.first != "_active", ra.filepath))) == ["driftCorrected"]
    @test ra.meta["SizeC"] == 2                                   # dims kept
    @test Cecelia.versioned_get(ra.im_channel_names, "default") == ["ch0","ch1"]  # channel names kept
    rm(proj.root; recursive=true)
end

# ── VN P5 — inner_versions_of + prune_inner_versions! ──────────────────────────
# The prune surface reads `inner_versions_of` to list what's on disk (dry-run + inventory) and
# calls `prune_inner_versions!` on confirm. Every guardrail belongs in the helper, not just the
# route — a REPL / MCP caller must hit the same rules. Full plan: docs/todo/VN_VERSIONING_PLAN.md
# → P5.
@testset "VN P5 — inner_versions_of + prune_inner_versions!" begin
    _mk_ver_dir!(base, rel, bytes) = (p = joinpath(base, rel); mkpath(dirname(p));
                                       mkpath(p); write(joinpath(p, "chunk"), rand(UInt8, bytes)); rel)

    proj = create_project!(name="prune-test-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="a")

    # Bucket A exercised via `filepath` (0/{uid}/…) — the more permissively-typed field
    # (`Union{String,Dict{String,Any}}` on the value; labels/branch_labels enforce Vector-or-Dict so
    # a hand-built `_active` String literal in a test dict would fail the type check. `labels` is
    # covered by the API integration test which builds ccid.json via `commit_state!`).
    # Versioned `default` → {v1, v2, v3}; v3 is _latest. Q1 layout: v2+ nest under `{vn}/vN/`;
    # v1 stays flat for backward-compat with legacy projects.
    _mk_ver_dir!(img_zero_dir(img), "img_v1.ome.zarr",              4096)   # legacy flat v1
    _mk_ver_dir!(img_zero_dir(img), "default/v2/img.ome.zarr",      8192)
    _mk_ver_dir!(img_zero_dir(img), "default/v3/img.ome.zarr",     16384)

    img.filepath = Dict{String,Union{String,Dict{String,Any}}}(
        "default" => Dict{String,Any}(
            "v1" => "img_v1.ome.zarr", "v2" => "default/v2/img.ome.zarr",
            "v3" => "default/v3/img.ome.zarr", "_latest" => "v3"),
        "_active" => "default")
    img.status = IMAGE_DONE; save!(img)

    # inventory: three (value_name, version) triples ⇒ 3 rows on filepath; v3 flagged latest.
    rows = Cecelia.inner_versions_of(img)
    fp_rows = [r for r in rows if r.field == "filepath"]
    @test length(fp_rows) == 3
    latests = Set((r.valueName, r.version) for r in fp_rows if r.isLatest)
    @test latests == Set([("default", "v3")])
    v2bytes = sum(r.bytes for r in fp_rows if r.version == "v2")
    v1bytes = sum(r.bytes for r in fp_rows if r.version == "v1")
    @test v2bytes >= 8000                                         # 8192 + fs overhead
    @test v1bytes >= 4000                                         # 4096 + fs overhead

    # dry-run: nothing removed on disk, `apply=false` in the summary; freedBytes matches the rows
    dry = Cecelia.prune_inner_versions!(img, "default", ["v1", "v2"]; apply = false)
    @test dry["apply"] == false
    @test length(dry["removed"]) == 2
    @test dry["freedBytes"] >= v1bytes + v2bytes
    @test isdir(joinpath(img_zero_dir(img), "default/v2/img.ome.zarr"))         # untouched
    @test isdir(joinpath(img_zero_dir(img), "img_v1.ome.zarr"))                 # untouched
    @test length(Cecelia.inner_versions_of(img)) == 3                            # ccid untouched too

    # Guardrail: refusing to prune `_latest` — v3 goes to `skipped` with the field names it holds,
    # v1 still gets pruned (mixed request splits cleanly, doesn't fail the batch).
    ref = Cecelia.prune_inner_versions!(img, "default", ["v1", "v3"]; apply = false)
    skipped_vs = Set(String(r["version"]) for r in ref["skipped"])
    @test skipped_vs == Set(["v3"])
    @test occursin("_latest", first(ref["skipped"])["reason"])
    @test length(ref["errors"]) == 1
    @test length(ref["removed"]) == 1 && String(ref["removed"][1]["version"]) == "v1"

    # apply: v1 + v2 gone on disk, ccid entries removed, v3 (latest) intact — every guardrail on the
    # LATEST-on-any-field snapshot BEFORE any deletion, so pruning [v2, v3] refuses v3 rather than
    # silently promoting v2 to _latest.
    live = Cecelia.prune_inner_versions!(img, "default", ["v1", "v2"]; apply = true)
    @test live["apply"] == true
    @test live["freedBytes"] >= v1bytes + v2bytes
    @test !isdir(joinpath(img_zero_dir(img), "img_v1.ome.zarr"))
    @test !isdir(joinpath(img_zero_dir(img), "default/v2/img.ome.zarr"))
    @test  isdir(joinpath(img_zero_dir(img), "default/v3/img.ome.zarr"))         # latest kept
    # empty vN parent dir is swept — a stray `default/v2/` would otherwise linger forever
    @test !isdir(joinpath(img_zero_dir(img), "default/v2"))

    # ccid.json side: v3 is the only remaining version on filepath's inner dict
    ri = init_object(proj.uid, img.uid)
    @test sort(Cecelia.version_keys(ri.filepath["default"])) == ["v3"]

    # A prune of the sole remaining version (which is _latest) is a no-op — refused.
    empty_req = Cecelia.prune_inner_versions!(img, "default", String[]; apply = false)
    @test empty_req["freedBytes"] == 0
    rf = Cecelia.prune_inner_versions!(ri, "default", ["v3"]; apply = false)
    @test length(rf["skipped"]) == 1 && length(rf["removed"]) == 0

    rm(proj.root; recursive=true)
end

# ── Analysis reset: drop everything derived, keep the image ────────────────────
# The other half of the delete story (docs/todo/IMAGE_DELETE_PLAN.md): `remove_image_version!` sheds
# STORES, `reset_image_analysis!` sheds NUMBERS, and neither may do the other's job. The keep-list is
# asserted by NAME rather than by count, so adding a new analysis dir to the image layout fails here
# until it is deliberately classified (Decision 7 — a delete-list would have leaked it silently).
@testset "Analysis reset keeps the image and drops the numbers" begin
    @test Cecelia.ANALYSIS_KEEP == Set(["ccid.json", "runlog.json", "runlog.archive.jsonl", "gating", "roiReviews"])

    proj = create_project!(name="reset-test-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="a")

    # an image store (must survive) …
    zdir = joinpath(img_zero_dir(img), "import.ome.zarr"); mkpath(zdir)
    write(joinpath(zdir, "chunk"), rand(UInt8, 2048))
    img.filepath = Dict("default"=>"import.ome.zarr", "_active"=>"default")
    img.im_channel_names = Dict{String,Union{Vector{String},String}}("default"=>["ch0"], "_active"=>"default")
    img.meta   = Dict{String,Any}("SizeC"=>1, "SizeT"=>1, "SizeZ"=>3)
    img.attr   = Dict{String,Any}("treatment"=>"CTRL")
    img.status = IMAGE_DONE
    img.labels = Dict("A"=>["A.zarr"])          # not versioned — a plain valueName → files map
    img.label_props = Dict("A"=>"A.h5ad")
    save!(img)

    # … and one file in every derived location, plus the things the keep-list protects
    for sub in ("labels", "labelProps", "populations", "stats", "mesh", "qc", "cl",
                "spatialGraph", "spatialStats", "branchLabels")
        mkpath(joinpath(img._dir, sub))
        write(joinpath(img._dir, sub, "x.bin"), rand(UInt8, 1024))
    end
    write(joinpath(img._dir, "runlog.json"), "[]")
    mkpath(joinpath(img._dir, "gating"))
    write(joinpath(img._dir, "gating", "A.json"), "{}")        # hand-drawn gates — must SURVIVE

    # the storage box's number IS what a reset would free — one accounting, so the box can't promise
    # bytes the reset doesn't deliver
    predicted = analysis_bytes_of(img)
    @test predicted > 0

    freed, dropped = reset_image_analysis!(img)

    @test freed == predicted
    @test analysis_bytes_of(img) == 0                              # nothing derived left to free
    @test freed > 0
    @test "labels" in dropped && "qc" in dropped && "spatialGraph" in dropped
    for sub in ("labels", "labelProps", "populations", "stats", "mesh", "qc", "cl",
                "spatialGraph", "spatialStats", "branchLabels")
        @test !ispath(joinpath(img._dir, sub))
    end
    # the keep-list survives, by name
    @test isfile(joinpath(img._dir, "ccid.json"))
    @test isfile(joinpath(img._dir, "runlog.json"))
    # gate polygons are user work, not output: a re-run under the same value_name reuses them
    @test isfile(joinpath(img._dir, "gating", "A.json"))
    @test !("ccid.json" in dropped) && !("runlog.json" in dropped) && !("gating" in dropped)

    # NO store is shed — that is remove_image_version!'s job (Decision 9)
    @test isdir(zdir)

    ri = init_object(proj.uid, img.uid)
    @test ri isa CciaImage
    @test Cecelia.versioned_get(ri.filepath, "default") == "import.ome.zarr"   # version untouched
    @test ri.filepath["_active"] == "default"
    @test ri.status == IMAGE_DONE                                                  # still imported
    @test ri.meta["SizeC"] == 1                                                # calibration/dims kept
    @test ri.attr["treatment"] == "CTRL"                                       # annotations kept
    # the analysis REGISTRATIONS are cleared, so nothing points at a deleted file
    @test isempty(ri.labels)
    @test isempty(ri.label_props)

    # idempotent: a second reset on an already-clean image is a no-op, not an error
    freed2, dropped2 = reset_image_analysis!(ri)
    @test freed2 == 0 && isempty(dropped2)

    rm(proj.root; recursive=true)
end

# ── rename_value_name! — sweeps every artifact keyed by the vn ────────────────
# Recovery scenario: someone segmented a value_name they didn't mean to (calling a T-cell segmentation
# "T cells" while a downstream chain expects "default"). Renaming must move every artifact keyed by
# the old vn — the label store, its `_nuc` sibling, labelProps + its `__tracks`/`__branch` companions,
# clustfeatures sidecars, `gating/{vn}.json` (whose internal `value_name` field also has to swing),
# branchLabels, and every ccid.json registration that indexes it. `_active` follows if it pointed at
# the renamed vn, and the run-log's `valueName` entries are rewritten so history reads consistently.
@testset "rename_value_name! rewrites every artifact + ccid keyed by the vn" begin
    proj = create_project!(name="vnrn-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="a")

    # seed one image store so the model is happy
    zdir = joinpath(img_zero_dir(img), "import.ome.zarr"); mkpath(zdir)
    write(joinpath(zdir, "chunk"), rand(UInt8, 1024))
    img.filepath = Dict("default"=>"import.ome.zarr", "_active"=>"default")
    img.meta   = Dict{String,Any}("SizeC"=>1, "SizeT"=>1, "SizeZ"=>1)
    img.status = IMAGE_DONE

    # seed a rich analysis surface under value_name "T cells" — every sidecar family the primitive
    # walks. Filenames follow the {vn}.{ext} + {vn}_nuc.{ext} convention img_*_path enforces.
    src_vn = "T cells"
    # labels — base + nuc zarr
    lbase = joinpath(img._dir, "labels", "$(src_vn).zarr"); mkpath(joinpath(lbase, "0"))
    write(joinpath(lbase, "0", "chunk"), rand(UInt8, 256))
    lnuc  = joinpath(img._dir, "labels", "$(src_vn)_nuc.zarr"); mkpath(lnuc)
    write(joinpath(lnuc, "chunk"), rand(UInt8, 256))
    img.labels = Dict("$(src_vn)"=>["$(src_vn).zarr", "$(src_vn)_nuc.zarr"])
    # branchLabels
    bdir = joinpath(img._dir, "branchLabels", "$(src_vn).zarr"); mkpath(bdir)
    write(joinpath(bdir, "chunk"), rand(UInt8, 128))
    img.branch_labels = Dict("$(src_vn)"=>["$(src_vn).zarr"])
    # labelProps: main + tracks + branch + clustfeatures
    mkpath(joinpath(img._dir, "labelProps"))
    write(joinpath(img._dir, "labelProps", "$(src_vn).h5ad"),                     rand(UInt8, 32))
    write(joinpath(img._dir, "labelProps", "$(src_vn)__tracks.h5ad"),             rand(UInt8, 32))
    write(joinpath(img._dir, "labelProps", "$(src_vn)__branch.h5ad"),             rand(UInt8, 32))
    write(joinpath(img._dir, "labelProps", "$(src_vn).clustfeatures.json"),       "{}")
    write(joinpath(img._dir, "labelProps", "$(src_vn)__tracks.clustfeatures.json"), "{}")
    img.label_props = Dict("$(src_vn)"=>"$(src_vn).h5ad", "_active"=>"$(src_vn)")
    # gating sidecars — real save_pop_tree!, so we can verify the internal value_name swings too
    mkpath(joinpath(img._dir, "gating"))
    for pt in ("flow", "track", "clust", "trackclust", "region", "branch")
        m = Cecelia.PopulationTree(; pop_type=pt, value_name=src_vn)
        Cecelia.save_pop_tree!(m, img._dir)
    end
    # an ROI set scored on this segmentation records it as `valueName`; another one does not
    mkpath(img_rois_dir(img))
    write_json_atomic(img_rois_path(img, "frags"), Dict{String,Any}("valueName" => src_vn, "rois" => Any[]))
    write_json_atomic(img_rois_path(img, "other"), Dict{String,Any}("valueName" => "nuc", "rois" => Any[]))
    # hand corrections: an edit drawn in the viewer and not applied yet, and the applied ones' journal
    Cecelia.start_label_edits!(img._dir, src_vn, lbase; max_id = 3)
    Cecelia.append_label_edit!(img._dir, src_vn, Cecelia.load_label_edits(img._dir, src_vn); kind = "delete",
        t = 0, cell = 0, planes = [0 => [Cecelia.LabelEditRun(1, 1, 2, 3, 0)]])
    Cecelia.append_label_corrections!(img._dir, src_vn, [Dict("op" => "label.remove")])
    # meta funParamsByName: per-fun bank keyed by vn (see FUN_PARAMS_BY_NAME_META_KEY)
    img.meta[Cecelia.FUN_PARAMS_BY_NAME_META_KEY] = Dict{String,Any}(
        "segment.cellpose" => Dict{String,Any}("$(src_vn)" => Dict{String,Any}("cellDiameter"=>17.5)),
        "tracking.bayesian_tracking" => Dict{String,Any}("$(src_vn)" => Dict{String,Any}("maxSearchRadius"=>25.0)),
        "spatialAnalysis.cellContacts" => Dict{String,Any}("nuc" => Dict{String,Any}("popsA"=>["$(src_vn)/qc"])),
    )
    img.meta[Cecelia.FUN_PARAMS_META_KEY] = Dict{String,Any}(
        "spatialAnalysis.cellContacts" => Dict{String,Any}("popsA"=>["$(src_vn)/qc"]))
    save!(img)
    # runlog: pretend the segmentation ran, so the vn appears in the history
    Cecelia.append_run_log!(img, "segment.cellpose", src_vn, "done",
                            Dict{String,Any}("cellDiameter"=>17.5))
    # runs that READ the segmentation by name: a contact analysis on another label set naming
    # `T cells/qc` and `nuc/qc`, and a measure naming it as its label set
    Cecelia.append_run_log!(img, "spatialAnalysis.cellContacts", "nuc", "done",
                            Dict{String,Any}("popsA" => ["$(src_vn)/qc", "nuc/qc"], "popsB" => ["$(src_vn)/"]))
    Cecelia.append_run_log!(img, "segment.measureLabels", src_vn, "done",
                            Dict{String,Any}("outputValueName" => src_vn))

    append_corrections!(img._dir, src_vn, [Dict("op" => "track.split")]; run_id = "e1")
    append_label_corrections!(img._dir, src_vn, [Dict("op" => "label.delete")]; run_id = "e2")

    dst_vn = "default"

    # guards — every refusal is at the primitive level, not the route
    @test_throws Exception rename_value_name!(img, "nope", dst_vn)                   # from doesn't exist
    @test_throws Exception rename_value_name!(img, src_vn, "")                       # empty to
    @test_throws Exception rename_value_name!(img, src_vn, src_vn)                   # from == to
    @test_throws Exception rename_value_name!(img, src_vn, "foo/bar")                # path separator
    @test_throws Exception rename_value_name!(img, src_vn, ".hidden")                # leading dot
    @test_throws Exception rename_value_name!(img, src_vn, "x__tracks")              # reserved suffix
    # collision: seed a second vn and refuse to rename onto it
    img.labels["stub"] = ["stub.zarr"]; save!(img)
    @test_throws Exception rename_value_name!(img, src_vn, "stub")
    delete!(img.labels, "stub"); save!(img)
    # collision ON DISK with nothing registered (a cancelled run's leftover store): refused up front by
    # the label writers' canonical check, before anything moves — not halfway through `mv`
    for orphan in (joinpath(img._dir, "labels", "orphan_nuc.zarr"),
                   joinpath(img._dir, "branchLabels", "orphan.zarr"),
                   joinpath(img._dir, "labelProps", "orphan__branch.h5ad"))
        endswith(orphan, ".h5ad") ? write(orphan, "x") : mkpath(orphan)
        err = try; rename_value_name!(img, src_vn, "orphan"); nothing; catch e; e; end
        @test err isa ErrorException && occursin("'orphan' is already taken", err.msg) &&
              occursin("'orphan_2'", err.msg)
        @test isdir(lbase) && isdir(lnuc) && isdir(bdir)                    # nothing moved
        rm(orphan; recursive = true)
    end

    # do the rename
    r = init_object(proj.uid, img.uid)
    result = rename_value_name!(r, src_vn, dst_vn)
    @test result["renamed"] == true

    # every file moved
    @test !ispath(joinpath(img._dir, "labels", "$(src_vn).zarr"))
    @test Cecelia.pending_label_edits(img._dir, dst_vn, joinpath(img._dir, "labels", "$(dst_vn).zarr")) == 1
    @test Cecelia.load_label_corrections(img._dir, dst_vn)["valueName"] == dst_vn
    @test length(Cecelia.load_label_corrections(img._dir, dst_vn)["entries"]) == 1
    @test !any(occursin(src_vn), readdir(joinpath(img._dir, "corrections")))
    @test load_roi_set(img, "frags")["valueName"] == dst_vn
    @test load_roi_set(img, "other")["valueName"] == "nuc"
    # the edit journals follow, and none is left under the old name
    for load in (load_corrections, load_label_corrections)
        @test length(load(img._dir, dst_vn)["entries"]) == 1 && load(img._dir, dst_vn)["valueName"] == dst_vn
        @test isempty(load(img._dir, src_vn)["entries"])
    end
    @test !ispath(joinpath(img._dir, "labels", "$(src_vn)_nuc.zarr"))
    @test  isdir(joinpath(img._dir, "labels", "$(dst_vn).zarr"))
    @test  isdir(joinpath(img._dir, "labels", "$(dst_vn)_nuc.zarr"))
    @test  isdir(joinpath(img._dir, "branchLabels", "$(dst_vn).zarr"))
    @test  isfile(joinpath(img._dir, "labelProps", "$(dst_vn).h5ad"))
    @test  isfile(joinpath(img._dir, "labelProps", "$(dst_vn)__tracks.h5ad"))
    @test  isfile(joinpath(img._dir, "labelProps", "$(dst_vn)__branch.h5ad"))
    @test  isfile(joinpath(img._dir, "labelProps", "$(dst_vn).clustfeatures.json"))
    @test  isfile(joinpath(img._dir, "labelProps", "$(dst_vn)__tracks.clustfeatures.json"))
    @test !isfile(joinpath(img._dir, "labelProps", "$(src_vn).h5ad"))
    # gating sidecars: every suffix moved, and their internal value_name matches the new name
    for pt in ("flow", "track", "clust", "trackclust", "region", "branch")
        @test !isfile(Cecelia.gating_path(img._dir, src_vn; pop_type=pt))
        p = Cecelia.gating_path(img._dir, dst_vn; pop_type=pt)
        @test isfile(p)
        m = Cecelia.load_pop_tree(img._dir, dst_vn; pop_type=pt)
        @test m.value_name == dst_vn
    end

    # ccid.json — keys swung on labels/label_props/branch_labels, filenames rewritten, _active swung,
    # funParamsByName rekeyed
    ri = init_object(proj.uid, img.uid)
    @test haskey(ri.labels, dst_vn)         && !haskey(ri.labels, src_vn)
    @test haskey(ri.label_props, dst_vn)    && !haskey(ri.label_props, src_vn)
    @test haskey(ri.branch_labels, dst_vn)  && !haskey(ri.branch_labels, src_vn)
    @test ri.label_props["_active"] == dst_vn
    @test sort(ri.labels[dst_vn]) == sort(["$(dst_vn).zarr", "$(dst_vn)_nuc.zarr"])
    @test ri.branch_labels[dst_vn] == ["$(dst_vn).zarr"]
    @test ri.label_props[dst_vn]  == "$(dst_vn).h5ad"
    fpbn = get(ri.meta, Cecelia.FUN_PARAMS_BY_NAME_META_KEY, Dict{String,Any}())
    @test haskey(fpbn, "segment.cellpose") &&
          haskey(fpbn["segment.cellpose"], dst_vn) && !haskey(fpbn["segment.cellpose"], src_vn)
    @test haskey(fpbn, "tracking.bayesian_tracking") &&
          haskey(fpbn["tracking.bayesian_tracking"], dst_vn)
    @test fpbn["spatialAnalysis.cellContacts"]["nuc"]["popsA"] == ["$(dst_vn)/qc"]   # saved form params too
    @test ri.meta[Cecelia.FUN_PARAMS_META_KEY]["spatialAnalysis.cellContacts"]["popsA"] == ["$(dst_vn)/qc"]

    # runlog entries rewritten — history reads consistently after a rename
    entries = Cecelia.read_run_log(ri)
    @test any(e -> String(get(e, :valueName, get(e, "valueName", ""))) == dst_vn, entries)
    @test !any(e -> String(get(e, :valueName, get(e, "valueName", ""))) == src_vn, entries)
    # …and so are the names inside the params, so whatever reads a run's populations still finds them
    contacts = Cecelia.run_log_row(only(filter(e -> e["fun"] == "spatialAnalysis.cellContacts", entries)))
    @test contacts.params["popsA"] == ["$(dst_vn)/qc", "nuc/qc"]
    @test contacts.params["popsB"] == ["$(dst_vn)/"]
    @test Cecelia.run_log_row(only(filter(e -> e["fun"] == "segment.measureLabels", entries))).params["outputValueName"] == dst_vn
    @test haskey(Cecelia.run_pop_reads(ri), (dst_vn, "/qc")) && !haskey(Cecelia.run_pop_reads(ri), (src_vn, "/qc"))

    # idempotency: renaming the same from again now fails cleanly (no partial state to reason about)
    @test_throws Exception rename_value_name!(ri, src_vn, dst_vn)

    rm(proj.root; recursive=true)
end

# ── rename_pop_refs! — a population renamed or moved: the runs that name it by path follow ──────
# One level down from the label-set rename above: runs name a population by its PATH (`B/qc/cd4`, or a
# bare `/qc/cd4` on the run's own label set), so a rename/move of `/qc` must rewrite those names in the
# run log (archive included), its `gates` stamps and the saved form params — or the task-history dialog,
# chain-from-history and the `used_by_runs` guard (`run_pop_reads`) lose those runs.
@testset "rename_pop_refs! rewrites population paths in the run log and saved params" begin
    proj = create_project!(name="poprn-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="a")
    fun  = "spatialAnalysis.cellContacts"        # popsA / popsB are population pickers
    img.meta = Dict{String,Any}(
        Cecelia.FUN_PARAMS_META_KEY => Dict{String,Any}(fun => Dict{String,Any}(
            "valueName" => "B", "popsA" => ["/qc/cd4"], "popsB" => ["T/qc"])),
        Cecelia.FUN_PARAMS_BY_NAME_META_KEY => Dict{String,Any}(fun => Dict{String,Any}(
            "B" => Dict{String,Any}("valueName" => "B", "popsA" => ["B/qc"]))))
    save!(img)
    # an archived run: the bare form, on its own label set `B`, and a system segment under the pop
    Cecelia._append_run_log_archive!(img._dir, Any[Dict{String,Any}(
        "fun" => fun, "valueName" => "B", "status" => "done",
        "params" => Dict{String,Any}("popsA" => ["/qc/cd4/_tracked"], "popsB" => ["/qcx"]))])
    # recent runs: prefixed (`B/…`, `B/root/…`), another label set's same path (left alone), a key the
    # spec doesn't declare a picker (left alone), and a gate stamp
    append_run_log!(img, fun, "nuc", "done",
                    Dict{String,Any}("popsA" => ["B/qc/cd4", "B/root/qc", "T/qc"], "popsB" => ["nuc/qc"],
                                     "note" => "B/qc"))
    Cecelia._update_run_log!(img) do es
        es[end]["gates"] = Any[Dict{String,Any}("valueName" => "B", "path" => "/qc/cd4", "hash" => "h1"),
                               Dict{String,Any}("valueName" => "T", "path" => "/qc", "hash" => "h2")]
        es
    end
    @test haskey(run_pop_reads(img), ("B", "/qc/cd4"))

    rename_pop_refs!(img, "B", ["/qc" => "/live/QC"])

    old_ = Cecelia.run_log_row(only(read_run_log_archive(img))).params
    @test old_["popsA"] == ["/live/QC/cd4/_tracked"]     # the subtree and its system segment follow
    @test old_["popsB"] == ["/qcx"]                      # a sibling sharing the prefix is not under `/qc`
    e = only(read_run_log(img))
    p = Cecelia.run_log_row(e).params
    @test p["popsA"] == ["B/live/QC/cd4", "B/root/live/QC", "T/qc"]
    @test p["popsB"] == ["nuc/qc"]
    @test p["note"] == "B/qc"
    @test [(String(g["valueName"]), String(g["path"])) for g in e["gates"]] == [("B", "/live/QC/cd4"), ("T", "/qc")]
    reads = run_pop_reads(img)
    @test haskey(reads, ("B", "/live/QC/cd4")) && haskey(reads, ("B", "/live/QC"))
    @test !haskey(reads, ("B", "/qc/cd4")) && !haskey(reads, ("B", "/qc"))
    @test haskey(reads, ("T", "/qc"))

    ri = init_object(proj.uid, img.uid)
    @test ri.meta[Cecelia.FUN_PARAMS_META_KEY][fun]["popsA"] == ["/live/QC/cd4"]
    @test ri.meta[Cecelia.FUN_PARAMS_META_KEY][fun]["popsB"] == ["T/qc"]
    @test ri.meta[Cecelia.FUN_PARAMS_BY_NAME_META_KEY][fun]["B"]["popsA"] == ["B/live/QC"]

    # a move back (`/live/QC/cd4` → `/cd4`) and a no-op rename leave the rest alone
    rename_pop_refs!(img, "B", ["/live/QC/cd4" => "/cd4", "/x" => "/x"])
    @test Cecelia.run_log_row(only(read_run_log(img))).params["popsA"] == ["B/cd4", "B/root/live/QC", "T/qc"]

    rm(proj.root; recursive=true)
end

# A run's `gates` stamp names the uid it read at each path. Given the moved uids (`follow_pop_paths!`
# passes them), the rewrite follows the POPULATION: a run that read a different population at the old
# path — rename `/qc` → `/live`, add a new `/qc`, run on it, undo twice, redo the rename — stays put.
@testset "rename_pop_refs! with uids moves only the runs that read the moved population" begin
    proj = create_project!(name="poprnu-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="a")
    fun  = "spatialAnalysis.cellContacts"
    pars = Dict{String,Any}("popsA" => ["B/qc"], "popsB" => ["/qc/_tracked", "/qc/cd4"])
    stamp(u) = Any[Dict{String,Any}("valueName" => "B", "path" => "/qc", "hash" => "h", "uid" => u)]
    for (i, gates) in enumerate([stamp("u2"), stamp("u1"), nothing,
                                 Any[Dict{String,Any}("valueName" => "B", "path" => "/qc", "hash" => "h")]])
        append_run_log!(img, fun, "B", "done", pars)
        Cecelia._update_run_log!(img) do es
            es[end]["taskId"] = "r$i"
            gates === nothing || (es[end]["gates"] = gates)
            es
        end
    end
    rename_pop_refs!(img, "B", ["/qc" => "/live", "/qc/cd4" => "/live/cd4"];
                     uids = Dict("/qc" => "u1", "/qc/cd4" => "c1"))
    row(t) = only(filter(e -> e["taskId"] == t, read_run_log(img)))
    # r1 read u2 — another population at `/qc`: nothing of it moves, its stamp included
    @test Cecelia.run_log_row(row("r1")).params == merge(pars, Dict("valueName" => "B"))
    @test row("r1")["gates"][1]["path"] == "/qc" && row("r1")["gates"][1]["uid"] == "u2"
    # r2 read u1 itself: it follows, its system segment and its unstamped child too
    @test Cecelia.run_log_row(row("r2")).params["popsA"] == ["B/live"]
    @test Cecelia.run_log_row(row("r2")).params["popsB"] == ["/live/_tracked", "/live/cd4"]
    @test row("r2")["gates"][1]["path"] == "/live"
    # no stamp, or one from before uids were stamped: by path, as before
    for t in ("r3", "r4")
        @test Cecelia.run_log_row(row(t)).params["popsA"] == ["B/live"]
    end
    @test row("r4")["gates"][1]["path"] == "/live"
    reads = run_pop_reads(img)
    @test haskey(reads, ("B", "/qc")) && haskey(reads, ("B", "/live"))   # r1 still guards the new `/qc`

    # `follow_pop_paths!` builds those uids from the tree's uid → path diff
    m = PopulationTree(pop_type = "flow", value_name = "B")
    add_pop!(m, "qc"; parent = ROOT, filter_measure = "track_id", filter_fun = "gt", filter_values = 0)
    before = copy(m.uid_index)
    rename_pop!(m, "/qc", "gone")
    Cecelia._update_run_log!(img) do es
        es[findfirst(e -> e["taskId"] == "r1", es)]["gates"][1]["uid"] = pop_uid(m, "/gone"); es
    end
    follow_pop_paths!(img, "B", before, m)
    @test Cecelia.run_log_row(row("r1")).params["popsA"] == ["B/gone"]
    @test Cecelia.run_log_row(row("r2")).params["popsA"] == ["B/live"]   # stamped another uid

    # the nearest ancestor wins, whatever order the renames come in: `/qc/cd4` moved out to `/cd4`
    # while `/qc` became `/live` lands at `/cd4`, never at `/live/cd4`
    rn = Cecelia._prefix_renamer(["/qc" => "/live", "/qc/cd4" => "/cd4"])
    @test rn("/qc/cd4/_tracked") == "/cd4/_tracked" && rn("/qc/x") == "/live/x"
    @test Cecelia._prefix_renamer(["/qc/cd4" => "/cd4", "/qc" => "/live"])("/qc/cd4") == "/cd4"

    # a track stamp at the same path as the moved FLOW pop is not the flow pop: neither compared nor moved
    append_run_log!(img, "clustTracks.cluster", "B", "done", Dict{String,Any}("popsToCluster" => ["B/fast"]))
    Cecelia._update_run_log!(img) do es
        es[end]["taskId"] = "r5"
        es[end]["gates"] = Any[Dict{String,Any}("valueName" => "B", "path" => "/fast", "hash" => "h", "uid" => "f1"),
                               Dict{String,Any}("valueName" => "B", "path" => "/fast", "hash" => "h",
                                                "uid" => "t1", "popType" => "track")]
        es
    end
    rename_pop_refs!(img, "B", ["/fast" => "/fast2"]; uids = Dict("/fast" => "f1"), pop_type = "flow")
    @test Cecelia.run_log_row(row("r5")).params["popsToCluster"] == ["B/fast2"]
    @test [String(g["path"]) for g in row("r5")["gates"]] == ["/fast2", "/fast"]

    rm(proj.root; recursive=true)
end

