# ── Hand edits a tracking run would replace (app/src/applied_track_edits.jl) ──────────────────────

# A tracking history on label set `B` of a fresh image, for this file and the `result_review_track_edits_*`
# ones: `track!`/`edit!`/`ran!` log runs, `asked` is what tracking those populations again would report.
const _TE_TRACK = "tracking.bayesian_track_measures"          # what the tracking page runs: a composite
_te_set() = add_set!(create_project!(name = "trk-edits-$(rand(1000:9999))"); name = "s")
# Explicit uid: `@testset` reseeds the RNG, so a generated one repeats in another testset's project
# (docs/DEV.md), whose run log this would write into. Time axis and scale: the chain pre-flight skips a
# tracking step on an image without them.
function _te_image(uid; set = _te_set())
    i = add_image!(set; name = "img", uid)
    merge!(i.meta, Dict{String,Any}("SizeT" => 5, "TimeIncrement" => 15, "TimeIncrementUnit" => "second",
        "PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5, "PhysicalSizeZ" => 2, "PhysicalSizeUnit" => "micrometer"))
    save!(i); i
end
function _te_ran!(img, fn, id, p = Dict{String,Any}(); status = "done")
    q = merge(Dict{String,Any}("valueName" => "B"), p)
    Cecelia.open_run_log!(img, fn, q["valueName"], q; task_id = id)
    close_run_log!(img, id, status)
end
_te_pops(xs...) = Dict{String,Any}("popsToTrack" => collect(String, xs))
_te_track!(img, id, xs...; kw...) = _te_ran!(img, _TE_TRACK, id, _te_pops(xs...); kw...)
function _te_edit!(img, id, n)
    append_corrections!(img._dir, "B", [Dict("op" => "track.join") for _ in 1:n]; run_id = id)
    _te_ran!(img, "tracking.correct_measures", id)
end
_te_asked(img, xs...; vn = "B") =
    run_track_edits(_TE_TRACK, img, merge(Dict{String,Any}("valueName" => vn), _te_pops(xs...)))

@testset "applied_track_edits: which hand edits a tracking run would still replace" begin
    set = _te_set()
    vn  = "B"
    k = 0
    img = _te_image("trkEdit$(k += 1)"; set)
    @test _te_asked(img) == 0                                   # no journal
    _te_track!(img, "t1")
    _te_edit!(img, "e1", 2); _te_edit!(img, "e2", 1)
    @test _te_asked(img) == 3
    @test run_track_edits("tracking.bayesian_tracking", img, Dict{String,Any}("valueName" => vn)) == 3
    # a correction, a re-measure and another segmentation replace nothing
    @test run_track_edits("tracking.correct_measures", img, Dict{String,Any}("valueName" => vn)) == 0
    @test run_track_edits("tracking.track_measures", img, Dict{String,Any}("valueName" => vn)) == 0
    @test run_track_edits(_TE_TRACK, img, Dict{String,Any}("valueName" => "other")) == 0
    # the journal is append-only: a failed run replaced nothing, a finished one did, later edits count again
    _te_track!(img, "t2"; status = "failed")
    @test _te_asked(img) == 3
    _te_track!(img, "t3")
    @test _te_asked(img) == 0
    _te_edit!(img, "e3", 1)
    @test _te_asked(img) == 1
    # a new segmentation under the same name starts without tracks
    _te_ran!(img, "segment.cellposeMeasure", "s1", Dict{String,Any}("valueName" => "default", "outputValueName" => vn))
    @test _te_asked(img) == 0

    # a branch network of the label set's name is another table: the tracks and their edits stay
    b = _te_image("trkEdit$(k += 1)"; set)
    _te_track!(b, "t1"); _te_edit!(b, "e1", 2)
    _te_ran!(b, "segment.branching", "n1", Dict{String,Any}("outputValueName" => vn))
    @test _te_asked(b) == 2

    # outlines drawn in the viewer: *Update measures* measures too, and keeps the tracks
    _te_edit!(img, "e4", 2)                                     # nothing before it is left: s1 took the tracks
    _te_ran!(img, "segment.update_measures", "u1")
    @test _te_asked(img) == 2
    # tracks linked there: one edit each, whatever ops it took, whether the update wrote outlines too or not
    for (k, fn) in enumerate(("tracking.update_tracks", "segment.update_measures"))
        append_corrections!(img._dir, vn, [Dict("op" => "track_link", "ops" => [Dict("op" => "track.split"), Dict("op" => "track.join")])]; run_id = "u$fn")
        _te_ran!(img, fn, "u$fn")
        @test _te_asked(img) == 2 + k
    end

    # populations are tracked, and replaced, on their own
    img = _te_image("trkEdit$(k += 1)"; set)
    _te_track!(img, "p1", "B/a"); _te_track!(img, "p2", "B/b")
    _te_edit!(img, "e1", 2)
    @test _te_asked(img, "B/a") == 2 && _te_asked(img, "B/c") == 0 && _te_asked(img) == 2
    _te_track!(img, "p3", "B/a")
    @test _te_asked(img, "B/b") == 2                            # the edits may be on b's tracks
    _te_track!(img, "p4", "B/a", "B/b")
    @test _te_asked(img, "B/b") == 0

    # an edit whose run is not in the log counts
    img = _te_image("trkEdit$(k += 1)"; set)
    append_corrections!(img._dir, vn, [Dict("op" => "track.split")])
    _te_track!(img, "t1")
    @test _te_asked(img) == 1 && _te_asked(img, "B/a") == 1

    # both places that ask before a run say so
    p = Dict{String,Any}("valueName" => vn)
    @test run_write_check(_TE_TRACK, [img], p)["trackEdits"] == Dict(img.uid => 1)
    @test !haskey(run_write_check(_TE_TRACK, [_te_image("trkEdit$(k += 1)"; set)], p), "trackEdits")
    tpl = ChainTemplate("tr", [chain_node(_TE_TRACK; id = "tr", params = p)], ChainEdge[], String[])
    said = [q["message"] for q in chain_preflight(load_project(img._dir |> dirname |> dirname |> basename), tpl, [img.uid])]
    @test "replaces 1 track edit made by hand" in said
end

@testset "rename_value_name!: a deleted segmentation's gates and settings don't attach to the one renamed to its name" begin
    img = _te_image("trkEdRnG")
    img.labels = Dict("C" => ["C.zarr"]); save!(img)
    draw!(vn, pt, name) = begin
        m = Cecelia.PopulationTree(; pop_type = pt, value_name = vn)
        add_pop!(m, name; filter_measure = "area", filter_fun = "gte", filter_values = 0.0)
        Cecelia.save_pop_tree!(m, img._dir)
    end
    draw!("B", "flow", "old"); draw!("B", "track", "old"); draw!("C", "flow", "mine")   # B was deleted since
    hist(vn) = Cecelia.gating_history_path(img._dir, vn; pop_type = "flow")
    rm(hist("C"); force = true)                       # drawn before gates kept a history
    @test isfile(hist("B"))
    fpbn = Cecelia.FUN_PARAMS_BY_NAME_META_KEY
    img.meta[fpbn] = Dict{String,Any}(_TE_TRACK => Dict{String,Any}("B" => Dict("maxLost" => 9), "C" => Dict("maxLost" => 1)))
    save!(img)
    rename_value_name!(img, "C", "B")
    @test length(readlines(hist("B"))) == 1           # the rename itself
    @test JSON3.read(read(state_file(img), String), Dict{String,Any})["meta"][fpbn][_TE_TRACK] ==
          Dict("B" => Dict("maxLost" => 1))
    @test pop_paths(load_pop_tree(img; value_name = "B", pop_type = "flow")) == ["/mine"]
    @test isempty(pop_paths(load_pop_tree(img; value_name = "B", pop_type = "track")))
end

@testset "track edits at risk: a deleted segmentation's tracking runs are not the renamed one's" begin
    img = _te_image("trkEdRnH")
    img.labels = Dict("C" => ["C.zarr"]); save!(img)
    append_corrections!(img._dir, "C", [Dict("op" => "track.join")]; run_id = "e1")
    c = Dict{String,Any}("valueName" => "C")
    _te_ran!(img, _TE_TRACK, "t0", c); _te_ran!(img, "tracking.correct_measures", "e1", c)
    _te_track!(img, "t1")                                      # tracks B, which is deleted after
    rename_value_name!(img, "C", "B")
    @test _te_asked(img) == 1
end
