# A branch network is kept under the label set's name but beside it, so neither run made the other's output.
@testset "_run_maker: a branch network of the same name is not the label set's maker" begin
    e(id, fn, p) = Dict{String,Any}("taskId" => id, "fun" => fn, "status" => "done", "params" => Dict{String,Any}(p))
    log = [e("s", "segment.cellposeMeasure", ["valueName" => "default", "outputValueName" => "B"]),
           e("n", "segment.branching", ["valueName" => "B", "outputValueName" => "B"])]
    maker(fn, into, l = log; ns = "labels") = (m = Cecelia._run_maker(l, fn, "B", ns, into, Dict{String,Any}()); m === nothing ? "" : m["taskId"])
    @test maker("", false) == "s"
    @test maker("segment.correct_measures", true) == "s"
    @test maker("segment.branching", false; ns = "branch_labels") == "n"
    @test maker("segment.cellposeMeasure", false, log[2:2]) == ""
end

# Segment into `B`, skeletonise `B` into a network of the same name (Branching's default name is `default`, so
# segmenting to `default` gives this too), then track `B`'s cells.
@testset "a branch network of the label set's name: replaces, staleness, chain edges, usage, RO-Crate" begin
    proj = create_project!(name = "branch-same-name-$(rand(1000:9999))")
    s = add_set!(proj; name = "s")
    img = add_image!(s; name = "img")
    commit_state!(img) do raw
        raw["labels"] = Dict{String,Any}("B" => ["B.zarr"])
        raw["label_props"] = Dict{String,Any}("B" => "B.h5ad")
    end
    load() = init_object(proj.uid, img.uid)
    seg = Dict{String,Any}("valueName" => "default", "outputValueName" => "B")
    net = Dict{String,Any}("valueName" => "B", "outputValueName" => "B")
    trk = Dict{String,Any}("valueName" => "B", "popsToTrack" => String[])
    # a first network replaces nothing, though a segmentation has the name; the next one replaces the first
    @test run_replaces("segment.branching", load(), net) === nothing
    function run!(id, fn, p; replaces = :now)
        pv = run_provenance(fn, load(), p)
        Cecelia.open_run_log!(load(), fn, string(get(p, "valueName", "")), p; task_id = id, inputs = pv.inputs,
                              replaces = replaces === :now ? pv.replaces : replaces)
        close_run_log!(load(), id, "done")
    end
    run!("s", "segment.cellposeMeasure", seg)
    run!("t", "tracking.bayesian_track_measures", trk)
    # as logged before the two were told apart: a replacement of the label set
    run!("n", "segment.branching", net; replaces = Dict{String,Any}("name" => "B", "ns" => "labels", "taskId" => "s"))
    commit_state!(raw -> raw["branch_labels"] = Dict{String,Any}("B" => ["B.zarr"]), load())
    rep = run_replaces("segment.branching", load(), net)
    @test rep["ns"] == "branch_labels" && rep["taskId"] == "n"
    # the network made nothing the tracks read, and the segmentation is still the set's current maker
    @test isempty(stale_outputs_for(load()).stale)
    run!("i", "cleanupImages.smooth", Dict{String,Any}("valueName" => "default"))
    log = read_run_log(load())
    for e in log                                    # the image the segmentation read was replaced since
        e["taskId"] == "i" && (e["replaces"] = Dict{String,Any}("name" => "default"))
    end
    write(Cecelia.run_log_path(img._dir), JSON3.write(log))
    @test "s" in Set(d["run"]["taskId"] for d in stale_outputs_for(load()).stale)

    # chain from history: the tracking reads the segmentation, not the network
    write(Cecelia.run_log_path(img._dir), JSON3.write([Dict{String,Any}("taskId" => id, "fun" => fn, "status" => "done",
        "valueName" => p["valueName"], "params" => p, "at" => "2026-12-20T12:0$i:00", "ceceliaVersion" => "0.2.15")
        for (i, (id, fn, p)) in enumerate([("s", "segment.cellposeMeasure", seg), ("n", "segment.branching", net),
                                           ("t", "tracking.bayesian_track_measures", trk)])]))
    r = chain_from_history(proj, [img.uid])
    node(fn) = only(n["id"] for n in r["template"]["nodes"] if n["fn"] == fn)
    edges = Set((e["from"], e["to"]) for e in r["template"]["edges"])
    @test (node("segment.cellposeMeasure"), node("tracking.bayesian_track_measures")) in edges
    @test (node("segment.cellposeMeasure"), node("segment.branching")) in edges
    @test !((node("segment.branching"), node("tracking.bayesian_track_measures")) in edges)

    # a set's Methods: a network on one of two images that nothing reads is a trial; one whose own
    # populations are in use is not
    groups = [((fn, "B"), Dict(u => (; at = "2026-12-20T12:0$i:00", params = p) for u in us)) for (i, (fn, p, us)) in enumerate(
        [("segment.cellposeMeasure", seg, ["x", "y"]), ("segment.branching", net, ["x"]), ("tracking.bayesian_track_measures", trk, ["x", "y"])])]
    usage(ns) = Cecelia._history_usage(groups, Cecelia._history_leaves, 2, [(ns, "B", "segment.")])
    @test usage("labels") == Dict(2 => "trial")
    @test isempty(usage("branch_labels"))
    # a board of the cells was made by the segmentation; a board of the network by Branching and what it read
    steps(key) = Set(t["task"] for t in history_params_table(proj, [img.uid]; pops = [key]))
    @test !("segment.branching" in steps("live::B/_tracked")) && "segment.cellposeMeasure" in steps("live::B/_tracked")
    @test steps("branch::B/x") == Set(["segment.cellposeMeasure", "segment.branching"])

    # RO-Crate: the network's own files, not the segmentation's
    g = Cecelia._RocGraph()
    name, ns, _ = Cecelia._run_output_identity("segment.branching", net, Cecelia._history_leaves("segment.branching"))
    ids = Cecelia._roc_data!(g, load(), proj.root, name, ns, "")
    @test length(ids) == 2 && any(endswith("branchLabels/B.zarr"), ids) && any(endswith("B__branch.h5ad"), ids)
    # renaming the set renames its network's record with it
    ren = Cecelia.rename_label_set_in_params(net, Cecelia._history_leaves("segment.branching"), "B", "C")
    @test ren == Dict{String,Any}("valueName" => "C", "outputValueName" => "C")
    rm(proj.root; recursive = true)
end
