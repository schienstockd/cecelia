# ── The QC records of one segmentation follow its rename (app/src/segmentation_qc.jl) ─────────────

# Explicit uids: `@testset` reseeds the RNG, so a generated one repeats in the next testset.
_sq_image(uid, vns...) = (img = add_image!(add_set!(create_project!(name = "segqc-$(rand(1000:9999))"); name = "s"); name = "a", uid);
    img.labels = Dict(v => ["$v.zarr"] for v in vns); img.label_props = Dict(v => "$v.h5ad" for v in vns);
    save!(img); img)
_sq_has(img, fun, stem) = isfile(Cecelia.qc_path(img, fun, stem))

@testset "rename_value_name!: the segmentation's QC goes along, and no other record does" begin
    img = _sq_image("segQcAll", "B")
    bank(fun, stem; n = 1, kw...) = write_qc(img, fun, stem, Any[]; metrics = Dict("nCells" => n), kw...)
    bare = ["segment.cellpose", "segment.measureLabels", "tracking.bayesian_tracking", "tracking.track_measures",
            "spatialAnalysis.cellContacts", "clustRegions.lensQuery", "behaviour.motif_discovery",
            "cohort.segment.measureLabels", "gating.flow",
            "calibration.tracking.bayesian_track_measures", "calibration.tracking.track_measures"]
    foreach(f -> bank(f, "B"), bare)
    bank("gating.track", "B"; source = Dict("gating" => "B__tracks.json"))
    bank("clustPops.cluster", "B.k1"; runSuffix = "k1", labelSet = "B")
    bank("cohort.clustPops.cluster", "B.k1")
    bank("spatialAnalysis.detectAggregates", "B.single")           # names no label set
    # a deleted segmentation's, under the new name
    bank("segment.cellpose", "T"; n = 99); bank("tracking.correct", "T"; n = 99)
    bank("clustPops.cluster", "T.old"; n = 99, runSuffix = "old", labelSet = "T")
    # spelled `B` but about something else: a graph, an image version, a longer segmentation name, a
    # deleted segmentation `B.x`'s run
    others = [("spatialAnalysis.cellNeighbours", "B"), ("cleanupImages.denoise", "B"), ("segment.cellpose", "B.x"),
              ("calibration.segment.cellpose", "B")]           # the image version it read
    foreach(o -> bank(o...), others)
    bank("clustPops.cluster", "B.x.k1"; runSuffix = "k1", labelSet = "B.x")
    past = 1.7e9                                    # an old file time, which a rewrite would lose
    fh = Base.Filesystem.open(Cecelia.qc_path(img, "segment.cellpose", "B"), Base.Filesystem.JL_O_RDWR)
    Base.Filesystem.futime(fh, past, past); close(fh)

    rename_value_name!(img, "B", "T")

    for f in [bare; "gating.track"]
        @test !_sq_has(img, f, "B")
        @test read_qc(img, f, "T")["valueName"] == "T" && read_qc(img, f, "T")["metrics"]["nCells"] == 1
    end
    @test mtime(Cecelia.qc_path(img, "segment.cellpose", "T")) == past
    @test read_qc(img, "gating.track", "T")["source"]["gating"] == basename(Cecelia.gating_path(img._dir, "T"; pop_type = "track"))
    k1 = read_qc(img, "clustPops.cluster", "T.k1")
    @test k1["labelSet"] == "T" && k1["valueName"] == "T.k1" && k1["runSuffix"] == "k1"
    @test _sq_has(img, "cohort.clustPops.cluster", "T.k1") && _sq_has(img, "spatialAnalysis.detectAggregates", "T.single")
    @test !_sq_has(img, "tracking.correct", "T") && !_sq_has(img, "clustPops.cluster", "T.old")
    @test all(o -> _sq_has(img, o...), others) && _sq_has(img, "clustPops.cluster", "B.x.k1")
    @test sort([k for k in keys(read_all_qc(img)) if occursin(r"/B(\.|$)", k)]) ==
          ["calibration.segment.cellpose/B", "cleanupImages.denoise/B", "clustPops.cluster/B.x.k1", "segment.cellpose/B.x", "spatialAnalysis.cellNeighbours/B"]
end

@testset "rename_value_name!: a name that extends the old one overwrites no run's QC" begin
    img = _sq_image("segQcExt", "B")
    for k in ("r", "x.r")
        write_qc(img, "behaviour.hmm_states", "B.$k", Any[]; runSuffix = k, labelSet = "B")
    end
    rename_value_name!(img, "B", "B.x")
    @test sort(readdir(Cecelia.qc_fun_dir(img, "behaviour.hmm_states"))) == ["B.x.r.json", "B.x.x.r.json"]
    @test read_qc(img, "behaviour.hmm_states", "B.x.r")["runSuffix"] == "r"
    @test read_qc(img, "behaviour.hmm_states", "B.x.x.r")["runSuffix"] == "x.r"
    rename_value_name!(init_object(basename(dirname(dirname(img._dir))), img.uid), "B.x", "B")
    @test sort(readdir(Cecelia.qc_fun_dir(img, "behaviour.hmm_states"))) == ["B.r.json", "B.x.r.json"]
end

# `B.x.json` is B's run `x` or segmentation `B.x`'s own record: the columns say which.
@testset "rename_value_name!: QC two segmentations could own goes with the one that has the run" begin
    fx = fixture_for(:cells, :real)                    # any real cell table: the run columns are made up
    if fx === nothing
        @test_skip "QC ownership by column (no real cells fixture)"
    else
        img = _sq_image("segQcCol", "B", "B.x")
        for (vn, col) in ("B" => "flow.cell.is.aggregate#x", "B.x" => "flow.cell.is.aggregate#k")
            p = Cecelia.img_label_props_path(img, vn); mkpath(dirname(p)); cp(fixture_table(fx), p)
            labs = (label_props(p) |> select_cols(["label"]) |> as_df).label
            label_props(p) |> add_obs(DataFrame("label" => labs, col => ones(length(labs)))) |> save!
        end
        agg = "spatialAnalysis.detectAggregates"
        write_qc(img, agg, "B.x", Any[]); write_qc(img, agg, "B.x.k", Any[])
        rename_value_name!(img, "B", "T")
        @test sort(readdir(Cecelia.qc_fun_dir(img, agg))) == ["B.x.k.json", "T.x.json"]
    end
end

# Whether a task's QC is keyed by segmentation is read off its spec. A new task that banks under the name
# of a segmentation picked in a population picker must be added to `_picked_segmentation_qc_funs`, and to
# this list.
@testset "which tasks' QC is keyed by a segmentation" begin
    fams = keys(Cecelia._run_qc_families())
    keyed = [f for (f, t) in Cecelia._fun_name_map()
             if !(t isa Cecelia.CompositeTask) && startswith(f, r"behaviour|cleanupImages|clust|editImages|exportImages|importImages|opticalFlow|segment|spatialAnalysis|tracking") &&
                (f in fams || Cecelia._qc_keyed_by_segmentation(f))]
    @test sort(keyed) == [
        "behaviour.hmm_states", "behaviour.hmm_transitions", "behaviour.motif_discovery",
        "clustPops.cluster", "clustRegions.cluster", "clustRegions.lensQuery", "clustTracks.cluster",
        "segment.afCells", "segment.branching", "segment.cellpose", "segment.coastal", "segment.correct",
        "segment.correct_carryover_restore", "segment.correct_carryover_snapshot", "segment.importLabels",
        "segment.measureLabels", "segment.ridges", "segment.staleness_report", "segment.update_measures",
        "spatialAnalysis.aggregatesMeshes", "spatialAnalysis.cellContacts", "spatialAnalysis.contactsMeshes",
        "spatialAnalysis.detectAggregates", "tracking.bayesian_tracking", "tracking.correct",
        "tracking.staleness_report", "tracking.track_measures", "tracking.update_tracks"]
end

# A check visits only the names still banked, so what it wrote about a record goes when the record does.
@testset "a QC record that goes takes its cohort finding, and the set's stored check once no image has it" begin
    set = add_set!(create_project!(name = "segqc-cohort-$(rand(1000:9999))"); name = "s")
    imgs = map(["segQcCo1", "segQcCo2"]) do uid
        i = add_image!(set; name = uid, uid)
        i.labels = Dict("B" => ["B.zarr"]); i.label_props = Dict("B" => "B.h5ad"); save!(i); i
    end
    seg, stats, clu = "segment.measureLabels", "spatialAnalysis.neighbourStats", "clustPops.cluster"
    for (fun, stem) in ((seg, "B"), (stats, "s1"), (clu, "B.k"))
        for i in imgs
            write_qc(i, fun, stem, Any[]); write_qc(i, "cohort.$fun", stem, Any[])
        end
        p = cohort_qc_path(set, fun, stem); mkpath(dirname(p)); write_json_atomic(p, Dict("funName" => fun))
    end
    # each delete on the first image leaves the set's check, which the second is still in
    drops = [(seg, "B", i -> rename_value_name!(i, "B", "T")),
             (clu, "B.k", i -> Cecelia.prune_stale_cluster_qc!(i, "B")),        # no table: no such run
             (stats, "s1", i -> delete_analysis_run!(i, "stats", "s1"))]
    for i in imgs
        mkpath(Cecelia.img_stats_dir(i)); write(Cecelia.img_stats_path(i, "s1"), "{}")
    end
    for (fun, stem, drop!) in reverse(drops), (n, i) in enumerate(imgs)
        drop!(i)
        @test !_sq_has(i, fun, stem) && !_sq_has(i, "cohort.$fun", stem)
        @test isfile(cohort_qc_path(set, fun, stem)) == (n == 1)
    end
    @test all(i -> _sq_has(i, "cohort.$seg", "T"), imgs)
end

@testset "drop_segmentation_qc!: the scale warning stays while branches made from the segmentation do" begin
    for (uid, branches) in ("segQcBr1" => "fibres", "segQcBr2" => "B")
        img = _sq_image(uid, "B")
        img.branch_labels = Dict(branches => ["$branches.zarr"]); save!(img)
        write_qc(img, "calibration.segment.branching", "B", Any[]); write_qc(img, "calibration.tracking.track_measures", "B", Any[])
        Cecelia.drop_segmentation_qc!(img, "B")
        @test _sq_has(img, "calibration.segment.branching", "B") == (branches == "fibres")
        @test !_sq_has(img, "calibration.tracking.track_measures", "B")
    end
end
