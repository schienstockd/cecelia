# ── Per-run delete (app/src/analysis_runs.jl, IMAGE_DELETE_PLAN Decision 14) ─────────────────

# The coverage ratchet: every registered task fun is either a run kind (it can be deleted from the
# Runs tab) or a reasoned NOT_RUN_TASKS entry. A new task that writes a new kind of output fails here
# until somebody decides how its run is deleted — the same KEEP-list discipline as ANALYSIS_KEEP.
@testset "run-kind coverage ratchet" begin
    registered = Set(keys(Cecelia._fun_name_map()))
    kinds      = Set(vcat([k.funs for k in RUN_KINDS]...))
    excused    = Set(keys(NOT_RUN_TASKS))
    @test isempty(setdiff(registered, union(kinds, excused)))   # an unclassified task
    @test isempty(intersect(kinds, excused))                    # classified twice
    @test isempty(setdiff(union(kinds, excused), registered))   # a stale entry for a removed task
    @test allunique([k.kind for k in RUN_KINDS])
end

@testset "drop_obsm removes an embedding, leaves the rest" begin
    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    if !have_fixture(h5)
        @test_skip "drop_obsm (fixture missing)"
    else
        tmp = joinpath(mktempdir(), "B.h5ad"); cp(h5, tmp)
        keys0 = obsm_keys(label_props(tmp))
        @test "spatial" in keys0
        label_props(tmp) |> drop_obsm(["spatial", "never.existed"]) |> save!
        @test !("spatial" in obsm_keys(label_props(tmp)))
        @test length(obsm_keys(label_props(tmp))) == length(keys0) - 1
        @test nrow(label_props(tmp) |> select_cols(["label"]) |> as_df) > 0   # obs still readable
    end
end

# What a clustering run owns: a track run also owns its behaviour axes (path + diffusion embedding);
# a cell/region run never does, and the shared cell-table UMAP stays while the other family uses it.
@testset "clustering run owns its keys" begin
    cols = ["clusters.mv", "path.mv", "regions.mv", "spatial.comp.B.mv", "path.other"]
    @test Cecelia._clust_run_keys("clusters", :track, "mv", cols, false) ==
          (["clusters.mv", "path.mv"], ["X_umap.mv", "X_diffmap.mv"])
    @test Cecelia._clust_run_keys("clusters", :cell, "mv", cols, true) == (["clusters.mv"], String[])
    @test Cecelia._clust_run_keys("regions", :cell, "mv", cols, false) ==
          (["regions.mv", "spatial.comp.B.mv"], ["X_umap.mv"])
    # with a record, a region run drops exactly its recorded columns: not a dotted sibling run's
    cols2 = ["regions.mv", "regions.t2.mv", "spatial.comp.B.mv", "spatial.comp.B.t2.mv"]
    @test Cecelia._clust_run_keys("regions", :cell, "mv", cols2, false; owned = ["spatial.comp.B.mv"]) ==
          (["regions.mv", "spatial.comp.B.mv"], ["X_umap.mv"])
    # a track run from before behaviour axes: no path column to drop, absent embedding is harmless
    @test Cecelia._clust_run_keys("clusters", :track, "old", ["clusters.old"], false) ==
          (["clusters.old"], ["X_umap.old", "X_diffmap.old"])
end

# List → delete round trip over every obs/file-backed kind on one image. Each delete must take its
# own columns/files and nothing a sibling run owns (the shared `X_umap.{suffix}` is the trap: cell
# clusters and regions both write it).
@testset "analysis runs list and delete" begin
    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    if !have_fixture(h5)
        @test_skip "analysis runs (fixture missing)"
    else
        proj = create_project!(name = "runs-test-$(rand(1000:9999))")
        s    = add_set!(proj; name = "s")
        img  = add_image!(s; name = "a")
        img.label_props = Dict("B" => "B.h5ad"); save!(img)
        props = Cecelia.img_label_props_path(img, "B")
        mkpath(dirname(props)); cp(h5, props)

        labs = (label_props(props) |> select_cols(["label"]) |> as_df).label
        n = length(labs)
        cols = ["clusters.alpha", "clusters.beta", "regions.alpha", "spatial.comp.B_qc.alpha",
                "live.cell.hmm.state.movement", "live.cell.hmm.transitions.movement",
                "live.cell.hmm.state.other",   # a second HMM run on B, so the legacy QC outlives the first delete
                "flow.cell.contact#flow.T", "flow.cell.min_distance#flow.T", "flow.cell.contact_id#flow.T",
                "flow.cell.approach#flow.T",   # derived by trackMeasures — must go with its run
                "flow.cell.is.aggregate", "flow.cell.aggregate.id",
                # two NAMED aggregate runs beside the unnamed legacy one — each deletes alone
                "flow.cell.is.aggregate#single", "flow.cell.aggregate.id#single", "flow.cell.is.isolated#single",
                "flow.cell.aggregate.frames#single", "flow.cell.is.aggregate#clumps", "track_id"]
        df = DataFrame("label" => labs)
        for c in cols; df[!, c] = c == "track_id" ? [i <= 3 ? 1.0 : NaN for i in 1:n] : ones(n); end
        label_props(props) |> add_obs(df) |> save!
        # the per-track approach index derived from that contacts run lives in the TRACK table's obs
        trk = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B__tracks.h5ad")
        tprops = Cecelia.img_track_props_path(img, "B")
        cp(trk, tprops)
        tids = (label_props(tprops) |> select_cols(["label"]) |> as_df).label
        label_props(tprops) |> add_obs(DataFrame("label" => tids,
                                                 "flow.track.approachIndex#flow.T" => zeros(length(tids)))) |> save!
        write_json_atomic(replace(props, r"\.h5ad$" => ".clustfeatures.json"),
                          Dict("clusters.alpha" => Dict("features" => ["a"]),
                               "regions.alpha"  => Dict("features" => ["b"])))
        # HMM fit records: the deleted run's key goes, a sibling run's stays
        Cecelia.put_props_sidecar_entry!(Cecelia.hmm_fit_path(props), "movement", Dict("numStates" => 3))
        Cecelia.put_props_sidecar_entry!(Cecelia.hmm_fit_path(props), "other", Dict("numStates" => 4))
        qcf = Cecelia.qc_path(img, "clustPops.cluster", "B.alpha"); mkpath(dirname(qcf)); write(qcf, "{}")
        lcqc = Cecelia.qc_path(img, "clustPops.cluster", "B"); write(lcqc, "{}")   # banked before per-run keys
        hqc = Cecelia.qc_path(img, "behaviour.hmm_states", "B.movement"); mkpath(dirname(hqc)); write(hqc, "{}")
        tqc = Cecelia.qc_path(img, "behaviour.hmm_transitions", "B.movement"); mkpath(dirname(tqc)); write(tqc, "{}")
        # HMM QC banked before it was keyed per run: under the bare value name
        lhqc = Cecelia.qc_path(img, "behaviour.hmm_states", "B"); write(lhqc, "{}")
        ltqc = Cecelia.qc_path(img, "behaviour.hmm_transitions", "B"); write(ltqc, "{}")
        mkpath(Cecelia.img_spatial_graph_dir(img)); write(Cecelia.img_spatial_graph_path(img, "g1"), "x")
        mkpath(Cecelia.img_stats_dir(img));         write(Cecelia.img_stats_path(img, "s1"), "{}")

        img = init_object(proj.uid, img.uid)
        runs = list_analysis_runs(img)
        has(kind, key, vn = "") = any(r -> r.kind == kind && r.key == key && r.value_name == vn, runs)
        @test has("clusters", "alpha") && has("regions", "alpha") && has("hmm", "movement")
        @test has("contacts", "flow#flow.T", "B") && has("aggregates", "flow", "B")
        @test has("aggregates", "flow#single", "B") && has("aggregates", "flow#clumps", "B")
        @test has("graphs", "g1") && has("stats", "s1")
        @test has("tracks", "", "B")                         # legacy, unattributed tracks
        @test all(r -> r.value_names == ["B"], filter(r -> r.kind == "clusters", runs))

        obs() = col_names(label_props(props); data_type = :obs)

        # cell clusters: the column, its sidecar key and its QC go; the embedding STAYS (regions owns it too)
        @test delete_analysis_run!(img, "clusters", "alpha")
        @test !("clusters.alpha" in obs()) && "regions.alpha" in obs()
        sc = JSON3.read(read(replace(props, r"\.h5ad$" => ".clustfeatures.json"), String))
        @test !haskey(sc, Symbol("clusters.alpha")) && haskey(sc, Symbol("regions.alpha"))
        @test !isfile(qcf)
        @test isfile(lcqc)                                  # legacy QC may describe the surviving run
        @test delete_analysis_run!(init_object(proj.uid, img.uid), "clusters", "beta")
        @test !isfile(lcqc)                                 # the last cell-cluster run on B takes it

        # regions: its composition columns go with it, and the last sidecar key takes the file
        @test delete_analysis_run!(init_object(proj.uid, img.uid), "regions", "alpha")
        @test !any(c -> startswith(c, "spatial.comp.") || c == "regions.alpha", obs())
        @test !isfile(replace(props, r"\.h5ad$" => ".clustfeatures.json"))

        @test delete_analysis_run!(img, "hmm", "movement")
        @test !any(c -> startswith(c, "live.cell.hmm.") && !endswith(c, ".other"), obs())
        @test !isfile(hqc) && !isfile(tqc)                  # the run's QC goes with its columns
        @test isfile(lhqc) && isfile(ltqc)                  # legacy QC may describe the surviving run
        @test Cecelia.hmm_fit_entry(props, "movement") === nothing
        @test Cecelia.hmm_fit_entry(props, "other")["numStates"] == 4
        @test delete_analysis_run!(img, "hmm", "other")
        @test !any(c -> startswith(c, "live.cell.hmm."), obs())
        @test !isfile(lhqc) && !isfile(ltqc)                # the last HMM run on B takes the legacy QC
        # both contact tasks bank QC under the bare value name; the last contact run on B takes it
        ccqc = Cecelia.qc_path(img, "spatialAnalysis.cellContacts", "B"); mkpath(dirname(ccqc)); write(ccqc, "{}")
        cmqc = Cecelia.qc_path(img, "spatialAnalysis.contactsMeshes", "B"); mkpath(dirname(cmqc)); write(cmqc, "{}")
        @test delete_analysis_run!(img, "contacts", "flow#flow.T", "B")
        @test !any(c -> occursin("#flow.T", c), obs())
        @test !isfile(ccqc) && !isfile(cmqc)
        @test !("flow.track.approachIndex#flow.T" in col_names(label_props(tprops); data_type = :obs))
        aqc = Cecelia.qc_path(img, "spatialAnalysis.detectAggregates", "B.single"); mkpath(dirname(aqc)); write(aqc, "{}")
        cqc = Cecelia.qc_path(img, "spatialAnalysis.detectAggregates", "B.clumps"); write(cqc, "{}")
        # aggregate QC banked before runs had names: under the bare value name, the unnamed run's
        laqc = Cecelia.qc_path(img, "spatialAnalysis.detectAggregates", "B"); write(laqc, "{}")
        lmqc = Cecelia.qc_path(img, "spatialAnalysis.aggregatesMeshes", "B"); mkpath(dirname(lmqc)); write(lmqc, "{}")
        @test delete_analysis_run!(img, "aggregates", "flow#single", "B")
        @test !any(c -> endswith(c, "#single"), obs()) && !isfile(aqc)
        @test "flow.cell.is.aggregate#clumps" in obs() && "flow.cell.is.aggregate" in obs()
        @test delete_analysis_run!(img, "aggregates", "flow", "B")
        @test !("flow.cell.is.aggregate" in obs()) && "flow.cell.is.aggregate#clumps" in obs()
        @test !isfile(laqc) && !isfile(lmqc)                # the last unnamed run takes the bare-vn QC
        @test isfile(cqc)                                   # a named run's QC stays with its run
        @test delete_analysis_run!(img, "aggregates", "flow#clumps", "B")
        @test !any(c -> occursin("aggregate", c), obs())
        @test delete_analysis_run!(img, "graphs", "g1") && !isfile(Cecelia.img_spatial_graph_path(img, "g1"))
        @test delete_analysis_run!(img, "stats", "s1")  && !isfile(Cecelia.img_stats_path(img, "s1"))

        # untouched: the base table and the tracks nobody deleted
        @test "track_id" in obs()
        # absent run → false (a multi-image selection skips images without it), unknown kind → error
        @test !delete_analysis_run!(img, "hmm", "movement")
        @test_throws ArgumentError delete_analysis_run!(img, "nope", "x")

        rm(proj.root; recursive = true)
    end
end

# Every path that drops HMM columns for good (track-set delete, re-track write-back, track correction,
# HMM run delete) takes those runs' QC with them: each per-run `{vn}.{colName}` record whose columns are
# gone, and the legacy bare-`vn` record once no HMM column is left.
@testset "HMM QC goes with the HMM columns a re-track drops" begin
    fx = fixture_for(:cells, :real)                    # any real cell table: the HMM columns are made up
    if fx === nothing
        @test_skip "HMM QC prune (no real cells fixture)"
    else
        h5 = fixture_table(fx)
        proj = create_project!(name = "hmmqc-test-$(rand(1000:9999))")
        img  = add_image!(add_set!(proj; name = "s"); name = "a")
        img.label_props = Dict("B" => "B.h5ad", "B.x" => "B.x.h5ad"); save!(img)
        props = Cecelia.img_label_props_path(img, "B")
        mkpath(dirname(props)); cp(h5, props)
        labs = (label_props(props) |> select_cols(["label"]) |> as_df).label
        label_props(props) |> add_obs(DataFrame("label" => labs, "live.cell.hmm.state.keep" => ones(length(labs)),
                                                "live.cell.speed" => ones(length(labs)))) |> save!
        q(fun, k) = (f = Cecelia.qc_path(img, fun, k); mkpath(dirname(f)); write(f, "{}"); f)
        keep  = q("behaviour.hmm_states", "B.keep")          # its column is still there
        gone  = q("behaviour.hmm_states", "B.gone")          # its columns went with the old tracks
        goneT = q("behaviour.hmm_transitions", "B.gone")
        bare  = q("behaviour.hmm_states", "B")               # legacy, may describe `keep`
        other = q("behaviour.hmm_states", "B.x")             # another segmentation's legacy record
        xrun  = q("behaviour.hmm_states", "B.x.r1")          # B.x's live run — not a run `x.r1` of B
        img = init_object(proj.uid, img.uid)
        Cecelia._after_write_back!(img, "B", props)
        @test isfile(keep) && isfile(bare) && isfile(other)
        @test !isfile(gone) && !isfile(goneT)
        # the write-back drops every live.cell.* — the last HMM run goes, and with it the legacy record
        label_props(props) |> drop_obs(["live.cell.hmm.state.keep", "live.cell.speed"]) |> save!
        Cecelia._after_write_back!(img, "B", props)
        @test !isfile(keep) && !isfile(bare)
        @test isfile(other) && isfile(xrun)                  # B.x's own, not runs of B
        # the other way round: B's live runs `x` / `x.r1` file as `B.x.json` / `B.x.r1.json` — pruning
        # B.x (no HMM columns, no table) must not take them for B.x's legacy record or its run `r1`
        label_props(props) |> add_obs(DataFrame("label" => labs, "live.cell.hmm.state.x" => ones(length(labs)),
                                                "live.cell.hmm.state.x.r1" => ones(length(labs)))) |> save!
        Cecelia.prune_stale_hmm_qc!(img, "B.x")
        @test isfile(other) && isfile(xrun)
        rm(proj.root; recursive = true)
    end
end

# Value names may hold dots, so a QC file's name can't say whose it is: `B.x.json` is segmentation B's
# run `x`, or segmentation `B.x`'s legacy bare record. A delete on one must not take the other's live QC.
@testset "a run delete leaves QC another segmentation's live run files under the same name" begin
    fx = fixture_for(:cells, :real)
    if fx === nothing
        @test_skip "QC name clash (no real cells fixture)"
    else
        proj = create_project!(name = "qcclash-test-$(rand(1000:9999))")
        img  = add_image!(add_set!(proj; name = "s"); name = "a")
        img.label_props = Dict("B" => "B.h5ad", "B.x" => "B.x.h5ad"); save!(img)
        seed!(vn, cols) = begin
            p = Cecelia.img_label_props_path(img, vn); mkpath(dirname(p)); cp(fixture_table(fx), p; force = true)
            labs = (label_props(p) |> select_cols(["label"]) |> as_df).label
            df = DataFrame("label" => labs)
            for c in cols; df[!, c] = ones(length(labs)); end
            label_props(p) |> add_obs(df) |> save!
        end
        # B: a named aggregate run `x`, a cell cluster run `x`, an HMM run `x.r1`
        seed!("B", ["flow.cell.is.aggregate#x", "clusters.x", "live.cell.hmm.state.x.r1"])
        # B.x: an unnamed (legacy) aggregate run, a cell cluster run `k`, an HMM run `r1`
        seed!("B.x", ["flow.cell.is.aggregate", "clusters.k", "live.cell.hmm.state.r1"])
        q(fun, k) = (f = Cecelia.qc_path(img, fun, k); mkpath(dirname(f)); write(f, "{}"); f)
        agg  = [q(fun, "B.x") for fun in Cecelia._AGGREGATE_QC_FUNS]   # B's run x (or B.x's bare record)
        clu  = q("clustPops.cluster", "B.x")                           # B's run x (or B.x's bare record)
        hmm  = q("behaviour.hmm_states", "B.x.r1")                     # B's run x.r1 (or B.x's run r1)
        img = init_object(proj.uid, img.uid)
        @test delete_analysis_run!(img, "aggregates", "flow", "B.x")
        @test all(isfile, agg)                     # B's run x is live: its nAggregates stay
        @test delete_analysis_run!(init_object(proj.uid, img.uid), "clusters", "k")
        @test isfile(clu)                          # B's cluster run x is live
        @test delete_analysis_run!(init_object(proj.uid, img.uid), "hmm", "r1")
        @test isfile(hmm)                          # B's HMM run x.r1 is live
        # B's own runs go: now nothing owns the names, and the QC goes with them
        @test delete_analysis_run!(init_object(proj.uid, img.uid), "aggregates", "flow#x", "B")
        @test !any(isfile, agg)
        @test delete_analysis_run!(init_object(proj.uid, img.uid), "clusters", "x")
        @test !isfile(clu)
        @test delete_analysis_run!(init_object(proj.uid, img.uid), "hmm", "x.r1")
        @test !isfile(hmm)
        rm(proj.root; recursive = true)
    end
end

# The legacy bare-`vn` record of a track cluster run lives as long as a track cluster column does;
# a re-track removes the per-track table, so it and the per-run QC go (`_after_write_back!`).
@testset "a re-track write-back takes the track clusterings' QC with the track table" begin
    fx = fixture_for(:cells, :real, Symbol("track-table"))
    if fx === nothing
        @test_skip "track cluster QC prune (no track table fixture)"
    else
        proj = create_project!(name = "tcqc-test-$(rand(1000:9999))")
        img  = add_image!(add_set!(proj; name = "s"); name = "a")
        img.label_props = Dict("B" => "B.h5ad"); save!(img)
        props = Cecelia.img_label_props_path(img, "B"); mkpath(dirname(props)); cp(fixture_table(fx), props)
        tp = Cecelia.img_track_props_path(img, "B")
        cp(replace(fixture_table(fx), r"\.h5ad$" => "__tracks.h5ad"), tp)
        @test "clusters.movement" in col_names(label_props(tp); data_type = :obs)
        q(k) = (f = Cecelia.qc_path(img, "clustTracks.cluster", k); mkpath(dirname(f)); write(f, "{}"); f)
        run, bare, gone = q("B.movement"), q("B"), q("B.gone")
        img = init_object(proj.uid, img.uid)
        Cecelia.prune_stale_cluster_qc!(img, "B"; table = :track)   # the table still carries `movement`
        @test isfile(run) && isfile(bare) && !isfile(gone)
        Cecelia._after_write_back!(img, "B", props)
        @test !isfile(tp) && !isfile(run) && !isfile(bare)
        rm(proj.root; recursive = true)
    end
end
