# ── pop_df_multi + tracked_pop_parents + cluster-share testsets ───────
# Five sections covering: pop_df_multi integration (KDIeEm) — cross-value_name pooling, track
# gates and track clusters resolved for the track tasks (KDIeEm),
# tracked_pop_parents (no _tracked row that copies a deeper one, KDIeEm), and cluster pop
# auto-share (co-clustered value_names). Extracted from suite.jl to keep it small enough
# to merge without EOF conflicts on every append. The extracted file loads inside this
# file's aggregating testset scope, so any helpers defined earlier in suite.jl are still
# in scope (lexical include).

@testset "pop_df_multi integration (KDIeEm)" begin
    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    if !have_fixture(h5)
        @test_skip "pop_df_multi integration (fixture missing)"
    else
        td = mktempdir(); mkpath(joinpath(td, "labelProps"))
        cp(h5, joinpath(td, "labelProps", "B.h5ad"))
        img = CciaImage(uid="KDIeEm", dir=td)
        img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"

        full = label_props(img; value_name="B") |> select_cols(["mean_intensity_0"]) |> as_df
        thr = sort(full.mean_intensity_0)[cld(nrow(full), 2)]
        truth = sum(full.mean_intensity_0 .>= thr)
        m = PopulationTree(pop_type="flow", value_name="B")
        add_pop!(m, "pos"; gate=RectangleGate("mean_intensity_0", "mean_intensity_1", thr, 1e12, -1e12, 1e12))
        save_pop_tree!(m, img)

        # a flow gate resolves + returns the SAME cells as an explicit pop_df("flow", …)
        direct = pop_df(img, "flow", ["/pos"]; value_name="B", pop_cols=["area"])
        multi  = pop_df_multi(img, ["/pos"]; value_name="B", pop_cols=["area"])
        @test nrow(multi) == truth == nrow(direct)
        @test unique(multi.pop) == ["/pos"]

        # an unknown-type ref (no map contains it) resolves to flow and is skipped → still just /pos
        mixed = pop_df_multi(img, ["/pos", "/nonexistent"]; value_name="B", pop_cols=["area"])
        @test nrow(mixed) == truth

        # dedup: /pos ∪ all-cells root collapses to one row per cell (root = every cell)
        pooled = pop_df_multi(img, ["/pos", "/"]; value_name="B", pop_cols=["area"])
        @test nrow(pooled) == nrow(full)
        @test length(unique(pooled.label)) == nrow(pooled)   # no duplicated cell rows

        # restrict_to guard: keep only the operated-on segmentation's cells (single-seg tasks)
        @test nrow(pop_df_multi(img, ["/pos"]; value_name="B", pop_cols=["area"], restrict_to="B")) == truth
        @test nrow(pop_df_multi(img, ["/pos"]; value_name="B", pop_cols=["area"], restrict_to="OTHER")) == 0

        # END-TO-END on real tracked data (the user's ask): the TRACKED subset of a gate resolves
        # to CELLS via the mixed picker — impossible before (cells picker hid _tracked; the consumer
        # assumed flow and got nothing). B.h5ad carries track_id.
        tid = label_props(img; value_name="B") |> v -> select_cols(v, ["track_id"]) |> as_df
        tracked = Set(tid.label[[x isa Real && isfinite(x) && x > 0 for x in tid.track_id]])
        gate = pop_df(img, "flow", ["/pos"]; value_name="B")
        expected_tracked = count(l -> l in tracked, gate.label)
        @test 0 < expected_tracked < nrow(gate)               # a genuine tracked subset of the gate
        trkd = pop_df_multi(img, ["/pos/_tracked"]; value_name="B", restrict_to="B")
        @test nrow(trkd) == expected_tracked                  # tracked cells now resolve
        @test resolve_pop_type(img, "B", "/pos/_tracked") == "live"
        @test pop_namespace(img, ["/pos/_tracked"]; value_name="B") == "live"
        rm(td; recursive=true)
    end
end

# ── The track-population tasks' read: every pop their picker `accepts` resolves ───────────────────
# hmm_states / hmm_transitions / motif_discovery (:cell) and clustTracks (:track) declare
# accepts=["track","trackclust"], which offers per-track gates beside the `_tracked` sets. They used to
# read `pop_df(…, "live", …)`, the flow map: a per-track gate came back EMPTY at :cell and THREW at
# :track ("pop_membership: not found"). `pop_df_multi` resolves it — and must hand the task the same
# frame shape it gets for `_tracked`, or the widening is not safe.
@testset "pop_df_multi resolves track gates for the track tasks (KDIeEm)" begin
    h5  = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    trk = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B__tracks.h5ad")
    if !have_fixture(h5) || !have_fixture(trk)
        @test_skip "pop_df_multi track gates (fixture missing)"
    else
        td = mktempdir(); mkpath(joinpath(td, "labelProps"))
        cp(h5,  joinpath(td, "labelProps", "B.h5ad"))
        cp(trk, joinpath(td, "labelProps", "B__tracks.h5ad"))
        img = CciaImage(uid="KDIeEm", dir=td)
        img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"
        spd = Float64.(collect(skipmissing(track_props(img; value_name="B")[!, "live.track.speed"])))
        thr = sort(spd)[cld(length(spd), 2)]
        m = PopulationTree(pop_type="track", value_name="B")
        add_pop!(m, "fast"; gate=RectangleGate("live.track.speed", "live.track.speed", thr, 1e12, -1e12, 1e12))
        save_pop_tree!(m, img)
        imgs, uids = [img], ["KDIeEm"]

        # :cell (the behaviour tasks): the HMM/motif columns arrive on the gated tracks' cells
        pc = ["track_id", "centroid_t", "live.cell.speed"]
        @test nrow(pop_df(imgs, uids, "live", ["B/fast"]; pop_cols=pc, granularity=:cell)) == 0  # the old read
        tr = pop_df_multi(imgs, uids, ["B/_tracked"]; pop_cols=pc, granularity=:cell)
        fc = pop_df_multi(imgs, uids, ["B/fast"]; pop_cols=pc, granularity=:cell)
        @test 0 < nrow(fc) < nrow(tr)
        @test Set(names(fc)) == Set(names(tr))
        @test all(t -> t isa Real && t > 0, fc.track_id)
        @test nrow(pop_df_multi(imgs, uids, ["B/_tracked", "B/fast"]; pop_cols=pc)) == nrow(tr)  # dedup

        # :track (clustTracks): one row per track, same columns as the `_tracked` read
        kw = (granularity=:track, cell_measures=["area"], pop_cols=String[])
        @test_throws ErrorException pop_df(imgs, uids, "live", ["B/fast"]; kw...)               # the old read
        tt = pop_df_multi(imgs, uids, ["B/_tracked"]; kw...)
        ft = pop_df_multi(imgs, uids, ["B/fast"]; kw...)
        @test count(>=(thr), spd) == nrow(ft) < nrow(tt)
        @test Set(names(ft)) == Set(names(tt))
        @test length(unique(ft.track_id)) == nrow(ft)
        @test nrow(pop_df_multi(imgs, uids, ["B/_tracked", "B/fast"]; kw...)) == nrow(tt)        # dedup by track
        rm(td; recursive=true)
    end
end

# ── A track CLUSTER as input to the track tasks (committed `B__trackclust.json` fixture) ───────────
# Same contract as the track-gate testset above, for the other track-grained type the pickers
# `accepts`: `trackclust` pops filter the per-track table's `clusters.movement` column (21/20/21 tracks,
# test-data/README.md). At :track (clustTracks' read) a cluster pop is exactly its tracks; at :cell
# (the behaviour tasks' read) its tracks' member cells, with the same columns `_tracked` gives — and
# hmm_states run end to end on one decodes states onto those cells only.
@testset "pop_df_multi resolves track clusters for the track tasks (KDIeEm)" begin
    src = fixture_path("testpr", "1", "KDIeEm")
    files = (joinpath("labelProps", "B.h5ad"), joinpath("labelProps", "B__tracks.h5ad"),
             joinpath("labelProps", "B__tracks.clustfeatures.json"), joinpath("gating", "B__trackclust.json"))
    if !all(f -> have_fixture(joinpath(src, f)), files)
        @test_skip "pop_df_multi track clusters (fixture missing)"
    else
        td = mktempdir()
        for f in files
            mkpath(dirname(joinpath(td, f))); cp(joinpath(src, f), joinpath(td, f))
        end
        img = CciaImage(uid="KDIeEm", dir=td)
        img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"
        imgs, uids = [img], ["KDIeEm"]

        # truth, read independently of the gating engine: Directed = clusters.movement == 1
        tt = label_props(joinpath(td, "labelProps", "B__tracks.h5ad")) |>
             v -> select_cols(v, ["clusters.movement"]) |> as_df
        directed = Set(Int(l) for (l, c) in zip(tt.label, tt[!, "clusters.movement"]) if c == 1)
        cells = label_props(img; value_name="B") |> v -> select_cols(v, ["track_id"]) |> as_df
        dcells = Set(Int(l) for (l, t) in zip(cells.label, cells.track_id)
                     if t isa Real && isfinite(t) && Int(t) in directed)
        @test 0 < length(directed) < nrow(tt)
        @test resolve_pop_type(img, "B", "/Directed") == "trackclust"

        # :track — clustTracks' exact read
        kw = (granularity=:track, cell_measures=["area"], pop_cols=String[])
        tr = pop_df_multi(imgs, uids, ["B/_tracked"]; kw...)
        ct = pop_df_multi(imgs, uids, ["B/Directed"]; kw...)
        @test Set(Int.(ct.track_id)) == directed
        @test Set(names(ct)) == Set(names(tr))
        @test nrow(pop_df_multi(imgs, uids, ["B/_tracked", "B/Directed"]; kw...)) == nrow(tr)

        # :cell — the behaviour tasks' read
        pc = ["track_id", "centroid_t", "live.cell.speed", "live.cell.angle"]
        trc = pop_df_multi(imgs, uids, ["B/_tracked"]; pop_cols=pc, granularity=:cell)
        cc  = pop_df_multi(imgs, uids, ["B/Directed"]; pop_cols=pc, granularity=:cell)
        @test Set(Int.(cc.label)) == dcells
        @test Set(names(cc)) == Set(names(trc))

        # hmm_states end to end on a track cluster: states land on Directed's cells, nowhere else
        Cecelia._run_task(Cecelia.HmmStates(), imgs,
                          Dict{String,Any}("pops" => ["B/Directed"], "numStates" => 2, "colName" => "tc");
                          on_log = _ -> nothing)
        col = "live.cell.hmm.state.tc"
        out = label_props(img; value_name="B") |> v -> select_cols(v, [col]) |> as_df
        decoded = Set(Int(l) for (l, s) in zip(out.label, out[!, col]) if s isa Real && isfinite(s))
        @test !isempty(decoded) && decoded ⊆ dcells
        # …and the run's fit record lands beside the table it decoded into
        fit = Cecelia.hmm_fit_entry(Cecelia.img_label_props_path(img, "B"), "tc")
        @test fit["numStates"] == 2 && fit["modelMeasurements"] == ["live.cell.speed", "live.cell.angle"]
        @test fit["nObs"] == count(s -> s isa Real && isfinite(s), out[!, col])
        @test isfinite(fit["logLik"]) && fit["partOf"] == [img.uid]

        # a second run on the same label set (a K sweep) keeps the first run's QC: banked per run
        Cecelia._run_task(Cecelia.HmmStates(), imgs,
                          Dict{String,Any}("pops" => ["B/Directed"], "numStates" => 3, "colName" => "tc3");
                          on_log = _ -> nothing)
        for run in ("tc", "tc3")
            doc = read_qc(img, "behaviour.hmm_states", "B.$run")
            @test doc !== nothing && doc[:runSuffix] == run && doc[:labelSet] == "B"
        end
        @test read_qc(img, "behaviour.hmm_states", "B") === nothing
        Cecelia._run_task(Cecelia.HmmTransitions(), imgs,
                          Dict{String,Any}("pops" => ["B/Directed"], "colName" => "tc3"); on_log = _ -> nothing)
        tdoc = read_qc(img, "behaviour.hmm_transitions", "B.tc3")
        @test tdoc !== nothing && tdoc[:runSuffix] == "tc3"

        # A fit record must never outlive or mismatch its state column — `_hmm_profile_fit` and
        # `_hmm_fit_summary` read it without checking the column.
        props = Cecelia.img_label_props_path(img, "B")
        # (1) a re-run under the same colName that fits nothing (no valid row) still writes the
        #     column; the previous run's record must go, not describe the new column
        allnan = DataFrame("label" => Int.(out.label), "live.cell.allnan" => fill(NaN, nrow(out)))
        label_props(props) |> add_obs(allnan) |> save!
        Cecelia._run_task(Cecelia.HmmStates(), imgs,
                          Dict{String,Any}("pops" => ["B/Directed"], "numStates" => 2, "colName" => "tc",
                                           "modelMeasurements" => ["live.cell.allnan"]);
                          on_log = _ -> nothing)
        @test col in col_names(label_props(props); data_type = :obs)
        @test Cecelia.hmm_fit_entry(props, "tc") === nothing
        @test Cecelia.hmm_fit_entry(props, "tc3") !== nothing
        # (2) a rebuilt table (what measureLabels calls on its fresh table): records whose state
        #     column is gone are dropped, a live one stays; the last key takes the file
        label_props(props) |> drop_obs(["live.cell.hmm.state.tc3"]) |> save!
        Cecelia.put_props_sidecar_entry!(Cecelia.hmm_fit_path(props), "tc", Dict("numStates" => 2))
        @test Cecelia.prune_stale_hmmfit!(props) == ["tc3"]
        @test Cecelia.hmm_fit_entry(props, "tc3") === nothing && Cecelia.hmm_fit_entry(props, "tc") !== nothing
        @test isempty(Cecelia.prune_stale_hmmfit!(props))
        label_props(props) |> drop_obs([col]) |> save!
        @test Cecelia.prune_stale_hmmfit!(props) == ["tc"]
        @test !isfile(Cecelia.hmm_fit_path(props))
        rm(td; recursive=true)
    end
end

# ── Which populations get a derived `_tracked` row (the picker's rule, on real tracked data) ──
# A `_tracked` under EVERY population that exists is what the picker used to offer: gating a
# segmentation into qc → B → subsets listed five identical "all tracks" rows plus the real subsets.
# The rule is now "only where it says something new", and this checks it against cells that really
# carry `track_id`.
@testset "tracked_pop_parents — no _tracked row that copies a deeper one (KDIeEm)" begin
    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    if !have_fixture(h5)
        @test_skip "tracked_pop_parents (fixture missing)"
    else
        td = mktempdir(); mkpath(joinpath(td, "labelProps"))
        cp(h5, joinpath(td, "labelProps", "B.h5ad"))
        img = CciaImage(uid="KDIeEm", dir=td)
        img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"

        full = label_props(img; value_name="B") |> select_cols(["mean_intensity_0"]) |> as_df
        thr  = sort(full.mean_intensity_0)[cld(nrow(full), 2)]
        tid  = label_props(img; value_name="B") |> v -> select_cols(v, ["track_id"]) |> as_df
        trk_of = Dict(Int(l) => Int(t) for (l, t) in zip(tid.label, tid.track_id)
                      if t isa Real && isfinite(t) && t > 0)
        # /all takes every cell, /pos half of them — so /all's tracks ARE the segmentation's tracks
        # and /pos's are (verified below) fewer.
        m = PopulationTree(pop_type="flow", value_name="B")
        add_pop!(m, "all"; gate=RectangleGate("mean_intensity_0", "mean_intensity_1", -1e12, 1e12, -1e12, 1e12))
        add_pop!(m, "pos"; parent="/all",
                 gate=RectangleGate("mean_intensity_0", "mean_intensity_1", thr, 1e12, -1e12, 1e12))
        save_pop_tree!(m, img)
        pos_tracks = Set(trk_of[Int(l)] for l in pop_df(img, "flow", ["/all/pos"]; value_name="B").label
                         if haskey(trk_of, Int(l)))
        @test 0 < length(pos_tracks) < length(Set(values(trk_of)))   # a genuine subset of the tracks

        parents = tracked_pop_parents(img; value_name="B")
        @test !("" in parents)          # root: /all holds the same tracks → the root row is a copy
        @test "/all" in parents         # the population tracking effectively ran on
        @test "/all/pos" in parents     # its own, smaller track set

        # an UNTRACKED segmentation offers nothing at all — no `_tracked` under the gates it has,
        # which is what a freshly gated, not-yet-tracked segmentation used to show. (`is_tracked` is
        # the first exit; a registered value_name with nothing written yet is untracked.)
        img.label_props["C"] = "C.h5ad"
        @test !is_tracked(img; value_name="C")
        @test isempty(tracked_pop_parents(img; value_name="C"))

        # The picker asks this on every load, so the answer is cached on the gating + h5ad mtimes —
        # and a SAVED GATE EDIT has to invalidate it, or the rail keeps answering for the old tree.
        # Deleting /all/pos leaves /all as the deepest pop holding the tracks, so the set changes.
        # Functional oracle over the wall-clock timing the previous shape used: a cache hit does
        # not add a key. `@elapsed` on a sub-ms function on a shared macOS runner picked up JIT/GC
        # jitter (4.7 ms > 1 ms floor) — a hard flake, since the cost this test asserts on already
        # left the wall clock. The Dict-length check is the same assertion as "cache hit".
        n_before = length(Cecelia._TRACKED_PARENTS_CACHE)
        tracked_pop_parents(img; value_name="B")
        @test length(Cecelia._TRACKED_PARENTS_CACHE) == n_before     # second ask hit, no new entry
        del_pop!(m, "/all/pos"); sleep(0.01); save_pop_tree!(m, img)
        @test tracked_pop_parents(img; value_name="B") == Set(["/all"])
        rm(td; recursive=true)
    end
end

# ── Cluster-pop auto-share across co-clustered segmentations (CLUSTER_POOLING_PLAN.md) ─────
@testset "cluster pop auto-share (co-clustered value_names)" begin
    td = mktempdir()
    lpdir = joinpath(td, "labelProps"); mkpath(lpdir)
    # B & T were clustered together (both track sidecars carry suffix "movement"); C was not.
    for vn in ("B", "T")
        open(joinpath(lpdir, "$(vn)__tracks.clustfeatures.json"), "w") do f
            JSON3.write(f, Dict("movement" => Dict("features" => ["live.track.speed"], "partOf" => ["u1"])))
        end
    end
    # named trackclust pops authored ONLY under B (filter the shared clusters.movement column)
    bm = PopulationTree(pop_type="trackclust", value_name="B")
    add_pop!(bm, "Directed"; filter_measure="clusters.movement", filter_fun="in", filter_values=[3], colour="#c061cb")
    add_pop!(bm, "Scanning"; filter_measure="clusters.movement", filter_fun="in", filter_values=[0], colour="#62a0ea")
    save_pop_tree!(bm, td)

    img = CciaImage(; dir=td)
    img.label_props = Dict("B" => "B.h5ad", "T" => "T.h5ad", "C" => "C.h5ad", "_active" => "B")

    # co-clustered segmentations for run "movement" (track granularity) = B and T (not C)
    @test Set(Cecelia.co_clustered_value_names(img, "movement"; granularity=:track)) == Set(["B", "T"])

    # B has its OWN sidecar → loaded verbatim
    mb = load_pop_tree(img; value_name="B", pop_type="trackclust")
    @test Set(keys(mb.pops)) == Set(["/Directed", "/Scanning"]) && mb.value_name == "B"

    # T has NO sidecar but IS co-clustered → BORROWS B's named pops, relabeled to T so
    # membership resolves over T's own track table
    mt = load_pop_tree(img; value_name="T", pop_type="trackclust")
    @test Set(keys(mt.pops)) == Set(["/Directed", "/Scanning"])
    @test mt.value_name == "T" && all(p.value_name == "T" for p in values(mt.pops))
    @test mt.pops["/Directed"].filter_measure == "clusters.movement"

    # C was NOT part of the run (no clustfeatures suffix) → no borrow (empty map)
    mc = load_pop_tree(img; value_name="C", pop_type="trackclust")
    @test isempty(mc.pops)

    # `has_stored_pops` (the viewer's "which pop types does this image have"): a borrower counts — the
    # isfile skip would have hidden T — a non-member does not, and a gate type with no sidecar is false
    @test has_stored_pops(img, "B", "trackclust") && has_stored_pops(img, "T", "trackclust")
    @test !has_stored_pops(img, "C", "trackclust")
    @test stored_pop_tree(img, "B", "flow") === nothing && !has_stored_pops(img, "B", "flow")
    fm = PopulationTree(pop_type="flow", value_name="C")
    add_pop!(fm, "Sel"; transient=true)
    save_pop_tree!(fm, td)
    @test stored_pop_tree(img, "C", "flow") !== nothing && !has_stored_pops(img, "C", "flow")  # transient only
    add_pop!(fm, "CD8")
    save_pop_tree!(fm, td)
    @test has_stored_pops(img, "C", "flow")

    # BARE cluster-pop ref expands across ALL co-clustered segmentations (R popDT parity)
    @test Set(Cecelia._expand_cluster_pops(img, ["/Directed"], "trackclust", "B")) ==
          Set(["B/Directed", "T/Directed"])
    # explicit value_name-prefixed ref is untouched (single-segmentation request still works)
    @test Cecelia._expand_cluster_pops(img, ["T/Scanning"], "trackclust", "B") == ["T/Scanning"]
    # unknown pop → left as-is (falls back to default_vn downstream); non-cluster type → no-op
    @test Cecelia._expand_cluster_pops(img, ["/Nope"], "trackclust", "B") == ["/Nope"]
    @test Cecelia._expand_cluster_pops(img, ["/x"], "flow", "B") == ["/x"]
    # B and T clustered SEPARATELY under the same suffix (own `at` stamps, fanout-d630dc1a): T's
    # cluster 3 is not B's /Directed, so the bare ref stays on B's run
    for (vn, at) in (("B", "2026-01-01T00:00:00"), ("T", "2026-02-01T00:00:00"))
        open(joinpath(lpdir, "$(vn)__tracks.clustfeatures.json"), "w") do f
            JSON3.write(f, Dict("movement" => Dict("features" => ["live.track.speed"], "partOf" => ["u1"], "at" => at)))
        end
    end
    @test Cecelia._expand_cluster_pops(img, ["/Directed"], "trackclust", "B") == ["B/Directed"]
    @test last.(Cecelia.cluster_run_tables([img], "movement", img, "T"; granularity=:track)) == ["T"]
    # a caller that names NO segmentation (heatmap, per-pop heatmap, UMAP, cell cards) gets ONE run:
    # the active segmentation's when it carries the suffix…
    @test Cecelia.cluster_run_anchor(img, "movement"; granularity=:track) == "B"
    @test Cecelia.cluster_run_vns(img, "movement"; granularity=:track) == ["B"]
    @test first.(Cecelia._cluster_pool_tables([img], [""], "movement", :track, "clusters", nothing)) == ["B"]
    @test Cecelia.cluster_run_vns(img, "movement", "T"; granularity=:track) == ["T"]
    # …else the first that carries it (the rail's pick): still ONE run, the same one the per-pop
    # heatmap evaluates against
    img.label_props["_active"] = "T"
    @test first.(Cecelia._cluster_pool_tables([img], [""], "movement", :track, "clusters", nothing)) == ["T"]
    img.label_props["_active"] = "C"
    a = Cecelia.cluster_run_anchor(img, "movement"; granularity=:track)
    @test a == first(Cecelia.co_clustered_value_names(img, "movement"; granularity=:track))
    @test first.(Cecelia._cluster_pool_tables([img], [""], "movement", :track, "clusters", nothing)) == [a]
    @test Cecelia._cluster_pop_vn(img, "trackclust", nothing, "movement", :track) == a
    img.label_props["_active"] = "B"
    # …and one stamp again = one joint run
    for vn in ("B", "T")
        open(joinpath(lpdir, "$(vn)__tracks.clustfeatures.json"), "w") do f
            JSON3.write(f, Dict("movement" => Dict("features" => ["live.track.speed"], "partOf" => ["u1"], "at" => "2026-03-01T00:00:00")))
        end
    end
    @test Set(Cecelia._expand_cluster_pops(img, ["/Directed"], "trackclust", "B")) == Set(["B/Directed", "T/Directed"])
    @test Set(Cecelia.cluster_run_vns(img, "movement"; granularity=:track)) == Set(["B", "T"])
    # a pre-sidecar run (no record on the anchor): its segmentation on every image, not just the anchor's
    other = CciaImage(; uid="u2", dir=mktempdir()); other.label_props = Dict("C" => "C.h5ad", "_active" => "C")
    img.uid = "u1"
    @test Cecelia.cluster_run_tables([img, other], "movement", img, "C"; granularity=:track) == [(1, "C"), (2, "C")]

    # per-cluster heatmap detection: a matrix over a clusters.{suffix} column pools co-clustered vns
    @test Cecelia._cluster_matrix_suffix("matrix", "clusters.movement") == "movement"
    @test Cecelia._cluster_matrix_suffix("matrix", "pop") === nothing      # per-population mode
    @test Cecelia._cluster_matrix_suffix("boxplot", "clusters.movement") === nothing
end

# A set view (the UMAP's per-image cluster-map fetch) must read the run the heatmap pools — the one
# anchored on the FIRST image — on every image, not each image's own active segmentation's run.
@testset "cluster_run_vns anchored on another image (set UMAP = heatmap run)" begin
    imgs = map(("u1", "u2")) do uid
        td = mktempdir(); lpdir = joinpath(td, "labelProps"); mkpath(lpdir)
        # B clustered jointly over u1+u2 (run 1), then T clustered jointly over u1+u2 (run 2), same suffix
        for (vn, at) in (("B", "2026-01-01T00:00:00"), ("T", "2026-02-01T00:00:00"))
            open(joinpath(lpdir, "$(vn).clustfeatures.json"), "w") do f
                JSON3.write(f, Dict("s" => Dict("features" => ["x"], "partOf" => ["u1", "u2"], "at" => at)))
            end
        end
        im = CciaImage(; uid=uid, dir=td)
        im.label_props = Dict("B" => "B.h5ad", "T" => "T.h5ad", "_active" => uid == "u1" ? "B" : "T")
        im
    end
    u1, u2 = imgs
    # the heatmap anchors on first(imgs) = u1 → B → run 1 on both images
    @test Cecelia._cluster_pool_tables(collect(imgs), ["u1", "u2"], "s", :cell, "clusters", nothing) ==
          [("B", [u1, u2], ["u1", "u2"])]
    # each image anchored on itself diverges: u2's own active T is run 2
    @test Cecelia.cluster_run_vns(u2, "s") == ["T"]
    # anchored on the set's first image, u2 reads run 1 — the heatmap's run
    @test Cecelia.cluster_run_vns(u2, "s"; anchor_img=u1) == ["B"]
    @test Cecelia.cluster_run_vns(u1, "s"; anchor_img=u1) == ["B"]
    # an explicit segmentation still picks its run, resolved on the anchor image
    @test Cecelia.cluster_run_vns(u2, "s", "T"; anchor_img=u1) == ["T"]
end

# A compound filter (Population Manager's filter form, AND-ed conditions) can sit on a cluster map with
# its `clusters.*` condition after the first: the runs it depends on are every condition's.
@testset "cluster pop runs read every filter condition (borrow guard, expansion)" begin
    function _share_img(sidecars::Dict{String,Vector{String}}, prefix_file)
        td = mktempdir()
        lpdir = joinpath(td, "labelProps"); mkpath(lpdir)
        for (vn, sfxs) in sidecars
            open(joinpath(lpdir, "$(vn)$(prefix_file).clustfeatures.json"), "w") do f
                JSON3.write(f, Dict(s => Dict("features" => ["live.track.speed"], "partOf" => ["u1"]) for s in sfxs))
            end
        end
        img = CciaImage(; dir = td)
        img.label_props = Dict{String,Any}(vn => "$vn.h5ad" for vn in keys(sidecars))
        img.label_props["_active"] = "B"
        td, img
    end
    cond(m, f, v) = Dict("measure" => m, "fun" => f, "values" => v)

    p = PopulationTree(pop_type = "trackclust", value_name = "B")
    add_pop!(p, "FastScan"; filter_conditions = [cond("live.track.speed", "gt", 2), cond("clusters.movement", "in", [0])])
    add_pop!(p, "Both"; filter_conditions = [cond("clusters.movement", "in", [1]), cond("clusters.other", "in", [2])])
    add_pop!(p, "Gated"; filter_measure = "live.track.speed", filter_fun = "gt", filter_values = 1)
    @test cluster_pop_suffixes(p.pops["/FastScan"]) == ["movement"]
    @test cluster_pop_suffixes(p.pops["/Both"]) == ["movement", "other"]
    @test isempty(cluster_pop_suffixes(p.pops["/Gated"]))
    @test cluster_pop_suffix(p.pops["/FastScan"]) === nothing    # the id-claiming run: condition 1 only

    # B & T clustered together in "movement"; only B was in "other"
    td, img = _share_img(Dict("B" => ["movement", "other"], "T" => ["movement"]), "__tracks")
    # B's map holds ONLY a compound pop on "movement": T borrows it, and a bare ref pools both
    bm = PopulationTree(pop_type = "trackclust", value_name = "B")
    add_pop!(bm, "FastScan"; filter_conditions = [cond("live.track.speed", "gt", 2), cond("clusters.movement", "in", [0])])
    save_pop_tree!(bm, td)
    @test Set(keys(load_pop_tree(img; value_name = "T", pop_type = "trackclust").pops)) == Set(["/FastScan"])
    @test Set(Cecelia._expand_cluster_pops(img, ["/FastScan"], "trackclust", "B")) == Set(["B/FastScan", "T/FastScan"])
    # a pop whose SECOND condition reads "other" (T was not in it) is not lent to T — nor its child,
    # nor a boolean combining it — and expands to B alone; the rest of B's map is still lent, so a bare
    # "/FastScan" still pools T's tracks
    add_pop!(bm, "Both"; filter_conditions = [cond("live.track.speed", "gt", 2), cond("clusters.other", "in", [2])])
    add_pop!(bm, "Kid"; parent = "/Both", filter_measure = "live.track.speed", filter_fun = "gt", filter_values = 5)
    add_pop!(bm, "Either"; boolean_op = "or", boolean_pops = ["/FastScan", "/Both"])
    save_pop_tree!(bm, td)
    @test Set(keys(load_pop_tree(img; value_name = "T", pop_type = "trackclust").pops)) == Set(["/FastScan"])
    @test Set(keys(load_pop_tree(img; value_name = "B", pop_type = "trackclust").pops)) ==
          Set(["/FastScan", "/Both", "/Both/Kid", "/Either"])                  # B's own map is untouched
    @test Cecelia._expand_cluster_pops(img, ["/Both"], "trackclust", "B") == ["B/Both"]
    @test Set(Cecelia._expand_cluster_pops(img, ["/FastScan"], "trackclust", "B")) == Set(["B/FastScan", "T/FastScan"])
    rm(td; recursive = true)

    # T clustered SEPARATELY under the same name: its "k" is another run (other cluster ids), so B's
    # names for B's run are not lent to it; clustered together (one `at`), they are
    for (at_t, lent) in (("2026-11-02T10:00:00", false), ("2026-11-01T10:00:00", true))
        td = mktempdir(); lpdir = joinpath(td, "labelProps"); mkpath(lpdir)
        for (vn, at) in (("B", "2026-11-01T10:00:00"), ("T", at_t))
            open(joinpath(lpdir, "$(vn).clustfeatures.json"), "w") do f
                JSON3.write(f, Dict("k" => Dict("features" => ["CD4"], "partOf" => ["u1"], "at" => at)))
            end
        end
        img = CciaImage(; dir = td)
        img.label_props = Dict{String,Any}("B" => "B.h5ad", "T" => "T.h5ad", "_active" => "B")
        cm = PopulationTree(pop_type = "clust", value_name = "B")
        add_pop!(cm, "Naive"; filter_measure = "clusters.k", filter_fun = "in", filter_values = [0])
        save_pop_tree!(cm, td)
        @test haskey(load_pop_tree(img; value_name = "T", pop_type = "clust").pops, "/Naive") == lent
        rm(td; recursive = true)
    end

    # the run a bare pop expands by comes from the segmentation whose OWN sidecar makes it a cluster
    # pop, whichever segmentation is visited first: here B's "/X" is a speed gate, T's reads the run
    td, img = _share_img(Dict("B" => ["movement"], "T" => ["movement"]), "__tracks")
    for (vn, kw) in (("B", (; filter_measure = "live.track.speed", filter_fun = "gt", filter_values = 1)),
                     ("T", (; filter_conditions = [cond("live.track.speed", "gt", 1), cond("clusters.movement", "in", [0])])))
        xm = PopulationTree(pop_type = "trackclust", value_name = vn)
        add_pop!(xm, "X"; kw...)
        save_pop_tree!(xm, td)
    end
    @test Set(Cecelia._expand_cluster_pops(img, ["/X"], "trackclust", "B")) == Set(["B/X", "T/X"])
    rm(td; recursive = true)

    # the region composition's rows on a segmentation that borrows its `clust` pops
    td, img = _share_img(Dict("B" => ["k"], "T" => ["k"], "C" => String[]), "")
    cm = PopulationTree(pop_type = "clust", value_name = "B")
    add_pop!(cm, "Naive"; filter_measure = "clusters.k", filter_fun = "in", filter_values = [0])
    save_pop_tree!(cm, td)
    rows(vn) = (t = stored_pop_tree(img, vn, "clust"; backfill_save = false); t === nothing ? String[] : pop_paths(t))
    @test rows("T") == ["/Naive"]
    @test isempty(rows("C"))
    rm(td; recursive = true)
end

# `stored_pop_tree` saves a legacy sidecar's freshly-picked uids by default (`load_pop_tree`'s one-shot
# backfill, so they stay stable across loads); `backfill_save = false` keeps a reader read-only.
@testset "stored_pop_tree: uid backfill on by default, off on request" begin
    td = mktempdir()
    m = PopulationTree(pop_type = "flow", value_name = "B")
    add_pop!(m, "CD8")
    save_pop_tree!(m, td)
    path = gating_path(td, "B"; pop_type = "flow")
    strip_uids(x) = x isa AbstractDict ? Dict{String,Any}(String(k) => strip_uids(v) for (k, v) in x if String(k) != "uid") :
                    x isa AbstractVector ? Any[strip_uids(v) for v in x] : x
    legacy = JSON3.write(strip_uids(JSON3.read(read(path, String), Dict{String,Any})))
    img = CciaImage(; dir = td)
    img.label_props = Dict{String,Any}("B" => "B.h5ad", "_active" => "B")
    write(path, legacy)
    stored_pop_tree(img, "B", "flow"; backfill_save = false)
    @test read(path, String) == legacy
    stored_pop_tree(img, "B", "flow")
    @test read(path, String) != legacy && occursin("\"uid\"", read(path, String))
    rm(td; recursive = true)
end
