# ── Re-measure vs the correction composite: per-run sidecar records ───────────────────────────────
#
# A re-measure builds a fresh table, so the HMM fit records (`{props}.hmmfit.json`) and clustfeatures
# entries of runs whose columns it dropped must go — a record never outlives its column
# (docs/DATAMODEL.md). Inside `segment.correct_measures` the restore brings those columns back, and
# their records must come back with them. A carry-over snapshot left on disk by an aborted run must
# not stop a plain re-measure from pruning, nor be restored by a later run. Uses `_label_import_project` (label_import.jl).

function _seed_runs!(props::AbstractString)
    n = n_obs(label_props(props))
    df = label_props(props) |> v -> select_cols(v, ["label"]) |> as_df
    label_props(props) |> add_obs(DataFrame("label" => Int.(df.label),
                                            "live.cell.hmm.state.tc" => fill(1.0, n),
                                            "clusters.k1" => fill(2.0, n))) |> save!
    Cecelia.put_props_sidecar_entry!(Cecelia.hmm_fit_path(props), "tc",
                                     Dict("modelMeasurements" => ["live.cell.speed"], "numStates" => 2))
    Cecelia.put_props_sidecar_entry!(Cecelia._clustfeatures_path(props), "clusters.k1",
                                     Dict("features" => ["area"], "partOf" => String[], "labels" => Dict()))
end

@testset "carry-over sidecar helpers: save, restore, clear" begin
    mktempdir() do d
        mkpath(joinpath(d, "labelProps")); mkpath(Cecelia.task_run_dir(d))
        props = joinpath(d, "labelProps", "seg.h5ad")        # no table: the prune step is a no-op
        copy_of(k) = Cecelia._carryover_sidecar_path(d, k)
        # clear with nothing to clear — a first snapshot on a fresh image — must not throw
        @test Cecelia._carryover_clear_sidecars!(d) === nothing
        # save: a non-empty sidecar is copied verbatim; an absent one leaves no copy
        Cecelia.put_props_sidecar_entry!(Cecelia.hmm_fit_path(props), "tc", Dict("numStates" => 2))
        Cecelia._carryover_save_sidecars!(d, props)
        @test Cecelia.read_props_sidecar(copy_of("hmmfit")) == Dict{String,Any}("tc" => Dict{String,Any}("numStates" => 2))
        @test !isfile(copy_of("clustfeatures"))
        # restore: saved records come back beside the keys measureLabels kept
        rm(Cecelia.hmm_fit_path(props))
        Cecelia.put_props_sidecar_entry!(Cecelia.hmm_fit_path(props), "kept", Dict("numStates" => 4))
        Cecelia._carryover_restore_sidecars!(d, props)
        @test sort(collect(keys(Cecelia.read_props_sidecar(Cecelia.hmm_fit_path(props))))) == ["kept", "tc"]
        @test !isfile(Cecelia._clustfeatures_path(props))   # nothing saved → nothing written
        Cecelia._carryover_clear_sidecars!(d)
        @test !isfile(copy_of("hmmfit"))
        # the run-id check: only a non-empty id equal to the stamp the snapshot wrote counts
        from_run(id) = Cecelia._carryover_from_this_run(d, id === nothing ? Dict{String,Any}() :
                                                         Dict{String,Any}(Cecelia.COMPOSITE_RUN_ID_KEY => id))
        @test !from_run("a")                                   # no stamp on disk
        Cecelia._carryover_save_sidecars!(d, props, "a")
        @test from_run("a")
        @test !from_run("b") && !from_run(nothing) && !from_run("")
        Cecelia._carryover_save_sidecars!(d, props, "")        # a stamp with no id matches nothing
        @test !from_run("") && !from_run(nothing)
        Cecelia._carryover_clear_sidecars!(d)
        @test !from_run("a")                                   # clear removes the stamp
    end
end

@testset "re-measure prunes run records; the correction composite keeps them" begin
    mktempdir() do dir
        img, paths = _label_import_project(dir)
        logs = String[]
        res = Cecelia._run_task(Cecelia._task_from_fun_name("segment.importLabelsMeasure"), img,
            Dict{String,Any}("labelsPath" => paths.basePath, "outputValueName" => "imp");
            on_log = l -> push!(logs, l))
        @test res !== nothing || error(join(logs, "\n"))
        props = joinpath(img._dir, "labelProps", "imp.h5ad")
        measure = Dict{String,Any}("outputValueName" => "imp")

        q(fun, k) = (f = Cecelia.qc_path(img, fun, k); mkpath(dirname(f)); write(f, "{}"); f)

        # (1) an aborted correction run left its snapshot behind: a plain re-measure still prunes —
        # the records, and the dropped runs' QC (per run, and the legacy bare-`vn` one)
        _seed_runs!(props)
        mkpath(dirname(Cecelia._carryover_snapshot_path(img._dir)))
        write(Cecelia._carryover_snapshot_path(img._dir), "{}")
        run_qc = [q("clustPops.cluster", "imp.k1"), q("clustPops.cluster", "imp"), q("behaviour.hmm_states", "imp.tc"),
                  # every other cell-table family's QC: the fresh table carries none of their columns
                  q("spatialAnalysis.detectAggregates", "imp.single"), q("spatialAnalysis.detectAggregates", "imp"),
                  q("spatialAnalysis.aggregatesMeshes", "imp"), q("spatialAnalysis.cellContacts", "imp"),
                  q("spatialAnalysis.contactsMeshes", "imp"), q("clustRegions.lensQuery", "imp"),
                  q("behaviour.motif_discovery", "imp")]
        @test Cecelia._run_task(Cecelia.MeasureLabels(), img, measure; on_log = _ -> nothing) !== nothing
        @test !("live.cell.hmm.state.tc" in col_names(label_props(props); data_type = :obs))
        @test Cecelia.hmm_fit_entry(props, "tc") === nothing
        @test Cecelia._clustfeatures_entry(props, "k1") === nothing
        @test !any(isfile, run_qc)

        # (2) the composite's phases: snapshot → re-measure → restore — columns and records both back
        _seed_runs!(props)
        cparams = Dict{String,Any}("valueName" => "imp", Cecelia.COMPOSITE_RUN_ID_KEY => "run-a")
        # the executor hands every step the run id (`composite.jl`), the re-measure too
        cmeasure = merge(measure, Dict{String,Any}(Cecelia.COMPOSITE_RUN_ID_KEY => "run-a"))
        @test Cecelia._run_task(Cecelia.SegmentCorrectCarryOverSnapshot(), img, cparams;
                                on_log = _ -> nothing) !== nothing
        @test Cecelia._run_task(Cecelia.MeasureLabels(), img, cmeasure; on_log = _ -> nothing) !== nothing
        @test Cecelia.hmm_fit_entry(props, "tc") === nothing          # pruned with its column…
        @test Cecelia._run_task(Cecelia.SegmentCorrectCarryOverRestore(), img, cparams;
                                on_log = _ -> nothing) !== nothing
        @test "live.cell.hmm.state.tc" in col_names(label_props(props); data_type = :obs)
        @test Cecelia.hmm_fit_entry(props, "tc")["modelMeasurements"] == ["live.cell.speed"]   # …and back
        @test Cecelia._clustfeatures_entry(props, "k1")["features"] == ["area"]
        @test !isfile(Cecelia._carryover_snapshot_path(img._dir))
        @test !any(k -> isfile(Cecelia._carryover_sidecar_path(img._dir, k)), Cecelia._CARRYOVER_SIDECARS)

        # (3) a record whose column the restore does not bring back still goes
        _seed_runs!(props)
        @test Cecelia._run_task(Cecelia.SegmentCorrectCarryOverSnapshot(), img, cparams;
                                on_log = _ -> nothing) !== nothing
        Cecelia.put_props_sidecar_entry!(Cecelia._carryover_sidecar_path(img._dir, "hmmfit"), "gone",
                                         Dict("numStates" => 3))
        # …and so does that run's QC, once the restore settles which columns are back
        hq(k) = q("behaviour.hmm_states", k)
        gone_qc, tc_qc = hq("imp.gone"), hq("imp.tc")
        cgone_qc, k1_qc = q("clustPops.cluster", "imp.gone"), q("clustPops.cluster", "imp.k1")
        @test Cecelia._run_task(Cecelia.MeasureLabels(), img, cmeasure; on_log = _ -> nothing) !== nothing
        @test Cecelia._run_task(Cecelia.SegmentCorrectCarryOverRestore(), img, cparams;
                                on_log = _ -> nothing) !== nothing
        @test Cecelia.hmm_fit_entry(props, "gone") === nothing
        @test Cecelia.hmm_fit_entry(props, "tc") !== nothing
        @test !isfile(gone_qc) && isfile(tc_qc)
        @test !isfile(cgone_qc) && isfile(k1_qc)               # cluster QC the same way

        # (4) the real composite hands its steps one run id, so its own restore is accepted
        _seed_runs!(props)
        logs = String[]
        @test Cecelia._run_task(Cecelia._task_from_fun_name("segment.correct_measures"), img,
            Dict{String,Any}("valueName" => "imp", "labelOps" => JSON3.write(
                [Dict("op" => "label.merge", "t" => 0, "ids" => [1, 2], "into" => 1)]));
            on_log = l -> push!(logs, l)) !== nothing || error(join(logs, "\n"))
        @test "live.cell.hmm.state.tc" in col_names(label_props(props); data_type = :obs)
        @test Cecelia.hmm_fit_entry(props, "tc") !== nothing
        @test !isfile(Cecelia._carryover_stamp_path(img._dir))

        # (5) an aborted run (snapshot, re-measure, no restore) leaves its snapshot + sidecar copies:
        # a later standalone restore, or another run's, must not put the stale obs or records back
        _seed_runs!(props)
        @test Cecelia._run_task(Cecelia.SegmentCorrectCarryOverSnapshot(), img, cparams;
                                on_log = _ -> nothing) !== nothing
        @test Cecelia._run_task(Cecelia.MeasureLabels(), img, cmeasure; on_log = _ -> nothing) !== nothing
        stale_qc = hq("imp.tc")                                 # its run's columns won't come back
        for other in (Dict{String,Any}("valueName" => "imp"),
                      Dict{String,Any}("valueName" => "imp", Cecelia.COMPOSITE_RUN_ID_KEY => "run-b"))
            @test Cecelia._run_task(Cecelia.SegmentCorrectCarryOverRestore(), img, other;
                                    on_log = _ -> nothing)["nColsCarried"] == 0
            # fails if: restore trusts any snapshot on disk — the stale HMM column and record come back
            @test !("live.cell.hmm.state.tc" in col_names(label_props(props); data_type = :obs))
            @test Cecelia.hmm_fit_entry(props, "tc") === nothing
            @test Cecelia._clustfeatures_entry(props, "k1") === nothing
            @test !isfile(stale_qc)                             # …nor its HMM QC stay behind
        end
    end
end
