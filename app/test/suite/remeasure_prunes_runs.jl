# ── A re-measure drops the per-run records of the columns it dropped ──────────────────────────────
#
# It builds a fresh table, so the HMM fit records (`{props}.hmmfit.json`) and clustfeatures entries of
# runs whose columns are gone must go too — a record never outlives its column (docs/DATAMODEL.md).
# Uses `_label_import_project` (label_import.jl).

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

@testset "a re-measure drops the records and QC of the runs whose columns it dropped" begin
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

        # the records, and the dropped runs' QC (per run, and the legacy bare-`vn` one)
        _seed_runs!(props)
        run_qc = [q("clustPops.cluster", "imp.k1"), q("clustPops.cluster", "imp"), q("behaviour.hmm_states", "imp.tc"),
                  # every other cell-table family's QC: the fresh table carries none of their columns
                  q("spatialAnalysis.detectAggregates", "imp.single"), q("spatialAnalysis.detectAggregates", "imp"),
                  q("spatialAnalysis.aggregatesMeshes", "imp"), q("spatialAnalysis.cellContacts", "imp"),
                  q("spatialAnalysis.contactsMeshes", "imp"), q("clustRegions.lensQuery", "imp"),
                  q("behaviour.motif_discovery", "imp"),
                  # … nor any tracks, and what a cohort check said of a dropped run
                  q("tracking.bayesian_tracking", "imp"), q("tracking.track_measures", "imp"),
                  q("cohort.clustPops.cluster", "imp.k1")]
        @test Cecelia._run_task(Cecelia.MeasureLabels(), img, measure; on_log = _ -> nothing) !== nothing
        @test !("live.cell.hmm.state.tc" in col_names(label_props(props); data_type = :obs))
        @test Cecelia.hmm_fit_entry(props, "tc") === nothing
        @test Cecelia._clustfeatures_entry(props, "k1") === nothing
        @test !any(isfile, run_qc)
    end
end
