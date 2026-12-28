# RESULT-REVIEW: result-02358594
# Motifs are found along the tracks, so they go with the HMM states when a track gets other cells: from the cell table,
# with their record and QC. The rule is one (`is_stale_track_measure`), so *Correct tracks* does the same.
@testset "motifs go when the tracks they were found on change" begin
    motifs(c) = filter(startswith("motif."), col_names(label_props(c.h5); data_type = :obs))
    records(c) = (isfile(Cecelia._motiffeatures_path(c.h5)), isfile(qc_path(c.img, "behaviour.motif_discovery", "A")))
    function with_motifs(dir)
        c = _tracked_project(dir)
        ids = Int.(c.stored().label)
        label_props(c.h5) |> v -> add_obs(v, DataFrame("label" => ids, "motif.distance" => ones(length(ids)),
                                                       "motif.instance_id" => ones(length(ids)))) |> save!
        write_categorical_obs(c.h5, [Cecelia.CategoricalObsColumn(; name = "motif.class", labels = ids,
            values = fill("Motif 1", length(ids)))]; on_log = _ -> nothing) || error("motif.class")
        Cecelia._write_motif_features!(c.h5, "A", ["live.cell.speed"], [c.img.uid])
        write_qc(c.img, "behaviour.motif_discovery", "A", Any[]; metrics = Dict{String,Any}("nClasses" => 1))
        @test length(motifs(c)) == 3 && all(records(c))
        c
    end
    mktempdir() do dir
        c = with_motifs(dir)
        Cecelia.prune_stale_motif_qc!(c.img, "A")      # still there: kept
        @test all(records(c))
        c.track!("track_break"; label = c.second[1])
        c.ok(c.update_tracks!())
        @test isempty(motifs(c)) && !any(records(c))
    end
    mktempdir() do dir
        c = with_motifs(dir)
        c.ok(c.run!("tracking.correct", Dict{String,Any}("valueName" => "A",
            "trackOps" => [Dict("op" => "track.remove", "trackIds" => [1])])))
        @test isempty(motifs(c)) && !any(records(c))
    end
end
