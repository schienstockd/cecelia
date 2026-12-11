# fanout-a9f11ac1, fanout-f9862b2d — a value name is not restricted to ASCII (`rename_value_name.jl`
# checks separators / whitespace / reserved suffixes only), so stripping it off a filename or a series
# id has to count bytes, not characters: `length` used as a byte index either throws
# StringIndexError or keeps a stray leading character.

@testset "non-ASCII value names strip by bytes" begin
    img = CciaImage(; uid = "i1", dir = mktempdir())

    # img_label_files: a halo / nuc file's suffix off a base stem holding a multi-byte character
    img.labels["Zellenµ"] = ["Zellenµ.zarr", "Zellenµ_halo.zarr", "Zellenµ_nuc.zarr"]
    for f in img.labels["Zellenµ"]
        mkpath(joinpath(img_labels_dir(img), f))
    end
    @test first.(img_label_files(img, "Zellenµ")) == ["halo", "nuc"]
    @test [s.derived for s in Cecelia.correction_sibling_stores(img, "Zellenµ")] == [true, false]

    # _path_from_sid: the stats labels' pop path off `vn/…`
    @test Cecelia._path_from_sid("CD4µ", "CD4µ/T/live") == "T/live"
    @test Cecelia._path_from_sid("CD4", "CD4/T/live") == "T/live"

    # same shape, suffix side: the value names read back off labelProps sidecars and the gate
    # history beside a sidecar, for a value name ENDING in a multi-byte character
    lp = img_label_props_dir(img); mkpath(lp)
    touch(joinpath(lp, "Zellenü" * Cecelia.TRACK_PROPS_SUFFIX * ".h5ad"))
    touch(joinpath(lp, "Zellenü" * Cecelia.BRANCH_PROPS_SUFFIX * ".h5ad"))
    @test img_track_value_names(img) == ["Zellenü"]
    @test Cecelia.img_branch_value_names(img) == ["Zellenü"]
    @test Cecelia.gating_history_file("/p/gating/Zellenü.json") ==
          "/p/gating/Zellenü" * Cecelia.GATING_HISTORY_SUFFIX

    # the per-value-name QC sidecars `{value_name}.json`, read back per image and across a set
    write_qc(img, "cleanupImages.driftCorrect", "Zellenü", Dict{String,Any}[];
             metrics = Dict{String,Any}("maxDriftPx" => 3.0))
    @test haskey(read_all_qc(img), "cleanupImages.driftCorrect/Zellenü")
    set = CciaSet(; dir = mktempdir())
    push!(set._images, img); push!(set.image_uids, img.uid)
    @test Cecelia.cohort_value_names(set, "cleanupImages.driftCorrect") == ["Zellenü"]

    # other names stripped off a fixed suffix: a channel axis label, a vault model file
    @test Cecelia._mr_axes("CD4µ intensity", "B220 intensity") == "CD4µ vs B220 intensity"
    @test Cecelia.vault_model_stem("modèlé.pt") == "modèlé"
end
