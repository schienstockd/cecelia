# A value name is not restricted to ASCII (`rename_value_name.jl` checks separators, whitespace and
# reserved suffixes only), so a prefix built from one is stripped by BYTES. `s[length(p)+1:end]` counts
# characters and indexes bytes: with a `µ` in the name the slice starts one byte early (a wrong suffix)
# or inside a character (a StringIndexError).

@testset "a non-ASCII value name strips by bytes" begin
    # the stats labels' path: `vn/` off the series id, as the frontend's `pathOf` does
    @test Cecelia._path_from_sid("µB", "µB/live") == "live"
    @test Cecelia._path_from_sid("üµ", "üµ/live/T") == "live/T"
    @test Cecelia._path_from_sid("B", "B/live") == "live"
    @test Cecelia._path_from_sid("µB", "other/live") == "other/live"

    # a segmentation's derived label files are named by their stem after the base stem and `_`
    td = mktempdir()
    img = CciaImage(uid = "u1", dir = td)
    mkpath(joinpath(img_labels_dir(img), "µm_halo.zarr"))
    mkpath(joinpath(img_labels_dir(img), "üü_nuc.zarr"))
    img.labels = Dict("µm" => ["µm.zarr", "µm_halo.zarr"], "üü" => ["üü.zarr", "üü_nuc.zarr"])
    @test img_label_files(img, "µm") == ["halo" => joinpath(img_labels_dir(img), "µm_halo.zarr")]
    @test img_label_files(img, "üü") == ["nuc" => joinpath(img_labels_dir(img), "üü_nuc.zarr")]
    # a file whose stem IS the base stem and `_` has no suffix after it: the whole stem, per the docstring
    mkpath(joinpath(img_labels_dir(img), "µm_.zarr"))
    img.labels["µm"] = ["µm.zarr", "µm_.zarr"]
    @test img_label_files(img, "µm") == ["µm_" => joinpath(img_labels_dir(img), "µm_.zarr")]

    # value names listed back off their sidecar file names (`{vn}__tracks.h5ad`, `{vn}__branch.h5ad`) —
    # a name ENDING in a multibyte character puts an index-from-the-end inside it
    mkpath(img_label_props_dir(img))
    for f in ("µü__tracks.h5ad", "B__tracks.h5ad", "µü__branch.h5ad")
        touch(joinpath(img_label_props_dir(img), f))
    end
    @test img_track_value_names(img) == ["B", "µü"]
    @test Cecelia.img_branch_value_names(img) == ["µü"]
    # the gate history beside a gating sidecar named for the value name
    @test Cecelia.gating_history_file("/g/µü.json") == "/g/µü.history.jsonl"

    # QC docs are banked as `qc/{fun}/{vn}.json` — read back per image and per cohort
    write_qc(img, "clustTracks.cluster", "µü", Dict{String,Any}[]; metrics = Dict{String,Any}("nTracks" => 3))
    @test haskey(read_all_qc(img), "clustTracks.cluster/µü")
    set = CciaSet(; dir = mktempdir())
    push!(set._images, img); push!(set.image_uids, img.uid)
    @test cohort_value_names(set, "clustTracks.cluster") == ["µü"]
    @test Cecelia.cohort_runs(set, "clustTracks.cluster") isa AbstractVector
    cdir = joinpath(Cecelia.cohort_qc_dir(set), "clustTracks.cluster"); mkpath(cdir)
    write(joinpath(cdir, "µü.json"), "{}")
    @test haskey(Cecelia.read_all_cohort_qc(set), "clustTracks.cluster/µü")
end
