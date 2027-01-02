# The record a contacts run keeps of every target in range (tracking/contact_partners.jl). Its bouts on planted
# movies, and the record's life through re-runs and deletes: harness_partners.jl.

@testset "contact partners: what the record holds" begin
    f(x) = Cecelia._unfold_ints(Cecelia._fold_ints(x))
    @test Cecelia._fold_ints([12, 3, 4, 5, 9, 9, 8]) == "3-5, 8-9, 12"
    @test f([12, 3, 4, 5, 9, 9, 8]) == [3, 4, 5, 8, 9, 12] && f(Int[]) == Int[] && f([7]) == [7]

    # targets: track 1 of two segmentations (one label, one id), an untracked cell, and a second outline of cell 50's own track
    targets = [("X", 5), ("Y", 5), ("X", 6), ("X", 7), ("X", 8)]
    found = (; track = [1, 1, 1, 0, 9], frame = [0, 0, 3, 0, 0])
    rec = Cecelia.contact_partner_record([(50, 1), (50, 2), (50, 4), (51, 1), (50, 5)], targets, found, Dict(50 => ("X", 9), 51 => ("X", 2)))
    @test [(p["valueName"], p["trackId"], p["cells"], p["frames"]) for p in rec["partners"]] ==
          [("X", 1, "50-51", "0, 3"), ("Y", 1, "50", "0")]        # every frame the partner was found in, touched or not
    @test rec["untracked"] == Dict("1" => "50") && rec["self"] == "50"
    @test Cecelia.contact_partner_record([(50, 1)], targets, nothing, Dict()) == Dict("tracked" => false)
end

@testset "contact partners: every target within the distance, in the cell's own frame" begin
    a = [0.0 0.0; 0.0 0.0; 50.0 0.0]; b = [6.0 0.0; -8.0 0.0; 0.0 10.0; 0.0 10.5; 0.0 0.0]
    keys = ([("s", 1), ("s", 2), ("s", 3)], [("t", 11), ("t", 12), ("t", 13), ("t", 14), ("s", 1)])
    got = Cecelia._contacts_in_range(a, [1, 2, 3], [0.0, 1.0, 0.0], b, [0.0, 0.0, 0.0, 0.0, 0.0], [1], 10.0; keys)
    @test sort(got) == [(1, 1), (1, 2), (1, 3)]          # 10 µm is in, 10.5 is out, the cell itself is not its target
end

# CONTMESH is a still without tracks, so its mask gets the tracked fixture's table, with six of its cells standing for the
# cubes: cell / near (2 µm) / far (14 µm) in two rows 4 µm apart (python/cecelia/tests/make_contacts_mesh_fixture.py)
@testset "contact partners: the mesh route" begin
    fx = fixture_for(:cells, :tracked, Symbol("track-table"))
    mask = fixture_path("CONTMESH", "1", "CtMsh1", "labels", "seg.zarr")          # MAINT-EXEMPT: the one fixture with a label mask
    if fx === nothing || !have_fixture(mask)
        @test_skip "contact partners by surface (fixture missing)"
    else
        td = mktempdir(); cp(fixture_path("CONTMESH"), joinpath(td, "CONTMESH"))   # MAINT-EXEMPT: copied to be written to
        img = Cecelia._load_image(joinpath(td, "CONTMESH", "1", "CtMsh1"))
        path = img_label_props_path(img, "seg")
        cp(joinpath(fx.dir, "labelProps", fx.value_name * ".h5ad"), path; force = true)
        labels = Int.((label_props(path) |> select_cols(["track_id"]) |> as_df).label)
        @test 1:6 ⊆ labels
        put(track) = label_props(path) |> add_obs(DataFrame("label" => labels,
            "m" => Float64[l in (1, 4) ? 1 : l in (2, 3, 5, 6) ? 2 : 0 for l in labels], "track_id" => Float64[l <= 6 ? track(l) : NaN for l in labels])) |> save!
        m = PopulationTree(pop_type = "flow", value_name = "seg")
        add_pop!(m, "a"; gate = RectangleGate("m", "m", 0.5, 1.5, 0.5, 1.5)); add_pop!(m, "b"; gate = RectangleGate("m", "m", 1.5, 2.5, 1.5, 2.5))
        save_pop_tree!(m, img)
        C = "flow.cell.contact#flow.seg_b"
        function mesh(d)
            log = String[]
            r = Cecelia._run_task(ContactsMeshes(), img, Dict{String,Any}("popsA" => ["seg/a"], "popsB" => ["seg/b"], "maxContactDist" => d); on_log = l -> push!(log, l))
            r === nothing && error(join(log, "\n"))
            rec = Cecelia.read_props_sidecar(Cecelia.contact_partners_path(path))[C]
            rec["tracked"] ? ([(p["trackId"], p["cells"]) for p in rec["partners"]], rec["untracked"]) : nothing
        end
        put(l -> l == 6 ? NaN : 100 + l)
        @test mesh(3.0) == ([(102, "1"), (105, "4")], Dict())
        # 20 µm reaches all four from both cells; cube 6 has no track
        @test mesh(20.0) == ([(102, "1, 4"), (103, "1, 4"), (105, "1, 4")], Dict("1" => "1, 4"))
        put(l -> l in (1, 4) ? l : NaN)                # targets without tracks: nothing to follow, and the old list is gone
        @test mesh(20.0) === nothing && isempty(Cecelia.contact_partner_flags(path))
    end
end
