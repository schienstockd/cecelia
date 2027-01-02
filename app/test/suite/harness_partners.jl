# ── Downstream harness: contacts followed per partner ─────────────────────────────────────────────────
#
# Same entry point as the other harness files. Each T cell has its own site and its own DCs, which never move, so
# who touches whom in which frame is planted: 6-8 µm is in contact, the limit is 10 µm. 0.5 min a frame, so one frame
# without a partner is bridged and two are not. Through Cell contacts, and then:
#   1. the per-track partner columns, beside the per-contact ones;
#   2. the bout-duration plot per partner, with the targets that have no track counted;
#   3. Cluster tracks on them;
#   4. the same label and track id in two pooled segmentations are two partners, and the targets segmented again
#      change nothing;
#   5. a run without the list, a list of another run, a skipped target and a deleted run.
# The mesh route needs a mask: suite/contact_partners.jl.

const _H9_T = 30
const _H9_KINDS = (:dc, :tc)
# kind → its DCs as (x offset, frames missed (0-based), tracked), and the T cell's x offset in each frame (0-based)
const _H9_PLANT = [
    :slide => ([(0.0, 1:0, true), (40.0, 1:0, true)], f -> f in 5:10 ? 6.0 : f in 11:18 ? 34.0 : 100.0),
    :both  => ([(-7.0, 1:0, true), (7.0, 1:0, true)], f -> f in 3:22 ? (isodd(f) ? 1.0 : -1.0) : 100.0),
    :gap   => ([(0.0, 10:10, true)], f -> f in 5:15 ? 6.0 : 100.0),
    :lost  => ([(0.0, 10:11, true)], f -> f in 5:15 ? 6.0 : 100.0),
    :alone => ([(0.0, 1:0, false)], f -> f in 5:8 ? 6.0 : 100.0),
    :mixed => ([(-7.0, 1:0, true), (7.0, 1:0, false)], f -> f in 5:8 ? 0.0 : 100.0),
    :never => ([(0.0, 1:0, true)], f -> 100.0),
]

# The T cells first (track = place in the list), then the DCs. Also the tracks of the DCs that get none.
function _plant_partners()
    at(k) = (400.0 * ((k - 1) % 3 + 1), 400.0 * ((k - 1) ÷ 3 + 1))
    tc = [PlantedTrack(:tc, reduce(vcat, [[at(k)[1] + x(f) at(k)[2]] for f in 0:_H9_T-1]), (; kind)) for (k, (kind, (_, x))) in enumerate(_H9_PLANT)]
    dc = PlantedTrack[]; untracked = Int[]
    for (k, (_, (sites, _))) in enumerate(_H9_PLANT), (dx, missed, tracked) in sites
        xy = repeat([at(k)[1] + dx at(k)[2]], _H9_T); xy[missed .+ 1, :] .= NaN
        push!(dc, PlantedTrack(:dc, xy, (;)))
        tracked || push!(untracked, length(tc) + length(dc))
    end
    vcat(tc, dc), untracked
end

@testset "harness — contacts per partner" begin
    proj = create_project!(name = "harness-partners")
    set  = add_set!(proj; name = "s1"); save!(proj)
    harness_install_plugin!()
    try
        kinds = first.(_H9_PLANT)
        tracks, untracked = _plant_partners()
        img = harness_image!(set; name = "partners", sx = 0.5, sy = 0.4, dt_s = 30.0, n_frames = _H9_T)
        harness_kind_cells!(img, tracks, "pts", _H9_KINDS; order = n -> randperm(Xoshiro(5), n))
        harness_kind_gates!(img, "pts", _H9_KINDS)
        path = img_label_props_path(img, "pts")
        cells = label_props(path) |> select_cols(["track_id"]) |> as_df
        label_props(path) |> add_obs(DataFrame("label" => cells.label, "track_id" => [t in untracked ? NaN : t for t in cells.track_id])) |> save!
        contacts(pops = ["pts/dc"]; kw...) = harness_run("spatialAnalysis.cellContacts", img, Dict{String,Any}(
            "popsA" => ["pts/tc"], "popsB" => pops, "maxContactDist" => 10.0, kw...))
        contacts()
        C = only(filter(c -> occursin(".cell.contact#", c), col_names(label_props(path); data_type = :obs)))
        table(at = img, flag = C) = (cols = flag .* [".nBouts", ".nPartners", ".timePerPartner"];
            tp = sort!(track_props(at; value_name = "pts", bouts = cols), :track_id);
            Dict(k => Tuple(tp[i, c] for c in cols if c in names(tp)) for (i, k) in enumerate(kinds) if i <= nrow(tp)))

        # ── 1. (contacts, partners, minutes per partner) ───────────────────────────────────────────
        t = table()
        @test t[:slide] == (1, 2, 3.5)                 # one contact without letting go: 3 min with one, 4 with the next
        @test t[:both]  == (1, 2, 10.0)                # the nearest swaps every frame; both are held for 10 min
        @test t[:gap]   == (2, 1, 5.5)                 # that frame has DCs, just not this one: the contact reads as two
        @test t[:lost]  == (2, 1, 4.5)                 # 5-9 and 12-15: two stretches with the same partner
        @test isequal(t[:alone], (1.0, NaN, NaN))      # touched something, but not known whom
        @test t[:mixed] == (1, 1, 2.0)
        @test isequal(t[:never], (0.0, 0.0, NaN))

        # ── 2. The plot ────────────────────────────────────────────────────────────────────────────
        plot(at = img; kw...) = bout_duration_data([at], [at.uid], "flow", [("pts", "/tc")]; measure = C, scope = :summarised, kw...)
        r = plot(per = :partner); s = only(r["series"]); c = only(s["boutCurves"])
        # seen from their start: 3 and 4 (slide), 10 and 10 (both), 5.5 (gap), 2 (mixed), 2.5+ (lost, end unseen).
        # Left out: the second stretch of :lost, which starts behind two frames without that DC
        @test c["time"] == [2, 3, 4, 5.5, 10] && c["cutAt"] == [2.5]
        @test c["survival"] ≈ [6 / 7, 6 / 7 * 4 / 5, 6 / 7 * 3 / 5, 6 / 7 * 2 / 5, 0]
        @test s["n"] == 7 && s["nLeftOut"] == 1 && s["nTracks"] == 7
        # in range, counted in every frame: 14 + 40 + 10 + 9 + 4 + 8, of which 4 + 4 without a track
        @test s["nInRange"] == 85 && s["nNoTrack"] == 8
        @test r["boutPer"] == "partner" && r["partnerLists"] == Dict("ready" => 1, "untracked" => 0, "rerun" => 0)
        once = plot(); @test only(once["series"])["n"] == 8 && !haskey(only(once["series"]), "nInRange")
        @test_throws ArgumentError plot(per = :nearest)
        @test_throws ArgumentError bout_duration_data([img], [img.uid], "flow", [("pts", "/tc")]; measure = "live.cell.hmm.state.m", per = :partner)

        # ── 3. Cluster tracks ──────────────────────────────────────────────────────────────────────
        harness_run("tracking.track_measures", img, Dict("valueName" => "pts", "dims" => "2D"))
        token = Cecelia.partner_feature_token(C)
        harness_run("clustTracks.cluster", [img], Dict{String,Any}("popsToCluster" => ["pts/tc/_tracked"],
            "valueNameSuffix" => "p", "createUmap" => false, "clusterMeasures" => [token]))
        e = Cecelia._clustfeatures_entry(img_track_props_path(img, "pts"), "p")
        @test Set(e["features"]) == Set(C .* [".nPartners", ".timePerPartner"])
        cl = sort!(label_props(img_track_props_path(img, "pts")) |> select_cols(["clusters.p"]) |> as_df, :label)[!, "clusters.p"]
        # a track without a partner counts as 0 min; one whose partner is unknown is left out
        @test isfinite(cl[findfirst(==(:never), kinds)]) && !isfinite(cl[findfirst(==(:alone), kinds)])

        # ── 4. Two segmentations of the targets, and one made again ────────────────────────────────
        two = harness_image!(set; name = "partners-pooled", sx = 0.5, sy = 0.4, dt_s = 30.0, n_frames = _H9_T)
        still(x) = repeat([x 200.0], _H9_T)
        target(vn, xs...) = (harness_kind_cells!(two, [PlantedTrack(:dc, still(x), (;)) for x in xs], vn, _H9_KINDS); harness_kind_gates!(two, vn, _H9_KINDS))
        harness_kind_cells!(two, [PlantedTrack(:tc, reduce(vcat, [[f in 4:9 ? 200.0 : 400.0 200.0] for f in 0:_H9_T-1]), (;))], "pts", _H9_KINDS)
        harness_kind_gates!(two, "pts", _H9_KINDS)
        target("dcA", 194.0, 900.0); target("dcB", 206.0, 900.0)        # label n of both is track 1 in frame n
        harness_run("spatialAnalysis.cellContacts", two, Dict{String,Any}("popsA" => ["pts/tc"], "popsB" => ["dcA/dc", "dcB/dc"], "maxContactDist" => 10.0))
        both = "flow.cell.contact#flow.dcA_dc+dcB_dc"
        @test table(two, both)[:slide] == (1, 2, 3.0)
        target("dcA", 900.0, 194.0, 500.0); target("dcB", 900.0)        # other tracks, other labels, one cell gone
        @test table(two, both)[:slide] == (1, 2, 3.0)

        # ── 5. The list's own life ─────────────────────────────────────────────────────────────────
        side = Cecelia.contact_partners_path(path); kept = read(side)
        @test Cecelia.contact_partner_flags(path) == [C]
        rm(side)                                       # as a run made before there was one
        r = plot(per = :partner)
        @test isempty(r["series"]) && r["partnerLists"]["rerun"] == 1 && r["nSkipped"] == 0
        @test isequal(table()[:both], (1.0,)) && isequal(plot()["series"], once["series"])
        write(side, kept)
        flag = label_props(path) |> select_cols([C]) |> as_df
        label_props(path) |> add_obs(DataFrame("label" => flag.label, C => 1 .- flag[!, C])) |> save!       # another run's flag
        @test plot(per = :partner)["partnerLists"]["rerun"] == 1
        contacts(); @test read(side) == kept           # run again: the same list, in place of the old one
        # a target left without tracks: no list, and a run again would not help
        notrack(f) = label_props(path) |> add_obs(DataFrame("label" => cells.label, "track_id" => f.(cells.track_id))) |> save!
        notrack(t -> t <= length(kinds) ? t : NaN); contacts()
        @test plot(per = :partner)["partnerLists"] == Dict("ready" => 0, "untracked" => 1, "rerun" => 0)
        @test isempty(Cecelia.contact_partner_flags(path))
        notrack(identity); contacts(); @test Cecelia.contact_partner_flags(path) == [C]
        # a target without cells is skipped, and its list goes with its contacts
        m = load_pop_tree(img; value_name = "pts", pop_type = "flow")
        set_gate!(m, "/dc", RectangleGate("m01", "m02", 90, 91, 90, 91)); save_pop_tree!(m, img._dir)
        Cecelia._run_task(Cecelia.CellContacts(), img, Dict{String,Any}("popsA" => ["pts/tc"], "popsB" => ["pts/dc"]); on_log = _ -> nothing)
        @test !isfile(side) && plot(per = :partner)["partnerLists"]["rerun"] == 0
        harness_kind_gates!(img, "pts", _H9_KINDS); contacts(); @test isfile(side)
        run = only(filter(x -> x.kind == "contacts", Cecelia.list_analysis_runs(img)))
        Cecelia.delete_analysis_run!(img, run.kind, run.key, run.value_name)
        @test !isfile(side) && !(C in col_names(label_props(path); data_type = :obs))
    finally
        harness_remove_plugin!()
    end
end
