# ── Downstream harness: how long planted contacts last ────────────────────────────────────────────────
#
# Same entry point as the other harness files. 20 T cells, each at its own site with one DC that never
# moves. A T cell sits 6 µm from its DC in the frames its kind is in contact and 40 µm away in the others,
# so every bout is planted in frames, 0.5 min each. Against that, through the real steps:
#   1. Cell contacts → the per-track bout columns;
#   2. the bout-duration plot → the Kaplan-Meier curve worked out by hand from the planted bouts;
#   3. Cluster tracks on the bouts: tracks that never touched are kept, at 0;
#   4. frames without any DC: contacts 1 min apart are one, further apart the first ends unseen;
#   5. half the frame interval halves the minutes and nothing else.

const _H7_T = 20
const _H7_DT_S = 30.0
# kind → frames in contact (0-based)
const _H7_CONTACT = [:brief => [5:8], :repeat => [3:4, 10:15], :long => [12:19], :early => [0:5], :never => UnitRange{Int}[]]
const _H7_KINDS = (:dc, :tc)

# 4 T cells of each kind, then their DCs. `no_dc`: the frames (0-based) in which no DC was detected.
function _plant_contact_bouts(; no_dc = 1:0)
    site(k) = (120.0 * ((k - 1) % 5 + 1), 120.0 * ((k - 1) ÷ 5 + 1))
    kinds = repeat(first.(_H7_CONTACT); inner = 4)
    inside = Dict(_H7_CONTACT)
    tc = map(enumerate(kinds)) do (k, kind)
        xy = reduce(vcat, [[site(k)[1] + (any(f in r for r in inside[kind]) ? 6.0 : 40.0) site(k)[2]] for f in 0:_H7_T-1])
        PlantedTrack(:tc, xy, (; kind))
    end
    dc = map(eachindex(kinds)) do k
        xy = repeat([site(k)[1] site(k)[2]], _H7_T)
        xy[no_dc .+ 1, :] .= NaN
        PlantedTrack(:dc, xy, (;))
    end
    vcat(tc, dc), kinds
end

@testset "harness — contact bouts on planted encounters" begin
    proj = create_project!(name = "harness-bouts")
    set  = add_set!(proj; name = "s1"); save!(proj)
    harness_install_plugin!()
    try
        function planted(name; dt_s = _H7_DT_S, kw...)
            tracks, kinds = _plant_contact_bouts(; kw...)
            img = harness_image!(set; name, sx = 0.5, sy = 0.4, dt_s, n_frames = _H7_T)
            harness_kind_cells!(img, tracks, "pts", _H7_KINDS; order = n -> randperm(Xoshiro(3), n))
            harness_kind_gates!(img, "pts", _H7_KINDS)
            harness_run("tracking.track_measures", img, Dict("valueName" => "pts", "dims" => "2D"))
            harness_run("spatialAnalysis.cellContacts", img, Dict{String,Any}(
                "popsA" => ["pts/tc"], "popsB" => ["pts/dc"], "maxContactDist" => 10.0))
            img, kinds
        end
        C = ""
        # kind → (nBouts, boutMean, boutMax, nCensored) of its tracks, which must all agree
        function table(img, kinds)
            tp = track_props(img; value_name = "pts", bouts = C .* [".nBouts", ".boutMean", ".boutMax", ".nCensored"])
            tp = sort!(tp[tp.track_id .<= length(kinds), :], :track_id)
            @test tp.track_id == eachindex(kinds)
            map(unique(kinds)) do k
                rows = unique([Tuple(Float64.(collect(r))) for r in eachrow(tp[kinds .== k, C .* [".nBouts", ".boutMean", ".boutMax", ".nCensored"]])])
                k => only(rows)
            end |> Dict
        end
        curve(img) = only(bout_duration_data([img], [img.uid], "flow", [("pts", "/tc")]; measure = C, scope = :summarised)["series"])

        # ── 1. Frames in contact × 0.5 min ─────────────────────────────────────────────────────────
        img, kinds = planted("bouts")
        C = only(filter(c -> occursin(".cell.contact#", c), names(label_props(img_label_props_path(img, "pts")) |> as_df)))
        t = table(img, kinds)
        @test t[:brief]  == (1, 2.0, 2.0, 0)
        @test t[:repeat] == (2, 2.0, 3.0, 0)          # 1 and 3 min
        @test t[:long]   == (1, 4.0, 4.0, 1)          # still in contact in the last frame
        @test t[:early]  == (1, 3.0, 3.0, 1)          # already in contact in the first
        @test isequal(t[:never], (0.0, NaN, NaN, 0.0))

        # ── 2. The curve ───────────────────────────────────────────────────────────────────────────
        # started in view: 4 × 1, 4 × 2, 4 × 3 min that ended and 4 × 4 min that did not
        s = curve(img); c = only(s["boutCurves"])
        @test c["time"] == [1, 2, 3] && c["survival"] ≈ [0.75, 0.5, 0.25] && c["cutAt"] == [4]
        @test s["median"] == 2 && s["n"] == 16 && s["nLeftOut"] == 4 && s["nTracks"] == 20

        # ── 3. Cluster tracks ──────────────────────────────────────────────────────────────────────
        harness_run("clustTracks.cluster", [img], Dict{String,Any}(
            "popsToCluster" => ["pts/_tracked"], "valueNameSuffix" => "b", "createUmap" => false,
            "clusterMeasures" => [Cecelia.bout_feature_token(C)]))
        @test Set(Cecelia._clustfeatures_entry(img_track_props_path(img, "pts"), "b")["features"]) ==
              Set(C .* [".nBouts", ".boutMean", ".boutMax"])
        cl = sort!(label_props(img_track_props_path(img, "pts")) |> select_cols(["clusters.b"]) |> as_df, :label)[!, "clusters.b"]
        # every T cell is clustered, the ones that never touched included; a DC has no contacts to cluster on
        @test all(isfinite, cl[eachindex(kinds)]) && all(!isfinite, cl[length(kinds)+1:end])
        @test all(k -> length(unique(cl[eachindex(kinds)][kinds .== k])) == 1, unique(kinds))

        # the heatmap of the run: a cluster's mean over all its tracks, 0 min for one that never touched
        hm = plot_summary_data(img, "trackclust", ["root"], "matrix"; value_name = "pts", granularity = :track,
                               matrix_mode = "profile", measures = [C * ".boutMean"], category = "clusters.b", cluster_suffix = "b")
        mins = [isnan(t[k][2]) ? 0.0 : t[k][2] for k in kinds]
        for c in hm["cells"]
            @test c["value"] ≈ mean(mins[Cecelia._catkey.(cl[eachindex(kinds)]) .== c["x"]])
        end
        # and the UMAP's colours, per track; a DC was never measured
        @test isequal(Cecelia.track_feature_column(img, "pts", C * ".boutMean", 1:21), [mins; NaN])

        # ── 4. Frames without a DC ─────────────────────────────────────────────────────────────────
        # one frame inside the bouts of :repeat and :long, so contacts 1 min apart: nothing changes
        gap, _ = planted("bouts-gap"; no_dc = 13:13)
        @test isequal(table(gap, kinds), t)
        # two (1.5 min apart): the bout before ends unseen, the one after starts unseen
        long_gap, _ = planted("bouts-long-gap"; no_dc = 13:14)
        g = table(long_gap, kinds)
        @test g[:repeat] == (3, 1.0, 1.5, 2)          # 3–4, 10–12, then 15 alone
        @test g[:long]   == (2, 1.5, 2.5, 2)          # 12 alone, then 15–19
        @test all(k -> isequal(g[k], t[k]), (:brief, :early, :never))

        # ── 5. The frame interval ──────────────────────────────────────────────────────────────────
        fast, _ = planted("bouts-fast"; dt_s = _H7_DT_S / 2)
        f = table(fast, kinds)
        @test all(k -> isequal(f[k], t[k] .* (1, 0.5, 0.5, 1)), unique(kinds))
    finally
        harness_remove_plugin!()
    end
end
