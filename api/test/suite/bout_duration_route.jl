# The bout-duration plot over HTTP (`/api/plot_data`, chartType "survival") and the bout features the
# Cluster tracks picker is offered (`/api/gating/channels` → `boutFeatures`), on a tracked fixture with a
# contact planted into its cell table.
import Cecelia.DataFrames: DataFrame, nrow

@testset "API: contact bouts — plot route and picker features" begin
  fx = fixture_for(:cells, :tracked, Symbol("track-table"))
  if fx === nothing || !api_have_fixture(api_fixture("testpr"))
    @test_skip "no tracked fixture"
  else
    dir = mktempdir(); cp(api_fixture("testpr"), joinpath(dir, "testpr"))   # MAINT-EXEMPT: the project fixture_for picked, copied to be written to
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        img = init_object("testpr", fx.uid); vn = fx.value_name
        lp = label_props(img; value_name = vn)
        d = select_cols(lp, ["track_id", "centroid_t"]) |> as_df
        C = "live.cell.contact#flow./T"
        # in contact in every frame but a track's first: each contact starts in view and none is seen to end
        first_t = Dict(t => minimum(d.centroid_t[isequal.(d.track_id, t)]) for t in unique(d.track_id))
        flag = [f > first_t[t] ? 1.0 : 0.0 for (t, f) in zip(d.track_id, d.centroid_t)]
        lp |> add_obs(DataFrame("label" => Int.(d.label), C => flag,
                                "live.cell.min_distance#flow./T" => fill(5.0, nrow(d)),
                                "live.cell.contact_id#flow./T" => fill(1e6, nrow(d)))) |> save!

        st, b = api_gating_channels(HTTP.Request("GET", "/api/gating/channels?projectUid=testpr&imageUid=$(fx.uid)&valueName=$vn&popType=track"))
        @test st == 200 && "bouts:" * C in JSON3.read(b, Dict{String,Any})["boutFeatures"]

        body = Dict{String,Any}("projectUid" => "testpr", "imageUid" => fx.uid, "popType" => "live", "granularity" => "track",
                                "chartType" => "survival", "measure" => C, "series" => [Dict("valueName" => vn, "pop" => "_tracked")])
        ask(extra) = let a = _post(api_plot_data, merge(body, extra)); (a[1], JSON3.read(a[2], Dict{String,Any})); end
        st, r = ask(Dict{String,Any}())
        @test st == 200 && r["chartType"] == "survival"
        s = only(r["series"])
        multi = count(>(1), [count(isequal(t), d.track_id) for t in unique(d.track_id) if Cecelia.is_track_id(t)])
        # none ended: the median is not reached, and every one is followed
        @test s["median"] === nothing && s["n"] == multi > 0 && s["nLeftOut"] == 0
        # one image has one unit: per-image is refused nothing and pools
        @test ask(Dict{String,Any}("statUnit" => "image"))[2]["statUnit"] == "individual"
        # the UMAP coloured by a feature built on read: a bout column, and a cell measure's per-track mean
        tpath = Cecelia.img_track_props_path(img, vn); ids = Int.((label_props(tpath) |> as_df).label)
        tp = track_props(img; value_name = vn, cell_measures = [C], numeric = [C], bouts = [C * ".nBouts"])
        for c in (C * ".nBouts", C * ".mean")
            want = Dict(zip(Int.(tp.track_id), tp[!, c]))
            got = _cluster_map_values(img, vn, tpath, c, length(ids); labels = ids)
            @test any(isfinite, got) && isequal(got, Float32[get(want, l, NaN) for l in ids])
        end
        # per partner: a contacts run without the list has to be run again; with it, one bout per target track
        feats() = JSON3.read(api_gating_channels(HTTP.Request("GET", "/api/gating/channels?projectUid=testpr&imageUid=$(fx.uid)&valueName=$vn&popType=track"))[2], Dict{String,Any})["boutFeatures"]
        per(extra = Dict()) = ask(merge(Dict{String,Any}("boutPer" => "partner"), extra))
        @test r["boutPer"] == "contact" && r["partnerLists"] == Dict{String,Any}("ready" => 0, "untracked" => 0, "rerun" => 1)
        st, r = per()
        @test st == 200 && isempty(r["series"]) && r["nSkipped"] == 0 && r["partnerLists"]["rerun"] == 1 && !("partners:" * C in feats())
        inside = Int.(d.label)[flag .== 1]; frames = Cecelia._fold_ints(d.centroid_t)
        rec(tracked) = tracked ? Dict{String,Any}("tracked" => true, "self" => "", "untracked" => Dict("1" => Cecelia._fold_ints(inside)),
            "partners" => [Dict{String,Any}("valueName" => "T", "trackId" => i, "frames" => frames, "cells" => Cecelia._fold_ints(inside)) for i in (4, 9)]) :
            Dict{String,Any}("tracked" => false)
        Cecelia.save_contact_partners!(lp.path, C, rec(true))
        st, r = per(); q = only(r["series"])
        @test st == 200 && r["boutPer"] == "partner" && r["partnerLists"]["ready"] == 1 && "partners:" * C in feats()
        @test q["n"] == 2multi && q["nTracks"] == s["nTracks"] && q["nInRange"] == 3q["nNoTrack"] > 0
        Cecelia.save_contact_partners!(lp.path, C, rec(false))
        @test per()[2]["partnerLists"]["untracked"] == 1 && !("partners:" * C in feats())
        @test per(Dict("measure" => "live.cell.hmm.state.h"))[1] == 400 && ask(Dict{String,Any}("boutPer" => "cell"))[1] == 400
        # what has no bouts is refused by name, as is a plot without a measure or populations
        st, r = ask(Dict{String,Any}("measure" => "area"))
        @test st == 400 && occursin("area", r["error"])
        @test _post(api_plot_data, delete!(copy(body), "measure"))[1] == 400
        @test _post(api_plot_data, delete!(copy(body), "series"))[1] == 400
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
  end
end
