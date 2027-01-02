# "Around a contact" over HTTP (`/api/plot_data` with `contactEvents`), on a tracked fixture with a contact
# planted into its cell table.
import Cecelia.DataFrames: DataFrame, nrow

@testset "API: around a contact" begin
  fx = fixture_for(:cells, :tracked, Symbol("track-table"))
  if fx === nothing || !api_have_fixture(api_fixture("testpr"))   # MAINT-EXEMPT: the project fixture_for picked
    @test_skip "no tracked fixture"
  else
    dir = mktempdir(); cp(api_fixture("testpr"), joinpath(dir, "testpr"))   # MAINT-EXEMPT: the project fixture_for picked, copied to be written to
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        img = init_object("testpr", fx.uid); vn = fx.value_name   # MAINT-EXEMPT: the project fixture_for picked
        lp = label_props(img; value_name = vn)
        d = select_cols(lp, ["track_id", "centroid_t"]) |> as_df
        C = "live.cell.contact#flow./T"
        # in contact in a track's fourth frame only, so both ends are seen on a track of five frames or more
        first_t = Dict(t => minimum(d.centroid_t[isequal.(d.track_id, t)]) for t in unique(d.track_id))
        flag = [f == first_t[t] + 3 ? 1.0 : 0.0 for (t, f) in zip(d.track_id, d.centroid_t)]
        lp |> add_obs(DataFrame("label" => Int.(d.label), C => flag,
                                "live.cell.min_distance#flow./T" => fill(5.0, nrow(d)),
                                "live.cell.contact_id#flow./T" => fill(1e6, nrow(d)))) |> save!
        step = Cecelia.img_physical_sizes(img)[2]
        ev = Dict{String,Any}("flag" => C, "around" => 2step)
        body = Dict{String,Any}("projectUid" => "testpr", "imageUid" => fx.uid, "popType" => "live", "granularity" => "cell",   # MAINT-EXEMPT: the project fixture_for picked
                                "chartType" => "boxplot", "measure" => "speed", "contactEvents" => ev,
                                "series" => [Dict("valueName" => vn, "pop" => "_tracked")])
        ask(extra) = (resp = _post(api_plot_data, merge(body, extra)); (resp[1], JSON3.read(resp[2], Dict{String,Any})))
        st, r = ask(Dict())
        @test st == 200 && (r["eventView"], r["eventReadout"], r["eventFlag"], r["measure"]) == ("before", "value", C, "speed")
        c = only(r["eventCounts"]); @test c["n"] == only(r["series"])["n"] > 0
        @test r["spans"] ≈ [2step, 2step]
        # every event in the export, as the plot draws them
        st, raw = ask(Dict("raw" => true)); rows = [e for e in raw["eventRows"] if e["phase"] == "before" && isempty(e["reason"])]
        @test st == 200 && raw["series"] == [] && length(rows) == c["n"]
        @test sort(Float64[e["value"] for e in rows]) ≈ sort(Float64.(only(r["series"])["points"]))
        st, r = ask(Dict("contactEvents" => merge(ev, Dict("view" => "phases")), "measure" => "area", "chartType" => "points"))
        @test st == 200 && [s["group"] for s in r["series"]] == ["before", "during", "after"]
        # no cell ignores the contact here, so there is nothing to subtract, and the reply says so
        st, r = ask(Dict("contactEvents" => merge(ev, Dict("readout" => "difference"))))
        @test st == 200 && only(r["eventCounts"])["n"] == only(r["eventCounts"])["nTracks"]
        # refused by name
        no(extra, word) = (resp = ask(extra); resp[1] == 400 && occursin(word, resp[2]["error"]))
        @test no(Dict("contactEvents" => Dict("around" => 1)), "flag") && no(Dict("contactEvents" => Dict("flag" => C)), "around")
        @test no(Dict("contactEvents" => merge(ev, Dict("around" => step))), "Set Around to at least")
        @test no(Dict("chartType" => "histogram"), "boxplot") && no(Dict("imageAgg" => "sum"), "imageAgg")
        @test no(Dict("measure" => C), "can't be read around a contact")
        @test _post(api_plot_data, delete!(copy(body), "measure"))[1] == 400 && _post(api_plot_data, delete!(copy(body), "series"))[1] == 400
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
  end
end
