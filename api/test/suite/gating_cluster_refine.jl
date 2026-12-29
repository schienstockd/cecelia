# Refine runs — gating with clustering (docs/todo/CLUSTER_REFINE_PLAN.md). A coarse run's cluster
# population is clustered again on its own; that run records what it refines, its populations land under
# the source population, and it reads stale once the source changes.
#
# The cell-table fixture has no cell clustering, so the test writes two through the obs writer:
# `clusters.coarse` (label mod 5, every cell) and `clusters.fine` (label mod 3, only the cells of the
# source population "Lymph" = coarse clusters 1 and 2; NaN elsewhere — what a restricted run writes).

@testset "API: refine run — lineage, nested populations, staleness" begin
  fx = fixture_for(:cells)
  if fx === nothing
    @test_skip "cell-table fixture missing"
  else
    dir = mktempdir()
    cp(fx.project, joinpath(dir, basename(fx.project)))
    puid, uid, vn = basename(fx.project), fx.uid, fx.value_name
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    empty!(_GATING_HISTORY)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        a = Cecelia.init_object(puid, uid)
        p = img_label_props_path(a, vn)
        labs = (label_props(p) |> select_cols(["label"]) |> as_df)[!, "label"]
        coarse = Float64[mod(l, 5) for l in labs]
        in_lymph = [c in (1.0, 2.0) for c in coarse]
        fine = [in_lymph[i] ? Float64(mod(labs[i], 3)) : NaN for i in eachindex(labs)]
        label_props(p) |> add_obs(Cecelia.DataFrames.DataFrame("label" => labs,
            "clusters.coarse" => coarse, "clusters.fine" => fine)) |> save!
        at1 = "2026-11-24T10:00:00.000"
        record_coarse!(at) = Cecelia._write_clust_features!(p, "coarse", String["mean_intensity_0"], [uid];
                                                            at = at, params = Dict("resolution" => 0.5))

        record_coarse!(at1)
        base = Dict{String,Any}("projectUid" => puid, "imageUid" => uid, "valueName" => vn, "popType" => "clust")
        claude(obj) = handle_http(HTTP.Request("POST", "/api/gating/pop/add-cluster-pops", ["X-Cecelia-Client" => "claude"]),
                                  Vector{UInt8}(JSON3.write(merge(base, obj))))
        gui(f, obj) = _post(f, merge(base, obj))
        clustmap() = load_pop_tree(a; value_name = vn, pop_type = "clust")
        runs() = JSON3.read(api_gating_channels(HTTP.Request("GET",
            "/x?projectUid=$puid&imageUid=$uid&valueName=$vn&popType=clust"))[2]).clusterRuns

        # the coarse level: "Lymph" = clusters 1 + 2, at the root
        @test claude(Dict("run" => "coarse", "groups" => [Dict("name" => "Lymph", "clusters" => [1, 2])]))[1] == 200
        @test haskey(clustmap().pops, "/Lymph")

        # what a run over the population refines: one cluster population → its run + clusters + stamp;
        # anything else → nothing (a plain restricted run)
        src = refine_source([a], ["$vn/Lymph"])
        @test src == Dict{String,Any}("pop" => "/Lymph", "run" => "coarse", "clusters" => [1, 2], "runAt" => at1)
        @test refine_source([a], ["$vn/Lymph", "$vn/other"]) === nothing
        @test refine_source([a], ["$vn/root"]) === nothing
        @test refine_source([a], String[]) === nothing
        @test refine_source([a], ["$vn/Lymph"]; value_name = vn) == src                 # per segment
        @test refine_source([a], ["$vn/Lymph"]; value_name = "elsewhere") === nothing

        # the refine run records its lineage + params; the coarse run has params, no lineage
        Cecelia._write_clust_features!(p, "fine", String["mean_intensity_0"], [uid];
                                       at = "2026-11-24T11:00:00.000", params = Dict("resolution" => 2.0), refines = src)
        r = runs()
        @test r[:fine].params.resolution == 2.0 && r[:coarse].params.resolution == 0.5
        @test String(r[:fine].refines.pop) == "/Lymph" && String(r[:fine].refines.run) == "coarse"
        @test !haskey(r[:fine], :stale) && !haskey(r[:coarse], :refines)
        # …and the observer's cluster summary reads the same lineage
        lin = Cecelia._cluster_runs_lineage([a])
        @test lin["fine"]["refines"] == Dict{String,Any}("pop" => "/Lymph", "run" => "coarse")
        @test lin["fine"]["params"]["resolution"] == 2.0 && !haskey(lin["coarse"], "refines")

        # its populations go under the source: Claude's grouping and the GUI's add with no parent;
        # an explicit parent still wins
        st, body = claude(Dict("run" => "fine", "groups" => [Dict("name" => "T", "clusters" => [0])]))
        @test st == 200
        res = JSON3.read(body)
        @test String(res.populations[1].path) == "/Lymph/T"
        @test res.populations[1].count == count(i -> in_lymph[i] && fine[i] == 0.0, eachindex(labs))
        @test gui(api_gating_pop_add, Dict("name" => "B", "filter" => Dict("measure" => "clusters.fine",
                  "fun" => "in", "values" => [1])))[1] == 200
        @test gui(api_gating_pop_add, Dict("name" => "Loose", "parent" => "root", "filter" => Dict(
                  "measure" => "clusters.fine", "fun" => "in", "values" => [])))[1] == 200
        @test gui(api_gating_pop_add, Dict("name" => "Other", "filter" => Dict("measure" => "clusters.coarse",
                  "fun" => "in", "values" => [3])))[1] == 200
        @test Set(keys(clustmap().pops)) == Set(["/Lymph", "/Lymph/T", "/Lymph/B", "/Loose", "/Other"])

        # stale once the source changes: other clusters picked, its run re-run, its run deleted
        @test gui(api_gating_pop_update, Dict("path" => "/Lymph", "filter" => Dict("values" => [1])))[1] == 200
        @test occursin("other clusters", String(runs()[:fine].stale))
        @test gui(api_gating_pop_update, Dict("path" => "/Lymph", "filter" => Dict("values" => [1, 2])))[1] == 200
        @test !haskey(runs()[:fine], :stale)
        record_coarse!("2026-11-24T12:00:00.000")
        @test occursin("re-run", String(runs()[:fine].stale))
        @test occursin("re-run", Cecelia._cluster_runs_lineage([a])["fine"]["stale"])
        Cecelia.drop_props_sidecar_keys!(Cecelia._clustfeatures_path(p), Cecelia._clustfeatures_raw(p), ["clusters.coarse"])
        @test occursin("no longer exists", String(runs()[:fine].stale))
        # …and a source population that is gone
        record_coarse!(at1)
        @test _post(api_gating_pop_delete, merge(base, Dict{String,Any}("path" => "/Lymph")))[1] == 200
        @test occursin("no longer exists", String(runs()[:fine].stale))
        # an add with no parent on an image without the source refuses, rather than land at the root out
        # of step with the run's other images (the GUI replays one add to each); Claude's grouping too
        @test gui(api_gating_pop_add, Dict("name" => "Late", "filter" => Dict("measure" => "clusters.fine",
                  "fun" => "in", "values" => [])))[1] == 404
        @test claude(Dict("run" => "fine", "groups" => [Dict("name" => "Late", "clusters" => [2])]))[1] == 404
        @test !haskey(clustmap().pops, "/Late")
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        empty!(_GATING_HISTORY)
    end
  end
end

# The manager builds a compound cluster population in two steps: `pop/add` with condition 1, then
# `pop/update` adding a second `clusters.*` condition. That edit stamps the run it newly reads, so a
# re-run of the SECOND run shows the population stale — and adding it never clears a warning that
# already stands on condition 1's run.
@testset "API: pop/update — a cluster condition added later is stamped, its re-run shows stale" begin
  fx = fixture_for(:cells)
  if fx === nothing
    @test_skip "cell-table fixture missing"
  else
    dir = mktempdir()
    cp(fx.project, joinpath(dir, basename(fx.project)))
    puid, uid, vn = basename(fx.project), fx.uid, fx.value_name
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    empty!(_GATING_HISTORY)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        a = Cecelia.init_object(puid, uid)
        p = img_label_props_path(a, vn)
        labs = (label_props(p) |> select_cols(["label"]) |> as_df)[!, "label"]
        label_props(p) |> add_obs(Cecelia.DataFrames.DataFrame("label" => labs,
            "clusters.ra" => Float64[mod(l, 5) for l in labs], "clusters.rb" => Float64[mod(l, 3) for l in labs])) |> save!
        run!(s, at) = Cecelia._write_clust_features!(p, s, String["mean_intensity_0"], [uid]; at = at)
        run!("ra", "2026-11-24T10:00:00.000"); run!("rb", "2026-11-24T11:00:00.000")
        base = Dict{String,Any}("projectUid" => puid, "imageUid" => uid, "valueName" => vn, "popType" => "clust")
        gui(f, obj) = _post(f, merge(base, obj))
        stale() = cluster_pop_stale_in(load_pop_tree(a; value_name = vn, pop_type = "clust"), "/AB", a)
        cond(s, v) = Dict("measure" => "clusters.$s", "fun" => "in", "values" => [v])

        @test gui(api_gating_pop_add, Dict("name" => "AB", "filter" => cond("ra", 1)))[1] == 200
        @test gui(api_gating_pop_update, Dict("path" => "/AB",
                  "filter" => Dict("conditions" => [cond("ra", 1), cond("rb", 2)])))[1] == 200
        @test stale() === nothing
        # a plot of the population says so too: every request form, single image and set, an export's rows
        # and a population built on it; never one of a population whose picks are current
        @test gui(api_gating_pop_add, Dict("name" => "A", "filter" => cond("ra", 2)))[1] == 200
        @test gui(api_gating_pop_add, Dict("name" => "not AB", "boolean" => Dict("op" => "not", "pops" => ["/AB"])))[1] == 200
        plotted(extra) = begin
            st, body = _post(api_plot_data, merge(Dict{String,Any}("projectUid" => puid, "popType" => "clust",
                "chartType" => "boxplot", "measure" => "area"), extra))
            @test st == 200
            r = JSON3.read(body, Dict{String,Any})
            get(r, "stalePops", nothing)
        end
        image = Dict("imageUid" => uid)
        series(ps...) = Dict("series" => [Dict("valueName" => vn, "pop" => p) for p in ps])
        bare(ps...) = Dict("valueName" => vn, "pops" => collect(ps))
        # across images, as the route calls it for a set
        pooled(series::Bool, ps...) = get(series ?
            plot_summary_data([a], [uid], "clust", [(vn, p) for p in ps], "boxplot"; measure = "area") :
            plot_summary_data([a], [uid], "clust", collect(ps), "boxplot"; measure = "area", value_name = vn), "stalePops", nothing)
        @test all(f -> plotted(merge(image, f("/AB", "/A"))) === nothing, (series, bare))
        @test all(s -> pooled(s, "/AB", "/A") === nothing, (true, false))
        run!("rb", "2026-11-25T09:00:00.000")                        # the second condition's run re-runs
        ab = Dict("pops" => ["$(vn)/AB"], "images" => [uid])
        for form in (series, bare)
            @test plotted(merge(image, form("/AB", "/A"))) == ab && plotted(merge(image, form("/A"))) === nothing
        end
        for s in (true, false)
            @test pooled(s, "/AB", "/A") == ab && pooled(s, "/A") === nothing
        end
        @test plotted(merge(image, series("/not AB"), Dict("raw" => true)))["pops"] == ["$(vn)/not AB"]
        @test edge_profile_data([a], [uid], "clust", [(vn, "/AB"), (vn, "/A")]; measure = "area", band_width = 10)["stalePops"] == ab
        # the population each count is divided by counts the same old clusters
        @test plotted(merge(image, series("/A"), Dict("measure" => nothing,
                      "perPop" => Dict("valueName" => vn, "pop" => "/AB"))))["pops"] == ["$(vn)/AB"]
        @test occursin("clustering run rb was re-run", something(stale(), ""))
        @test gui(api_gating_pop_update, Dict("path" => "/AB", "runChecked" => true))[1] == 200
        @test stale() === nothing
        # condition 1's run re-runs; a later edit of condition 2 keeps that warning
        run!("ra", "2026-11-26T09:00:00.000")
        @test gui(api_gating_pop_update, Dict("path" => "/AB",
                  "filter" => Dict("conditions" => [cond("ra", 1), cond("rb", 1)])))[1] == 200
        @test occursin("clustering run ra was re-run", something(stale(), ""))
        # a reorder makes run rb condition 1 — no run's ids re-picked, so run ra's warning still stands
        @test gui(api_gating_pop_update, Dict("path" => "/AB",
                  "filter" => Dict("conditions" => [cond("rb", 1), cond("ra", 1)])))[1] == 200
        @test occursin("clustering run ra was re-run", something(stale(), ""))

        # Claude's regroup (`set-cluster-pops`) re-picks ONE run's ids: a compound pop's other run keeps its
        # stamp, so a warning standing on it is not cleared by the regroup
        claude(route, obj) = handle_http(HTTP.Request("POST", "/api/gating/pop/$route", ["X-Cecelia-Client" => "claude"]),
                                         Vector{UInt8}(JSON3.write(merge(base, obj))))
        @test claude("add-cluster-pops", Dict("run" => "ra", "groups" => [Dict("name" => "CD", "clusters" => [3])]))[1] == 200
        @test claude("update", Dict("path" => "/CD",
                     "filter" => Dict("conditions" => [cond("ra", 3), cond("rb", 2)])))[1] == 200
        staleCD() = cluster_pop_stale_in(load_pop_tree(a; value_name = vn, pop_type = "clust"), "/CD", a)
        @test staleCD() === nothing
        run!("rb", "2026-11-27T09:00:00.000")
        @test occursin("clustering run rb was re-run", something(staleCD(), ""))
        st, b = claude("set-cluster-pops", Dict("run" => "ra", "groups" => [Dict("path" => "/CD", "clusters" => [3, 4])]))
        @test st == 200
        @test occursin("clustering run rb was re-run", something(staleCD(), ""))
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        empty!(_GATING_HISTORY)
    end
  end
end
