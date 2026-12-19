# ── add_analysis_board: the population family a board slot is written with ────────────────────────
# A gate or filter pop is STORED as `flow`. `live` reads the same flow file (pop_tree_type("live") ==
# "flow") but evaluates it per TRACK, so it only has data on a tracked segmentation. The board
# expander used to tag every flow pop `live` (first family it was found under), so a
# population_summary of an UNTRACKED segmentation's gate was written as `popType: "live"` /
# `live::dcs/...` and the plot failed with `column name "pop" not found` (issue #2945).
@testset "board spec — a gate keeps its stored family; live only on a tracked segmentation" begin
    fx = fixture_for(:cells, :tracked)
    td = mktempdir(); mkpath(joinpath(td, "labelProps"))
    cp(fixture_table(fx), joinpath(td, "labelProps", "T.h5ad"))
    img = CciaImage(; uid = "bspT1", dir = td)
    # T is the fixture's tracked table; D is a registered segmentation with no tracks (no table yet —
    # `is_tracked` is false, exactly the not-yet-tracked case)
    img.label_props = Dict{String,Any}("T" => "T.h5ad", "D" => "D.h5ad", "_active" => "T")
    @test is_tracked(img; value_name = "T") && !is_tracked(img; value_name = "D")
    for vn in ("T", "D")
        m = PopulationTree(pop_type = "flow", value_name = vn)
        add_pop!(m, "big"; filter_measure = "area", filter_fun = "gt", filter_values = 0)
        save_pop_tree!(m, img)
    end
    proj = CciaProject(; uid = "bspP", name = "bsp"); proj.root = mktempdir()
    s = CciaSet(; uid = "bspS", dir = mktempdir())
    push!(proj._sets, s); push!(proj.set_uids, s.uid)
    push!(s._images, img); push!(s.image_uids, img.uid)

    function slot(pops; pt = "")
        d = Dict{String,Any}("plot" => "population_summary", "pops" => pops)
        isempty(pt) || (d["popType"] = pt)
        expand_board(proj, "b", [d])["contents"][1]["state"]
    end
    # the untracked segmentation's filter pop: flow, as stored — never live
    d = slot(["D/big"])
    @test d["popType"] == "flow"
    @test d["sel"] == ["flow::D/big"]
    # the tracked one's gate is flow too: population_summary's first offered family reaches it
    @test slot(["T/big"])["sel"] == ["flow::T/big"]
    # both in ONE slot: one family reaches both (used to be live + flow → refused, or live on D)
    both = slot(["T/big", "D/big"])
    @test both["popType"] == "flow" && both["sel"] == ["flow::T/big", "flow::D/big"]
    # a tracked segmentation can still be asked for per track, by name…
    @test slot(["T/big"]; pt = "live")["sel"] == ["live::T/big"]
    # …and its derived `_tracked` (live only) still derives live, with the gate beside it as live
    mix = slot(["T/big/_tracked", "T/big"])
    @test mix["popType"] == "live" && mix["sel"] == ["live::T/big/_tracked", "live::T/big"]
    # an untracked segmentation has no per-track data: live is refused (422), not written blank
    @test_throws BoardSpecError slot(["D/big"]; pt = "live")
    # a track plot draws the tracked gate as live; the untracked one is refused
    tm(pops) = expand_board(proj, "t", [Dict{String,Any}("plot" => "track_measures", "pops" => pops)])
    @test tm(["T/big"])["contents"][1]["state"]["sel"] == ["live::T/big"]
    @test_throws BoardSpecError tm(["D/big"])

    # The summary canvas's series picker agrees with the validator (#2950): at TRACK granularity `live`
    # is per track, so the untracked D lists no live gate while the tracked T still does; at CELL
    # granularity `live` is the cell-gate token and D's gate stays listed.
    names_for = im -> versioned_keys(im.label_props)
    load = (im, vn, pt) -> load_pop_tree(im; value_name = vn, pop_type = pt)
    live_paths(groups, vn) = [p.path for g in groups if g.value_name == vn
                              for p in g.populations if p.pop_type == "live"]
    trk = plot_population_groups([img], names_for, live_where_tracked(load),
                                 plot_pop_types("live", "track"))
    @test "/big" in live_paths(trk, "T")
    @test !("/big" in live_paths(trk, "D"))   # (a derived `/_tracked` is `derived_ok`'s call, not this one)
    cell = plot_population_groups([img], names_for, load, plot_pop_types("live", "cell"))
    @test "/big" in live_paths(cell, "D")
    # the wrapper leaves every other pop type alone, tracked or not
    @test live_where_tracked(load)(img, "D", "flow") !== nothing
    rm(td; recursive = true)
end
