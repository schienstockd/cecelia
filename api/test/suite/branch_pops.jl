# Branch (skeleton) populations reachable from the routes the UI reads — `/api/gating/channels`,
# `/api/gating/pop-tree` and `/api/plots/populations` with `popType=branch` / `accepts=branch` — and the
# parent/child hierarchy the branching task gives its branch-type pops.
#
# Before this, all three enumerated `label_props` value_names only, so a skeleton with no cell table
# (`SHG`, the usual case) was never listed, and `_resolve_vn` silently swapped a requested `SHG` for the
# active CELL segmentation. Fixture: the testpr image KDIeEm (cell table `B`) plus `skel__branch.h5ad`
# (the real branching writer's output, `make_skeleton_fixture.py`) installed as the skeleton `SHG`.

@testset "API: branch populations — channels, pop tree and picker reach the skeleton table" begin
  skel = api_fixture("testpr", "1", "KDIeEm", "labelProps", "skel__branch.h5ad")
  if !api_have_fixture(api_fixture("testpr")) || !api_have_fixture(skel)
    @test_skip "testpr / skel__branch fixture missing"
  else
    dir = mktempdir()
    cp(api_fixture("testpr"), joinpath(dir, "testpr"))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        img = Cecelia.init_object("testpr", "KDIeEm")
        cp(joinpath(img_label_props_dir(img), "skel__branch.h5ad"), img_branch_props_path(img, "SHG"))
        @test "SHG" in img_branch_value_names(img)
        @test !haskey(img.label_props, "SHG")              # a skeleton with no cell table — the point

        # the task's pops: a parent named after the skeleton, one child per branch type present
        created = Cecelia._ensure_branch_type_pops!(img, "SHG", [1, 2])
        @test created == ["/SHG/endpoint-to-junction", "/SHG/junction-to-junction"]
        m = load_pop_tree(img; value_name = "SHG", pop_type = "branch")
        @test has_pop(m, "/SHG") && m.pops["/SHG"].filter_measure === nothing   # every branch
        @test m.pops["/SHG/endpoint-to-junction"].filter_values == 1

        # ── channels: the branch table's columns, incl. the per-branch channel mean ──
        q = "projectUid=testpr&imageUid=KDIeEm"
        ch(extra) = JSON3.read(api_gating_channels(HTTP.Request("GET", "/x?$q&$extra"))[2])
        b = ch("valueName=SHG&popType=branch")
        @test String(b.valueName) == "SHG" && String(b.popType) == "branch"
        @test "branch-distance" in String.(b.columns)
        @test "mean_intensity_0" in String.(b.columns)
        @test String.(b.channels) == ["mean_intensity_0"]
        @test !isempty(b.channelNames)                      # labelled by the image's channel names
        @test "SHG" in String.(b.valueNames) && !("B" in String.(b.valueNames))   # skeletons, not cells
        # a blank/stale valueName under popType=branch resolves to a skeleton, never to the cell table
        @test String(ch("popType=branch").valueName) == "SHG"
        @test String(ch("valueName=B&popType=branch").valueName) == "SHG"
        # cell gating is untouched: SHG has no cell table, so the cell rule still falls back to B
        f = ch("valueName=SHG&popType=flow")
        @test String(f.valueName) == "B" && !("branch-distance" in String.(f.columns))

        # ── pop tree: the hierarchy reaches the client under the requested skeleton ──
        t = JSON3.read(api_gating_pop_tree(HTTP.Request("GET", "/x?$q&valueName=SHG&popType=branch"))[2])
        top = t.tree.populations
        @test length(top) == 1 && String(top[1].name) == "SHG"
        @test sort(String[String(c.name) for c in top[1].children]) ==
              ["endpoint-to-junction", "junction-to-junction"]

        # ── picker: a branch-accepting popSelection lists the skeleton; cell pickers do not ──
        pops(extra) = JSON3.read(api_plot_populations(HTTP.Request("GET", "/x?$q&$extra"))[2])
        acc = pops("accepts=branch")
        shg = only(g for g in acc if String(g.valueName) == "SHG")
        @test sort(String[String(p.path) for p in shg.populations]) ==
              ["/SHG", "/SHG/endpoint-to-junction", "/SHG/junction-to-junction"]
        @test all(p -> String(p.granularity) == "branch" && String(p.popType) == "branch", shg.populations)
        # accepting cells AND branches: no bogus "all cells" row on the skeleton
        mixed = pops("accepts=live,branch")
        @test !any(p -> String(p.path) == "/", only(g for g in mixed if String(g.valueName) == "SHG").populations)
        @test any(p -> String(p.path) == "/", only(g for g in mixed if String(g.valueName) == "B").populations)
        @test !any(g -> String(g.valueName) == "SHG", pops("accepts=live"))
        # the summary canvas's legacy path (one pop type) — what a branch plot panel asks
        leg = pops("popType=branch&granularity=cell")
        @test any(g -> String(g.valueName) == "SHG" && length(g.populations) == 3, leg)

        # the board / Kiwi validator accepts exactly what the picker lists — the branch pops included
        bproj = CciaProject(; uid = "bspP", name = "bsp"); bproj.root = mktempdir()
        bset = CciaSet(; uid = "bspS", dir = mktempdir())
        push!(bproj._sets, bset); push!(bproj.set_uids, bset.uid)
        push!(bset._images, img); push!(bset.image_uids, img.uid)
        bsp = Cecelia.board_spec_populations(bproj)
        @test get(bsp, "SHG/SHG/endpoint-to-junction", String[]) == ["branch"]
        @test !haskey(bsp, "SHG/")                         # no cell vocabulary on a skeleton

        # ── re-run: idempotent, and a pre-hierarchy root-level auto pop moves under the parent ──
        add_pop!(m, "isolated-cycle"; parent = ROOT, filter_measure = "branch-type", filter_fun = "eq",
                 filter_values = 3)
        add_pop!(m, "mine"; parent = ROOT, filter_measure = "branch-distance", filter_fun = "gt",
                 filter_values = 5)
        save_pop_tree!(m, img)
        Cecelia._ensure_branch_type_pops!(img, "SHG", [1, 2, 3])
        m2 = load_pop_tree(img; value_name = "SHG", pop_type = "branch")
        @test !has_pop(m2, "/isolated-cycle") && has_pop(m2, "/SHG/isolated-cycle")
        @test has_pop(m2, "/mine")                          # a user's own root pop is never touched
        @test count(k -> startswith(k, "/SHG/"), keys(m2.pops)) == 3

        # ── the plot read itself: pop_df over the branch hierarchy, with the intensity column ──
        bdf(pop) = pop_df(img, "branch", ["SHG" * pop]; value_name = "SHG",
                          pop_cols = ["mean_intensity_0", "branch-type"])
        @test size(bdf("/SHG"), 1) == 6                    # the parent: every branch, 3 × 2 timepoints
        # … returned under channel 0's name, as `pop_df` does for a cell table
        @test sort(unique(bdf("/SHG/endpoint-to-junction")[!, first(Cecelia.channel_names(img))])) == [12.0, 21.0, 30.0]
        @test size(bdf("/SHG/junction-to-junction"), 1) == 0   # a T-junction has no such branch

        # ── the Analysis board's Cell properties panel on branches (`popType=branch`) ──
        r = _post(api_plot_data, Dict("projectUid" => "testpr", "imageUid" => "KDIeEm", "popType" => "branch",
                                      "granularity" => "cell", "chartType" => "boxplot",
                                      "measure" => "mean_intensity_0",
                                      "series" => [Dict("valueName" => "SHG", "pop" => "/SHG/endpoint-to-junction")]))
        @test r[1] == 200
        # channel 0 is x + 1 (make_skeleton_fixture.py): the stub (x = 20) reads 21, the bar's halves
        # (x 2…20, 20…38) 12 and 30 — over 2 timepoints, n = 6, median 21
        sr = only(JSON3.read(r[2]).series)
        @test sr.n == 6 && sr.median == 21.0 && sr.lower == 12.0 && sr.upper == 30.0
        # the legacy single-image form (`valueName` + `pops`) resolves SHG as a skeleton, not as `B`
        r2 = _post(api_plot_data, Dict("projectUid" => "testpr", "imageUid" => "KDIeEm", "popType" => "branch",
                                       "granularity" => "cell", "chartType" => "boxplot",
                                       "measure" => "mean_intensity_0", "valueName" => "SHG",
                                       "pops" => ["/SHG/endpoint-to-junction"]))
        @test r2[1] == 200 && only(JSON3.read(r2[2]).series).n == 6
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
  end
end
