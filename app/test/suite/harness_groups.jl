# ── Downstream harness, phase 4: comparing groups of mice against a planted condition effect ─────────
#
# docs/todo/SYNTHETIC_AUDIT_VERDICT.md section 11. Same entry point as phases 1–3 (a stub image and the
# points import), one still per mouse: 12 mice, 6 ctrl and 6 drug, 60 cells each (`plant_mice`). Marker 1
# is twice as bright in the drug mice; marker 2 differs only from mouse to mouse. Against that:
#   1. The board's group comparison with the mouse as the replicate — one point per mouse, the mean of
#      its own cells, and the planted effect is significant on 6 against 6;
#   2. Planted null — marker 2 between two halves of the mice (each mouse whole): not significant per
#      mouse; with cells as replicates the same data come out "significant", and the stats say why;
#   3. Invariances — swapping the condition labels swaps the groups and keeps p; a second image of one
#      mouse leaves that mouse one point and its mean unchanged when the replicate is the mouse;
#   4. Claim checks over the set — the replicate count, a second image of a mouse, too few mice, and the
#      confounds a planted effect can't be told apart from (an imaging date, a pixel size).
#   5. Cohort QC — over five movies of planted walkers, the one with a wrong frame interval is the
#      mean-speed outlier, and nothing is flagged without it.

function _grp_set(imgs)                                  # the claim checks read a set; a subset of one
    s = CciaSet(; dir = mktempdir())
    for img in imgs
        push!(s._images, img); push!(s.image_uids, img.uid)
    end
    s
end

@testset "harness phase 4 — groups of mice, a planted effect and its nulls" begin
    proj = create_project!(name = "harness4")
    set  = add_set!(proj; name = "s1"); save!(proj)
    mice = plant_mice(11)
    harness_install_plugin!()
    try
        function mouse_image(k, m; name = "M$k", mouse = "M$k")
            img = harness_image!(set; name = name, sx = 0.5, sy = 0.5, dt_s = 30, n_frames = 1)
            img.attr["Cond"] = m.cond; img.attr["Mouse"] = mouse
            img.attr["Split"] = isodd(k) ? "X" : "Y"            # each mouse whole, conditions mixed
            save!(img)
            harness_marker_cells!(img, (; xy = m.xy, kind = fill(:A, size(m.M, 1)), M = m.M), "pts")
            img
        end
        imgs = [mouse_image(k, m) for (k, m) in enumerate(mice)]
        uids = [i.uid for i in imgs]
        summary(ims, measure, group; per_mouse = true, amap = image_attr_groups(ims, [i.uid for i in ims], [group])) =
            plot_summary_data(ims, [i.uid for i in ims], "flow", ["root"], "boxplot"; value_name = "pts", measure = measure,
                              stat_unit = per_mouse ? :image : :individual, attr_map = amap,
                              unit_map = per_mouse ? design_replicates(ims, [i.uid for i in ims], ["Mouse"]) : nothing,
                              stats_enabled = true, raw_points = true)
        series(r, g) = only(s for s in r["series"] if s["uID"] == g)
        codes(r) = [f["code"] for f in r["comparisons"]["findings"]]
        # each mouse's point by definition: the mean of its own cells' planted values
        want(cond, j) = sort([sum(m.M[:, j]) / size(m.M, 1) for m in mice if m.cond == cond])

        # ── 1. The planted effect, the mouse as the replicate ──────────────────────────────────────
        r = summary(imgs, "m01", "Cond")
        @test r["comparisons"]["n"] == [6, 6]
        # fails if a point pools another mouse's cells, or a cell lands in the wrong group
        @test sort(series(r, "ctrl")["points"]) ≈ want("ctrl", 1)
        @test sort(series(r, "drug")["points"]) ≈ want("drug", 1)
        @test r["comparisons"]["pValue"] < 0.05
        @test 1.5 < r["comparisons"]["means"][2] / r["comparisons"]["means"][1] < 2.7   # planted ×2
        @test !("stats.cells_as_replicates" in codes(r))

        # ── 2. Planted null: no effect on marker 2, mice split in two halves ───────────────────────
        rn = summary(imgs, "m02", "Split")
        @test rn["comparisons"]["n"] == [6, 6]
        @test rn["comparisons"]["pValue"] > 0.05
        # the same data, every cell a replicate: 360 against 360 makes the mouse-to-mouse spread look like
        # a difference — the stats have to say the test counts cells
        rc = summary(imgs, "m02", "Split"; per_mouse = false)
        @test rc["comparisons"]["n"] == [360, 360]
        @test rc["comparisons"]["pValue"] < rn["comparisons"]["pValue"]
        @test "stats.cells_as_replicates" in codes(rc)

        # ── 3. Invariances ─────────────────────────────────────────────────────────────────────────
        swapped = Dict(u => (g == "ctrl" ? "drug" : "ctrl") for (u, g) in image_attr_groups(imgs, uids, ["Cond"]))
        rs = summary(imgs, "m01", "Cond"; amap = swapped)
        @test sort(series(rs, "drug")["points"]) ≈ want("ctrl", 1)
        @test rs["comparisons"]["pValue"] ≈ r["comparisons"]["pValue"]
        # a second image of mouse 1, the same cells: still six ctrl mice, the same points
        dup = mouse_image(1, mice[1]; name = "M1-b", mouse = "M1")
        imgs2 = vcat(imgs, dup)
        rd = summary(imgs2, "m01", "Cond")
        @test rd["comparisons"]["n"] == [6, 6]
        @test sort(series(rd, "ctrl")["points"]) ≈ want("ctrl", 1)
        # with the image as the replicate the mouse counts twice
        @test summary(imgs2, "m01", "Cond"; per_mouse = false, amap = image_attr_groups(imgs2, [i.uid for i in imgs2], ["Cond"]))["comparisons"]["n"] == [360 + 60, 360]

        # ── 4. Claim checks over the set ───────────────────────────────────────────────────────────
        claim(ims) = claim_checks(ClaimScope(_grp_set(ims), ["pts/root"], "m01"; unit_attrs = ["Mouse"], group_attrs = ["Cond"]))
        found(c, code) = filter(f -> f["code"] == code, c["findings"])
        c = claim(imgs)
        @test only(found(c, "claim.unit_count"))["detail"]["evidence"]["n"] == 6
        @test isempty(found(c, "claim.group_confounded")) && isempty(found(c, "claim.confounded"))
        @test !isempty(found(claim(imgs2), "claim.images_per_unit"))
        # three mice a group: the rank test can't reach 0.05 whatever the data
        few = vcat(imgs[1:3], imgs[7:9])
        @test !isempty(found(claim(few), "claim.few_units"))
        @test "stats.few_replicates" in codes(summary(few, "m01", "Cond"))
        # every drug mouse imaged on another day: the planted effect can't be told from the date
        for img in imgs; img.attr["Date"] = img.attr["Cond"] == "drug" ? "d2" : "d1"; end
        cd = claim_checks(ClaimScope(_grp_set(imgs), ["pts/root"], "m01"; unit_attrs = ["Mouse"], group_attrs = ["Cond"]))
        @test any(f -> f["detail"]["evidence"]["attr"] == "Date", found(cd, "claim.group_confounded"))
        for (k, img) in enumerate(imgs); img.attr["Date"] = isodd(k) ? "d1" : "d2"; end     # both days hold both
        @test isempty(found(claim(imgs), "claim.group_confounded"))
        # every drug image at another pixel size: a variable that splits the groups
        for img in imgs; img.attr["Cond"] == "drug" && (img.meta["PhysicalSizeX"] = img.meta["PhysicalSizeY"] = 0.4); end
        @test !isempty(found(claim(imgs), "claim.confounded"))

        # ── 5. Cohort QC over a set of movies ──────────────────────────────────────────────────────
        # Five movies of the same planted walkers (other seeds), one with its frame interval recorded as
        # 60 s instead of 30: every speed on it halves. The cohort check has to single out that movie on
        # mean speed, and say nothing when it is left out.
        movies = add_set!(proj; name = "movies"); save!(proj)
        mv = map(1:5) do k
            img = harness_image!(movies; name = "mv$k", sx = 0.5, sy = 0.5, dt_s = k == 3 ? 60 : 30, n_frames = 40)
            harness_import_and_measure!(img, plant_field(20 + k; n_frames = 40, dt_min = 0.5), "pts")
            img
        end
        speed(s) = cohort_qc(s, "tracking.track_measures", "pts", ["meanSpeed"])["metrics"]["meanSpeed"]["outliers"]
        @test collect(keys(speed(movies))) == [mv[3].uid]
        @test isempty(speed(_grp_set(mv[[1, 2, 4, 5]])))
    finally
        harness_remove_plugin!()
    end
end
