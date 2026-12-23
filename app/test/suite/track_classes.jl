# Track class (docs/todo/TRACK_SUBPOP_GATING_PLAN.md P5, Decision 5): each track's fraction of cells in
# each sub-population, and the one sub-population above the threshold — strictly — else mixed. Expected
# values below come from that definition, worked by hand, not from the code's output.

@testset "track_class_table — the definition" begin
    T, F = true, false
    # one track per case; member vectors over the cells in order
    tc(ids, ms, kids; th = 0.5) = track_class_table(ids, ms, kids; threshold = th)

    # TTTFT → A at 4/5 = 0.8
    r = tc(fill(1, 5), [[T, T, T, F, T]], ["/p/A"])
    @test r.class == ["/p/A"] && r[1, "frac./p/A"] ≈ 0.8 && r.num_cells == [5]
    # TTFF → 0.5 is not above 0.5 → mixed
    @test tc(fill(1, 4), [[T, T, F, F]], ["/p/A"]).class == [Cecelia.TRACK_CLASS_MIXED]
    # …but above a 0.4 threshold
    @test tc(fill(1, 4), [[T, T, F, F]], ["/p/A"]; th = 0.4).class == ["/p/A"]
    # a cell outside every child counts against purity: A 2/4, B 1/4, one nowhere → mixed
    r = tc(fill(1, 4), [[T, T, F, F], [F, F, T, F]], ["/p/A", "/p/B"])
    @test r.class == [Cecelia.TRACK_CLASS_MIXED] && r[1, "frac./p/B"] ≈ 0.25
    # a tie is mixed even at a low threshold: A 2/4, B 2/4
    @test tc(fill(1, 4), [[T, T, F, F], [F, F, T, T]], ["/p/A", "/p/B"]; th = 0.1).class == [Cecelia.TRACK_CLASS_MIXED]
    # overlapping children are each counted: A 3/3 and B 2/3 → A
    r = tc(fill(1, 3), [[T, T, T], [T, T, F]], ["/p/A", "/p/B"])
    @test r.class == ["/p/A"] && r[1, "frac./p/B"] ≈ 2 / 3
    # a merge (two cells of the track in one frame) is two cells: B 3/5 → B
    @test tc(fill(1, 5), [[T, T, F, F, F], [F, F, T, T, T]], ["/p/A", "/p/B"]).class == ["/p/B"]
    # several tracks, unsorted input → one sorted row each
    r = tc([7, 3, 7, 3, 3], [[T, F, T, T, T]], ["/p/A"])
    @test r.track_id == [3, 7] && r.num_cells == [3, 2] && r.class == ["/p/A", "/p/A"] && r[1, "frac./p/A"] ≈ 2 / 3
    # no children → every track mixed
    @test tc([1, 1], Vector{Bool}[], String[]).class == [Cecelia.TRACK_CLASS_MIXED]
end

@testset "is_track_id — what names a track" begin
    # btrack numbers tracks from 1; an untracked cell reads NaN in the table and -1 on the overlays route
    @test Cecelia.is_track_id(1) && Cecelia.is_track_id(3.0)
    @test !any(Cecelia.is_track_id, (0, 0.0, -1, -1.0, NaN, Inf, -Inf, missing, nothing, "3"))
end

@testset "track_pop_fractions — the definition, on a hand table" begin
    # the table `pop_df(…; unique_labels = false)` gives: a ROOT row per cell, a `/p/A` row per cell in A
    R = Cecelia.ROOT; A = "/p/A"
    tbl(rows) = DataFrame(pop = String[r[1] for r in rows], label = Int[r[2] for r in rows],
                          track_id = Float64[r[3] for r in rows])
    # one tracked cell (a one-row table): not in A → 0 of 1; in A → 1 of 1
    @test track_pop_fractions(tbl([(R, 1, 4.0)]), A) == Dict(4 => 0.0)
    @test track_pop_fractions(tbl([(R, 1, 4.0), (A, 1, 4.0)]), A) == Dict(4 => 1.0)
    # track 7 = cells 1–3, two in A → 2/3; cells 4–6 (NaN, 0, -1) are on no track, in A or not
    fr = track_pop_fractions(tbl([(R, 1, 7.0), (R, 2, 7.0), (R, 3, 7.0), (R, 4, NaN), (R, 5, 0.0), (R, 6, -1.0),
                                  (A, 1, 7.0), (A, 3, 7.0), (A, 4, NaN), (A, 5, 0.0), (A, 6, -1.0)]), A)
    @test collect(keys(fr)) == [7] && fr[7] ≈ 2 / 3
    @test isempty(track_pop_fractions(tbl(Tuple{String,Int,Float64}[]), A))
end

@testset "track class — children, level, settings" begin
    m = PopulationTree(; pop_type = "flow", value_name = "x")
    g = RectangleGate("area", "area", 0, 1, 0, 1)
    add_pop!(m, "P"; gate = g)
    add_pop!(m, "A"; parent = "/P", gate = g); add_pop!(m, "B"; parent = "/P", gate = g)
    add_pop!(m, "A1"; parent = "/P/A", gate = g); add_pop!(m, "A2"; parent = "/P/A", gate = g)
    add_pop!(m, "tracked"; parent = "/P", filter_measure = "track_id", filter_fun = "gt", filter_values = 0)
    @test Cecelia.track_class_children(m, "/P") == ["/P/A", "/P/B"]               # `tracked` is the parent again
    @test Cecelia.track_class_children(m, "/P"; level = 2) == ["/P/A/A1", "/P/A/A2", "/P/B"]   # B stands for itself
    @test Cecelia.track_class_max_level(m, "/P") == 2 && Cecelia.track_class_max_level(m, "/P/B") == 0
    @test track_class_settings(m.pops["/P"]) == (; threshold = 0.5, level = 1)
    @test Cecelia.track_class_setting_error(1.0, 1) !== nothing && Cecelia.track_class_setting_error(0.6, 0) !== nothing
    @test Cecelia.track_class_setting_error(0.6, 2) === nothing
    # stored on the parent, round-trips through the file shape
    m.pops["/P"].track_class = Dict{String,Any}("threshold" => 0.7, "level" => 2)
    m2 = Cecelia.from_tree(JSON3.read(JSON3.write(Cecelia.to_tree(m)), Dict{String,Any}))
    @test track_class_settings(m2.pops["/P"]) == (; threshold = 0.7, level = 2)
    @test !haskey(Cecelia.to_tree(m2)["populations"][1]["children"][2], "trackClass")   # unset stays absent
end

@testset "track_classes on a tracked movie" begin
    fx = fixture_for(:cells, :movie, :tracked)
    if fx === nothing
        @test_skip "tracked movie fixture (missing)"
    else
        td = mktempdir(); cp(fx.project, joinpath(td, basename(fx.project)))
        old = get(Cecelia.cecelia_conf()["dirs"], "projects", nothing)
        try
            Cecelia.cecelia_conf()["dirs"]["projects"] = td
            img = init_object(basename(fx.project), fx.uid); vn = fx.value_name
            cells = Cecelia.label_props(img; value_name = vn) |> lp -> Cecelia.select_cols(lp, ["area", "track_id"]) |> Cecelia.as_df
            a = sort(cells.area); cut = a[length(a) ÷ 2]
            m = load_pop_tree(img; value_name = vn, pop_type = "flow")
            add_pop!(m, "all"; gate = RectangleGate("area", "area", -1e12, 1e12, -1e12, 1e12))
            add_pop!(m, "small"; parent = "/all", gate = RectangleGate("area", "area", -1e12, cut, -1e12, 1e12))
            add_pop!(m, "big";   parent = "/all", gate = RectangleGate("area", "area", cut, 1e12, -1e12, 1e12))
            save_pop_tree!(m, img)

            r = track_classes(img; value_name = vn, parent = "/all")
            @test r.children == ["/all/small", "/all/big"] && r.threshold == 0.5 && r.max_level == 1
            # the definition, recomputed here from the table itself: one row per track
            tr = [(Int(t), x) for (t, x) in zip(cells.track_id, cells.area) if t isa Real && isfinite(t) && t > 0]
            @test nrow(r.table) == length(unique(first.(tr)))
            t1 = r.table.track_id[1]
            xs = [x for (t, x) in tr if t == t1]
            # gate bounds are inclusive both sides, so a cell exactly at `cut` is in both
            @test r.table[1, "frac./all/small"] ≈ count(<=(cut), xs) / length(xs)
            @test r.table[1, "frac./all/big"] ≈ count(>=(cut), xs) / length(xs)
            s = Cecelia.track_class_summary(r)
            @test sum(s.counts) + s.mixed == s.total == nrow(r.table)
            # a stricter stored threshold leaves at least as many mixed
            m = load_pop_tree(img; value_name = vn, pop_type = "flow")
            m.pops["/all"].track_class = Dict{String,Any}("threshold" => 0.9)
            save_pop_tree!(m, img)
            r9 = track_classes(img; value_name = vn, parent = "/all")
            @test r9.threshold == 0.9 && Cecelia.track_class_summary(r9).mixed >= s.mixed

            # per step: each tracked cell's (track, frame) → its sub-population, from the table itself.
            # `small` and `big` share the cells at exactly `cut`; there the first (`small`) wins.
            st = track_step_children(img; value_name = vn, parent = "/all")
            @test st.children == ["/all/small", "/all/big"]
            frames = Cecelia.as_df(Cecelia.select_cols(Cecelia.label_props(img; value_name = vn), ["area", "track_id", "centroid_t"]))
            want = Dict{Tuple{Int,Int},Int}()
            for (t, f, x) in zip(frames.track_id, frames.centroid_t, frames.area)
                (t isa Real && isfinite(t) && t > 0) || continue
                k = (Int(t), Int(round(f))); j = x <= cut ? 1 : 2
                want[k] = min(get(want, k, j), j)
            end
            @test !isempty(want) && st.step == want
            @test isempty(track_step_children(img; value_name = vn, parent = "/all/big").step)   # no sub-populations
            @test_throws ErrorException track_step_children(img; value_name = vn, parent = "/nope")

            # a stored "mostly <child>" pop holds the parent's cells of exactly the tracks `track_classes`
            # calls that child
            m = load_pop_tree(img; value_name = vn, pop_type = "flow")
            add_pop!(m, "mostly big"; parent = "/all", track_class_of = "/all/big")
            save_pop_tree!(m, img)
            r = track_classes(img; value_name = vn, parent = "/all", threshold = 0.9)   # the stored 0.9
            big = Set(r.table.track_id[r.table.class .== "/all/big"])
            want_cells = Set(l for (l, t) in zip(Cecelia.as_df(Cecelia.select_cols(Cecelia.label_props(img; value_name = vn), ["track_id"])).label, frames.track_id)
                             if t isa Real && isfinite(t) && Int(t) in big)
            got = Set(pop_df(img, "flow", ["$vn/all/mostly big"]).label)
            @test got == want_cells
            # Cluster tracks' "Populations" feature: a track's share of cells in a pop, over all its cells
            fr = track_pop_fractions(img; value_name = vn, pop = "/all/big")
            t1 = first(r.table.track_id)
            xs1 = [x for (t, x) in zip(frames.track_id, frames.area) if t isa Real && isfinite(t) && Int(t) == t1]
            @test fr[t1] ≈ count(>=(cut), xs1) / length(xs1)
            @test length(fr) == nrow(r.table) && all(0 .<= values(fr) .<= 1)
            @test track_pop_fractions(img; value_name = vn, pop = "/nope") === nothing   # not there ≠ 0 %
            tok = Cecelia.pop_fraction_token("/all/big")
            @test Cecelia.is_pop_fraction(tok) && !Cecelia.is_pop_fraction("area")
            @test tok in Cecelia.track_pop_fraction_options(img, vn)
            @test Cecelia.pop_fraction_labels([tok]) == Dict(tok => "big share")
            # two picked pops sharing a leaf name climb their paths, as every list of pops does
            @test Cecelia.pop_fraction_labels(["popfrac:/a/TOM+", "popfrac:/b/TOM+"]) ==
                  Dict("popfrac:/a/TOM+" => "a/TOM+ share", "popfrac:/b/TOM+" => "b/TOM+ share")
            pooled = DataFrame(uID = [img.uid, img.uid], value_name = [vn, vn], label = [t1, 10^9])
            @test isempty(Cecelia.add_track_pop_fractions!(pooled, [img], [tok]))
            @test pooled[1, tok] ≈ fr[t1] && isnan(pooled[2, tok])     # no such track → NaN
            # a track plot asking for the share column gets it (the cluster heatmap's read)
            tdf = pop_df(img, "flow", ["$vn/all"]; granularity = :track, pop_cols = [tok])
            @test tok in names(tdf) && all(r -> r[tok] ≈ fr[Int(r.track_id)], eachrow(tdf))
            # …and so does a track-grained pop_type (`track`/`trackclust` — a track cluster run's heatmap),
            # which reads `track_props` directly: the share is in no table, so it must be added (#2557)
            gdf = pop_df(img, "track", [ROOT]; value_name = vn, granularity = :track, pop_cols = ["num_cells", tok])
            @test tok in names(gdf) && nrow(gdf) > 0 && all(r -> r[tok] ≈ fr[Int(r.label)], eachrow(gdf))
            # a track run saves the shares it clustered on, and its heatmap reads those back: a gate edit
            # after the run must not change the numbers its clusters are described by — but is flagged
            tpath = Cecelia.img_track_props_path(img, vn)
            run_df = DataFrame(uID = fill(img.uid, nrow(gdf)), value_name = fill(vn, nrow(gdf)), label = gdf.label)
            @test isempty(Cecelia.add_track_pop_fractions!(run_df, [img], [tok]))
            Cecelia._write_clust_features!(tpath, "frz", ["num_cells", tok], [img.uid];
                                           pop_fractions = Cecelia.pop_fraction_record(run_df, img.uid, vn, [tok]))
            saved = Cecelia.run_pop_fractions(tpath, "frz")
            @test all(t -> saved[tok][Int(t)] ≈ fr[Int(t)], gdf.label)
            @test Cecelia.run_pop_fractions(tpath, "nosuchrun") === nothing          # no saved shares → live
            same = copy(gdf)
            @test !Cecelia.freeze_run_pop_fractions!(same, [img], "frz") && isequal(same[!, tok], gdf[!, tok])
            m = load_pop_tree(img; value_name = vn, pop_type = "flow")
            Cecelia.set_gate!(m, "/all/big", RectangleGate("area", "area", a[end], 1e12, -1e12, 1e12))   # only the largest cell(s)
            save_pop_tree!(m, img)
            edited = pop_df(img, "track", [ROOT]; value_name = vn, granularity = :track, pop_cols = ["num_cells", tok])
            @test !isequal(edited[!, tok], gdf[!, tok])                              # today's shares moved
            @test Cecelia.freeze_run_pop_fractions!(edited, [img], "frz")             # → flagged
            @test all(r -> r[tok] ≈ fr[Int(r.label)], eachrow(edited))               # → shown as clustered
            @test !Cecelia.freeze_run_pop_fractions!(copy(gdf), [img], "nosuchrun")   # an older run keeps today's
            # a board can show cluster pops of several runs: each row reads its own pop's run
            Cecelia._write_clust_features!(tpath, "other", [tok], [img.uid];
                pop_fractions = Dict{String,Any}("trackIds" => Int.(gdf.label),
                                                 "shares" => Dict{String,Any}(tok => fill(0.5, nrow(gdf)))))
            tc = PopulationTree(pop_type = "trackclust", value_name = vn)
            add_pop!(tc, "C"; filter_measure = "clusters.other", filter_fun = "in", filter_values = [0])
            save_pop_tree!(tc, img)
            board = DataFrame(value_name = fill(vn, 2nrow(gdf)), label = vcat(gdf.label, gdf.label),
                              pop = vcat(fill("/C", nrow(gdf)), fill(ROOT, nrow(gdf))))
            board[!, tok] = vcat(gdf[!, tok], gdf[!, tok])
            Cecelia.freeze_run_pop_fractions!(board, [img], "frz"; pop_type = "trackclust")
            @test all(==(0.5), board[1:nrow(gdf), tok])                              # /C → run "other"
            @test all(i -> board[nrow(gdf) + i, tok] ≈ fr[Int(gdf.label[i])], 1:nrow(gdf))   # root → "frz"
            # a track the run left out (e.g. too short) has no clustered-on share: NaN, never today's
            part = copy(gdf); part[!, tok] .= 0.75
            Cecelia._write_clust_features!(tpath, "few", [tok], [img.uid];
                pop_fractions = Dict{String,Any}("trackIds" => [Int(gdf.label[1])], "shares" => Dict{String,Any}(tok => [0.5])))
            Cecelia.freeze_run_pop_fractions!(part, [img], "few")
            @test part[1, tok] == 0.5 && all(isnan, part[2:end, tok])
            m = load_pop_tree(img; value_name = vn, pop_type = "flow")
            Cecelia.set_gate!(m, "/all/big", RectangleGate("area", "area", cut, 1e12, -1e12, 1e12))
            save_pop_tree!(m, img)
            # its own tracks are exactly those
            @test nrow(r.table) == nrow(track_classes(img; value_name = vn, parent = "/all").table)   # not a sub-population

            # per step, from the root: the root's sub-populations are its top-level pops — only `/all`,
            # which holds every cell, so every tracked cell's step is `/all` (index 1)
            st = track_step_children(img; value_name = vn, parent = ROOT)
            @test st.children == ["/all"]
            want = Dict{Tuple{Int,Int},Int}((Int(t), Int(round(f))) => 1
                        for (t, f) in zip(frames.track_id, frames.centroid_t) if t isa Real && isfinite(t) && t > 0)
            @test !isempty(want) && st.step == want
            # a sub-population of ONE cell (a tracked cell of `small`, picked by label): its one step
            i1 = findfirst(i -> (t = frames.track_id[i]; t isa Real && isfinite(t) && t > 0) && frames.area[i] <= cut,
                           1:nrow(frames))
            l1 = Cecelia.as_df(Cecelia.select_cols(Cecelia.label_props(img; value_name = vn), ["track_id"])).label[i1]
            m = load_pop_tree(img; value_name = vn, pop_type = "flow")
            add_pop!(m, "one"; parent = "/all/small", filter_measure = "label", filter_fun = "eq", filter_values = l1)
            save_pop_tree!(m, img)
            st = track_step_children(img; value_name = vn, parent = "/all/small")
            @test st.children == ["/all/small/one"] &&
                  st.step == Dict((Int(frames.track_id[i1]), Int(round(frames.centroid_t[i1]))) => 1)
            # per step at the parent's STORED level 2: `big` widened down to the lower quartile (so it
            # overlaps `small` on [cut2, cut]) and split in two at the upper quartile; `small` (no
            # sub-populations once `one` goes) stands for itself → children small, big/lo, big/hi. A cell
            # in two takes the FIRST in that order — `small`, though `big/lo` is the deeper pop.
            cut2 = a[length(a) ÷ 4]; cut3 = a[3 * length(a) ÷ 4]
            m = load_pop_tree(img; value_name = vn, pop_type = "flow")
            Cecelia.del_pop!(m, "/all/small/one")
            Cecelia.set_gate!(m, "/all/big", RectangleGate("area", "area", cut2, 1e12, -1e12, 1e12))
            add_pop!(m, "lo"; parent = "/all/big", gate = RectangleGate("area", "area", -1e12, cut3, -1e12, 1e12))
            add_pop!(m, "hi"; parent = "/all/big", gate = RectangleGate("area", "area", cut3, 1e12, -1e12, 1e12))
            m.pops["/all"].track_class = Dict{String,Any}("level" => 2)
            save_pop_tree!(m, img)
            st = track_step_children(img; value_name = vn, parent = "/all")
            @test st.children == ["/all/small", "/all/big/lo", "/all/big/hi"]
            want = Dict{Tuple{Int,Int},Int}()
            for (t, f, x) in zip(frames.track_id, frames.centroid_t, frames.area)
                (t isa Real && isfinite(t) && t > 0) || continue
                k = (Int(t), Int(round(f))); j = x <= cut ? 1 : x <= cut3 ? 2 : 3
                want[k] = min(get(want, k, j), j)
            end
            @test all(j -> j in values(want), 1:3) && st.step == want
        finally
            old === nothing ? delete!(Cecelia.cecelia_conf()["dirs"], "projects") :
                              (Cecelia.cecelia_conf()["dirs"]["projects"] = old)
        end
    end
end

# An untracked image has no track steps: sub-populations or not, the per-step map is empty, never an error.
@testset "track_step_children on an untracked still" begin
    fx = fixture_for(:cells, :still)
    td = mktempdir(); cp(fx.project, joinpath(td, basename(fx.project)))
    old = get(Cecelia.cecelia_conf()["dirs"], "projects", nothing)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = td
        img = init_object(basename(fx.project), fx.uid); vn = fx.value_name
        @test !Cecelia.is_tracked(img; value_name = vn)
        m = load_pop_tree(img; value_name = vn, pop_type = "flow")
        add_pop!(m, "all"; filter_measure = "label", filter_fun = "gt", filter_values = 0)
        add_pop!(m, "some"; parent = "/all", filter_measure = "label", filter_fun = "gt", filter_values = 0)
        save_pop_tree!(m, img)
        st = track_step_children(img; value_name = vn, parent = "/all")
        @test st.children == ["/all/some"] && isempty(st.step)
    finally
        old === nothing ? delete!(Cecelia.cecelia_conf()["dirs"], "projects") :
                          (Cecelia.cecelia_conf()["dirs"]["projects"] = old)
    end
end

# Feature labels for `popfrac:` tokens: the pop's display label (leaf name, climbing the path only where
# two picked pops clash) + " share". Worked by hand: `/TOM+` has one segment and cannot climb, so it
# stays "TOM+"; `/a/TOM+` climbs once to "a/TOM+". Nothing of the `popfrac:` prefix reaches a label.
@testset "pop_fraction_labels — a root pop and a nested pop share a leaf" begin
    @test Cecelia.pop_fraction_labels(["popfrac:/TOM+", "popfrac:/a/TOM+"]) ==
          Dict("popfrac:/TOM+" => "TOM+ share", "popfrac:/a/TOM+" => "a/TOM+ share")
    @test Cecelia.pop_fraction_labels(["popfrac:/TOM+"]) == Dict("popfrac:/TOM+" => "TOM+ share")
end

# "mostly <child>" (Decision 7): a stored pop under the tracked parent whose cells are the parent's cells
# whose TRACK is classed as that child. Expected memberships worked out by hand from the definition.
@testset "mostly <child> — membership from the track class" begin
    #            track 1: v = 1 1 1 9  → A 3/4 → A          track 2: v = 1 9 → tie → mixed
    #            track 3: v = 9 9 9    → B 3/3 → B          label 10: untracked, v = 1
    df = DataFrame(label = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10],
                   v = [1.0, 1, 1, 9, 1, 9, 9, 9, 9, 1],
                   track_id = [1.0, 1, 1, 1, 2, 2, 3, 3, 3, NaN])
    m = PopulationTree(pop_type = "flow", value_name = "x")
    add_pop!(m, "P"; gate = RectangleGate("v", "v", -1e9, 1e9, -1e9, 1e9))
    add_pop!(m, "A"; parent = "/P", gate = RectangleGate("v", "v", -1e9, 5, -1e9, 1e9))
    add_pop!(m, "B"; parent = "/P", gate = RectangleGate("v", "v", 5, 1e9, -1e9, 1e9))
    # added BEFORE the children it reads: the evaluation order must still put them first
    m2 = deepcopy(m)
    add_pop!(m, "mostly A"; parent = "/P", track_class_of = "/P/A")
    add_pop!(m, "mostly B"; parent = "/P", track_class_of = "/P/B")
    recompute!(m, _ -> df)
    @test cells_in_pop(m, "/P/mostly A") == [1, 2, 3, 4]       # every cell of track 1, the flicker too
    @test cells_in_pop(m, "/P/mostly B") == [7, 8, 9]
    # the mostly pops are not sub-populations of P
    @test Cecelia.track_class_children(m, "/P") == ["/P/A", "/P/B"]
    # a stricter threshold: track 1 (0.75) drops out of mostly A
    m.pops["/P"].track_class = Dict{String,Any}("threshold" => 0.8)
    recompute!(m, _ -> df)
    @test isempty(cells_in_pop(m, "/P/mostly A")) && cells_in_pop(m, "/P/mostly B") == [7, 8, 9]
    # the threshold is part of what the map digest hashes, so a cached read re-evaluates
    m.pops["/P"].track_class = nothing
    d1 = Cecelia._map_digest(m)
    m.pops["/P"].track_class = Dict{String,Any}("threshold" => 0.8)
    @test Cecelia._map_digest(m) != d1
    # a rename of the child rewrites the reference; the file round-trips it
    m.pops["/P"].track_class = nothing
    rename_pop!(m, "/P/A", "Alo")
    @test m.pops["/P/mostly A"].track_class_of == "/P/Alo"
    m3 = Cecelia.from_tree(JSON3.read(JSON3.write(Cecelia.to_tree(m)), Dict{String,Any}))
    recompute!(m3, _ -> df)
    @test cells_in_pop(m3, "/P/mostly A") == [1, 2, 3, 4]
    # deleting the child is refused like a boolean term's: the mostly pop names it
    @test boolean_dependents(m, ["/P/Alo"]) == ["/P/mostly A" => ["/P/Alo"]]
    @test isempty(boolean_dependents(m, ["/P/Alo", "/P/mostly A"]))
    # a level change on the parent does not empty pops made at another level: with A split in two and
    # the parent at level 2, mostly A still classes among level 1 (A 3/4 on track 1)
    add_pop!(m, "lo"; parent = "/P/Alo", gate = RectangleGate("v", "v", -1e9, 5, -1e9, 1e9))
    add_pop!(m, "x"; parent = "/P/Alo", gate = RectangleGate("v", "v", 100, 200, -1e9, 1e9))
    m.pops["/P"].track_class = Dict{String,Any}("level" => 2)
    recompute!(m, _ -> df)
    @test cells_in_pop(m, "/P/mostly A") == [1, 2, 3, 4]
    # …and a pop made at level 2 classes among level 2 (track 1: lo 3/4 → lo)
    add_pop!(m, "mostly lo"; parent = "/P", track_class_of = "/P/Alo/lo")
    m.pops["/P"].track_class = nothing                        # back to level 1: mostly lo keeps level 2
    recompute!(m, _ -> df)
    @test cells_in_pop(m, "/P/mostly lo") == [1, 2, 3, 4] && cells_in_pop(m, "/P/mostly A") == [1, 2, 3, 4]
    # a reference that is gone → no members, a warning, never a crash
    add_pop!(m2, "mostly Z"; parent = "/P", track_class_of = "/P/Z")
    @test_logs (:warn,) match_mode = :any recompute!(m2, _ -> df)
    @test isempty(cells_in_pop(m2, "/P/mostly Z"))
end
