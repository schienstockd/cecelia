# Bouts (docs/TRACKING.md → *Bouts*): how long a track stays in contact or in a state. Every expected
# value is worked out from the definition: a bout lasts last − first + 1 frames.

const _I, _O, _F, _U = Cecelia.BOUT_IN, Cecelia.BOUT_OUT, Cecelia.BOUT_NO_TARGET, Cecelia.BOUT_UNMEASURED
_bouts(states; frames = eachindex(states), gap = 3) =
    [(b.first, b.last, b.start_seen, b.end_seen) for b in track_bouts(collect(frames), collect(states); gap)]

@testset "track_bouts — lengths and both kinds of censoring" begin
    @test _bouts([_O, _I, _I, _O, _I, _O]) == [(2, 3, true, true), (5, 5, true, true)]
    @test _bouts([_I, _I, _O, _I]) == [(1, 2, false, true), (4, 4, true, false)]     # starts inside, ends inside
    @test _bouts([_I, _I, _I]) == [(1, 3, false, false)]                             # inside throughout
    @test isempty(_bouts([_O, _O])) && isempty(_bouts(typeof(_I)[]))
    @test Cecelia.bout_frames(Cecelia.TrackBout(5, 5, true, true)) == 1
    # an unmeasured first frame does not hide the track's start: the bout holds the first MEASURED frame
    @test _bouts([_U, _I, _O]) == [(2, 2, false, true)]
    @test _bouts([_O, _I, _U]) == [(2, 2, true, false)]
end

@testset "track_bouts — gaps" begin
    # the tracked cell was missed (no row at 3-9): bridged whatever its length, and in the bout's length
    @test _bouts([_O, _I, _I, _O]; frames = [1, 2, 10, 11]) == [(2, 10, true, true)]
    # a value that was not measured is the same gap
    @test _bouts([_O, _I, _U, _U, _U, _U, _U, _I, _O]) == [(2, 8, true, true)]
    # no target in view: bridged up to the limit, then the bout is cut and the next starts unseen
    @test _bouts([_O, _I, _F, _F, _F, _I, _O]) == [(2, 6, true, true)]
    @test _bouts([_O, _I, _F, _F, _F, _F, _I, _O]) == [(2, 2, true, false), (7, 7, false, true)]
    # a short target-free gap before an outside frame: the end is seen, and lies at the last inside frame
    @test _bouts([_O, _I, _F, _O]) == [(2, 2, true, true)]
    @test _bouts([_O, _I, _F, _F, _F, _F, _O, _I, _O]) == [(2, 2, true, false), (8, 8, true, true)]
    @test _bouts([_O, _F, _F, _F, _F, _I, _O]) == [(6, 6, false, true)]
    # mixed: only the target-free frames count towards the limit, on either side of the missing ones
    @test _bouts([_O, _I, _F, _U, _F, _F, _I, _O]; frames = [1, 2, 3, 4, 20, 21, 22, 23]) == [(2, 22, true, true)]
    @test _bouts([_O, _I, _F, _U, _F, _F, _F, _I, _O]) == [(2, 2, true, false), (8, 8, false, true)]
end

@testset "track_bouts — frame order, not row order; two cells of a track in one frame" begin
    @test _bouts([_O, _I, _O, _I]; frames = [4, 3, 1, 2]) == [(2, 3, true, true)]
    @test _bouts([_O, _O, _I, _O]; frames = [1, 2, 2, 3]) == [(2, 2, true, true)]
    @test _bouts([_O, _I, _I, _O]; frames = [1, 2, NaN, 3]) == [(2, 2, true, true)]
end

@testset "the target-free limit per frame interval" begin
    @test Cecelia.bout_gap_frames(0.25) == 3      # 15 s: 3 missed frames leave a 1 min hole
    @test Cecelia.bout_gap_frames(1.0) == 1       # 60 s: the floor
    @test Cecelia.bout_gap_frames(5.0) == 1
    # above the floor, the conversion of the tracker's own gap setting
    gap = Dict("key" => "g", "default" => Cecelia.BOUT_GAP_MIN, "timeAs" => "missed", "minFrames" => 1)
    @test all(dt -> Cecelia.bout_gap_frames(dt) == Cecelia.time_param_frames(gap, Dict{String,Any}(), dt).frames, (0.1, 0.25, 0.5, 1.0, 2.0))
end

@testset "track_bouts — a cell without a distance to a target that is there" begin
    A = Cecelia.BOUT_FAR
    b(states; gap = 1) = [(x.first, x.last, x.start_seen, x.end_seen) for x in track_bouts(0:length(states)-1, states; gap)]
    @test b([_O, _I, A, _I, _O]) == [(1, 3, true, true)]                              # one frame: no surface there, bridged
    @test b([A, A, _I, _I, A, A]) == [(2, 3, true, true)]                             # longer: far off before and after
    @test b([A, _I, A]) == [(1, 1, false, false)]                                     # too short to tell
    @test b([_O, _I, A, _F, _I]) == [(1, 1, true, false), (4, 4, false, false)]       # mixed: neither ends the bout by itself
    @test b([_I, A, A, _F, _F, _I]) == [(0, 0, false, true), (5, 5, false, false)]    # lost again before the next contact
end

@testset "what a frame says" begin
    # frame 0: cells 1-4 and 6; the nearest target is cell 90 or 91. Cell 6 has no distance: far off, not without a target.
    # frame 1: no cell has a distance. Frame 2: the only target is cell 7 itself
    @test Cecelia.flag_bout_states([1.0, 0.0, NaN, missing, 0.0, 0.0, 0.0, 0.0], [2.0, 9.0, NaN, NaN, NaN, NaN, NaN, 9.0],
                                   [0, 0, 0, 0, 1, 0, 2, 2], [90, 91, 0, 0, 0, 0, 0, 7], 1:8) == [_I, _O, _U, _U, _F, Cecelia.BOUT_FAR, _F, _O]
    @test Cecelia.flag_bout_states([1.0, 0.0]) == [_I, _O]
    @test Cecelia.level_bout_states([1.0, 2.0, NaN], "1") == [_I, _O, _U]            # HMM: no code = not decoded
    @test Cecelia.level_bout_states(["A", missing, "B"], "A") == [_I, _U, _O]
end

@testset "km_curve — by hand" begin
    # 6 bouts: 1, 2+, 3, 3, 5+, 6 (+ = end not seen). S(1) = 5/6; S(3) = 5/6 · 2/4 = 5/12; S(6) = 0
    k = km_curve([3, 1, 2, 6, 5, 3], [true, true, false, true, false, true])
    @test k.time == [1, 3, 6] && k.atRisk == [6, 4, 1] && k.events == [1, 2, 1]
    @test k.survival ≈ [5 / 6, 5 / 12, 0]
    @test k.median == 3 && k.followed == 6
    # never reaches one half: no number, only how long it was followed
    k = km_curve([1, 4, 4, 4], [true, false, false, false])
    @test k.survival ≈ [0.75] && k.median === nothing && k.followed == 4
    # exactly one half counts, and a bout cut at t is still at risk at t
    k = km_curve([2, 2], [true, false])
    @test k.atRisk == [2] && k.median == 2
    k = km_curve(Float64[], Bool[])
    @test isempty(k.time) && k.median === nothing && k.followed === nothing
    # the 6-MP arm of Freireich et al. 1963, the textbook example: S(6) = 0.857, S(10) = 0.753,
    # S(23) = 0.448, median 23 weeks (Kaplan & Meier's estimator as tabulated in e.g. Cox & Oakes 1984)
    t = [6, 6, 6, 6, 7, 9, 10, 10, 11, 13, 16, 17, 19, 20, 22, 23, 25, 32, 32, 34, 35]
    d = Bool[1, 1, 1, 0, 1, 0, 1, 0, 0, 1, 1, 0, 0, 0, 1, 1, 0, 0, 0, 0, 0]
    k = km_curve(t, d)
    @test k.time == [6, 7, 10, 13, 16, 22, 23]
    @test round.(k.survival; digits = 3) == [0.857, 0.807, 0.753, 0.690, 0.627, 0.538, 0.448]
    @test k.median == 23
end

@testset "median_of_units" begin
    m = Cecelia.median_of_units
    @test m([2.0, 9.0, 4.0], [5.0, 9.0, 5.0]) == 4
    @test m([2.0, 4.0], [5.0, 5.0]) == 3
    @test m([2.0, nothing, 4.0], [5.0, 4.0, 5.0]) == 4          # above 4 for certain
    @test m([2.0, nothing, 4.0], [5.0, 1.0, 5.0]) === nothing   # could lie anywhere above 1
    @test m([2.0, nothing], [5.0, 9.0]) === nothing
    @test m([], []) === nothing
end

@testset "bout column names" begin
    c, h = "live.cell.contact#flow./qc/T.x", "live.cell.hmm.state.movement"
    base(x; kw...) = track_aggregate_base(x, (); kw...)
    for s in Cecelia._TRACK_BOUT_SUFFIXES
        @test base(c * s) == c && base("$h.1$s") == h
        @test base(c * s; cell_cols = Set([c, h])) == c && base("$h.1$s"; cell_cols = Set([c, h])) == h
        @test !Cecelia._is_categorical_col([1.0, 2.0], "$h.1$s")
    end
    @test Cecelia._bout_level("$h.1.2_3.4.boutMax", h) == ("1.2_3.4", ".boutMax")   # a level holding dots
    @test Cecelia._bout_level("$h.boutMax", h) === nothing                          # a state column has no bouts itself
    @test Cecelia.track_bout_cols(["$h.1", "$h.1.nBouts", "$c.mean", "$c.boutMean"]) == ["$h.1.nBouts", "$c.boutMean"]
    @test isempty(Cecelia.track_bout_cols(nothing))
    # beside a bout column, a base is still judged by the other columns that name it
    @test Cecelia.track_numeric_bases(["$c.boutMean", "$c.mean"], [c]) == [c]
    @test isempty(Cecelia.track_numeric_bases(["$h.1.nBouts"], [h]))
    @test isempty(Cecelia.track_both_bases(["$c.boutMean", "$c.mean"], [c]))
    # pooled across images: a bout column is no share, so a missing one is not 0
    df = DataFrame("$h.1" => [0.5, missing], "$h.2" => [0.5, 1.0], "$h.1.boutMean" => [2.0, missing])
    Cecelia.fill_absent_level_shares!(df, [h], ())
    @test df[2, "$h.1"] == 0 && ismissing(df[2, "$h.1.boutMean"])
    # Find leads: bouts of a contact are about its target, and grow with the track
    f = Cecelia.lead_measure_family("live.cell.contact#flow./T.boutMean")
    @test f.family == "distance to flow./T" && Cecelia.LEAD_DURATION in f.from
end

# A tracked fixture with planted flags. `plan(track, frame index) -> (flag, distance, state)`
function _bout_image(plan; time_step_s, uid = "bouts")
    fx = fixture_for(:cells, :tracked, Symbol("track-table")); vn = fx.value_name
    td = mktempdir(); mkpath(joinpath(td, "labelProps"))
    for f in (vn * ".h5ad", vn * "__tracks.h5ad")
        cp(joinpath(fx.dir, "labelProps", f), joinpath(td, "labelProps", f))
    end
    img = CciaImage(uid = uid, dir = td)
    img.label_props[vn] = vn * ".h5ad"; img.label_props["_active"] = vn
    img.meta["TimeIncrement"] = string(time_step_s); img.meta["TimeIncrementUnit"] = "s"
    lp = label_props(img_label_props_path(img, vn))
    d = select_cols(lp, ["track_id", "centroid_t"]) |> as_df
    first_t = Dict{Int,Int}()
    for (t, f) in zip(d.track_id, d.centroid_t)
        Cecelia.is_track_id(t) && (first_t[Int(t)] = min(get(first_t, Int(t), typemax(Int)), Int(f)))
    end
    rows = [Cecelia.is_track_id(t) ? plan(Int(t), Int(f) - first_t[Int(t)], Int(f)) : (NaN, NaN, NaN)
            for (t, f) in zip(d.track_id, d.centroid_t)]
    lp |> add_obs(DataFrame("label" => Int.(d.label), "live.cell.contact#flow./T" => Float64[r[1] for r in rows],
                            "live.cell.min_distance#flow./T" => Float64[r[2] for r in rows],
                            "live.cell.contact_id#flow./T" => Float64[isfinite(r[2]) ? 1e6 : 0.0 for r in rows],
                            "live.cell.hmm.state.m" => Float64[r[3] for r in rows])) |> save!
    (; img, vn, cells = d)
end

@testset "track_props — bout columns" begin
    C, D, H = "live.cell.contact#flow./T", "live.cell.min_distance#flow./T", "live.cell.hmm.state.m"
    # in contact at frames 1, 2 and 4 of the movie; at 3 the frame held no target (stored flag 0, distance NaN).
    # state 1 at frames 0-1, state 2 after; the code of frame 0 is absent (NaN)
    plan(_, _, k) = (k in (1, 2, 4) ? 1.0 : 0.0, k == 3 ? NaN : k in (1, 2, 4) ? 1.0 : 9.0, k == 0 ? NaN : k == 1 ? 1.0 : 2.0)
    names_ = [C * s for s in Cecelia._TRACK_BOUT_SUFFIXES]
    for (secs, step) in ((15, 0.25), (60, 1.0))
        b = _bout_image(plan; time_step_s = secs)
        # tracks seen in every frame of 0:5, so the expected bout is one of 4 frames (1-4) at both intervals
        frames = Dict(t => sort(Int.(b.cells.centroid_t[isequal.(b.cells.track_id, t)]))
                      for t in unique(b.cells.track_id) if Cecelia.is_track_id(t))
        full = [Int(t) for (t, fs) in frames if length(fs) >= 6 && fs[1:6] == 0:5]
        @test !isempty(full)
        plain = track_props(b.img; value_name = b.vn, cell_measures = [C, H])
        tp = track_props(b.img; value_name = b.vn, cell_measures = [C, H], bouts = [names_; "$H.1.nBouts"; "$H.1.boutMean"; "$H.1.nCensored"; "$H.9.nBouts"; "$H.9.boutMean"])
        rows = tp[in.(tp.track_id, Ref(full)), :]
        @test all(==(1), rows[!, C * ".nBouts"]) && all(==(0), rows[!, C * ".nCensored"])
        @test all(≈(4step), rows[!, C * ".boutMean"]) && all(≈(4step), rows[!, C * ".boutMax"])
        # one decoded frame of state 1, and it is the first decoded one: start not seen
        @test all(==(1), rows[!, "$H.1.nBouts"]) && all(≈(step), rows[!, "$H.1.boutMean"]) && all(==(1), rows[!, "$H.1.nCensored"])
        # a level this image never shows: looked for, not found
        @test all(==(0), rows[!, "$H.9.nBouts"]) && all(isnan, rows[!, "$H.9.boutMean"])
        # nobody asked → nothing added, and what was there is unchanged
        @test !any(Cecelia.is_track_bout_col, names(plain))
        @test isequal(plain, tp[!, names(plain)])
        # the stored flag still reads 0 in the target-free frame: its mean is over 6 frames, 3 in contact
        six = [t for t in full if length(frames[t]) == 6]
        isempty(six) || @test all(≈(0.5), tp[in.(tp.track_id, Ref(six)), C * ".mean"])
        # through every per-track read, by name alone
        for pt in ("live", "track")
            p = pop_df(b.img, pt, [pt == "live" ? "_tracked" : ""]; value_name = b.vn, granularity = :track, pop_cols = [C * ".boutMean"])
            @test C * ".boutMean" in names(p) && all(≈(4step), p[in.(Int.(p.label), Ref(full)), C * ".boutMean"])
        end
        m = pop_membership_fetch(b.img, b.vn, "track")([C * ".nBouts"])
        @test all(==(1), m[in.(m.label, Ref(full)), C * ".nBouts"])
    end
    # no target anywhere, and a flag the run never wrote: neither is 0 bouts
    b = _bout_image((t, k, f) -> (0.0, NaN, NaN); time_step_s = 15)
    tp = track_props(b.img; value_name = b.vn, bouts = [C * ".nBouts", "$H.1.nBouts", "live.cell.contact#none.nBouts"])
    @test all(isnan, tp[!, C * ".nBouts"]) && all(isnan, tp[!, "$H.1.nBouts"])
    @test !("live.cell.contact#none.nBouts" in names(tp))
    # an untracked segmentation (a still has no tracks)
    u = fixture_for(:cells, :still)
    let
        ui = CciaImage(uid = u.uid, dir = u.dir); ui.label_props[u.value_name] = u.value_name * ".h5ad"; ui.label_props["_active"] = u.value_name
        @test nrow(track_props(ui; value_name = u.value_name, bouts = [C * ".nBouts"])) == 0
    end
end

@testset "bouts as Cluster tracks features" begin
    C, H = "live.cell.contact#flow./T", "live.cell.hmm.state.m"
    @test Cecelia.bout_measures([C, H, "motif.class", "live.cell.min_distance#flow./T", "live.cell.speed", "live.cell.hmm.transitions.m"]) == [C, H]
    # image a: every track in contact at frame 1 only, state 1 then 2; image b: never in contact, state 3 throughout
    a = _bout_image((t, k, f) -> (k == 1 ? 1.0 : 0.0, 5.0, k < 2 ? 1.0 : 2.0); time_step_s = 60, uid = "a")
    b = _bout_image((t, k, f) -> (0.0, 5.0, 3.0); time_step_s = 60, uid = "b")
    ids = Int.(track_props(a.img; value_name = a.vn).track_id)
    df = DataFrame(uID = repeat(["a", "b"]; inner = length(ids)), value_name = a.vn, label = [ids; ids])
    toks = ["bouts:" * C, "bouts:" * H, "bouts:live.cell.contact#gone"]
    cols = Cecelia.add_track_bouts!(df, [a.img, b.img], toks)
    @test cols[toks[1]] == [C * s for s in (".nBouts", ".boutMean", ".boutMax")]
    @test cols[toks[2]] == ["$H.$l$s" for l in 1:3 for s in (".nBouts", ".boutMean", ".boutMax")]
    @test isempty(cols[toks[3]])
    inb = df.uID .== "b"
    # measured and never inside: 0 bouts of 0 min, so clustering keeps the track
    @test all(==(0), df[inb, C * ".nBouts"]) && all(==(0), df[inb, C * ".boutMean"])
    @test all(==(0), df[inb, "$H.1.boutMax"]) && all(==(1), df[inb, "$H.3.nBouts"]) && all(==(0), df[.!inb, "$H.3.nBouts"])
    @test maximum(df[.!inb, C * ".boutMean"]) == 1
    @test Cecelia.bout_col_label("$H.1.boutMean", H) == "HMM state · m 1: mean bout (min)"
    txt = Cecelia._mr_value_text(["area", "bouts:" * C], Dict("type" => "labelPropsColsSelection"))
    @test occursin("bouts of contact · /T", txt) && !occursin("bouts:", txt)
    @test occursin("without a target cell", txt) && !occursin("target cell", Cecelia.bout_feature_phrase("bouts:" * H))
end

@testset "shares on an image where a level, or every level, is absent" begin
    H = "live.cell.hmm.state.m"
    # image a: states 1 and 2; image b: state 1 only
    a = _bout_image((t, k, f) -> (0.0, 5.0, k < 2 ? 1.0 : 2.0); time_step_s = 60, uid = "a")
    b = _bout_image((t, k, f) -> (0.0, 5.0, 1.0); time_step_s = 60, uid = "b")
    ids = Int.(track_props(a.img; value_name = a.vn).track_id)
    # the heatmap's read of one state: b has no such column
    df = DataFrame("uID" => ["a", "b", "b"], "value_name" => a.vn, "$H.2" => [0.5, missing, missing],
                   "live.cell.nope.2" => [0.5, missing, missing], "$H.mean" => [1.5, missing, missing])
    Cecelia.fill_unseen_level_shares!(df, [a.img, b.img])
    @test df[!, "$H.2"] == [0.5, 0.0, 0.0]
    @test all(ismissing, df[2:3, "live.cell.nope.2"]) && all(ismissing, df[2:3, "$H.mean"])     # never measured, and no share
    # a quantity on this image has no levels: its share of one is not a 0
    q = _bout_image((t, k, f) -> (0.0, 5.0, 0.37k + 0.1); time_step_s = 60, uid = "q")
    @test isempty(Cecelia._zero_share_cols(q.img, q.vn, ["$H.2"]))
    @test Cecelia._zero_share_cols(b.img, b.vn, ["$H.2", "$H.mean", "$H.2.nBouts"]) == ["$H.2"]
    # one track feature at a time, as the UMAP's colours ask
    @test all(==(0), Cecelia.track_feature_column(b.img, b.vn, "$H.2", ids))
    @test any(>(0), Cecelia.track_feature_column(a.img, a.vn, "$H.2", ids))
    @test Cecelia.track_feature_column(b.img, b.vn, "live.cell.nope.2", ids) === nothing
    # a named column without a name in any row is still one of names, not of numbers
    @test Cecelia._is_categorical_col([missing, missing]) && !Cecelia._is_categorical_col([NaN, NaN])
end
