# Hand edits of tracks in the edit log (app/src/tracking/track_edits.jl, label_edits.jl, waiting_edits.jl). Expected
# tracks are worked out from what each action means, on cells labelled 100 × track + frame, never from the code's output.

using Random: MersenneTwister, shuffle

_te_label(id, t) = (id == 0 ? 900 : 100id) + t
# rows (id, frames[, mother]); id 0 = untracked
_te_frame(tracks...) = DataFrame([(; label = _te_label(id, t), centroid_t = Float32(t), track_id = id == 0 ? NaN : Float64(id),
    track_parent = Float64(isempty(up) ? id : up[1]), track_root = Float64(isempty(up) ? id : up[1]),
    track_generation = isempty(up) ? 0.0 : 1.0) for (id, ts, up...) in tracks for t in ts])
_te_cells(df, id) = Set(Int.(df.label[isequal.(df.track_id, Float64(id))]))
_te_same(a, b) = isequal(sort(a, :label), sort(b, :label))

# A mask store of one text file, and a log on it.
function _te_store(dir, vn = "A"; text = "pixels")
    store = joinpath(dir, "labels", "$vn.zarr")
    ispath(store) && sleep(0.05)                   # past one tick of the file clock, which `store_rev` reads
    mkpath(joinpath(store, "0", "0")); write(joinpath(store, ".zgroup"), "{}")
    write(joinpath(store, "0", ".zarray"), "{}"); write(joinpath(store, "0", "0", "0"), text)
    store
end
_te_log(dir, vn = "A") = load_label_edits(dir, vn)
_te_run(b, a) = [0 => [LabelEditRun(0, 0, 1, UInt32(b), UInt32(a))]]
_te_runs(ids, a) = [0 => [LabelEditRun(i, 0, 1, UInt32(b), UInt32(a)) for (i, b) in enumerate(ids)]]
_te_stamp(e::TrackEdit, stored) = TrackEdit(e.cells, e.ops, e.changes, track_stamp(stored))
# one action on the tracks as the log shows them over `stored`
function _te_do!(dir, stored, kind; kw...)
    st = _te_log(dir)
    e = track_edit(replay_track_edits(stored, st.edits).frame, kind; kw...)
    append_label_edit!(dir, "A", st; kind, e.t, e.cell, track = _te_stamp(e.track, stored))
    e
end

@testset "track edits: each action, and what its line says" begin
    # 1 and 2 swap at frame 4; 3 is untouched
    df = _te_frame((1, 0:7), (2, 0:7), (3, 2:5), (0, 6:6))
    e = track_edit(df, "track_link"; track_id = 1, label = 204)
    @test _te_cells(e.frame, 1) == Set([_te_label.(1, 0:3); _te_label.(2, 4:7)])
    @test _te_cells(e.frame, 2) == Set(_te_label.(2, 0:3))
    @test (e.cell, e.t, e.track.cells) == (204, 4, Dict("from" => 103, "to" => 204))
    # the end cut off is one new track; each changed cell is named with its track before and after
    cut = only(setdiff(track_ids_present(e.frame), 1:3))
    @test _te_cells(e.frame, cut) == Set(_te_label.(1, 4:7))
    @test Set(e.track.changes) == Set([[(label = _te_label(1, t), before = 1, after = cut) for t in 4:7];
                                       [(label = _te_label(2, t), before = 2, after = 1) for t in 4:7]])
    give = track_link_give_back(df, e.frame, 1, 204)
    @test give == (trackId = cut, other = 2)
    back = track_edit(e.frame, "track_give_back"; track_id = give.trackId, other = give.other)
    @test _te_cells(back.frame, 2) == Set([_te_label.(2, 0:3); _te_label.(1, 4:7)])      # they traded
    @test back.track.cells == Dict("from" => 203, "to" => 104)
    # nothing to give back: no end cut off, or the clicked track is taken whole, or the cell had none
    d = _te_frame((1, 0:3), (2, 0:7), (3, 2:5), (0, 6:6), (4, 0:7))
    @test track_link_give_back(d, track_edit(d, "track_link"; track_id = 1, label = 204).frame, 1, 204) === nothing
    @test track_link_give_back(d, track_edit(d, "track_link"; track_id = 4, label = 302).frame, 4, 302) === nothing
    @test track_link_give_back(d, track_edit(d, "track_link"; track_id = 4, label = 906).frame, 4, 906) === nothing

    e = track_edit(df, "track_break"; label = 103)
    @test _te_cells(e.frame, 1) == Set(_te_label.(1, 0:2)) && _te_cells(e.frame, 4) == Set(_te_label.(1, 3:7))
    @test e.track.cells == Dict("label" => 103)
    e = track_edit(df, "track_points_remove"; labels = [103, 906, 303])        # 906 has no track already
    @test _te_cells(e.frame, 1) == setdiff(_te_cells(df, 1), 103) && _te_cells(e.frame, 3) == setdiff(_te_cells(df, 3), 303)
    @test e.track.cells == Dict("labels" => [103, 303])
    e = track_edit(df, "track_remove"; track_id = 3)
    @test isempty(_te_cells(e.frame, 3)) && nrow(e.frame) == nrow(df) && e.track.cells == Dict("label" => 302)
    @test _te_same(df, _te_frame((1, 0:7), (2, 0:7), (3, 2:5), (0, 6:6)))       # none of it changed its input

    for (kind, kw) in (("track_link", (; track_id = 1, label = 999)), ("track_link", (; track_id = 1, label = 104)),
                       ("track_link", (; track_id = 3, label = 101)), ("track_break", (; label = 100)),
                       ("track_break", (; label = 906)), ("track_points_remove", (; labels = [906])),
                       ("track_remove", (; track_id = 9)), ("track_give_back", (; track_id = 1, other = 2)),
                       ("track_give_back", (; track_id = 9, other = 2)), ("track_smudge", (;)))
        @test_throws ArgumentError track_edit(df, kind; kw...)
    end
end

@testset "track edits: a track from a cell in none, and such a cell into a track" begin
    # 9 ends at 3 and is the mother of 2, found from 6 on, and of 3; 2 misses 8. 904, 905, 908 have no track
    df = _te_frame((9, 0:3), (2, [6, 7, 9], 9), (3, 4:9, 9), (0, [4, 5, 8]))
    df[!, :track_source] = Vector{Union{Missing,String}}([isnan(i) ? missing : "A" for i in df.track_id])
    kin(d, id) = only(unique(Tuple.(eachrow(d[isequal.(d.track_id, Float64(id)), [:track_parent, :track_root, :track_generation]]))))
    others(d, id) = d[.!isequal.(d.track_id, Float64(id)) .& (d.label .!= 904) .& (d.label .!= 905) .& (d.label .!= 908), :]

    e = track_edit(df, "track_start"; label = 904)
    new = only(setdiff(track_ids_present(e.frame), (2, 3, 9)))
    @test _te_cells(e.frame, new) == Set(904) && kin(e.frame, new) == (new, new, 0)          # a track without a mother
    @test (e.cell, e.t, e.track.cells) == (904, 4, Dict("label" => 904))
    @test e.track.changes == [(label = 904, before = 0, after = new)] && _te_same(others(e.frame, new), others(df, new))

    # before its first cell: the same track, the same mother, the same population; its sister as before
    e = track_edit(df, "track_add"; track_id = 2, label = 904)
    @test _te_cells(e.frame, 2) == Set([904; _te_label.(2, [6, 7, 9])]) && kin(e.frame, 2) == (9, 9, 1)
    @test kin(e.frame, 3) == (9, 9, 1) && _te_same(others(e.frame, 2), others(df, 2))
    @test only(e.frame.track_source[e.frame.label .== 904]) == "A"
    @test (e.cell, e.t, e.track.cells) == (904, 4, Dict("from" => 206, "to" => 904))
    @test e.track.changes == [(label = 904, before = 0, after = 2)]
    # in a gap and after the end: nothing is cut off, unlike a link there
    e = track_edit(df, "track_add"; track_id = 2, label = 908)
    @test _te_cells(e.frame, 2) == Set([908; _te_label.(2, [6, 7, 9])]) && track_ids_present(e.frame) == [2, 3, 9]
    @test _te_cells(track_edit(df, "track_add"; track_id = 9, label = 908).frame, 9) == Set([908; _te_label.(9, 0:3)])

    said(kind; kw...) = try track_edit(df, kind; kw...); "" catch err; err isa ArgumentError ? err.msg : rethrow() end
    @test occursin("already has a cell in this frame", said("track_add"; track_id = 3, label = 904))
    @test occursin("already in track 3", said("track_add"; track_id = 2, label = 304))
    @test occursin("already in track 3", said("track_start"; label = 304))
    @test occursin("no cells", said("track_add"; track_id = 77, label = 904))
    @test all(k -> occursin("not in the cell table", said(k; track_id = 2, label = 999)), ("track_start", "track_add"))

    # through the log: a line and an undo step each, and no word an older line can hold
    mktempdir() do dir
        _te_store(dir); start_label_edits!(dir, "A", joinpath(dir, "labels", "A.zarr"); max_id = 999)
        now() = replay_track_edits(df, _te_log(dir).edits).frame
        _te_do!(dir, df, "track_start"; label = 904)
        _te_do!(dir, df, "track_add"; track_id = new, label = 905)              # goes on with it
        _te_do!(dir, df, "track_add"; track_id = 2, label = 908)
        both = now()
        @test _te_cells(both, new) == Set([904, 905]) && _te_cells(both, 2) == Set([908; _te_label.(2, [6, 7, 9])])
        by_ops = copy(df); apply_track_ops!(by_ops, [op for x in _te_log(dir).edits for op in x.track.ops])
        @test _te_same(both, by_ops)
        @test [x["summary"] for x in Cecelia.track_edit_journal(_te_log(dir).edits)] ==
              ["track started from cell 904", "cell 905 added to the track of cell 904", "cell 908 added to the track of cell 207"]
        for n in (2, 1, 0); step_label_edits!(dir, "A", _te_log(dir), :undo); @test length(_te_log(dir).edits) == n; end
        @test _te_same(now(), df)
        for _ in 1:3; step_label_edits!(dir, "A", _te_log(dir), :redo); end
        @test _te_same(now(), both)
    end
end

@testset "track edits: the log holds outlines and tracks in one undo order" begin
    mktempdir() do dir
        _te_store(dir); start_label_edits!(dir, "A", joinpath(dir, "labels", "A.zarr"); max_id = 999)
        # 1 misses frame 3
        stored = _te_frame((1, [0, 1, 2, 4, 5]), (2, 0:5))
        now() = replay_track_edits(stored, _te_log(dir).edits)
        @test _te_same(now().frame, stored)
        # drawn into 1: one line with pixels and track
        st = _te_log(dir)
        e = LabelEdit(1, "draw", 3, st.next_id, _te_run(0, st.next_id), Int[], true, nothing)
        shape = replay_outline(stored, e)
        @test isnan(only(shape.track_id[shape.label .== 1000]))
        j = track_join_new_cell(shape, 1000, 1)
        @test track_join_new_cell(shape, 1000, 2) === nothing && track_join_new_cell(shape, 1000, 7) === nothing
        append_label_edit!(dir, "A", st; kind = "draw", t = 3, cell = 1000, planes = e.planes, gone = Int[],
                           track = _te_stamp(j.track, stored))
        with_drawn = Set([_te_label.(1, [0, 1, 2, 4, 5]); 1000])
        @test _te_cells(now().frame, 1) == with_drawn
        # a link to the cell just drawn: 2 goes on with it
        _te_do!(dir, stored, "track_link"; track_id = 2, label = 1000)
        two = Set([_te_label.(2, 0:2); 1000; _te_label.(1, 4:5)])
        @test _te_cells(now().frame, 2) == two
        # the cell the link was cut at is merged away: the replay still works, in the order things were done
        append_label_edit!(dir, "A", _te_log(dir); kind = "merge", t = 3, cell = 1000, planes = _te_run(203, 1000), gone = [203])
        r = now()
        @test r.problem === nothing && _te_cells(r.frame, 2) == two && !(203 in r.frame.label)
        @test (length(r.live), length(r.stale)) == (2, 0)
        # what it came to, against the table: 203 is gone, 1000 is new
        net = track_net_changes(stored, r.frame)
        after = Dict(c.label => c.after for c in net.changes)
        @test after[203] == 0 && after[104] == after[105] == 2 && after[204] == after[205] != 2
        @test Set(keys(after)) == Set([203, 104, 105, 204, 205]) && net.added == [(label = 1000, t = 3, track = 2, source = "")]

        st = _te_log(dir)
        @test [e.kind for e in st.edits] == ["draw", "track_link", "merge"] && st.edits[1].track !== nothing
        @test collect(keys(st.runs)) == [(3, 0)] && length(st.runs[(3, 0)]) == 2        # the link has no pixels
        # pixel readers of the same log
        @test [d["op"] for d in Cecelia.label_edit_journal(st.edits)] == ["label.draw", "label.merge"]
        q = Cecelia.label_update_qc(st.edits, 2, Dict("nBefore" => 10, "nOtherChanged" => 0, "nAdded" => 1, "nRemoved" => 1))
        @test q.metrics["nEdits"] == 2
        @test pending_label_edits(dir, "A", joinpath(dir, "labels", "A.zarr")) == 3

        step_label_edits!(dir, "A", _te_log(dir), :undo); step_label_edits!(dir, "A", _te_log(dir), :undo)
        @test _te_cells(now().frame, 1) == with_drawn
        step_label_edits!(dir, "A", _te_log(dir), :undo)                  # pixels and track, in one step
        @test _te_same(now().frame, stored)
        for _ in 1:3; step_label_edits!(dir, "A", _te_log(dir), :redo); end
        @test _te_cells(now().frame, 2) == two
        # a line that no longer does what it did is reported, and nothing after it is guessed at
        forged = _te_log(dir).edits
        t2 = forged[2].track
        forged[2] = LabelEdit(2, "track_link", 3, 1000, [], Int[], false, TrackEdit(t2.cells, t2.ops, t2.changes[2:end], t2.stamp))
        r = replay_track_edits(stored, forged)
        @test r.problem.seq == 2 && _te_cells(r.frame, 1) == with_drawn && !(203 in r.frame.label)
        forged[2] = LabelEdit(2, "track_link", 3, 1000, [], Int[], false,
            TrackEdit(t2.cells, [Dict{String,Any}("op" => "track.remove", "trackIds" => [77]), t2.ops...], t2.changes, t2.stamp))
        @test replay_track_edits(stored, forged).problem === nothing        # an op that changes nothing is no disagreement
        forged[2] = LabelEdit(2, "track_link", 3, 1000, [], Int[], false,
            TrackEdit(t2.cells, [Dict{String,Any}("op" => "track.split", "trackId" => 77, "atT" => 3)], t2.changes, t2.stamp))
        @test occursin("77", replay_track_edits(stored, forged).problem.why)
    end
end

@testset "track edits: logs from before tracks read as they did" begin
    run(b, a, n = 2) = Dict("z" => 1, "runs" => [[0, 0, n, b, a]])
    line(kind, seq, cell, runs...) = Dict{String,Any}("kind" => kind, "seq" => seq, "t" => 4, "cell" => cell, "planes" => collect(runs))
    lines = [Dict{String,Any}("kind" => "log", "id" => "L", "seq" => 0, "storeRev" => "r", "checksum" => "c", "maxId" => 10),
             line("draw", 1, 11, run(0, 11)), line("draw", 2, 5, run(0, 5), run(7, 5)), line("split", 3, 12, run(5, 12)),
             line("merge", 4, 3, run(8, 3), run(9, 3)), line("delete", 5, 0, run(2, 0), run(6, 0)), line("erase", 6, 0, run(4, 0))]
    st = Cecelia.fold_label_edits(lines)
    # a draw over 7 and an erase of 4 may have taken all of them: their lines can't tell, so they count as there
    @test [e.gone for e in st.edits] == [[], [], [], [8, 9], [2, 6], []]
    @test [e.isnew for e in st.edits] == [true, false, true, false, false, false]
    @test all(e -> e.track === nothing, st.edits) && length(st.runs[(4, 1)]) == 9
    @test (st.id, st.store_rev, st.checksum, st.seq, st.next_id, st.applied) == ("L", "r", "c", 6, 13, false)
    st = Cecelia.fold_label_edits([lines; Dict{String,Any}("kind" => "undo", "seq" => 7, "of" => 6);
                                   Dict{String,Any}("kind" => "applied", "seq" => 8, "upTo" => 4)])
    @test ([e.seq for e in st.edits], isempty(st.undone), st.applied, st.checksum) == ([5], true, true, "")
    # with the field, it is believed
    st = Cecelia.fold_label_edits([lines[1], merge(line("erase", 1, 0, run(4, 0), run(5, 0)), Dict("gone" => [4]))])
    @test only(st.edits).gone == [4]
    # a line needs a kind the reader knows, and a track kind its track part
    dir = mktempdir(); tr = Cecelia.TrackEdit(Dict{String,Any}(), Dict{String,Any}[], Cecelia.TrackChange[], "")
    @test_throws ArgumentError Cecelia.append_label_edit!(dir, "A", st; kind = "track_break", t = 0, cell = 1)
    @test_throws ArgumentError Cecelia.append_label_edit!(dir, "A", st; kind = "nonsense", t = 0, cell = 1, track = tr)
    # cell 1 is a cell like any other, and the pixels a merge takes from nowhere (0) are none; the highest id is not new
    st = Cecelia.fold_label_edits([lines[1], line("merge", 1, 3, run(1, 3), run(0, 3)), line("paint", 2, 10, run(0, 10))])
    @test ([e.gone for e in st.edits], [e.isnew for e in st.edits]) == ([[1], []], [false, false])
end

@testset "track edits: made on other tracks, they are counted, not applied, and can be retired" begin
    @test track_stamp([1, 2, 3], [4.0, NaN, 5.0]) == track_stamp([3.0, 1.0, 2.0], [5, 4, 0]) == track_stamp([2, 3, 1], [-1.0, 5.0, 4.0])
    @test allunique([track_stamp([1, 2, 3], [4.0, NaN, 5.0]), track_stamp([1, 2, 3], [4.0, 5.0, NaN]),
                     track_stamp([1, 2, 4], [4.0, NaN, 5.0]), track_stamp([1, 2], [4.0, NaN]), track_stamp([1, 2, 3], [4.0, NaN, 6.0])])
    mktempdir() do dir
        _te_store(dir); start_label_edits!(dir, "A", joinpath(dir, "labels", "A.zarr"); max_id = 999)
        old = _te_frame((1, 0:5), (2, 0:5))
        st = _te_log(dir)
        j = track_join_new_cell(replay_outline(old, LabelEdit(1, "draw", 6, 1000, _te_run(0, 1000), Int[], true, nothing)), 1000, 1)
        append_label_edit!(dir, "A", st; kind = "draw", t = 6, cell = 1000, planes = _te_run(0, 1000), gone = Int[], track = _te_stamp(j.track, old))
        _te_do!(dir, old, "track_break"; label = 203)
        # tracked again: the same cells, other tracks
        new = _te_frame((1, 0:5), (2, 0:5)); new.track_id = replace(new.track_id, 1.0 => 5.0, 2.0 => 1.0)
        r = replay_track_edits(new, _te_log(dir).edits)
        @test (r.live, r.stale, r.problem) == ([], [1, 2], nothing)
        @test _te_cells(r.frame, 5) == Set(_te_label.(1, 0:5)) && 1000 in r.frame.label       # the outline is applied
        _te_do!(dir, new, "track_break"; label = 105)
        r = replay_track_edits(new, _te_log(dir).edits)
        @test (r.live, r.stale) == ([3], [1, 2]) && _te_cells(r.frame, 5) == Set(_te_label.(1, 0:4))
        step_label_edits!(dir, "A", _te_log(dir), :undo)
        retire_track_edits!(dir, "A", _te_log(dir), r.stale)
        st = _te_log(dir)
        # the drawn cell stays, without its track part; the break had nothing else; no redo over it
        @test [(e.seq, e.track === nothing) for e in st.edits] == [(1, true)] && isempty(st.undone)
        @test st.seq == 5 && st.next_id == 1001 && step_label_edits!(dir, "A", st, :redo) === nothing
        @test step_label_edits!(dir, "A", st, :undo).cell == 1000
        @test _te_same(replay_track_edits(new, _te_log(dir).edits).frame, new)
        @test step_label_edits!(dir, "A", _te_log(dir), :redo).track === nothing
    end
end

@testset "track edits: the log finds the mask its latest update left" begin
    mktempdir() do dir
        store = _te_store(dir; text = "first")
        start_label_edits!(dir, "A", store; max_id = 9)
        ours() = label_edits_match(_te_log(dir), store)
        applied(; kw...) = Cecelia.mark_label_edits_applied!(dir, "A", _te_log(dir), _te_log(dir).seq; kw...)
        here() = (; run_id = "t1", rev = Cecelia.store_rev(store), checksum = Cecelia.label_store_checksum(store))
        # tracks only: the mask is not rewritten, so it has no mark
        applied(; here()...)
        @test ours() && last(Cecelia.read_jsonl(label_edits_path(dir, "A"))).runId == "t1"
        write(joinpath(store, ".zattrs"), "{\"scale\": 1}")
        @test ours()                                                # known by its pixels when the fingerprint moved
        # segmented again under the same name
        _te_store(dir; text = "second"); @test !ours()
        # an update that left another mask: that one counts, and the one before it no longer
        applied(; here()...); @test ours()
        _te_store(dir; text = "first"); @test !ours()
        # the store's own mark still does
        write(joinpath(store, ".zattrs"), JSON3.write(Dict("cecelia" => Dict("labelEdits" => Dict("log" => _te_log(dir).id)))))
        @test ours()
        # a line from before the mask was recorded: only the mark
        rm(joinpath(store, ".zattrs")); applied(); @test !ours()
    end
end

# ── Random sequences against a second description of what the actions mean ─────────────────────────
# The model keeps `label => (t, group)` and knows nothing of ids, ops or lineage. An edit is what it does to that,
# as an outline part and a track part. Undo, redo, retire and a new tracking run act on the list of edits.

const _TeCells = Dict{Int,Tuple{Int,Int}}
_te_group(m, l) = haskey(m, l) ? m[l][2] : 0
_te_of(m, g) = [l for (l, (_, h)) in m if h == g]
_te_fresh(m) = maximum((g for (_, g) in values(m)); init = 0) + 1000
_te_set!(m, ls, g) = foreach(l -> m[l] = (m[l][1], g), ls)

function _te_model_track!(m, kind, a, b)
    if kind == "track_link"                       # a's track goes on with b
        g, t, h, end_ = _te_group(m, a), m[b][1], _te_group(m, b), _te_fresh(m)
        rest = h == 0 ? [b] : [l for l in _te_of(m, h) if m[l][1] >= t]
        _te_set!(m, [l for l in _te_of(m, g) if m[l][1] >= t], end_)
        _te_set!(m, rest, g)
    elseif kind == "track_break"
        g, t = _te_group(m, a), m[a][1]
        _te_set!(m, [l for l in _te_of(m, g) if m[l][1] >= t], _te_fresh(m))
    elseif kind == "track_points_remove"
        _te_set!(m, [a, b], 0)
    elseif kind == "track_remove"
        _te_set!(m, _te_of(m, _te_group(m, a)), 0)
    elseif kind == "track_start"
        _te_set!(m, [a], _te_fresh(m))
    elseif kind == "track_add"                    # b joins a's track
        _te_set!(m, [b], _te_group(m, a))
    elseif kind == "draw"                         # the new cell a joins b's track
        _te_set!(m, [a], _te_group(m, b))
    end
end
# … and whether it can be done at all
function _te_model_can(m, kind, a, b)
    ga = _te_group(m, a)
    before(g, t) = any(l -> m[l][1] < t, _te_of(m, g))
    kind == "track_link" ? ga != 0 && ga != _te_group(m, b) && before(ga, m[b][1]) :
    kind == "track_break" ? ga != 0 && before(ga, m[a][1]) :
    kind == "track_points_remove" ? ga != 0 || _te_group(m, b) != 0 :
    kind == "track_start" ? ga == 0 :
    kind == "track_add" ? ga != 0 && _te_group(m, b) == 0 && !any(l -> m[l][1] == m[b][1], _te_of(m, ga)) :
    kind == "track_remove" ? ga != 0 : (g = _te_group(m, b)) != 0 && !any(l -> m[l][1] == m[a][1], _te_of(m, g))
end
_te_tracks(m) = (Set(Set(_te_of(m, g)) for g in unique(g for (_, g) in values(m)) if g != 0),
                 Dict(l => t for (l, (t, _)) in m))
_te_tracks(df::DataFrame) = (Set(_te_cells(df, id) for id in track_ids_present(df)), Dict(Int.(df.label) .=> Int.(df.centroid_t)))

@testset "track edits: random edits, undo, redo, re-tracking and retiring agree with the model" begin
    n_done = Dict{String,Int}()
    done!(k) = n_done[k] = get(n_done, k, 0) + 1
    mktempdir() do root
        for seed in 1:300
            rng = MersenneTwister(seed)
            dir = joinpath(root, string(seed)); _te_store(dir)
            store = joinpath(dir, "labels", "A.zarr")
            stored = _te_frame((1, 0:rand(rng, 3:6)), (2, rand(rng, 0:2):6), (3, 4:6, 1), (4, rand(rng, 0:5, 1)), (0, rand(rng, 0:6, 1)))
            start_label_edits!(dir, "A", store; max_id = maximum(stored.label))
            model_of(df) = _TeCells(Int(l) => (Int(t), isnan(x) ? 0 : Int(x)) for (l, t, x) in zip(df.label, df.centroid_t, df.track_id))
            key(df) = Dict(Int(l) => isnan(x) ? 0 : Int(x) for (l, x) in zip(df.label, df.track_id))    # which tracks these are
            edits, undone = Any[], Any[]            # (outline!, track! or nothing, key)
            model() = (m = model_of(stored); for (o!, t!, k) in edits
                           o!(m); t! !== nothing && k == key(stored) && t!(m)
                       end; m)
            shown() = replay_track_edits(stored, _te_log(dir).edits)
            for _ in 1:14
                what = !isempty(undone) && rand(rng) < 0.3 ? "redo" : rand(rng, ("new", "new", "gone", "erase", "split", "track", "track", "track", "track", "track", "undo", "redo", "retrack", "applied"))
                st, m, now = _te_log(dir), model(), shown()
                isempty(m) && break
                ls = sort!(collect(keys(m))); a, b = rand(rng, ls), rand(rng, ls)
                push_edit!(o!, t!) = (push!(edits, (o!, t!, key(stored))); empty!(undone))
                if what == "new"                    # sometimes over the cells of that frame, into a track or not
                    t, c = rand(rng, 0:6), st.next_id
                    over = rand(rng, Bool) ? Int[] : [l for l in ls if m[l][1] == t && rand(rng, Bool)]
                    outline!(m) = (m[c] = (t, 0); foreach(l -> delete!(m, l), over))
                    e = LabelEdit(st.seq + 1, "draw", t, c, _te_runs([0; over], c), over, true, nothing)
                    m2 = copy(m); outline!(m2)
                    can = haskey(m2, b) && _te_model_can(m2, "draw", c, b)
                    j = (haskey(m2, b) && _te_group(m2, b) != 0) ? track_join_new_cell(replay_outline(now.frame, e), c,
                            Int(only(now.frame.track_id[now.frame.label .== b]))) : nothing
                    @test (j !== nothing) == can
                    append_label_edit!(dir, "A", st; kind = "draw", t, cell = c, planes = e.planes, gone = over,
                                       track = j === nothing ? nothing : _te_stamp(j.track, stored))
                    push_edit!(outline!, can ? (m -> _te_model_track!(m, "draw", c, b)) : nothing); done!(can ? "drawn into" : "drawn")
                elseif what == "gone"               # a merge into another cell of the frame, or a delete
                    t = m[a][1]
                    ids = [l for l in ls if m[l][1] == t && l != a && rand(rng, Bool)]
                    into = isempty(ids) || rand(rng, Bool) ? 0 : a
                    into == 0 && push!(ids, a)
                    append_label_edit!(dir, "A", st; kind = into == 0 ? "delete" : "merge", t, cell = into, planes = _te_runs(ids, into))
                    push_edit!(m -> foreach(l -> delete!(m, l), ids), nothing); done!(into == 0 ? "delete" : "merge")
                elseif what == "erase"              # part of a, all of a
                    all_of_it = rand(rng, Bool)
                    append_label_edit!(dir, "A", st; kind = "erase", t = m[a][1], cell = 0, planes = _te_run(a, 0), gone = all_of_it ? [a] : Int[])
                    push_edit!(m -> all_of_it && delete!(m, a), nothing); done!("erase")
                elseif what == "split"
                    c, t = st.next_id, m[a][1]
                    append_label_edit!(dir, "A", st; kind = "split", t, cell = c, planes = _te_run(a, c), gone = Int[])
                    push_edit!(m -> m[c] = (t, 0), nothing); done!("split")
                elseif what == "track"
                    kind = rand(rng, ("track_link", "track_link", "track_break", "track_points_remove", "track_remove", "track_start", "track_add"))
                    loose = [l for l in ls if _te_group(m, l) == 0]
                    kind == "track_add" && !isempty(loose) && (b = rand(rng, loose))
                    id(l) = _te_group(m, l) == 0 ? 0 : Int(only(now.frame.track_id[now.frame.label .== l]))
                    can = _te_model_can(m, kind, a, b)
                    e = try
                        track_edit(now.frame, kind; track_id = id(a), label = kind in ("track_link", "track_add") ? b : a, labels = [a, b])
                    catch err
                        err isa ArgumentError || rethrow()
                        # the one refusal the model has no notion of: a daughter that would take in her mother
                        occursin("ancestor", err.msg) || @test !can
                        continue
                    end
                    @test can
                    kind in ("track_link", "track_add") && @test id(a) == Int(only(e.frame.track_id[e.frame.label .== b]))    # it keeps its id
                    append_label_edit!(dir, "A", st; kind, e.t, e.cell, track = _te_stamp(e.track, stored))
                    push_edit!(m -> nothing, m -> _te_model_track!(m, kind, a, b)); done!(kind)
                elseif what in ("undo", "redo")
                    from, to = what == "undo" ? (edits, undone) : (undone, edits)
                    @test (step_label_edits!(dir, "A", st, Symbol(what)) === nothing) == isempty(from)
                    isempty(from) || (push!(to, pop!(from)); done!(what))
                elseif what == "retrack"      # the same cells, one track per cell of each frame
                    stored = copy(stored)
                    for t in unique(stored.centroid_t)
                        rows = findall(==(t), stored.centroid_t)
                        stored.track_id[rows] = shuffle(rng, 11:10+length(rows))
                    end
                    stored.track_parent = copy(stored.track_id); stored.track_root = copy(stored.track_id); stored.track_generation .= 0.0
                    if rand(rng, Bool)
                        old = shown().stale
                        @test length(old) == count(((_, t!, k),) -> t! !== nothing && k != key(stored), edits)
                        retire_track_edits!(dir, "A", _te_log(dir), old)
                        edits = [(o!, k == key(stored) ? t! : nothing, k, s) for ((o!, t!, k), s) in zip(edits, [e.seq for e in st.edits])]
                        alone = Set(e.seq for e in st.edits if isempty(e.planes) && e.seq in old)      # nothing left of these
                        edits = Any[(o!, t!, k) for (o!, t!, k, s) in edits if !(s in alone)]
                        empty!(undone); done!("retired")
                    end
                elseif what == "applied" && isempty(now.stale)   # what is shown is written, and the log goes on
                    stored = now.frame
                    Cecelia.mark_label_edits_applied!(dir, "A", st, st.seq; rev = Cecelia.store_rev(store), checksum = Cecelia.label_store_checksum(store))
                    empty!(edits); empty!(undone); done!("applied")
                end
                r = shown()
                @test r.problem === nothing
                @test _te_tracks(r.frame) == _te_tracks(model())
                @test length(r.live) + length(r.stale) == count(((_, t!, _),) -> t! !== nothing, edits)
                @test length(_te_log(dir).edits) == length(edits)
                # what the viewer lays over the table gives the tracks shown
                net = track_net_changes(stored, r.frame)
                at = merge(key(stored), Dict(c.label => c.after for c in net.changes), Dict(c.label => c.track for c in net.added))
                @test all(at[Int(l)] == (isnan(x) ? 0 : Int(x)) for (l, x) in zip(r.frame.label, r.frame.track_id))
            end
            while step_label_edits!(dir, "A", _te_log(dir), :undo) !== nothing; end
            @test _te_same(shown().frame, stored)
        end
    end
    # every action was reached often enough to mean something
    @test [k => get(n_done, k, 0) for k in ("drawn", "drawn into", "delete", "merge", "erase", "split", "track_link", "track_break",
                                             "track_points_remove", "track_remove", "track_start", "track_add", "undo", "redo", "retired", "applied") if get(n_done, k, 0) < 30] == []
end

@testset "track edits: a cell taken over by a track gets the source of that track" begin
    # 1 was tracked for population A, 2 and 3 for B; 9.. have no track and no source
    df = _te_frame((1, 0:1), (2, 1:5), (3, 4:5), (0, 2:2))
    df[!, :track_source] = Vector{Union{Missing,String}}([isnan(i) ? missing : i == 1 ? "A" : "B" for i in df.track_id])
    of(net) = Dict(c.label => (c.after, c.source) for c in net.changes)
    linked = track_edit(df, "track_link"; track_id = 1, label = _te_label(2, 2)).frame
    @test of(track_net_changes(df, linked)) == Dict(_te_label(2, t) => (1, "A") for t in 2:5)
    # a chain: the part split off keeps what it had taken over, and hands it on
    broken = track_edit(linked, "track_break"; label = _te_label(2, 3)).frame
    part = only(setdiff(track_ids_present(broken), 1:3))
    chain = track_edit(broken, "track_link"; track_id = part, label = _te_label(3, 5)).frame
    net = track_net_changes(df, chain)
    @test of(net)[_te_label(3, 5)] == (part, "A") && of(net)[_te_label(2, 2)] == (1, "A") && !haskey(of(net), _te_label(3, 4))
    # the same track with another source is a change too; a cell that is gone has none
    @test isempty(track_net_changes(df, copy(df)).changes)
    same = copy(df); same[same.label .== 201, :track_source] .= "A"
    @test track_net_changes(df, same).changes == [(label = 201, before = 2, after = 2, source = "A")]
    @test track_net_changes(df, df[df.label .!= 902, :]).changes == []
    # a tracked cell that is gone: no track, no source
    @test track_net_changes(df, df[df.label .!= 201, :]).changes == [(label = 201, before = 2, after = 0, source = "")]
    @test only(track_net_changes(df[df.label .!= 100, :], df).added) == (label = 100, t = 0, track = 1, source = "A")
end

@testset "track edits: a line cut short by a kill is not in force, whole or in part" begin
    mktempdir() do dir
        _te_store(dir); start_label_edits!(dir, "A", joinpath(dir, "labels", "A.zarr"); max_id = 999)
        path = label_edits_path(dir, "A")
        stored = _te_frame((1, 0:2), (2, 0:4))
        _te_do!(dir, stored, "track_break"; label = 203)
        before, was = read(path), replay_track_edits(stored, _te_log(dir).edits).frame
        # an outline and a track part in one line: never one without the other
        st = _te_log(dir)
        shape = replay_outline(was, LabelEdit(2, "draw", 3, 1000, _te_run(0, 1000), Int[], true, nothing))
        j = track_join_new_cell(shape, 1000, 1)
        append_label_edit!(dir, "A", st; kind = "draw", t = 3, cell = 1000, planes = _te_run(0, 1000), gone = Int[], track = _te_stamp(j.track, stored))
        line = read(path)[length(before)+1:end]
        whole = findlast(==(UInt8('}')), line)
        for n in 1:whole-1
            write(path, [before; line[1:n]])
            st = _te_log(dir)
            (length(st.edits) == 1 && isempty(st.runs) && st.next_id == 1000 && st.seq == 1) || @test (n, st) === nothing
        end
        # the next edit goes on from there, on a line of its own, and can be undone
        write(path, [before; line[1:whole÷2]])
        _te_do!(dir, stored, "track_link"; track_id = 1, label = 203)
        r = replay_track_edits(stored, _te_log(dir).edits)
        @test (r.problem, length(r.live)) == (nothing, 2) && _te_cells(r.frame, 1) == Set([_te_label.(1, 0:2); _te_label.(2, 3:4)])
        step_label_edits!(dir, "A", _te_log(dir), :undo)
        @test _te_same(replay_track_edits(stored, _te_log(dir).edits).frame, was)
        # an undo or a retire cut short did not happen
        whole_log = read(path)
        for act in (() -> step_label_edits!(dir, "A", _te_log(dir), :undo), () -> retire_track_edits!(dir, "A", _te_log(dir), [1]))
            write(path, whole_log); act()
            @test isempty(_te_log(dir).edits)
            write(path, read(path)[1:end-5])
            @test length(_te_log(dir).edits) == 1
        end
        # an edit that can't be saved leaves the log as it was
        write(path, whole_log)
        e = track_edit(was, "track_break"; label = 101).track
        broken = TrackEdit(e.cells, [Dict{String,Any}("op" => "track.split", "trackId" => 1, "atT" => NaN)], e.changes, "x")
        @test_throws Exception append_label_edit!(dir, "A", _te_log(dir); kind = "track_break", t = 1, cell = 101, track = broken)
        @test read(path) == whole_log
    end
end

@testset "track edits: which runs wait for them" begin
    mktempdir() do dir
        img = CciaImage(; uid = "w", name = "w", dir = mkpath(joinpath(dir, "1", "w")))
        write(state_file(img), JSON3.write(Dict("uid" => "w", "name" => "w", "labels" => Dict("A" => ["A.zarr"], "B" => ["B.zarr"]),
                                                "label_props" => Dict("A" => "A.h5ad", "B" => "B.h5ad"),
            "meta" => Dict("PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5))))
        img = Cecelia._load_image(img._dir)
        store = _te_store(img._dir)
        table = joinpath(img._dir, "labelProps", "A.h5ad")
        cells = [(_te_label(id, t), t, id) for id in 1:2 for t in 0:4]
        write_tiny_table(table, cells)
        stored = load_track_frame(table)
        @test _te_cells(stored, 2) == Set(_te_label.(2, 0:4)) && nrow(stored) == 10
        start_label_edits!(img._dir, "A", store; max_id = 999)
        why(fn, p...) = waiting_edits_refusal(img, fn, Dict{String,Any}(p...))
        track(vn = "A") = why("tracking.bayesian_tracking", "valueName" => vn)
        measure() = why("segment.measureLabels", "outputValueName" => "A", "intensityValueName" => "default")
        all_of_them() = [track(), why("tracking.bayesian_track_measures", "valueName" => "A"), why("tracking.correct", "valueName" => "A"),
                         why("tracking.correct_measures", "valueName" => "A"), measure()]
        @test all(isnothing, all_of_them())
        # an outline edit: tracks may not be replaced under it, the cells may be measured
        append_label_edit!(img._dir, "A", _te_log(img._dir); kind = "delete", t = 0, cell = 0, planes = _te_run(100, 0))
        @test (all(!isnothing, all_of_them()[1:4]), measure()) == (true, nothing)
        @test occursin("'A' has 1 edit waiting", track()) && occursin("Update measures or undo it", track())
        @test track("B") === nothing
        # these leave the tracks as they are, or bring a mask of their own
        @test why("tracking.track_measures", "valueName" => "A") === nothing
        @test why("segment.cellposeMeasure", "valueName" => "default", "outputValueName" => "A") === nothing
        @test why("segment.update_measures", "valueName" => "A") === nothing === why("tracking.update_tracks", "valueName" => "A")
        _te_do!(img._dir, stored, "track_break"; label = 203)
        @test occursin("1 track edit", measure()) && occursin("2 edits", track())

        # the run itself stops, whoever starts it, and so does deleting a track set
        logged = String[]
        @test run_task(Cecelia.MeasureLabels(), img, Dict{String,Any}("outputValueName" => "A", "intensityValueName" => "default");
                       on_log = l -> push!(logged, l)) === nothing
        @test any(l -> occursin("1 track edit waiting", l), logged) && last(read_run_log(img))["status"] == "failed"
        @test_throws "waiting in the viewer" Cecelia._tracks_delete!(img, Cecelia.AnalysisRun(; kind = "tracks", key = "", value_name = "A", label = "A"))
        # Update measures doesn't guess how to measure the tracks: it stops, and leaves the edits
        empty!(logged)
        @test Cecelia._run_task(Cecelia.SegmentUpdateMeasures(), img, Dict{String,Any}("valueName" => "A", "intensityValueName" => "default");
                                on_log = l -> push!(logged, l)) === nothing
        @test occursin("No record of how the tracks of 'A' were measured", only(logged)) && length(_te_log(img._dir).edits) == 2 && !_te_log(img._dir).applied

        # a later segmentation run that failed or was stopped left this mask as it was: the edit still waits on it
        ran(fn, p, status = "done") = Cecelia.append_run_log!(img, fn, get(Dict(p), "valueName", ""), status, Dict{String,Any}(p))
        ran("segment.measureLabels", ["outputValueName" => "A", "intensityValueName" => "default"])
        @test measure() !== nothing
        for status in ("failed", "cancelled")
            ran("segment.cellpose", ["valueName" => "default", "outputValueName" => "A"], status)
            @test measure() !== nothing && track() !== nothing
        end
        # tracks replaced since: this edit is not on them, a measure takes nothing more from it
        write_tiny_table(table, [(l, t, 3 - id) for (l, t, id) in cells])
        @test measure() === nothing && track() !== nothing
        write_tiny_table(table, cells)
        # drawn on a mask since replaced: nothing waits here
        _te_store(img._dir; text = "other")
        @test all(isnothing, all_of_them())

        # the other way round: which runs an edit waits for
        for (fn, p, busy) in (("tracking.bayesian_track_measures", ["valueName" => "A"], true), ("tracking.correct", ["valueName" => "A"], true),
                              ("tracking.update_tracks", ["valueName" => "A"], true),
                              ("segment.measureLabels", ["outputValueName" => "A"], true), ("tracking.track_measures", ["valueName" => "A"], false),
                              ("tracking.bayesian_tracking", ["valueName" => "B"], false))
            Cecelia.open_run_log!(img, fn, get(Dict(p), "valueName", ""), Dict{String,Any}(p); task_id = fn)
            @test track_task_running(img, "A") == busy
            close_run_log!(img, fn, "done")
        end
        @test !track_task_running(img, "A")
        # never tracked, no time
        write_tiny_table(table, cells; tracked = false)
        @test load_track_frame(table) === nothing && load_track_frame(joinpath(dir, "none.h5ad")) === nothing
    end
end
