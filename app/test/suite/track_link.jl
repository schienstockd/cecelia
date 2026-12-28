# `track_link_ops` (the viewer's Link), `track_link_mothers`, `track_link_daughters` and `track_changes`. Every expected
# value is worked out from the definition: "the selected track goes on with the clicked cell and the rest of its track; what it had from
# t on is its own track".

const _LINK_LINEAGE = [:track_id, :track_parent, :track_root, :track_generation, :cell_id]

# Rows (id, frames[, parent, root, generation]); a cell's label is 100id + frame, id 0 is untracked.
function _link_df(tracks...)
    df = DataFrame([(; label = Float64(100id + t), centroid_t = Float64(t), track_id = id == 0 ? NaN : Float64(id),
                       track_parent = Float64(get(kin, 1, id)), track_root = Float64(get(kin, 2, id)), track_state = 0.0,
                       track_generation = Float64(get(kin, 3, 0)), cell_id = 0.0)
                    for (id, ts, kin...) in tracks for t in ts])
    renumber_cell_ids!(df)
    df
end
_link!(df, a, label) = apply_track_ops!(df, track_link_ops(df, a, label))
_link_cells(df, id) = Set(Int.(df.label[isequal.(df.track_id, Float64(id))]))
_link_labels(id, ts) = Set(100id .+ ts)
# (parent, root, generation) of a track, which must be one value over its cells
_link_kin(df, id) = only(unique((Int(r.track_parent), Int(r.track_root), Int(r.track_generation))
                                for r in eachrow(df) if isequal(r.track_id, Float64(id))))
_link_join(a, b) = Dict("op" => "track.join", "trackIds" => [a, b])
_link_swap(a, b, t) = Dict("op" => "track.swap", "trackIds" => [a, b], "atT" => t)
_link_split(a, t) = Dict("op" => "track.split", "trackId" => a, "atT" => t)

@testset "Link repairs each kind of broken track" begin
    # 1: missed for frames 4-5
    df = _link_df((1, 0:3), (2, 6:9))
    @test track_link_ops(df, 1, 206) == [_link_join(1, 2)]
    _link!(df, 1, 206)
    @test _link_cells(df, 1) == union(_link_labels(1, 0:3), _link_labels(2, 6:9)) && track_ids_present(df) == [1]

    # 2: A (1) inside K (2) in frames 5-7, then found again as C (3)
    df = _link_df((1, 0:4), (2, 0:12), (3, 8:12))
    _link!(df, 1, 308)
    @test _link_cells(df, 1) == union(_link_labels(1, 0:4), _link_labels(3, 8:12))
    @test _link_cells(df, 2) == _link_labels(2, 0:12)

    # 3: the same, but they changed places
    df = _link_df((1, 0:4), (2, 0:12), (3, 8:12))
    _link!(df, 1, 208)
    _link!(df, 2, 308)
    @test _link_cells(df, 1) == union(_link_labels(1, 0:4), _link_labels(2, 8:12))
    @test _link_cells(df, 2) == union(_link_labels(2, 0:7), _link_labels(3, 8:12))
    @test track_ids_present(df) == [1, 2]

    # 4: a jump at 5 is a Break, not a Link
    df = _link_df((1, 0:9))
    apply_track_ops!(df, [_link_split(1, 5)])
    @test _link_cells(df, 1) == _link_labels(1, 0:4) && _link_cells(df, 2) == _link_labels(1, 5:9)

    # 5: cut in two in frame 5; the other piece started track 2, which holds the cell afterwards
    df = _link_df((1, 0:5), (2, 5:9))
    _link!(df, 1, 206)
    @test _link_cells(df, 1) == union(_link_labels(1, 0:5), _link_labels(2, 6:9))
    @test _link_cells(df, 2) == _link_labels(2, 5:5)               # the piece the outline merge takes away

    # 6: the same, and track 1 went on to something else
    df = _link_df((1, 0:9), (2, 5:9))
    @test track_link_ops(df, 1, 206) == [_link_split(1, 6), _link_split(2, 6), _link_join(1, 4)]   # 3 is track 1's end
    _link!(df, 1, 206)
    @test _link_cells(df, 1) == union(_link_labels(1, 0:5), _link_labels(2, 6:9))
    @test _link_cells(df, 2) == _link_labels(2, 5:5) && _link_cells(df, 3) == _link_labels(1, 6:9)

    # 7: two cells traded tracks at 5: Link, then give the end back
    df = _link_df((1, 0:9), (2, 0:9))
    _link!(df, 1, 205)
    apply_track_ops!(df, [_link_join(2, 3)])
    @test _link_cells(df, 1) == union(_link_labels(1, 0:4), _link_labels(2, 5:9))
    @test _link_cells(df, 2) == union(_link_labels(2, 0:4), _link_labels(1, 5:9))
    @test track_ids_present(df) == [1, 2]
end

@testset "Link: untracked cells, gaps, refusals" begin
    # an untracked cell: only that cell joins, and the end is still split off
    df = _link_df((1, 0:9), (0, 5:6))
    @test track_link_ops(df, 1, 5) == [_link_split(1, 5), Dict("op" => "points.add", "labels" => [5], "trackId" => 1)]
    _link!(df, 1, 5)
    @test _link_cells(df, 1) == union(_link_labels(1, 0:4), Set([5])) && _link_cells(df, 2) == _link_labels(1, 5:9)
    @test isnan(only(df.track_id[df.label .== 6]))
    @test length(track_link_ops(_link_df((1, 0:3), (0, 5:5)), 1, 5)) == 1

    # the selected track's last cell is in the clicked frame: that one cell is cut off
    @test track_link_ops(_link_df((1, 0:5), (2, 5:9)), 1, 205) == [_link_split(1, 5), _link_join(1, 2)]

    # neither track has a cell just before or after the clicked one
    df = _link_df((1, [0, 2, 8, 9]), (2, [1, 5, 9]))
    _link!(df, 1, 205)
    @test _link_cells(df, 1) == Set([100, 102, 205, 209])
    @test _link_cells(df, 2) == Set([201]) && _link_cells(df, 3) == Set([108, 109])

    df = _link_df((1, 3:6), (2, 0:9), (0, 5:5))
    kept = copy(df)
    msg(f) = try f(); "" catch e; e isa ErrorException ? e.msg : rethrow() end
    @test occursin("no cell before t=3", msg(() -> track_link_ops(df, 1, 203)))
    @test occursin("no cell before", msg(() -> track_link_ops(df, 7, 203)))
    @test occursin("already in track 1", msg(() -> track_link_ops(df, 1, 105)))
    @test occursin("not in the table", msg(() -> track_link_ops(df, 1, 999)))
    track_link_ops(df, 1, 205); track_link_ops(df, 1, 5)
    @test isequal(df, kept)
end

@testset "Link twice = swap + join, lineage included" begin
    same(x, y) = all(isequal(x[!, c], y[!, c]) for c in _LINK_LINEAGE)
    # 2 = K, 3 = C, 4 = a track K trades with; `mother` divides at 10 into 5 and 6
    for mother in 2:4
        mk() = _link_df((1, 0:4), (2, 0:9), (3, 5:9), (4, 0:9), (5, 10:14, mother, mother, 1), (6, 10:14, mother, mother, 1))
        x, y = mk(), mk()
        apply_track_ops!(x, [_link_swap(2, 3, 5), _link_join(1, 3)])
        _link!(y, 1, 205); _link!(y, 2, 305)
        now = (1, 2, 4)[mother - 1]                                # K's end is now in 1, C in 2, 4 is untouched
        @test same(x, y) && _link_kin(y, 5) == _link_kin(y, 6) == (now, now, 1)

        x, y = mk(), mk()                                          # case 7; 7 is the end Link cut off
        apply_track_ops!(x, [_link_swap(2, 4, 5)])
        _link!(y, 2, 405); apply_track_ops!(y, [_link_join(4, 7)])
        now = (4, 3, 2)[mother - 1]
        @test same(x, y) && _link_kin(y, 5) == _link_kin(y, 6) == (now, now, 1)
    end
    # C is itself a daughter, of 8, whether K takes it at its first frame or later
    for t in (5, 7)
        mk() = _link_df((1, 0:4), (2, 0:9), (8, 0:4), (3, 5:9, 8, 8, 1), (4, 5:9, 8, 8, 1), (5, 10:12, 3, 8, 2), (6, 10:12, 3, 8, 2))
        x, y = mk(), mk()
        apply_track_ops!(x, t == 5 ? [_link_swap(2, 3, t), _link_join(1, 3)] : [_link_swap(2, 3, t)])
        if t == 5
            _link!(y, 1, 205); _link!(y, 2, 305)
        else
            _link!(y, 2, 307); apply_track_ops!(y, [_link_join(3, 9)])
        end
        @test same(x, y) && _link_kin(y, 5) == (2, 2, 1) && _link_kin(y, 4) == (8, 8, 1)
    end
end

# 9 divides at 4 into 2 and 3; 2 divides at 10 into 5 and 6
_link_family(rest...) = _link_df((9, 0:3), (2, 4:9, 9, 9, 1), (3, 4:9, 9, 9, 1), (5, 10:12, 2, 9, 2),
                                 (6, 10:12, 2, 9, 2), rest...)
_link_none = (joined = 0, cut = 0)

@testset "Link when a track is itself a daughter" begin
    lost!(df, a, label) = (m = track_link_mothers(df, a, label); _link!(df, a, label); m)

    # linked at its first frame: it leaves its mother for track 1, its daughters follow, its sister stays
    df = _link_family((1, 0:3))
    @test lost!(df, 1, 204) == (joined = 9, cut = 0)
    @test _link_cells(df, 1) == union(_link_labels(1, 0:3), _link_labels(2, 4:9)) && _link_kin(df, 1) == (1, 1, 0)
    @test _link_kin(df, 3) == (9, 9, 1) && _link_kin(df, 5) == _link_kin(df, 6) == (1, 1, 1)

    # linked later: its first part stays the daughter, the division goes to track 1
    df = _link_family((1, 0:5))
    @test lost!(df, 1, 206) == _link_none
    @test _link_cells(df, 2) == _link_labels(2, 4:5) && _link_kin(df, 2) == _link_kin(df, 3) == (9, 9, 1)
    @test _link_kin(df, 1) == (1, 1, 0) && _link_kin(df, 5) == _link_kin(df, 6) == (1, 1, 1)

    # the selected track is the daughter: it stays one, and its cut-off end takes the division as a new root (11)
    df = _link_family((10, 0:9))
    @test lost!(df, 2, 1006) == (joined = 0, cut = 9)
    @test _link_cells(df, 2) == union(_link_labels(2, 4:5), _link_labels(10, 6:9)) && _link_kin(df, 2) == (9, 9, 1)
    @test _link_cells(df, 11) == _link_labels(2, 6:9) && _link_kin(df, 11) == (11, 11, 0)
    @test _link_kin(df, 5) == _link_kin(df, 6) == (11, 11, 1) && _link_kin(df, 10) == (10, 10, 0)

    # a mother linked to her own daughter: one track, the sister still a daughter of it
    df = _link_family()
    @test lost!(df, 9, 204) == _link_none
    @test _link_cells(df, 9) == union(_link_labels(9, 0:3), _link_labels(2, 4:9)) && _link_kin(df, 9) == (9, 9, 0)
    @test _link_kin(df, 3) == (9, 9, 1) && _link_kin(df, 5) == (9, 9, 1)

    # two roots, one of which divides later: the daughters follow, nobody loses a mother
    df = _link_df((1, 0:9), (2, 0:9), (5, 10:12, 1, 1, 1), (6, 10:12, 1, 1, 1))
    @test lost!(df, 1, 205) == _link_none && _link_kin(df, 5) == (7, 7, 1)   # 7: the cut-off end

    # an untracked cell has no mother to lose; a daughter that ends before the clicked frame loses nothing
    @test track_link_mothers(_link_family((0, 12:12)), 5, 12) == (joined = 0, cut = 2)
    @test track_link_mothers(_link_family((0, 13:13)), 5, 13) == _link_none
end

@testset "Link: a mother linked at or after her division lives on beside her daughters" begin
    # 9 ends at 3 and divides at 4 into 2 and 3; 1 is another track
    @test track_link_daughters(_link_family((1, 0:9)), 9, 104) == [2, 3]             # at the division
    @test track_link_daughters(_link_family((1, 0:9)), 9, 107) == [2, 3]             # after it
    @test track_link_daughters(_link_family((0, 4:4)), 9, 4) == [2, 3]               # one cell in no track is enough
    @test track_link_daughters(_link_family((0, 3:3)), 9, 3) == Int[]                # before it: her end takes the division
    @test track_link_daughters(_link_family((1, 0:9)), 1, 902) == Int[]              # 1 takes the division, and ends before it
    # onto one of her own daughters: that one is her now, the other lives beside; 5 and 6 come after
    @test track_link_daughters(_link_family(), 9, 204) == [3]
    @test track_link_daughters(_link_family((1, 0:9)), 1, 304) == Int[]              # no mother, and 3 had no daughters
    # she lives past the division already, linked further on
    df = _link_df((9, 0:5), (2, 4:9, 9, 9, 1), (1, 0:9)); before = copy(df)
    @test track_link_daughters(df, 9, 106) == [2] && isequal(df, before)
end

@testset "a cell put into a track: who it leaves side by side in the family" begin
    # 9 ends at 3; her daughters 2 (from 5) and 3 (from 4)
    df = _link_df((9, 0:3), (2, 5:9, 9, 9, 1), (3, 4:9, 9, 9, 1), (1, 0:9))
    family(id, t) = values(track_add_family(df, id, t))
    @test [family(9, t) for t in 3:6] == [(Int[], 0), ([3], 0), ([2, 3], 0), ([2, 3], 0)]
    @test [family(2, t) for t in (5, 4, 3, 1)] == [(Int[], 0), (Int[], 0), (Int[], 9), (Int[], 9)]     # her last cell is at 3
    @test family(2, 12) == family(1, 12) == family(77, 0) == (Int[], 0)
end

@testset "track_changes: what ops changed, enough to undo track_id" begin
    df = _link_df((2, 0:1), (1, 0:3), (0, 2:2))                    # rows are not in label order
    before = copy(df.track_id)
    @test isempty(track_changes(df.label, before, df.track_id))
    apply_track_ops!(df, vcat(track_link_ops(df, 1, 2), [Dict("op" => "points.remove", "labels" => [201])]))
    changes = track_changes(df.label, before, df.track_id)
    @test changes == [(label = 2, before = 0, after = 1), (label = 102, before = 1, after = 3),
                      (label = 103, before = 1, after = 3), (label = 201, before = 2, after = 0)]
    back = Dict(c.label => c.before == 0 ? NaN : Float64(c.before) for c in changes)
    @test isequal([get(back, Int(l), id) for (l, id) in zip(df.label, df.track_id)], before)
    @test isempty(track_changes([1, 2], [0.0, NaN], [NaN, -1.0]))  # every spelling of "untracked" is the same
    @test_throws DimensionMismatch track_changes([1], [1.0, 2.0], [1.0, 2.0])
end
