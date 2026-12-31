# ── Flags called fine (app/src/tracking/fine_flags.jl) ─────────────────────────
@testset "a flag called fine is recognised by its cells" begin
    xy = ["centroid_x", "centroid_y"]
    # (track, first frame, frames, x at the start), 1 µm a frame; cells numbered in order
    function table(tracks...)
        rows = [(id, t0 + k, x0 + k) for (id, t0, n, x0) in tracks for k in 0:(n - 1)]
        DataFrame(label = Float64.(1:length(rows)), centroid_t = Float64[r[2] for r in rows],
                  track_id = Float64[r[1] for r in rows], centroid_x = Float64[r[3] for r in rows],
                  centroid_y = zeros(length(rows)))
    end
    scan(df) = (iss = find_track_issues(df, xy; gap_steps = 3.0, min_len = 3); (iss, flag_cells(df, xy, iss)))
    keyed(df) = ((iss, cells) = scan(df); Dict(i.kind => flag_key(i.op, c) for (i, c) in zip(iss, cells)))

    # track 1 ends at t=2, track 2 starts at t=3; track 3 is two frames long
    df = table((1, 0, 3, 0), (2, 3, 3, 3), (3, 0, 2, 100))
    iss, cells = scan(df)
    by = Dict(i.kind => [c.label for c in cs] for (i, cs) in zip(iss, cells))
    @test by["gap"] == [3, 4]                                      # last cell of 1, first of 2
    @test by["short"] == [7, 8]
    k = keyed(df)

    # another numbering of the same tracks asks the same thing
    renamed = copy(df); renamed.track_id = [Dict(1.0 => 9.0, 2.0 => 4.0, 3.0 => 1.0)[t] for t in df.track_id]
    @test keyed(renamed) == k
    # the same removal asked for another reason is another question
    short = findfirst(i -> i.kind == "short", iss)
    @test flag_key(iss[short].op, cells[short], "duplicate") != flag_key(iss[short].op, cells[short], "short") == k["short"]
    # a new segmentation that reuses the cell numbers does not
    moved = copy(df); moved.centroid_x = df.centroid_x .+ 0.5
    @test isempty(intersect(values(keyed(moved)), values(k)))

    # a split asks about the cells either side of the jump
    df = table((1, 0, 6, 0)); df.centroid_x[4:end] .+= 50
    iss = [TrackIssue("jump", Dict{String,Any}("op" => "track.split", "trackId" => 1, "atT" => 3.0),
                      [1], 3.0, [0.0, 0.0], 1.0, "", "")]
    @test [c.label for c in only(flag_cells(df, xy, iss))] == [3, 4]
    # a track that is gone has no cells, so no key to match anything with
    gone = [TrackIssue("short", Dict{String,Any}("op" => "track.remove", "trackIds" => [8]), [8], 0.0, [0.0], 1.0, "", "")]
    @test flag_key(only(gone).op, only(flag_cells(df, xy, gone))) == ""

    # what each edit asks about, cell by cell; an untracked cell and other tracks never come in
    df = table((1, 0, 4, 0), (2, 0, 4, 10), (5, 0, 4, 20)); df.track_id[9] = NaN
    ask(op, kw...) = [c.label for c in only(flag_cells(df, xy, [TrackIssue("x", Dict{String,Any}("op" => op, kw...),
                                                                           Int[], 0.0, [0.0], 1.0, "", "")]))]
    @test ask("track.join", "trackIds" => [1, 2]) == [4, 5]
    @test ask("track.join", "trackIds" => [2, 1]) == [8, 1]
    @test ask("track.remove", "trackIds" => [2]) == [5, 8]
    @test ask("track.remove", "trackIds" => [1, 5]) == [1, 4, 10, 12]
    @test ask("track.split", "trackId" => 2, "atT" => 1.0) == [5, 6]
    @test ask("track.split", "trackId" => 2, "atT" => 3.0) == [7, 8]
    for nothing_to_ask in (("track.split", "trackId" => 2, "atT" => 0.0), ("track.split", "trackId" => 2, "atT" => 9.0),
                           ("track.join", "trackIds" => [1, 7]), ("track.join", "trackIds" => [1, 2, 5]),
                           ("track.swap", "trackIds" => [1, 2]), ("track.remove", "trackIds" => Int[]))
        @test isempty(ask(nothing_to_ask...))
    end
    cell = only(flag_cells(df, xy, [TrackIssue("x", Dict{String,Any}("op" => "track.split", "trackId" => 2, "atT" => 1.0),
                                               [2], 1.0, [0.0], 1.0, "", "")]))[1]
    @test cell == (label = 5, t = 0, pos = [10.0, 0.0])
    # the ops themselves still read their tracks the old way, symbol keys included
    @test Cecelia._op_tracks(Dict(:trackIds => [1, 2])) == [1, 2]

    dir = mktempdir()
    @test isempty(load_fine_flags(dir, "B"))
    set_fine_flag!(dir, "B", k["gap"], true; by = "p"); set_fine_flag!(dir, "B", k["short"], true)
    @test load_fine_flags(dir, "B") == Set([k["gap"], k["short"]])
    set_fine_flag!(dir, "B", k["gap"], false)
    append_jsonl!(fine_flags_path(dir, "B"), [Dict("key" => "no answer in this line")])
    @test load_fine_flags(dir, "B") == Set([k["short"]]) && isempty(load_fine_flags(dir, "C"))
end

@testset "rename_value_name!: flags called fine go along" begin
    img = add_image!(add_set!(create_project!(name = "fine-flags"); name = "s"); name = "img", uid = "fineFlgA")
    img.labels = Dict("B" => ["B.zarr"]); save!(img)
    set_fine_flag!(img._dir, "B", "k", true)
    rename_value_name!(img, "B", "T")
    @test load_fine_flags(img._dir, "T") == Set(["k"]) && isempty(load_fine_flags(img._dir, "B"))
end
