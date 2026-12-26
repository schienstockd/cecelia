# RESULT-REVIEW: result-5069cb11
# RESULT-REVIEW: result-75b82336
# Deleting a track set gives the tracks left lower ids, and says nothing to the edit log. A viewer that still shows the
# old tracks then names another one: a request made on them is refused, and the same one on the new tracks is not.
@testset "API: an edit made on tracks since renumbered changes none" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp = mktempdir(); dirs["projects"] = tmp
    try
        pu, iu = "TREUSE", "imgAAA"
        root = joinpath(tmp, pu, "1", iu); store = joinpath(root, "labels", "A.zarr"); mkpath(store)
        # tracks 1–3, one 2 × 2 cell a frame, label 10 × track + frame; 3 has none in the last
        cells = [(10id + t, t, id) for id in 1:3 for t in 0:3 if (id, t) != (3, 3)]
        vol = zeros(UInt32, 20, 8, 1, 4)
        for (l, t, id) in cells; vol[5id-3:5id-2, 3:4, 1, t+1] .= l; end
        g = zgroup(Zarr.DirectoryStore(store); attrs = Dict("multiscales" => [Dict(
            "axes" => [Dict("name" => a) for a in ("t", "z", "y", "x")], "datasets" => [Dict("path" => "0")])]))
        zcreate(UInt32, g, "0", size(vol)...; chunks = (20, 8, 1, 1))[:, :, :, :] = vol
        table = joinpath(root, "labelProps", "A.h5ad"); write_tiny_table(table, cells)
        write_json_atomic(joinpath(root, "ccid.json"), Dict("uid" => iu, "class" => "CciaImage", "name" => "movie",
            "labels" => Dict("A" => ["A.zarr"]), "label_props" => Dict("A" => "A.h5ad")))
        q = "projectUid=$pu&imageUid=$iu&valueName=A"
        state() = JSON3.read(api_label_edits_get(HTTP.Request("GET", "/api/labels/edits?" * q))[2])
        send(f, s; kw...) = _post(f, Dict{String,Any}("projectUid" => pu, "imageUid" => iu, "valueName" => "A",
            "seq" => s.seq, "trackStamp" => s.tracks.stamp, (string(k) => v for (k, v) in kw)...))
        cut() = [c.label for c in JSON3.read(api_label_edits_tracks(HTTP.Request("GET", "/api/labels/edits/tracks?" * q))[2]).changes]

        shown = state()
        write_tiny_table(table, [(l, t, id - 1) for (l, t, id) in cells])      # track 1 deleted: 2 → 1, 3 → 2
        for kw in ((; action = "track_remove", trackId = 2), (; action = "track_link", trackId = 2, label = 13),
                   (; action = "track_give_back", trackId = 2, other = 1), (; action = "track_break", label = 22),
                   (; action = "draw", t = 0, z = 0, points = [[0, 5], [3, 5], [3, 8], [0, 8]], trackId = 2))
            st, r = send(api_label_edits_post, shown; kw...)
            @test st == 409 && occursin("tracks have changed", r) && state().seq == shown.seq
        end
        st, r = send(api_label_edits_link_preview, shown; trackId = 2, label = 13)
        @test (st, JSON3.read(r).state.tracks.stamp) == (409, state().tracks.stamp)
        @test isempty(cut())
        # let in, and the run finished before the tracks were read: checked again there
        @test send(api_label_edits_post, state(); action = "open", t = 0, z = 0)[1] == 200
        img, st = Cecelia.init_object(pu, iu), Cecelia.load_label_edits(root, "A")
        body = Dict{String,Any}("trackStamp" => shown.tracks.stamp, "trackId" => 2)
        new = Cecelia.LabelEdit(st.seq + 1, "draw", 3, st.next_id, [], Int[], true, nothing)
        @test_throws ArgumentError _track_action!(img, store, "A", st, body, "track_remove", "")
        @test _draw_into_track(img, store, "A", st, 2, shown.tracks.stamp, new) === nothing
        @test _draw_into_track(img, store, "A", st, 2, state().tracks.stamp, new) !== nothing
        # looked at again: track 2 is now the cells that were track 3
        @test state().tracks.stamp != shown.tracks.stamp
        @test send(api_label_edits_post, state(); action = "track_remove", trackId = 2)[1] == 200
        @test sort(cut()) == 30:32
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end
