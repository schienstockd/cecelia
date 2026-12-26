# The breaks of docs/todo/TRACK_DIRECT_PLAN.md (cases 1 to 7), each repaired on a stored mask with the requests the
# viewer's Tracks strip sends. The browser test makes the gestures on the same file and gets these answers
# (frontend/src/test/browser/trackCases.browser.test.ts), so what it shows is what the server does.
# After a change of the answers: CECELIA_WRITE_TRACK_CASES=1 writes them; `after` is by hand and never written.
@testset "API: /api/labels/edits — each kind of broken track is repaired" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    dirs["projects"] = mktempdir()
    path = normpath(joinpath(@__DIR__, "..", "..", "..", "frontend", "src", "test", "browser", "trackCases.json"))
    file = JSON3.read(read(path, String), Dict{String,Any})
    corner(l) = (2 + 12 * (l ÷ 10 - 1), 4)                                       # 0-based; a cell is 4 × 4
    try
        for (n, case) in enumerate(file["cases"])
            pu, iu, cells = "TRCASE", "img$n", [Tuple(Int.(c)) for c in case["cells"]]
            root = joinpath(dirs["projects"], pu, "1", iu); mkpath(root)
            p = joinpath(root, "labels", "A.zarr"); mkpath(p)
            vol = zeros(UInt32, 60, 40, 1, 6)
            for (l, t, _) in cells
                x, y = corner(l); vol[x+1:x+4, y+1:y+4, 1, t+1] .= l
            end
            g = zgroup(Zarr.DirectoryStore(p); attrs = Dict("multiscales" => [Dict(
                "axes" => [Dict("name" => a) for a in ("t", "z", "y", "x")], "datasets" => [Dict("path" => "0")])]))
            a = zcreate(UInt32, g, "0", size(vol)...; chunks = (32, 32, 1, 1)); a[:, :, :, :] = vol
            write_tiny_table(joinpath(root, "labelProps", "A.h5ad"), cells)
            write_json_atomic(joinpath(root, "ccid.json"), Dict("uid" => iu, "class" => "CciaImage", "name" => "movie",
                "labels" => Dict("A" => ["A.zarr"]), "label_props" => Dict("A" => "A.h5ad")))
            q = "projectUid=$pu&imageUid=$iu&valueName=A"
            state() = JSON3.read(api_label_edits_get(HTTP.Request("GET", "/api/labels/edits?" * q))[2])
            net() = JSON3.read(api_label_edits_tracks(HTTP.Request("GET", "/api/labels/edits/tracks?" * q))[2])
            stored = JSON3.read(api_viewer_overlays(HTTP.Request("GET", "/api/viewer/overlays?" * q))[2])
            @test stored.trackStamp == state().tracks.stamp                       # the viewer lays the one on the other
            answers = map(case["sends"]) do send
                draw = send["action"] == "draw" ? Dict("z" => 0, "points" => [[2, 20], [6, 20], [6, 23], [2, 23]]) : Dict()
                st, r = _post(api_label_edits_post, merge(Dict{String,Any}("projectUid" => pu, "imageUid" => iu, "valueName" => "A",
                    "seq" => state().seq, "trackStamp" => stored.trackStamp), draw, send))
                @test st == 200
                r, now = JSON3.read(r), net()
                Dict("post" => Dict(string(k) => r[k] for k in (:outcome, :cell, :joined, :mothers, :giveBack, :undo, :pending) if haskey(r, k)),
                     "tracks" => Dict("changes" => now.changes, "cells" => now.cells))
            end
            at = Dict(zip(stored.cells.label, stored.cells.track))
            now = net()
            for c in now.changes; at[c.label] = c.after; end
            for c in now.cells; at[c.label] = c.track; end
            @testset "$(case["name"])" begin
                @test Dict(string(id) => sort!([l for (l, i) in at if i == id]) for id in unique(values(at)) if id > 0) == case["after"]
                plain(x) = JSON3.read(JSON3.write(x), Any)
                get(ENV, "CECELIA_WRITE_TRACK_CASES", "") == "1" ? (case["answers"] = answers) : @test plain(answers) == plain(get(case, "answers", nothing))
            end
        end
        # the overlays name the tracks they carry: others after tracking again, none when no cell is in a track
        q = "projectUid=TRCASE&imageUid=img1&valueName=A"
        table = joinpath(dirs["projects"], "TRCASE", "1", "img1", "labelProps", "A.h5ad")
        stamp() = JSON3.read(api_viewer_overlays(HTTP.Request("GET", "/api/viewer/overlays?" * q))[2]).trackStamp
        was = stamp(); cells = [Tuple(Int.(c)) for c in file["cases"][1]["cells"]]
        write_tiny_table(table, [(l, t, 3 - i) for (l, t, i) in cells])
        @test was isa String && stamp() isa String && stamp() != was
        write_tiny_table(table, [(l, t, 0) for (l, t, _) in cells])
        @test stamp() === nothing
        get(ENV, "CECELIA_WRITE_TRACK_CASES", "") == "1" && write(path, JSON3.write(file) * "\n")
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end
