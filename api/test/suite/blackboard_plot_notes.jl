# Notes on a canvas plot — WORKBENCH_PLAN step 3 (`api/src/blackboard_plot_notes.jl`): the anchor is
# checked, the text capped, a duplicate refused, the notes listed by canvas, and only the user changes
# a note's status.

@testset "API: notes on a canvas plot (WORKBENCH_PLAN step 3)" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        uid = "TESTNOTES"; mkpath(joinpath(tmp, uid))
        post(path, obj; claude = false) = handle_http(
            HTTP.Request("POST", path, claude ? ["X-Cecelia-Client" => "claude"] : Pair{String,String}[]),
            Vector{UInt8}(JSON3.write(obj)))
        notes(prefix = "") = JSON3.read(api_blackboard_plot_notes(HTTP.Request("GET",
            "/api/blackboard/plot-notes?projectUid=$uid" * (isempty(prefix) ? "" : "&prefix=$prefix")))[2]).notes
        # one saved canvas with panels 1 and 3 on set SETA (the browser's autosave shape)
        ck = "summary:phenotype:SETA"
        mkpath(joinpath(tmp, uid, "1", "SETA"))
        write(joinpath(tmp, uid, "1", "SETA", "moduleCanvases.json"), JSON3.write(Dict("entries" => Dict(
            ck => Dict("panels" => [Dict("id" => 1), Dict("id" => 3)], "nextId" => 3, "shared" => Dict())), "geom" => Dict())))
        note(text, plot; claude = false) = post("/api/blackboard/plot-note",
            Dict("projectUid" => uid, "text" => text, "plotId" => plot); claude = claude)

        @test plot_note_anchor("$ck:3") == (canvasKey = ck, panelId = 3, obj = "SETA")
        @test plot_note_anchor("nopanel") === nothing && plot_note_anchor("a:b:../x:1") === nothing
        st, body = note("CD8 gate looks too low", "$ck:3"; claude = true)
        @test st == 200
        eid = String(JSON3.read(body).entryId)
        # refusals: no such panel, no anchor, too long, the same open note twice
        @test note("x", "$ck:2")[1] == 422
        @test note("x", "summary:phenotype:SETB:1")[1] == 422
        @test post("/api/blackboard/plot-note", Dict("projectUid" => uid, "text" => "x"))[1] == 400
        @test note(repeat("a", 141), "$ck:1")[1] == 400
        @test note("CD8 gate looks too low", "$ck:3")[1] == 409
        @test note("CD8 gate looks too low", "$ck:1")[1] == 200      # another plot: fine
        # unit anchor: the set must exist
        @test post("/api/blackboard/plot-note", Dict("projectUid" => uid, "text" => "x", "unitId" => "u1",
                                                     "setUid" => "SETA"))[1] == 404

        ns = notes("$ck:")
        @test length(ns) == 2 && all(n -> n.status == "open", ns)
        n3 = only(n for n in ns if n.plotId == "$ck:3")
        @test n3.text == "CD8 gate looks too low" && n3.createdBy.via == "claude"
        @test isempty(notes("summary:workbench:SETA:"))
        # a Kiwi plot ref rides on the entry, keyed as the frontend keys it
        meta = JSON3.read(read(joinpath(tmp, uid, "blackboard", eid, "meta.json"), String))
        @test only(values(meta.kiwiRefs)).ref.plotId == "$ck:3"

        # only the user changes a note's status; other entries stay open to Claude
        status(id, s; claude = false) = post("/api/blackboard/status",
            Dict("projectUid" => uid, "entryId" => id, "status" => s); claude = claude)
        @test status(eid, "resolved"; claude = true)[1] == 409
        @test status(eid, "resolved")[1] == 200
        @test only(n for n in notes() if n.entryId == eid).status == "resolved"
        @test status(eid, "open"; claude = true)[1] == 409
        @test note("CD8 gate looks too low", "$ck:3")[1] == 200      # resolved: a new one may be written
        other = String(JSON3.read(post("/api/blackboard/create",
            Dict("projectUid" => uid, "title" => "t", "content" => "c"))[2]).entryId)
        @test status(other, "resolved"; claude = true)[1] == 200
        # the anchor survives a revise (passthrough)
        @test post("/api/blackboard/revise", Dict("projectUid" => uid, "entryId" => eid, "content" => "more"))[1] == 200
        @test any(n -> n.entryId == eid, notes())
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end
