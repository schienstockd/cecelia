# Agent run review on the Blackboard — AGENT_RUN_REVIEW_PLAN P2 (`api/src/blackboard_run_review.jl`):
# the agentRun marker, per-section verdicts, a proposal from Claude never replacing a person's verdict,
# and both fields surviving the other meta writes.

@testset "API: blackboard section verdicts on an agent run record (AGENT_RUN_REVIEW P2)" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        uid = "TESTRUNREV"; mkpath(joinpath(tmp, uid))
        post(path, obj; claude = false) = handle_http(
            HTTP.Request("POST", path, claude ? ["X-Cecelia-Client" => "claude"] : Pair{String,String}[]),
            Vector{UInt8}(JSON3.write(obj)))
        content = "intro\n\n## Decisions\n\n### d01 · segment · img1 · cellpose\n- did\n\n### d02 · gate · img1 · add_gate on T\n- did\n"
        run = Dict("copyProjectUid" => "CP", "sectionIds" => ["d01", "d02"])
        @test post("/api/blackboard/create", Dict("projectUid" => uid, "title" => "t", "content" => "x",
                                                   "agentRun" => "nope"))[1] == 400
        st, body = post("/api/blackboard/create", Dict("projectUid" => uid, "title" => "Agent run x",
                                                        "content" => content, "agentRun" => run))
        @test st == 200
        eid = String(JSON3.read(body).entryId)
        set(sid, verdict, note = "", cause = nothing; claude = false) = post("/api/blackboard/section-outcome",
            Dict{String,Any}("projectUid" => uid, "entryId" => eid, "sectionId" => sid, "verdict" => verdict,
                             "note" => note, (cause === nothing ? () : ("cause" => cause,))...); claude = claude)
        entry() = JSON3.read(api_blackboard_entry_get(HTTP.Request("GET",
            "/api/blackboard/entry?projectUid=$uid&entryId=$eid"))[2]).entry
        row() = only(r for r in JSON3.read(api_blackboard_list(HTTP.Request("GET",
            "/api/blackboard?projectUid=$uid"))[2]).entries if r.entryId == eid)

        @test entry().agentRun.copyProjectUid == "CP"
        @test row().sectionsMarked == 0
        # guards
        @test set("x1", "good")[1] == 400                     # not a section id
        @test set("d01", "maybe")[1] == 400
        @test set("d01", "bad")[1] == 400                     # bad needs a note
        @test set("d09", "good")[1] == 404                    # no such heading
        # a proposal, then a person's verdict over it, then a proposal refused
        @test set("d01", "good"; claude = true)[1] == 200
        @test entry().sectionOutcomes.d01.by.via == "claude"
        @test row().sectionsMarked == 0                       # proposals are not counted
        # a bad on a run record names its cause (GUIDE_RUNS_PLAN Decision 2) — a closed set, bad only
        @test set("d01", "bad", "wrong channel")[1] == 400                 # no cause
        @test set("d01", "bad", "wrong channel", "luck")[1] == 400
        @test set("d02", "good", "", "guide")[1] == 400
        @test set("d02", "unsure", "", "agent")[1] == 400
        @test set("d01", "bad", "wrong channel", "guide"; claude = true)[1] == 200   # a proposal names one too
        @test entry().sectionOutcomes.d01.cause == "guide"
        @test set("d01", "bad", "wrong channel", "platform")[1] == 200
        @test entry().sectionOutcomes.d01.verdict == "bad"
        @test entry().sectionOutcomes.d01.cause == "platform" && entry().sectionOutcomes.d01.by.via == "app"
        @test set("d01", "good"; claude = true)[1] == 409
        @test set("d01", ""; claude = true)[1] == 409         # nor cleared
        @test set("d02", "unsure")[1] == 200
        @test !haskey(entry().sectionOutcomes.d02, :cause)
        @test row().sectionsMarked == 2
        # a bad stored before causes existed still reads, with no cause, and is not rewritten
        mp = joinpath(tmp, uid, "blackboard", eid, "meta.json")
        m = JSON3.read(read(mp, String), Dict{String,Any})
        m["sectionOutcomes"]["d02"] = Dict{String,Any}("verdict" => "bad", "note" => "old", "at" => "x",
                                                       "by" => Dict("via" => "app"))
        write(mp, JSON3.write(m))
        @test entry().sectionOutcomes.d02.verdict == "bad" && !haskey(entry().sectionOutcomes.d02, :cause)
        @test row().sectionsMarked == 2
        @test set("d02", "unsure")[1] == 200
        # other meta writes keep both fields
        @test _post(api_blackboard_status, Dict("projectUid" => uid, "entryId" => eid, "status" => "resolved"))[1] == 200
        @test _post(api_blackboard_revise, Dict("projectUid" => uid, "entryId" => eid,
                                                 "content" => content * "\n### m01 · gate · img1 · missed\n- QC gate\n"))[1] == 200
        e = entry()
        @test e.agentRun.copyProjectUid == "CP" && e.sectionOutcomes.d01.note == "wrong channel"
        @test row().sectionCount == 3                         # the miss counts once the revise lands
        @test set("m01", "bad", "no QC gate", "guide")[1] == 200   # a miss added by revise, then marked
        @test set("d02", "")[1] == 200                        # a person clears their own
        # a revise that removes every section: no stale harness ids, no count
        @test _post(api_blackboard_revise, Dict("projectUid" => uid, "entryId" => eid, "content" => "gone"))[1] == 200
        @test !haskey(row(), :sectionCount)
        # the count reads meta's `sectionIds` only — the harness's ids never stand in
        m = JSON3.read(read(mp, String), Dict{String,Any})
        @test !haskey(m, "sectionIds") && m["agentRun"]["sectionIds"] == ["d01", "d02"]
        @test !haskey(row(), :sectionCount)
        @test _post(api_blackboard_revise, Dict("projectUid" => uid, "entryId" => eid,
                                                 "content" => content * "\n### m01 · gate · img1 · missed\n- QC gate\n"))[1] == 200
        @test !haskey(entry().sectionOutcomes, :d02)

        # P4 — a lesson promoted from a section is marked as lab knowledge; the mark rides through
        # a revise; not on the run record itself or the profile
        st, body = post("/api/blackboard/create", Dict("projectUid" => uid, "title" => "Lesson", "content" => "QC gate first"))
        kid = String(JSON3.read(body).entryId)
        mark(id, on; from = nothing) = post("/api/blackboard/knowledge",
            Dict{String,Any}("projectUid" => uid, "entryId" => id, "knowledge" => on,
                             (from === nothing ? () : ("from" => from,))...))
        krow() = only(r for r in JSON3.read(api_blackboard_list(HTTP.Request("GET",
            "/api/blackboard?projectUid=$uid"))[2]).entries if r.entryId == kid)
        @test !haskey(krow(), :knowledge)
        @test mark(eid, true)[1] == 400                       # a run record
        @test mark("profile", true)[1] == 400
        @test mark(kid, "yes")[1] == 400
        @test mark(kid, true; from = Dict("entryId" => eid, "sectionId" => "zz"))[1] == 400
        @test mark(kid, true; from = Dict("entryId" => eid, "sectionId" => "m01"))[1] == 200
        @test krow().knowledge.from.sectionId == "m01" && krow().knowledge.by.via == "app"
        @test _post(api_blackboard_revise, Dict("projectUid" => uid, "entryId" => kid, "content" => "QC gates on volume"))[1] == 200
        @test haskey(krow(), :knowledge)
        @test mark(kid, false)[1] == 200
        @test !haskey(krow(), :knowledge)
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

# Section verdicts on an ordinary entry: `### sNN ·` headings written by the author. The list counts
# only the sections the live text has; a verdict on a section a revise removed stays in meta and
# counts again when a restore brings the section back.
@testset "API: blackboard section verdicts on an ordinary entry (### sNN)" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        uid = "TESTSECVERD"; mkpath(joinpath(tmp, uid))
        @test _bb_section_ids("### s01 · a\n```\n### s02 · in a fence\n```\n### s03 · b\n### s01 · again\n### x9 · no") ==
              ["s01", "s03"]
        content = "Two claims.\n\n### s01 · CD8 gate on volume\n- why\n\n### s02 · cluster 4 is debris\n- why\n"
        st, body = _post(api_blackboard_create, Dict("projectUid" => uid, "title" => "Findings", "content" => content))
        @test st == 200
        eid = String(JSON3.read(body).entryId)
        set(sid, verdict, note = "") = _post(api_blackboard_section_outcome,
            Dict("projectUid" => uid, "entryId" => eid, "sectionId" => sid, "verdict" => verdict, "note" => note))
        entry() = JSON3.read(api_blackboard_entry_get(HTTP.Request("GET",
            "/api/blackboard/entry?projectUid=$uid&entryId=$eid"))[2]).entry
        row() = only(r for r in JSON3.read(api_blackboard_list(HTTP.Request("GET",
            "/api/blackboard?projectUid=$uid"))[2]).entries if r.entryId == eid)

        @test row().sectionCount == 2 && row().sectionsMarked == 0
        @test !haskey(row(), :agentRun)
        @test set("s01", "good")[1] == 200
        @test set("s02", "bad", "it is a cell type")[1] == 200    # no cause off a run record …
        @test _post(api_blackboard_section_outcome, Dict("projectUid" => uid, "entryId" => eid,
            "sectionId" => "s02", "verdict" => "bad", "note" => "x", "cause" => "agent"))[1] == 400   # … and none taken
        @test set("s03", "good")[1] == 404
        @test row().sectionsMarked == 2
        # a revise drops s02: not counted, still stored, named in the reply
        st, body = _post(api_blackboard_revise, Dict("projectUid" => uid, "entryId" => eid,
            "content" => "### s01 · CD8 gate on volume\n- why\n"))
        @test st == 200
        rm_ = JSON3.read(body).removedMarked
        @test length(rm_) == 1 && rm_[1].sectionId == "s02" && rm_[1].note == "it is a cell type"
        @test row().sectionCount == 1 && row().sectionsMarked == 1
        @test entry().sectionOutcomes.s02.verdict == "bad"
        @test set("s02", "good")[1] == 404                    # no verdict on a removed section …
        st, body = _post(api_blackboard_revise, Dict("projectUid" => uid, "entryId" => eid,
            "content" => "### s01 · CD8 gate on volume\n- why, reworded\n"))
        @test st == 200 && !haskey(JSON3.read(body), :removedMarked)   # named once, not on every revise
        # the restore brings it back
        @test _post(api_blackboard_restore, Dict("projectUid" => uid, "entryId" => eid, "version" => "1"))[1] == 200
        @test row().sectionCount == 2 && row().sectionsMarked == 2
        # … but a person can clear one; a proposal cannot clear a person's
        @test _post(api_blackboard_revise, Dict("projectUid" => uid, "entryId" => eid,
            "content" => "### s01 · CD8 gate on volume\n- why\n"))[1] == 200
        @test handle_http(HTTP.Request("POST", "/api/blackboard/section-outcome", ["X-Cecelia-Client" => "claude"]),
            Vector{UInt8}(JSON3.write(Dict("projectUid" => uid, "entryId" => eid, "sectionId" => "s02", "verdict" => ""))))[1] == 409
        @test set("s02", "")[1] == 200
        @test !haskey(entry().sectionOutcomes, :s02)
        @test _post(api_blackboard_restore, Dict("projectUid" => uid, "entryId" => eid, "version" => "1"))[1] == 200
        @test row().sectionCount == 2 && row().sectionsMarked == 1
        # a status flip keeps the count; an entry without sections has none
        @test _post(api_blackboard_status, Dict("projectUid" => uid, "entryId" => eid, "status" => "resolved"))[1] == 200
        @test row().sectionCount == 2
        st, body = _post(api_blackboard_create, Dict("projectUid" => uid, "title" => "Plain", "content" => "no sections"))
        pid = String(JSON3.read(body).entryId)
        prow = only(r for r in JSON3.read(api_blackboard_list(HTTP.Request("GET",
            "/api/blackboard?projectUid=$uid"))[2]).entries if r.entryId == pid)
        @test !haskey(prow, :sectionCount) && !haskey(prow, :sectionsMarked)
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: an add to the canvas names its Blackboard thread (WORKBENCH_ROUNDS Decision 3)" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        uid = "TESTCVTHREAD"; mkpath(joinpath(tmp, uid))
        st, body = _post(api_blackboard_create, Dict("projectUid" => uid, "title" => "Foreground threshold",
            "content" => "Which threshold keeps whole cells?\n\n### s01 · 0.05 vs 0.40\n- the question\n"))
        @test st == 200
        eid = String(JSON3.read(body).entryId)
        thread(b) = _canvas_thread(uid, Dict{Symbol,Any}(Symbol(k) => v for (k, v) in b))
        err(b) = (r = thread(b); r isa Tuple{Integer,String} ? (r[1], String(JSON3.read(r[2]).error)) : r)
        @test thread(Dict()) === nothing                                   # a loose add
        @test thread(Dict("entry" => eid, "section" => "s01")) == (eid, "s01")
        st, msg = err(Dict("entry" => eid, "section" => "s02"))            # the round's question first
        @test st == 422 && occursin("has no section \"s02\"", msg) && occursin("s01", msg)
        st, msg = err(Dict("entry" => eid))
        @test st == 422 && occursin("name the `section`", msg)
        st, msg = err(Dict("section" => "s01"))
        @test st == 422 && occursin("needs its `entry`", msg)
        st, msg = err(Dict("entry" => "nosuchentry", "section" => "s01"))
        @test st == 422 && occursin("no Blackboard entry", msg)
        @test err(Dict("entry" => "../x", "section" => "s01"))[1] == 422   # never a path
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: parking or resolving a thread keeps its Workbench figures (WORKBENCH_ROUNDS Decision 9)" begin
    proj = create_project!(name = "api-wb-keep")
    s    = add_set!(proj; name = "rounds")
    uid  = proj.uid
    try
        q = "Which threshold?\n\n### s01 · 0.05\n- the question\n"
        st, body = _post(api_blackboard_create, Dict("projectUid" => uid, "title" => "Threshold", "content" => q))
        eid = String(JSON3.read(body).entryId)
        # v1 is snapshotted with no attachments, so restoring it later must merge the kept figure back
        @test _post(api_blackboard_revise, Dict("projectUid" => uid, "entryId" => eid, "content" => q * "\nmore\n"))[1] == 200
        sd = joinpath(proj.root, "scratch", "s1"); mkpath(sd)
        png = UInt8[0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A, 0x07]
        write(joinpath(sd, "a.png"), png)
        unit = Dict{String,Any}("kind" => "interactive", "ref" => "scratch", "state" => Dict{String,Any}(
            "file" => "s1/a.png", "sha256" => bytes2hex(Cecelia.SHA.sha256(png))))
        added = append_workbench_units!(s, [unit]; thread = (eid, "s01"))

        st, body = _post(api_blackboard_status, Dict("projectUid" => uid, "entryId" => eid, "status" => "resolved"))
        @test st == 200 && JSON3.read(body).kept == 1
        cid = String(read_workbench_kept(s)[1][:captureId])
        @test read(joinpath(proj.root, "captures", cid, "frame.png")) == png          # the unit's bytes
        @test _capture_surface(joinpath(proj.root, "captures", cid)) == "agent_run"   # not in the user's shares
        atts() = String.(_read_bb_meta(uid, eid)["attachments"])
        @test atts() == [cid]

        # the scratch session is swept: the units route still names the capture, on the Workbench only
        rm(joinpath(proj.root, "scratch"); recursive = true)
        units_(page) = JSON3.read(api_canvas_units(HTTP.Request("GET",
            "/api/canvas/units?projectUid=$uid&setUid=$(s.uid)&page=$page"))[2])
        r = units_("workbench")
        @test String(r.kept[1].captureId) == cid && String(r.kept[1].unitId) == added[1]["id"]
        @test isempty(units_("population").kept)

        # a revise that passes its own list, a restore, a reopen and a later add all keep it
        @test _post(api_blackboard_revise, Dict("projectUid" => uid, "entryId" => eid, "content" => q,
                                                "attachments" => String[]))[1] == 200
        @test cid in atts()
        @test _post(api_blackboard_restore, Dict("projectUid" => uid, "entryId" => eid, "version" => "1"))[1] == 200
        @test cid in atts()
        @test _post(api_blackboard_status, Dict("projectUid" => uid, "entryId" => eid, "status" => "open"))[1] == 200
        @test cid in atts()
        append_workbench_units!(s, [unit])
        @test length(read_workbench_kept(s)) == 1
        # resolved again: nothing copied twice
        st, body = _post(api_blackboard_status, Dict("projectUid" => uid, "entryId" => eid, "status" => "parked"))
        @test st == 200 && JSON3.read(body).kept == 0 && count(==(cid), atts()) == 1
        # a round added to the parked thread is kept at once, not only at the next status change
        mkpath(sd); png2 = vcat(png, UInt8[0x08]); write(joinpath(sd, "b.png"), png2)
        st, body = _post(api_canvas_add, Dict("projectUid" => uid, "setUid" => s.uid, "entry" => eid, "section" => "s01",
                                              "plots" => [Dict("plot" => "scratch", "file" => "s1/b.png")]))
        @test st == 200
        k2 = read_workbench_kept(s)
        @test length(k2) == 2 && String(k2[2][:unitId]) == String(JSON3.read(body).added[1])
        cid2 = String(k2[2][:captureId])
        @test read(joinpath(proj.root, "captures", cid2, "frame.png")) == png2 && cid2 in atts()
        st, body = _post(api_blackboard_status, Dict("projectUid" => uid, "entryId" => eid, "status" => "parked"))
        @test JSON3.read(body).unchanged == true && JSON3.read(body).kept == 0
    finally
        rm(proj.root; recursive = true, force = true)
    end
end

@testset "API: a transcript backfill's entry, dated adds and links (WORKBENCH_ROUNDS Decision 11)" begin
    proj = create_project!(name = "api-wb-backfill")
    s    = add_set!(proj; name = "rounds")
    uid  = proj.uid
    as_claude(f) = Base.ScopedValues.with(f, REQUEST_VIA => "claude")
    try
        q = "The rounds of a session.\n\n### s01 · first\n- quoted\n\n### s02 · second\n- quoted\n"
        mk = Dict("projectUid" => uid, "title" => "Workbench rounds", "content" => q, "sourceKey" => "backfill:sess-1")
        # only the script makes a backfill record; the same session finds the same entry again
        @test as_claude(() -> _post(api_blackboard_create, mk))[1] == 409
        st, body = _post(api_blackboard_create, mk)
        @test st == 200
        eid = String(JSON3.read(body).entryId)
        @test _read_bb_meta(uid, eid)["backfill"] == "sess-1"
        # the list names it, so the script finds its entry without making one
        row = only(e for e in JSON3.read(api_blackboard_list(HTTP.Request("GET", "/api/blackboard?projectUid=$uid"))[2]).entries
                   if String(e.entryId) == eid)
        @test String(row.backfill) == "sess-1"
        st, body = _post(api_blackboard_create, mk)
        @test JSON3.read(body).existing == true && String(JSON3.read(body).entryId) == eid
        @test _post(api_blackboard_create, merge(mk, Dict("sourceKey" => "backfill:../x")))[1] == 400
        # a session's revise of it is refused; the script's append keeps the marker (a passthrough key)
        rv = Dict("projectUid" => uid, "entryId" => eid, "content" => q * "\n### s03 · third\n- quoted\n")
        @test as_claude(() -> _post(api_blackboard_revise, rv))[1] == 409
        @test _post(api_blackboard_revise, rv)[1] == 200
        @test _read_bb_meta(uid, eid)["backfill"] == "sess-1"

        sd = joinpath(proj.root, "scratch", "s1"); mkpath(sd)
        png = UInt8[0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A, 0x05]
        write(joinpath(sd, "a.png"), png); write(joinpath(sd, "b.png"), vcat(png, UInt8[1]))
        plots = [Dict("plot" => "scratch", "file" => "s1/a.png")]
        add(extra) = _post(api_canvas_add, merge(Dict("projectUid" => uid, "setUid" => s.uid, "plots" => plots), extra))
        later = string(Dates.now(Dates.UTC) + Dates.Minute(5))[1:19] * ".000Z"
        bfmark = Dict("session" => "sess-1", "call" => 3)
        # a session's add naming the record is refused, as is a session dating its own add
        @test as_claude(() -> add(Dict("entry" => eid, "section" => "s01")))[1] == 409
        @test as_claude(() -> add(Dict("at" => later, "backfill" => bfmark)))[1] == 422
        # the script's add: dated at the call, marked, stamped as that session's
        st, body = add(Dict("entry" => eid, "section" => "s03", "at" => later, "backfill" => bfmark))
        @test st == 200
        u = read_workbench_units(s)[end]
        @test u[:at] == later && u[:backfill][:call] == 3 && u[:section] == "s03"
        @test u[:createdBy][:via] == "claude" && u[:createdBy][:session] == "sess-1"
        # a figure written after the call is not what the call showed
        st, body = add(Dict("entry" => eid, "section" => "s01", "at" => "2026-01-01T00:00:00.000Z", "backfill" => bfmark))
        @test st == 422 && JSON3.read(body).code == "written_after_call"
        @test add(Dict("at" => "yesterday", "backfill" => bfmark))[1] == 422

        # links: a unit added loose goes into a section of the record
        loose = append_workbench_units!(s, [Dict{String,Any}("kind" => "interactive", "ref" => "scratch", "state" =>
            Dict{String,Any}("file" => "s1/b.png", "sha256" => bytes2hex(Cecelia.SHA.sha256(vcat(png, UInt8[1])))))])
        lk(sec; unit = loose[1]["id"]) = Dict("projectUid" => uid, "setUid" => s.uid,
                                              "links" => [Dict("unitId" => unit, "entry" => eid, "section" => sec)])
        @test as_claude(() -> _post(api_canvas_link, lk("s02")))[1] == 409
        @test _post(api_canvas_link, lk("s09"))[1] == 422                     # no such section
        @test _post(api_canvas_link, lk("s02"; unit = "nope"))[1] == 422      # no such unit
        st, body = _post(api_canvas_link, lk("s02"))
        @test st == 200 && JSON3.read(body).linked == 1
        @test JSON3.read(_post(api_canvas_link, lk("s02"))[2]).linked == 0     # already there
        r = JSON3.read(api_canvas_units(HTTP.Request("GET", "/api/canvas/units?projectUid=$uid&setUid=$(s.uid)"))[2])
        @test String(r.links[1].unitId) == loose[1]["id"] && String(r.links[1].section) == "s02"
        # parking the record keeps the linked figure too
        st, body = _post(api_blackboard_status, Dict("projectUid" => uid, "entryId" => eid, "status" => "parked"))
        @test st == 200 && JSON3.read(body).kept == 2
        @test Set(String(k[:unitId]) for k in read_workbench_kept(s)) == Set([String(u[:id]), loose[1]["id"]])
    finally
        rm(proj.root; recursive = true, force = true)
    end
end
