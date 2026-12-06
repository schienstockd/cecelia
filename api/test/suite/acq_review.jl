# Acquisition review (api/src/acq_review.jl): the one model turn of the test-acquisition check, run as a
# Kiwi turn with the user's reasoning and the analysis record withheld, its points written onto the set's
# acqCheck entry. A scripted engine stands in for the model — no quota spent.

struct _AcqReviewFake <: Cecelia.AgentBackend
    script::Vector{Cecelia.AgentResult}
    seen_opts::Vector{String}
end
Cecelia.agent_available(::_AcqReviewFake) = true
Cecelia.agent_capabilities(::_AcqReviewFake) = (; native_schema = true, native_mcp = true, resumable = true)
function Cecelia._run_agent_once(a::_AcqReviewFake, prompt, cfg; session_id, kw...)
    push!(a.seen_opts, string(prompt, "\n", cfg, "\n", collect(kw)))
    popfirst!(a.script)
end

@testset "API: acquisition review — allow-list, prompt, points" begin
    # every Kiwi read tool is classified, allowed or withheld with a reason — a read tool added later
    # fails here until someone decides
    @test all(t -> t in KIWI_READ_TOOLS, ACQ_REVIEW_TOOLS)
    @test all(w -> w in KIWI_READ_TOOLS || haskey(KIWI_EXCLUDED_TOOLS, w), keys(ACQ_REVIEW_WITHHELD))
    @test isempty(intersect(Set(ACQ_REVIEW_TOOLS), keys(ACQ_REVIEW_WITHHELD)))
    @test isempty(setdiff(Set(KIWI_READ_TOOLS), union(Set(ACQ_REVIEW_TOOLS), keys(ACQ_REVIEW_WITHHELD))))
    # the record and the acquisition knowledge in; the user's reasoning and the analysis out
    @test "get_acquisition_knowledge" in ACQ_REVIEW_TOOLS && "get_image_info" in ACQ_REVIEW_TOOLS
    @test all(w -> haskey(ACQ_REVIEW_WITHHELD, w), ("read_blackboard_entry", "get_image_notes", "get_session_briefing",
                                                     "get_recent_captures", "read_lab_log", "get_labarchives_context",
                                                     "get_populations", "gate_stats"))

    plan = Dict{String,Any}("designs" => [Dict("id" => "d1", "key" => "Beads · GFP", "label" => "Beads · GFP")],
        "objects" => [Dict("name" => "B cells", "kind" => "cells", "channels" => Dict("d1" => "GFP")),
                      Dict("name" => "Beads", "kind" => "points", "channels" => Dict("d1" => "Beads"))],
        "references" => [Dict("name" => "Collagen", "channels" => Dict("d1" => "SHG"))],
        "measure" => ["uptake"], "compare" => String[], "expectation" => "", "text" => "Measure uptake of B cells")
    p = acq_review_prompt(plan, ["m1 — uidA"], ["Different objective between movies", "Settings differ (m1)"])
    @test occursin("Plan: “Compare uptake of B cells and Beads”", p)    # rebuilt from the plan, not its stored `text`
    @test occursin("- B cells — Beads · GFP: GFP", p) && occursin("- Beads (points, counted) — Beads · GFP: Beads", p)
    @test occursin("Reference channels", p) && occursin("Collagen", p) && occursin("Measures: uptake", p)
    @test occursin("- m1 — uidA", p)
    # told what the rules found, so it doesn't spend the turn repeating them
    @test occursin("do NOT repeat", p) && occursin("- Settings differ (m1)", p)
    @test occursin("ONE sentence of at most $(KIWI_CLAIM_MAX_CHARS) characters, with no semicolon", p)
    @test occursin("Category one of: Images and channels, Settings, Sampling, Depth, Photons, Balance, Shared structure, Fading, Other", p)
    # the verdict's rule part is the app's: the model is shown it and adds one step, or "Nothing to add."
    pv = acq_review_prompt(plan, ["m1 — uidA"]; verdict = "Collect more light for B cells.")
    @test occursin("these steps from the rule checks —\n“Collect more light for B cells.”", pv)
    @test occursin("ONE most important thing to change at the scope or in the plan", pv) && occursin("\"Nothing to add.\"", pv)
    @test !occursin("These movies can answer", pv)
    # a static set: the template says images, a name with "movie" in it stays as it is
    pimg = acq_review_prompt(plan, ["movie_3 — uidA"], String[]; item = "image", items = "images")
    @test occursin("Images (name — image uid):", pimg) && occursin("- movie_3 — uidA", pimg) && occursin("Name an image", pimg)
    @test !occursin("these movies", pimg)
    @test occursin("images", acq_review_system_prompt("p1", "test"; item = "image", items = "images")) &&
          !occursin("movie", acq_review_system_prompt("p1", "test"; item = "image", items = "images"))
    # movies by full name (the app swaps in uids)
    @test occursin("by its full name exactly as listed", p)
    @test occursin("The rule checks found nothing.", acq_review_prompt(plan, String[]))
    @test occursin("before the rest of the experiment is acquired", acq_review_system_prompt("pX")) &&
          occursin("`pX`", acq_review_system_prompt("pX"))
    @test !occursin("expected, NOT a problem", p)
    # the question and expectation come from the set's experiment design, asked once there; a plan's own
    # `expectation` (saved before) is read only when the design says nothing
    d = experiment_design_from(Dict("question" => "Do OT-I move faster than gBT?", "expect" => "higher",
                                    "expectIn" => "A", "group" => ["Panel"], "parents" => ["Date", "Mouse"]))
    pd = acq_review_prompt(merge(plan, Dict{String,Any}("expectation" => "old note")), ["m1 — uidA"]; design = d)
    @test occursin("Question: Do OT-I move faster than gBT?", pd) && occursin("Expectation: higher in A", pd)
    @test occursin("Image groups compared: Panel; replicate (n): Mouse", pd) && !occursin("old note", pd)
    # the `Plan:` sentence carries the design's expectation as it is now, never the one its stored
    # `text` was saved with — so it can't disagree with the `Expectation:` line
    stale = merge(plan, Dict{String,Any}("text" => "Compare uptake of B cells and Beads (expected lower in B)"))
    ps = acq_review_prompt(stale, ["m1 — uidA"]; design = d)
    @test occursin("Plan: “Compare uptake of B cells and Beads (expected higher in A)”", ps) && !occursin("lower in B", ps)
    @test occursin("Plan: “Compare uptake of B cells and Beads (old note)”",
                   acq_review_prompt(merge(plan, Dict{String,Any}("expectation" => "old note")), String[];
                                     design = experiment_design_from(Dict("group" => ["Panel"]))))
    @test Cecelia.acq_plan_sentence(merge(plan, Dict{String,Any}("compare" => ["B cells"])), d) == "Measure uptake of B cells (expected higher in A)"
    @test Cecelia.acq_plan_sentence(Dict{String,Any}("objects" => Any[])) == ""
    pu = acq_review_prompt(merge(plan, Dict{String,Any}("expectation" => "old note")), ["m1 — uidA"];
                           design = experiment_design_from(Dict("group" => ["Panel"])))
    @test occursin("Expectation: old note", pu) && !occursin("Question:", pu)
    # an info finding is listed as expected, so the verdict doesn't act on it
    pn = acq_review_prompt(plan, String[], String[], ["Different laser setting between the label designs"])
    @test occursin("expected, NOT a problem — don't act on them:\n- Different laser setting between the label designs", pn)
    # final data: the analysis is the question, the scope is off the table, and the verdict is about analysing
    fin = merge(plan, Dict{String,Any}("stage" => "final"))
    pf = acq_review_prompt(fin, ["m1 — uidA"])
    @test occursin("what should the analysis do about it?", pf) && occursin("→ <what to do in the analysis", pf)
    @test occursin("ONE most important thing to do in the analysis", pf) && occursin("These movies can answer:", pf)
    sf = acq_review_system_prompt("pX", "final")
    @test occursin("FINAL data", sf) && occursin("never suggest it", sf) && occursin("correct for in the analysis", sf)
    @test acq_verdict_heading(fin) == "Before analysing" && acq_verdict_heading(plan) == "Before acquiring the rest"

    # points: the acquisition check's categories, the action after the arrow; unknown → Other, whole
    @test _acq_review_point("Shared structure: GFP shows in the bead channel in m1 → use a narrower filter") ==
          ("shared", "GFP shows in the bead channel in m1", "Use a narrower filter")
    @test _acq_review_point("fading: beads dim over m2 -> check counts per frame") == ("fading", "Beads dim over m2", "Check counts per frame")
    @test _acq_review_point("Lighting: odd") == ("other", "Lighting: odd", "")
    # the claim's parser is the same function with its own categories
    @test _claim_review_point("The data: x → y") == ("data", "X", "Y")
end

@testset "API: acquisition review — route, write-back, rounds" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    old_agent = _KIWI_AGENT[]
    post(f, b) = (r = f(Vector{UInt8}(JSON3.write(b))); (r[1], JSON3.read(r[2])))
    wait_idle(puid) = (t0 = time(); while haskey(_KIWI_RUNNING, puid) && time() - t0 < 20; sleep(0.05); end)
    entry_md(puid, id) = read(joinpath(Cecelia.projects_dir(), puid, "blackboard", id, "entry.md"), String)
    meta = Dict{String,Any}("PhysicalSizeX" => 0.5,
        "acquisition" => Dict("lasers" => [Dict("wavelengthNm" => 890, "transmissionPct" => 10)]),
        "saturation" => Dict("channels" => [Dict("index" => 0, "photons" => Dict("fit" => Dict("greyPerPhoton" => 30.0),
                                                   "objects" => Dict("p50Photons" => 1.0, "p99Photons" => 10.0)))],
                             "sharedStructure" => Any[]))
    try
        proj = create_project!(name = "api-acq-review")
        s    = add_set!(proj; name = "uptake test")
        imgs = [add_image!(s; name = nm, meta = deepcopy(meta)) for nm in ("m1", "m2")]
        for img in imgs; Cecelia.set_channel_names!(img, ["GFP"]; check_length = false); Cecelia.save!(img); end
        body = Dict("projectUid" => proj.uid, "setUid" => s.uid)

        # no plan saved yet: nothing to review
        st, r = post(api_acqcheck_review, body)
        @test st == 400 && occursin("plan", r.error)
        @test post(api_acqcheck_review, Dict("projectUid" => proj.uid))[1] == 400
        @test post(api_acqcheck_review, Dict("projectUid" => proj.uid, "setUid" => "nope"))[1] == 404

        plan = Dict("designs" => [Dict("id" => "d1", "key" => "GFP")],
                    "objects" => [Dict("name" => "B cells", "kind" => "cells", "channels" => Dict("d1" => "GFP"))],
                    "text" => "Track B cells")
        st, r1 = post(api_acqcheck_plan, Dict("projectUid" => proj.uid, "setUid" => s.uid, "plan" => plan))
        id = String(r1.entryId)
        @test st == 200 && r1.review === nothing && r1.categoryLabels.shared == "Shared structure"
        @test occursin("## Model review\n\nNot run.", entry_md(proj.uid, id))
        # every rule finding names what it is about
        @test all(f -> f.category in Cecelia.ACQ_CATEGORIES, r1.findings)
        @test any(f -> f.code == "acq.few_photons" && f.category == "photons", r1.findings)

        uid1 = imgs[1].uid
        ref = Dict("kind" => "image", "imageUid" => uid1)
        reply = Dict("abstain" => false, "claims" => [
            Dict("kind" => "observation", "text" => "Fading: m1 dims 40 %\nover the movie. → Lower the laser power.", "refs" => [ref]),
            Dict("kind" => "interpretation", "text" => "Add a bead-only control movie.", "refs" => [ref])])
        fake = _AcqReviewFake([Cecelia.AgentResult(true, "", 10, 20, "s1", "", JSON3.read(JSON3.write(reply)),
                                                   ["""{"uid":"$uid1"}"""])], String[])
        _KIWI_AGENT[] = m -> fake

        # AI off for the profile: refused (kiwi_start_turn, where every in-app model turn starts), nothing spawned
        was = Cecelia.AI_PROFILE_DEFAULT[]
        Cecelia.AI_PROFILE_DEFAULT[] = false
        try
            st, r = post(api_acqcheck_review, body)
            @test !Cecelia.ai_enabled() && st == 403 && r.error == Cecelia.AI_OFF_MESSAGE
        finally
            Cecelia.AI_PROFILE_DEFAULT[] = was
        end
        @test isempty(fake.seen_opts) && !haskey(_KIWI_RUNNING, proj.uid)

        # Kiwi busy on the project: 409, nothing started
        _KIWI_RUNNING[proj.uid] = Dict{String,Any}("turnId" => "kt-busy")
        try
            @test post(api_acqcheck_review, body)[1] == 409
        finally
            delete!(_KIWI_RUNNING, proj.uid)
        end
        @test isempty(fake.seen_opts)

        st, rec = post(api_acqcheck_review, body)
        @test st == 200 && rec.status == "running" && rec.acqReview.entryId == id && rec.acqReview.round == 1
        wait_idle(proj.uid)
        sent = only(fake.seen_opts)
        @test occursin("Plan: “Measure measurements of B cells”", sent) && occursin("- m1 — $uid1", sent)
        @test occursin("do NOT repeat", sent) && occursin("carries ~1.0 photons per voxel", sent)
        allowed = match(r":allowed_tools => \[([^\]]*)\]", sent)[1]
        denied  = match(r":disallowed_tools => \[([^\]]*)\]", sent)[1]
        @test occursin("get_acquisition_knowledge", allowed) && !occursin("read_blackboard_entry", allowed)
        @test occursin("read_blackboard_entry", denied) && occursin("get_populations", denied) && !occursin("get_image_info", denied)

        a = _read_bb_meta(proj.uid, id)["acqCheck"]
        rv = a["review"]
        @test rv["status"] == "done" && length(rv["claims"]) == 2
        x = rv["claims"][1]
        @test x["category"] == "fading" && x["text"] == "M1 dims 40 % over the movie." && x["action"] == "Lower the laser power."
        sid = x["sectionId"]
        @test sid == "s01" && a["reviewIds"]["review|" * x["text"]] == sid
        md = entry_md(proj.uid, id)
        @test occursin("### Fading\n\n### s01 · M1 dims 40 % over the movie. → Lower the laser power.", md)
        # the verdict: the rule checks' steps, then the model's one added step
        @test occursin(r"## Before acquiring the rest\n\n[^\n]+\.\n\nModel adds: Add a bead-only control movie\.", md)
        @test !occursin("## Model review\n\n## ", md)
        @test _acq_model_step(rv) == "Add a bead-only control movie."
        @test _acq_model_step(Dict("claims" => [Dict("kind" => "interpretation", "text" => "Nothing to add.")])) == "" &&
              _acq_model_step(nothing) == ""
        @test occursin("## Across the set", md)                          # the rule findings stay
        meta_e = _read_bb_meta(proj.uid, id)
        @test sid in meta_e["sectionIds"] && length(meta_e["kiwiRefs"]) == 1
        @test meta_e["updatedBy"]["via"] == "kiwi"
        # the GET carries the review
        g = JSON3.read(api_acqcheck(HTTP.Request("GET", "/api/acqcheck?projectUid=$(proj.uid)&setUid=$(s.uid)"))[2])
        @test g.review.claims[1].sectionId == sid
        # the user marks a point like any section
        @test api_blackboard_section_outcome(Vector{UInt8}(JSON3.write(Dict("projectUid" => proj.uid,
            "entryId" => id, "sectionId" => sid, "verdict" => "good"))))[1] == 200

        # a turn that doesn't finish keeps the last review and says why
        push!(fake.script, Cecelia.AgentResult(false, "", 0, 0, "", "You've hit your limit · resets 5pm"))
        @test post(api_acqcheck_review, body)[1] == 200
        wait_idle(proj.uid)
        rvf = _read_bb_meta(proj.uid, id)["acqCheck"]["review"]
        @test occursin("hit your limit", rvf["lastError"]) && length(rvf["claims"]) == 2 && rvf["status"] == "done"
        @test occursin("⚠ The last run failed: ", entry_md(proj.uid, id)) && occursin("### s01", entry_md(proj.uid, id))

        # a review asked for an earlier round is ignored: the plan moved on
        stale = Dict{String,Any}("projectUid" => proj.uid, "turnId" => "kt-old", "status" => "done", "model" => "m",
                                 "acqReview" => Dict("entryId" => id, "round" => 0),
                                 "reply" => Dict("claims" => [Dict("kind" => "observation", "text" => "Other: stale")]))
        _acq_review_done!(stale)
        @test length(_read_bb_meta(proj.uid, id)["acqCheck"]["review"]["claims"]) == 2

        # a changed plan is a new round, and drops the review (it answered the earlier plan)
        plan["text"] = "Track B cells and count beads"
        st, r2 = post(api_acqcheck_plan, Dict("projectUid" => proj.uid, "setUid" => s.uid, "plan" => plan))
        @test r2.round == 2 && r2.review === nothing
        @test !haskey(_read_bb_meta(proj.uid, id)["acqCheck"], "review")
        @test occursin("## Model review\n\nNot run.", entry_md(proj.uid, id))
    finally
        _KIWI_AGENT[] = old_agent
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end
