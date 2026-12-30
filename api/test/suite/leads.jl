# Find leads, the run (api/src/leads.jl, docs/todo/FIND_LEADS_PLAN.md): the two turns with a scripted engine
# that calls `compare` as the MCP tool does, the ledger, the entry, and the routes. No quota spent.

# Each step of the script is a function (prompt, run id) → AgentResult: a step can compare, wait or stop the run
# while its turn is going. The run id is read where the MCP server reads it, the turn's own MCP config.
struct _LeadsFake <: Cecelia.AgentBackend
    script::Vector{Function}
    seen::Vector{NamedTuple}
end
Cecelia.agent_available(::_LeadsFake) = true
Cecelia.agent_capabilities(::_LeadsFake) = (; native_schema = true, native_mcp = true, resumable = true)
function Cecelia._run_agent_once(a::_LeadsFake, prompt, cfg; session_id, kw...)
    env = JSON3.read(read(cfg, String)).mcpServers[Symbol(Cecelia.OBSERVER_MCP_NAME)].env
    run = string(get(env, :CECELIA_LEADS_RUN, ""))
    push!(a.seen, (; prompt = String(prompt), run, session_id = String(session_id), kw...))
    popfirst!(a.script)(String(prompt), run)
end
_leads_says(reply) = Cecelia.AgentResult(true, "", 10, 20, "s1", "", JSON3.read(JSON3.write(reply)), String[])
_leads_no_gaps(_, _) = _leads_says(Dict("gaps" => []))
_leads_dies(why) = Cecelia.AgentResult(false, "", 0, 0, "", why)

# Six copies of the committed tracked movie, mice M1–M6, three per panel. Cells right of the middle are 40 %
# faster; `left` and `right` are gates on position, `most` holds nearly all of both.
function _leads_project(f)
    fx = fixture_for(:cells, :movie, :tracked, Symbol("track-table"))
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    dirs["projects"] = mktempdir()
    old_agent = _KIWI_AGENT[]
    try
        proj = create_project!(name = "api-leads")
        set = add_set!(proj; name = "movies"); save!(proj)
        src = Cecelia._load_image(fx.dir)
        for k in 1:6
            img = add_image!(set; name = "movie-$k")
            cp(joinpath(fx.dir, "labelProps"), joinpath(img._dir, "labelProps"); force = true)
            img.label_props = deepcopy(src.label_props); img.im_channel_names = deepcopy(src.im_channel_names)
            img.meta = deepcopy(src.meta)
            img.attr["Mouse"] = "M$k"; img.attr["Panel"] = k <= 3 ? "A" : "B"
            Cecelia.save!(img)
            p = img_label_props_path(img, "B"); df = label_props(p) |> as_df
            mid = Float64(sort(df.centroid_x)[length(df.label) ÷ 2])
            planted = (1 + 0.03k) .* df[!, "live.cell.speed"] .* ifelse.(df.centroid_x .> mid, 1.4, 1.0)
            label_props(p) |> add_obs(Cecelia.DataFrame("label" => df.label, "live.cell.speed" => planted)) |> Cecelia.save!
            m = load_pop_tree(img; value_name = "B")
            for (n, lo, hi) in (("left", -1e6, mid), ("right", mid + 1e-3, 1e6), ("most", -1e6, 1e6))
                add_pop!(m, n; gate = RectangleGate("centroid_x", "centroid_y", LinearTransform(), LinearTransform(), lo, hi, -1e6, 1e6))
            end
            save_pop_tree!(m, img)
        end
        f(proj, set)
    finally
        _KIWI_AGENT[] = old_agent
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end
_leads_design!(proj, set; kw...) = set_experiment_design!(proj, set, experiment_design_from(merge(
    Dict{String,Any}("group" => ["Panel"], "parents" => ["Mouse"], "status" => "confirmed", "question" => "Does the panel matter?"),
    Dict{String,Any}(string(k) => v for (k, v) in kw))))

_leads_post(f, b) = (r = _post(f, b); (r[1], JSON3.read(r[2], Dict{String,Any})))
_leads_get(uid, set_uid) = JSON3.read(api_leads_status(HTTP.Request("GET", "/api/leads/status?projectUid=$uid&setUid=$set_uid"))[2], Dict{String,Any})
_leads_wait(uid) = (t0 = time(); while haskey(_LEADS_RUNS, uid) && time() - t0 < 120; sleep(0.05); end; !haskey(_LEADS_RUNS, uid))
_leads_md(uid, id) = read(joinpath(Cecelia.projects_dir(), uid, "blackboard", id, "entry.md"), String)

const _LEADS_SPEED = Dict("measure" => "live.cell.speed", "pops" => ["B/left", "B/right"])
const _LEADS_AREA  = Dict("measure" => "area", "pops" => ["B/left", "B/right"])
_leads_ask(run, c) = _leads_post(api_leads_compare, merge(Dict{String,Any}("runId" => run), c))
_leads_named(id, higher = "right", sentence = "Cells on the right move faster than cells on the left."; why = "They sit side by side.") =
    Dict("comparison" => id, "higher" => higher, "sentence" => sentence, "why" => why)

# The points of a board's first plot, asked for as SummaryPanel.vue does: side => replicate => value. With
# `images`, only those (the image selection the click makes).
function _leads_points(uid, set, board; images = String[])
    b = only(b for b in board_summaries(load_project(uid)) if b["name"] == board)
    s = only(b["plots"])
    attrs = b["compareBy"] in ("summarised", "per_image") ? nothing : split(b["compareBy"], ",")
    body = Dict{String,Any}("projectUid" => uid, "setUid" => set.uid, "imageUids" => isempty(images) ? set.image_uids : images, "popType" => s["popType"],
        "chartType" => "boxplot", "rawPoints" => true, "measure" => s["measure"], "granularity" => s["ref"] == "track_measures" ? "track" : "cell",
        "series" => [Dict("valueName" => String(first(split(p, "/"))), "pop" => "/" * split(p, "/"; limit = 2)[2]) for p in s["pops"]],
        "scope" => attrs === nothing ? "summarised" : "per_image", "statUnit" => s["statUnit"], "imageAgg" => s["imageAgg"], "replicateAttrs" => ["Mouse"])
    attrs === nothing || (body["groupAttr"] = attrs)
    for k in ("wholePops", "sharedImages"); get(s, k, false) && (body[k] = true); end
    st, d = _leads_post(api_plot_data, body)
    @test st == 200
    Dict((attrs === nothing ? x["pop"] : x["uID"]) => Dict(zip(x["pointUnits"], x["points"])) for x in d["series"])
end
# The plot a lead opens has the comparison's own value for every replicate, exactly.
function _leads_plot_shows(uid, set, item)
    st, _ = _add_board_numbered(uid, "check $(item["id"]) $(rand(UInt16))", item["plot"]; measure_checked = true)
    @test st == 200
    got = _leads_points(uid, set, board_summaries(load_project(uid))[end]["name"])
    c = item["contrast"]
    for (k, side) in enumerate(c["kind"] == "pops" ? c["pops"] : c["groups"])
        want = Dict(v["replicate"] => v["value"] for v in item["values"] if v["side"] == k)
        # the name of a point also says its group; a mouse is in one
        have = Dict(String(first(split(u, " | "))) => v for (u, v) in got[side])
        @test !isempty(want) && have == want
    end
end

@testset "leads: every Kiwi read tool is offered to the first turn or withheld with a reason" begin
    @test all(t -> t in KIWI_READ_TOOLS, LEADS_FIND_TOOLS)
    @test isempty(intersect(Set(LEADS_FIND_TOOLS), keys(LEADS_FIND_WITHHELD)))
    @test Set(KIWI_READ_TOOLS) ⊆ union(Set(LEADS_FIND_TOOLS), keys(LEADS_FIND_WITHHELD))
    @test keys(CLAIM_REVIEW_WITHHELD) ⊆ keys(LEADS_FIND_WITHHELD)      # the analyst's reasoning, as the claim review withholds it
    # `compare`: this turn has it; Kiwi, both reviews and the second turn are denied it by name
    @test LEADS_COMPARE_TOOL in leads_find_tools() && !(LEADS_COMPARE_TOOL in _kiwi_denied_tools(leads_find_tools()))
    for others in (_kiwi_allowed_tools(), claim_review_tools(), acq_review_tools(), String[])
        @test !(LEADS_COMPARE_TOOL in others) && LEADS_COMPARE_TOOL in _kiwi_denied_tools(others)
    end
end

@testset "leads: what the first turn's answer may say" begin
    row(id, key, effect; pops = ["T/qc/P14", "T/qc/OTI/_tracked"], groups = String[], measure = "live.track.speed") = id => Dict{String,Any}(
        "id" => id, "key" => key, "effect" => effect, "contrast" => Dict{String,Any}("measure" => measure, "pops" => pops, "groups" => groups))
    rows = Dict{String,Any}(row("c1", "k1", 2.0), row("c2", "k2", -1.0; pops = ["T/_tracked"], groups = ["A", "Day 2"]), row("c3", "k1", 2.0))
    check(leads...; dropped = Set{String}()) = (shape = String[]; r = leads_check_find(Dict("leads" => collect(leads)), rows, dropped; shape_out = shape); (r..., shape))
    # a name with a number in it is no amount, and a side may be named in full
    claims, errors, _ = check(_leads_named("c1", "T/qc/OTI", "OTI tracks are faster than P14 tracks."))
    @test isempty(errors) && only(claims)["comparison"] == "c1" && only(claims)["text"] == "OTI tracks are faster than P14 tracks."
    @test isempty(check(_leads_named("c1", "OTI", "OTI tracks are faster than P14 tracks."; why = "Speed, how straight a cell goes, and how far it gets belong together."))[2])
    @test isempty(check(_leads_named("c2", "A", "Tracks are faster in A than in Day 2, also CD8 ones."))[2])
    # an id it never got is an error and no claim; the rest is wording, and the app's sentence stands in
    claims, errors, shape = check(_leads_named("c9"))
    @test isempty(claims) && occursin("\"c9\", which you did not make", only(errors)) && isempty(shape)
    for (sentence, higher, needle) in (("OTI is faster by 10 %.", "OTI", "states an amount"), ("OTI is twice as fast.", "OTI", "states an amount"),
                                       ("OTI is faster. It is also larger.", "OTI", "more than one sentence"), ("O" ^ 300, "OTI", "longer than"), ("", "OTI", "is empty"),
                                       ("P14 is slower than OTI.", "OTI", "must name OTI first"), ("OTI is not slower than P14.", "OTI", "must name OTI first"), ("OTI is faster.", "OTI", "both OTI and P14"))
        claims, errors, shape = check(_leads_named("c1", higher, sentence))
        @test errors == shape && occursin(needle, only(errors)) && only(claims)["text"] == "Speed is higher in OTI than in P14."
    end
    @test any(contains("comparison c1 has it in T/qc/OTI"), check(_leads_named("c1", "P14", "P14 is faster than OTI."))[2])
    # "OTI" inside "non-OTI" is not OTI; a one-letter group is not the article
    @test _leads_order_problem("Non-OTI cells are larger than OTI cells.", "non-OTI", "OTI") == "" && _leads_order_problem("Non-OTI cells are larger than OTI cells.", "OTI", "non-OTI") != ""
    @test _leads_order_problem("Cells in high-mix areas are faster than those in low-mix ones.", "high mix", "low mix") == "" && _leads_order_problem("There is a gap to B.", "A", "B") != ""
    @test only(check(_leads_named("c2", "Day 2", "x"))[1])["text"] == "Speed is higher in A than in Day 2 for T."
    @test only(check(_leads_named("c1", "OTI", "OTI is faster than P14."; why = "It is 3 times the usual."))[1])["why"] == ""
    # the same comparison under two ids, a dropped one, a sixth
    @test length(check(_leads_named("c1", "OTI", "OTI is faster than P14."), _leads_named("c3", "OTI", "OTI is faster than P14."))[1]) == 1
    claims, errors, _ = check(_leads_named("c1", "OTI", "OTI is faster than P14."); dropped = Set(["k1"]))
    @test isempty(claims) && occursin("dropped by the analyst", only(errors))
    @test occursin("at most 5", check((_leads_named("c1", "OTI", "OTI is faster than P14.") for _ in 1:6)...)[2][1])
    @test check() == (Dict{String,Any}[], String[], String[])          # none is an answer
    @test !isempty(leads_check_find(Dict("note" => "x"), rows)[2])

    offered = Dict("L1" => ["area", "sphericity"])
    second(checks...) = leads_check_doubt(Dict("checks" => [Dict("lead" => l, "measure" => m, "shows" => s) for (l, m, s) in checks]), offered)
    @test only(second(("L1", "area", "Size alone would do it."))[1])["measure"] == "area"
    @test occursin("not one of L1", only(second(("L2", "area", "x"))[2])) && occursin("not listed for L1", only(second(("L1", "speed", "x"))[2]))
end

@testset "leads: a whole run, from start to the entry" begin
    _leads_project() do proj, set
        uid = proj.uid
        fake = _LeadsFake(Function[], NamedTuple[])      # from the start: a machine without Claude Code answers "noAgent" to everything
        _KIWI_AGENT[] = _ -> fake
        # what has to be there first
        st = _leads_get(uid, set.uid)
        @test !st["canStart"] && st["reason"] == "noDesign" && !isempty(st["message"])
        @test _leads_post(api_leads_start, Dict("projectUid" => uid, "setUid" => set.uid)) ==
              (409, Dict{String,Any}("error" => st["message"], "reason" => "noDesign"))
        _leads_design!(proj, set; status = "inferred")
        @test _leads_get(uid, set.uid)["reason"] == "notConfirmed"
        _leads_design!(proj, set; parents = ["Panel"], group = String[])
        @test _leads_get(uid, set.uid)["reason"] == "tooFewReplicates"
        _leads_design!(proj, set)
        write_qc(set._images[2], "segment.x", "B",
                 [qc_finding("warn", "x.few", "Few cells here", "Look again.")])

        st = _leads_get(uid, set.uid)
        @test st["canStart"] && st["reason"] === nothing && st["replicate"] == Dict("attrs" => ["Mouse"], "name" => "Mouse", "n" => 6, "one" => "mouse", "many" => "mice")
        @test st["group"]["values"] == [Dict("value" => "A", "n" => 3), Dict("value" => "B", "n" => 3)]
        @test only(filter(w -> w["code"] == "x.few", st["warnings"]))["images"] == ["movie-2"]
        @test st["lastEntry"] === nothing && st["lastRun"] === nothing && st["count"] == 0

        # no run, no comparison: not with a made-up run, not with none
        @test _leads_ask("", _LEADS_SPEED)[1] == 409 && _leads_ask("20260101T000000000-abcd", _LEADS_SPEED)[1] == 409

        replies = Any[]
        append!(fake.script, [
            function (_, run)
                push!(replies, _leads_ask(run, _LEADS_SPEED), _leads_ask(run, merge(_LEADS_SPEED, Dict("pops" => ["B/left"], "groups" => ["A", "B"]))),
                      _leads_ask(run, merge(_LEADS_SPEED, Dict("measure" => "centroid_x"))), _leads_get(uid, set.uid))
                _leads_ask(run, merge(_LEADS_SPEED, Dict("measure" => "track_length_in_frames")))
                # a second start while this one runs
                push!(replies, _leads_post(api_leads_start, Dict("projectUid" => uid, "setUid" => set.uid)))
                _leads_says(Dict("leads" => [_leads_named("c7")]))
            end,
            (_, _) -> _leads_says(Dict("leads" => [_leads_named("c1")], "note" => "Looked at speed")),
            (_, _) -> _leads_says(Dict("checks" => [Dict("lead" => "L1", "measure" => "sphericity", "shows" => "Rounder cells would move faster.")])),
            function (_, run)
                push!(replies, _leads_ask(run, _LEADS_AREA), _leads_get(uid, set.uid)["running"]["stage"])
                _leads_says(Dict("gaps" => [Dict("question" => "Do cells slow down after they touch?", "missing" => "comparison", "kind" => "event", "lag" => "2 min"),
                                            Dict("question" => "Do cells on the right carry more CD69?", "missing" => "measure", "kind" => "other", "measure" => "CD69")]))
            end])
        s, r = _leads_post(api_leads_start, Dict("projectUid" => uid, "setUid" => set.uid, "model" => "haiku"))
        @test s == 200 && r["running"]["stage"] == "finding" && r["running"]["setName"] == "movies"
        run1 = r["runId"]
        @test _leads_wait(uid)

        # the comparisons, as the tool gives them back
        (s1, c1), (_, c2), (s3, c3), mid, again, late, asking = replies
        @test s1 == 200 && c1["id"] == "c1" && c1["holds"] && c1["percent"] > 0 && c1["nAgree"] == 6 && c1["comparisonsSoFar"] == 1
        @test (c1["first"], c1["second"]) == ("left", "right") && length(c1["values"]) == 12
        @test c2["id"] == "c2" && c2["pairing"] == "unpaired"
        @test s3 == 200 && occursin("told apart by", c3["refused"])      # readable, and an answer rather than a failure
        @test !mid["canStart"] && mid["reason"] == "running" && mid["running"]["count"] == 2 && mid["running"]["stage"] == "finding"
        @test again == (409, Dict{String,Any}("error" => "Claude is already looking for leads in this project", "reason" => "running"))

        # what each turn was given
        find, reask, doubt, gaps = fake.seen
        @test find.run == run1 && LEADS_COMPARE_TOOL in find.allowed_tools && !(LEADS_COMPARE_TOOL in find.disallowed_tools)
        @test find.timeout_s == LEADS_FIND_TIMEOUT_S && haskey(JSON3.read(find.json_schema).properties, :leads)
        for needle in ("Does the panel matter?", "Replicate: Mouse (6 in this set)", "A: 3 replicates", "- B/left (live)", "live.cell.speed", "Few cells here (movie-2)")
            @test occursin(needle, find.prompt)
        end
        @test !occursin("dropped them", find.prompt) && !occursin("already compared", find.prompt)
        @test reask.session_id == "s1" && occursin("\"c7\", which you did not make", reask.prompt)
        # the second: the statement and its numbers, no reason, no tool, no run
        @test occursin("Cells on the right move faster", doubt.prompt) && !occursin("side by side", doubt.prompt)
        @test isempty(doubt.allowed_tools) && LEADS_COMPARE_TOOL in doubt.disallowed_tools && doubt.run == ""
        # what it could not compare: the first turn's session, after the leads, with no tool, and `compare` closed
        @test gaps.session_id == "s1" && isempty(gaps.allowed_tools) && gaps.run == "" && asking == "asking" && late[1] == 409
        # not the compared measure, nothing built from it, and none of the four already matched
        offered = split(only(match(r"- for L1: (.*)", doubt.prompt).captures), ", ")
        @test "sphericity" in offered && isdisjoint(offered, ["live.cell.speed", "live.cell.angle", "area", "centroid_z"])
        @test !any(startswith("observer-mcp-leads"), readdir(Cecelia.config_dir()))

        # the ledger: the refusal is there and not counted, the match is there and counted
        rows = _leads_rows(uid, run1)
        @test [r["row"] for r in rows] == ["start", "compare", "compare", "refused", "refused", "match", "gap", "gap", "gap", "gapsAsked", "end"]
        @test rows[6]["measure"] == "sphericity" && rows[6]["comparison"] == "c1" && rows[end]["state"] == "done"
        @test rows[4]["asked"]["measure"] == "centroid_x" && [r["code"] for r in rows[4:5]] == ["definition", "measure"]
        @test [(g["source"], g["missing"], g["kind"], g["lag"]) for g in rows[7:9]] ==
              [("refused", "measure", "", ""), ("claude", "comparison", "event", "2 min"), ("claude", "measure", "other", "")]

        # the entry
        st = _leads_get(uid, set.uid)
        @test st["canStart"] && st["count"] == 3 && st["runs"] == 1 && st["lastRun"]["state"] == "done"
        id = st["lastEntry"]["entryId"]
        @test st["lastRun"]["entryId"] == id && st["lastEntry"]["leads"] == 1 && st["lastEntry"]["undecided"] == 1
        m = _read_bb_meta(uid, id)["leads"]
        l = only(m["leads"])
        @test l["verdict"] == "lead" && l["sentence"] == "Cells on the right move faster than cells on the left." && l["why"] == "They sit side by side."
        @test l["effect"] ≈ rows[2]["effect"] && l["values"] == rows[2]["values"] && l["p"] == rows[2]["p"] && l["pAdjusted"] ≈ min(1, 2l["p"])
        @test only(l["secondLook"])["measure"] == "sphericity" && l["decision"]["value"] == "open"
        @test l["plot"] == Dict("plot" => "cell_properties", "chart" => "boxplot", "measure" => "live.cell.speed", "pops" => ["B/left", "B/right"],
                                "statUnit" => "replicate", "imageAgg" => "mean", "compareBy" => "summarised")
        @test (m["count"], m["countRun"], m["runs"], m["distinct"]) == (3, 3, 1, 2) && m["secondLook"]["done"] && m["model"] == "haiku"
        # what the data lacks is the analyst's to read; the kind of comparison there is none of stays in the ledger
        @test length(m["couldNotTest"]) == 2 && occursin("track_length_in_frames", m["couldNotTest"][1]) &&
              m["couldNotTest"][2] == "Do cells on the right carry more CD69?" && m["gapsAsked"] == Dict("done" => true, "error" => "")
        @test m["lookedAt"] == [Dict("of" => "left vs right", "measures" => ["speed"]), Dict("of" => "left, A vs B", "measures" => ["speed"])]
        @test m["usage"]["output"] == 80
        md = _leads_md(uid, id)
        for needle in ("# Leads · movies", "1 lead from 3 comparisons and checks", "- Found and checked on the same 6 mice", "## Leads", "**$(l["sentence"])**", "- speed · right ", " % higher · 6 of 6 mice agree", "without any one mouse", "## Looked at", "- left vs right: speed", "## Couldn't test", "- Do cells on the right carry more CD69?",
                       "matched for size, depth, time, track duration, sphericity")
            @test occursin(needle, md)
        end
        @test _read_bb_meta(uid, id)["createdBy"]["via"] == "kiwi"
        @test !occursin("after they touch", md)
        entry = JSON3.read(api_blackboard_entry_get(HTTP.Request("GET", "/api/blackboard/entry?projectUid=$uid&entryId=$id"))[2])
        @test entry.entry.leads.leads[1].id == "L1"

        # ── the decision, there and back
        decide(; kw...) = _leads_post(api_leads_decide, merge(Dict{String,Any}("projectUid" => uid, "entryId" => id, "leadId" => "L1"), Dict{String,Any}(string(k) => v for (k, v) in kw)))
        @test decide(decision = "maybe")[1] == 400 && decide(decision = "dropped")[1] == 400 && decide(decision = "claim", reason = "known")[1] == 400
        @test decide(decision = "claim", leadId = "L9")[1] == 404 && decide(decision = "claim", entryId = "bb-nope")[1] == 400
        @test decide(decision = "claim")[2]["lead"]["decision"]["value"] == "claim"
        @test decide(decision = "open")[1] == 200 && _leads_get(uid, set.uid)["lastEntry"]["undecided"] == 1
        s, d = decide(decision = "dropped", reason = "known", note = "We gated them that way")
        @test s == 200 && _read_bb_meta(uid, id)["leads"]["leads"][1]["decision"]["reason"] == "known" && _leads_md(uid, id) == md

        # ── a second run: told of the dropped lead and held to it, judged with the first one's comparisons
        empty!(fake.seen)
        append!(fake.script, [
            (_, run) -> (_leads_ask(run, _LEADS_SPEED); _leads_ask(run, _LEADS_AREA); _leads_says(Dict("leads" => [_leads_named("c1")]))),
            (_, _) -> _leads_says(Dict("leads" => [], "note" => "Nothing else")), _leads_no_gaps])
        @test _leads_post(api_leads_start, Dict("projectUid" => uid, "setUid" => set.uid))[1] == 200
        @test _leads_wait(uid) && length(fake.seen) == 3                # nothing to doubt, so no second turn; the question comes all the same
        @test occursin("Cells on the right move faster than cells on the left. — already known: We gated them that way", fake.seen[1].prompt)
        @test occursin("was dropped by the analyst", fake.seen[2].prompt)
        # and of what the first run compared, by the names `compare` takes
        @test occursin("already compared these, on the same data", fake.seen[1].prompt) && occursin("- B/left vs B/right, per cell: live.cell.speed\n", fake.seen[1].prompt)
        st = _leads_get(uid, set.uid)
        m2 = _read_bb_meta(uid, st["lastEntry"]["entryId"])["leads"]
        @test isempty(m2["leads"]) && st["lastEntry"]["entryId"] != id && occursin("No leads from 2 comparisons", _leads_md(uid, st["lastEntry"]["entryId"]))
        @test isempty(m2["couldNotTest"]) && occursin("No missing data reported", _leads_md(uid, st["lastEntry"]["entryId"]))
        # a size measure opens a plot too: the cell plot offers what the images' tables hold
        area = Cecelia.lead_comparison_dict(Cecelia.lead_compare(set, lead_contrast_from(_LEADS_AREA)))
        plot, reason = leads_plot(uid, set, area["contrast"])
        @test reason == "" && (plot["plot"], plot["measure"]) == ("cell_properties", "area")
        _leads_plot_shows(uid, set, merge(area, Dict("id" => "area", "plot" => plot)))
        @test leads_plot(uid, set, merge(area["contrast"], Dict("measure" => "centroid_z"))) == (nothing, "No plot shows depth yet")
        @test leads_plot(uid, set, Dict("measure" => "area", "pops" => ["B/labels"], "popType" => "labels", "groups" => ["A", "B"], "attr" => ["Panel"])) ==
              (nothing, "No plot shows all cells of a segmentation yet")
        # what the picker hides is the frontend's list
        fe = only(filter(contains("const STRUCTURAL_COL = /"), readlines(joinpath(@__DIR__, "..", "..", "..", "frontend", "src", "utils", "measureGroups.ts"))))
        @test occursin("/" * replace(_LEADS_STRUCTURAL_COL.pattern, "(?:" => "(") * "/", fe)
        # speed again on the same data is one comparison; area is the third
        @test (m2["count"], m2["countRun"], m2["runs"], m2["distinct"]) == (5, 2, 2, 3)
        # a third, after a gate was redrawn on one image: every earlier answer may have changed, so nothing is ruled out
        img = Cecelia._load_image(set._images[1]._dir); tree = load_pop_tree(img; value_name = "B")
        add_pop!(tree, "low"; gate = RectangleGate("centroid_x", "centroid_y", LinearTransform(), LinearTransform(), -1e6, 1e6, -1e6, 50.0))
        save_pop_tree!(tree, img)
        empty!(fake.seen)
        append!(fake.script, [(_, run) -> (_leads_ask(run, _LEADS_SPEED); _leads_ask(run, _LEADS_AREA); _leads_says(Dict("leads" => [], "note" => "Nothing"))), _leads_no_gaps])
        @test _leads_post(api_leads_start, Dict("projectUid" => uid, "setUid" => set.uid))[1] == 200 && _leads_wait(uid)
        @test !occursin("already compared", fake.seen[1].prompt) && occursin("already known", fake.seen[1].prompt)
        # that run found speed clear again and named nothing: the lead of the first run was on other data, so speed stays open
        empty!(fake.seen)
        append!(fake.script, [(_, _) -> _leads_says(Dict("leads" => [], "note" => "Nothing")), _leads_no_gaps])
        @test _leads_post(api_leads_start, Dict("projectUid" => uid, "setUid" => set.uid))[1] == 200 && _leads_wait(uid)
        again = only(eachmatch(r"already compared these.*?\n\n"s, fake.seen[1].prompt)).match
        @test occursin("area", again) && !occursin("live.cell.speed", again)
    end
end

@testset "leads: the verdict is code's, over every comparison made" begin
    row(id, key, p; holds = true) = Dict{String,Any}("id" => id, "key" => key, "p" => p, "holds" => holds, "effect" => 1.0, "percent" => nothing,
        "contrast" => Dict{String,Any}("kind" => "pops", "measure" => "area", "granularity" => "cell", "popType" => "live", "pops" => ["T/a", "T/b"], "attr" => [], "groups" => []),
        "pairing" => "paired", "values" => [], "n" => [4, 4], "nAgree" => 4, "nReplicates" => 4, "test" => "", "replicatesLeftOut" => [], "imagesDropped" => [],
        "checks" => [Dict{String,Any}("check" => "matched", "at" => "size", "status" => holds ? "notRun" : "failed", "note" => "n", "numbers" => Dict())])
    says(id) = Dict{String,Any}("comparison" => id, "text" => "s $id", "why" => "")
    mine = [row("c1", "k1", 0.03), row("c2", "k2", 0.001), row("c3", "k3", 0.0001; holds = false), row("c4", "k4", 0.003; holds = false), row("c5", "k5", 0.6; holds = false)]
    j = leads_judge(says.(["c1", "c2", "c3"]), mine, mine)
    @test [(l["id"], l["comparison"], l["verdict"]) for l in j.leads] == [("L1", "c2", "lead"), ("L2", "c1", "maybe")]     # 0.03, second to last of five
    @test [(l["comparison"], l["sentence"]) for l in j.not_held] == [("c3", "s c3"), ("c4", "Area is higher in b than in a.")]
    @test j.not_held[1]["notHeldBecause"] == ["n"] && isempty(j.leads[2]["notHeldBecause"])
    # named, every check held, but not clear on its own: no maybe
    alone = [row("c1", "k1", 0.058)]
    a = leads_judge([says("c1")], alone, alone)
    @test isempty(a.leads) && only(a.not_held)["notHeldBecause"] == ["Could be chance even on its own (p = 0.058)"]
    @test only(j.leads[1]["openQuestions"])["at"] == "size"
    # earlier runs' comparisons count: the same p is no lead after a hundred others
    earlier = [row("c$i", "old$i", 0.5) for i in 1:100]
    @test all(l["verdict"] == "maybe" for l in leads_judge(says.(["c1", "c2"]), mine, vcat(earlier, mine)).leads)
    # a comparison asked twice is judged on its last answer
    twice = vcat(mine[2:2], [row("c6", "k2", 0.4; holds = false)])
    @test isempty(leads_judge([says("c2")], twice, twice).leads)
    # the second look opens a question and leaves the verdict
    it = _leads_add_look!(j.leads[1], Dict{String,Any}("id" => "m1", "measure" => "depth", "shows" => "Only deep cells differ.", "status" => "failed", "numbers" => Dict(), "note" => "Half is left"))
    @test it["verdict"] == "lead" && it["openQuestions"][end]["text"] == "Half is left. Only deep cells differ."
end

@testset "leads: what was compared, for the reader and for the next run" begin
    row(key, measure, pops; groups = String[], p = 0.5, holds = true, granularity = "cell") = Dict{String,Any}("key" => key, "p" => p, "holds" => holds,
        "contrast" => Dict{String,Any}("measure" => measure, "pops" => pops, "groups" => groups, "granularity" => granularity))
    rows = [row("k1", "area", ["T/a", "T/b"]), row("k2", "live.track.speed", ["T/b/_tracked", "T/a/_tracked"]; granularity = "track"),
            row("k3", "area", ["B/a", "B/b"]), row("k4", "area", ["T/a"]; groups = ["Day 1", "Day 2"]), row("k1", "area", ["T/a", "T/b"])]
    seen = leads_looked_at(rows)
    # the same cells whichever way round, tracked or not; the same names in two segmentations stay apart
    @test [x["measures"] for x in seen] == [["area", "speed"], ["area"], ["area"]] && allunique(x["of"] for x in seen)
    @test endswith(seen[3]["of"], ", Day 1 vs Day 2") && isempty(leads_looked_at([]))

    # showed nothing, failed a check, clear and on an entry: settled. Clear and never shown: still to be found
    set_rows = [row("null", "area", ["T/a", "T/b"]), row("failed", "SHG", ["T/a", "T/b"]; p = 0.001, holds = false),
                row("shown", "speed", ["T/a", "T/b"]; p = 0.001), row("unseen", "depth", ["T/a", "T/b"]; p = 0.001), row("null", "area", ["T/a", "T/b"])]
    settled = leads_settled(set_rows, Set(["shown"]))
    @test [r["key"] for r in settled] == ["null", "failed", "shown"]
    @test _leads_settled_lines(settled) == ["T/a vs T/b, per cell: area, SHG, speed"]
    @test isempty(leads_settled([], Set{String}()))
end

@testset "leads: the entry's words and numbers" begin
    @test leads_measure_words.(["live.track.meanTurningAngle", "area.mean", "centroid_z", "spatial.comp.cells_per_window.div", "OTI-CTV", "gBT-CTV.mean", "mem_tom"]) ==
          ["mean turning angle", "area (track mean)", "depth", "cells per window (div)", "OTI-CTV", "gBT-CTV (track mean)", "mem_tom"]
    @test _leads_replicate_noun(["Date", "Mouse"]) == ("mouse", "mice") && _leads_replicate_noun(["Donor"]) == ("donor", "donors") &&
          _leads_replicate_noun(["Mouse ID"]) == _leads_replicate_noun(String[]) == ("replicate", "replicates")
    @test _leads_pair(2.6, 2.6949) == ("2.60", "2.69") && _leads_pair(0.0, 150.4) == ("0", "150") && _leads_pair(-0.0123, 0.001) == ("−0.0123", "0.0010")
    @test _leads_reader_text("Fewer than 3 replicates at a similar area.mean, not my.area.mean", ["area", "area.mean"], ("mouse", "mice")) ==
          "Fewer than 3 mice at a similar area (track mean), not my.area.mean"
    # compared the other way round than the sentence reads: every number is turned, the key is not
    row = Dict{String,Any}("id" => "c1", "key" => "k", "p" => 0.001, "holds" => true, "effect" => -2.0, "percent" => -20.0,
        "contrast" => Dict{String,Any}("kind" => "pops", "measure" => "live.track.speed", "granularity" => "track", "popType" => "live", "pops" => ["T/a", "T/b"], "attr" => [], "groups" => []),
        "pairing" => "paired", "values" => [Dict{String,Any}("side" => s, "replicate" => r, "value" => v, "n" => 5) for (s, r, v) in ((1, "M1", 9.0), (1, "M2", 11.0), (2, "M1", 8.0), (2, "M2", 8.0))],
        "n" => [2, 2], "nAgree" => 2, "nReplicates" => 2, "test" => "", "replicatesLeftOut" => [], "imagesDropped" => [],
        "checks" => [Dict{String,Any}("check" => "otherLevels", "at" => "Panel", "status" => "passed", "note" => "", "numbers" => Dict{String,Any}("effects" => Dict{String,Any}("A" => -1.0)))])
    l = only(leads_judge([Dict{String,Any}("comparison" => "c1", "text" => "a is faster than b.", "why" => "")], [row], [row]).leads)
    @test l["sides"] == ["b", "a"] && l["contrast"]["pops"] == ["T/b", "T/a"] && l["effect"] == 2.0 && l["percent"] ≈ 25.0 && l["key"] == "k"
    @test [v["value"] for v in l["values"] if v["side"] == 2] == [9.0, 11.0] && l["checks"][1]["numbers"]["effects"]["A"] == 1.0
    @test leads_numbers_line(l, ("mouse", "mice")) == "speed · a 10.0, b 8.0 · 25 % higher · 2 of 2 mice agree · p = 0.001 (0.001 over all comparisons)"
    @test row["effect"] == -2.0 && row["values"][1]["side"] == 1          # the ledger's row is left as it was
    # what tells the populations apart: in words, each once, and no more than three
    push!(row["checks"], Dict{String,Any}("check" => "definition", "at" => "", "status" => "notRun", "note" => "raw", "numbers" => Dict{String,Any}("unknown" =>
        ["live.cell.hmm.state.movement.1", "live.cell.hmm.state.movement.2", "live.cell.hmm.transitions.movement.1_2", "live.cell.speed", "live.track.speed", "spatial.comp.B_qc__tracked.default"])))
    q = only(only(leads_judge([Dict{String,Any}("comparison" => "c1", "text" => "a is faster than b.", "why" => "")], [row], [row]).leads)["openQuestions"])
    @test q["text"] == "Not known whether live.track.speed is linked to what tells the populations apart: HMM states (movement), HMM transitions (movement), speed and 1 more"
end

@testset "leads: what could not be tested" begin
    asked(m; pops = ["T/a", "T/b/_tracked"]) = Dict{String,Any}("measure" => m, "pops" => pops)
    refused(code, a, reason = "r") = Dict{String,Any}("row" => "refused", "code" => code, "asked" => a, "reason" => reason)
    done(m) = Dict{String,Any}("row" => "compare", "contrast" => Dict{String,Any}("measure" => m, "pops" => ["T/b", "T/a"], "groups" => []))
    # a request to correct, a difference by definition, a crash: nothing the analyst's data lacks
    @test isempty(leads_refused_gaps([refused("request", asked("x")), refused("definition", asked("x")), refused("engine", asked("x")),
                                      Dict{String,Any}("row" => "refused", "asked" => asked("x"), "reason" => "from before the codes")]))
    # `area` on tracks, answered as `area.mean` for the same cells; not when the cells or the channel are others
    rows = [refused("measure", asked("area")), refused("measure", asked("area"; pops = ["T/a", "T/c"])), refused("measure", asked("CD8")), done("area.mean"), done("CD4")]
    @test [(g["missing"], g["measure"]) for g in leads_refused_gaps(rows)] == [("measure", "area"), ("measure", "CD8")]
    # too few replicates is one however the same request came back, and names the populations as a plot does
    g = only(leads_refused_gaps([refused("replicates", asked("area"), "Only 2 replicate(s) hold both T/a and T/b/_tracked") for _ in 1:3]))
    @test g["times"] == 3 && g["missing"] == "data" && leads_gap_shown(g)
    @test _leads_gap_line(g, ["area"], ("mouse", "mice")) == "Area: Only 2 mice hold both a and b"
    codes = only(leads_refused_gaps([refused("unsupported", asked("clusters.x"))]))
    @test codes["kind"] == "composition" && !leads_gap_shown(codes)
    # the set has it at another level: not data the analyst lacks, and no gap once that level was compared
    level = only(leads_refused_gaps([refused("level", asked("centroid_z.mean"))]))
    @test level["missing"] == "comparison" && !leads_gap_shown(level) && isempty(leads_refused_gaps([refused("level", asked("centroid_z.mean")), done("centroid_z")]))
    # a match the second turn asked for is on its lead already
    second = only(leads_refused_gaps([refused("measure", Dict{String,Any}("contrast" => asked("area"), "matchFor" => "CD8"))]))
    @test second["turn"] == 2 && second["measure"] == "CD8" && !leads_gap_shown(second)

    ask(; kw...) = Dict("gaps" => [merge(Dict("question" => "Do cells in Population 1 slow down after a contact?", "missing" => "comparison", "kind" => "event"),
                                         Dict(string(k) => v for (k, v) in kw))])
    check(r) = leads_check_gaps(r, ["Population 1"])
    ok, errs = check(ask(lag = "20 µm"))
    @test isempty(errs) && only(ok)["text"] == only(ok)["gap"]["text"] && only(ok)["gap"]["lag"] == "20 µm"
    for (needle, r) in (("is not a question", ask(question = "Cells slow down after a contact.")), ("asks why", ask(question = "Why do cells slow down after a contact?")),
                        ("states an amount", ask(question = "Do cells stay 12 minutes longer near vessels?")), ("`missing` can't be", ask(missing = "time")),
                        ("`kind` can't be", ask(kind = "lag")))
        cs, es = check(r)
        @test isempty(cs) && occursin(needle, only(es))
    end
    cs, es = check(ask(lag = "a while"))
    @test only(cs)["gap"]["lag"] == "" && occursin("a time or a distance", only(es))
    # a measure the set has is not missing data, whatever Claude calls it
    cs, es = leads_check_gaps(ask(missing = "measure", measure = "speed"), ["Population 1", "live.cell.speed"])
    @test !leads_gap_shown(only(cs)["gap"]) && occursin("the set has \"speed\"", only(es))
    cs, es = leads_check_gaps(ask(missing = "measure", measure = "CD69"), ["Population 1", "live.cell.speed"])
    @test leads_gap_shown(only(cs)["gap"]) && isempty(es)
    @test length(check(Dict("gaps" => repeat(ask()["gaps"], 7)))[1]) == LEADS_GAPS_MAX && isempty(check(Dict("gaps" => []))[2]) && !isempty(check(Dict())[2])
    # every value the model may use is explained to it
    @test all(k -> occursin("  - $k: ", leads_gaps_prompt()), vcat(collect(first.(LEADS_GAP_MISSING)), collect(first.(LEADS_GAP_KINDS))))

    # a side on some images only is said on the comparison, turned round with it
    c(; kw...) = merge(Dict{String,Any}("kind" => "pops", "measure" => "area", "pops" => ["T/low mix", "T/b"], "groups" => []), Dict{String,Any}(string(k) => v for (k, v) in kw))
    lacking = [Dict("of" => 16, "uids" => string.(1:7)), Dict("of" => 16, "uids" => [])]
    @test _leads_fewer_images(Dict("contrast" => c(), "imagesLacking" => lacking)) == ["low mix is on 9 of 16 images"]
    @test _leads_fewer_images(Dict("contrast" => c(kind = "attr", pops = ["T/low mix"], groups = ["A", "B"]), "imagesLacking" => lacking)) == ["low mix in A is on 9 of 16 images"]
    @test isempty(_leads_fewer_images(Dict("contrast" => c())))
end

@testset "leads: a run that is stopped, fails, or was cut off" begin
    _leads_project() do proj, set
        uid = proj.uid
        _leads_design!(proj, set)
        fake = _LeadsFake(Function[], NamedTuple[])
        _KIWI_AGENT[] = _ -> fake
        start() = _leads_post(api_leads_start, Dict("projectUid" => uid, "setUid" => set.uid))
        entries() = length(_read_bb_registry(uid))
        @test _leads_post(api_leads_stop, Dict("projectUid" => uid))[1] == 404

        # Stop: the ledger stays, nothing is written, and the run takes no more comparisons
        late = Ref{Any}(nothing)
        push!(fake.script, function (_, run)
            _leads_ask(run, _LEADS_SPEED)
            @test _leads_post(api_leads_stop, Dict("projectUid" => uid))[1] == 200
            late[] = _leads_ask(run, _LEADS_AREA)
            _leads_says(Dict("leads" => [_leads_named("c1")]))
        end)
        @test start()[1] == 200 && _leads_wait(uid)
        st = _leads_get(uid, set.uid)
        @test late[][1] == 409 && entries() == 0 && st["lastEntry"] === nothing
        @test (st["lastRun"]["state"], st["count"], st["canStart"]) == ("stopped", 1, true)

        # the first turn dies: a failed run, not "no leads"
        push!(fake.script, (_, _) -> _leads_dies("You've hit your limit"))
        @test start()[1] == 200 && _leads_wait(uid)
        st = _leads_get(uid, set.uid)
        @test st["lastRun"]["state"] == "failed" && occursin("hit your limit", st["lastRun"]["error"]) && entries() == 0

        # the second dies: the leads are written, marked
        append!(fake.script, [(_, run) -> (_leads_ask(run, _LEADS_SPEED); _leads_says(Dict("leads" => [_leads_named("c1")]))),
                              (_, _) -> _leads_dies("You've hit your limit"), (_, _) -> _leads_dies("You've hit your limit")])
        @test start()[1] == 200 && _leads_wait(uid)
        id = _leads_get(uid, set.uid)["lastEntry"]["entryId"]
        m = _read_bb_meta(uid, id)["leads"]
        @test length(m["leads"]) == 1 && !m["secondLook"]["done"] && occursin("Not looked at a second time: You've hit your limit", _leads_md(uid, id))
        # so does the last question: said, and no reason to lose the leads
        @test !m["gapsAsked"]["done"] && occursin("Claude's own list is missing: You've hit your limit", _leads_md(uid, id))
        @test m["count"] == 2 && m["distinct"] == 1               # the stopped run's comparison counts, and is the same one

        # populations that share cells: the plot is told to read each whole, and shows the comparison's values
        append!(fake.script, [(_, run) -> (_leads_ask(run, merge(_LEADS_SPEED, Dict("pops" => ["B/left", "B/most"])));
                                           _leads_says(Dict("leads" => [_leads_named("c1", "most", "Most cells are faster than those on the left.")]))),
                              (_, _) -> _leads_says(Dict("checks" => [])), _leads_no_gaps])
        @test start()[1] == 200 && _leads_wait(uid)
        # Stop during the last question: the ledger stays, nothing is written
        before = entries()
        append!(fake.script, [(_, run) -> (_leads_ask(run, _LEADS_SPEED); _leads_says(Dict("leads" => []))),
                              (_, _) -> (_leads_post(api_leads_stop, Dict("projectUid" => uid)); _leads_no_gaps("", ""))])
        @test start()[1] == 200 && _leads_wait(uid) && entries() == before && _leads_get(uid, set.uid)["lastRun"]["state"] == "stopped"
        m = _read_bb_meta(uid, _leads_get(uid, set.uid)["lastEntry"]["entryId"])["leads"]
        shared = vcat(m["leads"], m["notHeld"])[1]
        @test shared["plot"]["wholePops"] && shared["plotReason"] == ""
        _leads_plot_shows(uid, set, shared)

        # a turn is over for the run only when its slot is free, or the next one would be refused
        rec = Dict{String,Any}("turnId" => "kt-x", "status" => "done")
        ch = Channel{Any}(1); put!(ch, rec); _KIWI_RUNNING[uid] = rec
        # a crash of the engine: the model and the ledger get its error, an open question does not
        broken = LeadsRun("r-broken", uid, set.uid, "movies", "haiku", time(), "", ReentrantLock(), LEADS_CHECKING, "", "", false, 0, 0)
        crash() = error("no table for img123")
        @test occursin("img123", @test_logs (:warn,) _leads_compute(crash, broken, Dict{String,Any}())[2])
        @test (@test_logs (:warn,) _leads_compute(crash, broken, Dict{String,Any}(); failed = "Not computed")) == (nothing, "Not computed")
        @test _leads_compute(() -> Cecelia._lead_refuse("Too few"), broken, Dict{String,Any}(); failed = "Not computed") == (nothing, "Too few")
        @test all(r -> r["row"] == "refused", _leads_rows(uid, "r-broken")) && [r["code"] for r in _leads_rows(uid, "r-broken")] == ["engine", "engine", "request"] && occursin("img123", _leads_rows(uid, "r-broken")[2]["reason"])
        waiting = Threads.@spawn _leads_wait_turn(LeadsRun("r", uid, set.uid, "movies", "haiku", time(), "", ReentrantLock(), LEADS_FINDING, "kt-x", "", false, 0, 0), ch)
        try
            @test timedwait(() -> istaskdone(waiting), 0.5) == :timed_out
            @test _leads_get(uid, set.uid)["reason"] == "busy" && start()[1] == 409
        finally
            delete!(_KIWI_RUNNING, uid)
        end
        @test fetch(waiting) === rec

        # the backend went down in the middle: a start with no end, and nothing in memory
        _leads_log!(uid, "99991231T000000000-abcd", Dict{String,Any}("row" => "start", "setUid" => set.uid))
        st = _leads_get(uid, set.uid)
        @test st["running"] === nothing && st["canStart"] && st["lastRun"]["state"] == "interrupted"

        # AI off: refused like every other model turn, and the popover knows why
        was = Cecelia.AI_PROFILE_DEFAULT[]; Cecelia.AI_PROFILE_DEFAULT[] = false
        try
            s, r = start()
            @test s == 403 && r["error"] == Cecelia.AI_OFF_MESSAGE && _leads_get(uid, set.uid)["reason"] == "aiOff"
        finally
            Cecelia.AI_PROFILE_DEFAULT[] = was
        end
    end
end

@testset "leads: from a lead to a claim and back" begin
    _leads_project() do proj, set
        uid = proj.uid
        _leads_design!(proj, set)
        fake = _LeadsFake(Function[], NamedTuple[]); _KIWI_AGENT[] = _ -> fake
        panel = Dict("measure" => "live.cell.speed", "pops" => ["B/right"], "groups" => ["A", "B"])
        append!(fake.script, [(_, run) -> (_leads_ask(run, _LEADS_SPEED); _leads_ask(run, panel);
                                           _leads_says(Dict("leads" => [_leads_named("c1"), _leads_named("c2", "B", "Cells are faster in B than in A.")]))),
                              (_, _) -> _leads_says(Dict("checks" => []))])
        @test _leads_post(api_leads_start, Dict("projectUid" => uid, "setUid" => set.uid))[1] == 200 && _leads_wait(uid)
        id = _leads_get(uid, set.uid)["lastEntry"]["entryId"]
        m = _read_bb_meta(uid, id)["leads"]
        items = vcat(m["leads"], m["notHeld"])
        l = m["leads"][1]
        # one group between the levels of an attribute: compared by it, the same values
        attr = only(x for x in items if x["contrast"]["kind"] != "pops")
        @test attr["plot"]["compareBy"] == "Panel" && attr["plot"]["pops"] == ["B/right"]
        _leads_plot_shows(uid, set, attr)

        # ── the plot, on a board that carries the lead
        open_(; kw...) = _leads_post(api_leads_plot, merge(Dict{String,Any}("projectUid" => uid, "entryId" => id, "leadId" => l["id"]), Dict{String,Any}(string(k) => v for (k, v) in kw)))
        @test open_(leadId = "L9")[1] == 404 && open_(entryId = "../x")[1] == 400 && open_(projectUid = "nope")[1] == 404
        st, first_ = open_()
        @test st == 200 && first_["created"] && first_["board"] == "Lead · speed · left, right"
        got = _leads_points(uid, set, first_["board"])
        @test all(got[p] == Dict(v["replicate"] => v["value"] for v in l["values"] if v["side"] == k) for (k, p) in enumerate(l["contrast"]["pops"]))
        path = Cecelia.boards_doc_path(joinpath(Cecelia.projects_dir(), uid))
        slot(l) = l["contents"][1]["state"]
        doc = JSON3.read(read(path, String), Dict{String,Any})
        mine = first(lay for (_, lay) in doc["layouts"] if haskey(slot(lay), "lead"))
        @test slot(mine)["lead"] == Dict("entryId" => id, "leadId" => l["id"], "verdict" => "lead", "sentence" => l["sentence"],
                                         "leads" => 2, "maybes" => 0, "count" => m["count"], "measure" => "live.cell.speed",
                                         "populations" => ["B/left", "B/right"], "groupAttrs" => [], "attrs" => ["Mouse"])
        # the way back finds it, also drawn as another chart of the same points
        @test open_()[2] == Dict("ok" => true, "board" => first_["board"], "created" => false)
        edit(f) = (d = JSON3.read(read(path, String), Dict{String,Any}); for (_, lay) in d["layouts"]; haskey(slot(lay), "lead") && f(lay); end; write(path, JSON3.write(d)))
        for chart in ("bar", "strip", "violin")
            edit(lay -> slot(lay)["chartType"] = chart)
            @test !open_()[2]["created"]
        end
        # Kiwi's proposals don't take a plot that keeps shared cells in both for theirs
        kiwi = Dict("plot" => "cell_properties", "measure" => "live.cell.speed", "pops" => ["B/left", "B/right"])
        held = only(b for b in board_summaries(load_project(uid)) if b["name"] == first_["board"])["plots"][1]
        @test kiwi_slot_holds(held, kiwi) && !any(k -> kiwi_slot_holds(merge(held, Dict(k => true)), kiwi), ("wholePops", "sharedImages"))
        # changed so that it shows other values, it is left alone and a new one is made
        for f in (lay -> slot(lay)["imageAgg"] = "median", lay -> lay["shared"]["compareMode"] = "per_image", lay -> slot(lay)["statUnit"] = "image",
                  lay -> slot(lay)["wholePops"] = true, lay -> slot(lay)["sharedImages"] = true, lay -> slot(lay)["measure"] = "area", lay -> pop!(slot(lay)["sel"]))
            edit(f)
            again = open_()[2]
            @test again["created"] && again["board"] != first_["board"]
        end

        # ── the claim keeps what it needs of the lead
        claim(; kw...) = merge(Dict{String,Any}("projectUid" => uid, "setUid" => set.uid, "populations" => ["B/left", "B/right"], "measure" => "live.cell.speed",
                                                "unitAttrs" => ["Mouse"], "text" => "Right is faster"), Dict{String,Any}(string(k) => v for (k, v) in kw))
        short(d) = [f["short"] for f in d["findings"] if f["code"] == "claim.lead_same_replicates"]
        lead_src = Dict("kind" => "lead", "entryId" => id, "leadId" => l["id"])
        st, plain = _leads_post(api_claim_state, claim())
        @test st == 200 && isempty(short(plain)) && !any(c["id"] == "S2.lead" for c in plain["checks"])
        read_entry() = JSON3.read(api_blackboard_entry_get(HTTP.Request("GET", "/api/blackboard/entry?projectUid=$uid&entryId=$id"))[2], Dict{String,Any})["entry"]["leads"]["leads"][1]
        @test !haskey(read_entry(), "claim")
        st, d = _leads_post(api_claim_state, claim(source = lead_src))
        @test st == 200 && short(d) == ["Found and checked on the same 6 mice"]
        @test occursin("- ⚠ Found and checked on the same 6 mice → Test it on new mice.", _leads_md(uid, d["entryId"]))
        src = _read_bb_meta(uid, d["entryId"])["claim"]["source"]
        @test src["runId"] == m["runId"] && src["n"] == 6 && src["replicates"] == ["M$k" for k in 1:6] && src["attrs"] == ["Mouse"]
        # …through a restatement that names no source, and a second look
        d2 = _leads_post(api_claim_state, claim(text = "Right is much faster", entryId = d["entryId"], source = Dict("boardId" => "b", "panelId" => "p")))[2]
        @test d2["round"] == 2 && short(d2) == short(d)
        @test short(_leads_post(api_claim_check, Dict("projectUid" => uid, "entryId" => d["entryId"]))[2]) == short(d)

        # ── the entry shows the claim; nothing of that is stored
        @test read_entry()["claim"] == Dict("entryId" => d["entryId"], "title" => "Right is much faster")
        @test !haskey(_read_bb_meta(uid, id)["leads"]["leads"][1], "claim")
        # restated about something else the plot was switched to, it is not about the lead any more
        for kw in ((; measure = "area"), (; populations = ["B/left"]), (; groupAttrs = ["Panel"]))
            moved = _leads_post(api_claim_state, claim(; text = "Something else", entryId = d["entryId"], kw...))[2]
            @test isempty(short(moved)) && !any(c["id"] == "S2.lead" for c in moved["checks"]) && !haskey(read_entry(), "claim")
        end
        @test short(_leads_post(api_claim_state, claim(entryId = d["entryId"]))[2]) == short(d)
        # a lead that is gone: the claim is stated, and the check says it could not look
        st, g = _leads_post(api_claim_state, claim(text = "Another", source = merge(lead_src, Dict("leadId" => "L9"))))
        @test st == 200 && isempty(short(g)) && g["skipped"]["S2.lead"] == "the lead it was made from is gone"
        # the leads entry deleted: the claim still has its finding
        rm(joinpath(Cecelia.projects_dir(), uid, "blackboard", id); recursive = true)
        @test short(_leads_post(api_claim_check, Dict("projectUid" => uid, "entryId" => d["entryId"]))[2]) == short(d)
        @test open_()[1] == 404
    end
end
