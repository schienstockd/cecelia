# ── Find leads: a run ────────────────────────────────────────────────────────────────────────────────
#
# docs/todo/FIND_LEADS_PLAN.md. Claude looks through a set for differences the analyst has not asked about; Cecelia
# computes every one (app/src/leads.jl), counts them, checks them and decides what is a lead.
#
#   POST /api/leads/start ─ turn 1 (find) ─ MCP `compare` ─ POST /api/leads/compare ─ a ledger row per call
#                           code: lead / maybe / did not hold up, over every comparison made on the set
#                           turn 2 (what could fake it) ─ code matches for the measures it names ─ ledger
#                           turn 1 again: what it could not compare (leads/gaps.jl) ─ ledger
#                           a Blackboard entry, meta `leads` (leads/entry.jl)
#
#   leads/turns.jl — the two turns: tools, prompts, answers and their checks (pure)
#   leads/gaps.jl  — what could not be tested: from refusals and from one more question
#   leads/entry.jl — the entry: items, text, the analyst's decisions
#   leads/plot.jl  — from a lead to a claim: its plot, the board it opens on, what the claim keeps of it
#   this file      — the run (one worker task per project), the ledger, the routes
#
# Both turns are Kiwi turns (`kiwi_start_turn`), one after the other: a turn holds its project's one slot until its
# `on_done` has returned, so the second is started by the run's own worker once the slot is free, never from `on_done`.
#
# A run lives in memory only. Its ledger has a `start` row and an `end` row; one with no `end` that isn't in memory
# was cut off (the backend stopped), and reads as `interrupted`.

include("leads/turns.jl")
include("leads/gaps.jl")
include("leads/entry.jl")
include("leads/plot.jl")

const LEADS_FIND_TIMEOUT_S = 1800
const LEADS_DOUBT_TIMEOUT_S = 600
"""How long the second turn waits for the Kiwi slot when the user asked something between the two."""
const LEADS_SLOT_WAIT_S = Ref(300.0)

@enum LeadsStage LEADS_FINDING LEADS_JUDGING LEADS_CHECKING LEADS_ASKING LEADS_WRITING
const _LEADS_STAGE_STR = Dict(LEADS_FINDING => "finding", LEADS_JUDGING => "judging", LEADS_CHECKING => "checking", LEADS_ASKING => "asking", LEADS_WRITING => "writing")
Base.string(s::LeadsStage) = _LEADS_STAGE_STR[s]

mutable struct LeadsRun
    const id::String
    const project::String
    const set::String
    const set_name::String
    const model::String
    const started::Float64
    const started_at::String
    const ledger::ReentrantLock      # one comparison at a time, its row written before the next begins
    stage::LeadsStage
    turn::String                     # the Kiwi turn now running, for Stop
    find_turn::String                # the first one, whose session is asked again (`_leads_ask_gaps!`)
    stopped::Bool
    compared::Int
    matched::Int
end

const _LEADS_RUNS = Dict{String,LeadsRun}()          # project → its run
const _LEADS_LOCK = ReentrantLock()
_leads_running(uid) = lock(() -> get(_LEADS_RUNS, String(uid), nothing), _LEADS_LOCK)

# ── The ledger ───────────────────────────────────────────────────────────────────────────────────────
# `<project>/leads/<run>.jsonl`, append-only. Run ids sort by time, so the files do. Rows, by `row`:
#   start   {runId, setUid, setName, model, at, by, data}     `data`: `lead_data_stamp`, what the set held
#   compare {id: "c7", at} + lead_comparison_dict     what the chance rule counts
#   refused {at, asked, code, reason}                 kept, never counted. `code`: `LeadRefusal`, or `engine` for a crash
#   gap     {at} + leads/gaps.jl                      what could not be tested, never counted
#   gapsAsked {at, error}                          Claude was asked for gaps; `error` when it gave no answer
#   match   {id: "m2", of: "L1", comparison, measure, shows, at} + lead_check_dict     counted, never fed to the chance rule
#   end     {state: done | stopped | failed, at, entryId, error}

_leads_dir(uid) = joinpath(projects_dir(), String(uid), "leads")
_leads_path(uid, run_id) = joinpath(_leads_dir(uid), String(run_id) * ".jsonl")
_leads_new_id() = Dates.format(Dates.now(), "yyyymmddTHHMMSSsss") * "-" * gen_uid(4)

_leads_log!(uid, run_id, row) = append_jsonl!(_leads_path(uid, run_id), [_json_safe(merge(Dict{String,Any}("at" => string(Dates.now())), row))])

_leads_rows(uid, run_id)::Vector{Dict{String,Any}} =
    Dict{String,Any}[JSON3.read(JSON3.write(r), Dict{String,Any}) for r in read_jsonl(_leads_path(uid, run_id))]
_leads_of(rows, kinds...) = filter(r -> r["row"] in kinds, rows)
_leads_compared(runs) = reduce(vcat, (_leads_of(r.rows, "compare") for r in runs); init = Dict{String,Any}[])
_leads_count(rows) = length(_leads_of(rows, "compare", "match"))

"""Every run on a set, oldest first: `(; id, rows)` from its ledger."""
function leads_runs(uid::AbstractString, set_uid::AbstractString)
    dir = _leads_dir(uid)
    out = NamedTuple{(:id, :rows),Tuple{String,Vector{Dict{String,Any}}}}[]
    for f in (isdir(dir) ? sort!(filter(endswith(".jsonl"), readdir(dir))) : String[])
        id = String(chopsuffix(f, ".jsonl")); rows = _leads_rows(uid, id)
        !isempty(rows) && rows[1]["row"] == "start" && rows[1]["setUid"] == set_uid && push!(out, (; id, rows))
    end
    out
end

# ── One comparison (the MCP tool) ────────────────────────────────────────────────────────────────────

# What `compare` sends back: the numbers, shortened, and the checks. Not whether it is a lead: that depends on
# how many comparisons there will have been.
function _leads_reply(row, n::Int)
    r4(x) = x isa AbstractFloat ? round(x; sigdigits = 4) : x
    s1, s2 = _leads_sides(row["contrast"])
    Dict{String,Any}("id" => row["id"], "contrast" => row["contrast"], "first" => s1, "second" => s2,
        "values" => [Dict{String,Any}("side" => v["side"], "replicate" => v["replicate"], "value" => r4(v["value"]), "n" => v["n"]) for v in row["values"]],
        "effect" => r4(row["effect"]), "percent" => r4(row["percent"]), "nAgree" => row["nAgree"], "nReplicates" => row["nReplicates"],
        "pairing" => row["pairing"], "p" => r4(row["p"]), "holds" => row["holds"],
        "checks" => [Dict{String,Any}("check" => ch["check"], "at" => ch["at"], "status" => ch["status"], "note" => ch["note"]) for ch in row["checks"]],
        "comparisonsSoFar" => n)
end

# Compute under the run's ledger lock and hand the result to `log`. A refusal is a row and a readable reason. Any
# other failure of the engine is one too, so one bad comparison can't end a run; its error goes to the model and the
# ledger, `failed` is what an analyst reads instead.
function _leads_compute(f, run::LeadsRun, asked::AbstractDict; failed = "")
    refused, code = false, "engine"
    reason = try
        return f(), ""
    catch e
        refused = e isa LeadRefused
        refused && (code = string(e.code))
        refused ? e.reason : (@warn "Leads: a comparison failed" run = run.id asked exception = (e, catch_backtrace());
                                        "This could not be computed ($(sprint(showerror, e))): ask something else")
    end
    _leads_log!(run.project, run.id, Dict{String,Any}("row" => "refused", "asked" => asked, "code" => code, "reason" => reason))
    nothing, refused || isempty(failed) ? reason : failed
end

"""
    leads_compare!(run, asked) -> Dict | nothing

One `compare` call: computed, written to the ledger, then answered, so the count can't miss one. `{refused}` with
the reason when it can't be made; `nothing` when the run is not looking for leads (any more).
"""
function leads_compare!(run::LeadsRun, asked::AbstractDict)::Union{Dict{String,Any},Nothing}
    lock(run.ledger) do
        (run.stage == LEADS_FINDING && !run.stopped) || return nothing
        r, reason = _leads_compute(run, asked) do
            set = _cohort_set(run.project, run.set)
            set isa Tuple && throw(LeadRefused("The set can't be read any more"))
            lead_compare(set, lead_contrast_from(asked))
        end
        r === nothing && return Dict{String,Any}("refused" => reason)
        row = _json_safe(merge(lead_comparison_dict(r), Dict{String,Any}("row" => "compare", "id" => "c$(run.compared + 1)")))
        _leads_log!(run.project, run.id, row)
        run.compared += 1
        _leads_reply(row, run.compared)
    end
end

# ── Before a run: can it start, and what is still open ───────────────────────────────────────────────

const _LEADS_BLOCKED = Dict(
    :aiOff => "AI is off", :noAgent => "Claude Code is not installed",
    :noImages => "The set has no included images", :noDesign => "Describe the experiment first: what is a replicate?",
    :notConfirmed => "Confirm the design first", :noReplicate => "Name the replicate in the design",
    :running => "Claude is already looking for leads in this project", :busy => "Claude is busy with another question")

function _leads_blocked_text(reason::Symbol, ready)::String
    reason == :tooFewReplicates || return _LEADS_BLOCKED[reason]
    need = Cecelia.LEAD_MIN_REPLICATES
    # enough in all, not enough on both sides of any two groups
    ready.n >= need ? "Too few replicates: $(need) needed in each of two groups" :
        "Too few replicates: $(ready.n) of $(need)"
end

# The open warnings of the set: what the acquisition check's plan leaves open, and QC. A finding per image says that
# image's own numbers, so the same problem on five images is one row with their names.
function _leads_warnings(uid::AbstractString, set::CciaSet)::Vector{Dict{String,Any}}
    out, at = Dict{String,Any}[], Dict{String,Dict{String,Any}}()
    function add!(source, code, text, action, image)
        w = get!(at, string(source, "|", code)) do
            push!(out, Dict{String,Any}("source" => first(split(source, ':')), "code" => code, "text" => text, "action" => action, "images" => String[]))[end]
        end
        isempty(image) || image in w["images"] || push!(w["images"], image)
    end
    imgs = filter(image_included, set._images)
    id = _acq_entry_for(uid, set.uid)
    plan = isempty(id) ? nothing : get(_read_bb_meta(uid, id)["acqCheck"], "plan", nothing)
    if plan isa AbstractDict
        name_of = Dict(i.uid => i.name for i in imgs)
        # a problem the check reports for the set and again per image (`<code>_image`) is one row in the set's words
        for f in sort(Cecelia.acq_open(Cecelia.acq_check(plan, Cecelia.acq_set_facts(set))); by = f -> f["scope"] != "set")
            f["scope"] == "set" || haskey(name_of, f["scope"]) || continue
            add!("acquisition", chopsuffix(f["code"], "_image"), f["short"], f["long"], get(name_of, f["scope"], ""))
        end
    end
    for img in imgs, (key, doc) in Cecelia.all_qc_docs(img)
        doc = JSON3.read(JSON3.write(doc), Dict{String,Any})
        for f in something(get(doc, "findings", nothing), Any[])
            get(f, "level", "") in ("warn", "fail") || continue
            code = string(something(get(f, "code", nothing), get(f, "key", nothing), get(f, "short", "")))
            add!("qc:" * string(first(split(string(key), '/'))), code, string(get(f, "short", "")), string(get(f, "long", "")), img.name)
        end
    end
    out
end

_leads_warning_line(w) = string(w["text"], isempty(w["images"]) ? "" : " ($(join(first(w["images"], 4), ", "))$(length(w["images"]) > 4 ? " and $(length(w["images"]) - 4) more" : ""))")

# Why a run can't start here, or `:ok`. The AI switch and the CLI first: without them nothing else matters.
function _leads_gate(uid::AbstractString, ready)::Symbol
    Cecelia.ai_refusal() === nothing || return :aiOff
    Cecelia.agent_available(_KIWI_AGENT[](observer_default_model())) || return :noAgent
    ready.reason == :ok || return ready.reason
    _leads_running(uid) === nothing || return :running
    lock(() -> haskey(_KIWI_RUNNING, uid), _KIWI_LOCK) ? :busy : :ok
end

_leads_run_dict(run::LeadsRun) = Dict{String,Any}("runId" => run.id, "setUid" => run.set, "setName" => run.set_name,
    "stage" => string(run.stage), "stopping" => run.stopped, "startedAt" => run.started_at,
    "seconds" => round(Int, time() - run.started), "count" => run.compared + run.matched, "turnId" => run.turn, "model" => run.model)

"""
    leads_status(uid, set) -> Dict

What the button's popover shows: can a run start (else `reason` and a line of copy), the replicate, group and n, the
open warnings, the running stage, how the last run ended, and the last entry.
"""
function leads_status(uid::AbstractString, set::CciaSet)::Dict{String,Any}
    ready = lead_readiness(set)
    gate = _leads_gate(uid, ready)
    running = _leads_running(uid)
    runs = leads_runs(uid, set.uid)
    done = filter(r -> running === nothing || r.id != running.id, runs)
    last_run = if isempty(done)
        nothing
    else
        r = last(done); e = _leads_of(r.rows, "end")
        Dict{String,Any}("runId" => r.id, "startedAt" => r.rows[1]["at"], "count" => _leads_count(r.rows),
                         "state" => isempty(e) ? "interrupted" : e[end]["state"], "endedAt" => isempty(e) ? nothing : e[end]["at"],
                         "entryId" => isempty(e) ? nothing : get(e[end], "entryId", nothing),
                         "error" => isempty(e) ? "" : something(get(e[end], "error", nothing), ""))
    end
    entries = _leads_entries(uid, set.uid)
    Dict{String,Any}(
        "canStart" => gate == :ok, "reason" => gate == :ok ? nothing : string(gate),
        "message" => gate == :ok ? "" : _leads_blocked_text(gate, ready),
        "replicate" => Dict{String,Any}("attrs" => ready.replicate, "name" => _leads_replicate_name(ready.replicate), "n" => ready.n,
                                         "one" => _leads_replicate_noun(ready.replicate)[1], "many" => _leads_replicate_noun(ready.replicate)[2]),
        "group" => Dict{String,Any}("attrs" => ready.group, "name" => _leads_replicate_name(ready.group),
                                    "values" => [Dict{String,Any}("value" => g, "n" => n) for (g, n) in ready.groups]),
        "warnings" => _leads_warnings(uid, set), "running" => running === nothing ? nothing : _leads_run_dict(running),
        "count" => sum(r -> _leads_count(r.rows), runs; init = 0), "runs" => length(runs), "lastRun" => last_run,
        "lastEntry" => isempty(entries) ? nothing : merge(_leads_list_row(entries[1].leads), Dict{String,Any}("entryId" => entries[1].id)))
end

# ── The run ──────────────────────────────────────────────────────────────────────────────────────────

_leads_say(run::LeadsRun; extra...) = broadcast_ws(merge(Dict{String,Any}("type" => "leads:run", "projectUid" => run.project,
    "setUid" => run.set, "runId" => run.id, "state" => "running", "stage" => string(run.stage)),
    Dict{String,Any}(string(k) => v for (k, v) in extra)))

# Stop and the stage change under one lock, so a run is either stopped or goes on, never both
function _leads_enter!(run::LeadsRun, stage::LeadsStage)::Bool
    went = lock(run.ledger) do        # waits for a comparison under way: its row belongs to the stage it was asked in
        lock(_LEADS_LOCK) do
            run.stopped && return false
            run.stage = stage
            true
        end
    end
    went && _leads_say(run)
    went
end

# Start a Kiwi turn for the run: `(channel its record will come on, 200, "")`, or `(nothing, status, why)`.
function _leads_turn!(start::Function, run::LeadsRun)
    finished = Channel{Any}(1)
    status, rec = start(r -> put!(finished, r))
    status == 200 || return nothing, status, string(get(rec, "error", "Claude could not start"))
    run.turn = rec["turnId"]
    run.stopped && cancel_job!(run.turn)
    finished, 200, ""
end
# Its record, once its slot is free too. A turn cancelled from the Kiwi feed stops the run, as its own Stop does.
function _leads_wait_turn(run::LeadsRun, finished::Channel)
    rec = take!(finished)
    while lock(() -> get(get(_KIWI_RUNNING, run.project, Dict{String,Any}()), "turnId", "") == rec["turnId"], _KIWI_LOCK)
        sleep(0.02)
    end
    rec["status"] == "cancelled" && lock(() -> (run.stopped = true), _LEADS_LOCK)
    rec
end

# What went wrong with a turn that brought nothing, in one line.
_leads_turn_error(rec) = (r = get(rec, "reply", nothing);
    es = r isa AbstractDict ? get(r, "errors", String[]) : String[];
    isempty(es) ? string(get(rec, "error", "Claude's reply could not be used")) : string(first(es)))

function _leads_add_usage!(usage, rec)
    r = get(rec, "reply", nothing)
    r isa AbstractDict || return usage
    for k in ("input", "output"); usage[k] += get(get(r, "usage", Dict()), k, 0); end
    usage
end

_leads_extra(run, stage) = Dict{String,Any}("leadsRun" => Dict{String,Any}("runId" => run.id, "setUid" => run.set, "setName" => run.set_name, "stage" => stage))

"""
    leads_start(uid, set_uid; model) -> (status, body)

Start a run on a set: `{runId, turnId, running}`, or why it can't (`{error, reason}`, 409; 403 with AI off; 503 without the CLI).
"""
function leads_start(uid::AbstractString, set_uid::AbstractString; model::AbstractString = observer_default_model())
    refusal = Cecelia.ai_refusal()
    refusal === nothing || return 403, refusal
    set = _cohort_set(uid, set_uid)
    set isa Tuple && return set[1], Dict{String,Any}("error" => "Set not found")
    ready = lead_readiness(set)
    no(reason, st = 409) = (st, Dict{String,Any}("error" => _leads_blocked_text(reason, ready), "reason" => string(reason)))
    gate = _leads_gate(uid, ready)
    gate == :ok || return no(gate, gate == :noAgent ? 503 : 409)
    run = LeadsRun(_leads_new_id(), uid, set_uid, set.name, observer_valid_model(model), time(), string(Dates.now()),
                   ReentrantLock(), LEADS_FINDING, "", "", false, 0, 0)
    lock(_LEADS_LOCK) do
        haskey(_LEADS_RUNS, run.project) ? false : (_LEADS_RUNS[run.project] = run; true)
    end || return no(:running)
    config = ""
    drop() = (lock(() -> delete!(_LEADS_RUNS, run.project), _LEADS_LOCK); rm(_leads_path(uid, run.id); force = true);
              isempty(config) || rm(config; force = true))
    try
        design, measures = experiment_design(set), lead_measures(set)
        dropped = leads_dropped(uid, set_uid)
        data = lead_data_stamp(set)
        # only runs on the data as it is now: a mouse added or a gate redrawn can turn every earlier answer
        same = filter(r -> get(r.rows[1], "data", "") == data, leads_runs(uid, set_uid))
        shown = Set{String}(x["key"] for e in _leads_entries(uid, set_uid) if any(r -> r.id == e.leads["runId"], same) for x in e.leads["leads"])
        settled = leads_settled(_leads_compared(same), shown)
        pops = _leads_set_pops(uid, measures)
        prompt = leads_find_prompt(; set_name = set.name, set_uid, design, ready, pops, measures, dropped, settled,
                                   warnings = _leads_warning_line.(_leads_warnings(uid, set)))
        dropped_keys = Set{String}(d["key"] for d in dropped)
        _leads_log!(uid, run.id, Dict{String,Any}("row" => "start", "runId" => run.id, "setUid" => set_uid, "setName" => set.name,
                                                  "model" => run.model, "by" => author_stamp(), "data" => data))
        config = _write_observer_mcp_config(; leads_run = run.id)
        finished, status, why = _leads_turn!(run) do on_done
            kiwi_start_turn(uid, prompt; model = run.model, system_prompt = leads_find_system_prompt(uid),
                allowed_tools = leads_find_tools(), timeout_s = LEADS_FIND_TIMEOUT_S, reply_schema = leads_find_schema(),
                validate = (reply; shape_out) -> leads_check_find(reply, Dict(r["id"] => r for r in _leads_of(_leads_rows(uid, run.id), "compare")),
                                                                  dropped_keys; shape_out),
                reask = leads_find_reask, mcp_config_path = config, extra = _leads_extra(run, "find"), on_done)
        end
        finished === nothing && (drop(); return status, Dict{String,Any}("error" => why))
        Threads.@spawn _leads_run!(run, set, measures, finished, config)
        _leads_say(run)
        200, Dict{String,Any}("runId" => run.id, "turnId" => run.turn, "running" => _leads_run_dict(run))
    catch
        drop()
        rethrow()
    end
end

# What can be compared in the set: `"<segmentation>/<path>" => pop type`. A gate can be read as `flow` or `live`: the
# engine takes `live` for both.
function _leads_set_pops(uid::AbstractString, measures)
    segmentations = Set(m.segmentation for m in measures)
    sort!([p => (first(ts) == "flow" ? "live" : first(ts)) for (p, ts) in Cecelia.board_spec_populations(load_project(String(uid)))
           if first(split(p, '/'; limit = 2)) in segmentations && first(ts) != "branch"])
end

# The worker: from the first turn's end to the entry. Whatever happens, the ledger gets its `end` row and the
# project is free again.
function _leads_run!(run::LeadsRun, set::CciaSet, measures, finished::Channel, config::AbstractString)
    state, entry, err = "failed", nothing, ""
    try
        rec = _leads_wait_turn(run, finished)
        run.find_turn = rec["turnId"]
        rm(config; force = true)
        usage = _leads_add_usage!(Dict{String,Any}("input" => 0, "output" => 0), rec)
        reply = get(rec, "reply", nothing)
        claims = reply isa AbstractDict ? reply["claims"] : Any[]
        if !_leads_enter!(run, LEADS_JUDGING)
            state = "stopped"
        elseif isempty(claims) && rec["status"] != "done"
            err = _leads_turn_error(rec)          # it did not finish: not the same as finding nothing
        else
            entry = _with_kiwi_author(() -> _leads_finish!(run, set, measures, claims, reply, usage), rec)
            state = entry === nothing ? "stopped" : "done"
        end
    catch e
        err = sprint(showerror, e)
        @warn "Leads: the run failed" run = run.id exception = (e, catch_backtrace())
    finally
        rm(config; force = true)
        try
            _leads_log!(run.project, run.id, Dict{String,Any}("row" => "end", "state" => state, "entryId" => entry, "error" => err))
        catch e
            @warn "Leads: could not close the ledger" run = run.id exception = e
        end
        lock(() -> delete!(_LEADS_RUNS, run.project), _LEADS_LOCK)
        _leads_say(run; state, entryId = entry, error = err)
    end
    nothing
end

# Judge, look a second time, write. → the entry's id, or `nothing` when stopped.
function _leads_finish!(run::LeadsRun, set::CciaSet, measures, claims, reply, usage)
    uid = run.project
    rows() = _leads_rows(uid, run.id)
    earlier = [r for r in leads_runs(uid, run.set) if r.id != run.id]
    mine = _leads_of(rows(), "compare")
    judged = leads_judge(claims, mine, vcat(_leads_compared(earlier), mine))
    why = isempty(judged.leads) ? "" : _leads_second_look!(run, set, measures, judged.leads, usage)
    why === nothing && return nothing
    asked = _leads_ask_gaps!(run, set, measures, usage)
    asked === nothing && return nothing
    ready = lead_readiness(set)
    noun = _leads_replicate_noun(ready.replicate)
    cols = reduce(vcat, (m.measures for m in measures); init = String[])
    cols = vcat(cols, cols .* ".mean", "centroid_z")
    for it in vcat(judged.leads, judged.not_held)
        _leads_for_reader!(it, cols, noun)
        ref, reason = try leads_plot(uid, set, it["contrast"]) catch e
            @warn "Leads: no plot for a lead" run = run.id lead = it["id"] exception = e
            nothing, "The plot can't be made"
        end
        it["plot"], it["plotReason"] = ref, reason
    end
    gaps = vcat(leads_refused_gaps(rows()), asked.gaps)
    foreach(g -> _leads_log!(uid, run.id, merge(g, Dict{String,Any}("row" => "gap"))), gaps)
    # so that a run with no gaps can be told from one that never asked
    _leads_log!(uid, run.id, Dict{String,Any}("row" => "gapsAsked", "error" => asked.error))
    n = _leads_count(rows())
    note = string(get(reply, "note", ""))
    meta = Dict{String,Any}("runId" => run.id, "setUid" => run.set, "setName" => run.set_name, "at" => string(Dates.now()),
        "seconds" => round(Int, time() - run.started), "model" => run.model, "usage" => usage,
        "replicate" => Dict{String,Any}("attrs" => ready.replicate, "name" => _leads_replicate_name(ready.replicate), "n" => ready.n,
                                         "one" => noun[1], "many" => noun[2]),
        "group" => Dict{String,Any}("attrs" => ready.group, "name" => _leads_replicate_name(ready.group)),
        "count" => n + sum(r -> _leads_count(r.rows), earlier; init = 0), "countRun" => n, "runs" => length(earlier) + 1,
        "distinct" => judged.distinct,
        "secondLook" => Dict{String,Any}("done" => isempty(why) && !isempty(judged.leads), "error" => why),
        "couldNotTest" => unique(_leads_gap_line(g, cols, noun) for g in gaps if leads_gap_shown(g)),
        "gapsAsked" => Dict{String,Any}("done" => isempty(asked.error), "error" => asked.error), "lookedAt" => leads_looked_at(mine),
        "note" => _leads_states_amount(note, String[]) ? "" : note, "leads" => judged.leads, "notHeld" => judged.not_held)
    meta = _json_safe(meta)
    _leads_enter!(run, LEADS_WRITING) || return nothing
    st, body = api_blackboard_create(Vector{UInt8}(JSON3.write(Dict("projectUid" => uid, "title" => "Leads · " * run.set_name,
                                                                    "content" => leads_entry_md(meta)))))
    st == 200 || error("The entry could not be written: $(body)")
    id = String(JSON3.read(body).entryId)
    _set_bb_meta_field!(uid, id, "leads", meta)
    id
end

# A turn after the first: started once the Kiwi slot is free, waited for. → `(its record, "")`, or `(nothing, why)`.
function _leads_later_turn!(start::Function, run::LeadsRun)
    give_up = time() + LEADS_SLOT_WAIT_S[]
    while true
        finished, status, why = _leads_turn!(start, run)
        if finished !== nothing
            _leads_say(run)          # again: the turn is under way, and the Kiwi feed can show it
            return _leads_wait_turn(run, finished), ""
        end
        # 409: the user asked Kiwi something between the turns
        (status == 409 && !run.stopped && time() < give_up) || return nothing, why
        sleep(0.5)
    end
end

# Ask the first turn's session what it could not compare. `compare` is closed and the leads are judged, so the answer
# can't touch them. → `(; gaps, error)`; a question that fails leaves the leads as they are. `nothing` when stopped.
function _leads_ask_gaps!(run::LeadsRun, set::CciaSet, measures, usage)
    first_turn = run.find_turn
    _leads_enter!(run, LEADS_ASKING) || return nothing
    pops = first.(_leads_set_pops(run.project, measures))
    names = vcat(first.(lead_readiness(set).groups), reduce(vcat, (m.measures for m in measures); init = String[]),
                 pops, reduce(vcat, (String.(split(p, '/'; keepempty = false)) for p in pops); init = String[]))
    rec, why = _leads_later_turn!(run) do on_done
        kiwi_start_turn(run.project, leads_gaps_prompt(); model = run.model, follow_up = first_turn,
            system_prompt = leads_find_system_prompt(run.project), allowed_tools = String[], timeout_s = LEADS_GAPS_TIMEOUT_S,
            reply_schema = leads_gaps_schema(), validate = (reply; shape_out) -> leads_check_gaps(reply, names; shape_out),
            reask = leads_gaps_reask, extra = _leads_extra(run, "gaps"), on_done)
    end
    run.stopped && return nothing
    none = Dict{String,Any}[]
    rec === nothing && return (; gaps = none, error = why)
    _leads_add_usage!(usage, rec)
    reply = get(rec, "reply", nothing)
    named = reply isa AbstractDict ? reply["claims"] : Any[]
    isempty(named) && rec["status"] != "done" && return (; gaps = none, error = _leads_turn_error(rec))
    (; gaps = leads_merge_gaps(Dict{String,Any}[c["gap"] for c in named]), error = "")
end

# Turn 2 and its matches, onto the items. "" when done, the reason when it could not be (the leads are written all the
# same, marked), `nothing` when stopped.
function _leads_second_look!(run::LeadsRun, set::CciaSet, measures, items, usage)::Union{String,Nothing}
    _leads_enter!(run, LEADS_CHECKING) || return nothing
    channels = unique!(reduce(vcat, (something(channel_names(i; value_name = vn), String[]) for i in set._images for vn in img_value_names(i));
                              init = String[]))
    offered = Dict{String,Vector{String}}(it["id"] => leads_match_measures(it, measures, channels) for it in items)
    rec, why = _leads_later_turn!(run) do on_done
        kiwi_start_turn(run.project, leads_doubt_prompt(items, offered); model = run.model, system_prompt = LEADS_DOUBT_SYSTEM_PROMPT,
            allowed_tools = String[], timeout_s = LEADS_DOUBT_TIMEOUT_S, reply_schema = leads_doubt_schema(),
            validate = (reply; shape_out) -> leads_check_doubt(reply, offered; shape_out), reask = leads_doubt_reask,
            extra = _leads_extra(run, "doubt"), on_done)
    end
    run.stopped && return nothing
    rec === nothing && return why
    _leads_add_usage!(usage, rec)
    reply = get(rec, "reply", nothing)
    named = reply isa AbstractDict ? reply["claims"] : Any[]
    isempty(named) && rec["status"] != "done" && return _leads_turn_error(rec)
    by_id = Dict(it["id"] => it for it in items)
    for c in named
        run.stopped && return nothing
        _leads_match!(run, set, by_id[c["lead"]], c["measure"], c["shows"])
    end
    run.stopped ? nothing : ""
end

function _leads_match!(run::LeadsRun, set::CciaSet, item, measure, shows)
    lock(run.ledger) do
        r, reason = _leads_compute(run, Dict{String,Any}("contrast" => item["contrast"], "matchFor" => measure);
                                   failed = "Matching for $(measure) could not be computed") do
            lead_match(set, lead_contrast_from(item["contrast"]), measure)
        end
        look = r === nothing ? Dict{String,Any}("id" => nothing, "status" => "notRun", "numbers" => Dict{String,Any}(), "note" => reason) :
               _json_safe(merge(lead_check_dict(r), Dict{String,Any}("id" => "m$(run.matched + 1)")))
        if r !== nothing
            _leads_log!(run.project, run.id, merge(look, Dict{String,Any}("row" => "match", "of" => item["id"],
                "comparison" => item["comparison"], "measure" => measure, "shows" => shows)))
            run.matched += 1
        end
        _leads_add_look!(item, Dict{String,Any}("id" => look["id"], "measure" => measure, "shows" => shows, "status" => look["status"],
                                                "numbers" => look["numbers"], "note" => look["note"]))
    end
end

"""Stop a project's run: `(status, body)`. The ledger stays, no entry is written. 409 once the entry is being written."""
function leads_stop!(uid::AbstractString)
    run = _leads_running(uid)
    run === nothing && return 404, Dict{String,Any}("error" => "Claude is not looking for leads in this project")
    stopped = lock(_LEADS_LOCK) do
        run.stage == LEADS_WRITING && return false
        run.stopped = true
    end
    stopped || return 409, Dict{String,Any}("error" => "The entry is being written")
    isempty(run.turn) || cancel_job!(run.turn)
    200, Dict{String,Any}("ok" => true, "runId" => run.id)
end

# ── Routes ───────────────────────────────────────────────────────────────────────────────────────────

"""
    GET /api/leads/status?projectUid&setUid

`leads_status`: `{canStart, reason, message, replicate, group, warnings, running, count, runs, lastRun, lastEntry}`.
"""
function api_leads_status(req::HTTP.Request)
    q = HTTP.queryparams(HTTP.URI(req.target))
    uid = get(q, "projectUid", "")
    _kiwi_project_ok(uid) || return 404, JSON3.write((; error = "Project not found"))
    set = _cohort_set(uid, get(q, "setUid", ""))
    set isa Tuple && return set
    200, JSON3.write(leads_status(uid, set))
end

"""
    POST /api/leads/start

Body: `{ projectUid, setUid, model? }` → `{runId, turnId, running}`. `leads:run` reports each stage and the end.
"""
function api_leads_start(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :projectUid)
    _kiwi_project_ok(uid) || return 404, JSON3.write((; error = "Project not found"))
    m = _wstr(body, :model)
    st, out = leads_start(uid, _wstr(body, :setUid); model = isempty(m) ? observer_default_model() : m)
    st, JSON3.write(out)
end

"""POST /api/leads/stop `{ projectUid }` → `{ok, runId}`; 404 when nothing runs."""
function api_leads_stop(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    st, out = leads_stop!(_wstr(body, :projectUid))
    st, JSON3.write(out)
end

"""
    POST /api/leads/compare

Body: `{ runId, measure, pops, groups?, attr?, granularity?, popType? }`, from the MCP tool `compare`, which takes `runId` from
the config its session was started with. 409 unless that run is in its first turn. → the numbers and checks, or `{refused}`.
"""
function api_leads_compare(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    id = _wstr(body, :runId)
    run = lock(_LEADS_LOCK) do
        k = findfirst(r -> r.id == id, _LEADS_RUNS)
        k === nothing ? nothing : _LEADS_RUNS[k]
    end
    none = (409, JSON3.write((; error = "`compare` works only while Cecelia is looking for leads")))
    run === nothing && return none
    asked = Dict{String,Any}(string(k) => v for (k, v) in JSON3.read(JSON3.write(body), Dict{String,Any}) if k != "runId" && v !== nothing)
    out = leads_compare!(run, asked)
    out === nothing ? none : (200, JSON3.write(out))
end

"""
    POST /api/leads/decide

Body: `{ projectUid, entryId, leadId, decision: "claim" | "dropped" | "open", reason?, note? }`; `reason`
(`known` | `artefact` | `notInteresting`) goes with `dropped`, and a dropped lead needs one. → `{ok, lead}`.
"""
function api_leads_decide(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :projectUid)
    _kiwi_project_ok(uid) || return 404, JSON3.write((; error = "Project not found"))
    st, out = leads_decide!(uid, _wstr(body, :entryId), _wstr(body, :leadId), _wstr(body, :decision);
                            reason = _wstr(body, :reason), note = _wstr(body, :note))
    st, JSON3.write(out)
end

"""
    POST /api/leads/plot

Body: `{ projectUid, entryId, leadId }` → `{ok, board, created}` (`leads_open_plot`). 409 for a lead with no plot.
"""
function api_leads_plot(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :projectUid)
    _kiwi_project_ok(uid) || return 404, JSON3.write((; error = "Project not found"))
    st, out = leads_open_plot(uid, _wstr(body, :entryId), _wstr(body, :leadId))
    st, JSON3.write(out)
end
