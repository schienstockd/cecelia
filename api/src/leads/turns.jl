# The two model turns of a leads run: what each may read, what it is told, what it has to answer, and how
# the answer is checked. Pure text and checks, no run state (leads.jl) and no entry (entry.jl).

# ── Turn 1, find: its tools ──────────────────────────────────────────────────────────────────────────

# What the first turn may read: the design, the populations, the measures and their summaries, QC. An
# allow-list, so a read tool added to Kiwi later reaches it only once someone puts it here; every Kiwi read
# tool is in exactly one of these two lists (test-enforced). Its one other tool is `compare`.
const LEADS_FIND_TOOLS = (
    "get_project_info", "list_images", "get_image_info", "get_image_attributes", "get_experiment_design",
    "get_populations", "get_measure_summary", "get_behaviour_summary", "get_cluster_summary",
    "get_region_clusters", "get_contact_stats", "get_spatial_patterns", "get_proximity_profiles",
    "get_analysis_lineage", "get_methods_report", "get_qc_metrics", "get_cohort_qc")
# The claim review's own list of where the analyst's reasoning lives, and what finding a difference has no
# use for. The leads the analyst dropped and what earlier runs compared do reach it, in the prompt (`leads_find_prompt`).
const _LEADS_NO_USE = "not needed to find a difference"
const LEADS_FIND_WITHHELD = merge(CLAIM_REVIEW_WITHHELD, Dict(
    "check_claim" => "the check of a claim the analyst makes from a lead, later",
    (t => _LEADS_NO_USE for t in ("find_object", "get_task_log", "get_task_history", "get_module_params", "get_chains",
        "get_object_ids", "get_task_catalogue", "get_guide", "get_acquisition_knowledge", "get_plot_catalogue",
        "get_thumbnails", "gate_plot", "gate_cells_view", "gate_histogram", "gate_stats", "gate_examples", "get_rois"))...))
const LEADS_COMPARE_TOOL = "mcp__" * OBSERVER_MCP_NAME * "__compare"
leads_find_tools() = vcat(String["mcp__" * OBSERVER_MCP_NAME * "__" * t for t in LEADS_FIND_TOOLS], LEADS_COMPARE_TOOL)

"""Leads and maybes a run may name, together (Decision 10)."""
const LEADS_MAX = 5
"""Further measures the second turn may name for one lead (Decision 7)."""
const LEADS_MAX_MATCHES = 3

# ── Turn 1: its prompt ───────────────────────────────────────────────────────────────────────────────

leads_find_system_prompt(project_uid::AbstractString) = """
You look through one set of images in Cecelia, an app that measures, groups, tracks and compares cells, for
differences the analyst may not have noticed. You ask, Cecelia computes: your only way to compare anything is
the tool `compare`, which gives one value per replicate, the difference between them, and checks of it.

The project is `$(project_uid)` — pass exactly that as `project_uid` where a tool asks for it.

How to look:
- Look widely: several kinds of measure (shape, intensity, movement, position, neighbours), several pairs of
  populations, and the design's groups if it has any. Prefer what the analyst has not asked; the design says
  what they did ask.
- Ask one comparison at a time and read its reply. A refusal says what to change. A check that could not run is
  not a failure. Most comparisons will show nothing, and that is expected.
- Every comparison you make counts against every lead, so don't try variants of one question until something
  comes up.
- Read the summaries before you compare; they cost nothing. A good look takes twenty to forty comparisons.

What to answer, only through the structured output:
- At most $(LEADS_MAX) differences, those you would most want to show the analyst. One that failed a check, or whose p is
  0.05 or more, is not kept. None is a normal answer: then
  give an empty list and say in `note`, in one line without numbers, what you looked at.
- `comparison`: the id that `compare` gave it. Never an id you did not get.
- `higher`: the population or group in it that has the higher value.
- `sentence`: ONE plain sentence saying only what the comparison shows: which cells, which measure, which way
  round. Name both sides as they are called, the higher one first: "X cells have a higher ... than Y cells", never "lower".
  No numbers (the app writes them), no cause, no biology, no "significant".
- `why`: ONE plain sentence on why it could matter to this analyst. No numbers either.
Write for a scientist who did not see your work: populations by their short names, measures in words ("track
speed", not `live.track.speed`), and nothing about tools, ids or how you found it.
Whether a difference is a lead, could be chance, or does not hold up is decided by the app afterwards.
"""

# One line per segmentation and granularity, for either turn's prompt.
_leads_measure_lines(measures) =
    join((string("- ", m.segmentation, ", per ", m.granularity, ": ", join(m.measures, ", ")) for m in measures), "\n")

# Compared before, one line per pair and granularity, by the names `compare` takes.
function _leads_settled_lines(rows)::Vector{String}
    of, measures = Any[], Dict{Any,Vector{String}}()
    for r in rows
        c = r["contrast"]; pops, groups = String.(c["pops"]), String.(c["groups"])
        k = (Set(pops), Set(groups), c["granularity"])
        haskey(measures, k) || push!(of, k => string(join(pops, " vs "), isempty(groups) ? "" : ", " * join(groups, " vs "), ", per ", c["granularity"]))
        push!(get!(measures, k, String[]), c["measure"])
    end
    String[string(what, ": ", join(unique(measures[k]), ", ")) for (k, what) in of]
end

_leads_reason_words(r) = get(Dict("known" => "already known", "artefact" => "an artefact", "notInteresting" => "not interesting"), r, r)

"""
    leads_find_prompt(; set_name, set_uid, design, ready, pops, measures, warnings, dropped, settled) -> String

The first turn's question. `pops` is `"<segmentation>/<path>" => pop type`, `measures` `lead_measures`' rows,
`warnings` lines of open acquisition and QC findings, `dropped` the leads the analyst dropped before, with why,
`settled` the comparisons of earlier runs it needn't make again (`leads_settled`).
PURE → tested.
"""
function leads_find_prompt(; set_name, set_uid, design, ready, pops, measures, warnings = String[], dropped = Any[], settled = Any[])::String
    io = IOBuffer()
    println(io, "Set: ", set_name, " (`", set_uid, "`)\n")
    println(io, "The design:")
    isempty(design.question) || println(io, "- Question the analyst asks: ", design.question)
    expect = design_expect_phrase(design)
    println(io, "- They expect: ", isempty(expect) ? "not said" : expect)
    println(io, "- Replicate: ", join(ready.replicate, " × "), " (", ready.n, " in this set)")
    println(io, "- Group: ", isempty(ready.group) ? "none, so compare populations only" :
        string(join(ready.group, " × "), " (", join((string(g, ": ", n, " replicates") for (g, n) in ready.groups), ", "), ")"))
    println(io, "\nPopulations, with the `pop_type` to pass:")
    foreach(p -> println(io, "- ", first(p), " (", last(p), ")"), pops)
    println(io, "\nMeasures (pass the name as written; per track, a cell measure's mean over the track is `<measure>.mean`):")
    println(io, _leads_measure_lines(measures))
    if !isempty(warnings)
        println(io, "\nOpen warnings about these images. A difference one of them could make is worth less:")
        foreach(w -> println(io, "- ", w), warnings)
    end
    if !isempty(dropped)
        println(io, "\nThe analyst saw these before and dropped them. Don't bring them again:")
        for d in dropped
            println(io, "- ", d["sentence"], " — ", _leads_reason_words(d["reason"]), isempty(d["note"]) ? "" : ": " * d["note"])
        end
    end
    if !isempty(settled)
        println(io, "\nEarlier runs on this set already compared these, on the same data. Look elsewhere first:")
        foreach(l -> println(io, "- ", l), _leads_settled_lines(settled))
    end
    print(io, "\nWhat in this set could the analyst have missed?")
    String(take!(io))
end

# ── Turn 1: its answer ───────────────────────────────────────────────────────────────────────────────

const _LEADS_TEXT = Dict("type" => "string", "minLength" => 1)
_leads_object(props, required) = Dict{String,Any}("type" => "object", "additionalProperties" => false,
                                                  "required" => required, "properties" => props)
const _LEADS_NOTE = Dict("type" => "string", "maxLength" => KIWI_NOTE_MAX_CHARS)

leads_find_schema()::String = JSON3.write(_leads_object(Dict{String,Any}(
    "leads" => Dict{String,Any}("type" => "array", "maxItems" => LEADS_MAX, "items" => _leads_object(Dict{String,Any}(
        "comparison" => _LEADS_TEXT, "higher" => _LEADS_TEXT, "sentence" => _LEADS_TEXT, "why" => _LEADS_TEXT),
        ["comparison", "higher", "sentence", "why"])),
    "note" => _LEADS_NOTE), ["leads"]))

# A population's whole path without `_tracked`, which names the same cells; kept where that alone tells two apart.
function _leads_pop_paths(pops)::Vector{String}
    String.(Cecelia.track_label_path(pops).(String.(pops)))
end
# The names a plot shows them under (`pop_display_labels`).
function _leads_pop_names(pops)::Vector{String}
    paths = _leads_pop_paths(pops)
    owner(p) = something(Cecelia.tracked_owner(p), p)
    labels = Cecelia.pop_display_labels(unique(owner.(paths)))
    String[labels[owner(p)] * (owner(p) == p ? "" : " (tracked)") for p in paths]
end
# The two sides of a comparison: its groups, or its populations by name.
function _leads_sides(contrast::AbstractDict)::Tuple{String,String}
    a, b = isempty(contrast["groups"]) ? _leads_pop_names(contrast["pops"]) : String.(contrast["groups"])
    a, b
end
# The one population a group comparison looks at.
_leads_pop_name(contrast) = only(_leads_pop_names(contrast["pops"]))

_leads_higher_side(row)::Int = row["effect"] >= 0 ? 2 : 1

"""The sentence the app writes itself, from the ledger row alone: which measure is higher where."""
function leads_plain_sentence(row::AbstractDict)::String
    sides = _leads_sides(row["contrast"]); k = _leads_higher_side(row)
    where_ = isempty(row["contrast"]["groups"]) ? "" : " for " * _leads_pop_name(row["contrast"])
    words = leads_measure_words(row["contrast"]["measure"])
    occursin(r"[A-Z]", words) || (words = uppercasefirst(words))
    string(words, " is higher in ", sides[k], " than in ", sides[3 - k], where_, ".")
end

# Does the text state an amount? Names are taken out first ("Population 1", "P14"); a number inside a word
# (CD8) is a name too.
const _LEADS_AMOUNT = r"(?<![\w.])\d+(?:[.,]\d+)*(?:x|×|%)?(?!\w)|\b(?:twice|double|half|percent|\w+fold)\b"i
function _leads_states_amount(text::AbstractString, names)::Bool
    t = String(text)
    for n in sort!(String[string(n) for n in names if !isempty(string(n))]; by = length, rev = true)
        t = replace(t, Regex("(?<!\\w)\\Q" * n * "\\E(?!\\w)") => " ")
    end
    occursin(_LEADS_AMOUNT, t)
end

# The names a lead's text may use: its populations (whole and in parts), groups and measure.
function _leads_names(contrast::AbstractDict)::Vector{String}
    pops = String.(contrast["pops"])
    unique!(vcat(String.(contrast["groups"]), String(contrast["measure"]), pops,
                 (String.(split(p, '/'; keepempty = false)) for p in pops)...))
end

# What is wrong with a sentence or a reason, in the words of the re-ask; "" when nothing is.
function _leads_text_problem(text::AbstractString, names)::String
    t = strip(text)
    isempty(t) && return "is empty"
    # not Kiwi's one-fact rule: a sentence that names three measures is still one
    length(t) > KIWI_CLAIM_MAX_CHARS && return "is longer than $KIWI_CLAIM_MAX_CHARS characters"
    occursin(r"[.!?]\s+[A-Z]", replace(t, r"\b(e\.g|i\.e|vs|approx)\." => s"\1")) && return "is more than one sentence"
    _leads_states_amount(t, names) && return "states an amount: leave the numbers to the app"
    ""
end

# Does the sentence say it the way round the comparison has it? Words can't be parsed for sure, so one form is asked for:
# the higher side first, and "higher", never "lower".
const _LEADS_DOWN = r"\b(lower|less|fewer|smaller|slower|shorter|shallower|weaker|reduced|decreased|narrower|rarer)\b"i
function _leads_order_problem(text::AbstractString, higher, lower)::String
    plain(x) = replace(String(x), r"[-_/()]" => " ")
    t = plain(text)
    at = Dict{String,Int}()
    # the longer name first, and blanked: "OTI" is not found inside "non-OTI"
    for n in sort([String(higher), String(lower)]; by = length, rev = true)
        r = Regex("(?<!\\w)\\Q" * strip(plain(n)) * "\\E(?!\\w)", length(n) > 2 ? "i" : "")
        m = match(r, t)
        at[n] = m === nothing ? 0 : m.offset
        t = replace(t, r => s -> " "^ncodeunits(s))
    end
    (at[higher] == 0 || at[lower] == 0) && return "doesn't name both $(higher) and $(lower)"
    at[higher] < at[lower] && !occursin(_LEADS_DOWN, t) && return ""
    "must name $(higher) first and say it has the higher value"
end

"""
    leads_check_find(reply, rows, dropped_keys; shape_out) -> (claims, errors)

The first turn's answer against this run's ledger. `rows` is comparison id → row. An unknown id is an error
and never becomes a lead. What is only wrong in the wording (an amount in a sentence, the wrong side named as
higher, or first in the sentence) is asked again too, and if it stays, the app's own sentence stands in. A claim is the Kiwi feed's
shape plus `comparison` and `why`. PURE → tested.
"""
function leads_check_find(reply, rows::AbstractDict, dropped_keys = Set{String}(); shape_out::Vector{String} = String[])
    claims, errors = Dict{String,Any}[], String[]
    reply isa AbstractDict || return claims, ["the reply was not an object"]
    shape(e) = (push!(errors, e); push!(shape_out, e))
    named = _kiwi_get(reply, "leads", nothing)
    named isa AbstractVector || return claims, ["the reply has no list `leads`"]
    length(named) > LEADS_MAX && shape("$(length(named)) differences named: at most $(LEADS_MAX)")
    seen = Set{String}()
    for (i, l) in enumerate(first(named, LEADS_MAX))
        text(k) = l isa AbstractDict ? String(strip(string(something(_kiwi_get(l, k, ""), "")))) : ""
        id = text("comparison")
        row = get(rows, id, nothing)
        if row === nothing
            push!(errors, "difference $i cites comparison \"$id\", which you did not make" *
                          (isempty(rows) ? "" : ": use an id `compare` gave you"))
            continue
        end
        if row["key"] in seen
            shape("difference $i is one you already named: the same comparison")
            continue
        end
        push!(seen, row["key"])
        if row["key"] in dropped_keys
            shape("difference $i was dropped by the analyst before: leave it out")
            continue
        end
        names, sides = _leads_names(row["contrast"]), _leads_sides(row["contrast"])
        k = _leads_higher_side(row)
        paths = isempty(row["contrast"]["groups"]) ? _leads_pop_paths(row["contrast"]["pops"]) : collect(sides)
        whole = paths[k]
        # `_tracked` or not is the same population, unless the comparison is between the two
        higher = text("higher"); short = something(Cecelia.tracked_owner(higher), higher)
        right_way = higher in (sides[k], whole) || (short == whole && !(higher in paths))
        right_way || shape("difference $i says $(higher) has the higher value; comparison $id has it in $(whole). Check the sentence too")
        problem = _leads_text_problem(text("sentence"), names)
        isempty(problem) && (problem = _leads_order_problem(text("sentence"), sides[k], sides[3-k]))
        isempty(problem) || shape("difference $i: its sentence $problem")
        kept = right_way && isempty(problem)
        sentence = kept ? text("sentence") : leads_plain_sentence(row)
        problem = _leads_text_problem(text("why"), names)
        isempty(problem) || shape("difference $i: its reason $problem")
        push!(claims, Dict{String,Any}("kind" => "observation", "text" => sentence, "refs" => Any[], "comparison" => id,
                                       "why" => kept && isempty(problem) ? text("why") : ""))      # a reason goes with its own sentence
    end
    claims, errors
end

leads_find_reask(errors) = """
Your reply can't be used as it is:
$(join(("- " * e for e in errors), "\n"))

Reply again under the same schema, with the ids `compare` gave you and no numbers in the sentences. Leave out
what you can't correct. An empty list is fine."""

# ── Turn 2: what could fake it ───────────────────────────────────────────────────────────────────────

const LEADS_DOUBT_SYSTEM_PROMPT = """
You are the second reader of differences someone else found between groups of cells in microscopy images. You see
the statements and their numbers, not how they were found. Your one job is to think of what could make such a
difference appear without the cells behaving differently: a measure on which the compared cells also differ.

For each difference you may name up to $(LEADS_MAX_MATCHES) measures from the list you are given. The app then compares only
cells that are alike in that measure and says how much of the difference is left. Name a measure only when you can
say what a loss would show. Naming none is fine. Size, depth, time and track duration are already done.

Reply only through the structured output: `lead` (its id), `measure` (exactly as listed for it) and `shows`, ONE plain
sentence without numbers, saying what it would mean if the difference went away. You have no tools.
"""

leads_doubt_schema()::String = JSON3.write(_leads_object(Dict{String,Any}(
    "checks" => Dict{String,Any}("type" => "array", "items" => _leads_object(Dict{String,Any}(
        "lead" => _LEADS_TEXT, "measure" => _LEADS_TEXT, "shows" => _LEADS_TEXT), ["lead", "measure", "shows"])),
    "note" => _LEADS_NOTE), ["checks"]))

"""
    leads_doubt_prompt(items, offered) -> String

The second turn's question: each lead's sentence and numbers, and the measures it may name for it (`offered`:
lead id → names). The first turn's reasons are left out. PURE → tested.
"""
function leads_doubt_prompt(items, offered::AbstractDict)::String
    io = IOBuffer()
    println(io, "The differences:")
    for it in items
        println(io, "\n", it["id"], ": ", it["sentence"])
        println(io, "  ", leads_numbers_line(it))
        for ch in it["checks"]
            println(io, "  ", _leads_check_name(ch), ": ", _leads_check_word(ch["status"]), isempty(ch["note"]) ? "" : " (" * ch["note"] * ")")
        end
    end
    # leads on the same cells share a list
    println(io, "\nThe measures you may name:")
    for ms in unique(values(offered))
        ids = sort!([k for (k, v) in offered if v == ms])
        println(io, "- for ", join(ids, ", "), ": ", isempty(ms) ? "none" : join(ms, ", "))
    end
    print(io, "\nWhat could fake each of them?")
    String(take!(io))
end

"""
    leads_check_doubt(reply, offered; shape_out) -> (claims, errors)

The second turn's answer: a lead it was given, a measure offered for it, at most `LEADS_MAX_MATCHES` each. A claim
is the Kiwi feed's shape plus `lead` and `measure`. PURE → tested.
"""
function leads_check_doubt(reply, offered::AbstractDict; shape_out::Vector{String} = String[])
    claims, errors = Dict{String,Any}[], String[]
    reply isa AbstractDict || return claims, ["the reply was not an object"]
    named = _kiwi_get(reply, "checks", nothing)
    named isa AbstractVector || return claims, ["the reply has no list `checks`"]
    n = Dict{String,Int}(); seen = Set{Tuple{String,String}}()
    for (i, c) in enumerate(named)
        text(k) = c isa AbstractDict ? String(strip(string(something(_kiwi_get(c, k, ""), "")))) : ""
        lead, measure = text("lead"), text("measure")
        haskey(offered, lead) || (push!(errors, "check $i names lead \"$lead\", which is not one of $(join(sort!(collect(keys(offered))), ", "))"); continue)
        measure in offered[lead] || (push!(errors, "check $i names measure \"$measure\", which is not listed for $lead"); continue)
        (lead, measure) in seen && continue
        if get(n, lead, 0) >= LEADS_MAX_MATCHES
            e = "more than $(LEADS_MAX_MATCHES) measures for $lead"
            push!(errors, e); push!(shape_out, e)
            continue
        end
        push!(seen, (lead, measure)); n[lead] = get(n, lead, 0) + 1
        shows = text("shows"); problem = _leads_text_problem(shows, [measure])
        isempty(problem) || (e = "check $i: what it shows $problem"; push!(errors, e); push!(shape_out, e); shows = "")
        push!(claims, Dict{String,Any}("kind" => "question", "text" => string(lead, ", matched for ", measure, isempty(shows) ? "" : ": " * shows),
                                       "refs" => Any[], "lead" => lead, "measure" => measure, "shows" => shows))
    end
    claims, errors
end

leads_doubt_reask(errors) = """
Your reply can't be used as it is:
$(join(("- " * e for e in errors), "\n"))

Reply again under the same schema, with the leads and measures exactly as listed. Leave out what you can't correct."""
