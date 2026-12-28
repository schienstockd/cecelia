# What a leads run could not test (docs/todo/FIND_LEADS_GAPS_PLAN.md): from the ledger's refusals, and from one question
# to the first turn's session once its leads are in. Never a finding: no number, no Claim, not in the count.
#
#   gap = {source: refused|claude, turn: 1|2, missing: measure|comparison|check|data, kind, measure, lag, text, times}
#
# Each is a ledger row (`gap`). The analyst sees what their data lacks (`leads_gap_shown`); what Cecelia can't do yet is
# for the maintainer (`pixi run leads-gaps`, scripts/leads_gaps.py).

const LEADS_GAPS_MAX = 5
const LEADS_GAPS_TIMEOUT_S = 300
const LEADS_GAP_MISSING = ("measure" => "the images hold no such measure", "comparison" => "`compare` has no such kind of comparison",
    "check" => "the comparison exists, but not the check it needs to be trusted", "data" => "too few images, replicates, cells or time points")
"""The kinds of comparison `compare` doesn't have. The names are ledger values: `scripts/leads_gaps.py` groups by them."""
const LEADS_GAP_KINDS = (
    "timeLag" => "a value now against a value of the same cell some time later",
    "event" => "before against after something happens to a cell: a contact, a pause",
    "trackPairs" => "two cells followed together: approach, alignment, following",
    "place" => "what happens at one place at different times: a path used again",
    "synchrony" => "whether cells change together over time",
    "spread" => "how much cells or tracks vary, not their mean",
    "twoMeasures" => "one measure against another, or against depth, time or density",
    "composition" => "the share of cells in each cluster or state",
    "reference" => "one population against a fixed value or against chance",
    "other" => "none of these")
const _LEADS_LAG = r"^\d+(?:\.\d+)?(?:\s?[-–]\s?\d+(?:\.\d+)?)?\s?(?:s|min|h|µm|um|frames?)$"

leads_gaps_schema()::String = JSON3.write(_leads_object(Dict{String,Any}(
    "gaps" => Dict{String,Any}("type" => "array", "maxItems" => LEADS_GAPS_MAX, "items" => _leads_object(Dict{String,Any}(
        "question" => _LEADS_TEXT, "missing" => Dict("type" => "string", "enum" => first.(LEADS_GAP_MISSING)),
        "kind" => Dict("type" => "string", "enum" => first.(LEADS_GAP_KINDS)),
        "measure" => Dict("type" => "string"), "lag" => Dict("type" => "string")), ["question", "missing", "kind"]))), ["gaps"]))

leads_gaps_prompt()::String = """
Your differences are in, and nothing you say now changes them. One last question, about the tool and not about the
cells: what did you want to compare in this set, and could not?

Answer only through the structured output, at most $(LEADS_GAPS_MAX). None is a normal answer: an empty list. Leave out what
`compare` refused: the app has those. If you have not looked through a set in this conversation, give an empty list.
- `question`: ONE plain question about these cells that ends in "?". It was not tested, so don't say or hint what the
  answer would be: "Do cells slow down after a contact?", never "Why do cells slow down after a contact?". No numbers,
  nothing about tools.
- `missing`: what it would need.
$(join(("  - $k: $v" for (k, v) in LEADS_GAP_MISSING), "\n"))
- `kind`: the kind of comparison it would be.
$(join(("  - $k: $v" for (k, v) in LEADS_GAP_KINDS), "\n"))
- `measure`: the measure it is about, as listed if it is listed. Leave it out if there is none.
- `lag`: the time or distance in the question, like "10 min" or "20 µm". Leave it out if there is none."""

leads_gaps_reask(errors) = """
Your reply can't be used as it is:
$(join(("- " * e for e in errors), "\n"))

Reply again under the same schema. Leave out what you can't correct. An empty list is fine."""

"""
    leads_check_gaps(reply, names; shape_out) -> (claims, errors)

The answer to `leads_gaps_prompt`. `names` are the set's populations, groups and measures, which may hold a digit. An
entry that is no question, states an amount or uses a value outside the lists is asked again, then dropped. A claim is the
Kiwi feed's shape plus the gap's own fields. PURE → tested.
"""
function leads_check_gaps(reply, names; shape_out::Vector{String} = String[])
    claims, errors = Dict{String,Any}[], String[]
    reply isa AbstractDict || return claims, ["the reply was not an object"]
    named = _kiwi_get(reply, "gaps", nothing)
    named isa AbstractVector || return claims, ["the reply has no list `gaps`"]
    bad(e) = (push!(errors, e); push!(shape_out, e))
    length(named) > LEADS_GAPS_MAX && bad("$(length(named)) questions: at most $(LEADS_GAPS_MAX)")
    for (i, g) in enumerate(first(named, LEADS_GAPS_MAX))
        text(k) = g isa AbstractDict ? String(strip(string(something(_kiwi_get(g, k, ""), "")))) : ""
        q, missing_, kind, lag = text("question"), text("missing"), text("kind"), text("lag")
        problem = _leads_text_problem(q, vcat(names, text("measure")))
        isempty(problem) && (problem = !endswith(q, "?") ? "is not a question" :
                             occursin(r"^\W*(why|how come)\b"i, q) ? "asks why, which takes the answer for granted" : "")
        isempty(problem) || (bad("question $i $problem"); continue)
        missing_ in first.(LEADS_GAP_MISSING) || (bad("question $i: `missing` can't be \"$missing_\""); continue)
        kind in first.(LEADS_GAP_KINDS) || (bad("question $i: `kind` can't be \"$kind\""); continue)
        # a measure the set has isn't data the analyst lacks
        missing_ == "measure" && Cecelia._lead_measure_base(text("measure")) in Cecelia._lead_measure_base.(names) &&
            (bad("question $i: the set has \"$(text("measure"))\", so `missing` is \"comparison\" or \"check\", or \"data\" if too few images have it"); missing_ = "comparison")
        isempty(lag) || occursin(_LEADS_LAG, lag) || (bad("question $i: `lag` is a time or a distance like \"10 min\", not \"$lag\""); lag = "")
        push!(claims, Dict{String,Any}("kind" => "question", "text" => q, "refs" => Any[],
            "gap" => _leads_gap("claude", missing_, kind, text("measure"), q; lag)))
    end
    claims, errors
end

_leads_gap(source, missing_, kind, measure, text; lag = "", turn = 1) = Dict{String,Any}("source" => source, "turn" => turn,
    "missing" => missing_, "kind" => kind, "measure" => measure, "lag" => lag, "text" => text, "times" => 1)

_leads_gap_sides(c) = (gs = Cecelia._lead_strings(get(c, "groups", nothing));
    pops = [something(Cecelia.tracked_owner(p), p) for p in Cecelia._lead_strings(get(c, "pops", nothing))]; (Set(gs), Set(pops)))

# A refusal's words with the populations as a plot names them. A malformed request keeps its own.
function _leads_refusal_text(reason, pops)::String
    names = try _leads_pop_names(pops) catch; pops end
    foldl((t, k) -> replace(t, pops[k] => names[k]), sortperm(length.(pops); rev = true); init = String(reason))
end

"""
    leads_refused_gaps(rows) -> Vector{Dict}

The run's refusals that say something about the data or about `compare`: a measure that isn't there, too few replicates, a
measure the set has at another level only, a kind there is none of. A missing measure or level doesn't count when the run compared the same cells on it under another name or
level (`area` on tracks is `area.mean`). PURE → tested.
"""
function leads_refused_gaps(rows)::Vector{Dict{String,Any}}
    answered = Set((Cecelia._lead_measure_base(r["contrast"]["measure"]), _leads_gap_sides(r["contrast"])) for r in _leads_of(rows, "compare"))
    out = Dict{String,Any}[]
    for r in _leads_of(rows, "refused")
        code = get(r, "code", "")
        missing_ = get(Dict("measure" => "measure", "replicates" => "data", "level" => "comparison", "unsupported" => "comparison"), code, "")
        isempty(missing_) && continue
        second = haskey(r["asked"], "matchFor")
        c = second ? r["asked"]["contrast"] : r["asked"]
        measure = string(second ? r["asked"]["matchFor"] : get(c, "measure", ""))
        code in ("measure", "level") && (Cecelia._lead_measure_base(measure), _leads_gap_sides(c)) in answered && continue
        push!(out, _leads_gap("refused", missing_, get(Dict("level" => "other", "unsupported" => "composition"), code, ""), measure,
                              _leads_refusal_text(r["reason"], Cecelia._lead_strings(get(c, "pops", nothing))); turn = second ? 2 : 1))
    end
    leads_merge_gaps(out)
end

"""Gaps with the same meaning as one, `times` how often it came: the same words, whatever the case and the measure's level."""
function leads_merge_gaps(gaps)::Vector{Dict{String,Any}}
    out, at = Dict{String,Any}[], Dict{Any,Int}()
    for g in gaps
        k = (g["source"], g["turn"], g["missing"], g["kind"], Cecelia._lead_measure_base(g["measure"]), g["lag"], lowercase(g["text"]))
        haskey(at, k) ? (out[at[k]]["times"] += g["times"]) : (push!(out, copy(g)); at[k] = length(out))
    end
    out
end

"""Is the gap one the analyst can use? What their data lacks is; what Cecelia can't do is the maintainer's, and a refused
second-turn check is already an open question on its lead."""
leads_gap_shown(g::AbstractDict)::Bool = g["turn"] == 1 && g["missing"] in ("measure", "data")

# One shown gap as a line of the entry.
_leads_gap_line(g, cols, noun)::String =
    g["source"] == "claude" ? string(g["text"], isempty(g["lag"]) ? "" : " ($(g["lag"]))") :
    string(isempty(g["measure"]) || occursin(g["measure"], g["text"]) ? "" : uppercasefirst(leads_measure_words(g["measure"])) * ": ",
           _leads_reader_text(replace(g["text"], "replicate(s)" => "replicates"), cols, noun))
