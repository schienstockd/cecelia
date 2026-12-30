# What a leads run leaves for the analyst: one Blackboard entry, its text and its `leads` meta. Every number in
# either comes from the ledger rows; the model's words are the sentence, the reason, and what a check would show.
#
#   leads = {runId, setUid, setName, at, seconds, model, usage: {input, output},
#            replicate: {attrs, name, n, one, many}, group: {attrs, name},
#            count, countRun, runs,        comparisons and checks: all runs on the set / this run / how many runs
#            distinct,                     the comparisons the chance rule counted
#            secondLook: {done, error}, note,
#            couldNotTest: [text], gapsAsked: {done, error},      what the data lacked (leads/gaps.jl)
#            lookedAt: [{of, measures}],   what this run compared, whatever came of it (`leads_looked_at`)
#            leads: [item], notHeld: [item]}
#   item  = {id, comparison, key, sentence, why, verdict: lead|maybe|failed, contrast, measureLabel, sides, pairing, values,
#            effect, percent, n, nAgree, nReplicates, p, pAdjusted, test, replicatesLeftOut, imagesDropped,
#            fewerImages: [text],          a side whose population is on some images only
#            checks, secondLook: [{id, measure, label, shows, status, numbers, note}],
#            notHeldBecause: [text],       why a failed one failed; empty for a lead or maybe
#            openQuestions: [{source: check|secondLook, at, text}],
#            plot: <board plot + compareBy> | null, plotReason (leads/plot.jl),
#            decision: {value: open|claim|dropped, …}}
#            claim: {entryId, title}       added when an entry is read (`leads_with_claims`), never stored
#
# `contrast`, `values` and `checks` are `lead_comparison_dict`'s own (app/src/leads.jl), turned round where needed so
# that the second side is the higher one, as the sentence says it: `sides` = [lower, higher], `effect` ≥ 0.

const LEADS_DECISIONS = ("open", "claim", "dropped")
const LEADS_DROP_REASONS = ("known", "artefact", "notInteresting")
"""Comparisons nobody named that failed a check, listed under "Did not hold up" beside the named ones."""
const LEADS_NOT_HELD_MAX = 5

_leads_replicate_name(attrs) = join(attrs, " × ")

# What one replicate is called: the innermost level of the design ("Date × Mouse" → mouse, mice), where that is a word.
function _leads_replicate_noun(attrs)::Tuple{String,String}
    w = isempty(attrs) ? "" : lowercase(string(last(attrs)))
    occursin(r"^[a-z]{3,}$", w) || return ("replicate", "replicates")
    endswith(w, "mouse") ? (w, chopsuffix(w, "mouse") * "mice") : endswith(w, "s") ? (w, w) : (w, w * "s")
end

"""
    leads_measure_words(col) -> String

A measure as the entry names it: the words of the Methods report (`methods_measure_phrase`), and for what those don't
know a neighbourhood measure with its run, depth, a cell measure's mean over a track.
"""
function leads_measure_words(col::AbstractString)::String
    col == "centroid_z" && return "depth"
    endswith(col, ".mean") && return leads_measure_words(chopsuffix(col, ".mean")) * " (track mean)"
    m = match(r"^spatial\.[^.]+\.([^.]+)\.(.+)$", col)
    m === nothing || return string(replace(m[1], r"_+" => " "), " (", m[2], ")")
    Cecelia.methods_measure_phrase(col)
end

# The measures that tell two populations apart, in words, each once: a cluster run takes an HMM run's every state and
# transition, and a cell's speed beside its track's.
_leads_defining_words(cols)::Vector{String} =
    unique(leads_measure_words(replace(col, r"^(live\.cell\.hmm\.(?:state|transitions)\..+)\.[^.]+$" => s"\1")) for col in cols)

# An engine note for a reader: measures in words, replicates by the design's word.
function _leads_reader_text(text::AbstractString, cols, noun)::String
    t = String(text)
    for c in sort!(unique(String.(cols)); by = length, rev = true)
        occursin(c, t) || continue
        t = replace(t, Regex("(?<![\\w.-])\\Q" * c * "\\E(?![\\w-]|\\.\\w)") => leads_measure_words(c))
    end
    replace(t, r"\breplicates\b" => noun[2], r"\breplicate\b" => noun[1])
end

# ── Items ────────────────────────────────────────────────────────────────────────────────────────────

# A ledger row with its sides swapped where the first is the higher one, so that every number reads the way the sentence
# does. The key is the same both ways round.
function _leads_oriented(row::AbstractDict)::Dict{String,Any}
    r = deepcopy(Dict{String,Any}(row))
    r["effect"] >= 0 && return r
    of = isempty(r["contrast"]["groups"]) ? "pops" : "groups"
    r["contrast"][of] = reverse(r["contrast"][of])
    r["n"] = reverse(r["n"])
    haskey(r, "imagesLacking") && (r["imagesLacking"] = reverse(r["imagesLacking"]))
    r["effect"] = -r["effect"]
    for v in r["values"]; v["side"] = 3 - v["side"]; end
    for ch in r["checks"]
        nums = ch["numbers"]
        get(nums, "effect", nothing) isa Real && (nums["effect"] = -nums["effect"])
        get(nums, "effects", nothing) isa AbstractDict && (nums["effects"] = Dict{String,Any}(string(k) => -v for (k, v) in nums["effects"]))
    end
    r["percent"] isa Real && (r["percent"] = 100 * r["effect"] / _leads_means(r)[1])
    r
end

# "low mix is on 9 of 16 images", for each side the engine skipped images on: it is not a refusal, so it has to be said.
function _leads_fewer_images(row)::Vector{String}
    c = row["contrast"]
    names = isempty(c["groups"]) ? collect(_leads_sides(c)) : [string(_leads_pop_name(c), " in ", g) for g in c["groups"]]
    String[string(n, " is on ", x["of"] - length(x["uids"]), " of ", x["of"], " images")
           for (n, x) in zip(names, get(row, "imagesLacking", Any[])) if !isempty(x["uids"])]
end

# One ledger row as an item. `claim` is the model's part (`leads_check_find`), nothing for a comparison it did not name.
function _leads_item(id::AbstractString, row::AbstractDict, v::LeadVerdict, claim = nothing)::Dict{String,Any}
    row = _leads_oriented(row)
    for ch in row["checks"]
        cols = get(ch["numbers"], "unknown", nothing)
        ch["check"] == "definition" && cols !== nothing || continue
        ch["note"] = Cecelia._lead_definition_note(row["contrast"]["measure"], _leads_defining_words(String.(cols)); groups = !isempty(row["contrast"]["groups"]))
    end
    item = Dict{String,Any}(k => row[k] for k in ("key", "contrast", "pairing", "values", "effect", "percent", "n",
                                                  "nAgree", "nReplicates", "p", "test", "replicatesLeftOut", "imagesDropped", "checks"))
    merge!(item, Dict{String,Any}(
        "id" => String(id), "comparison" => row["id"], "sides" => collect(_leads_sides(row["contrast"])),
        "sentence" => claim === nothing ? leads_plain_sentence(row) : claim["text"],
        "why" => claim === nothing ? "" : claim["why"],
        "measureLabel" => leads_measure_words(row["contrast"]["measure"]),
        "notHeldBecause" => string(v.verdict) != "failed" ? Any[] :
            Any[(isempty(ch["note"]) ? "Not " * _leads_check_name(ch) : ch["note"] for ch in row["checks"] if ch["status"] == "failed")...,
                (row["holds"] === false ? () : ("Could be chance even on its own ($(_leads_p(v.p)))",))...],
        "fewerImages" => _leads_fewer_images(row), "verdict" => string(v.verdict), "pAdjusted" => v.p_adjusted, "secondLook" => Any[],
        "openQuestions" => Any[Dict{String,Any}("source" => "check", "at" => ch["at"], "text" => ch["note"])
                               for ch in row["checks"] if ch["status"] == "notRun"],
        "plot" => nothing, "plotReason" => "", "decision" => Dict{String,Any}("value" => "open")))
end

"""
    leads_judge(claims, run_rows, set_rows) -> (; leads, not_held, distinct)

Decide in code (Decisions 5, 6): the comparisons the first turn named against every one made on the set,
in any run. `leads` holds leads, then maybes; `not_held` the named ones that failed a check or are not clear on their own, then this run's others that
looked different (p under the cut-off) and failed one. A comparison asked twice is judged on its last row.
"""
function leads_judge(claims, run_rows, set_rows)
    verdicts = lead_verdicts(set_rows)
    last_of = Dict{String,Any}(r["key"] => r for r in run_rows)
    by_id = Dict{String,Any}(r["id"] => r for r in run_rows)
    named = [(c, last_of[by_id[c["comparison"]]["key"]]) for c in claims]
    kind((_, row)) = string(verdicts[row["key"]].verdict)
    kept = vcat(filter(x -> kind(x) == "lead", named), filter(x -> kind(x) == "maybe", named))
    failed = filter(x -> kind(x) == "failed", named)
    names = Set(row["key"] for (_, row) in named)
    others = sort!([r for r in values(last_of) if !(r["key"] in names) && r["holds"] === false &&
                    r["p"] isa Real && r["p"] <= Cecelia.CLAIM_ALPHA]; by = r -> (r["p"], r["key"]))
    items(xs, prefix) = Any[_leads_item("$(prefix)$(i)", row, verdicts[row["key"]], c) for (i, (c, row)) in enumerate(xs)]
    (; leads = items(kept, "L"),
       not_held = items(vcat(failed, Any[(nothing, r) for r in first(others, LEADS_NOT_HELD_MAX)]), "N"),
       distinct = isempty(verdicts) ? 0 : first(values(verdicts)).n_contrasts)
end

"""The measures the second turn may name for an item: those of its segmentations, not built from the compared
measure, and not among the four already matched for."""
function leads_match_measures(item::AbstractDict, measures, channels)::Vector{String}
    c = item["contrast"]
    on_tracks = c["granularity"] == "track"
    # shared by both sides, so either's cells can be matched
    per(vn) = (of(g) = reduce(vcat, (m.measures for m in measures if m.segmentation == vn && m.granularity == g); init = String[]);
               on_tracks ? vcat(of(:track), of(:cell) .* ".mean") : of(:cell))
    out = reduce(intersect, (per(first(split(p, '/'; limit = 2))) for p in String.(c["pops"])))
    size_col = on_tracks ? "area.mean" : "area"
    done = (size_col, "centroid_z", "centroid_z.mean", Cecelia.LEAD_DURATION_COL)
    filter(m -> !(m in done) && lead_built_from(m, c["measure"]; channels) !== true, out)
end

# One *matched* check of the second look onto its item. What is lost, or could not be looked at, is an open question
# with its numbers: it never changes the verdict (Decision 7).
function _leads_add_look!(item::AbstractDict, look::AbstractDict)
    push!(item["secondLook"], look)
    look["status"] == "passed" && return item
    text = isempty(look["shows"]) ? look["note"] : string(rstrip(look["note"], '.'), ". ", look["shows"])
    push!(item["openQuestions"], Dict{String,Any}("source" => "secondLook", "at" => look["measure"], "text" => text))
    item
end

# The texts of a finished item, for a reader (`_leads_reader_text`). Columns stay in `contrast` and `secondLook.measure`.
function _leads_for_reader!(item::AbstractDict, cols, noun)
    say(t) = _leads_reader_text(t, cols, noun)
    item["notHeldBecause"] = Any[say(t) for t in item["notHeldBecause"]]
    for (xs, k) in ((item["openQuestions"], "text"), (item["checks"], "note"), (item["secondLook"], "note")), x in xs
        x[k] = say(x[k])
    end
    for l in item["secondLook"]; l["label"] = leads_measure_words(l["measure"]); end
    item
end

# ── What was compared ────────────────────────────────────────────────────────────────────────────────

"""
    leads_looked_at(rows) -> Vector{Dict}

What `compare` rows looked at, for a reader: `{of, measures}` per pair of populations or groups, in the order first asked,
the measures in words, one that was compared per cell and per track once. Populations are named so that no two pairs read alike. PURE → tested.
"""
function leads_looked_at(rows)::Vector{Dict{String,Any}}
    pairs = [_leads_pop_paths(r["contrast"]["pops"]) for r in rows]
    paths = unique(reduce(vcat, pairs; init = String[]))
    name = Dict(zip(paths, _leads_pop_names(paths)))
    out, at = Dict{String,Any}[], Dict{Any,Int}()
    for (r, pops) in zip(rows, pairs)
        c = r["contrast"]; groups = String.(c["groups"])
        i = get!(at, (Set(pops), Set(groups))) do
            names = [name[p] for p in pops]
            push!(out, Dict{String,Any}("of" => isempty(groups) ? join(names, " vs ") : "$(only(names)), $(join(groups, " vs "))", "measures" => String[]))
            length(out)
        end
        w = leads_measure_words(c["measure"])
        w in out[i]["measures"] || push!(out[i]["measures"], w)
    end
    out
end

"""
    leads_settled(set_rows, entry_keys) -> Vector{Dict}

The comparisons a later run on the same data needn't make again, each once: those that failed a check or were not clear on
their own, and those already on an entry as a lead or maybe (`entry_keys`). One that held up and was never shown to the
analyst (not named, or its run was cut off) is left out, so that a later run can still bring it. PURE → tested.
"""
function leads_settled(set_rows, entry_keys)::Vector{Dict{String,Any}}
    verdicts = lead_verdicts(set_rows)
    latest = Dict{String,Any}(r["key"] => r for r in set_rows)
    Dict{String,Any}[latest[k] for k in unique(String[r["key"] for r in set_rows])
                     if verdicts[k].verdict == Cecelia.LEAD_REJECTED || k in entry_keys]
end

# ── The text ─────────────────────────────────────────────────────────────────────────────────────────

_leads_num(x, digits) = x isa Real ? (r = round(Float64(x); sigdigits = digits); isinteger(r) && abs(r) < 1e6 ? string(Int(r)) : string(r)) : "–"
_leads_p(p) = !(p isa Real) ? "p not computed" : p < 0.001 ? "p < 0.001" : p >= 0.995 ? "p = 1" : "p = " * string(round(Float64(p); sigdigits = 2))
_leads_plural(n, one, many = one * "s") = "$n $(n == 1 ? one : many)"

# Each side's mean over the replicates that count.
function _leads_means(item)
    out = item["replicatesLeftOut"]
    map(1:2) do k
        xs = [v["value"] for v in item["values"] if v["side"] == k && !(v["replicate"] in out)]
        sum(xs) / length(xs)
    end
end

# Two values to three digits of the larger, both with the same decimals: 2.69 and 2.60.
function _leads_pair(a::Real, b::Real)
    top = max(abs(a), abs(b))
    top == 0 && return "0", "0"
    d = clamp(2 - floor(Int, log10(top)), 0, 8)
    show_(x) = (r = round(Float64(x); digits = d); d == 0 ? string(Int(r)) :
                (s = string(BigInt(round(abs(r) * big(10)^d))); s = lpad(s, d + 1, '0'); (r < 0 ? "−" : "") * s[1:end-d] * "." * s[end-d+1:end]))
    show_(a), show_(b)
end

"""One line of a lead's numbers, all from its ledger row, the higher side first. `noun`: a replicate, in one and in many."""
function leads_numbers_line(item::AbstractDict, noun = ("replicate", "replicates"))::String
    low, high = _leads_pair(_leads_means(item)...)
    s1, s2 = item["sides"]
    c = item["contrast"]
    parts = String[string(item["measureLabel"], isempty(c["groups"]) ? "" : " of " * _leads_pop_name(c)),
                   string(s2, " ", high, ", ", s1, " ", low)]
    item["percent"] isa Real && push!(parts, string(_leads_num(item["percent"], 2), " % higher"))
    push!(parts, string(item["nAgree"], " of ", item["nReplicates"], item["pairing"] == "unpaired" ? " $(noun[2]) on their group's side" : " $(noun[2]) agree"))
    push!(parts, string(_leads_p(item["p"]), item["pAdjusted"] isa Real ? " ($(chopprefix(_leads_p(item["pAdjusted"]), "p = ")) over all comparisons)" : ""))
    join(parts, " · ")
end

const _LEADS_CHECK_NAME = Dict("definition" => "the measure does not define them", "agree" => "same direction", "oneOut" => "without any one replicate")
_leads_check_name(ch) = ch["check"] == "matched" ? (isempty(ch["at"]) ? "matched" : "matched for " * ch["at"]) :
                        ch["check"] == "otherLevels" ? (isempty(ch["at"]) ? "in other groups" : "at each " * ch["at"]) :
                        get(_LEADS_CHECK_NAME, ch["check"], ch["check"])
_leads_check_word(status) = get(Dict("passed" => "held", "failed" => "did not hold", "notRun" => "could not run"), status, status)

function _leads_item_md(io::IO, item::AbstractDict, noun)
    println(io, "**", item["sentence"], "**\n")
    println(io, "- ", leads_numbers_line(item, noun))
    isempty(item["why"]) || println(io, "- Why it could matter: ", item["why"])
    foreach(t -> println(io, "- ", t), item["notHeldBecause"])
    if item["verdict"] != "failed"
        passed(kind) = [ch for ch in item["checks"] if ch["status"] == "passed" && (ch["check"] == "matched") == kind]
        matched = vcat([ch["at"] for ch in passed(true)], [l["label"] for l in item["secondLook"] if l["status"] == "passed"])
        held = _leads_check_name.(passed(false))
        isempty(matched) || push!(held, "matched for " * join(matched, ", "))
        isempty(held) || println(io, "- Held: ", replace(join(held, " · "), "any one replicate" => "any one " * noun[1]))
        foreach(q -> println(io, "- Open: ", q["text"]), item["openQuestions"])
        println(io, "- Found and checked on the same ", item["nReplicates"], " ", noun[2])
    end
    isempty(item["replicatesLeftOut"]) || println(io, "- Left out, one side only: ", join(item["replicatesLeftOut"], ", "))
    isempty(item["fewerImages"]) || println(io, "- Fewer images: ", join(item["fewerImages"], ", "))
    println(io)
end

"""
    leads_entry_md(leads) -> String

The entry's text from its `leads` meta. Decisions are not in it: they change, the text doesn't. PURE → tested.
"""
function leads_entry_md(m::AbstractDict)::String
    io = IOBuffer()
    of(v) = [x for x in m["leads"] if x["verdict"] == v]
    found, maybes = of("lead"), of("maybe")
    noun = (m["replicate"]["one"], m["replicate"]["many"])
    println(io, "# Leads · ", m["setName"], "\n")
    println(io, isempty(found) && isempty(maybes) ? "No leads" :
                join(filter(!isempty, [isempty(found) ? "" : _leads_plural(length(found), "lead"),
                                       isempty(maybes) ? "" : _leads_plural(length(maybes), "maybe")]), " and "),
            " from ", _leads_plural(m["countRun"], "comparison or check", "comparisons and checks"),
            m["runs"] > 1 ? " ($(m["count"]) over $(m["runs"]) runs on this set)" : "",
            " · ", m["model"], " · ", max(1, round(Int, m["seconds"] / 60)), " min\n")
    m["secondLook"]["done"] || isempty(m["leads"]) ||
        println(io, "Not looked at a second time: ", m["secondLook"]["error"], "\n")
    for (title, items) in (("Leads", found), ("Could be chance", maybes), ("Did not hold up", m["notHeld"]))
        isempty(items) && continue
        println(io, "## ", title, "\n")
        foreach(it -> _leads_item_md(io, it, noun), items)
    end
    println(io, "## Couldn't test\n")
    foreach(t -> println(io, "- ", t), m["couldNotTest"])
    isempty(m["couldNotTest"]) && println(io, "No missing data reported")
    m["gapsAsked"]["done"] || println(io, "\nClaude's own list is missing: ", m["gapsAsked"]["error"])
    if !isempty(m["lookedAt"])
        println(io, "\n## Looked at\n")
        foreach(x -> println(io, "- ", x["of"], ": ", join(x["measures"], ", ")), m["lookedAt"])
    end
    println(io)
    isempty(m["note"]) || println(io, "Claude's note: ", m["note"])
    rstrip(String(take!(io))) * "\n"
end

# The Blackboard list's row for a leads entry: how many, and how many still wait for a decision.
function _leads_list_row(m::AbstractDict)::Dict{String,Any}
    items = get(m, "leads", Any[])
    n(v) = count(x -> x["verdict"] == v, items)
    Dict{String,Any}("setUid" => get(m, "setUid", ""), "runId" => get(m, "runId", ""), "at" => get(m, "at", ""),
                     "leads" => n("lead"), "maybes" => n("maybe"),
                     "undecided" => count(x -> x["decision"]["value"] == "open", items))
end

# ── Entries on disk ──────────────────────────────────────────────────────────────────────────────────

# Every leads entry of a set, newest first: `(; id, leads)`.
function _leads_entries(uid::AbstractString, set_uid::AbstractString)
    out = NamedTuple{(:id, :leads),Tuple{String,Dict{String,Any}}}[]
    for (id, _) in _read_bb_registry(uid)
        meta = _read_bb_meta(uid, String(id))
        m = meta === nothing ? nothing : get(meta, "leads", nothing)
        m isa AbstractDict && string(get(m, "setUid", "")) == set_uid && push!(out, (; id = String(id), leads = _to_str_dict(m)))
    end
    sort!(out; by = e -> string(get(e.leads, "runId", "")), rev = true)
end

"""The leads the analyst dropped on this set in any run, with why: what a later run is told, and must not bring again."""
leads_dropped(uid::AbstractString, set_uid::AbstractString) =
    Any[Dict{String,Any}("key" => x["key"], "sentence" => x["sentence"], "reason" => string(get(x["decision"], "reason", "")),
                         "note" => string(get(x["decision"], "note", "")))
        for e in reverse(_leads_entries(uid, set_uid)) for x in e.leads["leads"] if x["decision"]["value"] == "dropped"]

# A lead of an entry: `(; leads, item)`, or `(status, error)`.
function _leads_find(uid::AbstractString, id::AbstractString, lead_id::AbstractString)
    _valid_bb_entry_id(id) || return 400, "Invalid entryId"
    meta = _read_bb_meta(uid, id)
    meta === nothing && return 404, "Entry not found"
    m = get(meta, "leads", nothing)
    m isa AbstractDict || return 400, "Not a leads entry"
    k = findfirst(x -> x["id"] == lead_id, m["leads"])
    k === nothing ? (404, "No lead $(lead_id) on this entry") : (; leads = m, item = m["leads"][k])
end

const _LEADS_DECIDE_LOCK = ReentrantLock()

"""
    leads_decide!(uid, entry_id, lead_id, decision; reason, note) -> (status, body)

The analyst's decision on one lead: `claim`, `dropped` (with a reason) or `open` again. Kept on the entry's meta; the text stays.
"""
function leads_decide!(uid::AbstractString, id::AbstractString, lead_id::AbstractString, decision::AbstractString;
                       reason::AbstractString = "", note::AbstractString = "")
    bad(st, e) = (st, Dict{String,Any}("error" => e))
    decision in LEADS_DECISIONS || return bad(400, "decision must be one of $(join(LEADS_DECISIONS, ", "))")
    (decision == "dropped") == (reason in LEADS_DROP_REASONS) ||
        return bad(400, decision == "dropped" ? "Dropping a lead needs a reason: $(join(LEADS_DROP_REASONS, ", "))" : "Only a dropped lead has a reason")
    lock(_LEADS_DECIDE_LOCK) do
        found = _leads_find(uid, id, lead_id)
        found isa Tuple && return bad(found...)
        d = Dict{String,Any}("value" => String(decision), "at" => string(Dates.now()), "by" => author_stamp())
        decision == "dropped" && (d["reason"] = String(reason))
        note = strip(note)
        isempty(note) || (d["note"] = String(first(note, 500)))
        found.item["decision"] = d
        _set_bb_meta_field!(uid, id, "leads", found.leads)
        200, Dict{String,Any}("ok" => true, "lead" => found.item)
    end
end
