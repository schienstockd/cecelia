# From a lead to a claim (docs/todo/FIND_LEADS_PLAN.md, Decision 12): the plot that shows the lead's own values, the
# board a click opens it on, and what the claim stated there keeps of the lead.
#
# A lead's plot is a board of its own: the slot carries the lead (`state.lead`), which the claim box shows and sends back
# as the claim's `source`. It is opened again only while it still shows what the engine compared; changed, a new one is made.

# The table columns the panel's picker hides (`STRUCTURAL_COL`, frontend utils/measureGroups.ts).
const _LEADS_STRUCTURAL_COL = r"^(?:label$|bbox[-_]|centroid[-_]|inertia_tensor)"

# Whether a plot spec's panel can draw the measure: it is in the spec's list, matches a name the spec looks for in the data,
# or is a size, shape or marker column of the images, for a spec that takes those (`channelMeasures`).
function _leads_spec_offers(spec, measure::AbstractString, set::CciaSet, pops)::Bool
    ds = something(_kiwi_get(spec, "dataSource", nothing), Dict{String,Any}())
    fixed = something(_kiwi_get(ds, "measureOptions", nothing), Any[])
    patterns = something(_kiwi_get(ds, "obsMeasurePatterns", nothing), Any[])
    any(==(measure), fixed) && return true
    any(p -> occursin(string(_kiwi_get(p, "match", "\0")), measure), patterns) && return true
    _kiwi_get(ds, "channelMeasures", false) === true && !occursin(_LEADS_STRUCTURAL_COL, measure) || return false
    any(measure in Cecelia._var_measure_set(img, first(Cecelia._split_pop_ref(p, ""))) for img in images(set), p in pops)
end

"""
    leads_plot(project_uid, set, contrast_dict) -> (plot, reason)

The plot that shows a lead's own numbers, one point per replicate: one entry of a board's `plots` plus its `compareBy`
(`expand_board`), or `(nothing, reason)` when none can.
"""
function leads_plot(uid::AbstractString, set::CciaSet, contrast::AbstractDict)
    c = lead_contrast_from(contrast)
    limits = lead_plot_limits(set, c)
    limits.one_sided && return nothing, "Some replicates have no movie with both populations: the comparison leaves them out, a plot can't"
    limits.unplaced && return nothing, "Some movies have no replicate in the design: the comparison leaves them out, a plot can't"
    specs = plot_spec_index()
    c.pop_type == "labels" && return nothing, "No plot shows all cells of a segmentation yet"
    ids = c.granularity == :track ? ("track_measures",) : ("cell_properties", "spatial_cell_properties")
    k = findfirst(id -> haskey(specs, id) && _leads_spec_offers(specs[id], c.measure, set, c.pops), ids)
    k === nothing && return nothing, "No plot shows $(leads_measure_words(c.measure)) yet"
    # a canvas compares by up to two attributes
    length(c.attr) > 2 && return nothing, "A plot can't be split by more than two attributes"
    # everything the canvas would otherwise fill in itself: a chart with one point per replicate, the mean, and the
    # images pooled (left out, a canvas splits by the design's group)
    plot = Dict{String,Any}("plot" => ids[k], "chart" => "boxplot", "measure" => c.measure, "pops" => c.pops,
                            "statUnit" => "replicate", "imageAgg" => "mean",
                            "compareBy" => isempty(c.attr) ? "summarised" : join(c.attr, ","))
    limits.share && (plot["wholePops"] = true)
    limits.uneven && (plot["sharedImages"] = true)
    want = try _leads_board(load_project(String(uid)), plot) catch e
        e isa BoardSpecError || rethrow()
        @warn "Leads: a lead's plot can't be made" plot error = e.msg
        return nothing, "The plot can't be made"
    end
    # as the board spells them, which is how a claim on the plot does (`_claim_lead_source`)
    plot["pops"] = only(board_layout_summary(JSON3.read(JSON3.write(want)))["plots"])["pops"]
    # one name can be a gate and a cluster: the plot has to read the kind that was compared
    kinds = Set(pop_tree_type(string(first(split(k, "::")))) for k in want["contents"][1]["state"]["sel"])
    kinds == Set([pop_tree_type(c.pop_type)]) || return nothing, "A plot would show other populations of the same name"
    plot, ""
end

_leads_board(proj, plot) = expand_board(proj, "lead", Any[filter(kv -> first(kv) != "compareBy", plot)]; compare_by = plot["compareBy"], measure_checked = true)

# The charts whose points are replicates: either still shows the lead's values.
const _LEADS_UNIT_CHARTS = ("boxplot", "strip", "violin", "points", "bar")
# What of a slot decides the values it draws (`board_layout_summary`), its populations and chart apart.
const _LEADS_SLOT_KEYS = ("kind", "ref", "measure", "popType", "groupBy", "statUnit", "imageAgg", "perPop", "wholePops",
                          "sharedImages")

# Does slot `s` of board `b` hold this lead's plot, still showing what the engine compared? `want`: the same
# summary of the board a click would make. PURE → tested.
function leads_slot_holds(b::AbstractDict, s::AbstractDict, want::AbstractDict, entry_id, lead_id)::Bool
    lead, w = get(s, "lead", nothing), only(want["plots"])
    lead isa AbstractDict && (lead["entryId"], lead["leadId"]) == (entry_id, lead_id) || return false
    all(k -> get(s, k, "") == get(w, k, ""), _LEADS_SLOT_KEYS) && get(s, "chart", "") in _LEADS_UNIT_CHARTS &&
        Set(get(s, "pops", String[])) == Set(w["pops"]) &&
        get(b, "compareBy", "") == get(want, "compareBy", "") && !get(b, "poolGroups", false)
end

"""
    leads_open_plot(uid, entry_id, lead_id) -> (status, body)

The board with a lead's plot, `{ok, board, created}`: the one an earlier click made, or a new one.
"""
function leads_open_plot(uid::AbstractString, id::AbstractString, lead_id::AbstractString)
    bad(st, e) = (st, Dict{String,Any}("error" => e))
    found = _leads_find(uid, id, lead_id)
    found isa Tuple && return bad(found...)
    m, item = found
    plot = item["plot"]
    plot === nothing && return bad(409, "This lead has no plot: $(item["plotReason"])")
    haskey(plot, "compareBy") || return bad(409, "This entry was made by an earlier version: run Find leads again")
    proj = load_project(String(uid))
    layout = try _leads_board(proj, plot) catch e
        e isa BoardSpecError ? (return bad(422, e.msg)) : rethrow()
    end
    want = board_layout_summary(JSON3.read(JSON3.write(layout)))
    for b in board_summaries(proj), s in b["plots"]
        leads_slot_holds(b, s, want, id, lead_id) && return 200, Dict{String,Any}("ok" => true, "board" => b["name"], "created" => false)
    end
    n(v) = count(x -> x["verdict"] == v, m["leads"])
    lead = Dict{String,Any}("entryId" => String(id), "leadId" => String(lead_id), "verdict" => item["verdict"], "sentence" => item["sentence"],
                            "leads" => n("lead"), "maybes" => n("maybe"), "count" => m["count"],
                            _leads_scope(item)..., "attrs" => m["replicate"]["attrs"])
    name = join([item["verdict"] == "lead" ? "Lead" : "Maybe", item["measureLabel"], join(item["sides"], ", ")], " · ")
    _add_board_numbered(uid, name, plot; measure_checked = true, on_layout = l -> (l["contents"][1]["state"]["lead"] = lead))
end

# ── The claim ────────────────────────────────────────────────────────────────────────────────────────

"""
    leads_claim_source(uid, source) -> Dict

What a claim keeps of the lead it was made from. The browser names the entry and the lead; the rest is read from the entry
and kept, so the check still knows it when that entry is deleted. A `source` that is no lead, or a lead that is gone, comes back as it is.
"""
function leads_claim_source(uid::AbstractString, src::AbstractDict)::Dict{String,Any}
    src = _to_str_dict(src)
    get(src, "kind", "") == "lead" || return src
    found = _leads_find(uid, string(get(src, "entryId", "")), string(get(src, "leadId", "")))
    found isa Tuple && return src
    m, item = found
    out = Set(item["replicatesLeftOut"])
    Dict{String,Any}("kind" => "lead", "entryId" => src["entryId"], "leadId" => src["leadId"], "runId" => m["runId"],
        "setUid" => m["setUid"], "verdict" => item["verdict"], "sentence" => item["sentence"], "count" => m["count"], _leads_scope(item)...,
        "n" => item["nReplicates"], "unit" => m["replicate"]["many"], "attrs" => m["replicate"]["attrs"],
        "replicates" => sort!(unique(String[v["replicate"] for v in item["values"] if !(v["replicate"] in out)])))
end

# What a lead is about, as a claim's scope has it. A lead's plot can be switched to something else: a claim about that is
# not from the lead (the same rule for the box: ClaimStrip.vue).
_leads_scope(item) = ("measure" => item["contrast"]["measure"], "populations" => something(item["plot"], item["contrast"])["pops"],
                      "groupAttrs" => item["contrast"]["attr"])

# The `source` of a claim that is about the lead it names, else `nothing`. A lead that is gone has no scope to compare.
function _claim_lead_source(c::AbstractDict)
    src = get(c, "source", nothing)
    (src isa AbstractDict && get(src, "kind", "") == "lead") || return nothing
    haskey(src, "measure") || return src
    src["measure"] == c["measure"] && Set(src["populations"]) == Set(c["populations"]) &&
        Set(src["groupAttrs"]) == Set(_claim_group_attrs(c)) ? src : nothing
end

# That lead, for the claim's check (`ClaimScope`).
function _claim_lead_of(c::AbstractDict)::Union{ClaimLead,Nothing}
    src = _claim_lead_source(c)
    src === nothing && return nothing
    haskey(src, "replicates") || return ClaimLead(String[], String[], 0, "")
    ClaimLead(String.(src["attrs"]), String.(src["replicates"]), Int(src["n"]), String(src["unit"]))
end

"""An entry's `leads` with, on each lead a claim was made from, the newest such claim: `claim: {entryId, title}`."""
function leads_with_claims(uid::AbstractString, id::AbstractString, m::AbstractDict)
    found = Dict{String,Tuple{String,String,String}}()          # lead → (stated at, entry, claim)
    for (cid, _) in _read_bb_registry(uid)
        meta = _read_bb_meta(uid, String(cid))
        c = meta === nothing ? nothing : get(meta, "claim", nothing)
        src = c isa AbstractDict ? _claim_lead_source(c) : nothing
        (src !== nothing && get(src, "entryId", "") == id) || continue
        new = (string(get(meta, "createdAt", "")), String(cid), string(c["text"]))
        l = string(get(src, "leadId", ""))
        found[l] = max(get(found, l, new), new)
    end
    isempty(found) && return m
    out = deepcopy(Dict{String,Any}(m))
    for x in out["leads"]
        haskey(found, x["id"]) && (x["claim"] = Dict{String,Any}("entryId" => found[x["id"]][2], "title" => found[x["id"]][3]))
    end
    out
end
