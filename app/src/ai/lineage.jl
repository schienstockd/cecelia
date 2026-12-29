# Analysis lineage — the synthesized pipeline story for the read-only observer (Slice A of
# docs/todo/OBSERVER_DATA_ACCESS_PLAN.md). The observer could see QC/run-logs/meta but not HOW an
# image's data was produced (denoise → segment → gate → track → cluster → plotted), so every session
# the user re-explained the workflow. This assembles that story from data we already have — the run
# log, the value_name/suffix naming links, gating sidecars, chain templates, and board tabs — as a
# compact, summary-level payload (names + counts + order; never raw cell/track rows).
#
# READ-ONLY: reads existing sidecars, writes nothing. Served via GET /api/analysis/lineage and the MCP
# `get_analysis_lineage` tool. Richer per-stage numbers (populations, measures, HMM/clusters) are the
# later slices B–E.

# fun_name ("category.task") → a coarse pipeline stage. Gating itself is interactive and surfaces via
# `gatedPops`; the one gating TASK is the manual gate chain step (`gate.*`), whose runs land in "gate".
function _stage_of(fun::AbstractString)::String
    cat = String(first(split(fun, "."; limit = 2)))
    cat == "importImages"  && return "import"
    cat == "cleanupImages" && return "cleanup"
    cat == "editImages"    && return "edit"
    cat == "segment"       && return "segment"
    cat == "tracking"      && return "track"
    cat == "gate"          && return "gate"
    cat == "behaviour"     && return "behaviour"
    (cat == "clustPops" || cat == "clustTracks") && return "cluster"
    "other"
end

# Canonical pipeline order for rolling stages up; unknown stages sort after, alphabetically.
const _LINEAGE_STAGE_ORDER = ["import", "cleanup", "edit", "segment", "track", "gate", "cluster", "behaviour", "other"]
_stage_order(stages) = vcat([s for s in _LINEAGE_STAGE_ORDER if s in stages],
                            sort([s for s in stages if !(s in _LINEAGE_STAGE_ORDER)]))

# Ordered run-log steps for an image → the task order + outcome + which value_name each wrote. Legacy
# entries lack `status` (`run_entry_status` reads them as "done"). A `skipped` entry was asked for and
# never dispatched — it wrote nothing, so it is not a step of this image's story; listing it with its
# `valueName` would read as "this image was segmented/tracked" to the observer.
# A step whose task is not built in carries `code`: the run log's `source` (`task_source_stamp` — for
# a hand-dropped module the code's hash and the project folder holding a copy), so the observer can say
# which steps ran code outside Cecelia.
_run_log_steps(img::CciaImage) =
    [(; stage     = _stage_of(string(get(e, "fun", ""))),
        fun       = string(get(e, "fun", "")),
        valueName = string(get(e, "valueName", "")),
        status    = run_entry_status(e),
        at        = string(get(e, "at", "")),
        (haskey(e, "source") ? (; code = e["source"]) : (;))...)
     for e in read_run_log(img) if run_entry_ran(e)]

# Clustering runs banked on an image → per run, its suffix, granularity (cell | track) and the value_names
# (label sets) it clustered together, read from the per-cell and per-track `.clustfeatures.json` sidecars
# (the same source the cluster pages use). A suffix is not a run: a cell and a track run share the
# default name, and segmentations clustered SEPARATELY under one suffix are a run each
# (`cluster_run_tables`), so a suffix appears once per run.
function _image_cluster_runs(img::CciaImage, segs::AbstractVector)
    acc = Dict{Tuple{String,Symbol},Vector{Set{String}}}()
    for v in segs, (gran, p) in ((:cell, img_label_props_path(img, v)), (:track, img_track_props_path(img, v)))
        isfile(p) || continue
        # `clusters` family only — region-clustering runs are reported by the spatial summary
        # (`ai/spatial.jl` regionRuns), so they must not double-report here as cluster runs.
        for suf in _clustfeatures_suffixes(p; family="clusters")
            runs = get!(acc, (suf, gran), Set{String}[])
            any(r -> v in r, runs) && continue
            mates = (w for (_, w) in cluster_run_tables([img], suf, img, v; granularity = gran) if w in segs)
            push!(runs, Set{String}(mates) ∪ Set([v]))
        end
    end
    [(; suffix = k[1], granularity = string(k[2]), valueNames = sort(collect(vs)))
     for (k, rs) in sort(collect(acc); by = first) for vs in sort(rs; by = r -> minimum(r))]
end

# Gate-defined populations per segmentation (the "gated into CD3/CD8" story). Names + counts only —
# full gate geometry is Slice B (`get_populations`). Flow + track pop trees only; cluster pops
# (clust/trackclust) are the clustering story, covered by `clusterRuns`.
# Cap the pop-name list per (value_name, pop_type) — the plan mandates hard caps on every list. `n`
# carries the TRUE count, so a truncated `pops` is never silent.
const _LINEAGE_POP_CAP = 100
function _image_gated_pops(img::CciaImage, segs::AbstractVector)
    out = Vector{Any}()
    for v in segs, pt in GATING_POP_TYPES
        isfile(gating_path(img._dir, v; pop_type = pt)) || continue
        ps = pop_paths(load_pop_tree(img; value_name = v, pop_type = pt))
        isempty(ps) && continue
        push!(out, (; valueName = v, popType = pt, n = length(ps), pops = ps[1:min(end, _LINEAGE_POP_CAP)]))
    end
    out
end

function _image_lineage(img::CciaImage; checks::Bool = false)
    segs    = sort(img_value_names(img))                                      # segmentations (label_props keys), stable order
    tracked = String[v for v in segs if isfile(img_track_props_path(img, v))]  # those with a __tracks table
    st      = try stale_outputs_for(img) catch e                              # advisory: never fail the lineage
        @warn "lineage: staleness lookup failed" uid = img.uid exception = e
        (; stale = Any[], unknown = Any[], out_of_step_runs = Set{Tuple{String,String}}())
    end
    # who checked what is the app's own business: only on request (the observer gets this reply as it is)
    extra = !checks ? (;) : try (; checks = checkable_runs(img; staleness = st)) catch e
        @warn "lineage: checked runs lookup failed" uid = img.uid exception = e
        (;)
    end
    (; _observer_image_header(img)...,
       steps         = _run_log_steps(img),
       segmentations = segs,
       tracked       = tracked,
       clusterRuns   = _image_cluster_runs(img, segs),
       gatedPops     = _image_gated_pops(img, segs),
       stale         = st.stale,
       staleUnknown  = st.unknown,
       extra...)
end

# Whiteboard chain templates wired for the project → name + the distinct task funs each wires (so the
# observer can tell "these steps were pipelined" from ad-hoc runs). Non-.json entries (the runs/ and
# .cache/ subdirs) are skipped.
function _chain_summaries(proj::CciaProject)
    dir = _chains_dir(proj); isdir(dir) || return Any[]
    out = Any[]
    for f in sort(readdir(dir))
        endswith(f, ".json") || continue
        t = try load_chain_template(proj, String(chopsuffix(f, ".json"))) catch; continue end
        push!(out, (; name = t.name, tasks = unique(String[n.fn for n in t.nodes])))
    end
    out
end

# Analysis-board tab NAMES — derived from `board_summaries` (below) so there is ONE parser of
# analysisBoards.json. This had its own, and the two disagreed: it read `b.tabs` expecting the array,
# but the persisted shape is a TabGroup — `{tabs: [...], activeId, nextId}` — so `tabs isa
# AbstractVector` was false and lineage reported NO boards on every project that had them. The
# "best-effort, just yields fewer names" defence is what let it stay silent.
_board_tabs(proj::CciaProject) = String[string(b["name"]) for b in board_summaries(proj)]


# ── Analysis-board READ-BACK ────────────────────────────────────────────────────────────────────────
# What each board actually SHOWS, so the observer can see the boards a project already has instead of
# proposing a duplicate. Deliberately a SUMMARY, not the stored layout: `analysisBoards.json` holds
# `slotAreas`, `gridArea` strings, `vis` bags and `tkey`-encoded selections, which say nothing readable
# about the figure. Read side and write side share one vocabulary on purpose — this returns roughly what
# the add-a-board tool will accept (docs/todo/MCP_BOARD_AUTHORING_PLAN.md, Decision 2).
#
# The file is written by the frontend and read here, so EVERY field is optional by construction: a board
# from an older schema, or one mid-migration, must degrade to fewer fields rather than throw.

_nonempty(x) = x !== nothing && !(x isa AbstractString && isempty(x))

# One filled slot → what it plots. `kind` "summary" carries a plot-spec id in `ref` and its choices in
# `state` (measure / chartType / popType / the eye-selected series); "interactive" carries a view key.
#
# `statUnit` is the SUMMARY LEVEL and is never cosmetic: "individual" makes every cell/track a point,
# "image" collapses each image to one `imageAgg` value first. Two boards that agree on every other
# field are then still different figures — dropping it made a real project's "Track measures" and
# "Per image measures" serialise identically, and the observer duly reported a duplicate that wasn't
# one. A summary that cannot distinguish two boards is worse than a thin summary: it produces a
# confident false claim about the user's own work.
function _board_slot(i::Int, c)
    c isa AbstractDict || return nothing
    st = get(c, :state, Dict{Symbol,Any}())
    st isa AbstractDict || (st = Dict{Symbol,Any}())
    vis = get(st, :vis, nothing)
    vis isa AbstractDict || (vis = Dict{Symbol,Any}())
    sel = get(st, :sel, nothing)
    pops = sel isa AbstractVector ?
        [let t = _parse_tkey(string(k)); "$(t.valueName)$(t.pop)" end for k in sel] : String[]
    out = Dict{String,Any}("slot" => i, "kind" => string(get(c, :kind, "")), "ref" => string(get(c, :ref, "")))
    # `statUnit`/`imageAgg` are copied straight through, with no default filled in and no guess about
    # which slots have a summary level. Resolving absent → "individual" here would copy the panel's
    # `statUnit ?? 'individual'` into a second language, and deciding WHERE to apply it would copy
    # `canStatUnit` (crossImage && hasMeasure && chartType ∈ …) as well — a predicate that depends on
    # live panel state this file does not contain, so the copy could not even be correct. The panel
    # persists the resolved pair and clears it when the level is not settable
    # (frontend/src/utils/statUnitState.ts), which makes presence here meaningful on its own.
    for (key, field) in ("measure" => :measure, "chart" => :chartType, "popType" => :popType,
                         "groupBy" => :groupBy, "statUnit" => :statUnit, "imageAgg" => :imageAgg,
                         "perPop" => :perPop)
        v = get(st, field, nothing)
        _nonempty(v) && (out[key] = string(v))
    end
    get(st, :wholePops, false) === true && (out["wholePops"] = true)
    get(st, :sharedImages, false) === true && (out["sharedImages"] = true)
    # the lead a claim on this plot is about (api/src/leads/plot.jl)
    lead = get(st, :lead, nothing)
    lead isa AbstractDict && (out["lead"] = Dict{String,Any}(k => string(get(lead, Symbol(k), "")) for k in ("entryId", "leadId")))
    # A summary slot showing its plot type's OWN measure stores none — the panel falls back to
    # `spec.dataSource.measure` (SummaryPanel's `measure` getter) — so the summary said nothing about
    # what it plots. A 4kS67f "Track measures" board had speed in slot 0 and Kiwi reported speed "not
    # shown on either board" (2026-09-24). Unlike `statUnit` below, this fallback is unconditional in the
    # panel, so filling it here restates it rather than guessing — except for a spec whose measures are
    # DISCOVERED from the data (`obsMeasurePatterns`), where the panel picks the first column found.
    if !haskey(out, "measure") && out["kind"] == "summary"
        sp = get(plot_spec_index(), out["ref"], nothing)
        ds = sp isa AbstractDict ? get(sp, "dataSource", nothing) : nothing
        obs = ds isa AbstractDict ? get(ds, "obsMeasurePatterns", nothing) : nothing
        discovered = obs isa AbstractVector ? !isempty(obs) : _nonempty(obs)
        if ds isa AbstractDict && _nonempty(get(ds, "measure", nothing)) && !discovered
            out["measure"] = string(ds["measure"])
        end
    end
    # The caption lives in the `vis` bag, NOT on `state`. Reading `state.title` returned nothing on
    # every real board ever written, while the hand-authored fixture — which put it there — asserted
    # it worked. Same failure as the `_board_tabs` bug above: a fixture invented to match the parser.
    t = get(vis, :title, nothing)
    _nonempty(t) && (out["title"] = string(t))
    isempty(pops) || (out["pops"] = pops)
    # Highlighted pops and the clustered feature list change what the figure SAYS, so they belong in a
    # summary of it: a state-signature plot is defined by its features, not by its spec id.
    for (key, field) in ("highlight" => :hl, "features" => :features)
        v = get(st, field, nothing)
        v isa AbstractVector && !isempty(v) && (out[key] = String[string(x) for x in v])
    end
    out
end

# What a stored board compares across images, spelled as `expand_board`'s `compare_by` takes it: "Panel",
# "Treatment,Mouse", "per_image", "summarised"; "" when the board stores none (the frontend's default).
function _board_compare_by(shared)::String
    shared isa AbstractDict || return ""
    s(k) = (v = get(shared, k, nothing); v === nothing ? "" : string(v))
    s(:compareMode) == "by_attr" || return s(:compareMode)
    join(filter(!isempty, [s(:compareAttr), s(:compareAttr2)]), ",")
end

"""
    board_layout_summary(layout) -> Dict

What one board layout shows, without its geometry: `{cols, rows, plots, compareBy?, poolGroups?}` (`board_summaries`).
"""
function board_layout_summary(lay)::Dict{String,Any}
    out = Dict{String,Any}("cols" => 0, "rows" => 0, "plots" => Any[])
    lay isa AbstractDict || return out
    for k in ("cols", "rows"); out[k] = something(tryparse(Int, string(get(lay, Symbol(k), 0))), 0); end
    contents = get(lay, :contents, nothing)
    if contents isa AbstractVector
        for (i, c) in enumerate(contents)
            s = _board_slot(i - 1, c)
            s === nothing || push!(out["plots"], s)
        end
    end
    shared = get(lay, :shared, nothing)
    cmp = _board_compare_by(shared)
    isempty(cmp) || (out["compareBy"] = cmp)
    shared isa AbstractDict && get(shared, :poolGroups, false) === true && (out["poolGroups"] = true)
    out
end

"""
    board_summaries(proj) -> Vector

Every Analysis board in the project and what it shows: `[{name, cols, rows, compareBy?, poolGroups?, plots: [{slot, kind, ref,
measure?, chart?, popType?, groupBy?, statUnit?, imageAgg?, perPop?, wholePops?, sharedImages?, lead?, pops?, highlight?, features?, title?}]}]`.
Empty slots are omitted. Read-only, summary-level — never the stored layout geometry. Returns `[]`
when the project has no boards.

`statUnit` ("individual" | "image" | "replicate" | "unit" — the set's experiment design names the last two) is the summary level and is load-bearing: two boards can share
every other field and still be different figures. The panel persists it explicitly and removes it when
the plot has no summary level, so presence is meaningful on its own and nothing is resolved here — a
slot with no `statUnit` has no summary level (or predates the field). See `_board_slot`.
"""
function board_summaries(proj::CciaProject)
    p = boards_doc_path(proj)
    doc = read_boards_doc(p)          # ONE parser, and it reads both document shapes — analysis_boards.jl
    doc.present || return Any[]
    # A file that EXISTS but cannot be read is "I cannot read this", not "there are no boards" — the
    # difference is exactly what hid the `_board_tabs` bug (it read `b.tabs` as the array, which the
    # frontend never writes, and returned empty in silence). Say so rather than degrading quietly.
    # NOT an empty tab list on its own: the autosave writes `{tabs: [], layouts: {}}` the first time a
    # project with no boards is opened, so that is the ordinary "no boards yet" and warned on every
    # observer read (2026-11-15). Layouts with no tabs to hang them on is the misread signature.
    (doc.readable && (!isempty(doc.tabs) || isempty(doc.layouts))) ||
        @warn "Analysis boards file has no readable tabs; reporting none" path = p
    layouts = doc.layouts
    out = Any[]
    # the layout for tab <id> is keyed "tab:<id>" (project-relative, see frontend utils/boardKeys). A
    # tab with no layout yet is a real state — report it with no plots.
    for t in doc.tabs
        t isa AbstractDict || continue
        id = get(t, :id, nothing)
        lay = id === nothing ? nothing : get(layouts, "tab:$(id)", nothing)   # String keys — normalise_boards
        push!(out, merge!(board_layout_summary(lay), Dict{String,Any}("name" => string(get(t, :name, get(t, :id, "?"))))))
    end
    out
end

# The stages an image reached — from run-log steps UNION artifact evidence. A stage counts as present
# if a dated step OR a produced artifact shows it (segmentations→segment, tracked→track, clusterRuns→
# cluster, gatedPops→gate). This matters because the run log is a recent, capped window: a segmentation
# or tracking that predates it leaves no step but its artifacts persist, so a step-only rollup would
# false-flag "missing segment/track" on images that plainly have them. A step counts only once it is
# done (legacy entries read "done"): a failed or cancelled segmentation never reached `segment`.
function _image_stages(e)
    st = String[s.stage for s in e.steps if s.status == "done"]
    isempty(e.segmentations) || push!(st, "segment")
    isempty(e.tracked)       || push!(st, "track")
    isempty(e.clusterRuns)   || push!(st, "cluster")
    isempty(e.gatedPops)     || push!(st, "gate")
    unique(st)
end

# Set-level roll-up: the common pipeline (every stage anyone reached, in canonical order) and where
# images diverge from it — an image missing a stage the others reached, or one that's excluded. Ties to #9.
function _lineage_rollup(entries::AbstractVector)
    isempty(entries) && return (; pipeline = String[], divergences = Any[])
    seqs = Dict(e.uid => _image_stages(e) for e in entries)
    pipeline = _stage_order(unique(vcat(values(seqs)...)))
    divergences = Any[]
    for e in entries
        miss = [st for st in pipeline if !(st in seqs[e.uid])]
        (!isempty(miss) || e.included == false) &&
            push!(divergences, (; uid = e.uid, name = e.name, included = e.included, missingStages = miss))
    end
    (; pipeline = pipeline, divergences = divergences)
end

"""
    analysis_lineage(proj; image_uid="", set_uid="", checks=false) -> NamedTuple

Synthesize the analysis lineage for a project (optionally scoped to one `image_uid` or `set_uid`): per
image the ordered pipeline `steps`, its `segmentations`/`tracked`/`clusterRuns`/`gatedPops` links, the
outputs an upstream re-run made `stale` (`stale_outputs_for`; `staleUnknown` = the record cannot tell —
see its docstring), with `checks` what the user has ticked (`checkable_runs`), plus project-level `chains`
(wired templates) and `boards` (tab names) and a `rollup` (common pipeline + divergences). Summary-level only (names/counts/order), read-only. See OBSERVER_DATA_ACCESS_PLAN.md.
"""
function analysis_lineage(proj::CciaProject; image_uid::AbstractString = "", set_uid::AbstractString = "",
                          checks::Bool = false)
    base = observer_image_summary(proj, img -> _image_lineage(img; checks); image_uid = image_uid, set_uid = set_uid)
    (; base...,                                # projectUid, images
       chains = _chain_summaries(proj),
       boards = _board_tabs(proj),
       rollup = _lineage_rollup(base.images))
end
