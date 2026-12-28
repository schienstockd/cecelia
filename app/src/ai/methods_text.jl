# ── Methods report — one step as a sentence ─────────────────────────────────────────────────────────
#
# A step reads as the task spec's `methodsText` with its slots filled from what the step ran with, so
# the text says "tracked with btrack (maximum search radius 10 µm …)" rather than `maxSearchRadius=10`.
# `docs/MODULES.md` → *methodsText* is the authoring guide. A task with no template, or a template whose
# slot the record cannot fill, gets a plain sentence built from its changed parameters — never a guess.
#
# `methodsText` is a string, or a list of fragments joined in order; a fragment `{"text", "showIf"}`
# is kept only when its `showIf` holds for the run's params (the same evaluator as a form field and a
# conditional citation, `_show_if_satisfied`), so one template covers each setting of a select.
# `{name}` slots are param KEYS (the last segment: a repeatable group's first entry speaks for it).
# Values read as a reader would say them: units from the param label, select option labels, channel
# and population names, measure names in words. Where the images disagree on a slot the spread is
# stated ("gBT-uGFP in 9 images, OTI-uGFP in 7"), never one image's value as the method.
#
# The template describes today's code, so a run states only what its log supports: one that logged no value
# for a param the text reads (it predates the param, `_mr_logged_slots`) gets the plain sentence, as does one
# from before the spec's `methodsTextFrom` version. A fragment's `from` leaves out that fragment only;
# `until` = what the older runs say instead.

# Units a param label may end with — "Max search radius (µm)" → 10 µm. Anything else in brackets is
# not a unit ("Number of regions (k-means)").
const _MR_UNITS = ("µm", "µm²", "µm³", "µm/min", "µm/frame", "°", "frames", "timepoints", "min", "s", "px", "%")
const _MR_TIGHT_UNITS = ("°", "%")

function _mr_unit(p)::String
    p isa AbstractDict || return ""
    m = match(r"\(([^()]+)\)\s*$", string(get(p, "label", "")))
    m === nothing && return ""
    u = String(strip(m.captures[1]))
    u in _MR_UNITS ? u : ""
end

# Measure columns in words, from the rules file the frontend reads (`cellMeasureLabel`, `measureWords`):
# a per-cell measure (`flow.cell.edge_dist#tissue` → "Edge distance · tissue") and the few track /
# morphology columns whose key is not already their name (`measureWords`). `cellMeasureRules.cases.json`
# pins both languages to the same answers.
const CELL_MEASURE_RULES_FILE = normpath(joinpath(@__DIR__, "..", "..", "..", "frontend", "src", "lib",
                                                  "cellMeasureRules.json"))
const _CELL_MEASURE_RULES = Ref{Any}(nothing)
function _cell_measure_rules()
    _CELL_MEASURE_RULES[] === nothing &&
        (_CELL_MEASURE_RULES[] = JSON3.read(read(CELL_MEASURE_RULES_FILE, String)))
    _CELL_MEASURE_RULES[]
end

"""
    cell_measure_label(col) -> Union{String,Nothing}

A per-cell measure column `<ns>.cell.<measure>[#<suffix>]` in words, as the app shows it: a contact
target drops its namespace, a spatial measure banked under `live.` carries "(tracked)". `nothing` when
the column is not one the rules know.
"""
function cell_measure_label(col)::Union{String,Nothing}
    m = match(r"^([A-Za-z]+)\.cell\.([^#]+)(?:#(.+))?$", string(col))
    m === nothing && return nothing
    ns, measure, suffix = m.captures
    rules = _cell_measure_rules()
    rule = get(rules.rules, Symbol(measure), nothing)
    if rule !== nothing
        target = get(rule, :target, false) === true
        run = suffix === nothing ? "" : target ? replace(suffix, r"^(?:flow|live)\." => "") : suffix
        base = isempty(run) ? String(rule.label) : String(rule.label) * string(get(rule, :joiner, " · ")) * run
        return ns == "live" && rule.kind == "spatial" ? base * " (tracked)" : base
    end
    suffix === nothing || return nothing
    for t in rules.tailRules
        startswith(measure, t.prefix) && ncodeunits(measure) > ncodeunits(t.prefix) &&
            return "$(t.label) · $(measure[ncodeunits(t.prefix)+1:end])"
    end
    nothing
end

# Is `s` a column whose words are ours to spell: a namespaced one (`live.track.speed`), a shape, position or
# track-id column (`LEAD_MEASURE_RULES`), or one named by channel index? Anything else is a name someone gave,
# a channel's above all (pickers hold an intensity by channel name: `CD4`, `nuc_CD4`, `CD4.mean`).
const _MR_NAMESPACED = r"^(?:(?:live|clusters|regions|spatial|motif)\.|[A-Za-z]+\.cell\.)"
function _mr_is_measure_column(s::AbstractString)::Bool
    base = chopsuffix(s, _agg_suffix(s))
    occursin(_MR_NAMESPACED, s) || _is_channel_indexed(s) || occursin(r"^(?:bbox|inertia_tensor)-", base) ||
        haskey(_cell_measure_rules().measureWords, Symbol(base)) || any(r -> occursin(r.pattern, base), LEAD_MEASURE_RULES)
end

"""A measure column as words: `live.track.meanTurningAngle` → "mean turning angle", an HMM column
→ "HMM states (movement_3)", a per-cell measure as the app names it (`cell_measure_label`), sentence
case ("edge distance · tissue"). A channel keeps its own name (`CD4`, `nuc_CD4`)."""
function methods_measure_phrase(col)::String
    s = string(col)
    m = match(r"^live\.cell\.hmm\.(state|transitions)\.(.+)$", s)
    m === nothing || return "HMM $(m.captures[1] == "state" ? "states" : "transitions") ($(m.captures[2]))"
    l = cell_measure_label(s)
    # "Edge distance" → "edge distance", but "HMM …" stays
    l === nothing || return length(l) > 1 && islowercase(l[nextind(l, 1)]) ? lowercase(l[1:1]) * l[nextind(l, 1):end] : l
    _mr_is_measure_column(s) || return s
    s = replace(s, r"^live\.(track|cell)\." => "", r"^live\." => "")
    w = get(_cell_measure_rules().measureWords, Symbol(s), nothing)
    w isa AbstractString && return String(w)
    s = replace(s, r"([a-z0-9])([A-Z])" => s"\1 \2")
    lowercase(replace(s, "_" => " "))
end

"""
Population references (`valueName/path`) as names a reader tells apart: `pop_display_labels` with
`tracks = true`, so `Tcells/qc/non-OTI/gBT/_tracked` → "gBT", and two `OTI`s under different
parents → "qc/OTI", "other/OTI". The root (tracked or not) → "all".
"""
function methods_pop_phrases(refs)::Vector{String}
    paths = [(p = last(_split_pop_ref(string(r), VERSIONED_DEFAULT_VAL));
              is_root(p) || p == ROOT_TRACKED ? "" : String(rstrip(p, '/'))) for r in refs]
    labels = pop_display_labels(unique(filter(!isempty, paths)); tracks = true)
    String[isempty(p) ? "all" : labels[p] for p in paths]
end
"""One population reference as its name — `methods_pop_phrases` of one."""
methods_pop_phrase(ref)::String = only(methods_pop_phrases([ref]))

_mr_list(v) = v isa AbstractVector ? collect(v) : v isa AbstractString && !isempty(v) ? Any[v] : Any[]

function _mr_number(v::Real, unit::AbstractString)::String
    s = v isa Integer || (isfinite(v) && v == round(v)) ? string(round(Int, v)) : string(round(v; sigdigits = 4))
    s = startswith(s, "-") ? "−" * s[2:end] : s
    isempty(unit) ? s : unit in _MR_TIGHT_UNITS ? s * unit : "$s $unit"
end

# The picked populations as names; one picked in two segmentations is two: "CD4 (A) and CD4 (B)".
# `among` = the others the reader sees beside them (another image's pick), named apart from too.
function _mr_picked_names(refs, among = String[])::Vector{String}
    own = unique(string.(refs))
    shown = union(own, string.(among))
    names = methods_pop_phrases(shown)
    segs = [first(_split_pop_ref(r, "{valueName}")) for r in shown]
    twice(i) = any(j -> names[j] == names[i] && segs[j] != segs[i], eachindex(names))
    unique!(String[twice(i) ? "$(names[i]) ($(segs[i]))" : names[i] for i in eachindex(own)])
end

# The population shares (`popfrac:` tokens) among param values, whichever slot holds them
_mr_shares(vals)::Vector{String} =
    unique!(String[c for v in vals for c in _mr_list(v) if c isa AbstractString && is_pop_fraction(c)])

"""One param value as a reader would say it — see the section comment. `p` is its spec (or nothing).
`shares` = the step's population shares (`_mr_shares`), so one share has one name in every slot;
`among` = the populations other images picked (`_mr_picked_names`)."""
function _mr_value_text(v, p; shares = String[], among = String[])::String
    t = p isa AbstractDict ? string(get(p, "type", "")) : ""
    _hp_empty(v) && p isa AbstractDict && haskey(p, "emptyText") && return string(p["emptyText"])
    # the picker's all-cells roots (`Tcells/`) name their label sets: "all" would claim every cell
    if t == "popSelection" && !_hp_empty(v)
        refs = [_split_pop_ref(string(r), "{valueName}") for r in _mr_list(v)]
        sets = join(unique(first.(refs)), ", ")
        all(r -> is_root(r[2]), refs) && return "all segmented ($sets)"
        all(r -> is_root(r[2]) || r[2] == ROOT_TRACKED, refs) && return "all ($sets)"
    end
    t == "popSelection" && return _mr_join(_mr_picked_names(_mr_list(v), among))
    if t == "labelPropsColsSelection"
        cols = string.(_mr_list(v))
        named = pop_fraction_labels(union(filter(is_pop_fraction, cols), shares))   # `popfrac:/qc/fast` → "fast share"
        return _mr_join(String[get(() -> methods_measure_phrase(c), named, c) for c in cols])
    end
    t == "channelSelection" && return _mr_join(String[string(x) for x in _mr_list(v)])
    t == "valueNameSelection" && return string(v) == VERSIONED_DEFAULT_VAL ? "raw" : string(v)
    if t == "select" && p isa AbstractDict
        for o in something(get(p, "options", nothing), [])
            o isa AbstractDict && string(get(o, "value", "")) == string(v) || continue
            l = replace(string(get(o, "label", v)), r"\s*\([^()]*\)\s*$" => "")   # "Whole movie (window graphs)"
            # "Whole movie" → "whole movie", but "PCA" stays
            return length(l) > 1 && islowercase(l[nextind(l, 1)]) ? lowercase(l[1:1]) * l[nextind(l, 1):end] : l
        end
    end
    v isa Bool && return v ? "on" : "off"
    v isa Real && return _mr_number(v, _mr_unit(p))
    v isa AbstractVector && return _mr_join(String[string(x) for x in v])
    string(v)
end

# "gaps of up to 1 frames" → "1 frame": a template says the plural, a value of 1 takes the singular
const _MR_ONE_PLURAL = r"(?<![\d.])1 (frame|image|timepoint|region|state|neighbour|cell|plane)s\b"

# Where the images disagree: each value with its image count, or a pointer to the table when the
# values are too long to read inline (a list of channels per image)
function _mr_spread_text(spread::AbstractVector, p; shares = String[])::String
    # `nothing` = that image's run logged no value; a param that says what empty means ran at it
    unlogged(v) = v === nothing && !(p isa AbstractDict && haskey(p, "emptyText"))
    among = p isa AbstractDict && get(p, "type", "") == "popSelection" ?
            unique!(String[string(r) for (v, _) in spread for r in _mr_list(v)]) : String[]
    parts = [(unlogged(v) ? "not recorded" : _mr_value_text(v, p; shares, among), n) for (v, n) in spread]
    long = any(((v, _),) -> v isa AbstractVector && length(v) > 1, spread) ||
           any(((s, _),) -> occursin(",", s) || length(s) > 30, parts)
    long && return "set per image, see the table"
    join(("$s ($n image$(n == 1 ? "" : "s"))" for (s, n) in parts), " or ")
end

# Every param of task `fn` by key: its spec (label, type, options, default, showIf), a composite's
# steps' too. The first spec to name a key wins (the composite's own, then its steps in order).
function _mr_param_index(fn::AbstractString)::Dict{String,Any}
    task = try _task_from_fun_name(String(fn)) catch; nothing end
    out = Dict{String,Any}()
    task === nothing && return out
    specs = Any[_task_spec(task)]
    task isa CompositeTask && append!(specs, Any[_task_spec(s) for s in _composite_steps(task)])
    function walk(ps)
        for p in ps
            p isa AbstractDict || continue
            sub = get(p, "params", nothing)
            if sub isa AbstractVector
                k = string(get(p, "key", ""))              # a group: its label names its entries
                isempty(k) || haskey(out, k) || (out[k] = Dict{String,Any}("label" => get(p, "label", k)))
                walk(sub)
            else
                k = string(get(p, "key", ""))
                isempty(k) || haskey(out, k) || (out[k] = p)
            end
        end
    end
    for sp in specs
        sp isa AbstractDict && walk(something(get(sp, "params", nothing), []))
    end
    out
end

# A flat key (`_hp_flat`) as its slot: `models[0].diameter` → ("diameter", "models", 0); a plain key
# has no group.
function _mr_slot(k::AbstractString)
    m = match(r"^([^\[]+)\[([^\]]+)\]\.(.+)$", k)
    m === nothing && return (String(last(split(k, '.'))), "", 0)
    (String(m.captures[3]), String(m.captures[1]), something(tryparse(Int, m.captures[2]), typemax(Int)))
end

# A repeatable group's first entry speaks for its slots — the template has one `{diameter}`. The
# flat keys of later entries are left to the table: group → how many entries the run had, and
# group → the slot names under it (a template naming none of them says nothing about its entries).
function _mr_first_entries(keys)
    first_ix = Dict{String,Int}(); n = Dict{String,Set{Int}}(); slots = Dict{String,Set{String}}()
    for k in keys
        s, g, i = _mr_slot(string(k))
        isempty(g) && continue
        first_ix[g] = min(get(first_ix, g, typemax(Int)), i)
        push!(get!(Set{Int}, n, g), i)
        push!(get!(Set{String}, slots, g), s)
    end
    keep(k) = (s = _mr_slot(string(k)); isempty(s[2]) || s[3] == first_ix[s[2]])
    keep, Dict(g => length(v) for (g, v) in n), first_ix, slots
end

# A done run's params, flat, with what it ran for a param added since (`run_params_as_ran`)
function _mr_flat(fn::AbstractString, e)
    row = run_log_row(e)
    _hp_flat(run_params_as_ran(fn, row.params), _history_param_defaults(String(fn)), _history_leaves(String(fn));
             row.group_keys, fn)
end

# The slots every one of the `done` runs holds a value for. A run log is stamped with every default at run time,
# so one that is missing was added after a run: the default is not what that run did. Not so for a composite run
# from before `_MR_STEP_DEFAULTS_FROM`: it left out a step's setting it ran at the default, so none counts as missing;
# nor for an entry the run log didn't write (`run_entry_version` unknown), which need not hold every setting.
const _MR_STEP_DEFAULTS_FROM = "0.2.15"      # composite runs are logged with their steps' defaults (`with_step_defaults`)
function _mr_logged_slots(fn::AbstractString, done, idx::Dict{String,Any})::Set{String}
    isempty(done) && return Set{String}()
    composite = _task_from_fun_name(String(fn)) isa CompositeTask
    held = mapreduce(intersect, done) do e
        v = run_entry_version(e)
        (v === nothing || (composite && v < VersionNumber(_MR_STEP_DEFAULTS_FROM))) && return Set{String}(keys(idx))
        flat = _mr_flat(fn, e)
        keep = first(_mr_first_entries(keys(flat)))
        Set{String}(first(_mr_slot(k)) for k in keys(flat) if keep(k))
    end
    for (k, p) in idx
        p isa AbstractDict || continue
        # logged beside the params; what a run without it ran is declared; saved in frames before minutes
        (k == "valueName" || haskey(p, "absentDefault") || get(p, "framesKey", nothing) in held) && push!(held, k)
    end
    held
end

# The versions of the runs whose results a run read, by step: a fragment's `fromRun` (`_mr_note_read!`)
const _MR_READ = "_readVersions"

# Are there runs, and none made before version `from`? With `step`, the run of that step each one read counts instead.
_mr_since(done, from, step = nothing)::Bool = !isempty(done) && all(done) do e
    read = step === nothing ? nothing : _rl_get(e, _MR_READ, nothing)
    v = read === nothing ? run_entry_version(e) : read[string(step)]
    something(v, typemax(VersionNumber)) >= VersionNumber(string(from))
end

# Walking one image's log in order, `newest` = the version of the newest done run of each (step, label set). Returns
# `e` with, for each step its task's text names in a `fromRun`, the oldest version it read over its label sets; a
# step not in the log counts as older than any.
function _mr_note_read!(newest::Dict{Tuple{String,String},Any}, e)
    (run_entry_status(e) == "done" && run_entry_can_be_maker(e)) || return e
    row = run_log_row(e)
    vn = string(get(row.params, "valueName", VERSIONED_DEFAULT_VAL))
    foreach(s -> newest[(s, vn)] = run_entry_version(e), _run_step_funs(row.fn))
    spec = try _task_spec(_task_from_fun_name(row.fn)) catch; nothing end
    steps = unique(String[string(p["fromRun"]) for p in something(_mr_template(spec), Any[])
                          if p isa AbstractDict && haskey(p, "fromRun")])
    isempty(steps) && return e
    sets = _history_pop_sets(row.params, _history_leaves(row.fn))
    read(s, x) = something(get(newest, (s, x), v"0"), typemax(VersionNumber))
    oldest(s) = isempty(sets) ? v"0" : minimum(read(s, x) for x in sets)
    merge(Dict{String,Any}(string(k) => v for (k, v) in e),
          Dict{String,Any}(_MR_READ => Dict{String,Any}(s => oldest(s) for s in steps)))
end

# What the step ran with, by param key: the spec defaults under the latest done run's params; how
# many entries each repeatable group had, the index of its first, and the slot names under each
function _mr_values(fn::AbstractString, entries, idx::Dict{String,Any})
    vals = Dict{String,Any}(k => get(p, "absentDefault", p["default"]) for (k, p) in idx
                            if p isa AbstractDict && haskey(p, "default"))
    done = sort([e for e in entries if run_entry_status(e) == "done"]; by = e -> _rl_str(e, "at"))
    isempty(done) && return vals, Dict{String,Int}(), Dict{String,Int}(), Dict{String,Set{String}}()
    flat = _mr_flat(fn, last(done))
    keep, groups, first_ix, gslots = _mr_first_entries(keys(flat))
    leaves = something(_history_leaves(String(fn)), Dict{String,_HistoryLeaf}())
    for (k, v) in flat
        keep(k) && (vals[first(_mr_slot(k))] = _history_value(v[1], get(leaves, k, nothing)))
    end
    # the label set the run read, for an `emptyText` that names it
    _hp_empty(get(vals, "valueName", nothing)) && (vals["valueName"] = _rl_str(last(done), "valueName"))
    vals, groups, first_ix, gslots
end

# A slot whose setting was saved in frames before it was in minutes (`framesKey`) says what ran: the
# stored number in its old unit (`time_param_frames` runs it over the minutes value). Returns the key to
# read and the spec naming its unit; a setting with no stored frames is itself.
function _mr_ran_slot(k::AbstractString, p, vals::AbstractDict, disputed::AbstractDict)
    fk = p isa AbstractDict ? string(something(get(p, "framesKey", nothing), "")) : ""
    (isempty(fk) || !(haskey(vals, fk) || haskey(disputed, fk))) && return (String(k), p)
    unit = get(p, "unit", "") == "um/min" ? "µm/frame" : get(p, "timeAs", "") == "points" ? "timepoints" : "frames"
    q = Dict{String,Any}("label" => "$fk ($unit)")
    haskey(p, "maxFrames") && (q["maxFrames"] = p["maxFrames"])   # a stored value above it ran at it
    (fk, q)
end

# Can every value of a slot be said? An empty one only where its spec says what empty means: a task may
# fall back to a channel of its own, so "none" would be a guess. An image with no value is "not recorded",
# but not for a picker: there the spread counts it together with an empty list (`_hp_key`).
_mr_sayable(vals, p)::Bool = (p isa AbstractDict && haskey(p, "emptyText")) ||
                          !any(v -> _hp_empty(v) && !(v === nothing && !_mr_is_picker(p)), vals)
_mr_is_picker(p)::Bool = p isa AbstractDict && endswith(string(get(p, "type", "")), "Selection")

# The frames a minutes setting is held to on every image (`minFrames`/`maxFrames`), said beside it: at a
# long interval that bound, not the minutes, is what ran.
function _mr_frame_bounds(p)::String
    (p isa AbstractDict && get(p, "unit", "") == "min") || return ""
    lo, hi = get(p, "minFrames", nothing), get(p, "maxFrames", nothing)
    unit = get(p, "timeAs", "") == "points" ? "timepoints" : "frames"
    lo !== nothing && hi !== nothing ? " (within $(lo)–$(hi) $unit)" :
        lo !== nothing ? " (never under $lo $unit)" : hi !== nothing ? " (never over $hi $unit)" : ""
end

# A speed's search radius is held to the distance its `floorKey` param sets, said beside it: at a short
# interval that floor, not the speed, is what ran. A radius stored per frame (`_mr_ran_slot`) has none.
function _mr_speed_floor(p, idx::AbstractDict, vals::AbstractDict, disputed::AbstractDict)::String
    k = p isa AbstractDict ? string(something(get(p, "floorKey", nothing), "")) : ""
    isempty(k) && return ""
    q = get(idx, k, nothing)
    floor = haskey(disputed, k) ? (_mr_sayable(first.(disputed[k]), q) ? _mr_spread_text(disputed[k], q) : "") :
            _hp_empty(get(vals, k, nothing)) ? "" : _mr_value_text(vals[k], q)
    isempty(floor) ? "" : ", search radius never under $floor"
end

_mr_template(spec) = (t = spec isa AbstractDict ? get(spec, "methodsText", nothing) : nothing;
                      t isa AbstractString ? (isempty(t) ? nothing : Any[t]) : t isa AbstractVector ? collect(t) : nothing)

"""
    _mr_methods_text(fn, entries, spread = Dict()) -> Union{String,Nothing}

Task `fn`'s `methodsText`, filled from what its run log `entries` ran with; `nothing` when the spec
has none or starts at a later version (`methodsTextFrom`), a slot or a `showIf` reads a param some run
logged no value for, or a fragment's `showIf` reads a param the images disagree on. A fragment with a
`from` version is left out for older runs, one with an `until` version is there only for them; with `fromRun` (a step),
the version of the run of that step each one read counts.
`spread` = `history_params_table`'s row `spread` (flat key → `[(value, n images)]`).
"""
function _mr_methods_text(fn::AbstractString, entries, spread::AbstractDict = Dict{String,Any}())
    spec = try _task_spec(_task_from_fun_name(String(fn))) catch; nothing end
    parts = _mr_template(spec)
    parts === nothing && return nothing
    done = [e for e in entries if run_entry_status(e) == "done"]
    haskey(spec, "methodsTextFrom") && !_mr_since(done, spec["methodsTextFrom"]) && return nothing
    idx = _mr_param_index(fn)
    logged = _mr_logged_slots(fn, done, idx)
    vals, groups, first_ix, gslots = _mr_values(fn, entries, idx)
    # a group's slots are its first entry's: another entry's spread is that entry's, left to the table
    speaks(k) = ((_, g, i) = _mr_slot(string(k)); isempty(g) || i == get(first_ix, g, 0))
    disputed = Dict{String,Any}(first(_mr_slot(string(k))) => v for (k, v) in spread if speaks(k))
    shares = _mr_shares(Iterators.flatten((values(vals), (v for d in values(disputed) for (v, _) in d))))
    out = IOBuffer()
    for part in parts
        text = if part isa AbstractString
            part
        elseif part isa AbstractDict
            haskey(part, "from") && !_mr_since(done, part["from"], get(part, "fromRun", nothing)) && continue
            haskey(part, "until") && _mr_since(done, part["until"], get(part, "fromRun", nothing)) && continue
            cond = get(part, "showIf", nothing)
            if cond isa AbstractDict
                any(k -> haskey(disputed, string(k)), keys(cond)) && return nothing
                known = Dict{String,Any}(string(k) => v for (k, v) in cond if string(k) in logged)
                _show_if_satisfied(Dict("showIf" => known), vals) || continue
                length(known) == length(cond) || return nothing    # it turns on a setting the run predates
            end
            string(get(part, "text", ""))
        else
            continue
        end
        for m in eachmatch(r"\{([A-Za-z0-9_]+)\}", text)
            k = String(m.captures[1])
            k in logged || return nothing
            sk, p = _mr_ran_slot(k, get(idx, k, nothing), vals, disputed)
            # some images ran the setting in frames, others in minutes: no one unit says both
            sk != k && any(((v, _),) -> v === nothing, get(disputed, sk, ())) && return nothing
            haskey(disputed, sk) && !_mr_sayable(first.(disputed[sk]), p) && return nothing
            hi = sk != k ? get(p, "maxFrames", nothing) : nothing
            ran(v) = hi !== nothing && v isa Real ? min(v, hi) : v
            filled = haskey(disputed, sk) ? _mr_spread_text([(ran(v), n) for (v, n) in disputed[sk]], p; shares) :
                     haskey(vals, sk) && (!_hp_empty(vals[sk]) || (p isa AbstractDict && haskey(p, "emptyText"))) ? _mr_value_text(ran(vals[sk]), p; shares) : nothing
            filled === nothing && return nothing
            filled = replace(filled, "{valueName}" => something(get(vals, "valueName", nothing), VERSIONED_DEFAULT_VAL))
            filled *= _mr_frame_bounds(p) * _mr_speed_floor(p, idx, vals, disputed)
            text = replace(text, "{$k}" => filled)
        end
        print(out, text)
    end
    s = replace(String(take!(out)), _MR_ONE_PLURAL => s"1 \1")
    isempty(s) && return nothing
    # the template speaks for a group's first entry; the others are named, not dropped. A later
    # entry some image has no value for = the images ran different entries (one ran a second model);
    # an empty list is a value (no nucleus channels), only a missing key (`nothing`) is no entry.
    # Only a group the template reads (a slot or a `showIf` key under it): a sentence that names none
    # of a group's params states no entry of it, so "the first is stated" would be untrue
    used = Set{String}()
    for part in parts
        text = part isa AbstractString ? part : part isa AbstractDict ? string(get(part, "text", "")) : ""
        union!(used, (String(m.captures[1]) for m in eachmatch(r"\{([A-Za-z0-9_]+)\}", text)))
        part isa AbstractDict && union!(used, (string(k) for k in keys(something(get(part, "showIf", nothing), Dict()))))
    end
    reads(g) = !isempty(intersect(get(gslots, g, Set{String}()), used))
    differs = Set(g for (k, vs) in spread for (_, g, i) in (_mr_slot(string(k)),)
                  if !isempty(g) && i != get(first_ix, g, 0) && any(((v, _),) -> v === nothing, vs))
    for g in sort!(filter(reads, collect(union(differs, (g for (g, k) in groups if k > 1)))))
        p = get(idx, g, nothing)
        what = p isa AbstractDict ? string(get(p, "label", g)) : g
        s = rstrip(s, '.') * (g in differs ?
            ". The images differ in their entries under \"$what\": the first is stated, all are in the table." :
            ". The run had $(groups[g]) entries under \"$what\": the first is stated, all are in the table.")
    end
    _mr_capitalise(s)
end

# A sentence's first letter up — unless the first word is a name with its own case ("gBT", "mTOR")
function _mr_capitalise(s::AbstractString)::String
    w = first(split(s, r"[\s,]"; limit = 2))
    any(isuppercase, w) ? String(s) : uppercase(s[1:1]) * s[nextind(s, 1):end]
end

# A step with no template: its label and the params it changed, in words
function _mr_plain_text(row)::String
    fn = string(get(row, "task", "")); step = string(get(row, "step", fn))
    idx = _mr_param_index(fn)
    bits = String[]; more = false
    for kv in split(string(get(row, "changedFromDefault", "")), "; ")
        i = findfirst('=', kv)
        i === nothing && continue
        k = String(kv[1:i-1]); v = String(kv[i+1:end])
        p = get(idx, String(last(split(k, '.'))), nothing)
        p isa AbstractDict && string(get(p, "type", "")) in ("valueNameInput",) && continue
        name = p isa AbstractDict ? replace(lowercase(string(get(p, "label", k))), r"\s*\([^()]*\)\s*$" => "") : k
        # a structured value (a channel-role map) does not read as prose: the table has it
        (startswith(v, "{") || startswith(v, "[")) && (more = true; continue)
        num = tryparse(Float64, v)
        push!(bits, "$name " * (v in ("true", "false") ? (v == "true" ? "on" : "off") :
                                num === nothing ? v : _mr_number(num, _mr_unit(p))))
    end
    more && push!(bits, "further settings in the table")
    s = isempty(bits) ? "$step was run." : "$step was run ($(join(bits, "; ")))."
    replace(s, _MR_ONE_PLURAL => s"1 \1")
end

# ── references ──

const _MR_REFERENCES_PATH = joinpath(@__DIR__, "references.toml")
const _MR_REFERENCES = Ref{Union{Nothing,Dict{String,Any}}}(nothing)
"""DOI → its reference line (`ai/references.toml`, generated from Crossref)."""
function methods_references()::Dict{String,Any}
    _MR_REFERENCES[] === nothing && (_MR_REFERENCES[] = TOML.parsefile(_MR_REFERENCES_PATH))
    _MR_REFERENCES[]
end
methods_reference_line(doi::AbstractString) =
    (r = get(methods_references(), String(doi), nothing); r === nothing ? "doi:$doi" : "$r doi:$doi")
