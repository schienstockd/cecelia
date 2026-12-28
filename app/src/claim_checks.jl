# Claim checks — the mechanical half of the claim recital: does the RECORD let a claim be made, and
# was everything it compares treated the same way? Design + stages: docs/todo/IMAGE_ANALYSIS_RECITAL_PLAN.md
# (S0 record gate, S1 consistency + confound list, S2 conventions). No model, no significance tests,
# read-only.
#
# Two steps, so the rules are testable without a project on disk:
#   claim_record_table(scope)  — reads the record: one row per (image, population) over EVERY image
#                                in the set, included or not, with the processing variables flattened
#                                to dotted keys ("params.segment.cellposeMeasure.models.0.cellDiameter").
#   claim_checks(table, scope) — PURE: S0 findings from the rows, S1 findings from the rows the claim
#                                actually runs on (included, with data). A gap skips only the checks
#                                that need the missing part.
# Findings are `qc_finding`s (text in qc/text.jl, `claim.*`) whose `detail` carries the stage, the
# provenance (`inferred`: read from the record, nothing recomputed) and the evidence.

"""
    ClaimLead(attrs, replicates, n, unit)

The lead a claim was made from (find leads, docs/todo/FIND_LEADS_PLAN.md Decision 8): the `replicates` it was found
on, by their names under the image attributes `attrs`; the `n` it counted; what one is called in many (`"mice"`).
`n = 0`: the lead can't be read any more, so the check says it did not run.
"""
struct ClaimLead
    attrs::Vector{String}
    replicates::Vector{String}
    n::Int
    unit::String
end

"""
    ClaimScope(set, populations, measure; unit_attrs = String[], group_attrs = String[], design = experiment_design(set), lead = nothing)

What a claim is about: the set, the populations it compares (`"B/qc"`: segmentation `B`, gated
population `qc`), the measure (`"live.track.speed"`) and the image attributes whose values together
name one replicate — the statistical unit (`["Mouse"]`, or `["Mouse", "Location"]` when each site in
each mouse counts once). `group_attrs` are the image attributes whose values are the compared groups
(`["Panel"]`: panel A vs B, the plot's compare row); empty = the populations are the groups. `design`
is the set's experiment design (`nothing` = none), read so the checks can say where the claim departs
from it. `lead` is the lead the claim was made from (`nothing` = it wasn't). No claim text — parsing a sentence into this is the Translator's job.
"""
struct ClaimScope
    set::CciaSet
    populations::Vector{String}
    measure::String
    unit_attrs::Vector{String}
    group_attrs::Vector{String}
    design::Union{ExperimentDesign,Nothing}
    lead::Union{ClaimLead,Nothing}
end
ClaimScope(set::CciaSet, populations::AbstractVector, measure::AbstractString;
           unit_attrs = String[], group_attrs = String[], design = experiment_design(set), lead = nothing) =
    ClaimScope(set, String.(populations), String(measure), claim_unit_attrs(unit_attrs), claim_unit_attrs(group_attrs), design, lead)

# `claim_unit_attrs` (a replicate's attributes, normalised) and `_claim_unit_of` (an image's replicate)
# live in experiment_design.jl, which keys a design's replicates by the same rule.

# The replicate's name for text ("Mouse × Location").
_claim_unit_label(scope::ClaimScope) = join(scope.unit_attrs, " × ")
_claim_group_label(scope::ClaimScope) = join(scope.group_attrs, " × ")

# What a row is compared as: its population; its attribute group (panel "A") when the claim compares
# groups of images; both ("B/qc · A") when it compares several populations across those groups. ""
# when the group is blank: such a row is in no group. A table built before groups (or by hand in a
# test) has no "cmp": its population is the group.
function _claim_cmp(scope::ClaimScope, pop::AbstractString, group::AbstractString)
    isempty(scope.group_attrs) && return String(pop)
    isempty(group) && return ""
    length(scope.populations) == 1 ? String(group) : string(pop, " · ", group)
end
_claim_cmp_of(r) = get(r, "cmp", r["pop"])
# The groups the rows compare, in order; blank ones left out.
_claim_compared(rows) = sort!(unique(String[_claim_cmp_of(r) for r in rows if !isempty(_claim_cmp_of(r))]))

# The segmentation a population path lives on, and its gate path inside that segmentation's gating
# file — the shared pop-ref grammar (`_split_pop_ref`), minus derived markers like `_tracked`, which
# are filters, not gated populations.
_claim_pop_value_name(pop::AbstractString) = first(_split_pop_ref(pop, VERSIONED_DEFAULT_VAL))
function _claim_pop_gate_path(pop::AbstractString)::String
    segs = [s for s in split(last(_split_pop_ref(pop, VERSIONED_DEFAULT_VAL)), "/"; keepempty = false)
            if !haskey(_DERIVED_POPS, String(s))]
    "/" * join(segs, "/")
end

# `live.*` measures need tracking; `live.track.*` read the per-track table, the rest the cell table.
_claim_needs_tracking(measure::AbstractString) = startswith(measure, "live.")
_claim_reads_tracks(measure::AbstractString)   = startswith(measure, "live.track.")

# Image calibration compared across images. Numbers get a relative tolerance; units are categorical.
const _CLAIM_META_NUMERIC = ("TimeIncrement", "PhysicalSizeX", "PhysicalSizeY", "PhysicalSizeZ", "SizeZ")
# A per-axis unit (`AXIS_UNIT_META_KEYS`) is filled across images by `_claim_fill_axis_units!`.
const _CLAIM_META_UNITS   = ("TimeIncrementUnit", "PhysicalSizeUnit", AXIS_UNIT_META_KEYS...)
# A numeric difference below this fraction is shown, not flagged (pixel size 0.596 vs 0.5964).
const CLAIM_REL_TOLERANCE = 0.01
# Param keys that name inputs and outputs: equal by construction across images of one population,
# different by construction between populations. Never a processing difference (nor is a
# bookkeeping param, `is_bookkeeping_param`).
const _CLAIM_NAME_KEY = r"(?i)(valueName|valueNameSuffix)$"
# Keys that differ between populations BY DESIGN — each population is segmented from its own channel
# and has its own gate. Compared across images, skipped in the between-group confound list.
const _CLAIM_PER_POP_KEY = r"(?i)(channels?|channel)$"

# The record's producing tasks for a population: segmentation always, tracking for `live.*`.
_claim_kinds(measure) = _claim_needs_tracking(measure) ? ("segment", "tracking") : ("segment",)

# Flatten nested params into dotted keys. Arrays are compared whole, as their JSON text.
function _claim_flatten!(out::Dict{String,Any}, prefix::AbstractString, v)
    if v isa AbstractDict
        for (k, vv) in v
            _claim_flatten!(out, prefix * "." * string(k), vv)
        end
    elseif v isa AbstractVector
        out[prefix] = JSON3.write(v)
    else
        out[prefix] = v
    end
    out
end

# The name a task run's params belong to (`task_params_name`): its output, or for tracking the
# segmentation it writes into.
function _claim_run_output(fun::AbstractString, params::AbstractDict)::String
    p = Dict{String,Any}(String(k) => v for (k, v) in params)
    try task_params_name(String(fun), p) catch; "" end
end

# Every params blob for (image, value_name, kind), one per task fun, with where it came from:
#   "runLog" — the most recent run that wrote this name and finished "done": the RECORD of what made it;
#   "byName" — the form default banked under this name. Written at dispatch whatever the outcome
#              (`_remember_fun_params`), so it may be a failed or cancelled run's — used only when the
#              log has no finished run for the name, and reported as outcome-unrecorded. Its shape is
#              the form's, not the run's, so S1 never compares it with a run-log row (`_claim_same_source`);
#   "flat"   — the flat form default, ONLY when its run wrote this name (last request per task, so the
#              other population's params are gone — the S0 gap this reports).
function _claim_params_for(img::CciaImage, vn::AbstractString, kind::AbstractString)
    found = Dict{String,Tuple{Dict{String,Any},String}}()
    for e in read_run_log_history(img._dir)
        r = run_log_row(e)
        (startswith(r.fn, kind * ".") && !haskey(found, r.fn) && r.status == "done" && !r.legacy) || continue
        _claim_run_output(r.fn, r.params) == vn || continue
        hit = run_log_params_for_output(img._dir, r.fn, vn)
        isnothing(hit) || (found[r.fn] = (hit, "runLog"))
    end
    byname = get(img.meta, FUN_PARAMS_BY_NAME_META_KEY, nothing)
    if byname isa AbstractDict
        for (fun, per) in byname
            (startswith(string(fun), kind * ".") && !haskey(found, string(fun))) || continue
            hit = _fun_params_entry(per, String(vn))
            # a param added since reads as what the run ran with, as the form restores it
            isnothing(hit) || (found[string(fun)] = (_banked_as_ran(img._dir, string(fun), vn, hit), "byName"))
        end
    end
    flat = get(img.meta, FUN_PARAMS_META_KEY, nothing)
    if flat isa AbstractDict
        for (fun, p) in flat
            f = string(fun)
            (startswith(f, kind * ".") && !haskey(found, f) && p isa AbstractDict) || continue
            _claim_run_output(f, p) == vn &&
                (found[f] = (Dict{String,Any}(String(k) => v for (k, v) in p), "flat"))
        end
    end
    found
end

# The gates of `path` inside the segmentation's gating file — the leaf AND every parent gate above it,
# since a parent drawn differently changes which cells the leaf sees. Each flattened: kind, axes and
# transforms as keys, the drawn geometry (keys sorted) as one value. The leaf's keys are `gate.<k>`, a
# parent's `gate@<parent path>::<k>` (`_claim_gate_prefix`). Read through the one gating reader,
# read-only. `nothing` when the population isn't there; empty when nothing on the path has a gate.
_claim_gate_prefix(parent) = isnothing(parent) ? "gate." : "gate@" * parent * "::"
_claim_is_gate_key(k::AbstractString) = startswith(k, "gate.") || startswith(k, "gate@")
function _claim_gate_vars(img::CciaImage, vn::AbstractString, path::AbstractString)
    path == "/" && return Dict{String,Any}()
    m = try load_pop_tree(img._dir, vn; backfill_save = false) catch; return nothing end
    has_pop(m, path) || return nothing
    out = Dict{String,Any}()
    segs = split(path, "/"; keepempty = false)
    for i in eachindex(segs)
        p = "/" * join(segs[1:i], "/")
        has_pop(m, p) || continue
        _claim_gate_flatten!(out, pop_at(m, p).gate, i == length(segs) ? nothing : p)
    end
    out
end
function _claim_gate_flatten!(out::Dict{String,Any}, g, parent)
    isnothing(g) && return out
    pre = _claim_gate_prefix(parent)
    spec = gate_shape_spec(g)                   # a split gate's `group` is an id, not shape
    geo = ""
    for k in sort!(collect(keys(spec))); v = spec[k]
        ks = string(k)
        # kind, axes and transforms are compared as settings; everything else is the drawn shape
        if !(ks == "kind" || endswith(ks, "_channel") || endswith(ks, "_transform"))
            geo *= JSON3.write(v)
        else
            _claim_flatten!(out, pre * ks, v)
        end
    end
    # the drawn shape as a short digest: equal shapes compare equal, and evidence stays readable
    isempty(geo) || (out[pre * "geometry"] = bytes2hex(SHA.sha256(geo))[1:8])
    out
end

# ── preprocessing: what made the image a segmentation read ──────────────────────────────────────
# A segmentation reads an image VERSION (`valueName`: "default", "denoised", …); a cleanup task wrote
# that version from another one. The lineage is followed through the run log and the task specs, not
# task names: a run's image inputs are its image-version pickers (`_history_leaves`: a
# `valueNameSelection` that reads no label set or other namespace), and what it wrote is
# `_history_output` (a named output, else the spec's fixed `outputValueName`). An import is the root.

# The image versions a run read.
function _claim_image_inputs(fn::AbstractString, params::AbstractDict)::Vector{String}
    lv = _history_leaves(String(fn))
    lv === nothing && return String[]
    out = String[]
    for (k, l) in lv
        (l.writes || !isempty(l.ns) || l.type != "valueNameSelection") && continue
        v = get(params, something(_stored_key(k, l.former, params), k), nothing)
        (v isa AbstractString && !isempty(v)) && push!(out, String(v))
    end
    sort!(unique!(out))
end

# The newest finished run on or before `ceiling` (ISO; "" = any time) that wrote image version `v`:
# `(fn, params, at)`, `:root` when an import wrote it, `nothing` when the log has no such run.
function _claim_version_producer(entries, v::AbstractString, ceiling::AbstractString)
    for e in Iterators.reverse(entries)
        r = run_log_row(e)
        (r.status == "done" && !r.legacy) || continue
        (isempty(ceiling) || r.at <= ceiling) || continue
        lv = _history_leaves(r.fn)
        lv === nothing && continue
        _history_output(r.fn, r.params, lv) == (String(v), "") || continue
        # a fixed `default` output is a NEW image's or a file, never this image's (as in `run_replaces`)
        v == VERSIONED_DEFAULT_VAL && task_fixed_output(r.fn) == VERSIONED_DEFAULT_VAL && continue
        # params as the run ran them: a param added since reads as its `absentDefault`
        return startswith(r.fn, "importImages.") ? :root : (r.fn, run_params_as_ran(r.fn, r.params), r.at)
    end
    nothing
end

# The tasks behind each source key of `derived_sources`: which runs in the source image's log can have
# made this image.
const _CLAIM_DERIVING_TASKS = (
    "crop_source_uid" => ("editImages.cropImage", "editImages.splitTissues"), "copy_source_uid" => ("editImages.copyImage",),
    "bin_source_uid" => ("editImages.bin",), "zproj_source_uid" => ("editImages.zProject",),
    "tproj_source_uid" => ("editImages.tProject",), "resampleZ_source_uid" => ("editImages.resampleZ",),
    "register_source_uids" => ("editImages.register",))

# One lineage: its cleanup runs `(step, params)`, upstream first (a step is the task's name, plus the
# cycles it was done on), and the versions not on record.
const _ClaimRun = Tuple{String,Dict{String,Any}}
const _ClaimLineage = @NamedTuple{runs::Vector{_ClaimRun}, unrecorded::Vector{String}}

# Params without the ones that name inputs and outputs: what two runs of one task are compared by.
_claim_settings(p::AbstractDict) = filter(kv -> !occursin(_CLAIM_NAME_KEY, String(kv.first)), p)

# What was done to the pixels of `img`'s `default` before `img` was made from them: the lineage of each
# source version (`derived_sources`) in ITS image, as it was when `img` was made. The source's log says
# when a run of the making task read that version, not which image that run made. So every such run
# before `img` was in use (`ceiling`, or its own first logged run) is a candidate, and when they lead
# to different cleanup the version is unrecorded rather than guessed. So is one whose image is gone.
function _claim_source_lineage(img::CciaImage, entries, ceiling::AbstractString, path::Vector{String})::_ClaimLineage
    out = (runs = _ClaimRun[], unrecorded = String[])
    makers = String[f for (k, fs) in _CLAIM_DERIVING_TASKS if haskey(img.meta, k) for f in fs]
    used = filter(!isempty, String[ceiling; [run_log_row(e).at for e in entries]])
    lim = isempty(used) ? "" : minimum(used)
    lineages = _ClaimLineage[]      # one per source, in cycle order
    unknown(ref) = (runs = _ClaimRun[], unrecorded = String[ref])
    for ds in derived_sources(img.meta)
        ref = ds.uid * "/" * ds.value_name
        dir = obj_meta_dir(img_project_dir(img), ds.uid)
        src = (ds.uid in path || !isfile(state_file(dir))) ? nothing : try _load_image(dir) catch; nothing end
        src === nothing && (push!(lineages, unknown(ref)); continue)
        log = read_run_log_history(dir)
        whens = String[]
        for r in Iterators.map(run_log_row, log)
            (r.fn in makers && r.status == "done" && (isempty(lim) || r.at <= lim)) || continue
            read = _claim_image_inputs(r.fn, r.params)      # none named: it read `default`
            (isempty(read) ? ds.value_name == VERSIONED_DEFAULT_VAL : ds.value_name in read) && push!(whens, r.at)
        end
        isempty(whens) && push!(whens, lim)
        # runs that read the same make of the version share one lineage: walk it once, from the newest
        unique!(w -> _claim_version_producer(log, ds.value_name, w), sort!(whens; rev = true))
        found = unique!([_claim_lineage(src, [ds.value_name], w, path) for w in whens])
        push!(lineages, length(found) == 1 ? only(found) : unknown(ref))
    end
    # Cycles of a registration all cleaned the same way read as one lineage. Otherwise each step names
    # the cycles it was done on, so a cycle with no cleanup shows too.
    treatment(l) = ([(fn, _claim_settings(p)) for (fn, p) in l.runs], l.unrecorded)
    kinds = unique(treatment.(lineages))
    for k in kinds
        cycles = findall(l -> isequal(treatment(l), k), lineages)
        l = lineages[first(cycles)]
        on = length(kinds) == 1 ? "" : " (cycle$(length(cycles) == 1 ? "" : "s") $(join(cycles, ", ")))"
        append!(out.runs, _ClaimRun[(fn * on, p) for (fn, p) in l.runs])
        append!(out.unrecorded, l.unrecorded)
    end
    out
end

# The lineage of `inputs`, versions of `img`. `path`: the images already walked, so a loop ends.
function _claim_lineage(img::CciaImage, inputs::AbstractVector, ceiling::AbstractString, path::Vector{String})::_ClaimLineage
    entries = read_run_log_history(img._dir)   # archive included: an old cleanup still made the version
    out = (runs = _ClaimRun[], unrecorded = String[])
    seen = Set{String}(); mine = Set{String}()
    walk(v, lim) = begin
        v in seen && return
        push!(seen, v)
        hit = _claim_version_producer(entries, v, lim)
        if hit === nothing
            v == VERSIONED_DEFAULT_VAL || (push!(out.unrecorded, v); return)
            src = _claim_source_lineage(img, entries, lim, vcat(path, img.uid))
            append!(out.runs, src.runs); append!(out.unrecorded, src.unrecorded)
        elseif hit !== :root
            fn, p, at = hit
            foreach(u -> walk(u, at), _claim_image_inputs(fn, p))
            fn in mine || (push!(mine, fn); push!(out.runs, (fn, p)))
        end
        nothing
    end
    foreach(v -> walk(String(v), String(ceiling)), inputs)
    out
end

"""
    claim_preprocessing(img, inputs; ceiling = "") -> (; steps, params, unrecorded)

Walk back from the image versions a segmentation read (`inputs`) through the run log, and on into the
image this one was cropped, copied, binned, projected, resampled or registered from: `steps` the
producing task funs, upstream first; `params` each step's run-log params by step; `unrecorded` the
versions whose making is not on record (a record gap): no finished run in the log wrote it, its image
is gone, or it was re-made and the log can't say which make was used. A task run again on a derived
image is a step of its own, `<fun> (2)`; one done on only some cycles of a registration names them,
`<fun> (cycle 1)`. `ceiling` (ISO) skips runs after the consumer ran — a cleanup
re-run since is not what it read. Read-only.
"""
function claim_preprocessing(img::CciaImage, inputs::AbstractVector; ceiling::AbstractString = "")
    lin = _claim_lineage(img, inputs, ceiling, String[])
    steps = String[]; params = Dict{String,Dict{String,Any}}(); n = Dict{String,Int}()
    for (fn, p) in lin.runs
        n[fn] = get(n, fn, 0) + 1
        step = n[fn] == 1 ? fn : "$fn ($(n[fn]))"
        push!(steps, step); params[step] = p
    end
    (; steps, params, unrecorded = sort!(unique!(lin.unrecorded)))
end

# When the run that made `vn` ran (the newest finished one), or "" — the ceiling for its lineage.
function _claim_run_at(img::CciaImage, fn::AbstractString, vn::AbstractString)::String
    for e in Iterators.reverse(read_run_log_history(img._dir))
        r = run_log_row(e)
        (r.fn == fn && r.status == "done" && !r.legacy && _claim_run_output(r.fn, r.params) == vn) && return r.at
    end
    ""
end

# How many spatial axes a label set was measured in (2 or 3), from the centroid axes its table names
# (`centroid_columns`), or `nothing` when that can't be read. Area is pixels in 2D, voxels in 3D.
function _claim_measure_dims(path::AbstractString)
    isfile(path) || return nothing
    n = try length(centroid_columns(label_props(path))) catch; 0 end
    n in (2, 3) ? n : nothing
end

"""
    claim_record_table(scope::ClaimScope) -> Vector{Dict{String,Any}}

One row per (image, population) over EVERY image in the set. Each row: `image`, `pop`, `valueName`,
`included`, `hasData`, `unit` (the replicate: its attributes' values, `" × "`-joined), `paramsSource` (`kind => fun => source`;
kind `preprocessing` for the cleanup steps behind the image the segmentation read, `claim_preprocessing`),
`preprocessingUnrecorded` (image versions behind it whose making is not on record) and `vars` — the processing
variables as flat keys (`meta.*`, `params.<fun>.*`, `preprocessing`, `gate.*` and a parent gate's
`gate@<path>::*`, `motionDims` for tracking measures, else `measureDims`), and `segQc` (the findings
segmentation QC banked for this name, `_claim_seg_qc`). Read-only.
"""
function claim_record_table(scope::ClaimScope)::Vector{Dict{String,Any}}
    rows = Dict{String,Any}[]
    for img in images(scope.set), pop in scope.populations
        vn = _claim_pop_value_name(pop)
        table = _claim_reads_tracks(scope.measure) ? img_track_props_path(img, vn) : img_label_props_path(img, vn)
        vars = _claim_meta_vars(img.meta)
        sources = Dict{String,Any}()
        addparams!(fun, p) = for (k, v) in _claim_flatten!(Dict{String,Any}(), "params." * fun, p)
            (occursin(_CLAIM_NAME_KEY, k) || is_bookkeeping_param(k)) || (vars[k] = v)
        end
        inputs = Dict{String,String}()      # image version read => when the reading run ran ("" = unknown)
        for kind in _claim_kinds(scope.measure)
            found = _claim_params_for(img, vn, kind)
            sources[kind] = Dict{String,Any}(f => s for (f, (_, s)) in found)
            for (fun, (p, s)) in found
                addparams!(fun, p)
                at = s == "runLog" ? _claim_run_at(img, fun, vn) : ""
                for v in _claim_image_inputs(fun, p)
                    inputs[v] = max(get(inputs, v, ""), at)
                end
            end
        end
        # the cleanup steps that made the image the segmentation read, compared like its own params;
        # `preprocessing` names the chain so an image with none differs from one with some
        unrecorded = String[]
        if !isempty(inputs)
            steps = String[]; pre = Dict{String,Any}()
            for (v, at) in sort!(collect(inputs))
                lin = claim_preprocessing(img, [v]; ceiling = at)
                append!(unrecorded, lin.unrecorded)
                for fn in lin.steps
                    fn in steps || push!(steps, fn)
                    haskey(pre, fn) || (pre[fn] = "runLog"; addparams!(fn, lin.params[fn]))
                end
            end
            sources["preprocessing"] = pre
            isempty(unrecorded) && (vars["preprocessing"] = isempty(steps) ? "none" : join(steps, " → "))
        end
        seg_qc = _claim_seg_qc(img, vn, keys(get(sources, "segment", Dict{String,Any}())))
        gate = _claim_gate_vars(img, vn, _claim_pop_gate_path(pop))
        isnothing(gate) || merge!(vars, gate)
        if _claim_needs_tracking(scope.measure)
            doc = read_qc(img, "tracking.track_measures", vn)
            m = isnothing(doc) ? nothing : get(doc, :metrics, nothing)
            d = m isa AbstractDict ? get(m, :motionDims, nothing) : nothing
            isnothing(d) || (vars["motionDims"] = d)
        else
            d = _claim_measure_dims(img_label_props_path(img, vn))
            isnothing(d) || (vars["measureDims"] = d)
        end
        # calibration problems, from the one metadata checker (qc.jl), as `field => [codes]`
        calib = Dict{String,Any}()
        for f in metadata_qc_findings(img.meta)
            push!(get!(calib, f["detail"]["field"], String[]), f["code"])
        end
        group = isempty(scope.group_attrs) ? "" : _claim_unit_of(img, scope.group_attrs)
        push!(rows, Dict{String,Any}(
            "image" => img.uid, "pop" => pop, "valueName" => vn, "included" => image_included(img),
            "group" => group, "cmp" => _claim_cmp(scope, pop, group),
            "calibration" => calib, "segQc" => seg_qc,
            "hasData" => isfile(table), "hasGate" => !isnothing(gate),
            "unit" => isempty(scope.unit_attrs) ? "" : _claim_unit_of(img, scope.unit_attrs),
            "paramsSource" => sources, "preprocessingUnrecorded" => sort!(unique!(unrecorded)), "vars" => vars))
    end
    _claim_fill_axis_units!(rows)
end

# The findings segmentation QC banked for (image, name) — `{code, level, short}` per finding, from each
# segment task that made it (`qc/segment.jl`: no cells, diameter mismatch, fragments, merges, seams,
# unstable counts). The checks read the values through these, not by re-measuring. A composite's QC is
# banked under the step that segments (`segment.cellposeMeasure` → `segment.cellpose`), so every declared
# step is read — not `cohort_parts`, which keeps only steps with cohort metrics and drops `segment.ridges`.
function _claim_seg_qc(img::CciaImage, vn::AbstractString, funs)::Vector{Dict{String,Any}}
    out = Dict{String,Any}[]
    banked = String[]
    for f in funs, g in vcat(String(f), get(COHORT_COMPOSITE_STEPS, String(f), String[]))
        g in banked || push!(banked, g)
    end
    for fun in sort!(banked)
        doc = read_qc(img, fun, vn)
        isnothing(doc) && continue
        for f in get(doc, :findings, ())
            code = string(get(f, :code, ""))
            (startswith(code, "seg.") || startswith(code, "segment.")) || continue
            push!(out, Dict{String,Any}("code" => code, "level" => string(get(f, :level, "info")),
                                        "short" => string(get(f, :short, code))))
        end
    end
    out
end

# Calibration as S1 compares it: lengths in µm, the frame interval in s. The import keeps the source's
# own unit (reader.jl), so one set can hold 40 nm and 0.04 µm — the same pixel size. A unit with no
# known factor keeps its raw value and its own name, so S1 names the unit difference instead.
function _claim_meta_vars(meta)::Dict{String,Any}
    vars = Dict{String,Any}()
    factor(k) = k == "TimeIncrement" ? time_unit_seconds(get(meta, "TimeIncrementUnit", nothing)) :
                startswith(k, "PhysicalSize") ? length_unit_um(_meta_axis_length_unit(meta, k[end:end])) : 1.0
    for k in _CLAIM_META_NUMERIC
        v = get(meta, k, nothing)
        v isa Real && (vars["meta." * k] = Float64(v) * something(factor(k), 1.0))
    end
    for k in _CLAIM_META_UNITS
        v = get(meta, k, nothing)
        isnothing(v) && continue
        known = !isnothing(_unit_key(v)) &&
                !isnothing(k == "TimeIncrementUnit" ? time_unit_seconds(v) : length_unit_um(v))
        vars["meta." * k] = known ? (k == "TimeIncrementUnit" ? "s" : "µm") : string(v)
    end
    vars
end

# An axis the import couldn't convert keeps its own unit (`AXIS_UNIT_META_KEYS`); every other image's
# value for that axis is in its shared `PhysicalSizeUnit`. Once any image has one, say so for every
# image recording that axis, so S1 compares the units rather than two numbers in different units.
function _claim_fill_axis_units!(rows)
    for k in AXIS_UNIT_META_KEYS
        uk = "meta." * k
        any(r -> haskey(r["vars"], uk), rows) || continue
        axis_key = "meta." * replace(k, r"Unit$" => "")
        for r in rows
            v = r["vars"]
            (!haskey(v, uk) && haskey(v, axis_key) && haskey(v, "meta.PhysicalSizeUnit")) &&
                (v[uk] = v["meta.PhysicalSizeUnit"])
        end
    end
    rows
end

# ── the rules (pure) ─────────────────────────────────────────────────────────────────────────────

_claim_detail(stage, evidence) = Dict{String,Any}("stage" => stage, "provenance" => "inferred", "evidence" => evidence)
_claim_imgs(rows) = sort!(unique(String[r["image"] for r in rows]))
_claim_imgs_union(xs) = sort!(unique(reduce(vcat, [x["images"] for x in xs]; init = String[])))
# A processing variable as a finding names it: what it is, not its key (`meta.PhysicalSizeX` → "Pixel
# size (x)", `params.segment.cellposeMeasure.models.0.cellDiameter` → "cellposeMeasure: models.0.cellDiameter").
# Evidence keeps the key.
const _CLAIM_VARIABLE_LABEL = Dict(
    "meta.TimeIncrement" => "Frame interval", "meta.TimeIncrementUnit" => "Frame interval unit",
    "meta.PhysicalSizeX" => "Pixel size (x)", "meta.PhysicalSizeY" => "Pixel size (y)",
    "meta.PhysicalSizeZ" => "Z step", "meta.PhysicalSizeUnit" => "Pixel size unit", "meta.SizeZ" => "Number of z slices",
    "meta.PhysicalSizeXUnit" => "Pixel size unit (x)", "meta.PhysicalSizeYUnit" => "Pixel size unit (y)",
    "meta.PhysicalSizeZUnit" => "Z step unit",
    "gate.geometry" => "Gate shape", "motionDims" => "Track dimensions (2D/3D)",
    "measureDims" => "Measured dimensions (2D/3D)", "preprocessing" => "Preprocessing steps")
# The variables that say whether a population was measured in 2D or 3D — compared within an image by
# `_claim_s1_dims`, so S1b leaves them out.
const _CLAIM_DIMS_KEYS = ("motionDims", "measureDims")
function _claim_variable_label(k::AbstractString)
    haskey(_CLAIM_VARIABLE_LABEL, k) && return _CLAIM_VARIABLE_LABEL[k]
    startswith(k, "gate.") && return "Gate " * replace(k[6:end], "_" => " ")
    # a parent gate: `gate@/qc::geometry` → "Parent gate /qc: geometry"
    m = match(r"^gate@(.*)::(.*)$", k)
    isnothing(m) || return string("Parent gate ", m[1], ": ", m[2] == "geometry" ? "shape" : replace(m[2], "_" => " "))
    fun = _claim_param_fun(k)
    fun === nothing && return String(k)
    # the task, then the setting's path inside its params — one label per key, so two settings that
    # share a leaf name (models.0 / models.1 cellDiameter) stay two findings
    string(last(split(fun, ".")), ": ", k[length("params." * fun * ".")+1:end])
end
# Images as a finding names them: up to three by name, else a count.
_claim_imgs_text(imgs) = length(imgs) <= 3 ? join(imgs, ", ") : string(length(imgs), " images")
# A population as a finding names it: its segmentation when that tells the compared ones apart (`B`),
# else the whole path.
function _claim_pop_label(pop, scope)
    vns = [_claim_pop_value_name(p) for p in scope.populations]
    vn = _claim_pop_value_name(pop)
    count(==(vn), vns) == 1 ? vn : String(pop)
end

# Most common value, the images holding each value, and whether the mode is a tie.
function _claim_value_groups(vals::AbstractDict)
    groups = Dict{String,Vector{String}}()
    for (img, v) in vals
        push!(get!(groups, string(v), String[]), img)
    end
    foreach(sort!, values(groups))
    counts = sort!(collect(groups); by = kv -> (-length(kv[2]), kv[1]))
    tie = length(counts) > 1 && length(counts[1][2]) == length(counts[2][2])
    (groups = Dict(k => v for (k, v) in counts), mode = counts[1][1], tie = tie)
end

# S0 — can the record say what was done?
function _claim_s0(rows, scope)
    findings = Any[]
    by_img = Dict{String,Vector{Dict{String,Any}}}()
    for r in rows; push!(get!(by_img, r["image"], Dict{String,Any}[]), r); end

    excl = _claim_imgs(filter(r -> !r["included"], rows))
    isempty(excl) || push!(findings, qc_finding("warn", "claim.image_excluded"; n = length(excl), imgs = _claim_imgs_text(excl),
        detail = _claim_detail("S0", Dict{String,Any}("images" => excl))))

    for pop in scope.populations
        nodata = _claim_imgs(filter(r -> r["pop"] == pop && !r["hasData"], rows))
        isempty(nodata) || push!(findings, qc_finding("warn", "claim.no_data"; pop = _claim_pop_label(pop, scope),
            n = length(nodata), imgs = _claim_imgs_text(nodata),
            detail = _claim_detail("S0", Dict{String,Any}("pop" => pop, "images" => nodata,
                "excluded" => filter(i -> i in excl, nodata), "measure" => scope.measure))))
    end

    if !isempty(scope.unit_attrs)
        blank = _claim_imgs(filter(r -> isempty(r["unit"]), rows))
        isempty(blank) || push!(findings, qc_finding("warn", "claim.unit_blank"; attr = _claim_unit_label(scope),
            n = length(blank), imgs = _claim_imgs_text(blank), detail = _claim_detail("S0", Dict{String,Any}("attrs" => scope.unit_attrs,
                "images" => blank, "excluded" => filter(i -> i in excl, blank)))))
    end

    if !isempty(scope.group_attrs)
        blank = _claim_imgs(filter(r -> isempty(get(r, "group", "")), rows))
        isempty(blank) || push!(findings, qc_finding("warn", "claim.group_blank"; attr = _claim_group_label(scope),
            n = length(blank), imgs = _claim_imgs_text(blank), detail = _claim_detail("S0", Dict{String,Any}("attrs" => scope.group_attrs,
                "images" => blank, "excluded" => filter(i -> i in excl, blank)))))
    end

    # params: only where the claim has data — an image with no output has nothing to have params for.
    # One fact for every (population, step) gap, not one per pair: "B tracking (5 images), T segment (6 images)".
    missing = Dict{String,Any}[]; flat = Dict{String,Any}[]; unrec = Dict{String,Any}[]
    for pop in scope.populations, kind in _claim_kinds(scope.measure)
        rs = filter(r -> r["pop"] == pop && r["hasData"], rows)
        src(r) = values(r["paramsSource"][kind])
        m = _claim_imgs(filter(r -> isempty(r["paramsSource"][kind]), rs))
        f = _claim_imgs(filter(r -> !isempty(r["paramsSource"][kind]) && all(==("flat"), src(r)), rs))
        # a form default stood in for the record (no finished run in the log): outcome unknown. These
        # are the images S1 leaves out wherever another image has the run-log record.
        u = _claim_imgs(filter(r -> any(!=("runLog"), src(r)) && !all(==("flat"), src(r)), rs))
        isempty(m) || push!(missing, Dict{String,Any}("pop" => pop, "kind" => kind, "images" => m))
        isempty(f) || push!(flat, Dict{String,Any}("pop" => pop, "kind" => kind, "images" => f))
        isempty(u) || push!(unrec, Dict{String,Any}("pop" => pop, "kind" => kind, "images" => u))
    end
    # an image version the segmentation read that no finished run in the log made
    for pop in scope.populations
        p = _claim_imgs(filter(r -> r["pop"] == pop && r["hasData"] && !isempty(get(r, "preprocessingUnrecorded", ())), rows))
        isempty(p) || push!(missing, Dict{String,Any}("pop" => pop, "kind" => "preprocessing", "images" => p))
    end
    gaps(xs) = join((string(_claim_pop_label(x["pop"], scope), " ", x["kind"], " (", _claim_imgs_text(x["images"]), ")") for x in xs), ", ")
    isempty(unrec) || push!(findings, qc_finding("info", "claim.params_outcome_unrecorded"; what = gaps(unrec),
        detail = _claim_detail("S0", Dict{String,Any}("gaps" => unrec, "images" => _claim_imgs_union(unrec)))))
    isempty(missing) || push!(findings, qc_finding("warn", "claim.params_not_recorded"; what = gaps(missing),
        detail = _claim_detail("S0", Dict{String,Any}("gaps" => missing, "images" => _claim_imgs_union(missing)))))
    isempty(flat) || push!(findings, qc_finding("info", "claim.params_last_run_only"; what = gaps(flat),
        detail = _claim_detail("S0", Dict{String,Any}("gaps" => flat, "images" => _claim_imgs_union(flat)))))

    # segmentation QC flagged images the claim runs on: the one check that reads the measured values.
    # Its level is the QC's own, so an uncalibrated size band stays `info` here too.
    flagged = Dict{String,Vector{String}}(); lvl = "info"
    for r in rows
        (r["included"] && r["hasData"]) || continue
        for q in get(r, "segQc", ())
            v = get!(flagged, r["image"], String[])
            s = string(_claim_pop_label(r["pop"], scope), ": ", q["short"])
            s in v || push!(v, s)
            q["level"] == "warn" && (lvl = "warn")
        end
    end
    isempty(flagged) || push!(findings, qc_finding(lvl, "claim.seg_qc"; n = length(flagged),
        imgs = _claim_imgs_text(sort!(collect(keys(flagged)))),
        detail = _claim_detail("S0", Dict{String,Any}("images" => sort!(collect(keys(flagged))), "byImage" => flagged))))

    if _claim_needs_tracking(scope.measure)
        for pop in scope.populations
            nodims = _claim_imgs(filter(r -> r["pop"] == pop && r["hasData"] && !haskey(r["vars"], "motionDims"), rows))
            isempty(nodims) || push!(findings, qc_finding("warn", "claim.dims_not_recorded"; pop = _claim_pop_label(pop, scope),
                n = length(nodims), imgs = _claim_imgs_text(nodims), detail = _claim_detail("S0", Dict{String,Any}("pop" => pop, "images" => nodims))))
        end
    end
    findings
end

# The rows S1 compares params on: if ANY row in a comparison has the run-log record for a task fun,
# rows that only have a form default (`byName` / `flat`) lose that fun's `params.*` keys. The two are
# different shapes (the log holds `run_task`'s resolved params, the form blob what the form sent), so
# comparing them invents differences or hides real ones; S0 already names those rows as a gap. When no
# row has the record, the form defaults are compared among themselves — one source, one shape.
# `per_pop`: S1a compares within one population, so the rule is per (population, fun) — B having the
# record must not strip T's rows when every T row reads the same fallback. S1b compares populations
# with each other, so there it is per fun across all of them.
function _claim_same_source(rows; per_pop::Bool)
    src(r) = merge(Dict{String,String}(), values(r["paramsSource"])...)
    key(r, f) = per_pop ? (r["pop"], f) : ("", f)
    logged = Set{Tuple{String,String}}()
    for r in rows, (f, s) in src(r)
        s == "runLog" && push!(logged, key(r, f))
    end
    map(rows) do r
        drop = [f for (f, s) in src(r) if s != "runLog" && key(r, f) in logged]
        isempty(drop) && return r
        vars = filter(kv -> !any(f -> startswith(kv.first, "params." * f * "."), drop), r["vars"])
        merge(r, Dict{String,Any}("vars" => vars))
    end
end

# `params.<fun>.<setting>` → `<fun>` (task names carry one dot: `segment.cellposeMeasure`).
function _claim_param_fun(k::AbstractString)
    parts = split(k, ".")
    (length(parts) >= 4 && parts[1] == "params") ? join(parts[2:3], ".") : nothing
end
_claim_has_fun(r, fun) = any(k -> startswith(k, "params." * fun * "."), keys(r["vars"]))

# S1a — across images, one population at a time.
function _claim_s1_across(rows, scope)
    findings = Any[]
    for pop in scope.populations
        rs = filter(r -> r["pop"] == pop, rows)
        length(rs) < 2 && continue
        keys_all = sort!(unique(reduce(vcat, [collect(keys(r["vars"])) for r in rs]; init = String[])))
        for k in keys_all
            vals = Dict{String,Any}(r["image"] => r["vars"][k] for r in rs if haskey(r["vars"], k))
            # a setting one image's run has and another's run of the SAME task lacks is a difference
            # (a re-run with another version's params), not a gap
            fun = _claim_param_fun(k)
            if !isnothing(fun)
                for r in rs
                    (!haskey(vals, r["image"]) && _claim_has_fun(r, fun)) && (vals[r["image"]] = "(not set)")
                end
            end
            length(vals) < 2 && continue
            nums = collect(values(vals))
            if startswith(k, "meta.") && all(v -> v isa Real, nums)
                lo, hi = extrema(Float64.(nums))
                hi == lo && continue
                rel = (hi - lo) / max(abs(hi), eps())
                ev = Dict{String,Any}("pop" => pop, "variable" => k, "values" => vals, "relDiff" => round(rel; digits = 4))
                if rel <= CLAIM_REL_TOLERANCE
                    push!(findings, qc_finding("info", "claim.within_tolerance"; variable = _claim_variable_label(k),
                        detail = merge(_claim_detail("S1", ev), Dict{String,Any}("display" => true))))
                else
                    push!(findings, qc_finding("warn", "claim.differs_across_images"; variable = _claim_variable_label(k),
                        pop = _claim_pop_label(pop, scope), detail = _claim_detail("S1", ev)))
                end
                continue
            end
            g = _claim_value_groups(vals)
            length(g.groups) == 1 && continue
            all_distinct = all(v -> length(v) == 1, values(g.groups))
            ev = Dict{String,Any}("pop" => pop, "variable" => k, "byValue" => g.groups)
            if all_distinct || g.tie
                ev["split"] = true
            else
                ev["mode"] = g.mode
                ev["images"] = sort!(reduce(vcat, [v for (val, v) in g.groups if val != g.mode]; init = String[]))
            end
            # a gate is drawn per image, so a different shape is a judgement to check, not a setting to re-run
            push!(findings, qc_finding("warn", _claim_is_gate_key(k) ? "claim.gate_differs" : "claim.differs_across_images";
                variable = _claim_variable_label(k), pop = _claim_pop_label(pop, scope), detail = _claim_detail("S1", ev)))
        end
    end
    findings
end

# S1b — between the compared groups (the populations, or groups of images by an attribute): where does a
# processing variable differ, image by image, and does it split the groups perfectly? Image by image
# only where an image is in every group (populations); an attribute puts each image in one group, so
# there only the split is checked.
function _claim_s1_between(rows, scope)
    findings = Any[]
    not_compared = String[]
    gs = _claim_compared(rows)
    length(gs) < 2 && return findings, not_compared
    imgs = _claim_imgs(rows)
    keys_all = sort!(unique(reduce(vcat, [collect(keys(r["vars"])) for r in rows]; init = String[])))
    for k in keys_all
        (_claim_is_gate_key(k) || k in _CLAIM_DIMS_KEYS || occursin(_CLAIM_PER_POP_KEY, k)) && continue
        # the key as one group's params name it: params.<fun>.* is shared across groups by fun
        per_g = Dict(g => Dict{String,String}() for g in gs)
        for r in rows
            g = _claim_cmp_of(r)
            (isempty(g) || !haskey(r["vars"], k)) && continue
            per_g[g][r["image"]] = string(r["vars"][k])
        end
        present = filter(g -> !isempty(per_g[g]), gs)
        if length(present) < length(gs)
            length(present) >= 1 && push!(not_compared, k)
            continue
        end
        within = String[]
        for img in imgs
            vs = [per_g[g][img] for g in gs if haskey(per_g[g], img)]
            length(vs) == length(gs) && length(unique(vs)) > 1 && push!(within, img)
        end
        sets = [Set(values(per_g[g])) for g in gs]
        disjoint = all(isempty(intersect(sets[i], sets[j])) for i in eachindex(sets) for j in eachindex(sets) if i < j)
        (isempty(within) && !disjoint) && continue
        ev = Dict{String,Any}("variable" => k, "byPop" => per_g, "imagesDiffering" => within,
                              "separable" => !disjoint)
        if disjoint
            push!(findings, qc_finding("warn", "claim.confounded"; variable = _claim_variable_label(k), detail = _claim_detail("S1", ev)))
        else
            push!(findings, qc_finding("warn", "claim.differs_between_groups"; variable = _claim_variable_label(k),
                n = length(within), imgs = _claim_imgs_text(within), detail = _claim_detail("S1", ev)))
        end
    end
    append!(findings, _claim_group_confounded(rows, scope))
    findings, not_compared
end

# S1b — an attribute every value of which falls in one compared group (panel A imaged in November, B in
# December: Date), so a difference between the groups can't be told apart from it. The rule the design
# grid uses (`_design_confounded`), over the claim's own groups and images; the claim's replicate is the
# innermost level, nested in its group by design.
function _claim_group_confounded(rows, scope)
    isempty(scope.group_attrs) && return Any[]
    uids = Set(String[r["image"] for r in rows if !isempty(_claim_cmp_of(r))])
    imgs = [i for i in images(scope.set) if i.uid in uids]
    d = ExperimentDesign(group = scope.group_attrs, parents = scope.unit_attrs)
    Any[qc_finding("warn", "claim.group_confounded"; group = _claim_group_label(scope), attr = a,
            detail = _claim_detail("S1", Dict{String,Any}("group" => scope.group_attrs, "attr" => a)))
        for a in experiment_design_grid(imgs, d)["confounded"]]
end

# S1 — were the compared populations measured in the same number of dimensions, image by image? A
# 2D area is pixels, a 3D one voxels; a 2D speed ignores z. One fact for every image where they differ.
function _claim_s1_dims(rows, scope)
    k = _claim_needs_tracking(scope.measure) ? "motionDims" : "measureDims"
    byimg = Dict{String,Dict{String,Any}}()
    for r in rows
        haskey(r["vars"], k) && (get!(byimg, r["image"], Dict{String,Any}())[r["pop"]] = r["vars"][k])
    end
    # only images where every compared population has its dims on record
    full = filter(kv -> length(kv[2]) == length(scope.populations), byimg)
    isempty(full) && return nothing
    differ = sort!([img for (img, d) in full if length(unique(string.(values(d)))) > 1])
    isempty(differ) && return Any[]
    Any[qc_finding("warn", "claim.dims_differ"; variable = _claim_variable_label(k),
        n = length(differ), imgs = _claim_imgs_text(differ),
        detail = _claim_detail("S1", Dict{String,Any}("variable" => k, "images" => differ,
            "everyImage" => length(differ) == length(full),
            "byImage" => Dict(img => full[img] for img in differ))))]
end

# S2 — is the claim built the way the field expects? Counts only; no test is run.

# The smallest two-sided p an exact rank test can reach with this many units: paired (signed-rank,
# every unit has both groups) 2/2^n; unpaired (Mann–Whitney, disjoint units) 2/C(n1+n2, n1). A
# design whose floor is above 0.05 can't show a difference per unit, whatever the data.
claim_min_p_paired(n::Integer) = n < 1 ? 1.0 : min(1.0, 2 / 2.0^n)
claim_min_p_unpaired(n1::Integer, n2::Integer) =
    (n1 < 1 || n2 < 1) ? 1.0 : Float64(min(1, 2 / binomial(big(n1 + n2), big(n1))))
const CLAIM_ALPHA = 0.05

# Measures read in physical units: tracks need space AND time; shape measures need space. Anything
# else (intensities, counts, ids) is calibration-free.
const _CLAIM_SPATIAL_MEASURE = r"(?i)(area|volume|surface|length|axis|diameter|perimeter|extent|distance|displacement|speed|velocity)"
function _claim_calibration_fields(measure::AbstractString)
    _claim_needs_tracking(measure) && return ("x", "y", "z", "t")
    occursin(_CLAIM_SPATIAL_MEASURE, measure) ? ("x", "y", "z") : ()
end

function _claim_s2(rows, scope)
    findings = Any[]
    used = filter(r -> r["included"] && r["hasData"], rows)
    isempty(used) && return findings

    # the statistical unit
    if isempty(scope.unit_attrs)
        push!(findings, qc_finding("warn", "claim.no_unit";
            detail = _claim_detail("S2", Dict{String,Any}("images" => _claim_imgs(used)))))
    else
        attr = _claim_unit_label(scope)
        gs = _claim_compared(used)
        units = Dict(g => Set(String[r["unit"] for r in used if _claim_cmp_of(r) == g && !isempty(r["unit"])])
                     for g in gs)
        imgs_per_unit = Dict{String,Vector{String}}()
        for r in used
            isempty(r["unit"]) && continue
            v = get!(imgs_per_unit, r["unit"], String[])
            r["image"] in v || push!(v, r["image"])
        end
        foreach(sort!, values(imgs_per_unit))
        ev = Dict{String,Any}("attrs" => scope.unit_attrs, "byPop" => Dict(p => sort!(collect(u)) for (p, u) in units),
                              "imagesPerUnit" => imgs_per_unit)
        partial = nothing
        if length(gs) >= 2
            # the design grid's rule (`replicate_pairing`): paired only when every replicate holds every
            # group. A partial overlap is tested on the replicates that hold every group, and said so.
            kind, shared = replicate_pairing(units)
            if kind == :unpaired
                # more than two groups: the floor of the weakest pairwise comparison, the two smallest
                ns = sort!([length(units[g]) for g in gs])
                ev["design"] = "unpaired"; ev["minP"] = claim_min_p_unpaired(ns[1], ns[2]); n = ns[1]
            else
                ev["design"] = kind == :partial ? "partly paired" : "paired"; n = length(shared)
                ev["minP"] = claim_min_p_paired(n)
                kind == :partial && (partial = (n, length(reduce(union, values(units)))))
            end
        elseif length(gs) == 1
            n = length(only(values(units)))
            ev["design"] = "one group"; ev["minP"] = claim_min_p_paired(n)
        else
            n = 0; ev["design"] = "no group"; ev["minP"] = 1.0
        end
        ev["n"] = n
        pmin = round(ev["minP"]; sigdigits = 3)
        if all(isempty, values(units))
            # no unit filled in where the claim has data — S0's `claim.unit_blank` already says so
        elseif ev["minP"] > CLAIM_ALPHA
            push!(findings, qc_finding("warn", "claim.few_units"; attr = attr, n = n, p = pmin,
                detail = _claim_detail("S2", ev)))
        else
            push!(findings, qc_finding("info", "claim.unit_count"; attr = attr, n = n,
                detail = _claim_detail("S2", ev)))
        end
        partial === nothing || push!(findings, qc_finding("info", "claim.partly_paired"; attr = attr,
            n = partial[1], n_all = partial[2], detail = _claim_detail("S2", ev)))
        # several images from one unit: a test per image would count that unit more than once
        multi = sort!([u for (u, is) in imgs_per_unit if length(is) > 1])
        isempty(multi) || push!(findings, qc_finding("info", "claim.images_per_unit"; attr = attr,
            n_images = length(_claim_imgs(filter(r -> !isempty(r["unit"]), used))), n = length(imgs_per_unit),
            detail = _claim_detail("S2", Dict{String,Any}("attrs" => scope.unit_attrs, "units" => multi,
                "imagesPerUnit" => imgs_per_unit))))
    end

    # physical units: a calibration problem on a field the measure is read in
    fields = _claim_calibration_fields(scope.measure)
    if !isempty(fields)
        bad = Dict{String,Vector{String}}()
        for r in used, f in fields
            for code in get(r["calibration"], f, String[])
                v = get!(bad, r["image"], String[]); code in v || push!(v, code)
            end
        end
        isempty(bad) || push!(findings, qc_finding("warn", "claim.uncalibrated"; n = length(bad),
            imgs = _claim_imgs_text(sort!(collect(keys(bad)))), measure = scope.measure, detail = _claim_detail("S2", Dict{String,Any}("measure" => scope.measure,
                "fields" => collect(fields), "images" => bad))))
    end
    findings
end

# S2 — the set's experiment design: an exploratory set or an unconfirmed design can't carry a
# confirmatory claim; grouping or counting otherwise than the design is allowed and noted.
# docs/todo/EXPERIMENT_DESIGN_PLAN.md (T3, Decision 8).
function _claim_design(scope)
    d = scope.design
    findings = Any[]
    d === nothing && return findings
    if d.mode == DESIGN_EXPLORATORY
        push!(findings, qc_finding("warn", "claim.design_exploratory"; detail = _claim_detail("S2", Dict{String,Any}("mode" => "exploratory"))))
        return findings
    end
    d.status == DESIGN_CONFIRMED || push!(findings, qc_finding("warn", "claim.design_unconfirmed";
        detail = _claim_detail("S2", Dict{String,Any}("status" => string(d.status)))))
    claim_groups = isempty(scope.group_attrs) ? "the populations" : _claim_group_label(scope)
    (!isempty(d.group) && scope.group_attrs != d.group) && push!(findings, qc_finding("info", "claim.design_group_differs";
        group = claim_groups, design = join(d.group, " × "),
        detail = _claim_detail("S2", Dict{String,Any}("claim" => scope.group_attrs, "design" => d.group))))
    (!isempty(d.parents) && Set(scope.unit_attrs) != Set(d.parents)) && push!(findings, qc_finding("info", "claim.design_unit_differs";
        attr = isempty(scope.unit_attrs) ? "none" : _claim_unit_label(scope), design = join(d.parents, " × "),
        detail = _claim_detail("S2", Dict{String,Any}("claim" => scope.unit_attrs, "design" => d.parents))))
    findings
end

# S2 — a claim made from a lead: the replicates it runs on that the lead was already found and checked on.
# Findings, or the reason (a string) it can't be said.
function _claim_lead(scope)
    l = scope.lead
    l.n == 0 && return "the lead it was made from is gone"
    imgs = filter(image_included, scope.set._images)
    here = Set(values(design_replicates(imgs, [i.uid for i in imgs], l.attrs)))
    isempty(here) && return "no image has a value for $(join(l.attrs, " × "))"
    same = filter(in(here), l.replicates)
    isempty(same) && return Any[]
    all_ = length(same) == length(l.replicates)
    Any[qc_finding("warn", "claim.lead_same_replicates"; unit = l.unit,
        which = string(all_ ? "" : "$(length(same)) of ", "the same $(l.n) $(l.unit)"),
        detail = _claim_detail("S2", Dict{String,Any}("attrs" => l.attrs, "n" => l.n, "replicates" => same)))]
end

# ── the checks as a list of facts ──────────────────────────────────────────────────────────────

# Every check in reading order. What each one looks at, and the fact it states when it finds nothing,
# are copy: `claim.ok.<id>` in qc/text.jl. `S2.unit` always states a fact (the n), so it has no pass line.
const CLAIM_CHECK_IDS = ("S0.membership", "S0.data", "S0.segQc", "S0.unit", "S0.params", "S0.dims",
                         "S1.acrossImages", "S1.betweenGroups", "S1.dims", "S2.unit", "S2.design", "S2.lead", "S2.calibration")
# What each check is about, for the reader: the categories the checks are listed under, in order
# (labels in qc/text.jl, `claim.cat.<id>`). The model review uses the same ones, plus `other`; `data`
# (the measured values) has one rule, S0.segQc, which reads them through segmentation QC.
const CLAIM_CATEGORIES = ("images", "record", "sameness", "replicates", "units", "data", "other")
const CLAIM_CATEGORY_OF = Dict(
    "S0.membership" => "images", "S0.data" => "images", "S0.segQc" => "data", "S0.unit" => "images",
    "S0.params" => "record", "S0.dims" => "record",
    "S1.acrossImages" => "sameness", "S1.betweenGroups" => "sameness", "S1.dims" => "sameness",
    "S2.unit" => "replicates", "S2.design" => "replicates", "S2.lead" => "replicates", "S2.calibration" => "units")
# The check each finding comes from.
const CLAIM_CHECK_OF = Dict(
    "claim.image_excluded" => "S0.membership", "claim.no_data" => "S0.data", "claim.seg_qc" => "S0.segQc",
    "claim.unit_blank" => "S0.unit",
    "claim.group_blank" => "S0.unit", "claim.group_confounded" => "S1.betweenGroups",
    "claim.design_exploratory" => "S2.design", "claim.design_unconfirmed" => "S2.design",
    "claim.design_group_differs" => "S2.design", "claim.design_unit_differs" => "S2.design",
    "claim.lead_same_replicates" => "S2.lead",
    "claim.params_not_recorded" => "S0.params", "claim.params_last_run_only" => "S0.params",
    "claim.params_outcome_unrecorded" => "S0.params",
    "claim.dims_not_recorded" => "S0.dims",
    "claim.differs_across_images" => "S1.acrossImages", "claim.within_tolerance" => "S1.acrossImages",
    "claim.gate_differs" => "S1.acrossImages",
    "claim.differs_between_groups" => "S1.betweenGroups", "claim.confounded" => "S1.betweenGroups",
    "claim.not_compared" => "S1.betweenGroups", "claim.dims_differ" => "S1.dims",
    "claim.no_unit" => "S2.unit", "claim.few_units" => "S2.unit", "claim.unit_count" => "S2.unit",
    "claim.images_per_unit" => "S2.unit", "claim.uncalibrated" => "S2.calibration")

# The same finding for several populations is ONE fact ("No B and T data on fHqhyb"): merged when
# its code, its other subjects and its images agree — across-image differences by variable alone,
# since each population's values differ in their own way. Also folds exact repeats (one per pop).
function _claim_merge_pops(findings)
    groups = Dict{Any,Vector{Any}}(); order = Any[]
    for f in findings
        subs = get(f, "subs", Dict{String,Any}())
        ev = get(get(f, "detail", Dict()), "evidence", Dict())
        imgs = f["code"] in ("claim.differs_across_images", "claim.gate_differs") ? nothing : get(ev, "images", nothing)
        k = (f["code"], f["level"], sort!([kv for kv in subs if kv[1] != "pop"]; by = first), imgs)
        haskey(groups, k) || push!(order, k)
        push!(get!(groups, k, Any[]), f)
    end
    out = Any[]
    for k in order
        fs = groups[k]
        pops = unique(String[string(f["subs"]["pop"]) for f in fs if haskey(get(f, "subs", Dict()), "pop")])
        if length(fs) == 1 || length(pops) < 2
            push!(out, fs[1]); continue
        end
        f1 = fs[1]
        subs = Dict{Symbol,Any}(Symbol(k) => v for (k, v) in f1["subs"])
        subs[:pop] = join(pops, " and ")
        d = copy(f1["detail"])
        evs = [f["detail"]["evidence"] for f in fs]
        # what every population's evidence agrees on stays at the top; the rest is per population
        common = Dict{String,Any}(k => v for (k, v) in evs[1] if k != "pop" && all(e -> get(e, k, nothing) == v, evs))
        d["evidence"] = merge(common, Dict{String,Any}("pops" => pops, "byPop" => Dict(zip(pops, evs))))
        push!(out, qc_finding(f1["level"], f1["code"]; detail = d, subs...))
    end
    for f in out
        f["detail"]["check"] = get(CLAIM_CHECK_OF, f["code"], "")
    end
    out
end

"""
    claim_check_lines(result) -> Vector{Dict}

The checks as a list of facts, in reading order: `{id, state, text, tip}`. `state` is `warn` (its
warnings are the findings with `detail.check == id`), `ok` (`text` is the fact it confirmed) or
`skipped` (`text` says why). The plot's popover and the claim entry both read this.
"""
function claim_check_lines(result::AbstractDict)
    lines = Dict{String,Any}[]
    for id in CLAIM_CHECK_IDS
        fs = filter(f -> get(f["detail"], "check", "") == id, result["findings"])
        warn = any(f -> f["level"] == "warn", fs)
        t = qc_text("claim.ok." * id)
        state, text = if warn
            "warn", ""
        elseif haskey(result["skipped"], id)
            "skipped", string(result["skipped"][id])
        elseif id in result["ran"]
            # a check that always states a fact (the n per replicate) says it in its info finding
            info = filter(f -> f["level"] == "info", fs)
            "ok", (id == "S2.unit" && !isempty(info)) ? info[1]["short"] : t.short
        else
            continue
        end
        push!(lines, Dict{String,Any}("id" => id, "category" => CLAIM_CATEGORY_OF[id], "state" => state,
                                      "text" => text, "tip" => t.long))
    end
    lines
end

"""
    claim_categories(lines) -> Vector{Dict}

The categories the check lines fall in, in reading order: `{id, label, tip, state}` — `warn` if any of
its checks found a problem, `ok` if one ran and none did, else `skipped`.
"""
function claim_categories(lines::AbstractVector)
    out = Dict{String,Any}[]
    for cat in CLAIM_CATEGORIES
        ls = filter(l -> l["category"] == cat, lines)
        isempty(ls) && continue
        st = any(l -> l["state"] == "warn", ls) ? "warn" : any(l -> l["state"] == "ok", ls) ? "ok" : "skipped"
        t = qc_text("claim.cat." * cat)
        push!(out, Dict{String,Any}("id" => cat, "label" => t.short, "tip" => t.long, "state" => st))
    end
    out
end

"""
    claim_checks(table, scope) -> Dict

PURE. S0 over every row; S1 and S2 over the rows the claim runs on (included, with data). Returns
`{findings, ran, skipped, notCompared, nRows, nUsed}`: `ran`/`skipped` name the checks so a quiet
result can't read as a full pass, and `notCompared` lists the variables S1 couldn't compare between
groups because one group has no record of them (an S0 gap, not a clean bill).
"""
function claim_checks(table::AbstractVector, scope::ClaimScope)::Dict{String,Any}
    ran = String["S0.membership", "S0.data"]
    skipped = Dict{String,String}()
    any(r -> r["included"] && r["hasData"], table) ? push!(ran, "S0.segQc") : (skipped["S0.segQc"] = "no images with data")
    (isempty(scope.unit_attrs) && isempty(scope.group_attrs)) ? (skipped["S0.unit"] = "no replicate attribute given") : push!(ran, "S0.unit")
    push!(ran, "S0.params")
    _claim_needs_tracking(scope.measure) ? push!(ran, "S0.dims") : (skipped["S0.dims"] = "not a tracking measure")
    findings = _claim_s0(table, scope)
    used = filter(r -> r["included"] && r["hasData"], table)
    if length(_claim_imgs(used)) < 2
        skipped["S1.acrossImages"] = "fewer than 2 images with data"
    else
        push!(ran, "S1.acrossImages")
        append!(findings, _claim_s1_across(_claim_same_source(used; per_pop = true), scope))
    end
    not_compared = String[]
    if length(scope.populations) < 2 && isempty(scope.group_attrs)
        skipped["S1.betweenGroups"] = "one population — nothing to compare"
    elseif isempty(used)
        skipped["S1.betweenGroups"] = "no images with data"
    elseif !isempty(scope.group_attrs) && length(_claim_compared(used)) < 2
        skipped["S1.betweenGroups"] = "one $(_claim_group_label(scope)) only — nothing to compare"
    else
        push!(ran, "S1.betweenGroups")
        f, not_compared = _claim_s1_between(_claim_same_source(used; per_pop = false), scope)
        append!(findings, f)
        if !isempty(not_compared)
            by = Dict{String,Vector{String}}()
            for k in not_compared
                fun = _claim_param_fun(k)
                push!(get!(by, isnothing(fun) ? k : "params." * fun, String[]), k)
            end
            # one note: how many settings, from which steps
            push!(findings, qc_finding("info", "claim.not_compared"; n = length(not_compared),
                variable = join(sort!(collect(keys(by))), ", "),
                detail = _claim_detail("S1", Dict{String,Any}("bySource" => Dict(k => sort!(v) for (k, v) in by)))))
        end
    end
    # S1 — 2D vs 3D between the compared populations, image by image
    if length(scope.populations) < 2
        skipped["S1.dims"] = "one population — nothing to compare"
    else
        f = _claim_s1_dims(used, scope)
        if isnothing(f)
            skipped["S1.dims"] = "2D/3D not on record"
        else
            push!(ran, "S1.dims"); append!(findings, f)
        end
    end
    # S2 — conventions, over the rows the claim runs on
    if isempty(used)
        skipped["S2"] = "no images with data"
    else
        isempty(scope.unit_attrs) || push!(ran, "S2.unit")
        isempty(_claim_calibration_fields(scope.measure)) ? (skipped["S2.calibration"] = "measure needs no calibration") :
            push!(ran, "S2.calibration")
        append!(findings, _claim_s2(table, scope))
    end
    # S2 — the set's experiment design
    scope.design === nothing ? (skipped["S2.design"] = "no experiment design on this set") : push!(ran, "S2.design")
    append!(findings, _claim_design(scope))
    # S2 — only for a claim made from a lead: any other has no line about it
    if scope.lead !== nothing
        f = _claim_lead(scope)
        f isa String ? (skipped["S2.lead"] = f) : (push!(ran, "S2.lead"); append!(findings, f))
    end
    out = Dict{String,Any}("findings" => _claim_merge_pops(findings), "ran" => ran, "skipped" => skipped,
                           "notCompared" => not_compared, "nRows" => length(table), "nUsed" => length(used))
    out["checks"] = claim_check_lines(out)
    out["categories"] = claim_categories(out["checks"])
    out
end

"""
    claim_checks(scope) -> Dict

Read the record (`claim_record_table`) and run the rules. Adds `rows` (the record table) to the
result. Read-only: writes nothing.
"""
function claim_checks(scope::ClaimScope)::Dict{String,Any}
    table = claim_record_table(scope)
    out = claim_checks(table, scope)
    out["rows"] = table
    out
end
