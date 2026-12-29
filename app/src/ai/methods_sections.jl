# ── Methods report — what the publishing checklists ask a Methods section to state ──────────────────
#
# Schmied C et al. (2024) Community-developed checklists for publishing images and image analyses.
# Nat Methods 21:170–181, doi:10.1038/s41592-023-01987-9 (QUAREP-LiMi). Their analysis checklist asks,
# at its Minimal tier, for the exact versions of the components a workflow ran, the manual interventions,
# and access to a model plus validation data outside its training data; their image checklist asks at
# its Recommended tier for the image dimensions (pixel size, z step, frame interval). Audit:
# docs/archive/SCHMIED_CHECKLISTS_AUDIT.md.
#
# Same rules as the rest of the report (methods_report.jl): read from what the project records, never
# filled in — a value the record lacks is said to be missing.

# Run-log `env` keys that name the engine a step ran (`runEnv`, the Python `run_env()`s), as the text
# names them. Tiling (`blockSize`, `overlap`) and `modelWeights` stay in the log; device and seed are
# phrased below.
const _MR_ENGINE_NAMES = Dict("cellpose" => "Cellpose", "coastal" => "COASTAL")
const _MR_DEVICE_NAMES = Dict("cuda" => "a CUDA GPU", "mps" => "an Apple GPU (MPS)", "cpu" => "the CPU")

_mr_add!(d::Dict{String,Int}, k) = (d[string(k)] = get(d, string(k), 0) + 1; d)
_mr_or(d::Dict{String,Int}) = join(sort!(collect(keys(d))), " or ")

"""
    methods_env_phrase(envs) -> String

How the run-log `env` of a step's runs reads in the report: the engine and its version ("Cellpose
4.2.1.1"), the device ("on a CUDA GPU") and the random seed, each value once, several joined with "or".
"" when no run recorded one.
"""
function methods_env_phrase(envs)::String
    engines = Dict{String,Dict{String,Int}}()
    devices, seeds = Dict{String,Int}(), Dict{String,Int}()
    for env in envs
        env isa AbstractDict || continue
        for (k, v) in env
            kk = string(k)
            if haskey(_MR_ENGINE_NAMES, kk)
                _mr_add!(get!(Dict{String,Int}, engines, kk), v)
            elseif kk == "device"
                for d in split(string(v), ',')        # cellpose lists every model's device
                    isempty(strip(d)) || _mr_add!(devices, get(_MR_DEVICE_NAMES, lowercase(strip(d)), strip(d)))
                end
            elseif kk == "seed"
                _mr_add!(seeds, v)
            end
        end
    end
    parts = String["$(_MR_ENGINE_NAMES[k]) $(_mr_or(engines[k]))" for k in sort!(collect(keys(engines)))]
    if !isempty(devices)
        on = "on $(_mr_or(devices))"
        isempty(parts) ? push!(parts, "run $on") : (parts[end] *= " $on")
    end
    isempty(seeds) || push!(parts, "random seed $(_mr_or(seeds))")
    join(parts, ", ")
end

# ── Hand corrections — the checklist's "manual interventions" ──
# A correction's params hold the edits themselves (`labelOps` / `trackOps`, the cockpit's op list), so
# the counts come from the record, summed over the step's done runs.
const _MR_CORRECTIONS = Dict(
    "segment.correct"           => ("labelOps", "Segmentation errors were corrected by hand",
                                    ["label.merge" => "merge", "label.split" => "split", "label.remove" => "removal"]),
    "tracking.correct"          => ("trackOps", "Tracks were corrected by hand",
                                    ["track.join" => "join", "track.split" => "split", "track.remove" => "removal",
                                     "track.swap" => "swap",
                                     "points.remove" => "track-point removal", "points.add" => "track-point addition"]))
_MR_CORRECTIONS["segment.correct_measures"]  = _MR_CORRECTIONS["segment.correct"]
# drawn in the viewer: its ops come from the correction journal (`_mr_entries`)
_MR_CORRECTIONS["segment.update_measures"] = ("labelOps", "Segmentation errors were corrected by hand",
    ["label.draw" => "drawn outline", "label.paint" => "brush stroke", "label.erase" => "erased area",
     "label.split" => "split", "label.fill" => "fill of missing planes", "label.merge" => "merge",
     "label.remove" => "removal"])
_MR_CORRECTIONS["tracking.correct_measures"] = _MR_CORRECTIONS["tracking.correct"]
_MR_CORRECTIONS["tracking.update_tracks"] = ("trackOps", "Tracks were corrected by hand",
    ["track_link" => "link", "track_give_back" => "exchanged track end", "track_break" => "break",
     "track_remove" => "removal", "track_points_remove" => "track-point removal", "track_start" => "new track",
     "track_add" => "track-point addition", "draw" => "drawn-in cell"])
# what else a run may hold, said in a sentence of its own when it does
const _MR_CORRECTIONS_TOO = Dict("segment.update_measures" => "tracking.update_tracks")

_mr_count(n, word) = "$n $(word)$(n == 1 ? "" : "s")"

"""
    _mr_correction_sessions(row, ents) -> Vector{String}

The run-log task ids a parameter-table row stands for. The table keeps one run per image (the newest),
but each correction session edits the same label set in place, so for a hand-correction task every
done run of that task on the same image and value name counts: their ids are added to the row's own.
Any other task: the row's `taskIds` unchanged. `ents` is `_mr_entries`' index (archive included), which
marks a session whose edits a later run overwrote; `_mr_row_entries` leaves those out.
"""
function _mr_correction_sessions(row, ents)::Vector{String}
    own = String.(get(row, "taskIds", String[]))
    fn = string(get(row, "task", ""))
    haskey(_MR_CORRECTIONS, fn) || return own
    vn(e) = (v = _rl_str(e, "valueName"); isempty(v) ? VERSIONED_DEFAULT_VAL : v)
    edited = Set((u, vn(e)) for id in own for (u, e) in get(ents, id, Tuple{String,Any}[]) if _rl_str(e, "fun") == fn)
    isempty(edited) && return own
    ids = Set(own)
    for (id, pairs) in ents, (u, e) in pairs
        _rl_str(e, "fun") == fn && run_entry_status(e) == "done" && (u, vn(e)) in edited && push!(ids, id)
    end
    sort!(collect(ids))
end

"""
    _mr_correction_text(fn, entries) -> Union{String,Nothing}

A hand-correction step as a sentence with its edit counts, from the op lists its done runs recorded
("Segmentation errors were corrected by hand: 12 merges, 3 splits and 2 removals."). `nothing` for any
other task, or when no run recorded its ops (the plain sentence then stands).
"""
function _mr_correction_text(fn::AbstractString, entries)::Union{String,Nothing}
    spec = get(_MR_CORRECTIONS, String(fn), nothing)
    spec === nothing && return nothing
    key, lead, kinds = spec
    counts = Dict{String,Int}()
    seen = false
    for e in entries
        run_entry_status(e) == "done" || continue
        raw = get(run_log_row(e).params, key, nothing)
        ops = raw isa AbstractString ? (try JSON3.read(raw) catch; nothing end) : raw
        ops isa AbstractVector || continue
        seen = true
        for op in ops
            op isa AbstractDict && _mr_add!(counts, _rl_str(op, "op"))
        end
    end
    seen || return nothing
    said = [_mr_count(counts[k], w) for (k, w) in kinds if get(counts, k, 0) > 0]
    text = isempty(said) ? "$lead (no edit recorded)." : "$lead: $(_mr_join(said))."
    too = get(_MR_CORRECTIONS_TOO, String(fn), nothing)
    any_too = too !== nothing && any(entries) do e
        ops = get(run_log_row(e).params, first(_MR_CORRECTIONS[too]), nothing)
        run_entry_status(e) == "done" && ops isa AbstractVector && !isempty(ops)
    end
    any_too ? text * " " * _mr_correction_text(too, entries) : text
end

# ── Images — the checklist's "annotate image dimensions" ──

_mr_num(x::Real) = (r = round(Float64(x); sigdigits = 3); isinteger(r) && abs(r) < 1e6 ? string(Int(r)) : string(r))
"""
    _mr_image_phrase(img) -> String

One image's dimensions as the report states them: pixel size, z planes and step, frames and interval,
channels. A size the metadata lacks is said to be missing, never shown as 1.
"""
function _mr_image_phrase(img::CciaImage)::String
    sizes, minutes = img_physical_sizes(img)          # µm, z/y/x; min per frame
    axes = img_axes(img)
    parts = String[]
    if img_is_calibrated(img)
        x, y = sizes[3], sizes[2]
        push!(parts, "pixel size " * (isapprox(x, y; rtol = 1e-3) ? "$(_mr_num(x)) µm" : "$(_mr_num(x)) × $(_mr_num(y)) µm"))
    else
        push!(parts, "pixel size not recorded (measures in pixels)")
    end
    if :Z in axes
        nz = something(meta_int(img.meta, "SizeZ"), 0)
        step = _meta_positive(img, "PhysicalSizeZ") ? "$(_mr_num(sizes[1])) µm apart" : "z step not recorded"
        push!(parts, "$(nz > 0 ? "$nz " : "")z-planes, $step")
    end
    if :T in axes
        nt = something(meta_int(img.meta, "SizeT"), 0)
        every = !_meta_positive(img, "TimeIncrement") ? "frame interval not recorded" :
                minutes < 1 ? "every $(_mr_num(minutes * 60)) s" : "every $(_mr_num(minutes)) min"
        push!(parts, "$(nt > 0 ? "$nt " : "")frames, $every")
    end
    chans = something(channel_names(img), String[])
    isempty(chans) || push!(parts, "channels " * join(chans, ", "))
    join(parts, "; ")
end

"""
    _mr_images_lines(proj, uids) -> Vector{String}

The *Images* section: each distinct set of dimensions with how many images have it.
"""
function _mr_images_lines(proj::CciaProject, uids)::Vector{String}
    groups = Dict{String,Int}()
    for uid in uids
        img = try init_object(proj.uid, uid) catch; nothing end
        img isa CciaImage && _mr_add!(groups, _mr_image_phrase(img))
    end
    isempty(groups) && return String[]
    lines = String["### Images", ""]
    for (phrase, k) in sort!(collect(groups); by = g -> (-g[2], g[1]))
        push!(lines, "- $k image$(k == 1 ? "" : "s"): $phrase.")
    end
    push!(lines, "")
    lines
end

# ── Models — the checklist's "access to the model" and "validation data not in the training data" ──

# A step's done runs on the images, `(uid, entry)`, from `_mr_entries`' index
_mr_row_done(row, ents) = [(u, e) for id in get(row, "taskIds", String[]) for (u, e) in get(ents, id, Tuple{String,Any}[])
                           if run_entry_status(e) == "done"]

# A weights fingerprint (`modelWeights`, `source_fingerprint`) as text: file name + its sample hash
_mr_weights(fp) = (p = _rl_str(fp, "path"); s = _rl_str(fp, "sample");
                   isempty(p) ? "" : "`$(basename(p))`" * (isempty(s) ? "" : " (SHA-256 of its first and last MiB $(first(s, 12)))"))

"""
    _mr_models_lines(analysis, ents) -> Vector{String}

The *Models* section: each model a step of the analysis trained or applied — which step trained it, on
how many images and for how long; which step applied it, to how many images and how many of those were
among its training images; for a model not trained in this record, that it came from elsewhere, with
the weights fingerprint when the run recorded one.
"""
function _mr_models_lines(analysis, ents)::Vector{String}
    trained = Dict{String,Any}()
    applied = Dict{String,Vector{Any}}()
    for row in analysis
        fn = string(get(row, "task", ""))
        lv = _history_leaves(fn)
        lv === nothing && continue
        use = Dict{String,Set{String}}()
        weights = Dict{String,String}()
        for (u, e) in _mr_row_done(row, ents)
            p = run_log_row(e).params
            name, ns = _history_output(fn, p, lv)
            if ns == "models" && !isempty(name)
                t = get!(() -> (step = string(get(row, "step", fn)), uids = Set{String}(), entries = Any[]), trained, name)
                push!(t.uids, u); push!(t.entries, e)
            end
            for (k, s) in _keyed_strings(without_group_copies(fn, p))
                l = get(lv, k, nothing)
                (l === nothing || l.writes || l.ns != "models" || isempty(s)) && continue
                push!(get!(Set{String}, use, vault_model_stem(s)), u)
            end
            env = _rl_get(e, "env", nothing)
            fps = env isa AbstractDict ? _rl_get(env, "modelWeights", nothing) : nothing
            fps isa AbstractVector && for fp in fps
                fp isa AbstractDict || continue
                w = _mr_weights(fp)
                isempty(w) || (weights[vault_model_stem(basename(_rl_str(fp, "path")))] = w)
            end
        end
        for (name, uids) in use
            push!(get!(Vector{Any}, applied, name), (step = string(get(row, "step", fn)), uids, weights = get(weights, name, "")))
        end
    end
    names = sort!(collect(union(keys(trained), keys(applied))))
    isempty(names) && return String[]
    lines = String["### Models", ""]
    for name in names
        t = get(trained, name, nothing)
        s = if t !== nothing
            starts = filter(!isnothing, [_mr_time(_rl_str(e, "at")) for e in t.entries])
            ends = filter(!isnothing, [_mr_time(_rl_str(e, "finishedAt")) for e in t.entries])
            took = isempty(starts) || isempty(ends) ? "" : _mr_took(minimum(starts), maximum(ends))
            "*$name* was trained in this project by *$(t.step)* on $(length(t.uids)) image$(length(t.uids) == 1 ? "" : "s")" *
                (isempty(ends) ? "" : " (finished $(_mr_fmt(maximum(ends)))$(isempty(took) ? "" : ", training took $took"))") * "."
        else
            "*$name* was not trained in this record: a built-in model, or one from the model vault."
        end
        uses = get(applied, name, Any[])
        isempty(uses) && t !== nothing && (s *= " It is not applied in this analysis.")
        for a in uses
            m = length(a.uids)
            s *= " Applied by *$(a.step)* to $m image$(m == 1 ? "" : "s")"
            if t !== nothing
                k = length(intersect(a.uids, t.uids))
                s *= m == 1 ? (k == 1 ? ", which was among its training images" : ", which was not among its training images") :
                     k == 0 ? ", none of them among its training images" :
                     k == m ? ", all of them among its training images" : ", $k of them among its training images"
            end
            s *= isempty(a.weights) ? "." : "; weights $(a.weights)."
        end
        push!(lines, "- " * s)
    end
    any(!isnothing, (get(trained, n, nothing) for n in names)) &&
        push!(lines, "", "Models trained here are saved in Cecelia's model vault, not in the project: deposit them with the data.")
    push!(lines, "")
    lines
end
