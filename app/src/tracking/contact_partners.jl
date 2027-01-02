# ── Contacts per partner: which target tracks a cell was in contact with, each followed on its own ──
#
# `contact#<target>` says a cell touches some target and `contact_id#<target>` names only the nearest, so a
# cell sliding from one target to the next reads as one contact, and a swap of the nearest between two held
# targets as contacts that ended. Both contact tasks therefore also record EVERY target in range. A partner
# is a target track: (segmentation, `track_id`). Rules: docs/TRACKING.md → *Contacts per partner*.
#
# The record is the `{vn}.contactpartners.json` sidecar of the cell table, one entry per contact flag column
# (run_sidecars.jl). It holds the partners' track ids and frames AS THEY WERE AT RUN TIME: read from the target's
# table later, its labels would name other cells once the target is segmented or tracked again. Integer lists are
# stored as text with runs folded ("3-9, 12"), since a JSON array is written one number per line.

"""The sidecar with the partner records of a cell table's contact runs."""
contact_partners_path(props_path::AbstractString) = props_sidecar_path(props_path, "contactpartners")

_fold_ints(v)::String = _int_ranges(sort!(unique(Int.(v))))
_unfold_ints(s::AbstractString)::Vector{Int} =
    reduce(vcat, ((r = parse.(Int, split(t, '-')); r[1]:r[end]) for t in eachsplit(s, ", "; keepempty = false)); init = Int[])

"""
    contact_target_tracks(img, targets) -> (; track, frame) | nothing

The `track_id` (0 = none) and frame of each target cell `(value_name, label)`, read from its segmentation's
table. `nothing` when no target cell is tracked: there is no partner to follow, and no list is made.
"""
function contact_target_tracks(img::CciaImage, targets::AbstractVector{Tuple{String,Int}})
    track = zeros(Int, length(targets)); frame = zeros(Int, length(targets))
    for vn in unique(first.(targets))
        lp = label_props(img; value_name = vn); tc = temporal_columns(lp)
        (isempty(tc) || !is_tracked(img; value_name = vn)) && continue
        d = select_cols(lp, ["track_id", first(tc)]) |> as_df
        ids = _tracked_label_ids(d.label, d.track_id)
        at = Dict{Int,Int}(Int(l) => round(Int, t) for (l, t) in zip(d.label, d[!, first(tc)]) if _bout_finite(t))
        for (i, (v, l)) in enumerate(targets)
            v == vn && haskey(at, l) && ((track[i], frame[i]) = (get(ids, l, 0), at[l]))
        end
    end
    any(>(0), track) ? (; track, frame) : nothing
end

"""
    contact_partner_record(pairs, targets, found, own) -> Dict

One contact run's record for one target population. `pairs` = `(cell label, index into targets)` of every target
in range, `targets` the population's cells `(value_name, label)`, `found` their `contact_target_tracks`, `own` the
cells' own `label => (value_name, track_id)`: a second outline of a cell's own track is not its partner.
"""
function contact_partner_record(pairs, targets::AbstractVector{Tuple{String,Int}}, found, own::AbstractDict)::Dict{String,Any}
    found === nothing && return Dict{String,Any}("tracked" => false)
    cells = Dict{Tuple{String,Int},Vector{Int}}()
    untracked = Dict{Int,Int}(); self = Int[]
    for (label, i) in pairs
        p = (targets[i][1], found.track[i])
        p[2] == 0 ? (untracked[label] = get(untracked, label, 0) + 1) :
            get(own, label, nothing) == p ? push!(self, label) : push!(get!(cells, p, Int[]), label)
    end
    frames = Dict(p => Int[] for p in keys(cells))
    for (i, (vn, _)) in enumerate(targets)
        f = get(frames, (vn, found.track[i]), nothing)
        f === nothing || push!(f, found.frame[i])
    end
    by_n = Dict{String,Vector{Int}}()
    for (l, n) in untracked; push!(get!(by_n, string(n), Int[]), l); end
    Dict{String,Any}("tracked" => true,
        "partners" => [Dict{String,Any}("valueName" => p[1], "trackId" => p[2], "frames" => _fold_ints(frames[p]),
                                        "cells" => _fold_ints(cells[p])) for p in sort!(collect(keys(cells)))],
        "untracked" => Dict{String,Any}(n => _fold_ints(ls) for (n, ls) in by_n),      # how many → cells with that many
        "self" => _fold_ints(self))
end

"""Record `rec` as the partners behind the contact flag column `flag`."""
save_contact_partners!(props_path::AbstractString, flag::AbstractString, rec::AbstractDict) =
    put_props_sidecar_entry!(contact_partners_path(props_path), flag, rec)

"""
    prune_stale_contact_partners!(props_path, gone = String[]; on_log) -> nothing

Drop the partner records of the flag columns in `gone`, and of every flag the cell table no longer has. Every path
that drops contact columns calls it, as for the HMM fit records (`prune_stale_hmmfit!`).
"""
function prune_stale_contact_partners!(props_path::AbstractString, gone = String[]; on_log = _ -> nothing)
    sidecar = contact_partners_path(props_path)
    (isfile(sidecar) && isfile(props_path)) || return nothing
    raw = read_props_sidecar(sidecar)
    cols = Set(col_names(label_props(props_path); data_type = :obs))
    stale = [k for k in keys(raw) if k in gone || !(k in cols)]
    isempty(stale) && return nothing
    on_log("[INFO] Dropping the list of contact partners of $(join(stale, ", "))")
    drop_props_sidecar_keys!(sidecar, raw, stale)
    nothing
end

"""The contact flags of a cell table whose targets were tracked when they were measured."""
contact_partner_flags(props_path::AbstractString)::Vector{String} =
    sort!(String[k for (k, e) in read_props_sidecar(contact_partners_path(props_path)) if get(e, "tracked", false) === true])

# One flag's record, ready to look up. `of_cell`: a cell's label → its partners, as indices.
struct ContactPartners
    ids::Vector{Tuple{String,Int}}
    frames::Vector{Set{Int}}
    of_cell::Dict{Int,Vector{Int}}
    untracked::Dict{Int,Int}
end

"""
    read_contact_partners(props_path, flag, cells) -> (; state, partners)

`state`: `:ready` (then `partners` is a `ContactPartners`), `:untracked` (the target had no tracks), `:none` (the
flag was never measured here, or no frame held a target) or `:rerun`: no record, as for a run made before there was
one, or one that does not belong to the flag in `cells`, the cell table's rows (`label`, `flag`, its distance).
"""
function read_contact_partners(props_path::AbstractString, flag::AbstractString, cells)
    d = contact_companion_cols(flag)
    (d === nothing || !any(_bout_finite, cells[!, d[1] in names(cells) ? d[1] : flag])) && return (; state = :none, partners = nothing)
    e = get(read_props_sidecar(contact_partners_path(props_path)), String(flag), nothing)
    e === nothing && return (; state = :rerun, partners = nothing)
    get(e, "tracked", false) === true || return (; state = :untracked, partners = nothing)
    cp = ContactPartners([], [], Dict(), Dict())
    for (k, p) in enumerate(e["partners"])
        push!(cp.ids, (String(p["valueName"]), Int(p["trackId"]))); push!(cp.frames, Set(_unfold_ints(p["frames"])))
        for l in _unfold_ints(p["cells"]); push!(get!(cp.of_cell, l, Int[]), k); end
    end
    for (n, ls) in e["untracked"], l in _unfold_ints(ls); cp.untracked[l] = parse(Int, String(n)); end
    self = Set(_unfold_ints(e["self"]))
    # the flag and the list were written by one run: in contact exactly where something is listed
    same = all(zip(cells[!, "label"], cells[!, flag])) do (l, v)
        !_bout_finite(v) || (v != 0) == (haskey(cp.of_cell, Int(l)) || haskey(cp.untracked, Int(l)) || Int(l) in self)
    end
    same ? (; state = :ready, partners = cp) : (; state = :rerun, partners = nothing)
end

"""
    partner_bouts_by_track(cells, flag, partners; time_col, gap) -> Vector{(; track_id, measured, partners, in_range, untracked)}

`bouts_by_track` for each partner on its own: `partners` holds `(; id, bouts)` for every partner the track was in
contact with. A partner is inside in the frames it is listed for the cell, whichever target is nearest; outside
where it was found and is not listed; and a frame it was not found in is one without a target (`BOUT_NO_TARGET`).
`in_range` counts the targets in range over the track's cells, `untracked` those of them without a track.
"""
function partner_bouts_by_track(cells, flag::AbstractString, partners::ContactPartners; time_col::AbstractString, gap::Integer)
    states = _bout_states(cells, flag, "", time_col)
    times = _bout_times(cells, time_col); labels = Int.(cells[!, "label"])
    map(_bout_track_rows(cells)) do (t, rows)
        listed = [get(partners.of_cell, labels[i], Int[]) for i in rows]
        ids = sort!(unique(reduce(vcat, listed; init = Int[])))
        bouts = map(ids) do k
            s = map(rows, listed) do i, l
                states[i] == BOUT_UNMEASURED ? BOUT_UNMEASURED : k in l ? BOUT_IN :
                    !(isfinite(times[i]) && round(Int, times[i]) in partners.frames[k]) ? BOUT_NO_TARGET :
                    states[i] == BOUT_IN ? BOUT_OUT : states[i]
            end
            (; id = partners.ids[k], bouts = track_bouts(times[rows], s; gap))
        end
        lost = sum(i -> get(partners.untracked, labels[i], 0), rows; init = 0)
        (; track_id = t, measured = _bout_measured(times, states, rows), partners = bouts,
           in_range = sum(length, listed; init = 0) + lost, untracked = lost)
    end
end

# A partner column's value for a track. Nobody is known to have been touched where every target in range lacked a
# track, so that is no value and not 0 partners. A partner's own time is the length of its bouts together.
function _partner_value(tr, suffix::AbstractString, time_step::Real)::Float64
    (!tr.measured || (isempty(tr.partners) && tr.untracked > 0)) && return NaN
    suffix == ".nPartners" && return length(tr.partners)
    isempty(tr.partners) && return NaN
    sum(p -> sum(bout_frames, p.bouts; init = 0), tr.partners) / length(tr.partners) * time_step
end
