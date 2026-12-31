# ── Copy a gating strategy between images ─────────────────────────────────────
#
# The package half of `POST /api/gating/copy`, so a task can do it too: the manual gate step
# (`tasks/gate/manual_gate.jl`) prefills each image of a chain run from an exemplar, and a chain may run
# in the detached runner, which never loads `api/src`.

# Serialise gating load→mutate→save. Every writer of a gating sidecar holds it across the whole cycle;
# without it two concurrent edits to one map both load the same tree and the second save drops the
# first. One process-wide lock is enough — gating edits are user-paced and cheap. The API's gating
# handlers take it through `with_pop_tree_lock` too, so a chain step and a click cannot interleave.
const _POP_TREE_LOCK = ReentrantLock()
with_pop_tree_lock(f) = lock(f, _POP_TREE_LOCK)

"""
    has_gating(img, value_name, pop_type) -> Bool

Whether `img` already has a `pop_type` gating map with at least one population on `value_name` — what
`copy_gating!` would replace (`replace = true`) or keep (`replace = false`). A missing or empty sidecar
is not gating; one that will not load throws (the caller decides: the copy dialog's precheck,
`POST /api/images/value-name-check` with `popType`, counts it as gated, since a copy overwrites the file).
Read-only (`backfill_save = false`).
"""
has_gating(img::CciaImage, value_name::AbstractString, pop_type::AbstractString)::Bool =
    isfile(gating_path(img._dir, value_name; pop_type = String(pop_type))) &&
    !isempty(load_pop_tree(img; value_name = value_name, pop_type = String(pop_type), backfill_save = false).order)

"""
    plan_gating_copy(m, timg; value_name, needed = _needed_columns(m), src_names) -> (; tree, remapped, skip)

What copying the source map `m` onto `timg` would write, without writing it: `tree` — `m` with its
gate/filter columns pointed at `timg`'s columns for the same channel names (`m` itself when nothing
moves), `remapped` — those moves, or `skip` — why the copy would leave this image out (no such label
set, a µm position gate on an uncalibrated image, a channel it cannot match). `copy_gating!` writes
`tree`; the rule preview (`GET /api/gating/rule-preview`) evaluates it, so both decide the same way.
"""
function plan_gating_copy(m::PopulationTree, timg::CciaImage; value_name::AbstractString,
                          needed = _needed_columns(m), src_names)
    vn = String(value_name)
    none = @NamedTuple{from::String, to::String, channel::String}[]
    skip(why) = (; tree = nothing, remapped = none, skip = why)
    img_has_value_name(timg, vn) || return skip("no segmentation '$vn'")
    # A µm POSITION gate needs the target's own pixel size; without one the coordinates would
    # silently be read as pixels (docs/todo/SPATIAL_GATE_UNITS_PLAN.md decision 7).
    (m.spatial_unit == SPATIAL_UNIT_UM && has_spatial_gate(m) && !img_is_calibrated(timg)) &&
        return skip("no physical pixel size — set it to copy a position gate")
    # Gate columns are named by channel index: point them at the target's column for the same
    # channel name, so a target with another channel order still gates the same marker.
    mt = match_channel_columns(needed, src_names, channel_names(timg; value_name = vn))
    isempty(mt.problems) || return skip("channels don't match — " * describe_channel_problems(mt.problems))
    tree = isempty(mt.remapped) ? m : rename_pop_columns(m, Dict(r.from => r.to for r in mt.remapped))
    (; tree, remapped = mt.remapped, skip = nothing)
end

"""
    plan_overlay_columns(ref, img; ref_value_name, ref_pop_type, value_name, pop_type, cols) -> (; cols, scale, skip)

How a gate plot of `ref`'s segmentation `ref_value_name` (read under `ref_pop_type`) reads a LAYER from
`img`'s `value_name` (under `pop_type`) — docs/POPULATION.md → *Overlays on a gating plot* — by the
copy's rule:

- `cols` — the plot's columns (named as on `ref`) pointed at `img`'s column for the same channel NAME
  (`match_channel_columns`), so a layer from an image with another channel order plots the same marker;
- `scale` — per column, the factor that puts the layer's spatial values (read in the layer tree's own
  unit, `pop_plot_cols`) into the unit of the base plot's tree (`ref` under `ref_pop_type`: the tree the
  base's dots were read in). The layer's tree is not touched: its position gates stay in their unit, so
  its cells don't change. `1.0` for anything but `centroid_x/_y/_z`;
- `skip` — why the layer can't be drawn: a channel it lacks or holds twice; a channel column across two
  images when either has no channel names (the copy reads that by index; a plot of another marker under
  this one's title is worse than no layer); or a position axis across units where the image on the px
  side has no physical pixel size (never drawn in the wrong unit).
"""
function plan_overlay_columns(ref::CciaImage, img::CciaImage; ref_value_name::AbstractString, ref_pop_type,
                              value_name::AbstractString, pop_type, cols)
    rvn, vn = String(ref_value_name), String(value_name)
    cs = String.(collect(cols))
    scale = ones(Float64, length(cs))
    skip(why) = (; cols = cs, scale, skip = why)
    ref_names, names = channel_names(ref; value_name = rvn), channel_names(img; value_name = vn)
    if ref.uid != img.uid && any(_is_channel_indexed, cs)
        nn(v) = v === nothing ? 0 : length(v)
        past = any(c -> (sp = _split_channel_column(_as_intensity_column(c)); sp !== nothing && sp.idx + 1 > nn(ref_names)), cs)
        (past || nn(names) == 0) && return skip(
            "no channel names on $(past ? "the plot's image" : "this image") — name its channels to plot it by name")
    end
    mt = match_channel_columns(cs, ref_names, names)
    isempty(mt.problems) || return skip("channels don't match — " * describe_channel_problems(mt.problems))
    if any(is_spatial_axis, cs)
        base_um = gates_in_um(load_pop_tree(ref; value_name = rvn, pop_type = _stored_pop_type(ref_pop_type),
                                            backfill_save = false))
        lm = load_pop_tree(img; value_name = vn, pop_type = _stored_pop_type(pop_type), backfill_save = false)
        if base_um != gates_in_um(lm)
            # µm base, px layer: the layer image's own pixel size; px base, µm layer: back by the size the
            # layer's values were scaled with (decision 4) — and the reverse is refused like the copy's
            # (decision 5) when the base image has none
            base_um && !img_is_calibrated(img) &&
                return skip("no physical pixel size — set it to plot this image on a µm axis")
            !base_um && !img_is_calibrated(ref) &&
                return skip("no physical pixel size on the plot's image — its position axes are in px")
            for (k, c) in enumerate(cs)
                is_spatial_axis(c) || continue
                scale[k] = base_um ? physical_size_for_axis(first(img_physical_sizes(img)), axis_of(c)) :
                                     1.0 / gate_axis_scale(lm, c)
            end
        end
    end
    (; cols = mt.cols, scale, skip = nothing)
end

"""
    copy_gating!(src, targets; value_name, pop_type, replace = true, created_by = nothing, dry_run = false,
                 on_copied = (img, m) -> nothing)
        -> (; copied, skipped, warnings, remapped)

Copy `src`'s gating for one label set + gating pop type onto each target, by writing the source's
sidecar there. Membership recomputes per image on read, so gates alone are enough. Per target:

- `skipped[uid]` — no such label set, a µm position gate on an uncalibrated image (it would be read as
  pixels), a channel a gate reads that the target lacks or holds twice (`match_channel_columns` — no
  right column to point it at), the write failed, or (`replace = false`) the target already has gating
  of its own.
- `remapped[uid]` — copied, with gate/filter columns pointed at the target's column for the same
  channel NAME, because the target orders its channels differently (`(from, to, channel)` each;
  intensity columns are named by channel index). Each target gets its own copy of the map.
- `warnings[uid]` — copied, but a gate/filter column the target's table lacks leaves those populations
  empty (`missing_gate_columns`).

A copied Claude proposal is the copier's edit (`stamp_edit!`, the current `author_stamp()`): a copy made
from the GUI is the user's, and Claude's own-gate routes refuse it. With `created_by` (Claude's copy), each
copied population is stamped as made by that author instead, as if it had been added there one by one.
`dry_run` answers the same without writing (and without `on_copied`).

Throws `ArgumentError` when the source has no gating to copy. `on_copied` runs after each write (the
API broadcasts the new map to any client viewing that image). Takes the gating lock itself.
"""
function copy_gating!(src::CciaImage, targets::AbstractVector{CciaImage};
                      value_name::AbstractString, pop_type::AbstractString,
                      replace::Bool = true, created_by::Union{AbstractDict,Nothing} = nothing,
                      dry_run::Bool = false, on_copied::Function = (_, _) -> nothing)
    vn, pt = String(value_name), String(pop_type)
    with_pop_tree_lock() do
        m = load_pop_tree(src; value_name = vn, pop_type = pt)
        isempty(m.order) && throw(ArgumentError("$(src.uid) has no $pt gating on '$vn' to copy"))
        # in memory only — the source is not re-saved
        if created_by === nothing
            foreach(path -> stamp_edit!(m, path), m.order)
        else
            for p in values(m.pops)
                p.created_by = _stamp_dict(created_by); p.updated_by = nothing
            end
        end
        src_names = channel_names(src; value_name = vn)
        copied   = String[]
        skipped  = Dict{String,String}()
        warnings = Dict{String,Vector{@NamedTuple{column::String, pops::Vector{String}}}}()
        remapped = Dict{String,Vector{@NamedTuple{from::String, to::String, channel::String}}}()
        needed   = _needed_columns(m)
        for timg in targets
            tuid = timg.uid
            tuid == src.uid && continue
            img_has_value_name(timg, vn) || (skipped[tuid] = "no segmentation '$vn'"; continue)
            (!replace && has_gating(timg, vn, pt)) && (skipped[tuid] = "already gated"; continue)
            plan = plan_gating_copy(m, timg; value_name = vn, needed, src_names)
            plan.skip === nothing || (skipped[tuid] = plan.skip; continue)
            tm, mt = plan.tree, plan
            try
                if !dry_run
                    save_pop_tree!(tm, timg)
                    on_copied(timg, tm)
                end
                push!(copied, tuid)
                isempty(mt.remapped) || (remapped[tuid] = mt.remapped)
            catch e
                skipped[tuid] = sprint(showerror, e); continue
            end
            miss = try
                missing_gate_columns(tm, timg; value_name = vn)
            catch e
                @warn "gating copy: could not check columns on $tuid" exception = e; nothing
            end
            (miss === nothing || isempty(miss)) || (warnings[tuid] = miss)
        end
        (; copied, skipped, warnings, remapped)
    end
end
