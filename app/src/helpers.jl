# Versioned-variable helpers — Julia equivalent of cciaHelpers.R
#
# R stores the active pointer as an R attribute: attr(list, "default").
# That doesn't survive JSON serialisation, so we use a plain key "_active"
# inside the dict instead.  The semantics are identical.
#
# On-disk shape:
#   { "default": "ccidImage.ome.zarr", "_active": "default" }
#
# Equivalent R pattern:
#   .setVersionedVar / .getVersionedVar
#   .setVersionedVarInList / .getVersionedVarInList

const VERSIONED_ACTIVE_KEY = "_active"
const VERSIONED_DEFAULT_VAL = "default"

# ── Low-level: operate on a versioned dict directly ──────────────────────────

# Equivalent: attr(valueList, "default")  →  valueName of the active entry
function versioned_active(d::AbstractDict)::String
    string(get(d, VERSIONED_ACTIVE_KEY, VERSIONED_DEFAULT_VAL))
end

# Equivalent: .getVersionedVar(valueList, valueName = NULL)
# Returns the value stored under value_name (or the active entry when nothing).
function versioned_get(d::AbstractDict, value_name = nothing)
    name = isnothing(value_name) ? versioned_active(d) : string(value_name)
    # Accept both String and Symbol keys (JSON3 may produce either)
    val = get(d, name, get(d, Symbol(name), nothing))
    val
end

# Equivalent: .setVersionedVar(valueList, itemValue, valueName, setDefault)
# Mutates d in-place.  Pass nothing as item_value to remove the entry and
# reset _active to "default" (mirrors R's NULL behaviour).
#
# Accepts any String-keyed AbstractDict — was `Dict{String,Any}`-only, but the tightened
# `CciaImage.im_channel_names::Dict{String,Union{Vector{String},String}}` field is not a subtype
# of that (Dict is invariant in its value type). Widened so both concrete field types can share
# this helper; Julia checks that the actual `item_value` fits the dict's value type at assignment.
function versioned_set!(d::AbstractDict{String}, item_value, value_name::String = VERSIONED_DEFAULT_VAL;
                        set_active::Bool = true)
    if isnothing(item_value)
        delete!(d, value_name)
        d[VERSIONED_ACTIVE_KEY] = VERSIONED_DEFAULT_VAL
    else
        d[value_name] = item_value
        if set_active
            d[VERSIONED_ACTIVE_KEY] = value_name
        end
    end
    d
end

# ── High-level: operate on a field inside a larger dict ──────────────────────

# Equivalent: .getVersionedVarInList(attrList, itemName, valueName = NULL)
function versioned_get_field(d::AbstractDict, field::String, value_name = nothing)
    # Accept both String and Symbol keys coming from JSON3
    inner = get(d, field, get(d, Symbol(field), nothing))
    isnothing(inner) && return nothing
    inner isa AbstractDict || return inner   # scalar: return as-is (legacy compat)
    versioned_get(inner, value_name)
end

# Equivalent: .setVersionedVarInList(attrList, itemName, itemValue, valueName, setDefault)
# Creates the field dict if absent; migrates a bare scalar to {default: scalar}.
function versioned_set_field!(d::Dict{String,Any}, field::String, item_value,
                              value_name::String = VERSIONED_DEFAULT_VAL;
                              set_active::Bool = true)
    existing = get(d, field, nothing)
    if isnothing(existing)
        d[field] = Dict{String,Any}()
    elseif existing isa Dict{String,Any}
        nothing  # already the right type — use in-place below
    elseif existing isa AbstractDict
        # JSON3.Object or other non-concrete dict — normalize to Dict{String,Any}
        d[field] = Dict{String,Any}(String(k) => v for (k, v) in existing)
    else
        # Bare scalar — migrate to versioned dict
        d[field] = Dict{String,Any}(VERSIONED_DEFAULT_VAL => existing,
                                    VERSIONED_ACTIVE_KEY   => VERSIONED_DEFAULT_VAL)
    end
    fd    = d[field]::Dict{String,Any}
    entry = get(fd, value_name, nothing)
    if !isnothing(item_value) && is_versioned_entry(entry)
        # A versioned target keeps its history: only the `_latest` leaf is replaced. Replacing the whole
        # entry would drop every earlier `vN` from ccid.json while their stores stay on disk.
        native = json_native(entry)
        version_set!(native, item_value, version_latest(native))
        fd[value_name] = native
        set_active && (fd[VERSIONED_ACTIVE_KEY] = value_name)
    else
        versioned_set!(fd, item_value, value_name; set_active = set_active)
    end
    d
end

# Flat-path writers (labels / label_props / branch_labels) always write `<value_name>.<ext>`, so on a
# versioned `{vN…, _latest}` target `versioned_set_field!` would point `_latest` at v1's path and orphan
# the vN store. Until those writers learn the version-append path, refuse instead of clobbering.
function assert_unversioned_field(d::AbstractDict, field::String, value_name::AbstractString)
    inner = get(d, field, get(d, Symbol(field), nothing))
    inner isa AbstractDict || return nothing
    entry = get(inner, String(value_name), get(inner, Symbol(value_name), nothing))
    is_versioned_entry(entry) && throw(ArgumentError(
        "'$field' entry for value_name '$value_name' is versioned; this writer does not support " *
        "versioned entries yet — refusing to overwrite it"))
    nothing
end

# `versioned_set_field!` for a writer that only knows flat paths — guarded by `assert_unversioned_field`.
function unversioned_set_field!(d::Dict{String,Any}, field::String, item_value,
                                value_name::AbstractString; set_active::Bool = true)
    assert_unversioned_field(d, field, value_name)
    versioned_set_field!(d, field, item_value, String(value_name); set_active = set_active)
end

# ── Convenience: list all user-facing value names (excludes _active) ─────────
function versioned_keys(d::AbstractDict)::Vector{String}
    [string(k) for k in keys(d) if string(k) != VERSIONED_ACTIVE_KEY]
end

"""
    label_props_active_name(lp) -> String

The label set the gating page and its routes open a `label_props` map on (`gating_api.jl` `_active_vn`):
its `_active` when that names a set it has, else its first set in iteration order; "" when empty. Pass
the LOADED image's map (`img.label_props`): a raw ccid read is a `JSON3.Object` in file order, which can
put another set first. `resolve_value_name` keeps its own fallback (a literal `default`).
"""
function label_props_active_name(lp::AbstractDict)::String
    names = versioned_keys(lp)
    isempty(names) && return ""
    act = string(get(lp, VERSIONED_ACTIVE_KEY, get(lp, Symbol(VERSIONED_ACTIVE_KEY), "")))
    act in names ? act : first(names)
end

"""
    label_props_active_pin(lp) -> (pin::String, conflict::Bool)

The `_active` a run must write back to add a label set without moving what the images open on (a run
Claude starts, `run_by_ai`). Two readers answer "which set is active": gating (`label_props_active_name`)
and `resolve_value_name` (`versioned_active`: `_active`, else a literal `default`). The pin is gating's
set when the two agree, or when `resolve_value_name`'s names no set (nothing to keep). `conflict` when
both name real, different sets: any pin moves one of them. Pass the field as the image loader builds it
(`loaded_label_props`), so gating's first set is the one the loaded image has.
"""
function label_props_active_pin(lp::AbstractDict)
    names = versioned_keys(lp)
    isempty(names) && return ("", false)
    gating, resolve = label_props_active_name(lp), versioned_active(lp)
    (resolve in names && resolve != gating) ? ("", true) : (gating, false)
end

# ─────────────────────────────────────────────────────────────────────────────
# Inner-level versioning — multiple VERSIONS per value_name
# ─────────────────────────────────────────────────────────────────────────────
#
# The `versioned_*` helpers above answer "which value_name variant is active?"
# (the OUTER axis: default, dtype, cropped, driftCorrected, …). The `version_*`
# helpers below answer "for a given value_name, which VERSION of its output is
# on disk?" (the INNER axis: v1, v2, v3, …).
#
# On-disk shape — nested inside a versioned_* dict entry:
#   { "filepath": { "default": { "v1": "image.zarr", "v2": "image.zarr", "_latest": "v2" },
#                   "_active": "default" } }
#
# Legacy shape — a bare scalar at the value_name key — is treated as implicit
# v1, so old projects load unchanged and every existing reader keeps working.
#
# Full design: docs/todo/VN_VERSIONING_PLAN.md (Decisions D1, D2, D4).

const LATEST_ACTIVE_KEY = "_latest"
const LATEST_DEFAULT_VAL = "v1"

# True when `x` is an inner versioned entry (has a `_latest` pointer). Handles
# both String and Symbol keys — the same JSON3 gotcha the outer helpers guard.
is_versioned_entry(x)::Bool =
    x isa AbstractDict &&
    (haskey(x, LATEST_ACTIVE_KEY) || haskey(x, Symbol(LATEST_ACTIVE_KEY)))

# Equivalent of `versioned_active`, for the inner axis.
function version_latest(d::AbstractDict)::String
    string(get(d, LATEST_ACTIVE_KEY, get(d, Symbol(LATEST_ACTIVE_KEY), LATEST_DEFAULT_VAL)))
end

# Equivalent of `versioned_get`, for the inner axis. Returns the value stored
# under `version` (or under the latest entry when `version === nothing`).
function version_get(d::AbstractDict, version = nothing)
    ver = isnothing(version) ? version_latest(d) : string(version)
    get(d, ver, get(d, Symbol(ver), nothing))
end

# Equivalent of `versioned_set!`, for the inner axis. Pass `nothing` as
# `item_value` to remove the version entry and reset `_latest` to `v1`
# (mirrors R's NULL behaviour, matching versioned_set!).
function version_set!(d::AbstractDict{String}, item_value, version::String = LATEST_DEFAULT_VAL;
                     set_latest::Bool = true)
    if isnothing(item_value)
        delete!(d, version)
        d[LATEST_ACTIVE_KEY] = LATEST_DEFAULT_VAL
    else
        d[version] = item_value
        if set_latest
            d[LATEST_ACTIVE_KEY] = version
        end
    end
    d
end

# All user-facing version names (excludes `_latest`).
version_keys(d::AbstractDict)::Vector{String} =
    [string(k) for k in keys(d) if string(k) != LATEST_ACTIVE_KEY]

# Every leaf a value_name entry points at, across all its versions: the entry itself when legacy
# (bare scalar / vector), each `vN`'s value when versioned. For callers that act on ALL of a
# value_name's files (size them, delete them) rather than just `_latest`.
version_leaves(entry)::Vector{Any} =
    is_versioned_entry(entry) ? Any[version_get(entry, k) for k in version_keys(entry)] : Any[entry]

# ── Mint the next version key (`v1`, `v2`, …) for a versioned entry. Chooses
# `v<N+1>` where N is the max numeric suffix already present; returns `v1` on
# an empty dict. Non-standard version names ("draft") are ignored by the
# numeric scan, so a hand-labelled version doesn't skew the next mint.
function version_next(d::AbstractDict)::String
    n = 0
    for k in keys(d)
        s = string(k)
        s == LATEST_ACTIVE_KEY && continue
        if startswith(s, "v")
            tail = tryparse(Int, s[2:end])
            (tail !== nothing && tail > n) && (n = tail)
        end
    end
    "v$(n + 1)"
end

# ── P3 chain-pinning helper — parse the `version` param off the raw bag ──────
# The 24 task Params structs that declare `version::Union{String,Nothing}=nothing` all parse the
# incoming `version` field the same way: absent, `nothing`, missing or empty-string ⇒ `nothing`
# (follow `_latest`); any other string ⇒ that string. One canonical helper so a new task's parser
# can't drift into a different tri-state answer (silently coercing missing to "v1", or accepting a
# non-string as valid). Used by `parse_<task>_params(d::AbstractDict)`. Full plan:
# `docs/todo/VN_VERSIONING_PLAN.md` → P3.
function parse_version_pin(d::AbstractDict)::Union{String,Nothing}
    v = get(d, "version", nothing)
    (v === nothing || v === missing) && return nothing
    v isa AbstractString || return nothing
    s = String(v)
    isempty(s) ? nothing : s
end

# ── Tile size / overlap: a pixel count or "auto" ─────────────────────────────
# The segmentation tasks' `blockSize` / `overlap` selects hold strings ("auto", "1024"); saved params
# and chain templates from before hold ints (4096). Both reach the Python runner as one string, which
# resolves "auto" against the frame and the free memory (`tile_budget.py`). Anything else is an error
# here, not a silent default deep in the run.
function tiling_param(v)::String
    s = lowercase(strip(string(v)))
    s == "auto" && return "auto"
    n = tryparse(Float64, s)
    (n === nothing || n < 0 || !isinteger(n)) &&
        throw(ArgumentError("tile size must be a whole number of pixels or \"auto\", got $(repr(v))"))
    string(Int(n))
end

# ── Guarded writer (D6 — mechanically-can't-overwrite invariant). Writes
# `item_value` at `version` (defaults to `version_next(d)`), refusing if that
# key already exists. Updates `_latest` to the version just written.
# Returns the version key.
#
# The unguarded escape hatch is `version_set!` (above) — use it for the legacy
# migration path (P4a) that stamps existing content as `v1` in-place.
function version_write!(d::AbstractDict{String}, item_value;
                        version::Union{AbstractString,Nothing} = nothing)::String
    ver = isnothing(version) ? version_next(d) : string(version)
    (haskey(d, ver) || haskey(d, Symbol(ver))) &&
        error("version_write!: refusing to overwrite existing version $(ver)")
    d[ver] = item_value
    d[LATEST_ACTIVE_KEY] = ver
    ver
end

# ── Given an outer versioned_* dict (`_active`-marked), ensure `value_name`'s
# entry is a versioned entry — wrapping a legacy bare scalar/vector as `v1`.
# Returns the versioned entry (a `Dict{String,Any}`) so the caller can hand
# it straight to `version_write!` for the next version.
#
# This is the writer's on-ramp: the first time a task writes v2 for a
# previously-legacy value_name, the entry must be upgraded in place. No-op if
# already versioned. Errors if the value_name is absent (nothing to upgrade).
function versioned_upgrade_entry!(d::AbstractDict{String}, value_name::AbstractString)
    vn = String(value_name)
    haskey(d, vn) || error("versioned_upgrade_entry!: value_name $(vn) is absent — register it before upgrading")
    entry = d[vn]
    is_versioned_entry(entry) && return entry::AbstractDict
    upgraded = Dict{String,Any}(LATEST_DEFAULT_VAL => entry, LATEST_ACTIVE_KEY => LATEST_DEFAULT_VAL)
    d[vn] = upgraded
    upgraded
end

# ── Composer: read a field, resolving BOTH the value_name axis and the ──────
# version axis. Returns:
#   - the leaf value when the entry is a versioned entry (new shape),
#   - the entry unchanged when it is a bare scalar / vector (legacy shape),
#   - `nothing` if the field is absent.
#
# Callers that need to preserve the old behaviour (return the raw inner value
# for a value_name, regardless of shape) keep using `versioned_get_field`.
# Callers that need the leaf value at a specific version use this.
function versioned_get_field_at(d::AbstractDict, field::String, value_name = nothing;
                                version = nothing)
    inner = versioned_get_field(d, field, value_name)
    isnothing(inner) && return nothing
    is_versioned_entry(inner) || return inner   # legacy: bare scalar / vector
    version_get(inner, version)
end

# ── Given ONE inner value (already resolved on the value_name axis), unwrap ──
# it on the version axis. This is the entry point for helpers that hold a
# struct field like `img.filepath` and index it by value_name themselves —
# they get a value back, then call `unversion_value` to reach the leaf. It's
# the shorter half of `versioned_get_field_at` for callers that don't want to
# pass the whole outer dict + field name.
#
# Legacy (bare scalar / vector) — returns unchanged.
# New shape (versioned entry) — returns `version_get(value, version)`.
function unversion_value(value, version = nothing)
    isnothing(value) && return nothing
    is_versioned_entry(value) || return value
    version_get(value, version)
end

# ── Writer-side helpers ─────────────────────────────────────────────────────
# One pair used by every task that produces an image store — decides where the store lands (flat
# legacy path vs `{value_name}/vN/…` subdir) AND how ccid.json's `filepath` entry records it. Splits
# the responsibility cleanly: `plan_versioned_target` runs BEFORE the store writer (needs the parent
# dir mkpath'd for a new-version subdir), `versioned_filepath_write!` runs INSIDE `commit_state!`
# once the store has been written successfully. Full design + Q1-Q3 rationale:
# `docs/audit/vn-versioning-p4-design.md`.
#
# Semantics — v1 always stays flat (legacy-friendly); only v2+ nest under the vN subdir. This
# preserves the "user projects imported before this landed roundtrip unchanged" property.
"""
    plan_versioned_target(img, value_name, filename) -> (abs_path, rel_path, as_new_version)

Where a task should write its next image store, and how ccid.json should record it. Reads
`keep_previous_version()`.

- Fresh (no prior `img.filepath[value_name]`), OR toggle off:
  `abs = img_zero_dir/{filename}`, `rel = filename`, `as_new_version = false` — legacy overwrite
  semantics.
- Re-run with the toggle on: `abs = img_zero_dir/{value_name}/vN/{filename}`,
  `rel = {value_name}/vN/{filename}`, `as_new_version = true` — appends the next `vN` sibling to
  the existing versioned entry.

Callers `mkpath(dirname(abs_path))` before writing the store when `as_new_version` is true (the
parent dir does not exist yet). The `rel_path` is what lands in `ccid.json` via
`versioned_filepath_write!`.
"""
function plan_versioned_target(img, value_name::AbstractString, filename::AbstractString)
    flat_rel = String(filename)
    flat_abs = joinpath(img_zero_dir(img), flat_rel)
    prior = get(img.filepath, String(value_name), nothing)
    isnothing(prior) && return (flat_abs, flat_rel, false)
    if !keep_previous_version()
        # Toggle off = overwrite the CURRENT version. For an already-versioned entry that is the
        # `_latest` store, not the flat v1 path (which would overwrite v1 and orphan `v2+`).
        is_versioned_entry(prior) || return (flat_abs, flat_rel, false)
        latest_rel = String(version_get(prior))
        return (joinpath(img_zero_dir(img), latest_rel), latest_rel, false)
    end
    # `version_next` needs the versioned inner dict; wrap the legacy scalar in memory for the path
    # calculation only. The ccid.json write path re-does this via `versioned_upgrade_entry!` on the
    # raw dict inside `commit_state!`.
    inner = prior isa AbstractDict ?
                prior :
                Dict{String,Any}(LATEST_DEFAULT_VAL => prior, LATEST_ACTIVE_KEY => LATEST_DEFAULT_VAL)
    next_v = version_next(inner)
    ver_rel = joinpath(String(value_name), next_v, flat_rel)
    (joinpath(img_zero_dir(img), ver_rel), ver_rel, true)
end

"""The `meta` key listing an image's stores (paths relative to its folder, as `filepath` records them)
whose planes run the REVERSE of the image's acquisition settings: a Z flip (`editImages.flip`), and
every version made from one. `acquisition` is kept per image, not per version, so a copy, crop or bin
of such a version mirrors the depth-ordered settings (`inherited_acquisition`). Written only by
`versioned_filepath_write!`; read with `store_z_flipped`."""
const Z_FLIPPED_STORES_KEY = "zFlippedStores"

_meta_entry(meta, k::String) = meta isa AbstractDict ? get(meta, k, get(meta, Symbol(k), nothing)) : nothing

"""Whether `rel_path` (a store of the image whose `meta` this is) runs Z-reversed (`Z_FLIPPED_STORES_KEY`)."""
store_z_flipped(meta, rel_path)::Bool = _store_listed(meta, Z_FLIPPED_STORES_KEY, rel_path)

# Whether `rel_path` is in the store list under `key` (paths compared normalised).
function _store_listed(meta, key::String, rel_path)::Bool
    rel_path isa AbstractString || return false
    stores = _meta_entry(meta, key)
    stores isa AbstractVector || return false
    any(s -> s isa AbstractString && normpath(String(s)) == normpath(String(rel_path)), stores)
end

"""The store a flip (`editImages.flip`) writes; `plan_versioned_target` nests it under `{value_name}/vN/`
for a kept version."""
const FLIP_STORE_FILENAME = "ccidFlipped.ome.zarr"

"""Whether `rel_path` is a flip's store (`FLIP_STORE_FILENAME`): with no `store_z_flipped` record it is an
X/Y flip or a Z flip made before the record existed, so its Z order is not known from the store alone."""
is_flip_store(rel_path) =
    rel_path isa AbstractString && basename(normpath(String(rel_path))) == FLIP_STORE_FILENAME

"""The `meta` key listing stores made from one whose Z order is not recorded (`is_flip_store` with no
`store_z_flipped` record, or another store in this list): their order is unknown from the stores alone,
and `store_z_reversed` answers for them only when the image never had a Z flip. A list, not a pointer to
the store each was made from: that store can be overwritten later. Written only by
`versioned_filepath_write!`."""
const Z_ORDER_UNKNOWN_KEY = "zOrderUnknownStores"

"""Whether `rel_path` is in `Z_ORDER_UNKNOWN_KEY`: made from a store whose Z order is not recorded."""
store_z_unknown(meta, rel_path)::Bool = _store_listed(meta, Z_ORDER_UNKNOWN_KEY, rel_path)

_meta_dict!(raw::Dict{String,Any}) = (m = get(raw, "meta", nothing);
    raw["meta"] = m isa Dict{String,Any} ? m : m isa AbstractDict ? json_native(m) : Dict{String,Any}())

# Add `rel_path` to (`on`) or drop it from the store list under `key`; leaves `meta` alone when unchanged.
function _set_store_listed!(raw::Dict{String,Any}, key::String, rel_path::AbstractString, on::Bool)
    on == _store_listed(get(raw, "meta", nothing), key, rel_path) && return
    m = _meta_dict!(raw)
    stores = String[String(s) for s in something(_meta_entry(m, key), String[])
                    if s isa AbstractString && normpath(String(s)) != normpath(String(rel_path))]
    on && push!(stores, String(rel_path))
    delete!(m, key)
    isempty(stores) || (m[key] = stores)
end

"""
    versioned_filepath_write!(raw, value_name, rel_path; as_new_version, from = nothing, z_flip = false)

Inside `commit_state!`, record `filepath[value_name] = rel_path` — either overwrite semantics
(`versioned_set_field!`, legacy scalar shape) or version-append (`versioned_upgrade_entry!` +
`version_write!`, D6-guarded so an existing `vN` can't be clobbered).

`from` is the store the new one was made from (its `filepath` value) and `z_flip` whether the task
reversed Z: the new store runs Z-reversed (`store_z_flipped`) when exactly one of them says so. A
writer that passes neither (an import) records a store in the source's own order. When `from`'s order
is not recorded (a flip's store with no record, or a store made from one), neither is the new store's:
it is listed under `Z_ORDER_UNKNOWN_KEY` instead, even when it overwrites `from` in place.

`as_new_version=true` requires a prior entry at `filepath[value_name]` — `plan_versioned_target`
guarantees this by only returning `true` when there's a prior. If misused (no prior), errors; the
outer `commit_state!` typically swallows the error and logs it, so callers that don't route through
`plan_versioned_target` first will silently no-op the ccid.json write.
"""
function versioned_filepath_write!(raw::Dict{String,Any}, value_name::AbstractString,
                                    rel_path::AbstractString; as_new_version::Bool,
                                    from::Union{AbstractString,Nothing} = nothing, z_flip::Bool = false)
    meta0 = get(raw, "meta", nothing)                                      # before the input is overwritten
    flipped = store_z_flipped(meta0, from) ⊻ z_flip
    unknown = !isnothing(from) && !store_z_flipped(meta0, from) &&
              (is_flip_store(from) || store_z_unknown(meta0, from))
    if as_new_version
        existing = get(raw, "filepath", nothing)
        (existing isa AbstractDict && (haskey(existing, value_name) ||
                                        haskey(existing, Symbol(value_name)))) ||
            error("versioned_filepath_write!: as_new_version requires a prior filepath[$(value_name)] entry")
        # `read_ccid_raw` only normalizes TOP-LEVEL keys — nested values (the outer value_name dict
        # AND the inner versioned entry when one already exists) are JSON3 objects with Symbol keys,
        # which the mutating `versioned_*` helpers can't write into. `json_native` deep-normalizes so
        # both `versioned_upgrade_entry!` and the subsequent `version_write!` mutate concrete
        # `Dict{String,Any}` all the way down. See the JSON3 gotcha in `app/CLAUDE.md`.
        outer = existing isa Dict{String,Any} ? existing : json_native(existing)
        raw["filepath"] = outer
        inner = versioned_upgrade_entry!(outer, String(value_name))
        version_write!(inner, String(rel_path))
    else
        versioned_set_field!(raw, "filepath", String(rel_path), String(value_name))
    end
    _set_store_listed!(raw, Z_FLIPPED_STORES_KEY, rel_path, flipped && !unknown)
    _set_store_listed!(raw, Z_ORDER_UNKNOWN_KEY, rel_path, unknown)
end

# Read a ccid.json / project.json into a String-keyed Dict{String,Any} ready for the versioned_*
# helpers. JSON3 yields Symbol keys that make `get(d, "field", …)` silently miss (see the JSON3
# gotcha in CLAUDE.md); this is the one place that normalizes them. Use it instead of hand-rolling
# `Dict{String,Any}(String(k) => v for (k, v) in JSON3.read(read(path, String)))`.
# The write counterpart is `write_json_atomic` (app/src/utils.jl) — read here, mutate via the
# `versioned_*` helpers, write back there. Never `open(path, "w")` a ccid.json yourself.
read_ccid_raw(path::AbstractString)::Dict{String,Any} =
    Dict{String,Any}(String(k) => v for (k, v) in read_state_json(path))

# The indices `_downsample` (`plotting/plot_data.jl`) and its pair/triple variants keep: `cap` of `1:n`
# at an even stride, both ends kept (a cap of 1 keeps the first — `range(1, n; length = 1)` throws for
# n > 1). `1:n` when n ≤ cap or cap ≤ 0.
function _downsample_keep(n::Int, cap::Int)::Vector{Int}
    (n <= cap || cap <= 0) && return collect(1:n)
    cap == 1 && return [1]
    round.(Int, range(1, n; length = cap))
end
