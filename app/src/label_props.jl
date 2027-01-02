using HDF5
using DataFrames
using JSON3

# HDF5.jl / the underlying libhdf5 we link is NOT thread-safe: concurrent `h5open` (even on different
# files) from parallel tasks can crash or corrupt. This is the single Julia HDF5 chokepoint — every
# read/write here goes through `_with_h5`, which serialises access under one process-wide lock. It's a
# no-op under `-t 1`, and the safety net once the server runs multithreaded (parallel API handlers AND
# the scheduler's per-image task functions, both of which land here). ReentrantLock so a task that
# nests HDF5 calls doesn't self-deadlock.
const _HDF5_LOCK = ReentrantLock()
_with_h5(f::Function, path::AbstractString, mode::AbstractString="r") =
    lock(() -> h5open(f, path, mode), _HDF5_LOCK)

# ── LabelProps — Julia-native lazy reader for AnnData .h5ad ──────────────────────
#
# Mirrors the old Python `LabelPropsView` (inst/py/label_props_view.py) but reads
# H5AD directly via HDF5.jl — pure Julia, no Python on the read path (ARCHITECTURE.md).
# Lazy: column selection / row filter / sort are recorded as pending state; HDF5 I/O
# happens only inside `as_df` (opened in a `do` block, so no leaked handles).
#
# H5AD layout (see docs/DATAMODEL.md):
#   /X                 float32 (n_obs × n_var) — morphology + intensity matrix
#   /obs/_index        string-array — cell label IDs
#   /var/_index        string-array — feature names (= columns of X)
#   /obsm/spatial      float32 (n_obs × n_spatial) — centroids
#   /obsm/temporal     float32 (n_obs × 1) — timepoint (timecourse only)
#   /uns/spatial_cols  string-array — names for obsm/spatial columns
#   /uns/temporal_cols string-array — names for obsm/temporal columns
#   /uns/intensity_measure  scalar string — "mean" | "median"
#
# AnnData encodes some columns non-trivially (categorical = categories+codes group;
# sparse = csr/csc with data/indices/indptr). This reader dispatches on the
# `encoding-type` attribute and handles dense `array` + `string-array`/`string`
# (+ `categorical` for obs); it raises on sparse/unknown rather than misreading.

# @kwdef so the lazy-state / flag / write-staging fields carry their defaults here — callers
# construct with just `path`/`value_name`/`channel_names` (see `label_props` below) and adding a
# field is a one-line change with no positional call-site edits.
@kwdef mutable struct LabelProps
    path::String                              # absolute path to the .h5ad
    value_name::String = "default"
    channel_names::Union{Vector{String},Nothing} = nothing  # from the image, for channel renaming
    sel_cols::Union{Vector{String},Nothing} = nothing   # requested columns (nothing ⇒ all)
    filter_labels::Union{Vector{Int},Nothing} = nothing # row filter by label (nothing ⇒ all rows)
    sort_col::Union{String,Nothing} = nothing
    sort_rev::Bool = false
    include_x::Bool = true                     # include var (X) columns when no explicit selection
    include_obs::Bool = true                   # include obs columns
    rename_channels::Bool = false              # map intensity var names → channel names
    pending_obs::Union{DataFrame,Nothing} = nothing   # staged obs columns to write (label + cols); flushed by save!
    pending_drop::Union{Vector{String},Nothing} = nothing # staged obs column names to delete; flushed by save!
    pending_drop_obsm::Union{Vector{String},Nothing} = nothing # staged obsm keys to delete; flushed by save!
end

"""
    label_props(img::CciaImage; value_name=nothing)
    label_props(h5ad_path::AbstractString; channel_names=nothing, value_name="default")

Construct a lazy `LabelProps` view. The image form resolves the `.h5ad` under
`{task_dir}/labelProps/` via the versioned `label_props` field; the path form is for
tests / REPL use.
"""
function label_props(img::CciaImage; value_name=nothing, version=nothing)
    inner = isnothing(value_name) ? versioned_get(img.label_props) :
            get(img.label_props, string(value_name), nothing)
    filename = unversion_value(inner, version)
    isnothing(filename) && error("No labelProps for value_name=$(value_name) on image $(img.uid)")
    path = joinpath(img_label_props_dir(img), filename)
    cn = channel_names(img; value_name=value_name)
    LabelProps(; path=path, value_name=string(something(value_name, "default")), channel_names=cn)
end

function label_props(h5ad_path::AbstractString; channel_names=nothing, value_name="default")
    LabelProps(; path=String(h5ad_path), value_name=String(value_name), channel_names=channel_names)
end

"""
    branch_props(img, value_name) -> LabelProps

The view of a skeleton's per-branch table (`{value_name}__branch.h5ad`), its `mean_intensity_{i}` columns
named by the image's ACTIVE channel names — the list `segment.branching` resolved the picked channels
against. `label_props(img; value_name)` is the cell table and does not know a skeleton.
"""
branch_props(img::CciaImage, value_name::AbstractString) =
    label_props(img_branch_props_path(img, value_name); value_name = value_name,
                channel_names = channel_names(img))

# ── Fluent, lazy column/row selection (each returns the view) ────────────────────

_add_cols!(lp::LabelProps, cols) = begin
    isnothing(lp.sel_cols) && (lp.sel_cols = String[])
    for c in cols
        c in lp.sel_cols || push!(lp.sel_cols, String(c))
    end
    lp
end

"""Select explicit columns (var, obs, or centroid names). Only these are read."""
select_cols(lp::LabelProps, cols) = _add_cols!(lp, cols)
const view_cols = select_cols

"""Add the per-channel intensity columns to the selection."""
view_channel_cols(lp::LabelProps) = _add_cols!(lp, channel_columns(lp))

"""Add the centroid columns to the selection — the explicit spatial axes (`centroid_x`/`_y`/`_z`,
present only) plus the temporal `centroid_t`. `order` selects the spatial axes BY AXIS
(`order=[:x,:y,:z]`), never positionally."""
view_centroid_cols(lp::LabelProps; order=nothing) =
    _add_cols!(lp, vcat(centroid_columns(lp; order=order), temporal_columns(lp)))

"""Ensure the label column is selected (it is always returned regardless)."""
view_label_col(lp::LabelProps) = lp

"""
Filter rows to the given label IDs (applied at read time).

**Intersection semantics:** the result contains exactly the file rows whose label is in `vals`.
Requested IDs that are absent from the file are silently skipped — no row, no `NaN`, no error —
so the output has `≤ length(vals)` rows and order follows the file, not `vals`. Callers that need
to know which IDs were missing should diff `vals` against the returned `label` column. (The gating
engine / population manager rely on this skip-missing behaviour when filtering to pop members.)
"""
function filter_rows(lp::LabelProps, vals; by::Symbol=:label)
    by === :label || error("filter_rows: only by=:label is supported (got $by)")
    lp.filter_labels = collect(Int, vals)
    lp
end

"""Sort the resulting DataFrame by a column."""
function sort_by(lp::LabelProps, col; rev::Bool=false)
    lp.sort_col = String(col)
    lp.sort_rev = rev
    lp
end

"""Map intensity var names to image channel names in the output (if available)."""
rename_channels!(lp::LabelProps, on::Bool=true) = (lp.rename_channels = on; lp)

# ── AnnData decode helpers ───────────────────────────────────────────────────────

_enc(obj) = haskey(HDF5.attrs(obj), "encoding-type") ?
            String(HDF5.read_attribute(obj, "encoding-type")) : ""

# Read a 1-D dataset/group as a Julia vector, dispatching on AnnData encoding-type.
function _read_anndata_vector(parent, name)
    obj = parent[name]
    enc = _enc(obj)
    if obj isa HDF5.Group
        if enc == "categorical"
            codes = read(obj["codes"])                    # 0-based integer codes
            cats  = _as_strings(read(obj["categories"]))
            return [c < 0 ? missing : cats[c + 1] for c in codes]
        elseif enc == "nullable-string-array"
            vals, mask = _as_strings(read(obj["values"])), read(obj["mask"])
            return [Bool(m) ? missing : v for (v, m) in zip(vals, mask)]
        else
            error("LabelProps: unsupported group encoding '$enc' for '$name'")
        end
    end
    data = read(obj)
    if enc in ("csr_matrix", "csc_matrix")
        error("LabelProps: sparse '$enc' columns are not supported yet ('$name')")
    end
    data isa AbstractString ? data : data   # dense array or string-array
end

# always Vector{String} — `collect(String, …)` keeps an empty array typed as String[]
# (a broadcast `String.(x)` over an empty Union{}-eltype HDF5 read yields Vector{Union{}})
_as_strings(x) = x isa AbstractString ? [x] : collect(String, x)
# pandas 3 + anndata ≥0.13 write strings as a `nullable-string-array` group (`values` + `mask`);
# Cecelia's own writer (`write_h5ad_atomic`) pins the dataset form, but a table from elsewhere may not
_as_strings(x::AbstractDict) = _as_strings(x["values"])

# Orient X so we can slice a single feature column lazily. AnnData writes (n_obs, n_var)
# C-order; HDF5.jl may report dims reversed, so detect which axis is `var`.
function _var_axis(dset, n_obs::Int, n_var::Int)::Int
    sz = size(dset)
    sz[1] == n_var && sz[2] == n_obs && return 1   # (n_var, n_obs)
    sz[1] == n_obs && sz[2] == n_var && return 2   # (n_obs, n_var)
    error("LabelProps: /X dims $sz do not match (n_obs=$n_obs, n_var=$n_var)")
end

_read_feature(dset, j::Int, var_axis::Int) = var_axis == 1 ? dset[j, :] : dset[:, j]

function _read_obsm_col(fid, group::String, idx::Int, n_obs::Int, n_dim::Int)
    dset = fid["obsm/$group"]
    sz = size(dset)
    if sz == (n_dim, n_obs)
        return dset[idx, :]
    elseif sz == (n_obs, n_dim)
        return dset[:, idx]
    else
        error("LabelProps: obsm/$group dims $sz do not match (n_obs=$n_obs, n_dim=$n_dim)")
    end
end

# ── Metadata helpers (cheap; open the file briefly) ──────────────────────────────

"""Feature names (var_names) or obs column names."""
function col_names(lp::LabelProps; data_type::Symbol=:vars)::Vector{String}
    _with_h5(lp.path, "r") do fid
        if data_type === :vars
            return _as_strings(read(fid["var/_index"]))
        elseif data_type === :obs
            cols = haskey(HDF5.attrs(fid["obs"]), "column-order") ?
                   _as_strings(HDF5.read_attribute(fid["obs"], "column-order")) : String[]
            return cols
        else
            error("col_names: data_type must be :vars or :obs")
        end
    end
end

# Suffixes of obs columns `{prefix}{suffix}` in `cols` (e.g. `col_names(lp; data_type = :obs)`).
_obs_suffixes(cols, prefix::AbstractString) =
    [c[ncodeunits(prefix)+1:end] for c in cols if startswith(c, prefix) && ncodeunits(c) > ncodeunits(prefix)]

"""
    n_obs(lp) -> Int

Number of observations (cells) — the length of the obs index. Reads the dataset **dims only**
(no column materialised), so it's a cheap count for QC/banking. `0` if the file has no obs index.
"""
n_obs(lp::LabelProps)::Int = _with_h5(_n_obs, lp.path, "r")
_n_obs(fid)::Int = haskey(fid, "obs/_index") ?
    (idx = fid["obs/_index"]; Int(first(size(idx isa HDF5.Group ? idx["values"] : idx)))) : 0

"""The statistic a cell table's intensities are: `"mean"` or `"median"`."""
table_intensity_measure(lp::LabelProps)::String = _with_h5(_intensity_measure, lp.path, "r")
_intensity_measure(fid) = haskey(fid, "uns/intensity_measure") ?
                          String(read(fid["uns/intensity_measure"])) : "mean"

"""Per-channel intensity var names (e.g. `mean_intensity_0`). Renamed to channel names if requested."""
function channel_columns(lp::LabelProps; as_channel_names::Bool=false)::Vector{String}
    _with_h5(lp.path, "r") do fid
        vars = _as_strings(read(fid["var/_index"]))
        measure = _intensity_measure(fid)
        pat = Regex("(^|_)$(measure)_intensity_\\d+\$")
        cols = filter(v -> occursin(pat, v), vars)
        if as_channel_names && !isnothing(lp.channel_names)
            return [_channel_label(c, lp.channel_names) for c in cols]
        end
        return cols
    end
end

const _INTENSITY_COL_RE = r"^(?:(?<prefix>[a-z]+)_)?(?:mean|median)_intensity_(?<idx>\d+)$"

# the 0-based channel index an intensity column measures ("nuc_mean_intensity_2" → 2), or nothing
_channel_index(varname::AbstractString) =
    (m = match(_INTENSITY_COL_RE, varname); isnothing(m) ? nothing : parse(Int, m[:idx]))

# An intensity column, or a per-track aggregate of one (`mean_intensity_0.mean`), split into the
# column's prefix (`nuc_mean_intensity_`), its channel index and the aggregate suffix (`.mean`, or "").
# An aggregate is one of `_TRACK_NUM_AGG_SUFFIXES` (track_props.jl) or `_TRACK_BOUT_SUFFIXES`
# (track_bouts.jl) — never any dotted tail.
_agg_suffix(c::AbstractString) =
    (all_ = (_TRACK_NUM_AGG_SUFFIXES..., _TRACK_BOUT_SUFFIXES...); i = findfirst(s -> endswith(c, s), all_); i === nothing ? "" : all_[i])
function _split_channel_column(c::AbstractString)
    i = _channel_index(c)
    i === nothing || return (head = replace(c, r"\d+$" => ""), idx = i, tail = "")
    tail = _agg_suffix(c)
    base = c[1:end-ncodeunits(tail)]
    (isempty(tail) || _channel_index(base) === nothing) && return nothing
    (head = replace(base, r"\d+$" => ""), idx = _channel_index(base), tail = tail)
end

"""Obs column of channel `c`'s per-cell clipped-voxel count — `measure_utils.clipped_obs_column`."""
clipped_obs_column(c::Integer) = "clipped_voxels_$(c)"
const _CLIPPED_OBS_RE = r"^clipped_voxels_(\d+)$"

# The other column family named by channel index: a clipped-voxel count (`clipped_voxels_1`, or its
# per-track aggregate or share `clipped_voxels_1.mean` / `.0`; qc/clipped_cells.jl). `nothing` for any
# other column.
function _split_clipped_column(c::AbstractString)
    dot = findfirst('.', c)
    m = match(_CLIPPED_OBS_RE, dot === nothing ? c : c[1:prevind(c, dot)])
    m === nothing ? nothing : (idx = parse(Int, m[1]), tail = dot === nothing ? "" : c[dot:end])
end
# `c` as the intensity column of the same channel, so matching a clipped count across images follows the
# intensity columns' rules. `head` = the measure to name it by: the one `cols` use, or one channel would
# have two columns. Anything else: itself.
function _as_intensity_column(c::AbstractString; head::AbstractString = "mean_intensity_")
    cl = _split_clipped_column(c)
    cl === nothing ? String(c) : "$head$(cl.idx)"
end
_is_channel_indexed(c::AbstractString) = _split_channel_column(_as_intensity_column(c)) !== nothing

"""
    match_channel_columns(cols, ref_names, names) -> (; cols, remapped, problems)

Raw intensity columns read on one image (channel names `ref_names`) re-pointed at another image's
column for the SAME channel name (`names`) — a copied gate (`docs/POPULATION.md` → *Gating pop types &
copy across images*). Gates are the one place raw columns are stored (they belong to one image), so this
is `canonical_channel_columns` on the source followed by `resolve_channel_columns` on the target — the
same rules as every other channel lookup. Returns:

- `cols` — `cols` in order, each intensity column or clipped-voxel count (and per-track aggregate
  `mean_intensity_0.mean`) re-indexed for the other image; every other column unchanged.
- `remapped` — the `(from, to, channel)` that changed.
- `problems` — the `(column, channel, why)` with no right answer: `why = :absent` (the channel is not
  on the other image) or `:ambiguous` (the name is on more than one channel of either image).

Either image without registered names, or a column past the reference's names: unchanged — there is
nothing to match, and refusing would block every image without names.
"""
function match_channel_columns(cols, ref_names::Union{Nothing,AbstractVector},
                               names::Union{Nothing,AbstractVector})
    out = String.(collect(cols))
    remapped = @NamedTuple{from::String, to::String, channel::String}[]
    problems = @NamedTuple{column::String, channel::String, why::Symbol}[]
    (isnothing(ref_names) || isnothing(names) || isempty(ref_names) || isempty(names)) &&
        return (; cols = out, remapped, problems)
    refs = String.(collect(ref_names)); ref_lc = lowercase.(refs)
    # a clipped count follows its channel's intensity, by the measure these columns use
    head = any(c -> startswith(c, "median_intensity_"), out) ? "median_intensity_" : "mean_intensity_"
    asked = _as_intensity_column.(out; head)
    named = canonical_channel_columns(asked, refs)
    # the target's columns for the measures `cols` use (`mean_intensity_`, `nuc_mean_intensity_`, …)
    heads = unique(sp.head for sp in (_split_channel_column(c) for c in asked) if sp !== nothing)
    r = resolve_channel_columns(named, ["$h$i" for h in heads for i in 0:length(names)-1], names)
    amb = Set(p.column for p in r.problems if p.why == :ambiguous)   # `:absent` ones fall through below
    for (k, c) in enumerate(out)
        sp = _split_channel_column(asked[k])
        (sp === nothing || sp.idx + 1 > length(refs)) && continue
        channel = refs[sp.idx + 1]
        if count(==(ref_lc[sp.idx + 1]), ref_lc) > 1 || named[k] in amb
            push!(problems, (column = c, channel = channel, why = :ambiguous))
        elseif r.cols[k] == named[k]                     # the name resolved to no column there
            push!(problems, (column = c, channel = channel, why = :absent))
        elseif r.cols[k] != asked[k]
            cl = _split_clipped_column(c)
            out[k] = cl === nothing ? r.cols[k] : clipped_obs_column(_channel_index(r.cols[k])) * cl.tail
            push!(remapped, (from = c, to = out[k], channel = channel))
        end
    end
    unique!(problems)
    (; cols = out, remapped, problems)
end

"""One phrase per unmatched column, for a skip reason or a task error: `CD4 (mean_intensity_0) not on this image`."""
describe_channel_problems(ps) =
    join(("$(p.channel)$(p.column == p.channel ? "" : " ($(p.column))") " *
          (p.why === :absent ? "not on this image" : "on more than one channel") for p in ps), "; ")

"""
    resolve_segment_channel_columns(segments, cols; branch = false) -> (; names, cols, problems)

For a run that pools `cols` across `segments` — `(img, value_name)` pairs, the FIRST the one a legacy
raw selection was picked on:

- `names` — `cols` with intensity columns as channel NAMES (`canonical_channel_columns` against the
  first segment; a selection already by name is unchanged). What a run stores and its output is named by.
- `cols` — per segment (parallel to `segments`), each name as that segment's own column
  (`resolve_channel_columns`) — for a reader that wants raw columns (a Python runner).
- `problems` — one `"<uID>/<vn>: …"` per segment that lacks a channel another one has, or holds its
  name twice.

`pop_df` / `pop_df_multi` resolve names per image by themselves; a pooled task calls this for the stored
names and for the per-segment check (`as_df` drops a column it cannot find, which a pooled read would
otherwise turn into a silently missing column on one image). `branch`: the segments are skeletons,
read through `branch_props`, instead of cell tables.
"""
function resolve_segment_channel_columns(segments, cols; branch::Bool = false)
    own = Vector{Vector{String}}(); problems = String[]
    want = String.(collect(cols))
    isempty(segments) && return (; names = want, cols = own, problems)
    # no column can be a channel of any segment (no raw intensity column, no channel name in it): nothing
    # to name or check, so skip opening every segment's table (a heatmap of HMM states, …). A skeleton's
    # channels are the active ones, also when an image version shares its name (`branch_props`).
    lc = Set{String}()
    for (img, vn) in segments
        union!(lc, lowercase.(something(channel_names(img; value_name = branch ? nothing : vn), String[])))
    end
    maybe_chan(c) = _split_channel_column(c) !== nothing || any(n -> occursin(n, lowercase(c)), lc)
    any(maybe_chan, want) || return (; names = want, cols = [copy(want) for _ in segments], problems)
    tables = map(segments) do (img, vn)
        lp = branch ? branch_props(img, vn) : label_props(img; value_name = vn)
        (vars = isfile(lp.path) ? col_names(lp; data_type = :vars) : String[],
         obs = isfile(lp.path) ? col_names(lp; data_type = :obs) : String[],
         chans = lp.channel_names)
    end
    ref = first(tables)
    names = canonical_channel_columns(want, ref.chans; shadow = vcat(ref.vars, ref.obs))
    resolved = [resolve_channel_columns(names, t.vars, t.chans) for t in tables]
    on(r, k) = _split_channel_column(r.cols[k]) !== nothing
    is_chan = [on(first(resolved), k) for k in eachindex(names)]
    # a channel of a later segment only: absent on the others, unless they hold a real column of that name
    later = [!is_chan[k] && any(r -> on(r, k), resolved) for k in eachindex(names)]
    for ((img, vn), t, r) in zip(segments, tables, resolved)
        ps = collect(r.problems)
        for (k, c) in enumerate(r.cols)
            (is_chan[k] || (later[k] && !(c in t.vars || c in t.obs))) && !on(r, k) &&
                push!(ps, (column = names[k], channel = names[k], why = :absent))
        end
        push!(own, r.cols)
        isempty(ps) || push!(problems, "$(img.uid)$(isnothing(vn) ? "" : "/$vn"): " *
                                       describe_channel_problems(unique(ps)))
    end
    (; names, cols = own, problems)
end

# How many image channels a set of intensity columns covers: the highest channel index + 1, NOT the
# column count — a label set with a secondary store (nuc, cell, …) measures every channel twice
# (`mean_intensity_0`, `nuc_mean_intensity_0`, …), so 11 channels arrive as 22 columns.
n_channels_covered(cols) = maximum((i + 1 for i in (_channel_index(c) for c in cols) if i !== nothing); init = 0)

# map "mean_intensity_3" → channel_names[4]; "nuc_mean_intensity_0" → "nuc_<ch0>"
function _channel_label(varname::String, chans::Vector{String})
    m = match(_INTENSITY_COL_RE, varname)
    isnothing(m) && return varname
    idx = parse(Int, m[:idx])
    idx + 1 > length(chans) && return varname
    isnothing(m[:prefix]) ? chans[idx + 1] : "$(m[:prefix])_$(chans[idx + 1])"
end

# ── Channels are identified by NAME (docs/todo/CHANNEL_NAMES_PLAN.md) ───────────────────────────
#
# Intensity columns are STORED by channel index (`mean_intensity_1`), but a param, a stored feature list
# or a plot request names them by channel NAME (`CD4`, `nuc_CD4`, per-track `CD4.mean`), and each image
# resolves the name to its own column — so images with channels in different orders pool one marker per
# column, and a name never silently means "whatever sits at index 1 here". These two functions are the
# ONE resolver pair (Julia; `label_props_utils.py` mirrors the rules for notebooks):
#
#   canonical_channel_columns  raw → name, against the image the columns were picked on (legacy params,
#                              old sidecars, gates being copied)
#   resolve_channel_columns    name → this image's raw column, with `:absent` / `:ambiguous` problems
#
# Rules: names compare case-insensitively (`mem-TOM` / `mem-Tom` is one channel); a name on two channels
# is ambiguous, never last-wins; a real column of that name (raw var, `area`, obs) wins over a channel
# alias, and canonicalising never produces a name a real column shadows; anything that is not a channel
# column passes through untouched.

# A pick saved as the old reader's 0-based placeholder (`Ch1` = channel 1, optionally `nuc_`-prefixed)
# that matches a channel only in another case (`CH1`, channel 0 — how those images' names now read, and
# bioformats2raw's label) is the same spelling for a different channel: report it, never resolve it.
# Both ways round: a kept `Ch1` on this image (ZEN's channel 0, or a legacy placeholder off its own
# position — a register output's `Ch0 (cycle 1), Ch0 (cycle 2), Ch1`, where `Ch1` is a cycle's channel 1)
# is not matched by a `CH1`/`ch1` pick either. An exact-case `Ch1` still resolves — the string alone
# can't say which it meant.
const _CH_PLACEHOLDER = r"(?:^|_)Ch\d+$"
_legacy_placeholder_shift(want::AbstractString, have::AbstractString) =
    want != have && (occursin(_CH_PLACEHOLDER, want) || occursin(_CH_PLACEHOLDER, have))

# The raw columns channel name `c` sits on (`_channel_label_index` `ix`, names `chans`), or `nothing` —
# the ONE name lookup behind `resolve_channel_columns`, `as_df` and `selectable_cols`.
function _channel_hits(ix, c::AbstractString, chans)
    hit = get(ix, lowercase(c), nothing)
    hit === nothing && return nothing
    length(hit) == 1 && _legacy_placeholder_shift(c, _channel_label(only(hit), String.(collect(chans)))) &&
        return nothing
    hit
end

# lowercase channel label → the raw var columns carrying it (more than one = ambiguous on this image)
function _channel_label_index(var_names, chans)::Dict{String,Vector{String}}
    ix = Dict{String,Vector{String}}()
    (chans === nothing || isempty(chans)) && return ix
    cs = String.(collect(chans))
    for v in String.(collect(var_names))
        d = _channel_label(v, cs)
        d == v && continue                       # not an intensity column (or past the registered names)
        push!(get!(ix, lowercase(d), String[]), v)
    end
    ix
end

"""
    canonical_channel_columns(cols, chans; shadow=()) -> Vector{String}

`cols` with every raw intensity column (`mean_intensity_0`, `nuc_mean_intensity_2`, per-track
`mean_intensity_0.mean`) replaced by its channel NAME on the image whose channel names are `chans`
(`CD4`, `nuc_CD4`, `CD4.mean`). Everything else is returned unchanged — including a raw column past the
registered names, or when `chans` is `nothing`/empty (nothing to name it by; every image then agrees by
index, as before). A name that a real column in `shadow` already carries (a channel called `area`, or
its per-track `area.mean`) stays raw, so the result always resolves back to the same column.
"""
function canonical_channel_columns(cols, chans; shadow=())::Vector{String}
    out = String.(collect(cols))
    (chans === nothing || isempty(chans)) && return out
    cs = String.(collect(chans))
    sh = Set(lowercase.(String.(collect(shadow))))
    lc = lowercase.(cs)
    for (k, c) in enumerate(out)
        sp = _split_channel_column(c)
        (sp === nothing || sp.idx + 1 > length(cs)) && continue
        count(==(lc[sp.idx + 1]), lc) > 1 && continue           # duplicated name: the index is the only identity
        name = _channel_label("$(sp.head)$(sp.idx)", cs) * sp.tail
        base = name[1:end-ncodeunits(sp.tail)]
        # `area` shadows channel `area`; on a track table `area.mean` shadows `area.mean` too
        (lowercase(base) in sh || lowercase(name) in sh) && continue
        out[k] = name
    end
    out
end

# Morphology/intensity `var` columns are quantitative by construction — an integer-valued one
# (`euler_number`, voxel-count `area`) is STILL numeric. The categorical heuristic (`_is_categorical_col`)
# is only for `obs` columns (hmm.state, clusters, generation — written as anndata categoricals). So the
# measure type of a var column is always numeric; only an obs measure defers to detection. This is the
# structural rule that replaces the old R `config.yml parameters.labelStats` per-column map.
#
# A channel measure arrives by NAME (`_named_measure`), so the set carries each intensity column's name
# beside its raw form — otherwise a named channel would fall through to the categorical heuristic, and a
# marker whose cells sit on a few integer levels would plot as category fractions.
function _var_measure_set(img::CciaImage, value_name)::Set{String}
    vn = resolve_value_name(img, value_name)
    try
        raw = String.(col_names(label_props(img; value_name=vn); data_type=:vars))
        Set(vcat(raw, canonical_channel_columns(raw, channel_names(img; value_name=vn); shadow=raw)))
    catch
        Set{String}()
    end
end

# every image's: one of them may have been measured without a column the others have
_var_measure_set(imgs::AbstractVector{<:CciaImage}, value_name)::Set{String} =
    reduce(union!, (_var_measure_set(i, value_name) for i in imgs); init = Set{String}())

"""
    resolve_channel_columns(cols, var_names, chans) -> (; cols, problems)

Each of `cols` as THIS image's column (`var_names`, channel names `chans`): a column the table has is
kept (a raw name, `area`, …); a channel name — any case, optionally prefixed (`nuc_CD4`) or with a
per-track aggregate suffix (`CD4.mean`, one of `_TRACK_NUM_AGG_SUFFIXES`) — becomes the raw column it sits on here; anything else passes through
(an obs column, a track-table column; the read decides whether it exists). `problems` holds
`(column, channel, why)` with `why = :ambiguous` when the name sits on more than one channel here, and
`:absent` when a `Ch<n>` spelling, on either side, matches only in another case (`Ch1` vs `CH1` may be
different channels — `_legacy_placeholder_shift`). Any other name on NO channel here is not a problem at
this level — it may be an obs column; callers that know it is a channel check with `selectable_cols`
(`missing_columns`).
"""
function resolve_channel_columns(cols, var_names, chans)
    vset = Set(String.(collect(var_names)))
    ix = _channel_label_index(var_names, chans)
    out = String.(collect(cols))
    problems = @NamedTuple{column::String, channel::String, why::Symbol}[]
    for (k, c) in enumerate(out)
        c in vset && continue
        hit = get(ix, lowercase(c), nothing); tail = ""
        if hit === nothing                       # `CD4.mean` → base `CD4` + a known aggregate suffix
            tail = _agg_suffix(c)
            isempty(tail) && continue
            hit = get(ix, lowercase(c[1:end-ncodeunits(tail)]), nothing)
            hit === nothing && continue
        end
        if length(hit) > 1
            push!(problems, (column = c, channel = c, why = :ambiguous))
        elseif _channel_hits(ix, c[1:end-ncodeunits(tail)], chans) === nothing   # an old 0-based `Ch<n>` pick
            push!(problems, (column = c, channel = c, why = :absent))
        else
            out[k] = only(hit) * tail
        end
    end
    (; cols = out, problems)
end

# Centroids are stored in obsm and labelled explicitly: `centroid_x`/`centroid_y`/`centroid_z` (present
# axes only) in `uns/spatial_cols`, and `centroid_t` in `uns/temporal_cols`. Names are written explicitly
# at measurement time and by the migration (docs/todo/CENTROID_AXES_PLAN.md); the reader takes them
# verbatim — there is NO positional `centroid-N` fallback (run the migration on pre-existing data).
# Every consumer selects by axis name, never by position (the celltrackR x,y,z-vs-skimage z,y,x mismatch
# makes positional reads a silent 2D bug). `axis_of` is the one place that parses an axis from a name.
axis_of(col::AbstractString)::Symbol = Symbol(match(r"^centroid_([xyzt])$", col)[1])

"""
    is_spatial_axis(col) -> Bool

Is `col` a SPATIAL centroid column (`centroid_x`/`_y`/`_z`) — i.e. one whose values carry a physical
pixel size and can be converted to µm by `scale_centroids!`?

`centroid_t` is deliberately **false**: it is a frame index, not a length, and is never scaled (see
`scale_centroids!`). The one predicate for "does the pixel scale apply to this column", used by the
gating display/eval paths and the spatial-unit migration so they cannot disagree about which axes are
physical.
"""
is_spatial_axis(col::AbstractString)::Bool = occursin(r"^centroid_[xyz]$", col)

_read_uns_strings(fid, key) = haskey(fid, key) ? _as_strings(read(fid[key])) : String[]

# `centroid-N` (skimage's positional names) and a bare `t` are NOT acceptable anywhere — measurement
# and the migration write explicit axis names. Fail loudly the moment a stale/un-migrated file is read,
# rather than silently mis-mapping axes (docs/todo/CENTROID_AXES_PLAN.md).
function _check_centroid_names(names::Vector{String}, kind::Symbol)::Vector{String}
    pat = kind === :spatial ? r"^centroid_[xyz]$" : r"^centroid_t$"
    for n in names
        occursin(pat, n) || error(
            "LabelProps: non-explicit $kind centroid name '$n' — expected " *
            (kind === :spatial ? "centroid_x/_y/_z" : "centroid_t") *
            ". This file predates the centroid-axis rename; run the migration " *
            "(docs/todo/CENTROID_AXES_PLAN.md).")
    end
    names
end
_spatial_uns(fid)  = _check_centroid_names(_read_uns_strings(fid, "uns/spatial_cols"), :spatial)
_temporal_uns(fid) = _check_centroid_names(_read_uns_strings(fid, "uns/temporal_cols"), :temporal)

"""Spatial centroid column names (`centroid_x`/`_y`/`_z`, present axes only, verbatim from
`uns/spatial_cols`). `order` selects BY AXIS — `order=[:x,:y,:z]` returns the present axes in that
order (z dropped for 2D), never a positional slice. Mirrors the old R `LabelPropsView.centroid_columns`.
Errors on a pre-migration `centroid-N` file."""
function centroid_columns(lp::LabelProps; order=nothing)::Vector{String}
    cols = _with_h5(lp.path, "r") do fid
        _spatial_uns(fid)
    end
    isnothing(order) && return cols
    want = ["centroid_$(lowercase(string(a)))" for a in order]
    filter(in(cols), want)
end

"""Temporal column name (`["centroid_t"]`; empty for non-timecourse) — verbatim from `uns/temporal_cols`."""
function temporal_columns(lp::LabelProps)::Vector{String}
    _with_h5(lp.path, "r") do fid
        _temporal_uns(fid)
    end
end

"""
    scale_centroids!(df, img_or_sizes) -> df

Scale whichever of `centroid_x`/`_y`/`_z` are present on `df` from **pixels to µm**, in place, each
column by ITS OWN axis resolution (`physical_size_for_axis(…, axis_of(col))`) — never by tail
position, so a 2D frame is handled correctly. A centroid column that is absent is skipped; a frame
with none is returned untouched.

THE one pixel→µm conversion for centroids. Every consumer that needs physical coordinates calls this
(`pop_df(…; centroids = :physical)`, `track_measures`, `detectAggregates`, `cellContacts`), rather than
re-deriving `[sz, sy, sx] × centroid` — five copies of that expression is how the two-coordinate-system
bug in tracking (PR #491) stayed invisible. `img_or_sizes` is a `CciaImage` or the `[sz, sy, sx]` vector
from `img_physical_sizes`. The Python mirror is `label_props_utils.scale_centroids`.

`centroid_t` is deliberately NOT scaled — it stays a FRAME index (same choice as btrack in PR #491:
scaling time silently redefines every frame-counted parameter, and it is what the column means on
disk). Convert with `img_physical_sizes(img)[2]` (minutes/frame) if you need physical time.

**Centroids are stored in pixels on disk, always** (docs/DATAMODEL.md) — this converts on READ only,
and nothing writes scaled centroids back.
"""
function scale_centroids!(df::DataFrame, sizes::AbstractVector{<:Real})::DataFrame
    for col in names(df)
        occursin(r"^centroid_[xyz]$", col) || continue
        df[!, col] = Float64.(df[!, col]) .* physical_size_for_axis(sizes, axis_of(col))
    end
    df
end
scale_centroids!(df::DataFrame, img::CciaImage)::DataFrame =
    scale_centroids!(df, first(img_physical_sizes(img)))

# ── uns: whole-array metadata that isn't per-row ──────────────────────────────────
# `obs`/`X`/`obsm` are per-LABEL and belong in the DataFrame path above. `uns` is everything else a
# producer attached to the file — for the branch sidecar, the anisotropy grid (`aniso_*`) and its
# `orientation_meta` descriptor. Read it here, in the one file allowed to touch HDF5 directly.
#
# **DIMENSION ORDER IS REVERSED.** HDF5 stores C-order; Julia reads column-major, so a numpy array
# written as `(T, y_boxes, x_boxes, 2)` arrives as `(2, x_boxes, y_boxes, T)` — every axis flipped,
# including the two box axes, which are the same length and so would swap SILENTLY. That is exactly
# the positional-read bug the centroid-axis rename was about. `uns_array` therefore returns the
# array in the PRODUCER's order by default; pass `as_stored=true` for the raw Julia layout.

"""Keys present under `uns` (datasets and groups alike)."""
uns_keys(lp::LabelProps)::Vector{String} =
    _with_h5(lp.path, "r") do fid
        haskey(fid, "uns") ? sort!(String[k for k in keys(fid["uns"])]) : String[]
    end

"""
    uns_array(lp, key; as_stored=false) -> Array | nothing

A numeric array from `uns`, in the PRODUCER's (numpy) dimension order — so
`uns_array(lp, "orientation_eigvec")` is indexed `[t, y_box, x_box, vec, component]`, matching
`docs/SEGMENTATION.md` and `cecelia.utils.anisotropy_utils`. `nothing` when the key is absent or
is a group rather than a dataset.

`as_stored=true` skips the reversal and hands back HDF5's raw Julia layout — only for a caller
that genuinely wants it. Everything else should take the default; see the note above for why a
positional read of the raw layout is a silent bug.
"""
function uns_array(lp::LabelProps, key::AbstractString; as_stored::Bool=false)
    _with_h5(lp.path, "r") do fid
        path = "uns/" * String(key)
        haskey(fid, path) || return nothing
        obj = fid[path]
        obj isa HDF5.Dataset || return nothing
        a = read(obj)
        (as_stored || !(a isa AbstractArray) || ndims(a) < 2) ? a :
            permutedims(a, reverse(1:ndims(a)))
    end
end

"""
    uns_dict(lp, key) -> Dict{String,Any} | nothing

A GROUP under `uns` (e.g. `orientation_meta`) as a flat Dict of its scalar/array members. Strings come
back as `String`, arrays in producer order (same reversal rule as `uns_array`). `nothing` when the
key is absent or is a dataset rather than a group.
"""
function uns_dict(lp::LabelProps, key::AbstractString)
    _with_h5(lp.path, "r") do fid
        path = "uns/" * String(key)
        haskey(fid, path) || return nothing
        grp = fid[path]
        grp isa HDF5.Group || return nothing
        out = Dict{String,Any}()
        for k in keys(grp)
            o = grp[k]
            o isa HDF5.Dataset || continue
            v = read(o)
            v = v isa AbstractArray && ndims(v) >= 2 ? permutedims(v, reverse(1:ndims(v))) : v
            out[String(k)] = v isa AbstractString ? String(v) :
                             (v isa AbstractArray{<:Cstring} || eltype(v) <: Cstring) ?
                                 _as_strings(v) : v
        end
        out
    end
end

"""
    branch_paths(lp) -> (offsets, coords, axes) | nothing

A branch table's drawn polylines (`segment.branching`, `python/cecelia/utils/skeleton_paths.py`):
row `i` (1-based, obs order) is `coords[offsets[i]+1:offsets[i+1], :]`, voxel index of its frame,
columns named by `axes` (e.g. `["z","y","x"]`). `nothing` for a table written without them.
"""
function branch_paths(lp::LabelProps)
    paths = uns_dict(lp, "paths")
    (paths === nothing || !haskey(paths, "offsets") || !haskey(paths, "coords")) && return nothing
    axes = _with_h5(lp.path, "r") do fid
        _read_uns_strings(fid, "uns/path_axes")
    end
    coords = Matrix{Float32}(reshape(paths["coords"], :, length(axes)))
    (Vector{Int}(paths["offsets"]), coords, axes)
end

"""
    uns_df(lp, key) -> DataFrame | nothing

A pandas DataFrame stored under `uns` (AnnData's `encoding-type: dataframe`) — e.g. the branch
sidecar's `orientation_summary`, one row per anisotropy frame. `nothing` when the key is absent or holds
something other than a dataframe.

Unlike `uns_array` there is no axis reversal to worry about: each column is its own 1-D dataset.
"""
function uns_df(lp::LabelProps, key::AbstractString)
    _with_h5(lp.path, "r") do fid
        path = "uns/" * String(key)
        haskey(fid, path) || return nothing
        grp = fid[path]
        (grp isa HDF5.Group && _enc(grp) == "dataframe") || return nothing
        cols = haskey(HDF5.attrs(grp), "column-order") ?
               _as_strings(HDF5.read_attribute(grp, "column-order")) : String[]
        df = DataFrame()
        for c in cols
            haskey(grp, c) && (df[!, c] = _read_anndata_vector(grp, c))
        end
        df
    end
end

"""
    spatial_graph_edges(path) -> (; value_name, label, t, i, j)

A neighbour graph (`spatialAnalysis.cellNeighbours` → `spatialGraph/{suffix}.h5ad`): each node's identity
(obs `valueName` + `label`, and `_t` when built per timepoint, else `nothing`) and its edges, once each
(`i < j`, 1-based node rows), from squidpy's `obsp/spatial_connectivities` (CSR). A delaunay or radius
graph stores each edge both ways; a kNN graph is directed (a cell's k nearest need not list it back),
so an edge is the pair in either direction, never only the upper triangle. Self-loops are not edges. Not a cell
table — its obs index is the node row, not a label, and its coordinates carry no axis names — so it has
its own reader here rather than `as_df`; positions come from the cell tables, by label.
"""
function spatial_graph_edges(path::AbstractString)
    _with_h5(path, "r") do fid
        obs = fid["obs"]
        value_name = String[ismissing(v) ? "" : String(v) for v in _read_anndata_vector(obs, "valueName")]
        label = Int.(_read_anndata_vector(obs, "label"))
        t = haskey(obs, "_t") ? Int[round(Int, x) for x in _read_anndata_vector(obs, "_t")] : nothing
        key = "obsp/spatial_connectivities"
        pairs = Set{Tuple{Int,Int}}()
        if haskey(fid, key)
            g = fid[key]
            _enc(g) == "csr_matrix" || error("spatial_graph_edges: '$key' is '$(_enc(g))', expected csr_matrix")
            indptr = read(g["indptr"]); indices = read(g["indices"])
            for r in 1:(length(indptr) - 1), k in (indptr[r] + 1):indptr[r + 1]
                c = Int(indices[k]) + 1
                c == r || push!(pairs, minmax(r, c))
            end
        end
        e = sort!(collect(pairs))
        (; value_name, label, t, i = first.(e), j = last.(e))
    end
end

"""
    spatial_graph_window_grid(path) -> NamedTuple | nothing

A FIXED-WINDOW graph's grid (`spatialAnalysis.cellNeighbours`, method `windows`;
`spatial_utils.window_grid`): `(; window_size, tile, axes, shape)` — µm, axis names in the order of
`shape` (`["y", "x"]` for columns through Z), tiles per axis. `nothing` for a cell-to-cell graph.
"""
function spatial_graph_window_grid(path::AbstractString)
    _with_h5(path, "r") do fid
        haskey(fid, "uns/method") || return nothing
        m = read(fid["uns/method"])
        (m isa AbstractString && m == "windows") || return nothing
        (; window_size = Float64(read(fid["uns/windowSize"])), tile = Float64(read(fid["uns/tile"])),
           axes = _as_strings(read(fid["uns/gridAxes"])), shape = Int.(vec(read(fid["uns/gridShape"]))))
    end
end

uns_keys(path::AbstractString) = uns_keys(label_props(path))
uns_array(path::AbstractString, key::AbstractString; kwargs...) =
    uns_array(label_props(path), key; kwargs...)
uns_dict(path::AbstractString, key::AbstractString) = uns_dict(label_props(path), key)
uns_df(path::AbstractString, key::AbstractString) = uns_df(label_props(path), key)

# ── Which names a selection can resolve (shared by `as_df` and `selectable_cols`) ──────────────────

# The name → source index `as_df` resolves a column selection against — metadata only (var index,
# obs column order, centroid uns), no column data. Centroids map BOTH the on-disk name and its
# explicit `centroid_{axis}` alias to the same obsm column, so a consumer can select "centroid_x" even
# on a legacy file that stores "centroid-0" (normalisation lives in _explicit_*_names). This is the
# legacy bridge that lets the code deploy before the data migration (CENTROID_AXES_PLAN.md). Guard on
# read: a file carrying `centroid-N`/bare-`t` is rejected outright (errors), so those names can NEVER
# reach a returned DataFrame. Convert the file first (CENTROID_AXES_PLAN.md).
function _col_index(fid, lp::LabelProps)
    var_names = _as_strings(read(fid["var/_index"]))
    var_idx = Dict(v => i for (i, v) in enumerate(var_names))
    cent_map = Dict{String,Tuple{String,Int,Int}}()     # centroid name → (group, position, ndim)
    raw_spatial  = _spatial_uns(fid)
    raw_temporal = _temporal_uns(fid)
    n_sp = length(raw_spatial); n_tp = length(raw_temporal)
    for (i, c) in enumerate(raw_spatial);  cent_map[c] = ("spatial", i, n_sp);  end
    for (i, c) in enumerate(raw_temporal); cent_map[c] = ("temporal", i, n_tp); end
    obs_cols = haskey(HDF5.attrs(fid["obs"]), "column-order") ?
               _as_strings(HDF5.read_attribute(fid["obs"], "column-order")) : String[]
    (; var_names, var_idx,
       chan_ix = _channel_label_index(var_names, lp.channel_names),
       chans = something(lp.channel_names, String[]),
       cent_map, all_centroid_cols = vcat(raw_spatial, raw_temporal), obs_cols)
end

# would `as_df` return column `c` if selected? (raw var name, channel display name, centroid, obs, label)
_selectable(ix, c::AbstractString) = c == "label" || haskey(ix.var_idx, c) ||
                                     length(something(_channel_hits(ix.chan_ix, c, ix.chans), ())) == 1 ||
                                     haskey(ix.cent_map, c) || c in ix.obs_cols

"""
    selectable_cols(lp, cols) -> Vector{String}

The subset of `cols` that `select_cols(lp, cols) |> as_df` would actually return — decided from the
file's metadata alone (no column data read), by the same resolution `as_df` uses, so "absent here"
cannot disagree with what a read would give. For a cheap "does this table have X?" check.
"""
selectable_cols(lp::LabelProps, cols)::Vector{String} =
    _with_h5(lp.path, "r") do fid
        ix = _col_index(fid, lp)
        String[String(c) for c in cols if _selectable(ix, String(c))]
    end

# ── Terminal: materialise the DataFrame (the only place HDF5 I/O happens) ─────────

"""
    as_df(lp; include_x=lp.include_x, include_obs=lp.include_obs) -> DataFrame

Reads only the requested columns from disk. Always includes a `label` column.
"""
function as_df(lp::LabelProps; include_x::Bool=lp.include_x, include_obs::Bool=lp.include_obs)::DataFrame
    stamp = file_stamp(lp.path)                    # before the open — see `_obs_labels`
    _with_h5(lp.path, "r") do fid
        # ── index + sizes ──
        labels = copy(_obs_labels(fid, lp.path, stamp))   # a copy: the frame's column is the caller's to sort
        n_obs = length(labels)
        ix = _col_index(fid, lp)
        (; var_names, var_idx, chan_ix, cent_map, all_centroid_cols, obs_cols) = ix
        n_var = length(var_names)
        chans = something(lp.channel_names, String[])

        # ── resolve which columns to read ──
        # var columns are recorded as (raw name to read, output name). A requested channel DISPLAY name
        # (e.g. "CD4"/"nuc_CD4") resolves to its raw `{measure}_intensity_{i}` column and is returned
        # under the requested name, by the rules of `resolve_channel_columns` (any case; a name on two
        # channels throws) — inherited by every caller (pop_df/gating/plots/notebooks). Raw names match
        # FIRST, so gate eval (which passes raw `{measure}_intensity_{i}`) is unaffected.
        local var_reads::Vector{Tuple{String,String}}, cent_cols::Vector{String}, ocols::Vector{String}
        if isnothing(lp.sel_cols)
            var_reads = include_x ? [(v, lp.rename_channels ? _channel_label(v, chans) : v) for v in var_names] :
                                    Tuple{String,String}[]
            cent_cols = all_centroid_cols
            ocols     = include_obs ? obs_cols : String[]
        else
            sel = lp.sel_cols
            var_reads = Tuple{String,String}[]
            for c in sel
                if haskey(var_idx, c)                                   # raw name → existing behaviour
                    push!(var_reads, (c, lp.rename_channels ? _channel_label(c, chans) : c))
                elseif (hit = _channel_hits(chan_ix, c, chans)) !== nothing   # channel name → raw, keep the name
                    length(hit) == 1 || throw(ArgumentError(
                        "channel name \"$c\" is on more than one channel of $(basename(lp.path)) " *
                        "($(join(hit, ", "))) — rename one of them"))
                    push!(var_reads, (only(hit), c))
                end
            end
            cent_cols   = [c for c in sel if haskey(cent_map, c)]
            ocols       = [c for c in sel if c in obs_cols]
            unknown = [c for c in sel if !_selectable(ix, c)]
            isempty(unknown) || @warn "LabelProps: ignoring unknown columns $unknown"
        end

        # ── row filter (compute kept indices once) ──
        keep = isnothing(lp.filter_labels) ? Colon() :
               findall(in(Set(lp.filter_labels)), labels)

        df = DataFrame()
        df.label = keep === Colon() ? labels : labels[keep]

        # var columns (lazy per-column hyperslab read from X) — (raw name to read, output name)
        if !isempty(var_reads)
            Xds = fid["X"]
            vax = _var_axis(Xds, n_obs, n_var)
            for (rawname, outname) in var_reads
                col = _read_feature(Xds, var_idx[rawname], vax)
                df[!, outname] = keep === Colon() ? col : col[keep]
            end
        end

        # centroid columns (from obsm)
        for c in cent_cols
            grp, pos, n_dim = cent_map[c]
            col = _read_obsm_col(fid, grp, pos, n_obs, n_dim)
            df[!, c] = keep === Colon() ? col : col[keep]
        end

        # obs columns
        for c in ocols
            col = _read_anndata_vector(fid["obs"], c)
            df[!, c] = keep === Colon() ? col : col[keep]
        end

        # ── sort ──
        if !isnothing(lp.sort_col) && lp.sort_col in names(df)
            sort!(df, lp.sort_col; rev=lp.sort_rev)
        end
        return df
    end
end

# The parsed label index of a cell table, kept server-wide per file (mtime + size): `obs/_index` is one
# string per cell, and reading + parsing it was most of a narrow read — 0.16 s of a 0.2 s two-column
# read at 608k cells, paid again by every gate-plot, stats and overlay read of the same table.
# `stamp` is the file's identity taken BEFORE `fid` was opened: an atomic rewrite landing after that can
# only file the new labels under the OLD stamp, which no later read asks for — never the old labels under
# the new one. And a read whose file changed while it ran is not kept at all.
const _OBS_LABELS_CACHE = BoundedCache(16)
function _obs_labels(fid, path::AbstractString, stamp::String)::Vector
    # replaced between the stamp and the open: `fid` may be either file, so read it, cache nothing
    file_stamp(path) == stamp || return _maybe_int.(_as_strings(read(fid["obs/_index"])))
    hit = cache_get(_OBS_LABELS_CACHE, String(path), stamp)
    hit === nothing || return something(hit)
    labels = _maybe_int.(_as_strings(read(fid["obs/_index"])))
    file_stamp(path) == stamp && cache_put!(_OBS_LABELS_CACHE, String(path), stamp, labels)
    labels
end

# label IDs are integers stored as strings; keep Int when possible
_maybe_int(s::AbstractString) = something(tryparse(Int, s), s)
_maybe_int(x::Integer) = Int(x)
_maybe_int(x::Real) = Int(round(x))

"""Read the full feature matrix as a DataFrame (convenience for analysis)."""
as_matrix(lp::LabelProps) = as_df(lp; include_x=true, include_obs=false)

"""
    obsm_keys(lp) -> Vector{String}

Names of the `obsm` matrices present in the file (e.g. `["spatial", "temporal", "X_umap"]`).
"""
function obsm_keys(lp::LabelProps)::Vector{String}
    _with_h5(lp.path, "r") do fid
        haskey(fid, "obsm") ? collect(String, keys(fid["obsm"])) : String[]
    end
end

"""
    obsm(lp, key) -> Matrix{Float64}   (n_obs × k, obs order)

Read a full `obsm` matrix (e.g. an embedding `"X_umap"`) in obs order — pair with the `label`
column from `as_df` for alignment. Returns a `0×0` matrix if the key is absent. The Python
`LabelPropsView.obsm` is the mirror; both write via `add_obsm`. Orientation is auto-detected
(AnnData writes `(n_obs, k)` C-order; HDF5.jl may report it transposed).
"""
function obsm(lp::LabelProps, key::AbstractString)::Matrix{Float64}
    _with_h5(lp.path, "r") do fid
        haskey(fid, "obsm/$key") || return Matrix{Float64}(undef, 0, 0)
        n_obs = _n_obs(fid)   # dims only — parsing the index (one string per cell) was most of the read
        dset  = fid["obsm/$key"]
        data  = read(dset)
        m = Matrix{Float64}(data)
        # orient to (n_obs × k): AnnData stores (n_obs, k); HDF5.jl may report (k, n_obs)
        return size(m, 1) == n_obs ? m : permutedims(m)
    end
end

# ── Write path: stage obs columns, flush with save! ──────────────────────────────
#
# The reader's mirror image: you read a label-keyed DataFrame (`as_df`), you write a
# label-keyed DataFrame (`add_obs` then `save!`). Same chain idiom in Julia and Python
# (`LabelPropsView.add_obs(...).save()`), so there is one way to touch H5AD storage and
# no guessing (docs/DATAMODEL.md). Julia writes the 1-D obs columns it computes directly
# via HDF5.jl with the correct AnnData encoding; structural changes (X/var, new files)
# remain Python-anndata's job (the modules that own those files).

"""
    add_obs(lp, df::DataFrame) -> lp

Stage obs columns to write. `df` must have a `label` column plus one column per obs field;
values are aligned to the file's obs index **by label** at `save!` time (labels absent from
`df` get `NaN`). Repeated `add_obs` calls accumulate (later columns win on name clash).
Floating-point columns only (track measures, etc.); terminal verb is `save!`.

Non-numeric columns (String / Symbol / Bool etc.) are refused **at entry** with a named-column
error rather than throwing deep inside `save!`'s `Float64(v)` cast — otherwise a categorical or
string obs sent through this path fails halfway through the write with a stack trace naming a
generic `Float64` conversion. Use [`write_categorical_obs`](@ref) for categorical / string columns.
"""
function add_obs(lp::LabelProps, df::DataFrame)
    "label" in names(df) || error("add_obs: DataFrame needs a `label` column")
    _assert_float_convertible(df)
    if isnothing(lp.pending_obs)
        lp.pending_obs = copy(df)
    else
        lp.pending_obs = outerjoin(lp.pending_obs, df; on=:label, makeunique=false)
    end
    lp
end

# Reject non-numeric columns (excluding `label` and the temporal column set) at `add_obs` entry.
# The write path coerces via `Float64(v)`, which throws a MethodError deep in `save!` if a column
# holds Strings — the user then sees "no method matching Float64(::String)" with no column name.
# Missing / nothing entries are allowed (they map to NaN in `save!`); Bool is refused because it
# would coerce silently to 0.0/1.0 and misrepresent the semantic (use categorical for those).
function _assert_float_convertible(df::DataFrame)
    for c in names(df)
        c == "label" && continue
        col = df[!, c]
        eltype(col) === Missing && continue
        # Cheap acceptor: numeric elements OR missing/nothing. Bool intentionally rejected
        # (see docstring); Symbol / String / arbitrary structs land in the fallback.
        ok = all(v -> ismissing(v) || v === nothing || (v isa Real && !(v isa Bool)), col)
        ok || error("add_obs: column `$c` is not numeric (eltype=$(eltype(col))). " *
                    "Use write_categorical_obs for String / categorical / Bool columns.")
    end
end

"""
    drop_obs(lp, names) -> lp

Stage obs columns to delete (by name). Names absent from the file are ignored (idempotent).
Flushed by `save!`. Use to invalidate derived columns whose source changed — e.g. the
tracking task drops stale `live.cell.*` / `live.track.*` measures when it writes new tracks.
Combine with `add_obs` in one chain; drops and adds are applied in the same `save!`.
"""
function drop_obs(lp::LabelProps, names)
    isnothing(lp.pending_drop) && (lp.pending_drop = String[])
    for nm in names
        nm = String(nm)
        nm in lp.pending_drop || push!(lp.pending_drop, nm)
    end
    lp
end

"""
    drop_obsm(lp, keys) -> lp

Stage `obsm` matrices to delete (by key, e.g. `"X_umap.default"`). Absent keys are ignored
(idempotent). Flushed by `save!` alongside any obs adds/drops — the per-run delete
(`analysis_runs.jl`) uses it to take a clustering run's embedding with its cluster column.
"""
function drop_obsm(lp::LabelProps, keys)
    isnothing(lp.pending_drop_obsm) && (lp.pending_drop_obsm = String[])
    for k in keys
        k = String(k)
        k in lp.pending_drop_obsm || push!(lp.pending_drop_obsm, k)
    end
    lp
end

# ── Curried chain forms ──────────────────────────────────────────────────────────
# Single-argument variants of the pipe verbs that capture the second argument and return
# `lp -> verb(lp, …)`, so chains read without the `v -> verb(v, …)` lambda:
#
#     label_props(path) |> select_cols(cols) |> add_obs(df) |> save!
#
# Arity disambiguates these from the two-argument methods above (Julia never confuses `f(x)` with
# `f(lp, x)`); the argument is typed to exclude `LabelProps` so a stray one-arg call can't silently
# return a closure. Terminal verbs (`as_df`, `save!`) and the no-arg views already pipe directly.
select_cols(cols::Union{AbstractString,AbstractVector}) = lp -> select_cols(lp, cols)
filter_rows(vals::AbstractVector; by::Symbol=:label)    = lp -> filter_rows(lp, vals; by=by)
sort_by(col::Union{AbstractString,Symbol}; rev::Bool=false) = lp -> sort_by(lp, col; rev=rev)
add_obs(df::DataFrame)                                  = lp -> add_obs(lp, df)
drop_obs(names::AbstractVector)                         = lp -> drop_obs(lp, names)
drop_obsm(keys::AbstractVector)                         = lp -> drop_obsm(lp, keys)

"""
    save!(lp) -> lp

Terminal write: flush the obs columns staged by `add_obs`/`drop_obs` into the `.h5ad`, in
place. Added columns become `/obs/<name>` float64 datasets with AnnData attrs
`encoding-type="array"`, `encoding-version="0.2.0"`; adds align by label to the existing obs
index (unset labels → `NaN`). One open/write/close (batched) — no whole-file rewrite. No-op if
nothing is staged.

Write order is deliberate for **crash safety**, reconciling the opposite needs of adds and drops:
1. write all added datasets (a new dataset must exist *before* `column-order` lists it);
2. write the final `column-order` = old + adds − drops (this both lists the adds and de-lists
   the drops — a dropped name is removed from the listing *before* its dataset is deleted);
3. delete the dropped datasets last.
A crash at any point leaves a readable file: orphan datasets (written-but-unlisted, or
dropped-but-undeleted) are simply ignored by the reader and by `anndata`. Do not reorder.
"""
function save!(lp::LabelProps)
    (isnothing(lp.pending_obs) && isnothing(lp.pending_drop) && isnothing(lp.pending_drop_obsm)) && return lp
    drops   = something(lp.pending_drop, String[])
    obsm_drops = something(lp.pending_drop_obsm, String[])
    pend    = lp.pending_obs
    valcols = isnothing(pend) ? String[] : filter(!=("label"), names(pend))
    plabels = isnothing(pend) ? Int[] : _maybe_int.(pend.label)
    # A column staged in BOTH drop and add is a re-add — the add wins (matches the Python writer's
    # drop-before-add contract). Without this, the drop would de-list and delete the just-written
    # dataset (e.g. overwriting a categorical hmm.state with a numeric one in one chain).
    drops = filter(c -> c ∉ valcols, drops)

    _with_h5(lp.path, "r+") do fid
        obs        = fid["obs"]
        idx_labels = _maybe_int.(_as_strings(read(obs["_index"])))
        rowof      = Dict(l => i for (i, l) in enumerate(idx_labels))
        n          = length(idx_labels)

        colorder = haskey(HDF5.attrs(obs), "column-order") ?
                   _as_strings(HDF5.read_attribute(obs, "column-order")) : String[]

        # (1) write added datasets first — a dataset must exist before column-order names it.
        for c in valcols
            arr = fill(NaN, n)
            src = pend[!, c]
            for (k, lab) in enumerate(plabels)
                r = get(rowof, lab, 0)
                r == 0 && continue
                v = src[k]
                arr[r] = (ismissing(v) || v === nothing) ? NaN : Float64(v)
            end
            haskey(obs, c) && HDF5.delete_object(obs, c)   # overwrite existing
            obs[c] = arr
            attrs(obs[c])["encoding-type"]    = "array"
            attrs(obs[c])["encoding-version"] = "0.2.0"
            c in colorder || push!(colorder, c)
        end

        # (2) write final column-order = old + adds − drops (de-lists drops before deletion).
        filter!(c -> c ∉ drops, colorder)
        haskey(HDF5.attrs(obs), "column-order") && HDF5.delete_attribute(obs, "column-order")
        attrs(obs)["column-order"] = colorder

        # (3) delete dropped datasets last (now unreferenced by column-order).
        for c in drops
            haskey(obs, c) && HDF5.delete_object(obs, c)
        end

        # (4) obsm matrices — nothing lists them, so a plain delete is already crash-safe.
        if !isempty(obsm_drops) && haskey(fid, "obsm")
            for k in obsm_drops
                haskey(fid["obsm"], k) && HDF5.delete_object(fid["obsm"], k)
            end
        end
    end

    lp.pending_obs  = nothing
    lp.pending_drop = nothing
    lp.pending_drop_obsm = nothing
    lp
end

# ── Categorical / string obs write (via Python anndata) ──────────────────────────
# `save!` above writes NUMERIC obs columns only (plain float64 arrays via HDF5.jl). Categorical
# columns (HMM states, cluster ids) and string columns (HMM transitions like "1_2") need anndata's
# categorical encoding (categories + codes), so they are written through a Python subprocess
# (py/tasks/labels/write_categorical_obs_run.py) — the same "new encodings are Python's job" split
# as the per-track table (docs/DATAMODEL.md, docs/ARCHITECTURE.md). The reader above already decodes
# categoricals, so once written these round-trip like any obs column.

"""
Typed shape of one categorical obs column for [`write_categorical_obs`](@ref). `values` is
aligned to `labels`; a `missing` / `nothing` entry (or a label absent from the column) is left
unset (category code -1 → NaN).

Introduced so a shape drift on the caller side is a **construction-time error with the field name**
(`CategoricalObsColumn: no field 'lables'`) rather than the deep, generic
`ERROR: type NamedTuple has no field labels` the Python writer used to throw from the middle of
the subprocess when a caller misspelled a field. `write_categorical_obs` accepts either the struct
or the historical `(; name, labels, values)` NamedTuple shape — the coercer names the offending
column in either case.
"""
struct CategoricalObsColumn
    name::String
    labels::Vector{Int}
    values::Vector{Any}
end

CategoricalObsColumn(; name::AbstractString, labels, values) =
    CategoricalObsColumn(String(name), collect(Int, labels),
        Any[v === missing ? nothing : (v isa AbstractString ? String(v) : v) for v in values])

# Coerce ONE input entry to `CategoricalObsColumn`. Accepts the struct itself (idempotent),
# an `AbstractDict` with the three fields, or a NamedTuple / any object exposing `.name` / `.labels`
# / `.values` (the historical shape callers still pass). Missing fields are named in the error.
function _to_categorical_obs_column(c)::CategoricalObsColumn
    c isa CategoricalObsColumn && return c
    if c isa AbstractDict
        for k in ("name", "labels", "values")
            haskey(c, k) || haskey(c, Symbol(k)) ||
                error("CategoricalObsColumn: missing field `$k` in dict entry")
        end
        get_k(k) = haskey(c, k) ? c[k] : c[Symbol(k)]
        return CategoricalObsColumn(; name = get_k("name"), labels = get_k("labels"),
                                     values = get_k("values"))
    end
    for f in (:name, :labels, :values)
        hasproperty(c, f) ||
            error("CategoricalObsColumn: entry of type $(typeof(c)) is missing property `$f`")
    end
    CategoricalObsColumn(; name = getproperty(c, :name), labels = getproperty(c, :labels),
                          values = getproperty(c, :values))
end

"""
    write_categorical_obs(props_path, columns; drop=String[], on_log, on_process) -> Bool

Write/replace categorical obs columns in an existing labelProps `.h5ad`. `columns` is a vector
of [`CategoricalObsColumn`](@ref) (or dict / NamedTuple entries with the same fields; both
shapes are coerced at entry via `_to_categorical_obs_column`). `values` aligned to `labels`; a
`missing`/`nothing` value or a label absent from the column is left unset (category code -1 → NaN).
`drop` removes obs columns first. Runs the Python writer as a subprocess via `python_bin_path()`;
returns success.
"""
function write_categorical_obs(props_path::AbstractString, columns::AbstractVector;
                               drop::AbstractVector=String[],
                               on_log::Function     = line -> println(line),
                               on_process::Function = _ -> nothing)::Bool
    isfile(props_path) || (on_log("[ERROR] No labelProps: $props_path"); return false)
    coerced = CategoricalObsColumn[_to_categorical_obs_column(c) for c in columns]
    cols = [(; name = c.name, labels = c.labels, values = c.values) for c in coerced]
    # props_path = {img._dir}/labelProps/{vn}.h5ad → up two dirs reaches img._dir
    run_py("writers/write_categorical_obs_run.py",
        (; filepath = String(props_path), columns = cols, drop = String.(collect(drop))),
        task_run_dir(dirname(dirname(props_path)));
        on_log = on_log, on_process = on_process)
end
