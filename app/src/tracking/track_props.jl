# ── track_props — per-track property table (compute-on-read) ─────────────────────
#
# Ports R `cciaImage$tracksInfo` (docs/TRACKING.md). A track's properties are its
# motility measures (precomputed in {vn}__tracks.h5ad) PLUS on-read aggregates of any per-CELL
# column (intensity, morphology, hmm.state, …) over the track's cells. Compute-on-read — nothing
# extra is stored, so track properties never go stale and need no re-run when new cell measures
# appear (same "derive, don't duplicate" choice as the track DataFrame itself).
#
# This is the data source for track-gating (pop_type="track") and per-track summary plots.

using Statistics: mean, median, std, quantile
using DataFrames: DataFrame, groupby, combine, leftjoin, rename!, nrow, allowmissing!

# finite-only reductions (cells with NaN/missing in a measure are skipped, like R na.rm=TRUE)
_finite_vals(x) = Float64[Float64(v) for v in x if v isa Real && isfinite(v)]

# Up to this many distinct INTEGER levels still reads as a categorical code set (e.g. hmm.state ∈
# {1,2,3}) rather than a numeric count. A spread-out integer column (area, neighbour counts over a
# wide range) exceeds it and stays numeric.
const _MAX_CATEGORICAL_LEVELS = 20

# Spatial-analysis obs columns that are quantities, not code sets — see the name-rule in
# `_is_categorical_col`. `contact#`/`is.aggregate`/`is.isolated` are 0/1 flags whose MEAN is the
# fraction in contact / aggregated / alone (a named aggregate run suffixes them `#<name>`);
# `aggregate.frames#` is how many frames an event lasts and `aggregate.preceded#` a 0–1 share;
# `contained_by#` is a 0–1 enclosure share (its mean is the average
# enclosure); `contains_n#` is a count of held cells; `min_distance#` and `edge_dist#` are µm
# (`inside#` a 0/1 share once averaged); `spatial.comp.*` is a
# neighbourhood fraction.
const _SPATIAL_NUMERIC_MEASURE =
    r"(\.cell\.min_distance#|\.cell\.edge_dist#|\.cell\.inside#|\.cell\.contact#|\.cell\.contained_by#|\.cell\.contains_n#|\.cell\.is\.(aggregate|isolated)(#|$)|\.cell\.aggregate\.(frames|preceded)#|^spatial\.comp\.)"

# Detect categorical vs numeric automatically from the decoded column — no config map (the old R
# version used `config.yml` `parameters.labelStats`). Three cases, matching the real data:
#   • String / non-`Real`  → categorical   — anndata `string-array`/`categorical` obs decode to
#       `String` (`label_props.jl::_read_anndata_vector`).  e.g. hmm.transitions = "1.3","2.2"
#   • `Real` with a fractional value → numeric (continuous).  e.g. speed = 10.12
#   • `Real`, all-integer, few distinct levels → categorical (integer code set).  e.g. hmm.state = 1,2,3
# The integer rule is a heuristic: an integer measure with a *large* spread (area, wide counts) stays
# numeric, but a small-range integer COUNT could be misread — pass it in `numeric` to force it (or
# `categorical` to force the other way). The first rule is exact, so the cleanest path for a true
# categorical is to have the producing task write it as an anndata `categorical`.
# a cluster/region assignment column by name: always a code set, never a quantity
_is_code_set_name(name::AbstractString) =
    name in ("clusters", "regions") || startswith(name, "clusters.") || startswith(name, "regions.") ||
    occursin(".cell.edge_piece#", name)     # a region edge's piece number (regionEdge.jl): which piece, never a count

function _is_categorical_col(col, name::AbstractString="")::Bool
    # name-rule: bouts of a level (`….hmm.state.x.1.nBouts`) are counts and minutes, whatever they are of
    is_track_bout_col(name) && return false
    # name-rule: cluster/region assignments are always a categorical code set, however many clusters —
    # a high-resolution run can exceed the integer-level cap below, but the codes are never a count.
    # `clusters`/`clusters.{suffix}` (clustPops/clustTracks) and `regions`/`regions.{suffix}`
    # (clustRegions, spatial regions) — same rule, one check.
    _is_code_set_name(name) && return true
    # name-rule (the other way): spatial readouts are QUANTITIES even when stored as 0/1 integers. A
    # contact or aggregate flag is a PROPORTION once averaged over a population, and `min_distance` is
    # µm. Without this the few-integer-levels heuristic below calls them a code set, and the plot panel
    # then offers only count/bar and snaps the chart type to `count` — the exact failure commit 16ead1d
    # fixed for integer morphology (`var`) columns, which is why that fix restricted the heuristic to
    # `obs`. These ARE obs, so they need the carve-out by name.
    # NB `contact_id#` / `aggregate.id` are deliberately NOT matched: those are label identifiers, not
    # measures (they're also filtered out of the measure picker — see plots/obsMeasures.ts).
    occursin(_SPATIAL_NUMERIC_MEASURE, name) && return false
    T = nonmissingtype(eltype(col))
    (T === Union{} || !(T <: Real)) && return true                # String / categorical-encoded; all missing = no name in any row
    vals = _finite_vals(col)
    isempty(vals) && return false
    all(v -> v == floor(v), vals) || return false                 # any decimal ⇒ continuous ⇒ numeric
    length(unique(vals)) <= _MAX_CATEGORICAL_LEVELS               # few integer levels ⇒ code set
end
_f_mean(x)   = (f = _finite_vals(x); isempty(f) ? NaN : mean(f))
_f_median(x) = (f = _finite_vals(x); isempty(f) ? NaN : median(f))
_f_sum(x)    = (f = _finite_vals(x); isempty(f) ? 0.0 : sum(f))
_f_sd(x)     = (f = _finite_vals(x); length(f) < 2 ? NaN : std(f))
_f_q(x, q)   = (f = _finite_vals(x); isempty(f) ? NaN : quantile(f, q))

"""
    track_props(img; value_name=nothing, cell_measures=String[],
                categorical=String[], numeric=String[], both=String[], bouts=String[],
                include_motility=true, quantiles=(0.95, 0.05)) -> DataFrame

Per-track property table keyed by `track_id` (one row per track; `track_id > 0` only). Columns:
`track_id`, `label` (= `track_id`, so the gating engine's by-`label` membership works unchanged),
`num_cells`, the motility measures from `{vn}__tracks.h5ad` (when `include_motility`), and per-track
aggregates of each requested **cell** column joined by `track_id`:
- numeric → `{m}.mean / .median / .sum / .qUp / .qLow / .sd`
- categorical (e.g. `live.cell.hmm.state.*`) → per-category within-track frequency `{m}.{cat}`
- a base in `both` → the numeric aggregates, plus the frequencies when the detector reads it categorical
- each column named in `bouts` (`{flag}.boutMean`, `{m}.{cat}.nBouts`, …; `track_bout_cols`) → that bout
  column (docs/TRACKING.md → *Bouts*). They need the frame order, so nothing computes them unasked

The numeric/categorical split is detected **automatically** from each column's decoded type +
values (see `_is_categorical_col`): strings (e.g. `hmm.transitions = "1.3"`) and integer code sets
(e.g. `hmm.state ∈ {1,2,3}`) → categorical; continuous floats (e.g. `speed = 10.12`) → numeric. A
`var` column (morphology / intensity) is always numeric, whatever its values. No
config map (replaces the old R `config.yml` `parameters.labelStats`). `categorical`/`numeric` are
escape-hatch overrides that force a column's classification when the heuristic misreads it; `both`
(`track_both_bases`) is for a base the caller names both ways (`x.mean` and `x.1`, two gates of one tree).

Compute-on-read; nothing persisted. Ports R `tracksInfo`.
"""
function track_props(img::CciaImage; value_name::Union{AbstractString,Nothing}=nothing,
                     cell_measures=String[], categorical=String[], numeric=String[], both=String[],
                     bouts=String[],
                     include_motility::Bool=true,
                     quantiles::Tuple{Float64,Float64}=(0.95, 0.05))::DataFrame
    vn = resolve_value_name(img, value_name)
    cell_measures = String.(collect(cell_measures))
    categorical   = String.(collect(categorical))
    numeric       = String.(collect(numeric))
    both          = String.(collect(both))

    # segmentation isn't tracked (no track_id column) → no tracks. Return an empty, well-formed table
    # rather than indexing a missing column (was an unhandled 500 on a track-grained gating plot).
    # ASK FIRST, via `is_tracked` (obs column list only, no data read): asking `select_cols` for
    # `track_id` and inspecting the result works too, but `select_cols` @warns about every column it
    # cannot find, so the untracked case — which this function handles by design — logged
    # `LabelProps: ignoring unknown columns ["track_id"]` once per request. Six of them per page load
    # of a track-grained plot panel, all of them about a column we already knew might be absent.
    is_tracked(img; value_name = vn) || return DataFrame(track_id = Int[], num_cells = Int[], label = Int[])

    # read tracked cells: track_id + requested measures (label-keyed)
    lp = label_props(img; value_name=vn)
    bout_reads = isempty(bouts) ? String[] : _track_bout_reads(lp, bouts)
    cols = unique(vcat("track_id", cell_measures, bout_reads))
    # A `var` column (morphology / intensity, by raw or channel name) is a QUANTITY, never a code set
    # (`_is_var_measure`). Without it an integer morphology with few levels (`euler_number_mesh`) got
    # `{m}.{level}` frequencies instead of `{m}.median`, and a track gate on its median read an absent
    # column. The few-integer-levels heuristic stays for `obs` (HMM states, cluster codes).
    var_cols = _var_measure_set(img, vn)
    cell = select_cols(lp, cols) |> as_df
    "track_id" in names(cell) || return DataFrame(track_id = Int[], num_cells = Int[], label = Int[])
    keep = is_track_id.(cell[!, "track_id"])
    # bouts read the whole table: a cell without a track still tells whether its frame held a target
    bout_table = isempty(bout_reads) ? nothing : track_bout_table(cell, bouts; time_col = first(temporal_columns(lp)),
                                                                  time_step = img_physical_sizes(img)[2], props_path = lp.path)
    cell = cell[keep, :]
    cell[!, :track_id] = Int.(cell[!, "track_id"])

    out = combine(groupby(cell, :track_id), nrow => :num_cells)

    for m in cell_measures
        m == "track_id" && continue
        # `select_cols` above already @warned + dropped columns this VN doesn't have — reaching a
        # column that isn't in `cell` would KeyError below. Under the multi-VN cluster-tracks
        # picker (contract B) the intersection at `/api/gating/channels` prevents this; keep the
        # guard as a defensive backstop for a stale form (task JSON dispatched with an obs col that
        # exists on some pops' VN but not this one) so it degrades to "skip", not crash.
        m in names(cell) || continue
        g = groupby(cell, :track_id)
        # auto-detect type from the decoded column; `categorical`/`numeric` kwargs force the call
        is_var = _is_var_measure(var_cols, m)
        is_cat = m in categorical ? true :
                 (m in numeric || m in both || is_var) ? false :
                 _is_categorical_col(cell[!, m], m)
        # `both`: a base the caller names as `{m}.mean` AND as `{m}.{level}` (two gates of one tree) gets
        # the aggregates and the shares the detector would give it, so each gate reads the column it reads
        # alone — forcing it numeric took the share gate's column away, and the reverse the `.mean` one
        shares = is_cat || (m in both && !is_var && _is_categorical_col(cell[!, m], m))
        if shares
            cats = sort(unique(_catkey(v) for v in cell[!, m]
                               if !(v isa Missing) && !(v isa Real && !isfinite(v))))
            # beside the aggregates, a level spelled like one (a string code "mean") would collide
            is_cat || filter!(c -> !("." * c in _TRACK_NUM_AGG_SUFFIXES), cats)
            freq = combine(g) do d
                n = nrow(d); vals = d[!, m]
                DataFrame(Dict(Symbol("$m.$c") =>
                    (n == 0 ? 0.0 : count(v -> !(v isa Missing) && _catkey(v) == c, vals) / n)
                    for c in cats))
            end
            out = leftjoin(out, freq, on=:track_id)
        end
        if !is_cat
            agg = combine(g,
                m => (x -> _f_mean(x))            => Symbol("$m.mean"),
                m => (x -> _f_median(x))          => Symbol("$m.median"),
                m => (x -> _f_sum(x))             => Symbol("$m.sum"),
                m => (x -> _f_q(x, quantiles[1])) => Symbol("$m.qUp"),
                m => (x -> _f_q(x, quantiles[2])) => Symbol("$m.qLow"),
                m => (x -> _f_sd(x))              => Symbol("$m.sd"))
            out = leftjoin(out, agg, on=:track_id)
        end
    end

    bout_table === nothing || (out = leftjoin(out, bout_table, on=:track_id))

    if include_motility
        tpath = img_track_props_path(img, vn)
        if isfile(tpath)
            mot = label_props(tpath) |> as_df  # label(=track_id) + motility vars (+ lineage obs)
            rename!(mot, :label => :track_id)
            out = leftjoin(out, mot, on=:track_id)
        end
    end

    out[!, :label] = out[!, :track_id]         # engine membership is by-`label`
    out
end

# The cell columns the named bout columns are built from, plus the frame column; none when no base exists.
function _track_bout_reads(lp, bouts)::Vector{String}
    time_col = temporal_columns(lp)
    has = Set(col_names(lp; data_type=:obs))
    bases = track_cell_measures(bouts, (); cell_cols=has)
    (isempty(bases) || isempty(time_col)) && return String[]
    vcat(reduce(vcat, (bout_read_cols(b, has) for b in bases)), first(time_col))
end

"""
    is_tracked(img; value_name) -> Bool

Whether segmentation `value_name` has tracks — i.e. its label props carry a `track_id` obs column.
Cheap: reads only the obs column list, not the data. A track-grained view (`pop_type`
"track"/"trackclust") of an untracked segmentation has no data, so callers use this to say "track
first" instead of erroring or showing an empty plot.
"""
function is_tracked(img::CciaImage; value_name::Union{AbstractString,Nothing}=nothing)::Bool
    vn = resolve_value_name(img, value_name)
    lp = label_props(img; value_name=vn)
    isfile(lp.path) || return false
    "track_id" in col_names(lp; data_type=:obs)
end

# the per-track table's bookkeeping columns — always present, never an aggregate of a cell measure
const TRACK_BOOKKEEPING_COLS = ("track_id", "label", "num_cells")

# numeric aggregate suffixes track_props appends to a base cell measure
const _TRACK_NUM_AGG_SUFFIXES = (".mean", ".median", ".sum", ".qUp", ".qLow", ".sd")

# Is `col` a quantity by STRUCTURE — a `var` column (morphology / intensity), or a numeric per-track
# summary of one (`area.median`, `CD4.sd`)? `var_cols` is `_var_measure_set` (raw names + channel
# names). The value-based heuristic (`_is_categorical_col`) is for `obs` only: a whole-number shape
# measure (`euler_number_mesh`) and its per-track median/sum have few integer levels and would read as
# a code set. One answer for track_props, the summary plots and the track colour-by.
function _is_var_measure(var_cols, col::AbstractString)::Bool
    c = String(col)
    c in var_cols && return true
    tail = _agg_suffix(c)
    !isempty(tail) && c[1:end-ncodeunits(tail)] in var_cols
end

"""
    track_table_cols(img, value_name) -> Vector{String}

Every column the per-track table `{vn}__tracks.h5ad` provides DIRECTLY, with no cell→track
aggregation: motility (vars) + track-table obs (lineage, and `clusters.{suffix}` written by
clustTracks). The `motility_cols` to hand `track_cell_measures`, so a `trackclust` filter on
`clusters.{suffix}` isn't mistaken for a cell measure to aggregate. Empty for an untracked segmentation.
"""
function track_table_cols(img::CciaImage, value_name::AbstractString)::Vector{String}
    p = img_track_props_path(img, value_name)
    isfile(p) || return String[]
    vcat(col_names(label_props(p); data_type = :vars), col_names(label_props(p); data_type = :obs))
end

"""
    track_aggregate_base(col, direct; cell_cols=nothing) -> Union{String,Nothing}

THE naming rule between a per-track column and the cell measure it aggregates — the inverse of
`track_props`' `{base}.{agg}` / `{base}.{category}` columns, for ONE column. `nothing` when `col` needs no
aggregation (a column in `direct` — what `{vn}__tracks.h5ad` holds itself — or `track_id`/`label`/
`num_cells` bookkeeping) or names no base.

With `cell_cols` (the cell measures that exist, or the bases a caller selected) the base is the LONGEST
of them that `col` extends by `.{suffix}` — exact, so a category that itself contains a dot (the
cross-model hybrid `1.2_3.4`) still maps home, and a per-cell column (`live.cell.hmm.state.movement`
asked of a cell-grained read) maps to nothing rather than to a phantom base. Without `cell_cols` the
rule is by name alone: a numeric aggregate suffix (`.mean|.median|.sum|.qUp|.qLow|.sd`) is stripped, a
bout suffix (`.nBouts|.boutMean|.boutMax|.nCensored`, a contact's `.nPartners|.timePerPartner`) too and then, unless a flag is left, its level;
otherwise the text before the last dot is the base.

Both directions use it: `track_cell_measures` (columns a plot/gate names → bases to aggregate) and
clustTracks (selected bases → the columns they expanded to), so the two cannot disagree.
"""
function track_aggregate_base(col::AbstractString, direct;
                              cell_cols=nothing)::Union{String,Nothing}
    c = String(col)
    (c in direct || c in TRACK_BOOKKEEPING_COLS) && return nothing
    if cell_cols !== nothing
        best = nothing
        for i in findall(==('.'), c)                   # ascending: the last hit is the longest base
            b = c[1:prevind(c, i)]
            b in cell_cols && (best = b)
        end
        return best
    end
    hit = findfirst(s -> endswith(c, s), _TRACK_NUM_AGG_SUFFIXES)
    hit !== nothing && return c[1:end-ncodeunits(_TRACK_NUM_AGG_SUFFIXES[hit])]   # strip `.agg`
    is_track_bout_col(c) && (c = String(chopsuffix(c, _bout_suffix(c))); is_flag_measure(c) && return c)
    idx = findlast('.', c)                                                          # `{base}.{cat}` → base
    idx === nothing ? nothing : c[1:prevind(c, idx)]
end

"""
    fill_absent_level_shares!(df, bases, direct) -> df

Per-track tables pooled across a set (`pop_df_multi`, `vcat(...; cols=:union)`): each image builds its
`{base}.{level}` share columns from its OWN levels, so a level that never occurs on an image has no
column there and its tracks read `missing`. That is a measured share of 0 — the track spent no time in
the level — not a value that could not be computed. Sets it to 0.0 on every row where the base was
measured (another of its share columns has a value); a row with none of them (the base is absent on
that image, or the track had no cells) stays `missing`. Numeric aggregates (`.mean` …) and bout columns
are untouched: neither is a share.
`bases` / `direct` as in `track_aggregate_base`.
"""
function fill_absent_level_shares!(df::DataFrame, bases, direct)
    by_base = Dict{String,Vector{String}}()
    for c in names(df)
        b = track_aggregate_base(c, direct; cell_cols = bases)
        b === nothing && continue
        (c[ncodeunits(b)+1:end] in _TRACK_NUM_AGG_SUFFIXES || is_track_bout_col(c)) && continue
        push!(get!(by_base, b, String[]), c)
    end
    has(v) = !(v isa Missing) && !(v isa Real && !isfinite(v))
    for shares in values(by_base)
        cols = [df[!, c] for c in shares]
        measured = reduce((m, col) -> m .| has.(col), cols; init = falses(nrow(df)))
        for c in shares
            df[!, c] = [m && v isa Missing ? 0.0 : v for (m, v) in zip(measured, df[!, c])]
        end
    end
    df
end

# Those of `cols` that are the share of a level no tracked cell of this segmentation is in: a measured 0. Its
# base was measured here and reads as a code set, decided as `track_props` decides it (a base that is a
# quantity on this image has no shares, so its levels stay without a value).
function _zero_share_cols(img, vn, cols)::Vector{String}
    isempty(cols) && return String[]
    has = Set{String}(col_names(label_props(img; value_name = vn); data_type = :obs))
    base = Dict{String,String}()
    "track_id" in has && for c in cols
        b = track_aggregate_base(c, (); cell_cols = has)
        (b === nothing || is_track_bout_col(c) || c[ncodeunits(b)+1:end] in _TRACK_NUM_AGG_SUFFIXES) || (base[c] = b)
    end
    isempty(base) && return String[]
    bases = unique(values(base))
    cell = select_cols(label_props(img; value_name = vn), vcat("track_id", bases)) |> as_df
    keep = is_track_id.(cell[!, "track_id"])
    codes = Set(b for b in bases if _is_categorical_col(cell[keep, b], b))
    String[c for c in cols if get(base, c, "") in codes]
end

"""
    fill_unseen_level_shares!(df, imgs) -> df

`fill_absent_level_shares!` for a frame that holds only some columns, or an image where no level occurs at
all (no cell in any motif): asks each segmentation's cell table (`_zero_share_cols`). `df` has
`uID` and `value_name`; one read from a single image has no `uID`.
"""
function fill_unseen_level_shares!(df::DataFrame, imgs)
    (nrow(df) == 0 || isempty(imgs) || !("value_name" in names(df))) && return df
    by_uid = Dict(img.uid => img for img in imgs); set_read = "uID" in names(df)
    for g in groupby(df, set_read ? [:uID, :value_name] : [:value_name]; sort = false)
        gone = [c for c in names(df) if any(ismissing, g[!, c])]
        img = set_read ? get(by_uid, string(first(g.uID)), nothing) : first(imgs)
        (img === nothing || isempty(gone)) && continue
        for c in _zero_share_cols(img, string(first(g.value_name)), gone)
            col = g[!, c]                                       # a view: writes land in `df`
            for i in eachindex(col); ismissing(col[i]) && (col[i] = 0.0); end
        end
    end
    df
end

"""
    track_cell_measures(cols, motility_cols; cell_cols=nothing) -> Vector{String}

Inverse of `track_props`'s column naming: given desired **track-property** column names (a gating
axis or a gate's channels) and the set of motility columns (free from `{vn}__tracks.h5ad`), return
the base **cell** measures that must be aggregated to produce them — i.e. the `cell_measures` to hand
`track_props`/`pop_df(…, "track")`. A motility column (or `track_id`/`label`/`num_cells`
bookkeeping) needs no aggregation; `{base}.mean|median|sum|qUp|qLow|sd` → `base`; a bout column
(`{base}[.{cat}].nBouts`) → `base`, whose bouts `track_props` builds only when handed the column too; any other
`{base}.{cat}` (a categorical within-track frequency) → `base`. Lets the gating API request exactly
the per-track aggregates an axis needs without enumerating every measure×aggregate. Per column the rule
is `track_aggregate_base` (pass `cell_cols` for the exact, existence-checked form); for an image,
`track_aggregate_measures` does that lookup.
"""
function track_cell_measures(cols, motility_cols; cell_cols=nothing)::Vector{String}
    direct = Set(String.(collect(motility_cols)))
    known = cell_cols === nothing ? nothing : Set(String.(collect(cell_cols)))
    bases = String[]
    for c in String.(collect(cols))
        b = track_aggregate_base(c, direct; cell_cols=known)
        b === nothing || push!(bases, b)
    end
    unique(bases)
end

"""
    track_aggregate_measures(img, value_name, cols) -> Vector{String}

The base cell measures segmentation `value_name` must aggregate so a per-track read can return `cols`
— `track_cell_measures` against THIS segmentation's track table (`track_table_cols`) and cell table
(only bases that exist there). The one call every track-grained reader makes: `pop_df` derives its
aggregates from the columns it is asked for with it, so a plot or heatmap that names
`live.cell.hmm.state.movement.1` or `area.mean` gets that column without spelling the base out. Empty
for an untracked or unsegmented `value_name`.
"""
function track_aggregate_measures(img::CciaImage, value_name::AbstractString, cols)::Vector{String}
    want = String.(collect(cols))
    isempty(want) && return String[]
    sets = track_name_sets(img, value_name)
    sets === nothing && return String[]
    track_cell_measures(want, sets.direct; cell_cols=sets.cell)
end

"""
    track_numeric_bases(cols, bases) -> Vector{String}

The `bases` that `cols` names ONLY through a numeric aggregate (`area.mean`, `live.cell.flag.sum`) —
the `numeric` override to hand `track_props` beside `cell_measures = bases`. Asking for `{base}.mean`
already says the base is a quantity; left to `_is_categorical_col`, a small-integer obs base reads as a
code set on some images, `track_props` emits `{base}.{level}` there, and the requested column is simply
absent on those images. A base also named by a category frequency (`{base}.{level}`) is
`track_both_bases`'; a bout column says nothing about it. `nothing` / empty `cols` → none.
"""
function track_numeric_bases(cols, bases)::Vector{String}
    (cols === nothing || isempty(cols)) && return String[]
    want = filter(!is_track_bout_col, String.(collect(cols)))
    out = String[]
    for b in String.(collect(bases))
        named = filter(c -> startswith(c, b * "."), want)
        isempty(named) && continue
        all(c -> _is_num_agg_of(c, b), named) && push!(out, b)
    end
    unique(out)
end

"""
    track_both_bases(cols, bases) -> Vector{String}

The `bases` that `cols` names through a numeric aggregate (`x.mean`) AND through anything else — a
category share (`x.1`). The `both` override to hand `track_props` beside `track_numeric_bases`: a gating
tree's columns are fetched in one call, so a gate on `x.mean` beside a gate on `x.1` asks for both, and
either override alone leaves one gate's column absent (an empty population, no error). `nothing` / empty
`cols` → none.
"""
function track_both_bases(cols, bases)::Vector{String}
    (cols === nothing || isempty(cols)) && return String[]
    want = filter(!is_track_bout_col, String.(collect(cols)))
    out = String[]
    for b in String.(collect(bases))
        named = filter(c -> startswith(c, b * "."), want)
        any(c -> _is_num_agg_of(c, b), named) && !all(c -> _is_num_agg_of(c, b), named) && push!(out, b)
    end
    unique(out)
end

_is_num_agg_of(c, b) = any(suf -> c == b * suf, _TRACK_NUM_AGG_SUFFIXES)

"""
    track_name_sets(img, value_name) -> (; direct, cell) | nothing

The two name sets a per-track column is resolved against, from column NAMES only: `direct` — what
`{vn}__tracks.h5ad` holds itself (`track_table_cols`) — and `cell` — the cell table's var + obs
columns (intensities also by channel name), the bases `track_props` can aggregate. `nothing` when the segmentation has no cell table.
"""
function track_name_sets(img::CciaImage, value_name::AbstractString)
    lp = label_props(img; value_name=value_name)
    isfile(lp.path) || return nothing
    vars = col_names(lp; data_type=:vars)
    chans = something(channel_names(img; value_name=value_name), String[])
    # intensity bases by raw column AND by channel name (`CD4.mean` aggregates the column `CD4` sits on)
    (direct = Set(track_table_cols(img, value_name)),
     cell = Set(vcat(vars, [_channel_label(v, chans) for v in vars], col_names(lp; data_type=:obs))))
end

# Were the tracks of `vn` measured, as they are now? A change of tracks drops the cells' track measures.
_tracks_were_measured(img::CciaImage, vn::AbstractString)::Bool =
    isfile(img_label_props_path(img, vn)) && isfile(img_track_props_path(img, vn)) &&
    "live.cell.speed" in col_names(label_props(img_label_props_path(img, vn)); data_type = :obs)
