# ── Bouts as track features (Cluster tracks' "Bouts" group) ───────────────────────────────────────
# A feature token `bouts:<measure>` = how often and how long a track was in it: a contact flag as one
# set of columns, an HMM state as one set per level. A token, because the levels are only
# known once the data is read. docs/TRACKING.md → *Bouts*. `partners:<contact flag>` = how many partners a track had
# and its time with each: its own token, so a clustering on `bouts:` keeps its features.

const BOUT_FEATURE_PREFIX = "bouts:"
const PARTNER_FEATURE_PREFIX = "partners:"
is_partner_feature(col::AbstractString)::Bool = startswith(col, PARTNER_FEATURE_PREFIX)
is_bout_feature(col::AbstractString)::Bool = startswith(col, BOUT_FEATURE_PREFIX) || is_partner_feature(col)
bout_feature_token(measure::AbstractString)::String = BOUT_FEATURE_PREFIX * String(measure)
partner_feature_token(measure::AbstractString)::String = PARTNER_FEATURE_PREFIX * String(measure)
bout_feature_measure(token::AbstractString)::String =
    String(chopprefix(chopprefix(token, BOUT_FEATURE_PREFIX), PARTNER_FEATURE_PREFIX))

# What a token enters as. `nCensored` stays out: it tells where the movie ended, not what the cell did.
const BOUT_FEATURE_SUFFIXES = (".nBouts", ".boutMean", ".boutMax")
bout_feature_suffixes(token::AbstractString) = is_partner_feature(token) ? _TRACK_PARTNER_SUFFIXES : BOUT_FEATURE_SUFFIXES
const _BOUT_WORDS = Dict(".nBouts" => "bouts", ".boutMean" => "mean bout (min)",
                         ".boutMax" => "longest bout (min)", ".nCensored" => "bouts cut short",
                         ".nPartners" => "partners", ".timePerPartner" => "time per partner (min)")

"""The measures among cell columns `cols` that have bouts worth picking: contacts and HMM states (no motifs: `_bout_level`)."""
bout_measures(cols)::Vector{String} =
    String[c for c in String.(collect(cols))
           if occursin(".cell.contact#", c) || startswith(c, _HMM_STATE_PREFIX)]

_bout_measure_words(measure::AbstractString)::String = something(cell_measure_label(measure), String(measure))

"""A bout column in words: `live.cell.hmm.state.movement.1.boutMean` → "HMM state · movement 1: mean bout (min)"."""
function bout_col_label(col::AbstractString, measure::AbstractString)::String
    lv = _bout_level(col, measure); lv === nothing && return String(col)
    level, suffix = lv
    string(_bout_measure_words(measure), isempty(level) ? "" : " $level", ": ", _BOUT_WORDS[suffix])
end

"""
    bouts_as_features!(df, cols) -> df

Set the mean and longest bout, and the time per partner, of a track that was measured and never inside to 0 min, in the bout
columns `cols` names. Clustering leaves out a track with a missing value, which would drop every track
without a contact. Anywhere else such a track has no bout length (NaN).
"""
function bouts_as_features!(df, cols)
    for c in track_bout_cols(cols)
        n = _bout_count_col(c); n === nothing && continue
        (c in names(df) && n in names(df)) || continue
        df[!, c] = [isequal(k, 0) || isequal(k, 0.0) ? 0.0 : v for (k, v) in zip(df[!, n], df[!, c])]
    end
    df
end

# the column that counts what the length column `c` is the length of; `nothing` when `c` is no length
function _bout_count_col(c::AbstractString)::Union{String,Nothing}
    suf = _bout_suffix(c)
    n = suf in (".boutMean", ".boutMax") ? ".nBouts" : suf == ".timePerPartner" ? ".nPartners" : return nothing
    String(chopsuffix(c, suf)) * n
end

# the values of `m` in the cells of a read's own tracks
_picked_values(r, m) = (ids = Set(r.ids); [v for (t, v) in zip(r.cells.track_id, r.cells[!, m]) if is_track_id(t) && Int(t) in ids])

"""The `.nBouts` and `.nPartners` columns behind the lengths in `cols`: what `bouts_as_features!` needs beside them."""
bout_count_cols(cols)::Vector{String} = unique(String[n for n in _bout_count_col.(track_bout_cols(cols)) if n !== nothing])

"""
    track_feature_column(img, vn, col, labels) -> Vector{Float64} | nothing

A per-track column that is in no table (a bout column, a cell measure's `.mean`, a state's share) for the
tracks `labels`, as Cluster tracks took it: 0 min for a track measured and never inside, 0 for the share of a state
no cell here is in. NaN without a
value, `nothing` when this segmentation has no such column.
"""
function track_feature_column(img, vn::AbstractString, col::AbstractString, labels)::Union{Vector{Float64},Nothing}
    df = pop_df(img, "trackclust", [ROOT]; value_name = vn, granularity = :track, raw_channel_names = true,
                pop_cols = unique([String(col); bout_count_cols([col])]), expand_cluster_pops = false)
    if !(String(col) in names(df))
        isempty(_zero_share_cols(img, vn, [String(col)])) && return nothing
        df[!, String(col)] .= 0.0        # a state no cell here is in
    end
    bouts_as_features!(df, [col])
    at = Dict(Int(l) => v for (l, v) in zip(df.label, df[!, String(col)]))
    Float64[(v = get(at, Int(l), NaN); v isa Real ? Float64(v) : NaN) for l in labels]
end

"""
    add_track_bouts!(df, imgs, tokens) -> Dict{String,Vector{String}}

Add each `bouts:` or `partners:` token's columns to a pooled per-track frame (`uID`, `value_name`, `label` = track id)
and return which they are. The levels are those any of the frame's tracks visits, on any image, so a
state one image never shows is 0 bouts there. Where the partners were not recorded, or the target has no tracks, a
`partners:` column has no value. A token no image has the measure for gets no column.
"""
function add_track_bouts!(df, imgs, tokens)::Dict{String,Vector{String}}
    out = Dict{String,Vector{String}}(t => String[] for t in tokens)
    isempty(tokens) && return out
    by_uid = Dict(img.uid => img for img in imgs)
    reads = []
    for g in groupby(df, [:uID, :value_name]; sort = false)
        img = get(by_uid, string(first(g.uID)), nothing); img === nothing && continue
        lp = label_props(img; value_name = string(first(g.value_name)))
        cols = _track_bout_reads(lp, bout_feature_measure.(tokens) .* ".nBouts")
        isempty(cols) && continue
        cells = select_cols(lp, unique(vcat("track_id", cols))) |> as_df
        push!(reads, (; props_path = lp.path, rows = parentindices(g)[1], ids = Int.(g.label), cells,
                        time_col = first(temporal_columns(lp)), time_step = img_physical_sizes(img)[2]))
    end
    for t in tokens
        m = bout_feature_measure(t)
        here = [r for r in reads if m in names(r.cells)]
        isempty(here) && continue
        levels = is_flag_measure(m) ? [""] :
            String["." * l for l in _sort_cats(unique(String[_catkey(v) for r in here for v in _picked_values(r, m)
                                                             if !ismissing(v) && !(v isa Real && !isfinite(v))]))]
        out[t] = String[m * l * s for l in levels for s in bout_feature_suffixes(t)]
        is_partner_feature(t) && !any(r -> read_contact_partners(r.props_path, m, r.cells).partners !== nothing, here) &&
            (empty!(out[t]); continue)
        vals = Dict(c => fill(NaN, nrow(df)) for c in out[t])
        for r in here
            tab = track_bout_table(r.cells, out[t]; r.time_col, r.time_step, r.props_path)
            row_of = Dict(zip(tab.track_id, 1:nrow(tab)))
            for c in intersect(out[t], names(tab)), (i, id) in zip(r.rows, r.ids)
                haskey(row_of, id) && (vals[c][i] = tab[row_of[id], c])
            end
        end
        for c in out[t]; df[!, c] = vals[c]; end
    end
    bouts_as_features!(df, reduce(vcat, values(out); init = String[]))
    out
end
