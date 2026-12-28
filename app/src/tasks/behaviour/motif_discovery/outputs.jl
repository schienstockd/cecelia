# ── What a motif run writes, asked before it starts ──

# The one segmentation the populations name, or `nothing`: one named without its set reads image 1's
# default, and populations of several sets stop the run.
function task_written_set(::MotifDiscovery, img, params::AbstractDict)
    vns = collect(keys(_group_pops_by_value_name(parse_motif_discovery_params(params).pops, "")))
    length(vns) == 1 && !isempty(only(vns)) ? String(only(vns)) : nothing
end

# The motif columns, and the older suffixed ones a run drops.
function task_written_columns(t::MotifDiscovery, img, params::AbstractDict)
    isempty(parse_motif_discovery_params(params).pops) && return String[]
    vn = task_written_set(t, img, params)
    vcat(_MOTIF_CELL_COLS, [MOTIF_SEQUENCE_COL],
         (vcat(_legacy_motif_cell_cols(v), _legacy_motif_track_cols(v))
          for v in (vn === nothing ? img_value_names(img) : [vn]))...)
end
