# Per-cell / per-track obs column names on the value_name's h5ad. UNSUFFIXED — matches the HMM
# convention (`live.cell.hmm.state.movement` in every `{vn}.h5ad`), so B+T pops co-plot on one
# axis. See `MOTIF_DISCOVERY_PLAN.md` Decision 12 (revised 2026-09-19) and
# `docs/DATAMODEL.md` → *Motif discovery output*. Exposed at module level so a plot spec, test,
# or downstream reader can cite the same source of truth (the `motif_class_frequency.json` plot
# expects EXACTLY `motif.class` — a drift here breaks the co-plot silently).
const MOTIF_CLASS_COL       = "motif.class"
const MOTIF_DISTANCE_COL    = "motif.distance"
const MOTIF_INSTANCE_ID_COL = "motif.instance_id"
const MOTIF_SEQUENCE_COL    = "motif.sequence"

# Pre-2026-09-19 runs banked `motif.class.{vn}` etc. Anyone re-running on a vn whose h5ad still
# carries those columns would end up with BOTH the new unsuffixed name and the stale suffixed
# copy side by side, and the summary panel's measure picker would offer both — the stale one
# renders empty on the other vn's series. Names are dropped at write time via the same chain
# that writes the new column so cleanup is automatic per re-run; there is no separate migration.
_legacy_motif_cell_cols(vn::AbstractString)  = String["$(MOTIF_CLASS_COL).$(vn)",
                                                      "$(MOTIF_DISTANCE_COL).$(vn)",
                                                      "$(MOTIF_INSTANCE_ID_COL).$(vn)"]
_legacy_motif_track_cols(vn::AbstractString) = String["$(MOTIF_SEQUENCE_COL).$(vn)"]

# Persist a run's per-suffix manifest (mirror `{props}.clustfeatures.json`, Decision 12). Kept
# minimal in P1: feature list + partOf + optional resolutionLockedAt. Extended (medoids,
# centroidVectors) in P2 when DTW lands. Family "motifs" so it never clobbers a sibling
# clusters/regions sidecar on the same suffix.
_motiffeatures_path(props_path::AbstractString) = props_sidecar_path(props_path, "motiffeatures")

function _write_motif_features!(props_path::AbstractString, suffix::AbstractString,
                                features::Vector{String}, part_of::Vector{String};
                                resolution_locked_at::Union{Nothing,String} = nothing)
    entry  = Dict{String,Any}("features" => features, "partOf" => part_of,
                              "family"   => "motifs",
                              "labels"   => Dict{String,Any}())
    isnothing(resolution_locked_at) || (entry["resolutionLockedAt"] = resolution_locked_at)
    put_props_sidecar_entry!(_motiffeatures_path(props_path), suffix, entry)
end
