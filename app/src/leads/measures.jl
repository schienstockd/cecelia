# Which measures belong together — the ONE table behind two rules of docs/todo/FIND_LEADS_PLAN.md:
# `matched` skips a nuisance built from the compared measure (Decision 5), and `lead_compare` refuses
# populations that differ on the measure by definition (Decision 6). A measure no row names is unknown,
# and an unknown one becomes an open question, never a silent pass.

"""
One row: a measure whose name matches `pattern` belongs to `family` (`\\1` = the capture, so contacts with
two different targets are two families) and is computed `from` those other families.
"""
struct LeadMeasureRule
    pattern::Regex
    family::SubstitutionString
    from::Vector{String}
end

const LEAD_DURATION = "track duration"

# Column names: docs/DATAMODEL.md → *Feature names*; motion formulas: docs/TRACKING.md → *Track measure
# definitions*. Left out, so unknown, on purpose:
# - aggregates, neighbourhood composition and lens scores: how far they restate a contact or a distance
#   depends on the populations they were run on, which the column name doesn't say;
# - `bbox-*` (a position and a size in one), `clipped_voxels_*` (names its channel by index only).
# Motion is NOT built from position here: a speed comes from changes of position, and where a cell sits
# says nothing about it by definition (deep against shallow cells on speed is a fair question).
const LEAD_MEASURE_RULES = LeadMeasureRule[
    LeadMeasureRule(r"^(?:area|volume_mesh|surface_area|perimeter|convex_area|convex_hull_(?:area|volume)|equivalent_diameter(?:_area)?|(?:major|interm|minor)_axis_length|feret_diameter_max(?:_mesh)?|surface_to_volume|perimeter_to_area)$",
                    s"size", String[]),
    LeadMeasureRule(r"^(?:extent|solidity(?:_mesh)?|sphericity|compactness|eccentricity|aspect_ratio|oblate|ellipticity_\w+|euler_number(?:_mesh)?|orientation)$",
                    s"shape", ["size"]),
    LeadMeasureRule(r"^centroid_([xyz])$", s"position \1", String[]),
    LeadMeasureRule(r"^centroid_t$", s"time", String[]),
    LeadMeasureRule(r"^(?:live\.track\.duration|num_cells)$", SubstitutionString(LEAD_DURATION), String[]),
    # a windowed measure and a per-step one cover a fixed time; a whole-track one also depends on how long
    # the track was followed
    LeadMeasureRule(r"^live\.(?:cell\.(?:speed|angle|window\.\w+)|track\.window\.\w+)$", s"motion", String[]),
    LeadMeasureRule(r"^live\.track\.(?:speed|trackLength|displacement|straightness|displacementRatio|outreachRatio|meanTurningAngle|overallAngle|asphericity)$",
                    s"motion", [LEAD_DURATION]),
    LeadMeasureRule(r"^\w+\.cell\.approach#(.+)$", s"distance to \1", ["motion"]),
    LeadMeasureRule(r"^\w+\.cell\.(?:min_distance|min_distance_t|contact|contact_id|edge_dist|edge_piece|inside|contained_by|contains_n)#(.+)$",
                    s"distance to \1", ["position x", "position y", "position z"]),
    LeadMeasureRule(r"^(?:track_id|label|cell_id)$", s"identity", String[]),
    LeadMeasureRule(r"^track_(?:generation|root|parent|state)$", s"lineage", String[]),
]

"""
    lead_measure_family(col; channels = ()) -> (; family, from) | nothing

The family of one measure column and the families it is computed from; `nothing` when the table doesn't
know it. A per-track aggregate (`area.mean`) is its cell measure, and an aggregate that adds up over the
track (`.sum`) also grows with the track, and so do bouts: more of them fit, and longer ones, in a longer track. `channels` are the images' channel names: an intensity column is
known by its channel, whatever compartment or correction it is prefixed with (`CD4`, `nuc_CD4`, `af_CD4`).
"""
function lead_measure_family(col::AbstractString; channels = ())
    tail = _agg_suffix(col)
    base = String(chopsuffix(col, tail))
    also = tail == ".sum" || is_track_bout_col(col) ? [LEAD_DURATION] : String[]
    for r in LEAD_MEASURE_RULES
        occursin(r.pattern, base) &&
            return (; family = replace(base, r.pattern => r.family), from = vcat(r.from, also))
    end
    lb = lowercase(base)
    hits = String[lowercase(String(ch)) for ch in channels]
    filter!(ch -> !isempty(ch) && (lb == ch || endswith(lb, "_" * ch)), hits)
    isempty(hits) && return nothing
    (; family = "channel " * argmax(length, hits), from = also)
end

# the same column, whatever per-track aggregate each side names
_lead_same_column(a, b) = lowercase(chopsuffix(a, _agg_suffix(a))) == lowercase(chopsuffix(b, _agg_suffix(b)))

# A measure without where it was read: a cell's, a track's, or a cell measure's mean over its track.
_lead_measure_base(m)::String = lowercase(replace(strip(string(m)), r"^live\.(?:cell|track)\." => "", r"\.mean$" => ""))

"""
    lead_measures_related(a, b; channels = ()) -> true | false | nothing

Whether two measures say the same thing by construction: one column, one family, or one computed from the
other, in either direction. `nothing` = the table doesn't know one of them.
"""
function lead_measures_related(a::AbstractString, b::AbstractString; channels = ())::Union{Bool,Nothing}
    _lead_same_column(a, b) && return true
    fa, fb = lead_measure_family(a; channels), lead_measure_family(b; channels)
    (fa === nothing || fb === nothing) && return nothing
    fa.family == fb.family || fa.family in fb.from || fb.family in fa.from
end

"""
    lead_built_from(col, measure; channels = ()) -> true | false | nothing

Whether `col` IS `measure`, or is built from it: the directed half of `lead_measures_related`. Matching a
comparison for such a column would remove the very difference compared. The other way round is fine: a
path length is matched for the track's duration to see whether anything but the longer track is left.
"""
function lead_built_from(col::AbstractString, measure::AbstractString; channels = ())::Union{Bool,Nothing}
    _lead_same_column(col, measure) && return true
    fc, fm = lead_measure_family(col; channels), lead_measure_family(measure; channels)
    (fc === nothing || fm === nothing) && return nothing
    fc.family == fm.family || fm.family in fc.from
end

# Any related → true, else any unknown → nothing, else false: over the source columns of two things.
function _lead_any(related::Function, xs, ys)::Union{Bool,Nothing}
    rs = [related(x, y) for x in xs for y in ys]
    any(r -> r === true, rs) ? true : any(isnothing, rs) ? nothing : false
end
