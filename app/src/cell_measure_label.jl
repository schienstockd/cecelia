# Measure columns in words, from the rules file the frontend reads (`cellMeasureLabel`, `measureWords`):
# a per-cell measure (`flow.cell.edge_dist#tissue` → "Edge distance · tissue") and the few track /
# morphology columns whose key is not already their name (`measureWords`). `cellMeasureRules.cases.json`
# pins both languages to the same answers.
const CELL_MEASURE_RULES_FILE = normpath(joinpath(@__DIR__, "..", "..", "frontend", "src", "lib",
                                                  "cellMeasureRules.json"))
const _CELL_MEASURE_RULES = Ref{Any}(nothing)
function _cell_measure_rules()
    _CELL_MEASURE_RULES[] === nothing &&
        (_CELL_MEASURE_RULES[] = JSON3.read(read(CELL_MEASURE_RULES_FILE, String)))
    _CELL_MEASURE_RULES[]
end

"""
    cell_measure_label(col) -> Union{String,Nothing}

A per-cell measure column `<ns>.cell.<measure>[#<suffix>]` in words, as the app shows it: a contact
target drops its namespace, a spatial measure banked under `live.` carries "(tracked)". `nothing` when
the column is not one the rules know.
"""
function cell_measure_label(col)::Union{String,Nothing}
    m = match(r"^([A-Za-z]+)\.cell\.([^#]+)(?:#(.+))?$", string(col))
    m === nothing && return nothing
    ns, measure, suffix = m.captures
    rules = _cell_measure_rules()
    rule = get(rules.rules, Symbol(measure), nothing)
    if rule !== nothing
        target = get(rule, :target, false) === true
        run = suffix === nothing ? "" : target ? replace(suffix, r"^(?:flow|live)\." => "") : suffix
        base = isempty(run) ? String(rule.label) : String(rule.label) * string(get(rule, :joiner, " · ")) * run
        return ns == "live" && rule.kind == "spatial" ? base * " (tracked)" : base
    end
    suffix === nothing || return nothing
    for t in rules.tailRules
        startswith(measure, t.prefix) && ncodeunits(measure) > ncodeunits(t.prefix) &&
            return "$(t.label) · $(measure[ncodeunits(t.prefix)+1:end])"
    end
    nothing
end
