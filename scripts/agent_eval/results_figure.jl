# The Cecelia half of a scenario arm's results figure (docs/todo/SYNTHETIC_SCENARIOS_PLAN.md, Decision 12):
# run on the arm project's COPY in an isolated dev dir, never on the arm's own project. `results_figure.py`
# writes the plan and the scorer's columns; this executes the plan with the app's own code, headless:
#
#   julia --project=api scripts/agent_eval/results_figure.jl DEV_DIR PLAN.json import|draw
#
# - `import`: the key's own labels (a TIFF the plan names, outside the vault) as a label set of the copy,
#   through `segment.importLabelsMeasure`, so the missed layer has cells to colour.
# - `draw`: the verdict filter populations (`ensure_filter_pop!`), the figures (`make_figure!` with a
#   `look`: the same overlay pass a movie frame of that look gets) and the Analysis board
#   (`api_boards_add`, as the observer's `add_analysis_board` posts it). Prints one JSON line: each
#   figure's file and the board's name.

const DEV, PLAN, PHASE = ARGS[1], ARGS[2], ARGS[3]
ENV["CECELIA_DEV_DIR"] = DEV
ENV["CECELIA_NO_SERVE"] = "1"                 # load the handlers, bind nothing
include(joinpath(@__DIR__, "..", "..", "api", "src", "server.jl"))
using JSON3

function import_key(plan)
    for im in plan["images"]
        r = run_task(plan["projectUid"], im["uid"]; fun_name = "segment.importLabelsMeasure",
                     params = Dict{String,Any}("valueName" => "default", "outputValueName" => plan["keyValueName"],
                                               "labelsPath" => im["keyLabels"]))
        isnothing(r) && error("importing the key's labels failed for $(im["uid"])")
    end
end

function draw(plan)
    proj = load_project(plan["projectUid"])
    made = Dict{String,Any}[]
    for p in plan["pops"]
        img = image_by_uid(proj; uid = p["image"])
        Cecelia.ensure_filter_pop!(img, "flow", p["valueName"], ["/"], p["name"];
                                   filter_measure = p["measure"], filter_fun = p["fun"],
                                   filter_values = p["value"], colour = p["colour"])
    end
    for f in plan["figures"]
        img = image_by_uid(load_project(plan["projectUid"]); uid = f["image"])
        r = make_figure!(plan["projectUid"], img, f["spec"]; name = f["name"], replace = true)
        push!(made, Dict{String,Any}("name" => f["name"],
                                     "file" => joinpath(_figures_dir_for_project(plan["projectUid"]), r.name)))
    end
    board = nothing
    if haskey(plan, "board") && plan["board"] !== nothing
        st, body = api_boards_add(Vector{UInt8}(JSON3.write(plan["board"])))
        board = Dict{String,Any}("status" => st, "body" => String(body))
    end
    println(JSON3.write(Dict{String,Any}("figures" => made, "board" => board)))
end


function main()
    plan = Cecelia.json_native(JSON3.read(read(PLAN, String)))
    PHASE == "import" ? import_key(plan) : PHASE == "draw" ? draw(plan) : error("phase: import | draw")
end

main()
