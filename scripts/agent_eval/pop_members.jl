# The labels in each of an arm's populations, for the scenario scorer's membership layer
# (docs/todo/SYNTHETIC_SCENARIOS_PLAN.md, P2): membership is derived by the gating engine, never stored in
# the cell table, so the scorer asks Cecelia's own `pop_df` instead of re-gating. Reads only.
#
#   julia --project=app scripts/agent_eval/pop_members.jl DEV_DIR PROJECT_UID QUERY.json
#
# QUERY.json: [{"image": uid, "valueName": vn, "popType": "flow", "path": "/a/b"}, ...]. Prints one JSON
# list in the same order: the labels of each population ([] when it has none or does not exist).

const DEV, PROJECT, QUERY = ARGS[1], ARGS[2], ARGS[3]
ENV["CECELIA_DEV_DIR"] = DEV
using Cecelia, JSON3
init_cecelia!()

function main()
    proj = load_project(PROJECT)
    out = Vector{Vector{Int}}()
    for q in JSON3.read(read(QUERY, String))
        img = image_by_uid(proj; uid = String(q.image))
        labels = try
            df = pop_df(img, String(q.popType), [String(q.path)]; value_name = String(q.valueName),
                        pop_cols = String[], include_obs = false)
            Int.(df.label)
        catch e
            @warn "population $(q.valueName) $(q.popType) $(q.path): $(sprint(showerror, e))"
            Int[]
        end
        push!(out, labels)
    end
    println(JSON3.write(out))
end

main()
