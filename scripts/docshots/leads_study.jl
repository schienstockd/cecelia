# The made-up study of the poster "Did I miss something?" (user-docs/posters/leads.ts), set up in an isolated instance's
# projects folder by fixture.mjs (spec.ts → `made`):
#
#     CECELIA_DEV_DIR=<instance> julia --project=api scripts/docshots/leads_study.jl <stage> <project name>
#
# How far it is taken: `design` (confirmed, nothing looked for), `leads` (the entry on the Blackboard), `plot` (the lead's
# plot on a board), `claim` (claimed from it, and checked). A shot that would change a project gets one of its own.
#
# Made up: the mice, their cells (leads_study.py) what Claude asks (`ASKED`) and writes (`FOUND`), and the seed, picked because it gives a lead and a maybe. Cecelia's own: every comparison, check, p value and
# verdict, and the entry on the Blackboard, from the app's own Find leads run with a scripted model, as api/test/suite/leads.jl does it.
# No quota is spent. The last line it prints is JSON: the project.

isempty(get(ENV, "CECELIA_DEV_DIR", "")) && error("needs CECELIA_DEV_DIR: this makes a project, in an isolated instance only")
ENV["CECELIA_NO_SERVE"] = "1"
include(joinpath(@__DIR__, "..", "..", "api", "src", "server.jl"))
startswith(abspath(Cecelia.projects_dir()), abspath(ENV["CECELIA_DEV_DIR"])) || error("the projects folder $(Cecelia.projects_dir()) is outside the instance")

const STAGES = ("design", "leads", "plot", "claim")
const STAGE, NAME = something(findfirst(==(ARGS[1]), STAGES)), ARGS[2]
const CLAIM = "Orange cells are rounder than blue cells"
const BLUE, ORANGE = "cells/blue", "cells/orange"
const QUESTION = "Does the treatment change the cells?"

# What is compared: the two colours in the same mice, and each colour between the groups, on every measure of the tables.
const MEASURES = ["sphericity", "area", "solidity_mesh", "ellipticity_prolate", "Marker A", "Marker B", "Marker C", "centroid_z"]
const ASKED = [Dict("measure" => m, c...) for m in MEASURES for c in
               (("pops" => [BLUE, ORANGE],), ("pops" => [BLUE], "groups" => ["control", "treated"]), ("pops" => [ORANGE], "groups" => ["control", "treated"]))]
# What Claude would say of the ones it picks: measure and populations => sentence, reason.
const FOUND = [(1, "orange", "Orange cells have a higher sphericity than blue cells.",
                "You told the two apart by colour alone, so a difference in shape is something new about them."),
               (7, "blue", "Blue cells have a higher solidity than orange cells.", "It would go with the difference in shape.")]

struct Scripted <: Cecelia.AgentBackend
    script::Vector{Function}
end
Cecelia.agent_available(::Scripted) = true
Cecelia.agent_capabilities(::Scripted) = (; native_schema = true, native_mcp = true, resumable = true)
function Cecelia._run_agent_once(a::Scripted, prompt, cfg; kw...)
    env = JSON3.read(read(cfg, String)).mcpServers[Symbol(Cecelia.OBSERVER_MCP_NAME)].env
    reply = popfirst!(a.script)(string(get(env, :CECELIA_LEADS_RUN, "")))
    Cecelia.AgentResult(true, "", 0, 0, "s1", "", JSON3.read(JSON3.write(reply)), String[])
end
function post(f, body)
    st, out = f(Vector{UInt8}(JSON3.write(body)))
    st == 200 || error("$f: $out")
    JSON3.read(out isa AbstractString ? out : JSON3.write(out), Dict{String,Any})
end

function study()
    proj = create_project!(name = NAME)
    set = add_set!(proj; name = "Treatment study"); save!(proj)
    tables = Dict{String,Any}()
    for mouse in 1:12, position in 1:2
        group = mouse <= 6 ? "control" : "treated"
        img = add_image!(set; name = "M$(mouse)_$(group)_pos$(position)")
        merge!(img.attr, Dict("Treatment" => group, "Mouse" => "M$mouse", "Position" => string(position)))
        img.im_channel_names = Dict{String,Any}("default" => ["Orange", "Blue", "Marker A", "Marker B", "Marker C"], "_active" => "default")
        img.label_props = Dict{String,Any}("cells" => "cells.h5ad", "_active" => "cells")
        merge!(img.meta, Dict{String,Any}("SizeC" => 5, "SizeZ" => 26, "SizeT" => 1, "SizeX" => 1000, "SizeY" => 1000,
            "PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5, "PhysicalSizeZ" => 2.0, "PhysicalSizeUnit" => "µm"))
        Cecelia.save!(img)
        tables[joinpath(mkpath(img_label_props_dir(img)), "cells.h5ad")] = (; mouse, position)
    end
    mktempdir() do dir
        plan = joinpath(dir, "plan.json"); write(plan, JSON3.write(tables))
        run(addenv(`$(python_bin_path()) $(joinpath(@__DIR__, "leads_study.py")) $plan`, "PYTHONPATH" => joinpath(@__DIR__, "..", "..", "python")))
    end
    for img in images(set)
        m = load_pop_tree(img; value_name = "cells")
        t = LinearTransform()
        add_pop!(m, "blue"; colour = "#0072B2", gate = RectangleGate("mean_intensity_0", "mean_intensity_1", t, t, 0.0, 350.0, 350.0, 1e5))
        add_pop!(m, "orange"; colour = "#E69F00", gate = RectangleGate("mean_intensity_0", "mean_intensity_1", t, t, 350.0, 1e5, 0.0, 350.0))
        save_pop_tree!(m, img)
    end
    set_experiment_design!(proj, set, experiment_design_from(Dict{String,Any}("question" => QUESTION, "expect" => "unsure", "mode" => "designed",
        "group" => ["Treatment"], "parents" => ["Mouse"], "unit" => ["Position"], "status" => "confirmed")))
    proj, set
end

function find_leads(uid, set)
    rows = Any[]
    find(run) = begin
        for a in ASKED; push!(rows, post(api_leads_compare, merge(Dict{String,Any}("runId" => run), a))); end
        named = [Dict("comparison" => rows[k]["id"], "higher" => higher, "sentence" => s, "why" => why) for (k, higher, s, why) in FOUND]
        Dict("leads" => named)
    end
    _KIWI_AGENT[] = let a = Scripted([find, _ -> Dict("checks" => []), _ -> Dict("gaps" => [])]); _ -> a end
    Cecelia.AI_PROFILE_DEFAULT[] = true
    post(api_leads_start, Dict("projectUid" => uid, "setUid" => set.uid, "model" => "opus"))
    t0 = time()
    while haskey(_LEADS_RUNS, uid)
        time() - t0 > 300 && error("the run did not end")
        sleep(0.1)
    end
    st = JSON3.read(api_leads_status(HTTP.Request("GET", "/api/leads/status?projectUid=$uid&setUid=$(set.uid)"))[2], Dict{String,Any})
    st["lastEntry"] === nothing && error("no entry: $(st["lastRun"])")
    st["lastEntry"]["entryId"]
end

# The lead's plot on its board, as a click on Claim opens it.
open_plot(uid, entry) = post(api_leads_plot, Dict("projectUid" => uid, "entryId" => entry, "leadId" => "L1"))

# The claim stated on that plot, which keeps it as the claim box does (ClaimStrip.vue).
function state_claim(proj, set, entry)
    claim = post(api_claim_state, Dict("projectUid" => proj.uid, "setUid" => set.uid, "populations" => [BLUE, ORANGE], "measure" => "sphericity",
        "unitAttrs" => ["Mouse"], "text" => CLAIM, "source" => Dict("kind" => "lead", "entryId" => entry, "leadId" => "L1")))
    path = Cecelia.boards_doc_path(proj.root)
    doc = read_boards_doc(path)
    layouts = JSON3.read(JSON3.write(doc.layouts), Dict{String,Any})        # as read, the layouts can't be changed
    slot = only(values(layouts))["contents"][1]["state"]
    merge!(slot, Dict("claimEntryId" => claim["entryId"], "claimText" => CLAIM, "claimUnits" => ["Mouse"]))
    merge!(doc.layouts, layouts)
    write_boards_doc(path, doc; version = doc.version + 1)
end

proj, set = study()
if STAGE > 1
    entry = find_leads(proj.uid, set)
    m = _read_bb_meta(proj.uid, entry)["leads"]
    for x in m["leads"]; println(stderr, x["verdict"], ": ", x["sentence"], " adjusted p ", x["pAdjusted"], ", ", x["percent"], " %"); end
    [x["verdict"] for x in m["leads"]] == ["lead", "maybe"] || error("the study no longer gives one lead and one maybe: pick another SEED (leads_study.py). Failed: $([(x["sentence"], x["notHeldBecause"]) for x in m["notHeld"]])")
    STAGE > 2 && open_plot(proj.uid, entry)
    STAGE > 3 && state_claim(proj, set, entry)
end
println(JSON3.write((; projectUid = proj.uid)))
