# Fault arms for QC_CORRECTNESS_PLAN A: one segment.cellposeMeasure run per arm, output named after the arm.
const SETUP = ARGS[1]; const ARMS = split(ARGS[2], ",")
using JSON3
s = JSON3.read(read(SETUP, String))
ENV["CECELIA_DEV_DIR"] = String(s.devDir)
using Cecelia
init_cecelia!()
const MATCH = haskey(ENV, "QC_EVAL_MATCH") ? parse(Float64, ENV["QC_EVAL_MATCH"]) : nothing
const SUFFIX = get(ENV, "QC_EVAL_SUFFIX", "")
const PROJ = String(s.projectUid)
const UIDS = [String(im.uid) for im in s.images]
R, G, B = "Channel 0", "Channel 1", "Channel 2"

model(ch, nuc, d, role) = Dict{String,Any}("model" => "cpsam_v2", "matchAs" => role,
    "cellChannels" => ch, "nucChannels" => nuc, "cellDiameter" => d, "normalise" => 99.9)
pair(cell_ch, nuc_ch, dc, dn) = Dict{String,Any}("0" => model([cell_ch], [nuc_ch], dc, "base"),
                                                 "1" => model([nuc_ch], String[], dn, "nuc"))
const ARM_MODELS = Dict(
    "base"       => pair(R, B, 30.0, 12.0),
    "diam_small" => pair(R, B, 10.0, 4.0),
    "diam_large" => pair(R, B, 60.0, 24.0),   # x2, not x3: the param max is 60 µm
    "swap"       => pair(B, R, 30.0, 12.0),
    "unused"     => pair(G, B, 30.0, 12.0),
    "blur"       => pair(R, B, 30.0, 12.0),
    "uncal"      => pair(R, B, 30.0, 12.0))

for arm in ARMS
    arm = String(arm)
    input = get(ENV, "QC_EVAL_INPUT_$(uppercase(arm))", "default")
    t0 = time()
    params = Dict{String,Any}("valueName" => input, "outputValueName" => arm * SUFFIX, "models" => ARM_MODELS[arm])
    isnothing(MATCH) || (params["matchThreshold"] = MATCH)   # unset = the task default
    run_tasks(PROJ, UIDS; fun_name = "segment.cellposeMeasure",
              params = params,
              on_log = line -> nothing)
    println("ARM $arm done in $(round(time() - t0; digits = 1)) s")
end
