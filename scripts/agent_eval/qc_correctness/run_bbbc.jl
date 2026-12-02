using JSON3
s = JSON3.read(read(ARGS[1], String)); ENV["CECELIA_DEV_DIR"] = String(s.devDir)
using Cecelia; init_cecelia!()
m(ch, nuc, d, role) = Dict{String,Any}("model" => "cpsam_v2", "matchAs" => role, "cellChannels" => ch,
    "nucChannels" => nuc, "cellDiameter" => d, "normalise" => 99.9)
t0 = time()
run_tasks(String(s.projectUid), [String(im.uid) for im in s.images]; fun_name = "segment.cellposeMeasure",
    params = Dict{String,Any}("valueName" => "default", "outputValueName" => "base",
        "models" => Dict{String,Any}("0" => m(["Channel 1"], ["Channel 0"], 30.0, "base"),
                                     "1" => m(["Channel 0"], String[], 15.0, "nuc"))), on_log = l -> nothing)
println("BBBC014 done in $(round(time() - t0; digits = 1)) s")
