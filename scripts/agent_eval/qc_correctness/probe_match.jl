using JSON3
s = JSON3.read(read(ARGS[1], String)); ENV["CECELIA_DEV_DIR"] = String(s.devDir)
using Cecelia; init_cecelia!()
m(ch, nuc, d, role) = Dict{String,Any}("model" => "cpsam_v2", "matchAs" => role, "cellChannels" => ch,
    "nucChannels" => nuc, "cellDiameter" => d, "normalise" => 99.9)
run_tasks(String(s.projectUid), [String(s.images[1].uid)]; fun_name = "segment.cellposeMeasure",
    params = Dict{String,Any}("valueName" => "default", "outputValueName" => "probe_match05",
        "matchThreshold" => 0.05,
        "models" => Dict{String,Any}("0" => m(["Channel 0"], ["Channel 2"], 30.0, "base"),
                                     "1" => m(["Channel 2"], String[], 12.0, "nuc"))), on_log = l -> nothing)
