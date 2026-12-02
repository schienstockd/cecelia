using JSON3
s = JSON3.read(read(ARGS[1], String)); ENV["CECELIA_DEV_DIR"] = String(s.devDir)
using Cecelia; init_cecelia!()
run_tasks(String(s.projectUid), [String(im.uid) for im in s.images]; fun_name = "cleanupImages.smooth",
    params = Dict{String,Any}("valueName" => "default", "spatialMethod" => "gaussian", "spatialSigma" => 4.0,
                              "temporalFrames" => 1), on_log = l -> nothing)
