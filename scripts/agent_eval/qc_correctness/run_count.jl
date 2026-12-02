# Counting task: one cellpose run per arm (single channel), output named after the arm.
using JSON3
s = JSON3.read(read(ARGS[1], String)); ENV["CECELIA_DEV_DIR"] = String(s.devDir)
using Cecelia; init_cecelia!()
for spec in split(ARGS[2], ",")
    arm, d = split(spec, ":")
    t0 = time()
    run_tasks(String(s.projectUid), [String(im.uid) for im in s.images]; fun_name = "segment.cellposeMeasure",
        params = Dict{String,Any}("valueName" => "default", "outputValueName" => String(arm),
            "models" => Dict{String,Any}("0" => Dict{String,Any}("model" => "cpsam_v2", "matchAs" => "base",
                "cellChannels" => ["Channel 0"], "nucChannels" => String[], "cellDiameter" => parse(Float64, d),
                "normalise" => 99.9))), on_log = l -> nothing)
    println("ARM $arm done in $(round(time() - t0; digits = 1)) s")
end
