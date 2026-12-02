using JSON3
s = JSON3.read(read(ARGS[1], String)); ENV["CECELIA_DEV_DIR"] = String(s.devDir)
using Cecelia; init_cecelia!()
for im in s.images
    t0 = time()
    run_tasks(String(s.projectUid), [String(im.uid)]; fun_name = "segment.cellposeMeasure",
        params = Dict{String,Any}("valueName" => "default", "outputValueName" => "base",
            "models" => Dict{String,Any}("0" => Dict{String,Any}("model" => "cpsam_v2", "matchAs" => "base",
                "cellChannels" => ["Channel 0"], "nucChannels" => String[], "cellDiameter" => 8.0, "normalise" => 99.9))),
        on_log = l -> occursin(r"ERROR|WARN|QC", l) && println(l))
    println("STACK $(im.name) done in $(round(time() - t0; digits = 1)) s")
end
