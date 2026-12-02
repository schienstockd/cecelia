using JSON3
s = JSON3.read(read(ARGS[1], String)); ENV["CECELIA_DEV_DIR"] = String(s.devDir)
using Cecelia; init_cecelia!()
im = s.images[1]
for st in (0.5, 0.7)
    vn = "st" * replace(string(st), "." => "")
    run_tasks(String(s.projectUid), [String(im.uid)]; fun_name = "segment.cellposeMeasure",
        params = Dict{String,Any}("valueName" => "default", "outputValueName" => vn,
            "models" => Dict{String,Any}("0" => Dict{String,Any}("model" => "cpsam_v2", "matchAs" => "base",
                "cellChannels" => ["Channel 0"], "nucChannels" => String[], "cellDiameter" => 8.0,
                "normalise" => 99.9, "stitchThreshold" => st))),
        on_log = l -> occursin(r"QC\]", l) && println(vn, " ", l))
end
