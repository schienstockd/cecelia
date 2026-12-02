# Set XY pixel size through the metadata route's own handler, in-process (no server).
ENV["CECELIA_NO_SERVE"] = "1"
const SETUP = ARGS[1]; const PX = parse(Float64, ARGS[2])
using JSON3
s = JSON3.read(read(SETUP, String))
ENV["CECELIA_DEV_DIR"] = String(s.devDir)
ENV["CLAUDE_CONFIG_DIR"] = mktempdir()
include(joinpath(ARGS[3], "api", "src", "server.jl"))
vals = Dict(String(im.uid) => Dict("PhysicalSizeX" => PX, "PhysicalSizeY" => PX, "PhysicalSizeUnit" => "micrometer")
            for im in s.images)
code, body = api_images_meta_set(Vector{UInt8}(JSON3.write(Dict("projectUid" => String(s.projectUid), "values" => vals))))
println(code, " ", body)
