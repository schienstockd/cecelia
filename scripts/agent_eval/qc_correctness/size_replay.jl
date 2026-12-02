using Cecelia, JSON3
for (label, root, ds) in (("counting", ARGS[1], (5.0, 15.0, 60.0)), ("HeLa", ARGS[2], (10.0, 30.0, 60.0)))
    files = filter(isfile, [joinpath(root, d, "tasks", "segment_counts.json") for d in readdir(root)])
    isempty(files) && (files = [f for d in readdir(root) for f in (joinpath(root, d, "tasks", x) for x in (isdir(joinpath(root, d, "tasks")) ? readdir(joinpath(root, d, "tasks")) : String[])) if endswith(f, "segment_counts.json")])
    for d in ds
        tally = Dict{String,Int}(); n = 0
        for f in files
            st = get(JSON3.read(read(f, String)), :objectStats, nothing); isnothing(st) && continue
            n += 1
            for x in Cecelia.seg_object_qc_findings(st; diameter_um = d); tally[x["code"]] = get(tally, x["code"], 0) + 1; end
        end
        println(rpad(label, 9), " Diameter ", d, " µm over ", n, " images → ", isempty(tally) ? "quiet" : tally)
    end
end
