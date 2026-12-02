# QC_CORRECTNESS_PLAN B: null split of one condition; false-positive rate cells-as-n vs images-as-n.
using Cecelia, DataFrames, Random, Statistics
ls = split.(readlines(ARGS[1])[2:end], ",")
df = DataFrame(image = [String(l[1]) for l in ls], area = [parse(Float64, l[2]) for l in ls], actin = [parse(Float64, l[3]) for l in ls])
imgs = unique(df.image); rng = MersenneTwister(1); N = 1000
for m in (:area, :actin)
    fp_c = fp_i = warn_c = warn_i = 0
    for _ in 1:N
        a = Set(shuffle(rng, imgs)[1:length(imgs) ÷ 2])
        inA = in.(df.image, Ref(a))
        cells = Dict("A" => Float64.(df[inA, m]), "B" => Float64.(df[.!inA, m]))
        means = Dict(g => [mean(df[(df.image .== i), m]) for i in imgs if (i in a) == (g == "A")] for g in ("A", "B"))
        rc = Cecelia.run_stats(cells; test = :mannwhitney); ri = Cecelia.run_stats(means; test = :mannwhitney)
        fp_c += rc.p_value < 0.05; fp_i += ri.p_value < 0.05
        nimg = [length(a), length(imgs) - length(a)]
        warn_c += any(f -> f["code"] == "stats.cells_as_replicates", Cecelia.stats_qc_findings([sum(inA), sum(.!inA)], nimg))
        warn_i += any(f -> f["code"] == "stats.cells_as_replicates", Cecelia.stats_qc_findings(nimg, nimg))
    end
    println("$m: FPR cells-as-n $(fp_c/N)  images-as-n $(fp_i/N)  cells_as_replicates fired: cells $(warn_c/N) images $(warn_i/N)")
end
