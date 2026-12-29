# RESULT-REVIEW: result-f5cd6413
# Cells that keep their direction in plane while their real Z motion is irregular, with no localisation
# error: none of Z is jitter, and leaving it out reads speeds about a fifth too low.
@testset "motion dimensions: irregular but real Z motion is not dropped" begin
    for seed in 1:5, (keep, sd_z) in ((0.8, 1.0), (0.6, 1.3))
        rng = Xoshiro(seed)
        tracks = map(1:200) do id
            v = randn(rng, 2); P = zeros(16, 3)
            for k in 2:16
                v = keep .* v .+ sqrt(1 - keep^2) .* randn(rng, 2)
                P[k, :] = P[k-1, :] .+ [v[1], v[2], sd_z * randn(rng)]
            end
            Cecelia.Track(id, Float64.(0:15), P)
        end
        d = Cecelia._detect_motion_dims(tracks)
        @test d.dims == 3 && d.confidence == "low"          # low: the run carries the "check Z" finding
        @test d.metrics["zJitterShare"] < 0.1               # the truth is 0
    end
end
