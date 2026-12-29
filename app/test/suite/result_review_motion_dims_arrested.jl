# RESULT-REVIEW: result-b7e81502
# Arrested or slow cells in a coarse Z-stack: the XY steps are mostly localisation error too, and all of Z
# is. Measured in 3D, their speed is about three times too high.
@testset "motion dimensions: Z that is all error is dropped for arrested and slow cells" begin
    for seed in 1:5, sd_xy in (0.0, 0.3)
        rng = Xoshiro(seed)
        tracks = map(1:200) do id
            P = cumsum(hcat(sd_xy .* randn(rng, 16, 2), zeros(16)); dims = 1)
            Cecelia.Track(id, Float64.(0:15), P .+ randn(rng, 16, 3) .* [0.3 0.3 1.5])
        end
        d = Cecelia._detect_motion_dims(tracks)
        @test d.dims == 2 && d.confidence == "high"
        @test d.metrics["zJitterShare"] > 0.8               # the truth is 1
    end
end
