# RESULT-REVIEW: result-b028ae31
# The dots drawn are what the CSV holds, so a mean over them has to be the mean over all pairs and steps.
@testset "the drawn pairs and steps are an even sample" begin
    n = 70_000
    # the closest tenth of the pairs run side by side, the rest are unrelated
    distance = [((i * 7919) % n) / 100 for i in 1:n]
    prs = (track1 = fill(1, n), track2 = fill(2, n), distance = distance, angle = [d < 70 ? 20.0 : 93.0 for d in distance])
    df = DataFrame(track_id = [1.0, 2.0], centroid_t = [0.0, 0.0])
    p = Cecelia.track_pair_points(df, prs, (a, b) -> nothing; limit = 5000)
    avg(v) = sum(v) / length(v)
    @test length(p.angle) == 5000
    @test abs(avg(p.angle) - avg(prs.angle)) < 1.5
    @test abs(avg(p.distance) - avg(distance)) < 10
end
