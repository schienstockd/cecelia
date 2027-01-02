# RESULT-REVIEW: result-5f2e3238
# The surface distance to a target is searched up to 50 µm and stored as NaN beyond it. A cell further away
# than that is outside the contact; only a frame in which no cell has a distance held no target.
@testset "contact bouts — a target beyond the surface search is not a missing target" begin
    C, D, N = ("live.cell.$k#flow./DC" for k in ("contact", "min_distance", "contact_id"))
    n = 10
    # track 1 stays far off; track 2 is far, touches in frames 3-5, is far again; track 3 is 20 µm away throughout
    touch(f) = f in 3:5
    cells = DataFrame("track_id" => repeat([1, 2, 3]; inner = n), "centroid_t" => repeat(0:n-1, 3), "label" => 1:3n,
                      C => [zeros(n); Float64.(touch.(0:n-1)); zeros(n)],
                      D => [fill(NaN, n); [touch(f) ? 2.0 : NaN for f in 0:n-1]; fill(20.0, n)])
    cells[!, N] = [isfinite(d) ? 900.0 : 0.0 for d in cells[!, D]]
    t = Cecelia.track_bout_table(cells, C .* [".nBouts", ".boutMean", ".nCensored"]; time_col = "centroid_t", time_step = 0.5)
    @test t[!, C * ".nBouts"] == [0, 1, 0]
    @test t[!, C * ".nCensored"] == [0, 0, 0]
    @test isequal(t[!, C * ".boutMean"], [NaN, 1.5, NaN])
end
