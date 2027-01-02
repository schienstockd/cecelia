# RESULT-REVIEW: result-a4e61855
# A frame without a distance beside cells that have one is not always "outside": the cell can be the only
# target itself, or have got no surface there. Neither ends a contact.
@testset "contact bouts — a missing distance is not the end of a contact" begin
    C, D, N = ("live.cell.$k#flow./DC" for k in ("contact", "min_distance", "contact_id"))
    # cells 1 and 2 are the targets, touching in frames 3-12; cell 3, no target, is 100 µm away. `lost`: frames
    # where target 2 was missed, so cell 1 is the only target left and cell 3's nearest
    function table(lost)
        r = []
        for f in 0:15
            on = f in 3:12
            (f in lost) || append!(r, [(1, f, on, on ? 5.0 : 40.0, 1002.0 + 10f), (2, f, on, on ? 5.0 : 40.0, 1001.0 + 10f)])
            (f in lost) && push!(r, (1, f, false, NaN, 0.0))
            push!(r, (3, f, false, 100.0, 1001.0 + 10f))
        end
        DataFrame("track_id" => first.(r), "centroid_t" => [x[2] for x in r], "label" => [1000 + 10x[2] + x[1] for x in r],
                  C => [Float64(x[3]) for x in r], D => [x[4] for x in r], N => [x[5] for x in r])
    end
    cols = C .* [".nBouts", ".boutMean", ".nCensored"]
    row(cells) = collect(Cecelia.track_bout_table(cells, cols; time_col = "centroid_t", time_step = 0.5)[1, cols])
    @test row(table(7:7)) == [1, 5.0, 0]
    @test row(table(7:10)) == [2, 1.5, 2]                  # 3-6 and 11-12: longer than a minute, both cut
    # contact with a target that is there throughout; in frame 7 cell 1 itself got no surface
    cells = table(1:0)
    i = findfirst((cells.track_id .== 1) .& (cells.centroid_t .== 7))
    cells[i, C] = 0.0; cells[i, D] = NaN; cells[i, N] = 0.0
    @test row(cells) == [1, 5.0, 0]
end
