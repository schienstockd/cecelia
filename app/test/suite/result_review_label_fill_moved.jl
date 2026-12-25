# RESULT-REVIEW: result-c9ac7434
# A cell that lies elsewhere on the next outlined plane is a whole cell on the planes between, however far it
# moved: the filled shape never shrinks to the little the two outlines share.
@testset "label edits: a filled plane holds a whole cell at every move" begin
    ellipse(cx, cy, a, b) = (; x0 = cx - a, y0 = cy - b, mask = [(x / a)^2 + (y / b)^2 <= 1 for x in -a:a, y in -b:b])
    for (a, b) in ((5, 5), (8, 8), (12, 12), (12, 4)), (ux, uy) in ((1, 0), (0, 1), (1, 1)), d in 0:30
        from, to = ellipse(40, 40, a, b), ellipse(40 + d * ux, 40 + d * uy, a, b)
        s = interpolate_shape(from, to, 0.5)
        @test count(s.mask) >= 0.7 * count(from.mask)
        # and half way across
        c = sum(i -> [i[1], i[2]], findall(s.mask)) / count(s.mask) .+ [s.x0, s.y0] .- 1
        @test all(abs.(c .- [40 + d * ux / 2, 40 + d * uy / 2]) .<= 0.6)
    end
end
