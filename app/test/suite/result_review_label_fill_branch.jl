# RESULT-REVIEW: result-87d12d81
# A pixel inside the cell on both outlined planes is inside it on the planes filled between them, also when
# only one of the outlines has a branch or a second lobe.
@testset "label edits: a filled plane keeps what both outlines share" begin
    pix(s) = Set((s.x0 + i[1] - 1, s.y0 + i[2] - 1) for i in findall(s.mask))
    shape(f) = (; x0 = 20, y0 = 20, mask = [f(x, y) for x in 20:100, y in 20:60])
    disc(x, y, cx) = hypot(x - cx, y - 40) <= 8
    body   = shape((x, y) -> disc(x, y, 40))
    branch = shape((x, y) -> disc(x, y, 40) || (40 <= x <= 78 && 36 <= y <= 44))
    lobes  = shape((x, y) -> disc(x, y, 40) || disc(x, y, 70) || (40 <= x <= 70 && 38 <= y <= 42))
    for other in (branch, lobes), w in (0.25, 0.5, 0.75)
        @test pix(body) ⊆ pix(interpolate_shape(body, other, w)) ⊆ pix(other)
        @test pix(body) ⊆ pix(interpolate_shape(other, body, w)) ⊆ pix(other)
    end
end
