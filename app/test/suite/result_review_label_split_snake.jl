# RESULT-REVIEW: result-fae196ca
# Split cuts where the user dragged: every other arm of a winding cell stays with the part it is joined to,
# however often the longer line meets it.
@testset "label edits: Split of a winding cell cuts off one tip only" begin
    # n upright arms, joined alternately at the bottom and the top
    function snake(n)
        c = falses(6n, 20, 1)
        for a in 0:n-1
            c[6a+1:6a+3, 3:18, 1] .= true
            a < n - 1 && (c[6a+1:6a+9, isodd(a) ? (3:5) : (16:18), 1] .= true)
        end
        c
    end
    for n in 2:7
        c = snake(n)
        # dragged across the first arm at y = 10: the 3 × 8 pixels above the line
        tip = falses(size(c)); tip[1:3, 3:10, 1] .= true
        @test split_label(c, (-1.0, 10.0), (4.0, 10.0), 1) == tip
    end
end
