# A request whose client has gone (app/src/request_cancel.jl): the set-level `pop_df` and the perPop
# denominator (`_per_counts`) check between images, so a replaced plot request stops at the next image
# instead of reading every one.
@testset "request cancel — plot reads stop between images" begin
    fx = fixture_for(:cells)
    img = Cecelia._load_image(fx.dir)
    vn = something(fx.value_name, "B")
    imgs, uids = [img, img, img], ["a", "b", "c"]
    read_all() = pop_df(imgs, uids, "flow", ["/"]; value_name = vn)

    @test Set(read_all().uID) == Set(uids)                         # no request bound: every image read

    checks = Ref(0)
    after_first = () -> (checks[] += 1; checks[] > 1)              # the client goes after image 1
    @test_throws RequestCancelledError with_request_cancel(read_all, after_first)
    @test checks[] == 2                                            # stopped before image 2 was read

    @test with_request_cancel(() -> nrow(read_all()), () -> false) == nrow(read_all())

    # the perPop denominator reads each image too (`_per_counts`)
    counts() = Cecelia._per_counts(imgs, uids, "flow", (vn, "/"))
    @test length(counts()) == 3
    checks[] = 0
    @test_throws RequestCancelledError with_request_cancel(counts, after_first)
    @test checks[] == 2
end
