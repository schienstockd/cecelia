# "Fine" on a track flag (POST /api/tracking/flag-fine): the flag leaves the scan's answer and can be put back.
@testset "API: /api/tracking/flag-fine takes a flag off the list and puts it back" begin
    # any tracked table does: only the count and the keys matter
    if !isfile(api_fixture("testpr", "1", "KDIeEm", "labelProps", "B.h5ad"))   # MAINT-EXEMPT: route plumbing, no data property matters
        @test_skip "KDIeEm fixture missing"
    else
        dir = mktempdir(); cp(api_fixture("testpr"), joinpath(dir, "testpr"))   # MAINT-EXEMPT: same
        old = Cecelia.cecelia_conf()["dirs"]["projects"]
        try
            Cecelia.cecelia_conf()["dirs"]["projects"] = dir
            scan() = JSON3.read(api_track_issues(HTTP.Request("GET", "/api/tracking/issues?projectUid=testpr" *
                "&imageUid=KDIeEm&valueName=B&minLen=30&limit=3"))[2])
            say(key, fine; vn = "B") = _post(api_track_flag_fine, Dict{String,Any}("projectUid" => "testpr",
                "imageUid" => "KDIeEm", "valueName" => vn, "key" => key, "fine" => fine))[1]
            a = scan()
            @test a.total > 3 && isempty(a.fine) && length(a.issues) == 3
            @test allunique(i.key for i in a.issues) && all(i -> !isempty(i.key), a.issues)
            key = a.issues[1].key
            @test say(key, true) == 200
            b = scan()
            @test b.total == a.total - 1 && only(b.fine).key == key
            @test [i.key for i in b.issues][1:2] == [i.key for i in a.issues][2:3]      # each row kept its own key
            @test sum(values(b.counts)) == b.total
            @test say(key, false) == 200
            @test scan().total == a.total
            @test say("", true) == 400 && say(key, "yes") == 400 && say(key, true; vn = "nope") == 400
        finally
            Cecelia.cecelia_conf()["dirs"]["projects"] = old
        end
    end
end
