# Claude's gating copy (`copy_gating` → POST /api/gating/pop/copy-own), its gates on a scratch table
# (`ImageView.gate_df` → POST /api/gating/evaluate-table), both on a temp copy of a cell-table fixture, and
# what an unknown route answers a Claude session.

# `f(ids, call, target)`: `ids` the source image's request ids, `call(route, body; claude = true)` through
# the router, `target(uid)` a second image with the same table and no gating (its dir).
function _with_copy_project(f)
    fx = fixture_for(:cells)
    fx === nothing && return @test_skip "cell-table fixture missing"
    dir = mktempdir()
    cp(fx.project, joinpath(dir, basename(fx.project)))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    empty!(_GATING_HISTORY)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        puid, uid, vn = basename(fx.project), fx.uid, fx.value_name
        src = _gating_image(puid, uid)[1]._dir
        rm(joinpath(src, "gating"); recursive = true, force = true)
        function target(new)
            tgt = joinpath(dirname(src), new)
            cp(src, tgt)
            rm(joinpath(tgt, "gating"); recursive = true, force = true)
            rm(joinpath(tgt, "runlog.json"); force = true)
            ccid = joinpath(tgt, "ccid.json")
            write(ccid, replace(read(ccid, String), "\"uid\": \"$uid\"" => "\"uid\": \"$new\""))
            tgt
        end
        ids = Dict{String,Any}("projectUid" => puid, "imageUid" => uid, "valueName" => vn)
        function call(route, obj; claude = true)
            hdr = claude ? ["X-Cecelia-Client" => "claude", "X-Cecelia-Session" => "s1"] : Pair{String,String}[]
            st, b = handle_http(HTTP.Request("POST", route, hdr),
                                Vector{UInt8}(JSON3.write(merge(ids, obj); allow_inf = true)))
            (st, JSON3.read(b))
        end
        f(ids, call, target)
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        empty!(_GATING_HISTORY)
    end
end

# A population the user draws: cells whose label is over `lo`.
_user_pop(name, lo; kw...) = merge(Dict{String,Any}("popType" => "flow", "name" => name,
    "filter" => Dict{String,Any}("measure" => "label", "fun" => "gt", "values" => lo)),
    Dict{String,Any}(String(k) => v for (k, v) in kw))

@testset "API: copy-own puts a whole tree on other images and replaces only Claude's" begin
  _with_copy_project() do ids, call, target
    vn = ids["valueName"]
    a, b = target("CopyTa"), target("CopyTb")
    tree(d) = load_pop_tree(d, vn; pop_type = "flow")
    copyto(uids; kw...) = call("/api/gating/pop/copy-own", Dict{String,Any}("toImageUids" => uids,
                                                                            (String(k) => v for (k, v) in kw)...))
    @test copyto(["CopyTa"])[1] == 422                                   # nothing to copy yet
    @test call("/api/gating/pop/add", _user_pop("qc", 1); claude = false)[1] == 200
    @test call("/api/gating/pop/add", _user_pop("T", 3; parent = "/qc"); claude = false)[1] == 200

    # a dry run says what it would do and writes nothing
    st, r = copyto(["CopyTa", "CopyTb", "Nope"]; dryRun = true)
    @test st == 200 && r.dryRun && Set(String.(r.copied)) == Set(["CopyTa", "CopyTb"])
    @test String(r.skipped[:Nope]) == "not found"
    @test !isfile(gating_path(a, vn; pop_type = "flow"))

    # one call, every image: the same tree, stamped as Claude's
    st, r = copyto(["CopyTa", "CopyTb"])
    @test st == 200 && collect(String, r.populations) == ["/qc", "/qc/T"]
    for d in (a, b)
        m = tree(d)
        @test Set(pop_paths(m)) == Set(["/qc", "/qc/T"])
        @test all(p -> p.created_by["via"] == "claude" && p.updated_by === nothing, values(m.pops))
    end
    # the source is still the user's, unstamped
    src = _gating_image(ids["projectUid"], ids["imageUid"])[1]
    @test all(p -> p.created_by === nothing, values(load_pop_tree(src; value_name = vn, pop_type = "flow").pops))

    # already gated: kept, unless `replace`, which takes Claude's own copies only
    @test call("/api/gating/pop/add", _user_pop("B", 5); claude = false)[1] == 200
    st, r = copyto(["CopyTa"])
    @test st == 200 && isempty(r.copied) && String(r.skipped[:CopyTa]) == "already gated"
    @test Set(pop_paths(tree(a))) == Set(["/qc", "/qc/T"])
    # the user edits one population on b; a run reads one on a third image
    @test call("/api/gating/pop/rename", Dict("imageUid" => "CopyTb", "popType" => "flow", "path" => "/qc/T",
                                              "newName" => "mine"); claude = false)[1] == 200
    target("CopyTc")
    @test copyto(["CopyTc"])[1] == 200
    append_run_log!(_gating_image(ids["projectUid"], "CopyTc")[1], "clustPops.cluster", vn, "done",
                    Dict("popsToCluster" => ["$vn/qc"]))
    st, r = copyto(["CopyTa", "CopyTb", "CopyTc"]; replace = true)
    @test st == 200 && collect(String, r.copied) == ["CopyTa"]
    @test occursin("/qc/mine", String(r.skipped[:CopyTb])) && occursin("clustPops.cluster", String(r.skipped[:CopyTc]))
    @test Set(pop_paths(tree(a))) == Set(["/qc", "/qc/T", "/B"]) && Set(pop_paths(tree(b))) == Set(["/qc", "/qc/mine"])

    # the user's Undo takes the copy back
    @test call("/api/gating/undo", Dict("imageUid" => "CopyTa", "popType" => "flow"); claude = false)[1] == 200
    @test Set(pop_paths(tree(a))) == Set(["/qc", "/qc/T"])

    # a gating file that won't load is somebody's: never written over
    path = gating_path(a, vn; pop_type = "flow")
    write(path, "{not json")
    st, r = copyto(["CopyTa"]; replace = true)
    @test st == 200 && isempty(r.copied) && haskey(r.skipped, :CopyTa)
    @test read(path, String) == "{not json"
    @test copyto(["CopyTa"]; popType = "clust")[1] == 422
  end
end

@testset "API: Undo after the user's gating copy never skips past the tree it replaced" begin
  _with_copy_project() do ids, call, target
    a, b = target("CopyTa"), target("CopyTb")
    user(route, uid, obj = Dict{String,Any}()) =
        call(route, merge(Dict{String,Any}("popType" => "flow"), obj, Dict{String,Any}("imageUid" => uid)); claude = false)
    paths(d) = Set(pop_paths(load_pop_tree(d, ids["valueName"]; pop_type = "flow")))
    add(uid, name) = (r = user("/api/gating/pop/add", uid, _user_pop(name, 1)); @test r[1] == 200; r[2])
    add(ids["imageUid"], "qc")
    for t in ("CopyTa", "CopyTb"), name in ("x", "y", "z")
        add(t, name)
    end
    @test user("/api/gating/undo", "CopyTa")[1] == 200                   # one step each way on a
    @test user("/api/gating/copy", ids["imageUid"], Dict{String,Any}("toImageUids" => ["CopyTa"]))[1] == 200
    for way in ("undo", "redo")
        @test user("/api/gating/$way", "CopyTa")[1] == 409
        @test paths(a) == Set(["/qc"])
    end
    # an edit after the copy is undone back to the copy, and no further
    @test add("CopyTa", "new").canUndo
    st, r = user("/api/gating/undo", "CopyTa")
    @test st == 200 && !r.canUndo && paths(a) == Set(["/qc"])
    # an image it did not copy to keeps its steps
    @test user("/api/gating/undo", "CopyTb")[1] == 200 && paths(b) == Set(["/x", "/y"])
  end
end

@testset "API: evaluate-table applies an image's gates to a table that is not in the project" begin
  _with_copy_project() do ids, call, target
    vn = ids["valueName"]
    img = _gating_image(ids["projectUid"], ids["imageUid"])[1]
    vars = col_names(label_props(img; value_name = vn); data_type = :vars)
    x, y = first(filter(startswith("mean_intensity"), vars)), "area"     # x varies between cells
    gate(tr, x0, x1) = Dict{String,Any}("kind" => "rectangle", "x_channel" => x, "y_channel" => y,
                                        "x_transform" => tr, "x_min" => x0, "x_max" => x1, "y_min" => -1e12, "y_max" => 1e12)
    evaluate(body) = call("/api/gating/evaluate-table", body)
    rows(r, p) = collect(Int, r.membership[Symbol(p)])
    @test evaluate(Dict())[1] == 404                                     # no gates yet
    @test call("/api/gating/pop/add-gate", Dict("name" => "mid", "gate" => gate(Dict("kind" => "linear"), 10.0, 20.0)))[1] == 200
    @test call("/api/gating/pop/add-boolean", Dict("name" => "rest", "op" => "and", "not" => ["/mid"]))[1] == 200

    # by hand: rows 1 and 3 (0-based) are inside 10..20, NaN is in no gate, and `rest` is what is left
    table = Dict(x => [5.0, 15.0, NaN, 12.0, Inf], y => [1.0, 1.0, 1.0, 1.0, 1.0])
    st, r = evaluate(Dict("columns" => table))
    @test st == 200 && r.rows == 5 && rows(r, "/mid") == [1, 3] && rows(r, "/rest") == [0, 2, 4]

    # what a population needs, its parents and terms included; a table without it is refused, not read as empty
    @test call("/api/gating/pop/add", _user_pop("kid", 2; parent = "/rest"); claude = false)[1] == 200
    st, r = evaluate(Dict("pops" => ["/rest/kid"]))
    @test st == 200 && Set(String.(r.needed)) == Set([x, y, "label"])
    st, r = evaluate(Dict("pops" => ["/mid"], "columns" => Dict(x => [1.0])))
    @test st == 422 && occursin(y, String(r.error))
    @test evaluate(Dict("pops" => ["/mid"], "columns" => Dict(x => [1.0], y => [1.0, 2.0])))[1] == 422
    @test evaluate(Dict("pops" => ["/nope"], "columns" => table))[1] == 404

    # the image's own table gives the image's own membership, transform and all
    df = label_props(img; value_name = vn) |> lp -> select_cols(lp, [x, y]) |> as_df
    vals(c) = Float64.(df[!, c])                                         # exact in JSON, unlike a Float32
    s = sort(vals(x))
    cut = asinh((s[end ÷ 2] + s[end ÷ 2 + 1]) / 2 / 50)                  # between two cells, about half below
    @test call("/api/gating/pop/add-gate", Dict("name" => "low", "gate" => gate(Dict("kind" => "asinh", "cof" => 50), -100.0, cut)))[1] == 200
    st, r = evaluate(Dict("pops" => ["/low"], "columns" => Dict(x => vals(x), y => vals(y))))
    m = load_pop_tree(img; value_name = vn, pop_type = "flow")
    recompute!(m, pop_membership_fetch(img, vn, "flow"))
    mine = Set(df.label[rows(r, "/low") .+ 1])
    @test st == 200 && 0 < length(mine) < size(df, 1)
    @test mine == Set(cells_in_pop(m, "/low"))
  end
end

@testset "API: an unknown route tells a Claude session its tools and the app differ" begin
    ask(hdr, method = "POST") = handle_http(HTTP.Request(method, "/api/workbench/add", hdr), Vector{UInt8}("{}"))
    st, b = ask(["X-Cecelia-Client" => "claude"])
    @test st == 404 && occursin("different versions", b) && occursin("restart this Claude session", b)
    @test occursin("different versions", ask(["X-Cecelia-Client" => "claude"], "GET")[2])
    st, b = ask(Pair{String,String}[])                                   # the browser: as before
    @test st == 404 && JSON3.read(b).error == "Not found: /api/workbench/add"
    # a handler's own 404 is about the image, not the session
    st, b = handle_http(HTTP.Request("POST", "/api/gating/pop/add-gate", ["X-Cecelia-Client" => "claude"]),
                        Vector{UInt8}(JSON3.write((; projectUid = "nope01", imageUid = "x", valueName = "B"))))
    @test st == 404 && !occursin("different versions", b)
end
