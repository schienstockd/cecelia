# RESULT-REVIEW: result-e7a07cc4
# RESULT-REVIEW: result-1b44b7d4
# RESULT-REVIEW: result-69d181c3
# RESULT-REVIEW: result-caca1c5f
# Undoing a gating copy must leave every run and saved form of the target on the populations it named before the
# copy. A copy that moves a population the target holds to another path cannot promise that, so none is
# undoable: the user's copy records no undo step, and Claude's skips such a target. Helpers from gating_copy_own.jl.

@testset "API: no undo of a gating copy leaves a run or form naming another population" begin
  _with_copy_project() do ids, call, target
    vn, src, fun = ids["valueName"], ids["imageUid"], "clustPops.cluster"
    b = target("CopyTb"); target("CopyTc")
    user(route, uid, obj = Dict{String,Any}()) =
        call(route, merge(Dict{String,Any}("popType" => "flow"), obj, Dict{String,Any}("imageUid" => uid)); claude = false)
    own(; kw...) = call("/api/gating/pop/copy-own", Dict{String,Any}("toImageUids" => ["CopyTb"],
                                                                     (String(k) => v for (k, v) in kw)...))
    timg() = _gating_image(ids["projectUid"], "CopyTb")[1]
    paths() = Set(pop_paths(load_pop_tree(b, vn; pop_type = "flow")))
    # what the failed run (it guards nothing) and the saved form name
    refs() = (String.(Cecelia.run_log_row(only(read_run_log(timg()))).params["popsToCluster"]),
              String.(Cecelia.read_ccid_raw(Cecelia.state_file(timg()))["meta"][Cecelia.FUN_PARAMS_META_KEY][fun]["popsToCluster"]))
    source(route, obj) = @test user("/api/gating/pop/$route", src, obj)[1] == 200

    source("add", _user_pop("A", 1)); source("add", _user_pop("B", 2))
    st, r = own()
    @test st == 200 && collect(String, r.copied) == ["CopyTb"]
    picks = ["$vn/A", "$vn/B"]
    append_run_log!(timg(), fun, vn, "failed", Dict("popsToCluster" => picks))
    Cecelia.commit_state!(timg()) do d
        d["meta"] = merge(Dict{String,Any}(String(k) => v for (k, v) in get(d, "meta", Dict())),
            Dict{String,Any}(Cecelia.FUN_PARAMS_META_KEY =>
                Dict(fun => Dict("valueName" => vn, "popsToCluster" => picks))))
    end

    # an edit that moves nothing: copied again, and Undo / Redo touch the tree alone
    source("add", _user_pop("C", 3))
    @test collect(String, own(replace = true)[2].copied) == ["CopyTb"]
    @test paths() == Set(["/A", "/B", "/C"])
    for (way, tree) in (("undo", ["/A", "/B"]), ("redo", ["/A", "/B", "/C"]))
        @test user("/api/gating/$way", "CopyTb")[1] == 200
        @test paths() == Set(tree) && refs() == (picks, picks)
    end

    # /B deleted and /A renamed to /B on the source: both references would end on /B. Claude's copy says so
    source("delete", Dict{String,Any}("path" => "/B"))
    source("rename", Dict{String,Any}("path" => "/A", "newName" => "B"))
    for dry in (true, false)
        st, r = own(replace = true, dryRun = dry)
        @test st == 200 && isempty(r.copied) && occursin("/A renamed or moved", String(r.skipped[:CopyTb]))
    end
    @test paths() == Set(["/A", "/B", "/C"]) && refs() == (picks, picks)

    # its way out, delete then copy, moves nothing either, whatever is undone
    for p in ("/A", "/B", "/C")
        @test call("/api/gating/pop/delete-own", Dict("imageUid" => "CopyTb", "path" => p))[1] == 200
    end
    @test collect(String, own(replace = true)[2].copied) == ["CopyTb"]
    @test paths() == Set(["/B", "/C"])
    for _ in 1:4
        @test user("/api/gating/undo", "CopyTb")[1] == 200
        @test refs() == (picks, picks)
    end
    @test paths() == Set(["/A", "/B", "/C"])

    # the user's copy is not an undo step
    @test user("/api/gating/copy", src, Dict{String,Any}("toImageUids" => ["CopyTc"]))[1] == 200
    @test user("/api/gating/undo", "CopyTc")[1] == 409
  end
end
