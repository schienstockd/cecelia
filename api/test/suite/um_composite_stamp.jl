# RESULT-REVIEW: result-e1909667
# A composite (`segment.cellposeMeasure`, `tracking.bayesian_track_measures`) serves its steps' µm params
# already scaled to the named images, so it must carry the same `umScale` stamp as its steps — without it
# the MCP note called those scaled numbers "per-µm reference values", inviting a second scale-down.

@testset "API: a composite's served µm defaults carry the umScale stamp" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    dirs["projects"] = mktempdir()
    try
        proj = create_project!(name = "api-um-composite")
        img  = add_image!(add_set!(proj; name = "sim"); name = "sim",
                          meta = Dict{String,Any}("PhysicalSizeX" => 0.041, "PhysicalSizeY" => 0.041,
                                                  "PhysicalSizeUnit" => "micrometer"))
        for (cat, fns) in (("segment", ("segment.cellpose", "segment.cellposeMeasure")),
                           ("tracking", ("tracking.bayesian_tracking", "tracking.bayesian_track_measures")))
            st, body = api_task_definitions(HTTP.Request("GET",
                "/api/tasks/definitions?category=$cat&projectUid=$(proj.uid)&imageUids=$(img.uid)"))
            @test st == 200
            specs = JSON3.read(body)[Symbol(cat)]
            for fn in fns
                s = only(filter(x -> String(x.fun_name) == fn, collect(specs)))
                @test get(s, :umScale, nothing) == 0.1 || (@info "no umScale stamp" fn; false)
            end
        end
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end
