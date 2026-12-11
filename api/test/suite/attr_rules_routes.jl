# A set's attribute rules (`POST /api/sets/attr-rules`): stored as given, cleared by `[]`, a malformed
# rule refused and nothing written; the set payload carries them, and an image's payload names the
# image it was made from (`derivedFrom`), which the rules read (frontend/src/utils/attrRules.ts).

@testset "API: attribute rules + derivedFrom" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    post(b) = (r = api_sets_attr_rules(Vector{UInt8}(JSON3.write(b))); (r[1], JSON3.read(r[2])))
    try
        proj = create_project!(name = "api-attr-rules")
        s    = add_set!(proj; name = "day 1")
        a    = add_image!(s; name = "M1a-WT.oir")
        c    = add_image!(s; name = "M1a-WT.oir_crop", meta = Dict{String,Any}("crop_source_uid" => a.uid))
        r    = add_image!(s; name = "reg", meta = Dict{String,Any}("register_source_uids" => [c.uid, a.uid]))
        rule = Dict("kind" => "regex", "attr" => "Mouse", "source" => "name", "regex" => "^M(\\d)", "seen" => [a.uid])

        st, b = post(Dict("projectUid" => proj.uid, "setUid" => s.uid, "rules" => [rule]))
        @test st == 200 && length(b.attrRules) == 1 && b.attrRules[1].regex == "^M(\\d)"
        payload = JSON3.read(JSON3.write(_set_payload(init_object(proj.uid, s.uid))))
        @test payload.attrRules[1].attr == "Mouse"
        @test collect(payload.attrRules[1].seen) == [a.uid]

        byname = Dict(i.name => i for i in payload.images)
        @test byname["M1a-WT.oir"].derivedFrom === nothing               # an import
        @test byname["M1a-WT.oir_crop"].derivedFrom == a.uid             # a crop names its source
        @test byname["reg"].derivedFrom == c.uid                         # a merge, its first source

        st, e = post(Dict("projectUid" => proj.uid, "setUid" => s.uid, "rules" => [Dict("kind" => "magic", "seen" => [])]))
        @test st == 400 && occursin("kind", e.error)
        @test length(attr_rules(init_object(proj.uid, s.uid))) == 1      # nothing written
        @test post(Dict("projectUid" => proj.uid, "setUid" => s.uid, "rules" => "x"))[1] == 400
        @test post(Dict("projectUid" => proj.uid, "setUid" => "nosuchset", "rules" => []))[1] == 404

        st, b = post(Dict("projectUid" => proj.uid, "setUid" => s.uid, "rules" => []))
        @test st == 200 && isempty(b.attrRules)
        @test !haskey(init_object(proj.uid, s.uid).meta, "attr_rules")
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end
