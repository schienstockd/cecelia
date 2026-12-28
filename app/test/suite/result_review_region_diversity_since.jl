# RESULT-REVIEW: result-0d9df04e
# Region clustering writes local diversity since 0.2.14 (CHANGELOG 0.2.14 → Added, #2567): an older run neither
# states it nor cites its measure (Hill 1973).
@testset "Methods report: a region run from before local diversity does not state it" begin
    fn = "clustRegions.cluster"
    params = merge(Cecelia._spec_field_by_key(Cecelia._fn_specs(fn), "default"), Dict{String,Any}("basisPops" => ["B/a"]))
    foreach(k -> delete!(params, k), ("pooling", "cellRegion"))
    function md(v)
        proj = create_project!(name = "methods-region-$(rand(1000:9999))")
        s = add_set!(proj; name = "s")
        img = add_image!(s; name = "img")
        write(Cecelia.run_log_path(img._dir), JSON3.write([Dict{String,Any}("taskId" => "r", "fun" => fn, "status" => "done",
            "at" => "2026-11-20T12:00:00", "params" => params, "ceceliaVersion" => v)]))
        r = methods_report(proj; set_uid = s.uid)
        rm(proj.root; recursive = true)
        r
    end
    old, new = md("0.2.13"), md("0.2.14")
    @test occursin("grouped into regions by their neighbourhood", old["markdown"])
    @test !occursin("diversity", lowercase(old["markdown"])) && !occursin("cells left out", old["markdown"])
    @test !occursin("10.2307/1934352", only(old["table"])["cite"])
    @test occursin("Local diversity was the effective number", new["markdown"]) && occursin("Diversity and Evenness", new["markdown"])
    @test occursin("10.2307/1934352", only(new["table"])["cite"])
end
