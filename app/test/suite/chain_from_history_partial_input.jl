# Chain from history on images that read different inputs (`_mr_two_image_log`): one image segmented
# on its drift-corrected version, the other (run later) on raw. Segmentation must wait for drift
# correction, whatever the newest run read — the `valueName` conflict lets the user pick driftCorrected.

@testset "Chain from history — a step waits for what any image read" begin
    proj, s, imgs = _mr_two_image_log(_ -> nothing)
    tpl = chain_from_history(proj, [i.uid for i in imgs])["template"]
    id(fn) = only(n["id"] for n in tpl["nodes"] if n["fn"] == fn)
    @test any(e -> e["from"] == id("cleanupImages.driftCorrect") && e["to"] == id("segment.cellpose"), tpl["edges"])
    rm(proj.root; recursive = true)
end

# A hand correction names one image's labels by id, so a suggested chain must not carry its edits to
# other images. The parameter table still reports it: it did change that image's cells.
@testset "Chain from history — a hand correction is left out, not replayed" begin
    fn = "segment.correct_measures"
    proj, s, imgs = _mr_two_image_log() do logs
        cor = deepcopy(logs[1][end])
        cor["fun"] = fn; cor["taskId"] = "COR001"; cor["at"] = "2026-11-17T10:00:00"
        cor["params"] = Dict("valueName" => cor["valueName"], "labelOps" => """[{"op":"label.remove","t":0,"labels":[8]}]""")
        push!(logs[1], cor)
    end
    r = chain_from_history(proj, [i.uid for i in imgs])
    @test isempty(_hnode(r, fn)) && length(_hnode(r, "segment.cellpose")) >= 1
    @test only(n["imageUid"] for n in r["notReplayed"] if n["fn"] == fn) == imgs[1].uid
    @test any(row -> row["task"] == fn, history_params_table(proj, [i.uid for i in imgs]; usage_runs = Set{Tuple{String,String,String}}()))
    @test all(Cecelia._has_one_off, ("segment.correct", fn, "tracking.correct", "tracking.correct_measures"))
    @test !Cecelia._has_one_off("segment.cellpose")
    rm(proj.root; recursive = true)
end
