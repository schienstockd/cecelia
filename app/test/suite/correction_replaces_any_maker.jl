# RESULT-REVIEW: result-e8cdd99f
# A label correction with measures replaces the set it corrected, whoever made that set: a segmentation
# that measured it, a bare one that shares no step with the correction, or a run before the log. So what
# was made from the old pixels (the branch network) is stale, as it is after a bare `segment.correct`.
# Reuses `_rl_prov_fixture` from run_log_provenance.jl (included before this file).
@testset "A correction stales what was made from the set, whoever made it" begin
    have_fixture(fixture_path("testpr")) || return @test_skip "testpr fixture missing"   # MAINT-EXEMPT: run-log records only; no data property is read
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        n = Ref(0)
        function run!(img, fn, p)
            tid = "rm$(n[] += 1)"
            q  = Cecelia.with_step_defaults(Cecelia._task_from_fun_name(fn), p)
            pv = run_provenance(fn, img, q)
            Cecelia.open_run_log!(img, fn, string(get(q, "valueName", "")), q; task_id = tid,
                                  inputs = pv.inputs, replaces = pv.replaces)
            close_run_log!(img, tid, "done")
            tid, pv.replaces
        end
        ops = "[{\"op\":\"label.remove\",\"t\":0,\"id\":1}]"
        for maker in ("", "segment.importLabels", "segment.cellposeMeasure"),
            corr in ("segment.correct", "segment.correct_measures"), out in ("B", "br")
            Cecelia.cecelia_conf()["dirs"]["projects"] = _rl_prov_fixture()      # in memory only
            img = init_object("testpr", "KDIeEm")   # MAINT-EXEMPT: run-log records only; no data property is read
            m = isempty(maker) ? "" :
                run!(img, maker, Dict{String,Any}("valueName" => "default", "outputValueName" => "B"))[1]
            b, _ = run!(img, "segment.branching", Dict{String,Any}("valueName" => "B", "outputValueName" => out))
            _, rep = run!(img, corr, Dict{String,Any}("valueName" => "B", "labelOps" => ops))
            @test rep["name"] == "B" && rep["ns"] == "labels"
            out == "br" && @test get(rep, "taskId", "") == m    # (a network named "B" is itself B's newest writer)
            st = stale_outputs_for(img)
            @test b in Set(d["run"]["taskId"] for d in st.stale) || b in st.out_of_step
        end
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
end
