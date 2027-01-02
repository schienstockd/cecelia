# ── Methods report (app/src/ai/methods_report.jl; docs/ANALYSIS.md → *Methods report*) ──
# The set scope runs on a REAL run log (test-data/run-logs/RFtn9f_TKufLV.json: segment → tracking ×4 →
# an HMM sweep → track clustering, every entry stamped `via: app`). Two entries are re-stamped through
# `run_author` — the function the scheduler stamps with — as Claude's, one with a model and one
# without. The chain scope runs a real chain of the in-tree test task, so its record and run log are
# what `run_chain` writes.

function _mr_project(fixture::String, n::Int = 1)
    proj = create_project!(name = "methods-$(rand(1000:9999))")
    s = add_set!(proj; name = "s")
    src = normpath(joinpath(@__DIR__, "..", "..", "..", "test-data", "run-logs", fixture * ".json"))
    imgs = [add_image!(s; name = "img$i") for i in 1:n]
    for img in imgs
        cp(src, Cecelia.run_log_path(img._dir); force = true)
    end
    proj, s, imgs
end

# One done run of `fn` as the run log records it: every spec default under `params`, and the version that ran it.
# `without` = the params it predates; no `version` = from before runs were stamped with one.
function _mr_run(fn, params = Dict{String,Any}(); without = String[], version = "0.2.16", id = "x")
    p = merge(Cecelia._spec_field_by_key(Cecelia._fn_specs(fn), "default"), params)
    foreach(k -> delete!(p, k), without)
    e = Dict{String,Any}("taskId" => id, "fun" => fn, "status" => "done", "params" => p,
                         "at" => isempty(version) ? "2026-10-20T12:00:00" : "2026-12-25T12:00:00")
    isempty(version) || (e["ceceliaVersion"] = version)
    e
end

@testset "Methods report — how an author stamp reads" begin
    @test methods_ai_phrase(Any[]) == ""
    @test methods_ai_phrase([Dict("profile" => "p", "via" => "app")]) == ""          # a person's run
    @test methods_ai_phrase([Dict("profile" => "p")]) == ""                          # a REPL run: no via
    @test methods_ai_phrase([Dict("via" => "claude", "model" => "claude-x-1")]) == "Claude (claude-x-1)"
    @test methods_ai_phrase([Dict("via" => "claude")]) == "Claude ($(Cecelia.METHODS_MODEL_UNKNOWN))"
    @test Cecelia.METHODS_MODEL_UNKNOWN == "model not recorded"
    # both: the known model first, then the gap — never one standing in for the other
    @test methods_ai_phrase([Dict("via" => "claude"), Dict("via" => "claude", "model" => "m1")]) ==
          "Claude (m1, model not recorded)"
    @test occursin("Kiwi", methods_ai_phrase([Dict("via" => "kiwi", "model" => "m2")]))
end

@testset "Methods report — set scope on a real run log" begin
    proj, s, imgs = _mr_project("RFtn9f_TKufLV")
    img = only(imgs)
    log = read_run_log(img)
    model = "claude-opus-4-1-20250805"
    for e in log
        e["taskId"] == "VpF1hG" && (e["author"] = Cecelia.run_author("default", Dict("via" => "claude", "model" => model)))
        e["taskId"] == "L3rb9J" && (e["author"] = Cecelia.run_author("default", Dict("via" => "claude")))
    end
    write(Cecelia.run_log_path(img._dir), JSON3.write(log))

    r = methods_report(proj; set_uid = s.uid)
    md = r["markdown"]
    # determinism: the same record gives the same text, byte for byte; a list of the set's images is the set
    @test methods_report(proj; set_uid = s.uid)["markdown"] == md
    @test methods_report(proj; image_uids = [img.uid])["markdown"] == md
    @test startswith(md, "> **Draft.**")
    @test occursin("*Set \"s\": 1 image", md)
    # the table is the Methods parameter table for these images (no populations: no cluster runs to keep)
    @test r["table"] == history_params_table(proj, [img.uid]; usage_runs = Set{Tuple{String,String,String}}())
    # the HMM sweep: clustering read movement_3, so 2/4/5/6 were tries — one sentence, still in the table
    hmm = Dict(m.captures[1] => row["usage"] for row in r["table"] if row["task"] == "behaviour.hmm"
               for m in [match(r"colName=(movement_\d)", row["changedFromDefault"])] if m !== nothing)
    @test hmm == Dict("movement_2" => "trial", "movement_3" => "", "movement_4" => "trial",
                      "movement_5" => "trial", "movement_6" => "trial")
    @test occursin("HMM (states + transitions) ×4 (1 image each)", md)
    # one population per tracking run, none tracked again later: each run is the method, none redone
    @test !any(row -> row["usage"] == "redone", r["table"])
    @test occursin("3-state hidden Markov model", md)
    @test !occursin("2-state", md) && !occursin("6-state", md)
    # prose, not a log: the template's words and units, not `key=value`
    @test occursin("maximum speed 10 µm/frame", md) && !occursin("maxSearchRadius", md)
    # this log predates the minutes settings: what ran is its stored frames, not the new defaults
    @test !occursin("µm/min, search", md) && occursin(r"within \d+ µm and \d+ frames?, tracks of at least \d+ timepoints", md)
    # the step Claude started names the recorded model, in its sentence and in the AI section
    # (the clustering's run-log env follows: the CPU it ran on and its seed)
    @test occursin("(started by Claude ($model); run on the CPU, random seed 0)", md)
    @test occursin("- Step *Cluster tracks*: started by Claude ($model).", md)
    # the one without a model says so — never a guessed one
    @test occursin("started by Claude (model not recorded)", md)
    @test count("- Step *", md) == 2                       # exactly the two re-stamped runs
    @test occursin(Cecelia.METHODS_CEILING, md)
    @test occursin("Cecelia 0.2.12", md)
    # every DOI the text's steps cite is in ONE numbered reference list, with its reference line
    cited = unique(strip(d) for row in r["table"] if isempty(row["usage"]) for d in split(row["cite"], "; ") if !isempty(strip(d)))
    @test !isempty(cited)
    refs = [l for l in split(md, '\n') if occursin(r"^\d+\. .* doi:10\.", l)]
    @test length(refs) == length(cited) + 1                       # + Cecelia, cited once beside the version
    @test startswith(refs[1], "1. Schienstock D et al. (2025) Cecelia") && occursin("Cecelia 0.2.12 [1].", md)
    @test all(d -> any(l -> endswith(l, "doi:$d"), refs), cited)
    # the run used cpsam_v2: the Cellpose4 paper, not the one for cyto2/cyto3
    @test occursin("Pachitariu M et al. (2026) Cellpose4", md) && !occursin("Stringer C et al. (2020) Cellpose", md)
    @test !occursin("Cite:", md)
    # an input version set the same on every image is a changed setting, like any other
    seg = only(row for row in r["table"] if row["task"] == "segment.cellposeMeasure" && row["usage"] == "")
    @test occursin("intensityValueName=driftCorrected", seg["changedFromDefault"])
    # the CSV says which rows the text left out
    @test occursin("in_methods", first(split(r["csv"], '\n'))) && occursin("no (trial)", r["csv"])
    rm(proj.root; recursive = true)
end

@testset "Methods report — a run redone later on every image is not the method" begin
    # the real log tracks OTI, gBT and P14 one at a time; a later run tracking all three re-makes all
    # of them, so the three single runs are `redone` and the later one is the step
    proj, s, imgs = _mr_project("RFtn9f_TKufLV")
    img = only(imgs)
    log = read_run_log(img)
    redo = deepcopy(only(filter(e -> e["taskId"] == "rCQPDq", log)))
    redo["taskId"] = "REDO01"; redo["at"] = "2026-11-15T15:00:00"
    redo["params"]["popsToTrack"] = ["/qc/OTI", "/qc/non-OTI/gBT", "/qc/non-OTI/P14"]
    push!(log, redo)
    write(Cecelia.run_log_path(img._dir), JSON3.write(log))
    t = history_params_table(proj, [img.uid]; usage_runs = Set{Tuple{String,String,String}}())
    tr = [row for row in t if row["task"] == "tracking.bayesian_track_measures"]
    @test length(tr) == 4
    @test count(row -> row["usage"] == "redone", tr) == 3
    @test only(row for row in tr if row["usage"] == "")["taskIds"] == ["REDO01"]
    md = methods_report(proj; set_uid = s.uid)["markdown"]
    @test occursin("Bayesian track + measures ×3, later redone (1 image each)", md)
    @test occursin("OTI, gBT and P14 cells were tracked with btrack", md)
    rm(proj.root; recursive = true)

    # redone means LATER on EVERY image the earlier run was on: a redo on one of two images, or one
    # logged the same second, leaves the earlier run the method
    for (imgs_redone, at) in ((1, "2026-11-15T15:00:00"), (2, "2026-11-15T14:18:54"))
        proj, s, imgs = _mr_project("RFtn9f_TKufLV", 2)
        for (k, img) in enumerate(imgs)
            log = read_run_log(img)
            if k <= imgs_redone
                redo = deepcopy(only(filter(e -> e["taskId"] == "rCQPDq", log)))
                redo["taskId"] = "REDO0$k"; redo["at"] = at
                redo["params"]["popsToTrack"] = ["/qc/OTI", "/qc/non-OTI/gBT", "/qc/non-OTI/P14"]
                push!(log, redo)
            end
            write(Cecelia.run_log_path(img._dir), JSON3.write(log))
        end
        t = history_params_table(proj, [i.uid for i in imgs]; usage_runs = Set{Tuple{String,String,String}}())
        @test only(row for row in t if "rCQPDq" in row["taskIds"])["usage"] != "redone"
        rm(proj.root; recursive = true)
    end
end

@testset "Methods report — a row's cite and an entry's commit print when present" begin
    proj, s, imgs = _mr_project("RFtn9f_TKufLV")
    img = only(imgs)
    log = read_run_log(img)
    foreach(e -> e["ceceliaCommit"] = "abc1234", log)
    write(Cecelia.run_log_path(img._dir), JSON3.write(log))
    md = methods_report(proj; set_uid = s.uid)["markdown"]
    @test occursin("commit abc1234", md)
    # a row's citations number into the shared list, first-cited first; a second cite of one DOI reuses it
    row = Dict{String,Any}("step" => "Cellpose", "task" => "segment.cellposeMeasure", "images" => "1/2",
                           "cite" => "10.1038/s41592-020-01018-x", "taskIds" => String[])
    refs = String["10.1083/jcb.201004104"]
    s1 = Cecelia._mr_step_sentence(row, Any[], 2, refs, Set{String}())
    @test startswith(s1, "In 1 of 2 images, ") && endswith(s1, " [2].")
    @test refs == ["10.1083/jcb.201004104", "10.1038/s41592-020-01018-x"]
    @test endswith(Cecelia._mr_step_sentence(row, Any[], 2, refs, Set{String}()), "[2].") && length(refs) == 2
    rm(proj.root; recursive = true)
end

@testset "Methods report — a step that read a population since removed is a check, not prose" begin
    proj, s, imgs = _mr_project("RFtn9f_TKufLV")
    row = Dict{String,Any}("step" => "Cluster regions", "task" => "clustRegions.cluster", "images" => "1/1",
                           "taskIds" => String[], "cite" => "")
    e = Dict{String,Any}("taskId" => "x", "fun" => "clustRegions.cluster", "status" => "done", "at" => "2026-11-19T12:00:00",
                         "params" => Dict{String,Any}("basisPops" => ["Tcells/slow", "Tcells/long meandering"]))
    checks = String[]
    txt = Cecelia._mr_step_sentence(row, Any[e], 1, String[], Set(["Tcells/slow"]), checks)
    @test !occursin("no longer", txt)
    @test only(checks) == "*Cluster regions* (1/1) read population no longer defined on these images — " *
                          "long meandering: renamed or removed since, so it cannot be rerun as recorded."
    rm(proj.root; recursive = true)
end

@testset "Methods report — a removed population is told apart from a namesake still defined" begin
    gone(refs, defined) = Cecelia._mr_missing_pops("clustRegions.cluster", Any[Dict{String,Any}("taskId" => "x",
        "fun" => "clustRegions.cluster", "status" => "done", "at" => "2026-11-19T12:00:00",
        "params" => Dict{String,Any}("basisPops" => refs))], Set(defined))
    @test gone(["A/CD4", "B/CD4"], ["A/CD4"]) == ["CD4 (B)"]
    @test gone(["A/CD4", "B/CD4"], ["A/slow"]) == ["CD4 (A)", "CD4 (B)"]
    @test gone(["A/qc/OTI", "A/other/OTI"], ["A/other/OTI"]) == ["qc/OTI"]
end

@testset "Methods report — a population removed is checked on every run, not the newest" begin
    proj, s, imgs = _mr_project("RFtn9f_TKufLV", 2)
    row = Dict{String,Any}("step" => "Cluster regions", "task" => "clustRegions.cluster", "images" => "2/2",
                           "taskIds" => String[], "cite" => "")
    run(id, at, uid, pops) = Dict{String,Any}("taskId" => id, "fun" => "clustRegions.cluster", "status" => "done",
                                              "at" => at, "uID" => uid, "params" => Dict{String,Any}("basisPops" => pops))
    # the older image read a pop since removed; the newer one did not — the record still holds it
    older = run("a", "2026-11-19T12:00:00", imgs[1].uid, ["Tcells/slow", "Tcells/gone"])
    newer = run("b", "2026-11-20T12:00:00", imgs[2].uid, ["Tcells/slow"])
    checks = String[]
    Cecelia._mr_step_sentence(row, Any[older, newer], 2, String[], Set(["Tcells/slow"]), checks)
    @test only(checks) == "*Cluster regions* (2/2) read population no longer defined on these images — " *
                          "gone: renamed or removed since, so it cannot be rerun as recorded."
    rm(proj.root; recursive = true)
end

@testset "Methods report — a run logged before a param existed reads its absentDefault, not the default" begin
    # `cellRegion` (Cluster regions) came later, defaulting to "blended"; a window-graph run logged
    # before it ran the per-tile assignment, which is the "nearest" option (cluster.json absentDefault)
    run(params) = merge(_mr_run("clustRegions.cluster", params; without = haskey(params, "cellRegion") ? [] : ["cellRegion"]),
                        Dict{String,Any}("at" => "2026-11-19T12:00:00"))
    base = Dict{String,Any}("basisPops" => ["Tcells/slow", "Tcells/fast"], "pooling" => "frame")
    old = run(base)
    @test Cecelia.run_params_as_ran("clustRegions.cluster", base)["cellRegion"] == "nearest"
    txt = Cecelia._mr_methods_text("clustRegions.cluster", Any[old])
    @test occursin("Each cell took the region of its nearest window", txt)
    @test !occursin("interpolated", txt)
    # a run that logged the key keeps what it logged
    newp = merge(base, Dict{String,Any}("cellRegion" => "blended"))
    @test Cecelia.run_params_as_ran("clustRegions.cluster", newp)["cellRegion"] == "blended"
    @test occursin("its region voted from the 15 windows most like it", Cecelia._mr_methods_text("clustRegions.cluster", Any[run(newp)]))
    # a run logged with no params at all stays unknown: nothing is filled
    @test isempty(Cecelia.run_params_as_ran("clustRegions.cluster", Dict{String,Any}()))
    @test Cecelia._absent_param_defaults("clustRegions.cluster") == Dict{String,Any}("cellRegion" => "nearest", "pooling" => "frame")
    # the parameter table (and chain-from-history, the same rows) reads the old run as Nearest window:
    # changed from today's default
    proj = create_project!(name = "methods-$(rand(1000:9999))")
    st = add_set!(proj; name = "s")
    img = add_image!(st; name = "img1")
    write(Cecelia.run_log_path(img._dir), JSON3.write([old]))
    rows = [r for r in history_params_table(proj, [img.uid]) if r["task"] == "clustRegions.cluster"]
    @test occursin("cellRegion=nearest", only(rows)["changedFromDefault"])
    # the form's restore by output name ("pick a name, get its settings back") restores Nearest window,
    # so a re-run reproduces the old output (valueNameSuffix default → regions.default)
    @test run_log_params_for_output(img._dir, "clustRegions.cluster", "default")["cellRegion"] == "nearest"
    # ... and so does a name the module page banked (`funParamsByName`, every module-page run, set dir
    # included) before the param existed: that blob answers before the run log does
    for d in (img._dir, st._dir)
        write_module_fun_params!(d, "clustRegions.cluster", base; value_name = "old")
        @test read_module_fun_params_by_name(d, "clustRegions.cluster", "old")["cellRegion"] == "nearest"
        @test read_module_fun_params(d, "clustRegions.cluster"; value_name = "old")["cellRegion"] == "nearest"
        # a blob banked with the key keeps it
        write_module_fun_params!(d, "clustRegions.cluster", newp; value_name = "new")
        @test read_module_fun_params_by_name(d, "clustRegions.cluster", "new")["cellRegion"] == "blended"
    end
    # a caller that sends only some params (an agent's task:run) banks the default its run got ...
    @test Cecelia.fun_params_to_bank("clustRegions.cluster", base)["cellRegion"] == "blended"
    @test Cecelia.fun_params_to_bank("clustRegions.cluster", merge(base, Dict{String,Any}("cellRegion" => "nearest")))["cellRegion"] == "nearest"
    # on a composite the banked default is the one the run takes — the first step's (`with_step_defaults`),
    # not the `default` beside a later step's `absentDefault`; nor is it lost when that step has none
    sel(k; kw...) = Dict{String,Any}("key" => k, "type" => "select", (String(a) => b for (a, b) in kw)...)
    steps = Any[Dict{String,Any}("params" => Any[sel("m"; default = "A"), sel("n"; default = "A")]),
                Dict{String,Any}("params" => Any[sel("m"; default = "B", absentDefault = "old"),
                                                 sel("n"; absentDefault = "old")]),
                Dict{String,Any}("params" => Any[])]
    banked = Cecelia._params_to_bank(steps, Dict{String,Any}())
    @test banked["m"] == "A" && banked["n"] == "A"
    @test Cecelia._spec_field_by_key(steps, "absentDefault") == Dict{String,Any}("m" => "old", "n" => "old")
    # ... and a partial record banked before that reads what the name's finished run logged (blended),
    # not the absentDefault — on the set dir too, which keeps no log and asks its images' logs (`old` above,
    # logged on no image, stays the absentDefault there)
    agent = merge(base, Dict{String,Any}("valueNameSuffix" => "agent"))
    write(Cecelia.run_log_path(img._dir),
          JSON3.write([old, run(merge(agent, Dict{String,Any}("cellRegion" => "blended")))]))
    for d in (img._dir, st._dir)
        write_module_fun_params!(d, "clustRegions.cluster", agent; value_name = "agent")
    end
    @test read_module_fun_params_by_name(img._dir, "clustRegions.cluster", "agent")["cellRegion"] == "blended"
    @test read_module_fun_params_by_name(st._dir, "clustRegions.cluster", "agent")["cellRegion"] == "blended"
    # the set's record asks the NEWEST run among its images, not the first image listed: `R` was made on
    # img (listed first) before the param, then re-run on img2 by a partial caller that ran "blended"
    img2 = add_image!(st; name = "img2")
    rr = merge(base, Dict{String,Any}("valueNameSuffix" => "R"))
    write(Cecelia.run_log_path(img._dir), JSON3.write([old, run(rr)]))   # 2026-11-19, no cellRegion
    newer = run(merge(rr, Dict{String,Any}("cellRegion" => "blended")))
    newer["at"] = "2026-12-10T12:00:00"
    write(Cecelia.run_log_path(img2._dir), JSON3.write([newer]))
    write_module_fun_params!(st._dir, "clustRegions.cluster", rr; value_name = "R")
    @test Cecelia.set_member_meta_dirs(st._dir) == [img._dir, img2._dir]
    @test isempty(Cecelia.set_member_meta_dirs(img._dir))
    @test read_module_fun_params_by_name(st._dir, "clustRegions.cluster", "R")["cellRegion"] == "blended"
    rm(proj.root; recursive = true)
    # a chain run's `node_params` recorded before the param: the node table (and RO-Crate, which reads it)
    np(p) = Cecelia._mr_node_params((; node_params = Dict("n" => p)), (; id = "n", fn = "clustRegions.cluster"))
    @test occursin("cellRegion=nearest", np(base))
    @test !occursin("cellRegion", np(merge(base, Dict{String,Any}("cellRegion" => "blended"))))
    # a "Queue after" node recorded its unstamped template params: nothing is filled
    wait = Cecelia._mr_node_params((; node_params = Dict("w" => Dict{String,Any}("waitFor" => "x"))),
                                   (; id = "w", fn = "clustRegions.cluster", after_live = true))
    @test !occursin("cellRegion", wait)
end

@testset "Methods report — a combination of two same-named pops names them apart" begin
    pop(path) = (; value_name = "Tcells", path)
    names = Cecelia._mr_pop_names([(nothing, Any[pop("/qc"), pop("/qc/OTI"), pop("/other"), pop("/other/OTI")])])
    @test names["Tcells"]["/qc/OTI"] == "qc/OTI" && names["Tcells"]["/other/OTI"] == "other/OTI"
    p = (; gate = nothing, pop_type = "flow", parent = "root", boolean_op = "and",
           boolean_pops = ["/qc/OTI"], boolean_not = ["/other/OTI"])
    @test Cecelia._mr_pop_detail(p, String[], names["Tcells"]) == (:boolean, "qc/OTI without other/OTI")
    # a "mostly <child>" pop says which sub-population its tracks are mostly in
    mp = (; gate = nothing, pop_type = "flow", parent = "/qc", boolean_op = nothing, track_class_of = "/qc/OTI")
    @test Cecelia._mr_pop_detail(mp, String[], names["Tcells"])[1] == :trackclass
    @test endswith(Cecelia._mr_pop_detail(mp, String[], names["Tcells"])[2], "mostly in qc/OTI")
    # …and what share of its cells that takes, and how far down it chose, when those were changed on the parent
    m = PopulationTree(pop_type = "flow", value_name = "Tcells")
    add_pop!(m, "qc"); add_pop!(m, "OTI"; parent = "/qc"); add_pop!(m, "deep"; parent = "/qc/OTI")
    add_pop!(m, "mostly OTI"; parent = "/qc", track_class_of = "/qc/OTI")
    add_pop!(m, "mostly deep"; parent = "/qc", track_class_of = "/qc/OTI/deep")
    said(n) = Cecelia._mr_pop_detail(m.pops["/qc/mostly $n"], String[], names["Tcells"]; m)[2]
    @test said("OTI") == "the cells of tracks mostly in qc/OTI"
    @test occursin("2 levels down", said("deep"))
    m.pops["/qc"].track_class = Dict{String,Any}("threshold" => 0.8)
    @test occursin("more than 80% of their cells in qc/OTI", said("OTI"))
end

@testset "Methods report — a compound filter is every condition, on a cluster map too" begin
    m = PopulationTree(pop_type = "trackclust", value_name = "Tcells")
    add_pop!(m, "Directed"; filter_measure = "clusters.movement", filter_fun = "in", filter_values = [3])
    add_pop!(m, "FastScan"; filter_conditions = [
        Dict("measure" => "live.track.speed", "fun" => "gt", "values" => 2),
        Dict("measure" => "clusters.movement", "fun" => "in", "values" => [0])])
    names = Dict{String,String}()
    # one condition on the run's column: the run's cluster
    @test Cecelia._mr_pop_detail(m.pops["/Directed"], String[], names) == (:cluster, "movement|cluster 3")
    # the speed threshold is not a run, and the run is not left out
    kind, d = Cecelia._mr_pop_detail(m.pops["/FastScan"], String[], names)
    @test kind == :filter
    @test startswith(d, "speed gt 2 and ") && occursin("movement", d) && occursin(" in 0", d)
end

@testset "Methods report — a filter names its channel, through each image's own channels" begin
    # `clipped_voxels_1` counts CD8's voxels on image a and CD4's on image b
    a, b = ["CD4", "CD8"], ["CD8", "CD4"]
    function said(chans, cols...; pop_type = "flow")
        m = PopulationTree(; pop_type, value_name = "Tcells")
        add_pop!(m, "f"; filter_conditions = [Dict("measure" => c, "fun" => "lt", "values" => 1) for c in cols])
        Cecelia._mr_pop_detail(m.pops["/f"], chans, Dict{String,String}())
    end
    @test said(a, "clipped_voxels_1") == (:filter, "CD8 clipped voxels lt 1")
    @test said(b, "clipped_voxels_1") == (:filter, "CD4 clipped voxels lt 1")      # one index, two channels
    @test said(a, "clipped_voxels_1") == said(b, "clipped_voxels_0")               # one channel, two indices
    @test said(a, "clipped_voxels_0", "mean_intensity_1")[2] == "CD4 clipped voxels lt 1 and CD8 intensity lt 1"
    @test said(b, "nuc_median_intensity_1")[2] == "nuc_CD4 intensity lt 1"
    @test said(a, "clipped_voxels_1.mean")[2] == "CD8 clipped voxels.mean lt 1"
    # on a cluster map it is a filter too, not clusters of a run called `clipped_voxels_1`
    @test said(a, "clipped_voxels_1"; pop_type = "clust") == (:filter, "CD8 clipped voxels lt 1")
    # nothing to name it by: no channel names, or one name on two channels
    @test said(String[], "clipped_voxels_1")[2] == "clipped voxels 1 lt 1"
    @test said(["CD4", "CD4"], "clipped_voxels_1")[2] == "clipped voxels 1 lt 1"
    @test said(a, "live.cell.speed", "area")[2] == "speed lt 1 and area lt 1"
    # a gate axis on the count
    @test Cecelia._mr_axis("clipped_voxels_1", a) == "CD8 clipped voxels"
end

@testset "Methods report — a channel picked as a measure keeps its own name" begin
    for c in ["CD4", "nuc_CD4", "gBT-uGFP", "CD4.mean", "mem_tom", "af_CD169-Kat", "CD45.2"]
        @test methods_measure_phrase(c) == c
    end
    # a measure's column still reads in words
    for (col, words) in ["area" => "area", "major_axis_length" => "major axis length",
                         "euler_number_mesh" => "euler number mesh", "track_generation" => "track generation",
                         "mean_intensity_1" => "mean intensity 1", "clipped_voxels_1" => "clipped voxels 1",
                         "displacementRatio" => "displacement ratio", "live.track.trackLength" => "track length",
                         "inertia_tensor-0-0" => "inertia tensor-0-0"]
        @test methods_measure_phrase(col) == words
    end
    e = _mr_run("behaviour.hmm_states", Dict{String,Any}("modelMeasurements" => ["CD4", "nuc_gBT-uGFP", "live.cell.speed"],
                                                         "pops" => ["Tcells/_tracked"]))
    @test occursin("hidden Markov model on CD4, nuc_gBT-uGFP and speed of all",
                   Cecelia._mr_methods_text("behaviour.hmm_states", [e]))
end

@testset "Methods report — what a population is, and what Claude did to make it" begin
    mk(kind, pt, detail) = Cecelia._MrPop(pt, "Tcells", "/x", "x", "root", kind, Dict(detail => 1), 1,
                                          Any[Dict("via" => "claude", "model" => "m")], false, 0)
    _, ai = Cecelia._mr_populations([mk(:gate, "flow", "volume vs surface-to-volume ratio"),
                                     mk(:cluster, "trackclust", "movement|clusters 4, 5")], 1)
    @test "- *x* — cell gate (volume vs surface-to-volume ratio): gate drawn by Claude (m)." in ai
    @test "- *x* — track-cluster population (clusters 4, 5 of run movement): clusters assigned by Claude (m)." in ai
    @test !any(l -> occursin("drawn", l) && occursin("cluster", l), ai)
end

# Cluster ids are only meaningful within the run they were picked on: after a re-run under the same name
# the ids may be other groups, so the text must not state them as the assignment without saying so.
@testset "Methods report — cluster ids picked before a re-run are flagged (cluster_pop_stale_in)" begin
    proj, s, imgs = _mr_project("RFtn9f_TKufLV", 2)
    old, new = "2026-11-16T10:00:00.000", "2026-11-17T09:30:00.000"
    ran(img, at) = Cecelia._write_clust_features!(img_label_props_path(img, "Tcells"), "immune", ["area"], [img.uid]; at)
    for img in imgs
        img.label_props = Dict{String,Any}("Tcells" => "Tcells.h5ad", "_active" => "Tcells"); save!(img)
        mkpath(dirname(img_label_props_path(img, "Tcells")))
        ran(img, old)
        m = PopulationTree(pop_type = "clust", value_name = "Tcells")
        pick(name, ids) = add_pop!(m, name; filter_measure = "clusters.immune", filter_fun = "in", filter_values = ids)
        pick("OTI", [1, 2]); pick("Bcell", [3]); pick("legacy", [4])
        add_pop!(m, "rest"; boolean_op = "not", boolean_pops = ["/OTI"])
        add_pop!(m, "other"; boolean_op = "not", boolean_pops = ["/Bcell"])
        m.pops["/OTI"].run_at = old; m.pops["/Bcell"].run_at = old
        m.pops["/OTI"].created_by = Dict{String,Any}("via" => "claude", "model" => "m")
        save_pop_tree!(m, img)
    end
    uids = [i.uid for i in imgs]
    text() = join.(Cecelia._mr_populations(Cecelia._mr_population_index(proj, uids), 2), "\n")
    note = "clusters picked before their run was re-run"

    txt, ai = text()                                   # picked on the run as it is
    @test occursin("OTI (clusters 1, 2)", txt) && !occursin("re-run", txt) && !occursin("re-run", ai)

    # re-run on the first image only; Bcell is re-picked there, OTI is not
    ran(imgs[1], new)
    m = load_pop_tree(imgs[1]; value_name = "Tcells", pop_type = "clust")
    m.pops["/Bcell"].run_at = new; save_pop_tree!(m, imgs[1])
    txt, ai = text()
    tail = "$note in 1 of 2 images; the ids may now be other groups"
    @test occursin("OTI (clusters 1, 2; $tail)", txt)
    @test occursin("Bcell (cluster 3)", txt) && occursin("legacy (cluster 4)", txt)   # current / no stamp
    @test occursin(Regex("rest = [^;(]*OTI \\($tail\\)"), txt)                      # built on the stale one
    @test occursin(r"other = [^;(]*Bcell[;.]", txt)
    @test occursin("clusters assigned by Claude (m) ($tail).", ai)

    # re-run on both: no count to state; the whole report carries it
    ran(imgs[2], new)
    @test occursin("OTI (clusters 1, 2; $note; the ids may now be other groups)",
                   methods_report(proj; set_uid = s.uid)["markdown"])
    rm(proj.root; recursive = true)
end

@testset "Methods report — values read as a reader says them" begin
    @test methods_measure_phrase("live.track.meanTurningAngle") == "mean turning angle"
    @test methods_measure_phrase("live.track.speed") == "speed"
    @test methods_measure_phrase("live.cell.hmm.state.movement_3") == "HMM states (movement_3)"
    @test methods_measure_phrase("surface_to_volume") == "surface-to-volume ratio"
    # the words come from the file the frontend reads, not a copy
    @test basename(Cecelia.CELL_MEASURE_RULES_FILE) == "cellMeasureRules.json" && isfile(Cecelia.CELL_MEASURE_RULES_FILE)
    # the shared case table — the frontend's `cellMeasureLabel` / `measureWords` assert the same rows
    cases = JSON3.read(read(joinpath(@__DIR__, "..", "..", "..", "frontend", "src", "lib",
                                     "cellMeasureRules.cases.json"), String)).cases
    for c in cases
        @test Cecelia.cell_measure_label(c.col) == c.label
        c.phrase === nothing || @test methods_measure_phrase(c.col) == c.phrase
    end
    @test methods_pop_phrase("Tcells/qc/non-OTI/gBT/_tracked") == "gBT"
    @test methods_pop_phrase("Tcells/") == "all"
    @test methods_pop_phrase("/qc/OTI") == "OTI" && methods_pop_phrase("Tcells/_tracked") == "all"
    # two pops of one name under different parents stay two names
    @test Cecelia.methods_pop_phrases(["T/qc/OTI/_tracked", "T/other/OTI/_tracked"]) == ["qc/OTI", "other/OTI"]
    # the unit comes from the label; a bracket that is not a unit is not one
    @test Cecelia._mr_value_text(10, Dict("type" => "int", "label" => "Max search radius (µm)")) == "10 µm"
    @test Cecelia._mr_value_text(3, Dict("type" => "int", "label" => "Number of regions (k-means)")) == "3"
    @test Cecelia._mr_value_text(-2.0, Dict("type" => "float", "label" => "Cell probability threshold")) == "−2"
    @test Cecelia._mr_value_text(5.0, Dict("type" => "float", "label" => "Max rotation from first frame (°)")) == "5°"
    sel = Dict("type" => "select", "options" => [Dict("value" => "movie", "label" => "Whole movie (window graphs)")])
    @test Cecelia._mr_value_text("movie", sel) == "whole movie"
    @test Cecelia._mr_value_text("default", Dict("type" => "valueNameSelection")) == "raw"
    @test Cecelia._mr_value_text(["a/qc/OTI/_tracked", "a/qc/P14/_tracked"], Dict("type" => "popSelection")) == "OTI and P14"
    # images that disagree: every value with its count, or the table when the values are lists
    @test Cecelia._mr_spread_text([("gBT-uGFP", 9), ("OTI-uGFP", 7)], Dict("type" => "channelSelection")) ==
          "gBT-uGFP (9 images) or OTI-uGFP (7 images)"
    @test Cecelia._mr_spread_text([(["a", "b"], 9), (["c", "d"], 7)], Dict("type" => "channelSelection")) ==
          "set per image, see the table"
    # a gate axis is named through THIS image's channels: one raw column, two channel orders
    @test Cecelia._mr_axis("mean_intensity_1", ["SHG", "gBT-uGFP", "OTI-CTV"]) == "gBT-uGFP intensity"
    @test Cecelia._mr_axis("mean_intensity_1", ["SHG", "OTI-uGFP", "gBT-CTV"]) == "OTI-uGFP intensity"
    @test Cecelia._mr_axes("A intensity", "B intensity") == "A vs B intensity"
    @test Cecelia._mr_capitalise("gBT cells were tracked") == "gBT cells were tracked"
    @test Cecelia._mr_capitalise("cells were tracked") == "Cells were tracked"
    @test replace("gaps of up to 1 frames, 11 frames", Cecelia._MR_ONE_PLURAL => s"1 \1") == "gaps of up to 1 frame, 11 frames"
end

@testset "Methods report — every built-in methodsText names real params, every cited DOI has a reference" begin
    root = joinpath(pkgdir(Cecelia), "src", "tasks")
    specs = [JSON3.read(read(joinpath(d, f), String)) for (d, _, fs) in walkdir(root) for f in fs if endswith(f, ".json")]
    specs = [JSON3.read(JSON3.write(s), Dict{String,Any}) for s in specs if s isa AbstractDict]
    specs = [s for s in specs if s isa AbstractDict && haskey(s, "fun_name")]
    with_text = [s for s in specs if haskey(s, "methodsText")]
    @test length(with_text) >= 15
    for s in with_text
        fn = s["fun_name"]
        idx = Cecelia._mr_param_index(fn)
        parts = Cecelia._mr_template(s)
        @test parts !== nothing
        froms = [string(p[k]) for p in parts if p isa AbstractDict for k in ("from", "until") if haskey(p, k)]
        haskey(s, "methodsTextFrom") && push!(froms, string(s["methodsTextFrom"]))
        @test (fn, all(v -> tryparse(VersionNumber, v) !== nothing, froms)) == (fn, true)
        for part in parts
            text = part isa AbstractString ? part : string(get(part, "text", ""))
            for m in eachmatch(r"\{([A-Za-z0-9_]+)\}", text)
                @test (fn, m.captures[1], haskey(idx, m.captures[1])) == (fn, m.captures[1], true)
            end
            part isa AbstractDict && for k in keys(get(part, "showIf", Dict()))
                @test (fn, string(k), haskey(idx, string(k))) == (fn, string(k), true)
            end
        end
    end
    # Every built-in task says what it cites, `[]` when it runs no published method (or, as a
    # composite, cites through its steps), so a new task can't ship without the question being asked.
    for s in specs
        startswith(s["fun_name"], "testTasks.") && continue
        @test (s["fun_name"], get(s, "citations", nothing) isa AbstractVector) == (s["fun_name"], true)
    end
    refs = Cecelia.methods_references()
    for s in specs, c in something(get(s, "citations", nothing), [])
        d = c isa AbstractDict ? string(get(c, "doi", "")) : string(c)
        @test (s["fun_name"], d, haskey(refs, d)) == (s["fun_name"], d, true)
    end
    @test Cecelia.methods_reference_line("10.0000/unknown") == "doi:10.0000/unknown"
end

@testset "Methods report — AF correction states its method, and no group entry it does not read" begin
    # docs/validation/runs/2026-12-21-methods-audit-af-correct.md: the text was written from the code
    run(params) = _mr_run("cleanupImages.afCorrect", params)
    combos = Dict{String,Any}(
        "0" => Dict{String,Any}("targetChannel" => ["GFP"], "channelRoles" => Dict("TOM" => "competing", "AF" => "af")),
        "1" => Dict{String,Any}("targetChannel" => ["TOM"], "channelRoles" => Dict("GFP" => "competing")))
    txt(bm, c) = Cecelia._mr_methods_text("cleanupImages.afCorrect",
        Any[run(Dict{String,Any}("afCombinations" => c, "backgroundMethod" => bm))])
    tri, ots = txt("triangle", combos), txt("otsu", combos)
    @test tri !== nothing && ots !== nothing
    @test occursin("by the triangle method", tri) && !occursin("Otsu", tri)
    @test occursin("by Otsu's method", ots) && !occursin("triangle", ots)
    # the behaviour a reader needs to interpret the numbers (Decision 7 of METHODS_CODE_AUDIT_PLAN)
    @test occursin("voxels below it set to zero", tri) && occursin("relative detector gain", tri)
    # the template names no param of "Channels to correct", so it states no entry of it: two entries
    # must not add "the first is stated"
    @test !occursin("the first is stated", tri)
    @test txt("triangle", Dict{String,Any}("0" => combos["0"])) == tri
end

@testset "Methods report — a run that predates a setting the text reads gets the plain sentence" begin
    fn = "cleanupImages.afCorrect"
    text(e) = Cecelia._mr_methods_text(fn, Any[e])
    @test occursin("by the triangle method", text(_mr_run(fn)))
    # the ratio algorithm: its own params, no `backgroundMethod`. Today's default is not what it ran
    old = _mr_run(fn, Dict{String,Any}("channelPercentile" => 98, "correctionPercentile" => 2);
                  without = ["backgroundMethod"], version = "")
    @test text(old) === nothing
    @test text(merge(old, Dict{String,Any}("ceceliaVersion" => "0.2.16"))) === nothing    # the param alone says so
    # nor does the step cite the background paper of a method it did not run
    @test Cecelia._hp_cite(fn, [old["params"]]) == ""
    @test Cecelia._hp_cite(fn, [_mr_run(fn)["params"]]) == "10.1177/25.7.70454"
    # one image that predates it is enough: the sentence speaks for all of them
    @test Cecelia._mr_methods_text(fn, Any[_mr_run(fn), old]) === nothing
    # a slot, not only a `showIf`
    @test Cecelia._mr_methods_text("spatialAnalysis.cellContacts", Any[_mr_run("spatialAnalysis.cellContacts",
        Dict{String,Any}("popsA" => ["B/a"], "popsB" => ["B/b"]); without = ["maxContactDist"])]) === nothing
    # a missing setting that this run's other settings keep out of the text does not matter
    nb = _mr_run("spatialAnalysis.cellNeighbours", Dict{String,Any}("pops" => ["B/a"]); without = ["windowSize"])
    @test occursin("Delaunay", Cecelia._mr_methods_text("spatialAnalysis.cellNeighbours", Any[nb]))
    # … nor one whose spec says what such a run did
    cp = _mr_run("clustPops.cluster", Dict{String,Any}("popsToCluster" => ["B/a"], "clusterMeasures" => ["area"],
                 "transformation" => "log"); without = ["transformMeasures"])
    @test occursin("applied to every measure.", Cecelia._mr_methods_text("clustPops.cluster", Any[cp]))
    # in a repeatable group's entry too: Cellpose ran its own default, 0, before the setting existed
    m = Dict{String,Any}("model" => "cyto2", "cellChannels" => ["A"], "cellDiameter" => 10)
    seg = _mr_run("segment.cellpose", Dict{String,Any}("models" => Dict{String,Any}("0" => m)))
    @test occursin("cell probability threshold 0)", Cecelia._mr_methods_text("segment.cellpose", Any[seg]))
    # … also where only some images' runs predate it: they ran at the same value, with the same entries
    proj = create_project!(name = "methods-mixed-$(rand(1000:9999))")
    s = add_set!(proj; name = "s")
    pass(ps...) = merge(m, Dict{String,Any}(ps...))
    for (i, th) in enumerate((Dict{String,Any}(), Dict{String,Any}("cellprobThreshold" => 0.0)))
        img = add_image!(s; name = "seg$i")
        write(Cecelia.run_log_path(img._dir), JSON3.write([merge(_mr_run("segment.cellpose", Dict{String,Any}(
            "models" => Dict{String,Any}("0" => pass(th...), "1" => pass(th...)))), Dict{String,Any}("taskId" => "seg$i"))]))
    end
    mixed = methods_report(proj; set_uid = s.uid)["markdown"]
    @test occursin("cell probability threshold 0)", mixed) && !occursin("differ in their entries", mixed)
    rm(proj.root; recursive = true)
    # a composite logged no step defaults before 0.2.15: a setting such a run left out ran at its default
    both = "tracking.bayesian_track_measures"
    tr(v) = Cecelia._mr_methods_text(both, Any[_mr_run(both, Dict{String,Any}("popsToTrack" => ["B/a"]); without = ["distThresh"], version = v)])
    @test occursin("joined if within 10 µm", tr("0.2.14")) && tr("0.2.15") === nothing
    # the whole report: the plain sentence, and nothing of today's method
    proj, s, imgs = _mr_project("RFtn9f_TKufLV")
    imported = filter(e -> e["fun"] == "importImages.omezarr", read_run_log(only(imgs)))
    write(Cecelia.run_log_path(only(imgs)._dir), JSON3.write([imported; old]))
    md = methods_report(proj; set_uid = s.uid)["markdown"]
    @test occursin("AF correction was run (", md) && !occursin("triangle", md) && !occursin("10.1177/25.7.70454", md)
    rm(proj.root; recursive = true)
end

@testset "Methods report — a run from before the method changed is not described with today's (methodsTextFrom, from)" begin
    # same settings, other smoother: Savitzky–Golay came with 0.2.13, a gaussian before it
    fn = "cleanupImages.driftCorrect"
    text(v) = Cecelia._mr_methods_text(fn, Any[_mr_run(fn, Dict{String,Any}("driftChannel" => ["SHG"]); version = v)])
    @test all(v -> occursin("Savitzky", text(v)), ("0.2.13", "0.2.15", "0.3.0", "0.10.0"))
    # the settings an older run logged are stated, the smoother that came later isn't
    @test all(v -> !occursin("Savitzky", text(v)) && !occursin("sudden jumps", text(v)) && !occursin("window", text(v)) &&
                   occursin("smoothed over time (σ = 6 frames). Shifts were applied", text(v)), ("0.2.12", "0.2.9", ""))
    # a fragment's `from` leaves out that claim and keeps the rest
    cl(v) = Cecelia._mr_methods_text("clustPops.cluster", Any[_mr_run("clustPops.cluster",
        Dict{String,Any}("popsToCluster" => ["B/a"], "clusterMeasures" => ["area"]); version = v)])
    @test occursin("Leiden", cl("0.2.14")) && !occursin("were left out", cl("0.2.14")) && !occursin("identical values", cl("0.2.14"))
    @test occursin("were left out", cl("0.2.15")) && !occursin("identical values", cl("0.2.15"))
    @test occursin("were left out", cl("0.2.16")) && occursin("identical values", cl("0.2.16"))
    rg(v) = Cecelia._mr_methods_text("clustRegions.cluster", Any[_mr_run("clustRegions.cluster",
        Dict{String,Any}("basisPops" => ["B/a"]); version = v)])
    @test occursin(" The neighbourhoods were clustered by the Leiden", rg("0.2.13"))
    @test occursin(" The distinct neighbourhoods, each entered once however often it occurred, were clustered", rg("0.2.14"))
    tm(v) = Cecelia._mr_methods_text("tracking.track_measures", Any[_mr_run("tracking.track_measures"; version = v)])
    @test startswith(tm("0.2.13"), "Motility measures were computed for each track, among them") &&
          occursin("between consecutive steps and asphericity", tm("0.2.13"))
    @test occursin("in the XY plane for images", tm("0.2.14")) && occursin("(leaving out steps across", tm("0.2.15"))
    re(v) = Cecelia._mr_methods_text("spatialAnalysis.regionEdge", Any[_mr_run("spatialAnalysis.regionEdge",
        Dict{String,Any}("regionPops" => ["B/a"]); version = v)])
    @test endswith(re("0.2.14"), "closed on every side.") && endswith(re("0.2.15"), "has an edge there.")
    # what 0.2.16 changed: an older run still says what it did
    @test occursin("only if closed on every side. The image border was not", re("0.2.15")) && occursin("sparse or drift correction had", re("0.2.15"))
    @test occursin("plane by plane", re("0.2.16")) && !occursin("closed on every side", re("0.2.16")) && !occursin("had padded", re("0.2.16"))
    @test occursin("entered with every share at 0", rg("0.2.15")) && !occursin("got no region", rg("0.2.15")) &&
          !occursin("every share at 0", rg("0.2.16"))
    old_new(fn, ps, old, new) = for (v, said, not) in (("0.2.15", old, new), ("0.2.16", new, old))
        t = Cecelia._mr_methods_text(fn, Any[_mr_run(fn, Dict{String,Any}(ps...); version = v)])
        @test occursin(said, t) && !occursin(not, t)
    end
    ct = ["popsA" => ["B/a"], "popsB" => ["B/b"]]
    old_new("spatialAnalysis.cellContacts", ct, "matched to itself, at distance 0", "matched to its nearest other cell")
    px = ["pops" => ["B/a"], "distanceSource" => "regionEdge", "edgeName" => "e"]
    old_new("spatialAnalysis.proximityProfile", px, "0.5 added to every count. A population rare", "observed to the expected number of its cells, with 0.5 added to both. Shares")
    old_new("spatialAnalysis.proximityProfile", px, "that hold counted cells", "of these populations. Peak")
    old_new("spatialAnalysis.proximityProfile", px, "drift correction included", "drift correction outside the smallest box around each frame left out")
    hm(v) = Cecelia._mr_methods_text("behaviour.hmm_states", Any[_mr_run("behaviour.hmm_states",
        Dict{String,Any}("pops" => ["B/a"]); version = v)])
    @test occursin("at the start of a track); the cells", hm("0.2.14")) && occursin("after a missing frame and", hm("0.2.15"))
end

@testset "Methods report — denoising names the model and what a reader must know of the intensities" begin
    # docs/validation/runs/2026-12-22-methods-audit-denoise.md
    d = Cecelia._mr_methods_text("cleanupImages.denoise",
        Any[_mr_run("cleanupImages.denoise", Dict{String,Any}("model" => "supp.T", "channels" => ["GFP", "TOM"]))])
    @test occursin("(model supp.T; selected channels GFP and TOM)", d)
    @test occursin("not calibrated and are not comparable between images or between Z-planes", d)
    # the slot is the pick, not what ran: the sentence says a flagged one was left out
    @test occursin("A selected channel that import had flagged as heavily clipped was not denoised", d)
    # before 0.2.15 a trace of clipping was enough, so today's rule is not stated for those runs
    old = Cecelia._mr_methods_text("cleanupImages.denoise", Any[_mr_run("cleanupImages.denoise",
        Dict{String,Any}("model" => "supp.T", "channels" => ["GFP", "TOM"]); version = "0.2.14")])
    @test !occursin("clipped", old) && occursin("frames complete the time window. Channels not denoised were copied unchanged.", old)
    # the sentence and the flag the measure form reads say the same thing
    @test Cecelia._task_spec(Cecelia.Denoise())["intensityCalibrated"] === false
end

@testset "Methods report — drift correction states what each setting ran" begin
    # docs/validation/runs/2026-12-22-methods-audit-drift-correct.md
    txt(ps...) = Cecelia._mr_methods_text("cleanupImages.driftCorrect",
        Any[_mr_run("cleanupImages.driftCorrect", Dict{String,Any}("driftChannel" => ["SHG"], ps...))])
    d = txt()
    # the default runs skimage with normalization=None: cross-correlation, not phase correlation
    @test occursin("on SHG by cross-correlation between frames up to 3 frames apart, combined by robust least squares", d)
    @test occursin("window 4σ + 1 and at least 5 frames, σ = 6 frames", d) && occursin("in whole pixels, on a canvas", d) &&
          occursin("back-and-forth motion much faster than the window stays in the movie", d)
    @test !occursin("Z-plane", d) && !occursin("across planes", d) && !occursin("SimpleITK", d)
    @test occursin("by phase correlation between consecutive frames;",
                   txt("driftEstimator" => "chain", "driftNormalisation" => "phase"))
    # σ = 0 is off, whichever way the run recorded the zero
    @test all(z -> !occursin("smoothed", txt("driftSmoothSigma" => z)), (0, 0.0, "0"))
    pp = txt("driftPerPlane" => true, "driftZSmoothness" => 1.0)
    @test occursin("for each Z-plane separately and in X and Y only", pp)
    @test occursin("across planes (Gaussian, σ = 1 plane; stacks of 3 or more)", pp)
    @test !occursin("across planes", txt("driftPerPlane" => true))
    # rigid ignores the per-plane settings a form may still hold
    r = txt("driftEstimator" => "sitkRigid", "driftPerPlane" => true, "driftZSmoothness" => 1.0)
    @test occursin("rotated more than 5° from the first", r) && occursin("linear interpolation", r)
    @test !occursin("correlation", r) && !occursin("plane separately", r) && !occursin("whole pixels", r) &&
          !occursin("across planes", r)
end

@testset "Methods report — track measures state what each setting ran" begin
    # docs/validation/runs/2026-12-24-methods-audit-track-measures.md
    txt(fn, ps...) = Cecelia._mr_methods_text(fn,
        Any[_mr_run(fn, Dict{String,Any}(ps...))])
    tm, both = "tracking.track_measures", "tracking.bayesian_track_measures"
    pops = "popsToTrack" => ["/qc/OTI"]
    d = txt(tm)
    @test startswith(d, "Motility measures were computed for each track in 3D, or in the XY plane for images") &&
          occursin("localisation jitter (at least half of the variance of its steps; decided per image; unclear images stay in 3D), among them speed (path length over duration, µm/min", d)
    # runs from before the check could tell random Z motion from jitter keep the caveat
    old = Cecelia._mr_methods_text(tm, Any[_mr_run(tm; version = "0.2.15")])
    @test occursin("cells that move at random in 3D can be misjudged)", old) && !occursin("at least half", old)
    @test !occursin("ending at each position", d) && endswith(d, "computed for each step.")
    # the form sends "2D"; the task lower-cases it, so a caller may send either
    @test all(v -> occursin("each track in the XY plane, among them", txt(tm, "dims" => v)), ("2D", "2d"))
    @test all(v -> occursin("each track in 3D (in the XY plane for images without Z), among", txt(tm, "dims" => v)), ("3D", "3d"))
    @test occursin("over the 5 min ending at each position (rounded down to whole frames;", txt(tm, "windowMinutes" => 5.0))
    @test all(v -> !occursin("ending at each position", txt(tm, "windowMinutes" => v)), (0, 0.0))
    # the composite states its measures in the same words as the step on its own
    for ps in ((), ("dims" => "2D", "windowMinutes" => 5.0))
        t = txt(both, pops, ps...)
        @test startswith(t, "OTI cells were tracked with btrack") && endswith(t, ". " * txt(tm, ps...))
    end
end

@testset "Methods report — tracking states divisions only when they were on, in both tasks" begin
    # docs/validation/runs/2026-12-25-methods-audit-bayesian-tracking.md
    txt(fn, ps...) = Cecelia._mr_methods_text(fn, Any[_mr_run(fn, Dict{String,Any}("popsToTrack" => ["T/qc"], "maxSpeed" => 80, ps...))])
    one, both = "tracking.bayesian_tracking", "tracking.bayesian_track_measures"
    for on in (false, true)
        t = txt(one, "trackBranching" => on)
        @test occursin("could be recorded as a division", t) == on
        @test occursin("can be lost below the maximum speed.", t)
        # the composite says the same about the linking, then its measures
        @test startswith(txt(both, "trackBranching" => on), t * " ")
    end
    # before 0.2.16 a missed frame ended a moving cell's 2D track while linking
    for (v, said) in ("0.2.15" => true, "0.2.16" => false), fn in (one, both)
        run = _mr_run(fn, Dict{String,Any}("popsToTrack" => ["T/qc"], "maxSpeed" => 80, "trackBranching" => false))
        run["ceceliaVersion"] = v
        @test occursin("speed. In 2D images only joining bridges", Cecelia._mr_methods_text(fn, Any[run])) == said
    end
end

@testset "Methods report — smoothing states what each setting ran" begin
    # docs/validation/runs/2026-12-22-methods-audit-smooth.md
    txt(ps...) = Cecelia._mr_methods_text("cleanupImages.smooth",
        Any[_mr_run("cleanupImages.smooth", Dict{String,Any}(ps...))])
    d = txt("channels" => ["CD4", "CD8"])
    @test startswith(d, "Smoothing was run on CD4 and CD8, each Z-plane separately. A Gaussian (σ = 1 px) was applied in X and Y. " *
                        "Time-lapse images then had a running median over up to 3 frames, which dims")
    @test endswith(d, "by one factor per image to restore the brightness range; intensities measured on them are divided by it.")
    # before 0.2.16 nothing divided it out
    old = Cecelia._mr_methods_text("cleanupImages.smooth", Any[_mr_run("cleanupImages.smooth"; version = "0.2.15")])
    @test endswith(old, "brightness range, so their intensities are not directly comparable between images or with unsmoothed channels.")
    @test !occursin("Anscombe", d) && !occursin("running mean", d) && !occursin("warped", d)
    # an empty picker smooths every channel (smooth_run.py)
    @test startswith(txt("channels" => String[]), "Smoothing was run on all channels,")
    # settings that switch a stage off say nothing about it; a window of 2 runs as 1
    @test !occursin("Gaussian", txt("channels" => ["CD4"], "spatialSigma" => 0.0))
    @test all(n -> !occursin("Time-lapse", txt("channels" => ["CD4"], "temporalFrames" => n)), (1, 2))
    @test !occursin("factor", txt("channels" => ["CD4"], "restoreDynamicRange" => false))
    b = txt("channels" => ["CD4"], "spatialMethod" => "bilateral_vst")
    @test occursin("spatial σ = 3 px", b) && occursin("intensity σ = 10)", b) &&
          occursin("photon counts, followed by a Gaussian (σ = 0.6 px). Time-lapse", b) && !occursin("σ = 1 px", b)
    @test !occursin("followed", txt("channels" => ["CD4"], "spatialMethod" => "bilateral_vst", "bilateralPolish" => 0))
    @test occursin("which smears moving cells", txt("channels" => ["CD4"], "temporalStat" => "mean"))
    @test occursin("local agreement with the current one", txt("channels" => ["CD4"], "temporalStat" => "gated"))
    @test occursin("optical flow, estimated on the summed channels; dim images were scaled up", txt("channels" => ["CD4"], "temporalStat" => "farneback"))
end

@testset "Methods report — HMM states and transitions state what each setting ran" begin
    # docs/validation/runs/2026-12-25-methods-audit-hmm{,-states,-transitions}.md
    txt(fn, ps...) = Cecelia._mr_methods_text(fn,
        Any[_mr_run(fn, Dict{String,Any}("pops" => ["T/qc/_tracked"], ps...))])
    s = txt("behaviour.hmm_states")
    @test startswith(s, "Behaviour states were fitted with a 2-state hidden Markov model on speed and angle of qc cells, ")
    @test occursin("iterations from one start per measure, equal groups of cells ranked by it, keeping the fit with the highest log-likelihood, and the most likely", s) && endswith(s, "do not carry over between runs.")
    old = Cecelia._mr_methods_text("behaviour.hmm_states", Any[_mr_run("behaviour.hmm_states",
        Dict{String,Any}("pops" => ["T/qc/_tracked"]); version = "0.2.15")])
    @test occursin("iterations from a single start, equal groups of cells ranked by the first of these measures, and the most likely", old)
    # filters are off at 0 and at 1
    @test !occursin("window", s) && !occursin("window", txt("behaviour.hmm_states", "noiseFilterMeasurements" => 1, "postFiltering" => 1, "postIterations" => 3))
    @test occursin("a centred window of 5 cells (an even number", txt("behaviour.hmm_states", "noiseFilterMeasurements" => 5))
    # divided only when a measure AND a statistic are picked
    n = "normaliseMeasurements" => ["live.cell.speed"]
    @test occursin("each value of speed was divided by the max over", txt("behaviour.hmm_states", n, "normaliseTo" => "max"))
    @test !occursin("divided", s) && !occursin("divided", txt("behaviour.hmm_states", n)) &&
          !occursin("divided", txt("behaviour.hmm_states", "normaliseTo" => "max"))
    @test occursin("each value of angle was divided by its standard deviation", txt("behaviour.hmm_states", "scaleMeasurements" => ["live.cell.angle"]))
    p = txt("behaviour.hmm_states", "postFiltering" => 3)
    @test occursin("window of 3 cells along the track (an even number counts one more). State numbers", p)
    @test occursin("counts one more), 2 times over. State", txt("behaviour.hmm_states", "postFiltering" => 3, "postIterations" => 2))

    st = "hmmStates" => ["live.cell.hmm.state.movement"]
    t = txt("behaviour.hmm_transitions", st)
    @test startswith(t, "Transitions in HMM states (movement) were recorded from each cell to the next along the tracks of qc cells, including those that kept the state. None")
    @test occursin("(movement) and HMM states (shape), combined into one state per cell, were",
                   txt("behaviour.hmm_transitions", "hmmStates" => ["live.cell.hmm.state.movement", "live.cell.hmm.state.shape"]))
    off = txt("behaviour.hmm_transitions", st, "includeSelfTransitions" => false, "includeStart" => true)
    @test occursin(", only where the state changed. None", off)
    # Include start does nothing without self transitions, so it is not claimed
    @test !occursin("as a start", off) && !occursin("as a start", t)
    @test occursin("recorded as a start.", txt("behaviour.hmm_transitions", st, "includeStart" => true))
    # the composite says what its two steps say
    c = txt("behaviour.hmm", "noiseFilterMeasurements" => 5)
    @test startswith(c, txt("behaviour.hmm_states", "noiseFilterMeasurements" => 5)) && endswith(c, last(split(t, "kept the state")))
end

@testset "Methods report — cell clustering states what each setting ran" begin
    # docs/validation/runs/2026-12-24-methods-audit-clust-pops.md
    txt(ps...) = Cecelia._mr_methods_text("clustPops.cluster",
        Any[_mr_run("clustPops.cluster", Dict{String,Any}("popsToCluster" => ["B/qc"],
                                                          "clusterMeasures" => ["CD4", "area"], ps...))])
    d = txt()
    @test occursin("from the images that had them, without batch correction", d)
    @test occursin("between percentiles 0 and 99.8 of all clustered cells", d)
    @test occursin("(modularity, resolution 1) was run", d) && endswith(d, "computed for display.")
    @test occursin("identical values in 15 or more cells", d)
    # nothing the default run did not do
    @test !any(w -> occursin(w, d), ("(1 + ", "divided", "not rescaled", "PAGA"))
    # the logged measures: named when picked, every one when not
    @test occursin("ln(1 + x) was applied to every measure.", txt("transformation" => "log"))
    r = txt("transformation" => "reversedLog", "logBase" => "10", "transformMeasures" => ["area"])
    @test occursin("−log10(1 + max − x) shifted to start at 0, was applied to area.", r) && !occursin("every measure", r)
    # the median step is stated: it changes the clusters when a median is negative
    med = txt("normaliseToMedian" => true)
    @test occursin("Each measure was divided by its median and rescaled to 0–1", med) && !occursin("median", d)
    # each axis states its own scaling, not the percentiles or fraction the form still holds
    c = txt("normaliseAxis" => "cells", "maxFraction" => 0.3, "normaliseToMedian" => true)
    @test occursin("divided by their sum, which left out any measure above 0.3 of the sum in at least one cell.", c)
    @test !occursin("percentiles", c) && !occursin("median", c)
    @test occursin("divided by their sum. ", txt("normaliseAxis" => "cells"))
    n = txt("normaliseAxis" => "NONE", "maxFraction" => 0.3)
    @test occursin("The measures were not rescaled.", n) && !occursin("0.3", n)
    # PAGA only starts a UMAP: with the UMAP off nothing of it ran
    @test occursin("starting from a PAGA layout of the clusters (edge threshold 0.1).", txt("usePaga" => true))
    @test !occursin("UMAP of", txt("usePaga" => true, "createUmap" => false)) &&
          !occursin("PAGA", txt("usePaga" => true, "createUmap" => false))
end

@testset "Methods report — track clustering states what each setting ran" begin
    # docs/validation/runs/2026-12-25-methods-audit-clust-tracks.md
    txt(ps...) = Cecelia._mr_methods_text("clustTracks.cluster",
        Any[_mr_run("clustTracks.cluster", Dict{String,Any}("popsToCluster" => ["B/qc/_tracked"],
                                                          "clusterMeasures" => ["live.track.speed", "area", "popfrac:/qc/fast_1"], ps...))])
    d = txt()
    @test startswith(d, "Tracks of qc cells with at least 5 timepoints were pooled")
    # a population share reads as its name in the app, not as its stored token
    @test occursin("clustered together on speed, area and fast_1 share.", d)
    @test occursin("rescaled to 0–1 between percentiles 0 and 99.8 of all clustered tracks", d)
    @test occursin("A UMAP of the same graph", d) && endswith(d, "starts at the low end of the first.")
    @test !any(w -> occursin(w, d), ("(1 + ", "divided", "not rescaled", "PAGA"))
    @test endswith(txt("reversePath" => true), "starts at the high end of the first.")
    @test occursin("at least 1 timepoint were", txt("minTracklength" => 1))
    @test occursin("ln(1 + x) was applied to every value.", txt("transformation" => "log"))
    @test occursin("was applied to the values of area.", txt("transformation" => "reversedLog", "transformMeasures" => ["area"]))
    c = txt("normaliseAxis" => "cells", "maxFraction" => 0.3)
    @test occursin("divided by their sum, which left out any value above 0.3 of the sum in at least one track.", c) && !occursin("percentiles 0", c)
    @test occursin("The values were not rescaled.", txt("normaliseAxis" => "NONE"))
    # one share has one name in both slots, so the reader can tell which of two was transformed
    two = txt("clusterMeasures" => ["popfrac:/qc/OTI", "popfrac:/other/OTI"], "transformation" => "log",
              "transformMeasures" => ["popfrac:/qc/OTI"])
    @test occursin("on qc/OTI share and other/OTI share.", two) && occursin("applied to the values of qc/OTI share.", two)
    # the axes are computed with the UMAP off too
    n = txt("createUmap" => false, "usePaga" => true)
    @test !occursin("UMAP of", n) && !occursin("PAGA", n) && occursin("diffusion pseudotime", n)
end

@testset "Methods report — region clustering states what each setting ran" begin
    # docs/validation/runs/2026-12-25-methods-audit-clust-regions.md
    txt(ps...) = Cecelia._mr_methods_text("clustRegions.cluster",
        Any[_mr_run("clustRegions.cluster", Dict{String,Any}("basisPops" => ["B/CD4", "B/CD8"], "cellRegion" => "blended", ps...))])
    d = txt()
    @test startswith(d, "CD4 and CD8 cells were pooled") && occursin(", and of all other cells, among the cells linked", d)
    @test occursin("(modularity, resolution 1)", d) && occursin("A UMAP of the same graph", d) && !occursin("k-means", d)
    @test occursin("On a window graph, the windows of each frame were clustered instead", d)
    @test occursin("Cells without neighbours got no region.", d) && endswith(d, "other cells left out.")
    # one population in two segmentations is two shares
    @test startswith(txt("basisPops" => ["A/CD4", "B/CD4", "B/CD8"]), "CD4 (A), CD4 (B) and CD8 cells were pooled")
    @test Cecelia._mr_spread_text([(["A/CD4"], 3), (["B/CD4"], 2)], Dict("type" => "popSelection")) ==
          "CD4 (A) (3 images) or CD4 (B) (2 images)"
    k = txt("pooling" => "track", "clusterMethod" => "kmeans", "includeOther" => false)
    @test occursin("k-means into 5 regions", k) && occursin("A UMAP of the neighbourhoods", k)
    @test occursin("Tracks without neighbours", k) && occursin("cells not on a track got no region", k)
    @test !any(w -> occursin(w, k), ("Leiden", "of all other cells", "window"))   # none of it ran
    # other cells don't count: neither in the denominator, nor as neighbours
    @test occursin("each of these populations, with all other cells ignored, among", k)
    @test occursin("Tracks without neighbours in these populations got no region.", k) && !occursin("ignored", d)
    # a window holds its own cells, so "without neighbours" is a cell graph's case only
    m = txt("pooling" => "movie", "createUmap" => false)
    @test occursin("counted over the whole movie", m) && occursin("Each cell's shares were then interpolated", m)
    @test !any(w -> occursin(w, m), ("On a window graph", "without neighbours", "linked", "UMAP of"))
    # the paper follows the neighbourhood that ran: linked cells (CODEX) or windows (CytoMAP)
    cites(ps...) = Cecelia.task_citations(Cecelia._task_from_fun_name("clustRegions.cluster"), Dict{String,Any}(ps...))
    codex, cytomap = "10.1016/j.cell.2018.07.010", "10.1016/j.celrep.2020.107523"
    @test codex in cites("pooling" => "track") && !(cytomap in cites("pooling" => "track"))
    @test cytomap in cites("pooling" => "movie") && !(codex in cites("pooling" => "movie"))
end

@testset "Methods report — the neighbour graph states what each method and frame setting ran" begin
    # docs/validation/runs/2026-12-25-methods-audit-cell-neighbours.md
    txt(ps...) = Cecelia._mr_methods_text("spatialAnalysis.cellNeighbours",
        Any[_mr_run("spatialAnalysis.cellNeighbours", Dict{String,Any}("pops" => ["B/CD4"], ps...))])
    frames = " In time-lapse images, cells were linked only within a frame"
    @test txt() == "A neighbour graph of CD4 cells was built for each image by Delaunay triangulation of the cell " *
                   "centroids, with links longer than 30 µm removed." * frames * "."
    @test endswith(txt("neighbourMethod" => "radius", "neighbourRadius" => 12.5),
                   " by linking cells whose centroids are within 12.5 µm of each other." * frames * ".")
    # a frame with too few cells for k links the ones it has
    knn(k) = txt("neighbourMethod" => "knn", "nNeighbours" => k)
    @test endswith(knn(6), "to its nearest 6 neighbours by centroid distance." * frames * ", and in a frame with 6 cells or fewer each cell was linked to all others.")
    @test endswith(knn(1), "to its nearest 1 neighbour by centroid distance." * frames * ".")
    # a run from before 0.2.16 left small frames without links, and still says so
    old(ps...) = Cecelia._mr_methods_text("spatialAnalysis.cellNeighbours",
        Any[_mr_run("spatialAnalysis.cellNeighbours", Dict{String,Any}("pops" => ["B/CD4"], ps...); version = "0.2.15")])
    @test endswith(old(), frames * ", and a frame with fewer than 3 cells (4 in a z-stack) has no links.")
    @test endswith(old("neighbourMethod" => "radius"), frames * ", and a frame with fewer than 3 cells has no links.")
    @test endswith(old("neighbourMethod" => "knn"), frames * ", and a frame with 6 cells or fewer has no links.")
    @test endswith(old("neighbourMethod" => "knn", "nNeighbours" => 1), frames * ", and a frame with fewer than 3 cells has no links.")
    @test endswith(old("perTimepoint" => false), "so a cell can neighbour itself in another frame.")
    # frames pooled: said, and nothing about links staying within a frame
    p = txt("perTimepoint" => false)
    @test endswith(p, "the cells of all frames were linked together, so a cell can neighbour itself in another frame.")
    @test !occursin("only within a frame", p)
    # windows build no graph and link no cells, whatever the hidden frame setting holds
    for pt in (true, false)
        w = txt("neighbourMethod" => "windows", "windowSize" => 40, "perTimepoint" => pt)
        @test startswith(w, "For CD4 cells, each image was tiled into overlapping 40 µm windows, spaced half a window apart")
        @test !occursin("graph", w) && !occursin("linked", w)
    end
end

@testset "Methods report — contacts and proximity state what each setting ran" begin
    # docs/validation/runs/2026-12-26-methods-audit-cell-contacts.md, …-proximity-profile.md
    txt(fn, base, ps...) = Cecelia._mr_methods_text("spatialAnalysis.$fn",
        Any[_mr_run("spatialAnalysis.$fn", Dict{String,Any}(base..., ps...))])
    cc(ps...) = txt("cellContacts", ["popsA" => ["B/CD8"], "popsB" => ["B/DC", "B/B cells"]], ps...)
    @test startswith(cc("maxContactDist" => 12.5), "For CD8 cells, the distance to the nearest cell of each target " *
        "population (DC and B cells) was measured between cell centroids, and a cell within 12.5 µm counted as in contact.")
    @test occursin("of any target population (DC and B cells)", cc("combineTargets" => true))
    @test occursin("matched to its nearest other cell. In time-lapse images, only cells of the same frame", cc())

    pp(ps...) = txt("proximityProfile", ["structurePops" => ["B/GC"], "pops" => ["B/T"]], ps...)
    s = pp()
    @test startswith(s, "Cells were placed in 15 µm wide distance bands (3, then an open one) by the distance from " *
                        "their centroid to that of the nearest GC cell; GC cells themselves were left out. For each " *
                        "population (T), its share of the cells in a band was compared")
    @test occursin("Shares are of all cells in the segmentations of these populations. Peak", s)
    @test occursin("frames without a GC cell were left out.", s) && !occursin("edge", s) && !occursin("ensit", s)
    @test occursin("Shares are of the reference cells (Leuko) and every counted cell. Peak", pp("referencePops" => ["B/Leuko"]))
    # an edge run: each side states its own limit, and nothing about a structure picked before the switch
    e(ps...) = pp("distanceSource" => "regionEdge", "edgeName" => "follicle", ps...)
    @test occursin("to the region edge follicle (negative inside): 3 inside, then an open one, and 3 outside, then an open one.", e())
    @test occursin("up to 60 µm inside and 3 outside, then an open one.", e("maxInside" => 60.0, "maxOutside" => 0.0))
    @test occursin("then an open one, and up to 200 µm outside.", e("maxOutside" => 200))
    @test !occursin("GC", e()) && occursin("read from the shares", e()) && occursin("padding from drift correction outside the smallest box around each frame left out, unless the image was binned, cropped, flipped, projected, registered, resampled in Z or split into tissues afterwards.", e())
    t = e("densityArea" => "tissue", "tissueEdge" => "tissue")
    @test occursin("inside the tissue outline tissue)", t) && !occursin("padding", t)
    # a hidden density setting left over from an edge run says nothing on a structure run
    @test pp("densityArea" => "tissue") == s
end

@testset "Methods report — distance to a region edge states the outline, holes and border" begin
    # docs/validation/runs/2026-12-25-methods-audit-region-edge.md
    txt(ps...) = Cecelia._mr_methods_text("spatialAnalysis.regionEdge",
        Any[_mr_run("spatialAnalysis.regionEdge", Dict{String,Any}("regionPops" => ["B/CD4"], ps...))])
    d = txt()
    @test occursin("from the centroids of CD4 cells, separately for each frame of a time-lapse and in 3D for a z-stack.", d)
    @test occursin("of radius 75 µm fits in it; larger holes were filled only if the region was the whole segmentation, " *
                   "plane by plane in a z-stack. The image border (in a drift-corrected movie, that of the smallest box around each frame, without the padding outside it, unless it was binned, cropped, flipped, projected, registered, resampled in Z or split into tissues afterwards) was not", d)
    @test occursin("of radius 40 µm fits in it; larger holes were filled too, plane by plane in a z-stack.", txt("closeRadius" => 40, "fillHoles" => "on"))
    @test occursin("fits in it; larger holes counted as outside. The image border", txt("fillHoles" => "off"))
    @test occursin("of all segmented (B) cells,", txt("regionPops" => ["B/"]))
    # the border is an edge where the outline stops short of it
    @test endswith(d, "Where a gap stayed open, the outline has an edge there.")
    # from 0.2.16 the distance to the border follows the cells' spacing; an older run had the fixed one
    @test occursin("within about 20 µm of it. A wider gap at the border was closed too if the region enclosed it and " *
                   "it was small enough, for the local density of its cells and for the other cells in it, to be a chance gap " *
                   "between them. A gap of any width was left open where other cells filled it. Where a gap", d)
    old = Cecelia._mr_methods_text("spatialAnalysis.regionEdge",
        Any[_mr_run("spatialAnalysis.regionEdge", Dict{String,Any}("regionPops" => ["B/CD4"]); version = "0.2.15")])
    @test endswith(old, "within about 20 µm of it. Where it did not, for example because cells were sparse or drift " *
                        "correction had padded the image, the outline has an edge there.")
end

@testset "Methods report — chain-run scope lists every node with its status" begin
    proj = create_project!(name = "methods-chain-$(rand(1000:9999))")
    s = add_set!(proj; name = "s")
    imgs = [add_image!(s; name = "img$i") for i in 1:3]
    for img in imgs; img.status = IMAGE_DONE; save!(img); end
    tpl = ChainTemplate("methods-chain",
        [ChainNode(id = "a", fn = "testTasks.image_task", scope = "image", params = Dict{String,Any}()),
         ChainNode(id = "b", fn = "testTasks.image_task", scope = "image",
                   params = Dict{String,Any}("message" => "second"))],
        [ChainEdge("a", "b")])
    save_chain_template!(proj, tpl)
    run = run_chain(proj, [imgs[1].uid, imgs[2].uid]; chain = "methods-chain", on_log = _ -> nothing,
                    excluded = Dict(imgs[3].uid => "excluded"))
    @test all(st -> st.status == NODE_DONE, (st for m in values(run.image_states) for st in values(m)))

    r = methods_report(proj; run_id = run.id)
    md = r["markdown"]
    @test methods_report(proj; run_id = run.id)["markdown"] == md
    @test startswith(md, "> **Draft.**") && r["scope"]["kind"] == "chainRun"
    @test sort(r["scope"]["imageUids"]) == sort([imgs[1].uid, imgs[2].uid])
    lines = split(md, '\n')
    rows = [l for l in lines if occursin("| `testTasks.image_task` |", l)]
    @test length(rows) == length(tpl.nodes)                       # every node, once
    @test all(l -> occursin("done 2/2", l), rows)                 # its status across the run's images
    # timing joined from the run log by task id: a start and an end on every node
    @test all(l -> length(collect(eachmatch(r"\d{4}-\d{2}-\d{2} \d{2}:\d{2}", l))) == 2, rows)
    @test occursin("img3 (excluded)", md)                         # the selection was larger
    # per-node params as the run recorded them: node a ran on defaults, node b changed the message
    @test occursin("(node a)", rows[1]) && occursin("| defaults |", rows[1])
    @test occursin("(node b)", rows[2]) && occursin("message=second", rows[2])
    # `overwrite` (replace a label set of the same name) is how a node writes, not a method
    np = Cecelia._mr_node_params((; node_params = Dict("x" => Dict("overwrite" => true, "message" => "second"))),
                                 (; id = "x", fn = "testTasks.image_task"))
    @test occursin("message=second", np) && !occursin("overwrite", np)
    # the table is the runs these nodes made, nothing else on the images
    ids = Set(st.task_id for m in values(run.image_states) for st in values(m))
    @test !isempty(r["table"]) && all(row -> all(in(ids), row["taskIds"]), r["table"])
    # the spec's `methodsText` is honoured, slots filled from what the step ran with
    @test occursin("A test step logged \"second\" after waiting 0 ms.", md)
    @test occursin("No cohort check is recorded", md)
    @test_throws Exception methods_report(proj; run_id = "nope")

    # a run whose entries rotated into the run-log archive still reports the steps it made
    for img in imgs[1:2]
        Cecelia._append_run_log_archive!(img._dir, read_run_log(img))
        write(Cecelia.run_log_path(img._dir), "[]")
    end
    @test methods_report(proj; run_id = run.id)["table"] == r["table"]

    # images that disagree on a `methodsText` slot state the spread, never one image's value as the method
    run_chain(proj, [imgs[1].uid]; chain = "methods-chain", on_log = _ -> nothing,
              overrides = Dict{String,Any}("b" => Dict("message" => "third")))
    set_md = methods_report(proj; image_uids = [imgs[1].uid, imgs[2].uid])["markdown"]
    @test occursin("logged \"second (1 image) or third (1 image)\"", set_md)
    @test !occursin("logged \"third\"", set_md)
    rm(proj.root; recursive = true)
end

@testset "Methods report — a sweep version is a trial when any image ran it beside the one read" begin
    # the same case as chain_from_history's: movement_5 last ran on one image's OTI alone, but the other
    # image ran it on the tracks the clustering's movement_3 read — still a try, not the method
    proj, s, imgs = _mr_project("RFtn9f_TKufLV", 2)
    _hmm_m5_on_oti!(proj, imgs[1].uid)
    r = methods_report(proj; set_uid = s.uid)
    usage = [row["usage"] for row in r["table"]
             if row["task"] == "behaviour.hmm" && occursin("colName=movement_5", row["changedFromDefault"])]
    @test !isempty(usage) && all(==("trial"), usage)
    rm(proj.root; recursive = true)
end

# ── What a set's Methods keeps (`_history_usage`, `_hs_reads` — tasks/chain/history_scope.jl) ──
# Expected values from the rules in history_scope.jl's *Set scope* comment, worked by hand on the real
# RFtn9f log: B reads A only when A ran first (the same second counts); `redone` = a LATER run of the
# task re-made it on every image; `trial` = nothing reads it and it covered part of the set or is a
# passed-over sweep version; a run that made a population still defined (`usage_runs`) is the analysis.

# the RFtn9f project on `n` images, each image's log passed through `edit(k, log)` first
function _mr_edited(edit, n::Int = 1)
    proj, s, imgs = _mr_project("RFtn9f_TKufLV", n)
    for (k, img) in enumerate(imgs)
        write(Cecelia.run_log_path(img._dir), JSON3.write(edit(k, read_run_log(img))))
    end
    proj, s, imgs
end
_mr_hmm(t) = Dict(m.captures[1] => row["usage"] for row in t if row["task"] == "behaviour.hmm"
                  for m in [match(r"colName=(movement_\d)", row["changedFromDefault"])] if m !== nothing)
_mr_none = Set{Tuple{String,String,String}}()

@testset "Methods usage — a step read the same second it was made is read (_hs_reads)" begin
    # the clustering that read HMM movement_3 logged in the same second as it: still its reader, so
    # movement_3 is the analysis and the other sweep versions are tries
    at3 = "2026-11-15T14:27:30"
    proj, s, imgs = _mr_edited(1) do _, log
        foreach(e -> e["fun"] == "clustTracks.cluster" && (e["at"] = at3), log); log
    end
    t = history_params_table(proj, [imgs[1].uid]; usage_runs = _mr_none)
    @test _mr_hmm(t) == Dict("movement_2" => "trial", "movement_3" => "", "movement_4" => "trial",
                             "movement_5" => "trial", "movement_6" => "trial")
    rm(proj.root; recursive = true)
    # movement_3 re-run AFTER the clustering: the clustering read the earlier one, not this run, so no
    # sweep version is read — none was passed over, all five are full-set steps of the analysis
    proj, s, imgs = _mr_edited(1) do _, log
        foreach(e -> e["taskId"] == "L3rb9J" && (e["at"] = "2026-11-15T15:00:00"), log); log
    end
    t = history_params_table(proj, [imgs[1].uid]; usage_runs = _mr_none)
    @test all(==(""), values(_mr_hmm(t))) && length(_mr_hmm(t)) == 5
    rm(proj.root; recursive = true)
end

@testset "Methods usage — redone only by a LATER run (_history_usage)" begin
    # the run tracking all three populations logged BEFORE the three single runs: it re-made nothing
    # after them, so none of them is redone
    proj, s, imgs = _mr_edited(1) do _, log
        redo = deepcopy(only(filter(e -> e["taskId"] == "rCQPDq", log)))
        redo["taskId"] = "EARLY1"; redo["at"] = "2026-11-15T14:00:00"
        redo["params"]["popsToTrack"] = ["/qc/OTI", "/qc/non-OTI/gBT", "/qc/non-OTI/P14"]
        push!(log, redo); log
    end
    t = history_params_table(proj, [imgs[1].uid]; usage_runs = _mr_none)
    @test !any(row -> row["usage"] == "redone", t)
    rm(proj.root; recursive = true)
end

@testset "Methods usage — a partial-set run current populations filter on is the analysis (_history_usage)" begin
    # two images; the track clustering ("movement") ran on the first only, so it is a partial-set step
    # nothing reads: a trial — unless a current population filters on that run
    proj, s, imgs = _mr_edited(2) do k, log
        k == 1 ? log : filter(e -> e["fun"] != "clustTracks.cluster", log)
    end
    uids = [i.uid for i in imgs]
    usage(runs) = only(row["usage"] for row in history_params_table(proj, uids; usage_runs = runs)
                       if row["task"] == "clustTracks.cluster")
    @test usage(_mr_none) == "trial"
    @test usage(Set([("clusters", "movement", "clustTracks.")])) == ""
    # a run with another name, from another task, or in another namespace is not this one
    @test usage(Set([("clusters", "other", "clustTracks.")])) == "trial"
    @test usage(Set([("clusters", "movement", "clustPops.")])) == "trial"
    @test usage(Set([("regions", "other", "clustTracks.")])) == "trial"
    rm(proj.root; recursive = true)
end

@testset "Methods table — held rows say why; rows run in order of their first run (history_params_table)" begin
    # the import is held (never replayed) and its row says so
    proj, s, imgs = _mr_project("RFtn9f_TKufLV")
    t = history_params_table(proj, [imgs[1].uid])
    @test only(row["note"] for row in t if row["task"] == "importImages.omezarr") == "imports an image — never replayed"
    rm(proj.root; recursive = true)
    # a tracking run logged before params were recorded, then a recorded one: the recorded run is a row
    # of its own params, with no note — the older run's "ran before params were recorded" is not its
    proj, s, imgs = _mr_edited(1) do _, log
        old = deepcopy(only(filter(e -> e["taskId"] == "rCQPDq", log)))
        old["taskId"] = "LEGACY"; old["at"] = "2026-11-15T14:00:00"; old["params"] = Dict{String,Any}()
        push!(log, old); log
    end
    t = history_params_table(proj, [imgs[1].uid])
    @test only(row["note"] for row in t if "rCQPDq" in row["taskIds"]) == ""
    rm(proj.root; recursive = true)
    # segmentation first ran 13:25 (image 1) and again 16:00 (image 2); tracking ran 14:15–14:18 on image
    # 1. A Methods table lists a step before the steps that used it: segmentation, then tracking
    proj, s, imgs = _mr_edited(2) do k, log
        k == 1 && return log
        filter!(e -> e["fun"] in ("importImages.omezarr", "segment.cellposeMeasure"), log)
        foreach(e -> e["taskId"] == "xuTaCr" && (e["at"] = "2026-11-15T16:00:00"), log); log
    end
    tasks = [row["task"] for row in history_params_table(proj, [i.uid for i in imgs])]
    @test findfirst(==("segment.cellposeMeasure"), tasks) < findfirst(==("tracking.bayesian_track_measures"), tasks)
    rm(proj.root; recursive = true)
end

@testset "Methods usage — the segmentation a gated population lives on is the analysis (_mr_pop_runs)" begin
    # two images; segmentation (and everything after it) ran on the first only. Nothing full-set reads
    # it, so on its own it is a trial — but gates drawn on its label set make it the analysis, and
    # with it the steps it read (QUAREP-LiMi checklist: a novel workflow states its sequence)
    proj, s, imgs = _mr_edited(2) do k, log
        k == 1 ? log : filter(e -> e["fun"] in ("importImages.omezarr", "cleanupImages.driftCorrect"), log)
    end
    uids = [i.uid for i in imgs]
    seg(runs) = only(row["usage"] for row in history_params_table(proj, uids; usage_runs = runs)
                     if "xuTaCr" in row["taskIds"])
    @test seg(_mr_none) == "trial"
    gated = Cecelia._MrPop("flow", "Tcells", "/qc", "qc", "/", :gate, Dict{String,Int}(), 1, Any[], false, 0)
    runs = Cecelia._mr_pop_runs(proj, uids, [gated])
    @test ("labels", "Tcells", "segment.") in runs
    @test seg(runs) == ""
    # a population on another label set does not keep this segmentation
    other = Cecelia._MrPop("flow", "nuclei", "/qc", "qc", "/", :gate, Dict{String,Int}(), 1, Any[], false, 0)
    @test seg(Cecelia._mr_pop_runs(proj, uids, [other])) == "trial"
    rm(proj.root; recursive = true)
end

# ── Sections the publishing checklists ask for (ai/methods_sections.jl) ──
# Schmied et al. 2024 (doi:10.1038/s41592-023-01987-9): exact component versions, manual interventions,
# image dimensions, model access and training-vs-applied images. Expected text from those definitions.

@testset "Methods sections — engine version, device and seed from the run log env" begin
    @test methods_env_phrase(Any[]) == ""
    @test methods_env_phrase([Dict("blockSize" => 512, "overlap" => 31)]) == ""       # tiling: log only
    @test methods_env_phrase([Dict("cellpose" => "4.2.1.1", "device" => "cuda", "blockSize" => 512)]) ==
          "Cellpose 4.2.1.1 on a CUDA GPU"
    # images that ran different versions or devices: both named, never one standing for the other
    @test methods_env_phrase([Dict("cellpose" => "4.2.1.1", "device" => "cuda"),
                              Dict("cellpose" => "4.0.6", "device" => "cpu")]) ==
          "Cellpose 4.0.6 or 4.2.1.1 on a CUDA GPU or the CPU"
    @test methods_env_phrase([Dict("device" => "cpu", "seed" => 0)]) == "run on the CPU, random seed 0"
    # the real log: the segmentation states the Cellpose that ran it
    proj, s, imgs = _mr_project("RFtn9f_TKufLV")
    md = methods_report(proj; set_uid = s.uid)["markdown"]
    @test occursin("Cellpose 4.2.1.1 on a CUDA GPU", md)
    rm(proj.root; recursive = true)
end

@testset "Methods sections — a hand correction states its edits (_mr_correction_text)" begin
    e(ops; status = "done") = Dict{String,Any}("fun" => "segment.correct", "status" => status,
                                               "params" => Dict{String,Any}("labelOps" => JSON3.write(ops)))
    merge_op = Dict("op" => "label.merge", "t" => 0, "ids" => [1, 2], "into" => 1)
    remove_op = Dict("op" => "label.remove", "t" => 0, "ids" => [5])
    @test Cecelia._mr_correction_text("segment.correct", [e([merge_op, merge_op, remove_op]), e([merge_op])]) ==
          "Segmentation errors were corrected by hand: 3 merges and 1 removal."
    # a failed run's edits were not applied; a run with no edits says so; another task is not one
    @test Cecelia._mr_correction_text("segment.correct", [e([merge_op]), e([remove_op]; status = "failed")]) ==
          "Segmentation errors were corrected by hand: 1 merge."
    @test Cecelia._mr_correction_text("segment.correct", [e([])]) == "Segmentation errors were corrected by hand (no edit recorded)."
    @test Cecelia._mr_correction_text("segment.cellpose", [e([merge_op])]) === nothing
    t = Dict{String,Any}("fun" => "tracking.correct", "status" => "done",
                         "params" => Dict{String,Any}("trackOps" => [Dict("op" => "track.join"), Dict("op" => "track.split")]))
    @test Cecelia._mr_correction_text("tracking.correct", [t]) == "Tracks were corrected by hand: 1 join and 1 split."
    # cell-level track edits count too (`points.*`, the cockpit's own vocabulary)
    p = Dict{String,Any}("fun" => "tracking.correct", "status" => "done",
                         "params" => Dict{String,Any}("trackOps" => [Dict("op" => "points.remove"), Dict("op" => "points.remove"),
                                                                     Dict("op" => "points.add")]))
    @test Cecelia._mr_correction_text("tracking.correct", [p]) ==
          "Tracks were corrected by hand: 2 track-point removals and 1 track-point addition."
    # the same, made in the viewer
    v = Dict{String,Any}("fun" => "tracking.update_tracks", "status" => "done",
                         "params" => Dict{String,Any}("trackOps" => [Dict("op" => "track_start"), Dict("op" => "track_add"), Dict("op" => "track_add")]))
    @test Cecelia._mr_correction_text("tracking.update_tracks", [v]) ==
          "Tracks were corrected by hand: 1 new track and 2 track-point additions."
end

@testset "Methods sections — every correction session on a label set counts, not only the newest" begin
    # Two sessions edit image A's `default` labels in place: 12 merges, then 1 removal. The parameter
    # table keeps the newest run per image (`taskIds` = ["s2"]); the report must state both sessions.
    e(fn, vn, ops; status = "done") = Dict{String,Any}("fun" => fn, "status" => status, "valueName" => vn,
                                                       "params" => Dict{String,Any}("labelOps" => JSON3.write(ops)))
    merge_op = Dict("op" => "label.merge", "t" => 0, "ids" => [1, 2], "into" => 1)
    remove_op = Dict("op" => "label.remove", "t" => 0, "ids" => [5])
    ents = Dict{String,Vector{Tuple{String,Any}}}(
        "s1" => [("A", e("segment.correct", "default", fill(merge_op, 12)))],
        "s2" => [("A", e("segment.correct", "default", [remove_op]))],
        "s3" => [("A", e("segment.correct", "nuclei", [remove_op]))],              # another label set
        "s4" => [("B", e("segment.correct", "default", [remove_op]))],             # an image not in the row
        "s5" => [("A", e("segment.correct", "default", [remove_op]; status = "failed"))],
        "s6" => [("A", e("segment.correct_measures", "default", [remove_op]))])    # another task
    row = Dict{String,Any}("task" => "segment.correct", "taskIds" => ["s2"])
    @test Cecelia._mr_correction_sessions(row, ents) == ["s1", "s2"]
    @test Cecelia._mr_correction_text("segment.correct", Cecelia._mr_row_entries(row, ents)) ==
          "Segmentation errors were corrected by hand: 12 merges and 1 removal."
    # any other task: the row's own runs only
    seg = Dict{String,Any}("task" => "segment.cellpose", "taskIds" => ["s2"])
    @test Cecelia._mr_correction_sessions(seg, ents) == ["s2"]
end

@testset "Methods sections — a correction a later run overwrote is not counted (overwritten_corrections)" begin
    merge_op, remove_op = Dict("op" => "label.merge"), Dict("op" => "label.remove")
    # a run history on label set `B` of fresh images, one entry per run in the order they ran
    seg(id; out = "B", fn = "segment.cellposeMeasure", status = "done") = (id, fn, "default", Dict{String,Any}("outputValueName" => out), status)
    fix(id, ops...; fn = "segment.correct_measures") = (id, fn, "B", Dict{String,Any}("labelOps" => JSON3.write(collect(ops))), "done")
    trk(id, pops...) = (id, "tracking.bayesian_track_measures", "B", Dict{String,Any}("popsToTrack" => collect(String, pops)), "done")
    join_(id) = (id, "tracking.correct_measures", "B", Dict{String,Any}("trackOps" => JSON3.write([Dict("op" => "track.join")])), "done")
    # *Update measures*: its edits are in the journals, by run
    upd(id; outlines = String[], tracks = String[]) = (id, isempty(outlines) ? "tracking.update_tracks" : "segment.update_measures", "B",
                                                       Dict{String,Any}("outlines" => outlines, "tracks" => tracks, "dims" => "3D"), "done")
    function journal!(img, id, p)
        for (key, append!) in (("outlines", Cecelia.append_label_corrections!), ("tracks", Cecelia.append_corrections!))
            ops = pop!(p, key, String[])
            isempty(ops) || append!(img._dir, "B", [Dict{String,Any}("op" => o) for o in ops]; run_id = id)
        end
    end
    function report(histories...)
        proj = create_project!(name = "methods-corr-$(rand(1000:9999))")
        s = add_set!(proj; name = "s")
        for (k, runs) in enumerate(histories)
            img = add_image!(s; name = "img$k")
            foreach(((id, _, _, p, _),) -> journal!(img, "$id-$k", p), runs)
            log = [Dict{String,Any}("taskId" => "$id-$k", "fun" => fn, "valueName" => vn, "status" => status, "params" => p,
                                    "at" => "2026-12-20T12:$(lpad(i, 2, '0')):00", "ceceliaVersion" => "0.2.15")
                   for (i, (id, fn, vn, p, status)) in enumerate(runs)]
            write(Cecelia.run_log_path(img._dir), JSON3.write(log))
        end
        r = methods_report(proj; set_uid = s.uid)
        rm(proj.root; recursive = true)
        r
    end
    md(h...) = report(h...)["markdown"]
    two = "corrected by hand: 2 merges"
    # corrected, segmented again, corrected again: only the second session is in the labels
    @test occursin("corrected by hand: 1 removal", md([seg("a"), fix("c1", merge_op, merge_op), seg("b"), fix("c2", remove_op)]))
    @test !occursin("merge", md([seg("a"), fix("c1", merge_op, merge_op), seg("b"), fix("c2", remove_op)]))
    # what does not write the label set again overwrites nothing: another set, a failed run, a branch set of its name
    for later in (seg("b"; out = "C"), seg("b"; fn = "segment.cellpose", status = "failed"), seg("b"; fn = "segment.branching"))
        @test occursin(two, md([seg("a"), fix("c1", merge_op, merge_op), later]))
    end
    # nothing left on any image: no such sentence, and the table says the step was redone
    r = report([seg("a"), fix("c1", merge_op), seg("b")])
    @test !occursin("corrected by hand", r["markdown"]) && occursin("Correct labels + measures, later redone (1 image)", r["markdown"])
    @test only(t["usage"] for t in r["table"] if t["task"] == "segment.correct_measures") == "redone"
    # left on one of two images: that image's edits, and that image only
    m = md([seg("a"), fix("c1", merge_op, merge_op)], [seg("a"), fix("c1", remove_op), seg("b")])
    @test occursin("In 1 of 2 images, segmentation errors were $two", m) && !occursin("removal", m)
    # tracks: tracking the whole set again, or segmenting again, takes the edits with it
    j = "Tracks were corrected by hand: 1 join"
    @test occursin(j, md([seg("a"), trk("t1"), join_("e1"), seg("b"; fn = "segment.branching")]))   # a branch set of its name
    @test occursin(j, md([seg("a"), trk("t1"), join_("e1")]))
    @test !occursin("Tracks were corrected", md([seg("a"), trk("t1"), join_("e1"), trk("t2")]))
    @test !occursin("Tracks were corrected", md([seg("a"), trk("t1"), join_("e1"), seg("b"), trk("t2")]))
    @test occursin(j, md([seg("a"), trk("t1"), join_("e1"), trk("t2"), join_("e2")]))      # e2 only
    # tracking one population again leaves the other's, and a label correction keeps tracks
    @test occursin(j, md([seg("a"), trk("t1", "B/x"), join_("e1"), trk("t2", "B/y")]))
    @test occursin(j, md([seg("a"), trk("t1"), join_("e1"), fix("c1", merge_op)]))
    # drawn in the viewer: tracking again takes the track edits, and leaves the outlines written with them
    l, o = "Tracks were corrected by hand: 1 link", "Segmentation errors were corrected by hand: 1 merge"
    links = upd("u1"; tracks = ["track_link"])
    both() = upd("u1"; outlines = ["label.merge"], tracks = ["track_link"])
    @test occursin(l, md([seg("a"), trk("t1"), links]))
    @test !occursin("Tracks were corrected", md([seg("a"), trk("t1"), upd("u1"; tracks = ["track_link"]), trk("t2")]))
    m = md([seg("a"), trk("t1"), both()])
    @test occursin(o, m) && occursin(l, m)
    m = md([seg("a"), trk("t1"), both(), trk("t2")])
    @test occursin(o, m) && !occursin("Tracks were corrected", m)
    @test !occursin("corrected by hand", md([seg("a"), trk("t1"), both(), seg("b")]))
    # and an update keeps the edits made before it
    @test occursin(j, md([seg("a"), trk("t1"), join_("e1"), both()]))
end

@testset "Methods sections — image dimensions, a missing size said missing (_mr_image_phrase)" begin
    proj = create_project!(name = "methods-img-$(rand(1000:9999))")
    s = add_set!(proj; name = "s")
    img = add_image!(s; name = "img")
    @test Cecelia._mr_image_phrase(img) == "pixel size not recorded (measures in pixels)"
    merge!(img.meta, Dict{String,Any}("PhysicalSizeX" => 0.497, "PhysicalSizeY" => 0.497, "PhysicalSizeZ" => 2,
                                      "PhysicalSizeUnit" => "µm", "SizeZ" => 21, "SizeT" => 41,
                                      "TimeIncrement" => 30, "TimeIncrementUnit" => "s"))
    @test Cecelia._mr_image_phrase(img) ==
          "pixel size 0.497 µm; 21 z-planes, 2 µm apart; 41 frames, every 30 s"
    img.meta["TimeIncrement"] = 120
    delete!(img.meta, "PhysicalSizeZ")
    @test Cecelia._mr_image_phrase(img) ==
          "pixel size 0.497 µm; 21 z-planes, z step not recorded; 41 frames, every 2 min"
    rm(proj.root; recursive = true)
end

@testset "Methods sections — a model trained here and applied: overlap stated (_mr_models_lines)" begin
    proj, s, imgs = _mr_edited(1) do _, log
        push!(log, Dict{String,Any}("fun" => "opticalFlow.trainSupportDenoise", "taskId" => "TRAIN1", "status" => "done",
                                    "at" => "2026-11-15T15:00:00", "finishedAt" => "2026-11-15T16:05:00",
                                    "valueName" => "driftCorrected",
                                    "params" => Dict{String,Any}("modelName" => "supp.T", "epochs" => 30)))
        push!(log, Dict{String,Any}("fun" => "cleanupImages.denoise", "taskId" => "APPLY1", "status" => "done",
                                    "at" => "2026-11-15T16:10:00", "finishedAt" => "2026-11-15T16:20:00",
                                    "valueName" => "driftCorrected",
                                    "params" => Dict{String,Any}("model" => "supp.T")))
        log
    end
    md = methods_report(proj; set_uid = s.uid)["markdown"]
    @test occursin("### Models", md)
    @test occursin("- *supp.T* was trained in this project by *Train denoise model (SUPPORT)* on 1 image " *
                   "(finished 2026-11-15 16:05, training took 1 h 05 min). Applied by *Denoising (SUPPORT)* to 1 image, " *
                   "which was among its training images.", md)
    @test occursin("deposit them with the data", md)
    # the real log's Cellpose model is not trained in this record
    @test occursin(r"\*[^*]+\* was not trained in this record", md)
    rm(proj.root; recursive = true)
end
