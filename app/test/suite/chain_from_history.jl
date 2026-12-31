# ── Chain from history (tasks/chain/from_history.jl) ──────────────────────
# Fixtures are REAL run-log rows (test-data/run-logs/), copied from two dev projects' histories:
# zolIMa (MERTK; UMq4v3 = the one image run end to end, x4E5HU = drift/denoise trial and error) and
# 4kS67f (B vs T; two images whose spatial steps ran as one set-scope run) and RFtn9f (T cells; TKufLV
# = segment → gate → tracking ×3 → an HMM sweep → track clustering on one of the sweep's versions).

function _history_project(logs::Pair{String,String}...)
    proj = create_project!(name = "history-$(rand(1000:9999))")
    s = add_set!(proj; name = "s")
    uids = Dict{String,String}()
    for (name, fixture) in logs
        img = add_image!(s; name)
        src = normpath(joinpath(@__DIR__, "..", "..", "..", "test-data", "run-logs", fixture * ".json"))
        cp(src, Cecelia.run_log_path(img._dir); force = true)
        uids[name] = img.uid
    end
    proj, uids
end

_hnode(r, fn) = [n for n in r["template"]["nodes"] if n["fn"] == fn]
_hedge(r, from, to) = any(e -> e["from"] == from && e["to"] == to, r["template"]["edges"])

@testset "Chain from history — zolIMa UMq4v3: segment → gate → tracking ×2" begin
    proj, uids = _history_project("u" => "zolIMa_UMq4v3")
    r = chain_from_history(proj, [uids["u"]])
    seg = only(_hnode(r, "segment.coastalMeasure"))
    trk = _hnode(r, "tracking.bayesian_track_measures")
    # three tracking runs on Bcells: /qc/frags twice (a rerun — latest wins) and /qc/cells once
    @test sort([t["params"]["popsToTrack"] for t in trk]) == ["/qc/cells", "/qc/frags"]
    # the failed + cancelled CD169 segmentations of 10-29 are not the step
    @test seg["params"]["outputValueName"] == "Bcells"
    # gates: tracking reads gated populations nothing produces → one manual gate step on Bcells
    @test r["gateSteps"] == ["gate.Bcells"]
    gate = only(_hnode(r, "gate.manual_gate"))
    @test gate["params"]["requiredPops"] == "/qc/cells, /qc/frags"
    @test gate["params"]["copyFrom"] == uids["u"]
    @test _hedge(r, seg["id"], "gate.Bcells")
    # tracking reads the segmentation through the gate: segment → gate → tracking, no shortcut edge
    @test all(t -> _hedge(r, "gate.Bcells", t["id"]) && !_hedge(r, seg["id"], t["id"]), trk)
    # training: the model exists, so it is reused, not retrained
    @test r["reusedModels"] == [Dict{String,Any}("fn" => "opticalFlow.train", "model" => "flow.small")]
    @test isempty(_hnode(r, "opticalFlow.train"))
    @test length(_hnode(chain_from_history(proj, [uids["u"]]; retrain = true), "opticalFlow.train")) == 1
    # tracking per population is a fork (keep both); its versions are told apart by what they read —
    # the label set and the populations (`_history_inputs_read`, as they are keyed)
    tf = [f for f in r["finalOutputs"] if f["fn"] == "tracking.bayesian_track_measures"]
    @test all(f -> f["multi"], tf) && sort([f["detail"] for f in tf]) == ["Bcells, /qc/cells", "Bcells, /qc/frags"]
    # the start dot sits on the roots, so the canvas draws it straight away, saved or not
    @test r["template"]["startTargets"] == [seg["id"]]
    # the template only fails validation on the model, which this test install's vault lacks
    @test !r["valid"] && occursin("flow.small.pt", r["error"])
    rm(proj.root; recursive = true)
end

@testset "Chain from history — RFtn9f TKufLV: tracking → HMM → clustering, the sweep version it read" begin
    proj, uids = _history_project("t" => "RFtn9f_TKufLV")
    r = chain_from_history(proj, [uids["t"]])
    seg = only(_hnode(r, "segment.cellposeMeasure"))
    trk = _hnode(r, "tracking.bayesian_track_measures")
    @test sort([t["params"]["popsToTrack"] for t in trk]) == ["/qc/OTI", "/qc/non-OTI/P14", "/qc/non-OTI/gBT"]
    # the HMM sweep (movement_2 … movement_6) is one version per column name, not one step where the
    # newest wins: clustering read movement_3, so movement_3 is the HMM step the chain runs
    hmm_finals = [f for f in r["finalOutputs"] if f["fn"] == "behaviour.hmm"]
    @test sort([f["detail"] for f in hmm_finals]) == ["movement_2", "movement_4", "movement_5", "movement_6"]
    @test all(f -> !f["multi"] && f["siblingRead"], hmm_finals)
    @test length(unique(f["inputsKey"] for f in hmm_finals)) == 1   # one sweep: the dialog's one pick
    clu = only(f for f in r["finalOutputs"] if f["fn"] == "clustTracks.cluster")
    @test !clu["siblingRead"]
    r = chain_from_history(proj, [uids["t"]]; keep = [clu["id"]])
    hmm = only(_hnode(r, "behaviour.hmm"))
    @test hmm["params"]["colName"] == "movement_3"
    clust = only(_hnode(r, "clustTracks.cluster"))
    # wiring follows the work: segment → gate → each tracking → HMM (reads `Tcells/qc/…/_tracked`) →
    # clustering (reads `live.cell.hmm.state.movement_3`); no shortcut from the segmentation
    @test _hedge(r, seg["id"], "gate.Tcells")
    @test all(t -> _hedge(r, "gate.Tcells", t["id"]) && _hedge(r, t["id"], hmm["id"]), trk)
    @test _hedge(r, hmm["id"], clust["id"])
    @test !any(e -> e["from"] == seg["id"] && e["to"] != "gate.Tcells", r["template"]["edges"])
    @test length(r["template"]["edges"]) == 1 + 1 + 3 + 3 + 1   # drift→seg, seg→gate, gate→trk, trk→hmm, hmm→clust
    rm(proj.root; recursive = true)
end

@testset "Chain from history — a state picked only under Bouts is still read from its HMM run" begin
    proj, uids = _history_project("t" => "RFtn9f_TKufLV")
    img = init_object(proj.uid, uids["t"])
    log = read_run_log(img)
    for e in log                                     # the same clustering, its state shares picked as bouts instead
        e["fun"] == "clustTracks.cluster" || continue
        e["params"]["clusterMeasures"] = [startswith(string(m), "live.cell.hmm.state.") ? "bouts:$m" : m
                                          for m in e["params"]["clusterMeasures"]
                                          if !startswith(string(m), "live.cell.hmm.transitions.")]     # would link it too
    end
    write(Cecelia.run_log_path(img._dir), JSON3.write(log))
    r = chain_from_history(proj, [uids["t"]])
    clu = only(f for f in r["finalOutputs"] if f["fn"] == "clustTracks.cluster")
    r = chain_from_history(proj, [uids["t"]]; keep = [clu["id"]])
    hmm = only(_hnode(r, "behaviour.hmm"))
    @test hmm["params"]["colName"] == "movement_3"
    @test _hedge(r, hmm["id"], only(_hnode(r, "clustTracks.cluster"))["id"])
    rm(proj.root; recursive = true)
end

@testset "Chain from history — a run picker reads the namespace its task writes" begin
    # Proximity profile's edge picker lists Region edge runs (`field: regionEdgeSuffixes`); the run it
    # names lives in the namespace Region edge writes, or the two steps are never wired
    read  = Cecelia._history_leaves("spatialAnalysis.proximityProfile")["edgeName"]
    wrote = Cecelia._history_leaves("spatialAnalysis.regionEdge")["edgeName"]
    @test wrote.writes && wrote.ns == "regionEdges"
    @test !read.writes && read.ns == wrote.ns
    @test Cecelia._field_ns("labelPropsNames") == "labels"
    @test Cecelia._field_ns("filepaths") == ""
    @test Cecelia._field_ns("spatialGraphs") == "spatialGraphs"
end

@testset "Chain from history — tracking derives `_tracked` for each picked pop" begin
    # what the spec declares: `popsToTrack` `producesPop: "_tracked"`, and a picker value that is empty,
    # "NONE" or the root names the whole segmentation (path "") — one product per picked pop
    lv = Cecelia._history_leaves("tracking.bayesian_track_measures")
    pops(v) = sort(Cecelia._history_products(Dict{String,Any}("valueName" => "Tcells", "popsToTrack" => v), lv)[2])
    whole = [("Tcells", "", "_tracked")]
    @test pops(Any["Tcells/qc/OTI", "", "Tcells/qc/gBT"]) ==
          [("Tcells", "/qc/OTI", "_tracked"), ("Tcells", "/qc/gBT", "_tracked")]
    @test pops(Any["Tcells/qc/OTI"]) == [("Tcells", "/qc/OTI", "_tracked")]
    @test pops("/qc/OTI") == [("Tcells", "/qc/OTI", "_tracked")]          # a run saved before the list
    @test pops(Any[]) == whole && pops("NONE") == whole && pops(Any["Tcells/"]) == whole
end

@testset "Chain from history — one tracking run on several pops still feeds the HMM" begin
    # the three per-pop tracking runs of TKufLV as ONE run with the multi-select picker's list
    # (prefixed refs): it derives each pop's `_tracked`, so the HMM reading them hangs off it
    proj, uids = _history_project("t" => "RFtn9f_TKufLV")
    img = init_object(proj.uid, uids["t"])
    log = read_run_log(img)
    is_trk(e) = e["fun"] == "tracking.bayesian_track_measures"
    trks = [e for e in log if is_trk(e)]
    one = deepcopy(last(trks))
    one["params"]["popsToTrack"] = sort(unique(["Tcells" * string(t["params"]["popsToTrack"]) for t in trks]))
    log = [[e for e in log if !is_trk(e)]; one]
    write(Cecelia.run_log_path(img._dir), JSON3.write(log))
    r = chain_from_history(proj, [uids["t"]])
    clu = only(f for f in r["finalOutputs"] if f["fn"] == "clustTracks.cluster")
    r = chain_from_history(proj, [uids["t"]]; keep = [clu["id"]])
    trk = only(_hnode(r, "tracking.bayesian_track_measures"))
    @test length(trk["params"]["popsToTrack"]) == 3
    hmm = only(_hnode(r, "behaviour.hmm"))
    @test _hedge(r, "gate.Tcells", trk["id"]) && _hedge(r, trk["id"], hmm["id"])
    rm(proj.root; recursive = true)
end

@testset "Chain from history — one HMM column name on two label sets is two steps" begin
    # a later HMM on Bcells reuses the name movement_3: both runs' columns are on disk, in different
    # label sets, so both replay — and clustering on Tcells stays wired to the Tcells one
    proj, uids = _history_project("t" => "RFtn9f_TKufLV")
    img = init_object(proj.uid, uids["t"])
    log = read_run_log(img)
    hmm = deepcopy(last(e for e in log if e["fun"] == "behaviour.hmm" && e["params"]["colName"] == "movement_3"))
    hmm["params"]["pops"] = ["Bcells/_tracked"]
    hmm["at"] = "2026-11-15T15:30:00"
    push!(log, hmm)
    write(Cecelia.run_log_path(img._dir), JSON3.write(log))
    r = chain_from_history(proj, [uids["t"]])
    clu = only(f for f in r["finalOutputs"] if f["fn"] == "clustTracks.cluster")
    bc = only(f for f in r["finalOutputs"] if f["fn"] == "behaviour.hmm" && f["detail"] == "movement_3")
    r = chain_from_history(proj, [uids["t"]]; keep = [clu["id"], bc["id"]])
    hmms = _hnode(r, "behaviour.hmm")
    @test length(hmms) == 2
    t_hmm = only(h for h in hmms if any(startswith("Tcells/"), h["params"]["pops"]))
    clust = only(_hnode(r, "clustTracks.cluster"))
    @test _hedge(r, t_hmm["id"], clust["id"]) && !_hedge(r, bc["id"], clust["id"])
    rm(proj.root; recursive = true)
end

@testset "Chain from history — the gate requires what any exemplar read" begin
    # one cell clustering (`clusters.immune`) on both images; the older run also read /qc/extra, the
    # newer did not. A conflict on its pops lets the user pick the older value, so the gate step must
    # ask for /qc/extra too
    proj, uids = _history_project("a" => "RFtn9f_TKufLV", "b" => "RFtn9f_TKufLV")
    for (k, at, pops) in (("a", "2026-11-15T15:00:00", ["Tcells/qc/OTI"]),
                          ("b", "2026-11-15T14:59:00", ["Tcells/qc/OTI", "Tcells/qc/extra"]))
        img = init_object(proj.uid, uids[k])
        log = read_run_log(img)
        e = deepcopy(last(e for e in log if e["fun"] == "behaviour.hmm"))
        e["fun"] = "clustPops.cluster"; e["taskId"] = "CLU$k"; e["at"] = at
        e["params"] = Dict{String,Any}("valueNameSuffix" => "immune", "popsToCluster" => pops,
                                       "clusterMeasures" => ["volume"], "resolution" => 1)
        push!(log, e)
        write(Cecelia.run_log_path(img._dir), JSON3.write(log))
    end
    r = chain_from_history(proj, [uids["a"], uids["b"]])
    @test any(c -> c["param"] == "popsToCluster", r["conflicts"])
    gate = only(n for n in r["template"]["nodes"] if n["id"] == "gate.Tcells")
    @test "/qc/extra" in split(gate["params"]["requiredPops"], ", ")
    clu = only(_hnode(r, "clustPops.cluster"))
    @test _hedge(r, "gate.Tcells", clu["id"])
    rm(proj.root; recursive = true)
end

@testset "producesColumns spells the HMM columns the readers use" begin
    for (f, prefix) in (("hmm_states", Cecelia._HMM_STATE_PREFIX), ("hmm_transitions", Cecelia._HMM_TRANS_PREFIX))
        spec = JSON3.read(read(joinpath(pkgdir(Cecelia), "src", "tasks", "behaviour", f * ".json"), String))
        col = only(p for p in spec.params if get(p, :key, "") == "colName")
        @test col.producesColumns == [prefix * "{}"]
    end
end

@testset "Chain from history — zolIMa x4E5HU: trial and error resolves to what is on disk" begin
    proj, uids = _history_project("x" => "zolIMa_x4E5HU")
    r = chain_from_history(proj, [uids["x"]])
    # ten drift runs flipping input and channel all wrote `driftCorrected`: the last done one is on disk
    drift = only(_hnode(r, "cleanupImages.driftCorrect"))
    @test drift["params"]["valueName"] == "default"
    @test drift["params"]["driftChannel"] == ["CD169-Kat"]
    # four denoise runs with model `supp` failed; the done one used supp.small
    den = only(_hnode(r, "cleanupImages.denoise"))
    @test den["params"]["model"] == "supp.small"
    seg = only(_hnode(r, "segment.coastalMeasure"))
    @test _hedge(r, drift["id"], den["id"]) && _hedge(r, den["id"], seg["id"])
    # stack-align: nothing read its output — offered as its own final output, and gone when untick'd
    sa = only(f for f in r["finalOutputs"] if f["fn"] == "cleanupImages.stackAlign")
    @test sa["output"] == "stackAligned"
    r2 = chain_from_history(proj, [uids["x"]]; keep = [seg["id"]])
    @test isempty(_hnode(r2, "cleanupImages.stackAlign")) && length(_hnode(r2, "cleanupImages.driftCorrect")) == 1
    # an import is never replayed
    @test isempty(_hnode(r, "importImages.omezarr"))
    rm(proj.root; recursive = true)
end

@testset "Chain from history — 4kS67f: two exemplars, namespaces, gates, legacy rows" begin
    proj, uids = _history_project("a" => "4kS67f_LUkCpP", "b" => "4kS67f_k3Tx90")
    r = chain_from_history(proj, [uids["a"], uids["b"]])
    @test r["valid"]
    # a set-scope run logged on both images is one step, not two, and not a conflict
    @test isempty(r["conflicts"])
    nb = only(_hnode(r, "spatialAnalysis.cellNeighbours"))
    @test nb["params"]["graphSuffix"] == "immune"
    stats = _hnode(r, "spatialAnalysis.neighbourStats")
    @test all(s -> _hedge(r, nb["id"], s["id"]), stats)
    # region clusters are named `immune` too — a different namespace, so no edge to graph readers
    regions_immune = only(n for n in _hnode(r, "clustRegions.cluster") if n["params"]["valueNameSuffix"] == "immune")
    @test !any(e -> e["from"] == regions_immune["id"], r["template"]["edges"])
    # B/qc and T/qc are read everywhere and produced by nothing
    @test r["gateSteps"] == ["gate.B", "gate.T"]
    @test all(g -> only(n for n in r["template"]["nodes"] if n["id"] == g)["params"]["requiredPops"] == "/qc",
              r["gateSteps"])
    # two region clusterings are alternatives, not a fork: keep one
    @test all(f -> !f["multi"], [f for f in r["finalOutputs"] if f["fn"] == "clustRegions.cluster"])
    # clustTracks ran before params were recorded — reported, not replayed with {}
    @test isempty(_hnode(r, "clustTracks.cluster"))
    @test any(n -> n["fn"] == "clustTracks.cluster" && occursin("params", n["why"]), r["notReplayed"])
    rm(proj.root; recursive = true)
end

@testset "Chain from history — exemplars that disagree are a conflict, not a guess" begin
    # the real UMq4v3 log, and a copy of it where the tracking miss rate was tuned differently
    proj, uids = _history_project("u" => "zolIMa_UMq4v3", "v" => "zolIMa_UMq4v3")
    v = init_object(proj.uid, uids["v"])
    log = read_run_log(v)
    for e in log
        e["fun"] == "tracking.bayesian_track_measures" && (e["params"]["segmentationMissRate"] = 0.2)
    end
    write(Cecelia.run_log_path(v._dir), JSON3.write(log))
    r = chain_from_history(proj, [uids["u"], uids["v"]])
    c = [c for c in r["conflicts"] if c["param"] == "segmentationMissRate"]
    @test length(c) == 2                                    # one per tracking step (frags, cells)
    @test Set(values(first(c)["values"])) == Set([0.1, 0.2])
    rm(proj.root; recursive = true)
end

# ── Parameter table from history (tasks/chain/history_params.jl) ──
_hprow(t, fn) = [r for r in t if r["task"] == fn]

@testset "History params table — only what differs from the spec default" begin
    proj, uids = _history_project("x" => "zolIMa_x4E5HU")
    t = history_params_table(proj, [uids["x"]])
    drift = only(_hprow(t, "cleanupImages.driftCorrect"))
    # the last done drift run; driftMaxLag 3 and driftMaxAngle 5 (spec 5.0) are defaults, so absent
    @test drift["changedFromDefault"] ==
          "driftChannel=CD169-Kat; driftPerPlane=true; driftSmoothSigma=0; driftZSmoothness=0.3"
    @test drift["images"] == "1/1" && drift["output"] == "driftCorrected" && isempty(drift["conflicts"])
    # the training step a chain would reuse is still a row: it is part of the method
    @test !isempty(_hprow(t, "opticalFlow.trainSupportDenoise"))
    rm(proj.root; recursive = true)
end

@testset "History params table — repeatable group entries against their own position's defaults" begin
    proj, uids = _history_project("u" => "zolIMa_UMq4v3")
    seg = only(_hprow(history_params_table(proj, [uids["u"]]), "segment.coastalMeasure"))
    ch = split(seg["changedFromDefault"], "; ")
    @test "models[0].seedSize=8" in ch && "models[1].seedSize=4" in ch
    # entry 1's spec seed (entryDefaults) is 0.9 — what ran — so it is not a change
    @test !any(startswith("models[1].mergeAffinityThreshold="), ch)
    @test "models[0].model=flow.small.pt" in ch
    rm(proj.root; recursive = true)
end

@testset "History params table — disagreement is a counted spread; unrecorded params say so" begin
    proj, uids = _history_project("u" => "zolIMa_UMq4v3", "v" => "zolIMa_UMq4v3")
    v = init_object(proj.uid, uids["v"])
    log = read_run_log(v)
    for e in log
        e["fun"] == "tracking.bayesian_track_measures" && (e["params"]["segmentationMissRate"] = 0.2)
    end
    write(Cecelia.run_log_path(v._dir), JSON3.write(log))
    trk = _hprow(history_params_table(proj, [uids["u"], uids["v"]]), "tracking.bayesian_track_measures")
    @test length(trk) == 2 && all(r -> r["images"] == "2/2", trk)
    @test all(r -> occursin("segmentationMissRate: ", r["conflicts"]) && occursin("0.1 (1)", r["conflicts"]) &&
                   occursin("0.2 (1)", r["conflicts"]), trk)
    @test all(r -> !occursin("segmentationMissRate", r["changedFromDefault"]), trk)

    # `overwrite` (replace a label set of the same name) is not a method: never a spread or a change
    for e in log
        e["fun"] == "tracking.bayesian_track_measures" && (e["params"]["overwrite"] = true)
    end
    write(Cecelia.run_log_path(v._dir), JSON3.write(log))
    trk = _hprow(history_params_table(proj, [uids["u"], uids["v"]]), "tracking.bayesian_track_measures")
    @test all(r -> !occursin("overwrite", r["conflicts"]) && !occursin("overwrite", r["changedFromDefault"]), trk)
    rm(proj.root; recursive = true)

    proj, uids = _history_project("a" => "4kS67f_LUkCpP", "b" => "4kS67f_k3Tx90")
    ct = only(_hprow(history_params_table(proj, [uids["a"], uids["b"]]), "clustTracks.cluster"))
    @test ct["note"] == "parameters unknown — ran before params were recorded"
    # a row names the methods the task cites, even when its params are unknown (L0, GALAXY_LESSONS_PLAN)
    @test occursin("10.1038/s41598-019-41695-z", ct["cite"])
    rm(proj.root; recursive = true)
end

@testset "History params table — an older run's popsToTrack \"NONE\" is the default []" begin
    # tracking took one pop as a string ("NONE" = the whole segmentation) before it took a list
    proj, uids = _history_project("u" => "zolIMa_UMq4v3", "v" => "zolIMa_UMq4v3")
    for (key, val) in (("u", "NONE"), ("v", String[]))
        img = init_object(proj.uid, uids[key])
        log = read_run_log(img)
        for e in log
            e["fun"] == "tracking.bayesian_track_measures" && (e["params"]["popsToTrack"] = val)
        end
        write(Cecelia.run_log_path(img._dir), JSON3.write(log))
    end
    trk = _hprow(history_params_table(proj, [uids["u"], uids["v"]]), "tracking.bayesian_track_measures")
    # one step, not one per image: the old and the new value key the step alike
    @test length(trk) == 1 && only(trk)["images"] == "2/2"
    @test all(r -> !occursin("popsToTrack", r["changedFromDefault"]) && !occursin("popsToTrack", r["conflicts"]), trk)
    r = chain_from_history(proj, [uids["u"], uids["v"]])
    @test length(_hnode(r, "tracking.bayesian_track_measures")) == 1
    @test !any(c -> c["param"] == "popsToTrack", r["conflicts"])
    rm(proj.root; recursive = true)
    # only a MULTI-select picker is read as a list (its spec default is []); a single picker keeps its
    # value — branching's `refPops` default is the string "NONE"
    lt = Cecelia._history_leaves("tracking.bayesian_track_measures")["popsToTrack"]
    lb = Cecelia._history_leaves("segment.branching")["refPops"]
    @test Cecelia._history_value("NONE", lt) == String[] && Cecelia._history_value("/qc", lt) == ["/qc"]
    @test Cecelia._history_value("NONE", lb) == "NONE"
    # board scope: "NONE" and [] both track the whole segmentation, so both ran on what is shown on it
    lv = Cecelia._history_leaves("tracking.bayesian_track_measures")
    shown = Dict("Tcells" => ["/qc"])
    on(v) = Cecelia._hp_on_shown(Dict{String,Any}("valueName" => "Tcells", "popsToTrack" => v), lv, shown)
    @test on(String[]) && on("NONE")
end

@testset "History params table — a renamed param reads under its current key (formerKeys)" begin
    # the real 4kS67f region runs were saved as `mergeUmap` (now `createUmap`, formerKeys) = true, the default
    proj, uids = _history_project("a" => "4kS67f_LUkCpP", "b" => "4kS67f_k3Tx90")
    rows = _hprow(history_params_table(proj, [uids["a"], uids["b"]]), "clustRegions.cluster")
    @test !isempty(rows)
    @test all(r -> !occursin("mergeUmap", r["changedFromDefault"]) && !occursin("createUmap", r["changedFromDefault"]), rows)
    # the chain template holds them under the current key, the one its conflicts name
    nodes = _hnode(chain_from_history(proj, [uids["a"], uids["b"]]), "clustRegions.cluster")
    @test !isempty(nodes) && all(n -> haskey(n["params"], "createUmap") && !haskey(n["params"], "mergeUmap"), nodes)
    # one image re-saved under the new key with the same value: still one param, no conflict;
    # the other set to a non-default value: reported under the current name
    a, b = init_object(proj.uid, uids["a"]), init_object(proj.uid, uids["b"])
    la, lb = read_run_log(a), read_run_log(b)
    for e in la
        e["fun"] == "clustRegions.cluster" && haskey(e["params"], "mergeUmap") &&
            (e["params"]["createUmap"] = pop!(e["params"], "mergeUmap"))
    end
    write(Cecelia.run_log_path(a._dir), JSON3.write(la))
    rows = _hprow(history_params_table(proj, [uids["a"], uids["b"]]), "clustRegions.cluster")
    @test all(r -> !occursin("Umap", r["conflicts"]) && !occursin("Umap", r["changedFromDefault"]), rows)
    # the chain built from the same history: no exemplar conflict between the two spellings either
    @test !any(c -> occursin("Umap", c["param"]), chain_from_history(proj, [uids["a"], uids["b"]])["conflicts"])
    for e in lb
        e["fun"] == "clustRegions.cluster" && haskey(e["params"], "mergeUmap") && (e["params"]["mergeUmap"] = false)
    end
    write(Cecelia.run_log_path(b._dir), JSON3.write(lb))
    # the spellings now disagree in value: one conflict, named by a key the template node holds
    r = chain_from_history(proj, [uids["a"], uids["b"]])
    cs = [c for c in r["conflicts"] if occursin("Umap", c["param"])]
    @test !isempty(cs) && all(c -> c["param"] == "createUmap", cs)
    @test all(c -> haskey(only(n for n in r["template"]["nodes"] if n["id"] == c["nodeId"])["params"], "createUmap"), cs)
    rows =_hprow(history_params_table(proj, [uids["b"]]), "clustRegions.cluster")
    @test all(r -> occursin("createUmap=false", r["changedFromDefault"]) && !occursin("mergeUmap", r["changedFromDefault"]), rows)
    rm(proj.root; recursive = true)
end

@testset "Chain from history — a renamed input picker keys one step, not two" begin
    lv = Dict{String,Cecelia._HistoryLeaf}(
        "inputName" => (; type = "valueNameSelection", ns = "", writes = false, accepts = String[], former = ["oldInput"], columns = String[], yields = "", multiple = false))
    old = Cecelia._history_inputs(Dict{String,Any}("oldInput" => "denoised"), lv)
    new = Cecelia._history_inputs(Dict{String,Any}("inputName" => "denoised"), lv)
    @test old == new == "inputName=\"denoised\""
    # both spellings saved: the current one wins (`_stored_key`'s precedence)
    @test Cecelia._history_current_params(Dict{String,Any}("oldInput" => "a", "inputName" => "b"), lv) ==
          Dict{String,Any}("inputName" => "b")
    # two former spellings saved: the first listed wins, as `_stored_key` says — not Dict order
    lv2 = Dict{String,Cecelia._HistoryLeaf}(
        "inputName" => (; type = "valueNameSelection", ns = "", writes = false, accepts = String[], former = ["older", "old"], columns = String[], yields = "", multiple = false))
    for p in (Dict{String,Any}("old" => "b", "older" => "a"), Dict{String,Any}("older" => "a", "old" => "b"))
        @test Cecelia._history_current_params(p, lv2) == Dict{String,Any}("inputName" => "a")
    end
end

@testset "Chain from history — the step label names every input the step is keyed by" begin
    # alternatives group by `_history_inputs` (input names AND populations); the label must tell two
    # such groups apart, also when the task has no population picker
    leaf(t) = (; type = t, ns = "", writes = false, accepts = String[], former = String[], columns = String[], yields = "", multiple = false)
    lv = Dict{String,Cecelia._HistoryLeaf}("valueName" => leaf("valueNameSelection"))
    a, b = Dict{String,Any}("valueName" => "Tcells"), Dict{String,Any}("valueName" => "Bcells")
    @test Cecelia._history_inputs(a, lv) != Cecelia._history_inputs(b, lv)
    @test Cecelia._history_inputs_read(a, lv) == "Tcells"
    @test Cecelia._history_inputs_read(b, lv) == "Bcells"
    # with a population picker too: same pops, different label set → different labels
    lv["pops"] = leaf("popSelection")
    a["pops"] = b["pops"] = Any["/qc/frags"]
    @test Cecelia._history_inputs_read(a, lv) == "Tcells, /qc/frags"
    @test Cecelia._history_inputs_read(b, lv) == "Bcells, /qc/frags"
    # a name its population refs repeat is still said: keyed apart from the run without it, so labelled apart
    named = Dict{String,Any}("valueName" => "Tcells", "pops" => Any["Tcells/_tracked"])
    unnamed = Dict{String,Any}("valueName" => "", "pops" => Any["Tcells/_tracked"])
    @test Cecelia._history_inputs(named, lv) != Cecelia._history_inputs(unnamed, lv)
    @test Cecelia._history_inputs_read(named, lv) == "Tcells, Tcells/_tracked"
    @test Cecelia._history_inputs_read(unnamed, lv) == "Tcells/_tracked"
    # an output name the run writes is not something it read
    lv["outName"] = merge(leaf("valueNameSelection"), (; writes = true, ns = "labels"))
    @test Cecelia._history_inputs_read(Dict{String,Any}("valueName" => "T", "outName" => "x"), lv) == "T"

    # end to end: neighbourStats on the same populations but another neighbour graph (`graphSuffix`, a
    # valueNameSelection) is its own step in the dialog — and its `inputs` (the row's label) says so
    proj, uids = _history_project("a" => "4kS67f_LUkCpP")
    img = init_object(proj.uid, uids["a"])
    log = read_run_log(img)
    ns = deepcopy(last(e for e in log if e["fun"] == "spatialAnalysis.neighbourStats"))
    ns["params"]["graphSuffix"] = "default"; ns["params"]["statsSuffix"] = "other_graph"
    ns["at"] = "2026-07-30T15:00:00"
    push!(log, ns)
    write(Cecelia.run_log_path(img._dir), JSON3.write(log))
    r = chain_from_history(proj, [uids["a"]])
    stats = [f for f in r["finalOutputs"] if f["fn"] == "spatialAnalysis.neighbourStats"]
    @test !any(f -> f["multi"], stats)
    @test length(unique(f["inputsKey"] for f in stats)) == 2
    by_key = Dict(f["inputsKey"] => f["inputs"] for f in stats)
    @test length(unique(values(by_key))) == 2
    @test sort(collect(values(by_key))) == ["default, B/qc, T/qc", "immune, B/qc, T/qc"]
    rm(proj.root; recursive = true)
end

@testset "History params table — cut to what a board shows" begin
    # a /qc/cells plot drew the /qc/cells tracking, the segmentation it sits on and the model that
    # segmented — not the /qc/frags tracking
    proj, uids = _history_project("u" => "zolIMa_UMq4v3")
    t = history_params_table(proj, [uids["u"]]; pops = ["live::Bcells/qc/cells/_tracked"])
    @test sort([r["task"] for r in t]) ==
          ["opticalFlow.train", "segment.coastalMeasure", "tracking.bayesian_track_measures"]
    trk = only(_hprow(t, "tracking.bayesian_track_measures"))
    @test occursin("popsToTrack=/qc/cells", trk["changedFromDefault"])
    # the segmentation (and its model) made the cells; tracking ran on them
    @test trk["relation"] == "ran on" && only(_hprow(t, "segment.coastalMeasure"))["relation"] == "made" &&
          only(_hprow(t, "opticalFlow.train"))["relation"] == "made"
    @test all(r -> r["relation"] == "", history_params_table(proj, [uids["u"]]))
    # a segmentation QC plot draws the objects: what ran on them since is not part of it
    @test sort([r["task"] for r in history_params_table(proj, [uids["u"]]; pops = ["labels::Bcells/labels"])]) ==
          ["opticalFlow.train", "segment.coastalMeasure"]
    # the label set's root population: every tracking on it
    @test length(_hprow(history_params_table(proj, [uids["u"]]; pops = ["live::Bcells/"]),
                        "tracking.bayesian_track_measures")) == 2
    # a Region edge run writes its columns onto the cells it outlines, so it ran on them, as tracking
    # does — not a separate result (`_HP_RUN_NS`) that counts only when shown; one on /qc/frags is not
    img = init_object(proj.uid, uids["u"])
    log = read_run_log(img)
    edge(pops, name) = Dict{String,Any}("fun" => "spatialAnalysis.regionEdge", "at" => "2026-12-01T10:00:00",
        "params" => Dict{String,Any}("valueName" => "Bcells", "regionPops" => Any[pops], "edgeName" => name,
                                     "closeRadius" => 75.0, "fillHoles" => "auto"))
    push!(log, edge("/qc/cells", "cellsEdge"), edge("/qc/frags", "fragsEdge"))
    write(Cecelia.run_log_path(img._dir), JSON3.write(log))
    re = _hprow(history_params_table(proj, [uids["u"]]; pops = ["live::Bcells/qc/cells/_tracked"]),
                "spatialAnalysis.regionEdge")
    @test length(re) == 1 && only(re)["relation"] == "ran on" && occursin("cellsEdge", only(re)["changedFromDefault"])
    rm(proj.root; recursive = true)

    # the segmentation walks back through denoise (and its training) and drift; stack-align fed nothing
    proj, uids = _history_project("x" => "zolIMa_x4E5HU")
    t = history_params_table(proj, [uids["x"]]; pops = ["labels::flowTom/labels"])
    @test sort([r["task"] for r in t]) == ["cleanupImages.denoise", "cleanupImages.driftCorrect",
                                           "opticalFlow.trainSupportDenoise", "segment.coastalMeasure"]
    @test isempty(history_params_table(proj, [uids["x"]]; pops = String[]))
    # every version on the way was written by a recorded step, so no gap rows
    @test !any(r -> isempty(r["task"]), t)
    # one that wasn't: segmentation read a version whose writer is not in the log
    v = init_object(proj.uid, uids["x"])
    log = [e for e in read_run_log(v) if e["fun"] != "cleanupImages.denoise"]
    write(Cecelia.run_log_path(v._dir), JSON3.write(log))
    t = history_params_table(proj, [uids["x"]]; pops = ["labels::flowTom/labels"])
    @test any(r -> r["step"] == "image version denoised" && startswith(r["note"], "no recorded run"), t)
    rm(proj.root; recursive = true)

    # a region population is a filter on one run's column: that run, not the other region run
    proj, uids = _history_project("a" => "4kS67f_LUkCpP")
    img = init_object(proj.uid, uids["a"])
    mkpath(Cecelia.gating_dir(img._dir))
    cp(normpath(joinpath(@__DIR__, "..", "..", "..", "test-data", "run-logs", "4kS67f_LUkCpP_B__region.json")),
       gating_path(img._dir, "B"; pop_type = "region"))
    reg(t) = [r["output"] for r in _hprow(t, "clustRegions.cluster")]
    @test reg(history_params_table(proj, [uids["a"]]; pops = ["region::B/Population 1"])) == ["default"]
    # a board's cluster panels name their run directly
    @test reg(history_params_table(proj, [uids["a"]]; pops = String[], cluster_runs = ["region:immune"])) == ["immune"]
    # a run the board draws that nothing recorded made is a row saying so, beside that task's
    # unrecorded runs — never silently left out
    t = history_params_table(proj, [uids["a"]]; pops = ["live::B/qc/_tracked"], cluster_runs = ["trackclust:movement"])
    gap = only(r for r in t if r["step"] == "clusters.movement")
    @test startswith(gap["note"], "no recorded run made this")
    @test only(_hprow(t, "clustTracks.cluster"))["note"] == "parameters unknown — ran before params were recorded"
    @test any(r -> r["step"] == "label set B", t)          # this log holds no segmentation of B
    rm(proj.root; recursive = true)
end

@testset "History scope — a cluster pop names its run on a borrowing segmentation, any condition" begin
    td = mktempdir()
    lpdir = joinpath(td, "labelProps"); mkpath(lpdir)
    # B & T were clustered together ("movement"); the named pops were authored under B only
    for vn in ("B", "T")
        open(joinpath(lpdir, "$(vn)__tracks.clustfeatures.json"), "w") do f
            JSON3.write(f, Dict("movement" => Dict("features" => ["live.track.speed"], "partOf" => ["u1"])))
        end
    end
    bm = PopulationTree(pop_type = "trackclust", value_name = "B")
    add_pop!(bm, "Directed"; filter_measure = "clusters.movement", filter_fun = "in", filter_values = [3])
    # a compound filter whose cluster condition is not the first
    add_pop!(bm, "FastScan"; filter_conditions = [
        Dict("measure" => "live.track.speed", "fun" => "gt", "values" => 2),
        Dict("measure" => "clusters.movement", "fun" => "in", "values" => [0])])
    save_pop_tree!(bm, td)
    img = CciaImage(; dir = td)
    img.label_props = Dict("B" => "B.h5ad", "T" => "T.h5ad", "_active" => "B")
    runs(keys) = Cecelia._hp_pop_cluster_runs!(Set{Tuple{String,String,String}}(), img,
                                              [Cecelia._parse_tkey(k) for k in keys])
    want = Set([("clusters", "movement", "clustTracks.")])
    @test runs(["trackclust::B/Directed"]) == want
    # T has no sidecar of its own: it borrows B's map, and the run that made its pop is still named
    @test runs(["trackclust::T/Directed"]) == want
    @test runs(["trackclust::B/FastScan"]) == want
    @test runs(["trackclust::T/FastScan"]) == want
    # the lookup is read-only: a legacy sidecar (no uids) is not rewritten by asking it which run
    path = gating_path(td, "B"; pop_type = "trackclust")
    strip_uids(x) = x isa AbstractDict ? Dict{String,Any}(String(k) => strip_uids(v) for (k, v) in x if String(k) != "uid") :
                    x isa AbstractVector ? Any[strip_uids(v) for v in x] : x
    legacy = JSON3.write(strip_uids(JSON3.read(read(path, String), Dict{String,Any})))
    write(path, legacy)
    @test runs(["trackclust::B/Directed", "trackclust::T/FastScan"]) == want
    @test read(path, String) == legacy
    # a pop on a run only B was in is not lent to T, so T's history never names that run
    open(joinpath(lpdir, "B__tracks.clustfeatures.json"), "w") do f
        JSON3.write(f, Dict(s => Dict("features" => ["live.track.speed"], "partOf" => ["u1"]) for s in ("movement", "other")))
    end
    add_pop!(bm, "OtherFast"; filter_conditions = [
        Dict("measure" => "live.track.speed", "fun" => "gt", "values" => 2),
        Dict("measure" => "clusters.other", "fun" => "in", "values" => [1])])
    save_pop_tree!(bm, td)
    @test runs(["trackclust::B/OtherFast"]) == Set([("clusters", "other", "clustTracks.")])
    @test isempty(runs(["trackclust::T/OtherFast"]))      # T was not in "other": no run named for it
    @test runs(["trackclust::T/OtherFast", "trackclust::T/Directed"]) == want   # T's other pops still do
    rm(td; recursive = true)
end

# ── Board export provenance (analysis_export_provenance.jl) ──
@testset "Board export provenance — runs carry their task ids, populations their gate files" begin
    proj, uids = _history_project("u" => "zolIMa_UMq4v3")
    img = init_object(proj.uid, uids["u"])
    log = read_run_log(img)
    for (i, e) in enumerate(log)
        e["taskId"] = "task-$i"
    end
    write(Cecelia.run_log_path(img._dir), JSON3.write(log))
    pops = ["live::Bcells/qc/cells/_tracked"]
    # the parameter table names the run behind each row
    trk = only(_hprow(history_params_table(proj, [uids["u"]]; pops), "tracking.bayesian_track_measures"))
    want = [e["taskId"] for e in log if e["fun"] == "tracking.bayesian_track_measures" &&
            get(e["params"], "popsToTrack", "") == "/qc/cells" && get(e, "status", "done") == "done"]
    @test trk["taskIds"] == [want[end]]
    # no gate file yet: the population is named, with nothing to point at
    rec = board_export_provenance(proj, [uids["u"]]; pops)
    @test rec["project"]["uid"] == proj.uid && rec["images"][1]["uid"] == uids["u"]
    @test rec["ceceliaVersion"] == cecelia_version()
    p = only(rec["populations"])
    @test p["valueName"] == "Bcells" && p["pop"] == "/qc/cells/_tracked" && isempty(p["gateFiles"])
    @test only(r for r in rec["runs"] if r["task"] == "tracking.bayesian_track_measures")["taskIds"] == [want[end]]
    # a `live` population is defined by the flow gating sidecar — project-relative, forward slashes
    gp = Cecelia.gating_path(img._dir, "Bcells"; pop_type = "live")
    mkpath(dirname(gp)); write(gp, "{}")
    g = only(only(board_export_provenance(proj, [uids["u"]]; pops)["populations"])["gateFiles"])
    @test !isabspath(g) && !occursin('\\', g) && endswith(g, "gating/Bcells.json")
    @test isfile(joinpath(proj.root, g))
    # a segmentation QC key draws the objects: no gate behind it
    @test isempty(only(board_export_provenance(proj, [uids["u"]]; pops = ["labels::Bcells/labels"])["populations"])["gateFiles"])
    rm(proj.root; recursive = true)
end

# A cluster population on a segmentation that borrows its map (T, no sidecar of its own, co-clustered
# with B) is defined by B's sidecar — the export names that file (`pop_tree_sidecar`), never nothing.
@testset "Board export provenance — a borrowing segmentation's population names the lender's gate file" begin
    proj, uids = _history_project("u" => "zolIMa_UMq4v3")
    img = init_object(proj.uid, uids["u"])
    img.label_props = Dict{String,Any}("B" => "B.h5ad", "T" => "T.h5ad", "_active" => "B"); save!(img)
    for vn in ("B", "T")
        tp = Cecelia.img_track_props_path(img, vn); mkpath(dirname(tp))
        Cecelia._write_clust_features!(tp, "movement", ["live.track.speed"], [img.uid];
                                       at = "2026-11-16T10:00:00.000")   # ONE run: the same `at` on both tables
    end
    bm = PopulationTree(pop_type = "trackclust", value_name = "B")
    add_pop!(bm, "Directed"; filter_measure = "clusters.movement", filter_fun = "in", filter_values = [3])
    save_pop_tree!(bm, img._dir)
    files(k) = only(board_export_provenance(proj, [uids["u"]]; pops = [k])["populations"])["gateFiles"]
    @test only(files("trackclust::B/Directed")) == only(files("trackclust::T/Directed"))
    @test endswith(only(files("trackclust::T/Directed")), "gating/B__trackclust.json")
    rm(proj.root; recursive = true)
end

# HMM movement_5 ran on both images: on the three tracked T cell pops the clustering's movement_3 also
# read, and then, last, on one image's OTI alone. The older image's run makes it a sweep version moved past
function _hmm_m5_on_oti!(proj, uid)
    img = init_object(proj.uid, uid)
    log = read_run_log(img)
    e = only(e for e in log if e["fun"] == "behaviour.hmm" && e["params"]["colName"] == "movement_5")
    e["params"]["pops"] = ["Tcells/qc/OTI/_tracked"]
    e["at"] = "2026-11-20T10:00:00"
    write(Cecelia.run_log_path(img._dir), JSON3.write(log))
end

@testset "Chain from history — a sweep version is moved past when any image ran it beside the one read" begin
    proj, uids = _history_project("a" => "RFtn9f_TKufLV", "b" => "RFtn9f_TKufLV")
    _hmm_m5_on_oti!(proj, uids["a"])
    r = chain_from_history(proj, [uids["a"], uids["b"]])
    m5 = only(f for f in r["finalOutputs"] if f["fn"] == "behaviour.hmm" && f["detail"] == "movement_5")
    @test m5["siblingRead"]
    @test any(c -> c["nodeId"] == m5["id"] && c["param"] == "pops", r["conflicts"])
    rm(proj.root; recursive = true)
end
