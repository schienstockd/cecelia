# ── Run log follow-ups: re-measure `replaces`, a format number, custom weights, the raw source check ──
# docs/SCHEDULER.md → *The durable half*; app/src/run_log.jl → *Format* / *What it read*.
# Reuses `_rl_prov_fixture` / `_rl_find` from run_log_provenance.jl (included before this file).

@testset "Re-measuring a label set records what it replaced, and stales what read the old measures" begin
    have_fixture(fixture_path("testpr")) || return @test_skip "testpr fixture missing"
    dir = _rl_prov_fixture()
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    zarr = get!(Cecelia.cecelia_conf(), "zarr", Dict{String,Any}())
    had_kpv = haskey(zarr, "keepPreviousVersion"); old_kpv = get(zarr, "keepPreviousVersion", nothing)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir   # in memory only — never set_projects_dir
        zarr["keepPreviousVersion"] = false
        img = init_object("testpr", "KDIeEm")
        n = Ref(0)
        function run!(fn, p)
            tid = "rm$(n[] += 1)"
            pv = run_provenance(fn, img, p)
            Cecelia.open_run_log!(img, fn, string(get(p, "valueName", "")), p; task_id = tid,
                                  inputs = pv.inputs, replaces = pv.replaces)
            close_run_log!(img, tid, "done")
            tid
        end
        mp = Dict{String,Any}("outputValueName" => "B", "intensityValueName" => "default")

        # measureLabels writes INTO the label set it reads — named, so its params bank per label set
        @test Cecelia.task_params_name("segment.measureLabels", mp) == "B"
        @test Cecelia.task_writes_into_key("segment.measureLabels") == "outputValueName"
        # a composite resolves the key's namespace through the step that declares it
        @test Cecelia.task_writes_into_key("tracking.bayesian_track_measures") == "valueName"
        lv = Cecelia._history_leaves("tracking.bayesian_track_measures")
        @test Cecelia._run_output_identity("tracking.bayesian_track_measures",
                                           Dict{String,Any}("valueName" => "B"), lv) == ("B", "labels", true)

        seg = run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "default", "outputValueName" => "B"))
        # the re-measure replaces the measures the segment + measure run made (they share measureLabels)
        r = run_replaces("segment.measureLabels", img, mp)
        @test r !== nothing && r["name"] == "B" && r["ns"] == "labels" && r["taskId"] == seg
        m1 = run!("segment.measureLabels", mp)
        @test _rl_find(img, m1)["replaces"]["taskId"] == seg
        @test run_replaces("segment.measureLabels", img, mp)["taskId"] == m1     # the next names this one
        # …and tracking still replaces only an earlier tracking, never a measure or the segmentation
        @test run_replaces("tracking.bayesian_tracking", img, Dict{String,Any}("valueName" => "B")) === nothing

        # a run that read the label set by name is stale after a re-measure (its output `br` is on the
        # image). Conservative: the record names a label set, not its pixels vs its measures, so a reader
        # of the pixels only (branching) is flagged too — docs/SCHEDULER.md → *What is stale downstream*.
        commit_state!(img) do raw
            l = Dict{String,Any}(String(k) => v for (k, v) in raw["labels"])
            l["br"] = ["br.zarr"]; raw["labels"] = l
        end
        img = init_object("testpr", "KDIeEm")
        br = run!("segment.branching", Dict{String,Any}("valueName" => "B", "outputValueName" => "br"))
        @test isempty(stale_outputs_for(img).stale)
        m2 = run!("segment.measureLabels", mp)
        s = only(filter(d -> d["name"] == "br", stale_outputs_for(img).stale))
        @test s["run"]["taskId"] == br && only(s["because"])["replacedBy"]["taskId"] == m2

        # stale tracks are not hidden by a later re-measure: tracks and measures are separate outputs
        Cecelia.cecelia_conf()["dirs"]["projects"] = _rl_prov_fixture()
        img = init_object("testpr", "KDIeEm")
        run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "default", "outputValueName" => "B"))
        trk = run!("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B"))
        run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "default", "outputValueName" => "B"))
        tracks_stale() = any(d -> d["name"] == "B" && get(d, "into", false) && d["run"]["taskId"] == trk,
                             stale_outputs_for(img).stale)
        @test tracks_stale()
        run!("segment.measureLabels", mp)
        @test tracks_stale()

        # CURRENT tracks go stale when the label set is re-measured: tracking read the measured
        # centroids, and a plain re-measure rebuilds the table without the track columns. Only a
        # write-into that shares a step with the reader (a re-track) is skipped as "its own kind".
        Cecelia.cecelia_conf()["dirs"]["projects"] = _rl_prov_fixture()
        img = init_object("testpr", "KDIeEm")
        run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "default", "outputValueName" => "B"))
        run!("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B"))
        trk2 =run!("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B"))
        @test isempty(stale_outputs_for(img).stale)            # a re-track still does not stale the last
        rm3 = run!("segment.measureLabels", mp)
        s = only(filter(d -> d["name"] == "B" && get(d, "into", false) &&
                             d["run"]["taskId"] == trk2, stale_outputs_for(img).stale))
        @test only(s["because"])["replacedBy"]["taskId"] == rm3
        # the re-measure itself is clean: it read the segmentation's labels, not the tracks before it
        @test !any(d -> d["run"]["taskId"] == rm3, stale_outputs_for(img).stale)
        # …and a re-track after it leaves both current: it adds track columns, the measures stand
        trk3 = run!("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B"))
        @test isempty(stale_outputs_for(img).stale)
        @test !any(d -> d["run"]["taskId"] in (rm3, trk3), stale_outputs_for(img).unknown)
        # a second re-measure (its `replaces` names the first, not the segmentation) still stales tracks
        rm4 = run!("segment.measureLabels", mp)
        s = only(filter(d -> d["run"]["taskId"] == trk3, stale_outputs_for(img).stale))
        @test only(s["because"])["replacedBy"]["taskId"] == rm4

        # …but a write-into a later run SUPERSEDED (it shares a step) is no longer current: a lone
        # re-measure is replaced by the next segment + measure, a track correction by the next re-track
        Cecelia.cecelia_conf()["dirs"]["projects"] = _rl_prov_fixture()
        img = init_object("testpr", "KDIeEm")
        tp = Dict{String,Any}("valueName" => "B")
        run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "default", "outputValueName" => "B"))
        run!("tracking.bayesian_track_measures", tp)
        run!("tracking.correct_measures", tp)
        m = run!("segment.measureLabels", mp)
        run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "default", "outputValueName" => "B"))
        run!("tracking.bayesian_track_measures", tp)
        @test isempty(stale_outputs_for(img).stale)

        # A label correction that rewrote no pixel (`segment.correct` → "unchanged") left the labels and
        # the h5ad byte-identical: it is logged `unchanged` with no `replaces`, so the tracks stay current
        # and the next correction's `replaces` names the run that really made the measures.
        Cecelia.cecelia_conf()["dirs"]["projects"] = _rl_prov_fixture()
        img = init_object("testpr", "KDIeEm")
        seg = run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "default", "outputValueName" => "B"))
        trk = run!("tracking.bayesian_tracking", tp)
        cp  = Dict{String,Any}("valueName" => "B", "outputValueName" => "B")   # as a chain or the REPL names it
        pv  = run_provenance("segment.correct_measures", img, cp)
        @test pv.replaces !== nothing && pv.replaces["taskId"] == seg      # stamped at open, as for any run
        Cecelia.open_run_log!(img, "segment.correct_measures", "B", cp; task_id = "noop",
                              inputs = pv.inputs, replaces = pv.replaces)
        close_run_log!(img, "noop", "done"; unchanged = true)
        e = _rl_find(img, "noop")
        @test e["unchanged"] === true && !haskey(e, "replaces")
        @test isempty(stale_outputs_for(img).stale)
        @test !any(d -> d["run"]["taskId"] == trk, stale_outputs_for(img).unknown)
        @test run_replaces("segment.correct_measures", img, cp)["taskId"] == seg
        # …while a correction that did change pixels still stales them
        fix = run!("segment.correct_measures", cp)
        s = only(filter(d -> d["run"]["taskId"] == trk, stale_outputs_for(img).stale))
        @test only(s["because"])["replacedBy"]["taskId"] == fix

        # A write-into is not the MAKER of what a later whole-segmentation track run read, even one that
        # rebuilt the table. A re-measure stale on its own intensity image stays flagged, but tracks
        # made after it read clean — they link on label-geometry centroids, not intensities.
        add_br!(img) = commit_state!(img) do raw
            l = Dict{String,Any}(String(k) => v for (k, v) in raw["labels"])
            l["br"] = ["br.zarr"]; raw["labels"] = l
        end
        Cecelia.cecelia_conf()["dirs"]["projects"] = _rl_prov_fixture()
        img = init_object("testpr", "KDIeEm")   # MAINT-EXEMPT: run-log records only; no data property is read
        add_br!(img); img = init_object("testpr", "KDIeEm")
        run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "default", "outputValueName" => "B"))
        rm = run!("segment.measureLabels", Dict{String,Any}("outputValueName" => "B", "intensityValueName" => "smoothed"))
        trk = run!("tracking.bayesian_tracking", tp)
        # a plain reader of B after the track run reads the re-measure's columns too
        br = run!("segment.branching", Dict{String,Any}("valueName" => "B", "outputValueName" => "br"))
        @test isempty(stale_outputs_for(img).stale)
        sm = run!("cleanupImages.smooth", Dict{String,Any}("valueName" => "default"))      # replaces `smoothed`
        st = stale_outputs_for(img)
        s = only(filter(d -> d["run"]["taskId"] == rm, st.stale))
        @test only(s["because"])["replacedBy"]["taskId"] == sm
        @test !any(d -> d["run"]["taskId"] == trk, st.stale)
        @test !any(d -> d["run"]["taskId"] == trk, st.unknown)
        s = only(filter(d -> d["name"] == "br", st.stale))
        @test s["run"]["taskId"] == br && first(s["because"])["madeBy"]["taskId"] == rm
        @test last(s["because"])["replacedBy"]["taskId"] == sm
        # tracking limited to a population gated on B reads B's table: its cells were picked by gates on
        # the intensities the re-measure took from the replaced `smoothed`
        gtrk = run!("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B", "popsToTrack" => ["/qc"]))
        s = only(filter(d -> d["run"]["taskId"] == gtrk, stale_outputs_for(img).stale))
        @test first(s["because"])["madeBy"]["taskId"] == rm
        @test last(s["because"])["replacedBy"]["taskId"] == sm
        # a re-measure after the tracks rebuilt the table: the plain reader's maker stops there
        Cecelia.cecelia_conf()["dirs"]["projects"] = _rl_prov_fixture()
        img = init_object("testpr", "KDIeEm")   # MAINT-EXEMPT: run-log records only; no data property is read
        add_br!(img); img = init_object("testpr", "KDIeEm")
        run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "default", "outputValueName" => "B"))
        run!("segment.measureLabels", Dict{String,Any}("outputValueName" => "B", "intensityValueName" => "smoothed"))
        run!("tracking.bayesian_tracking", tp)
        run!("segment.measureLabels", mp)
        run!("segment.branching", Dict{String,Any}("valueName" => "B", "outputValueName" => "br"))
        run!("cleanupImages.smooth", Dict{String,Any}("valueName" => "default"))
        @test !any(d -> d["name"] == "br", stale_outputs_for(img).stale)

        # A bare label correction (no measures) rewrites B's pixels in place: it records a `replaces` of
        # B, so a reader of the pixels (branching) is flagged — but no track run is: the h5ad and the
        # centroids the tracks linked on are unchanged, and the next re-measure stales the tracks.
        Cecelia.cecelia_conf()["dirs"]["projects"] = _rl_prov_fixture()
        img = init_object("testpr", "KDIeEm")   # MAINT-EXEMPT: run-log records only; no data property is read
        add_br!(img); img = init_object("testpr", "KDIeEm")
        seg = run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "default", "outputValueName" => "B"))
        trk = run!("tracking.bayesian_tracking", tp)
        br = run!("segment.branching", Dict{String,Any}("valueName" => "B", "outputValueName" => "br"))
        r = run_replaces("segment.correct", img, Dict{String,Any}("valueName" => "B"))
        @test r !== nothing && r["name"] == "B" && r["ns"] == "labels" && r["taskId"] == seg
        cor = run!("segment.correct", Dict{String,Any}("valueName" => "B"))
        st = stale_outputs_for(img)
        s = only(st.stale)
        @test s["name"] == "br" && s["run"]["taskId"] == br && only(s["because"])["replacedBy"]["taskId"] == cor
        @test !any(d -> d["run"]["taskId"] == trk, st.unknown)
        # a branching run after the correction read the corrected pixels
        run!("segment.branching", Dict{String,Any}("valueName" => "B", "outputValueName" => "br"))
        @test isempty(stale_outputs_for(img).stale)
        rm = run!("segment.measureLabels", mp)
        s = only(filter(d -> d["run"]["taskId"] == trk, stale_outputs_for(img).stale))
        @test only(s["because"])["replacedBy"]["taskId"] == rm
        # a correction that rewrote no pixel is logged `unchanged`, which drops its `replaces`
        Cecelia.open_run_log!(img, "segment.correct", "B", Dict{String,Any}("valueName" => "B");
                              task_id = "noop2", replaces = r)
        close_run_log!(img, "noop2", "done"; unchanged = true)
        @test !haskey(_rl_find(img, "noop2"), "replaces")
        # *Update measures* rewrites the pixels and measures them again: tracks linked before it are stale
        trk = run!("tracking.bayesian_tracking", tp)
        @test !any(d -> d["run"]["taskId"] == trk, stale_outputs_for(img).stale)
        upd = run!("segment.update_measures", Dict{String,Any}("valueName" => "B", "intensityValueName" => "default"))
        s = only(filter(d -> d["run"]["taskId"] == trk, stale_outputs_for(img).stale))
        @test only(s["because"])["replacedBy"]["taskId"] == upd
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        had_kpv ? (zarr["keepPreviousVersion"] = old_kpv) : delete!(zarr, "keepPreviousVersion")
    end
end

@testset "Run-log entries carry a format number; an entry without one reads as format 0" begin
    proj = create_project!(name = "runlog-format-$(rand(1000:9999))")
    img  = add_image!(add_set!(proj; name = "s"); name = "img")
    Cecelia.open_run_log!(img, "segment.cellpose", "B", Dict{String,Any}(); task_id = "f1")
    close_run_log!(img, "f1", "done")
    close_run_log!(img, "f2", "failed"; fun_name = "segment.cellpose")    # nothing to patch → appended
    Cecelia.skip_run_log!(img, "segment.cellpose", "excluded"; task_id = "f3")
    append_run_log!(img, "segment.cellpose", "B", "done", Dict{String,Any}())
    es = read_run_log(img)
    @test length(es) == 4
    @test all(e -> e["format"] == Cecelia.RUN_LOG_FORMAT, es)
    @test all(e -> run_entry_format(e) == Cecelia.RUN_LOG_FORMAT, es)
    @test run_entry_format(Dict{String,Any}("fun" => "x", "status" => "done")) == 0   # legacy
    @test run_entry_format(JSON3.read("""{"format": 1}""")) == 1                   # JSON3 Symbol keys
end

@testset "A hand check stamps the newest done run of a function, and comes off again" begin
    proj = create_project!(name = "runlog-check-$(rand(1000:9999))")
    img  = add_image!(add_set!(proj; name = "s"); name = "img")
    @test !set_hand_check!(img, "tracking.bayesian_tracking"; by = "P")           # nothing ran yet
    for (tid, st) in (("h1", "done"), ("h2", "done"), ("h3", "failed"))
        Cecelia.open_run_log!(img, "tracking.bayesian_tracking", "B", Dict{String,Any}(); task_id = tid)
        close_run_log!(img, tid, st)
    end
    Cecelia.open_run_log!(img, "segment.cellpose", "B", Dict{String,Any}(); task_id = "h4")
    close_run_log!(img, "h4", "done")
    @test set_hand_check!(img, "tracking.bayesian_tracking"; by = "P", at = "2026-12-04T11:05:00")
    es = Dict(e["taskId"] => e for e in read_run_log(img))
    @test es["h2"]["handChecked"]["by"] == "P" && es["h2"]["handChecked"]["at"] == "2026-12-04T11:05:00"
    @test !haskey(es["h1"], "handChecked") && !haskey(es["h3"], "handChecked")   # older done; failed is no result
    @test !haskey(es["h4"], "handChecked")                                        # another function
    @test set_hand_check!(img, "tracking.bayesian_tracking"; by = "P", checked = false)
    @test !any(e -> haskey(e, "handChecked"), read_run_log(img))
    # a picked run: the older output, not the newest
    @test set_hand_check!(img, "tracking.bayesian_tracking"; by = "P", task_id = "h1")
    es = Dict(e["taskId"] => e for e in read_run_log(img))
    @test haskey(es["h1"], "handChecked") && !haskey(es["h2"], "handChecked")
    @test !set_hand_check!(img, "tracking.bayesian_tracking"; by = "P", task_id = "h3")   # failed: no result
    @test !set_hand_check!(img, "tracking.bayesian_tracking"; by = "P", task_id = "h4")   # another function's run
    # an entry logged before runs carried a taskId is picked by its start; one that has a taskId never is
    @test set_hand_check!(img, "tracking.bayesian_tracking"; by = "P", checked = false, task_id = "h1")
    Cecelia._update_run_log!(img) do entries
        map(entries) do e
            d = Dict{String,Any}(String(k) => v for (k, v) in pairs(e))
            tid = get(d, "taskId", "")
            tid == "h1" && (delete!(d, "taskId"); d["at"] = "2026-01-01T00:00:00")
            tid == "h2" && (d["at"] = "2026-01-01T00:00:00")
            d
        end
    end
    @test set_hand_check!(img, "tracking.bayesian_tracking"; by = "P", run_at = "2026-01-01T00:00:00")
    stamped = filter(e -> haskey(e, "handChecked"), read_run_log(img))
    @test length(stamped) == 1 && !haskey(only(stamped), "taskId")                # the legacy one, not h2
end

@testset "Custom segmentation weights are fingerprinted into the run env; built-ins are not" begin
    d = mktempdir()
    w = joinpath(d, "my_model")
    write(w, rand(UInt8, 4096))
    env = Cecelia.segment_model_weights_env(Dict{String,Any}(
        "1" => Dict{String,Any}("model" => w), "2" => Dict{String,Any}("model" => "cpsam")))
    fp = only(env["modelWeights"])
    @test fp == Cecelia.source_fingerprint(w)                  # the same fingerprint the import banks — not a new hash
    @test fp["path"] == w && fp["size"] == 4096
    @test isempty(Cecelia.segment_model_weights_env(Dict{String,Any}("1" => Dict{String,Any}("model" => "cpsam"))))
    @test isempty(Cecelia.segment_model_weights_env(Dict{String,Any}("1" => Dict{String,Any}("model" => joinpath(d, "gone")))))
    # both segmenters stamp it into the runEnv they hand back
    for f in ("cellpose.jl", "coastal.jl")
        @test occursin("segment_model_weights_env(models_converted)",
                       read(joinpath(pkgdir(Cecelia), "src", "tasks", "segment", f), String))
    end
    # a composite's result carries its steps' runEnv (the scheduler reads the env off the LAST step's
    # result, so a segment + measure run otherwise recorded none of its segmenter's)
    r = Cecelia._with_steps_run_env(Dict{String,Any}("valueName" => "B"), Dict{String,Any}("device" => "cuda"))
    @test r["valueName"] == "B" && run_env_of(r) == Dict{String,Any}("device" => "cuda")
    @test Cecelia._with_steps_run_env(nothing, Dict{String,Any}("device" => "cuda")) === nothing
    @test Cecelia._with_steps_run_env(Dict{String,Any}("a" => 1), Dict{String,Any}()) == Dict{String,Any}("a" => 1)
end

@testset "Raw source check: re-fingerprints at ori_path and warns when it changed or is gone" begin
    # pure rules
    rec = Dict{String,Any}("path" => "/x", "size" => 10, "sample" => "ab", "mtime" => "t0")
    @test isempty(Cecelia.source_fingerprint_findings(Dict{String,Any}(), Dict{String,Any}()))      # nothing recorded
    @test isempty(Cecelia.source_fingerprint_findings(rec, merge(rec, Dict("mtime" => "t1"))))        # a copy: same file
    f = only(Cecelia.source_fingerprint_findings(rec, merge(rec, Dict("sample" => "cd"))))
    @test f["code"] == "source.changed" && f["level"] == "warn" && f["detail"]["differs"] == ["sample"]
    f = only(Cecelia.source_fingerprint_findings(rec, Dict{String,Any}()))
    @test f["code"] == "source.missing" && f["level"] == "info"
    withc(c) = merge(rec, Dict{String,Any}("companions" => Dict{String,Any}("count" => c, "bytes" => 5)))
    @test only(Cecelia.source_fingerprint_findings(withc(2), withc(3)))["detail"]["differs"] == ["companions"]

    # through `resync_ome_meta!` on a real image (no zarr store: resync is a no-op, the check still runs)
    d = mktempdir()
    src = joinpath(d, "raw.tif")
    write(src, rand(UInt8, 3000))
    proj = create_project!(name = "src-qc-$(rand(1000:9999))")
    img  = add_image!(add_set!(proj; name = "s"); name = "img", meta = Dict{String,Any}(
        "ori_path" => src, "oriFingerprint" => Cecelia.import_source_fingerprint(src)))
    qcp() = qc_path(img, Cecelia.SOURCE_QC_FUN)
    codes() = [String(f[:code]) for f in read_qc(img, Cecelia.SOURCE_QC_FUN)[:findings]]
    resync_ome_meta!(init_object(proj.uid, img.uid))
    @test !isfile(qcp())                                   # unchanged: no doc, not an empty placeholder
    write(src, rand(UInt8, 3000))                          # same size, different bytes
    resync_ome_meta!(init_object(proj.uid, img.uid))
    @test codes() == ["source.changed"]
    rm(src)
    resync_ome_meta!(init_object(proj.uid, img.uid))
    @test codes() == ["source.missing"]
    write(src, rand(UInt8, 10))                            # a new file, recorded as the source (a re-import)
    commit_state!(init_object(proj.uid, img.uid)) do raw
        m = Dict{String,Any}(String(k) => v for (k, v) in raw["meta"])
        m["oriFingerprint"] = Cecelia.import_source_fingerprint(src)
        raw["meta"] = m
    end
    resync_ome_meta!(init_object(proj.uid, img.uid))
    @test isempty(codes())                                 # a matching file clears the earlier finding
    # an image imported before fingerprints were recorded gets no check at all
    bare = add_image!(add_set!(proj; name = "s2"); name = "bare", meta = Dict{String,Any}("ori_path" => src))
    @test Cecelia.write_source_qc!(bare) === nothing
end

# A result whose gate moved is stale, and the own-gate guard (`run_pop_reads(img; current = true)`)
# stops guarding a gate whose readers are all out of step: a re-measure under gated tracking, or the
# gate itself moved since. The plain `run_pop_reads` still lists every reader (rename-following needs it).
@testset "A moved gate stales what read it; the edit guard counts only results still in step" begin
    have_fixture(fixture_path("testpr")) || return @test_skip "testpr fixture missing"   # MAINT-EXEMPT: run-log records only; no data property is read
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = _rl_prov_fixture()   # in memory only — never set_projects_dir
        img = init_object("testpr", "KDIeEm")   # MAINT-EXEMPT: run-log records only; no data property is read
        n = Ref(0)
        function run!(fn, p)
            tid = "mg$(n[] += 1)"
            pv = run_provenance(fn, img, p)
            Cecelia.open_run_log!(img, fn, string(get(p, "valueName", "")), p; task_id = tid,
                                  inputs = pv.inputs, replaces = pv.replaces, gates = pv.gates)
            close_run_log!(img, tid, "done")
            tid
        end
        m = PopulationTree(pop_type = "flow", value_name = "B")
        add_pop!(m, "qc"; parent = ROOT, gate = RectangleGate("area", "y", 0.0, 10.0, 0.0, 10.0))
        save_pop_tree!(m, img._dir)
        run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "default", "outputValueName" => "B"))
        gtrk = run!("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B", "popsToTrack" => ["/qc"]))
        @test haskey(run_pop_reads(img; current = true), ("B", "/qc"))
        @test !(gtrk in stale_outputs_for(img).out_of_step)

        # the gate moves: the tracks were picked by the old gate — stale, and no longer guarded
        set_gate!(m, "/qc", RectangleGate("area", "y", 2.0, 10.0, 0.0, 10.0)); save_pop_tree!(m, img._dir)
        st = stale_outputs_for(img)
        s = only(filter(d -> d["run"]["taskId"] == gtrk, st.stale))
        @test only(s["because"]) == Dict{String,Any}("gate" => Dict{String,Any}("valueName" => "B", "path" => "/qc"),
                                                     "changed" => "moved")
        @test gtrk in st.out_of_step
        @test !haskey(run_pop_reads(img; current = true), ("B", "/qc"))
        @test haskey(run_pop_reads(img), ("B", "/qc"))
        # restarted, a task keeps its id: the stale run of that id does not hide the new one, which stands
        p = Dict{String,Any}("valueName" => "B", "popsToTrack" => ["/qc"])
        pv = run_provenance("tracking.bayesian_tracking", img, p)
        before = read(run_log_path(img))
        Cecelia.open_run_log!(img, "tracking.bayesian_tracking", "B", p; task_id = gtrk, at = "2099-01-01T00:00:00",
                              inputs = pv.inputs, replaces = pv.replaces, gates = pv.gates)
        close_run_log!(img, gtrk, "done")
        @test haskey(run_pop_reads(img; current = true), ("B", "/qc"))
        write(run_log_path(img), before)
        # a re-track on the moved gate is in step again, and guards it
        gtrk2 = run!("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B", "popsToTrack" => ["/qc"]))
        @test !any(d -> d["run"]["taskId"] == gtrk2, stale_outputs_for(img).stale)
        @test gtrk in stale_outputs_for(img).out_of_step              # still stale on the gate it read
        @test haskey(run_pop_reads(img; current = true), ("B", "/qc"))
        # a rename keeps the hash: still in step, found by its uid
        rename_pop!(m, "/qc", "cells"); save_pop_tree!(m, img._dir)
        @test !(gtrk2 in stale_outputs_for(img).out_of_step)

        # a re-measure rebuilds B's table under the gated tracks: out of step, so the gate is free
        mp = run!("segment.measureLabels", Dict{String,Any}("outputValueName" => "B", "intensityValueName" => "default"))
        s = only(filter(d -> d["run"]["taskId"] == gtrk2, stale_outputs_for(img).stale))
        @test only(s["because"])["replacedBy"]["taskId"] == mp
        @test isempty(run_pop_reads(img; current = true))

        # the gate removed: stale with `removed`
        Cecelia.cecelia_conf()["dirs"]["projects"] = _rl_prov_fixture()
        img = init_object("testpr", "KDIeEm")   # MAINT-EXEMPT: run-log records only; no data property is read
        m = PopulationTree(pop_type = "flow", value_name = "B")
        add_pop!(m, "qc"; parent = ROOT, gate = RectangleGate("area", "y", 0.0, 10.0, 0.0, 10.0))
        add_pop!(m, "keep"; parent = ROOT, gate = RectangleGate("area", "y", 0.0, 5.0, 0.0, 10.0))
        save_pop_tree!(m, img._dir)
        run!("segment.cellposeMeasure", Dict{String,Any}("valueName" => "default", "outputValueName" => "B"))
        g3 = run!("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "B", "popsToTrack" => ["/qc"]))
        del_pop!(m, "/qc"); save_pop_tree!(m, img._dir)
        s = only(filter(d -> d["run"]["taskId"] == g3, stale_outputs_for(img).stale))
        @test only(s["because"])["changed"] == "removed"
        @test occursin("read gate '/qc' on 'B', since removed", s["summary"])

        # a later run under the same output name on ANOTHER label set is not a redo: a cluster suffix names
        # no label set, so the run on B still stands and still guards B's gate
        Cecelia.cecelia_conf()["dirs"]["projects"] = _rl_prov_fixture()
        img = init_object("testpr", "KDIeEm")   # MAINT-EXEMPT: run-log records only; no data property is read
        m = PopulationTree(pop_type = "flow", value_name = "B")
        add_pop!(m, "qc"; parent = ROOT, gate = RectangleGate("area", "y", 0.0, 10.0, 0.0, 10.0))
        save_pop_tree!(m, img._dir)
        cb = run!("clustPops.cluster", Dict{String,Any}("valueName" => "B", "valueNameSuffix" => "s", "popsToCluster" => ["B/qc"]))
        run!("clustPops.cluster", Dict{String,Any}("valueName" => "C", "valueNameSuffix" => "s", "popsToCluster" => ["C/x"]))
        @test !(cb in stale_outputs_for(img).out_of_step)
        @test "clustPops.cluster" in get(run_pop_reads(img; current = true), ("B", "/qc"), String[])
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
end
