# Cohort + Analysis board API testsets — extracted from api/test/runtests.jl.
#
# Seven testsets covering the /api/cohort/* and /api/analysis/* surface:
#  - `API: cohort QC`
#  - `API: cohort runs (per clustering run selector)`
#  - `API: cohort state (last check, read back)`
#  - `API: analysis lineage`
#  - `API: analysis populations`
#  - `API: analysis measures`
#  - `API: analysis behaviour + clusters`
#  - `API: analysis chains`
#  - `API: claim checks`
#
# No path expressions to rewrite. Extracted so runtests.jl contains only include lines +
# section-header comments — same shape as app/test/suite/*.jl.

@testset "API: cohort QC" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    _qc(t) = api_qc_cohort(HTTP.Request("GET", "/api/qc/cohort" * t))
    _check(b) = api_qc_cohort_check(Vector{UInt8}(JSON3.write(b)))
    try
        proj = create_project!(name = "api-cohort")
        s    = add_set!(proj; name = "set-A")
        for (nm, n) in [("i1", 800), ("i2", 810), ("i3", 790), ("i4", 805)]
            img = add_image!(s; name = nm, meta = Dict{String,Any}("ori_path" => "/tmp/x.tif"))
            write_qc(img, "segment.measureLabels", "default", Dict{String,Any}[];
                     metrics = Dict{String,Any}("nCells" => n))
        end
        # clustering banks PER LABEL SET (T/B), not "default" — bank some so discovery has >1 value_name
        for (i, img) in enumerate(images(s))
            write_qc(img, "clustTracks.cluster", "T", Dict{String,Any}[]; metrics = Dict{String,Any}("nTracks" => 40))
            write_qc(img, "clustTracks.cluster", "B", Dict{String,Any}[];
                     metrics = Dict{String,Any}("nTracks" => i == 1 ? 9 : 23))   # i1 sparse in B
        end
        base = "?projectUid=$(proj.uid)&setUid=$(s.uid)"
        sidecar = joinpath(tmp, proj.uid, "1", s.uid, "qc", "cohort",
                           "segment.measureLabels", "default.json")
        # GET validation
        @test _qc("")[1] == 400                                              # missing params
        @test _qc("$base&funName=bad.fun")[1] == 400                         # not a metric producer
        # REPAIR, don't warn: a composite is ANSWERED from its steps, keyed per step so the caller sees
        # which step each metric came from
        st, body = _qc("$base&funName=segment.cellposeMeasure")
        @test st == 200
        dcomp = JSON3.read(body)
        @test collect(dcomp.parts) == ["segment.cellpose", "segment.measureLabels"]
        @test dcomp.byStep[Symbol("segment.measureLabels")].byValueName.default.metrics.nCells.n == 4
        @test isempty(dcomp.byStep[Symbol("segment.cellpose")].valueNames)   # that step banked nothing here
        # …with an explicit valueName each step carries the single doc
        dcv = JSON3.read(_qc("$base&funName=segment.cellposeMeasure&valueName=default")[2])
        @test dcv.byStep[Symbol("segment.measureLabels")].metrics.nCells.mean == 801.25
        @test !isfile(sidecar)                                              # still a read: nothing written
        # a fun with no metrics and no parts is still the 400
        @test isempty(JSON3.read(_qc("$base&funName=bad.fun")[2]).parts)
        @test_throws r"ask for segment.cellpose or segment.measureLabels" cohort_qc_for(s, "segment.cellposeMeasure")
        @test_throws r"ask for segment.cellpose" cohort_qc_for_all(s, "segment.cellposeMeasure")
        @test isempty(cohort_qc_for_all(s, "segment.cellpose"))              # banked nothing: empty, no error
        @test _qc("?projectUid=$(proj.uid)&setUid=nope&funName=segment.measureLabels")[1] == 404
        # GET with an explicit valueName → single doc; READ-ONLY (no sidecar)
        st, body = _qc("$base&funName=segment.measureLabels&valueName=default")
        @test st == 200
        d = JSON3.read(body)
        @test d.nIncluded == 4 && d.metrics.nCells.n == 4
        @test d.metrics.nCells.mean == 801.25                               # (800+810+790+805)/4
        @test !isfile(sidecar)                                              # a GET must not write
        # GET with NO valueName → per-value_name map (byValueName). segment banks under "default"…
        dv = JSON3.read(_qc("$base&funName=segment.measureLabels")[2])
        @test collect(dv.valueNames) == ["default"] && dv.byValueName.default.nIncluded == 4
        # …clustering under T and B — both discovered, the sparse i1 flags in B only
        dc = JSON3.read(_qc("$base&funName=clustTracks.cluster")[2])
        @test Set(String.(dc.valueNames)) == Set(["B", "T"])
        i1 = images(s)[1].uid
        @test haskey(dc.byValueName.B.metrics.nTracks.outliers, Symbol(i1))
        @test isempty(dc.byValueName.T.metrics.nTracks.outliers)
        # POST /check (no valueName) → checks every label set, persists each sidecar
        @test _check((;))[1] == 400                                          # missing params
        @test _check((; projectUid = proj.uid, setUid = s.uid, funName = "bad.fun"))[1] == 400
        # the check action answers a composite the same way — and persists its steps' sidecars
        stc, bc = _check((; projectUid = proj.uid, setUid = s.uid, funName = "segment.cellposeMeasure"))
        @test stc == 200 && isfile(sidecar)
        @test haskey(JSON3.read(bc).byStep, Symbol("segment.measureLabels"))
        rm(sidecar)
        stc, bc = _check((; projectUid = proj.uid, setUid = s.uid, funName = "segment.measureLabels"))
        @test stc == 200 && isfile(sidecar)
        @test haskey(JSON3.read(bc), :byValueName)
        _check((; projectUid = proj.uid, setUid = s.uid, funName = "clustTracks.cluster"))
        @test isfile(joinpath(tmp, proj.uid, "1", s.uid, "qc", "cohort", "clustTracks.cluster", "B.json"))
        # the cross-image detail lands in the lab log under a "[Cecelia — Cohort check]" entry, by image
        # UID (refs are uid-based; the panel resolves uid→name on demand), with the label set and
        # value-vs-median — not just a bare count
        ll = JSON3.read(api_lablog_read(HTTP.Request("GET", "/api/lablog?projectUid=$(proj.uid)"))[2]).content
        @test occursin("Cohort check", ll) && occursin("clustTracks.cluster (B)", ll)
        @test occursin("$(i1) — nTracks", ll) && occursin("cohort median", ll)   # image UID (refs are uid-based) + detail
        # valueName is joined onto the set's cohort/ dir (and each image's qc/ dir) and WRITTEN, so a
        # name that isn't one path component is a 400 — not a sidecar outside the project
        escape = joinpath(tmp, "escaped.json")
        for bad in ("../../../../../../escaped", "a/b", "a\\b", "..", ".")
            st, b = _check((; projectUid = proj.uid, setUid = s.uid, funName = "segment.measureLabels",
                             valueName = bad))
            @test st == 400 && JSON3.read(b).code == "invalid-value-name"
            @test _qc("$base&funName=segment.measureLabels&valueName=$(HTTP.escapeuri(bad))")[1] == 400
        end
        @test !isfile(escape)
        @test _check((; projectUid = proj.uid, setUid = s.uid, funName = "segment.measureLabels",
                       valueName = "flow.cyto"))[1] == 200                    # dots inside are fine
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: cohort runs (per clustering run selector)" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    _runs(t)  = api_qc_cohort_runs(HTTP.Request("GET", "/api/qc/cohort/runs" * t))
    _check(b) = api_qc_cohort_check(Vector{UInt8}(JSON3.write(b)))
    try
        proj = create_project!(name = "api-cohort-runs")
        s    = add_set!(proj; name = "set-A")
        imgs = [add_image!(s; name = "i$i", meta = Dict{String,Any}("ori_path" => "/tmp/x.tif")) for i in 1:3]
        # two clustering RUNS (movement, test) over label sets T & B, banked via write_cluster_qc! so the
        # composite {labelSet}.{suffix} keys + runSuffix land on disk (what the real task does)
        mkqc(path) = open(path, "w") do io
            JSON3.write(io, Dict("nClusters" => 4, "perSegment" =>
                [Dict("uID" => img.uid, "valueName" => vn, "n" => 40, "nClusters" => 4, "largestClusterFrac" => 0.4)
                 for img in imgs for vn in ("T", "B")]))
        end
        qcdir = mktempdir()
        for suf in ("movement", "test")
            p = joinpath(qcdir, "$suf.json"); mkqc(p)
            Cecelia.write_cluster_qc!(collect(images(s)), "clustTracks.cluster", p; unit = "tracks", suffix = suf)
        end
        base = "?projectUid=$(proj.uid)&setUid=$(s.uid)"
        # GET /runs → both runs, each with its composite value_names
        str, br = _runs("$base&funName=clustTracks.cluster")
        @test str == 200
        rr = JSON3.read(br)
        @test Set(r.run for r in rr.runs) == Set(["movement", "test"])
        testrun = first(r for r in rr.runs if r.run == "test")
        @test sort(String.(testrun.valueNames)) == ["B.test", "T.test"]
        @test isempty(JSON3.read(_runs("$base&funName=segment.cellpose")[2]).runs)   # a fun with no runs → []
        @test _runs("?projectUid=$(proj.uid)&setUid=$(s.uid)")[1] == 400             # missing funName
        # POST /check with run=test persists ONLY the test run's sidecars, not movement's
        _check((; projectUid = proj.uid, setUid = s.uid, funName = "clustTracks.cluster", run = "test"))
        cdir = joinpath(tmp, proj.uid, "1", s.uid, "qc", "cohort", "clustTracks.cluster")
        @test isfile(joinpath(cdir, "T.test.json")) && isfile(joinpath(cdir, "B.test.json"))
        @test !isfile(joinpath(cdir, "T.movement.json"))
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: cohort state (last check, read back)" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    _state(t) = api_qc_cohort_state(HTTP.Request("GET", "/api/qc/cohort/state" * t))
    _check(b) = api_qc_cohort_check(Vector{UInt8}(JSON3.write(b)))
    try
        proj = create_project!(name = "api-cohort-state")
        s    = add_set!(proj; name = "set-A")
        counts = [("i1", 800), ("i2", 810), ("i3", 790), ("i4", 805), ("i5", 798), ("i6", 100)]
        imgs = map(counts) do (nm, n)
            img = add_image!(s; name = nm, meta = Dict{String,Any}("ori_path" => "/tmp/x.tif"))
            write_qc(img, "segment.measureLabels", "default", Dict{String,Any}[];
                     metrics = Dict{String,Any}("nCells" => n))
            img
        end
        base = "?projectUid=$(proj.uid)&setUid=$(s.uid)"
        @test _state("")[1] == 400
        @test _state("?projectUid=$(proj.uid)&setUid=nope")[1] == 404
        # never checked: nothing to report, and a read writes nothing
        st, b = _state("$base&funNames=segment.measureLabels")
        @test st == 200
        d = JSON3.read(b)
        @test d.checked == false && d.checkedAt === nothing && isempty(d.flaggedUids) && d.nIncluded == 6
        @test !isdir(joinpath(tmp, proj.uid, "1", s.uid, "qc", "cohort"))
        # after the check: when it ran, and the outlier — survives a reload because it is read from disk
        t0 = time()
        @test _check((; projectUid = proj.uid, setUid = s.uid, funName = "segment.measureLabels"))[1] == 200
        d = JSON3.read(_state("$base&funNames=segment.measureLabels")[2])
        @test d.checked == true && d.checkedAt >= t0 - 1
        @test collect(d.flaggedUids) == [imgs[6].uid]
        @test only(d.funs).funName == "segment.measureLabels" && only(d.funs).flagged == 1
        # a composite reads as its steps; a fun the check can't answer is skipped, not an error
        d = JSON3.read(_state("$base&funNames=segment.cellposeMeasure,bad.fun")[2])
        @test Set(f.funName for f in d.funs) == Set(["segment.cellpose", "segment.measureLabels"])
        @test collect(d.flaggedUids) == [imgs[6].uid]
        # an excluded image drops out of the count, as it drops out of the cohort
        imgs[6].included = false; save!(imgs[6])
        d = JSON3.read(_state("$base&funNames=segment.measureLabels")[2])
        @test isempty(d.flaggedUids) && d.nIncluded == 5
        # a pre-stamp check still reads as checked, from the sidecar
        rm(joinpath(tmp, proj.uid, "1", s.uid, "qc", "cohort", "_checks.json"))
        @test JSON3.read(_state("$base&funNames=segment.measureLabels")[2]).checked == true
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: analysis lineage" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    _lin(t) = api_analysis_lineage(HTTP.Request("GET", "/api/analysis/lineage" * t))
    try
        proj = create_project!(name = "api-lineage")
        s    = add_set!(proj; name = "set-A")
        img  = add_image!(s; name = "i1", meta = Dict{String,Any}("ori_path" => "/tmp/x.tif"))
        append_run_log!(img, "importImages.omezarr", "default", "done")
        append_run_log!(img, "segment.cellpose", "default", "done")
        append_run_log!(img, "tracking.bayesian_tracking", "default", "failed")
        @test _lin("")[1] == 400                                            # missing projectUid
        @test _lin("?projectUid=nope")[1] == 404
        st, body = _lin("?projectUid=$(proj.uid)")
        @test st == 200
        d = JSON3.read(body)
        @test d.projectUid == proj.uid && length(d.images) == 1
        e = d.images[1]
        @test [String(x.stage) for x in e.steps] == ["import", "segment", "track"]   # ordered pipeline
        @test any(x -> x.status == "failed", e.steps)                                # the failed track surfaces
        # the rollup counts a stage as reached only from a done step: the failed track shows in `steps`
        # (above) but nobody reached "track", so it is not part of the set's pipeline
        @test "import" in d.rollup.pipeline && "segment" in d.rollup.pipeline
        @test !("track" in d.rollup.pipeline)
        # scope to one image
        @test length(JSON3.read(_lin("?projectUid=$(proj.uid)&imageUid=$(img.uid)")[2]).images) == 1

        # what the user has checked: only when asked (the observer isn't), and ticked through the route
        @test !haskey(e, :checks)
        commit_state!(img) do raw
            raw["labels"] = Dict{String,Any}("B" => ["B.zarr"])
        end
        img = init_object(proj.uid, img.uid)
        Cecelia.open_run_log!(img, "segment.cellpose", "default",
                              Dict{String,Any}("valueName" => "default", "outputValueName" => "B");
                              task_id = "seg1", inputs = Any[Dict{String,Any}("param" => "valueName", "name" => "default")])
        close_run_log!(img, "seg1", "done")
        checks() = only(JSON3.read(_lin("?projectUid=$(proj.uid)&checks=1")[2]).images).checks
        r = only(checks().runs)
        @test (r.fun, r.name, r.ns, r.taskId, r.state) == ("segment.cellpose", "B", "labels", "seg1", "unchecked")
        @test "segment.cellpose" in checks().ran
        _hc(b) = api_images_handcheck(Vector{UInt8}(JSON3.write(merge((; projectUid = proj.uid, imageUid = img.uid), b))))
        logged(k) = any(x -> haskey(x, k), read_run_log(init_object(proj.uid, img.uid)))
        st, body = _hc((; kind = "user", taskId = "seg1", runAt = r.at))
        @test st == 200
        @test only(JSON3.read(body).checks.runs).state == "checked" == only(checks().runs).state
        @test logged("userChecked") && !logged("handChecked")
        @test _hc((; kind = "user", taskId = "seg1", runAt = r.at, checked = false))[1] == 200
        @test !logged("userChecked") && only(checks().runs).state == "unchecked"
        @test _hc((; kind = "user", taskId = "seg1"))[1] == 400             # which of a restarted task's runs?
        @test _hc((; kind = "maintainer", taskId = "seg1"))[1] == 400       # not a kind
        @test _hc((; kind = "user", taskId = "seg1", runAt = "2020-01-01T00:00:00"))[1] == 409   # not the result there now
        @test _hc((; fun = "segment.cellpose", taskId = "seg1"))[1] == 200  # without `kind`, as before
        @test logged("handChecked") && !logged("userChecked")
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: methods report" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    _mr(t) = api_analysis_methods(HTTP.Request("GET", "/api/analysis/methods" * t))
    try
        proj = create_project!(name = "api-methods")
        s    = add_set!(proj; name = "set-A")
        img  = add_image!(s; name = "i1", meta = Dict{String,Any}("ori_path" => "/tmp/x.tif"))
        append_run_log!(img, "importImages.omezarr", "default", "done")
        @test _mr("")[1] == 400                                             # missing projectUid
        @test _mr("?projectUid=$(proj.uid)")[1] == 400                     # no scope
        @test _mr("?projectUid=nope&setUid=$(s.uid)")[1] == 404
        @test _mr("?projectUid=$(proj.uid)&runId=nope")[1] == 404          # no such chain run
        st, body = _mr("?projectUid=$(proj.uid)&setUid=$(s.uid)")
        @test st == 200
        d = JSON3.read(body)
        @test startswith(String(d.markdown), "> **Draft.**") && d.scope.kind == "set"
        @test length(d.table) == 1 && d.table[1].task == "importImages.omezarr"
        # a list of images that is exactly a set's reads as that set — the board's Methods sends its images
        st, body = _mr("?projectUid=$(proj.uid)&imageUids=$(img.uid)")
        @test st == 200
        b = JSON3.read(body)
        @test b.scope.kind == "set" && b.scope.label == "Set \"set-A\""
        @test b.markdown == d.markdown
        # same request, same text
        @test _mr("?projectUid=$(proj.uid)&imageUids=$(img.uid)")[2] == body
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

# The chain run's RO-Crate download: a zip of the crate's four files (app/src/ai/ro_crate.jl).
@testset "API: chain run RO-Crate" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    _rc(t) = api_chains_run_ro_crate(HTTP.Request("GET", "/api/chains/runs/ro-crate" * t))
    try
        proj = create_project!(name = "api-crate")
        img  = add_image!(add_set!(proj; name = "s"); name = "i")
        save_chain_template!(proj, ChainTemplate("c",
            [ChainNode(id = "n1", fn = "testTasks.image_task", scope = "image", params = Dict{String,Any}())], ChainEdge[]))
        run = run_chain(proj, [img.uid]; chain = "c", on_log = _ -> nothing)
        @test _rc("")[1] == 400
        @test _rc("?projectUid=$(proj.uid)")[1] == 400                     # no run
        @test _rc("?projectUid=nope&runId=$(run.id)")[1] == 404
        @test _rc("?projectUid=$(proj.uid)&runId=nope")[1] == 404
        st, body = _rc("?projectUid=$(proj.uid)&runId=$(run.id)")
        @test st == 200 && body isa Vector{UInt8}
        @test body[1:4] == UInt8[0x50, 0x4b, 0x03, 0x04]                  # a ZIP local file header ("PK\3\4")
        # the first entry is the metadata file, the same bytes the Julia front door writes
        @test String(body[31:30 + length("ro-crate-metadata.json")]) == "ro-crate-metadata.json"
        @test body == chain_run_ro_crate_zip(proj, run.id)
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: gate edits since a board record" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    _ge(d) = api_analysis_gate_edits(Vector{UInt8}(JSON3.write(d)))
    try
        proj = create_project!(name = "api-gate-edits")
        s    = add_set!(proj; name = "set-A")
        img  = add_image!(s; name = "i1", meta = Dict{String,Any}("ori_path" => "/tmp/x.tif"))
        gp   = Cecelia.gating_path(img._dir, "B"); mkpath(dirname(gp)); write(gp, "{}")
        rel  = replace(relpath(gp, proj.root), '\\' => '/')
        @test _ge(Dict("projectUid" => proj.uid, "files" => [rel]))[1] == 400              # no since
        @test _ge(Dict("projectUid" => proj.uid, "since" => "nope", "files" => [rel]))[1] == 400
        @test _ge(Dict("projectUid" => "nope", "since" => "2026-11-08T01:02:03.000Z", "files" => [rel]))[1] == 404
        # the client sends JS `toISOString()`: milliseconds + Z
        st, body = _ge(Dict("projectUid" => proj.uid, "since" => "2000-01-01T00:00:00.000Z",
                            "files" => [rel, "../../etc/gating/x.json"]))
        @test st == 200
        f = JSON3.read(body).files
        @test [String(x.status) for x in f] == ["unknown", "invalid"]   # no history, written after 2000
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: analysis populations" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    _pops(t) = api_analysis_populations(HTTP.Request("GET", "/api/analysis/populations" * t))
    try
        proj = create_project!(name = "api-pops")
        s    = add_set!(proj; name = "set-A")
        img  = add_image!(s; name = "i1", meta = Dict{String,Any}("ori_path" => "/tmp/x.tif"))
        img.label_props = Dict("A" => "A.h5ad"); save!(img)
        m = Cecelia.PopulationTree(; pop_type = "flow", value_name = "A")
        Cecelia.add_pop!(m, "CD3"; gate = Cecelia.RectangleGate("c1", "c2", 0.0, 1.0, 0.0, 1.0))
        Cecelia.save_pop_tree!(m, img)
        @test _pops("")[1] == 400                                            # missing projectUid
        @test _pops("?projectUid=nope")[1] == 404
        st, body = _pops("?projectUid=$(proj.uid)")
        @test st == 200
        d = JSON3.read(body)
        @test d.projectUid == proj.uid && length(d.images) == 1
        pops = d.images[1].populations
        cd3 = pops[findfirst(p -> p.name == "CD3", pops)]
        @test cd3.popType == "flow" && cd3.gate.kind == "rectangle" && cd3.gate.x_channel == "c1"
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: analysis measures" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    _meas(t) = api_analysis_measures(HTTP.Request("GET", "/api/analysis/measures" * t))
    try
        proj = create_project!(name = "api-measures")
        s    = add_set!(proj; name = "set-A")
        add_image!(s; name = "i1", meta = Dict{String,Any}("ori_path" => "/tmp/x.tif"))
        @test _meas("")[1] == 400                                            # missing projectUid
        @test _meas("?projectUid=nope")[1] == 404
        # 200 + shape; no label props on disk → summaries empty (the deep read path is the pkg fixture test)
        st, body = _meas("?projectUid=$(proj.uid)")
        @test st == 200
        d = JSON3.read(body)
        @test d.projectUid == proj.uid && length(d.images) == 1
        @test haskey(d.images[1], :summaries) && haskey(d.images[1], :truncated)
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: analysis behaviour + clusters" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    _beh(t) = api_analysis_behaviour(HTTP.Request("GET", "/api/analysis/behaviour" * t))
    _clu(t) = api_analysis_clusters(HTTP.Request("GET", "/api/analysis/clusters" * t))
    try
        proj = create_project!(name = "api-behclust")
        s    = add_set!(proj; name = "set-A")
        add_image!(s; name = "i1", meta = Dict{String,Any}("ori_path" => "/tmp/x.tif"))
        @test _beh("")[1] == 400 && _clu("")[1] == 400                        # missing projectUid
        @test _beh("?projectUid=nope")[1] == 404 && _clu("?projectUid=nope")[1] == 404
        # 200 + shape; no obs on disk → empty lists (the read path is validated off-suite / pkg fixture)
        bd = JSON3.read(_beh("?projectUid=$(proj.uid)")[2])
        @test bd.projectUid == proj.uid && length(bd.images) == 1 && haskey(bd.images[1], :behaviour)
        cd = JSON3.read(_clu("?projectUid=$(proj.uid)")[2])
        @test cd.projectUid == proj.uid && length(cd.images) == 1 && haskey(cd.images[1], :clusters)
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: analysis chains" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    _ch(t) = api_analysis_chains(HTTP.Request("GET", "/api/analysis/chains" * t))
    try
        proj = create_project!(name = "api-chains")
        Cecelia.save_chain_template!(proj, Cecelia.ChainTemplate("pipe",
            [Cecelia.ChainNode(; id = "n1", fn = "segment.cellpose")], Cecelia.ChainEdge[]))
        @test _ch("")[1] == 400                                              # missing projectUid
        @test _ch("?projectUid=nope")[1] == 404
        st, body = _ch("?projectUid=$(proj.uid)")
        @test st == 200
        d = JSON3.read(body)
        @test d.projectUid == proj.uid && haskey(d, :runs)
        @test d.templates[findfirst(t -> t.name == "pipe", d.templates)].nodes[1].fun == "segment.cellpose"
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: claim checks" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    _cc(t) = api_claim_checks(HTTP.Request("GET", "/api/claim/checks" * t))
    try
        proj = create_project!(name = "api-claim")
        s    = add_set!(proj; name = "set-A")
        for (nm, m) in [("i1", "1"), ("i2", "2")]
            img = add_image!(s; name = nm, meta = Dict{String,Any}("ori_path" => "/tmp/x.tif"))
            img.attr["Mouse"] = m
            Cecelia.save!(img)
        end
        base = "?projectUid=$(proj.uid)&setUid=$(s.uid)"
        @test _cc("")[1] == 400                                           # missing params
        @test _cc("$base&measure=live.track.speed")[1] == 400             # no populations
        @test _cc("?projectUid=$(proj.uid)&setUid=nope&pops=B/qc&measure=x")[1] == 404
        st, body = _cc("$base&pops=B/qc,T/qc&measure=live.track.speed&unitAttrs=Mouse")
        @test st == 200
        r = JSON3.read(body)
        @test r.nRows == 4 && r.nUsed == 0                                # 2 images × 2 pops, no tracks yet
        @test !haskey(r, :rows)                                           # the record table only on request
        @test any(f -> f.code == "claim.no_data", r.findings)
        @test "S0.unit" in r.ran
        st, body = _cc("$base&pops=B/qc&measure=live.track.speed&rows=1")
        @test st == 200 && length(JSON3.read(body).rows) == 2
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end
