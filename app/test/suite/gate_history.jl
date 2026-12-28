# ── Gate history + content hashes: a run can be tied to the gate it read ───────────────────────────
# docs/todo/CECELIA_STRUCTURE_PLAN.md → Record (gates overwritten in place; GUI gate edits leave no
# record). `save_pop_tree!` appends the previous state to `gating/{vn}.history.jsonl`; each population has
# a content hash (`pop_gate_hashes`); the scheduler stamps the hashes of the pops a run reads as the
# run-log entry's `gates`. See app/src/gating/popmanager/history.jl.

_gh_rect(x0, x1) = RectangleGate("x", "y", x0, x1, 0.0, 10.0)

@testset "Gate history: every definition change appends the previous state" begin
    td = mktempdir()
    @test read_gating_history(td, "B") == Any[]                 # no history = unknown, not an error

    m = PopulationTree(pop_type = "flow", value_name = "B")
    add_pop!(m, "cd4"; parent = ROOT, gate = _gh_rect(0.0, 10.0), colour = "#f00")
    add_pop!(m, "cd8"; parent = "/cd4", gate = _gh_rect(0.0, 5.0), colour = "#0f0")
    save_pop_tree!(m, td)
    h = read_gating_history(td, "B")
    @test length(h) == 1 && h[1]["kind"] == "add" && h[1]["previous"] === nothing
    @test sort([String(c["path"]) for c in h[1]["changes"]]) == ["/cd4", "/cd4/cd8"]
    @test haskey(h[1], "author") && String(h[1]["valueName"]) == "B" && String(h[1]["popType"]) == "flow"
    h0 = pop_gate_hashes(load_pop_tree(td, "B"))

    # cosmetic writes (colour, show) and a no-op save record nothing
    m.pops["/cd4"].colour = "#00f"; save_pop_tree!(m, td)
    save_pop_tree!(m, td)
    @test length(read_gating_history(td, "B")) == 1

    # a moved parent gate: one `change` for the parent, the previous tree kept whole; the child's own
    # record did not change, but its hash did (membership is ∩ parent)
    set_gate!(m, "/cd4", _gh_rect(1.0, 10.0)); save_pop_tree!(m, td)
    h = read_gating_history(td, "B")
    @test length(h) == 2 && h[2]["kind"] == "change"
    c = only(h[2]["changes"])
    @test c["path"] == "/cd4" && c["previousHash"] == h0["/cd4"] && c["hash"] != h0["/cd4"]
    @test h[2]["previous"]["populations"][1]["gate"]["x_min"] == 0.0
    h1 = pop_gate_hashes(load_pop_tree(td, "B"))
    @test h1["/cd4/cd8"] != h0["/cd4/cd8"]

    # a rename keeps the cells, so it keeps the hash: one `move`, not a delete plus an add
    rename_pop!(m, "/cd4/cd8", "cd8a"); save_pop_tree!(m, td)
    c = only(read_gating_history(td, "B")[3]["changes"])
    @test c["kind"] == "move" && c["previousPath"] == "/cd4/cd8" && c["path"] == "/cd4/cd8a"
    @test c["hash"] == c["previousHash"] == h1["/cd4/cd8"]

    del_pop!(m, "/cd4/cd8a"); save_pop_tree!(m, td)
    e = read_gating_history(td, "B")[4]
    @test e["kind"] == "delete" && only(e["changes"])["path"] == "/cd4/cd8a"

    # the hash names a gate however long ago it was replaced: current file first, then the history
    s = gate_state_for_hash(td, "B", h1["/cd4"])
    @test s.current && s.path == "/cd4" && s.at === nothing
    s = gate_state_for_hash(td, "B", h0["/cd4"])
    @test !s.current && s.path == "/cd4" && s.definition["gate"]["x_min"] == 0.0 && !isempty(s.at)
    s = gate_state_for_hash(td, "B", h0["/cd4/cd8"])
    @test s.path == "/cd4/cd8" && s.definition["gate"]["x_max"] == 5.0
    @test gate_state_for_hash(td, "B", "0000000000000000") === nothing

    # the history file is invisible to the sidecar readers: the map loads as before
    @test isfile(gating_history_path(td, "B")) && endswith(gating_history_path(td, "B"), "B.history.jsonl")
    @test pop_paths(load_pop_tree(td, "B")) == ["/cd4"]

    # a torn last line (a kill mid-append) is skipped, and the next entry starts on a fresh line
    open(io -> write(io, "{\"at\":"), gating_history_path(td, "B"), "a")
    set_gate!(m, "/cd4", _gh_rect(2.0, 10.0)); save_pop_tree!(m, td)
    @test length(read_gating_history(td, "B")) == 5
end

@testset "Gate hash: same definition, same hash; boolean terms and spatial unit count" begin
    mk(x1) = (m = PopulationTree(pop_type = "flow", value_name = "B");
              add_pop!(m, "a"; parent = ROOT, gate = _gh_rect(0.0, x1));
              add_pop!(m, "b"; parent = ROOT, gate = _gh_rect(5.0, 9.0));
              add_pop!(m, "a_not_b"; parent = ROOT); set_boolean!(m, "/a_not_b"; op = "and", pops = ["/a"], nots = ["/b"]);
              m)
    rt(m) = from_tree(JSON3.read(JSON3.write(to_tree(m)), Dict{String,Any}))
    ha, hb = pop_gate_hashes(rt(mk(10.0))), pop_gate_hashes(rt(mk(11.0)))
    @test ha["/b"] == hb["/b"]                                  # untouched gate
    @test ha["/a"] != hb["/a"] && ha["/a_not_b"] != hb["/a_not_b"]   # a term moved → the combination moved
    @test length(ha["/a"]) == 16
    # the unit is part of a POSITION gate, and only of one: an intensity gate is unit-free
    m = mk(10.0); m.spatial_unit = "um"
    @test pop_gate_hashes(rt(m))["/b"] == ha["/b"]
    pos(unit) = (m = PopulationTree(pop_type = "flow", value_name = "B", spatial_unit = unit);
                 add_pop!(m, "left"; parent = ROOT, gate = RectangleGate("centroid_x", "centroid_y", 0.0, 50.0, 0.0, 50.0));
                 pop_gate_hashes(rt(m))["/left"])
    @test pos("um") != pos("px")
    # a position gate under a parent that moved: its hash moves with the parent, its own definition did not
    td = mktempdir(); m = mk(10.0)
    add_pop!(m, "left"; parent = "/a", gate = RectangleGate("centroid_x", "centroid_y", 0.0, 50.0, 0.0, 50.0))
    save_pop_tree!(m, td); set_gate!(m, "/a", _gh_rect(1.0, 10.0)); save_pop_tree!(m, td)
    @test only(read_gating_history(td, "B")[end]["changes"])["path"] == "/a"
    # a px → µm restamp of an intensity-only map (the image form of load does it) is no change: no entry
    td = mktempdir(); m = mk(10.0); save_pop_tree!(m, td); n = length(read_gating_history(td, "B"))
    m.spatial_unit = "um"; save_pop_tree!(m, td)
    @test length(read_gating_history(td, "B")) == n
    # a copy of the gate on another image is the same gate
    m2 = mk(10.0); m2.value_name = "C"
    @test pop_gate_hashes(rt(m2)) == ha
end

@testset "Gate hash: a \"mostly\" population moves with every gate and setting that decides its tracks" begin
    function mk(edit! = identity)
        m = PopulationTree(pop_type = "flow", value_name = "B")
        add_pop!(m, "all"; gate = _gh_rect(0.0, 100.0))
        add_pop!(m, "fast"; parent = "/all", gate = _gh_rect(0.0, 10.0))
        add_pop!(m, "slow"; parent = "/all", gate = _gh_rect(10.0, 20.0))
        add_pop!(m, "mostly fast"; parent = "/all", track_class_of = "/all/fast")
        edit!(m)
        m
    end
    rt(m) = from_tree(JSON3.read(JSON3.write(to_tree(m)), Dict{String,Any}))
    hash_of(edit!) = pop_gate_hashes(rt(mk(edit!)))["/all/mostly fast"]
    h = hash_of(identity)
    settings!(th, lv) = m -> (m.pops["/all"].track_class = Dict{String,Any}("threshold" => th, "level" => lv))
    # each changes which tracks are "mostly fast"
    @test hash_of(m -> set_gate!(m, "/all/fast", _gh_rect(1.0, 10.0))) != h
    @test hash_of(m -> set_gate!(m, "/all/slow", _gh_rect(9.0, 20.0))) != h       # a track can tie with a sibling
    @test hash_of(m -> add_pop!(m, "mid"; parent = "/all", gate = _gh_rect(5.0, 15.0))) != h
    @test hash_of(settings!(0.8, 1)) != h
    split!(m) = (add_pop!(m, "s1"; parent = "/all/slow", gate = _gh_rect(10.0, 12.0));
                 add_pop!(m, "s2"; parent = "/all/slow", gate = _gh_rect(12.0, 20.0)))
    @test hash_of(m -> (split!(m); settings!(0.5, 2)(m))) != hash_of(split!)
    # none of these does: the defaults written out, a level with nothing below, renames, colour
    @test hash_of(settings!(0.5, 1)) == h
    @test hash_of(m -> rename_pop!(m, "/all/fast", "quick")) == h
    @test hash_of(m -> rename_pop!(m, "/all/slow", "calm")) == h
    @test hash_of(m -> (m.pops["/all/fast"].colour = "#123456")) == h

    # the history keeps the state a changed threshold replaced, so the old hash still names its gate
    td = mktempdir(); m = mk(); save_pop_tree!(m, td)
    settings!(0.8, 1)(m); save_pop_tree!(m, td)
    e = read_gating_history(td, "B")
    @test length(e) == 2 && only(e[2]["changes"])["path"] == "/all/mostly fast"
    s = gate_state_for_hash(td, "B", h)
    @test s !== nothing && !s.current && s.path == "/all/mostly fast"
    # renaming the child is one move
    rename_pop!(m, "/all/fast", "quick"); save_pop_tree!(m, td)
    c = only(read_gating_history(td, "B")[3]["changes"])
    @test c["kind"] == "move" && c["path"] == "/all/quick"
end

@testset "Run log stamps the hash of each gate a run read" begin
    have_fixture(fixture_path("testpr")) || return @test_skip "testpr fixture missing"
    dir = mktempdir(); cp(fixture_path("testpr"), joinpath(dir, "testpr"))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir   # in memory only — never set_projects_dir
        img = init_object("testpr", "KDIeEm")
        m = PopulationTree(pop_type = "flow", value_name = "B")
        add_pop!(m, "qc"; parent = ROOT, gate = _gh_rect(0.0, 10.0))
        save_pop_tree!(m, img._dir)
        hq = pop_gate_hashes(load_pop_tree(img._dir, "B"))["/qc"]
        uq = pop_uid(m, "/qc")                 # the stamp names WHICH population the run read

        cp_params = Dict{String,Any}("valueName" => "B", "popsA" => ["B/qc/_tracked"], "popsB" => ["B/"])
        p = run_provenance("spatialAnalysis.cellContacts", img, cp_params)
        @test p.gates == Any[Dict{String,Any}("valueName" => "B", "path" => "/qc", "hash" => hq, "uid" => uq)]
        # a TRACK analysis on `B/qc/_tracked` reads the cell gate `/qc` too; a track gate is found in
        # the track sidecar; a cluster pop (trackclust) is not a gate
        tm = PopulationTree(pop_type = "track", value_name = "B")
        add_pop!(tm, "fast"; parent = ROOT, gate = RectangleGate("speed", "y", 1.0, 9.0, 0.0, 10.0))
        save_pop_tree!(tm, img._dir)
        hf = pop_gate_hashes(load_pop_tree(img._dir, "B"; pop_type = "track"))["/fast"]
        uf = pop_uid(tm, "/fast")
        g = run_gates("clustTracks.cluster", img,
                      Dict{String,Any}("valueName" => "B", "popsToCluster" => ["B/qc/_tracked", "B/fast", "B/Scanning"]))
        @test g == Any[Dict{String,Any}("valueName" => "B", "path" => "/qc", "hash" => hq, "uid" => uq),
                       Dict{String,Any}("valueName" => "B", "path" => "/fast", "hash" => hf, "uid" => uf,
                                        "popType" => "track")]
        @test gate_state_for_hash(img._dir, "B", hf; pop_type = "track").path == "/fast"
        # …and the edit guard counts that track run as a reader of `/qc`, as the record does
        tt = "ght-$(rand(1000:9999))"
        Cecelia.open_run_log!(img, "clustTracks.cluster", "B",
                              Dict{String,Any}("valueName" => "B", "popsToCluster" => ["B/qc/_tracked"]); task_id = tt)
        close_run_log!(img, tt, "done")
        @test "clustTracks.cluster" in get(run_pop_reads(img), ("B", "/qc"), String[])
        # …and a population whose SHARE a track run clusters on is read as well: stamped with its gate,
        # guarded, and followed through a rename
        share = Dict{String,Any}("valueName" => "B", "popsToCluster" => ["B/_tracked"], "clusterMeasures" => ["live.track.speed", "popfrac:/qc"])
        gs = run_gates("clustTracks.cluster", img, share)
        @test gs == Any[Dict{String,Any}("valueName" => "B", "path" => "/qc", "hash" => hq, "uid" => uq)]
        ts = "ghs-$(rand(1000:9999))"
        Cecelia.open_run_log!(img, "clustTracks.cluster", "B", share; task_id = ts, gates = gs)
        close_run_log!(img, ts, "done")
        shared(e) = Cecelia.run_log_row(only(filter(e -> String(get(e, "taskId", "")) == ts, read_run_log(img)))).params["clusterMeasures"]
        rename_pop_refs!(img, "B", ["/qc" => "/live"]; pop_type = "track")      # a track gate of that name: not it
        @test shared(img) == ["live.track.speed", "popfrac:/qc"]
        rename_pop_refs!(img, "B", ["/qc" => "/live"])
        @test shared(img) == ["live.track.speed", "popfrac:/live"]
        @test "clustTracks.cluster" in get(run_pop_reads(img), ("B", "/live"), String[])
        rename_pop_refs!(img, "B", ["/live" => "/qc"])
        lv = Cecelia._history_leaves("clustTracks.cluster")
        two = merge(share, Dict{String,Any}("popsToCluster" => ["B/_tracked", "T/"]))
        @test Set(Cecelia.gated_pop_refs(two, lv; all_pickers = true)) == Set([("B", "/qc"), ("T", "/qc")])
        @test Cecelia.rename_pop_in_params(two, lv, "B", "B", ["/qc" => "/live"])["clusterMeasures"] == share["clusterMeasures"]
        # a pre-uid sidecar: `resolve_pop_type` saves the backfilled uids before `run_gates` reads them,
        # so the stamp names a uid the sidecar keeps
        gp = gating_path(img._dir, "B"; pop_type = "flow")
        keep = read(gp, String)
        strip_uids(x::AbstractDict) = Dict{String,Any}(String(k) => strip_uids(v) for (k, v) in x if String(k) != "uid")
        strip_uids(x::AbstractVector) = Any[strip_uids(v) for v in x]
        strip_uids(x) = x
        write(gp, JSON3.write(strip_uids(JSON3.read(keep, Dict{String,Any}))))
        su = only(run_gates("spatialAnalysis.cellContacts", img, cp_params))["uid"]
        @test pop_uid(load_pop_tree(img._dir, "B"; backfill_save = false), "/qc") == su
        write(gp, keep)
        # a task that reads no population gets none
        @test run_provenance("cleanupImages.smooth", img, Dict{String,Any}("valueName" => "default")).gates == Any[]
        # a population that is not in the sidecar is left out rather than guessed
        @test run_gates("spatialAnalysis.cellContacts", img,
                        Dict{String,Any}("valueName" => "B", "popsA" => ["B/nope"], "popsB" => ["B/"])) == Any[]

        tid = "gh-$(rand(1000:9999))"
        Cecelia.open_run_log!(img, "spatialAnalysis.cellContacts", "B", cp_params; task_id = tid, gates = p.gates)
        e = only(filter(e -> String(get(e, "taskId", "")) == tid, read_run_log(img)))
        g = only(e["gates"])
        @test g["path"] == "/qc" && g["hash"] == hq

        # the gate is edited after the run: the entry still names the gate it read, via the history
        set_gate!(m, "/qc", _gh_rect(3.0, 10.0)); save_pop_tree!(m, img._dir)
        s = gate_state_for_hash(img._dir, String(g["valueName"]), String(g["hash"]))
        @test !s.current && s.definition["gate"]["x_min"] == 0.0

        close_run_log!(img, tid, "done")
        # a label-set rename carries the history file and the run's `gates` with it
        Cecelia.rename_value_name!(img, "B", "B2")
        @test isfile(gating_history_path(img._dir, "B2")) && !isfile(gating_history_path(img._dir, "B"))
        @test last(read_gating_history(img._dir, "B2"))["kind"] == "rename"
        e = only(filter(e -> String(get(e, "taskId", "")) == tid, read_run_log(img)))
        @test only(e["gates"])["valueName"] == "B2"
        @test gate_state_for_hash(img._dir, "B2", hq) !== nothing
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
end

@testset "Scheduler stamps the gates a run read on its run-log entry" begin
    have_fixture(fixture_path("testpr")) || return @test_skip "testpr fixture missing"
    dir = mktempdir(); cp(fixture_path("testpr"), joinpath(dir, "testpr"))
    # the task measures in microns: give the image a pixel size so it passes its applicability check
    ccid = joinpath(dir, "testpr", "1", "KDIeEm", "ccid.json")
    raw = JSON3.read(read(ccid, String), Dict{String,Any})
    merge!(get!(raw, "meta", Dict{String,Any}()), Dict{String,Any}("PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5,
                                                                   "PhysicalSizeZ" => 2.0, "PhysicalSizeUnit" => "µm"))
    write(ccid, JSON3.write(raw))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        img = init_object("testpr", "KDIeEm")
        m = PopulationTree(pop_type = "flow", value_name = "B")
        add_pop!(m, "qc"; parent = ROOT, gate = _gh_rect(0.0, 10.0))
        save_pop_tree!(m, img._dir)
        hq = pop_gate_hashes(load_pop_tree(img._dir, "B"))["/qc"]
        uq = pop_uid(m, "/qc")                 # the stamp names WHICH population the run read
        # a real task through `run_task`; whatever its outcome, the entry was opened (and stamped) first
        tid = "ghs-$(rand(1000:9999))"
        task = Cecelia._task_from_fun_name("spatialAnalysis.cellContacts")
        try
            run_task(task, img, Dict{String,Any}("valueName" => "B", "popsA" => ["B/qc"], "popsB" => ["B/qc"]); task_id = tid)
        catch      # the task's outcome is not under test (the fixture has no label store)
        end
        e = only(filter(e -> String(get(e, "taskId", "")) == tid, read_run_log(img)))
        @test only(e["gates"])["hash"] == hq
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
end

@testset "Gate history: which of a record's gate files changed since it was made" begin
    root = mktempdir()
    td = joinpath(root, "1", "imgA")
    m = PopulationTree(pop_type = "flow", value_name = "B")
    add_pop!(m, "cd4"; parent = ROOT, gate = _gh_rect(0.0, 10.0), colour = "#f00")
    save_pop_tree!(m, td)
    rel = replace(relpath(Cecelia.gating_path(td, "B"), root), '\\' => '/')
    at(e) = DateTime(string(e["at"]))
    first_at = at(only(read_gating_history(td, "B")))
    # history `at` is local wall time; offset 0 makes it the UTC time the caller passes
    edits(since) = only(gate_file_edits(root, [rel], since; local_offset = Dates.Minute(0)))
    @test edits(first_at - Dates.Minute(1))["status"] == "edited"
    @test edits(first_at)["status"] == "unchanged"                      # nothing AFTER since
    sleep(1.1)
    set_gate!(m, "/cd4", _gh_rect(2.0, 10.0)); save_pop_tree!(m, td)
    e = edits(first_at)
    @test e["status"] == "edited" && e["edits"] == 1 && endswith(e["lastAt"], "Z")
    # history `at` is local: with local = UTC+2 the same wall times are two hours earlier in UTC,
    # so both edits fall before `first_at` read as UTC
    @test only(gate_file_edits(root, [rel], first_at; local_offset = Dates.Hour(2)))["status"] == "unchanged"
    # cosmetic writes don't count
    m.pops["/cd4"].colour = "#00f"; save_pop_tree!(m, td)
    @test edits(at(read_gating_history(td, "B")[end]))["status"] == "unchanged"
    # gone, outside the project, not a gating file: answered, never read
    rm(Cecelia.gating_path(td, "B"))
    @test edits(first_at)["status"] == "missing"
    @test [x["status"] for x in gate_file_edits(root, ["../etc/passwd.json", "1/imgA/notes.json", "/abs/gating/B.json"],
                                                first_at)] == ["invalid", "invalid", "invalid"]
    # no history beside the sidecar: unchanged if not written since, else unknown
    other = joinpath(td, "gating", "C.json"); write(other, "{}")
    relc = replace(relpath(other, root), '\\' => '/')
    @test only(gate_file_edits(root, [relc], Dates.now(Dates.UTC) + Dates.Hour(1)))["status"] == "unchanged"
    @test only(gate_file_edits(root, [relc], DateTime(2000)))["status"] == "unknown"
    rm(root; recursive = true)
end
