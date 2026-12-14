# Gating mutation + undo/redo testsets — extracted from api/test/runtests.jl.
#
# Four testsets covering /api/gating/* mutations + hand-drawn gating history:
#  - `API: pop/move re-parents, pop/delete childrenOnly prunes`.
#  - `API: gating plotdata carries a colour-by measure` (COLOUR BY a third measure).
#  - `API: boolean populations combine, update and block an orphaning delete` (Decision 16).
#  - `API: gating undo/redo steps through the population tree` (ring of snapshots at the
#    single _persist_and_broadcast! chokepoint).
#  - `API: gating channel labels follow the active channel-name version`.
#  - `API: gating copy warns per target about absent gate/filter columns` (#1737).
#  - `API: pop tree payload names the columns a population is missing` (#1769).
#
# No path expressions to rewrite. Extracted so runtests.jl contains only include lines +
# section-header comments — same shape as app/test/suite/*.jl.

# ── Undo / redo for hand-drawn gating ────────────────────────────────────────────────────────
# The whole population tree is one serialisable document, so history is a ring of snapshots taken at
# the one choke point every mutation already goes through (`_persist_and_broadcast!`). What this
# pins is the contract that makes that safe: a step must not record ITSELF as an edit (or undo would
# only ever toggle the last change), a fresh edit must drop the redo branch, and the pop types whose
# edit is a re-tickable filter must not get history at all.
# ── The push names the image whose viewer the writer ticks itself (#2947) ─────────────────────────
# The viewer refreshes from every `gating:pop-tree` push EXCEPT one whose writer (the main window's
# gating store) ticks that viewer itself, held under manual apply. The store says so with
# `viewerTickFor`; a write that does not (Claude's `set_gate`, a copy target) pushes without it.
@testset "API: gating:pop-tree push echoes viewerTickFor" begin
  # MAINT-EXEMPT: plumbing — the push's fields do not depend on any property of the cell data
  if !api_have_fixture(api_fixture("testpr"))
    @test_skip "testpr fixture missing"
  else
    dir = mktempdir()
    proj = joinpath(dir, "testpr")
    cp(api_fixture("testpr"), proj)
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    empty!(_GATING_HISTORY)
    cap = Channel{String}(64); key = gensym("test-viewer-tick-for")
    lock(_ws_clients_lock) do; _ws_clients[key] = cap; end
    pushes() = (fs = []; while isready(cap)
                    f = JSON3.read(take!(cap)); get(f, :type, "") == "gating:pop-tree" && push!(fs, f)
                end; fs)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        base = Dict{String,Any}("projectUid" => "testpr", "imageUid" => "KDIeEm", "valueName" => "B",
                                "popType" => "flow")
        post(h, extra) = h(Vector{UInt8}(JSON3.write(merge(base, extra))))
        gate = Dict{String,Any}("kind" => "rectangle", "x_channel" => "c1", "y_channel" => "c2",
                                "x_min" => 0.0, "x_max" => 1.0, "y_min" => 0.0, "y_max" => 1.0)
        pushes()
        post(api_gating_pop_add, Dict{String,Any}("name" => "qc", "gate" => gate, "viewerTickFor" => "KDIeEm"))
        @test [String(f.viewerTickFor) for f in pushes()] == ["KDIeEm"]
        post(api_gating_pop_update, Dict{String,Any}("path" => "/qc", "colour" => "#ff2d55"))
        @test [String(f.viewerTickFor) for f in pushes()] == [""]
        post(api_gating_undo, Dict{String,Any}("viewerTickFor" => "KDIeEm"))
        @test [String(f.viewerTickFor) for f in pushes()] == ["KDIeEm"]
    finally
        lock(_ws_clients_lock) do; delete!(_ws_clients, key); end
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        empty!(_GATING_HISTORY)
    end
  end
end

# ── pop/move + pop/delete childrenOnly ───────────────────────────────────────────────────────────
# The population manager's ⋯ menu: re-parent a population (gate kept, membership re-derived) and prune
# the subtree under one without deleting it. Both are ordinary mutations, so they persist, broadcast
# and record undo history like any other — asserted here on the ON-DISK document, not just the reply.
@testset "API: pop/move re-parents, pop/delete childrenOnly prunes" begin
  if !api_have_fixture(api_fixture("testpr"))
    @test_skip "testpr fixture missing"
  else
    dir = mktempdir()
    proj = joinpath(dir, "testpr")
    cp(api_fixture("testpr"), proj)
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    empty!(_GATING_HISTORY)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        vn = "B"
        base = Dict{String,Any}("projectUid" => "testpr", "imageUid" => "KDIeEm",
                                "valueName" => vn, "popType" => "flow")
        post(h, extra) = h(Vector{UInt8}(JSON3.write(merge(base, extra))))
        gate(xmax) = Dict{String,Any}("kind" => "rectangle", "x_channel" => "c1", "y_channel" => "c2",
                                      "x_min" => 0.0, "x_max" => xmax, "y_min" => 0.0, "y_max" => 1.0)
        onDisk() = Set(pop_paths(load_pop_tree(joinpath(proj, "1", "KDIeEm"), vn; pop_type = "flow")))

        post(api_gating_pop_add, Dict{String,Any}("name" => "qc", "gate" => gate(1.0)))
        post(api_gating_pop_add, Dict{String,Any}("name" => "B", "parent" => "/qc", "gate" => gate(2.0)))
        post(api_gating_pop_add, Dict{String,Any}("name" => "mem", "parent" => "/qc/B", "gate" => gate(3.0)))
        @test onDisk() == Set(["/qc", "/qc/B", "/qc/B/mem"])

        # lift B out of qc — the whole subtree comes with it, and the reply names the new path
        st, b = post(api_gating_pop_move, Dict{String,Any}("path" => "/qc/B", "parent" => "root"))
        @test st == 200 && String(JSON3.read(b).path) == "/B"
        @test onDisk() == Set(["/qc", "/B", "/B/mem"])

        # rejected moves leave the document alone
        st, _ = post(api_gating_pop_move, Dict{String,Any}("path" => "/B", "parent" => "/B/mem"))
        @test st == 400                                             # into its own subtree = a cycle
        st, _ = post(api_gating_pop_move, Dict{String,Any}("path" => "/nope", "parent" => "root"))
        @test st == 404
        st, _ = post(api_gating_pop_move, Dict{String,Any}("path" => "/B"))
        @test st == 400                                             # parent is required
        @test onDisk() == Set(["/qc", "/B", "/B/mem"])

        # a move is undoable like any other edit (history rides on _persist_and_broadcast!)
        st, _ = post(api_gating_undo, Dict{String,Any}())
        @test st == 200 && onDisk() == Set(["/qc", "/qc/B", "/qc/B/mem"])
        st, _ = post(api_gating_redo, Dict{String,Any}())
        @test st == 200 && onDisk() == Set(["/qc", "/B", "/B/mem"])

        # childrenOnly prunes BELOW the pop; the pop itself survives (plain delete takes it along)
        st, _ = post(api_gating_pop_delete, Dict{String,Any}("path" => "/B", "childrenOnly" => true))
        @test st == 200 && onDisk() == Set(["/qc", "/B"])
        st, _ = post(api_gating_pop_delete, Dict{String,Any}("path" => "/B"))
        @test st == 200 && onDisk() == Set(["/qc"])
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        empty!(_GATING_HISTORY)
    end
  end
end

# ── pop/rename + pop/move: the runs that read the population follow its path ───────────────────
# A run names a population by path, so the rename/move routes (and an undo of them) rewrite the run
# log through `rename_pop_refs!` — else the task history, chain-from-history and the `used_by_runs`
# guard (`run_pop_reads`) lose every run that read it.
@testset "API: pop/rename + pop/move carry the run log's population paths along" begin
  fx = fixture_for(:cells)
  if fx === nothing
    @test_skip "cell-table fixture missing"
  else
    dir = mktempdir()
    cp(fx.project, joinpath(dir, basename(fx.project)))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    empty!(_GATING_HISTORY)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        puid, uid, vn = basename(fx.project), fx.uid, fx.value_name
        base = Dict{String,Any}("projectUid" => puid, "imageUid" => uid,
                                "valueName" => vn, "popType" => "flow")
        post(h, extra) = h(Vector{UInt8}(JSON3.write(merge(base, extra))))
        gate() = Dict{String,Any}("kind" => "rectangle", "x_channel" => "c1", "y_channel" => "c2",
                                  "x_min" => 0.0, "x_max" => 1.0, "y_min" => 0.0, "y_max" => 1.0)
        img() = _gating_image(puid, uid)[1]
        for (n, par) in [("rnqc", "root"), ("rnA", "/rnqc"), ("rnB", "root")]
            @test post(api_gating_pop_add, Dict{String,Any}("name" => n, "parent" => par, "gate" => gate()))[1] == 200
        end
        append_run_log!(img(), "spatialAnalysis.cellContacts", vn, "done",
                        Dict{String,Any}("popsA" => ["$vn/rnqc/rnA"], "popsB" => ["/rnB"]))
        pops() = Cecelia.run_log_row(last(read_run_log(img()))).params
        reads() = run_pop_reads(img())

        st, _ = post(api_gating_pop_rename, Dict{String,Any}("path" => "/rnqc", "newName" => "rnlive"))
        @test st == 200
        @test pops()["popsA"] == ["$vn/rnlive/rnA"]
        @test haskey(reads(), (vn, "/rnlive/rnA")) && !haskey(reads(), (vn, "/rnqc/rnA"))

        st, _ = post(api_gating_pop_move, Dict{String,Any}("path" => "/rnB", "parent" => "/rnlive"))
        @test st == 200
        @test pops()["popsB"] == ["/rnlive/rnB"]

        # undo walks the path back, and the run follows it; redo forward again
        @test post(api_gating_undo, Dict{String,Any}())[1] == 200
        @test pops()["popsB"] == ["/rnB"]
        @test post(api_gating_redo, Dict{String,Any}())[1] == 200
        @test pops()["popsB"] == ["/rnlive/rnB"]
        @test post(api_gating_undo, Dict{String,Any}())[1] == 200
        @test post(api_gating_undo, Dict{String,Any}())[1] == 200
        @test pops() == Dict{String,Any}("popsA" => ["$vn/rnqc/rnA"], "popsB" => ["/rnB"], "valueName" => vn)

        # a refused rename writes nothing to the log
        st, _ = post(api_gating_pop_rename, Dict{String,Any}("path" => "/rnqc", "newName" => "rnB"))
        @test st == 400
        @test pops()["popsA"] == ["$vn/rnqc/rnA"]
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        empty!(_GATING_HISTORY)
    end
  end
end

# ── undo/redo: a run follows the POPULATION it read, not the path ───────────────────────────────
# Rename `/bq` (u1) to `/bl`, add a new `/bq` (u2) and run on it, undo twice (the add goes, u1 comes
# back to `/bq`), redo twice. The redo of the rename moves u1 to `/bl` again — the run read u2, so it
# must still name `/bq`, or chain-from-history replays it on u1 and `used_by_runs` stops guarding u2.
@testset "API: undo/redo of a rename leaves a run on a different population at the old path" begin
  fx = fixture_for(:cells)
  if fx === nothing
    @test_skip "cell-table fixture missing"
  else
    dir = mktempdir()
    cp(fx.project, joinpath(dir, basename(fx.project)))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    empty!(_GATING_HISTORY)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        puid, uid, vn = basename(fx.project), fx.uid, fx.value_name
        base = Dict{String,Any}("projectUid" => puid, "imageUid" => uid,
                                "valueName" => vn, "popType" => "flow")
        post(h, extra) = h(Vector{UInt8}(JSON3.write(merge(base, extra))))
        gate() = Dict{String,Any}("kind" => "rectangle", "x_channel" => "c1", "y_channel" => "c2",
                                  "x_min" => 0.0, "x_max" => 1.0, "y_min" => 0.0, "y_max" => 1.0)
        img() = _gating_image(puid, uid)[1]
        tree() = load_pop_tree(img(); value_name = vn, pop_type = "flow")
        fun = "spatialAnalysis.cellContacts"

        @test post(api_gating_pop_add, Dict{String,Any}("name" => "bq", "parent" => "root", "gate" => gate()))[1] == 200
        u1 = pop_uid(tree(), "/bq")
        @test post(api_gating_pop_rename, Dict{String,Any}("path" => "/bq", "newName" => "bl"))[1] == 200
        @test post(api_gating_pop_add, Dict{String,Any}("name" => "bq", "parent" => "root", "gate" => gate()))[1] == 200
        u2 = pop_uid(tree(), "/bq")
        @test u1 != u2
        # the run on the new `/bq`, stamped as the scheduler stamps it (`run_provenance`)
        params = Dict{String,Any}("valueName" => vn, "popsA" => ["$vn/bq"], "popsB" => ["/bq"])
        gates = Cecelia.run_provenance(fun, img(), params).gates
        @test only(gates)["uid"] == u2
        Cecelia.open_run_log!(img(), fun, vn, params; task_id = "R", gates)
        close_run_log!(img(), "R", "done")
        run() = only(filter(e -> String(get(e, "taskId", "")) == "R", read_run_log(img())))

        for step in (api_gating_undo, api_gating_undo, api_gating_redo, api_gating_redo)
            @test post(step, Dict{String,Any}())[1] == 200
        end
        @test pop_uid(tree(), "/bq") == u2 && pop_uid(tree(), "/bl") == u1
        p = Cecelia.run_log_row(run()).params
        @test p["popsA"] == ["$vn/bq"] && p["popsB"] == ["/bq"]
        @test only(run()["gates"])["path"] == "/bq" && only(run()["gates"])["uid"] == u2
        @test fun in get(run_pop_reads(img()), (vn, "/bq"), String[])
        @test !haskey(run_pop_reads(img()), (vn, "/bl"))
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        empty!(_GATING_HISTORY)
    end
  end
end

# ── pop/move + pop/delete on a multi-selection (`paths`) ─────────────────────────────────────────
# The population manager's multi-select: ONE request per action, so one save, one broadcast and one
# undo step for the whole selection — not N requests each rewriting the document. Refusals (a cycle,
# a combined pop that would be orphaned, an unknown path) leave the on-disk document untouched.
@testset "API: pop/move + pop/delete take a multi-selection" begin
  fx = fixture_for(:cells)
  if fx === nothing
    @test_skip "cell-table fixture missing"
  else
    # a temp copy: a plain (non-derived) fixture comes back as the committed directory itself
    dir = mktempdir()
    cp(fx.project, joinpath(dir, basename(fx.project)))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    empty!(_GATING_HISTORY)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        puid, uid, vn = basename(fx.project), fx.uid, fx.value_name
        base = Dict{String,Any}("projectUid" => puid, "imageUid" => uid,
                                "valueName" => vn, "popType" => "flow")
        post(h, extra) = h(Vector{UInt8}(JSON3.write(merge(base, extra))))
        # the tree's SHAPE is what is under test, so the gate's columns needn't exist in the table
        gate(xmax) = Dict{String,Any}("kind" => "rectangle", "x_channel" => "c1", "y_channel" => "c2",
                                      "x_min" => 0.0, "x_max" => xmax, "y_min" => 0.0, "y_max" => 1.0)
        tree() = load_pop_tree(_gating_image(puid, uid)[1]; value_name = vn, pop_type = "flow")
        pre = Set(pop_paths(tree()))                       # whatever the fixture already has stays out of it
        onDisk() = setdiff(Set(pop_paths(tree())), pre)
        undoDepth() = length(_history_for(_history_key(puid, uid, vn, "flow")).undo)

        for (n, par) in [("qc", "root"), ("A", "root"), ("A1", "/A"), ("B", "root"), ("C", "root")]
            post(api_gating_pop_add, Dict{String,Any}("name" => n, "parent" => par, "gate" => gate(1.0)))
        end
        post(api_gating_pop_add, Dict{String,Any}("name" => "AorC", "boolean" =>
             Dict{String,Any}("op" => "or", "pops" => ["/A", "/C"])))
        all0 = Set(["/qc", "/A", "/A/A1", "/B", "/C", "/AorC"])
        @test onDisk() == all0

        # move A (with A1 also selected — it rides along) and B under qc: one request, one undo step
        d0 = undoDepth()
        st, b = post(api_gating_pop_move, Dict{String,Any}("paths" => ["/A", "/A/A1", "/B"], "parent" => "/qc"))
        @test st == 200
        @test String.(JSON3.read(b).paths) == ["/qc/A", "/qc/B"]
        @test onDisk() == Set(["/qc", "/qc/A", "/qc/A/A1", "/qc/B", "/C", "/AorC"])
        @test undoDepth() == d0 + 1
        # the combined pop's term followed the move (references are paths)
        @test pop_at(tree(), "/AorC").boolean_pops == ["/qc/A", "/C"]
        st, _ = post(api_gating_undo, Dict{String,Any}())
        @test st == 200 && onDisk() == all0                     # the whole selection comes back at once

        # refused: under one of the selection's own descendants; an unknown path; an empty list
        st, _ = post(api_gating_pop_move, Dict{String,Any}("paths" => ["/B", "/A"], "parent" => "/A/A1"))
        @test st == 400
        st, _ = post(api_gating_pop_move, Dict{String,Any}("paths" => ["/B", "/nope"], "parent" => "/qc"))
        @test st == 404
        st, _ = post(api_gating_pop_move, Dict{String,Any}("paths" => [], "parent" => "/qc"))
        @test st == 400
        @test onDisk() == all0

        # delete: refused while a combined pop that stays would lose a term …
        st, b = post(api_gating_pop_delete, Dict{String,Any}("paths" => ["/A", "/B"]))
        @test st == 400 && occursin("AorC", String(JSON3.read(b).error))
        @test onDisk() == all0
        # … allowed when the combined pop goes too; a parent + its selected child is one cascade
        d0 = undoDepth()
        st, _ = post(api_gating_pop_delete, Dict{String,Any}("paths" => ["/A/A1", "/A", "/B", "/AorC"]))
        @test st == 200 && onDisk() == Set(["/qc", "/C"])
        @test undoDepth() == d0 + 1
        # childrenOnly is a one-population action
        st, _ = post(api_gating_pop_delete, Dict{String,Any}("paths" => ["/qc", "/C"], "childrenOnly" => true))
        @test st == 400 && onDisk() == Set(["/qc", "/C"])
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        empty!(_GATING_HISTORY)
    end
  end
end

# ── COLOUR BY a third measure ────────────────────────────────────────────────────
# The dots keep their positions and gain a value: `plotdata?z=…` answers TRIPLES instead of pairs,
# read in one pass so `z[i]` is the same cell as `(x[i], y[i])`. A stride slip here mis-colours every
# dot with a plausible-looking picture, so pin the pair half against the no-z response, and pin every
# value inside the ramp `plotmeta` hands the legend.
@testset "API: gating plotdata carries a colour-by measure" begin
  if !api_have_fixture(api_fixture("testpr"))
    @test_skip "testpr fixture missing"
  else
    dir = mktempdir(); cp(api_fixture("testpr"), joinpath(dir, "testpr"))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        common = "projectUid=testpr&imageUid=KDIeEm&valueName=B&popType=flow"
        st, chb = api_gating_channels(HTTP.Request("GET", "/api/gating/channels?" * common))
        @test st == 200
        cols = String.(JSON3.read(chb).columns)
        @test length(cols) >= 3
        x, y, z = cols[1], cols[2], cols[3]
        base = "$common&x=$(HTTP.escapeuri(x))&y=$(HTTP.escapeuri(y))"
        data(t) = (r = api_gating_plotdata(HTTP.Request("GET", "/api/gating/plotdata?" * t));
                   (r[1], reinterpret(Float32, UInt8.(r[2]))))
        st1, xy = data(base)
        st2, xyz = data("$base&z=$(HTTP.escapeuri(z))")
        n = length(xy) ÷ 2
        @test st1 == 200 && st2 == 200 && n > 0
        @test length(xyz) == 3n                                  # triples, not pairs
        # asking for a colour does not move a single dot
        @test all(i -> xyz[3i-2] == xy[2i-1] && xyz[3i-1] == xy[2i], 1:n)
        meta = JSON3.read(api_gating_plotmeta(HTTP.Request("GET", "/api/gating/plotmeta?$base&z=$(HTTP.escapeuri(z))"))[2])
        @test meta.zExtent !== nothing && length(meta.zTicks) == 3 && meta.usedZ == "linear"
        lo, hi = Float32(meta.zExtent[1]), Float32(meta.zExtent[2])
        # The ramp is a CONTRAST setting, not an axis: a 2–98 percentile clip, so it sits INSIDE the
        # data range and holds the bulk of it. (Full min…max spent ~70% of the colour scale on outliers
        # on real data — see `_ramp_range`.) Outliers are not dropped; they clamp to the ramp's ends.
        zs = Float32[xyz[3i] for i in 1:n]
        @test minimum(zs) <= lo && hi <= maximum(zs)
        @test count(v -> lo <= v <= hi, zs) >= 0.9 * n
        @test hi > lo
        # no colour measure asked for → the response says nothing about a ramp (the client falls back
        # to the density pseudocolour rather than inventing a range)
        @test JSON3.read(api_gating_plotmeta(HTTP.Request("GET", "/api/gating/plotmeta?" * base))[2]).zExtent === nothing
        # An UNREADABLE colour measure (a stale panel naming a column this table doesn't have) tints
        # nothing — it must not blank the cloud it was only supposed to colour. Triples still (the client
        # chose the stride), values NaN, and no ramp to describe.
        st3, bogus = data("$base&z=live.track.nope")
        @test st3 == 200 && length(bogus) == 3n
        @test all(i -> bogus[3i-2] == xy[2i-1] && bogus[3i-1] == xy[2i] && isnan(bogus[3i]), 1:n)
        @test JSON3.read(api_gating_plotmeta(HTTP.Request("GET", "/api/gating/plotmeta?$base&z=live.track.nope"))[2]).zExtent === nothing
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
  end
end

# ── boolean populations over the API (Decision 16) ───────────────────────────────────────────────
# "positive for nuc-GFP OR mem-TOM", "double positive but NOT CD169" — a population defined by
# combining others, created through pop/add and rewritten through pop/update like any other. The one
# thing only the API can enforce: a delete that would leave a combination pointing at nothing.
@testset "API: boolean populations combine, update and block an orphaning delete" begin
  if !api_have_fixture(api_fixture("testpr"))
    @test_skip "testpr fixture missing"
  else
    dir = mktempdir()
    proj = joinpath(dir, "testpr")
    cp(api_fixture("testpr"), proj)
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    empty!(_GATING_HISTORY)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        vn = "B"
        base = Dict{String,Any}("projectUid" => "testpr", "imageUid" => "KDIeEm",
                                "valueName" => vn, "popType" => "flow")
        post(h, extra) = h(Vector{UInt8}(JSON3.write(merge(base, extra))))
        gate(xmax) = Dict{String,Any}("kind" => "rectangle", "x_channel" => "c1", "y_channel" => "c2",
                                      "x_min" => 0.0, "x_max" => xmax, "y_min" => 0.0, "y_max" => 1.0)
        loaded() = load_pop_tree(joinpath(proj, "1", "KDIeEm"), vn; pop_type = "flow")

        post(api_gating_pop_add, Dict{String,Any}("name" => "gfp+", "gate" => gate(1.0)))
        post(api_gating_pop_add, Dict{String,Any}("name" => "tom+", "gate" => gate(2.0)))
        st, _ = post(api_gating_pop_add,
                     Dict{String,Any}("name" => "either", "colour" => "#abc",
                                      "boolean" => Dict{String,Any}("op" => "or",
                                                                    "pops" => ["/gfp+", "/tom+"])))
        @test st == 200
        p = pop_at(loaded(), "/either")
        @test p.boolean_op == Cecelia.BOOL_OR && p.boolean_pops == ["/gfp+", "/tom+"] && p.gate === nothing

        # rewritten wholesale by pop/update — including an exclusion ("but not …")
        st, _ = post(api_gating_pop_update,
                     Dict{String,Any}("path" => "/either",
                                      "boolean" => Dict{String,Any}("op" => "and", "pops" => ["/gfp+"],
                                                                    "not" => ["/tom+"])))
        @test st == 200
        p = pop_at(loaded(), "/either")
        @test p.boolean_op == Cecelia.BOOL_AND && p.boolean_pops == ["/gfp+"] && p.boolean_not == ["/tom+"]

        # a reference that isn't a population, a loop, and an empty term list are all 400s
        st, _ = post(api_gating_pop_add,
                     Dict{String,Any}("name" => "bad",
                                      "boolean" => Dict{String,Any}("op" => "or", "pops" => ["/nope"])))
        @test st == 400
        st, _ = post(api_gating_pop_update,
                     Dict{String,Any}("path" => "/either",
                                      "boolean" => Dict{String,Any}("op" => "or", "pops" => ["/either"])))
        @test st == 400
        st, _ = post(api_gating_pop_add,
                     Dict{String,Any}("name" => "bad2",
                                      "boolean" => Dict{String,Any}("op" => "or", "pops" => [])))
        @test st == 400

        # deleting a combined population would leave "either" pointing at nothing → refused, by name
        st, b = post(api_gating_pop_delete, Dict{String,Any}("path" => "/tom+"))
        @test st == 400 && occursin("either", String(b))
        @test has_pop(loaded(), "/tom+")
        # …but renaming it is fine: the reference is rewritten with the path
        st, _ = post(api_gating_pop_rename, Dict{String,Any}("path" => "/tom+", "newName" => "TOM+"))
        @test st == 200 && pop_at(loaded(), "/either").boolean_not == ["/TOM+"]
        # clearing the combination releases the hold, and then the delete goes through
        st, _ = post(api_gating_pop_update, Dict{String,Any}("path" => "/either", "boolean" => nothing))
        @test st == 200 && pop_at(loaded(), "/either").boolean_op === nothing
        st, _ = post(api_gating_pop_delete, Dict{String,Any}("path" => "/TOM+"))
        @test st == 200 && !has_pop(loaded(), "/TOM+")
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        empty!(_GATING_HISTORY)
    end
  end
end

@testset "API: gating undo/redo steps through the population tree" begin
  if !api_have_fixture(api_fixture("testpr"))
    @test_skip "testpr fixture missing"
  else
    dir = mktempdir()
    proj = joinpath(dir, "testpr")
    cp(api_fixture("testpr"), proj)
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    empty!(_GATING_HISTORY)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        # `_resolve_vn` falls back to the image's ACTIVE segmentation when the requested value_name
        # is not one of its label_props — so use the real one, or every write lands under a different
        # name than the one read back here.
        vn = "B"
        base = Dict{String,Any}("projectUid" => "testpr", "imageUid" => "KDIeEm",
                                "valueName" => vn, "popType" => "flow")
        post(h, extra) = h(Vector{UInt8}(JSON3.write(merge(base, extra))))
        gate(xmax) = Dict{String,Any}("kind" => "rectangle", "x_channel" => "c1", "y_channel" => "c2",
                                      "x_min" => 0.0, "x_max" => xmax, "y_min" => 0.0, "y_max" => 1.0)
        names(body) = [String(p.name) for p in JSON3.read(body).tree.populations]

        # nothing done yet → nothing to undo, and saying so is a 409, not a crash
        st, _ = post(api_gating_undo, Dict{String,Any}())
        @test st == 409

        st, b1 = post(api_gating_pop_add, Dict{String,Any}("name" => "cd4", "gate" => gate(1.0)))
        @test st == 200 && names(b1) == ["cd4"]
        @test JSON3.read(b1).canUndo && !JSON3.read(b1).canRedo   # the edit's own response says so
        st, b2 = post(api_gating_pop_add, Dict{String,Any}("name" => "cd8", "gate" => gate(2.0)))
        @test st == 200 && Set(names(b2)) == Set(["cd4", "cd8"])

        # one step back = the state before the LAST edit, not a toggle: undo twice reaches empty
        st, b3 = post(api_gating_undo, Dict{String,Any}())
        @test st == 200 && names(b3) == ["cd4"]
        @test JSON3.read(b3).canRedo
        st, b4 = post(api_gating_undo, Dict{String,Any}())
        @test st == 200 && isempty(names(b4))
        @test !JSON3.read(b4).canUndo
        st, _ = post(api_gating_undo, Dict{String,Any}())
        @test st == 409                                            # exhausted, not wrapped around

        # forward again, and it is the same tree — history restores, it does not re-run the edit
        st, b5 = post(api_gating_redo, Dict{String,Any}())
        @test st == 200 && names(b5) == ["cd4"]
        st, b6 = post(api_gating_redo, Dict{String,Any}())
        @test st == 200 && Set(names(b6)) == Set(["cd4", "cd8"])
        @test !JSON3.read(b6).canRedo

        # it is the ON-DISK document that moved, not just the response
        m = load_pop_tree(joinpath(proj, "1", "KDIeEm"), vn; pop_type = "flow")
        @test Set(pop_name.(pop_paths(m))) == Set(["cd4", "cd8"])

        # a NEW edit after an undo drops the redo branch — the future you did not take is gone
        st, _  = post(api_gating_undo, Dict{String,Any}())
        st, b7 = post(api_gating_pop_add, Dict{String,Any}("name" => "cd19", "gate" => gate(3.0)))
        @test st == 200 && Set(names(b7)) == Set(["cd4", "cd19"])
        @test !JSON3.read(b7).canRedo
        st, _ = post(api_gating_redo, Dict{String,Any}())
        @test st == 409

        # a gate EDIT is undoable the same way a structural one is (the case this feature exists for)
        st, _  = post(api_gating_pop_set_gate, Dict{String,Any}("path" => "/cd4", "gate" => gate(9.0)))
        m2 = load_pop_tree(joinpath(proj, "1", "KDIeEm"), vn; pop_type = "flow")
        @test pop_at(m2, "/cd4").gate.x_max == 9.0
        st, _  = post(api_gating_undo, Dict{String,Any}())
        m3 = load_pop_tree(joinpath(proj, "1", "KDIeEm"), vn; pop_type = "flow")
        @test st == 200 && pop_at(m3, "/cd4").gate.x_max == 1.0

        # …including a change of gate KIND, which is what the panel's rectangle ⇄ polygon convert
        # does (same `pop/set-gate` route). Worth its own step: undoing it has to bring back a
        # RectangleGate through the snapshot, not just different numbers in the same struct.
        st, _  = post(api_gating_pop_set_gate, Dict{String,Any}("path" => "/cd4",
            "gate" => Dict{String,Any}("kind" => "polygon", "x_channel" => "c1", "y_channel" => "c2",
                                       "vertices" => [[0.0, 0.0], [1.0, 0.0], [1.0, 1.0]])))
        m4 = load_pop_tree(joinpath(proj, "1", "KDIeEm"), vn; pop_type = "flow")
        @test st == 200 && pop_at(m4, "/cd4").gate isa PolygonGate
        st, _  = post(api_gating_undo, Dict{String,Any}())
        m5 = load_pop_tree(joinpath(proj, "1", "KDIeEm"), vn; pop_type = "flow")
        @test st == 200 && pop_at(m5, "/cd4").gate isa RectangleGate
        @test pop_at(m5, "/cd4").gate.x_max == 1.0

        # filter pops (cluster / region) are OUT of scope: their edit is a tick you can un-tick, and
        # they mirror set-wide, so there is nothing coherent to step back on one image
        st, body = post(api_gating_undo, Dict{String,Any}("popType" => "clust"))
        @test st == 400 && occursin("flow/track", String(body))
        # …and a cluster edit records no history it could later claim to undo
        st, bc = post(api_gating_pop_add, Dict{String,Any}("popType" => "clust", "name" => "c1",
            "filter" => Dict{String,Any}("measure" => "clusters.default", "fun" => "in", "values" => [0])))
        @test st == 200 && !JSON3.read(bc).canUndo
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        empty!(_GATING_HISTORY)
    end
  end
end


# ── Channel display names: which version labels the axes ─────────────────────────────────────────
# `/api/gating/channels` labels intensity columns with ONE channel-name version. A rename writes
# `default` and makes it active, and the image table / viewer / project store show the active list —
# so gating must too, or two same-length versions (a denoised copy) label plots with a different list
# than the rest of the app. Length still wins over activeness: an AF-corrected image adds channels.
@testset "API: gating channel labels follow the active channel-name version" begin
    vs = Dict{String,Any}("default" => ["GFP", "TOM"], "denoised" => ["g", "t"], "afc" => ["GFP", "TOM", "AF"])
    @test _matching_channel_version(vs, 2; active = "denoised") == "denoised"
    @test _matching_channel_version(vs, 2; active = "default") == "default"
    @test _matching_channel_version(vs, 3; active = "default") == "afc"    # length beats active
    @test _matching_channel_version(vs, 5; active = "denoised") == "denoised"  # nothing matches → active
    @test _matching_channel_version(Dict{String,Any}(), 2; active = "default") == ""
end

# A label set with a secondary store (nuc, cell, …) measures every channel twice, interleaved:
# `mean_intensity_0, nuc_mean_intensity_0, mean_intensity_1, …`. Names belong to a column by its
# channel INDEX — pairing the name list with the column list by position labels the second channel
# with the first's name, and shifts every axis after it.
@testset "API: secondary-store intensity columns keep their channel's name" begin
    @test Cecelia.n_channels_covered(["mean_intensity_0", "nuc_mean_intensity_0", "mean_intensity_1", "nuc_mean_intensity_1"]) == 2
    @test Cecelia.n_channels_covered(["area"]) == 0
  if !api_have_fixture(api_fixture("testpr"))
    @test_skip "testpr fixture missing"
  else
    dir = mktempdir(); cp(api_fixture("testpr"), joinpath(dir, "testpr"))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        # the fixture's 4 intensity columns, renamed in place to 2 channels × (base, nuc)
        Cecelia.HDF5.h5open(joinpath(dir, "testpr", "1", "KDIeEm", "labelProps", "B.h5ad"), "r+") do f
            vars = read(f["var/_index"])
            for (old_n, new_n) in ("mean_intensity_1" => "nuc_mean_intensity_0",
                                   "mean_intensity_2" => "mean_intensity_1",
                                   "mean_intensity_3" => "nuc_mean_intensity_1")
                vars[findfirst(==(old_n), vars)] = new_n
            end
            Cecelia.HDF5.delete_object(f, "var/_index"); f["var/_index"] = vars
        end
        st, b = api_gating_channels(HTTP.Request("GET",
            "/api/gating/channels?projectUid=testpr&imageUid=KDIeEm&valueName=B&popType=flow"))
        @test st == 200
        d = JSON3.read(b)
        @test String.(d.channels) == ["mean_intensity_0", "nuc_mean_intensity_0", "mean_intensity_1", "nuc_mean_intensity_1"]
        names = String.(d.channelNames)
        @test [Cecelia._channel_label(c, names) for c in d.channels] == ["ch0", "nuc_ch0", "ch1", "nuc_ch1"]
        img, _ = _gating_image("testpr", "KDIeEm")
        @test _axis_title(img, "B", "flow", "mean_intensity_1") == "ch1"           # was "ch2" by position
        @test _axis_title(img, "B", "flow", "nuc_mean_intensity_0") == "nuc_ch0"   # was "ch1"
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
  end
end

# ── copy to an image that lacks a filter's column (#1737) ────────────────────────────────────────
# Copying gates that filter on `clusters.<run>` to an image outside that run used to leave every
# population under the filter at 0 with no word why. The copy still happens; the reply names, per
# target, each absent column and the populations it empties.
@testset "API: gating copy warns per target about absent gate/filter columns" begin
  if !api_have_fixture(api_fixture("testpr"))
    @test_skip "testpr fixture missing"
  else
    dir = mktempdir()
    proj = joinpath(dir, "testpr")
    cp(api_fixture("testpr"), proj)
    # a second image: the fixture image under another uid (same `B` table, no `clusters.immune`)
    tgt = joinpath(proj, "1", "TgtImg")
    cp(joinpath(proj, "1", "KDIeEm"), tgt)
    rm(joinpath(tgt, "gating"); recursive = true, force = true)
    ccid = joinpath(tgt, "ccid.json")
    write(ccid, replace(read(ccid, String), "\"uid\": \"KDIeEm\"" => "\"uid\": \"TgtImg\""))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    empty!(_GATING_HISTORY)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        base = Dict{String,Any}("projectUid" => "testpr", "imageUid" => "KDIeEm",
                                "valueName" => "B", "popType" => "flow")
        post(h, extra) = h(Vector{UInt8}(JSON3.write(merge(base, extra))))
        filt(col) = Dict{String,Any}("filter" => Dict{String,Any}("measure" => col, "fun" => "gt", "values" => 0))
        post(api_gating_pop_add, merge(Dict{String,Any}("name" => "tracked"), filt("track_id")))
        post(api_gating_pop_add, merge(Dict{String,Any}("name" => "immune", "parent" => "/tracked"),
                                       filt("clusters.immune")))
        post(api_gating_pop_add, merge(Dict{String,Any}("name" => "T", "parent" => "/tracked/immune"),
                                       filt("track_id")))

        st, b = post(api_gating_copy, Dict{String,Any}("toImageUids" => ["TgtImg"]))
        r = JSON3.read(b)
        @test st == 200
        @test collect(String, r.copied) == ["TgtImg"]             # still copied, not blocked
        w = r.warnings[:TgtImg]
        @test length(w) == 1 && String(w[1].column) == "clusters.immune"
        @test collect(String, w[1].pops) == ["/tracked/immune", "/tracked/immune/T"]
        @test Set(pop_paths(load_pop_tree(tgt, "B"; pop_type = "flow"))) ==
              Set(["/tracked", "/tracked/immune", "/tracked/immune/T"])

        # The copy keeps the source's uids. Copied again after the source renamed one, the target's pop
        # changes path — and the target's runs on it follow, as a rename on the target itself would.
        timg() = _gating_image("testpr", "TgtImg")[1]   # MAINT-EXEMPT: the project uid of this testset's own temp copy, not a fixture lookup
        append_run_log!(timg(), "spatialAnalysis.cellContacts", "B", "done",
                        Dict{String,Any}("popsA" => ["B/tracked/immune"], "popsB" => ["/tracked"]))
        # stamped with the target's OWN earlier uid at `/tracked` (gating it had before any copy): the
        # copy replaced that population, so the run still follows what sits at its path
        Cecelia._update_run_log!(timg()) do es
            es[end]["gates"] = Any[Dict{String,Any}("valueName" => "B", "path" => "/tracked",
                                                    "hash" => "h", "uid" => "tgtOwn")]
            es
        end
        @test post(api_gating_pop_rename, Dict{String,Any}("path" => "/tracked", "newName" => "trk"))[1] == 200
        st, _ = post(api_gating_copy, Dict{String,Any}("toImageUids" => ["TgtImg"]))
        @test st == 200
        @test Set(pop_paths(load_pop_tree(tgt, "B"; pop_type = "flow"))) ==
              Set(["/trk", "/trk/immune", "/trk/immune/T"])
        p = Cecelia.run_log_row(last(read_run_log(timg()))).params
        @test p["popsA"] == ["B/trk/immune"] && p["popsB"] == ["/trk"]
        @test only(last(read_run_log(timg()))["gates"])["path"] == "/trk"
        reads = run_pop_reads(timg())
        @test haskey(reads, ("B", "/trk")) && !haskey(reads, ("B", "/tracked"))
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        empty!(_GATING_HISTORY)
    end
  end
end

# ── the copy dialog's precheck names the targets a copy would overwrite ─────────────────────────────
# `value-name-check` with `popType` adds `gated`: the images that already have that gating (copy replaces it).
@testset "API: value-name-check with popType lists already-gated images" begin
  fx = fixture_for(:cells)          # any cell table: the assertions read only which images hold a map
  if fx === nothing
    @test_skip "cell-table fixture missing"
  else
    dir = mktempdir()
    cp(fx.project, joinpath(dir, basename(fx.project)))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    empty!(_GATING_HISTORY)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        puid, uid, vn = basename(fx.project), fx.uid, fx.value_name
        # a second image: the fixture image under another uid, with no gating
        src_dir = _gating_image(puid, uid)[1]._dir
        tgt = joinpath(dirname(src_dir), "TgtImg")
        cp(src_dir, tgt)
        rm(joinpath(tgt, "gating"); recursive = true, force = true)
        ccid = joinpath(tgt, "ccid.json")
        write(ccid, replace(read(ccid, String), "\"uid\": \"$uid\"" => "\"uid\": \"TgtImg\""))
        check(extra) = api_images_value_name_check(Vector{UInt8}(JSON3.write(merge(Dict{String,Any}(
            "projectUid" => puid, "valueName" => vn, "imageUids" => [uid, "TgtImg", "Nope"]), extra))))
        base = Dict{String,Any}("projectUid" => puid, "imageUid" => uid, "valueName" => vn, "popType" => "flow")
        post(h, extra) = h(Vector{UInt8}(JSON3.write(merge(base, extra))))
        post(api_gating_pop_add, Dict{String,Any}("name" => "gatedHere",
             "filter" => Dict{String,Any}("measure" => "label", "fun" => "gt", "values" => 0)))

        st, b = check(Dict{String,Any}())
        r = JSON3.read(b)
        @test st == 200 && !haskey(r, :gated)                          # no popType ⇒ unchanged reply
        @test collect(String, r.available) == [uid, "TgtImg"] && collect(String, r.missing) == ["Nope"]

        _, b = check(Dict{String,Any}("popType" => "flow"))
        @test collect(String, JSON3.read(b).gated) == [uid]            # TgtImg has no gating yet
        _, b = check(Dict{String,Any}("popType" => "track"))
        @test "TgtImg" ∉ collect(String, JSON3.read(b).gated)         # other gating type
        @test check(Dict{String,Any}("popType" => "clust"))[1] == 400   # not a gating type

        post(api_gating_copy, Dict{String,Any}("toImageUids" => ["TgtImg"]))
        _, b = check(Dict{String,Any}("popType" => "flow"))
        @test collect(String, JSON3.read(b).gated) == [uid, "TgtImg"]

        # an unreadable map is still a file the copy would replace: counted as gated
        write(gating_path(tgt, vn; pop_type = "flow"), "{not json")
        _, b = check(Dict{String,Any}("popType" => "flow"))
        @test "TgtImg" in collect(String, JSON3.read(b).gated)
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        empty!(_GATING_HISTORY)
    end
  end
end

# ── the pop tree says which pops are empty for want of a column (#1769) ──────────────────────────
# After a copy, a pop filtering on `clusters.<run>` on an image outside that run read 0 in the
# Population Manager with no reason. Every tree payload now carries `missingColumns` (path → the
# absent columns), from column names only: the pop tree GET, the mutation response, and the broadcast.
@testset "API: pop tree payload names the columns a population is missing" begin
  if !api_have_fixture(api_fixture("testpr"))
    @test_skip "testpr fixture missing"
  else
    dir = mktempdir()
    proj = joinpath(dir, "testpr")
    cp(api_fixture("testpr"), proj)
    rm(joinpath(proj, "1", "KDIeEm", "gating"); recursive = true, force = true)
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    empty!(_GATING_HISTORY)
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        base = Dict{String,Any}("projectUid" => "testpr", "imageUid" => "KDIeEm",
                                "valueName" => "B", "popType" => "flow")
        post(h, extra) = h(Vector{UInt8}(JSON3.write(merge(base, extra))))
        filt(col) = Dict{String,Any}("filter" => Dict{String,Any}("measure" => col, "fun" => "gt", "values" => 0))
        _, b = post(api_gating_pop_add, merge(Dict{String,Any}("name" => "tracked"), filt("track_id")))
        @test isempty(JSON3.read(b).missingColumns)                 # every column present ⇒ empty map
        post(api_gating_pop_add, merge(Dict{String,Any}("name" => "immune", "parent" => "/tracked"),
                                       filt("clusters.immune")))
        _, b = post(api_gating_pop_add, merge(Dict{String,Any}("name" => "T", "parent" => "/tracked/immune"),
                                              filt("track_id")))
        mc = JSON3.read(b).missingColumns                           # the mutation response
        @test Set(String.(keys(mc))) == Set(["/tracked/immune", "/tracked/immune/T"])
        @test collect(String, mc[Symbol("/tracked/immune/T")]) == ["clusters.immune"]

        q = join(("$k=$v" for (k, v) in base), "&")
        st, b = api_gating_pop_tree(HTTP.Request("GET", "/api/gating/pop-tree?" * q))
        @test st == 200
        mc = JSON3.read(b).missingColumns                           # the pop-tree GET
        @test Set(String.(keys(mc))) == Set(["/tracked/immune", "/tracked/immune/T"])
        @test collect(String, mc[Symbol("/tracked/immune")]) == ["clusters.immune"]
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
        empty!(_GATING_HISTORY)
    end
  end
end

# An image with no cell table — not segmented yet, or segmenting while the open gate plot polls —
# answers an EMPTY plot on every gate-plot read, not a 500 per request ("No labelProps …").
@testset "API: gate plot reads on an image with no cell table" begin
    dirs = Cecelia.cecelia_conf()["dirs"]
    old  = get(dirs, "projects", nothing)
    dirs["projects"] = mktempdir()
    try
        proj = create_project!(name = "api-plot-unsegmented")
        img  = add_image!(add_set!(proj; name = "s"); name = "a")
        save!(img)
        q = "projectUid=$(proj.uid)&imageUid=$(img.uid)&valueName=Tcells&popType=flow" *
            "&x=mean_intensity_0&y=mean_intensity_1&pop=root&xt=logicle&yt=logicle&autoLinear=1"
        st, body = api_gating_plotmeta(HTTP.Request("GET", "/api/gating/plotmeta?" * q))
        @test st == 200 && JSON3.read(body).n == 0
        st, body = api_gating_plotdata(HTTP.Request("GET", "/api/gating/plotdata?" * q))
        @test st == 200 && isempty(body)
        # the summary is a reasoning read: it says WHY there is nothing, rather than an empty n = 0
        st, body = api_gating_summary(HTTP.Request("GET", "/api/gating/summary?" * q))
        @test st == 400 && occursin("not segmented", String(body))
    finally
        old === nothing ? delete!(dirs, "projects") : (dirs["projects"] = old)
    end
end

# ── pop/update with `paths` — the manager's "all" viewer toggle as ONE write ─────────────────────
# One request for every population: one save, one broadcast, so the viewer refetches once instead of
# once per population. All or nothing: an unknown path writes nothing.
@testset "API: pop/update paths sets show on every population in one write" begin
  if !api_have_fixture(api_fixture("testpr"))   # MAINT-EXEMPT: route plumbing, the assertions read only the show flags written
    @test_skip "testpr fixture missing"
  else
    dir = mktempdir()
    proj = joinpath(dir, "testpr")   # MAINT-EXEMPT: route plumbing, as above
    cp(api_fixture("testpr"), proj)   # MAINT-EXEMPT: route plumbing, as above
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        vn = "B"
        base = Dict{String,Any}("projectUid" => "testpr", "imageUid" => "KDIeEm",
                                "valueName" => vn, "popType" => "flow")
        post(h, extra) = h(Vector{UInt8}(JSON3.write(merge(base, extra))))
        gate(xmax) = Dict{String,Any}("kind" => "rectangle", "x_channel" => "c1", "y_channel" => "c2",
                                      "x_min" => 0.0, "x_max" => xmax, "y_min" => 0.0, "y_max" => 1.0)
        shown() = Dict(p => pop_at(m, p).show for m in (load_pop_tree(joinpath(proj, "1", "KDIeEm"), vn; pop_type = "flow"),)
                       for p in pop_paths(m))
        for (n, par) in (("a", "root"), ("b", "/a"), ("c", "root"))
            post(api_gating_pop_add, Dict{String,Any}("name" => n, "parent" => par, "gate" => gate(1.0)))
        end
        st, _ = post(api_gating_pop_update, Dict{String,Any}("paths" => ["/a", "/a/b"], "show" => false))
        @test st == 200
        @test shown() == Dict("/a" => false, "/a/b" => false, "/c" => true)
        # an unknown path: 404, and nothing written
        st, _ = post(api_gating_pop_update, Dict{String,Any}("paths" => ["/c", "/nope"], "show" => false))
        @test st == 404 && shown()["/c"]
        st, _ = post(api_gating_pop_update, Dict{String,Any}("paths" => ["/c"]))
        @test st == 400
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
  end
end
