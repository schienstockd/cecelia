# *Update measures* (app/src/label_update.jl, app/src/tasks/segment/update_measures.jl): the drawn edits go
# into the mask and the table, together, whenever the process dies.

# An image with a pretend mask and table (one text file each) and one drawn edit, and an update of them
# ready to swap in.
function _update_case(dir; vn = "A", img = CciaImage(; uid = "upd", name = "u", dir = mkpath(joinpath(dir, "1", "upd"))))
    write(state_file(img), JSON3.write(Dict("uid" => img.uid, "name" => "upd", "labels" => Dict(vn => ["$vn.zarr"]),
                                            "label_props" => Dict(vn => "$vn.h5ad"))))
    img = Cecelia._load_image(img._dir)
    chunk(root, text, attrs) = (mkpath(joinpath(root, "0")); write(joinpath(root, "0", "0.0"), text);
                                write(joinpath(root, ".zattrs"), attrs))
    mask = joinpath(img._dir, "labels", "$vn.zarr")
    chunk(mask, "old mask", "{}")
    halo = joinpath(img._dir, "labels", "$(vn)_halo.zarr")
    chunk(halo, "old halo", "{}")
    table = joinpath(mkpath(joinpath(img._dir, "labelProps")), "$vn.h5ad")
    write(table, "old table")
    start_label_edits!(img._dir, vn, mask; max_id = 3)
    append_label_edit!(img._dir, vn, load_label_edits(img._dir, vn); kind = "delete", t = 0, cell = 0,
                       planes = [0 => [LabelEditRun(1, 1, 2, 3, 0)]])
    st = load_label_edits(img._dir, vn)
    work = Cecelia.label_update_dir(img._dir, vn)
    chunk(joinpath(work, "mask", "$vn.zarr"), "new mask",
          JSON3.write(Dict("cecelia" => Dict("labelEdits" => Dict("log" => st.id, "seq" => st.seq)))))
    chunk(joinpath(work, "mask", "$(vn)_halo.zarr"), "new halo", "{}")
    write(joinpath(mkpath(joinpath(work, "labelProps")), "$vn.h5ad"), "new table")
    manifest = Dict{String,Any}("masks" => ["$vn.zarr", "$(vn)_halo.zarr"], "table" => "$vn.h5ad", "log" => st.id, "upTo" => st.seq,
        "taskId" => "t1", "by" => "me", "journal" => Cecelia.label_edit_journal(st.edits),
        "qc" => [(; fun = "segment.update_measures", findings = [], metrics = Dict("nEdits" => 1))],
        "afParams" => Dict("valueName" => vn))
    now() = (read(joinpath(mask, "0", "0.0"), String), read(joinpath(halo, "0", "0.0"), String), read(table, String),
             pending_label_edits(img._dir, vn, mask), length(load_label_corrections(img._dir, vn)["entries"]))
    (; img, vn, mask, table, work, manifest, now,
       commit = (; kw...) -> Cecelia.commit_label_update!(img, vn; manifest, own = "t1", unchanged = () -> true, kw...))
end
const _UPDATE_BEFORE = ("old mask", "old halo", "old table", 1, 0)
const _UPDATE_AFTER  = ("new mask", "new halo", "new table", 0, 1)

@testset "update measures — a swap cut short anywhere is finished later, once" begin
    steps = String[]
    mktempdir() do dir
        c = _update_case(dir)
        @test c.now() == _UPDATE_BEFORE
        @test c.commit(; on_step = s -> push!(steps, s)) === nothing
        @test c.now() == _UPDATE_AFTER
    end
    @test steps == ["decided", "old mask out", "mask in", "old mask out", "mask in", "table in", "edits marked", "journal", "qc", "done"]
    for stop in eachindex(steps)
        mktempdir() do dir
            c, n = _update_case(dir), Ref(0)
            @test_throws ErrorException c.commit(; on_step = _ -> (n[] += 1) == stop && error("killed"))
            finish_label_updates!(c.img)
            @test c.now() == _UPDATE_AFTER
            @test read_qc(c.img, "segment.update_measures", "A")["metrics"]["nEdits"] == 1
            @test count(e -> e["fun"] == "segment.afCells" && e["status"] == "done", read_run_log(c.img)) == 1
            @test finish_label_updates!(c.img) == 0          # and never again
            @test !any(startswith("update_"), readdir(joinpath(c.img._dir, "corrections")))
        end
    end
end

@testset "update measures — a swap that may not happen leaves everything" begin
    mktempdir() do dir
        c = _update_case(dir)
        @test c.commit(; unchanged = () -> false) !== nothing
        @test c.now() == _UPDATE_BEFORE && isdir(c.work)
        # its own run is no obstacle; a tracking run on the same cells is, a run on another set isn't
        Cecelia.open_run_log!(c.img, "segment.update_measures", "A", Dict("valueName" => "A"); task_id = "t1")
        Cecelia.open_run_log!(c.img, "tracking.bayesian_tracking", "B", Dict("valueName" => "B"); task_id = "t2")
        @test Cecelia.label_update_blocker(c.img, "A"; own = "t1") === nothing
        # …and one that only names it in a population picker is: it saves whole tables too
        Cecelia.open_run_log!(c.img, "spatialAnalysis.cellNeighbours", "", Dict("pops" => ["A/qc"]); task_id = "t3")
        @test c.commit() == "spatialAnalysis.cellNeighbours is running on 'A'"
        @test_throws "running" rename_value_name!(c.img, "A", "Z")
        @test c.now() == _UPDATE_BEFORE
        close_run_log!(c.img, "t3", "done")
        @test c.commit() === nothing
        @test c.now() == _UPDATE_AFTER
    end
end

@testset "update measures — who finishes it, and what cleans up" begin
    mktempdir() do dir
        c = _update_case(dir)
        @test_throws ErrorException c.commit(; on_step = s -> s == "old mask out" && error("killed"))
        @test !isdir(c.mask)
        # the next job on the image finishes it before it reads anything
        run_task(Cecelia._task_from_fun_name("segment.staleness_report"), c.img, Dict{String,Any}("valueName" => "A");
                 on_log = _ -> nothing)
        @test c.now() == _UPDATE_AFTER
    end
    # neither folder goes into a bundle
    @test all(Cecelia._skip_dir, ["update_A.label_update", "update_A.label_update_work"])
    mktempdir() do dir
        c = _update_case(dir)
        Cecelia.open_run_log!(c.img, "segment.update_measures", "A", Dict("valueName" => "A"); task_id = "t1")
        discard_dead_label_updates!(c.img)
        @test isdir(c.work)                                  # its run is on
        Cecelia.reap_run_log!(c.img)
        discard_dead_label_updates!(c.img)
        @test !isdir(c.work) && c.now() == _UPDATE_BEFORE
    end
end

@testset "update measures — an export takes mask and table as a pair" begin
    proj = create_project!(name = "upd-export")
    mktempdir() do out
        c = _update_case(""; img = add_image!(add_set!(proj; name = "s"); name = "i"))
        @test_throws ErrorException c.commit(; on_step = s -> s == "old mask out" && error("killed"))
        bundle = joinpath(export_project(proj.uid; out_dir = out), "1", c.img.uid)
        @test c.now() == _UPDATE_AFTER
        @test read(joinpath(bundle, "labelProps", "A.h5ad"), String) == "new table" && isfile(joinpath(bundle, "labels", "A.zarr.tar"))
        @test !any(startswith("update_"), readdir(joinpath(bundle, "corrections")))
    end
    rm(proj.root; recursive = true)
end

@testset "update measures — the log after an update" begin
    mktempdir() do dir
        c = _update_case(dir)
        seq = load_label_edits(c.img._dir, "A").seq
        c.commit()
        st = load_label_edits(c.img._dir, "A")
        @test st.seq == seq + 1                    # its own number: windows tell the new state by it
        @test isempty(st.edits) && isempty(st.undone) && st.applied && st.next_id == 4
        @test label_edits_match(st, c.mask)
        # it goes on, on the same log
        append_label_edit!(c.img._dir, "A", st; kind = "delete", t = 0, cell = 0,
                           planes = [0 => [LabelEditRun(5, 5, 1, 2, 0)]])
        @test pending_label_edits(c.img._dir, "A", c.mask) == 1
        # the mark gone, it is still the mask that update left
        write(joinpath(c.mask, ".zattrs"), "{}")
        @test pending_label_edits(c.img._dir, "A", c.mask) == 1
        # one made anew under the same name isn't, so the edit isn't its
        write(joinpath(c.mask, "0", "0.0"), "made anew")
        @test pending_label_edits(c.img._dir, "A", c.mask) == 0
    end
end

@testset "update measures — which settings it measures with again" begin
    mktempdir() do dir
        img = CciaImage(; uid = "s", name = "s", dir = mkpath(joinpath(dir, "1", "s")))
        mkpath(joinpath(dir, "0", "s", "a.zarr")); mkpath(joinpath(dir, "0", "s", "b.zarr"))
        write(state_file(img), JSON3.write(Dict("uid" => "s", "name" => "s", "labels" => Dict("A" => ["A.zarr"], "B" => ["B.zarr"]),
            "filepath" => Dict("default" => "a.zarr", "smooth" => "b.zarr", "_active" => "default"))))
        img = Cecelia._load_image(img._dir)
        ran(fn, p, status = "done") = Cecelia.append_run_log!(img, fn, get(p, "valueName", ""), status, p)
        set(im, how; g = 0.0, x = false) = Dict{String,Any}("intensityValueName" => im, "intensityMeasure" => how,
                                                            "gaussianFilter" => g, "extendedMeasures" => x)
        @test last_measure_settings(img, "A") === nothing
        ran("segment.cellposeMeasure", merge(set("smooth", "median"; g = 1.5), Dict("valueName" => "default", "outputValueName" => "A")))
        @test last_measure_settings(img, "A") == set("smooth", "median"; g = 1.5)
        ran("segment.measureLabels", merge(set("default", "mean"), Dict("outputValueName" => "B")))        # another set
        ran("segment.measureLabels", merge(set("default", "mean"), Dict("outputValueName" => "A")), "failed")
        @test last_measure_settings(img, "A") == set("smooth", "median"; g = 1.5)
        ran("segment.update_measures", merge(set("default", "mean"; x = true), Dict("valueName" => "A")))   # itself
        @test last_measure_settings(img, "A") == set("default", "mean"; x = true)
        ran("segment.correct_measures", merge(set("smooth", "mean"), Dict("valueName" => "A")))
        @test last_measure_settings(img, "A") == set("smooth", "mean")
        # a version is named only when the image has a newer one since
        mkpath(joinpath(dir, "0", "s", "c.zarr"))
        versions(latest) = commit_state!(raw -> raw["filepath"] = Dict{String,Any}("default" => "a.zarr", "_active" => "default",
            "smooth" => Dict{String,Any}("v1" => "b.zarr", "v2" => "c.zarr", "_latest" => latest)), img)
        ran("segment.measureLabels", merge(set("smooth", "mean"), Dict("outputValueName" => "A", "version" => "v1")))
        versions("v2"); img = Cecelia._load_image(img._dir)
        @test last_measure_settings(img, "A") == merge(set("smooth", "mean"), Dict("version" => "v1"))
        versions("v1"); img = Cecelia._load_image(img._dir)
        @test last_measure_settings(img, "A") == set("smooth", "mean")
        rm(joinpath(dir, "0", "s", "b.zarr"); recursive = true)                    # the image it read is gone
        @test last_measure_settings(img, "A") === nothing
    end
end

# A small measured and tracked segmentation `A` (12 cells of 10 × 10 px over 2 frames), its tasks run as the
# scheduler runs and records them. Not measured with the default settings: a re-measure with the defaults
# would move every intensity.
# What the old cockpit's `segment.correct` left behind: cells removed from the stored mask, nothing measured.
# The task is retired; a project can still hold such a mask, so `run!` below does it in its place.
const _OLD_LABEL_REMOVE_PY = raw"""
import numpy as np
import cecelia.utils.script_utils as script_utils
import cecelia.utils.zarr_utils as zarr_utils
p = script_utils.script_params()
for level in zarr_utils.open_zarr(p['mask'], mode='r+')[0]:
    for op in p['ops']:
        frame = level[op['t']]
        frame[np.isin(frame, op['ids'])] = 0
        level[op['t']] = frame
"""

function _old_label_correct!(img, p; on_log)
    script = joinpath(mktempdir(), "old_label_remove.py"); write(script, _OLD_LABEL_REMOVE_PY)
    ops = JSON3.read(p["labelOps"], Vector{Dict{String,Any}})
    @assert all(o -> o["op"] == "label.remove", ops)
    Cecelia.run_py(script, (; mask = joinpath(img._dir, "labels", p["valueName"] * ".zarr"), ops), mktempdir(); on_log) || return nothing
    Dict{String,Any}("valueName" => p["valueName"])
end

function _update_project(dir)
    img, paths = _label_import_project(dir)
    commit_state!(img) do raw
        merge!(raw, Dict{String,Any}("uid" => img.uid, "name" => "imp"))
        raw["meta"] = merge(Dict{String,Any}(string(k) => v for (k, v) in get(raw, "meta", Dict())),
                            Dict{String,Any}("SizeT" => 2))            # as an import records it
    end
    n = Ref(0)
    load() = Cecelia._load_image(img._dir)
    function run!(fn, p)
        now, task, tid = load(), Cecelia._task_from_fun_name(fn), "t$(n[] += 1)"
        p = Cecelia.resolve_run_params(task, p, now)
        pv = run_provenance(fn, now, p)
        Cecelia.open_run_log!(now, fn, string(get(p, "valueName", "")), p; task_id = tid, inputs = pv.inputs, replaces = pv.replaces)
        log = String[]
        on_log = l -> push!(log, l)
        res = task isa Cecelia.RetiredLabelCorrection ? _old_label_correct!(now, p; on_log) :
              Cecelia._run_task(task, now, merge(p, Dict{String,Any}("_task_id" => tid)); on_log)
        close_run_log!(now, tid, res === nothing ? "failed" : "done"; unchanged = Cecelia.run_unchanged(res))
        res, log
    end
    ok(r) = (r[1] === nothing && error(join(r[2], "\n")); r[1])
    measure!() = ok(run!("segment.measureLabels", Dict{String,Any}("outputValueName" => "A", "intensityValueName" => "default",
                                                                   "intensityMeasure" => "median", "gaussianFilter" => 1.0)))
    h5, mask = joinpath(img._dir, "labelProps", "A.h5ad"), joinpath(img._dir, "labels", "A.zarr")
    function table()                           # every measure, obs column and position
        lp = label_props(h5)
        sort!(lp |> select_cols([col_names(lp); setdiff(col_names(lp; data_type = :obs), ["label"])]) |>
              view_centroid_cols |> as_df, :label)
    end
    ok(run!("segment.importLabels", Dict{String,Any}("labelsPath" => paths.basePath, "outputValueName" => "A")))
    measure!()
    ids = table().label
    label_props(h5) |> v -> add_obs(v, DataFrame(label = ids, track_id = Float64.(ids .% 6))) |> save!
    start_label_edits!(img._dir, "A", mask; max_id = maximum(ids))
    edit!(kind, cell, runs; t = 0) = append_label_edit!(img._dir, "A", load_label_edits(img._dir, "A");
                                                        kind, t, cell, planes = [0 => runs])
    # the cell at column `x` of frame `t`'s first row (centres 6.5, 18.5, …)
    at(df, t, x) = only(df.label[(df.centroid_t .== t) .& (abs.(df.centroid_x .- x) .< 0.1) .& (abs.(df.centroid_y .- 6.5) .< 0.1)])
    (; img, load, run!, ok, measure!, table, h5, mask, ids, edit!, at,
       update! = () -> run!("segment.update_measures", Dict{String,Any}("valueName" => "A")))
end

@testset "update measures — end to end, twice" begin
    mktempdir() do dir
        c = _update_project(dir)
        img, ids, before = c.img, c.ids, c.table()
        @test nrow(before) == 12 && issubset(["area", "track_id", "median_intensity_0", "centroid_x"], names(before))

        @test c.ok(c.update!())["unchanged"]   # nothing drawn
        # frame 0 has a 10 × 10 cell at (2, 2) and one at (14, 2), and nothing right of x = 36
        a, b = c.at(before, 0, 6.5), c.at(before, 0, 18.5)
        new = maximum(ids) + 1
        c.edit!("delete", 0, [LabelEditRun(2, y, 10, a, 0) for y in 2:11])
        c.edit!("draw", b, [LabelEditRun(14, 12, 10, 0, b)])
        c.edit!("draw", new, [LabelEditRun(37, y, 3, 0, new) for y in 5:7])
        _, log = c.update!()
        @test any(contains("measuring $(count(==(0), before.centroid_t)) objects"), log)   # only frame 0's cells
        after = c.table()
        @test sort(after.label) == sort([setdiff(ids, a); new])
        px(id) = only(after.area[after.label .== id]) / before.area[1] * 100       # every cell began as 10 × 10
        @test px(b) ≈ 110
        @test px(new) ≈ 9
        others = setdiff(ids, [a, b])
        same(x, y) = isequal(select(x[in.(x.label, Ref(others)), :], names(before)),
                             select(y[in.(y.label, Ref(others)), :], names(before)))
        @test same(before, after)                                          # every column, every value
        @test only(after.track_id[after.label .== b]) == b % 6             # kept its id, keeps its track
        @test isnan(only(after.track_id[after.label .== new]))
        @test pending_label_edits(img._dir, "A", c.mask) == 0
        @test [e["op"] for e in load_label_corrections(img._dir, "A")["entries"]] ==
              ["label.remove", "label.draw", "label.draw"]
        @test isempty(read_qc(img, "segment.update_measures", "A")["findings"])
        run = last(filter(e -> e["fun"] == "segment.update_measures", read_run_log(img)))
        @test Cecelia._mr_correction_text("segment.update_measures", [Cecelia._mr_with_journal_ops(img, run, run["taskId"])]) ==
              "Segmentation errors were corrected by hand: 2 drawn outlines and 1 removal."

        c.edit!("delete", 0, [LabelEditRun(37, y, 3, new, 0) for y in 5:7])   # again, on the updated mask
        c.ok(c.update!())
        @test sort(c.table().label) == sort(setdiff(ids, a)) && same(before, c.table())
        @test last(filter(e -> e["fun"] == "segment.update_measures", read_run_log(img)))["params"]["intensityMeasure"] == "median"

        # no record of the settings: it asks instead of guessing
        c.edit!("delete", 0, [LabelEditRun(14, y, 10, b, 0) for y in 2:12])
        rm(Cecelia.run_log_path(img._dir))
        res, log = c.update!()
        @test res === nothing && any(contains("No record of how"), log)
        @test pending_label_edits(img._dir, "A", c.mask) == 1
    end
end

const _PASSES_PY = """
from cecelia.utils import script_utils, zarr_utils
p = script_utils.script_params()
assert zarr_utils.write_label_passes(p['mask'], p['passes'])
"""

@testset "update measures — a new cell's segmentation pass" begin
    mktempdir() do dir
        c = _update_project(dir)
        before, new = c.table(), maximum(c.ids) + 1
        a = c.at(before, 0, 6.5)
        # `a` is of pass 1, the later ids of pass 2, whose range runs past the last id left in the mask
        script = joinpath(dir, "passes.py"); write(script, _PASSES_PY)
        Cecelia.run_py(script, (; mask = c.mask, passes = [(; group = "0", from = 1, to = a),
            (; group = "1", from = a + 1, to = new + 10)]), joinpath(dir, "passes_run")) || error("no passes written")
        c.measure!()
        passes() = Dict(Int(r.label) => string(r.pass) for r in eachrow(c.table()))
        want = Dict(Int(i) => i <= a ? "1" : "2" for i in c.ids)
        @test passes() == want

        c.edit!("split", new, [LabelEditRun(8, y, 4, a, new) for y in 2:11])            # right part of `a`
        c.edit!("split", new + 1, [LabelEditRun(10, y, 2, new, new + 1) for y in 2:11]) # and that one again
        c.edit!("draw", new + 2, [LabelEditRun(37, y, 3, 0, new + 2) for y in 5:7])
        c.ok(c.update!())
        merge!(want, Dict(new => "1", new + 1 => "1", new + 2 => "unknown"))
        @test passes() == want

        c.edit!("split", new + 3, [LabelEditRun(10, y, 2, new + 1, new + 3) for y in 2:5])   # a later update
        c.ok(c.update!())
        want[new + 3] = "1"
        @test passes() == want
        c.measure!()                                       # a plain re-measure reads it off the mask
        @test passes() == want
    end
end

const _SIBLINGS_PY = """
import shutil
import numpy as np
from cecelia.utils import script_utils, zarr_utils
from cecelia.utils.segmentation_utils import halo_labels

p = script_utils.script_params()
base = zarr_utils.open_zarr(p['mask'])[0][0][:]
want = np.stack([halo_labels(frame, 3) for frame in base])
if p['grow']:                       # a halo as a segmentation writes it, and a nucleus in every cell
    core = np.stack([np.where(halo_labels((frame == 0).astype(np.uint32), 3, True) > 0, 0, frame) for frame in base])
    for path, full in ((p['halo'], want), (p['nuc'], core)):
        shutil.copytree(p['mask'], path)
        for k, level in enumerate(zarr_utils.open_zarr(path, mode='r+')[0]):
            level[:] = full[..., ::2 ** k, ::2 ** k]
else:
    halo = zarr_utils.open_zarr(p['halo'])[0][0][:]
    nuc = zarr_utils.open_zarr(p['nuc'])[0][0][:]
    assert np.array_equal(halo, want), f'{(halo != want).sum()} halo pixels differ from growing it again'
    assert np.isin(nuc[nuc > 0], base).all(), 'a nucleus of a cell that is gone'
"""

@testset "update measures — a halo and a nucleus mask follow" begin
    mktempdir() do dir
        c = _update_project(dir)
        img, before = c.img, c.table()
        beside(s) = joinpath(img._dir, "labels", "A_$s.zarr")
        script = joinpath(dir, "siblings.py"); write(script, _SIBLINGS_PY)
        siblings(grow) = (log = String[]; Cecelia.run_py(script, (; mask = c.mask, halo = beside("halo"), nuc = beside("nuc"), grow),
            joinpath(dir, "siblings_run"); on_log = l -> push!(log, l)) || error(join(log, "\n")))
        siblings(true)
        commit_state!(raw -> raw["labels"] = Dict{String,Any}("A" => ["A.zarr", "A_nuc.zarr", "A_halo.zarr"]), c.load())
        c.measure!()

        # frame 0: the first cell goes, its neighbour is drawn into the room it leaves
        a, b = c.at(before, 0, 6.5), c.at(before, 0, 18.5)
        c.edit!("delete", 0, [LabelEditRun(2, y, 10, a, 0) for y in 2:11])
        c.edit!("draw", b, [LabelEditRun(8, y, 6, 0, b) for y in 4:9])
        _, log = c.update!()
        @test any(contains("measuring $(count(==(0), before.centroid_t) - 1) objects"), log)      # only frame 0's
        siblings(false)
        got = c.table()
        @test a ∉ got.label && any(startswith("halo_"), names(got)) && any(startswith("nuc_"), names(got))
        c.measure!()                                       # the same as measuring everything from scratch
        full = c.table()
        @test got.label == full.label
        @test all(n -> isapprox(got[!, n], full[!, n]; nans = true, rtol = 1e-5), names(full))
        @test isempty(read_qc(img, "segment.update_measures", "A")["findings"])
    end
end

@testset "update measures — how the halo was made (last_halo_settings)" begin
    mktempdir() do dir
        img = CciaImage(; uid = "s", name = "s", dir = mkpath(joinpath(dir, "1", "s")))
        write(state_file(img), JSON3.write(Dict("uid" => "s", "name" => "s", "labels" => Dict("A" => ["A.zarr", "A_halo.zarr"]),
            "meta" => Dict("SizeZ" => 5, "PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5, "PhysicalSizeZ" => 2.0))))
        img = Cecelia._load_image(img._dir)
        ran(fn, p, status = "done") = (d = Dict{String,Any}(p); Cecelia.append_run_log!(img, fn, get(d, "valueName", ""), status, d))
        seg(vn, um; whole = false) = ("valueName" => "default", "outputValueName" => vn, "haloSize" => um, "haloWholeCell" => whole)
        @test Cecelia.last_halo_settings(img, "A") === nothing
        ran("segment.cellposeMeasure", seg("A", 4; whole = true))
        @test Cecelia.last_halo_settings(img, "A") == (; um = 4.0, wholeCell = true, umPerPx = 0.5)
        ran("segment.cellpose", seg("B", 9)); ran("segment.cellpose", seg("A", 9), "failed")       # another mask; one never made
        ran("segment.measureLabels", ["outputValueName" => "A"]); ran("segment.update_measures", ["valueName" => "A"])
        @test Cecelia.last_halo_settings(img, "A").um == 4.0
        ran("segment.coastal", seg("A", 2.5))
        @test Cecelia.last_halo_settings(img, "A") == (; um = 2.5, wholeCell = false, umPerPx = 0.5)
        ran("segment.branching", ["valueName" => "B", "outputValueName" => "A"])                  # branch labels, no mask
        @test Cecelia.last_halo_settings(img, "A").um == 2.5
        # a mask that is gone, its name taken over by a renamed set
        path = Cecelia.run_log_path(img)
        ran("segment.cellpose", seg("A", 9))
        es = JSON3.read(read(path, String), Vector{Dict{String,Any}}); es[end]["outputGone"] = true
        write(path, JSON3.write(es))
        @test Cecelia.last_halo_settings(img, "A").um == 2.5
        ran("segment.ridges", ["valueName" => "default", "outputValueName" => "A", "haloSize" => 0.5])
        @test Cecelia.last_halo_settings(img, "A") == (; um = 0.5, wholeCell = false, umPerPx = 0.5)
        ran("segment.importLabels", ["outputValueName" => "A"])                                   # says nothing of a halo
        @test Cecelia.last_halo_settings(img, "A") === nothing
    end
end

@testset "update measures — may the old rows stay (table_measured_as_is)" begin
    mktempdir() do dir
        img = CciaImage(; uid = "s", name = "s", dir = mkpath(joinpath(dir, "1", "s")))
        write(state_file(img), JSON3.write(Dict("uid" => "s", "name" => "s", "labels" => Dict("A" => ["A.zarr"]))))
        img = Cecelia._load_image(img._dir)
        ran(fn, p, status = "done") = Cecelia.append_run_log!(img, fn, get(p, "valueName", ""), status, p)
        measured() = ran("segment.measureLabels", Dict{String,Any}("outputValueName" => "A", "intensityValueName" => "flowRegistered",
            "intensityMeasure" => "mean", "gaussianFilter" => 0.0, "extendedMeasures" => false))
        settings = Dict{String,Any}("intensityValueName" => "flowRegistered", "intensityMeasure" => "mean",
                                    "gaussianFilter" => 0.0, "extendedMeasures" => false)
        ok(s = settings) = table_measured_as_is(img, "A", s).values
        mask() = table_measured_as_is(img, "A", settings).mask
        @test !ok()                                                                  # nothing on record
        measured(); @test ok()
        ran("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "A"))      # adds columns only
        ran("segment.branching", Dict{String,Any}("valueName" => "B", "outputValueName" => "A"))   # branch labels of the same name
        ran("segment.cellpose", Dict{String,Any}("valueName" => "reg", "outputValueName" => "B"))
        ran("segment.update_measures", Dict{String,Any}("valueName" => "A", "intensityValueName" => "flowRegistered"), "failed")
        @test ok() && mask()
        # another image picked, or another setting: those rows were measured another way
        @test !ok(merge(settings, Dict("intensityValueName" => "default"))) && !ok(merge(settings, Dict("gaussianFilter" => 1.0)))
        for (fn, p, status) in (("segment.cellpose", Dict{String,Any}("valueName" => "reg", "outputValueName" => "A"), "done"),
                                ("segment.correct", Dict{String,Any}("valueName" => "A"), "failed"),       # after its mask step
                                ("cleanupImages.flowRegister", Dict{String,Any}("valueName" => "default", "outputValueName" => "flowRegistered"), "done"))
            ran(fn, p, status); @test !ok() && mask() == (fn == "cleanupImages.flowRegister")
            measured(); @test ok()
        end
    end
end

@testset "update measures — a log begun anew under an unfinished swap keeps its edits" begin
    mktempdir() do dir
        c = _update_case(dir)
        @test_throws ErrorException c.commit(; on_step = s -> s == "table in" && error("killed"))
        start_label_edits!(c.img._dir, c.vn, c.mask; max_id = 3)
        append_label_edit!(c.img._dir, c.vn, load_label_edits(c.img._dir, c.vn); kind = "delete", t = 0, cell = 0,
                           planes = [0 => [LabelEditRun(5, 5, 1, 2, 0)]])
        # numbered as low as the edits just applied
        m = joinpath(Cecelia.label_update_dir(c.img._dir, c.vn; ready = true), "manifest.json")
        write(m, JSON3.write(merge(JSON3.read(read(m, String), Dict{String,Any}), Dict("upTo" => 1000))))
        finish_label_updates!(c.img)
        @test length(load_label_edits(c.img._dir, c.vn).edits) == 1
    end
end
