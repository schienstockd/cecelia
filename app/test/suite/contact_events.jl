# "Around a contact" (`contact_event_data`): what a dot is, what is left out of each view, and the counts.

using Statistics: mean

_cev(rows) = DataFrame([(uID = u, value_name = "B", pop = p, track_id = t, event = e, first = 0, last = 0, phase = ph, lo = 0, hi = 0,
                         value = Float64(v), speed = 1.0, reference = Float64(ref), n_reference = 1, reason = why) for (u, p, t, e, ph, v, ref, why) in rows])

@testset "events average to their track, tracks to their image" begin
    # u1: track 1 has three contacts at 1, track 2 one at 5 → tracks 1 and 5. u2: one at 11
    d = _cev([("u1", "/A", 1, 1, "before", 1, 0, ""), ("u1", "/A", 1, 2, "before", 1, 0, ""), ("u1", "/A", 1, 3, "before", 1, 0, ""),
              ("u1", "/A", 2, 1, "before", 5, 0, ""), ("u2", "/A", 1, 1, "before", 11, 0, ""), ("u2", "/A", 7, 1, "before", NaN, NaN, "startUnseen"),
              ("u1", "/A", 1, 1, "after", 99, 0, "")])
    s = contact_event_summary(d, "speed", "boxplot"; cross = true)
    @test sort(only(s["series"])["points"]) == [3, 11]
    c = only(s["eventCounts"])
    @test (c["n"], c["nTracks"], c["nImages"], c["value"]) == (5, 3, 2, 7) && c["leftOut"] == Dict("startUnseen" => 1)
    # two images of one mouse are one dot; on one image each track is
    @test only(contact_event_summary(d, "speed", "boxplot"; cross = true, unit_map = Dict("u1" => "m", "u2" => "m"))["series"])["points"] == [7]
    @test sort(only(contact_event_summary(d[d.uID .== "u1", :], "speed", "points")["series"])["points"]) == [1, 5]
    # groups: an image attribute
    g = contact_event_summary(d, "speed", "boxplot"; cross = true, attr_map = Dict("u1" => "WT", "u2" => "KO"))
    @test Dict(x["uID"] => x["points"] for x in g["series"]) == Dict("WT" => [3], "KO" => [11])
    @test Dict(x["uID"] => x["leftOut"] for x in g["eventCounts"]) == Dict("WT" => Dict(), "KO" => Dict("startUnseen" => 1))
end

@testset "phases side by side: complete contacts only, in order" begin
    ev(t, b, i, a; why = "", ref = 1) = [("u1", "/A", t, 1, "before", b, ref, isnan(b) ? "startUnseen" : ""), ("u1", "/A", t, 1, "during", i, ref, ""),
                                 ("u1", "/A", t, 1, "after", a, ref, isnan(a) ? "endUnseen" : "")]
    d = _cev([ev(1, 2, 4, 6); ev(2, 2, 4, 8); ev(3, NaN, 4, NaN); ev(4, 9, 9, NaN)])
    s = contact_event_summary(d, "speed", "boxplot"; view = "phases")
    @test [x["group"] for x in s["series"]] == ["before", "during", "after"] && [x["n"] for x in s["series"]] == [2, 2, 2]
    @test [c["phase"] for c in s["eventCounts"]] == ["before", "during", "after"]
    # a contact missing two phases is counted once, under the first
    @test all(c -> c["leftOut"] == Dict("startUnseen" => 1, "endUnseen" => 1), s["eventCounts"])
    # each phase alone keeps what has it
    @test only(contact_event_summary(d, "speed", "boxplot"; view = "before")["series"])["n"] == 3
    # difference: against the reference, which has to be there
    r = Cecelia.event_rows(d, "speed"; view = "during", readout = "difference")
    @test r.shown == [3, 3, 3, 8] && all(isempty, r.left_out)
    r = Cecelia.event_rows(_cev(ev(1, 2, 4, 6; ref = NaN)), "speed"; view = "phases", readout = "difference")
    @test all(==("noReference"), r.left_out) && all(isnan, r.shown)
end

@testset "speed is read in the plane or in 3D as the stored track speeds were" begin
    tr = Cecelia.Track(1, [0.0, 0.5, 1.5], Float64[0 0 0; 3 4 12; 3 4 12], 0.5)
    at(v) = Cecelia._stored_in_plane([(tr, [7, 8, 9])], Dict(7 => NaN, 8 => v, 9 => 0.0))
    @test at(10.0) === true && at(26.0) === false && at(NaN) === false
    @test Cecelia._stored_in_plane([(tr, [7, 8, 9])], Dict{Int,Float64}()) === nothing
end

@testset "around a contact on a tracked image" begin
    C = "live.cell.contact#flow./T"
    # odd tracks are in contact in their fourth frame, even ones never; 15 s a frame
    b = _bout_image((t, k, f) -> (isodd(t) && k == 3 ? 1.0 : 0.0, 5.0, 1.0); time_step_s = 15)
    cells = label_props(b.img; value_name = b.vn) |> select_cols(["track_id", "centroid_t", "area", C]) |> as_df
    of(t) = (c = sort(cells[isequal.(cells.track_id, t), :], :centroid_t); (Int.(c.centroid_t), c.area))
    ask(; kw...) = contact_event_data([b.img], ["bouts"], "live", [(b.vn, "_tracked")], "boxplot"; flag = C, around = 0.5, kw...)
    r = ask(measure = "area", raw = true); rows = [x for x in r["eventRows"] if x["phase"] == "before" && isempty(x["reason"])]
    @test !isempty(rows) && all(x -> isodd(x["track_id"]), r["eventRows"])
    touched = Set(cells.track_id[isequal.(cells[!, C], 1)])
    free = [of(t) for t in unique(cells.track_id) if Cecelia.is_track_id(t) && !(t in touched)]
    for x in rows
        fs, area = of(x["track_id"]); at(f, lo) = findall(in(lo:lo+2), f)
        @test x["hi"] == x["lo"] + 2 && x["value"] ≈ mean(area[at(fs, x["lo"])])
        ref = [mean(a[at(f, x["lo"])]) for (f, a) in free if x["lo"] in f && x["hi"] in f]
        @test x["n_reference"] == length(ref) && (isempty(ref) ? isnan(x["reference"]) : x["reference"] ≈ mean(ref))
    end
    s = ask(measure = "area")
    @test only(s["series"])["n"] == length(rows) == only(s["eventCounts"])["n"] && s["spans"] == [0.5, 0.5]
    @test (s["eventView"], s["eventReadout"], s["eventFlag"], s["measureType"]) == ("before", "value", C, "numeric")
    v = ask(measure = "speed"); @test !isempty(v["series"]) && v["nInPlane"] + v["nIn3D"] == 1 && !haskey(s, "nInPlane")
    # an image the plot leaves out (it lacks a population) is out of the export, the minutes and the 2D/3D count too
    alone = _bout_image((t, k, f) -> (isodd(t) && k == 3 ? 1.0 : 0.0, 5.0, 1.0); time_step_s = 12)
    props = dirname(Cecelia.img_label_props_path(b.img, b.vn))
    for f in (".h5ad", "__tracks.h5ad"); cp(joinpath(props, b.vn * f), joinpath(props, "two" * f)); end
    b.img.label_props["two"] = "two.h5ad"
    both(shared; kw...) = contact_event_data([b.img, alone.img], ["u1", "u2"], "live", [(b.vn, "_tracked"), ("two", "_tracked")], "boxplot"; flag = C,
                                             around = 0.5, measure = "speed", cross = true, unit_map = Dict("u1" => "m", "u2" => "m"), shared_images = shared, kw...)
    all2, one = both(false), both(true)
    @test all2["nInPlane"] + all2["nIn3D"] == 2 && all2["spans"][1] < 0.5 && Set(e["uID"] for e in both(false; raw = true)["eventRows"]) == Set(["u1", "u2"])
    @test one["nInPlane"] + one["nIn3D"] == 1 && one["spans"] == [0.5, 0.5] && Set(e["uID"] for e in both(true; raw = true)["eventRows"]) == Set(["u1"])
    # nothing to draw is an answer with its reasons, not an error
    e = ask(measure = "speed", around = 500); @test isempty(e["series"]) && only(e["eventCounts"])["n"] == 0
    @test ask(measure = "speed", flag = "live.cell.contact#none")["nSkipped"] == 1
    # refused by name: a window too short for a turn, a phase straightness lacks, and what a contact changes by definition
    @test_throws "at least 0.5 min" ask(measure = "speed", around = 0.25)
    @test_throws "Straightness" ask(measure = "straightness", view = "during")
    @test_throws "can't be read around a contact" ask(measure = "live.cell.min_distance#flow./T")
    @test_throws "can't be read around a contact" ask(measure = "live.cell.hmm.state.m")
    @test_throws "not a contact" ask(measure = "speed", flag = "area")
    @test_throws "view must be" ask(measure = "speed", view = "later")
end
