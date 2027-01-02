# Time params (tasks/task/time_params.jl): minutes / µm-per-min settings run as frames per image.
# Expected values come from the definitions in docs/todo/TIME_PARAMS_PLAN.md → Design 4: whole
# intervals rounded down, "missed" = intervals − 1, "points" = intervals + 1, then floor and cap.

_tp(kind; extra...) = Dict{String,Any}("key" => "k", "label" => "K", "type" => "float", "unit" => "min",
                                       "default" => 1.0, "timeAs" => kind, (string(k) => v for (k, v) in extra)...)

@testset "frames_in — whole intervals, rounded down" begin
    @test frames_in(1.0, 0.25) == 4
    @test frames_in(0.9, 0.25) == 3
    @test frames_in(0.75, 0.25) == 3          # 0.75 / 0.25 is 2.9999… in Float64; still 3
    @test frames_in(0.1, 0.25) == 0
    @test frames_in(1.0, 0.0) == 0 && frames_in(-1.0, 0.25) == 0
    # the tracklet window shares the rule: "5 min" on 2-min frames measures 4
    @test window_span(5.0, 2.0) == 4.0 && window_span(6.0, 2.0) == 6.0
end

@testset "time_param_frames — what each timeAs counts" begin
    f(p, v, ts) = Cecelia.time_param_frames(p, Dict{String,Any}("k" => v), ts).frames
    # interval: a frame difference — 1.25 min at 15 s/frame is 5 frames apart
    @test f(_tp("interval"), 1.25, 0.25) == 5
    # missed: a 1 min gap at 15 s/frame is 4 intervals, so 3 unobserved frames between detections
    @test f(_tp("missed"), 1.0, 0.25) == 3
    @test f(_tp("missed"), 6.0, 2.0) == 2
    @test f(_tp("missed"), 0.25, 0.25) == 0      # one interval: consecutive detections, nothing missed
    # points: N detections span N − 1 intervals — 1 min at 15 s/frame needs 5 detections
    @test f(_tp("points"), 1.0, 0.25) == 5
    @test f(_tp("points"), 10.0, 2.0) == 6
    # the same minutes are a different frame count on a different movie — the point of the role
    @test f(_tp("interval"), 3.0, 0.25) == 12 && f(_tp("interval"), 3.0, 1.0) == 3
end

@testset "time_param_frames — floor, cap, default and log line" begin
    floor3 = _tp("points"; minFrames = 3)
    r = Cecelia.time_param_frames(floor3, Dict{String,Any}("k" => 1.0), 2.0)   # 0 intervals + 1 = 1
    @test r.frames == 3 && occursin("floor of 3", r.note)
    cap10 = _tp("missed"; maxFrames = 10)
    r = Cecelia.time_param_frames(cap10, Dict{String,Any}("k" => 60.0), 0.25)  # 240 − 1 = 239
    @test r.frames == 10 && occursin("capped at 10", r.note)
    # absent → the spec default (1 min), and the note names minutes, frames and interval
    r = Cecelia.time_param_frames(_tp("interval"), Dict{String,Any}(), 0.25)
    @test r.frames == 4
    @test occursin("1 min", r.note) && occursin("4 frames", r.note) && occursin("15 s/frame", r.note)
    # a string value (a form's raw text) parses
    @test Cecelia.time_param_frames(_tp("interval"), Dict{String,Any}("k" => "2"), 1.0).frames == 2
    @test_throws ArgumentError Cecelia.time_param_frames(_tp("seconds"), Dict{String,Any}(), 1.0)
end

@testset "time_param_frames — a value saved before minutes runs as frames, unchanged" begin
    p = _tp("missed"; framesKey = "maxLost", maxFrames = 10, minFrames = 1)
    for ts in (0.25, 2.0)          # the interval no longer matters: frames are frames
        r = Cecelia.time_param_frames(p, Dict{String,Any}("maxLost" => 3, "k" => 1.0), ts)
        @test r.frames == 3 && occursin("maxLost", r.note)
    end
    # not floored (an old 0 stays 0), but still capped at what the tool accepts
    @test Cecelia.time_param_frames(p, Dict{String,Any}("maxLost" => 0), 1.0).frames == 0
    @test Cecelia.time_param_frames(p, Dict{String,Any}("maxLost" => 15), 1.0).frames == 10
    # a spec naming a framesKey still converts minutes when the params never held the old key
    @test Cecelia.time_param_frames(p, Dict{String,Any}("k" => 1.0), 0.25).frames == 3
    # a 1 min/frame interval reads in minutes, not as 60 s
    @test occursin("at 1 min/frame", Cecelia.time_param_frames(_tp("interval"), Dict{String,Any}(), 1.0).note)
end

@testset "speed_param_distance — µm/min × interval; old µm/frame as stored" begin
    p = Dict{String,Any}("key" => "maxSpeed", "label" => "Max speed", "unit" => "um/min", "type" => "float",
                         "default" => 80.0, "framesKey" => "maxSearchRadius")
    @test Cecelia.speed_param_distance(p, Dict{String,Any}(), 0.25).distance ≈ 20.0
    @test Cecelia.speed_param_distance(p, Dict{String,Any}("maxSpeed" => 15), 2.0).distance ≈ 30.0
    r = Cecelia.speed_param_distance(p, Dict{String,Any}("maxSearchRadius" => 20, "maxSpeed" => 15), 2.0)
    @test r.distance ≈ 20.0 && occursin("maxSearchRadius", r.note) && r.stored
    @test !Cecelia.speed_param_distance(p, Dict{String,Any}(), 0.25).stored
    @test_throws ArgumentError Cecelia.speed_param_distance(Cecelia.BayesianTracking(), "nope", Dict{String,Any}(), 1.0)
    @test_throws ArgumentError Cecelia.time_param_frames(Cecelia.BayesianTracking(), "nope", Dict{String,Any}(), 1.0)
end

@testset "a time unit is sign-checked like a length, but its default is never scaled" begin
    p = Dict{String,Any}("key" => "k", "type" => "float", "unit" => "min", "min" => 0.25, "max" => 5, "default" => 1.0)
    Cecelia._validate_range("k", 40.0, p)          # past the slider span: allowed, as for µm
    @test true
    @test_throws Cecelia.ParamValidationError Cecelia._validate_range("k", 0.0, p)  # floor > 0 ⇒ 0 means nothing
    @test Cecelia._clamp_to_range(-1.0, p) == 0.25
    s = Dict{String,Any}("key" => "v", "type" => "float", "unit" => "um/min", "min" => 0, "max" => 200, "default" => 80.0)
    Cecelia._validate_range("v", 500.0, s); @test true
    @test_throws Cecelia.ParamValidationError Cecelia._validate_range("v", -1.0, s)
    # `_is_length_param` gates default scaling — a duration or a speed must not pass it
    @test !Cecelia._is_length_param(p) && !Cecelia._is_length_param(s)
    @test Cecelia._is_unit_param(p) && Cecelia._is_unit_param(s)
    @test Cecelia._scaled_default(p, 1.0, 0.1) == 1.0
end

@testset "_spec_param finds a param inside a section" begin
    t = Cecelia.BayesianTracking()
    @test Cecelia._spec_param(t, "timeThreshMin")["key"] == "timeThreshMin"   # under Advanced
    @test Cecelia._spec_param(t, "nope") === nothing
end

# A Methods sentence states what ran: minutes for a run in minutes, the stored number in its old unit
# for one saved before (`framesKey`) — never the new default, which that run did not use.
@testset "Methods text of a run saved in frames says its frames" begin
    fn = "tracking.bayesian_tracking"
    entry(p) = [Dict{String,Any}("fun" => fn, "valueName" => "default", "status" => "done", "taskId" => "t1",
                                 "at" => "2026-11-01T10:00:00",      # the log holds every other setting
                                 "params" => merge(Dict{String,Any}("popsToTrack" => Any["T/qc"], "distThresh" => 10, "trackBranching" => false), p))]
    old = Dict{String,Any}("maxSearchRadius" => 10, "maxLost" => 1, "timeThresh" => 2, "minTimepoints" => 4)
    @test occursin("maximum speed 80 µm/min, search radius never under 5 µm, matches fading over gaps of 1 min (within 1–10 frames) with at most 5 missed frames bridged, track ends joined if within 10 µm and 1.25 min (never under 1 frame), tracks of at least 1 min (never under 3 timepoints)",
                   Cecelia._mr_methods_text(fn, entry(Dict{String,Any}("maxSpeed" => 80, "maxGapMin" => 1, "timeThreshMin" => 1.25, "minDurationMin" => 1))))
    # a log with neither spelling is from before: the old defaults ran
    @test occursin("within 10 µm and 5 frames, tracks of at least 5 timepoints", Cecelia._mr_methods_text(fn, entry(Dict{String,Any}())))
    said = "maximum speed 10 µm/frame, matches fading over gaps of 1 frame with at most 5 missed frames bridged, track ends joined if within 10 µm and 2 frames, tracks of at least 4 timepoints"
    @test occursin(said, Cecelia._mr_methods_text(fn, entry(old)))
    # re-run from the form: the log holds the filled minutes default too; the stored frames ran
    @test occursin(said, Cecelia._mr_methods_text(fn, entry(merge(old, Dict{String,Any}("maxGapMin" => 1.0, "maxSpeed" => 80.0)))))
    # from 0.2.16 a track is cut at the allowed gap, and the sentence says so
    now = entry(Dict{String,Any}("maxSpeed" => 80, "maxGapMin" => 1, "timeThreshMin" => 1.25, "minDurationMin" => 1))
    now[1]["ceceliaVersion"] = "0.2.16"
    @test occursin("gaps of at most 1 min (within 1–10 frames), track ends joined if within 10 µm and the shorter of that gap and 1.25 min", Cecelia._mr_methods_text(fn, now))
    @test !occursin("5 missed frames", Cecelia._mr_methods_text(fn, now))
    # images that disagree: both frame counts; frames on some and minutes on others: no sentence
    @test occursin("within 10 µm and 1 frame (2 images) or 3 frames (1 image)",
                   Cecelia._mr_methods_text(fn, entry(old), Dict{String,Any}("timeThresh" => [(1, 2), (3, 1)])))
    @test Cecelia._mr_methods_text(fn, entry(old), Dict{String,Any}("timeThresh" => [(1, 2), (nothing, 1)])) === nothing
end

# An empty value among the images that disagree is said only where the spec says what it means.
@testset "Methods text says an empty value only where its meaning is declared" begin
    p = Dict{String,Any}("type" => "channelSelection"); q = merge(p, Dict{String,Any}("emptyText" => "the first channel"))
    @test !Cecelia._mr_sayable([Any["GFP"], Any[]], p)
    @test Cecelia._mr_spread_text([(5, 2), (nothing, 1)], nothing) == "5 (2 images) or not recorded (1 image)"
    @test Cecelia._mr_spread_text([(Any["GFP"], 1), (nothing, 1)], q) == "GFP (1 image) or the first channel (1 image)"
    @test !Cecelia._mr_sayable([Any["GFP"], nothing], p) && Cecelia._mr_sayable([5, nothing], nothing)
    @test Cecelia._mr_sayable([Any["GFP"], Any["SHG"]], p) && Cecelia._mr_sayable([Any["GFP"], Any[]], q)
end

# No population picked = the whole segmentation was tracked: the sentence says so, settings and all.
@testset "Methods text of a run with no population names the whole segmentation" begin
    for fn in ("tracking.bayesian_tracking", "tracking.bayesian_track_measures"), pops in (Any[], nothing, "NONE")   # "NONE": the picker before it took a list
        params = Dict{String,Any}("maxSpeed" => 80, "maxGapMin" => 1, "timeThreshMin" => 1.25, "minDurationMin" => 1)
        pops === nothing || (params["popsToTrack"] = pops)
        run = [Dict{String,Any}("fun" => fn, "valueName" => "popa", "status" => "done", "taskId" => "t1",
                                "at" => "2026-12-01T10:00:00", "params" => params)]
        @test startswith(something(Cecelia._mr_methods_text(fn, run), ""), "All segmented (popa) cells were tracked with btrack (maximum speed 80")
        mixed = Dict{String,Any}("popsToTrack" => [(Any[], 2), (Any["T/qc"], 1)])
        @test startswith(something(Cecelia._mr_methods_text(fn, run, mixed), ""), "All segmented (popa) (2 images) or qc (1 image) cells")
    end
end

# Bayesian tracking's frames at each image's interval (`_at_interval`). Expected values from the
# definitions: missed = whole intervals − 1, points = intervals + 1, interval = intervals; radius =
# µm/min × min/frame, never below `minSearchRadius`; an old key runs as stored (rounded, capped).
@testset "Bayesian tracking runs its minutes as frames at each interval" begin
    t = Cecelia.BayesianTracking()
    run(params, ts) = Cecelia._at_interval(t, Cecelia.parse_bayesian_tracking_params(params), params, ts)
    # the reference 15 s/frame: the new defaults give the old frame defaults back
    q = run(Dict{String,Any}(), 0.25)
    @test (q.maxLost, q.timeThresh, q.minTimepoints, q.maxSearchRadius) == (3, 5, 5, 20.0)
    # 10 s/frame: 6 intervals in 1 min, 7.5 → 7 in 1.25 min; 80 µm/min × 1/6 min
    q = run(Dict{String,Any}(), 1 / 6)
    @test (q.maxLost, q.timeThresh, q.minTimepoints) == (5, 7, 7) && q.maxSearchRadius ≈ 80 / 6
    # 2 min/frame: no whole interval in 1 min → the floors (1 gap, 1 frame apart, 3 detections)
    q = run(Dict{String,Any}(), 2.0)
    @test (q.maxLost, q.timeThresh, q.minTimepoints, q.maxSearchRadius) == (1, 1, 3, 160.0)
    # 2 s/frame: 80 µm/min allows 2.67 µm/frame, raised to the 5 µm minimum
    @test run(Dict{String,Any}(), 2 / 60).maxSearchRadius == 5.0
    # the gap is capped where btrack refuses (max_lost ≤ 10)
    @test run(Dict{String,Any}("maxGapMin" => 5.0), 0.25).maxLost == 10
    # saved before minutes: frames and µm/frame run as stored — the radius below the minimum too
    old = Dict{String,Any}("maxLost" => 4, "timeThresh" => 6, "minTimepoints" => 2, "maxSearchRadius" => 2.0)
    q = run(old, 2.0)
    @test (q.maxLost, q.timeThresh, q.minTimepoints, q.maxSearchRadius) == (4, 6, 2, 2.0)
    # every conversion is logged
    lines = String[]
    Cecelia._at_interval(t, Cecelia.parse_bayesian_tracking_params(Dict{String,Any}()), Dict{String,Any}(), 2 / 60;
                         on_log = l -> push!(lines, l))
    @test length(lines) == 4 && any(occursin("raised to the minimum 5 µm", l) for l in lines)
end

# The aggregates' link gap and look back are frame differences (whole intervals, at least 1); the motif
# window counts detections (intervals + 1, at least 3) and is one number for all pooled images.
@testset "aggregate linking in minutes, at each image's interval" begin
    t = Cecelia.DetectAggregates()
    img(secs) = (i = Cecelia.CciaImage(); secs === nothing || (i.meta["TimeIncrement"] = secs; i.meta["TimeIncrementUnit"] = "second"); i)
    lines = String[]
    run(params, secs) = (p = Cecelia._link_frames(t, Cecelia.parse_detect_aggregates_params(params), img(secs), params;
                                                  on_log = l -> push!(lines, l));
                         p === nothing ? nothing : (p.linkFrames, p.precededFrames))
    @test run(Dict{String,Any}(), 15) == (3, 12)      # the reference interval gives the old defaults
    @test run(Dict{String,Any}(), 60) == (1, 3)       # 0.75 min is no whole interval → 1; 3 min → 3
    @test run(Dict{String,Any}("linkGapMin" => 4, "lookBackMin" => 10), 120) == (2, 5)
    old = Dict{String,Any}("linkFrames" => 4, "precededFrames" => 7)
    @test run(old, 120) == (4, 7) && run(old, nothing) == (4, 7)
    # minutes on a movie with no recorded interval: refused, never read as 1 min/frame
    @test run(Dict{String,Any}(), nothing) === nothing && occursin("no frame interval", last(lines))
end

@testset "motif window in minutes: one window for the pooled images" begin
    t = Cecelia.MotifDiscovery()
    w(params, ts...) = Cecelia._motif_window(t, params, collect(Float64, ts))
    @test w(Dict{String,Any}(), 0.25, 0.25)[1] == 8
    @test w(Dict{String,Any}("windowMin" => 5), 0.5)[1] == 11
    @test w(Dict{String,Any}(), 2.0)[1] == 3                               # the fewest a motif means anything at
    @test w(Dict{String,Any}(), 0.25, 0.2501)[1] == 8                      # one interval, measured twice
    got, why = w(Dict{String,Any}(), 0.25, 0.5)
    @test got === nothing && occursin("15 s to 30 s", why)
    @test w(Dict{String,Any}("windowSize" => 12), 0.25, 0.5)[1] == 12      # saved in frames: as it ran
end

@testset "every setting that replaced a frame setting names the old default" begin
    for (fn, task) in Cecelia._BUILTIN_TASKS, sp in Cecelia._task_specs(task), p in Cecelia._frames_params(sp)
        @test (fn, p["key"], get(p, "framesDefault", nothing) isa Real) == (fn, p["key"], true)
    end
end

# The form banks a section's settings nested: minutes it holds there are not "missing", so an older
# run's frames are not put beside them.
@testset "banked minutes in a section keep the run log's old frames out" begin
    proj = create_project!(name = "banked-frames-$(rand(1000:9999))")
    img = add_image!(add_set!(proj; name = "s"); name = "img"); save!(img)
    fn = "tracking.bayesian_track_measures"
    append_run_log!(img, fn, "default", "done", Dict{String,Any}("maxLost" => 2, "timeThresh" => 9))
    banked(hit) = Cecelia._banked_as_ran(img._dir, fn, "default", Dict{String,Any}("maxGapMin" => 1.0, hit...))
    p = banked(["advanced" => Dict{String,Any}("timeThreshMin" => 4.0)])
    @test !haskey(p, "timeThresh") && !haskey(p, "maxLost") && p["advanced"]["timeThreshMin"] == 4.0
    @test banked([])["timeThresh"] == 9                  # held in neither: what the run used
    rm(proj.root; recursive = true)
end

# A composite's record leaves out the time settings its node did; a replay that overrides one states
# them all. Only the overridden one is a change.
@testset "a replay's log names only the time settings that changed" begin
    tmpl(ps) = ChainTemplate("x", [ChainNode(id = "t", fn = "tracking.bayesian_track_measures", scope = "image",
                                             params = Dict{String,Any}(ps))], ChainEdge[])
    run(ps, rec) = Cecelia.ChainRun("rid", "x", "p", String[], tmpl(ps), "h", Dict{String,Dict{String,Cecelia.ImageNodeState}}(),
                                    time(), "", "", Dict{String,String}(), "", ReentrantLock(),
                                    Dict{String,Base.Event}(), Dict{String,Bool}()) |>
                    r -> (r.node_params = Dict{String,Any}("t" => Dict{String,Any}(rec)); r)
    times = ["maxLost", "maxGapMin", "minTimepoints", "minDurationMin", "timeThresh", "timeThreshMin", "maxSearchRadius", "maxSpeed"]
    function drift(ps, rec, ov)
        now = Cecelia._apply_overrides(only(tmpl(ps).nodes), Dict{String,Any}("t" => Dict{String,Any}(ov)))
        step = Cecelia._task_from_fun_name("tracking.bayesian_track_measures")
        now = Cecelia.resolve_params_unscoped(step, now; um_scale = 1.0)
        lines = String[]
        # the source's record: the same run less the time settings its node left out
        was = merge(filter(kv -> !(first(kv) in times), now), Dict{String,Any}(rec))
        Cecelia._log_replay_drift(run(ps, was), run(ps, now), l -> push!(lines, l))
        sort!([split(l, "step t ")[2] for l in lines])
    end
    # a node in minutes that names nothing ran 1 min; the override brings the old key
    @test drift([], [], ["maxLost" => 2]) == ["'maxGapMin' was 1 there, now nothing", "'maxLost' was nothing there, now 2"]
    @test drift([], [], ["maxLost" => 3]) == ["'maxGapMin' was 1 there, now nothing", "'maxLost' was nothing there, now 3"]
    # a node saved in frames ran the old defaults
    @test drift(["maxLost" => 3], ["maxLost" => 3], ["maxLost" => 2]) == ["'maxLost' was 3 there, now 2"]
end
