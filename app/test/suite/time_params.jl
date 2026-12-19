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
    @test r.distance ≈ 20.0 && occursin("maxSearchRadius", r.note)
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
    @test Cecelia._spec_param(t, "timeThresh")["key"] == "timeThresh"   # under Advanced
    @test Cecelia._spec_param(t, "nope") === nothing
end
