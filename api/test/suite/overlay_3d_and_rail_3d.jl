# overlay_author 3D + movie-rail 3D + VIEWER_PARITY testsets — extracted from api/test/runtests.jl.
#
# Six testsets covering the 3D half of overlay_author and the movie-rail 3D pipeline:
#  - `API: overlay_author — build_overlays3d_for on the labelProps fixture` (3D analogue).
#  - `API: movie rail — overlay context resolver + JSON serialisation`.
#  - `API: overlay_author — colourBy + colourOverrides recolour via shared state`.
#  - `API: movie rail — 3D camera payload + scale bar follow the viewer's conventions`.
#  - `API: palette + track-mode JSON is the shared source of truth for overlay_author`
#    (VIEWER_PARITY phases 1 + 2).
#
# One path expression rewritten to use API_TEST_DIR. Extracted so runtests.jl contains
# only include lines + section-header comments — same shape as app/test/suite/*.jl.

@testset "API: overlay_author — build_overlays3d_for on the labelProps fixture" begin
    # Same fixture, same wide-open pop as the overlay author's testsets: NATIVE VOXEL coords and a
    # `z` field on both points AND segments — the movie renderer's
    # shader projects them with the raycast's own camera, so they must arrive as positions.
    # Calibrated (0.5 µm x/y, 2 µm z): on 1 µm/px a µm/voxel mix-up would change nothing.
    fx = fixture_for(:cells, :movie, :calibrated)    # a fresh temp copy of the project
    if fx === nothing
        @test_skip "calibrated cell-table fixture missing"
    else
        dir = dirname(fx.project)
        old = Cecelia.cecelia_conf()["dirs"]["projects"]
        try
            Cecelia.cecelia_conf()["dirs"]["projects"] = dir
            img, err = _gating_image("testpr", "KDIeEm")
            @test err === nothing

            chb = JSON3.read(api_gating_channels(HTTP.Request("GET",
                "/api/gating/channels?projectUid=testpr&imageUid=KDIeEm&valueName=B&popType=flow"))[2])
            xchan, ychan = String(chb.columns[1]), String(chb.columns[2])
            base = Dict{String,Any}("projectUid" => "testpr", "imageUid" => "KDIeEm",
                                    "valueName" => "B", "popType" => "flow")
            gate = Dict{String,Any}("kind" => "rectangle",
                                    "x_channel" => xchan, "y_channel" => ychan,
                                    "x_min" => -1e9, "x_max" => 1e9,
                                    "y_min" => -1e9, "y_max" => 1e9)
            api_gating_pop_add(Vector{UInt8}(JSON3.write(merge(base,
                Dict{String,Any}("name" => "all3d", "colour" => "#00ff00", "gate" => gate)))))

            per_t = build_overlays3d_for(img; value_name = "B", pop_type = "flow",
                                          include_tracks = false)
            pts0, segs0 = per_t(0)
            @test pts0 !== nothing
            @test length(pts0.x) > 0
            @test length(pts0.x) == length(pts0.y) == length(pts0.z)
            @test length(pts0.colour) == length(pts0.x)
            # Positions, not pixels: the same centroids the 2D author starts from (native voxels).
            lp = label_props(img; value_name = "B")
            view_centroid_cols(lp; order = [:x, :y, :z])
            select_cols(lp, ["centroid_t"])
            df = as_df(lp)
            @test minimum(pts0.x) >= minimum(Float64.(df.centroid_x)) - 1e-9
            @test maximum(pts0.x) <= maximum(Float64.(df.centroid_x)) + 1e-9
            # exactly frame 0's centroids, z included: a µm conversion (x 0.5, z 2.0) would move them
            at0 = [round(Int, Float64(t)) == 0 for t in df.centroid_t]
            @test sort(Float64.(pts0.x)) ≈ sort(Float64.(df.centroid_x[at0]))
            @test sort(Float64.(pts0.z)) ≈ sort(Float64.(df.centroid_z[at0]))
            # Every point paints in the pop's colour — the resolver honoured the gate.
            @test all(c -> c == RGB{N0f8}(0, 1, 0), pts0.colour)
            # No tracks requested → no segments even if the fixture has `track_id`.
            @test segs0 === nothing

            # What a keyframe / 3D Record actually receives: the viewer's look through the ONE
            # translator (`_overlays_raw_from_config`), not a hand-built dict. Tracks on, pops off,
            # one track source in its own colour: the viewer draws its tails in that colour, and a head dot
            # on each tracked cell in it too (`_track_heads` — no population draws them a dot here).
            look = Dict{String,Any}("showTracks" => true, "showGatedTracks" => true,
                                    "showPopulations" => false, "popType" => "flow",
                                    "popValueName" => "B", "tailLength" => 5,
                                    "trackColourMode" => "solid",
                                    "trackSources" => Dict{String,Any}(
                                        "B" => Dict{String,Any}("visible" => true, "colour" => "#ff0000")))
            ov_cfg = _overlays_raw_from_config(look, false)
            b3, _ = _resolve_keyframe_overlay_builders(img, ov_cfg)
            @test b3 !== nothing
            red = RGB{N0f8}(1, 0, 0)
            p3, s3 = b3(5)
            @test s3 !== nothing && length(s3.x0) > 0          # the tails are drawn
            @test p3 !== nothing && all(==(red), p3.colour)   # the head dots, in the ribbon's colour
            @test all(==(red), s3.colour)                     # in the source's colour
            # two sources → one merged closure carrying both colours
            look2 = merge(look, Dict{String,Any}("trackSources" => Any[
                Dict{String,Any}("valueName" => "B", "colour" => "#ff0000"),
                Dict{String,Any}("valueName" => "B", "colour" => "#0000ff")]))
            b3b, _ = _resolve_keyframe_overlay_builders(img, _overlays_raw_from_config(look2, false))
            _, s3b = b3b(5)
            @test length(s3b.x0) == 2 * length(s3.x0)
            @test Set(s3b.colour) == Set([red, RGB{N0f8}(0, 0, 1)])
            # A prebuilt overlays dict that skips the translator and carries the look's MAP shape
            # still draws that source in its colour (not a silent grey fallback / nothing).
            ov_map = Dict{String,Any}("allTracks" => true, "includeTracks" => true,
                                      "showPopulations" => false, "tailLength" => 5,
                                      "trackColorMode" => "solid",
                                      "trackSources" => Dict{String,Any}(
                                          "B" => Dict{String,Any}("colour" => "#0000ff")))
            b3m, _ = _resolve_keyframe_overlay_builders(img, ov_map)
            @test b3m !== nothing
            _, s3m = b3m(5)
            @test s3m !== nothing && all(==(RGB{N0f8}(0, 0, 1)), s3m.colour)
            # ... and one whose sources are all hidden (an empty list, or a map of hidden entries)
            # draws no whole-seg tracks — not the single-source grey an ABSENT list means. Both readers.
            arr, caxes = zeros(UInt8, 20, 1, 8, 8), ["t", "c", "y", "x"]
            grey = Dict{String,Any}("allTracks" => true, "includeTracks" => true, "valueName" => "B",
                                    "showPopulations" => false, "tailLength" => 5)
            @test something(first(_resolve_keyframe_overlay_builders(img, grey))(5)[2],
                            (; x0 = Float64[])).x0 |> !isempty          # absent → the grey tails
            for ts in (Any[], Dict{String,Any}("B" => Dict{String,Any}("visible" => false)))
                hidden = merge(grey, Dict{String,Any}("trackSources" => ts))
                @test _resolve_keyframe_overlay_builders(img, hidden) === (nothing, nothing)
                ov2 = _resolve_movie_overlays_mask(img, nothing, arr, caxes, hidden, "B")
                @test ov2.overlays3d_for === nothing
                @test startswith(ov2.ov_diag["reason"], "no overlay type requested")
            end
        finally
            Cecelia.cecelia_conf()["dirs"]["projects"] = old
        end
    end
end

@testset "API: movie rail — overlay context resolver + JSON serialisation" begin
    # `_resolve_keyframe_overlay_builders` gates the whole overlay pipeline; `_overlays3d_state` is
    # the JSON contract the 3D renderer reads (positions; the shader projects). Pins the decision
    # points that could drift.

    # No image → no builders (channels-only movie).
    @test _resolve_keyframe_overlay_builders(nothing, nothing) === (nothing, nothing)
    # Image but empty config → still nothing (no draw-request flags).
    @test _resolve_keyframe_overlay_builders(nothing,
        Dict{String,Any}("valueName" => "B", "popType" => "flow")) === (nothing, nothing)
    # A mask asked for with no segmentation named → still the two-slot shape the recorder unpacks.
    # `img` is never touched on this path, so any non-nothing stand-in works.
    @test _resolve_keyframe_overlay_builders(:img, Dict{String,Any}("showMask" => true)) ===
          (nothing, nothing)
    # Serialisation: a `nothing` closure → nothing, so the state dict stays terse.
    @test _overlays3d_state(nothing, 0) === nothing
    # Empty points-and-segments → nothing (skip the frame's overlay passes).
    @test _overlays3d_state(t -> (nothing, nothing), 5) === nothing
    # A non-empty payload → JSON-safe primitives (Vector{Float64}, no RGB objects at rest).
    pts = (; x = [50.5, 60.0], y = [40.0, 45.0], z = [3.0, 4.5],
             colour = [RGB{N0f8}(1, 0, 0), RGB{N0f8}(0, 1, 0)])
    segs = (; x0 = [50.5], y0 = [40.0], z0 = [3.0], x1 = [60.0], y1 = [45.0], z1 = [4.5],
              colour = [RGB{N0f8}(1, 0, 0)], t1 = [5])
    dct = _overlays3d_state(t -> (pts, segs), 5)
    @test dct isa AbstractDict
    @test dct["points"]["x"] == [50.5, 60.0]
    @test dct["points"]["z"] == [3.0, 4.5]
    @test dct["points"]["colour"][1] == Float64[1.0, 0.0, 0.0]
    @test dct["segments"]["z1"] == [4.5]
    @test !haskey(dct["segments"], "alpha")      # the shader fades, from t1 + head + length
    @test !haskey(dct["segments"], "t1")         # no `tail` column (a card's trace) → unfaded
    # The overlay author's segments carry `tail`: the fade's inputs, head = t + 1 as `_state_at`
    # windows it — what `setTailFade` writes in the viewer.
    fsegs = merge(segs, (; t1 = [6], tail = [30]))
    fd = _overlays3d_state(t -> (nothing, fsegs), 5)["segments"]
    @test fd["t1"] == [6.0] && fd["head"] == 6 && fd["length"] == 30
    # Merged sources concatenate `tail` like every other column, so the frame still has one length.
    merged = merge_overlay_closures([t -> (nothing, fsegs), t -> (nothing, fsegs)])
    @test _overlays3d_state(merged, 5)["segments"]["t1"] == [6.0, 6.0]
    # Round-trips through JSON3 — the actual over-the-wire test.
    j = JSON3.read(JSON3.write(dct))
    @test collect(j.points.x) == [50.5, 60.0]
    @test collect(j.segments.y1) == [45.0]
end

@testset "API: overlay_author — colourBy + colourOverrides recolour via shared state" begin
    # `colour_by` + `colour_overrides` plug in ONCE at `_build_overlay_state`, so every movie's points
    # take the column's colours. Fixture is `testpr`/`KDIeEm` with a wide-open pop; we override the
    # `centroid_t` column so every cell falls to a known value → override wins uniformly.
    h5 = api_fixture("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    if !api_have_fixture(h5)
        @test_skip "labelProps fixture missing"
    else
        dir = mktempdir()
        proj = joinpath(dir, "testpr")
        cp(api_fixture("testpr"), proj)
        old = Cecelia.cecelia_conf()["dirs"]["projects"]
        try
            Cecelia.cecelia_conf()["dirs"]["projects"] = dir
            img, err = _gating_image("testpr", "KDIeEm")
            @test err === nothing

            chb = JSON3.read(api_gating_channels(HTTP.Request("GET",
                "/api/gating/channels?projectUid=testpr&imageUid=KDIeEm&valueName=B&popType=flow"))[2])
            xchan, ychan = String(chb.columns[1]), String(chb.columns[2])
            base = Dict{String,Any}("projectUid" => "testpr", "imageUid" => "KDIeEm",
                                    "valueName" => "B", "popType" => "flow")
            gate = Dict{String,Any}("kind" => "rectangle",
                                    "x_channel" => xchan, "y_channel" => ychan,
                                    "x_min" => -1e9, "x_max" => 1e9,
                                    "y_min" => -1e9, "y_max" => 1e9)
            api_gating_pop_add(Vector{UInt8}(JSON3.write(merge(base,
                Dict{String,Any}("name" => "cb", "colour" => "#000000", "gate" => gate)))))

            # Which column to colour by — pick something guaranteed present, `centroid_t`. Discover
            # its values to build a total-override map, so EVERY dot gets a known colour.
            lp = label_props(img; value_name = "B")
            view_centroid_cols(lp; order = [:x, :y, :z])
            df = as_df(lp)
            ts = unique(Int[Int(round(Float64(v))) for v in df.centroid_t
                             if v isa Real && isfinite(Float64(v))])
            overrides = Dict{String,String}(string(t) => "#00ff00" for t in ts)

            # colourBy = centroid_t + total overrides → every point paints green.
            per_t_3d = build_overlays3d_for(img; value_name = "B", pop_type = "flow",
                                             colour_by = "centroid_t",
                                             colour_overrides = overrides)
            pts3d, _ = per_t_3d(0)
            @test pts3d !== nothing
            @test length(pts3d.colour) > 0
            @test all(c -> c == RGB{N0f8}(0, 1, 0), pts3d.colour)

            # Partial override — one value overridden, the rest fall to Okabe-Ito. The overridden
            # value's colour matches; some non-overridden values differ.
            partial = Dict{String,String}(string(first(ts)) => "#0000ff")
            per_t_p = build_overlays3d_for(img; value_name = "B", pop_type = "flow",
                                           colour_by = "centroid_t", colour_overrides = partial)
            pts_p, _ = per_t_p(first(ts))
            @test pts_p !== nothing
            @test all(c -> c == RGB{N0f8}(0, 0, 1), pts_p.colour)
        finally
            Cecelia.cecelia_conf()["dirs"]["projects"] = old
        end
    end
end

@testset "API: movie rail — 3D camera payload + scale bar follow the viewer's conventions" begin
    # Julia forwards a 3D camera as the viewer stored it, plus the canvas the zoom was measured on;
    # the host applies it as `applyViewStateToBrowser` does (pinned by `shaders/golden.json` on both
    # sides), so there is no Julia-side conversion to keep in step.
    a = (; angles = (20.0, 45.0, 0.0), zoom = 2.3319, center3d = (5.0, 30.0, 60.0))
    st = Dict{String,Any}("canvas" => Dict{String,Any}("width" => 1186, "height" => 999),
                          "camera" => Dict{String,Any}("perspective" => 0))
    cam = _camera3d_payload(a, st)
    @test cam["angles"] == [20.0, 45.0, 0.0]
    @test cam["zoom"] == 2.3319
    @test cam["center"] == [5.0, 30.0, 60.0]
    @test cam["perspective"] == 0.0
    @test _snapshot_canvas_h(st) == 999.0
    # A batch camera: no centre (each image rotates about its own midpoint), no canvas.
    nb = _camera3d_payload((; angles = (0.0, 0.0, 0.0), zoom = nothing, center3d = nothing), Dict{String,Any}())
    @test !haskey(nb, "center") && nb["zoom"] == 1.0
    @test _snapshot_canvas_h(Dict{String,Any}()) === nothing

    # Scale bar: the viewer shows `captured_h / zoom` image rows across the canvas height, so the
    # bar's µm per output pixel scales with the snapshot canvas, not the output's.
    @test _um_per_px_3d(a, st, 0.5, 999) ≈ 0.5 / 2.3319
    @test _um_per_px_3d(a, st, 0.5, 512) ≈ 0.5 * (999 / 2.3319) / 512
    @test _um_per_px_3d(a, Dict{String,Any}(), 0.5, 512) ≈ 0.5 / 2.3319     # no canvas → its own
end
# ── VIEWER_PARITY phases 1 + 2: overlay_author reads the same JSON the browser reads ─────────────
# The house palette, the three track-colour-mode names, and the heat-ramp anchors used by the
# offline movie renderer all live in one JSON asset (`frontend/src/plots/palettes.json`) that the
# browser look ALSO reads. This testset pins that: the Julia constants must equal the JSON we would
# see the browser using — otherwise the two paths draw the same experiment differently.
# See docs/todo/VIEWER_PARITY_PLAN.md phases 1 + 2.
@testset "API: palette + track-mode JSON is the shared source of truth for overlay_author" begin
    palette_json = normpath(joinpath(API_TEST_DIR, "..", "..", "frontend", "src", "plots", "palettes.json"))
    @assert isfile(palette_json) "palettes.json missing — this test needs the checked-in file"
    doc = JSON3.read(read(palette_json, String))

    # Browser hex → Julia RGB the way overlay_author parses it (matches hex_to_rgb).
    function _parity_rgb(hex::AbstractString)
        h = strip(String(hex))
        startswith(h, "#") && (h = h[2:end])
        length(h) == 3 && (h = string(h[1], h[1], h[2], h[2], h[3], h[3]))
        r = parse(Int, h[1:2]; base = 16) / 255
        g = parse(Int, h[3:4]; base = 16) / 255
        b = parse(Int, h[5:6]; base = 16) / 255
        RGB{N0f8}(r, g, b)
    end

    # Palette equality: the JSON's `palettes.cecelia` block, parsed to RGB, is the Julia constant.
    json_palette = [_parity_rgb(String(h)) for h in doc.palettes.cecelia]
    @test length(CECELIA_TRACK_PALETTE) == length(json_palette) == 12
    @test CECELIA_TRACK_PALETTE == json_palette

    # Heat ramp: the JSON's five anchors are the Julia `_heat_stops()` — same order, same colours.
    json_heat = [_parity_rgb(String(h)) for h in doc.heatRamp]
    @test length(json_heat) == 5
    @test collect(_heat_stops()) == json_heat

    # "No value": the JSON's `noValue` is the Julia constant, and its fallback literal agrees
    @test NO_VALUE_COLOUR == _parity_rgb(String(doc.noValue)) == _NO_VALUE_FALLBACK
    # mixed / no sub-population in the "subpop" / "class" modes: the JSON's `trackMixed`
    @test TRACK_MIXED_COLOUR == _parity_rgb(String(doc.trackMixed))

    # Track-mode acceptance: every mode name the browser knows is accepted by build_overlays3d_for
    # (no fall-through to the `"track"` default warning inside the function).
    json_modes = [String(m) for m in doc.trackColorModes]
    @test Set(json_modes) == Set(TRACK_COLOR_MODES)
    for m in json_modes
        @test m in TRACK_COLOR_MODES
    end
end

@testset "API: movie — the trackclust chip draws its ribbons, and the title card names them" begin
    # The "trackclust" chip draws every segmentation's track-cluster pops as ribbons, with or without
    # the pops; the pops' own cell-track ribbons stand down there (the viewer's rule), and the title card
    # lists what is drawn — a ribbon-only row has a swatch only when the tails ARE the pop's colour.
    h5 = api_fixture("testpr", "1", "KDIeEm", "labelProps", "B__tracks.h5ad")
    if !api_have_fixture(h5)
        @test_skip "track fixture missing"
    else
        dir = mktempdir()
        cp(api_fixture("testpr"), joinpath(dir, "testpr"))
        old = Cecelia.cecelia_conf()["dirs"]["projects"]
        try
            Cecelia.cecelia_conf()["dirs"]["projects"] = dir
            img, _ = _gating_image("testpr", "KDIeEm")
            chb = JSON3.read(api_gating_channels(HTTP.Request("GET",
                "/api/gating/channels?projectUid=testpr&imageUid=KDIeEm&valueName=B&popType=flow"))[2])
            gate = Dict{String,Any}("kind" => "rectangle",
                                    "x_channel" => String(chb.columns[1]), "y_channel" => String(chb.columns[2]),
                                    "x_min" => -1e9, "x_max" => 1e9, "y_min" => -1e9, "y_max" => 1e9)
            api_gating_pop_add(Vector{UInt8}(JSON3.write(Dict{String,Any}(
                "projectUid" => "testpr", "imageUid" => "KDIeEm", "valueName" => "B", "popType" => "flow",
                "name" => "all", "colour" => "#00ff00", "gate" => gate))))
            img, _ = _gating_image("testpr", "KDIeEm")
            green = RGB{N0f8}(0, 1, 0)
            clusters = Set(hex_to_rgb.(["#4c78a8", "#f58518", "#54a24b"]))   # Scanning / Directed / Meandering

            look = Dict{String,Any}("showPopulations" => true, "showGatedTracks" => true, "popType" => "flow",
                                    "popValueName" => "B", "tailLength" => 5, "trackColourMode" => "pop")
            seg_colours(per_t) = Set(c for t in 0:19 for c in something(per_t(t)[2], (; colour = RGB{N0f8}[])).colour)
            kf(cfg) = first(_resolve_keyframe_overlay_builders(img, _overlays_raw_from_config(cfg, false)))
            @test seg_colours(kf(look)) == Set([green])                   # cell-track ribbons, pop colour
            with_tc = merge(look, Dict{String,Any}("showTrackclust" => true))
            @test seg_colours(kf(with_tc)) == clusters                    # the clusters draw; the pop's stand down
            # the chip alone, without the gated chip, still draws them
            @test seg_colours(kf(merge(with_tc, Dict{String,Any}("showGatedTracks" => false)))) == clusters
            # the 2D rail, the same rule
            arr, caxes = zeros(UInt8, 20, 1, 8, 8), ["t", "c", "y", "x"]
            rail(cfg) = _resolve_movie_overlays_mask(img, nothing, arr, caxes,
                                                     _overlays_raw_from_config(cfg, false), "B").overlays3d_for
            @test seg_colours(rail(look)) == Set([green])
            @test seg_colours(rail(with_tc)) == clusters

            card(cfg) = [(i["label"], i["colour"]) for s in _title_card_content(img, cfg)["sections"] for i in s["items"]]
            c = Dict{Symbol,Any}(:titleCard => Dict(:enabled => true), :showPopulations => true,
                                 :popType => "flow", :popValueName => "B", :showTrackclust => true)
            @test card(c) == [("all", "#00ff00"), ("Scanning", nothing), ("Directed", nothing), ("Meandering", nothing)]
            # the Colour-by swatches take their levels from the segmentations the dots are drawn on
            # (`dot_segmentations`) and the pops' own: every one with a look's pops on all of them, only
            # the pops' own with the pops off (the mask's scale then, `mask_id_colours`)
            # the fixture has one segmentation, so the two cases would agree: a second entry (`T`) on the
            # in-memory image only, removed again below
            lps = getfield(img, :label_props); lps["T"] = lps["B"]
            try
                lc(cfg) = _legend_colour_segmentations(img, cfg)
                every = Dict{Symbol,Any}(:popAllSegmentations => true, :popValueName => "B")
                @test Set(_overlay_segmentations(img)) == Set(["B", "T"])
                # `T` has no pop tree of its own (only its cell table is copied), so it draws no dot and
                # adds no level — the viewer's `drawnColourScale`; it is pooled only as the pops' own
                @test Set(lc(merge(every, Dict{Symbol,Any}(:showPopulations => true)))) == Set(["B"])
                on_t = Dict{Symbol,Any}(:popAllSegmentations => true, :popValueName => "T", :showPopulations => true)
                @test Set(lc(on_t)) == Set(["B", "T"])
                # the look's eyes: every one of B's pops off → B draws no dot and leaves the pool
                b_off = Dict("B" => Dict("flow::$(p.path)" => false for p in resolve_pops(img, "flow"; value_name = "B")))
                @test lc(merge(on_t, Dict{Symbol,Any}(:popEyes => b_off))) == ["T"]
                # a look's `popTypes` (the renderer's plan, `overlay_track_plan`) outrank the one `popType`:
                # an unresolvable `popType` alone keeps B (a level kept), `popTypes = ["flow"]` drops it
                odd = merge(on_t, Dict{Symbol,Any}(:popEyes => b_off, :popType => "no-such-type"))
                @test Set(lc(odd)) == Set(["B", "T"])
                @test lc(merge(odd, Dict{Symbol,Any}(:popTypes => ["flow"]))) == ["T"]
                # string-keyed (a config read off JSON) reads the same
                @test lc(Dict{String,Any}("popAllSegmentations" => true, "popValueName" => "T",
                                          "showPopulations" => true, "popEyes" => b_off)) == ["T"]
                @test lc(merge(every, Dict{Symbol,Any}(:showPopulations => false))) == ["B"]
                @test lc(Dict{Symbol,Any}(:showPopulations => true, :popValueName => "B")) == ["B"]
            finally
                delete!(lps, "T")
            end
            c[:trackColourMode] = "pop"
            @test card(c)[2:end] == [("Scanning", "#4c78a8"), ("Directed", "#f58518"), ("Meandering", "#54a24b")]
            # "subpop" / "class": a ribbon with no per-step colours (a flow pop with no sub-populations, a
            # track-cluster pop) is drawn in its pop colour — so the card shows that swatch
            for m in ("subpop", "class")
                @test seg_colours(kf(merge(look, Dict{String,Any}("trackColourMode" => m)))) == Set([green])
                @test seg_colours(kf(merge(with_tc, Dict{String,Any}("trackColourMode" => m)))) == clusters
                @test card(merge(c, Dict{Symbol,Any}(:trackColourMode => m))) ==
                      [("all", "#00ff00"), ("Scanning", "#4c78a8"), ("Directed", "#f58518"), ("Meandering", "#54a24b")]
            end
            # no pops → the track clusters still draw (not tied to the pops), and are named
            @test card(merge(c, Dict{Symbol,Any}(:showPopulations => false))) ==
                  [("Scanning", "#4c78a8"), ("Directed", "#f58518"), ("Meandering", "#54a24b")]
            # ... and the chip alone draws them, in both renderers
            tc_only = Dict{String,Any}("showTrackclust" => true, "tailLength" => 5, "trackColourMode" => "pop")
            @test seg_colours(kf(tc_only)) == clusters
            @test seg_colours(rail(tc_only)) == clusters
            # 'colour by' ribbons: the track clusters' take the column too (the viewer fetches their
            # payload with it) — every hop the override's magenta; no column → their cluster colour
            lpt = as_df(label_props(img; value_name = "B"))
            all_t = Dict{String,String}(string(Int(round(Float64(v)))) => "#ff00ff" for v in lpt.centroid_t
                                        if v isa Real && isfinite(Float64(v)))
            tc_cell = merge(tc_only, Dict{String,Any}("trackColourMode" => "cell"))
            tc_cb = merge(tc_cell, Dict{String,Any}("colourBy" => "centroid_t", "colourOverrides" => all_t))
            @test seg_colours(kf(tc_cell)) == clusters
            @test seg_colours(kf(tc_cb)) == Set([hex_to_rgb("#ff00ff")])
            @test seg_colours(rail(tc_cb)) == Set([hex_to_rgb("#ff00ff")])
            # the mask on track clusters with a colour-by: the clusters' cells by value, the rest dim
            tracked = Set{Int}(Int(L) for p in Cecelia.resolve_pops(img, "trackclust"; value_name = "B") for L in p.labels)
            mk = mask_id_colours(img; value_name = "B", pop_type = "trackclust", colour_by = "centroid_t",
                                 colour_overrides = all_t)
            @test !isempty(mk)
            @test all(id -> mk[id] == (id in tracked ? hex_to_rgb("#ff00ff") : NO_VALUE_COLOUR), keys(mk))
            # a look's ribbon eyes decide each cluster's ribbon (the viewer draws trackclust by them,
            # not by `show`) — in both renderers and on the card
            scanning_off = Dict{String,Any}("ribbonEyes" => Dict("B" => Dict("trackclust::/Scanning" => false)))
            rest = Set(hex_to_rgb.(["#f58518", "#54a24b"]))
            @test seg_colours(kf(merge(tc_only, scanning_off))) == rest
            @test seg_colours(rail(merge(tc_only, scanning_off))) == rest
            @test first.(card(merge(c, Dict{Symbol,Any}(:showPopulations => false,
                    :ribbonEyes => Dict("B" => Dict("trackclust::/Scanning" => false)))))) == ["Directed", "Meandering"]
            # another segmentation's eye, or another pop type's at that path, is not this one's
            @test seg_colours(kf(merge(tc_only, Dict{String,Any}("ribbonEyes" => Dict(
                "P14" => Dict("trackclust::/Scanning" => false), "B" => Dict("flow::/Scanning" => false)))))) == clusters
            # no popValueName: the movie's segmentation — the mask's, else none (not every segmentation)
            delete!(c, :popValueName)
            @test first.(card(merge(c, Dict{Symbol,Any}(:labelValueNames => ["B"])))) ==
                  ["all", "Scanning", "Directed", "Meandering"]
            # no pop segmentation → no pops named; the track clusters are every segmentation's
            @test first.(card(c)) == ["Scanning", "Directed", "Meandering"]
            @test _config_pop_segmentation(Dict{Symbol,Any}(:labelValueNames => [" ", "M"], :valueName => "v")) == "M"
            @test _config_pop_segmentation(Dict{Symbol,Any}(:valueName => "v")) == "v"
            @test _config_pop_segmentation(Dict{Symbol,Any}(:popValueName => "P", :labelValueNames => ["M"])) == "P"
            c[:popValueName] = "B"
            # a recorded movie's card: its sections come from the LOOK the movie draws (the client's
            # snapshot names only channels), keeping the client's title / note / Channels section
            client = JSON3.read("""{"enabled": true, "title": "KDIeEm — WT", "note": "n", "durationSec": 2,
                "sections": [{"heading": "Channels", "items": [{"label": "gBT", "colour": "#00ff00"}]},
                             {"heading": "Populations", "items": []}]}""")
            look = JSON3.read("""{"showPopulations": true, "popType": "flow", "popValueName": "B",
                                  "showTrackclust": true, "trackColourMode": "pop"}""")
            lc = _title_card_from_look(img, client, look)
            @test (lc["title"], lc["note"]) == ("KDIeEm — WT", "n")
            @test [s["heading"] for s in lc["sections"]] == ["Channels", "Populations"]
            @test [i["label"] for i in lc["sections"][2]["items"]] == ["all", "Scanning", "Directed", "Meandering"]
            # nothing drawn → no Populations section, the client's channels stay
            off = _title_card_from_look(img, client, JSON3.read("""{"showPopulations": false}"""))
            @test [s["heading"] for s in off["sections"]] == ["Channels"]
            # popsFilter narrows the pop rows as it narrows the dots
            @test first.(card(merge(c, Dict{Symbol,Any}(:popsFilter => ["/nope"])))) == ["Scanning", "Directed", "Meandering"]
        finally
            Cecelia.cecelia_conf()["dirs"]["projects"] = old
        end
    end
end

@testset "API: co-clustered segmentations stay apart — overlays, heatmap pooling" begin
    # A cluster pop's bare path expands across every segmentation clustered in the same run. A read
    # meant for ONE segmentation must not pool the others. T is B clustered with it but DIFFERENT
    # (`distinct_segmentation!`: B's Directed tracks are Scanning in T), so "each segmentation once",
    # "B's twice" and "the pool once per segmentation" all give different numbers.
    src = api_fixture("testpr", "1", "KDIeEm")
    if !api_have_fixture(joinpath(src, "labelProps", "B__tracks.h5ad"))
        @test_skip "track fixture missing"
    else
        mkimg = function (with_t::Bool)
            td = joinpath(mktempdir(), "KDIeEm"); cp(src, td)
            lp = joinpath(td, "labelProps")
            img = CciaImage(uid = "KDIeEm", dir = td)
            img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"
            if with_t
                distinct_segmentation!(lp)
                img.label_props["T"] = "T.h5ad"
            end
            img
        end
        alone, paired = mkimg(false), mkimg(true)
        @test Cecelia.co_clustered_value_names(paired, "movement"; granularity = :track) == ["B", "T"]
        # points, not segments: T's copied rows share B's track ids, so a leak would fold into B's tails
        pts(img) = (per_t = build_overlays3d_for(img; value_name = "B", pop_type = "trackclust",
                                                 include_tracks = false);
                    sum(t -> (p = per_t(t)[1]; p === nothing ? 0 : length(p.x)), 0:19))
        @test pts(alone) > 0
        @test pts(paired) == pts(alone)                            # B's cells only, not B's + T's
        # the per-cluster heatmap pools the run itself — each segmentation once: B's Scanning tracks +
        # T's (21 + 41), not B's twice or the pool counted once per segmentation
        n(img) = only(plot_summary_data(img, "trackclust", ["/Scanning"], "matrix"; granularity = :track,
                                        category = "clusters.movement", matrix_mode = "profile",
                                        measures = ["live.track.speed"])["cells"])["n"]
        scanning(vn) = count(==(0), (label_props(img_track_props_path(paired, vn)) |>
                                     select_cols(["clusters.movement"]) |> as_df)[!, "clusters.movement"])
        @test (scanning("B"), scanning("T")) == (21, 41)
        @test n(alone) == scanning("B")
        @test n(paired) == scanning("B") + scanning("T")
    end
end

@testset "API: /channels trackclust — prefers the tracked segmentation that HAS the run" begin
    # Two tracked segmentations, only one clustered: the active T is tracked but carries no trackclust
    # run (`distinct_segmentation!(…; clustered = false)` drops the column), the `movement` run lives on
    # B. A pop manager asking with no valueName must land on B. On an identical copy both would carry
    # the run and any pick would look right.
    if !api_have_fixture(api_fixture("testpr", "1", "KDIeEm", "labelProps", "B__tracks.h5ad"))
        @test_skip "track fixture missing"
    else
        dir = mktempdir()
        cp(api_fixture("testpr"), joinpath(dir, "testpr"))
        lp = joinpath(dir, "testpr", "1", "KDIeEm", "labelProps")
        @test isempty(distinct_segmentation!(lp; clustered = false).to)   # T: tracked, no run
        old = Cecelia.cecelia_conf()["dirs"]["projects"]
        try
            Cecelia.cecelia_conf()["dirs"]["projects"] = dir
            img = Cecelia.init_object("testpr", "KDIeEm")
            img.label_props["T"] = "T.h5ad"; img.label_props["_active"] = "T"; save!(img)
            @test is_tracked(img; value_name = "T") && is_tracked(img; value_name = "B")
            ch(q) = JSON3.read(api_gating_channels(HTTP.Request("GET",
                "/api/gating/channels?projectUid=testpr&imageUid=KDIeEm&" * q))[2])
            r = ch("popType=trackclust")
            # fails if: the trackclust coercion stops at "is the resolved vn tracked?" — T is, so it
            # stays on T and the pop manager gets no clusters
            @test String(r.valueName) == "B"
            @test collect(String, r.clusterSuffixes) == ["movement"]
            @test !isempty(r.clusterIds)
            # an explicit valueName is honoured unchanged, and `track` (not trackclust) keeps the active
            @test String(ch("popType=trackclust&valueName=T").valueName) == "T"
            @test String(ch("popType=track").valueName) == "T"
        finally
            Cecelia.cecelia_conf()["dirs"]["projects"] = old
        end
    end
end

@testset "API: ribbon colours — one rule with the viewer (`_colour_hops` ≡ buildMultiTrackBuffer)" begin
    pal = CECELIA_TRACK_PALETTE; n = length(pal)
    c = RGB{N0f8}(0, 0, 0)
    # a tracker gap is not drawn across, as in the viewer
    hist = Dict((7, "") => [(0, 0.0, 0.0, 0.0, c), (1, 1.0, 0.0, 0.0, c), (3, 2.0, 0.0, 0.0, c), (4, 4.0, 0.0, 0.0, c)])
    hops = _hops_of(hist)
    @test sort([h[1] for h in hops]) == [1, 4]
    @test isempty(_hops_of(hist; group = "/other"))
    # cell: a track whose colour-by value changes (HMM 1 → 2 → 3) stays ONE track — every hop drawn,
    # each in its ARRIVING cell's colour, as the viewer's 'cell' mode
    s1, s2, s3 = RGB{N0f8}(1, 0, 0), RGB{N0f8}(0, 1, 0), RGB{N0f8}(0, 0, 1)
    hmm = Dict((5, "") => [(0, 0.0, 0.0, 0.0, s1), (1, 1.0, 0.0, 0.0, s1), (2, 2.0, 0.0, 0.0, s2), (3, 3.0, 0.0, 0.0, s3)])
    hh = _hops_of(hmm)
    @test length(hh) == 3
    cs = _colour_hops([(; hops = hh, solid = nothing, pop = nothing)], "cell")
    @test [cs[t].colour[1] for t in 1:3] == [s1, s2, s3]
    # ... and a source read without a colour-by takes its pop colour, not the grey it was read in
    @test only(_colour_hops([(; hops = hh, solid = nothing, pop = s2, cb = false)], "cell")[1].colour) == s2
    # by track: the track's own id, whatever source it is in
    one = (; hops, solid = nothing, pop = nothing)
    empty = (; hops = _Hop[], solid = nothing, pop = nothing)
    col(segs) = unique(c for b in values(segs) for c in b.colour)
    @test col(_colour_hops([one], "track")) == [pal[7 % n + 1]]
    @test col(_colour_hops([empty, one], "track")) == [pal[7 % n + 1]]
    # solid / pop: the source's own colour, else the palette's by position
    @test col(_colour_hops([empty, one], "solid")) == [pal[2]]
    @test col(_colour_hops([(; hops, solid = RGB{N0f8}(1, 0, 0), pop = nothing)], "solid")) == [RGB{N0f8}(1, 0, 0)]
    @test col(_colour_hops([(; hops, solid = RGB{N0f8}(1, 0, 0), pop = RGB{N0f8}(0, 1, 0))], "pop")) == [RGB{N0f8}(0, 1, 0)]
    # speed: µm hop length, over EVERY source's range — the slow source's hop is the ramp's low end
    slow = (; hops = [(1, 1, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, c)], solid = nothing, pop = nothing)
    fast = (; hops = [(1, 2, 0.0, 0.0, 0.0, 3.0, 0.0, 0.0, c)], solid = nothing, pop = nothing)
    segs = _colour_hops([slow, fast], "speed")
    @test Set(segs[1].colour) == Set([_heat_ramp(0.0), _heat_ramp(1.0)])
    # ... and z counts, in µm (`um` = µm per voxel, x y z)
    upz = (; hops = [(1, 3, 0.0, 0.0, 0.0, 0.0, 0.0, 1.0, c)], solid = nothing, pop = nothing)
    @test _colour_hops([slow, upz], "speed"; um = (1.0, 1.0, 3.0))[1].colour[2] == _heat_ramp(1.0)
    # subpop / class: the source's `step(track id, frame)`; a source without one keeps its pop colour
    red, green = RGB{N0f8}(1, 0, 0), RGB{N0f8}(0, 1, 0)
    step(kid, t) = t == 1 ? red : green
    for m in ("subpop", "class")
        segs = _colour_hops([(; hops, solid = nothing, pop = s2, step)], m)
        @test only(segs[1].colour) == red && only(segs[4].colour) == green
        @test col(_colour_hops([(; hops, solid = nothing, pop = s2)], m)) == [s2]
        @test col(_colour_hops([(; hops, solid = nothing, pop = s2, step = nothing)], m)) == [s2]
    end
end

# Colour by `track_id`: each cell its track's ribbon colour (`track_id_colour`, the "track" mode) — the
# viewer's `valueKind: 'track'` — never a heat ramp over the ids, which put a cell and its ribbon apart.
@testset "API: colour by track_id — a cell is its ribbon's colour" begin
    pal = CECELIA_TRACK_PALETTE; n = length(pal)
    df = Cecelia.DataFrames.DataFrame(track_id = [3.0, 14.0, NaN, 15.0])
    s = _cb_scale_of([df.track_id], "track_id"; kind_col = df.track_id)
    @test s.track && !s.continuous && s.range === nothing
    r = _cb_prepare(df, "track_id", nothing; scale = s)
    d = RGB{N0f8}(0, 0, 0)
    @test r(d, 1) == pal[3 % n + 1] && r(d, 2) == pal[14 % n + 1] && r(d, 4) == pal[15 % n + 1]
    @test r(d, 3) == NO_VALUE_COLOUR
    # the same id is the same colour as its "track" ribbon
    hops = [(1, 14, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, d)]
    @test only(_colour_hops([(; hops, solid = nothing, pop = nothing)], "track")[1].colour) == r(d, 2)
    # any other column keeps its own scale
    @test !_cb_scale_of([df.track_id], "live.cell.speed").track
end

# A per-segmentation track source's head dots (`_track_heads` ≡ the viewer's `trackHeadLayer`): each
# tracked cell in its hop's colour — arrival over departure — less the cells a population draws.
@testset "API: track head dots — `_colour_hops(...; heads)` + `_track_heads`" begin
    c = RGB{N0f8}(0, 0, 0)
    # track 7 over t 0, 1, 2: a 1-voxel hop then a 3-voxel hop
    hops = [(1, 7, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, c), (2, 7, 1.0, 0.0, 0.0, 4.0, 0.0, 0.0, c)]
    heads = Dict{Int,_HeadBag}()
    segs = _colour_hops([(; hops, solid = nothing, pop = nothing, heads = true),
                         (; hops = [(1, 8, 9.0, 9.0, 0.0, 9.0, 8.0, 0.0, c)], solid = nothing, pop = nothing)],
                        "speed"; heads)
    @test collect(keys(heads)) == [1]              # only the source marked `heads`
    slow, fast = _heat_ramp(0.0), _heat_ramp(1.0)
    h = heads[1]
    @test h[(0.0, 0.0, 0.0, 0.0)][1] == slow       # a first cell: its first hop
    @test h[(1.0, 1.0, 0.0, 0.0)][1] == slow       # the hop ARRIVING at it, not the fast one leaving
    @test h[(2.0, 4.0, 0.0, 0.0)][1] == fast
    pts = _track_heads(h, Set([(1.0, 1.0, 0.0, 0.0)]))
    @test sort(collect(keys(pts))) == [0, 2]       # the cell a population draws has no head dot
    @test pts[2].x == [4.0] && pts[2].colour == [fast]
end

# The sub-population modes read `track_classes` / `track_step_children` per cell-track ribbon
# (`_step_colours`), so a movie's ribbon is the viewer's: the track's class colour, or each step's.
@testset "API: ribbon colours by sub-population — `_step_colours`" begin
    fx = fixture_for(:cells, :movie, :tracked)
    if fx === nothing
        @test_skip "tracked movie fixture (missing)"
    else
        dir = mktempdir()
        cp(fx.project, joinpath(dir, basename(fx.project)))
        old = get(Cecelia.cecelia_conf()["dirs"], "projects", nothing)
        try
            Cecelia.cecelia_conf()["dirs"]["projects"] = dir
            img = init_object(basename(fx.project), fx.uid); vn = fx.value_name
            cells = Cecelia.as_df(Cecelia.select_cols(Cecelia.label_props(img; value_name = vn), ["area", "track_id", "centroid_t"]))
            a = sort(cells.area); cut = a[length(a) ÷ 2]
            m = Cecelia.load_pop_tree(img; value_name = vn, pop_type = "flow")
            Cecelia.add_pop!(m, "all"; colour = "#ffffff", gate = Cecelia.RectangleGate("area", "area", -1e12, 1e12, -1e12, 1e12))
            Cecelia.add_pop!(m, "small"; parent = "/all", colour = "#ff0000",
                             gate = Cecelia.RectangleGate("area", "area", -1e12, cut - 1e-9, -1e12, 1e12))
            Cecelia.add_pop!(m, "big"; parent = "/all", colour = "#00ff00",
                             gate = Cecelia.RectangleGate("area", "area", cut, 1e12, -1e12, 1e12))
            Cecelia.save_pop_tree!(m, img)
            red, green = RGB{N0f8}(1, 0, 0), RGB{N0f8}(0, 1, 0)

            @test _step_colours(img, vn, "flow", "/all", "track") === nothing        # another mode
            @test _step_colours(img, vn, "clust", "/all", "class") === nothing      # not a flow layer
            @test _step_colours(img, vn, "flow", "/all/big", "class") === nothing   # no sub-populations

            # subpop: each tracked cell's own gate, by (track, frame), from the table itself
            sub = _step_colours(img, vn, "flow", "/all", "subpop")
            ok = [sub(Int(t), Int(round(f))) == (x < cut ? red : green)
                  for (t, f, x) in zip(cells.track_id, cells.centroid_t, cells.area) if t isa Real && isfinite(t) && t > 0]
            @test !isempty(ok) && all(ok)
            # class: one colour per track — its majority gate, else the mixed grey
            cls = _step_colours(img, vn, "flow", "/all", "class")
            r = track_classes(img; value_name = vn, parent = "/all")
            want(c) = c == "/all/small" ? red : c == "/all/big" ? green : TRACK_MIXED_COLOUR
            @test all(cls(t, 0) == want(c) == cls(t, 99) for (t, c) in zip(r.table.track_id, r.table.class))
        finally
            old === nothing ? delete!(Cecelia.cecelia_conf()["dirs"], "projects") :
                              (Cecelia.cecelia_conf()["dirs"]["projects"] = old)
        end
    end
end

@testset "API: colour-by — one scale over every segmentation (`_cb_scale_of` ≡ pooledColourScale)" begin
    DataFrame = Cecelia.DataFrames.DataFrame   # the api project does not depend on DataFrames itself
    df(v) = DataFrame(var"live.cell.speed" = v)
    a = df([0.5, 5.5]); b = df([5.5, 20.5])   # fractional: a quantity (`_is_categorical_col`)
    s = _cb_scale_of([a[!, 1], b[!, 1]], "live.cell.speed")
    @test s.continuous && s.range == (0.5, 20.5)
    # the same value is one colour on both segmentations — per table, A's 5 would be the ramp's top
    ra = _cb_prepare(a, "live.cell.speed", nothing; scale = s)
    rb = _cb_prepare(b, "live.cell.speed", nothing; scale = s)
    d = RGB{N0f8}(0, 0, 0)
    @test ra(d, 2) == rb(d, 1) == _heat_ramp(0.25)
    @test _cb_prepare(a, "live.cell.speed", nothing)(d, 2) == _heat_ramp(1.0)
    # a zero-width range shades at the middle, as the viewer's `colourByValue`
    @test _cb_prepare(df([4.25, 4.25]), "live.cell.speed", nothing)(d, 1) == _heat_ramp(0.5)
    # categorical: the levels' union, so a level keeps its palette slot across tables
    ca = DataFrame(var"clusters.leiden" = ["2", "3"]); cb = DataFrame(var"clusters.leiden" = ["1", "2"])
    sc = _cb_scale_of([ca[!, 1], cb[!, 1]], "clusters.leiden")
    @test !sc.continuous && Set(sc.levels) == Set(["1", "2", "3"])
    @test _cb_prepare(ca, "clusters.leiden", nothing; scale = sc)(d, 1) ==
          _cb_prepare(cb, "clusters.leiden", nothing; scale = sc)(d, 2)
    @test sc.levels == ["1", "2", "3"]   # category order (`category_sort_key`), as the viewer payload's
    # a track-table column reaches the cells through `track_id` (untracked / unknown track: missing)
    tdf = DataFrame(label = [1, 2, 3], track_id = [5.0, 0.0, 7.0])
    _add_track_colour_col!(tdf, Dict{Int,Any}(5 => 2.0), "clusters.mov")
    @test isequal(tdf[!, "clusters.mov"], Any[2.0, missing, missing])
    @test !hasproperty(_add_track_colour_col!(DataFrame(label = [1]), Dict{Int,Any}(5 => 2.0), "clusters.mov"), Symbol("clusters.mov"))
    # cluster populations (`groups`): a claimed id in its population's colour, an id in none "no value",
    # a user override still first
    g = Dict("1" => RGB{N0f8}(1, 0, 0), "2" => RGB{N0f8}(1, 0, 0))
    cg = DataFrame(var"clusters.leiden" = [1, 2, 3])
    rg = _cb_prepare(cg, "clusters.leiden", nothing; groups = g)
    @test rg(d, 1) == rg(d, 2) == RGB{N0f8}(1, 0, 0)
    @test rg(d, 3) == NO_VALUE_COLOUR
    @test _cb_prepare(cg, "clusters.leiden", Dict("3" => RGB{N0f8}(0, 1, 0)); groups = g)(d, 3) == RGB{N0f8}(0, 1, 0)
    # a table storing the codes as numbers does not pool with text ones (no sort across types)
    mixed = _cb_scale_of(Any[["2", "3"], [1, 2]], "clusters.leiden")
    @test mixed.levels == ["2", "3"]
    # "no value" entries (the payload's `nothing`) are not levels, and no finite value = no range
    @test _cb_scale_of(Any[Any["a", nothing]], "x").levels == ["a"]
    @test _cb_scale_of(Any[Any[nothing, 0.5]], "x"; kind_col = [0.5, 1.5]).range == (0.5, 0.5)
end

@testset "API: colour-by — a cell with no value is NO_VALUE_COLOUR, as the viewer's `colourByValue`" begin
    # A lens score scores only tracked cells; the rest drew in their pop colour in a movie (a value, to
    # the eye) and a bright grey in the viewer. Both now draw the one dim "no data" colour.
    DataFrame = Cecelia.DataFrames.DataFrame
    d = RGB{N0f8}(0, 1, 0)                                         # the pop colour a caller passes
    num = DataFrame(var"live.cell.speed" = [0.5, NaN, 2.5])
    r = _cb_prepare(num, "live.cell.speed", nothing)
    @test r(d, 2) == NO_VALUE_COLOUR
    @test r(d, 1) == _heat_ramp(0.0)
    # an override for a value still wins; it cannot name a missing one
    @test _cb_prepare(num, "live.cell.speed", Dict("0.5" => hex_to_rgb("#ff00ff")))(d, 1) == hex_to_rgb("#ff00ff")
    cat = DataFrame(var"clusters.leiden" = Any["1", nothing, "2"])
    rc = _cb_prepare(cat, "clusters.leiden", nothing)
    @test rc(d, 2) == NO_VALUE_COLOUR
    @test rc(d, 1) != NO_VALUE_COLOUR
    # never lighter than the ramp's floor (relative luminance, linear light)
    lin(c) = (v = Float64(c); v <= 0.04045 ? v / 12.92 : ((v + 0.055) / 1.055)^2.4)
    lum(c) = 0.2126 * lin(red(c)) + 0.7152 * lin(green(c)) + 0.0722 * lin(blue(c))
    @test lum(NO_VALUE_COLOUR) <= lum(_heat_ramp(0.0))
end
