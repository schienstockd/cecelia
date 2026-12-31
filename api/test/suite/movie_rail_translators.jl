# Movie-rail input translators + keyframe helpers testsets — extracted from api/test/runtests.jl.
#
# Seven testsets covering the movie-rail input contract (viewer look/batch config → smoke
# route render args) and its per-frame helpers:
#  - `API: movie rail — offline overlay-config translator`
#  - `API: movie rail — viewstate → render args (keyframe rendering)`
#  - `API: crop_from_view_state — one-shot record uses the viewer rectangle`
#  - `API: z_from_view_state — one-shot record matches the viewer plane`
#  - `API: _max_px_from_view_state — blank size fields cap at the viewer canvas`
#  - `API: _record_max_px — res full records native pixels of the view`
#  - `API: movie overlays — clock timestamp + scale-bar picker match the viewer`
#  - `API: interpolate_keyframes reaches the incoming keyframe exactly`
#
# No path expressions to rewrite. Extracted so runtests.jl contains only include lines +
# section-header comments — same shape as app/test/suite/*.jl.

@testset "API: movie rail — offline overlay-config translator" begin
    # `_overlays_raw_from_config` turns a viewer `look` / batch config into the smoke-route overlay
    # shape. If it drifts, the record button silently regresses to channels-only movies.
    @test _overlays_raw_from_config(Dict{String,Any}(), false) === nothing
    @test _overlays_raw_from_config(nothing, false) === nothing
    # the viewer's hidden mask files (`labelFilesHidden`) reach `movie_mask`; absent = none hidden
    @test _overlays_raw_from_config(Dict{String,Any}("labelFilesHidden" => Dict("cells" => ["halo"])),
                                    true)["maskFilesHidden"] == Dict("cells" => ["halo"])
    @test isempty(_overlays_raw_from_config(Dict{String,Any}(), true)["maskFilesHidden"])
    @test isempty(mask_files_hidden([1, 2]))
    ov = _overlays_raw_from_config(Dict{String,Any}("showPopulations" => true, "popType" => "flow",
                                                     "pointsSize" => 8), false)
    @test ov isa AbstractDict
    @test ov["popType"] == "flow"
    @test ov["pointSizePx"] == 8
    # a hand-set size is output px; a look read off the viewer says its sizes are image px
    @test ov["overlaySizeUnit"] == "screen"
    @test _overlays_raw_from_config(Dict{String,Any}("showPopulations" => true,
                                                     "overlaySizeUnit" => "image"), false)["overlaySizeUnit"] == "image"
    @test isempty(ov["trackSegs"])
    @test ov["gatedRibbons"] === false
    @test ov["showTrackclust"] === false
    # showTracks = per-segmentation tracks; no `trackSources` = the overlays' own segmentation in grey.
    ov_all = _overlays_raw_from_config(Dict{String,Any}("showTracks" => true), false)
    @test ov_all["trackSegs"] == [Dict{String,Any}("valueName" => "", "colour" => OVERLAY_GREY)]
    # The track kinds are not tied to the pops (the viewer draws a segmentation's tracks whichever
    # segmentation the pop manager is on): pops + tracks draws BOTH, and the tracks chip no longer
    # turns into ribbons on the pops.
    ov_both = _overlays_raw_from_config(
        Dict{String,Any}("showTracks" => true, "showPopulations" => true), false)
    @test ov_both["trackSegs"] == [Dict{String,Any}("valueName" => "", "colour" => OVERLAY_GREY)]
    @test ov_both["showPopulations"] === true
    @test ov_both["gatedRibbons"] === false
    # cell-track ribbons ride on the pops — the viewer drops the pop family, ribbons included, when
    # its pop type is off
    @test _overlays_raw_from_config(Dict{String,Any}("showGatedTracks" => true, "showPopulations" => true),
                                    false)["gatedRibbons"] === true
    # track clusters alone draw (they used to need the pops on — and then only the pops' segmentation)
    ov_tc = _overlays_raw_from_config(Dict{String,Any}("showTrackclust" => true), false)
    @test ov_tc !== nothing && ov_tc["showTrackclust"] === true
    # the viewer's hidden ribbon eyes pass through; absent = none
    @test _overlays_raw_from_config(Dict{String,Any}("showPopulations" => true,
                                                     "hiddenTrackPops" => ["/a"]), false)["hiddenTrackPops"] == ["/a"]
    # A mask fills the mask branch AND flips `allCells` on when there are no pops/gated to filter by.
    ov_mask = _overlays_raw_from_config(Dict{String,Any}("labelContour" => 3), true)
    @test ov_mask["showMask"] === true
    @test ov_mask["maskContourPx"] == 3
    @test ov_mask["allCells"] === true
    # Point border + mask opacity: absent → no outline and the default opacity; the viewer's look
    # carries its own (a deliberate 0 opacity stays 0).
    @test ov_mask["pointBorderPx"] == 0
    @test ov_mask["maskOpacity"] == Float64(MASK_FILL_OPACITY)
    ov_look = _overlays_raw_from_config(Dict{String,Any}("pointBorder" => 3, "labelOpacity" => 0), true)
    @test ov_look["pointBorderPx"] == 3
    @test ov_look["maskOpacity"] == 0.0
    # the viewer's z tolerances — absent = its default (`shaders/constants.json`)
    @test (ov_mask["pointZTol"], ov_mask["trackZTol"]) == (OVERLAY_Z_TOL, OVERLAY_Z_TOL)
    ov_tol = _overlays_raw_from_config(Dict{String,Any}("pointZTol" => 0, "trackZTol" => 5), true)
    @test (ov_tol["pointZTol"], ov_tol["trackZTol"]) == (0, 5)
    # The single record's outline width comes from the REQUEST, merged over the viewer's `look` (which
    # never carries it) — it used to fall back to 1 px whatever the viewer said.
    look = Dict{Symbol,Any}(:showPopulations => false)
    @test _overlays_raw_from_config(_single_record_look(look, 0), true)["maskContourPx"] == 0
    @test _overlays_raw_from_config(_single_record_look(look, 4), true)["maskContourPx"] == 4
    @test _single_record_look(nothing, 4) === nothing
    # Gated tracks ON → the mask filters by those pops rather than showing every cell.
    ov_gated = _overlays_raw_from_config(Dict{String,Any}("showGatedTracks" => true), true)
    @test ov_gated["allCells"] === false
    # ... unless the look says the mask is every cell (the viewer's mask, whatever the pops)
    @test _overlays_raw_from_config(Dict{String,Any}("showPopulations" => true, "maskAllCells" => true),
                                    true)["allCells"] === true

    # The mask's pops (`mask_pop_scope`). A viewer look with *Colour* on (`maskAllCells: false`,
    # `popAllSegmentations`): its pop types on the mask's OWN segmentation, whatever the pop manager's
    # — the viewer's `maskPopLayers`; no filter. A batch: its one layer, every cell on another mask.
    look_pc = _overlays_raw_from_config(Dict{String,Any}("showPopulations" => true, "maskAllCells" => false,
        "popAllSegmentations" => true, "popTypes" => ["flow", "region"], "popValueName" => "OTI"), true)
    @test look_pc["allCells"] === false
    sc = mask_pop_scope(overlay_track_plan(look_pc), "OTI", "P14", "flow", ["/x"], look_pc["allCells"])
    @test sc == (; all_cells = false, pops_filter = nothing, pop_types = ["flow", "region"], pop_eyes = nothing)
    # a look with its mask on track clusters (`maskPopTypes`): those, not the points' pop types —
    # and with no cell pop type on at all
    look_tc = _overlays_raw_from_config(Dict{String,Any}("showPopulations" => false, "maskAllCells" => false,
        "popAllSegmentations" => true, "popTypes" => String[], "maskPopTypes" => ["trackclust"]), true)
    @test look_tc["maskPopTypes"] == ["trackclust"]
    @test mask_pop_scope(overlay_track_plan(look_tc), "OTI", "P14", "flow", nothing, false).pop_types == ["trackclust"]
    look_tc2 = merge(look_pc, Dict{String,Any}("maskPopTypes" => ["trackclust"]))
    @test mask_pop_scope(overlay_track_plan(look_tc2), "OTI", "P14", "flow", nothing, false).pop_types == ["trackclust"]
    @test overlay_track_plan(look_pc).mask_pop_types == String[]
    # a prebuilt (legacy, no `trackSegs`) overlays dict: a named source with no colour takes the
    # viewer's default (`""` → palette / legend colour), as the translator; the unnamed one stays grey
    legacy = overlay_track_plan(Dict{String,Any}("allTracks" => true, "trackSources" => [
        Dict("valueName" => "flowTom"), Dict("valueName" => "cpSAM", "colour" => "#00ccff")]))
    @test legacy.segs == [("flowTom", ""), ("cpSAM", "#00ccff")]
    @test overlay_track_plan(Dict{String,Any}("allTracks" => true)).segs == [("", OVERLAY_GREY)]
    batch = overlay_track_plan(Dict{String,Any}("showPopulations" => true))
    @test mask_pop_scope(batch, "OTI", "P14", "flow", ["/x"], false).all_cells === true
    @test mask_pop_scope(batch, "OTI", "OTI", "flow", ["/x"], false) ==
          (; all_cells = false, pop_types = nothing, pops_filter = ["/x"], pop_eyes = nothing)
    # a batch with its mask on track clusters (no `popAllSegmentations`): the mask segmentation's track
    # clusters, never its one flow layer — the batch's *Colour* matches the viewer's
    batch_tc = overlay_track_plan(_overlays_raw_from_config(Dict{String,Any}("showPopulations" => true,
        "popType" => "flow", "maskAllCells" => false, "maskPopTypes" => ["trackclust"]), true))
    @test mask_pop_scope(batch_tc, "OTI", "P14", "flow", ["/x"], false) ==
          (; all_cells = false, pops_filter = nothing, pop_types = ["trackclust"], pop_eyes = nothing)
    # a look's point eyes colour its mask as the viewer's (`layerHidden`): the MASK's segmentation's
    look_eyes = overlay_track_plan(_overlays_raw_from_config(Dict{String,Any}("showPopulations" => true,
        "popAllSegmentations" => true, "popTypes" => ["flow"], "popEyes" => Dict("P14" => Dict("flow::/a" => true))), true))
    @test mask_pop_scope(look_eyes, "OTI", "P14", "flow", nothing, false).pop_eyes == Dict("flow::/a" => true)
    @test mask_pop_scope(look_eyes, "OTI", "OTI", "flow", nothing, false).pop_eyes === nothing

    # `popsFilter` on the config surfaces as `popPaths` on the overlay dict — the batch picker's
    # per-image subset, forwarded to `build_overlays3d_for` / `mask_id_colours` via
    # `_resolve_movie_overlays_mask`. Absent / empty = no filter (all pops rendered).
    ov_no_pf = _overlays_raw_from_config(Dict{String,Any}("showPopulations" => true), false)
    @test !haskey(ov_no_pf, "popPaths")
    ov_empty_pf = _overlays_raw_from_config(
        Dict{String,Any}("showPopulations" => true, "popsFilter" => String[]), false)
    @test !haskey(ov_empty_pf, "popPaths")
    ov_pf = _overlays_raw_from_config(
        Dict{String,Any}("showPopulations" => true, "popsFilter" => ["/A", "/B/c"]), false)
    @test ov_pf["popPaths"] == ["/A", "/B/c"]

    # `popValueName` surfaces as `valueName` on the overlay dict — the segmentation whose pop tree
    # `_resolve_movie_overlays_mask` looks up. Without it, pop paths from `flowTom` would silently
    # miss when the batch draws mask `default` (the resolver falls back to `vnn`).
    ov_no_vn = _overlays_raw_from_config(Dict{String,Any}("showPopulations" => true), false)
    @test !haskey(ov_no_vn, "valueName")
    ov_empty_vn = _overlays_raw_from_config(
        Dict{String,Any}("showPopulations" => true, "popValueName" => ""), false)
    @test !haskey(ov_empty_vn, "valueName")
    ov_vn = _overlays_raw_from_config(
        Dict{String,Any}("showPopulations" => true, "popValueName" => "flowTom"), false)
    @test ov_vn["valueName"] == "flowTom"

    # `trackSources` → `trackSegs`: one overlay closure per visible source, each in its own colour
    # (`viewer_overlay_closure`). Absent → the single grey source.
    ov_no_ts = _overlays_raw_from_config(Dict{String,Any}("showTracks" => true), false)
    @test ov_no_ts["trackSegs"] == [Dict{String,Any}("valueName" => "", "colour" => OVERLAY_GREY)]
    # Empty = every source hidden: no per-segmentation tracks at all, as the viewer draws.
    ov_empty_ts = _overlays_raw_from_config(
        Dict{String,Any}("showTracks" => true, "trackSources" => []), false)
    @test isempty(ov_empty_ts["trackSegs"])
    # ... while cell-track ribbons asked for alongside keep their tails
    @test _overlays_raw_from_config(Dict{String,Any}("showTracks" => true, "showGatedTracks" => true,
                                                     "showPopulations" => true, "trackSources" => []), false)["gatedRibbons"]
    ov_ts = _overlays_raw_from_config(Dict{String,Any}(
        "showTracks" => true,
        "trackSources" => [
            Dict("valueName" => "cpSAM",   "colour" => "#ff6b6b"),
            Dict("valueName" => "flowTom", "colour" => "#4ecdc4"),
        ]), false)
    @test length(ov_ts["trackSegs"]) == 2
    @test ov_ts["trackSegs"][1]["valueName"] == "cpSAM"
    @test ov_ts["trackSegs"][1]["colour"]    == "#ff6b6b"
    @test ov_ts["trackSegs"][2]["valueName"] == "flowTom"
    # The viewer's look keeps them as a map `{valueName: {visible, colour}}` — same entries, hidden
    # ones dropped.
    ov_map = _overlays_raw_from_config(Dict{String,Any}(
        "showTracks" => true,
        "trackSources" => Dict{String,Any}(
            "flowTom" => Dict{String,Any}("visible" => true,  "colour" => "#AA1F5E"),
            "cpSAM"   => Dict{String,Any}("visible" => false, "colour" => "#ff6b6b"))), false)
    @test ov_map["trackSegs"] == [Dict{String,Any}("valueName" => "flowTom", "colour" => "#AA1F5E")]
    # An entry with no colour keeps none — the viewer's default for that source (the palette by its
    # position, `_colour_hops`), not a grey the viewer never draws.
    ov_ts_default = _overlays_raw_from_config(Dict{String,Any}(
        "showTracks" => true,
        "trackSources" => [Dict("valueName" => "cpSAM")]), false)
    @test ov_ts_default["trackSegs"][1]["colour"] == ""
    # the viewer look's pop layers, ribbon hides per segmentation and Tracks-legend colours pass through
    ov_look = _overlays_raw_from_config(Dict{String,Any}(
        "showPopulations" => true, "popTypes" => ["flow", "clust"], "popAllSegmentations" => true,
        "hiddenTrackPops" => Dict("OTI" => ["/a"]), "trackSourceColours" => Dict("OTI::/a" => "#123456")), false)
    @test ov_look["popTypes"] == ["flow", "clust"] && ov_look["popAllSegmentations"] === true
    @test ov_look["hiddenTrackPops"] == Dict{String,Any}("OTI" => ["/a"])
    @test ov_look["trackSourceColours"] == Dict("OTI::/a" => "#123456")
    plan = overlay_track_plan(ov_look)
    @test plan.pop_all_segs && plan.pop_types == ["flow", "clust"]
    @test plan.hidden_track_pops == Dict("OTI" => ["/a"]) && plan.track_colours["OTI::/a"] == "#123456"
    @test isempty(plan.pop_eyes) && isempty(plan.ribbon_eyes)   # a look without eyes draws `show`
    # the viewer's eyes (#1784) pass through, keyed by pop type + path; non-Bool entries are dropped
    ov_eyes = _overlays_raw_from_config(Dict{String,Any}(
        "showPopulations" => true, "popAllSegmentations" => true,
        "popEyes" => Dict("OTI" => Dict("flow::/a" => true, "clust::/a" => false, "x" => "on")),
        "ribbonEyes" => Dict(:OTI => Dict(Symbol("flow::/a") => false))), false)
    plan_e = overlay_track_plan(ov_eyes)
    @test plan_e.pop_eyes == Dict("OTI" => Dict("flow::/a" => true, "clust::/a" => false))
    @test plan_e.ribbon_eyes == Dict("OTI" => Dict("flow::/a" => false))
    # an eye outranks the manager's `show`; keyed by pop type, so `clust::/a` is not `flow::/a`
    @test look_eye_on(plan_e.pop_eyes, "OTI", "flow", "/a", false) === true
    @test look_eye_on(plan_e.pop_eyes, "OTI", "clust", "/a", true) === false
    @test look_eye_on(plan_e.pop_eyes, "OTI", "region", "/a", true) === true    # no eye → `show`
    @test look_eye_on(plan_e.pop_eyes, "P14", "flow", "/a", false) === false
    # the mask takes colour-by only under `colourLabels` (the viewer's mask is the per-id palette)
    @test _overlays_raw_from_config(Dict{String,Any}("colourBy" => "c"), true)["maskColourBy"] === false
    @test _overlays_raw_from_config(Dict{String,Any}("colourBy" => "c", "colourLabels" => true), true)["maskColourBy"] === true
    # A blank valueName is dropped (can't render tracks against no seg) — never sent to the author.
    ov_ts_blank = _overlays_raw_from_config(Dict{String,Any}(
        "showTracks" => true,
        "trackSources" => [Dict("valueName" => "", "colour" => "#ff6b6b"),
                            Dict("valueName" => "cpSAM", "colour" => "#4ecdc4")]), false)
    @test length(ov_ts_blank["trackSegs"]) == 1
    @test ov_ts_blank["trackSegs"][1]["valueName"] == "cpSAM"
    # `_normalise_track_sources` — the one reader of both shapes, shared by the translator and both
    # overlay readers (so a prebuilt `overlays` dict that skips the translator keeps its map).
    @test _normalise_track_sources(Any[Dict("valueName" => "cpSAM", "colour" => "#ff6b6b"),
                                       Dict(:valueName => "flowTom")]) ==
          [Dict{String,Any}("valueName" => "cpSAM",   "colour" => "#ff6b6b"),
           Dict{String,Any}("valueName" => "flowTom", "colour" => "#9ca3af")]
    ts_map = _normalise_track_sources(Dict{String,Any}(
        "flowTom" => Dict{String,Any}("visible" => true,  "colour" => "#AA1F5E"),
        "cpSAM"   => Dict{String,Any}("visible" => false, "colour" => "#ff6b6b"),
        "coastal" => Dict{String,Any}()))                       # no `visible` → visible, no colour → grey
    @test Set((s["valueName"], s["colour"]) for s in ts_map) ==
          Set([("flowTom", "#AA1F5E"), ("coastal", "#9ca3af")])
    @test _normalise_track_sources(Dict(:B => Dict(:visible => true)); default_colour = "#123456") ==
          [Dict{String,Any}("valueName" => "B", "colour" => "#123456")]
    @test isempty(_normalise_track_sources(nothing))
    # `_whole_seg_track_sources` — chosen-but-all-hidden sources turn `allTracks` off; absent keeps it.
    @test _whole_seg_track_sources(true, nothing) == (true, Dict{String,Any}[])
    @test first(_whole_seg_track_sources(true, Any[])) === false
    @test first(_whole_seg_track_sources(true, Dict{String,Any}("B" => Dict{String,Any}("visible" => false)))) === false
    @test first(_whole_seg_track_sources(true, Any[Dict("valueName" => "B")])) === true
    @test first(_whole_seg_track_sources(false, Any[Dict("valueName" => "B")])) === false
end

@testset "API: movie rail — viewstate → render args (keyframe rendering)" begin
    # `viewstate_to_render_args` is the single translator every keyframe of an offline animation
    # runs through — if a Layer entry's `visible` or `contrast_limits` stopped surfacing, the movie
    # would lose intent silently. Pin the four things a keyframe controls.
    args = viewstate_to_render_args(
        Dict{String,Any}("dims" => Dict("current_step" => [5, 2, 0, 0])),
        ["CH1", "CH2"], nothing, 100, 100)
    @test args.t == 5
    @test args.z == 2
    @test args.zrange === nothing          # a snapshot without `zRange` = the plane / whole stack
    @test args.crop === nothing            # no canvas hints → no crop

    # `dims.zRange` — the planes the viewer loaded. 2D: a window is the slab's max (`z` a range);
    # 3D: carried as `zrange`, the box the renderer crops to. Interpolated floats round.
    a2 = viewstate_to_render_args(Dict{String,Any}("dims" => Dict("ndisplay" => 2,
             "current_step" => [0, 8], "zRange" => [0.0, 16.4])), ["CH1"], nothing, 100, 100)
    @test a2.z == 0:16 && a2.zrange == 0:16
    a3 = viewstate_to_render_args(Dict{String,Any}("dims" => Dict("ndisplay" => 3,
             "current_step" => [0, 8], "zRange" => [0, 16])), ["CH1"], nothing, 100, 100)
    @test a3.z == 8 && a3.zrange == 0:16

    # Missing viewState fields fall back to defaults.
    args2 = viewstate_to_render_args(Dict{String,Any}(), ["CH1"],
                                      [(0.0, 100.0, "red", true)], 100, 100)
    @test args2.t == 0
    @test args2.z === nothing
    @test length(args2.specs) == 1
    @test args2.specs[1] == (0.0, 100.0, "red", true)

    # Layer entries overlay onto defaults (lookup by CHANNEL NAME, so a re-ordered image is safe).
    args3 = viewstate_to_render_args(
        Dict{String,Any}("layers" => Dict("CH2" => Dict("visible" => false,
                                                          "contrast_limits" => [10, 200],
                                                          "colormap" => "blue"))),
        ["CH1", "CH2"], [(0.0, 100.0, "red", true), (0.0, 100.0, "green", true)],
        100, 100)
    @test args3.specs[1] == (0.0, 100.0, "red", true)
    @test args3.specs[2] == (10.0, 200.0, "blue", false)

    # Camera → crop only when canvas hints are given.
    args_crop = viewstate_to_render_args(
        Dict{String,Any}("camera" => Dict("center" => [50.0, 50.0], "zoom" => 2.0)),
        ["CH1"], nothing, 100, 100; canvas_h = 40, canvas_w = 40)
    @test args_crop.crop !== nothing
    @test first(args_crop.crop.y) >= 0
    @test last(args_crop.crop.y)  <= 99

    # Snapshot's own `canvas` wins over the caller's `canvas_h/canvas_w` kwargs — the crop must
    # match the VIEWER'S visible rectangle at capture time, not the OUTPUT mp4 size. Bug (2026-08-31):
    # an animation recorded at 512×512 with a captured 656×831 canvas produced a
    # 126×126 mp4 (cropped to the OUTPUT size instead of the viewer's actual canvas), losing zoom
    # and aspect. Matches `crop_from_view_state`.
    vs_c = Dict{String,Any}("camera" => Dict("center" => [50.0, 50.0], "zoom" => 2.0),
                             "canvas" => Dict("height" => 80, "width" => 80),
                             "dims"   => Dict("ndisplay" => 2, "current_step" => [0, 0]))
    args_snap = viewstate_to_render_args(vs_c, ["CH1"], nothing, 100, 100;
                                          canvas_h = 40, canvas_w = 40)
    @test args_snap.crop !== nothing
    # 80 / (2 × 2) = 20 half-width → x = 30:70; not 40:60 (which would use canvas_h/w).
    @test collect(args_snap.crop.x) == collect(30:70)
    @test collect(args_snap.crop.y) == collect(30:70)

    # No snapshot canvas → falls back to the caller's kwargs (legacy behaviour).
    vs_nocanv = Dict{String,Any}("camera" => Dict("center" => [50.0, 50.0], "zoom" => 2.0),
                                  "dims"   => Dict("ndisplay" => 2, "current_step" => [0, 0]))
    args_fb = viewstate_to_render_args(vs_nocanv, ["CH1"], nothing, 100, 100;
                                        canvas_h = 40, canvas_w = 40)
    @test args_fb.crop !== nothing
    @test collect(args_fb.crop.x) == collect(40:60)
end

@testset "API: crop_from_view_state — a view turned on its side swaps the crop's sides" begin
    # `camera.angles[3]` = the viewer's clockwise quarter turn. Turned 90°, the 60 px canvas HEIGHT
    # runs along the image's x: half-widths 15 in x and 10 in y (zoom 2), the unturned crop's swapped.
    cam(a) = Dict("center" => [0.0, 50.0, 50.0], "zoom" => 2.0, "angles" => [0.0, 0.0, a])
    vs(a) = Dict{String,Any}("dims" => Dict("ndisplay" => 2), "camera" => cam(a),
                             "canvas" => Dict("width" => 40, "height" => 60))
    flat = crop_from_view_state(vs(0.0), 100, 100)
    side = crop_from_view_state(vs(90.0), 100, 100)
    @test collect(flat.x) == collect(40:60) && collect(flat.y) == collect(35:65)
    @test collect(side.x) == collect(35:65) && collect(side.y) == collect(40:60)
    @test collect(crop_from_view_state(vs(180.0), 100, 100).x) == collect(flat.x)
    @test view_quarters(vs(270.0)) == 3 && view_quarters(vs(-90.0)) == 3
    @test view_quarters(Dict{String,Any}()) == 0
    @test view_quarters(450.0) == 1 && view_quarters(-180) == 2   # a bare roll in degrees (the 3D fit)
end

@testset "API: crop_from_view_state — one-shot record uses the viewer's rectangle" begin
    # The one-shot record needs the SAME visible rectangle the viewer is looking at, or it renders
    # a full-image movie at native aspect regardless of the user's zoom + pan (bug 2026-08-29). Pin
    # the crop maths in isolation — matches the crop half of `viewstate_to_render_args`, but the
    # one-shot path doesn't own per-frame arg resolution and only needs this piece.
    vs = Dict{String,Any}(
        "dims"   => Dict("ndisplay" => 2, "current_step" => [0, 0]),
        "camera" => Dict("center" => [0.0, 50.0, 50.0], "zoom" => 2.0),
        "canvas" => Dict("width" => 40, "height" => 40),
    )
    c = crop_from_view_state(vs, 100, 100)
    @test c !== nothing
    @test first(c.x) >= 0
    @test last(c.x)  <= 99
    @test first(c.y) >= 0
    @test last(c.y)  <= 99
    # canvas 40 px / (2 × zoom 2) = 10 px half-width around cx = 50 → x = 40:60 (inclusive).
    @test collect(c.x) == collect(40:60)
    @test collect(c.y) == collect(40:60)

    # 3D → no 2D crop.
    vs3 = Dict{String,Any}("dims" => Dict("ndisplay" => 3),
                            "camera" => Dict("center" => [5.0, 50.0, 50.0], "zoom" => 2.0),
                            "canvas" => Dict("width" => 40, "height" => 40))
    @test crop_from_view_state(vs3, 100, 100) === nothing

    # Missing canvas / camera / zoom → nothing (falls through to whole-image behaviour).
    @test crop_from_view_state(nothing,                   100, 100) === nothing
    @test crop_from_view_state(Dict{String,Any}(),        100, 100) === nothing
    @test crop_from_view_state(
        Dict{String,Any}("camera" => Dict("center" => [50.0, 50.0], "zoom" => 2.0)),
        100, 100) === nothing                                                    # no canvas
end

@testset "API: z_from_view_state — one-shot record matches the viewer's plane" begin
    # A 2D browser viewer shows ONE z; when the request doesn't pin `zSlice`, the movie fell back to
    # an all-Z MIP of the same timepoint — which is a very different picture from what the user was
    # watching when they hit Record. Pin the plane pick here so a future drift is a failing test.
    vs2 = Dict{String,Any}(
        "dims"   => Dict("ndisplay" => 2, "current_step" => [0, 7]),
        "camera" => Dict("center" => [0.0, 50.0, 50.0], "zoom" => 1.0),
        "canvas" => Dict("width" => 40, "height" => 40),
    )
    @test z_from_view_state(vs2) == 7

    # Non-integer plane (a Float32 landed in JSON) → rounded to the nearest int. The viewer's slider
    # is integer, but a snapshot can serialise as float — don't drop it on that.
    vs2f = Dict{String,Any}(
        "dims" => Dict("ndisplay" => 2, "current_step" => [0, 3.4]),
    )
    @test z_from_view_state(vs2f) == 3
    vs2fh = Dict{String,Any}(
        "dims" => Dict("ndisplay" => 2, "current_step" => [0, 3.6]),
    )
    @test z_from_view_state(vs2fh) == 4

    # 3D → nothing (whole volume is rendered, so no single plane to pick).
    vs3 = Dict{String,Any}("dims" => Dict("ndisplay" => 3, "current_step" => [0, 5]))
    @test z_from_view_state(vs3) === nothing

    # Nothing / empty / no dims / short current_step → nothing (falls through to previous behaviour).
    @test z_from_view_state(nothing) === nothing
    @test z_from_view_state(Dict{String,Any}()) === nothing
    @test z_from_view_state(Dict{String,Any}("dims" => Dict("ndisplay" => 2))) === nothing
    @test z_from_view_state(
        Dict{String,Any}("dims" => Dict("ndisplay" => 2, "current_step" => [0]))) === nothing

    # The ±n window: the viewer shows the max over `zPlane ± n`, so the record takes that range rather
    # than the whole stack. A one-plane range is the plane.
    win = Dict("ndisplay" => 2, "current_step" => [0, 8], "zRange" => [0, 16])
    @test z_from_view_state(Dict{String,Any}("dims" => win)) == 0:16
    one = Dict("ndisplay" => 2, "current_step" => [0, 8], "zRange" => [8, 8])
    @test z_from_view_state(Dict{String,Any}("dims" => one)) == 8
    @test z_from_view_state(Dict{String,Any}("dims" => Dict("ndisplay" => 3, "current_step" => [0, 8],
                                                            "zRange" => [0, 16]))) === nothing
end

@testset "API: _max_px_from_view_state — blank size fields cap at the viewer canvas" begin
    # Blank size fields used to leave the mp4 at native crop resolution: tiny for a zoomed-in view,
    # huge for a zoomed-out one, neither matching what the viewer showed. Cap at the viewer canvas
    # long side. Aspect stays native — `max_px` is a stride cap, not an exact resize.
    vs = Dict{String,Any}("canvas" => Dict("width" => 900, "height" => 600))
    @test _max_px_from_view_state(vs) == 900
    # Portrait canvas → long side is the height.
    @test _max_px_from_view_state(
        Dict{String,Any}("canvas" => Dict("width" => 400, "height" => 800))) == 800
    # Float canvas dims (JSON) → rounded, so a 799.6 canvas doesn't cap the mp4 at 799.
    @test _max_px_from_view_state(
        Dict{String,Any}("canvas" => Dict("width" => 799.6, "height" => 600.0))) == 800

    # Nothing / no canvas / zero canvas → 0 (previous native-crop behaviour).
    @test _max_px_from_view_state(nothing) == 0
    @test _max_px_from_view_state(Dict{String,Any}()) == 0
    @test _max_px_from_view_state(
        Dict{String,Any}("canvas" => Dict("width" => 0, "height" => 0))) == 0
end

@testset "API: _record_max_px — res full records native pixels of the view" begin
    # A 1818 × 906 image, the viewer zoomed 1.85x on a 1620 × 1089 canvas: the visible region is
    # ~877 × 591 image pixels. A typed 512 strides it by 2 (half the data); "full" keeps every pixel.
    vs = Dict{String,Any}("canvas" => Dict("width" => 1620, "height" => 1089),
                          "camera" => Dict("center" => [0, 408.12, 1274.40], "zoom" => 1.8494),
                          "dims" => Dict("ndisplay" => 2))
    crop = crop_from_view_state(vs, 906, 1818)
    frame(max_px) = (tf = pixel_transform(906, 1818; crop, max_px); (tf.step, tf.dW, tf.dH))
    # typed size wins, whatever `resolution` says
    @test _record_max_px(512, 512, vs; resolution = :full) == 512
    @test frame(_record_max_px(512, 512, vs))[1] == 2
    # blank: the canvas long side (the default), or the axis ceiling for "full"
    @test _record_max_px(nothing, nothing, vs) == 1620
    @test _record_max_px(nothing, nothing, vs; resolution = :full) == MAX_MOVIE_AXIS
    @test frame(_record_max_px(nothing, nothing, vs; resolution = :full)) == (1, length(crop.x), length(crop.y))
    # the whole image at "full" is native even when it is wider than the canvas; "screen" halves it
    @test pixel_transform(906, 1818; max_px = _record_max_px(nothing, nothing, vs; resolution = :full)).step == 1
    @test pixel_transform(906, 1818; max_px = _record_max_px(nothing, nothing, vs)).step == 2
    # a batch has no view state: blank stays native
    @test _record_max_px(nothing, nothing, nothing) == 0
    @test _movie_resolution(Dict(:resolution => "full")) === :full
    @test _movie_resolution(Dict{Symbol,Any}()) === :screen
    @test _movie_resolution(Dict(:resolution => "junk")) === :screen
end

@testset "API: movie overlays — clock timestamp + scale-bar picker match the viewer" begin
    # The Julia encoder-side overlays and the browser volume viewer's on-screen overlays draw the
    # SAME frame at the same time — if their formatters drift, a movie captured from the viewer
    # reads "7m 30s / 20 µm" while the viewer itself reads "0:07:30 / 50 µm". Pin the two policies
    # here so a future drift is a failing test, not a screenshot comparison.
    #
    # Timestamp: "H:MM:SS", zero-padded — matches `elapsedLabel(...,'clock')` in
    # `frontend/src/utils/stillOverlay.ts`.
    @test _format_ts(0,   0.5) == "0:00:00"
    @test _format_ts(15,  0.5) == "0:07:30"       # 15 frames × 30 s
    @test _format_ts(120, 1.0) == "2:00:00"       # 2 hours
    @test _format_ts(1,   1/60) == "0:00:01"      # 1 s

    # Scale bar: largest step ≤ 30 % of the frame's µm-extent, roll to mm at ≥ 1000 — matches
    # `niceScaleBar` in `frontend/src/utils/stillOverlay.ts`.
    #  600 px × 0.5 µm/px = 300 µm extent → 30 % = 90 µm → largest fitting step is 50 µm.
    sb = _pick_scale_bar(0.5, 600)
    @test sb !== nothing
    @test sb[1] == 50.0
    @test _scale_bar_label(sb[1]) == "50 µm"
    #  A big frame rolls up to mm.
    @test _scale_bar_label(1000.0) == "1 mm"
    @test _scale_bar_label(2000.0) == "2 mm"
    #  A unit with no known factor (`viewer_space_unit`) keeps its name and never rolls to mm.
    @test _scale_bar_label(2000.0, "pixel") == "2000 pixel"
    @test _scale_bar_label(50.0, "furlong") == "50 furlong"
    @test _build_timelapse_overlays([0], 0.5, 600, nothing; space_unit = "pixel")[1]["scaleBar"]["label"] == "50 pixel"
    #  A tiny frame (too small for the smallest step) returns nothing.
    @test _pick_scale_bar(0.001, 10) === nothing
end

@testset "API: movie overlays — the viewer's scale bar / timestamp (DRAW_SPEC_PLAN Phase 3)" begin
    # on / off and the size are the look's (on the config, or in a request's `look`); with the
    # viewer's canvas height the size is a fraction of the frame, so it scales with the movie
    @test _frame_text(Dict("showTimestamp" => true, "timestampPx" => 18), "showTimestamp", "timestampPx") === 18
    @test _frame_text(Dict("showTimestamp" => false, "timestampPx" => 18), "showTimestamp", "timestampPx") === false
    @test _frame_text(Dict{String,Any}(), "showScaleBar", "scaleBarPx") === true
    @test _frame_text(Dict{String,Any}(), "showScaleBar", "scaleBarPx", Dict("scaleBarPx" => 30)) === 30
    @test _frame_text(Dict("scaleBarPx" => 1000), "showScaleBar", "scaleBarPx") === 200
    @test _frame_text(Dict("timestampPx" => 20, "textCanvasPx" => 800), "showTimestamp", "timestampPx") === 0.025
    @test _frame_text(Dict{String,Any}(), "showTimestamp", "timestampPx",
                      Dict("showTimestamp" => false, "timestampPx" => 20)) === false
    fr = _build_timelapse_overlays([0], 0.5, 600, 0.5; show_timestamp = 0.025, show_scale_bar = 0.03)
    @test fr[1]["timestampFrac"] == 0.025 && fr[1]["scaleBar"]["fontFrac"] == 0.03
    @test !haskey(fr[1], "timestampPx")
    ov = _build_timelapse_overlays([0, 1], 0.5, 600, 0.5; show_timestamp = 18, show_scale_bar = 30)
    @test ov[2]["timestamp"] == "0:00:30" && ov[2]["timestampPx"] == 18
    @test ov[1]["scaleBar"]["fontPx"] == 30 && ov[1]["scaleBar"]["lengthPx"] == 100
    # no size: the movie's own (the runner scales it with the frame)
    plain = _build_timelapse_overlays([0], 0.5, 600, 0.5)
    @test !haskey(plain[1], "timestampPx") && !haskey(plain[1]["scaleBar"], "fontPx")
    @test isempty(_build_timelapse_overlays([0], 0.5, 600, 0.5; show_timestamp = false, show_scale_bar = false)[1])
end

@testset "API: interpolate_keyframes reaches the incoming keyframe exactly" begin
    # The offline animation renderer relies on the last tween frame BEING the arrival state — not a
    # half-step short. The napari path had this contract already; the offline sibling has to match.
    kfs = [Dict("viewState" => Dict("dims" => Dict("current_step" => [0, 0])), "steps" => 1),
           Dict("viewState" => Dict("dims" => Dict("current_step" => [10, 0])), "steps" => 5)]
    frames = interpolate_keyframes(kfs)
    @test length(frames) == 6              # 1 + 5
    @test frames[end]["dims"]["current_step"][1] == 10
end

@testset "API: movie rail — a viewer look carries its track style and overlay segmentation" begin
    # `viewerLook` (frontend/src/utils/viewer/viewerLook.ts) sends the viewer's own tail length and
    # track colour mode; both used to be hardcoded (30, "track") whatever the viewer drew.
    ov = _overlays_raw_from_config(Dict{String,Any}("showTracks" => true, "tailLength" => 12,
                                                     "trackColourMode" => "speed"), false)
    @test ov["tailLength"] == 12
    @test ov["trackColorMode"] == "speed"
    # absent → the legacy defaults, so a batch config that never authored them is unchanged
    ov0 = _overlays_raw_from_config(Dict{String,Any}("showTracks" => true), false)
    @test ov0["tailLength"] == 30
    @test ov0["trackColorMode"] == "track"
    # the American spelling (what the overlay reader itself uses) is read too
    @test _overlays_raw_from_config(Dict{String,Any}("showTracks" => true,
                                                     "trackColorMode" => "solid"), false)["trackColorMode"] == "solid"

    # An animation's overlay segmentation: `popValueName` (the look's name for it) wins over the
    # legacy `valueName`, which is an IMAGE version on every look that carries both.
    @test _ov_look_seg(Dict{String,Any}("popValueName" => "cpSAM", "valueName" => "default"), "x") == "cpSAM"
    @test _ov_look_seg(Dict{String,Any}("valueName" => "flowTom"), "x") == "flowTom"
    @test _ov_look_seg(Dict{String,Any}("popValueName" => ""), "fallback") == "fallback"
    @test _ov_look_seg(nothing, "fallback") == "fallback"
    # a keyframe request's mask outranks the image version when the look names no segmentation
    @test _ov_look_seg(Dict{String,Any}(), "default"; mask = "cpSAM") == "cpSAM"
    @test _ov_look_seg(Dict{String,Any}("popValueName" => "flowTom"), "default"; mask = "cpSAM") == "flowTom"
    @test _ov_look_seg(Dict{String,Any}(), "default"; mask = nothing) == "default"
    # a keyframe request's mask: absent / empty → none, one → it, 2+ → refused (an animation has no
    # compare grid, and no mask would drop the overlays onto the image version)
    @test _keyframe_mask(nothing) === nothing
    @test _keyframe_mask(String[]) === nothing
    @test _keyframe_mask(["cpSAM"]) == "cpSAM"
    @test_throws ArgumentError _keyframe_mask(["cpSAM", "flowTom"])
    # a keyframe request's image version: none → the default, one → it, 2+ → refused (an animation
    # has no compare grid). Any legacy `branchValueNames` → refused: the animation renderer never
    # draws them, skeletons ride in the look.
    @test _keyframe_version(String[], nothing) == ""
    @test _keyframe_version(["default"], nothing) == "default"
    @test _keyframe_version(["default"], String[]) == "default"
    @test_throws ArgumentError _keyframe_version(["default", "denoised"], nothing)
    @test_throws ArgumentError _keyframe_version(["default"], ["skel"])
    @test_throws ArgumentError _keyframe_version(String[], ["skelA", "skelB"])
    # a keyframe request with no top-level mask (the 3D Record, the animation page) draws its look's
    @test _look_keyframe_mask(JSON3.read("{\"labelValueNames\":[\"cpSAM\"],\"labelContour\":2}")) ==
          (name = "cpSAM", contour = 2)
    @test _look_keyframe_mask(Dict{String,Any}("labelValueNames" => ["cpSAM"])) == (name = "cpSAM", contour = 0)
    @test _look_keyframe_mask(Dict{String,Any}("labelValueNames" => String[])) === nothing
    @test _look_keyframe_mask(Dict{String,Any}("labelValueNames" => ["a", "b"])) === nothing
    @test _look_keyframe_mask(nothing) === nothing
    # no mask picked: the look has no labelValueNames key at all (threw ArgumentError via `something`)
    @test _look_keyframe_mask(Dict{String,Any}("tool" => "readout")) === nothing
    @test _look_keyframe_mask(JSON3.read("{\"tool\":\"readout\"}")) === nothing
end

@testset "API: movie rail — a recording renders the viewer's colours and framing" begin
    # Match-viewer 2D: the live contrast / colour / visibility, in the plain renderer's spec shape.
    base = [(; lo = 0.0, hi = 1.0, lut = _as_lut("red"), visible = true),
            (; lo = 5.0, hi = 9.0, lut = _as_lut("green"), visible = true)]
    vs = Dict{String,Any}("layers" => Dict{String,Any}(
        "A" => Dict{String,Any}("visible" => true, "contrast_limits" => [10, 120], "colormap" => "#3ce26e"),
        "B" => Dict{String,Any}("visible" => false, "contrast_limits" => [0, 50], "colormap" => "bop orange")))
    sp = _live_specs(vs, ["A", "B"], base, 100, 100)
    @test (sp[1].lo, sp[1].hi, sp[1].visible) == (10.0, 120.0, true)
    @test sp[1].lut[end] == _as_lut("#3ce26e")[end]          # hex, not a name lookup
    @test sp[2].visible === false
    # a channel the snapshot doesn't name keeps its saved spec
    sp2 = _live_specs(Dict{String,Any}("layers" => Dict{String,Any}()), ["A", "B"], base, 100, 100)
    @test (sp2[2].lo, sp2[2].hi) == (5.0, 9.0)

    # a channel in a multi-colour ramp (white→blue): its stops ride beside the colour it goes by
    ramp = [(1f0, 1f0, 1f0), (0f0, 0f0, 1f0)]
    lay(; kw...) = Dict{String,Any}("layers" => Dict{String,Any}("A" => Dict{String,Any}(String(k) => v for (k, v) in kw)))
    rv = lay(colormap = "blue", colormap_lut = [[1, 1, 1], [0, 0, 1]])
    live = _live_specs(rv, ["A", "B"], base, 100, 100)
    @test live[1].lut == ramp
    # the look's picks repeat the view's colours and keep it; a colour picked since does not
    look(c) = Dict{String,Any}("channels" => Dict("A" => c))
    @test _picked_specs(live, look("#0000ff"), ["A", "B"]; view = rv)[1].lut == ramp
    @test _picked_specs(live, look("#ff0000"), ["A", "B"]; view = rv)[1].lut == _as_lut("red")
    @test _picked_specs(live, look("#0000ff"), ["A", "B"])[1].lut == _as_lut("blue")
    # a batch has no snapshot: its config carries the ramps it was filled with
    batch(c) = merge(look(c), Dict{String,Any}("channelRamps" => rv["layers"]))
    @test _picked_specs(base, batch("#0000ff"), ["A", "B"])[1].lut == ramp
    @test _picked_specs(base, batch("#ff0000"), ["A", "B"])[1].lut == _as_lut("red")
    # between keyframes the ramp changes with its colour, both ways
    lut_at(a, b) = [_live_specs(s, ["A", "B"], base, 100, 100)[1].lut
                    for s in interpolate_keyframes([Dict("viewState" => a, "steps" => 1), Dict("viewState" => b, "steps" => 2)])]
    @test lut_at(rv, lay(colormap = "red")) == [ramp, ramp, _as_lut("red")]
    @test lut_at(lay(colormap = "red"), rv) == [_as_lut("red"), _as_lut("red"), ramp]
end

@testset "API: title card — the track rows name what the movie draws" begin
    # The legend reads the translator, so it lists the visible track sources — not every segmentation
    # the batch could have drawn. A swatch only when the tails ARE one colour ("solid" / "pop").
    srcs = [Dict("valueName" => "flowTom", "colour" => "#ff8800"),
            Dict("valueName" => "cpSAM", "colour" => "#00ccff")]
    solid = Dict{Symbol,Any}(:showTracks => true, :trackColourMode => "solid", :trackSources => srcs)
    @test _track_source_items(solid) == [Dict{String,Any}("label" => "flowTom tracks", "colour" => "#ff8800"),
                                         Dict{String,Any}("label" => "cpSAM tracks", "colour" => "#00ccff")]
    # coloured by track (the default) or speed: the sources, no swatch
    by_track = _track_source_items(Dict{Symbol,Any}(:showTracks => true, :trackSources => srcs))
    @test [r["label"] for r in by_track] == ["flowTom tracks", "cpSAM tracks"]
    @test all(r -> r["colour"] === nothing, by_track)
    # the look's map form: hidden sources are not drawn, so not listed
    look = Dict{String,Any}("showTracks" => true, "trackSources" => Dict(
        "flowTom" => Dict("visible" => true, "colour" => "#ff8800"),
        "cpSAM" => Dict("visible" => false, "colour" => "#00ccff")))
    @test [r["label"] for r in _track_source_items(look)] == ["flowTom tracks"]
    # every source hidden: none drawn, none listed
    @test isempty(_track_source_items(Dict{Symbol,Any}(:showTracks => true, :trackSources => Any[])))
    # "pop" paints a segmentation's tracks in the palette's colour for its position, as the viewer
    # (its Tracks-legend colour is the "solid" one)
    @test _track_source_items(Dict{Symbol,Any}(:showTracks => true, :trackColourMode => "pop",
                                               :trackSources => srcs))[2]["colour"] == rgb_to_hex(CECELIA_TRACK_PALETTE[2])
    # "subpop" / "class": a segmentation's tracks have no sub-populations, so draw their "pop" colour
    for m in ("subpop", "class")
        @test [r["colour"] for r in _track_source_items(Dict{Symbol,Any}(:showTracks => true, :trackColourMode => m,
                  :trackSources => srcs))] == rgb_to_hex.(CECELIA_TRACK_PALETTE[1:2])
        @test only(_track_source_items(Dict{Symbol,Any}(:showTracks => true, :trackColourMode => m)))["colour"] == OVERLAY_GREY
    end
    # "solid" with no colour picked: the palette by position, else the Tracks-legend colour
    nocol = [Dict("valueName" => "flowTom"), Dict("valueName" => "cpSAM")]
    @test [r["colour"] for r in _track_source_items(Dict{Symbol,Any}(:showTracks => true, :trackColourMode => "solid",
              :trackSources => nocol, :trackSourceColours => Dict("cpSAM" => "#abcdef")))] ==
          [rgb_to_hex(CECELIA_TRACK_PALETTE[1]), "#abcdef"]
    # no sources: the one segmentation's tracks — "solid" is the palette's first colour, "pop" the grey
    @test _track_source_items(Dict{Symbol,Any}(:showTracks => true, :trackColourMode => "solid")) ==
          [Dict{String,Any}("label" => "tracks", "colour" => rgb_to_hex(CECELIA_TRACK_PALETTE[1]))]
    @test only(_track_source_items(Dict{Symbol,Any}(:showTracks => true,
                                                    :trackColourMode => "pop")))["colour"] == OVERLAY_GREY
    @test only(_track_source_items(Dict{Symbol,Any}(:showTracks => true)))["colour"] === nothing
    @test rgb_to_hex(hex_to_rgb("#9CA3AF")) == "#9ca3af"
    # tracks drawn alongside the pops are their own layer (not the pops' ribbons) — listed
    @test [r["label"] for r in _track_source_items(Dict{Symbol,Any}(:showTracks => true,
                                                                    :showPopulations => true))] == ["tracks"]
    @test isempty(_track_source_items(Dict{Symbol,Any}()))
end

@testset "API: overlay legend — captured track rows name the colour the tails are drawn in" begin
    # Each "/_tracked" source is its own row, in the colour the snapshot says its tails ARE drawn
    # in — no swatch when coloured by track id / speed (null), as `_track_source_items` does.
    # Blank colour-by → no pop trees walked, so `img` is never touched.
    body = JSON3.read("""{"overlayPops": [
        {"valueName": "flowTom", "popType": "track", "path": "/_tracked", "colour": "#ff8800"},
        {"valueName": "cpSAM",   "popType": "track", "path": "/_tracked", "colour": null},
        {"valueName": "flowTom", "popType": "track", "path": "/_tracked", "colour": "#ff8800"}]}""")
    pops = overlay_legend_content(nothing, "", body[:overlayPops], nothing).populations
    @test [p["name"] for p in pops] == ["flowTom tracks", "cpSAM tracks"]
    @test pops[1]["colour"] == "#ff8800"
    @test pops[2]["colour"] === nothing
    # an older snapshot (no colour captured): the source is still named, with no swatch — not grey
    old = JSON3.read("""[{"valueName": "flowTom", "popType": "track", "path": "/_tracked"}]""")
    @test overlay_legend_content(nothing, "", old, nothing).populations ==
          [Dict{String,Any}("name" => "flowTom tracks", "colour" => nothing)]
    # tracking per population: several `_tracked` pops in one segmentation → one row each, named by
    # the pop it tracks (every one is `_tracked`, so "<vn> tracks" would collapse them into one row)
    perpop = JSON3.read("""[
        {"valueName": "T", "popType": "track", "path": "/qc/OTI/_tracked", "colour": "#111111"},
        {"valueName": "T", "popType": "track", "path": "/qc/non-OTI/gBT/_tracked", "colour": "#222222"},
        {"valueName": "T", "popType": "track", "path": "/qc/non-OTI/P14/_tracked", "colour": "#333333"}]""")
    @test [p["name"] for p in overlay_legend_content(nothing, "", perpop, nothing).populations] ==
          ["OTI tracks", "gBT tracks", "P14 tracks"]
    # the root's `/_tracked` beside per-pop ones is still the segmentation's tracks; the same pops
    # tracked in a second segmentation (tails in its own colour) are named by segmentation, not dropped
    two = JSON3.read("""[
        {"valueName": "T", "popType": "track", "path": "/_tracked", "colour": "#000000"},
        {"valueName": "T", "popType": "track", "path": "/qc/OTI/_tracked", "colour": "#111111"},
        {"valueName": "B", "popType": "track", "path": "/qc/OTI/_tracked", "colour": "#444444"},
        {"valueName": "B", "popType": "track", "path": "/qc/gBT/_tracked", "colour": "#555555"}]""")
    @test [p["name"] for p in overlay_legend_content(nothing, "", two, nothing).populations] ==
          ["T tracks", "T OTI tracks", "B OTI tracks", "gBT tracks"]
end

@testset "API: overlay legend — a captured cell-track ribbon is its own row, in the tails' colour" begin
  if !api_have_fixture(api_fixture("testpr"))
    @test_skip "testpr fixture missing"
  else
    # The ribbon's layer says `track`, but its pop is a flow gate — not in the `__tracks` map. It used
    # to throw there and drop the row, so the strip showed only the points' swatch in the pop's colour.
    dir = mktempdir()
    cp(api_fixture("testpr"), joinpath(dir, "testpr"))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        gate = Dict{String,Any}("kind" => "rectangle", "x_channel" => "mean_intensity_0", "y_channel" => "area",
                                "x_min" => 0.0, "x_max" => 1000.0, "y_min" => 0.0, "y_max" => 1e9)
        _post(api_gating_pop_add, Dict{String,Any}("projectUid" => "testpr", "imageUid" => "KDIeEm",
              "valueName" => "B", "popType" => "flow", "name" => "dim", "gate" => gate, "colour" => "#e11d48"))
        img, _ = _gating_image("testpr", "KDIeEm")
        ov = JSON3.read("""[
            {"valueName": "B", "popType": "flow",  "path": "/dim"},
            {"valueName": "B", "popType": "track", "path": "/dim", "colour": "#00ff00"}]""")
        @test overlay_legend_content(img, "", ov, nothing).populations == [
            Dict{String,Any}("name" => "dim", "colour" => "#e11d48"),           # the points: the pop's colour
            Dict{String,Any}("name" => "dim tracks", "colour" => "#00ff00")]    # the tails: as drawn
        # coloured by track / speed → the ribbon row has no swatch; an older snapshot → the pop's colour
        byTrack = JSON3.read("""[{"valueName": "B", "popType": "track", "path": "/dim", "colour": null}]""")
        @test overlay_legend_content(img, "", byTrack, nothing).populations[1]["colour"] === nothing
        legacy = JSON3.read("""[{"valueName": "B", "popType": "track", "path": "/dim"}]""")
        @test overlay_legend_content(img, "", legacy, nothing).populations ==
              [Dict{String,Any}("name" => "dim tracks", "colour" => "#e11d48")]
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
  end
end

@testset "API: overlay legend — a swatch is the value's own slot, matched by wire key or text" begin
    P = POPULATION_PALETTE
    @test _legend_slots([0, 1, 2, 10], ["2", "10"]) == Dict("2" => P[3], "10" => P[4])
    @test _legend_slots([2.0, 3.0], ["2"]) == Dict("2" => P[1])                    # 2.0 is "2"
    @test _legend_slots([true, false], ["1", "true"]) == Dict("1" => P[2], "true" => P[2])
    @test isempty(_legend_slots([0, 1], ["7"]))                                   # not held → no swatch
end

@testset "API: overlay legend — a continuous colour-by carries its range for the still's colour bar" begin
    # A ramp has no items, so the strip had nothing to show for it. The range is the span of the
    # column over the drawn cells — read here straight from the table, not from the scale helper.
    fx = fixture_for(:cells)
    if fx === nothing
        @test_skip "cells fixture (missing)"
    else
        dir = mktempdir()
        cp(fx.project, joinpath(dir, basename(fx.project)))
        old = Cecelia.cecelia_conf()["dirs"]["projects"]
        try
            Cecelia.cecelia_conf()["dirs"]["projects"] = dir
            img, _ = _gating_image(basename(fx.project), fx.uid)
            lp = label_props(img; value_name = fx.value_name)
            view_centroid_cols(lp)
            select_cols(lp, ["area"])
            df = as_df(lp)
            ok = [all(c -> (v = df[i, c]; v isa Real && isfinite(v)), [n for n in names(df) if startswith(n, "centroid_")])
                  for i in 1:size(df, 1)]
            area = Float64[v for v in df[ok, "area"] if v isa Real && isfinite(v)]
            cby = overlay_legend_content(img, "area", nothing, nothing; value_names = [fx.value_name]).colourBy
            @test isempty(cby["items"])
            @test cby["range"] == [minimum(area), maximum(area)]
            @test !haskey(overlay_legend_content(img, "", nothing, nothing; value_names = [fx.value_name]).colourBy, "range")
        finally
            Cecelia.cecelia_conf()["dirs"]["projects"] = old
        end
    end
end

@testset "API: movie title card — a continuous colour-by is a colour bar over the range the movie shades on" begin
    # Two small tables with known areas: cardB 1–9, cardM 20–30. A bar names a range only where something takes it.
    fx = fixture_for(:cells)
    if fx === nothing
        @test_skip "cells fixture (missing)"
    else
        dir = mktempdir()
        cp(fx.project, joinpath(dir, basename(fx.project)))
        old = Cecelia.cecelia_conf()["dirs"]["projects"]
        try
            Cecelia.cecelia_conf()["dirs"]["projects"] = dir
            img, _ = _gating_image(basename(fx.project), fx.uid)
            for (vn, areas) in ("cardB" => (1, 5, 9), "cardM" => (20, 25, 30))
                write_tiny_table(joinpath(img._dir, "labelProps", "$vn.h5ad"), [(l, 0, 0) for l in 1:3];
                                 place = l -> (l, l, areas[l]))
                getfield(img, :label_props)[vn] = "$vn.h5ad"
            end
            bars(cfg; kw...) = [(s["heading"], s["ramp"]["lo"], s["ramp"]["hi"])
                                for s in _title_card_content(img, cfg; kw...)["sections"] if haskey(s, "ramp")]
            base = Dict{Symbol,Any}(:titleCard => Dict(:enabled => true), :showPopulations => true,
                                    :popValueName => "cardB", :colourBy => "area")
            with(kv...) = merge(base, Dict{Symbol,Any}(kv...))
            @test bars(base) == [("area", 1.0, 9.0)]
            ramp = only(s for s in _title_card_content(img, base)["sections"] if haskey(s, "ramp"))["ramp"]
            @test hex_to_rgb.(ramp["colours"]) == collect(_heat_stops())
            # nothing takes the column → no bar
            @test isempty(bars(with(:showPopulations => false)))
            @test isempty(bars(with(:colourBy => "")))
            # a mask not coloured by it adds none; one that is shades on its own range
            @test bars(with(:labelValueNames => ["cardM"])) == [("area", 1.0, 9.0)]
            @test bars(with(:labelValueNames => ["cardM"], :colourLabels => true, :showPopulations => false)) ==
                  [("area", 20.0, 30.0)]
            both = with(:labelValueNames => ["cardM"], :colourLabels => true)
            @test bars(both) == [("area — populations", 1.0, 9.0), ("area — mask cardM", 20.0, 30.0)]
            @test bars(with(:labelValueNames => ["cardB"], :colourLabels => true)) == [("area", 1.0, 9.0)]
            # the renderer agrees: cardM's largest cell is drawn at the ramp's top
            @test mask_id_colours(img; value_name = "cardM", pop_type = "flow", all_cells = true,
                                  colour_by = "area", scale_vns = ["cardB"])[3] == last(_heat_stops())
            # a recorded look: the request's masks outrank the look's (a plain record that names none draws none)
            card(; kw...) = [s["heading"] for s in _title_card_from_look(img, Dict{Symbol,Any}(:enabled => true),
                                                                         both; kw...)["sections"] if haskey(s, "ramp")]
            @test card(mask_vns = String[]) == ["area"]
            @test card() == ["area — populations", "area — mask cardM"]
        finally
            Cecelia.cecelia_conf()["dirs"]["projects"] = old
        end
    end
end

@testset "API: overlay legend — a region population names its region, the region keeps its colour" begin
  if !api_have_fixture(api_fixture("testpr"))
    @test_skip "testpr fixture missing"
  else
    # The legend gathers pop NAMES from every pop type the registry lists, `region` included (it once
    # missed region pops). Colours are the category's own slot, never the population's.
    dir = mktempdir()
    cp(api_fixture("testpr"), joinpath(dir, "testpr"))
    old = Cecelia.cecelia_conf()["dirs"]["projects"]
    try
        Cecelia.cecelia_conf()["dirs"]["projects"] = dir
        # KDIeEm has no regions column; write one into the copy (levels 0, 1, 2 by label), or the
        # colour assertions below run over an empty legend and cannot fail
        # MAINT-EXEMPT: the copied project's own table, written to above; no data property read
        h5 = joinpath(dir, "testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
        labs = Int.((label_props(h5) |> v -> select_cols(v, String[]) |> as_df).label)
        label_props(h5) |> add_obs(Cecelia.DataFrames.DataFrame("label" => labs,
            "regions.r1" => [Float64(l % 3) for l in labs])) |> save!
        img, _ = _gating_image("testpr", "KDIeEm")
        m = PopulationTree(; pop_type = "region", value_name = "B")
        add_pop!(m, "niche"; filter_measure = "regions.r1", filter_fun = "in", filter_values = [1],
                 colour = "#123456")
        save_pop_tree!(m, img)
        # region pops are gathered for the legend's names …
        @test _pop_labels_for(img, "regions.r1", COLOUR_BY_POP_TYPES) == Dict("1" => "niche")
        # … but never lend it their colour: a row's swatch is the value's own slot among the column's
        # levels 0, 1, 2 (what the viewer and the movie draw), so "1" is the second palette slot
        items = overlay_legend_content(img, "regions.r1", nothing, nothing).colourBy["items"]
        @test !isempty(items)
        @test !any(it -> it["colour"] == "#123456", items)
        one = only(filter(it -> it["value"] == "1", items))
        @test one["colour"] == POPULATION_PALETTE[2] && one["label"] == "niche"
        # a user recolour wins over the slot, and keeps the population's name
        rec = overlay_legend_content(img, "regions.r1", nothing, Dict("1" => "#abcdef")).colourBy["items"]
        one = only(filter(it -> it["value"] == "1", rec))
        @test one["colour"] == "#abcdef" && one["label"] == "niche"
        # a second segmentation the capture did NOT draw, holding a level below them all (-1): the
        # viewer's scale pools over its drawn pop layers only (`pooledColourScale`), so the route's
        # swatch for "1" stays the second slot of 0, 1, 2 — not the third of -1, 0, 1, 2
        h5c = joinpath(dirname(h5), "C.h5ad")
        cp(h5, h5c)
        label_props(h5c) |> add_obs(Cecelia.DataFrames.DataFrame("label" => labs,
            "regions.r1" => fill(-1.0, length(labs)))) |> save!
        img.label_props["C"] = "C.h5ad"; save!(img)
        img, _ = _gating_image("testpr", "KDIeEm")   # MAINT-EXEMPT: re-loads the copied project the testset already uses; no data property read
        @test "C" in _overlay_segmentations(img)
        body = JSON3.write(Dict("projectUid" => "testpr", "imageUid" => "KDIeEm", "colourBy" => "regions.r1",   # MAINT-EXEMPT: the copied project above, by uid; no data property read
            "overlayPops" => [Dict("valueName" => "B", "popType" => "region", "path" => "/niche")]))
        st, out = api_viewer_overlay_legend(Vector{UInt8}(body))
        @test st == 200
        one = only(filter(it -> it["value"] == "1", JSON3.read(out).colourBy.items))
        @test one.colour == POPULATION_PALETTE[2]
        @test legend_drawn_segmentations(nothing) === nothing
        # C's whole tracks / trackclust ribbons drawn beside B's points, in the body `captureViewLegend`
        # sends ({valueName, popType, path, colour?}): a ribbon adds no levels to the viewer's scale either
        body = JSON3.write(Dict("projectUid" => "testpr", "imageUid" => "KDIeEm", "colourBy" => "regions.r1",   # MAINT-EXEMPT: the copied project above, by uid; no data property read
            "overlayPops" => [Dict("valueName" => "B", "popType" => "region", "path" => "/niche"),
                              Dict("valueName" => "C", "popType" => "track", "path" => "/_tracked", "colour" => nothing),
                              Dict("valueName" => "C", "popType" => "trackclust", "path" => "/tc1")]))
        one = only(filter(it -> it["value"] == "1", JSON3.read(api_viewer_overlay_legend(Vector{UInt8}(body))[2]).colourBy.items))
        @test one.colour == POPULATION_PALETTE[2]
        @test legend_drawn_segmentations([Dict("valueName" => "C", "popType" => "trackclust", "path" => "/tc1")]) === nothing
        @test legend_drawn_segmentations([Dict("valueName" => "")]) === nothing
    finally
        Cecelia.cecelia_conf()["dirs"]["projects"] = old
    end
  end
end

@testset "API: overlay legend — a clustering run's member reads the run's cluster names, as the plot does" begin
    # Cluster populations are run-global but sit only in the sidecars the user mirrored them to. The plot
    # names a member image's IDs from its run (`cluster_run_names`), and the legend reads the same names.
    fx = fixture_for(:cells, :movie, Symbol("track-table"), Symbol("multi-image"))
    if fx === nothing
        @test_skip "multi-image tracked fixture (missing)"
    else
        dir = mktempdir()
        cp(fx.project, joinpath(dir, basename(fx.project)))
        old = Cecelia.cecelia_conf()["dirs"]["projects"]
        try
            Cecelia.cecelia_conf()["dirs"]["projects"] = dir
            puid, vn = basename(fx.project), fx.value_name
            a = _gating_image(puid, fx.uid)[1]
            uids = [basename(r) for (r, _, fs) in walkdir(joinpath(dir, puid)) if "ccid.json" in fs]
            b = _gating_image(puid, only(u for u in uids if u != a.uid))[1]
            run(part) = for im in (a, b)
                write(Cecelia.props_sidecar_path(Cecelia.img_track_props_path(im, vn), "clustfeatures"),
                      JSON3.write(Dict("clusters.mv" => Dict("features" => String[], "partOf" => part(im)))))
            end
            # the run's column on each track table (ids 0, 1, 2 by track), so it reads as a track column
            for im in (a, b)
                tp = Cecelia.img_track_props_path(im, vn)
                tl = Int.((label_props(tp) |> v -> select_cols(v, String[]) |> as_df).label)
                label_props(tp) |> add_obs(Cecelia.DataFrames.DataFrame("label" => tl,
                    "clusters.mv" => [Float64(l % 3) for l in tl])) |> save!
            end
            run(_ -> [a.uid, b.uid])                     # one run over both images …
            m = PopulationTree(pop_type = "trackclust", value_name = vn)
            add_pop!(m, "Directed"; filter_measure = "clusters.mv", filter_fun = "in", filter_values = [0, 2],
                     colour = "#c061cb")
            save_pop_tree!(m, a)                          # … its names mirrored to `a` only
            want = Dict("0" => "Directed", "2" => "Directed")
            @test _pop_labels_for(a, "clusters.mv", COLOUR_BY_POP_TYPES) == want
            @test _pop_labels_for(b, "clusters.mv", COLOUR_BY_POP_TYPES) == want
            # the plot's names for `b`, alone on its plot, are the legend's
            @test Cecelia._cluster_category_names([b], [""], [vn], "clusters.mv", :track).names[("", vn)] == want
            # … and its colours are the run's too, where the dots, ribbons and mask take them; the same
            # column read as a CELL column is a cell clustering's, which no population here claims
            hues = Dict("0" => "#c061cb", "2" => "#c061cb")
            @test cluster_pop_colours(a, "clusters.mv", vn; track = true) == hues
            @test cluster_pop_colours(b, "clusters.mv", vn; track = true) == hues
            @test isempty(cluster_pop_colours(b, "clusters.mv", vn; track = false))
            # the movie legend's rows: the run's name beside the run's colour, on the member too
            rows = overlay_legend_content(b, "clusters.mv", nothing, nothing; value_names = [vn]).colourBy["items"]
            @test Set((r["value"], r["label"], r["colour"]) for r in rows) ==
                  Set([("0", "Directed", "#c061cb"), ("2", "Directed", "#c061cb")])
            # `b` re-clustered on its own: another run's names say nothing about its IDs
            run(im -> [im.uid])
            @test isempty(_pop_labels_for(b, "clusters.mv", COLOUR_BY_POP_TYPES))
            @test isempty(cluster_pop_colours(b, "clusters.mv", vn; track = true))
        finally
            Cecelia.cecelia_conf()["dirs"]["projects"] = old
        end
    end
end

@testset "API: movie rail — the server reads every key the viewer's look sends (DRAW_SPEC_PLAN D4)" begin
    # `frontend/src/utils/viewer/lookKeys.parity.json` is every key `viewerLook` sends (pinned by
    # `drawSpec.test.ts`). A key no server file names would be dropped on the way to the renderer —
    # a viewer feature that never reaches a recording.
    fx = JSON3.read(read(normpath(joinpath(@__DIR__, "..", "..", "..", "frontend", "src", "utils", "viewer",
                                           "lookKeys.parity.json")), String))
    @test length(fx.keys) >= 30
    src_dir = normpath(joinpath(@__DIR__, "..", "..", "src"))
    src = join((read(joinpath(src_dir, f), String) for f in readdir(src_dir) if endswith(f, ".jl")), "\n")
    for k in String.(fx.keys)
        @test (k, occursin("\"$k\"", src) || occursin(":$k", src)) == (k, true)   # the key names itself on failure
    end
end

@testset "API: movie rail — the channel lens reaches the renderer (shaders/lens.wgsl)" begin
    # The look's lens: centre + radius in L0 px, its channels by name → the renderer's per-state
    # block, the channels as 0-based indices into the image's.
    names = ["DAPI", "CD3", "CD20"]
    l = lens_state(Dict{String,Any}("x" => 120.5, "y" => 80, "r" => 40,
                                    "channels" => Dict("CD20" => "green", "CD3" => "red")), names)
    @test l == Dict{String,Any}("x" => 120.5, "y" => 80.0, "r" => 40.0, "channels" => [1, 2])
    # a view state's lens names its channels as a list; JSON3 hands Symbol keys
    @test lens_state(Dict(:x => 1, :y => 2, :r => 3, :channels => ["DAPI"]), names)["channels"] == [0]
    # nothing to draw: no lens, a zero radius, or none of its channels in this image
    @test lens_state(nothing, names) === nothing
    @test lens_state(Dict("x" => 1, "y" => 2, "r" => 0, "channels" => ["CD3"]), names) === nothing
    @test lens_state(Dict("x" => 1, "y" => 2, "r" => 0.5, "channels" => ["CD3"]), names) === nothing   # under a pixel, as the Kiwi schema
    @test lens_state(Dict("x" => 1, "y" => 2, "r" => 5, "channels" => ["FOXP3"]), names) === nothing
    # no channels picked = the spotlight lens: kept, with no channels (lens.wgsl dims the rest)
    @test lens_state(Dict("x" => 1, "y" => 2, "r" => 5, "channels" => String[]), names)["channels"] == Int[]
    @test lens_state(Dict("x" => 1, "y" => 2, "r" => 5), names)["channels"] == Int[]

    # A lens-only channel is hidden outside but takes the lens's colour, so the lens draws it as the
    # viewer did; a channel neither picked nor in the lens keeps its saved colour.
    base = [(; lo = 0.0, hi = 1.0, lut = _as_lut("gray"), visible = true) for _ in 1:3]
    cfg = Dict{String,Any}("channels" => Dict("DAPI" => "blue"),
                           "lens" => Dict{String,Any}("x" => 1, "y" => 1, "r" => 1,
                                                      "channels" => Dict("CD3" => "red")))
    sp = _picked_specs(base, cfg, names)
    @test sp[1].visible && sp[1].lut[end] == _as_lut("blue")[end]
    @test !sp[2].visible && sp[2].lut[end] == _as_lut("red")[end]
    @test !sp[3].visible && sp[3].lut[end] == _as_lut("gray")[end]
    # no lens on the look: as before it existed
    sp0 = _picked_specs(base, Dict{String,Any}("channels" => Dict("DAPI" => "blue")), names)
    @test !sp0[2].visible && sp0[2].lut[end] == _as_lut("gray")[end]

    # An animation keyframe: its 2D view state's lens rides on the render args; a 3D one draws none.
    vs = Dict{String,Any}("dims" => Dict("ndisplay" => 2, "current_step" => [0, 0]),
                          "lens" => Dict("x" => 10, "y" => 20, "r" => 5, "channels" => ["CD20"]))
    @test viewstate_to_render_args(vs, names, nothing, 100, 100).lens["channels"] == [2]
    vs3 = merge(vs, Dict{String,Any}("dims" => Dict("ndisplay" => 3, "current_step" => [0, 0])))
    @test viewstate_to_render_args(vs3, names, nothing, 100, 100).lens === nothing
    # and it glides between keyframes: the centre tweens, the channel list steps
    kfs = [Dict("viewState" => vs, "steps" => 1),
           Dict("viewState" => merge(vs, Dict{String,Any}("lens" => Dict("x" => 30, "y" => 20, "r" => 5,
                                                                       "channels" => ["CD20"]))), "steps" => 2)]
    @test [f["lens"]["x"] for f in interpolate_keyframes(kfs)] == [10, 20.0, 30.0]
end
