# Tracking-related HTTP endpoints. Thin wrappers over the package (Revise-tracked, headless-tested) —
# this file only resolves images and shapes JSON. Reuses _gating_image / _resolve_vn / _gerr from
# gating_api.jl (included before this one).

# ── GET /api/tracking/motion-dims — auto 2D-vs-3D recommendation for a segmentation ──
# Powers the run-form preflight for `tracking.track_measures`: tells the user whether the z-axis
# carries real migration (3D) or only jitter (recommend 2D) BEFORE measures are computed. Cached by
# the h5ad mtime in the package, so repeated selections are instant.
function api_motion_dims(req::HTTP.Request)
    q = HTTP.queryparams(HTTP.URI(req.target))
    img, err = _gating_image(get(q, "projectUid", ""), get(q, "imageUid", ""))
    err === nothing || return err
    vn = _resolve_vn(img, get(q, "valueName", ""))
    props = img_label_props_path(img, vn)
    isfile(props) || return _gerr(400, "no labelProps for valueName '$vn'")
    pixel_res, time_step = img_physical_sizes(img)
    try
        det = detect_motion_dims(props, pixel_res, time_step)
        return 200, JSON3.write((; dims = det.dims, zUsed = det.z_used, confidence = det.confidence,
                                   reason = det.reason, metrics = det.metrics, valueName = vn))
    catch e
        # unreadable table (an untracked one is answered by the package) — N/A, not a hard error
        return 200, JSON3.write((; dims = 3, zUsed = true, confidence = "low",
                                   reason = "could not assess z — " * sprint(showerror, e),
                                   metrics = Dict{String,Float64}(), valueName = vn))
    end
end

# ── GET /api/tracking/issues — the correction worklist ────────────────────────
# What looks wrong in a tracking result, ranked, each row carrying the op that would fix it
# (docs/todo/CORRECTION_PLAN.md → P4). The detector is in the package (`find_track_issues`), so this
# only resolves the image and shapes JSON.
#
# It ALSO returns the path geometry for each candidate's tracks, because nothing else can: there is no
# track-path plotting in the frontend at all (tracks are viewed in napari — `frontend/src/lib/tips.ts`
# says so explicitly), so a worklist row that only carries numbers cannot show the user the one thing
# they have to judge — do these two pieces of track look like one cell. Sending the polylines with the
# candidate keeps it a single request per page load rather than one per row.
#
# **`pops` scopes it, exactly as it scopes the lanes.** The timeline draws from
# `/api/tracking/paths`, which honours the picked population; this route read `label_props` for the whole
# segmentation, so ticking a population narrowed the PICTURE and not the RANKING — candidates naming
# tracks outside the population, and the panel's two counts ("23 candidates · 306 with gaps") tallied over
# two different track sets. With `pops` given, the cells come from the same `track_plot_groups` resolution
# the paths route uses (`track_group_frame`); without it, from `label_props` exactly as before.
#
# Read-only. Finding an issue never changes anything; the fix is made in the viewer (`/api/labels/edits`), and
# `flag-fine` below records that there is nothing to fix.
function api_track_issues(req::HTTP.Request)
    q = HTTP.queryparams(HTTP.URI(req.target))
    img, err = _gating_image(get(q, "projectUid", ""), get(q, "imageUid", ""))
    err === nothing || return err
    vn = _resolve_vn(img, get(q, "valueName", ""))
    props = img_label_props_path(img, vn)
    isfile(props) || return _gerr(400, "no labelProps for valueName '$vn'")

    _num(key, default) = (v = get(q, key, ""); isempty(v) ? default : something(tryparse(Float64, v), default))
    pixel_res, time_step = img_physical_sizes(img)
    # `pending=1`: the cells with the edits that wait in the log (the viewer). Not for the timeline, which
    # draws the stored tracks.
    waiting = nothing
    if get(q, "pending", "") == "1"
        isempty(get(q, "pops", "")) || return _gerr(400, "pops can't be combined with pending")
        waiting = _waiting_cells(get(q, "projectUid", ""), get(q, "imageUid", ""), vn)
        waiting isa Tuple{Int,Any} && return waiting
    end
    # POPULATION SCOPE. Resolved through the same grouping the paths route uses, so "which cells" has one
    # answer on this page; `nothing` (no `pops`) keeps the whole-segmentation read below.
    scoped = nothing
    if !isempty(get(q, "pops", ""))
        groups, _, gvn, gerr = _track_plot_groups(q)
        gerr === nothing || return gerr
        isempty(groups) &&
            return 200, JSON3.write((; valueName = gvn, tracked = false, issues = [], paths = Dict()))
        scoped = first(groups)
    end

    # the cells to scan, one of two ways — the untracked / pooled / no-timecourse cases all answer
    # `tracked = false` rather than an empty issue list, so the panel can say WHY it has no ranking
    try
        cells = stored = nothing            # `stored`: the table's own, beside the cells with waiting edits
        if scoped !== nothing
            f = track_group_frame(scoped)
            f === nothing ||
                (cells = (; df = f.df, spatial = f.spatial,
                            value_name = isempty(f.value_name) ? vn : f.value_name))
        else
            lp = label_props(props)
            spatial  = centroid_columns(lp; order = [:x, :y, :z])
            temporal = temporal_columns(lp)
            if ("track_id" in col_names(lp; data_type = :obs)) && !isempty(temporal)
                select_cols(lp, vcat(spatial, temporal, ["track_id"]))
                d = as_df(lp; include_x = false, include_obs = true)
                t_col = first(temporal)
                t_col == "centroid_t" || (d[!, :centroid_t] = d[!, Symbol(t_col)])
                if waiting !== nothing
                    stored = scale_centroids!(copy(d), pixel_res)
                    d = cells_as_shown(d, waiting.frame, waiting.drawn, spatial)
                end
                scale_centroids!(d, pixel_res)          # µm, via the ONE shared conversion
                cells = (; df = d, spatial = spatial, value_name = vn)
            end
        end
        cells === nothing &&
            return 200, JSON3.write((; valueName = vn, tracked = false, issues = [], paths = Dict()))
        df, spatial, vn = cells.df, cells.spatial, cells.value_name

        # The thresholds are resolved ONCE and echoed back in the response. The panel seeds its knobs
        # from what the server used and sends only what the user moved, so the measured defaults live
        # exactly here — on the Julia constants — and are never copied into TypeScript to drift.
        add_cell_volumes!(df, img_label_props_path(img, vn), pixel_res;   # what the touching and merged cell flags compare
                          counts = waiting === nothing ? Dict{Int,Int}() : Dict(l => c.n for (l, c) in waiting.drawn))
        thr = (; gapFrames    = Int(_num("gapFrames", Float64(TRACK_GAP_MAX_FRAMES))),
                 gapSteps     = _num("gapSteps", TRACK_GAP_STEPS),
                 touchFrames  = Int(_num("touchFrames", Float64(TRACK_TOUCH_MAX_FRAMES))),
                 twiceFrames  = Int(_num("twiceFrames", Float64(TRACK_TWICE_FRAMES))),
                 mergedSize   = _num("mergedSize", TRACK_MERGED_SIZE),
                 jumpFactor   = _num("jumpFactor", TRACK_JUMP_FACTOR),
                 jumpQuantile = _num("jumpQuantile", TRACK_JUMP_QUANTILE),
                 minLen       = Int(_num("minLen", Float64(MIN_USEFUL_TRACK_LENGTH))))

        # a population can hold a part of a track; where it starts and ends is asked of the whole one
        whole = scoped === nothing ? Dict{Int,Vector{Int}}() : track_frames(img_label_props_path(img, vn))
        issues = find_track_issues(df, spatial;
            gap_frames    = thr.gapFrames,
            gap_steps     = thr.gapSteps,
            touch_frames  = thr.touchFrames,
            twice_frames  = thr.twiceFrames,
            merged_size   = thr.mergedSize,
            whole         = whole,
            jump_factor   = thr.jumpFactor,
            jump_quantile = thr.jumpQuantile,
            min_len       = thr.minLen)
        unfinished = outline_fixed = TrackIssue[]
        joint = Dict()                      # op of a touch → the cells whose outline is still round both
        if waiting !== nothing
            add_cell_volumes!(stored, img_label_props_path(img, vn), pixel_res)
            (; issues, unfinished, outline_fixed, joint) = with_waiting_flags(issues, new_cell_issues(df, spatial, waiting.added),
                waiting_touches(stored, df, spatial; touch_frames = thr.touchFrames))
        end

        # flags the user called fine leave the list; they come back apart, so they can be flagged again
        cells_of = flag_cells(df, spatial, issues)
        asks = [flag_key(i.op, c, i.kind) for (i, c) in zip(issues, cells_of)]
        called = load_fine_flags(img._dir, vn)
        is_fine = [k in called for k in asks]
        as_dict(i, k, c) = (d = merge(issue_to_dict(i), Dict{String,Any}("key" => k, "cells" => [(; x.label, x.t) for x in c]));
                         any(f -> f === i, outline_fixed) && (d["outlineFixed"] = true);
                         i.kind == "touch" && haskey(joint, i.op) && (d["joint"] = joint[i.op]); d)
        fine = [as_dict(i, k, c) for (i, k, c, f) in zip(issues, asks, cells_of, is_fine) if f]
        issues, asks, cells_of = issues[.!is_fine], asks[.!is_fine], cells_of[.!is_fine]
        n_unfinished = count(i -> any(u -> u === i, unfinished), issues)

        # cap what crosses the wire: the worklist is worked top-down, and shipping 1000 candidates
        # with their geometry to render 20 of them is the kind of quiet cost that shows up as a slow
        # page. The total is reported so the UI can say what it is not showing.
        limit  = Int(_num("limit", 100.0))
        shown  = first(issues, max(limit, 0))

        # geometry for ONLY the tracks the shown candidates reference (same wire shape as
        # /api/tracking/paths — one helper, `track_path_dicts`, so the two cannot drift apart). The viewer
        # draws the tracks itself, and asks for all flags at once: none for it.
        paths = waiting !== nothing ? Dict{String,Any}() : track_path_dicts(df, spatial;
                                 ids = Set{Int}(Iterators.flatten(i.track_ids for i in shown)))

        counts = Dict{String,Int}()
        for i in issues; counts[i.kind] = get(counts, i.kind, 0) + 1; end

        200, JSON3.write(_json_safe((; valueName = vn, tracked = true,
                            nTracks   = length(track_ids_present(df)),
                            stepScale = track_step_scale(df, spatial),
                            timeStep  = time_step,
                            total     = length(issues), counts = counts, thresholds = thr,
                            issues    = [as_dict(i, k, c) for (i, k, c) in zip(shown, asks, cells_of)], fine = fine,
                            paths     = paths, (waiting === nothing ? (;) : (; waiting.seq, waiting.stamp, unfinished = n_unfinished))...)))
    catch e
        _gerr(500, "could not scan tracks: " * sprint(showerror, e))
    end
end

# The tracks as shown with the waiting edits on them, for the scan: `(; frame, drawn, added, seq, stamp)`, with
# `drawn` = the cells whose outline a waiting edit changed and `added` = those not in the table yet. `nothing`
# without tracks. An answer tuple when the edits can't be laid on the tracks.
function _waiting_cells(pu, iu, vn)
    img, zp, err = _label_edit_target(pu, iu, vn)
    err === nothing || return err
    st, ours = label_edits_for(zp, vn)
    seq = st === nothing ? 0 : st.seq          # as the state names it, also for a log of an older mask
    st = ours ? st : nothing
    shown = _shown_tracks(img, vn, st)
    shown === nothing && return nothing
    none = (; shown.frame, drawn = Dict{Int,DrawnCell}(), added = Int[], seq, shown.stamp)
    (st === nothing || isempty(st.edits)) && return none
    why = _track_edit_block(img, vn, zp, st)
    why === nothing || return _gerr(422, why)
    drawn = Dict{Int,DrawnCell}()
    cells = redrawn_cells(st.edits, shown.frame)
    mask  = isempty(cells) ? nothing : _open_mask(zp)
    for t in unique(c.t for c in cells)          # a timepoint is read again only when an edit there came or went
        seqs = join((e.seq for e in st.edits if e.t == t), ",")
        merge!(drawn, Cecelia.cached!(_DRAWN_CELLS, "$zp|$t"; stamp = "$(store_rev(zp))|$(shown.stamp)|$(st.id):$seqs") do
            _drawn_cells(mask, st, [c for c in cells if c.t == t])
        end)
    end
    merge(none, (; drawn, added = [c.label for c in track_net_changes(shown.stored, shown.frame).added]))
end
const _DRAWN_CELLS = Cecelia.BoundedCache(256)

# POST /api/tracking/flag-fine {projectUid, imageUid, valueName, key, fine} → {ok}. `key` is the one the
# flag came with (`/api/tracking/issues`). Changes no track; the next scan leaves the flag out.
function api_track_flag_fine(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    img, err = _gating_image(_wstr(body, :projectUid), _wstr(body, :imageUid))
    err === nothing || return err
    vn, key, fine = _wstr(body, :valueName), _wstr(body, :key), get(body, :fine, nothing)
    vn in img_value_names(img) || return _gerr(400, "no segmentation '$vn' on this image")
    (isempty(key) || !(fine isa Bool)) && return _gerr(400, "key and fine required")
    set_fine_flag!(img._dir, vn, key, fine; by = active_profile_name())
    200, JSON3.write((; ok = true))
end

# ── The two track PLOTS: one cohort vocabulary, two readouts ──────────────────
#
# `/api/tracking/paths` and `/api/tracking/diagnostics` are both plots on the Analysis board, and a board
# compares things: treatments side by side, populations side by side. They therefore take the SAME
# selectors the summary aggregator takes (`POST /api/plot_data`), in the query form these GET routes
# already speak:
#
#   imageUids=a,b,c        the board's selected images (`imageUid=` alone still works, unchanged)
#   groupAttr=Treatment    image ATTRIBUTES to group by — images sharing the combined value pool into one
#                          group labelled by it, the same join as the summary canvas
#   groupOrder=3,1,2       the attribute groups in the user's order (the rest follow, category-sorted)
#   poolImages=1           no attribute, but pool every image into one group (compare = "pooled")
#   popType=live&pops=B/qc/_tracked,B/qc/other   the population family + value-name-prefixed refs
#   poolPops=1             the selected populations as ONE group instead of one each
#   maxGroups=12           cap on the returned groups (the cost is linear in them)
#
# Everything above resolves in the PACKAGE (`app/src/tracking/track_cohort.jl` → `track_plot_groups`),
# which is where the data work belongs: this layer only names JSON fields. Each response is a list of
# `groups`, and each group carries exactly what the single-image response used to carry at its top level.
#
# NOTE the deliberate asymmetry between the two: paths keep a group's images APART (a track is labelled
# by the movie it came from), diagnostics POOL them (a condition is judged on all its replicates). Both
# are `track_cohort.jl`'s job, not a branch here.

# Shared parse: the group selectors → resolved `TrackPlotGroup`s. Returns `(groups, dropped, vn, nothing)`
# or `(nothing, 0, "", err)` — including for a THROW inside the resolver, which reads cell tables and so
# can fail on a stale column or an unreadable file. A panel must get its own message, not the server's
# generic 500 page.
function _track_plot_groups(q)
    proj = get(q, "projectUid", "")
    uids = _query_list(q, "imageUids")
    isempty(uids) && (uids = _query_list(q, "imageUid"))
    isempty(uids) && return (nothing, 0, "", _gerr(400, "imageUid or imageUids required"))
    imgs = Any[]
    for u in uids
        img, err = _gating_image(proj, u)
        err === nothing || return (nothing, 0, "", err)
        push!(imgs, img)
    end
    _flag(key) = get(q, key, "") in ("1", "true")
    max_groups = something(tryparse(Int, get(q, "maxGroups", "")), 12)
    try
        groups, dropped, vn = track_plot_groups(imgs, uids;
            group_attrs = _query_list(q, "groupAttr"), group_order = _query_list(q, "groupOrder"),
            pool_images = _flag("poolImages"),
            pops = _query_list(q, "pops"), pop_type = get(q, "popType", "live"),
            value_name = get(q, "valueName", ""), pool_pops = _flag("poolPops"),
            max_groups = max(max_groups, 1))
        (groups, dropped, vn, nothing)
    catch e
        (nothing, 0, "", _gerr(500, "could not read the tracks to plot: " * sprint(showerror, e)))
    end
end

# The group's identity, on every group of every response — so the frontend labels, colours and facets
# from one place rather than re-deriving "which image / which population" per plot.
_track_group_meta(g) = (; key = g.key, label = g.label, imageUids = track_group_images(g),
                         valueName = track_group_value_name(g), pop = track_group_pop(g),
                         popType = g.pop_type, nSources = length(g.sources),
                         timeStep = g.time_step)

# `stalePops` for the drawn cluster populations picked before a re-run, as `/api/plot_data` sends it; absent when none is
_stale_meta(stale) = stale === nothing ? (;) : (; stalePops = stale)

# ── GET /api/tracking/paths — track geometry for the track plot ───────────────
# The napari tracks layer, as a plot: every track's polyline in µm, optionally coloured by one
# per-track property. Same wire shape as /api/tracking/issues' `paths` (both call `track_path_dicts`),
# so `plots/trackPaths.ts` reads either without a branch — per GROUP since the cohort selectors above.
#
# `colorBy` is any per-track column — a motility measure from the track table, a lineage/cluster obs,
# or a cell measure the track table aggregates on read (`track_cell_measures`, e.g.
# `mean_intensity_0.mean`): the same resolution the track-grained gating axes use. This route does NOT
# return the list of them — the plot's picker reads `/api/gating/channels?popType=track`, the one the
# gating axes already read, so there is no second vocabulary to drift out of step with it.
#
# The cap is by track LENGTH, longest first, and is PER GROUP: an image with thousands of tracks is
# unreadable as a hairball, and the one-or-two-point fragments are the least informative thing in it.
# `total` and `shown` both come back, per group and summed, so the plot can say what it is leaving out
# rather than quietly lying.
#
# `ids=3,17,4021` names tracks explicitly and ignores the cap, so "the track I need is not in the top
# N" has an answer that is not "raise N for everybody".
function api_track_paths(req::HTTP.Request)
    q = HTTP.queryparams(HTTP.URI(req.target))
    groups, dropped, vn, err = _track_plot_groups(q)
    err === nothing || return err
    isempty(groups) &&
        return 200, JSON3.write((; valueName = vn, tracked = false, groups = [], dropped = dropped,
                                   total = 0, shown = 0, colorBy = "", colorKind = "none"))

    # `occupancy=1` → timepoints only, for the track timeline: it draws lanes over FRAMES and reads
    # nothing but `t`. Its default cap is far higher because the two plots fail differently — a path
    # plot of 5000 polylines is an unreadable hairball, while a capped LANE LIST is a lie: "pick track
    # 2001" has no answer if 2001 was never sent, and the panel cannot even say it exists.
    occupancy = get(q, "occupancy", "") in ("1", "true")
    limit = something(tryparse(Int, get(q, "limit", "")), occupancy ? 20000 : 500)
    ids   = _query_list(q, "ids")
    color_by = get(q, "colorBy", "")
    try
        out = Any[]
        eff_color, eff_kind = "", "none"
        # ONE colour kind across the groups: every facet is drawn on one scale (`track_groups_paths`)
        for (g, p) in zip(groups, track_groups_paths(groups; limit = limit, ids = ids, color_by = color_by,
                                                     occupancy = occupancy))
            # a column this image lacks falls back to uncoloured for THAT group; the top-level answer is
            # what the picker should show, so it reports the colour any group actually resolved
            if p.color_kind != "none" && eff_kind == "none"
                eff_color, eff_kind = p.color_by, p.color_kind
            end
            push!(out, (; _track_group_meta(g)..., tracked = true,
                          total = p.total, shown = p.shown, stepScale = p.step_scale,
                          colorBy = p.color_by, colorKind = p.color_kind,
                          values = p.values, paths = p.paths, sources = p.sources))
        end
        200, JSON3.write(_json_safe((; valueName = vn, tracked = true, groups = out,
                            dropped = dropped,
                            total = sum(g -> g.total, out), shown = sum(g -> g.shown, out),
                            colorBy = eff_color, colorKind = eff_kind, _stale_meta(track_groups_stale_pops(groups))...)))
    catch e
        _gerr(500, "could not read tracks: " * sprint(showerror, e))
    end
end

# ── GET /api/tracking/diagnostics — the celltrackR QC battery ─────────────────
# MSD, velocity autocorrelation, step-angle-to-the-volume-edge, pair angle-vs-distance, the
# Hotelling drift test, and the per-movie headings — the whole battery from ONE package roll-up (`track_diagnostics`), which is
# the same call `tracking.track_measures` banks as QC. The plot and the finding therefore cannot
# disagree about whether an image drifts.
#
# `findings` comes back with the curves on purpose: the panel shows what the run already concluded
# rather than re-deriving a verdict in TypeScript from the numbers, which is how a second, quietly
# different threshold gets introduced.
#
# Cohort-shaped like the paths route above (see the shared header): one entry per group, each group's
# images POOLED — a condition is judged on all of its replicates, and every diagnostic here is per-track
# or per-step arithmetic, so pooling is the concatenation. The one exception is handled where it belongs:
# `track_group_diagnostics` keeps the pair scan inside one movie.
#
# The pair and step clouds are SAMPLED and report their totals — 374 tracks is ~70k pairs, and shipping all
# of them to draw a scatter nobody reads at that density is a slow page for nothing. What *Next* flags is
# always among them (`track_group_points`), with the track and frame each dot is. The cap is per group, so a
# two-arm plot is not half a plot. `source` counts from 0 into the group's `sources`.
function api_track_diagnostics(req::HTTP.Request)
    q = HTTP.queryparams(HTTP.URI(req.target))
    groups, dropped, vn, err = _track_plot_groups(q)
    err === nothing || return err
    isempty(groups) &&
        return 200, JSON3.write((; valueName = vn, tracked = false, groups = [], dropped = dropped))

    _num(key, default) = (v = get(q, key, ""); isempty(v) ? default : something(tryparse(Float64, v), default))
    cap = Int(_num("pairLimit", 5000.0))
    try
        out = Any[]
        for g in groups
            d = track_group_diagnostics(g; max_lag = Int(_num("maxLag", 10.0)),
                                          step_spacing = Int(_num("stepSpacing", Float64(DRIFT_STEP_SPACING))))
            d === nothing && continue
            pts = track_group_points(g, d; limit = max(cap, 1))
            push!(out, (; _track_group_meta(g)..., tracked = true, sources = pts.sources,
                nTracks = d.summary.nTracks,
                msd  = (; lag = d.msd.lag, value = d.msd.msd, sem = d.msd.sem, n = d.msd.n),
                acor = (; lag = d.acor.lag, value = d.acor.acor, sem = d.acor.sem, n = d.acor.n),
                plane = (; distance = d.plane.profile.distance, angle = d.plane.profile.angle,
                           expected = PLANE_ANGLE_UNBIASED,
                           angleNear = d.plane.verdict.mean_angle_near,
                           angleFar  = d.plane.verdict.mean_angle_far,
                           suspect   = d.plane.verdict.suspect),
                pairs = (; pts.pairs..., source = pts.pairs.source .- 1,
                           trend = pair_angle_trend(d.pairs.angle, d.pairs.distance),
                           shown = length(pts.pairs.angle), total = count(isfinite, d.pairs.distance),
                           meanAngleFar = d.drift.pairs.mean_angle_far,
                           drifting = d.drift.pairs.drifting,
                           skipped = d.summary.pairsSkipped, maxTracks = PAIR_SCAN_MAX_TRACKS),
                steps = (; pts.steps..., source = pts.steps.source .- 1, shown = length(pts.steps.step)),
                drift = (; p = d.drift.test.p, statistic = d.drift.test.statistic, n = d.drift.test.n,
                           meanStep = d.drift.test.mean_step, drifting = d.drift.test.drifting,
                           stepSpacing = d.drift.test.step_spacing, alpha = DRIFT_ALPHA),
                # `pBound`: "below" = P under one frame (unresolved, M/σ still fitted), "above" = past
                # the lags (ok = false) — `msd_furth_fit`; null when P was resolved
                furth = (; M = d.furth.M, P = d.furth.P, sigma = d.furth.sigma, ok = d.furth.ok,
                          nDims = d.furth.n_dims,
                          pBound = d.furth.p_bound === :none ? nothing : String(d.furth.p_bound)),
                durationBias = (; speed = d.durationBias.speed, duration = d.durationBias.duration,
                                  rho = d.durationBias.rho, n = d.durationBias.n,
                                  biased = d.durationBias.biased),
                order = (; t = d.order.t, phi = d.order.phi, n = d.order.n, chance = d.order.chance),
                # one entry per MOVIE, never pooled — a bearing means nothing across images
                # (`track_headings.jl`); `alpha` is the level the panel's critical ring is drawn at
                headings = (; movies = track_group_headings(g, d), alpha = HEADING_ALPHA,
                              minSteps = HEADING_MIN_STEPS, minTracks = HEADING_MIN_TRACKS),
                summary = (; msdSlope = d.summary.msdSlope, motionKind = d.summary.motionKind,
                             persistenceLag = d.summary.persistenceLag,
                             furthM = d.summary.furthM, furthP = d.summary.furthP,
                             furthSigma = d.summary.furthSigma, durationRho = d.summary.durationRho,
                             orderMean = d.summary.orderMean, orderChance = d.summary.orderChance,
                             nDuplicatePairs = d.summary.nDuplicatePairs),
                findings = track_diagnostic_findings(d)))
        end
        # `_json_safe` (plotting_api.jl): "not assessed" is NaN in the package and MUST be null on the
        # wire — JSON has no NaN literal, so an unassessable drift p would 500 the whole panel
        200, JSON3.write(_json_safe((; valueName = vn, tracked = !isempty(out),
                                       groups = out, dropped = dropped, _stale_meta(track_groups_stale_pops(groups))...)))
    catch e
        _gerr(500, "could not compute track diagnostics: " * sprint(showerror, e))
    end
end

# The untracked cells by frame: `t => [(label, x, y, z)]`. Typed columns in (a function barrier). A
# missing / NaN coordinate skips the cell: rounding a NaN `t` throws, and a NaN x/y/z would reach the
# payload as a bare `NaN` token, which is not JSON.
function _untracked_buckets(labs::AbstractVector, tids::AbstractVector, ts::Vector{Float64},
                            xs::Vector{Float64}, ys::Vector{Float64}, zs::Vector{Float64})
    buckets = Dict{Int,Vector{Tuple{Int,Float64,Float64,Float64}}}()
    @inbounds for r in eachindex(labs, tids, ts, xs, ys, zs)
        Cecelia._is_untracked(tids[r]) || continue
        tf = ts[r]; x = xs[r]; y = ys[r]; z = zs[r]
        all(isfinite, (tf, x, y, z)) || continue
        lab = Int(round(Float64(labs[r])))
        push!(get!(buckets, Int(round(tf)), Tuple{Int,Float64,Float64,Float64}[]), (lab, x, y, z))
    end
    buckets
end

# ── GET /api/tracking/selection — what is picked in the viewer, as TRACKS ─────
# The bridge from "I can see that track is wrong" to an edit. Pick-cell / pick-rect store the
# enclosed label ids as the transient pick selection (`_set_pick_selection!`); this resolves them
# to the TRACKS those cells belong to, which is the vocabulary the correction ops speak.
#
# Without it the correction surface only answered "fix what the detector found". Finding the track you
# can SEE meant reading its id off the viewer and hunting for it in a table — the exact chore the
# worklist exists to remove, reintroduced for the case the detector misses.
#
# Each `want`ed cell's track into `counts` (cells per track); returns how many are untracked. Whole
# columns in (a function barrier), never `df[r, name]` per cell — this walks the whole cell table.
# "Is this tracked" is `Cecelia._is_untracked`, the tracking code's one rule — a 0 or NaN id is a cell
# with no track, and those are exactly the ones `points.add` exists for.
function _track_selection_counts!(counts::Dict{Int,Int}, labs::AbstractVector, tids::AbstractVector,
                                  want::Set{Int})::Int
    n_untracked = 0
    @inbounds for r in eachindex(labs, tids)
        Int(round(Float64(labs[r]))) in want || continue
        v = tids[r]
        if !Cecelia._is_untracked(v)
            tid = Int(round(Float64(v)))
            counts[tid] = get(counts, tid, 0) + 1
        else
            n_untracked += 1
        end
    end
    n_untracked
end

# Read-only, and cheap: the selection is in memory and the cell table is read for one obs column.
function api_track_selection(req::HTTP.Request)
    q = HTTP.queryparams(HTTP.URI(req.target))
    img, err = _gating_image(get(q, "projectUid", ""), get(q, "imageUid", ""))
    err === nothing || return err
    vn = _resolve_vn(img, get(q, "valueName", ""))

    labels = _get_pick_selection(img._dir, vn)
    (labels === nothing || isempty(labels)) &&
        return 200, JSON3.write((; valueName = vn, labels = Int[], tracks = [],
                                   nLabels = 0, nUntracked = 0))

    props = img_label_props_path(img, vn)
    isfile(props) || return _gerr(400, "no labelProps for valueName '$vn'")
    try
        lp = label_props(props)
        ("track_id" in col_names(lp; data_type = :obs)) ||
            return 200, JSON3.write((; valueName = vn, labels = labels, tracks = [],
                                       nLabels = length(labels), nUntracked = length(labels)))
        select_cols(lp, ["track_id"])
        df = as_df(lp; include_x = false, include_obs = true)

        counts = Dict{Int,Int}()
        # the columns, not `df[r, name]` per cell — `api/` does not `using DataFrames` (no `nrow`)
        n_untracked = _track_selection_counts!(counts, df.label, df.track_id, Set{Int}(labels))
        # most-represented track first: the one the user drew around is the one with the most cells
        # inside the region, not the one with the lowest id
        order = sort!(collect(keys(counts)); by = t -> (-counts[t], t))
        200, JSON3.write((; valueName = vn, labels = labels,
                            tracks = [(; track = t, nCells = counts[t]) for t in order],
                            nLabels = length(labels), nUntracked = n_untracked))
    catch e
        _gerr(500, "could not resolve the selection: " * sprint(showerror, e))
    end
end

# ── GET /api/tracking/detections — per-frame untracked cells (P3) ─────────────
# For the "untracked lane" on the timeline (docs/todo/TRACK_SCHEME_PLAN.md → Decision 6, P3): every
# frame's cells that carry no track_id, with their labels and centroids so the lane can be drawn
# against the holes in the tracks they might fill.
#
# Same `pops` scoping as `/api/tracking/issues`: ids are unique only in one segmentation, so a POOLED group answers `tracked=false` + `pooled=true`
# and empty frames rather than a wrong list. Cells come from `track_group_frame` (scoped path) or
# `label_props` (whole segmentation), the same two-branch as the issues route.
#
# Response: `{ valueName, tracked, frames: [{ t, count, labels, x, y, [z] }] }`. Frames with no
# untracked cells are omitted (a scheme draws NO rect for zero, not one of zero height). Labels are
# integers; coordinates are µm via the shared
# `scale_centroids!`, so the lane and the picker agree with the paths route.
#
# Read-only. Adding a cell to a track is the viewer's (`track_add`, `/api/labels/edits`).
function api_track_detections(req::HTTP.Request)
    q = HTTP.queryparams(HTTP.URI(req.target))
    img, err = _gating_image(get(q, "projectUid", ""), get(q, "imageUid", ""))
    err === nothing || return err
    vn = _resolve_vn(img, get(q, "valueName", ""))
    props = img_label_props_path(img, vn)
    isfile(props) || return _gerr(400, "no labelProps for valueName '$vn'")
    pixel_res, _ = img_physical_sizes(img)

    # Same shape as `api_track_issues`: `pops` scopes to a group frame, absent = whole segmentation
    cells = nothing
    if !isempty(get(q, "pops", ""))
        groups, _, gvn, gerr = _track_plot_groups(q)
        gerr === nothing || return gerr
        isempty(groups) &&
            return 200, JSON3.write((; valueName = gvn, tracked = false, frames = []))
        scoped = first(groups)
        f = track_group_frame(scoped)
        f === nothing &&
            return 200, JSON3.write((; valueName = vn, tracked = false, pooled = true, frames = []))
        cells = (; df = f.df, spatial = f.spatial,
                   value_name = isempty(f.value_name) ? vn : f.value_name)
    else
        lp = label_props(props)
        ("track_id" in col_names(lp; data_type = :obs)) ||
            return 200, JSON3.write((; valueName = vn, tracked = false, frames = []))
        spatial  = centroid_columns(lp; order = [:x, :y, :z])
        temporal = temporal_columns(lp)
        isempty(temporal) &&
            return 200, JSON3.write((; valueName = vn, tracked = false, frames = []))
        select_cols(lp, vcat(spatial, temporal, ["track_id"]))
        d = as_df(lp; include_x = false, include_obs = true)
        scale_centroids!(d, pixel_res)          # µm, via the ONE shared conversion
        t_col = first(temporal)
        t_col == "centroid_t" || (d[!, :centroid_t] = d[!, Symbol(t_col)])
        cells = (; df = d, spatial = spatial, value_name = vn)
    end
    df, spatial, vn = cells.df, cells.spatial, cells.value_name

    try
        # Same "is this untracked" rule as the engine — `Cecelia._is_untracked`
        # (`app/src/tracking/track_correction.jl:53`). Reaching in on purpose: it is documented as
        # the codebase's ONE answer to the question, and reproducing it here would drift.
        has_x = "centroid_x" in spatial
        has_y = "centroid_y" in spatial
        has_z = "centroid_z" in spatial
        # whole columns once (`_col_or`: a missing / non-number reads NaN), never `df[r, name]` per
        # cell; an absent axis is the flat 0.0. `length(df.label)`, not `nrow` — no DataFrames in `api/`
        n = length(df.label)
        axis(c, has) = has ? Cecelia._col_or(getproperty(df, Symbol(c)), NaN) : zeros(n)
        buckets = _untracked_buckets(df.label, df.track_id, Cecelia._col_or(df.centroid_t, NaN),
                                     axis("centroid_x", has_x), axis("centroid_y", has_y),
                                     axis("centroid_z", has_z))
        ts = sort!(collect(keys(buckets)))
        frames = Any[]
        for t in ts
            rows = buckets[t]
            labels = Int[r[1] for r in rows]
            xs = Float64[r[2] for r in rows]
            ys = Float64[r[3] for r in rows]
            entry = if has_z
                (; t = t, count = length(labels), labels = labels, x = xs, y = ys,
                   z = Float64[r[4] for r in rows])
            else
                (; t = t, count = length(labels), labels = labels, x = xs, y = ys)
            end
            push!(frames, entry)
        end
        200, JSON3.write((; valueName = vn, tracked = true, frames = frames))
    catch e
        _gerr(500, "could not read detections: " * sprint(showerror, e))
    end
end
