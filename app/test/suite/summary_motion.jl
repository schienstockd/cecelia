using Random: Xoshiro
# ── plot_summary_data + motion + uns + anisotropy testsets ────────────
# Four sections covering: plot_summary_data (KDIeEm B) — the plot payload builder, motion
# dimensionality detection (2D vs 3D), uns reader (anisotropy grid), and anisotropy
# notebook readouts. Extracted from suite.jl to keep it small enough to merge without EOF
# conflicts on every append. The extracted file loads inside this file's aggregating
# testset scope, so any helpers defined earlier in suite.jl are still in scope (lexical
# include).

@testset "plot_summary_data (KDIeEm B)" begin
    h5  = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    trk = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B__tracks.h5ad")
    if !have_fixture(h5) || !have_fixture(trk)
        @test_skip "plot_summary_data (fixture missing)"
    else
        td = mktempdir(); mkpath(joinpath(td, "labelProps"))
        cp(h5,  joinpath(td, "labelProps", "B.h5ad"))
        cp(trk, joinpath(td, "labelProps", "B__tracks.h5ad"))
        img = CciaImage(uid="KDIeEm", dir=td)
        img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"

        # histogram of per-track speed (granularity=:track): shared edges, every track binned
        h = plot_summary_data(img, "live", ["B/_tracked"], "histogram";
                              measure="live.track.speed", granularity=:track, nbins=20)
        @test h["chartType"] == "histogram"
        @test length(h["binEdges"]) == 21
        @test length(h["series"]) == 1
        ntr = nrow(pop_df(img, "live", ["B/_tracked"]; granularity=:track))
        @test sum(h["series"][1]["counts"]) == ntr

        # mock a categorical per-cell column, then frequency over the tracked cells
        cells = label_props(img; value_name="B") |> select_cols(["track_id"]) |> as_df
        mock = DataFrame("label" => cells.label,
                         "mock.state" => [Float64((l % 3) + 1) for l in cells.label])
        label_props(img_label_props_path(img, "B")) |> add_obs(mock) |> save!
        f = plot_summary_data(img, "live", ["B/_tracked"], "frequency";
                              measure="mock.state", granularity=:cell, normalize=:fraction)
        @test f["chartType"] == "frequency"
        @test Set(f["categories"]) ⊆ Set(["1", "2", "3"])
        @test length(f["series"]) == 1
        props = f["series"][1]["values"]
        @test all(0 .<= props .<= 1) && isapprox(sum(props), 1.0; atol=1e-9)

        # measureType auto-detection: continuous speed → numeric; integer code set → categorical
        @test h["measureType"] == "numeric"
        @test f["measureType"] == "categorical"

        # bar: mean + all three error metrics (sd, sem = sd/√n, ci95 ≈ 1.96·sem)
        br = plot_summary_data(img, "live", ["B/_tracked"], "bar";
                               measure="live.track.speed", granularity=:track)
        s = br["series"][1]
        @test Set(keys(s)) ⊇ Set(["value", "sd", "sem", "ci95", "n"])
        @test s["sem"] ≈ s["sd"] / sqrt(s["n"])
        @test s["ci95"] ≈ 1.96 * s["sem"]

        # raw points: boxplot with raw_points carries downsampled values (≤ cap); "points" chart
        bx = plot_summary_data(img, "live", ["B/_tracked"], "boxplot";
                               measure="live.track.speed", granularity=:track,
                               raw_points=true, max_points=10)
        @test length(bx["series"][1]["points"]) == min(ntr, 10)
        # max_points=0 → every point (the box/strip Subsample toggle switched off sends maxPoints 0)
        bxall = plot_summary_data(img, "live", ["B/_tracked"], "boxplot";
                                  measure="live.track.speed", granularity=:track,
                                  raw_points=true, max_points=0)
        @test length(bxall["series"][1]["points"]) == bxall["series"][1]["n"] == ntr
        @test bxall["series"][1]["median"] == bx["series"][1]["median"]   # the cap never moves the stats
        pts = plot_summary_data(img, "live", ["B/_tracked"], "points";
                                measure="live.track.speed", granularity=:track, max_points=10)
        @test pts["chartType"] == "points" && length(pts["series"][1]["points"]) == min(ntr, 10)
        # without raw_points, boxplot carries no payload of values
        bx0 = plot_summary_data(img, "live", ["B/_tracked"], "boxplot";
                                measure="live.track.speed", granularity=:track)
        @test isempty(bx0["series"][1]["points"])
    end
end

@testset "motion dimensionality detection (2D vs 3D)" begin
    # build a Track by cumulative-summing per-step [dx,dy,dz] vectors — x, y, z, the order
    # `_load_tracks_with_labels` builds (`TRACK_AXES`), never skimage's z-first
    mk(steps) = begin
        P = zeros(length(steps) + 1, 3)
        for k in 1:length(steps); P[k+1, :] = P[k, :] .+ steps[k]; end
        Cecelia.Track(1, Float64.(0:length(steps)), P)
    end
    dy(k) = 2 + 0.5 * cos(k / 3); dx(k) = 2 + 0.5 * sin(k / 3)   # persistent forward heading in xy
    # z either tracks the persistent xy motion (real 3D) or oscillates with large amplitude (jitter)
    real(rng)   = mk([[dx(k), dy(k), 2 + 0.5*sin(k/3)] for k in rng])
    jitter(rng) = mk([[dx(k), dy(k), (-1.0)^k * 4.0]   for k in rng])
    trks_real   = [real(t*20 : t*20+14)   for t in 1:8]
    trks_jitter = [jitter(t*20 : t*20+14) for t in 1:8]

    d3 = Cecelia._detect_motion_dims(trks_real)
    @test d3.dims == 3 && d3.z_used            # persistent z → keep 3D
    d2 = Cecelia._detect_motion_dims(trks_jitter)
    @test d2.dims == 2 && !d2.z_used           # oscillating/anti-persistent z → in-plane 2D
    @test d2.metrics["autocorrZ"] < 0          # jitter signature

    # collapsing to 2D drops z and keeps the in-plane x, y — the measures are then x–y measures
    tj = first(trks_jitter)
    c2 = Cecelia._collapse_to_2d(tj)
    @test c2.coords == tj.coords[:, 1:2]
    @test Cecelia.track_length(c2) ≈ sum(k -> hypot(dx(k), dy(k)), 20:34)   # steps of trks_jitter[1]

    # a 2D-only track set (no z column) is trivially 2D
    P2 = zeros(12, 2); for k in 1:11; P2[k+1, :] = P2[k, :] .+ [dx(k), dy(k)]; end
    @test Cecelia._detect_motion_dims([Cecelia.Track(1, Float64.(0:11), P2)]).dims == 2
end

# docs/validation/runs/2026-12-24-methods-audit-track-measures.md: `auto` leaves Z out
# where its steps show no persistence; a persistent but noisy Z is unclear, so it stays 3D and is flagged
@testset "motion dimensionality: unclear or too little data stays 3D at low confidence" begin
    rng = Xoshiro(1)
    # the same persistent walk in x, y and z (each step keeps 0.3 of the last), plus localisation noise of
    # half a step: enough to hide Z's persistence, not to make it reverse (3D, low in 199 of 200 seeds)
    walk(id) = begin
        v = randn(rng, 3); P = zeros(21, 3)
        for k in 2:21; v = 0.3 .* v .+ sqrt(1 - 0.3^2) .* randn(rng, 3); P[k, :] = P[k-1, :] .+ v; end
        Cecelia.Track(id, Float64.(0:20), P .+ 0.5 .* randn(rng, 21, 3))
    end
    tracks = [walk(i) for i in 1:200]
    unclear = Cecelia._detect_motion_dims(tracks)
    @test unclear.dims == 3 && unclear.confidence == "low" && unclear.metrics["nSteps"] >= 50
    few = Cecelia._detect_motion_dims(tracks[1:2])
    @test few.dims == 3 && few.confidence == "low" && few.metrics["nSteps"] < 50
end

# #3340: random 3D motion was called Z jitter at high confidence
@testset "motion dimensionality: Z jitter is told from random Z motion (#3340)" begin
    # each step keeps `keep` of the last; error SD (in steps) per axis; `arrested` cells do not move
    walks(rng, keep, err; n = 200, arrested = 0, push = zeros(3)) = map(1:n) do id
        v = randn(rng, 3); P = zeros(16, 3)
        for k in 2:16
            v = keep .* v .+ sqrt(1 - keep^2) .* randn(rng, 3)
            P[k, :] = P[k-1, :] .+ (id <= arrested ? 0.0 : 1.0) .* (v .+ push)
        end
        Cecelia.Track(id, Float64.(0:15), P .+ randn(rng, 16, 3) .* reshape(err, 1, 3))
    end
    for seed in 1:10
        dims(args...; kw...) = Cecelia._detect_motion_dims(walks(Xoshiro(seed), args...; kw...))
        for d in (dims(0.0, [0.5, 0.5, 0.5]), dims(0.0, [0.3, 0.3, 0.3]; arrested = 100, push = [0.3, 0.2, 0.0]),
                  dims(0.0, [0.5, 0.5, 0.5]; n = 10))
            @test d.dims == 3 && d.confidence == "low"
        end
        noisy = dims(0.6, [0.2, 0.2, 1.5])
        @test noisy.dims == 2 && noisy.confidence == "high"
        # step variance 1, error variance 2.25: a true share of 4.5 / 5.5 = 0.82. In-plane error and the
        # 2 standard errors lower the estimate, to about 0.67 here; it must not come out above the truth
        @test 0.5 < noisy.metrics["zJitterShare"] < 4.5 / 5.5
        @test dims(0.6, [0.2, 0.2, 0.2]).confidence == "high" && dims(0.6, [0.2, 0.2, 0.2]).dims == 3
    end
end

@testset "track measures: auto measures in the plane it detected, per image" begin
    fx = fixture_for(:cells, :tracked, :real, Symbol("3d"))
    if fx === nothing
        @test_skip "track measures auto dims (fixture missing)"
    else
        h5, vn = fixture_table(fx), fx.value_name
        # the movie's Z steps reverse (lag-1 autocorrelation about -0.36). Read at a small Z step they are
        # lost in the XY motion and Z is unclear; read at a large one they swamp it, which is jitter.
        speeds(dims, z_um) = begin
            td = mktempdir(); mkpath(joinpath(td, "labelProps"))
            cp(h5, joinpath(td, "labelProps", "$vn.h5ad"))
            img = CciaImage(uid = fx.uid, dir = td)
            img.label_props[vn] = "$vn.h5ad"; img.label_props["_active"] = vn
            img.meta["PhysicalSizeZ"] = z_um
            res = Cecelia._run_task(Cecelia.TrackMeasures(), img,
                                    Dict{String,Any}("valueName" => vn, "dims" => dims); on_log = _ -> nothing)
            t = label_props(img_track_props_path(img, vn)) |> select_cols(["live.track.speed"]) |> as_df
            res["dims"], sort!(t, :label)[!, "live.track.speed"]
        end
        for (z_um, want) in ((0.1, 3), (50.0, 2))
            d, v = speeds("auto", z_um)
            @test d == want
            @test isequal(v, last(speeds("$(want)D", z_um)))
            @test !isequal(v, last(speeds("$(5 - want)D", z_um)))      # the two really differ here
        end
    end
end

# The run form asks before tracking has run: the segmentation's axes answer, not a "3D" fallback
@testset "detect_motion_dims before tracking" begin
    a2 = Cecelia._motion_dims_from_axes(["centroid_y", "centroid_x"], false)
    @test a2.dims == 2 && !a2.z_used && a2.confidence == "high"          # 2D seg: 2D, tracked or not
    @test Cecelia._motion_dims_from_axes(["centroid_y", "centroid_x"], true).dims == 2
    a3 = Cecelia._motion_dims_from_axes(["centroid_z", "centroid_y", "centroid_x"], false)
    @test a3.dims == 3 && a3.confidence == "low" && occursin("no tracks", a3.reason)
    @test Cecelia._motion_dims_from_axes(["centroid_z", "centroid_y", "centroid_x"], true) === nothing

    # end to end on an untracked 3D table: answers instead of erroring on the missing track_id
    fx3 = fixture_for(:cells, Symbol("3d"))
    p3 = joinpath(mktempdir(), "seg.h5ad"); cp(fixture_table(fx3), p3)
    d3 = Cecelia.detect_motion_dims(p3, [1.0, 1.0, 1.0], 1.0)
    @test d3.dims == 3 && d3.confidence == "low" && occursin("no tracks", d3.reason)

    # the reported case — a 2D movie, untracked — on real data once a fixture exists
    fx2 = fixture_for(:cells, :movie, Symbol("2d"); need = "cells-2d-movie")
    if fx2 === nothing
        @test_skip "untracked 2D movie (test-data/NEEDS.toml → cells-2d-movie)"
    else
        p2 = joinpath(mktempdir(), "seg.h5ad"); cp(fixture_table(fx2), p2)
        @test Cecelia.detect_motion_dims(p2, [1.0, 1.0, 1.0], 1.0).dims == 2
    end
end

# The loader and the consumers above agree on one axis order: on a real tracked z-stack the loader's
# columns ARE centroid_x, _y, _z (scaled), so position k of `coords` is `TRACK_AXES[k]`
@testset "track coords follow TRACK_AXES (loader contract)" begin
    fx = fixture_for(:cells, :movie, Symbol("3d"), :tracked)
    tl = Cecelia._load_tracks_with_labels(fixture_table(fx), [5.0, 2.0, 3.0], 1.0)   # [sz, sy, sx]
    @test !isempty(tl)
    tr, lbls = first(tl)
    @test size(tr.coords, 2) == 3
    df = Cecelia.as_df(Cecelia.label_props(fixture_table(fx)) |>
                       Cecelia.select_cols(["centroid_x", "centroid_y", "centroid_z"]))
    r = findfirst(==(lbls[1]), df.label)
    @test tr.coords[1, :] ≈ [df.centroid_x[r] * 3.0, df.centroid_y[r] * 2.0, df.centroid_z[r] * 5.0]
    @test Cecelia.TRACK_AXES == (:x, :y, :z)
end

# the cached form: one slot per h5ad, recomputed when the file or the calibration it was scaled with
# changes — a z step of 1 vs 20 µm is a different answer from the same file
@testset "detect_motion_dims cache stamp" begin
    fx = fixture_for(:cells, :movie, :tracked)
    begin
        p = joinpath(mktempdir(), "B.h5ad"); cp(fixture_table(fx), p)
        a = Cecelia.detect_motion_dims(p, [1.0, 1.0, 1.0], 1.0)
        @test Cecelia.detect_motion_dims(p, [1.0, 1.0, 1.0], 1.0) === a          # hit
        st = Cecelia._MOTION_DIMS_CACHE.data[p][1]
        Cecelia.detect_motion_dims(p, [20.0, 1.0, 1.0], 1.0)
        @test Cecelia._MOTION_DIMS_CACHE.data[p][1] != st                        # same slot, new stamp
        @test count(k -> k == p, Cecelia._MOTION_DIMS_CACHE.order) == 1
    end
end

# ── uns reader: the anisotropy grid on the branch sidecar ─────────────────────────────────────
# The one thing worth pinning here is the DIMENSION REVERSAL. HDF5 stores C-order, Julia reads
# column-major, so a numpy (T, y, x, comp) array arrives as (comp, x, y, T) — every axis flipped,
# INCLUDING the two box axes, which are equal-length and would therefore swap silently. The
# fixture's values encode their own (t, y, x) coordinates precisely so a transposed read fails
# instead of passing on symmetry.
@testset "uns reader (anisotropy grid)" begin
    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "aniso__branch.h5ad")
    if !have_fixture(h5)
        @test_skip "aniso__branch fixture (missing)"
    else
        lp = label_props(h5)
        @test "orientation_coords" in uns_keys(lp) && "orientation_meta" in uns_keys(lp)

        # producer order = numpy order: (T, y_boxes, x_boxes, component)
        coor = uns_array(lp, "orientation_coords")
        @test size(coor) == (3, 4, 4, 2)
        # value encodes 100t + 10y + x, so this catches an axis swap, not just a shape match
        @test coor[1, 1, 1, 1] ≈ 0.0f0
        @test coor[3, 2, 4, 1] ≈ 100 * 2 + 10 * 1 + 3      # t=2, y=1, x=3 (0-based)
        @test coor[3, 2, 4, 2] ≈ 1000 + 100 * 2 + 10 * 1 + 3
        @test size(uns_array(lp, "orientation_eigvec")) == (3, 4, 4, 2, 2)
        @test size(uns_array(lp, "orientation_box_coherence")) == (3, 4, 4)

        # as_stored hands back the raw (reversed) layout for a caller that wants it
        @test size(uns_array(lp, "orientation_coords"; as_stored=true)) == (2, 4, 4, 3)

        # the self-describing block — strings, scalars and arrays all round-trip
        m = uns_dict(lp, "orientation_meta")
        @test m["box_size_px"] == 15 && m["sigma_px"] ≈ 12.0
        @test m["source"] == "skeleton" && m["fibre_direction"] == "minor"
        @test m["eigval_order"] == "ascending" && m["eigvec_layout"] == "vec_major"
        @test Int.(m["t_index"]) == [0, 1, 2]
        @test length(m["scale_um_per_px"]) == 2

        # absent key, and a group requested as an array (or vice versa) → nothing, not a throw
        @test uns_array(lp, "no_such_key") === nothing
        @test uns_array(lp, "orientation_meta") === nothing
        @test uns_dict(lp, "orientation_coords") === nothing

        # `orientation_summary` is a pandas DataFrame in uns — a third encoding, read by uns_df
        s = uns_df(lp, "orientation_summary")
        @test s isa DataFrame && nrow(s) == 3
        @test "anisotropy" in names(s) && "MF_full_length" in names(s)
        @test Float64.(s.anisotropy) ≈ [0.21, 0.32, 0.43] atol = 1e-6
        @test uns_df(lp, "orientation_coords") === nothing      # a plain array is not a dataframe
        @test uns_df(lp, "no_such_key") === nothing
    end
end

# ── The notebook readouts: quiver_df / branch_segments / anisotropy_df ────────────────────────
# These three are the whole point of the anisotropy pass — the arrows, the branch network and
# the per-image scalar, as tidy frames a Pluto notebook can plot directly (docs/NOTEBOOKS.md).
# The fixture is built so a WRONG read fails: the fibre (minor) eigenvector is a pure +x unit
# vector and the major one is +y, so taking the wrong eigenvector rotates every arrow 90°.
@testset "anisotropy notebook readouts" begin
    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "aniso__branch.h5ad")
    # MAINT-EXEMPT: branch tables are not in the fixture registry (no property names "a second branch table")
    h2 = fixture_path("testpr", "1", "KDIeEx", "labelProps", "aniso__branch.h5ad")
    if !have_fixture(h5) || !have_fixture(h2)
        @test_skip "aniso__branch fixture (missing)"
    else
        # EXPLICIT uids. `@testset` reseeds the global RNG per testset, so `gen_uid()` deals
        # every testset the SAME sequence — two testsets that both create a project+set+image
        # land in the same directory. Harmless until one of them, like this pair, asserts on
        # the directory's CONTENTS.
        proj = create_project!(name="aniso-fixture")
        s = add_set!(proj; name="set-A")
        img = add_image!(s; name="img-a", uid="anisoA")
        dir = img_label_props_dir(img); mkpath(dir)
        rm.(joinpath.(dir, readdir(dir)); force=true)     # a previous run's copies
        cp(h5, img_branch_props_path(img, "SHG"))

        @test img_branch_value_names(img) == ["SHG"]

        # ── arrows ────────────────────────────────────────────────────────────────────────
        q = quiver_df(img; value_name="SHG")
        @test nrow(q) == 3 * 4 * 4                       # every frame, every box
        @test sort(unique(q.t)) == [0, 1, 2]
        # the MINOR eigenvector is (y=0, x=1) ⇒ u=1, v=0. If the reader took the major one
        # instead the arrows would come back (0, 1) — a silent 90° rotation.
        @test all(q.u .≈ 1.0) && all(q.v .≈ 0.0)
        # box centres, and that x/y did not swap: coor[...,1] is y, coor[...,2] is x
        r = only(q[(q.t .== 2) .& (q.iy .== 1) .& (q.ix .== 3), :] |> eachrow)
        @test r.y ≈ 100 * 2 + 10 * 1 + 3
        @test r.x ≈ 1000 + 100 * 2 + 10 * 1 + 3
        # the deliberately-empty box carries its zero length through, so it can be filtered out
        @test only(q[(q.t .== 0) .& (q.iy .== 0) .& (q.ix .== 0), :].length) == 0.0
        @test count(>(0.0), q.length) == 3 * (16 - 1)

        @test nrow(quiver_df(img; value_name="SHG", t=1)) == 16
        @test_throws ErrorException quiver_df(img; value_name="SHG", t=99)
        @test_throws ErrorException quiver_df(img; value_name="nope")

        # ── branch segments ───────────────────────────────────────────────────────────────
        b = branch_segments(img; value_name="SHG")
        @test nrow(b) == 6
        # x from axis 1, y from axis 0 — a swap here would mirror the whole network
        @test b.y1 == [0.0, 10, 20, 30, 40, 50] && b.x1 == [1.0, 11, 21, 31, 41, 51]
        @test b.y2 == [4.0, 14, 24, 34, 44, 54] && b.x2 == [5.0, 15, 25, 35, 45, 55]
        @test b.branch_type == [0, 1, 2, 3, 1, 2]
        @test nrow(branch_segments(img; value_name="SHG", t=1)) == 2

        # ── per-image scalar ──────────────────────────────────────────────────────────────
        a = anisotropy_df(img)
        @test nrow(a) == 3 && unique(a.uID) == [img.uid] && unique(a.value_name) == ["SHG"]
        @test a.t == [0, 1, 2]                           # from orientation_meta.t_index, not position
        @test Float64.(a.anisotropy) ≈ [0.21, 0.32, 0.43] atol = 1e-6
        @test "occupancy" in names(a) && "branching_act" in names(a)

        # a second branch table on the same image (SHG collagen + a DCs network) — long format,
        # one block per value_name, which is what makes a cross-image comparison filterable. The
        # second table DISAGREES (two frames, t 0 and 5, anisotropy 0.55 / 0.66 — make_aniso_fixture.py),
        # so a read that takes SHG's rows for DCs fails
        cp(h2, img_branch_props_path(img, "DCs"); force=true)
        a2 = anisotropy_df(img)
        @test nrow(a2) == 5 && sort(unique(a2.value_name)) == ["DCs", "SHG"]
        dcs = a2[a2.value_name .== "DCs", :]
        @test dcs.t == [0, 5]
        @test Float64.(dcs.anisotropy) ≈ [0.55, 0.66] atol = 1e-6
        @test Float64.(a2[a2.value_name .== "SHG", :anisotropy]) ≈ [0.21, 0.32, 0.43] atol = 1e-6
        @test nrow(anisotropy_df(img; value_name="SHG")) == 3

        # across images — the cohort frame Figure 4 panel D scatters; each image's rows are its own
        img2 = add_image!(s; name="img-b", uid="anisoB")
        mkpath(img_label_props_dir(img2))
        cp(h2, img_branch_props_path(img2, "SHG"); force=true)
        across = anisotropy_df([img, img2]; value_name="SHG")
        @test nrow(across) == 5 && sort(unique(across.uID)) == sort([img.uid, img2.uid])
        @test Float64.(across[across.uID .== img2.uid, :anisotropy]) ≈ [0.55, 0.66] atol = 1e-6
        @test Float64.(across[across.uID .== img.uid, :anisotropy]) ≈ [0.21, 0.32, 0.43] atol = 1e-6

        # an image with no branch table contributes nothing — never an error, never a zero row
        img3 = add_image!(s; name="img-c", uid="anisoC")
        @test nrow(anisotropy_df(img3)) == 0
        @test nrow(anisotropy_df([img, img3]; value_name="SHG")) == 3
    end
end

# The skeleton as drawn lines (`skeleton_segments`, app/src/skeleton_lines.jl) — the reader the viewer
# route and the movie closure share. The fixture is the real branching writer's output: a T-junction
# (bar on row 10, cols 2–38; stub on col 20, rows 2–10) at t 0 and 2, each branch straight, so each
# simplifies to one segment. x and y differ, so a swapped read fails.
@testset "skeleton lines (branch paths)" begin
    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "skel__branch.h5ad")
    if !have_fixture(h5)
        @test_skip "skel__branch fixture (missing)"
    else
        offsets, coords, axes = branch_paths(label_props(h5))
        @test axes == ["y", "x"]
        @test length(offsets) == 7 && offsets[1] == 0
        s = skeleton_segments(h5; is_stack = false)
        @test length(s) == 6                                  # 3 branches × 2 frames, 1 segment each
        @test sort(unique(s.t)) == [0, 2]
        @test !s.flat
        @test skeleton_segments(h5; is_stack = true).flat     # 2D lines over a stack: every plane
        segs0 = Set(Set([(s.x0[i], s.y0[i]), (s.x1[i], s.y1[i])]) for i in skeleton_segments_at(s, 0))
        # the stub (x = 20, y 2 → 10) and the two bar halves (y = 10) — x and y not swapped
        @test Set([(20f0, 2f0), (20f0, 10f0)]) in segs0
        @test Set([(2f0, 10f0), (20f0, 10f0)]) in segs0
        @test isempty(skeleton_segments_at(s, 1))
        @test all(==(0), s.plane)                             # 2D on one plane
        @test all(==(1), s.type)                              # a T: every branch runs end → junction
        @test all(==(-1), skeleton_segments(h5; is_stack = true).plane)
        # a segment crossing planes is split, one piece per plane it passes through
        pcs = Cecelia._plane_pieces((0f0, 0f0, 3f0), (6f0, 0f0, 6f0))
        @test last.(pcs) == [3, 4, 5, 6]
        @test pcs[1][1] == (0f0, 0f0, 3f0) && pcs[end][2] == (6f0, 0f0, 6f0)
        @test pcs[2][1][3] ≈ 3.5f0 && pcs[2][2][3] ≈ 4.5f0
        @test last.(Cecelia._plane_pieces((0f0, 0f0, 6f0), (1f0, 0f0, 3f0))) == [6, 5, 4, 3]
        @test last.(Cecelia._plane_pieces((0f0, 0f0, 2f0), (5f0, 0f0, 2f0))) == [2]
        # a table without paths (written before them) draws nothing rather than guessing
        @test skeleton_segments(fixture_path("testpr", "1", "KDIeEm", "labelProps", "aniso__branch.h5ad")) === nothing
    end
end

# A neighbour graph's edges (`spatial_graph_edges`, app/src/label_props.jl) — what the viewer and the
# movie draw as lines. Fixtures: the real `cellNeighbours` builder over B.h5ad frames 0–2, delaunay
# pruned at 60 µm on an uncalibrated (1 µm/px) image (`make_spatial_graph_fixture.py`). The counts are
# scipy's `nnz // 2` the builder printed; the rest is what a radius graph per frame means.
@testset "neighbour-graph edges (spatial_graph_edges)" begin
    net = fixture_path("testpr", "1", "KDIeEm", "spatialGraph", "net.h5ad")
    pooled = fixture_path("testpr", "1", "KDIeEm", "spatialGraph", "pooled.h5ad")
    if !have_fixture(net) || !have_fixture(pooled)
        @test_skip "spatialGraph fixtures (missing)"
    else
        lp = label_props(fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad"))
        view_centroid_cols(lp; order = [:x, :y, :z])
        df = as_df(lp; include_x = false, include_obs = false)
        cell = Dict(Int(r.label) => (Float64(r.centroid_x), Float64(r.centroid_y), Float64(r.centroid_z),
                                     round(Int, r.centroid_t)) for r in eachrow(df))
        dist(a, b) = sqrt(sum(abs2, (cell[a][1:3] .- cell[b][1:3])))
        for (path, n_edges, per_t) in ((net, 219, true), (pooled, 591, false))
            g = spatial_graph_edges(path)
            # every cell of frames 0–2, by label, and nothing else
            @test sort(g.label) == sort([l for (l, c) in cell if c[4] < 3])
            @test all(==("B"), g.value_name)
            @test length(g.i) == n_edges                       # each edge once
            @test all(g.i .< g.j)
            @test length(Set(zip(g.i, g.j))) == n_edges
            # a radius graph: no edge longer than the builder's 60 µm prune. In pixels, z unscaled: the
            # fixture is uncalibrated, so this pins the reader; the builder's µm conversion is pinned on
            # the calibrated copy by test_spatial_utils.py → TestGraphRadiusIsMicrons
            @test all(k -> dist(g.label[g.i[k]], g.label[g.j[k]]) <= 60, eachindex(g.i))
            if per_t
                # built per frame: `_t` is each cell's frame, and no edge joins two frames
                @test g.t !== nothing && all(r -> g.t[r] == cell[g.label[r]][4], eachindex(g.label))
                @test all(k -> g.t[g.i[k]] == g.t[g.j[k]], eachindex(g.i))
            else
                @test g.t === nothing
                @test any(k -> cell[g.label[g.i[k]]][4] != cell[g.label[g.j[k]]][4], eachindex(g.i))
            end
        end
    end
end
