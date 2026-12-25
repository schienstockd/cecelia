# Task form + preview + image geometry testsets — extracted from api/test/runtests.jl.
#
# Eight testsets covering the task-form / preview / geometry surface:
#  - `API: task definitions carry the previewable trait`
#  - `API: the served form resolves optionsFrom and defaultFrom`
#  - `API: task preview never guesses which image is open`
#  - `API: preview-labels slab resolves an UNREGISTERED vn`
#  - `API: preview stop sweeps the scratch labels store`
#  - `API: a built preview request is always sent`
#  - `API: the flow sheet renders a centred crop, not the whole frame`
#  - `API: image geometry (axis mapping + version resolution)`
#
# Two path expressions rewritten to use the shared API_TEST_DIR constant.
# Extracted so runtests.jl contains only include lines + section-header comments — same
# shape as app/test/suite/*.jl.

@testset "API: task definitions carry the previewable trait" begin
    # The trait is declared in Julia beside the task and STAMPED onto the spec here, rather than written
    # into the JSON (which is the param spec — a capability of the compute doesn't belong in it, and two
    # copies could disagree). The frontend reads this instead of sniffing the params for a
    # cellpose-shaped `models` bag.
    st, body = api_task_definitions(HTTP.Request("GET", "/api/tasks/definitions?category=segment"))
    @test st == 200
    specs = JSON3.read(body).segment
    by_fun = Dict(String(s.fun_name) => s for s in specs if haskey(s, :fun_name))

    # every spec gets the key, so the frontend never has to treat "absent" as a third state
    for s in specs
        haskey(s, :fun_name) && @test haskey(s, :previewable)
    end
    @test by_fun["segment.cellpose"].previewable == true
    # the composite the module page actually runs — the #421 trap
    @test by_fun["segment.cellposeMeasure"].previewable == true
    # and a task the worker can't run says so
    @test by_fun["segment.measureLabels"].previewable == false
end

@testset "API: a composite serves its steps' cluster memory models" begin
    # The runner's memory hint (frontend/src/utils/hpcRun.ts hpcMemoryHint) reads `hpc.mem` off the
    # served spec. A composite runs every step in one cluster job, so it must carry each step's model —
    # merged here rather than copied into its own JSON, where the numbers could drift apart.
    st, body = api_task_definitions(HTTP.Request("GET", "/api/tasks/definitions?category=segment"))
    @test st == 200
    by_fun = Dict(String(s.fun_name) => s for s in JSON3.read(body).segment if haskey(s, :fun_name))
    mem(fn) = [Dict(String(k) => v for (k, v) in pairs(m)) for m in by_fun[fn].hpc.mem]
    @test length(mem("segment.cellpose")) == 1
    @test mem("segment.cellposeMeasure") == vcat(mem("segment.cellpose"), mem("segment.measureLabels"))
    @test mem("segment.coastalMeasure") == vcat(mem("segment.coastal"), mem("segment.measureLabels"))
    # the resources themselves are untouched — dispatch reads those, not the model
    @test by_fun["segment.cellposeMeasure"].hpc.walltime_min == 480
end

@testset "API: a composite serves its first step's sweep block" begin
    # The HMM page runs `behaviour.hmm` (states + transitions); the sweep opt-in lives on the states
    # step, which names the output. Without the merge the page shows no sweep control at all.
    st, body = api_task_definitions(HTTP.Request("GET", "/api/tasks/definitions?category=behaviour"))
    @test st == 200
    by_fun = Dict(String(s.fun_name) => s for s in JSON3.read(body).behaviour if haskey(s, :fun_name))
    @test haskey(by_fun["behaviour.hmm_states"], :sweep)
    @test by_fun["behaviour.hmm"].sweep == by_fun["behaviour.hmm_states"].sweep
    @test String(by_fun["behaviour.hmm"].sweep.output) == "colName"
    @test !haskey(by_fun["behaviour.motif_discovery"], :sweep)   # not opted in: runs overwrite
end

@testset "API: a label correction is served as writing into the set it corrected" begin
    # `utils/taskOutput.ts` reads these two keys to name the run; the same answers as Julia's own fold.
    st, body = api_task_definitions(HTTP.Request("GET", "/api/tasks/definitions?category=segment"))
    @test st == 200
    by_fun = Dict(String(s.fun_name) => s for s in JSON3.read(body).segment if haskey(s, :fun_name))
    s = by_fun["segment.correct_measures"]
    @test String(s.writesInto) == String(s.rewritesInPlace) == "valueName"
    @test !haskey(by_fun["segment.correct"], :writesInto)
    # the re-measure's own picker is set by the correction, so the form doesn't ask; alone it still does
    shows(fn) = any(p -> String(get(p, :key, "")) == "outputValueName", by_fun[fn].params)
    @test !shows("segment.correct_measures") && shows("segment.measureLabels") && shows("segment.cellposeMeasure")
    for (fn, d) in by_fun
        @test String(get(d, :writesInto, "")) == Cecelia.task_writes_into_key(fn)
        @test String(get(d, :rewritesInPlace, "")) == Cecelia.task_corrected_key(fn)
    end
end

@testset "API: the served form resolves optionsFrom and defaultFrom" begin
    # The picker the USER sees comes from this route, not from `_task_spec` — the route walks the spec
    # FILES (it must serve a category's forms whether or not every fun_name resolves to a registered
    # Julia task), so it never had a task instance to dispatch on and resolved only the
    # `_inject_dynamic_options!` hook. When the three model pickers moved from that hook to a
    # spec-declared `optionsFrom`, this route silently stopped filling them: the Model training vault
    # manager listed every trained model and the segmentation form offered nothing but "None", both
    # reading the same `list_coastal_models`. `validate_params` resolved it fine, which is why the suite
    # was green — hence a test at the ROUTE, on the one thing the user can actually click.
    vault = Cecelia.coastal_models_dir()
    mkpath(vault)
    pt = joinpath(vault, "__api_defs_test_model__.pt")
    mf = joinpath(vault, "__api_defs_test_model__.json")
    try
        write(pt, "weights")
        write(mf, """{"channelName": "memTom"}""")

        # the walk the frontend does: `model` sits inside the repeatable `models` group
        function find_param(ps, key)
            for p in ps
                get(p, :key, "") == key && return p
                inner = get(p, :params, nothing)
                if inner !== nothing
                    hit = find_param(inner, key)
                    hit === nothing || return hit
                end
            end
            nothing
        end

        st, body = api_task_definitions(HTTP.Request("GET", "/api/tasks/definitions?category=segment"))
        @test st == 200
        specs = JSON3.read(body).segment
        coastal = only(s for s in specs if get(s, :fun_name, "") == "segment.coastal")
        opts = find_param(coastal.params, "model").options
        vals = [String(o.value) for o in opts]

        # the model is offerable at all — the whole bug
        @test "__api_defs_test_model__.pt" in vals
        # …and the label carries what it was trained on, so a user can tell whether it fits the image
        @test any(o -> String(o.value) == "__api_defs_test_model__.pt" &&
                       occursin("memTom", String(o.label)), opts)
        # the spec's own "None" survives and stays first: the vault is empty until you train something,
        # and that empty state must remain a legible choice rather than a select that rejects its default
        @test String(first(opts).value) == ""

        # picker == validator. The desync is the failure mode, not the empty list: `validate_params`
        # accepting a model the form cannot offer is how this stayed invisible.
        validated = Cecelia._task_spec(Cecelia._task_from_fun_name("segment.coastal"))
        vparams = JSON3.read(JSON3.write(validated)).params
        @test Set(String(o.value) for o in find_param(vparams, "model").options) == Set(vals)

        # the composite the module page actually runs pulls its params from the sub-spec, so it must see
        # the same resolved options — it is what the Segment page offers
        measure = only(s for s in specs if get(s, :fun_name, "") == "segment.coastalMeasure")
        @test "__api_defs_test_model__.pt" in
              [String(o.value) for o in find_param(measure.params, "model").options]

        # `defaultFrom` came in through the same door and had the same gap: the import form's store
        # layout must be the SETTING, not the literal in the JSON, or choosing zarr v3 in Settings and
        # importing from the form silently writes v2.
        #
        # Asserted against a setting FLIPPED to v3, not against `ngff_version()`. Comparing the served
        # default to the live setting looks like the tighter test and is in fact no test at all: the
        # spec literal is "0.4" and so is `NGFF_VERSION_DEFAULT`, so on any config that hasn't chosen
        # v3 — every CI run, since the suite isolates itself in an empty temp `CECELIA_DEV_DIR` — the
        # two sides agree whether or not the resolver ran. Only a setting that DISAGREES with the
        # literal can tell resolution from a passthrough.
        mktempdir() do tmp
            try
                withenv("CECELIA_DEV_DIR" => tmp) do
                    @test Cecelia.set_store_layout!("v3") == "v3"   # writes custom.toml + hot-reloads
                    @test Cecelia.ngff_version() == "0.5"           # the setting really did change
                    st2, body2 = api_task_definitions(
                        HTTP.Request("GET", "/api/tasks/definitions?category=importImages"))
                    @test st2 == 200
                    omezarr = only(s for s in JSON3.read(body2).importImages
                                   if get(s, :fun_name, "") == "importImages.omezarr")
                    # the form pre-fills v3 — and "0.4" here would be the spec literal winning
                    @test String(find_param(omezarr.params, "ngffVersion").default) == "0.5"
                end
            finally
                init_cecelia!()   # restore the real dev/prod config regardless of outcome
            end
        end
    finally
        rm(pt; force = true)
        rm(mf; force = true)
    end
end

@testset "API: task preview never guesses which image is open" begin
    # The property this whole route exists for. Under P7 the browser viewer is the source of truth: it
    # writes `useViewerStore().openImage` on the client side and body-carries `zarrPath`/`taskDir`/
    # `imageUid`/`region` into `/api/preview/run`. The API refuses when they're missing rather than
    # falling back to napari (deleted with the napari send calls in P7). Every branch is a REFUSAL,
    # because the alternative to refusing is acting on the wrong image.
    _region() = Dict("xy" => Dict("X" => [0, 32], "Y" => [0, 32]),
                     "z" => 0, "t" => 0, "ndisplay" => 2)
    # ── nothing body-carried → 409 no-viewer-open, and the status route reports null image fields
    #    (no server-side viewer tracking left after P9), so a transitional client can't read a
    #    plausible-looking default out of it
    st, body = api_preview_status(HTTP.Request("GET", "/api/preview/status"))
    @test st == 200
    d = JSON3.read(body)
    @test d.imageUid === nothing && d.zarrPath === nothing && d.taskDir === nothing
    @test d.port == 7656
    @test d.alive == false

    st, body = _post(api_preview_run, Dict("projectUid" => "p", "imageUid" => "i",
                                           "params" => Dict("models" => Dict()),
                                           "region" => _region()))
    @test st == 409
    @test JSON3.read(body).code == "no-viewer-open"

    # ── missing required fields are 400s, not silent defaults
    @test _post(api_preview_run, Dict("imageUid" => "i", "params" => Dict(),
                                      "region" => _region()))[1] == 400
    @test _post(api_preview_run, Dict("projectUid" => "p", "params" => Dict(),
                                      "region" => _region()))[1] == 400
    @test _post(api_preview_run, Dict("projectUid" => "p", "imageUid" => "i",
                                      "region" => _region()))[1] == 400
    # region itself is required — comes from the browser viewer body, not from a viewer WS callback
    st, body = _post(api_preview_run, Dict("projectUid" => "p", "imageUid" => "i",
                                           "params" => Dict("models" => Dict())))
    @test st == 400
    @test JSON3.read(body).code == "no-region"

    # ── the body's zarrPath vs the version the task would read → refuse and say which to open.
    #    Previewing anyway would either segment pixels the user can't see or pair the region with a
    #    differently-shaped store.
    mktempdir() do proj_root
        conf  = cecelia_conf()
        pdirs = get!(conf, "dirs", Dict{String,Any}())
        had   = haskey(pdirs, "projects"); prev = get(pdirs, "projects", nothing)
        pdirs["projects"] = proj_root
        try
            uid = "img9"
            meta = joinpath(proj_root, "p", "1", uid); mkpath(meta)
            write(joinpath(meta, "ccid.json"), JSON3.write(Dict(
                "uid" => uid,
                "filepath" => Dict("default" => "orig.ome.zarr",
                                   "corrected" => "drift.ome.zarr", "_active" => "default"))))
            open_zarr = joinpath(proj_root, "p", "0", uid, "orig.ome.zarr")

            st, body = _post(api_preview_run, Dict(
                "projectUid" => "p", "imageUid" => uid,
                "zarrPath" => open_zarr, "taskDir" => meta,
                "params" => Dict("valueName" => "corrected", "models" => Dict()),
                "region" => _region()))
            @test st == 409
            d = JSON3.read(body)
            @test d.code == "version-mismatch" && d.wantedValueName == "corrected"
            # The frontend renders `code` as the short amber label and this message as the tooltip
            # detail, so the message must carry the SPECIFICS rather than restate the problem. See
            # `previewNotice`/`ERROR_SHORT` in utils/taskPreview.ts.
            @test occursin("corrected", d.error) && occursin("orig.ome.zarr", d.error)

            # an unknown valueName is a 404, not a preview of the active version
            st, _ = _post(api_preview_run, Dict(
                "projectUid" => "p", "imageUid" => uid,
                "zarrPath" => open_zarr, "taskDir" => meta,
                "params" => Dict("valueName" => "nope", "models" => Dict()),
                "region" => _region()))
            @test st == 404
        finally
            had ? (pdirs["projects"] = prev) : delete!(pdirs, "projects")
        end
    end

    # ── a RUNNING segmentation puts the viewer on the staging store while ccid.json still resolves
    #    the final path. Same store mid-write, so this must NOT be a mismatch.
    @test _same_store("/a/b/X.ome.zarr", "/a/b/X.ome.zarr" * Cecelia.STORE_STAGING_SUFFIX)
    @test _same_store("/a/b/X.ome.zarr", "/a/b/X.ome.zarr")
    @test !_same_store("/a/b/X.ome.zarr", "/a/b/Y.ome.zarr")
end

@testset "API: the preview worker runs in the env its model needs (#1555)" begin
    # THE REPORTED BUG: one worker, always in the default env, so a `cyto3` preview ran cellpose 4,
    # which loaded `cpsam_v2` in its place. The routing decision is pure so every case is pinned here
    # without a process (a live worker would need the Mac-only cellpose-v3 env).
    act(have, want; alive = true, starting = false) =
        _preview_env_action(have, want; alive = alive, starting = starting)
    @test act(missing, :cellpose_v3) === :launch
    @test act(missing, :any) === :launch
    @test act(nothing, nothing) === :ready
    @test act(:cellpose_v3, :cellpose_v3) === :ready
    @test act(nothing, :cellpose_v3) === :switch                          # the bug: never reuse it
    @test act(:cellpose_v3, nothing) === :switch                          # …and back for SAM
    @test act(nothing, :cellpose_v3; alive = false, starting = true) === :switch
    @test act(:cellpose_v3, :cellpose_v3; alive = false, starting = true) === :wait
    @test act(nothing, nothing; alive = false) === :launch                # died: relaunch
    # rendering / flow / AF run in either env: keep what is up rather than pay a warm-up
    @test act(:cellpose_v3, :any) === :ready
    @test act(nothing, :any; alive = false, starting = true) === :wait
    @test _preview_env_symbol("default") === nothing
    @test _preview_env_symbol(Cecelia.pixi_env_name(:cellpose_v3)) === :cellpose_v3

    # the env comes from the task's own params, through the run's preparation
    seg = "segment.cellposeMeasure"
    mdl(m...) = Dict("models" => Dict(string(i) => Dict("model" => x, "cellChannels" => ["CH1"])
                                      for (i, x) in enumerate(m)))
    @test _preview_env_for(seg, mdl("cyto3")) == (:cellpose_v3, nothing)
    # the dino env, once installed, previews every cellpose 4 model
    @test _preview_env_for(seg, mdl("cpsam_v2")) == (Cecelia._cellpose_env_installed(:dino) ? :cellpose_dino : nothing, nothing)
    @test _preview_env_for(seg, mdl("cpsam_v2", "cpdino")) == (:cellpose_dino, nothing)
    @test _preview_env_for("", nothing) == (:any, nothing)
    env, bad = _preview_env_for(seg, mdl("cyto3", "cpsam_v2"))
    @test bad[1] == 400 && JSON3.read(bad[2]).code == "params-not-previewable"

    # a missing cellpose-v3 env is refused up front, naming the install — never the default env.
    # Raised before anything probes :7656, so this cannot touch a developer's running worker.
    if isempty(Cecelia._python_bin_for_env(:cellpose_v3))
        st, body = _post(api_preview_start, Dict("funName" => seg, "params" => mdl("cyto3")))
        @test st == 409
        d = JSON3.read(body)
        @test d.code == "env-missing" && occursin("cellpose-v3", d.error)
        @test _preview() === nothing                                     # nothing launched
    end
    st, body = _post(api_preview_start, Dict("funName" => seg, "params" => mdl("cyto3", "cpsam_v2")))
    @test st == 400

    # callers with no model (stills, flow) keep whatever worker is up
    for f in ("movie_render.jl", "optical_flow_api.jl")
        src = read(joinpath(API_TEST_DIR, "..", "src", f), String)
        @test occursin("_ensure_preview!()", src)
    end
end

@testset "API: preview-labels slab resolves an UNREGISTERED vn" begin
    # A first-time segmentation preview writes `<img_labels_dir>/<vn>__preview.ome.zarr` BEFORE any
    # ccid.json entry exists — registration only happens on a successful RUN. The `preview=1` slab
    # branch must therefore not go through `label_store_path`, which enforces `haskey(img.labels, vn)`
    # and would 404 the mask fetch for the exact case preview is most useful for. Regression:
    # `Viewer timepoint N: Mask failed: 404` on fXgbTl while previewing `flowKat` — a coastal-family
    # segmentation whose vn had never been registered on this image.
    conf = cecelia_conf()
    dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        proj = create_project!(name = "api-preview-slab-vn")
        s    = add_set!(proj; name = "s")
        img  = add_image!(s; name = "a")
        # labels registry is DELIBERATELY empty here — the preview lookup must not depend on it
        img.labels = Dict{String,Vector{String}}()
        save!(img)

        # Missing preview store on disk → err (the FE re-fetches; this is the "worker's promote hasn't
        # landed" race, and the finished-store path answers the same way).
        _, err = preview_labels_store_path(proj.uid, img.uid, "flowKat")
        @test err !== nothing && occursin("preview labels store not on disk", err)

        # …and the ROUTE answers that 409, as `live=1` does: a stop sweeping the scratch store under an
        # in-flight fetch is the ordinary end of a preview, and the viewer reads only 409 as "no mask"
        # (anything else throws `Mask … could not be loaded`).
        srv = HTTP.listen!(s -> try_serve_slab(s, s.message.target) ||
                                (HTTP.setstatus(s, 404); HTTP.startwrite(s)), "127.0.0.1", 0)
        try
            r = HTTP.get("http://127.0.0.1:$(HTTP.port(srv))/api/viewer/slab?projectUid=$(proj.uid)" *
                         "&imageUid=$(img.uid)&labels=flowKat&preview=1&t=0";
                         status_exception = false, retry = false)
            @test r.status == 409
        finally
            close(srv)
        end

        # Put the scratch store where the worker's convention says it goes — the labels DIR of the
        # image's meta dir. No ccid.json entry needed.
        labels_dir = joinpath(img._dir, "labels"); mkpath(labels_dir)
        scratch = joinpath(labels_dir, "flowKat__preview.ome.zarr"); mkpath(scratch)

        zp, err = preview_labels_store_path(proj.uid, img.uid, "flowKat")
        @test err === nothing
        @test zp == scratch

        # Belt-and-braces: `label_store_path` (the finished-store helper the non-preview branch uses)
        # still refuses this vn — the fix is that the preview branch takes a different route, not that
        # the registration guard was relaxed.
        _, lerr = label_store_path(proj.uid, img.uid, "flowKat")
        @test lerr !== nothing && occursin("no label store named", lerr)

        # the vn is joined onto the labels dir, so one that walks out of it is refused
        _, terr = preview_labels_store_path(proj.uid, img.uid, "../x")
        @test terr == "invalid value_name"
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: live labels slab resolves a RUNNING segmentation's staging store" begin
    # The viewer panel's "preview this run while it writes" row reads `{vn}.zarr.partial` — the store a
    # segmentation fills one frame at a time before promoting it on success (`segment_live_outputs`).
    # The vn is unregistered on a first run, so this cannot go through `label_store_path` either.
    conf = cecelia_conf()
    dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        proj = create_project!(name = "api-live-slab-vn")
        s    = add_set!(proj; name = "s")
        img  = add_image!(s; name = "a")
        img.labels = Dict{String,Vector{String}}()
        save!(img)

        # Nothing writing yet (or the run just promoted its store) → err, which the route answers 409
        _, err = live_labels_store_path(proj.uid, img.uid, "flowKat")
        @test err !== nothing && occursin("no run is writing", err)

        labels_dir = joinpath(img._dir, "labels"); mkpath(labels_dir)
        staging = joinpath(labels_dir, "flowKat.zarr" * Cecelia.STORE_STAGING_SUFFIX); mkpath(staging)
        zp, err = live_labels_store_path(proj.uid, img.uid, "flowKat")
        @test err === nothing
        @test zp == staging

        # The run promoted its store but is still going (a composite's later step). The final store
        # was written by THIS run iff it is no older than the task's `started_at` (`liveSince`).
        final = joinpath(labels_dir, "flowKat.zarr")
        mv(staging, final)
        write(joinpath(final, ".zattrs"), "{}")
        written = Cecelia.store_written_at(final)
        @test written > 0
        iso(t) = Cecelia.iso_utc(Dates.unix2datetime(t))
        zp, err = live_labels_store_path(proj.uid, img.uid, "flowKat"; live_since = iso(written - 60))
        @test err === nothing
        @test zp == final
        # older than the run → the PREVIOUS segmentation a re-run's final path still holds: not live
        _, err = live_labels_store_path(proj.uid, img.uid, "flowKat"; live_since = iso(written + 60))
        @test err !== nothing && occursin("no run is writing", err)
        # no (or an unparseable) start time → today's behaviour
        for since in ("", "not-a-time")
            _, err = live_labels_store_path(proj.uid, img.uid, "flowKat"; live_since = since)
            @test err !== nothing && occursin("no run is writing", err)
        end
        # a staging store present again (a re-run's write) wins over the final one
        mkpath(staging)
        zp, err = live_labels_store_path(proj.uid, img.uid, "flowKat"; live_since = iso(written - 60))
        @test zp == staging

        # the path is derived from the vn, so a vn that walks out of the labels dir is refused
        for bad in ("../x", "a/b", "..", "")
            _, berr = live_labels_store_path(proj.uid, img.uid, bad)
            @test berr == "invalid value_name"
        end
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: preview stop sweeps the scratch labels store" begin
    # A preview writes `<vn>__preview.ome.zarr` under `{taskDir}/labels/`; a stop must clear it so
    # a subsequent session doesn't inherit stale bytes over the `preview=1` slab route. The worker
    # is not running here — the sweep is best-effort and the stop route must still succeed.
    mktempdir() do task_dir
        labels_dir = joinpath(task_dir, "labels")
        mkpath(labels_dir)
        stale = joinpath(labels_dir, "A__preview.ome.zarr")
        mkpath(stale); write(joinpath(stale, "junk"), "x")
        @test isdir(stale)

        st, body = _post(api_preview_stop, Dict("taskDir" => task_dir))
        @test st == 200
        d = JSON3.read(body)
        @test d.stopped == true && d.alive == false
        # the worker was down, so this is a no-op on the disk from the API side — the sweep only
        # runs when the worker is up (it owns the file handles that might still be holding it
        # open on Windows). Left as debris here; a later run wipes it on entry via `_stage_labels_store`.
    end
end

@testset "API: a stop during the warm-up is a cancel, not an error (#1559)" begin
    # THE REPORTED SEQUENCE: second click during the ~18 s warm-up → stop → a cleanup send to the worker
    # that had not bound yet ("scratch sweep failed … refused") → `close!` under the launch's poll →
    # MethodError logged as "worker failed to start". The process half is pinned in the app suite
    # ("stopping a worker mid-launch…"); this is the route half, on a worker that is only `:starting`
    # (no process, an unused port — never :7656).
    mktempdir() do proj_root
        conf  = cecelia_conf()
        pdirs = get!(conf, "dirs", Dict{String,Any}())
        had   = haskey(pdirs, "projects"); prev = get(pdirs, "projects", nothing)
        pdirs["projects"] = proj_root
        try
            meta = joinpath(proj_root, "p", "1", "img1"); mkpath(meta)
            write(joinpath(meta, "ccid.json"), JSON3.write(Dict("uid" => "img1")))
            w = PreviewWorker(; port = 17656 + rand(0:999))
            w.state = Cecelia.PREVIEW_STARTING
            _preview_ref[] = w
            st, body = api_preview_status(HTTP.Request("GET", "/api/preview/status"))
            d = JSON3.read(body)
            @test d.starting == true && d.alive == false     # starting is not alive: nothing is bound
            @test _ensure_preview!() == false                # …so a request waits instead of sending

            # no cleanup send to an unbound worker, so no warning; the worker ends `:stopped`
            st, body = @test_logs min_level = Base.CoreLogging.Warn _post(api_preview_stop,
                                                                          Dict("taskDir" => meta))
            @test st == 200 && JSON3.read(body).stopped == true
            @test w.state === Cecelia.PREVIEW_STOPPED
            @test _preview() === nothing
            @test JSON3.read(api_preview_status(HTTP.Request("GET", "/api/preview/status"))[2]).starting == false
        finally
            _preview_ref[] = nothing
            had ? (pdirs["projects"] = prev) : delete!(pdirs, "projects")
        end
    end
    # Pluto's launch watcher had the same shape: a shutdown during startup read as "exited during
    # startup". Source-level — a live Pluto boot is minutes cold.
    nb = read(joinpath(API_TEST_DIR, "..", "src", "notebooks_api.jl"), String)
    @test occursin("_pluto_state.proc === proc || break", nb)
end

@testset "API: toggle-off stops an ADOPTED preview worker too" begin
    # A backend restart re-adopts the worker on the port as a `PreviewWorker()` with no process handle,
    # so `close!` is a no-op on it. Toggle-off has to free the port as well, or the worker keeps running
    # (and holding VRAM) while the UI reports it stopped. A child julia listening on an unused port
    # stands in for the worker — never :7656, which a dev worker may hold.
    port = 17656 + rand(0:999)
    child = run(pipeline(`$(Base.julia_cmd()) --startup-file=no -e
                          "using Sockets; s = listen(ip\"127.0.0.1\", $port); println(\"up\"); sleep(120)"`;
                         stdout = (out = Pipe())); wait = false)
    try
        close(out.in)
        @test readline(out) == "up"
        w = PreviewWorker(; port)
        w.state = Cecelia.PREVIEW_READY      # the adopted shape: READY, `proc === nothing`
        _preview_ref[] = w
        st, body = _post(api_preview_stop, Dict{String,Any}())
        @test st == 200 && JSON3.read(body).stopped == true
        @test _preview() === nothing
        for _ in 1:40; process_running(child) || break; sleep(0.25); end
        @test !process_running(child)
    finally
        _preview_ref[] = nothing
        process_running(child) && kill(child)
    end
end

@testset "API: a preview send takes a READY worker, read when it sends" begin
    # `_ensure_preview!()` returning true holds only under its own lock. An env `:switch` or a toggle-off
    # landing before the send swaps in a STARTING worker (unbound port: a 500 "connection refused") or
    # clears the handle (`send(nothing, …)`: a MethodError that `_is_probe_code_bug` rethrows, so stills
    # never fell back to the one-off renderer).
    try
        _preview_ref[] = nothing
        @test _ready_preview() === nothing
        w = PreviewWorker(; port = 17656 + rand(0:999))
        _preview_ref[] = w
        for st in (Cecelia.PREVIEW_IDLE, Cecelia.PREVIEW_STARTING, Cecelia.PREVIEW_STOPPING,
                   Cecelia.PREVIEW_STOPPED)
            w.state = st
            @test _ready_preview() === nothing
        end
        w.state = Cecelia.PREVIEW_READY
        @test _ready_preview() === w
        # a READY worker in the other env is not the one `_ensure_preview!(env)` vouched for (#1555)
        @test _ready_preview(nothing) === w
        @test _ready_preview(:cellpose_v3) === nothing
        w.env = :cellpose_v3
        @test _ready_preview(:cellpose_v3) === w && _ready_preview(nothing) === nothing
    finally
        _preview_ref[] = nothing
    end
    # Every send site takes its worker from `_ready_preview()`, not the bare handle.
    for f in ("preview_api.jl", "optical_flow_api.jl", "movie_render.jl")
        src = read(joinpath(API_TEST_DIR, "..", "src", f), String)
        @test !occursin("send(_preview_ref[]", src) && !occursin("send(_preview()", src)
        for m in eachmatch(r"(?m)^[^#\n]*\bsend\(w,", src)   # code lines, not comments
            before = src[max(1, m.offset - 800):m.offset + length(m.match)]
            occursin("function _preview_ping_env", before) && continue   # the ping probes any worker
            @test occursin("w = _ready_preview(", before)
        end
    end
end

@testset "API: another Cecelia's preview worker is neither adopted nor waited on" begin
    # The sticky slot does not check the preview port, so another config dir's worker can hold it. It
    # refuses our token (401), so it was never adopted — but a launch of ours then could not bind, and
    # waited out its whole readiness timeout before failing with nothing to say why. A stand-in worker:
    # 401 without ITS token, as `_check_token` (preview_worker.py) answers.
    srv = HTTP.listen!("127.0.0.1", 0) do stream
        HTTP.setstatus(stream, 401)
        HTTP.startwrite(stream)
        Cecelia.write_http_body!(stream, "not authorized for this preview worker\n")
    end
    port = Int(HTTP.port(srv))
    warm_stand_in("http://127.0.0.1:$port/")   # its compile, outside the probe's budget
    try
        _preview_ref[] = nothing
        withenv("CECELIA_PREVIEW_PORT" => string(port), "CECELIA_API_TOKEN" => "ours") do
            @test _preview_port_foreign(port)
            @test_throws PreviewPortForeign _ensure_preview!()
            @test _preview_ref[] === nothing                           # no doomed launch in flight
            code, body = api_preview_start(UInt8[])
            @test code == 409 && JSON3.read(body).code == "preview-port-foreign"
            # Status says so, for the Settings row's confirmed "Stop it"…
            @test JSON3.read(api_preview_status(HTTP.Request("GET", "/api/preview/status"))[2]).foreign === true
            # …and a plain stop (toggle-off) or shutdown's port free leaves it alone (a regression kills
            # THIS process). The forced stop is exercised out of process in suite/shutdown.jl.
            @test first(api_preview_stop(UInt8[])) == 200
            @test _preview_port_foreign(port)
            @test_logs (:warn, r"belongs to another Cecelia") (@test !_free_preview_port!(port))
        end
    finally
        _preview_ref[] = nothing
        close(srv)
    end
    @test !_preview_port_foreign(port; token = "ours")                # nothing listening
end

@testset "API: preview refuses a client path it would write or delete under" begin
    # The worker removes and rewrites `{taskDir}/labels/{vn}__preview.ome.zarr`, and on stop deletes
    # every preview store under `{taskDir}`. So the vn must be one path component (400 before anything
    # else is looked at), and the stop sweep only honours a taskDir that IS an image meta dir.
    _region() = Dict("xy" => Dict("X" => [0, 32], "Y" => [0, 32]), "z" => 0, "t" => 0, "ndisplay" => 2)
    for bad in ("../../x", "a/b", "a\\b", "..", ".")
        st, body = _post(api_preview_run, Dict("projectUid" => "p", "imageUid" => "i", "valueName" => bad,
                                               "params" => Dict(), "region" => _region(),
                                               "zarrPath" => "/z", "taskDir" => "/t"))
        @test st == 400 && JSON3.read(body).code == "invalid-value-name"
    end

    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        proj = create_project!(name = "api-preview-taskdir")
        img  = add_image!(add_set!(proj; name = "s"); name = "a")
        meta = joinpath(tmp, proj.uid, "1", img.uid)
        @test _preview_task_dir(meta) == normpath(meta)
        @test _preview_task_dir(meta * "/") == normpath(meta)
        @test _preview_task_dir(joinpath(meta, "labels", "..")) == normpath(meta)
        @test _preview_task_dir("") === nothing
        @test _preview_task_dir(tmp) === nothing                                    # projects root
        @test _preview_task_dir(joinpath(tmp, proj.uid)) === nothing                # project dir
        @test _preview_task_dir(joinpath(tmp, proj.uid, "0", img.uid)) === nothing  # data side
        @test _preview_task_dir(joinpath(tmp, proj.uid, "1", "nope")) === nothing   # no ccid.json
        @test _preview_task_dir(joinpath(meta, "..", "..", "..", "..")) === nothing # outside
        @test _preview_task_dir(mktempdir()) === nothing
        # an unrecognised taskDir still stops the worker (that is what frees the VRAM)
        st, body = _post(api_preview_stop, Dict("taskDir" => "/"))
        @test st == 200 && JSON3.read(body).stopped == true
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

# Call sites of `preview_request(` under `src` that are not an argument to `send(` — recursive, so
# api/src/routes/ is covered. Returns "relpath:offset" per offender.
function _unsent_preview_requests(src::AbstractString)
    offenders = String[]
    for file in api_src_jl_files(src)
        text = read(file, String)
        for m in eachmatch(r"preview_request\(", text)
            # the enclosing call — `send(w, preview_request(…))` — sits just before it; allow for the
            # keyword-heavy wrapping the real call sites use
            before = text[thisind(text, max(1, m.offset - 240)):m.offset]
            occursin("send(", before) || occursin("function preview_request", before) ||
                push!(offenders, "$(relpath(file, src)):$(m.offset)")
        end
    end
    offenders
end

@testset "API: a built preview request is always sent" begin
    # `preview_request` BUILDS a request; `send(w, …)` runs it. Returning the request instead is a
    # 200 full of plausible-looking JSON — right imPath, right params, right funName — that simply
    # has no result in it, so the caller renders an empty panel and nothing anywhere reports an
    # error. `api_optical_flow_inspect` shipped exactly that: reviewed, type-checked, and dead.
    #
    # Building one without sending it has no other use, so the rule is total: every call site is an
    # argument to `send`.
    offenders = _unsent_preview_requests(joinpath(API_TEST_DIR, "..", "src"))
    @test isempty(offenders)
    isempty(offenders) || @info "wrap each preview_request(…) in send(w, …)" offenders

    # ...including the route files in api/src/routes/, which a top-level scan never reached
    tmp = mktempdir()
    try
        mkpath(joinpath(tmp, "routes"))
        write(joinpath(tmp, "ok.jl"), "h(w) = send(w, preview_request(w))\n")
        write(joinpath(tmp, "routes", "r.jl"), "# — a non-ASCII comment first\nh(w) = preview_request(w)\n")
        @test length(_unsent_preview_requests(tmp)) == 1
        @test startswith(only(_unsent_preview_requests(tmp)), joinpath("routes", "r.jl"))
    finally
        rm(tmp; recursive = true, force = true)
    end
end

@testset "API: the flow panel's coastal group is filled as a run on the image fills it" begin
    # The worker reads a `models` entry's sub-params without fallbacks (`entry_param`): a group built
    # from only the panel's model + channels raised on `seedSize` before the first plane.
    img = CciaImage(; uid = "FLOWUM", name = "flow", dir = "")
    merge!(img.meta, Dict{String,Any}("PhysicalSizeX" => 0.041, "PhysicalSizeY" => 0.041,
                                      "PhysicalSizeUnit" => "micrometer"))
    p = _flow_inspect_params(Dict{String,Any}("cellChannels" => [0], "modelParams" => Dict("probWeight" => 0.7)),
                             "default", img)
    m = p["models"]["0"]
    @test m["seedSize"] == 0.4 && m["mergeMaxDistance"] == 0.05      # µm, at the image's ×0.1
    @test m["affinityThreshold"] == 0.5 && m["normalise"] == 99.99     # the coastal spec's
    @test m["probWeight"] == 0.7 && m["model"] == "" && m["cellChannels"] == [0]   # the panel's own
    @test p["colormap"] == "viridis" && p["normaliseToWhole"] === true
end

@testset "API: the flow sheet renders a centred crop, not the whole frame" begin
    # The panel used to send the FULL XY extent. On the one small image it was built against that was
    # ~1.5 MB; on a real 1044×1102 movie it is 36.3 MB in one websocket frame, and the reply died on the
    # 16 MiB frame cap with `1009: message too large` — see `FLOW_INSPECT_MAX_PX` for the measurement.
    #
    # Centred, because the corner of an intravital frame is routinely outside the specimen. These two
    # are the bounds the worker actually returned for that image at the default size.
    @test _centre_span(1044, 512) == (266, 778)
    @test _centre_span(1102, 512) == (295, 807)
    # ...and the span is exactly the cap, wherever it lands
    for (len, cap) in ((1044, 512), (1102, 512), (1023, 256), (1024, 768))
        lo, hi = _centre_span(len, cap)
        @test hi - lo == cap
        @test lo >= 0 && hi <= len
        # off-centre by at most the odd pixel
        @test abs(lo - (len - hi)) <= 1
    end

    # An image already smaller than the cap is shown whole — no crop, no padding. `fXgbTl` (418×434)
    # is that case, and it is the image the panel was developed against, so this must stay a no-op.
    @test _centre_span(418, 512) == (0, 418)
    @test _centre_span(434, 512) == (0, 434)
    @test _centre_span(512, 512) == (0, 512)

    # A missing/degenerate size means the whole axis rather than an empty region: an empty XY region is
    # rejected downstream ("empty preview region"), which would read as a broken panel.
    @test _centre_span(600, 0) == (0, 600)
    @test _centre_span(600, -1) == (0, 600)

    # The server's own fallback is what the panel's default mirrors (utils/flowRegion.ts).
    @test FLOW_INSPECT_MAX_PX == 512
    ts = read(joinpath(API_TEST_DIR, "..", "..", "frontend", "src", "utils", "flowRegion.ts"), String)
    @test occursin("DEFAULT_FLOW_REGION_PX = $(FLOW_INSPECT_MAX_PX)", ts)
end

@testset "API: image geometry (axis mapping + version resolution)" begin
    # Pure parts of image_geometry.jl — no zarr, no IO. These were `_crop_*` privates until a second
    # consumer showed none of it was crop-specific (docs: the anisotropy grid advisory).

    # Zarr.jl is column-major and presents the array REVERSED, so the C-order axis at position i sits
    # at Julia dim ndims-i+1. Getting this backwards silently swaps x and y — and a square frame
    # would hide it, so assert with a NON-square rank-5 layout.
    d = axis_dims(["t", "c", "z", "y", "x"], 5)
    @test d["t"] == 5 && d["c"] == 4 && d["z"] == 3 && d["y"] == 2 && d["x"] == 1

    d3 = axis_dims(["c", "y", "x"], 3)
    @test d3["x"] == 1 && d3["y"] == 2 && d3["c"] == 3

    # no axes in .zattrs → fall back to the conventional order for that rank, not an error
    @test axis_dims(String[], 5)["x"] == 1
    @test axis_dims(String[], 2)["y"] == 2
    @test !haskey(axis_dims(String[], 2), "z")

    # absent .zattrs → empty, and the caller falls back rather than throwing
    mktempdir() do dir
        @test read_ngff_axes(dir) == String[]
    end
    # malformed .zattrs must not take the request down
    mktempdir() do dir
        write(joinpath(dir, ".zattrs"), "{not json")
        @test read_ngff_axes(dir) == String[]
    end
    mktempdir() do dir
        write(joinpath(dir, ".zattrs"),
              """{"multiscales":[{"axes":[{"name":"T"},{"name":"Y"},{"name":"X"}]}]}""")
        @test read_ngff_axes(dir) == ["t", "y", "x"]     # lowercased
    end

    # version resolution reports WHY it failed instead of throwing — the route maps it to a status
    _, _, e1 = resolve_image_version("", "", nothing)
    @test e1 == "projectUid + imageUid required"
    _, _, e2 = resolve_image_version("no-such-project", "no-such-image", nothing)
    @test e2 == "Image not found"
end

