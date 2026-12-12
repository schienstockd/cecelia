# Movie registry + config + frame range testsets — extracted from api/test/runtests.jl.
#
# Four testsets covering the /api/movies/* configuration surface:
#  - `API: movie registry` (settings/movies.json, big — save/list/delete/rename/dedup/
#    default_movie/…).
#  - `API: movie config banks what the edit page reads` (contract: only what edit reads is
#    what the batch runner sees).
#  - `MovieConfig JSON round-trip preserves the on-disk shape`.
#  - `API: movie frame range` (_t_range parser).
#
# One path expression rewritten to use API_TEST_DIR. Extracted so runtests.jl contains
# only include lines + section-header comments — same shape as app/test/suite/*.jl.

@testset "API: movie registry" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        uid = "TESTMOV"
        mdir = joinpath(tmp, uid, "movies"); mkpath(mdir)
        write(joinpath(mdir, "a.mp4"), "a")
        write(joinpath(mdir, "b.mp4"), "b")

        # ── a project with no registry reads exactly as it did before one existed
        ms = movies_with_meta(uid)
        @test Set(m.name for m in ms) == Set(["a.mp4", "b.mp4"])
        @test all(m -> m.displayName == "" && !m.starred && isempty(m.tags) &&
                       m.producedBy == "" && !m.hasConfig && !m.configStale, ms)

        # ── the user-owned fields patch INDEPENDENTLY: setting tags must not clear a star
        @test _post(api_movies_meta_set, Dict("projectUid"=>uid, "name"=>"a.mp4", "starred"=>true))[1] == 200
        @test _post(api_movies_meta_set,
                    Dict("projectUid"=>uid, "name"=>"a.mp4", "tags"=>["figure 2", "figure 2", " "]))[1] == 200
        a = only(filter(m -> m.name == "a.mp4", movies_with_meta(uid)))
        @test a.starred && a.tags == ["figure 2"]        # deduped, blanks dropped

        # a display name never touches the file
        _post(api_movies_meta_set, Dict("projectUid"=>uid, "name"=>"a.mp4", "displayName"=>"  Day 3  CNO "))
        a = only(filter(m -> m.name == "a.mp4", movies_with_meta(uid)))
        @test a.displayName == "Day 3 CNO"               # trimmed, inner whitespace collapsed
        @test isfile(joinpath(mdir, "a.mp4"))

        # ── guards: traversal and a movie that doesn't exist are both "no such movie", and the
        #    offending names come BACK, so a caller can say which of a selection it could not touch
        st, body = _post(api_movies_meta_set, Dict("projectUid"=>uid, "name"=>"../x.mp4"))
        @test st == 404 && JSON3.read(body).rejected == ["../x.mp4"]
        @test _post(api_movies_meta_set, Dict("projectUid"=>uid, "name"=>"nope.mp4"))[1] == 404
        @test _post(api_movies_delete,   Dict("projectUid"=>uid, "name"=>"../a.mp4"))[1] == 404

        # ── BULK: one call, one read-modify-write. A client looping N requests would rewrite the
        #    registry N times, and two in flight at once lose one side's edit.
        write(joinpath(mdir, "c.mp4"), "c")
        # addTags is a set operation — it must not wipe tags a movie already carries ("figure 2" on a)
        st, body = _post(api_movies_meta_set,
                         Dict("projectUid"=>uid, "names"=>["a.mp4", "c.mp4"], "addTags"=>["cohort 1"]))
        @test st == 200
        byname = Dict(m.name => m for m in movies_with_meta(uid))
        @test byname["a.mp4"].tags == ["figure 2", "cohort 1"]
        @test byname["c.mp4"].tags == ["cohort 1"]
        # …and removeTags takes one back out without touching the others
        _post(api_movies_meta_set, Dict("projectUid"=>uid, "names"=>["a.mp4"], "removeTags"=>["figure 2"]))
        @test only(filter(m -> m.name == "a.mp4", movies_with_meta(uid))).tags == ["cohort 1"]
        # a bulk call carries the valid names through and reports the rest
        st, body = _post(api_movies_meta_set,
                         Dict("projectUid"=>uid, "names"=>["c.mp4", "ghost.mp4"], "starred"=>true))
        @test st == 200
        d = JSON3.read(body)
        @test d.names == ["c.mp4"] && d.rejected == ["ghost.mp4"]
        # a display name identifies ONE movie, so it is not applied across a selection
        _post(api_movies_meta_set, Dict("projectUid"=>uid, "names"=>["a.mp4","c.mp4"], "displayName"=>"X"))
        @test all(m -> m.displayName != "X", movies_with_meta(uid))
        # bulk delete removes every named file in one pass
        st, body = _post(api_movies_delete, Dict("projectUid"=>uid, "names"=>["c.mp4", "ghost.mp4"]))
        @test st == 200 && JSON3.read(body).deleted == ["c.mp4"]
        @test !isfile(joinpath(mdir, "c.mp4"))

        # ── the user's "name" suffix, banked so the next recording can offer it back
        # It is NOT recoverable from the filename: that carries uid and attribute parts too, with
        # nothing marking where the suffix begins, so parsing it back would mean encoding three
        # recorders' naming conventions in a fourth place. Stored instead.
        register_movie!(uid, "a.mp4"; produced_by = "viewer", suffix = "afCorrected")
        @test only(filter(m -> m.name == "a.mp4", movies_with_meta(uid))).suffix == "afCorrected"

        # The RAW suffix, not the `_sanitised` fragment that goes in the filename — offering `_af`
        # back would re-prefix it to `__af` on the next recording.
        @test !startswith(only(filter(m -> m.name == "a.mp4", movies_with_meta(uid))).suffix, "_")

        # A recorder that passes none leaves a banked one standing, like `imageUid`/`channels` — a
        # re-record must not blank what the previous one knew.
        register_movie!(uid, "a.mp4"; produced_by = "viewer")
        @test only(filter(m -> m.name == "a.mp4", movies_with_meta(uid))).suffix == "afCorrected"

        # A movie recorded before the field existed reports "", never `nothing` — the frontend filters
        # blanks out of the suggestion list rather than rendering an empty row.
        @test only(filter(m -> m.name == "b.mp4", movies_with_meta(uid))).suffix == ""

        # ── config banking + the stale rule
        register_movie!(uid, "b.mp4"; produced_by = "batch",
                        config = Dict("fps" => 15), config_kind = "look")
        b = only(filter(m -> m.name == "b.mp4", movies_with_meta(uid)))
        @test b.producedBy == "batch" && b.hasConfig && b.configKind == "look" && !b.configStale
        # Re-recording replaces the bytes under an entry that stays put, and the config then no longer
        # describes the file. Aged by rewinding the ENTRY rather than the file's mtime — setting an
        # mtime portably is not something Julia offers, and the rule is a comparison either way.
        let reg = _read_movies_registry(uid)
            reg["b.mp4"]["recordedAt"] = time() - 3600
            _write_movies_registry!(uid, reg)
        end
        @test only(filter(m -> m.name == "b.mp4", movies_with_meta(uid))).configStale

        # …and a stamp that is not unix seconds (absent, or an ISO string) cannot be vouched for. The
        # units matter: `string(Dates.now())` is naive LOCAL time, which `datetime2unix` would read as
        # UTC and put hours in the FUTURE — on UTC+10 nothing would ever read as stale.
        for bad in (nothing, "2020-01-01T00:00:00")
            let reg = _read_movies_registry(uid)
                bad === nothing ? delete!(reg["b.mp4"], "recordedAt") : (reg["b.mp4"]["recordedAt"] = bad)
                _write_movies_registry!(uid, reg)
            end
            @test only(filter(m -> m.name == "b.mp4", movies_with_meta(uid))).configStale
        end
        register_movie!(uid, "b.mp4"; produced_by = "batch",
                        config = Dict("fps" => 15), config_kind = "look")   # re-stamp → fresh again
        @test !only(filter(m -> m.name == "b.mp4", movies_with_meta(uid))).configStale

        # a re-record MERGES: the user's name/star/tags outlive the new bytes. Asserted as SURVIVAL
        # against whatever they are now — a literal here would just re-encode the edits made above and
        # break every time one of them changes, which is not what this is pinning.
        before = only(filter(m -> m.name == "a.mp4", movies_with_meta(uid)))
        register_movie!(uid, "a.mp4"; produced_by = "viewer",
                        config = Dict("look" => Dict("channels" => Dict("CD3" => "green"))),
                        config_kind = "look")
        a = only(filter(m -> m.name == "a.mp4", movies_with_meta(uid)))
        @test a.displayName == before.displayName && !isempty(a.displayName)
        @test a.starred == before.starred && a.tags == before.tags && !isempty(a.tags)
        @test a.producedBy == "viewer" && a.configKind == "look"

        # ── which image, and what it shows: the two the Movies page joins against the project's images.
        # The BACK-FILL is the point of the fallbacks — neither field existed when the movies already on
        # disk were recorded, and the page still has to answer for them.
        register_movie!(uid, "a.mp4"; produced_by = "viewer", config_kind = "look",
                        config = Dict("imageUid" => "imgA",
                                      "look" => Dict("channels" => Dict("CD3"  => "green",
                                                                        "B220" => "magenta"))))
        a = only(filter(m -> m.name == "a.mp4", movies_with_meta(uid)))
        # the single recorder has banked the uid inside its config since Phase 4, so a viewer movie
        # answers with no migration; the channels come out of the `look` it read off the live view
        @test a.imageUid == "imgA" && a.channels == ["B220", "CD3"]   # sorted — a JSON object has no order
        # a BATCH banks the authored config one level in, under `config`
        register_movie!(uid, "b.mp4"; produced_by = "batch", config_kind = "look",
                        config = Dict("imageUids" => ["img1", "img2"],
                                      "config" => Dict("channels" => Dict("DAPI" => "blue"))))
        bm = only(filter(m -> m.name == "b.mp4", movies_with_meta(uid)))
        @test bm.channels == ["DAPI"]
        # …but its `imageUids` is the whole SELECTION, not this file's image. Reading it would label
        # every movie in the batch with the same wrong one, so it is deliberately not a fallback — the
        # filename is what identifies a batch movie, and that is resolved client-side.
        @test bm.imageUid == ""
        # Banked explicitly, both win — and the channel ORDER survives, which the config fallback cannot
        # give: the recorder lists them in the image's order, a JSON object has none.
        register_movie!(uid, "b.mp4"; produced_by = "batch", image_uid = "img2",
                        channels = ["CD8", "DAPI"], config_kind = "look",
                        config = Dict("config" => Dict("channels" => Dict("DAPI" => "blue"))))
        bm = only(filter(m -> m.name == "b.mp4", movies_with_meta(uid)))
        @test bm.imageUid == "img2" && bm.channels == ["CD8", "DAPI"]
        # A re-record by a producer that cannot say (an animation shows whatever its keyframes do) leaves
        # the banked answer standing rather than blanking it
        register_movie!(uid, "b.mp4"; produced_by = "batch", config_kind = "look",
                        config = Dict("fps" => 15))
        bm = only(filter(m -> m.name == "b.mp4", movies_with_meta(uid)))
        @test bm.imageUid == "img2" && bm.channels == ["CD8", "DAPI"]

        # the full entry (with the config the list omits) comes from the meta GET
        st, body = api_movies_meta_get(HTTP.Request("GET", "/api/movies/meta?projectUid=$uid&name=a.mp4"))
        @test st == 200
        @test haskey(JSON3.read(body).entry, :config)

        # ── the EDIT side (Phase 6): the config comes back VERBATIM, nesting and all.
        # `frontend/src/utils/movieRestore.ts` reads it field by field, so anything this route flattens,
        # renames or drops is a config that reopens wrong rather than one that fails to open.
        register_movie!(uid, "b.mp4"; produced_by = "animation", config_kind = "keyframes",
                        config = Dict("imageUid" => "img1", "fps" => 20,
                                      "keyframes"    => [Dict("viewState" => Dict("camera" => Dict("zoom" => 2)),
                                                              "steps" => 40)],
                                      "keyframeMeta" => [Dict("assetId" => "a1", "duration" => 2)]))
        st, body = api_movies_meta_get(HTTP.Request("GET", "/api/movies/meta?projectUid=$uid&name=b.mp4"))
        cfg = JSON3.read(body).entry.config
        @test st == 200
        @test cfg.imageUid == "img1" && cfg.fps == 20
        @test cfg.keyframes[1].viewState.camera.zoom == 2 && cfg.keyframes[1].steps == 40
        @test cfg.keyframeMeta[1].assetId == "a1" && cfg.keyframeMeta[1].duration == 2

        # ── delete removes the file AND the entry
        @test _post(api_movies_delete, Dict("projectUid"=>uid, "name"=>"a.mp4"))[1] == 200
        @test !isfile(joinpath(mdir, "a.mp4"))
        @test Set(m.name for m in movies_with_meta(uid)) == Set(["b.mp4"])

        # ── an entry whose file vanished outside the app (a manual rm, a moved folder) is PRUNED by
        #    the listing pass, not rendered as a row that plays nothing
        write(joinpath(mdir, "ghost.mp4"), "g")
        register_movie!(uid, "ghost.mp4"; produced_by = "batch")
        @test haskey(_read_movies_registry(uid), "ghost.mp4")
        rm(joinpath(mdir, "ghost.mp4"))
        @test Set(m.name for m in movies_with_meta(uid)) == Set(["b.mp4"])
        @test !haskey(_read_movies_registry(uid), "ghost.mp4")

        # ── a corrupt registry degrades to "no metadata", never to a broken page
        write(joinpath(tmp, uid, "settings", "movies.json"), "{not json")
        @test Set(m.name for m in movies_with_meta(uid)) == Set(["b.mp4"])
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
        rm(tmp; recursive = true, force = true)
    end
end

# ── The banked movie config is a CONTRACT with the edit page ──────────────────
# `movie_config` is assembled in sockets.jl and read, field by field, by
# `frontend/src/utils/movieRestore.ts`. Nothing type-checks across that boundary and nothing fails when
# a key goes missing — the page just quietly restores less and says so in a note nobody wrote. So the
# keys the edit path cannot work without are pinned here, at the one place that names them.
#
# `MovieRecordConfig` / `MovieBatchConfig` (`api/src/movie_config.jl`) are the ONE place the shape is
# named; the socket handlers hand a live napari through the struct as a kwarg bundle. The struct field
# name IS the on-disk JSON key (StructTypes.Struct()), so a rename here surfaces as a broken restore
# on `movieRestore.ts` — this test breaks first. Handler-source is still checked for `_t_range(data)`
# because that lives at the boundary, not on the config.
@testset "API: movie config banks what the edit page reads" begin
    src = read(joinpath(API_TEST_DIR, "..", "src", "sockets.jl"), String)
    single = src[findfirst("function handle_movie_record", src)[1]:end]
    single = single[1:findfirst("\nend", single)[1]]

    # WHICH IMAGE. A movie is named after its image, but nothing can turn that name back into a uid, so
    # without this an edited look has no idea what it was recorded on.
    @test :imageUid  in fieldnames(MovieRecordConfig)
    @test :imageUids in fieldnames(MovieBatchConfig)
    # The editor's half of a keyframe — thumbnail, title, seconds. `keyframes` alone is the RENDER
    # payload, which restores a timeline with no strip and durations rounded to whole frames.
    @test :keyframeMeta in fieldnames(MovieRecordConfig)
    # The look itself, and the kinds it is filed under (MOVIE_MANAGEMENT_PLAN Decision 7).
    @test :look      in fieldnames(MovieRecordConfig)
    @test :keyframes in fieldnames(MovieRecordConfig)
    @test :config    in fieldnames(MovieBatchConfig)
    @test :fileAttrs in fieldnames(MovieBatchConfig)
    # The output half both kinds share — restoring a look at the wrong size or fps is not restoring it.
    for k in (:fps, :sizeX, :sizeY, :suffix)
        @test k in fieldnames(MovieRecordConfig)
        @test k in fieldnames(MovieBatchConfig)
    end
    # The frame range: banked at the top level for a viewer recording, and inside the authored config
    # for a batch (`buildBatchMovieConfig` always emits the pair). A recreate that silently records the
    # whole timelapse is not a recreate.
    @test :tStart in fieldnames(MovieRecordConfig)
    @test :tEnd   in fieldnames(MovieRecordConfig)
    @test occursin("_t_range(data)", single)
end

# ── MovieConfig on-disk shape: JSON round-trip preserves every field ──────────
# `settings/movies.json` is written verbatim from `register_movie!(config = <the struct>)` — the file
# a user has after this PR must be readable by a Cecelia server that predates it (the on-disk shape
# hasn't changed), AND by every future one (the shape is now pinned to the struct fields via
# StructTypes.Struct()). Both directions matter: a silent field rename would be a Phase-6-edit
# regression that only surfaces later when someone opens their old movie in the animation editor.
@testset "MovieConfig JSON round-trip preserves the on-disk shape" begin
    rec = MovieRecordConfig(;
        imageUid = "img-abc",
        keyframeMeta = Dict{String,Any}("dur" => [1, 2, 3]),
        fps = 30, sizeX = 1024, sizeY = 768, suffix = "-a",
        titleCard = Dict{String,Any}("enabled" => true, "title" => "T"),
        valueNames = ["default", "smoothed"],
        labelValueNames = ["Tcell"], branchValueNames = nothing,
        labelContour = 2, show3D = true, zSlice = nothing,
        tStart = 5, tEnd = 20,
        compareLayout = "grid", compareContrast = "shared",
        showTimestamp = false, showScaleBar = true,
        look = Dict{String,Any}("colourBy" => "cluster"),
        keyframes = Any[Dict{String,Any}("t" => 1.0)],
        viewState = Dict{String,Any}("camera" => Dict("zoom" => 4.0)))
    round = JSON3.read(JSON3.write(rec))
    # the snapshot "open at source" restores rides along whole
    @test round[:viewState][:camera][:zoom] == 4.0
    # Every declared field survives a JSON round-trip under the SAME wire name — the frontend restore
    # path reads by these exact keys (movieRestore.ts).
    for f in fieldnames(MovieRecordConfig)
        @test haskey(round, f)
    end
    @test String(get(round, :imageUid, "")) == "img-abc"
    @test Int(get(round, :fps, 0)) == 30
    @test Bool(get(round, :show3D, false)) === true
    @test Bool(get(round, :showTimestamp, true)) === false
    @test collect(String, get(round, :valueNames, String[])) == ["default", "smoothed"]

    # `nothing` fields survive as JSON `null`, not as an absent key — the edit page needs to tell "no
    # value on record" apart from "the writer forgot", which is why `_wstr`/`_wbool` were built.
    rec_min = MovieRecordConfig(imageUid = "img-null")
    round_min = JSON3.read(JSON3.write(rec_min))
    @test haskey(round_min, :zSlice) && get(round_min, :zSlice, "sentinel") === nothing
    @test haskey(round_min, :look)   && get(round_min, :look,   "sentinel") === nothing

    # Batch flavour — every declared field survives round-trip too. `imageUids` is the whole selection
    # (banked on EVERY movie in the batch — see `handle_movie_batch`), NOT `imageUid`; conflating the
    # two is what the enum wall in `_entry_image_uid` (movies_api.jl) exists to close.
    batch = MovieBatchConfig(;
        config = Dict{String,Any}("valueNames" => ["default"], "fps" => 15),
        fileAttrs = ["date"], fps = 15, sizeX = nothing, sizeY = nothing,
        suffix = "", imageUids = ["a", "b", "c"])
    bround = JSON3.read(JSON3.write(batch))
    for f in fieldnames(MovieBatchConfig)
        @test haskey(bround, f)
    end
    @test collect(String, get(bround, :imageUids, String[])) == ["a", "b", "c"]
    @test !haskey(bround, :imageUid)  # batch has NO singular imageUid — flavour is disjoint
end

# Which stretch of the timelapse a movie sweeps. ONE reader for both entry points — the viewer's
# recorder puts the pair on the request, the batch page puts it in its authored config — because they
# mean the same thing and a second parse is where the two would drift.
@testset "API: movie frame range" begin
    # absent = the whole thing, which is what every recording did before the control existed
    @test _t_range(Dict{Symbol,Any}()) == (0, nothing)
    # `nothing` for the end MEANS "the last frame" and must survive as `nothing` — clamping it to a
    # number here would truncate the same config the moment it ran on a longer image, which is exactly
    # what a batch does.
    @test _t_range(Dict(:tStart => 10, :tEnd => nothing)) == (10, nothing)
    @test _t_range(Dict(:tStart => 10, :tEnd => 60)) == (10, 60)
    # a negative start is a bad value, not a request — clamp rather than fail a render
    @test _t_range(Dict(:tStart => -5, :tEnd => 20)) == (0, 20)
    # an inverted range would sweep nothing at all; the end gives way to the start
    @test _t_range(Dict(:tStart => 30, :tEnd => 5)) == (30, 30)
    # the wire carries JSON numbers, which arrive as Float64 for a fractional value
    @test _t_range(Dict(:tStart => 2.0, :tEnd => 7.0)) == (2, 7)
    # and it reads a JSON3 object, not only a Dict — that is what a real request is
    @test _t_range(JSON3.read("""{"tStart":3,"tEnd":9}""")) == (3, 9)
    @test _t_range(JSON3.read("""{"tStart":3,"tEnd":null}""")) == (3, nothing)
end

@testset "API: still figures share the movie registry" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        uid = "TESTFIG"
        mdir = joinpath(tmp, uid, "movies"); mkpath(mdir)
        write(joinpath(mdir, "m.mp4"), "m")
        write(joinpath(mdir, "f.png"), "f")                    # where the first figures build put it…
        mkpath(joinpath(mdir, ".figures", "f", "tiles"))       # …with side files nothing reads
        write(joinpath(mdir, "x.txt"), "x")                    # anything else: never listed
        write(joinpath(mdir, "stray.mp4.png"), "x")            # a figure-named file is adopted, a movie never

        @test _valid_movie_name("f.png") && _valid_movie_name("m.mp4")
        @test !_valid_movie_name("../f.png") && !_valid_movie_name("f.jpg")
        @test _movie_kind("f.png") == "figure" && _movie_kind("m.mp4") == "movie"

        # the stamp: createdBy on the first registration, updatedBy after — what own-only edits read
        me = Dict("profile" => "default", "via" => "claude")
        register_movie!(uid, "f.png"; produced_by = "figure", image_uid = "IMG1",
                        config = FigureConfig(imageUid = "IMG1", spec = Dict("sizePx" => 90)),
                        config_kind = "figure", author = me)
        register_movie!(uid, "f.png"; produced_by = "figure", author = Dict("profile" => "default", "via" => "gui"))
        ms = movies_with_meta(uid)
        @test Set(m.name for m in ms) == Set(["m.mp4", "f.png", "stray.mp4.png"])
        f = only(filter(m -> m.name == "f.png", ms))
        @test f.kind == "figure" && f.producedBy == "figure" && f.configKind == "figure"
        @test f.createdBy["via"] == "claude"
        @test _read_movies_registry(uid)["f.png"]["updatedBy"]["via"] == "gui"

        # listing adopts a figure left in movies/ into figures/ and drops the old side files
        fdir = joinpath(tmp, uid, "figures")
        @test isfile(joinpath(fdir, "f.png")) && !isfile(joinpath(mdir, "f.png")) && !isdir(joinpath(mdir, ".figures"))
        @test isfile(joinpath(mdir, "m.mp4"))                  # movies stay where they are
        @test _media_path(uid, "f.png") == joinpath(fdir, "f.png") && _media_path(uid, "m.mp4") == joinpath(mdir, "m.mp4")
        @test _post(api_movies_delete, Dict("projectUid" => uid, "name" => "f.png"))[1] == 200
        @test !isfile(joinpath(fdir, "f.png"))

        # a deliberate artefact is not overwritten by a second one of the same name
        write(joinpath(mdir, "cell_figure.png"), "1")
        img = CciaImage(; uid = "IMG1", name = "cell", dir = "")
        @test _figure_filename(mdir, img, "", false) == "cell_figure_001.png"
        @test _figure_filename(mdir, img, "", true) == "cell_figure.png"
        @test _valid_movie_name(_figure_filename(mdir, img, "../Fig 4b", false))   # sanitised, no traversal
        # the movies' "number if taken": off overwrites, on takes the first free _NNN
        mp = joinpath(mdir, "cell_x.mp4")
        @test _numbered_if_taken(mp, true) == mp                       # free → as asked
        write(mp, "1")
        @test _numbered_if_taken(mp, false) == mp                      # off → overwrite
        @test _numbered_if_taken(mp, true) == joinpath(mdir, "cell_x_001.mp4")
        write(joinpath(mdir, "cell_x_001.mp4"), "1")
        @test _numbered_if_taken(mp, true) == joinpath(mdir, "cell_x_002.mp4")
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end

@testset "API: Claude deletes and replaces only figures it made" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        uid = "TESTOWN"
        mdir = joinpath(tmp, uid, "figures"); mkpath(mdir)
        for n in ("mine.png", "theirs.png", "touched.png"); write(joinpath(mdir, n), "x"); end
        claude = Dict("profile" => "default", "via" => "claude")
        user   = Dict("profile" => "default", "via" => "app")
        register_movie!(uid, "mine.png";    produced_by = "figure", author = claude)
        register_movie!(uid, "theirs.png";  produced_by = "figure", author = user)
        register_movie!(uid, "touched.png"; produced_by = "figure", author = claude)
        register_movie!(uid, "touched.png"; produced_by = "figure", author = user)   # the user re-made it

        as_claude(f) = Base.ScopedValues.with(f, REQUEST_VIA => "claude")
        del(n; dry = false) = as_claude(() -> _post(api_figures_delete_own,
                                                    Dict("projectUid" => uid, "name" => n, "dryRun" => dry)))
        @test del("theirs.png")[1] == 403 && isfile(joinpath(mdir, "theirs.png"))
        @test del("touched.png")[1] == 403                       # a user edit hands it to the user
        @test del("mine.png"; dry = true)[1] == 200 && isfile(joinpath(mdir, "mine.png"))
        @test del("mine.png")[1] == 200 && !isfile(joinpath(mdir, "mine.png"))
        @test del("nope.png")[1] == 404
        @test del("clip.mp4")[1] == 400                          # a movie is never Claude's to delete

        # the replace guard: Claude is refused on the user's figure, the GUI is not
        @test as_claude(() -> _figure_own_check(uid, "theirs.png"))[1] == 403
        @test _figure_own_check(uid, "theirs.png") === nothing
        @test as_claude(() -> _figure_own_check(uid, "new.png")) === nothing   # nothing there yet
        # the listing says which are Claude's — the one rule, so the MCP client never re-derives it
        @test Dict(m.name => m.claudeMade for m in movies_with_meta(uid)) ==
              Dict("theirs.png" => false, "touched.png" => false)
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end

@testset "API: a figure is flagged when its image changes" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        uid = "TESTSTALE"
        mdir = joinpath(tmp, uid, "figures"); mkpath(mdir)
        write(joinpath(mdir, "f.png"), "x"); write(joinpath(mdir, "old.png"), "x")
        img = CciaImage(uid = "IMGS", name = "s", dir = joinpath(tmp, uid, "1", "IMGS"))
        mkpath(img._dir)
        img.filepath = Dict{String,Any}("denoised" => "d.zarr", "_active" => "denoised")
        mkpath(joinpath(img_zero_dir(img), "d.zarr"))
        save!(img)
        src = figure_source(img, "denoised")
        register_movie!(uid, "f.png"; produced_by = "figure", image_uid = "IMGS", config_kind = "figure",
                        config = FigureConfig(imageUid = "IMGS", spec = Dict(), source = src))
        register_movie!(uid, "old.png"; produced_by = "figure", image_uid = "IMGS", config_kind = "figure",
                        config = FigureConfig(imageUid = "IMGS", spec = Dict()))   # saved before sources
        row(n) = only(filter(m -> m.name == n, movies_with_meta(uid)))
        @test !row("f.png").figureStale && !row("old.png").figureStale
        # the image version is re-processed: the staged write renames a new store into place
        reg = _read_movies_registry(uid)
        reg["f.png"]["config"]["source"]["storeMtime"] = src["storeMtime"] - 100
        _write_movies_registry!(uid, reg)
        @test row("f.png").figureStale && occursin("re-processed", row("f.png").staleReason)
        @test !row("old.png").figureStale                       # nothing recorded = nothing to compare
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end

@testset "API: a first-build figure in movies/ resolves before any listing moves it" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        uid = "TESTLEG"
        mdir = joinpath(tmp, uid, "movies"); mkpath(mdir)
        write(joinpath(mdir, "old.png"), "x")
        @test _media_path(uid, "old.png") == joinpath(mdir, "old.png")           # not moved yet: found there
        @test _media_path(uid, "new.png") == joinpath(tmp, uid, "figures", "new.png")
        movies_with_meta(uid)                                                    # a listing adopts it
        @test _media_path(uid, "old.png") == joinpath(tmp, uid, "figures", "old.png")
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end

# A lens figure (Find similar, docs/todo/LENS_QUERY_PLAN.md): the figure carries its lens, lists with it,
# and deleting it deletes the score column it found on every image — never a column that is not a lens score.
@testset "API: a lens figure lists its lens and takes its scores with it" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had  = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp  = mktempdir(); dirs["projects"] = tmp
    try
        good = Dict("x" => 10.5, "y" => 20, "r" => 30, "t" => -1, "column" => "spatial.lens.lens1",
                    "valueName" => "B", "regionSuffix" => "default", "images" => ["OTHER"])
        l = _clean_lens(good, "SRC")
        @test l["sourceUid"] == "SRC" && l["images"] == ["SRC", "OTHER"] && (l["x"], l["y"], l["r"]) == (10.5, 20.0, 30.0)
        @test _clean_lens(merge(good, Dict("column" => "regions.default")), "SRC") === nothing   # never another column
        @test _clean_lens(merge(good, Dict("column" => "spatial.lens.")), "SRC") === nothing
        @test _clean_lens(merge(good, Dict("r" => 0.5)), "SRC") === nothing
        @test _clean_lens(Dict("x" => 1), "SRC") === nothing && _clean_lens(nothing, "SRC") === nothing
        # the look rides along as an object; anything else, or one past the cap, is dropped
        look = Dict("popVisible" => Dict("flow" => true))
        @test _clean_lens(merge(good, Dict("look" => look)), "SRC")["look"] == look
        @test !haskey(_clean_lens(merge(good, Dict("look" => "x")), "SRC"), "look")
        @test !haskey(_clean_lens(merge(good, Dict("look" => Dict("v" => repeat("a", LENS_LOOK_MAX_BYTES)))), "SRC"), "look")

        h5 = api_fixture("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
        if !api_have_fixture(h5)
            @test_skip "lens figure delete (fixture missing)"
        else
            proj = create_project!(name = "api-lens-fig"); uid = proj.uid
            s = add_set!(proj; name = "s"); img = add_image!(s; name = "a")
            img.label_props = Dict("B" => "B.h5ad", "C" => "C.h5ad"); save!(img)
            props = Cecelia.img_label_props_path(img, "B"); mkpath(dirname(props)); cp(h5, props)
            other = Cecelia.img_label_props_path(img, "C"); cp(h5, other)   # another segmentation, its own lens1
            labs = (label_props(props) |> select_cols(["label"]) |> as_df).label
            for p in (props, other)
                label_props(p) |> add_obs(Cecelia.DataFrames.DataFrame("label" => labs, "spatial.lens.lens1" => zeros(length(labs)),
                                                    "spatial.lens.keep" => ones(length(labs)))) |> save!
            end
            fdir = joinpath(tmp, uid, "figures"); mkpath(fdir)
            write(joinpath(fdir, "lens1.png"), "x"); write(joinpath(fdir, "plain.png"), "x")
            register_movie!(uid, "lens1.png"; produced_by = "figure", image_uid = img.uid,
                            lens = _clean_lens(merge(good, Dict("images" => String[])), img.uid), auto_tags = ["lens"])
            register_movie!(uid, "plain.png"; produced_by = "figure", image_uid = img.uid)
            # a remake (no lens passed) keeps the lens
            register_movie!(uid, "lens1.png"; produced_by = "figure", image_uid = img.uid)
            row(n) = only(filter(m -> m.name == n, movies_with_meta(uid)))
            @test row("lens1.png").lens["column"] == "spatial.lens.lens1" && "lens" in row("lens1.png").tags
            @test row("plain.png").lens === nothing
            # the listing says when the region run the scores read was re-run since (`lens_score_stale`)
            @test row("lens1.png").lens["stale"] == ""                  # no record yet: nothing to compare
            run!(at) = Cecelia._write_clust_features!(props, "default", ["spatial.comp.x.default", "spatial.comp.y.default"],
                                                      [img.uid]; family = "regions", at = at)
            run!("2026-12-01T10:00:00"); Cecelia.write_lens_record!(props, "lens1", "default")
            @test row("lens1.png").lens["stale"] == ""
            run!("2026-12-02T10:00:00")
            @test occursin("re-run Find similar", row("lens1.png").lens["stale"])
            # a lens scored on two images: a re-run on the OTHER image alone makes it stale too
            img2 = add_image!(s; name = "b"); img2.label_props = Dict("B" => "B.h5ad"); save!(img2)
            props2 = Cecelia.img_label_props_path(img2, "B"); mkpath(dirname(props2)); cp(h5, props2)
            feats2 = ["spatial.comp.x.default", "spatial.comp.y.default"]
            for p in (props, props2)
                Cecelia._write_clust_features!(p, "default", feats2, [img.uid, img2.uid]; family = "regions",
                                               at = "2026-12-03T10:00:00")
                Cecelia.write_lens_record!(p, "two", "default")
            end
            write(joinpath(fdir, "two.png"), "x")
            register_movie!(uid, "two.png"; produced_by = "figure", image_uid = img.uid, auto_tags = ["lens"],
                            lens = _clean_lens(merge(good, Dict("column" => "spatial.lens.two", "images" => [img2.uid])), img.uid))
            @test row("two.png").lens["stale"] == ""
            Cecelia._write_clust_features!(props2, "default", feats2, [img2.uid]; family = "regions", at = "2026-12-04T10:00:00")
            @test startswith(row("two.png").lens["stale"], "on another image")

            obs() = col_names(label_props(props); data_type = :obs)
            @test _post(api_movies_delete, Dict("projectUid" => uid, "name" => "plain.png"))[1] == 200
            @test "spatial.lens.lens1" in obs()                         # a plain figure takes nothing
            @test _post(api_movies_delete, Dict("projectUid" => uid, "name" => "lens1.png"))[1] == 200
            @test !isfile(joinpath(fdir, "lens1.png"))
            @test !("spatial.lens.lens1" in obs()) && "spatial.lens.keep" in obs()   # its column only
            @test "spatial.lens.lens1" in col_names(label_props(other); data_type = :obs)   # in its segmentation only
        end
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end
