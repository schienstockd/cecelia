# SHA is also imported in tasks/chain.jl; repeat it here rather than depend on include order or
# on an unrelated file keeping its import.
import SHA
import JSON3

const UID_LENGTH = 6
const UID_CHARS  = collect("abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")

gen_uid(n::Int=UID_LENGTH) = String(rand(UID_CHARS, n))

"""
    valid_uid(uid) -> Bool

A uid that is safe to `joinpath` onto a directory: letters, digits, `_`, `-` only — no separator, no
`..`, not absolute, not empty. Every uid `gen_uid` mints passes. Use it wherever a uid arrives from
outside the process (a bundle manifest, a request) before it becomes a path. Same rule as the API's
`_valid_asset_id`."""
valid_uid(uid::AbstractString) = occursin(r"^[A-Za-z0-9_-]+\z", uid)

# `realpath` of the deepest part of `p` that exists, the rest joined on lexically
function _realpath_existing(p::AbstractString)::String
    p = abspath(p)
    rest = String[]
    while !ispath(p)
        parent = dirname(p)
        parent == p && return joinpath(p, reverse(rest)...)     # nothing exists, not even the root
        push!(rest, basename(p)); p = parent
    end
    isempty(rest) ? realpath(p) : joinpath(realpath(p), reverse(rest)...)
end

"""
    path_inside(root, path; or_root = false, resolve = false) -> Bool

Is `path` (made absolute, `..` resolved) strictly inside directory `root` — or, with `or_root`, `root`
itself? Compares with a trailing separator, so `/x/dist_old/a` is not inside `/x/dist` — the
bare-prefix bug (security audit F14). Lexical: symlinks are not followed, so a path that does not
exist yet can be checked. With `resolve`, each of `root` and `path` is `realpath`ed first (a path that
does not exist yet through its deepest existing folder, so a temp root behind a link, macOS `/var` →
`/private/var`, still contains it),
so a symlink inside `root` pointing out of it is outside: for serving files a third party wrote (the
agent's scratch, `scratch_file`).
"""
function path_inside(root::AbstractString, path::AbstractString; or_root::Bool = false,
                     resolve::Bool = false)::Bool
    if resolve
        root, path = _realpath_existing(root), _realpath_existing(path)
    end
    r = rstrip(abspath(root), ['/', '\\'])
    p = abspath(path)
    (or_root && rstrip(p, ['/', '\\']) == r) || startswith(p, r * Base.Filesystem.path_separator)
end

"""
    bad_uid_in_json(text; keys = ("projectUid",)) -> Union{String,Nothing}

The first value of a `"<key>": "…"` pair anywhere in a JSON text (any depth) that fails `valid_uid`,
or `nothing`. A scan, not a parse, so the server can check every request body and WebSocket message
at the door without parsing a multi-MB body twice. A value with a backslash escape never passes —
no valid uid contains a backslash. Security audit F7: the handlers join these onto `projects_dir()`.

The scan matches a key by its literal text, but a JSON parser decodes an escaped KEY too
(`"\\u0070rojectUid"` reads as `projectUid`) — and a letter can only be escaped as `\\uXXXX`. So a text
containing `\\u` is also parsed and walked (`_bad_uid_in_parsed`); text without one costs no parse.
"""
function bad_uid_in_json(text::AbstractString; keys = ("projectUid",))::Union{String,Nothing}
    isvalid(text) || return nothing          # a binary upload, not JSON — PCRE refuses invalid UTF-8
    if occursin("\\u", text)
        parsed = try JSON3.read(text) catch; nothing end   # unparseable → the handler's parse rejects it
        if parsed !== nothing
            bad = _bad_uid_in_parsed(parsed, Tuple(Symbol.(keys)))
            bad === nothing || return bad
        end
    end
    for k in keys
        occursin(k, text) || continue
        re = Regex("\"" * k * "\"\\s*:\\s*\"((?:[^\"\\\\]|\\\\.)*)\"")
        for m in eachmatch(re, text)
            v = m.captures[1]
            isempty(v) || valid_uid(v) || return String(v)
        end
    end
    nothing
end

# The walk behind `bad_uid_in_json` for text whose keys may be escaped: every string value under one of
# `keys`, at any depth, as the handler will see it after decoding.
function _bad_uid_in_parsed(x, keys::Tuple)::Union{String,Nothing}
    if x isa AbstractDict
        for (k, v) in pairs(x)
            if Symbol(k) in keys && v isa AbstractString
                isempty(v) || valid_uid(v) || return String(v)
            end
            bad = _bad_uid_in_parsed(v, keys)
            bad === nothing || return bad
        end
    elseif x isa AbstractVector
        for v in x
            bad = _bad_uid_in_parsed(v, keys)
            bad === nothing || return bad
        end
    end
    nothing
end

# ── The websocket frame cap on both resident-Python legs — ONE number ─────────
# Every message to/from the napari bridge and the preview worker is ONE JSON frame carrying a whole
# payload: a label block, a set of AF-corrected channels, a contact sheet of PNGs. Both ends cap the
# size of a frame they will accept, and the two caps are independent — which is how they drifted.
#
# The Python side was raised to 64 MiB long ago (`WS_MAX_SIZE`, napari_bridge.py) with a comment saying
# the 1 MiB default "is not a graceful degradation — the server rejects the frame and closes the
# connection, so the preview would fail on big images only". Every word of that is true of the JULIA
# side too, and nobody set it: HTTP.jl's client default is 16 MiB, so the backend was quietly the
# narrow leg. Measured on `zolIMa/VJy1Nx` driftCorrected (1044x1102): a whole-frame flow-metrics sheet
# is 16 colour-mapped PNGs, 36.3 MB of JSON in ONE frame, and the read died with
# `websocket closed with status 1009: message too large`. On the 418x434 image it had been developed
# against the same reply is ~1.5 MB — so it worked on exactly one image, and looked broken everywhere.
#
# So: one constant, both directions, asserted equal to the Python one by the
# "resident python legs agree on their frame cap" testset. This is a TRANSPORT cap, not a budget —
# a producer that can emit tens of MB should still bound what it sends (see
# `FLOW_INSPECT_MAX_PX` in `api/src/optical_flow_api.jl`); the cap is what turns a payload nobody
# bounded into a clean failure instead of a silent one.
const WS_MAX_FRAME_SIZE = 64 * 1024 * 1024

# ── Writing a response body — ONE helper, because an EMPTY one corrupts the connection ──
# THE way to write a fully-materialised HTTP response body (`api/src/server.jl`'s handlers and
# static/asset serving, the task runner's replies). Do NOT hand-roll `write(stream, body)`: the
# "an empty response body is written through write_http_body!" testset fails on a new bare site.
#
# None of those responses sets `Content-Length`, so HTTP.jl frames them CHUNKED — and it frames every
# `write` as its own chunk, length prefix included. A zero-length write therefore emits `0\r\n\r\n`,
# which is the TERMINATING chunk, and `closewrite` then emits a second one. Those 4 extra bytes stay in
# the connection, so the NEXT response on that keep-alive connection is parsed starting at them.
#
# Measured on HTTP.jl 2.4.0 and 2.5.5: two requests on one socket came back as
# `HTTP/1.1 200 OK … 0\r\n\r\n0\r\n\r\nHTTP/1.1 200 OK … 0\r\n\r\n0\r\n\r\n`. HTTP.jl 2.14.1 no
# longer does this, but the guard stays: it costs one branch and holds if an older HTTP.jl resolves
# or the upstream behaviour regresses (the testset watches both).
# What that cost on screen: ONE handler legitimately returned zero bytes — a track-grained gating plot
# of an untracked segmentation has no points — and Vite's proxy then died with
# `HPE_INVALID_CONSTANT … rawPacket <30 0d 0a 0d 0a 30 0d 0a 0d 0a>` on the OTHER, perfectly good
# requests sharing that connection, so every plot on the page failed and the empty one looked innocent.
#
# A skipped write is exactly right, not a workaround: `closewrite` still terminates the body, so an
# empty body stays an empty body — one that is now correctly framed.
write_http_body!(stream, body) = (isempty(body) || write(stream, body); nothing)

# ── Durable state writes — ONE mechanism ──────────────────────────────────────
# `write_atomic` is THE way to write any durable state file — ccid.json, project.json, the
# gating/QC/spatial/board sidecars, chain templates + run.json, custom.toml, the lab log, a Pluto
# notebook. Every content type goes through it (`write_json_atomic` is the same mechanism with the
# JSON serialiser bound, not a second one), so there is nothing per-file-type to look up. Do NOT
# hand-roll `open(path, "w")` for state: the `durable state writes are atomic` testset fails on a
# new bare-open site.
#
# Why it exists: `open(path, "w")` TRUNCATES before the new bytes land. Anything that ends the
# process in that window — the Quit button (`_kill_tree` SIGKILLs), a task cancel, a crash — leaves
# a half-written file. That was unrecoverable for `ccid.json`, and not only for the image concerned:
# `_load_set` has no per-image guard, so ONE truncated image ccid.json made the WHOLE project fail
# to open with an opaque `invalid JSON at byte position N` — every other image intact on disk but
# unreachable, and export is the only backup. ~30 call sites had hand-rolled the truncating form;
# the gating sidecar was the single place that got it right, and this is that pattern promoted to
# the one shared helper.
#
# Deliberate scope: this defends against the PROCESS dying, which is the trigger we actually have.
# It is NOT an fsync — power loss can still lose a rename the OS hasn't flushed. Julia exposes no
# portable fsync and process death is the realistic case, so rename-level is the honest depth here
# rather than a durability claim we can't back.

# ── Staged store writes — the same idea, one directory up ─────────────────────
# A STORE (a label zarr, an image version) has the same failure mode as a state file, only stretched
# over minutes: a writer that opens its final path in write mode destroys the previous store up front
# and then fills it frame by frame, so a cancelled re-run leaves `ccid.json` advertising a store that
# is now partial — and on a single-level store the missing frames read as ZEROS, with no error at all.
#
# The mechanism lives on the Python side, where the writers are: `zarr_utils.staged_store` streams
# into a staging sibling and renames it into place only once the store is complete. Julia needs the
# two suffixes for its own reasons — declaring which store a live preview should watch
# (`segment_live_outputs`) and sweeping debris left by a killed run (`maintenance.jl`) — so they are
# mirrored here. Keep them in step with `STAGING_SUFFIX`/`SUPERSEDED_SUFFIX` in
# python/cecelia/utils/zarr_utils.py; there is no shared constant across the two languages.
const STORE_STAGING_SUFFIX = ".partial"
const STORE_SUPERSEDED_SUFFIX = ".superseded"
const STORE_TMP_SUFFIXES = (STORE_STAGING_SUFFIX, STORE_SUPERSEDED_SUFFIX)
# Folders of an *Update measures* (label_update.jl), being worked on and decided. Not `.partial`: the store
# sweep (store_sweep.py) removes that suffix, and an unfinished swap still needs its folder.
const LABEL_UPDATE_WORK_SUFFIX  = ".label_update_work"
const LABEL_UPDATE_READY_SUFFIX = ".label_update"

"""
    staging_store_path(path) -> String

The staging sibling `zarr_utils.staged_store` writes `path` through while a task is filling it. The
one place Julia spells this out — a live preview has to name the in-progress store *before* the run
starts, so the name has to be derived, not discovered.
"""
staging_store_path(path::AbstractString) = string(path, STORE_STAGING_SUFFIX)

"""
    value_name_problem(v) -> Union{Nothing,String}

Why `v` can't be a value name, or `nothing` if it can. A value name becomes a filename stem, a dict
key or a column suffix, so it must be one non-empty path component: no `/` or `\\`, not `.`/`..`.
Dots inside are fine (`flow.cyto`). Asked by the task-param validator (`valueNameInput`) and by the
viewer slab routes that join a query vn onto a directory. `rename_value_name!` is stricter on purpose
(no leading `.`, no surrounding whitespace) — it names a NEW key, not one that may already exist.
"""
function value_name_problem(v::AbstractString)::Union{Nothing,String}
    isempty(v) && return "cannot be empty"
    (occursin('/', v) || occursin('\\', v)) && return "cannot contain a path separator"
    (v == "." || v == "..") && return "is not a usable name"
    nothing
end

"""
    write_atomic(f, path) -> path

Write `path` by streaming through `f(io)` into a sibling temp file, then atomically renaming it into
place. A reader never observes a partial file, and an interrupted write leaves the **previous**
content intact instead of a truncated one.

The temp file is a sibling (same directory ⇒ same filesystem, so the rename is atomic rather than a
copy) and carries a unique suffix, so two concurrent writers of the same path never clobber each
other's temp. The suffix deliberately does **not** end in `.json`: sidecar discovery in several
places is `readdir` + `endswith(f, ".json")`, so a leftover temp from a killed process must not
register as a population/QC/stats sidecar.

If `f` throws, the temp file is removed and the original `path` is left untouched.

```julia
write_atomic(path) do io          # any content type
    TOML.print(io, cfg)
end
write_json_atomic(path, data)     # the JSON case
```
"""
function write_atomic(f::Function, path::AbstractString; mode::Union{Integer,Nothing} = nothing)
    dir = dirname(path)
    isempty(dir) || isdir(dir) || mkpath(dir)
    # gen_uid (not tempname) so a leftover from a killed process is recognisably ours, and adjacent
    # to the file it was replacing
    tmp = string(path, ".tmp.", gen_uid())
    try
        # `mode` (a secret: 0o600) is set on the empty file BEFORE the content goes in, as
        # `write_secret` (config_dir.jl) does for a plain-text secret — never readable by others.
        mode === nothing || (touch(tmp); chmod(tmp, mode))
        open(tmp, "w") do io
            f(io)
        end
        mv(tmp, path; force = true)
    catch
        rm(tmp; force = true)
        rethrow()
    end
    path
end

"""
    write_json_atomic(path, data) -> path

`write_atomic` with the JSON serialiser bound — the form ~90% of state writes use. Always pretty:
this is state a human reads when something has gone wrong, and one writer means one on-disk format.
(Before this, `save!` wrote pretty while every task-commit site wrote compact JSON to the *same*
ccid.json, so a file's formatting depended on who touched it last.)

Uses our own pretty-printer rather than `JSON3.pretty`, which fails to escape `"` inside dict keys
(it appears to re-parse the compact JSON at the byte level for reformatting, and the reformatting
step strips escapes from keys). That corruption is silent: `_read_bb_meta` and every other
`JSON3.read` caller returns `nothing` on the resulting invalid JSON. Our walker only calls
`JSON3.write` for scalar/key emission — which does escape correctly — and hand-rolls the
indentation.
"""
write_json_atomic(path::AbstractString, data; mode::Union{Integer,Nothing} = nothing) =
    write_atomic(io -> _pretty_json(io, data), path; mode)

"""
    append_jsonl!(path, entries) -> nothing

Append `entries` to an append-only JSON-lines history in ONE write (one compact JSON per line), so a
concurrent reader sees whole lines. The counterpart of `write_json_atomic` for a file that is never
rewritten — tmp-then-rename would copy the whole history per append and buy nothing. Used by the
run-log archive (`runlog.archive.jsonl`) and the gate history (`gating/{vn}.history.jsonl`).
Read back with `read_jsonl`.
"""
function append_jsonl!(path::AbstractString, entries::AbstractVector)
    isempty(entries) && return nothing
    buf = IOBuffer()
    for e in entries
        JSON3.write(buf, e)
        write(buf, '\n')
    end
    mkpath(dirname(path))
    # a torn last line (a kill mid-append) must stay ONE bad line: start ours on a fresh one, or the
    # first entry appended after it would be glued on and unreadable too
    torn = isfile(path) && filesize(path) > 0 &&
           open(io -> (seekend(io); skip(io, -1); read(io, UInt8)), path) != UInt8('\n')
    open(io -> (torn && write(io, '\n'); write(io, take!(buf))), path, "a")
    nothing
end

"""
    read_jsonl(path) -> Vector

The dict entries of a JSON-lines file written by `append_jsonl!`, oldest first; [] when absent. A
line that does not parse (a torn last append) is skipped, not fatal.
"""
function read_jsonl(path::AbstractString)::Vector{Any}
    isfile(path) || return Any[]
    out = Any[]
    for line in eachline(path)
        isempty(strip(line)) && continue
        e = try JSON3.read(line) catch; nothing end
        e isa AbstractDict && push!(out, e)
    end
    out
end

# Pretty-printer that keeps `JSON3.write`'s escaping for keys and scalars. Format target: 4-space
# indent; non-empty containers span multiple lines; empty containers stay on one line (`{}` / `[]`).
# See `write_json_atomic` above for why this exists rather than `JSON3.pretty`. `key_order`, when
# given, is a `by` function every object's keys are sorted with (a fixed, readable order — the RO-Crate
# metadata, ai/ro_crate.jl); without it a dict's own iteration order is kept.
function _pretty_json(io::IO, data; key_order = nothing)
    _pretty_json_walk(io, data, 0, key_order)
    write(io, "\n")
    nothing
end
function _pretty_json_walk(io::IO, x, depth::Int, key_order = nothing)
    if x isa AbstractDict
        if isempty(x)
            write(io, "{}")
        else
            write(io, "{\n")
            pad = repeat("    ", depth + 1)
            n = length(x); i = 0
            ks = key_order === nothing ? collect(keys(x)) : sort!(collect(keys(x)); by = key_order)
            for k in ks
                i += 1
                write(io, pad)
                JSON3.write(io, string(k))
                write(io, ": ")
                _pretty_json_walk(io, x[k], depth + 1, key_order)
                i < n && write(io, ",")
                write(io, "\n")
            end
            write(io, repeat("    ", depth), "}")
        end
    elseif x isa AbstractVector || x isa Tuple
        if isempty(x)
            write(io, "[]")
        else
            write(io, "[\n")
            pad = repeat("    ", depth + 1)
            n = length(x)
            for (i, v) in enumerate(x)
                write(io, pad)
                _pretty_json_walk(io, v, depth + 1, key_order)
                i < n && write(io, ",")
                write(io, "\n")
            end
            write(io, repeat("    ", depth), "]")
        end
    else
        JSON3.write(io, x)
    end
end

function _dir_bytes(path::String)::Int
    if Sys.isunix()
        # `du -sk` (KiB), NOT `-sb`: `-b` is a GNU coreutils extension that BSD/macOS `du` does not
        # have, so on macOS the command failed, the `catch` swallowed it, and this returned **0 for
        # every directory** — storage reclaim silently reported nothing to free. `-k` is in POSIX and
        # works on both. It reports disk BLOCKS rather than apparent size (so slightly larger than
        # `-sb` on Linux), which is the more honest number for "how much space would I get back".
        try; parse(Int, split(readchomp(`du -sk $path`))[1]) * 1024; catch; 0; end
    else
        try
            total = 0
            for (root, _, files) in walkdir(path)
                for f in files
                    try; total += filesize(joinpath(root, f)); catch; end
                end
            end
            total
        catch; 0; end
    end
end

"""
    _path_bytes(path) -> Int

On-disk size of one stored thing, whether it is a directory (walked with `_dir_bytes`) or a plain
file, and 0 when it is neither. Every "how big is this on disk" caller needs exactly this ternary —
an image version is a zarr DIRECTORY while a label set can be a single file — so it lives here once
instead of being re-spelled per call site (storage accounting, version removal, the metadata modal).

Note it is a directory WALK, not a stat: ~10k chunk files for a 4 GB image version. Cheap enough to
answer on demand (~0.05–0.3 s warm, ~2 s cold per store here), too expensive to fold into listing.
"""
_path_bytes(path::AbstractString) =
    isdir(path) ? _dir_bytes(String(path)) : (isfile(path) ? Int(filesize(path)) : 0)

# ── Release-bundle integrity ──────────────────────────────────────────────────────────────────────

"""
    _file_sha256(path) -> String

Lowercase hex SHA-256 of a file, streamed rather than slurped — the release bundle is small today but
this must not depend on that.

Used by `/api/update/apply` to check a downloaded bundle against the `.sha256` published beside it.
HTTPS already covers the transport; this covers a truncated or swapped asset, which transport
security says nothing about.
"""
_file_sha256(path::AbstractString)::String = open(io -> bytes2hex(SHA.sha256(io)), path)

"""
    files_content_hash(named) -> String

Lowercase hex SHA-256 over `(name, path)` pairs, in the order given: each name, NUL, the file's bytes,
NUL. Names a set of code files by content (`hpc_code_hash`: the code dir on a cluster;
`module_code_hash`: a hand-dropped module's run record).
"""
function files_content_hash(named)::String
    ctx = SHA.SHA256_CTX()
    for (name, path) in named
        SHA.update!(ctx, codeunits(string(name, "\0")))
        SHA.update!(ctx, read(path))
        SHA.update!(ctx, codeunits("\0"))
    end
    bytes2hex(SHA.digest!(ctx))
end

# ── Server-lifetime caches ────────────────────────────────────────────────────────────────────────

"""
    BoundedCache(max; max_bytes = typemax(Int), nbytes = _ -> 0)
    cached!(produce, cache, key; stamp = "", flush = false)
    cache_get(cache, key, stamp) ; cache_put!(cache, key, stamp, value)

THE server-lifetime in-memory cache: locked (handlers run on several threads), bounded to `max`
entries — and, for a cache of large values, to `max_bytes` as measured by `nbytes(value)` — with the
oldest-written evicted first. A value bigger than `max_bytes` on its own is returned but not kept.
`key` names the slot; `stamp` is what the value was computed from — a hit needs the same stamp, and a
new stamp REPLACES the slot instead of adding one, so a cache whose input keeps changing (a gate edit)
still holds one entry per slot. A caller with everything in the key passes no stamp. `produce` runs
OUTSIDE the lock: a slow computation on one key does not stall another; two threads missing on one key
both compute and the later write wins. `flush` recomputes regardless — for an in-memory edit nothing
on disk records. Values are shared, never copied: callers read them, never mutate them.

`cached!` is the usual form. `cache_get` / `cache_put!` are its two halves, for a caller whose
computation has several exits that each produce the value (`pop_df`).

Why it exists at all: `init_object` builds a fresh `CciaImage` per request, so a cache held on the
image object never survives one. The one exception is the standalone renderer
(`api/src/image_render.jl`, `cached_render!`): it loads without `Cecelia`, so it keeps its own copy.
"""
struct BoundedCache
    data::Dict{String,Tuple{String,Any,Int}}   # key => (stamp, value, bytes)
    order::Vector{String}
    max::Int
    max_bytes::Int
    nbytes::Function
    total::Base.RefValue{Int}
    lock::ReentrantLock
end
BoundedCache(max::Int; max_bytes::Int = typemax(Int), nbytes::Function = _ -> 0) =
    BoundedCache(Dict{String,Tuple{String,Any,Int}}(), String[], max, max_bytes, nbytes, Ref(0),
                 ReentrantLock())
Base.length(c::BoundedCache) = lock(() -> length(c.data), c.lock)
Base.haskey(c::BoundedCache, key::AbstractString) = lock(() -> haskey(c.data, key), c.lock)
cache_bytes(c::BoundedCache) = lock(() -> c.total[], c.lock)

function cache_get(c::BoundedCache, key::String, stamp::String)
    hit = lock(() -> get(c.data, key, nothing), c.lock)
    (hit !== nothing && hit[1] == stamp) ? Some(hit[2]) : nothing
end

function _cache_drop!(c::BoundedCache, key::String)
    old = pop!(c.data, key, nothing)
    old === nothing && return
    c.total[] -= old[3]
    filter!(!=(key), c.order)
end

function cache_put!(c::BoundedCache, key::String, stamp::String, v)
    n = c.nbytes(v)::Int        # measured outside the lock
    lock(c.lock) do
        _cache_drop!(c, key)    # a stale slot goes even when the new value is too big to keep
        n > c.max_bytes && return
        push!(c.order, key)
        c.data[key] = (stamp, v, n)
        c.total[] += n
        while length(c.order) > c.max || c.total[] > c.max_bytes
            _cache_drop!(c, first(c.order))
        end
    end
    v
end

"""A file's identity for a `BoundedCache` stamp: mtime + size, `"∅"` when absent."""
file_stamp(p::AbstractString)::String = isfile(p) ? string(mtime(p), ":", filesize(p)) : "∅"

function cached!(produce, c::BoundedCache, key::String; stamp::String = "", flush::Bool = false)
    if !flush
        hit = cache_get(c, key, stamp)
        hit === nothing || return something(hit)
    end
    cache_put!(c, key, stamp, produce())
end

const SOURCE_FINGERPRINT_SAMPLE = 1 << 20   # bytes hashed from each end of the file

"""
    source_fingerprint(path; sample_bytes = SOURCE_FINGERPRINT_SAMPLE) -> Dict{String,Any}

A cheap identity for a raw source file — a FINGERPRINT, not a checksum: `size`, `mtime` (UTC ISO) and
`sample` = SHA-256 of the first and last `sample_bytes` (the whole file when it is smaller than both),
plus `path`, `method` and `sampleBytes` so a later comparison knows what was hashed. At most
2 × `sample_bytes` are read whatever the file's size, because raw files run to many GB on slow shares.

What it can tell: a different file at the same path (size or sample differ). What it cannot: an edit
confined to the unsampled middle with the size unchanged. `mtime` moves on a plain copy, so it says
"touched", not "changed". Empty Dict when `path` is not a file.
"""
function source_fingerprint(path::AbstractString; sample_bytes::Integer = SOURCE_FINGERPRINT_SAMPLE)::Dict{String,Any}
    st = stat(path)
    isfile(st) || return Dict{String,Any}()
    n = Int(st.size)
    ctx = SHA.SHA2_256_CTX()
    open(path) do io
        SHA.update!(ctx, read(io, min(n, sample_bytes)))
        if n > sample_bytes
            tail = max(sample_bytes, n - sample_bytes)   # never re-hash bytes the head already covered
            seek(io, tail)
            SHA.update!(ctx, read(io, n - tail))
        end
    end
    Dict{String,Any}("path" => String(path), "method" => "sha256-head-tail", "sampleBytes" => Int(sample_bytes),
                     "size" => n, "mtime" => Dates.format(Dates.unix2datetime(st.mtime), "yyyy-mm-ddTHH:MM:SS") * "Z",
                     "sample" => bytes2hex(SHA.digest!(ctx)))
end

# An Olympus OIR's companion files: `main` plus every `<main-stem>_<digits>[.ext]` in `names`. Read here
# for `import_source_fingerprint`; the import's staging step (`_stage_source!`) copies the same set.
function _companion_files(names::AbstractVector{<:AbstractString}, main::AbstractString)
    stem   = first(splitext(main))       # main name WITHOUT extension, e.g. "…-res_0001"
    prefix = stem * "_"
    filter(names) do n
        n == main && return true
        # Olympus OIR companions are `<main-stem>_<digits>` and are typically EXTENSIONLESS, e.g.
        # `…-res_0001.oir` (main) + `…-res_0001_00001`, `…-res_0001_00002`, … . So match a numeric
        # run after `<stem>_` (with an optional extension), not a fixed 5-digit + same-extension shape
        # — the earlier rule matched none of these, so only the main file staged and bioformats saw a
        # fraction of the timepoints. Literal stem prefix still avoids grabbing a sibling `…-res_0002`.
        startswith(n, prefix) || return false
        occursin(r"^[0-9]+(\.[^.]+)?$", chop(n; head = length(prefix), tail = 0))
    end
end

"""
    import_source_fingerprint(src_path; sample_bytes) -> Dict{String,Any}

`source_fingerprint` of the file the import read, plus — for a multi-file format (Olympus OIR) — the
companions' `count` and total `bytes` from `stat` alone (no reads), since the bulk of the pixels live
in them and the main file's sample would not see them change. Banked as `meta.oriFingerprint`.
Empty (and a `@warn`) when it can't be taken — a record, so it never fails the import.
"""
function import_source_fingerprint(src_path::AbstractString;
                                   sample_bytes::Integer = SOURCE_FINGERPRINT_SAMPLE)::Dict{String,Any}
    try
        fp = source_fingerprint(src_path; sample_bytes = sample_bytes)
        isempty(fp) && return fp
        dir, main = dirname(abspath(src_path)), basename(src_path)
        comps = filter(!=(main), _companion_files(readdir(dir), main))
        isempty(comps) || (fp["companions"] = Dict{String,Any}("count" => length(comps),
            "bytes" => sum(f -> filesize(joinpath(dir, f)), comps; init = 0)))
        fp
    catch e
        @warn "Could not fingerprint the import source" src_path exception = e
        Dict{String,Any}()
    end
end

"""
    _sha256_matches(path, digest_file_contents) -> Bool

Whether `path` hashes to the digest recorded in a `sha256sum`-style line:

    2f0a…9c  cecelia.tar.gz

Only the first whitespace-delimited token is read, so both the GNU (`hash  name`) and bare-hash forms
work. Comparison is case-insensitive and whitespace-tolerant; a malformed or empty digest file is
`false` rather than an error, so the CALLER decides whether a missing/broken digest is fatal.
"""
function _sha256_matches(path::AbstractString, digest_contents::AbstractString)::Bool
    tok = first(split(strip(digest_contents)), 1)
    isempty(tok) && return false
    expected = lowercase(strip(first(tok)))
    occursin(r"^[0-9a-f]{64}$", expected) || return false
    _file_sha256(path) == expected
end

"""
    safe_name_part(raw) -> String

One filename-safe fragment: keep `[A-Za-z0-9._-]`, collapse every run of anything else to `_`, and
drop the separators the collapse leaves at the EDGES.

The edge strip is the whole point. An image called `"… -res (cropped)"` ends in `)`, so sanitising
alone gives `"…-res_cropped_"` — a name ending in a separator — and a suffixed variant compounds it
to `"…-res_cropped__animation"`. Two call sites once had the strip and the sanitise split between
them while claiming to share "the same character rule"; they are one function so a name cannot be
sanitised two ways.

Lives in the package (not the API layer) because tasks name their own output files — the OME-TIFF
export and the napari movie recorders must agree on what a safe name is.
"""
function safe_name_part(raw)::String
    s = replace(strip(String(raw === nothing ? "" : raw)), r"[^A-Za-z0-9._-]+" => "_")
    String(strip(s, ['_', '.']))
end

const NAME_SUFFIX_MAX = 40

"""
    name_suffix(raw) -> String

A user's name addition as a `_suffix` fragment (`safe_name_part`, capped at `NAME_SUFFIX_MAX`), or `""`
for none. ONE rule for every output that is named "<image name>_<suffix>": a recorded movie
(`_movie_suffix`) and every new image a task derives (`derived_image_name`) — so two outputs of one image are told apart
the same way everywhere.
"""
function name_suffix(raw)::String
    safe = safe_name_part(raw)
    isempty(safe) && return ""
    "_" * first(safe, NAME_SUFFIX_MAX)
end

"""
    numbered_name(stem, taken; ext = "") -> String

`stem * ext`, or — when `taken` says it is in use — the first free `<stem>_001<ext>`, `_002`, …. The ONE
collision rule for named outputs: movies and figures (`_numbered_if_taken`, `taken = isfile`) and
derived images (`derived_image_name`, `taken` = the project's image names).
"""
function numbered_name(stem::AbstractString, taken::Function; ext::AbstractString = "")::String
    name = string(stem, ext)
    taken(name) || return name
    k = 1
    while taken("$(stem)_$(lpad(k, 3, '0'))$ext")
        k += 1
    end
    "$(stem)_$(lpad(k, 3, '0'))$ext"
end

"""
    derived_image_name(src_name, suffix, taken) -> String

The name of a NEW image a task makes from `src_name` (crop, bin, projections, resample, copy,
register): `<src_name>_<suffix>` (`name_suffix`) numbered by `numbered_name` when `taken` — the movie
rule, so a second output of one image never reads the same as the first. The `CciaProject` method
checks against every image name in the project.
"""
derived_image_name(src_name::AbstractString, suffix, taken::Function)::String =
    numbered_name(string(src_name, name_suffix(suffix)), taken)

"""
    git_probe(args...; dir = pwd()) -> String

Best-effort `git`: stdout stripped, `""` on any failure, and **stderr discarded**.

For dev *diagnostics* only — the REPL panel's commit line and the worktree switcher. Every caller
treats "" as "not a git checkout" and carries on, which is the normal case for an installed app:
there is no `.git` under `~/.local/share/cecelia`, so each probe made git print
`fatal: not a git repository (or any of the parent directories): .git` into the user's launch
output. The failures were already caught and harmless; only the leaked text reached the console,
where it reads like a broken install (reported in #540).

**Guarded by `_dir_has_git_marker` — never spawn `git` unless there is a `.git` at or above `dir`.**
On macOS `/usr/bin/git` is the Xcode Command Line Tools *shim*: invoking it when the CLT are not
installed pops the "Install the command line developer tools" OS dialog *before* git runs, so
`try/catch` and `stderr = devnull` are powerless to suppress it. An installed Cecelia.app has no
`.git`, so every startup fired `const _GIT_COMMIT = _git_short(_REPO_ROOT)` (repl_api.jl) and
pestered the user for CLT. The cheap upward `.git` check kills the spawn on installed builds and
costs one `isdir`/`isfile` per level on dev checkouts. Linux/Windows are unaffected (either git is
present and returns normally, or it is absent and Julia throws — no OS-level UI in either case).

Same reason `_kill_tree`/`_dir_bytes` live here rather than inline: a shell-out gets one spelling.
Not for anything whose *result* matters — a caller that needs to know WHY git failed should run it
itself and read stderr.
"""
function git_probe(args::AbstractString...; dir::AbstractString = pwd())::String
    _dir_has_git_marker(dir) || return ""
    try
        cmd = Cmd(String["git", "-C", String(dir), String.(args)...])
        String(strip(read(pipeline(cmd; stderr = devnull), String)))
    catch
        ""      # git absent, not a repo, or a non-zero exit — all "no answer"
    end
end

# Walk upward from `dir` looking for a `.git` entry (a directory in a normal checkout, a file in a
# linked worktree). Purely local — no subprocess, no git call — so it is safe to run on macOS
# without triggering the Xcode CLT installer dialog. See `git_probe` for why that matters.
function _dir_has_git_marker(dir::AbstractString)::Bool
    cur = try; abspath(String(dir)); catch; ""; end
    isempty(cur) && return false
    prev = ""
    while cur != prev
        gp = joinpath(cur, ".git")
        (isdir(gp) || isfile(gp)) && return true
        prev = cur
        cur = dirname(cur)
    end
    return false
end

# The text of a state file another task or process may be replacing (`write_atomic`) right now. Windows
# refuses to open a file while it is being replaced ("Permission denied"), so there a refused open is
# tried again for up to about 0.6 s. Any other error, and a refusal elsewhere, is thrown at once.
# `read_file`, `windows` and `wait` are for tests.
function _read_state_text(path::AbstractString; read_file = p -> read(p, String),
                          windows::Bool = Sys.iswindows(), wait = sleep)::String
    for delay in (0.01, 0.02, 0.04, 0.08, 0.16, 0.32)
        try
            return read_file(path)
        catch e
            (windows && e isa SystemError && e.errnum == Libc.EACCES) || rethrow()
        end
        wait(delay)
    end
    read_file(path)
end

"""
    read_state_json(path; as = nothing) -> parsed

Read + parse a state file, **naming the file** if it doesn't parse. JSON3's own message is just
`invalid JSON at byte position 156` — no path, raised from deep inside a project load, so it tells a
user nothing they can act on. `_load_set` has no per-image guard, so one unreadable image ccid.json
fails the whole project load; when that happens the message has to say which file and what to do.

Waits out a replacement in progress on Windows (`_read_state_text`), so read a file that a running
task rewrites (`run.json`) with this, not `JSON3.read(read(path, String))`.

Pass `as` for a typed parse (`JSON3.read(s, T)`); the default is JSON3's untyped read.
"""
function read_state_json(path::AbstractString; as = nothing)
    contents = _read_state_text(path)
    try
        isnothing(as) ? JSON3.read(contents) : JSON3.read(contents, as)
    catch e
        e isa ArgumentError || rethrow()
        # A truncated file is the signature of a write interrupted by a kill/crash. State writes go
        # through `write_atomic` now, so this should only be reachable for a file written by an
        # older build, a hand edit, or genuine disk corruption.
        error("Unreadable state file: $path\n" *
              "  It is not valid JSON ($(sprint(showerror, e))).\n" *
              "  Most likely a write was interrupted by an older version, or the file was edited " *
              "by hand. Restore this one file from a .ccbundle export or a backup — the rest of " *
              "the project is intact.")
    end
end

"""
    json_native(x)

Recursively convert JSON3 values into native String-keyed `Dict`s / `Vector`s.

THE one converter — parsed JSON reaches us in two shapes that both bite: `JSON3.Object` keys are
**Symbols** (so `get(o, "key", nothing)` silently misses), and `JSON3.Object isa Dict` is **false**
while `isa AbstractDict` is true (so a `isa Dict` guard silently skips it). Anything that reads a
request body or a re-read sidecar and then indexes it by string should pass it through here first,
rather than growing another private `_native`. Non-JSON3 values pass through untouched, so it is safe
to call on already-native input.
"""
json_native(x) = x
json_native(x::JSON3.Object) = Dict{String,Any}(String(k) => json_native(v) for (k, v) in x)
json_native(x::JSON3.Array)  = Any[json_native(v) for v in x]

# ── Typed whole columns — the function barrier for per-cell loops ──────────────────────────────
# A cell-table loop reads typed vectors made ONCE per column, never `df[i, name]` per cell (a by-name
# lookup returning an untyped value on every call — over a whole cell table it dominates the loop).
# Shared by the API's overlay/mask authors (`api/src/overlay_author.jl`) and the pop resolvers here.
# Whole column, a non-number (missing/nothing/string) replaced by `d` — NaN where the caller then
# tests `isfinite`, 0.0 where a missing value has a meaning (a missing z draws on the flat plane).
_col_or(v::AbstractVector, d::Float64) = Float64[x isa Real ? Float64(x) : d for x in v]
# Whole column as text, a non-string (missing/nothing) as "".
_col_str(v::AbstractVector) = String[x isa AbstractString ? String(x) : "" for x in v]

# compress sorted unique ints into a compact range string: [0,1,2,3] → "0-3", [0,2,3] → "0, 2-3".
function _int_ranges(xs::Vector{Int})::String
    isempty(xs) && return ""
    parts = String[]; s = xs[1]; p = xs[1]
    for x in xs[2:end]
        x == p + 1 ? (p = x) : (push!(parts, s == p ? "$s" : "$s-$p"); s = x; p = x)
    end
    push!(parts, s == p ? "$s" : "$s-$p")
    join(parts, ", ")
end
