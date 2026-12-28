using Cecelia
using Test
using JSON3
using Dates
import DataFrames: DataFrame, nrow, select   # only the symbols the tests construct/measure with

# ── Smoke tests — no API, no WebSocket, no Vue ────────────────────────────────
# Run from the app/ directory:  julia -O0 --project test/runtests.jl   (or `pixi run test-pkg`)
#
# THIS FILE IS THE PREAMBLE ONLY — the suite body lives in `suite.jl`, which the single aggregating
# @testset at the bottom includes. Add testsets THERE, not here. (The split is a compile-time fix,
# not organisation; `suite.jl`'s header explains why, and why it must not be re-wrapped.)

# HERMETIC BY DEFAULT: unless `CECELIA_DEV_DIR` is already set, point config at a throwaway dir with a
# throwaway projects dir. The suite CREATES projects, and with no `custom.toml` anywhere `projects_dir()`
# is the shipped placeholder `/path/to/projects` — so `create_project!` did `mkdir("/path")` and ~30
# testsets errored with EACCES/EROFS. That is invisible on a dev machine (a real `.env` → `custom.toml`
# makes it pass) and is why the suite could not run in CI at all.
#
# Set `CECELIA_DEV_DIR` yourself to run against a specific config instead. Julia deletes both temp dirs
# at exit. Paths go in TOML *literal* strings (single quotes) so Windows backslashes are not escapes.
# Never reach the developer's real Claude config. Every `claude` the code spawns for the default
# profile (`mcp add-json`, `auth status`/`logout`, …) inherits this process's env, and with no
# CLAUDE_CONFIG_DIR it writes `~/.claude.json` (e.g. the MCP registration). Unconditional: a
# CLAUDE_CONFIG_DIR already in the shell is just as real.
ENV["CLAUDE_CONFIG_DIR"] = mktempdir()

if !haskey(ENV, "CECELIA_DEV_DIR")
    let cfg = mktempdir(), proj = mktempdir()
        write(joinpath(cfg, "custom.toml"), "[dirs]\nprojects = '" * proj * "'\n")
        ENV["CECELIA_DEV_DIR"] = cfg
        @info "Tests: hermetic config" config_dir=cfg projects_dir=proj
    end
end

init_cecelia!()

# ── Test data fixtures ────────────────────────────────────────────────────────
# Version-controlled fixtures live at <workspace-root>/test-data/projects, independent
# of the deletable dev projects dir (`projects_dir()`). Override with CECELIA_TEST_DATA.
# (@__DIR__ = app/test → ../../.. = workspace root.)  See test-data/README.md.
test_projects_dir() = get(ENV, "CECELIA_TEST_DATA",
    normpath(joinpath(@__DIR__, "..", "..", "test-data", "projects")))   # <repo>/test-data, IN git

"""Absolute path to a fixture under test-data/projects (no existence check)."""
fixture_path(relparts...) = joinpath(test_projects_dir(), relparts...)

const _WARNED_FIXTURES = Set{String}()

"""
    have_fixture(path) -> Bool

True if the fixture exists. If not, emit a single strong warning (once per path) and
return false so the caller can `@test_skip`. Generic — works for any fixture file.
"""
function have_fixture(path::AbstractString)::Bool
    # `isdir` too: an OME-ZARR fixture is a STORE, i.e. a directory, not a single file.
    (isfile(path) || isdir(path)) && return true
    if !(path in _WARNED_FIXTURES)
        push!(_WARNED_FIXTURES, path)
        @warn """
        ╔══════════════════════════════════════════════════════════════════════════╗
        ║  TEST FIXTURE MISSING — dependent tests will be SKIPPED.                   ║
        ╚══════════════════════════════════════════════════════════════════════════╝
        Expected: $path
        Tests that assert against real data are skipped without it, leaving that path
        unverified. Fixtures are committed under <repo>/test-data/, so this normally means a
        partial checkout — restore it with `git checkout -- test-data` or set CECELIA_TEST_DATA
        to a projects dir containing the file above."""
    end
    false
end

# Fixtures by property: fixture_for(:cells, :calibrated; need = …) (shared with api/test/runtests.jl).
include(joinpath(@__DIR__, "fixture_registry.jl"))

# A second segmentation that DIFFERS from the first (shared with api/test/runtests.jl).
include(joinpath(@__DIR__, "distinct_segmentations.jl"))
include(joinpath(@__DIR__, "tiny_cell_table.jl"))
include(joinpath(@__DIR__, "tiny_touch.jl"))

# Warm an in-process stand-in server before a timed probe (shared with api/test/runtests.jl).
include(joinpath(@__DIR__, "stand_in_server.jl"))

# Custom drop-in task fixture — structs must live at module top level, not inside a @testset block.
struct _TestCustomTask <: CciaTask end
# A SECOND distinct type, so a fun_name precedence test can tell which registration actually won
# (`_CUSTOM_SPEC_PATHS` is keyed by concrete type, so two types is also the realistic case).
struct _TestCustomTask2 <: CciaTask end
# A task whose spec declares an `absentDefault` (suite/claim_checks.jl): the readers of a run record
# must fill it, and no segment/cleanup spec declares a top-level one yet.
struct _AbsentProbeTask <: CciaTask end

# Composite intermediate-cleanup test (suite/task_machinery.jl): step 1 writes a store under the image's
# `0/` dir that an in-place rm cannot remove (a read-only subdir) but a rename can, step 2 just finishes.
struct _CompIntermediateStep <: CciaTask end
struct _CompFinalStep <: CciaTask end
function Cecelia._run_task(::_CompIntermediateStep, img::CciaImage, params::Dict{String,Any}; kw...)
    ro = joinpath(Cecelia.img_zero_dir(img), "inter.zarr", "ro")
    mkpath(ro); write(joinpath(ro, "0.0"), "x"); chmod(ro, 0o555)
    Dict{String,Any}("valueName" => "inter", "filename" => "inter.zarr")
end
Cecelia._run_task(::_CompFinalStep, img::CciaImage, params::Dict{String,Any}; kw...) =
    Dict{String,Any}("valueName" => string(get(params, "valueName", "")))

# "Reuse unchanged steps" test tasks (suite/chain_reuse.jl): each run is counted and registers its output
# label set. Defined here, not in the suite file: a pool worker started by an earlier testset runs in an
# older world and would not see a `_run_task` method defined later.
struct _ReuseRelabel <: CciaTask end
struct _ReuseSummarise <: CciaTask end
const _REUSE_RUNS = Dict{String,Int}()
function _reuse_count!(fn, img, params)
    _REUSE_RUNS[fn] = get(_REUSE_RUNS, fn, 0) + 1
    out = string(params["output"])
    Cecelia.register_label_files!(img, out, ["$out.zarr"])
    Dict{String,Any}("output" => out)
end
Cecelia._run_task(::_ReuseRelabel, img::CciaImage, params::Dict{String,Any}; kw...) =
    _reuse_count!("relabel", img, params)
Cecelia._run_task(::_ReuseSummarise, img::CciaImage, params::Dict{String,Any}; kw...) =
    _reuse_count!("summarise", img, params)
struct _ReuseModelled <: CciaTask end
Cecelia._run_task(::_ReuseModelled, img::CciaImage, params::Dict{String,Any}; kw...) =
    _reuse_count!("modelled", img, params)

# A set-scope task that declares `requires.scale` but no `requires.axes` — the shape the chain's
# set-scope gating must not skip over (registered with its spec inside the chain testset).
struct _ScaleOnlySetTask <: CciaTask end
Cecelia._run_task(::_ScaleOnlySetTask, imgs::Vector{CciaImage}, ::Dict{String,Any};
                  on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                  on_process::Function = _ -> nothing) =
    Dict{String,Any}("ok" => true, "image_count" => length(imgs))

# Echoes its numeric params back, so a chain test can see the value a node actually ran with.
struct _RangedParamTask <: CciaTask end
Cecelia._run_task(::_RangedParamTask, ::CciaImage, params::Dict{String,Any};
                  on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                  on_process::Function = _ -> nothing) =
    Dict{String,Any}("diameter" => params["diameter"], "iters" => params["iters"])
struct _RangedParamSetTask <: CciaTask end
Cecelia._run_task(::_RangedParamSetTask, ::Vector{CciaImage}, params::Dict{String,Any};
                  on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                  on_process::Function = _ -> nothing) =
    Dict{String,Any}("diameter" => params["diameter"])
# Echoes the params an incremental (plot) node ran with — the watcher prepares them itself.
struct _IncrEchoTask <: CciaTask end
Cecelia._run_task(::_IncrEchoTask, ::Vector{CciaImage}, params::Dict{String,Any};
                  on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                  on_process::Function = _ -> nothing) =
    Dict{String,Any}("newKey" => params["newKey"], "extra" => params["extra"])

# Manual chain steps (chain/manual.jl). Prepare counts its calls per image; the check refuses any image
# whose uid is in `_MANUAL_BLOCKED`. Registered with a spec carrying a `"manual"` block in the testset.
const _MANUAL_PREPARED = Dict{String,Int}()
const _MANUAL_BLOCKED  = Set{String}()
struct _ManualPrepTask <: CciaTask end
struct _ManualSetPrepTask <: CciaTask end
Cecelia._run_task(::_ManualPrepTask, img::CciaImage, ::Dict{String,Any};
                  on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                  on_process::Function = _ -> nothing) =
    (_MANUAL_PREPARED[img.uid] = get(_MANUAL_PREPARED, img.uid, 0) + 1; Dict{String,Any}("ok" => true))
Cecelia._run_task(::_ManualSetPrepTask, imgs::Vector{CciaImage}, ::Dict{String,Any};
                  on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                  on_process::Function = _ -> nothing) =
    (for i in imgs; _MANUAL_PREPARED[i.uid] = get(_MANUAL_PREPARED, i.uid, 0) + 1; end;
     Dict{String,Any}("ok" => true))
Cecelia.manual_check(::Union{_ManualPrepTask,_ManualSetPrepTask}, img::CciaImage, ::Dict{String,Any}) =
    img.uid in _MANUAL_BLOCKED ? "no gates on $(img.uid)" : nothing

# A task whose _run_task always throws — used to assert the scheduler tees a crash into the task log.
struct _CrashTask <: CciaTask end
Cecelia._run_task(::_CrashTask, ::CciaImage, ::Dict{String,Any};
                  on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                  on_process::Function = _ -> nothing) = error("boom in _run_task (test)")

# A task that reports the CPU budget it ran under — the `RUN_CPU_BUDGET` the scheduler binds per job
# (suite/run_usage.jl).
struct _CpuBudgetTask <: CciaTask end
Cecelia._run_task(::_CpuBudgetTask, ::CciaImage, ::Dict{String,Any};
                  on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                  on_process::Function = _ -> nothing) =
    Dict{String,Any}("budget" => Cecelia.RUN_CPU_BUDGET[], "threads" => Cecelia.run_cpu_threads(; cap = 4))
# set scope: what a chain's incremental node runs
Cecelia._run_task(::_CpuBudgetTask, ::Vector{CciaImage}, ::Dict{String,Any};
                  on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                  on_process::Function = _ -> nothing) =
    Dict{String,Any}("budget" => Cecelia.RUN_CPU_BUDGET[])

# A `PyDispatch` with no `_run_py_remote` method of its own — the hook's fallback (suite/run_usage.jl).
struct _NoRunnerDispatch <: Cecelia.PyDispatch end

# A task that runs two Python processes through `run_py`, each allocating `mb` MiB and touching every
# page — used to assert the run log's `usage` takes the larger peak, not the sum (suite/run_usage.jl).
const _RU_SCRIPT = """
from cecelia.utils import script_utils
params = script_utils.script_params()
buf = b'\\x01' * (int(params['mb']) * 2**20)
print('allocated', len(buf))
"""
struct _RuTwoPyTask <: CciaTask end
function Cecelia._run_task(::_RuTwoPyTask, img::CciaImage, params::Dict{String,Any};
                           on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                           on_process::Function = _ -> nothing)
    script = joinpath(Cecelia.task_run_dir(img._dir), "ru_alloc_run.py")
    mkpath(dirname(script)); write(script, _RU_SCRIPT)
    for _ in 1:2
        Cecelia.run_py(script, (; mb = params["mb"]), Cecelia.task_run_dir(img._dir);
                       on_log, on_process) || return nothing
    end
    Dict{String,Any}("ok" => true)
end

# A task that reports its run-time environment in its result, as a real task copies a runner's
# `runEnv` (cellpose.jl) — used to assert the scheduler stamps it onto the run log as `env`.
struct _RunEnvTask <: CciaTask end
Cecelia._run_task(::_RunEnvTask, ::CciaImage, ::Dict{String,Any};
                  on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                  on_process::Function = _ -> nothing) =
    Dict{String,Any}("ok" => true, "runEnv" => Dict{String,Any}("device" => "cuda", "seed" => 0))

# A task that finishes having written nothing (`segment.correct` with every op a no-op) — used to assert
# the scheduler logs the run `unchanged` and drops the `replaces` stamped at open.
struct _UnchangedTask <: CciaTask end
Cecelia._run_task(::_UnchangedTask, ::CciaImage, ::Dict{String,Any};
                  on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                  on_process::Function = _ -> nothing) =
    Dict{String,Any}("ok" => true, "skipDownstream" => true, "unchanged" => true)

# A set-scope task that runs but finds nothing to work on in its LAST image (a track clustering over an
# image never tracked) — used to assert the scheduler closes that image's entry `skipped` with the reason.
struct _SkipLastTask <: CciaTask end
Cecelia._run_task(::_SkipLastTask, imgs::Vector{CciaImage}, ::Dict{String,Any};
                  on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                  on_process::Function = _ -> nothing) =
    Dict{String,Any}("ok" => true, "skipped" => Dict{String,Any}(imgs[end].uid => "no tracks in A/_tracked"))

# A task that computes in microns (declares `requires.scale = [xy]`, as cellNeighbours does) — used to
# assert the scheduler records and warns about a scale it had to assume (a 3D image's z step).
struct _ScaleTask <: CciaTask end
Cecelia.task_requires_scale(::_ScaleTask) = Set([:XY])
Cecelia._run_task(::_ScaleTask, ::CciaImage, ::Dict{String,Any};
                  on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                  on_process::Function = _ -> nothing) = Dict{String,Any}("ok" => true)

# A task that stays running until it's told to stop, so a test can inspect the LIVE registry — the
# scheduler's timestamps and `list_tasks()` only exist while the task is in flight (the record is
# deregistered the instant it finishes).
const _HOLD_TASK_GO = Ref{Channel{Nothing}}(Channel{Nothing}(1))
struct _HoldTask <: CciaTask end
Cecelia._run_task(::_HoldTask, ::CciaImage, ::Dict{String,Any};
                  on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                  on_process::Function = _ -> nothing) = (take!(_HOLD_TASK_GO[]); true)

# A task that makes new images the way crop/copy/split do — `add_image!` first, pixels later — then
# ends as `params["mode"]` says: "done", "fail" (returns nothing), "crash" (throws) or "hold" (waits on
# `_HOLD_TASK_GO`, so a test can cancel it). The set it adds to is `_NEW_IMAGE_SET[]`.
const _NEW_IMAGE_SET = Ref{Any}(nothing)
struct _NewImageTask <: CciaTask end
function Cecelia._run_task(::_NewImageTask, img::CciaImage, params::Dict{String,Any};
                           on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                           on_process::Function = _ -> nothing)
    for k in 1:2
        add_image!(_NEW_IMAGE_SET[]; name = "$(img.name)_new$k")
    end
    mode = params["mode"]
    mode == "crash" && error("boom after registering (test)")
    mode == "hold"  && take!(_HOLD_TASK_GO[])
    mode == "done" ? true : nothing
end

# A task whose subprocess has a CHILD of its own — `sh` backgrounds one `sleep` and waits on another —
# so a test can check that cancel kills the whole tree, not just the process the scheduler holds. The
# shell writes the child's pid to `params["pidFile"]`. Unix only (`sh`); the Windows kill path is
# `taskkill /T`, which this does not exercise.
struct _SpawnTreeTask <: CciaTask end
function Cecelia._run_task(::_SpawnTreeTask, ::CciaImage, params::Dict{String,Any};
                           on_log::Function = _ -> nothing, on_progress::Function = (_, _) -> nothing,
                           on_process::Function = _ -> nothing)
    proc = run(`sh -c 'sleep 300 & echo $! > "$0"; sleep 300' $(params["pidFile"])`; wait = false)
    on_process(proc)
    wait(proc)
    success(proc) ? true : nothing
end

# ── Fault injection: make the scheduler's OWN error path throw ────────────────────
# `_execute_job!` must post to `job.done` no matter what, because `run_task` is blocked in `take!` and
# a throw escaping into the dispatcher's `Threads.@spawn` is silent — the cost is a submitter blocked
# forever and a TaskRecord stranded at `:running` (a task the scheduler keeps reporting as in-flight
# long after it finished). A logger is just the injection handle: it puts the throw *inside* the
# `catch` block, which is the one window the inline handling can't cover. `catch_exceptions = false`
# is what makes `@warn` propagate instead of reporting; only the scheduler's crash message throws, so
# Test's own output is untouched.
using Logging
struct _ThrowingLogger <: Logging.AbstractLogger
    inner::Logging.AbstractLogger
end
Logging.min_enabled_level(l::_ThrowingLogger) = Logging.min_enabled_level(l.inner)
Logging.shouldlog(l::_ThrowingLogger, level, _module, group, id) =
    Logging.shouldlog(l.inner, level, _module, group, id)
Logging.catch_exceptions(::_ThrowingLogger) = false
function Logging.handle_message(l::_ThrowingLogger, level, message, _module, group, id, file, line; kwargs...)
    occursin("Unhandled error in task", string(message)) && error("logger exploded (test)")
    Logging.handle_message(l.inner, level, message, _module, group, id, file, line; kwargs...)
end

# ── ONE walk over a task spec's params ────────────────────────────────────────────
# Five testsets walk task-spec `params` — the tip budget, tip coverage, the copy sweep, numeric
# ranges, and param validation — and each had hand-rolled the same recursive descent. They agree on
# the hard parts by luck rather than construction, and the hard parts are real: `params` nests
# through `section`/`group` containers, and the key type depends on WHERE the spec came from — a spec
# read from disk (`JSON3.read`) has SYMBOL keys, one from `Cecelia._task_spec` has STRING keys (see
# app/CLAUDE.md → *JSON3 gotcha*). A walker that handles only one of those silently sees no params, which
# reads as "nothing to report" rather than as a broken walk.

"""A spec param's field, whichever key type the spec was parsed with (Symbol or String)."""
spec_get(p, key, default = nothing) = get(p, Symbol(key), get(p, String(key), default))

"""
    each_spec_param(f, params; group = "")

Depth-first over a spec's `params`, calling `f(param, group_key)` for EVERY param — containers
included (callers that only want settable inputs filter on `type` themselves), children descended.
`group_key` is the enclosing `group` param's key, or `""` at the top level; only `group` sets it,
because a `section` is pure layout while a `group`'s values live nested under its key.
"""
function each_spec_param(f, params; group = "")
    params isa AbstractVector || return nothing
    for p in params
        p isa AbstractDict || continue
        f(p, group)
        inner = spec_get(p, "params", nothing)
        each_spec_param(f, inner;
                        group = String(something(spec_get(p, "type", ""), "")) == "group" ?
                                String(something(spec_get(p, "key", ""), "")) : group)
    end
    nothing
end

@testset verbose=true "Cecelia package smoke tests" begin
    include("suite.jl")   # see suite.jl — inlining it here costs ~90s of thunk compilation
end
