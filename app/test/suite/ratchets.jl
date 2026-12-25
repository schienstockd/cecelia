# ── Boundary types + ratchet testsets ─────────────────────────────────
# Four sections pinning the type / convention boundaries that must hold across the code
# base: label_props boundary types (add_obs type refusals), typed params ratchet (every
# _run_task reads params through parse_*_params), cohort-metrics ratchet (write_qc
# callers are in COHORT_METRICS or marked exempt), and zarr-access ratchet (Julia files
# don't `using Zarr` outside the sanctioned reader). Extracted from suite.jl to keep it
# small enough to merge without EOF conflicts on every append. The extracted file loads
# inside this file's aggregating testset scope, so any helpers defined earlier in
# suite.jl are still in scope (lexical include).
#
# Multiple `@__DIR__` walkdir scans (into app/src, api/src, both) are rerouted through
# pathof(Cecelia) via `_repo` / `_app_src` / `_api_src` so they resolve identically
# whether the file sits at app/test/ or app/test/suite/.

_repo    = dirname(dirname(dirname(pathof(Cecelia))))
_app_src = joinpath(_repo, "app", "src")
_api_src = joinpath(_repo, "api", "src")

@testset "label_props boundary types" begin
    using DataFrames: DataFrame

    # add_obs — numeric passes; String / Bool refused with the column name.
    let df = DataFrame("label" => [1, 2, 3], "live.cell.speed" => [0.1, 0.2, 0.3])
        @test Cecelia._assert_float_convertible(df) === nothing
    end
    let df = DataFrame("label" => [1, 2, 3], "state" => ["A", "B", "A"])
        try
            Cecelia._assert_float_convertible(df); @test false  # should raise
        catch e
            msg = sprint(showerror, e)
            @test occursin("`state`", msg)                      # column name is IN the message
            @test occursin("write_categorical_obs", msg)        # points at the right helper
        end
    end
    let df = DataFrame("label" => [1, 2], "gated" => [true, false])
        # Bool refused deliberately — silently coerces to 0.0/1.0 and misrepresents the semantic.
        @test_throws Exception Cecelia._assert_float_convertible(df)
    end
    let df = DataFrame("label" => [1, 2], "mixed" => [missing, 0.5])
        # `missing` is allowed (maps to NaN in save!).
        @test Cecelia._assert_float_convertible(df) === nothing
    end

    # CategoricalObsColumn — direct construction, dict entry, NamedTuple entry, and error naming.
    let c = Cecelia.CategoricalObsColumn(; name = "state", labels = [1, 2, 3],
                                          values = ["A", "B", missing])
        @test c.name == "state"
        @test c.labels == [1, 2, 3]
        @test c.values[3] === nothing                  # missing → nothing (JSON null → Python)
        @test c.values[1] == "A"
    end
    let c = Cecelia._to_categorical_obs_column(
                Dict("name" => "state", "labels" => [1, 2], "values" => ["A", "B"]))
        @test c isa Cecelia.CategoricalObsColumn
        @test c.name == "state"
        @test c.labels == [1, 2]
    end
    let nt = (; name = "state", labels = [1, 2], values = ["A", "B"])
        @test Cecelia._to_categorical_obs_column(nt).labels == [1, 2]
    end
    let bad = Dict("nmae" => "state", "labels" => [1], "values" => ["A"])
        # missing "name" — error names the missing field
        try
            Cecelia._to_categorical_obs_column(bad); @test false
        catch e
            @test occursin("`name`", sprint(showerror, e))
        end
    end
    let bad_nt = (; labels = [1], values = ["A"])
        try
            Cecelia._to_categorical_obs_column(bad_nt); @test false
        catch e
            @test occursin("`name`", sprint(showerror, e))
        end
    end
end

# ── Typed-params ratchet ──────────────────────────────────────────────────────
# Every task's `_run_task` reads its params bag through a `parse_<task>_params(::AbstractDict)`
# helper that returns a `Base.@kwdef` struct — one authoritative statement of the task's contract
# with its inbound bag, so a spec rename becomes a struct-field error at parse rather than a silent
# default at the read site. This is the mechanical enforcement of what MAINTAINABILITY.md → *Task
# params are typed* names as a standing rule (pattern-4 fix from the maintainability audit).
#
# Ratchet shape: same as `frontend/src/utils/cssScenarios.ts` — an exact per-file baseline of the
# tasks NOT YET on typed params. New offenders outside the list fail immediately; a file that leaves
# the list must be removed from `TYPED_PARAMS_MIGRATION_BASELINE`. When the baseline is empty the
# ratchet becomes "no offenders", the shape docs/ui/PRIMITIVES.md → *Re-implementing a scenario is a
# test failure* describes.
@testset "typed params ratchet — _run_task reads params through parse_*_params" begin
    tasks_root = joinpath(_app_src, "tasks")

    # Structurally exempt — never need typing:
    #   • `task.jl` — the CciaTask / CompositeTask dispatcher; its base `_run_task` methods delegate
    #     to concrete task methods and legitimately pass the raw bag through.
    #   • `task/composite.jl` — the CompositeTask `_run_task` overloads (split out of `task.jl`);
    #     same exemption reason as the aggregator.
    #   • `testTasks/*` — minimal in-tree fixtures used ONLY by the test suite to exercise the
    #     scheduler; typing them would double their surface with zero production value.
    STRUCTURAL_EXEMPTIONS = Set([
        joinpath("tasks", "task.jl"),
        joinpath("tasks", "task", "composite.jl"),
        joinpath("tasks", "testTasks", "image_task.jl"),
        joinpath("tasks", "testTasks", "incremental_plot_task.jl"),
        joinpath("tasks", "testTasks", "set_task.jl"),
        joinpath("tasks", "segment", "retired_correction.jl"),   # refuses to run: reads no params
    ])

    # Migration baseline — tasks currently on raw `Dict` access, awaiting their family-arc PR. This
    # list MAY SHRINK, MUST NEVER GROW. Remove the entry in the SAME change that lands the parser.
    # Empty list ⇒ the arc is closed; the ratchet then rejects any regression.
    #
    # The arc closed with PRs #906 (cleanupImages), #909 (editImages), #910 (tracking),
    # #913 (segment), #914 (opticalFlow), #915 (tail: importImages, exportImages, clust*,
    # behaviour, spatialAnalysis). See docs/archive/comment-audit-findings.md for the register.
    TYPED_PARAMS_MIGRATION_BASELINE = Set{String}()
    # Meta-ratchet: growing the baseline requires bumping this cap in the same PR, so a reviewer
    # sees "weaken the check" attempts. See docs/todo/DRIFT_PREVENTION_ASSESSMENT.md.
    TYPED_PARAMS_MIGRATION_BASELINE_MAX = 0

    # Walk every _run_task body via Meta.parseall — robust vs regex (docstrings, nested `end`,
    # helper functions that happen to name their positional arg `params`).
    function _walk(f, expr)
        f(expr)
        if expr isa Expr
            for a in expr.args
                _walk(f, a)
            end
        end
    end

    function _is_run_task_def(e::Expr)
        e.head == :function || return false
        sig = e.args[1]
        sig isa Expr || return false
        # Peel `where` clauses
        while sig.head == :where || sig.head == :(::)
            sig = sig.args[1]
        end
        sig.head == :call || return false
        name = sig.args[1]
        # Bare `_run_task` OR `Foo._run_task` (qualified)
        name === :_run_task || (name isa Expr && name.head == :. &&
                                 name.args[2] isa QuoteNode &&
                                 name.args[2].value === :_run_task)
    end

    _sym_starts(sym::Symbol, prefix::AbstractString, suffix::AbstractString) =
        let s = String(sym)
            startswith(s, prefix) && endswith(s, suffix)
        end

    # Returns (has_parser_def, run_task_calls_parser, run_task_reads_bag).
    # An unavoidable pre-parse guard (a shape check that only makes sense on the raw bag) may carry
    # `# ratchet-ok:` on that exact line + a reason — same escape-hatch discipline as the H5AD/zarr
    # readers (CLAUDE.md → deviations need an inline comment on that exact line). Everything else
    # goes through the parser.
    function _classify(src::AbstractString)
        expr = try
            Meta.parseall(src)
        catch
            return (false, false, false, "unparseable")
        end
        src_lines = split(src, '\n'; keepempty = true)
        _exempt(line::Int) = 1 <= line <= length(src_lines) &&
                             occursin("# ratchet-ok", src_lines[line])

        has_parser_def = false
        calls_parser   = false
        reads_bag      = false
        _walk(expr) do e
            e isa Expr || return
            if e.head == :function
                sig = e.args[1]
                while sig isa Expr && (sig.head == :where || sig.head == :(::))
                    sig = sig.args[1]
                end
                if sig isa Expr && sig.head == :call && sig.args[1] isa Symbol &&
                   _sym_starts(sig.args[1], "parse_", "_params")
                    has_parser_def = true
                end
            end
        end
        _walk(expr) do e
            e isa Expr || return
            _is_run_task_def(e) || return
            body = e.args[2]
            last_line = Ref(0)
            _walk(body) do inner
                if inner isa LineNumberNode
                    last_line[] = inner.line
                    return
                end
                inner isa Expr || return
                if inner.head == :call && !isempty(inner.args)
                    callee = inner.args[1]
                    if callee isa Symbol && _sym_starts(callee, "parse_", "_params")
                        length(inner.args) >= 2 && inner.args[2] === :params && (calls_parser = true)
                    end
                    if callee === :get && length(inner.args) >= 2 && inner.args[2] === :params
                        _exempt(last_line[]) || (reads_bag = true)
                    end
                end
                if inner.head == :ref && !isempty(inner.args) && inner.args[1] === :params
                    _exempt(last_line[]) || (reads_bag = true)
                end
            end
        end
        (has_parser_def, calls_parser, reads_bag, "")
    end

    offenders = String[]      # unexpected — not in either list
    stale_baseline = String[] # still in baseline but actually compliant now (list must shrink)
    for (dir, _, files) in walkdir(tasks_root)
        for f in files
            endswith(f, ".jl") || continue
            path = joinpath(dir, f)
            rel_from_src = relpath(path, _app_src)
            src = read(path, String)
            occursin(r"\bfunction\s+_run_task\b", src) || continue
            (has_parser, calls_parser, reads_bag, err) = _classify(src)
            is_offender = !isempty(err) || !has_parser || !calls_parser || reads_bag

            if rel_from_src in STRUCTURAL_EXEMPTIONS
                # Structural exemptions are silent whether compliant or not — they wouldn't be
                # exempt if the intent were to type them.
                continue
            end
            if rel_from_src in TYPED_PARAMS_MIGRATION_BASELINE
                if !is_offender
                    push!(stale_baseline, rel_from_src)
                end
                continue
            end
            if is_offender
                push!(offenders, rel_from_src *
                      (isempty(err) ? "" : "  ($err)"))
            end
        end
    end

    if !isempty(offenders)
        @error "typed-params ratchet: NEW file(s) on raw `get(params,…)` access.\n" *
               "Add a `Base.@kwdef struct <Task>Params` + `parse_<task>_params(::AbstractDict)` and " *
               "call it once at the top of `_run_task`. See app/src/tasks/cleanupImages/smooth.jl for " *
               "the canonical shape.\n" *
               "Offending file(s):\n  " * join(offenders, "\n  ")
    end
    @test isempty(offenders)

    if !isempty(stale_baseline)
        @error "typed-params ratchet: baseline names file(s) that are now compliant. " *
               "Remove them from `TYPED_PARAMS_MIGRATION_BASELINE` in the same change that landed the " *
               "parser (the list may shrink, must never grow):\n  " * join(stale_baseline, "\n  ")
    end
    @test isempty(stale_baseline)

    # Meta-ratchet: baseline size hasn't grown.
    if length(TYPED_PARAMS_MIGRATION_BASELINE) > TYPED_PARAMS_MIGRATION_BASELINE_MAX
        @error "typed-params ratchet: baseline grew to $(length(TYPED_PARAMS_MIGRATION_BASELINE)) " *
               "(cap $TYPED_PARAMS_MIGRATION_BASELINE_MAX). Either fix the new violation, or bump " *
               "`TYPED_PARAMS_MIGRATION_BASELINE_MAX` and justify in the PR body. " *
               "See docs/todo/DRIFT_PREVENTION_ASSESSMENT.md."
    end
    @test length(TYPED_PARAMS_MIGRATION_BASELINE) <= TYPED_PARAMS_MIGRATION_BASELINE_MAX

    # Sanity: the scan must actually find `_run_task` bodies; a wrong root would let real offenders
    # slip through with an empty offender list. cleanupImages + editImages already ship the pattern.
    canonical = String[]
    for (dir, _, files) in walkdir(tasks_root), f in files
        endswith(f, ".jl") || continue
        path = joinpath(dir, f)
        rel = relpath(path, _app_src)
        rel in STRUCTURAL_EXEMPTIONS && continue
        rel in TYPED_PARAMS_MIGRATION_BASELINE && continue
        src = read(path, String)
        occursin(r"\bfunction\s+_run_task\b", src) || continue
        occursin(r"\bfunction\s+parse_\w+_params\b", src) && push!(canonical, rel)
    end
    @test length(canonical) >= 41   # cleanupImages (6) + editImages (9) + tracking (3) + segment (6) + opticalFlow (2) + tail (15)
end

# ── Cohort-metrics ratchet ────────────────────────────────────────────────────
# Every task that BANKS QC (calls `write_qc`) either registers cohort-comparable metrics in
# `COHORT_METRICS` (app/src/qc_cohort.jl) OR carries a `# COHORT-EXEMPT: <reason>` marker in its
# `.jl` file. Same shape as the typed-params ratchet: MAY SHRINK, MUST NEVER GROW.
#
# The ridges post-mortem exposed the discipline gap: `segment.ridges` shipped `write_qc(...,
# metrics = ...)` calls but was absent from `COHORT_METRICS`, so its per-image counts couldn't be
# outlier-checked across the cohort. The `docs/MODULES.md` "adding a task" checklist already lists
# both (bank QC + add to COHORT_METRICS) as boxes; this makes the second box mechanical.
#
# Marker discipline mirrors the H5AD/zarr readers (CLAUDE.md → deviations need an inline comment
# with a reason). `# COHORT-EXEMPT: <reason>` anywhere in the task's `.jl` file exempts it.
@testset "cohort-metrics ratchet — write_qc callers are in COHORT_METRICS or marked exempt" begin
    tasks_root = joinpath(_app_src, "tasks")

    # Baseline: tasks that bank QC today without a COHORT_METRICS entry and no exemption marker.
    # Each entry is a candidate to close — either register cohort metrics OR add an inline
    # `# COHORT-EXEMPT: <reason>` and remove from this list, in one PR. MAY SHRINK, MUST NEVER GROW.
    COHORT_METRICS_BASELINE = Set([
        # `cleanupImages.smooth` — `zeroFracIn` reads acquisition properties (sparsity), not a
        # cohort-comparable process metric. Test at suite.jl also asserts this is deliberately out
        # (`@test !haskey(COHORT_METRICS, "cleanupImages.smooth")`).
        joinpath("tasks", "cleanupImages", "smooth.jl"),
        # `cleanupImages.denoise`, `cleanupImages.stackAlign` — pending review whether these have
        # cohort-comparable output signals; on-list until the owner decides.
        joinpath("tasks", "cleanupImages", "denoise.jl"),
        joinpath("tasks", "cleanupImages", "stack_align.jl"),
        # `opticalFlow.trainSupportDenoise` — companion training task to opticalFlow.train; same
        # decision-pending as the two above.
        joinpath("tasks", "opticalFlow", "train_support_denoise.jl"),
        # `exportImages.ome_tiff` — an EXPORT (writes a downstream file). No per-image processing
        # metric that a cohort comparison would clarify.
        joinpath("tasks", "exportImages", "ome_tiff.jl"),
        # `segment.ridges` — the incident this ratchet exists to catch. Registered by name on the
        # baseline so this PR doesn't couple to a scientific decision about which ridge counts are
        # cohort-comparable. Close in a follow-up.
        joinpath("tasks", "segment", "ridges.jl"),
    ])
    # Meta-ratchet: growing the baseline requires bumping this cap in the same PR, so a reviewer
    # sees "weaken the check" attempts. See docs/todo/DRIFT_PREVENTION_ASSESSMENT.md.
    COHORT_METRICS_BASELINE_MAX = 6

    # Extract the `fun_name` a task's write_qc call names (`write_qc(img, "segment.ridges", …)`).
    _fun_from_write_qc = function (src::AbstractString)
        m = match(r"write_qc\([^,]+,\s*\"([a-zA-Z_.]+)\"", src)
        return isnothing(m) ? nothing : m.captures[1]
    end

    offenders = String[]
    stale_baseline = String[]
    coverage = 0
    for (dir, _, files) in walkdir(tasks_root), f in files
        endswith(f, ".jl") || continue
        path = joinpath(dir, f)
        src = read(path, String)
        occursin("write_qc(", src) || continue
        fun_name = _fun_from_write_qc(src)
        isnothing(fun_name) && continue
        coverage += 1
        rel = relpath(path, _app_src)
        in_cohort = haskey(COHORT_METRICS, fun_name)
        marked = occursin("COHORT-EXEMPT", src)
        if rel in COHORT_METRICS_BASELINE
            if in_cohort || marked
                push!(stale_baseline, "$rel: no longer needs baseline ($(in_cohort ? "in COHORT_METRICS" : "carries COHORT-EXEMPT marker"))")
            end
            continue
        end
        if !in_cohort && !marked
            push!(offenders, "$rel: `write_qc(\"$fun_name\", …)` — add `$fun_name` to `COHORT_METRICS` (app/src/qc_cohort.jl) OR add `# COHORT-EXEMPT: <reason>` in this file")
        end
    end

    if !isempty(offenders)
        @error "cohort-metrics ratchet: NEW task(s) banking QC without a COHORT_METRICS entry.\n" *
               "See docs/MODULES.md → *Cohort metrics*.\n" *
               "Offending file(s):\n  " * join(offenders, "\n  ")
    end
    @test isempty(offenders)

    if !isempty(stale_baseline)
        @error "cohort-metrics ratchet: baseline names file(s) that are now compliant. " *
               "Remove them from `COHORT_METRICS_BASELINE` in the same change that landed the " *
               "registration/marker (the list may shrink, must never grow):\n  " *
               join(stale_baseline, "\n  ")
    end
    @test isempty(stale_baseline)

    # Meta-ratchet: baseline size hasn't grown.
    if length(COHORT_METRICS_BASELINE) > COHORT_METRICS_BASELINE_MAX
        @error "cohort-metrics ratchet: baseline grew to $(length(COHORT_METRICS_BASELINE)) " *
               "(cap $COHORT_METRICS_BASELINE_MAX). Either register/exempt the new violation, or " *
               "bump `COHORT_METRICS_BASELINE_MAX` and justify in the PR body. " *
               "See docs/todo/DRIFT_PREVENTION_ASSESSMENT.md."
    end
    @test length(COHORT_METRICS_BASELINE) <= COHORT_METRICS_BASELINE_MAX

    # Sanity: a wrong scan root would let real offenders slip through with an empty offender list.
    @test coverage >= 20
end

# ── QC-required ratchet ──────────────────────────────────────────────────────
# "QC is required for every result-producing task" (app/CLAUDE.md, docs/MODULES.md → *QC — REQUIRED
# for every new task*) was a rule no test enforced. Every registered task (`_fun_name_map`) must either
# bank QC in the file(s) holding its `_run_task` method(s) — `write_qc`, or one of the shared QC
# writers below — or be listed in `QC_EXEMPT` with its reason, AND carry the in-file `QC-EXEMPT:`
# comment saying the same where the code is read. A composite is answered by its steps, which are
# registered tasks themselves and checked as such. Custom modules are the user's code and not scanned.
@testset "QC-required ratchet — every registered task writes QC or is an explained exemption" begin
    # The shared writers a task may bank through instead of calling `write_qc` itself (each calls it).
    QC_WRITERS = r"write_qc\(|write_cluster_qc!\(|bank_segment_qc!\(|write_metadata_qc!\("

    # Exemptions — fun_name => why there is no objective signal to bank. Adding one is a reviewed act:
    # the reason must say why the task's output has nothing to score, not that QC is pending.
    QC_EXEMPT = Dict(
        # deletes a registered version — no output; the image's QC is rewritten by whatever writes next
        "importImages.remove"                => "no output — deletes a version",
        # deterministic pixel operations: the output's shape/extent is fixed by the params, and the new
        # image gets its own import-style QC from the downstream steps that measure it
        "editImages.bin"                     => "deterministic downsample",
        "editImages.copyImage"               => "byte-for-byte copy",
        "editImages.cropImage"               => "deterministic geometric subset",
        "editImages.dtype"                   => "deterministic value remap",
        "editImages.flip"                    => "deterministic geometric op",
        "editImages.resampleZ"               => "deterministic resample",
        "editImages.tProject"                => "deterministic reduction",
        "editImages.zProject"                => "deterministic reduction",
        # a manual chain step: the user's gates are the result, and they are checked by gating QC
        # (`gating.flow`/`gating.track`, app/src/qc_gating.jl) at the end of the chain
        "gate.manual_gate"                   => "user gates are the result; gating QC checks them",
        # the old correction cockpit's label tasks (retired_correction.jl): kept to read old runs
        "segment.correct"                    => "retired, refuses to run",
        "segment.correct_carryover_snapshot" => "retired, refuses to run",
        "segment.correct_carryover_restore"  => "retired, refuses to run",
        # in-tree fixtures for the scheduler tests only — never shown to a user
        "testTasks.image_task"               => "test fixture",
        "testTasks.set_task"                 => "test fixture",
        "testTasks.incremental_plot_task"    => "test fixture",
    )
    # Structural: test fixtures carry no in-file marker (they are not production code).
    MARKER_OPTIONAL = Set(["testTasks.image_task", "testTasks.set_task", "testTasks.incremental_plot_task"])

    # The files holding a task type's own `_run_task` methods — a Union method (the two staleness
    # reports share one) counts for each member; the CciaTask/CompositeTask fallbacks do not.
    function _run_task_files(T)
        files = String[]
        for m in methods(Cecelia._run_task)
            ps = m.sig isa DataType ? m.sig.parameters : Base.unwrap_unionall(m.sig).parameters
            length(ps) >= 2 || continue
            A = ps[2]
            (A isa Type && A !== Any && A !== CciaTask && T <: A) || continue
            push!(files, String(m.file))
        end
        unique!(files)
    end

    missing_qc = String[]; stale = String[]; unmarked = String[]; checked = 0
    for (fn, task) in Cecelia._fun_name_map()
        task isa Cecelia.CompositeTask && continue
        files = _run_task_files(typeof(task))
        isempty(files) && (push!(missing_qc, "$fn: no `_run_task` method found to scan"); continue)
        src = join((read(f, String) for f in files if isfile(f)), "\n")
        writes = occursin(QC_WRITERS, src)
        checked += 1
        if haskey(QC_EXEMPT, fn)
            writes && push!(stale, "$fn: banks QC now — remove it from QC_EXEMPT")
            (fn in MARKER_OPTIONAL || occursin("QC-EXEMPT", src)) ||
                push!(unmarked, "$fn: on QC_EXEMPT but $(join(relpath.(files, _app_src), ", ")) has no `# QC-EXEMPT: <reason>` comment")
        elseif !writes
            push!(missing_qc, "$fn ($(join(relpath.(files, _app_src), ", "))): bank QC via `write_qc` " *
                              "(app/src/qc.jl) — or, if its output genuinely has nothing to score, add it " *
                              "to QC_EXEMPT here with the reason AND a `# QC-EXEMPT: <reason>` comment by its `_run_task`")
        end
    end
    isempty(missing_qc) || @error "QC-required ratchet: task(s) bank no QC:\n  " * join(sort!(missing_qc), "\n  ")
    @test isempty(missing_qc)
    isempty(stale) || @error "QC-required ratchet: stale exemption(s):\n  " * join(sort!(stale), "\n  ")
    @test isempty(stale)
    isempty(unmarked) || @error "QC-required ratchet:\n  " * join(sort!(unmarked), "\n  ")
    @test isempty(unmarked)
    # every exemption names a registered task (a renamed task must not leave a dead entry behind)
    @test isempty(setdiff(keys(QC_EXEMPT), keys(Cecelia._fun_name_map())))
    # sanity: a broken method lookup would scan nothing and pass vacuously
    @test checked >= 40
end

# ── Julia zarr-access ratchet ────────────────────────────────────────────────
# Companion to `python/cecelia/tests/test_zarr_access_convention.py`, for the Julia side. The
# Python side goes through `zarr_utils`; the Julia side has one sanctioned reader —
# `api/src/image_render.jl` (its header declares itself a "SANCTIONED, NARROW carve-out" for
# lightweight preview renders, with "Do NOT grow this into a general image reader"). Any other
# `using`/`import` of `Zarr`, `EzXML`, or `LightXML` in `app/src/**` or `api/src/**` fails this
# ratchet. Empty baseline today.
@testset "zarr-access ratchet — Julia files don't `using Zarr` outside the sanctioned reader" begin
    banned = (r"^\s*(?:using|import)\s+Zarr(?:\s|$|,)",
              r"^\s*(?:using|import)\s+EzXML(?:\s|$|,)",
              r"^\s*(?:using|import)\s+LightXML(?:\s|$|,)")
    # Sanctioned narrow reader. Its module header pins the "do not grow this" contract.
    exempt = Set([joinpath("api", "src", "image_render.jl")])

    roots = [_app_src,
             _api_src]
    offenders = String[]
    for root in roots, (dir, _, files) in walkdir(root), f in files
        endswith(f, ".jl") || continue
        path = joinpath(dir, f)
        rel = relpath(path, _repo)
        rel in exempt && continue
        src = read(path, String)
        for (i, line) in enumerate(split(src, '\n'; keepempty = true))
            for pat in banned
                if occursin(pat, line)
                    push!(offenders, "$rel:$i: `$(strip(line))`")
                end
            end
        end
    end

    if !isempty(offenders)
        @error "zarr-access ratchet: Julia file(s) import Zarr/EzXML/LightXML outside the " *
               "sanctioned reader. On the Julia side, only `api/src/image_render.jl` is allowed to " *
               "hold this — the browser viewer / bricks path goes through the Python `zarr_utils` " *
               "reader indirectly. See CLAUDE.md → *Image / OME-ZARR access*.\n" *
               "Offending line(s):\n  " * join(offenders, "\n  ")
    end
    @test isempty(offenders)

    # Coverage: the sanctioned exempt must still exist and still import Zarr — otherwise we're
    # ratcheting on nothing (a moved file would silently make the scan pass).
    exempt_path = joinpath(_api_src, "image_render.jl")
    @test isfile(exempt_path)
    @test occursin(r"\busing\s+Zarr\b", read(exempt_path, String))
end

# ── spawn-line filter (shared by the three spawn ratchets) ────────────────────
# Julia comments and docstrings mention `bioformats2raw` / `kill` / `python` in backticks all
# over the place (markdown code style). To avoid false positives, a "spawn line" must (a) not be
# a comment-only line and (b) contain a real spawn context — `run(` / `Cmd(` / `pipeline(` /
# `open(pipeline`. That is tight enough to skip prose and loose enough to catch every real
# process-spawn idiom this codebase uses.
_is_spawn_line(line) = !startswith(strip(line), "#") &&
    (occursin("run(", line) || occursin("Cmd(", line) ||
     occursin("pipeline(", line) || occursin("open(pipeline", line))

# ── bioformats2raw-bin ratchet ────────────────────────────────────────────────
# Root CLAUDE.md → *Windows compatibility* names `bioformats2raw_bin()` as the one launcher for
# the bftools binary. A bare `\`bioformats2raw ...\`` or `Cmd(["bioformats2raw", ...])` inside a
# task silently defeats the Windows-PATH-vs-exe branch the helper exists to handle. The task's
# one legitimate call site (`app/src/tasks/importImages/omezarr/task.jl`) already goes through
# `bioformats2raw_bin()`, so the baseline is empty; this ratchet is pure floor.
@testset "bioformats2raw-bin ratchet — spawn only via `bioformats2raw_bin()`" begin
    # Matches an unqualified `bioformats2raw` at the start of a backtick command, or as a bare
    # string in a Cmd([...]) call. The helper name itself contains "bioformats2raw" so the raw
    # bin-path binding at `app/src/config/binaries.jl` (`const _BF2RAW_BIN = ...`) matches too —
    # exempt it explicitly.
    banned = (r"`\s*bioformats2raw(?:\s|`)",
              r"Cmd\(\s*\[\s*\"bioformats2raw\"")
    # Sanctioned: only the helper module may bind or spawn the executable.
    exempt = Set([joinpath("app", "src", "config", "binaries.jl")])

    roots = [_app_src, _api_src]
    offenders = String[]
    for root in roots, (dir, _, files) in walkdir(root), f in files
        endswith(f, ".jl") || continue
        path = joinpath(dir, f)
        rel = relpath(path, _repo)
        rel in exempt && continue
        src = read(path, String)
        for (i, line) in enumerate(split(src, '\n'; keepempty = true))
            _is_spawn_line(line) || continue
            for pat in banned
                if occursin(pat, line)
                    push!(offenders, "$rel:$i: `$(strip(line))`")
                end
            end
        end
    end

    if !isempty(offenders)
        @error "bioformats2raw-bin ratchet: Julia file(s) spawn `bioformats2raw` by bare name " *
               "instead of routing through `bioformats2raw_bin()` (`app/src/config/binaries.jl`). " *
               "See CLAUDE.md → *Windows compatibility*.\n" *
               "Offending line(s):\n  " * join(offenders, "\n  ")
    end
    @test isempty(offenders)

    # Coverage: the helper must still exist and still be the one place that owns the binary path.
    helper_path = joinpath(_app_src, "config", "binaries.jl")
    @test isfile(helper_path)
    @test occursin(r"\bbioformats2raw_bin\s*\(", read(helper_path, String))
end

# ── ssh/rsync spawn ratchet ───────────────────────────────────────────────────
# The HPC tier spawns ssh/rsync in ONE file, `app/src/hpc/transport.jl` (docs/todo/HPC_PLAN.md
# → Decision 4), with the binary from `ssh_bin()`/`rsync_bin()` (`config/binaries.jl`). Two ways
# to drift: a bare `ssh`/`rsync` spawn anywhere, or another file reaching for the resolvers and
# building its own command line — which is how the host-key and BatchMode flags would quietly
# differ between two call sites. Baseline empty.
@testset "ssh/rsync spawn ratchet — only `hpc/transport.jl` spawns them" begin
    banned = (r"`\s*(ssh|rsync)(?:\s|`)", r"Cmd\(\s*\[\s*\"(ssh|rsync)\"")
    owner  = joinpath("app", "src", "hpc", "transport.jl")
    exempt = Set([owner, joinpath("app", "src", "config", "binaries.jl")])
    offenders = String[]
    for root in (_app_src, _api_src), (dir, _, files) in walkdir(root), f in files
        endswith(f, ".jl") || continue
        path = joinpath(dir, f)
        rel = relpath(path, _repo)
        rel in exempt && continue
        for (i, line) in enumerate(split(read(path, String), '\n'; keepempty = true))
            startswith(strip(line), "#") && continue
            hit = (_is_spawn_line(line) && any(p -> occursin(p, line), banned)) ||
                  occursin(r"\b(ssh_bin|rsync_bin)\s*\(", line)
            hit && push!(offenders, "$rel:$i: `$(strip(line))`")
        end
    end
    isempty(offenders) ||
        @error "ssh/rsync spawn ratchet: spawn ssh/rsync only in $owner.\n  " * join(offenders, "\n  ")
    @test isempty(offenders)
    @test isfile(joinpath(_repo, owner)) && occursin("ssh_bin()", read(joinpath(_repo, owner), String))
end

# ── process-kill helpers ratchet ──────────────────────────────────────────────
# Root CLAUDE.md → *Windows compatibility* names `_kill_tree` / `free_port` as the launchers for
# process-tree kill and port-listener kill. A bare `\`kill ...\`` / `\`pgrep ...\`` /
# `\`taskkill ...\`` / `\`lsof ...\`` in a task or handler is either a Linux-only bug (Windows
# has no `pgrep`) or a Windows-only bug (Linux has no `taskkill`). Sanctioned owners:
#   • `app/src/jobs.jl`       — where `_kill_tree` / `_kill_proc_tree` live.
#   • `api/portkill.jl`       — where `free_port` lives.
#   • `app/src/single_instance.jl` — uses a `\`kill -0 pid\`` liveness probe (documented alternate
#     use, not a process-tree kill; the module header explains why).
@testset "process-kill helpers ratchet — spawn only via `_kill_tree` / `free_port`" begin
    # Each pattern matches a backtick command that starts with the banned exe. The line-start-
    # anchored `\`` catches only actual `run(\`kill ...\`)` / `pipeline(\`pgrep ...\`)` / etc.
    banned = (r"`\s*kill(?:\s|`)",
              r"`\s*pgrep(?:\s|`)",
              r"`\s*taskkill(?:\s|`)",
              r"`\s*lsof(?:\s|`)",
              r"`\s*fuser(?:\s|`)")
    exempt = Set([
        joinpath("app", "src", "jobs.jl"),
        joinpath("app", "src", "single_instance.jl"),
        joinpath("api", "portkill.jl"),
    ])

    roots = [_app_src, _api_src, joinpath(_repo, "api")]
    offenders = String[]
    seen = Set{String}()
    for root in roots
        isdir(root) || continue
        for (dir, _, files) in walkdir(root), f in files
            endswith(f, ".jl") || continue
            path = joinpath(dir, f)
            path in seen && continue
            push!(seen, path)
            rel = relpath(path, _repo)
            rel in exempt && continue
            src = read(path, String)
            for (i, line) in enumerate(split(src, '\n'; keepempty = true))
                _is_spawn_line(line) || continue
                for pat in banned
                    if occursin(pat, line)
                        push!(offenders, "$rel:$i: `$(strip(line))`")
                    end
                end
            end
        end
    end

    if !isempty(offenders)
        @error "process-kill helpers ratchet: Julia file(s) spawn `kill`/`pgrep`/`taskkill`/" *
               "`lsof`/`fuser` inline instead of going through `_kill_tree` (`app/src/jobs.jl`) " *
               "or `free_port` (`api/portkill.jl`). Each of these tools exists on one platform " *
               "and not another — inline use is a silent OS-specific bug. See CLAUDE.md → " *
               "*Windows compatibility*.\n" *
               "Offending line(s):\n  " * join(offenders, "\n  ")
    end
    @test isempty(offenders)

    # Coverage: each sanctioned owner must still hold its helper.
    jobs_path = joinpath(_app_src, "jobs.jl")
    portkill_path = joinpath(dirname(_api_src), "portkill.jl")
    @test isfile(jobs_path) && occursin(r"\b_kill_tree\b", read(jobs_path, String))
    @test isfile(portkill_path) && occursin(r"\bfree_port\b", read(portkill_path, String))
end

# ── python spawn ratchet ──────────────────────────────────────────────────────
# Root CLAUDE.md → *Spawning Python* names `run_py` (`app/src/py_runner.jl`) as the one launcher
# for every Python subprocess. Hand-rolling `\`... python ...\`` / `Cmd(["python", ...])` /
# `pipeline(\`python ...\`)` in a task means losing the PYTHONPATH the runner sets, the
# `[PROGRESS]` streaming, the cancellation registration, and the `exitcode`+`termsignal` check —
# every one of which was a distinct bug at some point. Sanctioned owner: `app/src/py_runner.jl`, where
# `run_py` lives (the model-weights job in `api/src/system_api.jl` goes through it too).
@testset "python spawn ratchet — spawn only via `run_py`" begin
    # Matches a backtick command that spawns `python` by bare name, or an interpolated
    # `\`$python ...\`` form, or a Cmd([...]) literal.
    banned = (r"`\s*python(?:\s|`)",
              r"`\s*\$python(?:\s|`)",
              r"`\s*\$pixi\s+run.*\s+python(?:\s|`)",
              r"Cmd\(\s*\[\s*\"python\"")
    exempt = Set([
        joinpath("app", "src", "py_runner.jl"),
    ])

    roots = [_app_src, _api_src]
    offenders = String[]
    for root in roots, (dir, _, files) in walkdir(root), f in files
        endswith(f, ".jl") || continue
        path = joinpath(dir, f)
        rel = relpath(path, _repo)
        rel in exempt && continue
        src = read(path, String)
        for (i, line) in enumerate(split(src, '\n'; keepempty = true))
            _is_spawn_line(line) || continue
            for pat in banned
                if occursin(pat, line)
                    push!(offenders, "$rel:$i: `$(strip(line))`")
                end
            end
        end
    end

    if !isempty(offenders)
        @error "python spawn ratchet: Julia file(s) spawn `python` by hand instead of routing " *
               "through `run_py` (`app/src/py_runner.jl`). Every hand-spawn loses the PYTHONPATH " *
               "setup, [PROGRESS] parsing, cancellation registration, and combined exit+signal " *
               "check. See CLAUDE.md → *Spawning Python* + `app/CLAUDE.md` → *Spawning Python*.\n" *
               "Offending line(s):\n  " * join(offenders, "\n  ")
    end
    @test isempty(offenders)

    # Coverage: the sanctioned launcher must still exist and still hold the entry point.
    launcher_path = joinpath(_app_src, "py_runner.jl")
    @test isfile(launcher_path)
    @test occursin(r"\bfunction\s+run_py\b", read(launcher_path, String))
end

# ── dir-bytes ratchet ─────────────────────────────────────────────────────────
# Root CLAUDE.md → *Windows compatibility* names `_path_bytes` (`app/src/utils.jl`) for size on
# disk; `_dir_bytes` is the one directory walker beneath it. Hand-rolling `\`du -sk ...\`` / `\`du -sh ...\`` inside a
# task or handler works on Linux/macOS and errors on Windows (no `du`). Sole sanctioned owner is
# `app/src/utils.jl`; every current call site already routes through `_dir_bytes(...)` or the
# `_path_bytes` wrapper above it.
@testset "dir-bytes ratchet — `du` only via `_dir_bytes` in `app/src/utils.jl`" begin
    # Match a `du` invocation at the start of a backtick command. Guards against every flag
    # form (`-sk`, `-sh`, `-s`, `--bytes`, etc.) by only anchoring on the exe name.
    banned = (r"`\s*du(?:\s|`)",)
    exempt = Set([joinpath("app", "src", "utils.jl")])

    roots = [_app_src, _api_src]
    offenders = String[]
    for root in roots, (dir, _, files) in walkdir(root), f in files
        endswith(f, ".jl") || continue
        path = joinpath(dir, f)
        rel = relpath(path, _repo)
        rel in exempt && continue
        src = read(path, String)
        for (i, line) in enumerate(split(src, '\n'; keepempty = true))
            _is_spawn_line(line) || continue
            for pat in banned
                if occursin(pat, line)
                    push!(offenders, "$rel:$i: `$(strip(line))`")
                end
            end
        end
    end

    if !isempty(offenders)
        @error "dir-bytes ratchet: Julia file(s) shell out to `du` instead of routing through " *
               "`_dir_bytes(...)` (`app/src/utils.jl`). Windows has no `du` — inline use is a " *
               "silent OS-specific bug. See CLAUDE.md → *Windows compatibility*.\n" *
               "Offending line(s):\n  " * join(offenders, "\n  ")
    end
    @test isempty(offenders)

    # Coverage: the sanctioned owner must still exist and still hold `_dir_bytes`.
    owner_path = joinpath(_app_src, "utils.jl")
    @test isfile(owner_path)
    @test occursin(r"\bfunction\s+_dir_bytes\b", read(owner_path, String))
end

@testset "pop-type registry ratchet — pop-type lists derive from `POP_TYPE_REGISTRY`" begin
    # A comma-separated run of two pop-type literals is a hand-written list, and those drifted (an
    # observer walk lacked `branch`, a legend lacked `region`). Read the registry
    # (app/src/gating/popmanager/registry.jl) instead; a deliberate subset or priority order says why on
    # its line or within the 3 lines above with `POP-TYPES-OK: <reason>`. `labels` is left out of the pattern —
    # it is also a field and a scope name. Frontend twin: frontend/src/utils/popTypeRegistry.test.ts.
    pt   = "(?:flow|live|track|clust|trackclust|region|branch)"
    list = Regex("\"($pt)\"\\s*,\\s*\"($pt)\"")
    owner = joinpath("app", "src", "gating", "popmanager", "registry.jl")
    offenders = String[]
    for root in (_app_src, _api_src), (dir, _, files) in walkdir(root), f in files
        endswith(f, ".jl") || continue
        path = joinpath(dir, f); rel = relpath(path, _repo)
        rel == owner && continue
        lines = split(read(path, String), '\n')
        in_doc = false
        for (i, line) in enumerate(lines)
            # docstrings are prose: skip from an opening `"""` to its close
            isodd(count("\"\"\"", line)) && (in_doc = !in_doc; continue)
            (in_doc || startswith(lstrip(line), "#")) && continue
            code = replace(line, r"\s#\s.*$" => "")          # a trailing comment is prose
            m = match(list, code)
            (m === nothing || m.captures[1] == m.captures[2]) && continue
            # the marker sits on the line or within the 3 above (a comment block, a wrapped list)
            any(j -> occursin("POP-TYPES-OK:", lines[j]), max(1, i - 3):i) && continue
            push!(offenders, "$rel:$i: `$(strip(line))`")
        end
    end
    isempty(offenders) || @error "pop-type registry ratchet: hand-written pop-type list(s) — derive " *
        "them from POP_TYPE_REGISTRY (registry.jl) or mark a deliberate subset `POP-TYPES-OK: <reason>`.\n  " *
        join(offenders, "\n  ")
    @test isempty(offenders)
    # the pattern still bites
    @test match(list, "const X = (\"flow\", \"track\")") !== nothing
    @test isfile(joinpath(_repo, owner))
end

@testset "image-path ratchet — image dirs come from the accessors, not from `_dir`" begin
    # `{proj}/0/{uid}` (data) and `{proj}/1/{uid}` (metadata) are layout knowledge owned by
    # `app/src/model/image.jl`: `img_project_dir` / `img_zero_dir` for a loaded image, and
    # `obj_zero_dir` / `obj_meta_dir(proj_dir, uid)` for one known by uid (a route, a task's new output).
    banned = (
        r"dirname\(\s*dirname\(\s*[A-Za-z_][\w.]*\._dir\s*\)\s*\)",   # an object's project dir, by hand
        r"joinpath\([^)\n]*\"[01]\"\s*,\s*[\w.]+\.uid",       # {proj}/0|1/{obj.uid}, by hand
        # {proj}/0|1/{uid} off a project dir, by hand
        r"joinpath\(\s*(?:proj\w*|projects_dir\(\)\s*,\s*\w+)\s*,\s*\"[01]\"\s*,",
    )
    exempt_dir = joinpath("app", "src", "model")

    offenders = String[]
    coverage = 0
    for root in (_app_src, _api_src), (dir, _, files) in walkdir(root), f in files
        endswith(f, ".jl") || continue
        path = joinpath(dir, f)
        rel = relpath(path, _repo)
        startswith(rel, exempt_dir) && continue
        coverage += 1
        for (i, line) in enumerate(split(read(path, String), '\n'; keepempty = true))
            any(pat -> occursin(pat, line), banned) && push!(offenders, "$rel:$i: `$(strip(line))`")
        end
    end

    if !isempty(offenders)
        @error "image-path ratchet: image dir built by hand. Use `img_project_dir(img)` / " *
               "`img_zero_dir(img)`, or `obj_zero_dir` / `obj_meta_dir(proj_dir, uid)` for an " *
               "image known by uid (`app/src/model/image.jl`).\nOffending line(s):\n  " *
               join(offenders, "\n  ")
    end
    @test isempty(offenders)
    @test coverage >= 100   # a wrong scan root would pass with no offenders

    # The patterns still match what they ban.
    @test any(pat -> occursin(pat, "proj = dirname(dirname(img._dir))"), banned)
    @test any(pat -> occursin(pat, "joinpath(proj_dir, \"0\", new_img.uid, f)"), banned)
    @test any(pat -> occursin(pat, "joinpath(proj_root, \"1\", image_uid)"), banned)
    @test any(pat -> occursin(pat, "joinpath(projects_dir(), uid, \"1\", String(o))"), banned)
    @test !any(pat -> occursin(pat, "joinpath(zarr_path, \"0\", \"0\")"), banned)
    @test any(pat -> occursin(pat, "state_file(dirname(dirname(r.img._dir)), uid)"), banned)
    @test !any(pat -> occursin(pat, "joinpath(img_zero_dir(img), f)"), banned)
end

# ── julia-upward ratchet ──────────────────────────────────────────────────────
# The Julia half of `python/cecelia/tests/test_architecture_gaps.py`: that test regenerates the
# Python-side gaps live but cannot load the package, so it reads `julia-upward` from the committed
# `docs/architecture/gaps/julia.json` — a stale file a PR does not refresh. Here the package is
# loaded already: compute the upward calls from the code as it is, with the extractor's own
# `upward_gaps` (included into a scratch module; it writes nothing), against the ceiling in
# `scripts/architecture/gaps_baseline.json`. Rule and areas: docs/architecture/README.md.
@testset "julia-upward ratchet — no new calls up the declared layer order" begin
    arch = joinpath(_repo, "scripts", "architecture")
    X = Module(:ArchJuliaExtract)
    Base.include(X, joinpath(arch, "julia_extract.jl"))
    edges = first(Base.invokelatest(X.area_graph))
    live = Base.invokelatest(X.upward_gaps, edges)
    ceiling = JSON3.read(read(joinpath(arch, "gaps_baseline.json"), String))["julia-upward"]
    known = Set(String(g["subject"]) for g in JSON3.read(read(joinpath(_repo, "docs", "architecture", "gaps", "julia.json"), String))
                if g["kind"] == "julia-upward")
    n = length(live)
    if n > ceiling
        new = [g for g in live if !(g.subject in known)]
        @error "julia-upward ratchet: this change adds calls up the declared layer order " *
               "(docs/architecture/gaps.md#julia-upward): $ceiling → $n; new:\n  " *
               (isempty(new) ? "(regenerate to see: `pixi run arch-diagrams`)" :
                               join(("$(g.subject) — $(g.detail)" for g in new), "\n  ")) *
               "\nTo close: move it down to the lowest tier that calls it (or a shared lower area), or — if " *
               "the order is wrong — change `[layers]` in `scripts/architecture/julia_areas.toml`. A false " *
               "alarm is closed by making the name visible to the extractor, never by raising the baseline."
    elseif n < ceiling
        @error "julia-upward ratchet: gaps were closed ($ceiling → $n) — lock that in: " *
               "`pixi run arch-diagrams && pixi run arch-gaps-baseline`"
    end
    @test n <= ceiling   # rises: the change added an upward call
    @test n >= ceiling   # falls: lower the ceiling so it stays closed
    @test length(edges) > 50   # a scan that saw nothing (wrong root, empty area map) would pass the first test
end

# A closure or local named like a package function is not a call into it: `behaviour/hmm.jl` binds its own
# `_finite`, which once read as a tracking → plotting upward gap. `local_names` scopes such a binding to its
# top-level block, and only there.
@testset "julia-upward extractor — a local binding shadows the package function in its block" begin
    X = Module(:ArchJuliaExtractLocals)
    Base.include(X, joinpath(_repo, "scripts", "architecture", "julia_extract.jl"))
    code = Base.invokelatest(X.strip_comments, """
    function f(df)
        _finite(v) = isfinite(v)   # a closure
        x = 3
        y == 2 && g(1)
        function inner(z)
            z
        end
        _finite(df.a) + h(2) == 3
    end

    k(x) = _finite(x)

    function m(df)
        run_gate(df, (a = 1,
            b = [2,
                 3]);
            gating_path = 1,
            detail = (x = 2))
        w = 2
        gating_path(df) + detail(df)
    end
    """)
    blocks = Base.invokelatest(X.local_names, code)
    is_local(name, at) = Base.invokelatest(X._is_local, blocks, name, at)
    at = findfirst("_finite(df", code).start
    @test is_local("_finite", at) && is_local("inner", at) && is_local("x", at)
    @test !is_local("y", at) && !is_local("g", at) && !is_local("h", at)   # `==` is no binding; calls are not
    @test !is_local("_finite", findfirst("_finite(x)", code).start)        # the next block calls the package one
    # a keyword argument on a continuation line of a multi-line call is no binding: it must not hide a real
    # call of the same name (a false negative); a binding after the call has closed still counts
    at = findfirst("gating_path(df)", code).start
    @test !is_local("gating_path", at) && !is_local("detail", at) && !is_local("b", at)
    @test is_local("w", at)
end

# ── per-cell column-lookup ratchet ────────────────────────────────────────────
# A loop over a cell table reads its columns ONCE (`df[!, c]`, `_col_or`, `_col_str` in
# `app/src/utils.jl`) and indexes those vectors — never `df[i, :name]` / `df[i, "name"]` / `df[i, c]`
# per row. A by-name lookup per row returns an untyped value on every call; over a whole table it
# dominates the loop. The exemptions below read a handful of rows, not the table; their counts may
# only go DOWN.
const _PER_ROW_LOOKUP = r"\b[A-Za-z_]\w*\[(i|j|k|r|row), *(:[A-Za-z_]|\"[^\"]+\"|Symbol\()|\b\w*df\[(i|j|k|r|row), *[A-Za-z_]\w*\]"
const _PER_ROW_LOOKUP_EXEMPT = Dict(
    # a correction edits the rows of one or two tracks, not the table
    joinpath("app", "src", "tracking", "track_correction.jl") => 16,
    # one row per requested track (`first_row`)
    joinpath("app", "src", "tasks", "tracking", "track_measures.jl") => 1,
    # one cell's identity
    joinpath("app", "src", "cell_cards.jl") => 2,
)
# code only: a whole-line comment, and a trailing `# …` after code, may name the pattern they forbid
_strip_jl_comment(line) = startswith(strip(line), "#") ? "" : replace(line, r"\s#[^\"]*$" => "")
function _per_row_lookup_counts(roots, base)
    counts = Dict{String,Vector{String}}()
    for root in roots, (dir, _, files) in walkdir(root), f in files
        endswith(f, ".jl") || continue
        path = joinpath(dir, f)
        for (i, line) in enumerate(eachline(path))
            occursin(_PER_ROW_LOOKUP, _strip_jl_comment(line)) &&
                push!(get!(counts, relpath(path, base), String[]), "$(relpath(path, base)):$i")
        end
    end
    counts
end

@testset "per-cell column-lookup ratchet — cell-table loops read whole columns, not `df[i, name]`" begin
    counts = _per_row_lookup_counts([_app_src, _api_src], _repo)
    over = [string(f, " (", length(hits), " > ", get(_PER_ROW_LOOKUP_EXEMPT, f, 0), "): ", join(hits, ", "))
            for (f, hits) in counts if length(hits) > get(_PER_ROW_LOOKUP_EXEMPT, f, 0)]
    isempty(over) || @error "per-row `df[i, name]` lookup: read the column once (`df[!, c]`, " *
                            "`_col_or`/`_col_str` in app/src/utils.jl) and index that vector.\n  " * join(over, "\n  ")
    @test isempty(over)
    # the pattern still catches each form it exists for, and not the column-wise read
    @test all(l -> occursin(_PER_ROW_LOOKUP, l),
              ["lab = df[i, :label]", "j = String(df[i, :pop])", "t = cell[i, \"track_id\"]", "v = df[k, c]"])
    @test !any(l -> occursin(_PER_ROW_LOOKUP, _strip_jl_comment(l)),
               ["labs = _col_or(df[!, :label], NaN)", "lab = labs[i]", "x = c.x[i]  # not `df[i, :x]`"])
end
