> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. Current
> answer: [`docs/todo/SYNTHETIC_AUDIT_VERDICT.md`](../todo/SYNTHETIC_AUDIT_VERDICT.md); the plan under
> test: [`docs/todo/SYNTHETIC_SCENARIOS_PLAN.md`](../todo/SYNTHETIC_SCENARIOS_PLAN.md).
>
> **Outcome:** run 2026-12-16 (`origin/main` b6e267b22): **BUILD REDUCED**, revised the same day after
> a coverage audit against the recipes. Table/label fixtures in CI for every recipe downstream of labels;
> the generator only for segmentation presets; per-release report replaced by a recipe × step coverage
> matrix; agent and co-driving arms dropped.

# SYNTHETIC_AUDIT_VERDICT_PROMPT

Opus audit prompt. Read-only. Output: `docs/todo/SYNTHETIC_AUDIT_VERDICT.md`. No code changes, no PRs.

## Question

Is the synthetic scenarios arc worth building, and if so, in what scope?

The arc: generated image sets with planted answers (`SYNTHETIC_SCENARIOS_PLAN`, PR #2970), used to (a) audit Cecelia's functions and guides against ground truth, (b) benchmark run times, (c) give journal reviewers and users evidence that the pipelines, including agent-written code, do what they claim, and (d) optionally compare chain / autonomous-agent / co-driving arms.

The maintainer's concern: this arc dead-ends like the overnight autonomous runs did. Your job is to decide whether it will, and say so plainly.

## Proposed scope under test

1. **Deliverable:** a generated audit report (`pixi run audit`) per release: per-function and per-guide rows (claim, fixture, planted answer, metric, tolerance, result, failure note, wall time, peak RAM, version, hardware, seed), a coverage table with gaps listed, verdict figures drawn by the app, and real-data results beside the synthetic ones.
2. **Arms:** chain arm only. The autonomous-agent and co-driving arms, the vault and the blinding are deferred until the report exists.
3. **Order:** fix the P1 generator bugs and add acceptance tests; pick a minimal paper set (one recipe + one claim-check set); write claim cards with tolerances set before running; build the audit driver; add guides-as-written runs; freeze and publish the generator with a DOI.
4. **Stop rule:** stop after the audit driver if it is not producing findings.

## Motivation and amendments (maintainer, 2026-12-16)

- **Primary driver:** bugs keep turning up in simple workflows (see issue #3001). The arc is worth building mainly if planted-answer tests would have caught them. Weight the verdict by that hit rate, not by reviewer value alone.
- **Two tiers, because not every function has one right answer:**
  - **Tier A, deterministic** (import, segmentation, tracking, measures, motility, regions): chain arm, planted answer, tolerance. No agent needed.
  - **Tier B, reasoning-dependent** (clustering cells and tracks, gating, population definition): the answer depends on choices (gates, resolution, cluster merging), so a fixed chain cannot test it. Split it into (1) *function correctness*: given the planted-correct gate or parameters (the oracle), does the function return the right membership; and (2) *reasoning quality*: does an agent (or co-driven session) choose parameters that recover the planted populations. (1) is deterministic and belongs in the audit report. (2) is the only place the agent arm earns its cost, and only there.
- The deferred-arms decision in the plan therefore changes from "defer all" to "defer all except a narrow Tier B reasoning check, if the verdict supports it".

## Read first

- `docs/todo/SYNTHETIC_SCENARIOS_PLAN.md` (the plan; note the P0 findings and the generator bugs listed there)
- `AGENT_OVERNIGHT_PLAN.md`, `AGENT_RUN_REVIEW_PLAN.md`, `CODRIVE_RECORD_PLAN.md`, `QC_CORRECTNESS_PLAN.md`
- `scripts/agent_eval/` (`fixture.py`, `score.py`, `ceiling.jl`, `setup_project.jl`, `run_overnight.py`, `run_app.py`, `qc_correctness/`)
- Any existing run records from the overnight autonomous runs, and the retrospective notes on why they stopped being useful
- The README recipes and claim checks; `docs/guides` / `user-docs`
- Existing tests, CI and recital: what already verifies function behaviour
- `behaviour-harness` notes (mock intravital tracks for movement benchmarking) and the Immunemap importer plan

## Investigate

Answer each with evidence (file paths, run records, numbers). Mark anything you could not verify.

1. **Overnight post-mortem.** Why did the overnight autonomous runs dead-end? List the concrete causes (open-ended output, unscorable results, cost, no consumer of the output, maintenance burden). Which of these also apply to this arc, and which does the chain-only scope remove?
2. **Overlap.** What do existing tests, QC_CORRECTNESS sets (BIABench HeLa, BBBC014), per-task QC measures and the behaviour harness already prove? What does the synthetic audit add that they do not? Name the specific claims that are currently unverified.
3. **Reviewer value.** For a Nature Communications / Nature Protocols style reviewer, is a synthetic audit report persuasive on its own, or only next to real data and baselines? What would a sceptical reviewer ask for that this arc does not give? Is a published generator + DOI + `pixi run validate` enough?
4. **Trust in agent-written code.** Does function-level claim testing actually answer "why trust agent-based code"? Where is it circular (same agent writes function and fixture, generator tuned to the chain)? Are the changelog rule and acceptance tests sufficient guards?
5. **Cost and size.** Estimate the work for each step of the proposed order (maintainer hours, Claude Code windows, compute). Compare with the 12-minute-scale P0 run times. What is the smallest scope that yields a citable report? Is the generator (layers, presets, key) over-built for that?
6. **Findings yield.** From P0, how many real defects or documentation bugs did the prototype surface (DC precision via bleed, 3D nuclei gap, link behaviour)? Would a second pass plausibly keep finding things, or is it a one-off?
7. **Maintenance.** Will the report stay current per release without manual effort? What breaks it (new tasks, reader convention changes, cellpose version bumps, hardware differences in timing)?
8. **Synthetic-vs-real risk.** Is there a credible chance of tuning Cecelia to its own generator? Is the real-data pairing rule enforceable in practice?
9. **Alternatives.** Cheaper routes to the same reviewer evidence: only real known-result sets plus timing; only a behaviour-harness style motility validation; only a guides-as-written smoke test; or citing existing benchmarks. Compare each on evidence strength vs cost.
10. **Deferred arms.** Is there any scenario in which the agent or co-driving arms become worth building after the report? State the trigger condition, or say they should be dropped.
11. **Bug-history hit rate.** Mine both bug issues and merged fix PRs (start with #3001 and PR #2970; use `gh pr list --state merged --search "fix"` and label/title/branch filters such as `fix/`, `bug`, `regression`, plus commit messages touching `app/src/tasks`, `python/cecelia`, measures, tracking, segmentation, gating and guides). Take at least the last 30 processing, workflow or guide bug fixes, and note how many you screened. For each, record: PR/issue number, function, symptom, how it was found (user, reviewer, agent run, test), root cause class (wrong output, silent unit/voxel error, bad default, reader convention, state/ordering, GUI-to-task mismatch), whether the PR added a regression test, and whether a planted-answer test on a synthetic set would have caught it (yes / only with a specific fixture / no). Report the hit rate overall and per class, the repeat offenders (functions with multiple fixes), and bugs the existing tests/recital missed. This is the main evidence for the verdict.
12. **Tier B (reasoning-dependent functions).** For clustering of cells and tracks (Leiden, UMAP, HMM states), gating and population definition: what can be tested deterministically with an oracle (correct gate or parameters supplied by the key), and what truly needs an agent or co-driver to choose? Is the planted-answer approach (planted populations, ARI or membership F1) well-defined there? What is the cheapest agent-driven check that is not a repeat of the overnight dead end (N, budget, scoring, what a result lets the maintainer act on)? Is the existing co-driving work (gating PR #1856, `cluster-pop-codriving`) reusable as the harness?

## Output format

Write `docs/todo/SYNTHETIC_AUDIT_VERDICT.md`, terse, no filler:

1. **Verdict (first, one line):** one of
   - **BUILD** as proposed
   - **BUILD REDUCED** (state the exact reduced scope)
   - **DON'T BUILD** (state what to do instead)
2. **Confidence:** high / medium / low, and the one fact that would most change the verdict.
3. **Why** (max 8 bullets, each tied to evidence). Include the bug-history hit rate (investigation 11) and the Tier A / Tier B split with a scope recommendation for each (investigation 12).
4. **Dead-end risk:** the top three ways this arc stalls, probability and mitigation each.
5. **Minimal scope that is worth it:** steps, estimated effort, the first deliverable and when it is citable.
6. **Kill criteria:** explicit, checkable conditions after which the arc stops (e.g. "audit driver run yields no new defect and no reviewer-facing figure by step 4").
7. **What to cut** from `SYNTHETIC_SCENARIOS_PLAN.md` (sections, decisions, phases) given the verdict.
8. **Alternatives compared** (table: evidence strength, cost, risk).
9. **Open questions** for the maintainer (max 5).

## Rules

- Be candid. A DON'T BUILD or BUILD REDUCED verdict is a good outcome if the evidence supports it. Do not soften it to match the plan's enthusiasm, and do not inflate the value of work already done (sunk cost is not evidence).
- Base every claim on files, run records or numbers you read. If the overnight post-mortem material is missing, say so and lower confidence.
- Do not propose new machinery beyond the proposed scope unless it replaces something in it.
- Do not edit generator code, presets, plans or the vault. Only write the output file.
- Keep the output under ~2 pages.
