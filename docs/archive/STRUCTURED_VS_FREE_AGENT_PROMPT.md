> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. Current
> design lives in [`docs/ai-assist/GOVERNANCE_INDEX.md`](../ai-assist/GOVERNANCE_INDEX.md) and the
> docs it lists.
>
> **Outcome:** not run. Reviewed 2026-12-01 against the BIABench paper and repo (arXiv 2609.34274).
> Only 4 of its 16 tasks are native to Cecelia, and agents already score 0.62–0.86 on those. At 5 repeats
> per arm a variance ratio is undetectable unless the standard deviations differ ≈2.5×. Kept from the brief:
> the null-split and statistical-unit traps, and "does QC tell a wrong run from a right one", both run
> without an agent. Agent-overnight stays parked ([`../todo/AGENT_OVERNIGHT_PLAN.md`](../todo/AGENT_OVERNIGHT_PLAN.md)).

# STRUCTURED_VS_FREE_AGENT_PROMPT

Planning task. Do not implement anything until the maintainer approves the plan. Output one document: `docs/todo/STRUCTURED_VS_FREE_AGENT_PLAN.md`.

## The question

Does an agent working through Cecelia's structured platform (design-first sets, typed tasks, MCP toolset, run record, warn-only checks) do better than the same model working free-range with a coding harness?

"Better" is not mainly mean accuracy. BIABench (arXiv 2609.34274) found that general coding agents match or beat biology-specific agents on mean outcome, that run-to-run variance was about six times the agent effect, and that wrong runs often closed with a claim of completion. Our claim is about reliability and verifiability, so the primary outcomes are variance and silent failure, not the mean.

We may lose. A narrower toolset can cost more than structure gives. The plan must make that outcome detectable and reportable.

## Inputs to read first

- BIABench repo (`github.com/BIABench/BIABench`): harness, adapter interface `run(instruction, input_dir, output_dir)`, task specs, scoring, `docs/AGENT_SETUP.md`. Reuse its harness and scoring where possible so numbers are comparable.
- BIABench paper, sections 3 and 5 (scoring, variability, indicators of correctness).
- Cecelia: the actual MCP tool list, the design/set creation flow, the check system (which checks exist, what they emit, where warnings appear in tool output), `pixi run chat` headless mode, chains.
- `docs/todo/AGENT_APPROACHES_AUDIT.md` if it exists.

## Arms (same model in every arm)

- **A, free-range.** Coding harness with bash and Python, no Cecelia. Same prompt as BIABench's brief instruction.
- **B, Cecelia.** Same harness and model, but the agent works through Cecelia's MCP toolset.
- **B2 (optional, only if cheap).** Cecelia with checks disabled, to separate "structure" from "warnings".

Decide and state: does the adapter create the Cecelia set and design, or the agent? Run it as an explicit variable if budget allows. If the adapter creates the design, say what it must infer from the instruction without leaking the answer.

## Pilot (do this first)

One task, A and B, 3 repeats each. Purpose is plumbing, not results: does the adapter work, how long do runs take, does the agent read Cecelia's warnings, what breaks.

Candidate pilot tasks, pick one and justify:
1. BBBC021 subset, DMSO vs a compound with a clear phenotype (e.g. cytochalasin D). BBBC021 has `<DMSO + 113 compounds, 8 concentrations, triplicate>` in per-plate ZIPs, so plate effects are a built-in trap. Verify the plate and well structure from the BBBC page before choosing wells.
2. A BIABench task in Cecelia's scope (NF-κB translocation BBBC014, HeLa nucleus/cytoplasm segmentation, or IF cell counting).
3. The Bürger et al. 2025 cisplatin live-imaging set (274 fluorescence time-lapse videos, 118 cisplatin-treated; doi 10.4126/FRL01-006526608). Access and whether tracks and raw images are both included are unverified. Check first.

## Full study (plan only, run if the pilot works)

- 4 to 5 tasks: 2 to 3 from BIABench's overlap with Cecelia's scope, plus 2 of our own on fluorescent live-cell data (one tracking, one treatment comparison).
- 5 repeats per arm per task.
- Planted traps, each with a known correct outcome:
  - Statistical unit: cells as n versus wells/replicates as n.
  - Plate or batch effect left uncorrected.
  - Null split: one condition randomly divided into fake arms. The correct answer is "no difference".
  - A task that breaks a Cecelia guide's assumption (frame interval, density, signal-to-noise).
- State for each task whether Cecelia can attempt it (yes / partly / no, with the reason). Do not score "no" tasks against Cecelia. Report them separately.

## Measures, in priority order

1. Run-to-run variance per task and arm.
2. Statistical-unit correctness, and whether the null split came back null.
3. False-completion rate: run claims done, output wrong or missing.
4. Whether the agent noticed and acted on a Cecelia warning. Define from logs, with a rule for "acted on" versus "read and ignored".
5. Outcome score, time and cost. Report even if arm A wins.

## Rules to keep it honest

- Write predictions and refutation criteria into the plan before any run, and commit that version.
- Ground truth is never visible to any arm. List every path through which it could leak (file names, metadata, web search, Cecelia project state) and how each is closed. BIABench forbids retrieving the source publication; keep that rule.
- Check how each reference result computed its statistics before scoring. If a BIABench reference used cells as n, correct claim-check behaviour could lower the score. Flag any such task.
- Someone other than the maintainer reviews the traps and the scoring design, since the maintainer knows where the platform is strong.
- Log everything needed to replay a run: prompt, model, harness version, Cecelia commit, seeds, tool-call trace.
- Same model, same time budget, same hardware across arms.

## Statistics

Given BIABench's reported variance, state the smallest effect the design can detect at 5 repeats and what to do if it cannot detect the effect we care about. Prefer per-task comparisons and a variance ratio over a single pooled mean. No p-hacking: list the planned comparisons first.

## Phase 2 (outline only)

A small human study: experts review runs with planted errors (bad tracks, wrong thresholds, wrong n) and we measure time to catch each error and whether they catch it, using each arm's evidence (Cecelia's record and overlays versus a free agent's summary and files). Outline the design, the number of experts needed, and the ethics or consent steps if any.

## Output format

`docs/todo/STRUCTURED_VS_FREE_AGENT_PLAN.md`: Summary (10 lines max), Pilot design, Full study, Predictions and refutation criteria, Leakage audit, Scope table (task by Cecelia capability), Statistics, Phase 2 outline, Open decisions for the maintainer, Risks. Lead with what would change the design.

## Stop conditions

Stop and report instead of guessing if: Cecelia's MCP tools cannot be driven headlessly from the harness, a dataset's access or structure cannot be verified, ground-truth leakage cannot be closed for a task, or the pilot task needs a Cecelia feature that does not exist.
