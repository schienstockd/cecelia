> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. Current
> verdict is the Agentic-J row in [`docs/ai-assist/EXTERNAL_AUDITS.md`](../ai-assist/EXTERNAL_AUDITS.md) → *Registry*.
> **Outcome:** idea 1 built — the claim recital's `S0.segQc` check (`app/src/claim_checks.jl`).

# Agentic-J audit (2026-12-16)

[Agentic-J](https://github.com/MMV-Lab/Agentic-J) (MMV Lab / ISAS, Jianxu Chen; paper
[arXiv 2606.02080](https://arxiv.org/abs/2606.02080)) is an LLM agent that drives Fiji in a container:
it plans, writes and runs Groovy macros, installs plugins, and an optional QA reporter and vision
judge check the result. Read at commit `9f56d5a` (2026-12-09). Procedure:
[`EXTERNAL_AUDITS.md`](../ai-assist/EXTERNAL_AUDITS.md).

**Verdict: ideas.** One idea worth building (1 below); Cecelia is ahead on the statistical unit.

## Triage

| | |
|---|---|
| Mode | **Probe.** It makes the opposite assumption from ours on the statistical unit (the paper's case study treats single parasites as the unit; [`RECITAL_PRIOR_ART.md`](../todo/RECITAL_PRIOR_ART.md) row 5) |
| Fit | Whatever Fiji does: 3D ImageJ Suite, TrackMate, Cellpose/StarDist/micro-sam. Calibration read from ImageJ metadata. It is a general agent, not an immunology tool |
| Licence | Apache-2.0: compatible, so code could be lifted |
| Maturity | 759 commits since 2026-01-08, about 10 authors, one lab. **No test files** (`find -name 'test_*.py'` → 0), no CI workflows. About 25k lines of Python in `src/imagentj/`. Tuned against its own benchmark runs; the paper's repeatability study isn't done yet |
| Overlap | Cecelia's agent surface (observer MCP, `run_task`, the claim recital in `app/src/claim_checks.jl`, provenance stamps) covers the same ground. It works on Cecelia's record, not on Fiji macros |

**Step 2 not run.** A head-to-head run needs Docker and an OpenAI or OpenRouter key, and there is
neither on this machine. That caps the verdict at *ideas*.

## Peer comparison

One `pixi run peer-audit` run (clean room). Question: *how does an agent analysis run become a
reportable result: what is recorded about the run, and what is checked (statistical unit, reporting
completeness, robustness of the claim) before a number reaches the report a biologist reads?*

Their framing, checked against their code:
- **The bytes on disk are the ground truth.** `summarize_deliverables`
  (`src/imagentj/tools/analyst_tools.py:267`) is deterministic. It reads the output files and flags:
  zero-object files, masks that were never labelled, the same count in every file, a glob that mixed
  file kinds, a batch that stopped early, inputs copied into the output, and a count more than 10x
  off a number the user stated.
- **Nothing checked is not a pass.** With nothing to compare against it returns INCOMPLETE.
- **The agent's own ledger is a diary, not evidence.** The QA prompt says "DO NOT trust the state
  ledger's reported counts" (`prompts.py:179-184`), after a run whose ledger said 71,768 objects
  while the files held 681.
- **Reporting completeness** uses the Schmied et al. checklists (`prompts.py:187-260`), scored by an
  LLM. QA is off by default in interactive sessions (`agents.py:1140`).
- **The statistical unit is the agent's choice.** The two-group template defaults to
  `REPLICATE_COLUMN = "image"` and only warns without one
  (`skills/python/statistics/WORKFLOW_TWO_GROUP_STATS.py:38,109-112`). The QA checklist never checks
  it.

Its claims about Cecelia, checked:
- **Correct:** the recital's checks don't read measured values. The header says "No model, no
  significance tests" (`app/src/claim_checks.jl:3`), and the `data` category is "the measured values
  themselves, which no rule reads" (`:793`). The unit checks (`claim.no_unit`, images per unit, the
  minimum reachable p-value, `:665-690`) are real.
- **Overstated:** "a 3x diameter error gives a clean recital". Segmentation QC *does* read the
  values. `app/src/qc/segment.jl` flags an empty result, a median equivalent diameter over 2x off the
  given one, fragments, merges and unstable counts. Those bands are `info`, not calibrated yet
  (`segment.jl:36-40`). **But the recital never reads them.** No `read_qc`/seg-QC call in
  `claim_checks.jl`, only track QC (`:318`) and calibration (`:326`). Only the optional model review
  can see them, through `get_qc_metrics` (`api/src/claim_review.jl:20`). So a claim can pass the
  recital on images whose segmentation QC already says the size is wrong.
- **Already in Cecelia:** "nothing checked is not a pass". The recital returns `skipped` with a
  reason for each check it couldn't run (`claim_checks.jl:858-914`).

## Ideas, ranked

| # | Idea | Cost | Where |
|---|---|---|---|
| 1 | **The recital surfaces the segmentation QC findings of the images the claim runs on** (empty, diameter mismatch, fragmented, merged, unstable), as an S0 record finding that names the images. The values are already measured; only the read is missing | ~4 touchpoints: `claim_record_table` reads seg QC per image, a new S0 check, a copy line in `qc/text.jl`, a test | `app/src/claim_checks.jl`, `app/src/qc/text.jl` |
| 2 | An optional expected count per image, stated by the user, that QC compares against (their 10x rule). Only worth it if he states such numbers; no thresholds baked into tasks | ~5 | `app/src/qc/segment.jl`, a project setting |
| 3 | A watchdog for headless agent runs: the same tool with the same arguments N times in a row means a loop (`src/imagentj/agent_watchdog.py`, tier 0). Only if `guide-run` / `agent-eval` ever spin | ~3 | `scripts/agent_eval/` |

Not taken: the Schmied checklist audit (LLM-scored form, and our methods report reads the record
directly); the vision judge (advisory only, and we dropped VLM verdicts after CopilotJ); the state
ledger (Cecelia's record is the project on disk, which is their lesson already).

## Where Cecelia does better

The statistical unit. A claim must name its unit as image attributes or get `claim.no_unit`, several
images from one unit are flagged, and the recital states the smallest p an exact rank test could
reach with that many units (`claim_checks.jl:665-690`). In Agentic-J, 3 mice × 4 images per arm
becomes n = 12 vs 12 and QA passes it.

## Question for their author (his call to send; mark as written by Claude)

> Hi! I maintain Cecelia, and I like how `summarize_deliverables` refuses to call "nothing checked" a
> pass. On statistics: the unit is set inside the template (`REPLICATE_COLUMN = "image"`,
> `skills/python/statistics/WORKFLOW_TWO_GROUP_STATS.py:38`), and the QA checklist in
> `prompts.py:200-260` doesn't seem to check it. The ledger already records per-file notes such as
> the replicate (`state_ledger.py:797`). Have you thought about having the QA reporter compare the
> `unit_of_replication` in `Statistics_Results.csv` with those notes, e.g. flagging several images
> from one animal? Is that out on purpose (agents can't infer nesting reliably), or on the roadmap?

## Known-answer dataset that would settle both points

2 conditions × 3 mice × 4 images, 200 synthetic nuclei per image, a large per-mouse random effect
and no treatment effect. Plus arm B, the same images segmented with a 3x diameter, giving about 20
objects each. Expected:
- **Agentic-J:** n = 12 vs 12 on the unit arm, possibly "significant". FAIL "TOO FEW" on arm B.
- **Cecelia:** images-per-unit and minimum-p findings on the unit arm. Arm B gives a clean recital
  today, which idea 1 closes.

The synthetic-scenarios generator (`pixi run scenario-generate`) could produce it.
