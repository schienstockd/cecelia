> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. Current
> design for checking a claim against the record lives in
> [`docs/todo/IMAGE_ANALYSIS_RECITAL_PLAN.md`](../todo/IMAGE_ANALYSIS_RECITAL_PLAN.md).
>
> **Outcome:** the audit itself was not run; its aim, generating claims, was cut down into
> [`docs/todo/FIND_LEADS_PLAN.md`](../todo/FIND_LEADS_PLAN.md). State at archiving (2026-12-25, `origin/main` bebaa1c70); no
> `docs/todo/HYPOTHESIS_LOOP_VERDICT.md` exists. Read against main:
>
> 1. **There is no separate scope doc.** Scope is `README.md` → *Scope*; `FUTURE.md` is
>    `docs/FUTURE.md`, the list of non-goals.
> 2. **Much of the critic exists.** `check_claim` (`app/src/claim_checks.jl`) finds processing
>    differences, 2D/3D mixes and too few replicates by rule; one model turn reviews the claim
>    (`api/src/claim_review.jl`). In that plan's P2 baseline (one claim, plus a null version of it), a
>    plain prompt matched or beat the hand-run staged review on all but one finding.
> 3. **The hold-out runs into a floor.** The plan's P0 example has 4 mice, where a paired
>    per-mouse test cannot go below p = 0.125 (`claim_min_p_paired`); 2 held-out mice cannot go below 0.5.
> 4. **The data agent has parts, not a whole.** `check_claim` takes populations, a measure and
>    groups, not a free prediction; `run_scratch` can compute one. Nothing counts hypotheses tried
>    across a project; the Bonferroni correction covers one plot's brackets.

# HYPOTHESIS_LOOP_PROMPT

You are auditing a proposed feature for Cecelia. Read the repo (README, FUTURE.md, docs/todo, the agent canvas and Claude co-driving code) before answering. Do not implement anything.

## The proposal

A co-scientist-style, multi-agent loop that generates hypotheses from images already analysed in Cecelia (populations, tracks, behaviour clusters, spatial readouts). One agent converges on the obvious story, so the loop uses several:

1. **Generators (3-4, different framings):** mechanistic, artefact/confound, literature analogy, contrarian (assumes the obvious effect is wrong).
2. **Data agent:** tests each hypothesis's predictions against real Cecelia outputs using existing tools (gating, behaviour clustering, canvas). Reports: testable now, contradicted, needs new data.
3. **Literature agent:** novelty and prior evidence.
4. **Critic:** alternative explanations (drift, segmentation bias, tracking error, batch, animal-level pseudoreplication).
5. **Tournament:** pairwise (Elo-style) ranking on novelty, testability, survival against critic and data agent.
6. **Evolver:** merges and mutates top candidates, then loops.
7. **Meta-reviewer:** feeds recurring critiques back into generator prompts.

Design rules under test:
- **Hold-out split:** generate on a subset of movies/animals, test on the rest.
- **Rank by falsifiability, not plausibility:** the data agent's verdict is weighted heavily over LLM-judge taste.

Outputs are leads for experiments, never findings.

## Questions to answer

1. **Scope fit:** does this serve Cecelia's actual focus (see the scope doc), or is it drift toward a general discovery tool?
2. **Value over one good agent:** what does the multi-agent structure buy versus a single Opus pass with a strong prompt plus the data agent? Which roles are worth their cost and which are theatre?
3. **Data agent feasibility:** can Cecelia's current tooling run hypothesis predictions as concrete, automatic checks? What is missing?
4. **Statistical validity:** is the hold-out workable at realistic sample sizes (few animals, few movies)? What stops the loop from p-hacking itself across many hypotheses (multiple testing, garden of forking paths)?
5. **Failure modes:** plausible-sounding but untestable output, circular validation, critic that rubber-stamps, cost and run time, reviewers reading hypotheses as findings.
6. **Prior art:** Google Co-Scientist, others. What is genuinely different here, and is it enough?
7. **Cheapest test:** the smallest version that would show whether this is worth building (e.g. one manual round on an existing dataset).
8. **Cost to build and maintain** against the other open items in docs/todo.

## Required output

Start the document with the verdict, before any reasoning:

**VERDICT: GO AHEAD** or **VERDICT: REJECT**

No "conditional", "maybe" or "it depends". If you would go ahead only in reduced form, the verdict is GO AHEAD and the reduced form is the scope. If the idea fails on scope, validity or cost, the verdict is REJECT.

Then:
1. **Reasons (max 5)**, ordered by weight, each pointing at evidence in the repo or a concrete argument.
2. **Strongest argument against your verdict**, and why it does not win.
3. If GO AHEAD: minimal scope, first milestone, what would make you stop.
4. If REJECT: what, if anything, to salvage (and where it already exists in Cecelia).
5. **Confidence** (low/medium/high) and the one fact that would flip the verdict.

Write to `docs/todo/HYPOTHESIS_LOOP_VERDICT.md`. Keep it under two pages. No filler.
