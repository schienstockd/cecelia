> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. Current
> design lives in `docs/<AREA>.md` and `docs/todo/*_PLAN.md`.
>
> **State at archiving (2026-12-26):** go ahead, reduced, and built: [`../todo/FIND_LEADS_GAPS_PLAN.md`](../todo/FIND_LEADS_GAPS_PLAN.md). "Nothing built" was already
> out of date: the engine is in PR #3451 and the two turns are being built on `feat/find-leads-turns`.

# Follow-up: gap reporting in Find leads

## Context
The plan "Find leads: let Claude look for claims in a set" (branch `docs/hypothesis-loop-archive`, nothing built) gives the model one tool, `compare`. Ideas it cannot express (time lags, pairs of tracks) are lost silently.

## Idea
While finding leads, record what could not be tested, so we can see where the framework falls short.

## Task
Check the idea against the plan and the code, then give a verdict: **go ahead**, **go ahead reduced** or **reject**. Unless rejected, edit the plan. No code.

## Proposal to challenge
Two sources, kept apart:
- **Code-logged:** `compare` refusals, checks that could not run, unknown measures, too few replicates.
- **Model-reported:** a `report_gap` tool with the question, the contrast and what is missing (measure, contrast type, check or data). Both turns can call it.

Rules:
- A gap is not a lead: no numbers, no claim button, outside the cap of five and Holm's count.
- Worded as an untested question, never as an observation.
- Kept in the ledger, shown collapsed as "Couldn't test".
- An empty list does not mean there are no gaps.

## Answer these
1. Is code logging alone enough? What does `report_gap` add?
2. How do we stop a gap reading as a finding, or carrying a claim into the claim box?
3. Does offering `report_gap` make the model give up on `compare` too early?
4. Do later runs read earlier gaps? Avoid repeats without steering what gets explored.
5. How are gaps grouped across runs and datasets without another model pass?
6. Which phase does this belong in? It must not delay the P1 engine or the deciding test.
7. Should the deciding test record gaps (not scored)?

## Output
- Verdict, with reasons in a few lines.
- Plan diff: Decisions, Architecture, Phases, test.
- Anything in the proposal that the code contradicts.
