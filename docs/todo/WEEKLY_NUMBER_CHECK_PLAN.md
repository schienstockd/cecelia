# Weekly number check — one result a week, checked by a person

**Status:** **parked** (2026-12-23), decisions proposed. Nothing built. P1 is a pilot of six
checks by hand, with no new code.
From the No AI Slop audit ([`EXTERNAL_AUDITS.md`](../ai-assist/EXTERNAL_AUDITS.md) → *Registry*).

## Goal

Once a week the maintainer looks at one number that a merged change moved, on a real image, and says
whether the new value is right. The answer is kept in their own words. Second, keep the process
tooling from outgrowing the product (Decision 6).

## Why now

Measured 2026-12-23 on `origin/main` at `417001a63`, over the 30 days before it:

- **No human check of a changed number is on record.** 236 of 608 merged PRs touched a result path
  ([`RESULT_REVIEW.md`](../ai-assist/RESULT_REVIEW.md) → *Result paths*). Of 40 drawn at random, 19
  could change a number, a cell set or a unit (one agent's reading). None of the 19 records a person checking
  the numbers. #2469 asked for one and has no recorded answer. **Unrecorded is not undone:** the
  maintainer checks work live. A recorder exists (**Looks right** on a module page stamps the run,
  `set_hand_check!`), but it is off by default (`recordHandChecks`) and the lab run logs hold no stamps.
- **Result review is an agent.** In that time it ran 727 rounds on 249 branches and logged 191
  reproduced findings on 90 of them, so it earns its cost. It can still share a blind spot with the agent that wrote the code.
- **Process tooling grew fastest:** +59% in lines, against +13% for backend and frontend together,
  +33% for tests and about a quarter for docs. Process tooling here means `scripts/`, `.claude/`, `.githooks/`,
  `.github/` and `python/cecelia/effectiveness/`, without their tests and docs.

**Checked, not a gap:** whether each change traces to a request. Matched by branch to the request
store, all 236 do: 181 to a typed prompt, 55 to a judge finding.

## What exists, and what it doesn't cover

| Piece | Covers | Leaves open |
|---|---|---|
| Result review | An agent tries to reproduce a wrong result before commit | No person |
| [`FEATURE_MATURITY_PLAN.md`](FEATURE_MATURITY_PLAN.md) `checkedBy` | Who checked a feature by hand, when, on what data | Per feature, not per change |
| The **Looks right** stamp (`handChecked`, FEATURE_MATURITY_PLAN → *Hand checks*) | A person's OK on one run, read by the release sweep | Off by default; no *wrong*, no comparison, no words |
| [`VALIDATION_RECORD_PLAN.md`](VALIDATION_RECORD_PLAN.md) Decision 3 | A committed entry per hand-run evaluation | Its Decision 6: it records checks and adds none |
| `pixi run judge-review` | The maintainer's answers on bugs | Only findings, never a change nobody flagged |

## Decisions (2026-12-23, proposed; locked when the maintainer accepts)

1. **One a week, at most 10 minutes.** The maintainer's time is the scarce part, and the agent does
   the preparation. A week with no result change is skipped, not filled.
2. **Pick by consequence.** From the week's merged PRs that touch a result path and move a value on
   re-run, take the one whose error would reach a conclusion with the least chance of being noticed.
   The entry gives the reason in one line. This is not a random sample, so it gives no error rate.
3. **Two values, unlabelled.** The image or plot comes with values A and B and the unit, in random
   order, and the question is which is right. Which one is the merged code, and the PR's reasoning,
   come only after the answer: "after" on a label says "this one was merged".
4. **Four answers: A, B, neither, can't tell**, plus a sentence in the maintainer's words, quoted and
   never paraphrased. *Can't tell* is a result: that number needs a better display or a known answer.
5. **It is kept as a validation entry**, `docs/validation/runs/<date>-number-check-<name>.md`, in
   that folder's format, with lab project and image ids withheld as its README says. On a
   real check, picking the old value or *neither* is also filed with `pixi run agent-found`. The **Looks right** stamp stays
   what it is, an OK on a run in the maintainer's own project. A check runs on a project copy, so it
   doesn't stamp; `CheckedBy` could point to the entry once VALIDATION_RECORD Decision 3 adds that field.
6. **New process tooling or a new process doc replaces one, or names the bug it would have caught.**
   Said in one line in its PR. No lint enforces it, since that would be more tooling. Tests are
   exempt: their growth is not evidence of waste. Once accepted, it goes in
   [`GOVERNANCE_INDEX.md`](../ai-assist/GOVERNANCE_INDEX.md) → *Adding or retiring a doc*, whatever
   happens to the pilot.

## Phases

- **P1: pilot, six checks, by hand.** Four are real changes. Two are controls with a known
  wrong value: a fixed bug the maintainer hasn't seen on that image, or a planted shift about the size
  of the real changes. The maintainer knows two controls are coming, not which. After each answer the
  session asks "did you recognise this?", and a recognised control is replaced. Real changes are limited to ones a task re-run shows, since gating and viewer code has no
  step to re-run. The session runs the step at the merge's parent and at the merge, on a copy of the
  image's project, never the original, and writes the entry. Note the minutes each check took.
- **P2: a card in `judge-review`, prepared by a weekly step in the nightly window. Only if P1 passes and one of its real
  checks found the merged value wrong** (the old value picked, or *neither*) **and the error was then
  confirmed in the code.** That is the bug Decision 6 asks new tooling to name. Without one, the
  check stays by hand.
- **Separate, any time:** the maintainer can turn on `recordHandChecks`, so live checks leave a stamp.
  No code needed.

## Pass and kill criteria (after six checks)

- **Pass:** both controls answered correctly, at most one *can't tell* among the four real checks, and
  at most one check over 10 minutes. Guessing gets both controls right one time in four at best, so a
  pass says the check is worth continuing, not that it is proven.
- **Kill:** a control answered with the wrong value, or two or more *can't tell* among the real checks.
  The numbers can't be judged this way, and the effort belongs in known-answer tests
  ([`QC_CORRECTNESS_PLAN.md`](QC_CORRECTNESS_PLAN.md)).
- **Anything else:** it stays by hand, P2 is not built, and the maintainer decides whether to go on.
- **Finding no wrong merged value is not evidence that errors are rare.** Four real checks can't show that.

## Not in this plan

- Scoring the project against the manifesto. It has no rubric.
- Longer human reviews of every change. That spends the time the maintainer is trying to get back.
- Cutting tests by line count.

## Open for the maintainer

- Accept Decision 6 as a standing rule, or try it during the pilot first?
