# Methods audit · `behaviour.hmm` · 2026-12-25

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P2.
**Code:** audited at `38ada7a9a` (origin/main); the hashes below are of the PR that adds this entry.
**Verdict:** the composite runs [`hmm_states`](2026-12-25-methods-audit-hmm-states.md), then
[`hmm_transitions`](2026-12-25-methods-audit-hmm-transitions.md) on the column the first one wrote. Its sentence
had the same drift ("counted per track") and is now the two steps' text joined. The claims are in those entries;
this one records what the composite adds.

**Re-read 2027-01-01**, when #3395 was fixed: the fitting sentence changed as in the `hmm_states` entry.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

```methods-audit
task: behaviour.hmm
e0e4b225c999  app/src/tasks/behaviour/hmm.json#methodsText
cc4caa5dbf4f  app/src/tasks/behaviour/hmm.json#purpose
a99b1cf7952f  app/src/tasks/behaviour/hmm.json#useWhen
1ee7b6723d31  app/src/tasks/behaviour/hmm.json#notWhen
4f53cda18c2b  app/src/tasks/behaviour/hmm.json#citations
3a80efad5e01  app/src/tasks/behaviour/hmm.json#composite
6394777dae54  app/src/tasks/behaviour/hmm_states.json#methodsText
a530af5dd51a  app/src/tasks/behaviour/hmm_transitions.json#methodsText
de4d6ae6d756  app/src/tasks/task/composite.jl:_run_task
```

## Claims

| # | Claim | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | States, then transitions, over all selected images (`purpose`, label) | `composite.jl` `_run_task`, set form, passes `stateColumn` on as `hmmStates` | match | `harness_behaviour.jl` |
| 2 | State transitions "were counted per track" | see the transitions entry, row 1 | **drift** | text rewritten; *Methods report — HMM states and transitions state what each setting ran* checks it against the steps' texts |
| 3 | No citations of its own | the report adds the steps' (`task_citations`) | match | — |

**Counts.** 3 claims: 2 match, 1 drift (the transitions entry's, repeated).

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | "Counted" is wrong here too | audit | **held** — row 2 |
| H2 | A composite run cites nothing, its list being empty | audit | **dropped** — row 3 |
