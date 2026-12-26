# Methods audit · `behaviour.hmm_transitions` · 2026-12-25

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P2.
**Code:** audited at `38ada7a9a` (origin/main); the hashes below are of the PR that adds this entry.
**Verdict:** the sentence said transitions "were counted per track". The step counts nothing: it labels each cell
with the change from the cell before it, and plots count later. It also didn't name the state columns, or say
what happens at gaps. Rewritten from the code. The *Include start* tip was wrong twice. No result changes.
The states themselves: [`hmm_states`](2026-12-25-methods-audit-hmm-states.md). Below Methods resolution:
[`docs/TRACKING.md`](../../TRACKING.md) → *HMM states and transitions*.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

```methods-audit
task: behaviour.hmm_transitions
a530af5dd51a  app/src/tasks/behaviour/hmm_transitions.json#methodsText
e9f55c8eeed1  app/src/tasks/behaviour/hmm_transitions.json#purpose
67b047a65f51  app/src/tasks/behaviour/hmm_transitions.json#useWhen
677c33f1d17e  app/src/tasks/behaviour/hmm_transitions.json#notWhen
4f53cda18c2b  app/src/tasks/behaviour/hmm_transitions.json#citations
ee117f120d46  app/src/tasks/behaviour/hmm_transitions.json#params.label
a38292aba686  app/src/tasks/behaviour/hmm_transitions.json#params.default
07b390e0c7e1  app/src/tasks/behaviour/hmm_transitions.json#params.tip
027cc298959a  app/src/tasks/behaviour/hmm_transitions.jl:parse_hmm_transitions_params
ccf9eddd468b  app/src/tasks/behaviour/hmm_transitions.jl:_run_task
96bc30bc28f3  app/src/tasks/behaviour/hmm_states.jl:_hmm_temporal
66ecd02bc043  app/src/behaviour/hmm.jl:_normalise_state_col
f8fef0c720b9  app/src/behaviour/hmm.jl:hmm_transitions
f451833a1103  app/src/qc.jl:hmm_transitions_qc_findings
```

## Claims

`hmm` = `app/src/behaviour/hmm.jl`; *new test* = *HMM states and transitions do what the Methods sentence says* in
`tracking_hmm.jl`.

| # | Claim or behaviour | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | Transitions "were counted per track" | `hmm` `hmm_transitions` writes `<previous>_<current>` on each cell | **drift** | text rewritten; **new test** |
| 2 | `purpose`: each cell's change of state along its track | same | match | `harness_behaviour.jl` (planted switch frames) |
| 3 | Several state columns combine into a hybrid state (tip, `useWhen`) | `hmm_transitions` joins them with a dot | match; now in the text | *HMM entry guards + transition state normalisation* |
| 4 | *Include start* tip: "the first in-track transition (from the track start)" | also written on the first cell after a cell without a state, and never with *Self transitions* off | **drift** | tip corrected; **new test** |
| 5 | *Self transitions* tip, default on | `include_self` | match; now in the text | *HMM states + transitions* |
| 6 | Defaults, `notWhen`, QC `hmm.no_transitions` | `parse_hmm_transitions_params`, `hmm_transitions_qc_findings` | match | `typed_params.jl` |
| 7 | No transition into or out of a cell without a state | `hmm_transitions` | unstated → text | **new test** |
| 8 | A missing frame between two cells with a state is one step, as long as any other | `hmm_transitions` reads the previous row, not the previous frame | unstated → text | **new test** |

With turning angle in the model, the default, row 8 doesn't arise: the first two cells after a missing frame have
no angle, so no state, and the chain breaks there (row 7). It does arise with speed alone.

**Counts.** 6 claims: 4 match, 2 drift. Unstated → text: 2. Filed: 0.

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | Nothing is counted | audit | **held** — row 1 |
| H2 | *Include start* covers breaks and needs self transitions | audit | **held** — test; row 4 |
| H3 | At the defaults, transitions are recorded across a missing frame | audit | **dropped** — not with turning angle; row 8 holds for models without it |
