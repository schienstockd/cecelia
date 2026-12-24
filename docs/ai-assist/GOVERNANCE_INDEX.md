# Governance index — process docs, one grep point

**What this is.** A single-page index of the docs that govern *how* the codebase is developed, reviewed, and measured — not the docs that describe *what* the code does. Sits alongside [`INVENTORY.md`](../../INVENTORY.md) (which indexes code components) so that a fresh session has one place to look for process rules before writing anything new about them.

**Ownership.** Accepted-to-drift-slowly. Not a person, not a CI gate. The [`.claude/hooks/check_commit_recital.py`](../../.claude/hooks/check_commit_recital.py) hook may later grep touched paths against the *Doc* column here and warn once at reservations time if a governance doc changed without this index being touched; until that hook lands, staleness is caught only by whoever next audits the layer. (The citation-currency check that was meant to cover it was retired 2026-09-30 — [`../todo/GOVERNANCE_LAYER_AUDIT_PLAN.md`](../todo/GOVERNANCE_LAYER_AUDIT_PLAN.md) Item 4.) Dangling paths in this doc still fail CI (`test_doc_pointer_convention.py`).

**Scope.** Active governance docs only. Frozen archive prompts and audits live under [`../archive/`](../archive/) and are not indexed here (they are frozen by policy — [`../archive/governance_layer_audit.md`](../archive/governance_layer_audit.md) is the most recent audit output, [`../archive/drift_prevention_mechanism_audit.md`](../archive/drift_prevention_mechanism_audit.md) the prior).

## Docs

| Doc | What it governs | Stated revisit trigger |
|---|---|---|
| [`INVENTORY.md`](../../INVENTORY.md) | Index of `docs/inventory/*.md` — canonical code components. Grep before building anything new. | (none stated); implicit — refresh when parent audit finds it stale |
| [`../MAINTAINABILITY.md`](../MAINTAINABILITY.md) | Three structural rules (typed boundaries, source-side workarounds, ordering) + the typed-task-params ratchet | (none stated); grows when a new structural rule earns a ratchet |
| [`EXTERNAL_AUDITS.md`](EXTERNAL_AUDITS.md) | How an external tool, repo or paper-method is audited (Pull, Probe, or a Position comparison of the whole chain; triage, measure-don't-read, four verdicts) + the registry of every one looked at | An audit repeated because the registry missed it; a verdict of "adopt" made without a same-data run |
| [`DRIFT_DETECTION_PRIOR_ART.md`](DRIFT_DETECTION_PRIOR_ART.md) | Prior-art scope search: what we borrowed from drift-analyzer / Revieko / Conclave / AgentSync and what we didn't | Revisit when a new open-source drift tool crosses the threshold |
| [`../todo/DRIFT_PREVENTION_ASSESSMENT.md`](../todo/DRIFT_PREVENTION_ASSESSMENT.md) | Decision record: general prevention harness declined; four scoped fixes shipped instead | Second case-F bug; PR-trail drift rate > 2/month for 2 consecutive months; user-visual-catch lag; `INVENTORY.md` becomes causal; area-specific repeating pattern |
| [`../todo/FANOUT_AUDIT_PLAN.md`](../todo/FANOUT_AUDIT_PLAN.md) | Case-F reviewer — plan + locked decisions | a sibling the reviewer missed surfaces later as a judge bug; leading indicator = `Fanout audit:` heading missing on non-trivial commits |
| [`FANOUT_AUDIT.md`](FANOUT_AUDIT.md) | Live prompt + mechanism note for the fanout reviewer | Inherits from `FANOUT_AUDIT_PLAN` |
| [`../todo/CONVENTION_CHECK_PLAN.md`](../todo/CONVENTION_CHECK_PLAN.md) | Anti-duplication reviewer — plan + locked decisions | Combined pre-commit latency > 90 s pain floor; FP rate low enough to flip advisory→hard-required |
| [`CONVENTION_CHECK.md`](CONVENTION_CHECK.md) | Live prompt + mechanism note for the convention reviewer | Inherits from `CONVENTION_CHECK_PLAN` |
| [`../todo/RESULT_REVIEW_PLAN.md`](../todo/RESULT_REVIEW_PLAN.md) | Silent-wrong-result reviewer — backtest, decisions, phased build | A result bug the judge or a user finds in a diff the review ran on, with no `reproduced`/`inferred` finding near it |
| [`RESULT_REVIEW.md`](RESULT_REVIEW.md) | Live prompt, mechanism note and result-path list for the result reviewer | A result bug landing in a file the `result-paths` block doesn't match; `result_review_run` rows that are almost all `no_result_paths` |
| [`PLAN_REVIEW.md`](PLAN_REVIEW.md) | Live prompt and mechanism note for the plan reviewer: a parked plan's claims, overlaps and design checked by a fresh session | A plan built and found to rest on a wrong claim, a duplicate or a broken criterion the review ran on and missed; `plan_review` findings mostly tagged `false_positive` |
| [`../todo/MAINTAINABILITY_ENFORCEMENT_PLAN.md`](../todo/MAINTAINABILITY_ENFORCEMENT_PLAN.md) | Plan + replay record for enforcing `MAINTAINABILITY.md` — convention-check type shapes + `[wrong home]` marker + mechanical lint (`maintainability_lint.py`) | `[wrong home]` false-positive rate in the outcome tags; revisit the deferred docstring check after a few weeks of them |
| [`../todo/FINDINGS_EMISSION_PLAN.md`](../todo/FINDINGS_EMISSION_PLAN.md) | Per-finding-outcome-tag rows + slug-pairing design | Revisit when slug scheme breaks or outcome vocab needs a new entry |
| [`../todo/EFFECTIVENESS_LOG_PLAN.md`](../todo/EFFECTIVENESS_LOG_PLAN.md) | Effectiveness log design + rollup cadence | Public rendering cadence is the maintainer's call; revisit if rendered rollup goes months stale |
| [`EFFECTIVENESS_METHODOLOGY.md`](EFFECTIVENESS_METHODOLOGY.md) | Schema, event taxonomy, sample method, honest ceiling on what the log can and cannot show | Revisit when a new event type ships |
| [`EFFECTIVENESS.md`](EFFECTIVENESS.md) | Rendered rollup (auto-generated by `pixi run audit-rollup`) | Regenerated on demand, not manually |
| [`AGENT_RECORD.md`](AGENT_RECORD.md) | The public charts of the agents' pre-commit reviews (week by area, weekly chart), linked from the README: what they count, their limits, what is published | Revisit once the reviewer prompts stop changing week to week — a trend line may become honest then |
| [`WEEKLY_JUDGE.md`](WEEKLY_JUDGE.md) | The judge: GitHub issues as the one list of wrong results and defects someone hit, each verified once and fixed by the nights; and the weekly pass that turns rules broken across sessions into `tighten` / `ratchet` proposals | Open wrong-result issues growing for a month; a record with no proposal for months; a `tighten` proposal that recurs after the rule was tightened |

## Adding or retiring a doc

- **New governance doc:** add a row here in the same commit. If the new doc doesn't fit an existing column (e.g., it's a decision record without a revisit trigger), state "(none stated)" explicitly.
- **Retiring a doc:** move it to `docs/archive/` with the ARCHIVED banner, remove its row here, and leave a one-line note in the audit doc that ran the retirement.
- **Renaming a doc:** update the row's link. If the doc is cited elsewhere (grep `docs/` + `CLAUDE.md` + `INVENTORY.md` for the old path), fix those citations in the same commit.
