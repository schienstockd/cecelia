"""Append-only jsonl event log for AI-assist effectiveness measurement.

The row shape (schema_version 1):

    {
      "schema_version": 1,
      "ts": "2026-09-26T14:22:11Z",  # ISO-8601 UTC
      "event": "fanout_audit_finding",
      "session": "<claude-code-session-id>",
      "source": "live" | "retrospective_<tag>",
      "pr": "#1240" | null,
      "commit": "<full 40-hex SHA>" | null,
      "branch": "feat/foo" | null,   # captured so the rollup can resolve `pr` later
      "payload": { ... }             # event-specific
    }

`branch` fills the "findings land pre-commit, PR opens later" gap: `pr` is usually null when
the row is written (no PR exists yet); `branch` is always knowable and lets the rollup do a
one-time `gh pr list --head <branch> --state all` lookup to backfill `pr` at render time. See
`docs/todo/EFFECTIVENESS_LOG_PLAN.md` → *Row shape*.

Event type + outcome vocabulary are CLOSED lists (`EVENT_TYPES`, `OUTCOME_VOCABULARY`). An
unknown value raises rather than silently mis-classifying — a mis-spelled event type would
skew every aggregate downstream and never be noticed.

Payload shape is deliberately unvalidated: nailing every field's type at v1 forces a schema
bump for every prompt tweak, and the rollup script's job includes gracefully skipping fields
it doesn't recognise anyway.
"""

from __future__ import annotations

import datetime as _dt
import json
import os
import pathlib
import re
import threading
import typing as _t

SCHEMA_VERSION = 1

#: The full closed event taxonomy from docs/todo/EFFECTIVENESS_LOG_PLAN.md §Event taxonomy.
#: `_finding_resolved` variants added by FINDINGS_EMISSION_PLAN.md P3 — written by the commit
#: hook when the author quotes a slug in a `[slug: outcome]` pair. Rollup joins them to the
#: matching `_finding` row via the slug.
EVENT_TYPES = frozenset({
    "fanout_audit_run",
    "fanout_audit_finding",
    "fanout_audit_finding_resolved",
    #: Advisory findings (`plausible` / `potential duplicate`), logged so the console shows them. A
    #: `plausible` one carries a slug and `tag_required`: the commit hook asks for its tag (`needs_tag`).
    #: Rows from before that field never had to be tagged.
    "fanout_audit_advisory",
    "convention_check_run",
    "convention_check_finding",
    "convention_check_finding_resolved",
    "convention_check_advisory",
    #: Result review — the third recital reviewer, for silent wrong results
    #: (`docs/ai-assist/RESULT_REVIEW.md`). `_run` carries `escape_valve` (`no_result_paths` /
    #: `unchanged_diff`) when it didn't spawn, else tokens/cost/models plus `paths` and `repro_dir`.
    #: `_finding` = a `reproduced` bullet (outcome tag required); `_advisory` = `inferred` (tag
    #: required, as `plausible`) or `display` (listed only).
    "result_review_run",
    "result_review_finding",
    "result_review_finding_resolved",
    "result_review_advisory",
    #: A commit changed a committed result-review repro (a file carrying `RESULT-REVIEW: <slug>`) under
    #: a `false_positive` tag (the commit hook's gate 4). Payload: `slug`, `file`, `reason`. The nightly
    #: verify checks whether its wrong result is back (`agent_found.edited_repros`).
    "result_review_test_edited",
    #: Plan review — the fourth recital reviewer, for parked plans (`docs/ai-assist/PLAN_REVIEW.md`).
    #: `_run` carries `escape_valve` (`no_plan` / `unchanged_diff`) when it didn't spawn, else
    #: tokens/cost/models plus `plans`. `_finding` = a `wrong claim` / `already exists` / `design flaw`
    #: bullet (outcome tag required); `_advisory` = `scope` / `answered` / `unverified` (listed only).
    "plan_review_run",
    "plan_review_finding",
    "plan_review_finding_resolved",
    "plan_review_advisory",
    #: Test value check — mechanical recital step (`test_value.py`, TEST_VALUE_PLAN.md → P4): the
    #: change's added tests run on the code before it (`passes on base`), mutants on its changed
    #: result lines (`untested`), and a `fix/*` rendering change with no browser test (`no browser
    #: test`). `_run` payload: `on_base` ({"py"|"jl"|"fe": failed}, `unjudged`), `mutated` (per file:
    #: results, survived, note), `no_browser_test`, `findings`, `duration_s`, `errors`. `_finding` = one
    #: bullet (outcome tag required). Answered at the commit; read afterwards
    #: only by the P4 review.
    "test_value_run",
    "test_value_finding",
    "test_value_finding_resolved",
    "ratchet_hit",
    "human_override",
    "retrospective_miss",
    "plan_logged",
    "prompt_logged",
    #: Weekly rollup of human-attention events (findings the user tagged, audit prompts
    #: authored, PRs needing manual resolution). Reserved by governance-layer audit Item 2;
    #: no emitter yet — target: post-2026-10-24 when four weeks of _finding_resolved data
    #: have accumulated and the burden trend becomes readable.
    "attention_tick",
    #: Inventory check — mechanical (not a reviewer subagent) third recital step: warns when
    #: the staged diff adds a shared file no `docs/inventory/*.md` names, or a route missing
    #: from `docs/API.md`. Payload: `new_shared_files`, `new_routes`, `warnings_emitted`,
    #: `files` + `routes` (what was warned), `duration_s`. See
    #: `python/cecelia/effectiveness/inventory_coverage.py`.
    "inventory_coverage_run",
    #: A platform error an unattended agent run hit — a tool error or a backend error in the run's
    #: window (`scripts/agent_eval/run_findings.py`). The nightly intake files them as issues, one per
    #: `key` (`agent_found.file_logged`). Payload: `key` ("run-" + 10 hex), `tool`, `error`, `desc`, `run` (the run's directory
    #: name), and `file` / `line` only when a backend stacktrace names repo code. Row `commit` = the
    #: SHA the run's app was on, `branch` null. A `kind: "repeat"` row (key "rep-" + 10 hex, plus
    #: `runs` and `template`) is such a misuse (below) hit in 2+ separate runs. A `kind: "review"` row
    #: (key "rev-" + 10 hex, `scripts/judge/run_reviews.py`, logged by the intake) is a person's
    #: `bad` verdict with cause `guide` / `platform` on a run record's section: `cause`, `note`,
    #: `guide`, `project`, `entry`, `section`, `run`; `tool` / `file` / `line` null.
    "agent_run_finding",
    #: A 4xx the API answered with a reason, or a tool's refusal naming the valid options, in an
    #: agent run: the agent's own input, so not a finding — an observation the emitter counts per
    #: `key` across runs to raise the repeats above. The judge never reads it. Payload: `key`, `tool`, `status`, `template`, `error`, `run`.
    "agent_run_misuse",
    #: An issue an agent filed for a defect it saw and didn't fix (`scripts/judge/agent_found.py`),
    #: logged by the intake that made it a bug, until 2026-12-24 (old rows stay readable).
    #: Payload: `key` ("issue-<n>"), `number`, `title`, `file`, `line`, `desc`, `origin`, `owner_only`.
    "agent_found_issue",
    #: A row of this log that became an issue, or was seen again (`agent_found.file_logged`). Payload:
    #: `key`, `row_ts` (the row's), `number`, `runs`, `reopened`. Also an edited repro verify answered (`settle_repro`):
    #: `number` null when its wrong result isn't back, and `verify`, the answer.
    "issue_filed",
    #: The full finding behind an agent-found issue, whose text is at most 60 words (`agent_found.keep_evidence`);
    #: verify and the fix session read it (`backlog.load`). Payload: `number`, `text`.
    "issue_evidence",
    #: A night fix's finding checked on the commit before the fix (`scripts/judge/older.py`). Payload: `slug`, `file`,
    #: `line`, `marker`, `desc`, `older` (shown to predate the fix), `how`, `command`, `output`, `base`; `why` when it
    #: isn't. A second row of an older one says where it went: `issue`, or `dropped` with the reason.
    "base_check",
    #: Maintainability lint — mechanical fourth recital step: warns when the staged diff pushes a
    #: task file past 200 lines or adds incident history to a source comment. Payload:
    #: `files_checked`, `warnings_emitted`, `findings` (check / path / line / detail),
    #: `duration_s`. See `python/cecelia/effectiveness/maintainability_lint.py`.
    "maintainability_lint_run",
    #: Changelog check — mechanical recital step: warns when the staged diff changes a task default
    #: and neither the diff nor the branch touched CHANGELOG.md. Payload: `defaults_changed`,
    #: `warnings_emitted`, `changelog_noted`, `findings` (path / line / old / new / key),
    #: `duration_s`. See `python/cecelia/effectiveness/changelog_check.py`.
    "changelog_check_run",
    #: Licence check — mechanical recital step: when the staged diff touches a lockfile, lists the new
    #: or relicensed packages whose licence isn't plainly GPL-3+ compatible. Payload: `lockfiles`,
    #: `packages_checked`, `warnings_emitted`, `findings` (path / name / kind / version / licence /
    #: verdict), `duration_s`. See `python/cecelia/effectiveness/licence_check.py`.
    "licence_check_run",
    #: Methods audit check — mechanical recital step: names the methods audits whose hashed input the
    #: staged diff changes. Payload: `audits_checked`, `warnings_emitted`, `findings` (task / path /
    #: refs), `duration_s`. See `python/cecelia/effectiveness/methods_audit_check.py`.
    "methods_audit_check_run",
    #: Retired 2026-09-30 (replaced by `inventory_coverage_run`); no emitter. Kept so the rows
    #: already in the log stay valid members of the closed taxonomy.
    "citation_currency_run",
    #: Retired with the CLAUDE.md compliance eval (the weekly judge replaced it); no
    #: emitter. Kept so the rows already in the log stay valid members of the closed taxonomy.
    "claude_md_eval_run",
    "claude_md_eval_pass",
    "claude_md_eval_suite",
    "claude_md_eval_ablation",
})

#: A finding slug as recital's `_slug` writes it — the one grammar recital, the commit hook and the
#: maintainability lint's repro-marker check match on.
SLUG_PATTERN = r"(?:fanout|conv|result|tv|plan)-[0-9a-f]{8}"

#: The comment a committed result-review repro carries (`docs/ai-assist/RESULT_REVIEW.md`). The commit
#: hook guards a file by it; the maintainability lint flags a marker this won't match.
REPRO_MARKER = re.compile(rf"RESULT-REVIEW:\s*({SLUG_PATTERN})")

#: Closed outcome vocabulary from docs/todo/EFFECTIVENESS_LOG_PLAN.md §Outcome vocabulary.
#: Used on `fanout_audit_finding`, `convention_check_finding`, `ratchet_hit` payloads.
OUTCOME_VOCABULARY = frozenset({
    "fixed_pre_commit",
    "filed",
    "shipped_with_finding",
    "false_positive",
    "dropped_no_action",
})
#: Outcomes a new commit can't use (the hook refuses them); rows that carry one stay readable.
RETIRED_OUTCOMES = frozenset({"shipped_with_finding"})

#: Display order for outcomes in the rollup + live console — most-consequential first, with the
#: two pseudo-outcomes trailing. `unresolved` is a pending `_finding` with no matching
#: `_finding_resolved`; `no_outcome` is a pre-P2 legacy row that carried outcome inline. Both
#: sit last because a growing pile signals outcome-tag discipline slipping. Public because
#: two renderers (`rollup.py` markdown table, `console.py` cockpit header) walk it — a second
#: copy in either was the drift pattern convention-check catches.
OUTCOME_DISPLAY_ORDER: tuple[str, ...] = (
    "fixed_pre_commit",
    "filed",
    "shipped_with_finding",
    "false_positive",
    "dropped_no_action",
    "unresolved",
    "no_outcome",
)

_DEFAULT_LOG_PATH = "~/.cecelia-effectiveness/events.jsonl"


class LogPathError(RuntimeError):
    """Raised when the log directory can't be created or written to."""


class UnknownEventError(ValueError):
    """Raised when `event` is not in the closed `EVENT_TYPES` set."""


class UnknownOutcomeError(ValueError):
    """Raised when a payload's `outcome` field is not in `OUTCOME_VOCABULARY`."""


def is_errored_run(payload: dict) -> bool:
    """True when a `*_run` payload represents an errored reviewer, not a clean pass.

    Two shapes count as errored: `payload.error` is a non-empty string (recital.py's
    `_run_reviewer` sets it on timeout / non-zero exit), OR `payload.verdict == "error"`
    (used by `claude_md_eval_run` for the same signal in a different field). Both the
    per-row `format_event` verb and the header/rollup tallies MUST agree on this — a
    `verdict:"error"` run rendering as `ERR` in the stream but counted as a clean pass
    in the header was the drift this helper prevents.

    The test-value check has its own shape: a non-empty `errors` list (a sub-check raised) or a
    `mutation_timeout` (the mutation run was killed at its cap). Either one means its zero findings
    are not a clean pass.
    """
    err = payload.get("error")
    if isinstance(err, str) and err:
        return True
    if payload.get("errors") or payload.get("mutation_timeout"):
        return True
    return payload.get("verdict") == "error"


def default_log_path() -> pathlib.Path:
    """Log-file path — env var `CECELIA_EFFECTIVENESS_LOG` if set, else `~/.cecelia-effectiveness/events.jsonl`.

    Returns a `pathlib.Path`. The file may not exist yet; caller doesn't need to check.
    """
    raw = os.environ.get("CECELIA_EFFECTIVENESS_LOG") or _DEFAULT_LOG_PATH
    return pathlib.Path(raw).expanduser()


def _iso_now() -> str:
    return _dt.datetime.now(_dt.timezone.utc).replace(microsecond=0).isoformat().replace("+00:00", "Z")


#: One writer at a time within the process (`append_event`).
_APPEND_LOCK = threading.Lock()


def append_event(
    event: str,
    payload: _t.Mapping[str, _t.Any] | None = None,
    *,
    session: str | None = None,
    source: str = "live",
    pr: str | None = None,
    commit: str | None = None,
    branch: str | None = None,
    ts: str | None = None,
    log_path: pathlib.Path | None = None,
) -> dict:
    """Append one event to the jsonl log. Returns the row that was written.

    - `event` MUST be in `EVENT_TYPES` (raises `UnknownEventError` otherwise).
    - `payload['outcome']`, if present, MUST be in `OUTCOME_VOCABULARY`.
    - `ts` defaults to now-UTC in ISO-8601 with `Z` suffix.
    - `session` defaults to env `CLAUDE_CODE_SESSION_ID` if set, else `"unknown"`.
    - `source` defaults to `"live"`; use `"retrospective_<tag>"` for backfilled rows.
    - `log_path` defaults to `default_log_path()`; set explicitly in tests.

    Writes are line-at-a-time appends — POSIX guarantees a single `write()` under
    `PIPE_BUF` bytes is atomic, and one event row is well under that. No lock needed for
    concurrent single-writer append.
    """
    if event not in EVENT_TYPES:
        raise UnknownEventError(
            f"event {event!r} not in closed taxonomy; known: {sorted(EVENT_TYPES)}"
        )

    payload = dict(payload) if payload else {}
    outcome = payload.get("outcome")
    if outcome is not None and outcome not in OUTCOME_VOCABULARY:
        raise UnknownOutcomeError(
            f"outcome {outcome!r} not in closed vocabulary; known: {sorted(OUTCOME_VOCABULARY)}"
        )

    row: dict = {
        "schema_version": SCHEMA_VERSION,
        "ts": ts or _iso_now(),
        "event": event,
        "session": session or os.environ.get("CLAUDE_CODE_SESSION_ID") or "unknown",
        "source": source,
        "pr": pr,
        "commit": commit,
        "branch": branch,
        "payload": payload,
    }

    log_path = log_path or default_log_path()
    try:
        log_path.parent.mkdir(parents=True, exist_ok=True)
    except OSError as e:
        raise LogPathError(f"cannot create log directory {log_path.parent}: {e}") from e

    line = json.dumps(row, separators=(",", ":"), sort_keys=True) + "\n"
    try:
        # Recital's reviewers emit from parallel threads; a buffered write longer than the buffer
        # is several syscalls, so two rows could interleave without the lock.
        with _APPEND_LOCK, log_path.open("a", encoding="utf-8") as fh:
            fh.write(line)
    except OSError as e:
        raise LogPathError(f"cannot append to {log_path}: {e}") from e

    return row


def read_events(log_path: pathlib.Path | None = None) -> _t.Iterator[dict]:
    """Yield each event row from the log, oldest first.

    Rows with an unknown `schema_version` yield as-is — the rollup script decides what to do
    with them. A malformed line (invalid JSON) is skipped with no error, so a partial write
    at process kill can't wedge the reader. Returns an empty iterator if the file doesn't
    exist yet.
    """
    log_path = log_path or default_log_path()
    if not log_path.exists():
        return
    with log_path.open("r", encoding="utf-8") as fh:
        for line in fh:
            line = line.strip()
            if not line:
                continue
            try:
                yield json.loads(line)
            except json.JSONDecodeError:
                continue


#: Per-finding rows the recital writes, and the rows the commit hook writes when a slug is tagged.
FINDING_EVENTS = frozenset({"fanout_audit_finding", "convention_check_finding", "result_review_finding",
                            "test_value_finding", "plan_review_finding"})
RESOLVED_EVENTS = frozenset({"fanout_audit_finding_resolved", "convention_check_finding_resolved",
                             "result_review_finding_resolved", "test_value_finding_resolved",
                             "plan_review_finding_resolved"})


def latest_resolutions_by_slug(events: _t.Iterable[dict],
                               resolved_event_names: _t.Collection[str] = RESOLVED_EVENTS
                               ) -> dict[str, dict]:
    """The newest `_finding_resolved` row per slug (greatest `ts`; the first row wins a tie).

    Append-only log means an outcome can be revised in a later commit (rare but legal). The
    latest resolution wins, and the older row stays in the log as history a reader can walk manually.
    Ignores branch: pass it one branch's rows (`resolved_findings`, `branch_resolutions`). Counting
    findings across branches is `per_branch_resolutions_by_slug`'s job — a slug carries no branch, so
    over every branch one worktree's fix would label the copy another shipped.
    """
    latest: dict[str, dict] = {}
    for e in events:
        if e.get("event") not in resolved_event_names:
            continue
        slug = (e.get("payload") or {}).get("slug")
        if not slug:
            continue
        prev = latest.get(slug)
        if prev is None or (e.get("ts", "") > prev.get("ts", "")):
            latest[slug] = e
    return latest


#: A finding resolved this way needs nothing more: it never shipped, or its issue carries it (`filed`).
#: Not `false_positive`: an agent wrongly calling a real finding false is the one way past the reviewer,
#: so the rules step and the charts count it as live.
HANDLED_OUTCOMES = frozenset({"fixed_pre_commit", "filed"})


def needs_tag(row: dict) -> bool:
    """Whether the commit hook asks for this row's tag: every `_finding`, and an advisory logged with
    `tag_required` (`plausible`, `inferred`). An advisory row from before that field needs none."""
    return row.get("event") in FINDING_EVENTS or bool((row.get("payload") or {}).get("tag_required"))


def branch_resolutions(events: _t.Iterable[dict],
                       resolved_event_names: _t.Collection[str] = RESOLVED_EVENTS
                       ) -> dict[str | None, dict[str, dict]]:
    """branch → slug → its newest `_finding_resolved` row on that branch."""
    by_branch: dict[str | None, list[dict]] = {}
    for r in events:
        if r.get("event") in resolved_event_names:
            by_branch.setdefault(r.get("branch"), []).append(r)
    return {b: latest_resolutions_by_slug(rows, resolved_event_names) for b, rows in by_branch.items()}


def per_branch_resolutions_by_slug(events: _t.Iterable[dict],
                                   finding_event_names: _t.Collection[str] = FINDING_EVENTS,
                                   resolved_event_names: _t.Collection[str] = RESOLVED_EVENTS
                                   ) -> dict[str, dict | None]:
    """slug → the resolution row that answers for it (None while unresolved): the per-branch policy
    the judge, its charts and the rollup share.

    Slugs carry no branch, so two worktrees flagging the same `file:line` share one. Each branch that
    flagged a slug answers for its own copy with its newest resolution on that branch, so one's fix
    can't hide what another shipped; the slug takes the first unhandled copy's (`HANDLED_OUTCOMES`),
    else the first copy's. A copy with no resolution of its own takes the newest from a branch that
    never flagged the slug: a session that switched branch before committing. Re-resolving on the same
    branch is still "latest wins" (`latest_resolutions_by_slug`)."""
    events = list(events)
    resolved = branch_resolutions(events, resolved_event_names)
    flagged: dict[str, list[str | None]] = {}
    for e in events:
        slug = (e.get("payload") or {}).get("slug")
        if e.get("event") in finding_event_names and slug and e.get("branch") not in flagged.setdefault(slug, []):
            flagged[slug].append(e.get("branch"))

    def row_for(slug: str, branch: str | None) -> dict | None:
        return (resolved.get(branch) or {}).get(slug) or max(
            (rs[slug] for b, rs in resolved.items() if slug in rs and b not in flagged[slug]),
            key=lambda r: r.get("ts") or "", default=None)

    def outcome(row: dict | None) -> str:
        return ((row or {}).get("payload") or {}).get("outcome") or ""

    out: dict[str, dict | None] = {}
    for slug, branches in flagged.items():
        rows = [row_for(slug, b) for b in branches]
        out[slug] = next((r for r in rows if outcome(r) not in HANDLED_OUTCOMES), rows[0])
    return out


def resolved_findings(rows: _t.Iterable[dict], branch: str,
                      commit: str | None = None) -> dict[str, tuple[dict, dict | None]]:
    """Slugged rows on `branch` that need a tag (`needs_tag`), keyed by slug, each with its newest `_finding_resolved`
    row on the branch (None while unresolved).

    `commit` narrows the findings to one change (that parent SHA) — the commit hook's view;
    without it every round on the branch counts — the agents pane's view. Resolutions count
    from any SHA on the same branch, never another branch: slugs carry no branch, so two
    worktrees flagging the same `file:line` share a slug, and one's resolution mustn't hide
    the other's.
    """
    on_branch = [r for r in rows if r.get("branch") == branch]
    findings: dict[str, dict] = {}
    for row in on_branch:
        slug = (row.get("payload") or {}).get("slug")
        if (slug and needs_tag(row)
                and (commit is None or row.get("commit") == commit)):
            findings.setdefault(slug, row)
    resolution = latest_resolutions_by_slug(on_branch)
    return {s: (row, resolution.get(s)) for s, row in findings.items()}


def unresolved_findings(rows: _t.Iterable[dict], branch: str,
                        commit: str | None = None) -> dict[str, dict]:
    """The `resolved_findings` with no resolution yet — what the commit hook blocks on."""
    return {s: row for s, (row, res) in resolved_findings(rows, branch, commit).items()
            if res is None}
