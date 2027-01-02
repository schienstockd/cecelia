#!/usr/bin/env python3
"""Commit-recital hook — every reviewer finding in a commit's recital must carry an outcome tag,
and slug-paired outcomes get written to the effectiveness log as resolution rows.

Two entry points, one file
--------------------------
- **git `commit-msg` hook** (`.githooks/commit-msg` → `--commit-msg <file>`) — where the checks
  and log writes run. Git hands over the ACTUAL message file, in the worktree being committed
  to, only when a commit really happens. Activated once per clone by `pixi run
  install-git-hooks` (`core.hooksPath=.githooks`, shared by every worktree; each worktree runs
  its own checkout's copy).
- **Claude Code PreToolUse guard** (`.claude/settings.json`, no args, tool-call JSON on stdin) —
  only makes sure the git hook can't be skipped: blocks a `git commit` Bash command into a
  cecelia checkout when `core.hooksPath` isn't set, or when it passes `--no-verify` / `-n` / a
  `core.hooksPath` override. Commits into other repos pass (`guard`).

Both entry points also carry Claude attribution (`claude_attribution.py`), because they are already
wired in every checkout and session: the guard records the calling model before a `git commit`
and blocks a `gh pr create|edit` body that doesn't name it; `commit-msg` adds the
`Claude-Model` / `Claude-Code` / `Claude-Session` trailers.

Why the checks moved (2026-09-30): the PreToolUse version matched the Bash COMMAND TEXT. It fired
on test heredocs that merely contained `git commit` + a slug pair (writing fake resolution rows),
never saw a `git commit -F file` message, and read the branch/SHA from the session's cwd rather
than the worktree a `cd other && git commit` actually committed in.

What it enforces
----------------
The convention-check reviewer is advisory by design (docs/todo/CONVENTION_CHECK_PLAN.md locked
decision #4) — findings land in the reservations recital but do not block a commit. That is
toothless in autonomous mode: nothing challenges a `**should reuse`` finding that the agent
silently commits over. Fanout audit is the same shape for its own findings.

This hook enforces these gates on a commit whose message carries reviewer findings:

0. **The recital is this change's.** Every `_Recital stamp: <branch>@<sha12>_` line (recital
   ends its body with one) must name this commit's branch and parent SHA — any commit, findings
   or not. Catches a recital body spliced from another session's run (a shared output file).

1. **Outcome-tag presence.** For every `**confirmed**` fanout / `**should reuse**` or
   `**wrong home**` convention finding line, the message must carry an outcome tag from the
   closed vocabulary — `fixed_pre_commit`, or `false_positive` / `dropped_no_action` / `filed` with a
   reason (slug-paired: `[<slug>: false_positive: <reason>]`). `filed: #N` is for a wrong result in a
   file the branch didn't touch: the hook checks the number is there and the file isn't in the
   branch's diff (`filed_problem`); whether it is a wrong result is the author's claim.
   `shipped_with_finding` is retired (`log.RETIRED_OUTCOMES`): a commit can't use it.
   Deliberately mechanical text-matching, not semantic judgment: an agent could still write
   `false_positive: reasons` untruthfully. Nothing re-checks one as a rule;
   four weeks of sampling says how often they are wrong (docs/todo/JUDGE_BACKLOG_PLAN.md S6).
2. **SHA-anchored real-review.** A findings-carrying commit must have at least one recital
   `_run` row in the effectiveness log with `commit == HEAD-at-hook-time` — i.e. recital
   actually ran, and against the same tree the commit is being made on top of. Catches
   hand-typed recital bodies with no real `pixi run recital` invocation, and stale reviews
   from before a rebase. If HEAD SHA can't be captured (not a repo, git missing), the check
   degrades to allow rather than block on its own failure.
3. **Every logged finding tagged.** Each finding row recital logged for this change (parent
   SHA + branch), `plausible` and `inferred` notes included (`log.needs_tag`), needs a `[slug: outcome]` pair in this commit or an earlier one on the
   branch — even when the message no longer quotes the finding. A finding fixed and trimmed
   from the message must still say `fixed_pre_commit`; nothing closes it on the agent's behalf.

Agent commits (`CLAUDECODE=1`) also need, findings or not, a logged recital run for this change
and a `_Recital stamp:` line in the message (`agent_recital_gate`).

P3 of FINDINGS_EMISSION_PLAN.md — log writing
---------------------------------------------
When the message quotes a slug in a `[slug: outcome]` pair (e.g. `[fanout-abcd1234: fixed_pre_commit]`),
the hook ALSO writes a matching `_finding_resolved` row (with the tag's `reason`, when it has one) to `~/.cecelia-effectiveness/events.jsonl`.
That is what turns the recital's pending `_finding` rows into evidence in the rollup — see
`python/cecelia/effectiveness/rollup.py`. Log-write failure is not a commit blocker (best-effort);
the presence-check is the only gate.

Merge / cherry-pick / revert commits and `rebase -i` rewords are skipped entirely (git_context
`in_sequencer_commit`): their changes are other commits' already-reviewed ones, and gate 3 must not
demand tags for a branch's pending findings because a merge landed. A clean cherry-pick or revert
never reaches this hook — git skips `commit-msg` for it.

Escape valve
------------
`CECELIA_SKIP_RECITAL_CHECK=1 git commit …` bypasses (git passes its environment to the hook).
For real emergencies only.
"""
from __future__ import annotations

import collections as _collections
import itertools
import json
import os
import pathlib
import re
import shlex
import sys

#: The hook lives at `.claude/hooks/check_commit_recital.py`; the effectiveness log module
#: lives at `python/cecelia/effectiveness/log.py`. Reach the canonical vocabulary rather than
#: keeping a second literal copy — a divergent copy was the exact class of bug that
#: fanout + convention-check both caught on this hook's first draft.
_REPO_ROOT = pathlib.Path(__file__).resolve().parents[2]
sys.path.insert(0, str(_REPO_ROOT / "python"))
from cecelia.effectiveness import OUTCOME_VOCABULARY, append_event, read_events  # noqa: E402
from cecelia.effectiveness.log import RETIRED_OUTCOMES, SLUG_EVENTS, unresolved_findings  # noqa: E402
from cecelia.effectiveness.settings import FILE as SETTINGS_FILE, PullRequests, SettingsError, command as _settings_command, load as _load_settings  # noqa: E402
from cecelia.effectiveness.shell_text import join_continued_lines, mask_heredocs, mask_quoted  # noqa: E402
from cecelia.effectiveness.recital import (  # noqa: E402
    MARKERS, RESULT_NOT_RUN, SLUG_PATTERN, STAMP_RE, TAGGABLE_ADVISORY, outside_code, recital_body_path,
)
import importlib.util  # noqa: E402

_spec = importlib.util.spec_from_file_location(
    "_cecelia_claude_attribution", pathlib.Path(__file__).resolve().with_name("claude_attribution.py"))
attribution = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(attribution)
_spec = importlib.util.spec_from_file_location(
    "_cecelia_pr_leftovers", pathlib.Path(__file__).resolve().with_name("pr_leftovers.py"))
leftovers = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(leftovers)
_spec = importlib.util.spec_from_file_location(
    "_cecelia_pr_length", pathlib.Path(__file__).resolve().with_name("pr_length.py"))
pr_length = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(pr_length)
from cecelia.effectiveness.git_context import (  # noqa: E402
    branch_changed_files as _branch_changed_files,
    current_branch as _current_branch,
    current_head_sha as _current_head_sha,
    current_pr as _current_pr,
    git_output as _git,
    in_sequencer_commit as _in_sequencer_commit,
    origin_slug,
    is_changed_file,
)

#: Every finding line in the recital carries one of these bold markers — built from recital's
#: `MARKERS`, so a new outcome-tagged marker can't be emitted there and missed here.
_FINDING_MARKERS = re.compile(
    r"\*\*(?:" + "|".join(re.escape(m) for ms in MARKERS.values() for m in ms) + r")\*\*"
)

#: `fixed_pre_commit` stands alone (the fix is in the diff). Every other outcome needs a
#: colon-prefixed reason, so a bare word appearing in prose or code doesn't count as a tag.
#: The standalone-vs-with-reason split is a hook convention, not a vocabulary property, so it
#: lives here rather than in `log.py`.
_STANDALONE_OUTCOMES = frozenset({"fixed_pre_commit"})
_REASON_OUTCOMES = OUTCOME_VOCABULARY - _STANDALONE_OUTCOMES - RETIRED_OUTCOMES

#: `filed` has no bare form: without the slug the hook can't tell which file the finding is in.
_alternation_reason = "|".join(sorted(map(re.escape, _REASON_OUTCOMES - {"filed"})))
_alternation_standalone = "|".join(sorted(map(re.escape, _STANDALONE_OUTCOMES)))

#: Slug-paired outcome — `[<slug>: <outcome>]` or `[<slug>: <outcome>: <reason>]`, where slug is
#: `<mechanism>-<8 hex>`. The reason runs to the closing `]` (so it can't contain one) and is written
#: to the resolution row: what the sampled re-check reads. Every outcome but `fixed_pre_commit` needs one (`check`).
_alternation_all = "|".join(sorted(map(re.escape, OUTCOME_VOCABULARY)))
#: A recital bullet for an advisory note (`- [fanout-…] … [**plausible**]`). Gate 1 counts `MARKERS`
#: findings, so an advisory's tag must not stand in for one of theirs; gate 3 asks for its own.
_TAGGABLE_ADVISORY_BULLET = re.compile(
    rf"^\s*-\s*\[({SLUG_PATTERN})\][^\n]*\[\*\*(?:"
    + "|".join(re.escape(m) for ms in TAGGABLE_ADVISORY.values() for m in ms) + r")\*\*\]", re.M)

#: A recital bullet's leading slug. A repeat round lists a finding it raises again under the same slug.
_BULLET_SLUG = re.compile(rf"^\s*-\s*\[({SLUG_PATTERN})\]")

_SLUG_PAIR = re.compile(
    rf"\[({SLUG_PATTERN}):\s*({_alternation_all})(?:\s*:\s*([^\]\n]*?))?\s*\]"
)

#: Legacy bare outcome tags — accepted for counting so pre-P3 messages (or bespoke commits
#: without slugs) don't spuriously block. Slug pairs are counted separately then folded into
#: the total.
_BARE_OUTCOME_TAGS = re.compile(
    rf"\b(?:(?:{_alternation_standalone})\b|(?:{_alternation_reason}):\s*\S)"
)


def _command(name: str, where: str | None = None) -> str:
    """What the author types, as `recital.json` of the project at `where` (default: the one the process is in) names it."""
    return _settings_command(name, pathlib.Path(where) if where else None)


def _filed_with() -> str:
    """` with <the filing command>`, or "" in a project that has none."""
    command = _command("file_finding")
    return f" with {command}" if command else ""


def _outcome_help() -> str:
    """Build the help text listing every outcome, so a new vocabulary entry appears here for free."""
    lines = [f"Slug-paired form (from {_command('recital')}):"]
    for tag in sorted(_STANDALONE_OUTCOMES):
        lines.append(f"  - `[<slug>: {tag}]`  # e.g. `[fanout-abcd1234: {tag}]`")
    for tag in sorted(_REASON_OUTCOMES - {"filed"}):
        lines.append(f"  - `[<slug>: {tag}: <reason>]`")
    lines.append("  - `[<slug>: filed: #N]`  # a wrong result ordinary use hits, in a file this branch doesn't change, filed"
                 f"{_filed_with()}")
    lines.append("Legacy bare form (no slug):")
    for tag in sorted(_STANDALONE_OUTCOMES):
        lines.append(f"  - `[{tag}]`")
    for tag in sorted(_REASON_OUTCOMES - {"filed"}):
        lines.append(f"  - `[{tag}: <reason>]`")
    return "\n".join(lines)

#: One `git … commit …` invocation inside a Bash command, up to the next unquoted `;`/`&`/`|`/newline
#: (`attribution.SEGMENT_REST`: `-m "a; b" --no-verify` is one segment) — subshells count
#: (`cd path && git commit …`), and so do global options (`git -c k=v commit`).
_GIT_COMMIT_SEGMENT = re.compile(r"\bgit\b(?:\s+-\S+(?:\s+[^\s;&|-]\S*)?)*\s+commit\b" + attribution.SEGMENT_REST)

#: `_run` events the SHA-anchored check considers; findings-carrying commits must have at least one row
#: with `commit == HEAD-at-hook-time`. Any reviewer's counts, since a project may run only some
#: (`recital.json`): each that is on logs a row, also when it had nothing to read.
_RUN_EVENTS = frozenset({"fanout_audit_run", "convention_check_run", "result_review_run", "plan_review_run"})

_EXIT_ALLOW = 0
_EXIT_BLOCK = 2  # PreToolUse convention: non-zero = block; stderr shown to Claude.


def _load_tool_call() -> dict:
    """Read the hook's stdin JSON. Return {} on malformed input so we degrade to allow rather
    than block on our own bug."""
    try:
        return json.load(sys.stdin)
    except (json.JSONDecodeError, ValueError):
        return {}


def _parse_pairs(command: str) -> list[tuple[str, str, str]]:
    """Return the (slug, outcome, reason) triples the commit message quotes; reason "" when absent.
    A pair inside backticks is prose — a reviewer quoting the tag syntax in the recital body — not a
    tag (same rule as the finding markers). The pair's opening bracket decides; its reason may still
    hold code spans."""
    prose = outside_code(command)   # same length: offsets index `command`
    return [(m.group(1), m.group(2), (m.group(3) or "").strip())
            for m in _SLUG_PAIR.finditer(command) if prose[m.start()] == "["]


def _finding_event_for_slug(slug: str) -> str | None:
    """Map a slug prefix to its `_finding_resolved` event name."""
    name = SLUG_EVENTS.get(slug.partition("-")[0])
    return f"{name}_finding_resolved" if name else None


def _same_change(row: dict, head_sha: str, branch: str | None) -> bool:
    """True if `row` was written against this change — same parent SHA AND same branch.

    SHA alone is not an identity: parallel worktrees branch off the same `origin/main` tip,
    so their recitals share a parent SHA. Joining on SHA only let one session's commit
    auto-drop another session's finding (2026-09-30: `card-reshuffle` dropped
    `module-keepalive`'s `fanout-7d998e9e`). `branch=None` (detached HEAD / git failure)
    falls back to SHA only; gate 3 skips instead (it would block on another worktree's findings).
    """
    if row.get("commit") != head_sha:
        return False
    return branch is None or row.get("branch") == branch


def _has_matching_run(head_sha: str, branch: str | None = None) -> bool:
    """True if the log has a `_run` row for this change (see `_same_change`).

    Log-read failure counts as "no matching run" — a missing log means recital never
    emitted anything for this HEAD, which is exactly what the check is meant to catch.
    """
    try:
        for row in read_events():
            if row.get("event") in _RUN_EVENTS and _same_change(row, head_sha, branch):
                return True
    except OSError:
        pass
    return False


def foreign_stamp(message: str, head_sha: str | None, branch: str | None) -> str | None:
    """Why `message` carries recital output for a DIFFERENT change, or None.

    Every `recital_stamp` in the message must name this commit's branch and parent SHA. A
    mismatch means the body was produced elsewhere — the case this exists for is two sessions
    writing their recital to the same file path: the second write overwrites only the head of
    the first, so the file reads as one run's body plus the other's tail, and whoever commits it
    ships another change's review evidence. Unknown parts (`?`, or git unreadable here) are not
    held against the message; a message with no stamp (manual protocol) passes.
    """
    for m in STAMP_RE.finditer(message):
        s_branch, s_sha = m.group(1), m.group(2)
        wrong_branch = branch is not None and s_branch != "?" and s_branch != branch
        wrong_sha = head_sha is not None and s_sha != "?" and not head_sha.startswith(s_sha)
        if wrong_branch or wrong_sha:
            return (
                f"the message carries recital output for a different change ({m.group(0)}; "
                f"this commit is {branch or '?'}@{(head_sha or '?')[:12]}). A recital file "
                "shared with another session gets spliced, and an old body goes stale — re-run "
                f"{_command('recital')} and append the body it saves to "
                "`$(git rev-parse --absolute-git-dir)/recital-body.md`. Bypass in emergencies with "
                "`CECELIA_SKIP_RECITAL_CHECK=1 git commit …`."
            )
    return None


def _finding_count(message: str) -> int:
    """How many findings the message carries. A marker quoted in backticks is prose, as in the recital
    parser; a bullet repeating an earlier bullet's slug is the same finding, raised again by a later round."""
    seen: set[str] = set()
    n = 0
    for raw, prose in zip(message.splitlines(), outside_code(message).splitlines()):
        found = len(_FINDING_MARKERS.findall(prose))
        slug = _BULLET_SLUG.match(raw)
        if found and slug:
            if slug.group(1) in seen:
                continue
            seen.add(slug.group(1))
        n += found
    return n


def _older_than_night_fix(branch: str | None) -> set[str]:
    """The slugs an unattended night fix may file in a file it changes: findings shown to be on main before the fix.
    Empty for every other commit. It takes both: `cecelia.nightFix` on that one `git commit`, which only
    `scripts/judge/auto_fix.py` passes (never set it in a config file: only the command line counts), and a `base_check`
    row of the finding's check on the base commit, for this branch and parent (`scripts/judge/older.py`)."""
    scope, _, on = (_git("config", "--show-scope", "--get", "cecelia.nightFix") or "").strip().partition("\t")
    head = _current_head_sha()
    if (scope, on) != ("command", "true") or not head:
        return set()
    older: dict[str, bool] = {}
    for r in read_events():
        if r.get("event") == "base_check" and r.get("branch") == branch and r.get("commit") == head:
            p = r.get("payload") or {}
            older[p.get("slug")] = p.get("older") is True
    return {slug for slug, yes in older.items() if yes}


def filed_problem(pairs: list[tuple[str, str, str]], branch: str | None) -> str | None:
    """Why a `filed` tag can't stand, or None. It needs the issue's number, and its finding in a file this
    branch leaves alone: a wrong result in a file you touch is fixed, not filed. When git can't list the
    branch's files, that half isn't checked. A night fix has one exception (`_older_than_night_fix`)."""
    filed = [(s, r) for s, o, r in pairs if o == "filed"]
    if not filed:
        return None
    no_number = [s for s, r in filed if not re.match(r"#\d+\b", r)]
    if no_number:
        return (f"`filed` with no issue number: {', '.join(no_number)}. File a wrong result that ordinary use hits"
                f"{_filed_with()}, then tag `[<slug>: filed: #N]`.")
    changed = _branch_changed_files()
    if changed is None:
        return None
    try:
        files = {p["slug"]: p["file"] for r in read_events() if r.get("branch") == branch
                 and (p := r.get("payload") or {}).get("slug") and p.get("file")}
        older = _older_than_night_fix(branch)
    except OSError:
        return None
    problems = []
    for slug, _ in filed:
        if slug in older:
            continue
        file = files.get(slug)
        if not file or file == "?":
            problems.append(f"`{slug}`: the log has no file for it, so nothing shows this branch leaves it alone")
        elif is_changed_file(file, changed):
            problems.append(f"`{slug}`: this branch changes `{file}`")
    if not problems:
        return None
    return ("`filed` is only for a wrong result that ordinary use hits, in a file this branch doesn't change:\n"
            + "\n".join(f"  - {p}" for p in problems)
            + "\nFix it here. If the fix needs the maintainer's decision, ask before committing.")


def check(command: str) -> str | None:
    """Return None if the commit message `command` is allowed; else a human-readable reason.

    Four gates:
    0. **The recital is this change's** — no `recital_stamp` for another branch / parent SHA
       (`foreign_stamp`).
    1. **Outcome-tag presence** — every finding marker (recital's `MARKERS`)
       needs a matching outcome tag (bare or slug-paired). Duplicate slugs and retired outcomes are
       rejected, and a `filed` one is checked (`filed_problem`).
    2. **SHA-anchored real-review** — a findings-carrying commit must have at least one
       recital `_run` row in the effectiveness log with `commit == HEAD-at-hook-time` (i.e.
       recital ran against the same tree the commit is being made on top of). Catches
       hand-typed recital bodies with no real `pixi run recital` invocation, and stale
       reviews from before a rebase.
    3. **Every logged slug tagged** — if the log holds finding rows (`log.needs_tag`) for this change that
       neither this message nor an earlier commit on the branch tags by slug, block and list
       them — whether the message tags bare, or dropped the finding line altogether.

    Gates 2 and 3 are skipped when HEAD SHA cannot be captured (not a repo, git missing) — degrade
    to allow rather than block on our own failure.
    """
    # Gate 0: the recital body in the message is THIS change's (see `foreign_stamp`).
    foreign = foreign_stamp(command, _current_head_sha(), _current_branch())
    if foreign is not None:
        return foreign
    findings = _finding_count(command)
    # Strip slug pairs first: the outcome word inside `[fanout-…: fixed_pre_commit]` also
    # matches the bare pattern, which made every slug-tagged commit look bare-tagged.
    # …and a quoted bare tag is prose too (a reviewer naming `fixed_pre_commit`), never an outcome.
    bare_outcomes = _BARE_OUTCOME_TAGS.findall(outside_code(_SLUG_PAIR.sub(" ", command)))
    pairs = _parse_pairs(command)

    # Duplicate slugs in one commit are a red flag — the same finding can't have two outcomes.
    # Block explicitly so the author de-dupes rather than silently taking whichever the log
    # happens to keep as "latest".
    slugs = [p[0] for p in pairs]
    dup_slugs = sorted({s for s in slugs if slugs.count(s) > 1})
    if dup_slugs:
        return (
            f"Duplicate slug(s) in commit message: {', '.join(dup_slugs)}. Each slug must "
            "appear at most once — the same finding cannot have two outcomes."
        )

    retired = [f"[{s}: {o}]" for s, o, _ in pairs if o in RETIRED_OUTCOMES]
    if retired:
        return (
            f"Outcome no longer accepted: {', '.join(retired)}. Fix the finding, or say why it is wrong "
            "(`false_positive`) or minor (`dropped_no_action`); a wrong result that ordinary use hits, in a file "
            "this branch doesn't touch, is filed (`filed: #N`)."
        )
    # The reason is what a re-check weighs a `false_positive` against, and what tells a
    # deliberate drop from an abandoned one. The legacy bare form already required it.
    no_reason = [f"[{s}: {o}]" for s, o, r in pairs if o in _REASON_OUTCOMES and not r]
    if no_reason:
        return (
            f"Outcome tag(s) with no reason: {', '.join(no_reason)}. Every outcome except "
            "`fixed_pre_commit` carries a one-line reason inside the tag, e.g. "
            "`[fanout-abcd1234: false_positive: the caller already filters empty rows]` "
            "(no `]` in the reason)."
        )

    wrong_file = filed_problem(pairs, _current_branch())
    if wrong_file is not None:
        return wrong_file

    advisory = set(_TAGGABLE_ADVISORY_BULLET.findall(command))
    total_outcomes = len(bare_outcomes) + len(set(slugs) - advisory)

    if findings > total_outcomes:
        return (
            f"Recital carries {findings} reviewer finding(s) marked "
            f"{' / '.join(f'**{m}**' for ms in MARKERS.values() for m in ms)} "
            f"but only {total_outcomes} outcome tag(s). "
            "Every finding needs one:\n"
            f"{_outcome_help()}\n"
            "Add the outcome tag to each finding line, then retry. "
            "Bypass in emergencies with `CECELIA_SKIP_RECITAL_CHECK=1 git commit …`."
        )

    if findings:
        head_sha, branch = _current_head_sha(), _current_branch()
        if head_sha is not None and not _has_matching_run(head_sha, branch):
            return (
                f"Recital carries {findings} reviewer finding(s) but no matching "
                f"`_run` row is in the effectiveness log for HEAD {head_sha[:8]}. Run "
                f"{_command('recital')} against the current tree, then retry — a hand-typed "
                "recital body without a real reviewer invocation is what this check exists "
                "to catch. After a rebase, re-run recital: the parent SHA changed. "
                "Bypass in emergencies with `CECELIA_SKIP_RECITAL_CHECK=1 git commit …`."
            )
    # Gate 3: every finding recital logged for this change needs its slug tagged — bare tags
    # write nothing to the log, and a finding trimmed from the message (often because it was
    # fixed) would stay pending with no record of what happened to it.
    head_sha, branch = _current_head_sha(), _current_branch()
    if head_sha is not None and branch is not None:
        untagged = _untagged_slugs_on_head(head_sha, branch, set(slugs))
        if untagged:
            listed = "\n".join(f"  - `{slug}` {_where(row)}" for slug, row in sorted(untagged.items()))
            return (
                f"Recital logged {len(untagged)} finding(s) for HEAD {head_sha[:8]} that this "
                f"commit doesn't tag by slug:\n{listed}\n"
                "Tag each one `[<slug>: fixed_pre_commit]` if you fixed it, else "
                "`[<slug>: false_positive | dropped_no_action: <reason>]`, or `[<slug>: filed: #N]` for a wrong "
                "result that ordinary use hits, in a file this branch doesn't touch "
                "— even when the message no longer quotes the finding. Bare tags like "
                "`[fixed_pre_commit]` don't reach the log. "
                "Bypass in emergencies with `CECELIA_SKIP_RECITAL_CHECK=1 git commit …`."
            )

    return None


def write_resolutions(
    command: str, *, pr: str | None = None, commit: str | None = None,
    branch: str | None = None,
) -> int:
    """Write one `_finding_resolved` row per slug-paired outcome in the commit message.

    Returns the number of rows written. Log-write failures are swallowed so a bad log path
    can't wedge the commit — the presence-check is the only gate. `pr`, `commit`, and
    `branch` are captured from `gh pr view`, `git rev-parse HEAD`, and `git rev-parse
    --abbrev-ref HEAD`; None on any failure. `commit` here is the parent SHA of the commit
    being made (HEAD hasn't advanced yet when git runs the `commit-msg` hook), matching the SHA the recital
    `_run` row was written with. `branch` lets the rollup join to a PR later even when `pr`
    is null at write time (typical — findings land pre-commit).
    """
    written = 0
    for slug, outcome, reason in _parse_pairs(command):
        event = _finding_event_for_slug(slug)
        if event is None:
            continue  # unknown mechanism prefix — silently skip; hook regex won't match anyway
        try:
            append_event(event, {"slug": slug, "outcome": outcome, **({"reason": reason} if reason else {})},
                         pr=pr, commit=commit, branch=branch)
            written += 1
        except Exception:  # noqa: BLE001 — best-effort emission
            pass
    return written


def _where(row: dict) -> str:
    """`file:line (marker)` of a `_finding` row, for naming it in a block message."""
    p = row.get("payload") or {}
    loc = f"{p.get('file') or '?'}:{p['line']}" if p.get("line") else (p.get("file") or "?")
    return f"{loc} ({p.get('marker') or '?'})"


def _untagged_slugs_on_head(head_sha: str, branch: str,
                            tagged_slugs: set[str]) -> dict[str, dict]:
    """Slugs the recital emitted for this change (SHA + branch, see `_same_change`) that neither
    `tagged_slugs` nor any prior resolution on the branch covers, mapped to their `_finding` row.
    Log-read failure → empty."""
    try:
        pending = unresolved_findings(read_events(), branch, commit=head_sha)
    except OSError:
        return {}
    return {s: e for s, e in pending.items() if s not in tagged_slugs}


_HOOKS_PATH = ".githooks"


def _read_message(path: str) -> str:
    """The commit message, minus git's `#` comment lines (default `cleanup=strip` drops them
    from the commit anyway; a commented-out finding must not count)."""
    text = pathlib.Path(path).read_text(encoding="utf-8", errors="replace")
    return "\n".join(line for line in text.splitlines() if not line.startswith("#"))


def agent_recital_gate(message: str) -> str | None:
    """An AGENT's commit needs a real recital run for this change AND that run's body in the message.

    Gate 2 in `check` only fires when the message carries finding markers, so a commit with no
    findings needed no recital at all — and on 2026-09-30 a session copied the previous commit's
    `Convention check: … Inventory check: run` trailer without running recital, and it went
    through. A logged run alone is not enough either, so the message must also carry a
    `_Recital stamp:` line; `foreign_stamp` (gate 0) checks it is this change's. Claude Code sets `CLAUDECODE=1` in every Bash command it runs and git passes the
    environment to hooks, so this applies to agent commits only; a human's commit (manual
    protocol, no stamp) is unaffected. Degrades to allow when the SHA can't be read.
    """
    if os.environ.get("CLAUDECODE") != "1":
        return None
    head_sha, branch = _current_head_sha(), _current_branch()
    if head_sha is None:
        return None
    if not _has_matching_run(head_sha, branch):
        return (f"no recital run is logged for this change (HEAD {head_sha[:8]}, branch "
                f"{branch or '?'}). Run {_command('recital')} on the staged diff and append its output "
                "— never copy another commit's check trailer. For a throwaway commit (a WIP to "
                "rebase), `CECELIA_SKIP_RECITAL_CHECK=1 git commit …`.")
    if STAMP_RE.search(message) is None:
        body = recital_body_path()
        where = f"`{body}`" if body else "`$(git rev-parse --absolute-git-dir)/recital-body.md`"
        return ("recital ran for this change, but its body is not in the message (no "
                f"`_Recital stamp:` line). Append {where} — {_command('recital')} saves its body "
                "there — to the message and commit again.")
    if RESULT_NOT_RUN.search(message):
        return ("the result review did not run (its reviewer errored, often a usage limit). This "
                f"change touches a result path, so it needs that review. Run {_command('recital')} again "
                "once the reviewer can run, and append the new body.")
    return None


#: The comment a committed result-review repro carries — one definition, shared with the lint.
from cecelia.effectiveness.log import REPRO_MARKER  # noqa: E402
from cecelia.effectiveness.maintainability_lint import MARKER_HEADER_LINES  # noqa: E402


def _staged_changed_files() -> list[str]:
    """Paths (as at HEAD) the staged change edits, renames or deletes — not ones it adds."""
    out = _git("diff", "--cached", "--name-status", "-M") or ""
    paths = []
    for line in out.splitlines():
        parts = line.split("\t")
        if parts and parts[0][:1] in ("M", "D", "R") and len(parts) > 1:
            paths.append(parts[1])
    return paths


def _head_text(path: str) -> str:
    return _git("show", f"HEAD:{path}") or ""


def _staged_added_files() -> list[str]:
    """Paths the staged change adds, or renames to."""
    out = _git("diff", "--cached", "--name-status", "-M") or ""
    paths = []
    for line in out.splitlines():
        parts = line.split("\t")
        if parts and parts[0][:1] == "A" and len(parts) > 1:
            paths.append(parts[1])
        elif parts and parts[0][:1] == "R" and len(parts) > 2:
            paths.append(parts[2])
    return paths


def _staged_text(path: str) -> str:
    return _git("show", f":{path}") or ""


def _relocated_slugs(changed: list[str]) -> set[str]:
    """Repros this commit moves into a file of their own (`docs/ai-assist/RESULT_REVIEW.md`): a file it
    adds carries the slug's marker in its header, and no changed file still holds the marker. The
    one sanctioned edit to a held file — the new file is held from then on. A repro left behind, or
    a marker below the new file's header, is still an edit to the repro."""
    left = {slug for path in changed for slug in REPRO_MARKER.findall(_staged_text(path))}
    moved = set()
    for path in _staged_added_files():
        header = "\n".join(_staged_text(path).splitlines()[:MARKER_HEADER_LINES])
        moved |= set(REPRO_MARKER.findall(header))
    return moved - left


#: A line that states what a test expects, or marks it as a repro: an assertion opener or matcher in
#: TS (`expect(`, `.toBe(`, `.not.toEqual(`), Python (`assert`, `pytest.raises`, `self.assert…(`) or
#: Julia (`@test`, `@test_throws`, `@test_broken`), or the marker itself.
ASSERTION_LINE = re.compile(r"\bexpect\s*\(|\.to[A-Z]\w*\s*\(|\bassert\w*\b|\braises\s*\(|@test\w*\b|RESULT-REVIEW:")


def _assertion_lines(text: str) -> list[str]:
    return sorted(line.strip() for line in text.splitlines() if ASSERTION_LINE.search(line))


def _assertions_kept(path: str) -> bool:
    """The commit edits this held file but keeps every line that states what it expects — a fake
    backend's reply reshaped, an import moved, a new test added beside the repro. Not what the gate
    guards: the repro still expects the same thing. A line it changed or dropped is an edit; one it
    only adds is not. A deleted or renamed file (nothing staged at the old path) is never kept."""
    staged = _staged_text(path)
    if not staged:
        return False
    left = _collections.Counter(_assertion_lines(staged))
    left.subtract(_assertion_lines(_head_text(path)))
    return all(n >= 0 for n in left.values())


def changed_repros(message: str = "") -> list[tuple[str, str]]:
    """(slug, path) of each result-review repro the staged change edits and `message` doesn't tag (`reviewer_test_gate`)."""
    pairs = {(s, o) for s, o, _ in _parse_pairs(message)}
    changed = _staged_changed_files()
    relocated = _relocated_slugs(changed)
    return sorted({(slug, path) for path in changed if not _assertions_kept(path)
                   for slug in REPRO_MARKER.findall(_head_text(path))
                   if (slug, "false_positive") not in pairs and slug not in relocated})


def held_tests_main() -> int:
    """`--held-tests`: gate 4 on the staged change before it is reviewed, with no tag counted. Prints each repro it edits, and
    is 1 when there is one. The night's fixer asks this at the start of a review round (`auto_fix.held_tests`)."""
    held = changed_repros()
    for slug, path in held:
        print(f"`{path}` holds the repro for `{slug}`")
    return 1 if held else _EXIT_ALLOW


def reviewer_test_gate(message: str) -> str | None:
    """Gate 4: the author may fix the code, never the result review's test. A commit that edits,
    renames or deletes a file carrying `RESULT-REVIEW: <slug>` needs `[<slug>: false_positive:
    <reason>]` in its message, and the nightly verify then checks whether the wrong result is back (`agent_found.edited_repros`) —
    unless the commit moves the repro into a file of its own (`_relocated_slugs`), or leaves every
    assertion line it had in place, adding only new ones (`_assertions_kept`)."""
    held = changed_repros(message)
    if not held:
        return None
    listed = "\n".join(f"  - `{path}` holds the repro for `{slug}`" for slug, path in held)
    return (f"This commit changes the result review's own test:\n{listed}\n"
            "Fix the code, not the repro. If the repro expects the wrong thing, say so with "
            "`[<slug>: false_positive: <reason>]` — once it is merged, the nightly judge checks whether the wrong result is back. "
            "Bypass in emergencies with `CECELIA_SKIP_RECITAL_CHECK=1 git commit …`.")


def log_reviewer_test_edits(message: str, *, pr: str | None, commit: str | None, branch: str | None) -> None:
    """One `result_review_test_edited` row per repro this commit changes under a `false_positive` tag.
    Its own event, not just the resolution row: a resolution counts only on the finding's branch, and
    a repro is often edited on a later one. Verify answers each once it is merged
    (`agent_found.edited_repros`)."""
    reasons = {s: r for s, o, r in _parse_pairs(message) if o == "false_positive"}
    for path in _staged_changed_files():
        for slug in sorted(set(REPRO_MARKER.findall(_head_text(path)))):
            if slug in reasons:
                append_event("result_review_test_edited", {"slug": slug, "file": path, "reason": reasons[slug]},
                             pr=pr, commit=commit, branch=branch)


def commit_msg_main(message_path: str) -> int:
    """git `commit-msg` hook: run the gates on the real message, then write resolutions.

    Git runs this at the worktree top level with HEAD still at the parent, so the SHA and
    branch `git_context` reads are the commit's own — no cwd guessing. Non-zero exit aborts
    the commit and git prints our stderr.
    """
    if os.environ.get("CECELIA_SKIP_RECITAL_CHECK") == "1" or _in_sequencer_commit():
        return _EXIT_ALLOW
    try:
        _load_settings()   # the log's place is in there: unread, every finding would look answered
    except SettingsError as e:
        print(f"check_commit_recital: BLOCKED — {e}", file=sys.stderr)
        return 1
    message = _read_message(message_path)
    reason = agent_recital_gate(message) or check(message) or reviewer_test_gate(message)
    if reason is not None:
        print(f"check_commit_recital: BLOCKED — {reason}", file=sys.stderr)
        return 1
    # Best-effort: log failures don't block the commit.
    pr, head_sha, branch = _current_pr(), _current_head_sha(), _current_branch()
    write_resolutions(message, pr=pr, commit=head_sha, branch=branch)
    log_reviewer_test_edits(message, pr=pr, commit=head_sha, branch=branch)
    attribution.stamp_commit_msg(message_path)  # Claude-Model / -Code / -Session trailers
    return _EXIT_ALLOW


#: Ways a `git commit` command skips or redirects the commit-msg hook.
_SKIPS_HOOKS = re.compile(r"(?:^|\s)(?:--no-verify|-n)(?=\s|$)|core\.hooksPath")

#: What makes a toplevel a checkout the recital guards: its settings file, or this hook's own file in a
#: worktree from before the settings. Any other repo has neither: a bare `.githooks/` dir is a common
#: convention, so it alone would mis-claim one.
_RECITAL_MARKERS = (pathlib.Path(SETTINGS_FILE), pathlib.Path(".claude") / "hooks" / "check_commit_recital.py")

#: A `cd` / `cd <dir>` step in `mask_quoted` text — its argument runs to the next separator.
_CD_STEP = re.compile(r"(?:^|[;&|(\n])\s*cd(?:[ \t]+([^;&|)\n]*))?(?=[;&|)\n]|$)")


def _static_path(arg: str, base: str) -> str | None:
    """`arg` (one shell word, still quoted) resolved against `base`, or None when it isn't a
    literal path — an unexpanded variable, a command substitution, `cd -`, several words."""
    try:
        words = [w for w in shlex.split(arg) if w not in ("-P", "-L", "--")]
    except ValueError:
        return None
    if not words:
        return os.path.expanduser("~")
    if len(words) > 1 or words[0] == "-":
        return None
    path = os.path.expandvars(os.path.expanduser(words[0]))
    if "$" in path or "`" in path:
        return None
    return os.path.normpath(os.path.join(base, _native_path(path)))


def _native_path(path: str, windows: bool = os.name == "nt") -> str:
    """Git Bash (Claude Code's shell on Windows) spells `C:\\x` as `/c/x`; Python would read that
    as `\\c\\x` on the current drive. Map the drive prefix back; elsewhere `/c/x` is a real path."""
    m = re.match(r"/([A-Za-z])(?=/|$)", path)
    return f"{m.group(1).upper()}:/{path[3:]}" if windows and m else path


def _commit_target(command: str, start: int, segment: str, cwd: str | None) -> str | None:
    """The directory the `git commit` `segment` (at offset `start` in `command`) runs in, or None
    when the command text doesn't pin it down.

    Session cwd, then every `cd` before the segment in order, then the segment's own `-C` dirs
    (git composes repeated `-C`). `--git-dir` / `--work-tree` / `GIT_DIR=` / `GIT_WORK_TREE=`
    point git away from its cwd, so they leave it unresolved. A `cd` inside an earlier `( … )`
    subshell is still applied — modelling shell grouping from text is not worth its edge cases.
    """
    if re.search(r"--git-dir|--work-tree|\bGIT_(?:DIR|WORK_TREE)=", mask_quoted(command)):
        return None
    where = cwd or os.getcwd()
    for m in _CD_STEP.finditer(mask_quoted(command[:start])):
        where = _static_path(command[slice(*m.span(1))] if m[1] else "", where)
        if where is None:
            return None
    sub = re.search(r"\scommit(?=\s|$)", segment) if segment.startswith("git") else None  # the subcommand, not `-c commit.gpgsign=…`
    try:
        words = shlex.split(segment[: sub.start()] if sub else segment)
    except ValueError:
        return None
    for i, word in enumerate(words):
        if word == "-C":
            if i + 1 >= len(words):
                return None
            where = _static_path(shlex.quote(words[i + 1]), where)
            if where is None:
                return None
    return where


def _has_recital(target: str) -> bool:
    """True if `target` sits inside a clone or worktree with the recital (see `_RECITAL_MARKERS`)."""
    top = _git("rev-parse", "--show-toplevel", cwd=target)
    return top is not None and any((pathlib.Path(top) / m).is_file() for m in _RECITAL_MARKERS)


def guard(command: str, cwd: str | None) -> str | None:
    """PreToolUse guard: None to allow, else why this `git commit` would dodge the git hook.

    Only commits into a cecelia checkout are checked: the guard sees every Bash call of a session
    started here, including commits in unrelated repos, where `.githooks` can never be set. Each
    commit's directory comes from `_commit_target`; when the text doesn't pin it down, the
    session cwd is checked as if it were cecelia (fail closed).

    Text-matching is fine here because a false positive only BLOCKS (the agent rewrites the
    command); it never writes to the log, which is what the old in-command checks got wrong.
    """
    # `git [-c k=v …] commit …` segments; only their own flags count (`&& head -n 5` doesn't).
    # Read twice: a stray quote in a heredoc message cuts the segment short of the flags after it, and a
    # commit inside a heredoc (`bash <<EOF`) is only in the raw text.
    for m in itertools.chain(*map(_GIT_COMMIT_SEGMENT.finditer, (command, mask_heredocs(command)))):
        seg = m.group(0)
        target = _commit_target(command, m.start(), seg, cwd)
        if target is not None and not _has_recital(target):
            continue
        where = cwd if target is None else target
        if _SKIPS_HOOKS.search(seg):
            return ("this `git commit` skips the recital git hook (`--no-verify` / `-n` / a "
                    "`core.hooksPath` override). Commit normally; for a real emergency use "
                    "`CECELIA_SKIP_RECITAL_CHECK=1 git commit …`.")
        hooks_path = _git("config", "--get", "core.hooksPath", cwd=where)
        in_repo = _git("rev-parse", "--git-dir", cwd=where) is not None
        if in_repo and hooks_path != _HOOKS_PATH:
            return (f"the recital git hook isn't active in this clone (`core.hooksPath` is "
                    f"{hooks_path or 'unset'}, needs `{_HOOKS_PATH}`). Run "
                    f"{_command('install_hooks', where)} once, then retry.")
    return None


def _recital_targets(pattern: re.Pattern, command: str, cwd: str | None):
    """`(segment, dir)` for each `pattern` segment that runs in a cecelia checkout."""
    for m in pattern.finditer(command):
        target = _commit_target(command, m.start(), m.group(0), cwd)
        if target is not None and _has_recital(target):
            yield m.group(0), target


def stamp_commits(command: str, cwd: str | None, event: dict) -> None:
    """Record the calling model for the `commit-msg` hook of each cecelia checkout committed to
    (`claude_attribution`: the git hook's env can't tell a subagent's model from its parent's)."""
    for _, target in _recital_targets(_GIT_COMMIT_SEGMENT, command, cwd):
        attribution.record(event, target)


def _pr_segments(command: str, cwd: str | None):
    """`(segment, dir, offset, project)` for each PR-writing segment that acts on a repo with the recital: run in
    its checkout, or naming its GitHub repo with `-R`: the one the command runs in, or this hook's own from
    anywhere. `dir` is None when the text doesn't pin it down; `project` is where its rules are read."""
    slugs = None
    for m in attribution.GH_PR_SEGMENT.finditer(command):
        seg, repo = _close_paren(m.group(0)), attribution.repo_flag(m.group(0))
        target = _commit_target(command, m.start(), seg, cwd)
        if repo:
            if slugs is None:
                known = ([cwd] if cwd and _has_recital(cwd) else []) + [str(_REPO_ROOT)]
                slugs = [((origin_slug(d) or "").lower(), d) for d in known]
            project = next((d for slug, d in slugs if slug == repo.lower()), None)
            if project:
                yield seg, target, m.start(), project
        elif target is None or _has_recital(target):
            yield seg, target, m.start(), target or cwd


def _close_paren(segment: str) -> str:
    """`segment` up to the `)` that closes the `$(` or subshell it runs in."""
    depth = 0
    for i, c in enumerate(mask_quoted(segment)):
        depth += (c == "(") - (c == ")")
        if depth < 0:
            return segment[:i]
    return segment


#: The steps that may run before a PR or reply is sent in one command: without a redirect or `--output`, none can
#: write the body file.
_STEP_BEFORE = re.compile(r"_*|cd\b.*|\w+=\S*|(?:tail|head|grep|echo|sleep)\b.*"
                          r"|git(?:\s+-C\s+\S+)?\s+(?:add|commit|push|fetch|status|log|rev-parse|rev-list)\b.*")
_HARMLESS_REDIRECT = re.compile(r"\d?>&\d|(?:&|\d)?>\s*/dev/null")


def _reply_segments(command: str, cwd: str | None):
    """`(segment, dir, offset)` for each comment, review or issue segment, on any repo."""
    for m in attribution.GH_REPLY_SEGMENT.finditer(command):
        seg = _close_paren(m.group(0))
        yield seg, _commit_target(command, m.start(), seg, cwd), m.start()


def read_guard(command: str, cwd: str | None) -> str | None:
    """None to allow, else why the PR description, comment or issue this command sends can't be read before it runs.
    The guard runs first, so a file an earlier step writes would be judged by what was there before it. A segment inside
    quoted text or a heredoc (a search for `gh pr create`, a doc) is not a command and passes."""
    shown = mask_quoted(command)
    found = [(*x[:3], attribution._PULLS_ENDPOINT) for x in _pr_segments(command, cwd)]
    found += [(*x, attribution.REPLY_ENDPOINT) for x in _reply_segments(command, cwd)]
    for seg, target, at, endpoint in found:
        if not shown.startswith("gh", at):
            continue
        reason = attribution.unreadable(seg, target, endpoint)
        path = attribution.body_path(seg, endpoint)
        if reason is None and path is None:
            continue   # no file to write first
        before = _HARMLESS_REDIRECT.sub("", re.sub(r"\$\(\s*$", "", shown[:at]))
        steps = [s.strip() for s in re.split(r"[;&|\n(){}]+", before)]
        name = pathlib.PurePath(path or "").name   # also in quotes: `echo "$(cp new.md pr.md)"`
        if re.search(r">|\$\(|`|--output\b", before) or (name and name in command[:at]) or not all(map(_STEP_BEFORE.fullmatch, steps)):
            return reason or ("this command does something else before it sends the body, which could still change the "
                              f"file; this check runs before any of it. {attribution.OWN_STEP}")
        if reason is not None:
            return reason
    return None


def _pr_rules(target: str | None) -> PullRequests:
    """What the project at `target` asks of a PR description; the defaults when its file can't be read."""
    try:
        return _load_settings(pathlib.Path(target) if target else None).pull_requests
    except SettingsError:
        return PullRequests()


def length_guard(command: str, cwd: str | None) -> str | None:
    """None to allow, else how far over the limit this PR description is (`pr_length`)."""
    for seg, target, _, project in _pr_segments(command, cwd):
        reason = pr_length.problem(attribution._body(seg, target or cwd or os.getcwd()), _pr_rules(project))
        if reason is not None:
            return reason
    return None


def pr_footer_guard(command: str, cwd: str | None, event: dict) -> str | None:
    """None to allow, else why this `gh pr create|edit` / `gh api …/pulls` body doesn't name the
    model writing it."""
    stamp = None
    for seg, target, _, _ in _pr_segments(command, cwd):
        stamp = stamp if stamp is not None else attribution.caller_stamp(event)
        reason = attribution.pr_body_problem(seg, target or cwd or os.getcwd(), stamp)
        if reason is not None:
            return reason
    return None


def leftover_guard(command: str, cwd: str | None) -> str | None:
    """None to allow, else which lines of this `gh pr create|edit` / `gh api …/pulls` body say a
    defect was left unfixed without naming its issue, slug or reason (`pr_leftovers`)."""
    for seg, target, _, project in _pr_segments(command, cwd):
        reason = leftovers.problem(attribution._body(seg, target or cwd or os.getcwd()), _pr_rules(project))
        if reason is not None:
            return reason
    return None


def record_requests(command: str, cwd: str | None, event: dict) -> None:
    """Record the ask behind each `gh pr create` into a cecelia checkout in the request ledger's
    local store (`claude_attribution.record_request`). Never blocks: any error is swallowed."""
    try:
        for seg, target, _, _ in _pr_segments(command, cwd):
            if target is not None:
                attribution.record_request(seg, target, event)
    except Exception:  # noqa: BLE001 — fail open
        pass


def reply_guard(command: str, cwd: str | None, event: dict) -> str | None:
    """None to allow, else why this comment / review lacks the public-reply attribution naming the
    model. Not scoped to cecelia checkouts: a reply on any repo goes out under the owner's name."""
    stamp = None
    for seg, target, _ in _reply_segments(command, cwd):
        stamp = stamp if stamp is not None else attribution.caller_stamp(event)
        reason = attribution.reply_problem(seg, target or cwd or os.getcwd(), stamp)
        if reason is not None:
            return reason
    return None


def main(argv: list[str] | None = None) -> int:
    argv = sys.argv[1:] if argv is None else argv
    if len(argv) == 2 and argv[0] == "--commit-msg":
        return commit_msg_main(argv[1])
    if argv == ["--held-tests"]:
        return held_tests_main()

    data = _load_tool_call()
    if data.get("tool_name") != "Bash":
        return _EXIT_ALLOW
    command, cwd = join_continued_lines(data.get("tool_input", {}).get("command", "")), data.get("cwd")
    record_requests(command, cwd, data)
    reason = (guard(command, cwd) or read_guard(command, cwd) or length_guard(command, cwd) or pr_footer_guard(command, cwd, data) or leftover_guard(command, cwd)
              or reply_guard(command, cwd, data))
    if reason is not None:
        print(f"check_commit_recital: BLOCKED — {reason}", file=sys.stderr)
        return _EXIT_BLOCK
    stamp_commits(command, cwd, data)
    return _EXIT_ALLOW


if __name__ == "__main__":
    sys.exit(main())
