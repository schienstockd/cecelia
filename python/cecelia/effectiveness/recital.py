"""Recital orchestrator — the single entry point for pre-commit reviewer discipline.

Spawns the reviewers (fanout audit + convention check, plus the result review when the diff touches
a result path, and the plan review when it adds to a parked plan) via `claude -p` subprocess, runs the
mechanical checks (inventory coverage, maintainability lint, changelog, licence), emits log
events atomically with the runs, and produces formatted recital text ready to paste into the
commit message. Replaces the manual "agent spawns subagents, agent formats, agent emits"
protocol previously described in `CLAUDE.md` — by centralising the whole thing in code, none
of the steps can be silently skipped in autonomous mode. Documented failure that motivated
this: four consecutive reviewer runs in one session where the parent agent skipped the log
emission step every time, leaving zero rows in `~/.cecelia-effectiveness/events.jsonl`.

Usage (from an agent, via the CLI wrapper):

    pixi run recital

which reads `git diff --staged`, spawns the reviewers, emits `_run` events and one
`_finding` event per outcome-tagged reviewer bullet, and prints the recital body — with a
`[slug]` prefixed to each outcome-tagged finding line so the author can paste the slug into
the commit message inside a `[slug: outcome]` pair. Full design in
`docs/todo/FINDINGS_EMISSION_PLAN.md`.

Test seam: `run_recital(diff, claude_runner=fake)` bypasses real claude spawning. Same pattern
as `api/test/suite/kiwi_turn.jl`'s fake engine.

Not built here (deferred to later phases of FINDINGS_EMISSION_PLAN.md):
- Escape-valve detection (docs-only / no-additions / tests-only). v1 always spawns both;
  reviewers' own short-circuit handles empty cases.
- Hook parses `[slug: outcome]` pairs and writes `_finding_resolved` rows (P3).
- Rollup renders per-finding rows with PR links (P2).
"""
from __future__ import annotations

import concurrent.futures
import fnmatch
import hashlib
import inspect
import json
import os
import pathlib
import re
import shutil
import subprocess
import sys
import time
import typing as _t

from .log import SLUG_EVENTS, SLUG_PATTERN, append_event  # SLUG_PATTERN re-exported: the commit hook imports it here
from .settings import Check, SettingsError, declared_checks, function as settings_function, load as load_settings
from cecelia.utils.atomic_io import write_json_atomic


#: Heads a reviewer's section when it errored: the recital still prints, stamp included, but that
#: reviewer didn't run (`judge-review --auto` stops on it rather than commit unreviewed).
ERROR_MARKER = "RECITAL SCRIPT ERROR"

#: One reviewer's error block as `_run_reviewer` writes it: the marker line, then its message up to
#: the next italic line (the section's `_<title>: not run …_` tail) or the end.
_ERROR_BLOCK = re.compile(r"> \*\*" + re.escape(ERROR_MARKER) + r"\*\* — (.*?)(?=\n\n_|\Z)", re.S)


#: Every tail of a reviewer that should have run and didn't starts `_<title>: not run`.
NOT_RUN = "not run"
#: The tail of a reviewer section whose reviewer errored.
ERRORED_TAIL = f"{NOT_RUN} — the reviewer errored"
#: A result review's own tail line saying it didn't run (errored, or no git dir). The commit hook
#: blocks an agent commit carrying one: a usage limit must not let a result-path change in
#: unreviewed. A whole line, so a finding that quotes the tail doesn't match.
RESULT_NOT_RUN = re.compile(rf"^_Result review: {NOT_RUN}\b[^\n]*_[ \t]*$", re.MULTILINE)


def reviewer_errors(body: str) -> list[str]:
    """The reviewer error messages in a recital body, and nothing else: the reviewers' findings sit
    in the same body and may quote anything (a limit's wording included)."""
    return _ERROR_BLOCK.findall(body)


class RecitalError(RuntimeError):
    """Raised when a reviewer subprocess fails hard (non-zero exit, timeout, missing CLI).

    Emission still happens in the finally-block above the raise, so the log records the
    attempt even when the reviewer failed.
    """


#: The outcome-tag-requiring markers per mechanism, per CLAUDE.md → Git & commits (only these
#: produce `_finding` rows, keeping the pending↔resolution contract 1:1 with the hook's tag-count
#: check). The hook's `_FINDING_MARKERS` is built from this. The project's own checks add theirs
#: (`settings.Check`); they have no advisory ones.
MARKERS: dict[str, tuple[str, ...]] = {
    "fanout": ("confirmed",),
    "convention": ("should reuse", "wrong home"),
    "result": ("reproduced",),
    "plan": ("wrong claim", "already exists", "design flaw"),
    **{c.name: c.markers for c in declared_checks() if c.markers},
}

#: Advisory markers — no `_finding` row, but still a finding the reader should see: each becomes an
#: `_advisory` row the console lists. The `TAGGABLE_ADVISORY` ones need an outcome tag all the same.
ADVISORY_MARKERS: dict[str, tuple[str, ...]] = {
    "fanout": ("plausible",),
    "convention": ("potential duplicate",),
    "result": ("inferred", "display"),
    "plan": ("scope", "answered", "unverified"),
}

#: Advisory markers that are reviewer findings about code: each gets a slug and needs its outcome tag
#: like a `MARKERS` one (its row carries `tag_required`, which the hook reads: `log.needs_tag`). A
#: finding nobody answers at commit is how a real bug ships unnoticed.
TAGGABLE_ADVISORY: dict[str, tuple[str, ...]] = {"fanout": ("plausible",), "convention": (), "result": ("inferred",),
                                                 "plan": ()}

_ADVISORY_TAG_NOTE = "_{Marker} notes need an outcome tag too: check each in the code, then answer it by its slug._"

#: Bullet-line grammar the reviewer prompts ask for:
#:   `- **file:LINE** — <prose> [**marker**]`
#: Reviewers drift from it in practice — line ranges (`:245-246`), line lists (`:11, :309`,
#: `:44,49`), backtick-wrapped paths, `**:` instead of `** —`. A strict regex silently dropped
#: every finding from 2026-09-28 on (11 of 29 across session history), so the parser is
#: tolerant: ANY bullet line carrying the marker is a finding. The location is best-effort —
#: first `file:LINE` wins, so `foo.jl:42` slugs the same with or without a trailing range.
_BULLET_RE = re.compile(rf"^[ \t]*[-*][ \t]+(?!\[{SLUG_PATTERN}\] )(.+)$", re.MULTILINE)
_LEAD_LOCATION_RE = re.compile(
    r"^\*\*`?([^*:`\s]+):(\d+)[^*]*?`?\*\*\s*[—–:-]?\s*(.*)$"
)
_ANY_LOCATION_RE = re.compile(r"`?([^\s*:`(),]+\.[A-Za-z0-9]+):(\d+)")


def _marker_tag_re(marker: str) -> re.Pattern:
    """The bracketed marker tag, tolerating trailing text inside the brackets — reviewers write
    `[**confirmed**]` but also `[**confirmed**, no action]` (session 290e2f6e, 2026-09-30: the
    exact-match parser dropped it, no slug, no log row, no warning)."""
    return re.compile(rf"\[\*\*{re.escape(marker)}\*\*[^\]\n]*\]")


#: Inline code span. A marker QUOTED in backticks is prose about the grammar, not a verdict — a
#: reviewer writing "counts `[**confirmed**, …]` the same way" became a finding (2026-09-30).
_CODE_SPAN_RE = re.compile(r"`[^`\n]*`")


def outside_code(text: str) -> str:
    """`text` with inline code spans blanked to spaces — same length, so match offsets still
    index the original. Public: the commit hook counts markers the same way (a marker quoted in
    backticks is prose, not a verdict, in a commit message too)."""
    return _CODE_SPAN_RE.sub(lambda m: " " * len(m.group(0)), text)


def _marker_bold_re(marker: str) -> re.Pattern:
    """Any bold marker, bracketed or not — the tripwire's count, so an unforeseen shape still
    surfaces as a PARSE WARNING instead of vanishing."""
    return re.compile(rf"\*\*{re.escape(marker)}\*\*")


class Finding(_t.NamedTuple):
    """A single outcome-tag-requiring finding parsed from a reviewer's output."""

    mechanism: str  # "fanout" | "convention" | "result"
    file: str
    line: int
    desc: str
    marker: str  # the literal marker text (e.g. "confirmed" / "should reuse")
    slug: str  # deterministic id — see `_slug`


def _slug(mechanism: str, file: str, line: int, marker: str, desc: str = "") -> str:
    """Deterministic short id for a finding, per Decision 3 of FINDINGS_EMISSION_PLAN.md.

    Same (mechanism, file, line, marker) → same slug across runs, so the author can quote a
    stale slug from a re-run of the recital without breaking correlation. sha1 truncated to
    8 hex chars — collision-safe at this cardinality (findings-per-PR ~O(10)); prefixed with
    a short mechanism tag for human readability in commit messages. `desc` joins the key only
    when no location parsed (`line == 0`), so location-less findings don't all collide.
    """
    key = f"{mechanism}|{file}|{line}|{marker}"
    if line == 0:
        key += f"|{desc}"
    digest = hashlib.sha1(key.encode("utf-8")).hexdigest()[:8]
    prefix = "conv" if mechanism == "convention" else next((p for p, n in SLUG_EVENTS.items() if n == mechanism), mechanism)
    return f"{prefix}-{digest}"


def _parse_bullet(body: str, mechanism: str, markers: _t.Sequence[str] | None = None) -> Finding | None:
    """Parse one bullet body (text after `- `); None if it carries none of `markers` (default:
    the mechanism's outcome markers). A bullet names one verdict, so the first marker wins."""
    for marker in (MARKERS[mechanism] if markers is None else markers):
        tags = list(_marker_tag_re(marker).finditer(outside_code(body)))
        if tags:
            break
    else:
        return None
    text = body
    for t in reversed(tags):  # cut only the real tags; a quoted one stays in the description
        text = text[:t.start()] + " " + text[t.end():]
    text = text.strip()
    m = _LEAD_LOCATION_RE.match(text)
    if m:
        file, line, desc = m.group(1), int(m.group(2)), m.group(3).strip()
    else:
        loc = _ANY_LOCATION_RE.search(text)
        file, line = (loc.group(1), int(loc.group(2))) if loc else ("?", 0)
        desc = text
    return Finding(
        mechanism=mechanism, file=file, line=line, desc=desc, marker=marker,
        slug=_slug(mechanism, file, line, marker, desc),
    )


def _parse_findings(output: str, mechanism: str,
                    markers: _t.Sequence[str] | None = None) -> list[Finding]:
    """Extract findings from a reviewer's raw output — outcome-tag-requiring ones by default,
    or those tagged with `markers` (e.g. `ADVISORY_MARKERS[mechanism]`).

    Every bullet line carrying one of the markers is one finding (see `_BULLET_RE`);
    commentary and short-circuits carry no marker and are ignored. Order-preserving.
    """
    findings = []
    for m in _BULLET_RE.finditer(output):
        f = _parse_bullet(m.group(1), mechanism, markers)
        if f is not None:
            findings.append(f)
    return findings


def slugged_findings(body: str) -> list[Finding]:
    """The findings of a printed recital body, by the slug each bullet leads with."""
    out = []
    for line in body.splitlines():
        m = _SLUG_LEAD_RE.match(line)
        if not m:
            continue
        text = _SLUG_LEAD_RE.sub("", line)
        slug = line[m.end(1) + 1:m.end() - 2]
        for mechanism in MARKERS:
            f = _parse_bullet(text, mechanism, (*MARKERS[mechanism], *TAGGABLE_ADVISORY.get(mechanism, ())))
            if f is not None:
                out.append(f._replace(slug=slug))
                break
    return out


def _inject_slugs(output: str, mechanism: str) -> str:
    """Prefix each finding bullet — and each `TAGGABLE_ADVISORY` one — with its slug, so the author
    can copy it verbatim into a `[slug: outcome]` pair. The reviewer's own text is kept as-is (ranges
    and all). Bullets already carrying a slug are skipped by `_BULLET_RE`."""
    markers = (*MARKERS[mechanism], *TAGGABLE_ADVISORY.get(mechanism, ()))

    def _sub(m: re.Match) -> str:
        f = _parse_bullet(m.group(1), mechanism, markers)
        return m.group(0) if f is None else f"- [{f.slug}] {m.group(1)}"

    return _BULLET_RE.sub(_sub, output)


def _unparsed_marker_count(output: str, findings: _t.Sequence[Finding],
                           markers: _t.Sequence[str]) -> int:
    """Bold `markers` occurrences that did NOT become a finding — off a bullet line, or in a
    shape the tag pattern doesn't know. Tripwire for the next grammar drift: surfaced in the
    recital body instead of dropping silently."""
    bold = sum(len(_marker_bold_re(mk).findall(outside_code(output))) for mk in markers)
    return bold - len(findings)


from .claude_cli import (  # noqa: E402
    LAST_MESSAGE_ENV, MEASURED_MODEL, RateLimited, failure_text, read_result, resolve_claude_bin)
from .claude_cli import models as _models  # noqa: E402
from .claude_cli import tokens as _tokens  # noqa: E402
from .git_context import current_branch as _current_branch  # noqa: E402
from .git_context import current_head_sha as _current_head_sha  # noqa: E402
from .git_context import current_pr as _current_pr  # noqa: E402  (kept near use for clarity)
from .git_context import git_dir as _git_dir  # noqa: E402
from .git_context import git_output as _git_output  # noqa: E402
from .agent_sandbox import SANDBOX_SETTINGS, WORKTREE_ROOT, agent_env  # noqa: E402
from cecelia.utils.proc_tree import run_tree  # noqa: E402
from .git_context import parse_diff as _parse_diff  # noqa: E402
from .git_context import repo_root as _repo_root  # noqa: E402


def _resolve_claude_bin() -> str:
    """The `claude` CLI via the shared `claude_cli.resolve_claude_bin`, or `RecitalError`."""
    resolved = resolve_claude_bin()
    if resolved is None:
        raise RecitalError("claude CLI not on PATH")
    return resolved


REVIEWER_MODEL = MEASURED_MODEL


class ReviewerReply(_t.NamedTuple):
    """One reviewer's answer and what it cost, as the CLI reported it. A runner may return a bare
    `str` instead (test fakes do): its row then carries no token counts."""
    text: str
    tokens: dict[str, int]
    cost_usd: float | None
    models: tuple[str, ...] = ()


def _default_runner(prompt: str, timeout: float = 180.0, *, cwd: str | None = None,
                    extra_args: _t.Sequence[str] = (), env: dict[str, str] | None = None) -> ReviewerReply:
    """Spawn `claude -p --output-format json`, prompt on stdin, and return its answer with the token
    counts and cost it reports. Raises `RecitalError` on failure.

    The prompt embeds the whole staged diff, so it goes over stdin, not argv: one argv string
    is capped at 128 KB on Linux (`MAX_ARG_STRLEN`) and the whole command line at 32 KB on
    Windows. A 2026-09-30 inventory backfill (long markdown lines) died with `E2BIG` here.
    """
    claude_bin = _resolve_claude_bin()
    # Reviewer turns load the user's MCP servers, which inherit `reviewer_env`: here it stops a throwaway
    # turn re-pairing the user's project (`CECELIA_OBSERVER_NO_PAIR`). Siblings: `scripts/judge/verify.py`, `scripts/agent_eval/run_overnight.py`.
    # `env` replaces the whole environment (a sandboxed agent's `agent_env`, credentials stripped).
    env = {**(env if env is not None else {**os.environ, **load_settings().reviewer_env}), **LAST_MESSAGE_ENV}
    try:
        # `run_tree`: a timeout kills claude's MCP servers and the tools it started too, not claude alone
        result = run_tree(
            [claude_bin, "-p", "--model", REVIEWER_MODEL, "--output-format", "json", *extra_args],
            input=prompt,
            cwd=cwd,
            env=env,
            text=True,
            timeout=timeout,
            encoding="utf-8",  # CLAUDE.md → Windows compatibility: default is cp1252 on Windows.
        )
    except subprocess.TimeoutExpired as e:
        raise RecitalError(f"claude timed out after {timeout}s") from e
    except OSError as e:
        # Spawn failure (E2BIG, ENOENT, permissions) → an errored `_run` row, not a traceback
        # that leaves the log with no trace of the attempt.
        raise RecitalError(f"claude could not be spawned: {e}") from e

    stderr, stdout = (result.stderr or "").strip(), (result.stdout or "").strip()
    try:
        out = read_result(result)
        said = None if result.returncode == 0 and not out.get("is_error") and isinstance(out.get("result"), str) \
            else failure_text(result, out) if out else stdout[-400:]
    except RateLimited as e:   # still a reviewer error here: the run row logs it, `auto_fix` reads the limit
        said = str(e)
    if said is not None:
        # A usage limit or API error is reported on stdout, often with stderr empty: show both, so a
        # warning on stderr can't hide the limit on stdout from `rate_limit` downstream.
        detail = "\n".join([*([f"stderr:\n{stderr}"] if stderr else []),
                            *([f"stdout:\n{said}"] if said else [])]) or "no output"
        raise RecitalError(f"claude exited {result.returncode}; {detail}")
    cost = out.get("total_cost_usd")
    return ReviewerReply(out["result"].strip(), _tokens(out),
                         float(cost) if isinstance(cost, (int, float)) else None, tuple(_models(out)))


def _reviewer_prompt(doc_path: str, diff: str) -> str:
    """Build the prompt handed to `claude -p`. Delegates the reviewer instructions to the doc
    (claude reads it), so the prompt stays a single source of truth. Explicit directive: emit
    ONLY findings + evidence — no tail line, no mechanism prose — because recital wraps its
    own tail line and evidence-fold headers around what the subagent returns."""
    return (
        f"Read `{doc_path}` and follow the 'Reviewer prompt' section verbatim against the "
        f"staged diff below. Output ONLY the findings + evidence body — do NOT emit the "
        f"`_..._` tail line or any mechanism prose. The caller wraps its own tail and "
        f"evidence-fold headers around your output.\n\n---\n\n{diff}"
    )


#: Reviewer might still emit its own tail line despite the directive (model non-determinism).
#: Strip trailing patterns like `_Convention check: run_` / `_Fanout audit: run_` /
#: `_Sibling-call audit: run_` so the recital's own tail isn't a duplicate.
_STRIP_TRAILING_TAIL = re.compile(
    r"\n?\s*_(?:Fanout audit|Sibling-call audit|Convention check|Result review|Plan review):\s*[^\n_]+_\s*$"
)


#: Each reviewer's last round on this change, in `<git dir>/recital-rounds/<mechanism>.json`.
ROUNDS_DIR = "recital-rounds"


class Rounds(_t.NamedTuple):
    """What a repeat round needs: where the last round is kept, which change this is (branch @
    parent SHA: a commit starts a new change), and the staged tree being reviewed (`git write-tree`).
    Why rounds exist: `docs/ai-assist/FANOUT_AUDIT.md` → *Repeat rounds*."""
    dir: pathlib.Path
    change: str
    tree: str


def _last_round(rounds: Rounds | None, mechanism: str) -> dict | None:
    """The reviewer's last round on this same change, or None (first round, or a new change)."""
    if rounds is None:
        return None
    try:
        last = json.loads((rounds.dir / f"{mechanism}.json").read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return None
    return last if isinstance(last, dict) and last.get("change") == rounds.change else None


def _save_round(rounds: Rounds | None, mechanism: str, section: str, earlier: list[str],
                probed: list[list[str]]) -> None:
    """Keep this round for the next: its tree, its section (reused if nothing changes), every
    finding bullet so far on this change (the next round is told not to repeat them), and the
    files each round reproduced a new finding in (`_probe_note`)."""
    if rounds is None:
        return
    try:
        rounds.dir.mkdir(parents=True, exist_ok=True)
        write_json_atomic(rounds.dir / f"{mechanism}.json",
                          {"change": rounds.change, "tree": rounds.tree, "section": section,
                           "earlier": earlier, "probed": probed})
    except OSError:  # best-effort: the next round is then a full one
        pass


def _reused_round(rounds: Rounds | None, mechanism: str, title: str, event_name: str, *,
                  pr: str | None, commit: str | None, branch: str | None) -> str | None:
    """The last round's section when the staged tree hasn't changed since, logged as a reuse."""
    last = _last_round(rounds, mechanism)
    if last is None or rounds is None or last.get("tree") != rounds.tree or not last.get("section"):
        return None
    append_event(event_name, {"duration_s": 0.0, "escape_valve": "unchanged_diff"},
                 pr=pr, commit=commit, branch=branch)
    return last["section"].replace(f"_{title}: run_", f"_{title}: run — reused, staged diff unchanged_")


def _tree_delta(old_tree: str, new_tree: str) -> str | None:
    """`git diff` between two staged trees: what changed since the last round. None when git
    can't say (a tree pruned by `git gc`): the round is then a full one. Non-UTF-8 text decodes
    with `errors="replace"`, as `scripts/recital.py` reads the full staged diff, so such a file
    doesn't turn every repeat round into a full one."""
    return _git_output("diff", old_tree, new_tree, errors="replace")


def _delta_note(delta: str, earlier: _t.Sequence[str]) -> str:
    """Appended to a repeat round's prompt, after the full diff."""
    listed = "\n".join(earlier) if earlier else "(none)"
    return (
        "\n\n---\n\nREPEAT ROUND. The full staged diff above was reviewed in an earlier round on "
        "this change, and the author has changed it since. Review only what the change since that "
        "round (below) adds, removes or breaks; read the full diff above as context. Do not report "
        "again anything already reported (listed below), and report a finding outside the change "
        "below only if that change caused it.\n\nAlready reported:\n"
        f"{listed}\n\nChange since the earlier round:\n\n{delta}"
    )


def _finding_lines(section: str, mechanism: str) -> list[str]:
    """The section's finding bullets (any marker, slug included), not its evidence bullets."""
    tags = [_marker_tag_re(m) for m in (*MARKERS[mechanism], *ADVISORY_MARKERS[mechanism])]
    return [ln for ln in section.splitlines()
            if re.match(r"[ \t]*[-*][ \t]", ln) and any(t.search(outside_code(ln)) for t in tags)]


#: Rounds on one change that each reproduce a new result-review finding in the same file before
#: recital points the author at `RESULT_REVIEW.md` → *When rounds don't converge*. Backtest on the
#: logged rounds: a heuristic probed with a new made-up input every round hit one file in 5 rounds;
#: real bugs found across rounds hit a file in at most 2.
PROBE_ROUNDS = 3

_SLUG_LEAD_RE = re.compile(rf"^([ \t]*[-*][ \t]+)\[{SLUG_PATTERN}\] ")


def _probed_files(last: dict | None, mechanism: str, bullets: _t.Sequence[str]) -> list[list[str]]:
    """Per round on this change, the files a new outcome-tagged finding sits in; this round's
    appended. Only the result review counts: its findings are inputs that break the code."""
    probed = [list(r) for r in (last.get("probed") or [])] if last else []
    if mechanism != "result":
        return probed
    seen = set(last.get("earlier") or []) if last else set()  # a full round re-reports old ones
    files = {f.file for b in bullets if b not in seen
             for f in _parse_findings(_SLUG_LEAD_RE.sub(r"\1", b), mechanism) if f.file != "?"}
    return probed + [sorted(files)]


def _probe_note(probed: list[list[str]]) -> str | None:
    """The stop-rule pointer, when this round's file had new reproduced inputs in `PROBE_ROUNDS`+
    rounds on the change. A pointer, not a verdict: the author checks whether it's the pattern."""
    hot = [f for f in (probed[-1] if probed else []) if sum(f in r for r in probed) >= PROBE_ROUNDS]
    if not hot:
        return None
    files = ", ".join(f"`{f}`" for f in hot)
    return (f"_Repeat probing: {files} got a new reproduced input in {PROBE_ROUNDS} or more rounds on "
            "this change. If each fix added a branch for a made-up input, stop adding branches: "
            f"`{load_settings().reviewers['result']}` → *When rounds don't converge*._")


def _run_reviewer(
    *,
    event_name: str,
    finding_event_name: str,
    advisory_event_name: str,
    mechanism: str,
    title: str,
    tail_none: str,
    doc_path: str,
    diff: str,
    claude_runner: _t.Callable[[str], str | ReviewerReply],
    pr: str | None,
    commit: str | None,
    branch: str | None,
    prompt: str | None = None,
    run_extra: dict | None = None,
    rounds: Rounds | None = None,
) -> str:
    """Spawn one reviewer, emit its `_run` + per-finding events, format its recital section.
    `prompt` replaces the doc-plus-diff default; `run_extra` joins the `_run` row's payload.
    With `rounds`, a repeat round on the same change reuses the last section when the staged tree
    is unchanged, else reviews only the change since that round."""
    reused = _reused_round(rounds, mechanism, title, event_name, pr=pr, commit=commit, branch=branch)
    if reused is not None:
        return reused
    last = _last_round(rounds, mechanism)
    earlier: list[str] = list(last.get("earlier") or []) if last else []
    prompt = _reviewer_prompt(doc_path, diff) if prompt is None else prompt
    delta = _tree_delta(last["tree"], rounds.tree) if last and rounds and last.get("tree") else None
    if delta:
        prompt += _delta_note(delta, earlier)
        run_extra = {**(run_extra or {}), "round": "delta", "delta_chars": len(delta)}
    else:
        earlier = []  # a full round re-reviews everything: nothing earlier to carry
    section = _review_section(
        event_name=event_name, finding_event_name=finding_event_name,
        advisory_event_name=advisory_event_name, mechanism=mechanism, title=title,
        tail_none=tail_none, claude_runner=claude_runner, pr=pr, commit=commit, branch=branch,
        prompt=prompt, run_extra=run_extra)
    if section.endswith(f"_{title}: {ERRORED_TAIL}_"):  # the tail, not a finding quoting the marker
        return section  # not kept: the next round must be a real one
    new = [b for b in _finding_lines(section, mechanism) if b not in earlier]
    probed = _probed_files(last, mechanism, new)
    if earlier:
        section = (f"_{title} — {_EARLIER} (already logged; tag them as usual):_\n\n"
                   + "\n".join(earlier) + "\n\n" + section)
    note = _probe_note(probed)
    if note:
        section += "\n\n" + note
    _save_round(rounds, mechanism, section, earlier + new, probed)
    return section


#: What a repeat round says over the findings of the rounds before it.
_EARLIER = "earlier rounds on this change"
_EARLIER_PART = re.compile(rf"^_[^\n]* — {_EARLIER} [^\n]*\n(?:\n|- [^\n]*\n)*", re.M)


def this_round(body: str) -> str:
    """A recital body without the findings it repeats from earlier rounds, whose lines are of the diff those read."""
    return _EARLIER_PART.sub("", body)


def _review_section(
    *,
    event_name: str,
    finding_event_name: str,
    advisory_event_name: str,
    mechanism: str,
    title: str,
    tail_none: str,
    claude_runner: _t.Callable[[str], str | ReviewerReply],
    pr: str | None,
    commit: str | None,
    branch: str | None,
    prompt: str,
    run_extra: dict | None,
) -> str:
    """One spawn: the reply, its `_run`, `_finding` and `_advisory` rows, and the formatted section."""
    start = time.monotonic()
    error: str | None = None
    output: str = ""
    reply: str | ReviewerReply = ""
    try:
        reply = claude_runner(prompt)
    except RecitalError as e:
        error = str(e)

    duration = time.monotonic() - start
    payload: dict = {"duration_s": round(duration, 2), **(run_extra or {})}
    if isinstance(reply, ReviewerReply):
        output = reply.text
        payload["tokens"] = reply.tokens
        if reply.cost_usd is not None:
            payload["cost_usd"] = round(reply.cost_usd, 4)
        if reply.models:
            payload["models"] = list(reply.models)
    else:
        output = reply
    if error is not None:
        payload["error"] = error
    append_event(event_name, payload, pr=pr, commit=commit, branch=branch)

    if error is not None:
        # Not `tail_none`: "no audit needed" under an error would say the reviewer ran and cleared it.
        return (
            f"_{title} (evidence):_\n\n> **{ERROR_MARKER}** — {error}\n\n"
            f"_{title}: {ERRORED_TAIL}_"
        )

    stripped = output.strip()

    # Short-circuit detection — reviewer replied with the "no X needed" tail directly.
    # Two shapes both count: wrapped `_no fanout audit needed_` (passes through verbatim as the
    # tail — the reply IS the tail line) and bare `no fanout audit needed` (wrapped with the
    # standard `_<title>: <verdict>_` frame). The bare match also accepts the pre-rename
    # "no sibling-call audit needed" wording — the reviewer may still emit it from muscle memory
    # or an older cached prompt. Single-line reply only.
    if "\n" not in stripped:
        wrapped = stripped.startswith("_") and stripped.endswith("_")
        bare = stripped.strip("_").strip().lower()
        short_circuit_wordings = {tail_none.lower(), "no sibling-call audit needed"}
        if bare in short_circuit_wordings:
            if wrapped:
                return stripped
            return f"_{title}: {tail_none}_"

    # Parse outcome-tag-requiring findings and emit one `_finding` row per (Decision 2 of
    # FINDINGS_EMISSION_PLAN.md — written pre-commit as pending, i.e. no `outcome` field;
    # log.py's UnknownOutcomeError check only fires when outcome is *present*-and-unknown).
    findings = _parse_findings(stripped, mechanism)
    for f in findings:
        append_event(
            finding_event_name,
            {"file": f.file, "line": f.line, "desc": f.desc, "slug": f.slug, "marker": f.marker},
            pr=pr,
            commit=commit,
            branch=branch,
        )
    advisories = _parse_findings(stripped, mechanism, ADVISORY_MARKERS[mechanism])
    for f in advisories:
        append_event(
            advisory_event_name,
            {"file": f.file, "line": f.line, "desc": f.desc, "marker": f.marker,
             **({"slug": f.slug, "tag_required": True} if f.marker in TAGGABLE_ADVISORY[mechanism] else {})},
            pr=pr,
            commit=commit,
            branch=branch,
        )

    # Inject slugs so the author can copy each into a `[slug: outcome]` pair in the commit
    # message: the findings and the `TAGGABLE_ADVISORY` notes.
    slugged = _inject_slugs(stripped, mechanism)

    # Defensive strip: even with the "no tail line" directive in the prompt, the subagent
    # sometimes still emits one. Remove trailing `_<title>: <verdict>_` so the recital's
    # wrapper tail isn't a duplicate.
    cleaned = _STRIP_TRAILING_TAIL.sub("", slugged).rstrip()

    unparsed = _unparsed_marker_count(stripped, findings, MARKERS[mechanism])
    if unparsed > 0:
        cleaned += (
            f"\n\n> **RECITAL PARSE WARNING** — {unparsed} finding marker(s) are not in a "
            "`- …[**marker**]` bullet the parser knows, so they got no slug and no log row. Tag each with the legacy "
            "bare form in the commit message, and report the reviewer output shape."
        )
    unparsed_adv = _unparsed_marker_count(stripped, advisories, ADVISORY_MARKERS[mechanism])
    if unparsed_adv > 0:
        cleaned += (
            f"\n\n> **RECITAL PARSE WARNING** — {unparsed_adv} advisory marker(s) are not in a "
            "`- …[**marker**]` bullet the parser knows, so they got no log row and won't show on "
            "the console. Answer a plausible or inferred one in the commit message, and report the "
            "reviewer output shape."
        )

    if mechanism == "result" and findings:
        cleaned += ("\n\n_Each reproduced finding: commit its repro as a test, as its own file, with a "
                    "`RESULT-REVIEW: <slug>` comment, then fix the code. The commit hook keeps that test as "
                    "written unless the message says `[<slug>: false_positive: <reason>]`._")
    if any(f.marker in TAGGABLE_ADVISORY[mechanism] for f in advisories):
        cleaned += "\n\n" + _ADVISORY_TAG_NOTE.replace("{Marker}", TAGGABLE_ADVISORY[mechanism][0].capitalize())
    return f"_{title} (evidence):_\n\n{cleaned}\n\n_{title}: run_"


#: Where the staged tree is copied for the reviewer: beside the sandbox's other agent checkouts, outside
#: `~` and `.git/` (both write-denied). One folder per worktree (its git dir's hash), the latest only.
RESULT_TREE_ROOT = WORKTREE_ROOT / "result-review"
#: The reviewer reads, writes repros in its copy, and runs them; nothing else.
RESULT_REVIEW_TOOLS = "Read,Grep,Glob,Write,Edit,Bash"
#: An Opus review that writes and runs repros takes minutes, not the other reviewers' seconds.
RESULT_REVIEW_TIMEOUT = 1200.0


def is_result_path(path: str, globs: _t.Sequence[str]) -> bool:
    """`path` matches a result glob and none of the settings' `never_result_paths`."""
    return any(fnmatch.fnmatch(path, g) for g in globs) \
        and not any(fnmatch.fnmatch(path, x) for x in load_settings().never_result_paths)


def repo_result_paths(root: pathlib.Path | None = None) -> list[str]:
    """The result globs `recital.json` lists in the checkout at `root` (default: this repo); [] when it can't be read."""
    try:
        return list(load_settings(root or _repo_root()).result_paths)
    except SettingsError:
        return []


def touched_result_paths(diff: str, globs: _t.Sequence[str]) -> list[str]:
    """The diff's files that are result paths (`is_result_path`)."""
    return [f.path for f in _parse_diff(diff) if is_result_path(f.path, globs)]


def _export_staged_tree(root: pathlib.Path, dest: pathlib.Path) -> None:
    """The index (what is about to be committed) as plain files under `dest`, plus the settings'
    `linked_folders` (`node_modules`, so a repro there runs). The reviewer writes only here."""
    if dest.exists():
        shutil.rmtree(dest)
    dest.mkdir(parents=True)
    subprocess.run(["git", "checkout-index", "-a", "-f", f"--prefix={dest}{os.sep}"], cwd=root,
                   check=True, capture_output=True, encoding="utf-8")
    for folder in load_settings(root).linked_folders:
        if (root / folder).is_dir() and (dest / folder).parent.is_dir():
            try:
                (dest / folder).symlink_to(root / folder, target_is_directory=True)
            except OSError:  # no symlink rights (Windows without developer mode): repros there can't run
                pass


def _result_prompt(doc_path: str, diff: str, claim: str | None, tree: pathlib.Path, python: str) -> str:
    """The doc's reviewer prompt plus what this run needs: the claim (unverified), and how to run code."""
    said = (f'The author\'s claim, UNVERIFIED: "{claim}"' if claim
            else "The author gave no claim; work out what the change is for from the diff.")
    return (
        f"Read `{doc_path}` and follow the 'Reviewer prompt' section verbatim against the staged diff "
        f"below. Output ONLY the finding bullets (or the no-findings line).\n\n{said}\n\n"
        f"Your working directory `{tree}` is a copy of the repository with the change applied; write "
        f"only inside it. {load_settings().run_code.replace('{python}', python)}\n\n---\n\n{diff}"
    )


def run_result_review(
    diff: str,
    *,
    claim: str | None,
    claude_runner: _t.Callable[[str], str | ReviewerReply] | None,
    pr: str | None,
    commit: str | None,
    branch: str | None,
    rounds: Rounds | None = None,
) -> str:
    """The third reviewer, gated on result paths; repeat rounds as `_run_reviewer`.
    `claude_runner` (tests) replaces the spawn and skips the tree export."""
    title = "Result review"
    settings = load_settings()
    root = _repo_root()
    touched = touched_result_paths(diff, repo_result_paths(root))
    if not touched:
        append_event("result_review_run", {"duration_s": 0.0, "escape_valve": "no_result_paths"},
                     pr=pr, commit=commit, branch=branch)
        return f"_{title}: skipped — no result paths_"
    # Checked here too, before the tree export, which a reuse doesn't need.
    reused = _reused_round(rounds, "result", title, "result_review_run", pr=pr, commit=commit, branch=branch)
    if reused is not None:
        return reused

    key = hashlib.sha1(f"{claim or ''}\n{diff}".encode("utf-8")).hexdigest()[:12]
    gd = _git_dir() if claude_runner is None else None
    runner = claude_runner
    trees = RESULT_TREE_ROOT / hashlib.sha1(str(gd).encode("utf-8")).hexdigest()[:10] if gd else None
    tree = (trees / key) if trees else root
    if runner is None:
        if trees is None:
            return f"_{title}: {NOT_RUN} — no git dir to key the review on_"
        for old in (trees.glob("*") if trees.is_dir() else ()):
            if old.name != key:  # keep one copy: the latest
                shutil.rmtree(old, ignore_errors=True)
        _export_staged_tree(root, tree)
        def runner(prompt: str) -> ReviewerReply:
            # The judge's verify agent's fence: OS sandbox (no network, `~` write-denied), credentials
            # stripped from the env. The copy lives under the temp dir, outside both denies.
            return _default_runner(prompt, RESULT_REVIEW_TIMEOUT, cwd=str(tree),
                                   extra_args=["--dangerously-skip-permissions",
                                               "--settings", json.dumps(SANDBOX_SETTINGS),
                                               "--tools", RESULT_REVIEW_TOOLS, "--strict-mcp-config",
                                               "--no-session-persistence"],
                                   env=agent_env(**settings.reviewer_env, **(
                                       {"PYTHONPATH": os.pathsep.join(str(tree / p) for p in settings.python_path)}
                                       if settings.python_path else {})))

    return _run_reviewer(
        event_name="result_review_run",
        finding_event_name="result_review_finding",
        advisory_event_name="result_review_advisory",
        mechanism="result",
        title=title,
        tail_none="no result review needed",
        doc_path=settings.reviewers["result"],
        diff=diff,
        claude_runner=runner,
        pr=pr,
        commit=commit,
        branch=branch,
        prompt=_result_prompt(settings.reviewers["result"], diff, claim, tree, sys.executable),
        run_extra={"paths": touched[:20], "repro_dir": str(tree / "_review")},
        rounds=rounds,
    )


#: The reviewer reads code, docs, history and other worktrees; it writes nothing.
PLAN_REVIEW_TOOLS = "Read,Grep,Glob,Bash"
#: It reads the plan, its brief, the overlapping plans and the code they name: minutes, like the result review.
PLAN_REVIEW_TIMEOUT = 1200.0


def touched_plans(diff: str) -> list[str]:
    """The parked plans (the settings' `plans`) the diff adds lines to. A deletion or a pure rename has
    nothing to review."""
    plans = load_settings().plans
    return [f.path for f in _parse_diff(diff)
            if fnmatch.fnmatch(f.path, plans) and not f.is_deleted and f.added]


def run_plan_review(
    diff: str,
    *,
    claude_runner: _t.Callable[[str], str | ReviewerReply] | None,
    pr: str | None,
    commit: str | None,
    branch: str | None,
    rounds: Rounds | None = None,
) -> str:
    """The fourth reviewer (`docs/ai-assist/PLAN_REVIEW.md`), gated on parked plans; repeat rounds as
    `_run_reviewer`. A fresh read-only session in the worktree, under the agent sandbox."""
    title = "Plan review"
    plans = touched_plans(diff)
    if not plans:
        append_event("plan_review_run", {"duration_s": 0.0, "escape_valve": "no_plan"},
                     pr=pr, commit=commit, branch=branch)
        return f"_{title}: skipped — no plan changed_"
    runner = claude_runner
    if runner is None:
        root = _repo_root()

        def runner(prompt: str) -> ReviewerReply:
            # Sandboxed like the result review's agent: `~` is write-denied, so the worktree (under `~`)
            # is read-only; network off. Reads of sibling worktrees stay allowed: a plan may lean on one.
            return _default_runner(prompt, PLAN_REVIEW_TIMEOUT, cwd=str(root),
                                   extra_args=["--dangerously-skip-permissions",
                                               "--settings", json.dumps(SANDBOX_SETTINGS),
                                               "--tools", PLAN_REVIEW_TOOLS, "--strict-mcp-config",
                                               "--no-session-persistence"],
                                   env=agent_env(**load_settings().reviewer_env))

    return _run_reviewer(
        event_name="plan_review_run",
        finding_event_name="plan_review_finding",
        advisory_event_name="plan_review_advisory",
        mechanism="plan",
        title=title,
        tail_none="no plan review needed",
        doc_path=load_settings().reviewers["plan"],
        diff=diff,
        claude_runner=runner,
        pr=pr,
        commit=commit,
        branch=branch,
        run_extra={"plans": plans[:20]},
        rounds=rounds,
    )


#: The stamp recital ends its body with — which change (branch @ parent SHA) the review is OF.
#: The commit-msg hook rejects a message carrying a stamp for a different change: a recital body
#: written to a file another session also writes (a shared scratchpad) gets spliced — one run's
#: body over the head of the other's — and the reader commits review evidence for code it never
#: changed. The log rows already carry branch + SHA; the text did not, so nothing could tell.
STAMP_RE = re.compile(r"_Recital stamp: (\S+)@([0-9a-f]{12}|\?)_")


def recital_stamp(branch: str | None, commit: str | None) -> str:
    """`_Recital stamp: <branch>@<sha12>_` — `?` for a part git could not report."""
    return f"_Recital stamp: {branch or '?'}@{commit[:12] if commit else '?'}_"


#: Where `scripts/recital.py` also saves the body, inside the worktree's own git dir. Each
#: worktree has its own, so no other session's run can overwrite it. Agents append this file to
#: the commit message instead of capturing stdout to a temp file and finding it again later.
RECITAL_BODY_FILE = "recital-body.md"


def recital_body_path(cwd: str | None = None) -> pathlib.Path | None:
    """`<git dir>/recital-body.md` for the worktree at `cwd`, or None outside a git checkout."""
    d = _git_dir(cwd)
    return d / RECITAL_BODY_FILE if d else None


def _check_call(check: Check, root: pathlib.Path | None = None) -> _t.Callable[..., str]:
    """`check.run`, taking every argument a check may ask for and passing on those its signature names."""
    fn = settings_function(check.run, root)
    asks = inspect.signature(fn).parameters
    return lambda diff, **given: fn(diff, **{k: v for k, v in given.items() if k in asks})


def _check_section(check: Check, run: _t.Callable[[], str], *, pr: str | None, commit: str | None,
                   branch: str | None) -> str:
    """One check's section, each of its findings logged and given its slug. A check that breaks says so
    there: it must not cost the commit its recital."""
    try:
        section = run()
    except Exception as e:  # noqa: BLE001
        return (f"_{check.title} (evidence):_\n\n> **{ERROR_MARKER}** — {type(e).__name__}: {e}"
                f"\n\n_{check.title}: {ERRORED_TAIL}_")
    if not check.markers:
        return section
    for f in _parse_findings(section, check.name):
        append_event(f"{check.name}_finding",
                     {"file": f.file, "line": f.line, "desc": f.desc, "slug": f.slug, "marker": f.marker},
                     pr=pr, commit=commit, branch=branch)
    return _inject_slugs(section, check.name)


def run_recital(
    diff: str,
    *,
    claude_runner: _t.Callable[[str], str | ReviewerReply] | None = None,
    claim: str | None = None,
    staged_tree: str | None = None,
    rounds_dir: pathlib.Path | None = None,
    check_runs: _t.Mapping[str, _t.Callable[[], str]] | None = None,
    options: _t.Mapping[str, _t.Any] | None = None,
) -> str:
    """Spawn the reviewers, emit `_run` events, return the formatted recital body. `claim` is what
    the result review is told the change is for (marked unverified).

    - `staged_tree`: the index as a tree (`git write-tree`). With it, a repeat round on the same
      change (branch @ parent SHA) reuses each reviewer's last section when the tree is unchanged,
      else reviews only the change since then. None (a diff from stdin that isn't the staged one) = every round is a full one.
    - `rounds_dir`: where the rounds are kept; default `<git dir>/recital-rounds` (tests pass one).
    - `check_runs`: check name → what stands in for it (tests). With `claude_runner` injected, a check that
      runs beside the reviewers is skipped unless given here: those are the slow ones.
    - `options`: this run's own settings, handed to every check that asks for `options`.

    - `diff`: the staged diff string (from `git diff --staged`).
    - `claude_runner`: optional; injected in tests to bypass real subprocess. Signature:
      `callable(prompt: str) -> str | ReviewerReply` (the answer on success, raises `RecitalError`
      on failure). A `ReviewerReply` puts its `tokens` and `cost_usd` on the `_run` row.

    Return value is markdown ready to append to the commit-message body. Includes both
    reviewers' evidence folds and tail lines, and ends with `recital_stamp(branch, commit)`. `_run` events are appended to
    `~/.cecelia-effectiveness/events.jsonl` regardless of reviewer success — a failure
    payload gets `error` in it, so the log has both signals. Each row records the HEAD SHA
    at recital time in the row-level `commit` field so the pre-commit hook can enforce that
    a findings-carrying commit was reviewed against the tree it is being made on top of.
    Each row also records the current branch name so the rollup can join to a PR via
    `gh pr list --head <branch>` — findings land pre-commit and usually have `pr: null`,
    branch resolves that at render time.
    """
    try:
        settings = load_settings(strict=True)
        # resolved before anything is spent: a check that isn't there stops the recital, never goes missing
        calls = {c.name: _check_call(c) for c in settings.checks}
    except SettingsError as e:
        raise RecitalError(str(e)) from e
    runner = claude_runner or _default_runner
    pr = _current_pr()
    commit = _current_head_sha()
    branch = _current_branch()
    if rounds_dir is None and claude_runner is None:
        gd = _git_dir()
        rounds_dir = gd / ROUNDS_DIR if gd else None
    rounds = Rounds(rounds_dir, f"{branch or '?'}@{commit or '?'}", staged_tree) \
        if staged_tree and rounds_dir else None

    def check_run(c: Check) -> _t.Callable[[], str]:
        if given := (check_runs or {}).get(c.name):
            return given
        if c.beside_reviewers and claude_runner is not None:
            return lambda: f"_{c.title}: skipped — not run_"
        return lambda: calls[c.name](diff, pr=pr, commit=commit, branch=branch, settings=settings, options=options or {})

    def check_section(c: Check) -> str:
        return _check_section(c, check_run(c), pr=pr, commit=commit, branch=branch)

    # The slow ones first, so they run while the reviewers do.
    beside = [c for c in settings.checks if c.beside_reviewers]
    slow = concurrent.futures.ThreadPoolExecutor(max_workers=max(1, len(beside)))
    sections = {c.name: slow.submit(check_section, c) for c in beside}
    slow.shutdown(wait=False)

    # The four reviewers are independent read-only passes over the same diff, each with its own
    # rounds file and (result review) its own tree copy: run them at once, so a commit waits for the
    # slowest, not the sum. The mechanical checks below run on this thread meanwhile.
    def fanout() -> str:
        return _run_reviewer(
            event_name="fanout_audit_run",
            finding_event_name="fanout_audit_finding",
            advisory_event_name="fanout_audit_advisory",
            mechanism="fanout",
            title="Fanout audit",
            tail_none="no fanout audit needed",
            doc_path=settings.reviewers["fanout"],
            diff=diff,
            claude_runner=runner,
            pr=pr,
            commit=commit,
            branch=branch,
            rounds=rounds,
        )

    def convention() -> str:
        return _run_reviewer(
            event_name="convention_check_run",
            finding_event_name="convention_check_finding",
            advisory_event_name="convention_check_advisory",
            mechanism="convention",
            title="Convention check",
            tail_none="no convention check needed",
            doc_path=settings.reviewers["convention"],
            diff=diff,
            claude_runner=runner,
            pr=pr,
            commit=commit,
            branch=branch,
            rounds=rounds,
        )

    def result() -> str:
        return run_result_review(diff, claim=claim, claude_runner=claude_runner,
                                 pr=pr, commit=commit, branch=branch, rounds=rounds)

    def plan() -> str:
        return run_plan_review(diff, claude_runner=claude_runner, pr=pr, commit=commit, branch=branch,
                               rounds=rounds)

    def off(title: str) -> str:
        return f"_{title}: off — no such reviewer in `recital.json`_"

    with concurrent.futures.ThreadPoolExecutor(max_workers=4) as reviewers:
        reviews = [reviewers.submit(*((run,) if name in settings.reviewers else (off, title)))
                   for name, title, run in (("fanout", "Fanout audit", fanout), ("convention", "Convention check", convention),
                                            ("result", "Result review", result), ("plan", "Plan review", plan))]
        quick = {c.name: check_section(c) for c in settings.checks if not c.beside_reviewers}
        review_sections = [r.result() for r in reviews]
    checked = [quick[c.name] if c.name in quick else sections[c.name].result() for c in settings.checks]
    return "\n\n".join((*review_sections, *checked, recital_stamp(branch, commit)))
