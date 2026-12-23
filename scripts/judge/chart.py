#!/usr/bin/env python3
"""Effectiveness chart — the public picture (`docs/ai-assist/AGENT_RECORD.md`) of how the agents'
pre-commit reviews go.

Design and what it can't tell you: docs/ai-assist/AGENT_RECORD.md. Operator notes:
docs/ai-assist/WEEKLY_JUDGE.md → *The chart*.

Three steps, each its own function so a test can drive it:

1. `aggregate` — the effectiveness log, the judge's pass records and `git log` → per-week and
   per-pass numbers. Aggregates only: no finding text, path, uid, branch or session id leaves this step.
2. `render_svg` — those numbers → one SVG, byte-for-byte deterministic (same numbers, same bytes).
   No LLM, no free text from the log: every label is ours or a number, and still escaped.
3. `publish` — an orphan single-commit `judge-assets` branch, force-pushed, built with git plumbing
   (no checkout is touched). Skipped when the SVG is unchanged and the branch still holds the last
   push. The `git` runner is allowlisted to exactly those plumbing calls and that one refspec, so
   the owner's token can't reach `main` through it.

The weekly pass calls `update` best-effort after its record is written: a chart failure is printed
and kept on the record (`run.chart`), never fails the judge.

Usage:
    pixi run effectiveness-chart                  # render to ~/.cecelia-effectiveness/chart/
    pixi run effectiveness-chart -- --dry-run     # also print the git calls a push would make
    pixi run effectiveness-chart -- --push        # render and publish to `judge-assets`
"""
from __future__ import annotations

import argparse
import collections
import datetime as _dt
import hashlib
import importlib.util as _importlib_util
import json
import math
import pathlib
import re
import shutil
import statistics
import subprocess
import sys
import typing as _t

_REPO = pathlib.Path(__file__).resolve().parents[2]

sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness import read_events  # noqa: E402
from cecelia.effectiveness.git_context import git_output, merged_prs_since  # noqa: E402
from cecelia.effectiveness.request_block import records as _request_records  # noqa: E402
from cecelia.effectiveness.log import (  # noqa: E402
    FINDING_EVENTS as _FINDING_EVENTS, OUTCOME_DISPLAY_ORDER, OUTCOME_VOCABULARY,
    RESOLVED_EVENTS as _RESOLVED_EVENTS, is_errored_run, per_branch_resolutions_by_slug)
from cecelia.effectiveness.palette import load_hex  # noqa: E402
from cecelia.effectiveness.rollup import _REDTEAM_SLUGS  # noqa: E402
from cecelia.effectiveness.state import state_dir  # noqa: E402
from cecelia.utils.atomic_io import write_atomic, write_json_atomic  # noqa: E402


def _load_sibling(name: str):
    spec = _importlib_util.spec_from_file_location(f"_judge_{name}", pathlib.Path(__file__).parent / f"{name}.py")
    mod = _importlib_util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


_record = _load_sibling("record")
_bugs = _load_sibling("bugs")
_style = _load_sibling("figure_style")
_flow = _load_sibling("flow_chart")
_week = _load_sibling("week_chart")
_review = _load_sibling("review")

BRANCH = "judge-assets"
REF = f"refs/heads/{BRANCH}"
SVG_NAME, DATA_NAME = "effectiveness.svg", "effectiveness.json"
#: Weeks and judge passes shown, newest last. Older ones stay in the JSON beside the SVG.
MAX_WEEKS = 12
MAX_PASSES = 12
#: A week with fewer sessions than this is drawn hollow, like a partial one, with a `*`: a handful
#: of findings makes any percentage.
LOW_SESSIONS = 10
#: Fewer weeks than this and a series is dots with their values, not a line: two points joined read
#: as a trend.
MIN_LINE_WEEKS = 4
#: The reviewer prompts (the rubric) and the rules they check against: an edit is noted on its week.
PROMPT_DOCS = ("docs/ai-assist/FANOUT_AUDIT.md", "docs/ai-assist/CONVENTION_CHECK.md",
               "docs/ai-assist/RESULT_REVIEW.md", "docs/ai-assist/PLAN_REVIEW.md")
RULE_DOCS = ("CLAUDE.md",)
_RUN_EVENTS = ("fanout_audit_run", "convention_check_run", "result_review_run", "plan_review_run")
#: Legend text and swatch per outcome in the log's closed vocabulary, plus `none`: no outcome logged,
#: or one this map doesn't know. The chart never echoes a value from the log.
_OUTCOME_LOOK = {
    "fixed_pre_commit": ("fixed before commit", "sky_blue"),
    "filed": ("filed as an issue", "blue"),
    "shipped_with_finding": ("shipped knowingly", "orange"),
    "false_positive": ("called a false positive", "reddish_purple"),
    "dropped_no_action": ("dropped", "vermillion"),
}
assert set(_OUTCOME_LOOK) == OUTCOME_VOCABULARY, "a new outcome needs a legend entry here"
#: Outcome buckets, in the log's display order, then `none`: the JSON's and the description's split.
OUTCOMES = tuple((k, *_OUTCOME_LOOK[k]) for k in OUTCOME_DISPLAY_ORDER if k in _OUTCOME_LOOK) \
    + (("none", "no outcome logged", "grey"),)
_OUTCOME_KEYS = set(_OUTCOME_LOOK)
#: Ink for labels, series and axes: the public figures' shared look (`figure_style.py`), on its own
#: light surface so the chart reads the same on GitHub's light and dark themes.
INK = _style.INK
#: The reviewers: key, full name (the image description; legends use `_SHORT`), swatch.
REVIEWERS = (("fanout", "Fan-out audit", "blue"), ("convention", "Convention check", "orange"),
             ("result", "Result review", "bluish_green"), ("plan", "Plan review", "sky_blue"))
_RUN_OF = {"fanout_audit_run": "fanout", "convention_check_run": "convention", "result_review_run": "result",
           "plan_review_run": "plan"}
#: Merged PRs, beside the changes reviewed: how many checks went into each PR.
PR_SWATCH = "reddish_purple"
#: Legend names: four full names overrun a panel's width, so the legends use these; the footer glosses
#: each reviewer by its full name.
_SHORT = {"fanout": "Fan-out", "convention": "Convention", "result": "Result", "plan": "Plan"}
_REVIEWER_OF = {"fanout_audit_finding": "fanout", "convention_check_finding": "convention",
                "result_review_finding": "result", "plan_review_finding": "plan"}
#: A pass's spend stages: its tokens in the JSON, summed into the judge's share of panel f.
STAGES = ("verify", "sweep", "rules")
#: Age since a real bug was first flagged: key, upper bound in days (exclusive; None = no bound).
#: In the JSON (`passes[].open`); the picture gives only the oldest bucket, as `N old` in panel c.
AGES = (("under_1w", 7), ("1_2w", 14), ("over_2w", None))
#: Panel c, the work list at a pass: every bug `open` or `unjudged`, by where it stands; key, legend
#: name, fill, bottom-up in the stack. Fixed is sky blue, as `fixed_pre_commit` is (`_OUTCOME_LOOK`),
#: so the light sky of `fix` reads as fixed-to-be; what waits on the maintainer is vermillion; the
#: figure_style neutrals are waiting. The light sky is checked against the figure surface.
WORK_LIST = (("fix", "fix", "#b8def4"), ("decide", "decide", "vermillion"),
             ("unverified", "unverified", _style.NEUTRAL), ("unjudged", "unjudged", _style.NEUTRAL_LIGHT))
assert set(_flow._issues.FILED_VERDICTS) <= {k for k, _, _ in WORK_LIST}, "a filed verdict needs a WORK_LIST class"
#: The first pass panel c draws: before it, verify didn't run across the open list, and what a pass
#: called `open` or `unmerged` meant something else, so earlier passes aren't comparable (they stay
#: in the JSON).
WORK_LIST_FROM = "2026-11-10"
#: A bug on the list this many days after its finding was logged is *old*.
OLD_DAYS = 14
#: Panel d, fix sessions (`auto_fix.jsonl`) per week: key, legend name, swatch, and the logged
#: outcomes it counts. `landed` (a fix already on main when the session came for it) counts as
#: fixed; a `failed` session is tried again, so it isn't an outcome.
FIX_OUTCOMES = (("fixed", "fixed", "sky_blue", ("fixed", "landed")),
                ("left", "handed back", "vermillion", ("left",)),
                ("not_real", "not real / expired", _style.NEUTRAL, ("not_real", "expired")))
#: Panel f's sources besides the reviewers, stacked above them in this order: week key, legend name,
#: fill. Neutrals, as the reviewer hues are the reviewers' alone: the fix sessions dark, the judge light.
OTHER_TOKENS = (("fix_tokens", "fix sessions", _style.DIM), ("judge_tokens", "judge", _style.NEUTRAL))
#: Events the week panels mark with a numbered dotted rule, the footer saying what each was: a
#: closed list, like the reviewers. (day, what changed)
EVENTS = ((_dt.date(2026, 11, 4), "fix sessions run unattended"),
          (_dt.date(2026, 11, 23), "plan review starts"),
          (_dt.date(2026, 12, 2), "impact gate + nightly fix window"))


# ── 1. aggregate ───────────────────────────────────────────────────────────────────────────────

def week_of(day: _dt.date) -> _dt.date:
    """The Monday of `day`'s ISO week."""
    return day - _dt.timedelta(days=day.weekday())


def _day(ts: str | None) -> _dt.date | None:
    try:
        return _dt.date.fromisoformat((ts or "")[:10])
    except ValueError:
        return None


def doc_edits(paths: _t.Sequence[str], *, repo: pathlib.Path = _REPO, ref: str = "HEAD") -> list[_dt.date]:
    """The dates the commits on `ref`'s first-parent line that touched `paths` landed: one per merged
    PR, not one per commit inside it. An empty list when git can't answer."""
    out = git_output("log", "--first-parent", "--format=%cs", ref, "--", *paths, cwd=str(repo))
    return sorted(d for d in (_day(line) for line in (out or "").splitlines()) if d)


def pr_dates(log: str) -> list[_dt.date]:
    """The days PRs merged, from `git log --first-parent --format='%cs %s'` output."""
    out = []
    for line in log.splitlines():
        day, _, subject = line.partition(" ")
        # a merge commit, or a squash merge's `(#123)` subject: the judge's own two patterns
        if (_bugs._MERGE_PR.match(subject) or _bugs._PR_IN_SUBJECT.search(subject)) and _day(day):
            out.append(_day(day))
    return sorted(out)


def pr_merges(*, repo: pathlib.Path = _REPO, ref: str = "HEAD") -> list[_dt.date]:
    """The days PRs merged into `ref`. An empty list when git can't answer."""
    return pr_dates(git_output("log", "--first-parent", "--format=%cs %s", ref, cwd=str(repo)) or "")


def _token_sum(counts: _t.Any) -> int:
    """All of a usage block's tokens (`judge.tokens`' counts), cache reads included, as
    `record.tokens_line` sums them; 0 for anything that isn't one."""
    if not isinstance(counts, dict):
        return 0
    return sum(v for v in counts.values() if isinstance(v, (int, float)) and not isinstance(v, bool))


def aggregate(events: _t.Iterable[dict], records: _t.Sequence[dict], *,
              prompt_edits: _t.Sequence[_dt.date] = (), rule_edits: _t.Sequence[_dt.date] = (),
              prs: _t.Sequence[_dt.date] = (), as_of: _dt.date | None = None,
              fix_rows: _t.Iterable[dict] = ()) -> dict:
    """Per-week and per-pass numbers for the chart; JSON-ready and free of any text from the log.

    A *change reviewed* is one branch + parent commit a recital reviewed (reruns on the same change
    count once; an errored reviewer counts none). A *finding* is one fanout, convention or result-review finding,
    once per slug, in the week it was first raised, with the outcome `rules.tally` reads
    (`log.per_branch_resolutions_by_slug`: one branch's fix can't hide a copy another shipped). A week's *wait*
    is each reviewer's median `duration_s` over its clean runs; its *reviewer tokens*, the sum over
    the runs that logged them (None before any did). A week is *partial* if logging began inside
    it, or it hasn't ended by `as_of` (default: the last logged day). `passes`: `judge_passes`.
    A week's *fix sessions*: the `auto_fix.jsonl` rows (`fix_rows`) logged in it, by `FIX_OUTCOMES`;
    its *fix tokens*: the sessions' token rows logged in it (one per session, no `key`; None when none);
    its *judge tokens*: the tokens of the passes dated in it (None when none logged any)."""
    events = list(events)
    changes: dict[_dt.date, set] = collections.defaultdict(set)
    sessions: dict[_dt.date, set] = collections.defaultdict(set)
    waits: dict[tuple, list] = collections.defaultdict(list)
    tokens: dict[tuple, int] = collections.defaultdict(int)
    tokens_from: _dt.date | None = None
    first: dict[str, dict] = {}
    slugless: list[dict] = []
    days: list[_dt.date] = []
    for e in events:
        day = _day(e.get("ts"))
        if day is None:
            continue
        days.append(day)
        name, payload = e.get("event"), e.get("payload") or {}
        if name in _RUN_EVENTS and not is_errored_run(payload):
            changes[week_of(day)].add((e.get("branch"), e.get("commit")))
            sessions[week_of(day)].add(e.get("session"))
            d = payload.get("duration_s")
            if isinstance(d, (int, float)) and not isinstance(d, bool) and d > 0:
                waits[week_of(day), _RUN_OF[name]].append(float(d))
        if name in _RUN_EVENTS and isinstance(payload.get("tokens"), dict):
            # an errored run spent its tokens too
            tokens[week_of(day), _RUN_OF[name]] += _token_sum(payload["tokens"])
            tokens_from = min(tokens_from or day, day)
        if name in _FINDING_EVENTS and name in _REVIEWER_OF:   # a reviewer the chart draws
            slug = payload.get("slug")
            if slug in _REDTEAM_SLUGS:
                continue
            if not slug:
                slugless.append(e)
            elif slug not in first or e.get("ts", "") < first[slug].get("ts", ""):
                first[slug] = e
    resolved = per_branch_resolutions_by_slug(events, _FINDING_EVENTS & _REVIEWER_OF.keys(), _RESOLVED_EVENTS)
    found: dict[tuple, collections.Counter] = collections.defaultdict(collections.Counter)
    for e, outcome in [(e, ((resolved.get(s) or {}).get("payload") or {}).get("outcome")) for s, e in first.items()] \
            + [(e, (e.get("payload") or {}).get("outcome")) for e in slugless]:
        found[week_of(_day(e["ts"])), _REVIEWER_OF[e["event"]]][outcome if outcome in _OUTCOME_KEYS else "none"] += 1

    passes = judge_passes(records)
    fixes: dict[_dt.date, collections.Counter] = collections.defaultdict(collections.Counter)
    fix_tok: dict[_dt.date, int] = collections.defaultdict(int)
    fix_tokens_from: _dt.date | None = None
    bucket = {o: k for k, _, _, outcomes in FIX_OUTCOMES for o in outcomes}
    for row in fix_rows:
        day = _day(row.get("ts"))
        if day and row.get("outcome") in bucket:
            fixes[week_of(day)][bucket[row["outcome"]]] += 1
        if day and not row.get("key") and isinstance(row.get("tokens"), dict):   # `auto_fix._log_tokens`
            fix_tok[week_of(day)] += _token_sum(row["tokens"])
            fix_tokens_from = min(fix_tokens_from or day, day)
    judge_tok: dict[_dt.date, int] = collections.defaultdict(int)
    for p in passes:
        if p["tokens"]:
            judge_tok[week_of(_dt.date.fromisoformat(p["date"]))] += sum(p["tokens"].values())
    if not days:
        return {"weeks": [], "first_day": None, "last_day": None, "sessions": 0, "tokens_from": None,
                "fix_tokens_from": None, "passes": passes}
    first_day, last_day = min(days), max(days)
    as_of = max(as_of or last_day, last_day)
    weeks = []
    monday = week_of(first_day)
    while monday <= last_day:
        sunday = monday + _dt.timedelta(days=6)
        by_reviewer = {r: {k: found[monday, r][k] for k, _, _ in OUTCOMES} for r, _, _ in REVIEWERS}
        logged = tokens_from is not None and sunday >= tokens_from
        weeks.append({
            "week": monday.isoformat(),
            "partial": monday < first_day or sunday >= as_of,
            "ongoing": sunday >= as_of,
            "changes": len(changes[monday]),
            "prs": sum(max(monday, first_day) <= d <= sunday for d in prs),
            "sessions": len(sessions[monday] - {None}),
            "findings": {k: sum(c[k] for c in by_reviewer.values()) for k, _, _ in OUTCOMES},
            "by_reviewer": by_reviewer,
            "wait_s": {r: round(statistics.median(waits[monday, r]), 1) if waits[monday, r] else None
                       for r, _, _ in REVIEWERS},
            "reviewer_tokens": {r: tokens[monday, r] for r, _, _ in REVIEWERS} if logged else None,
            "judge_tokens": judge_tok.get(monday),
            "fix_tokens": fix_tok.get(monday),
            "fix_sessions": {k: fixes[monday][k] for k, _, _, _ in FIX_OUTCOMES},
            "prompt_edits": sum(max(monday, first_day) <= d <= sunday for d in prompt_edits),
            "rule_edits": sum(max(monday, first_day) <= d <= sunday for d in rule_edits),
        })
        monday += _dt.timedelta(days=7)
    since: set = set()
    for w in reversed(weeks):
        if not w["ongoing"]:
            since |= sessions[_dt.date.fromisoformat(w["week"])] - {None}
        w["sessions_since"] = len(since)
    all_sessions = set().union(*sessions.values()) - {None} if sessions else set()
    return {"weeks": weeks, "first_day": first_day.isoformat(), "last_day": last_day.isoformat(),
            "sessions": len(all_sessions), "tokens_from": tokens_from and tokens_from.isoformat(),
            "fix_tokens_from": fix_tokens_from and fix_tokens_from.isoformat(), "passes": passes}


def real_bug(b: dict) -> bool:
    """A bug verify called live (`fix`), the owner's call (`decide`) or already fixed (`fixed`, which
    `record.verify_verdict` also reads off a dismissed landed fix), or a stranded commit: the flow
    chart's *real* column."""
    return _flow._bug_class(b)[1] == "real"


def _gone(b: dict) -> bool:
    """Fixed by this pass: `gone`, or dismissed with its fix found: the flow chart's *fixed* segment."""
    return _flow._real_class(b) == "fixed"


def _age_bucket(days: int) -> str:
    return next(k for k, upper in AGES if upper is None or days < upper)


def _work_list_class(b: dict) -> str | None:
    """Where a bug stands on a pass's work list (`WORK_LIST`), or None when it isn't on it: `open`
    by its verify verdict (a stranded commit counts as `fix`, as everywhere), or `unjudged`."""
    if b.get("status") == "unjudged":
        return "unjudged"
    if b.get("status") != "open":
        return None
    verdict = _flow._issues._verdict(b)
    return verdict if verdict in _flow._issues.FILED_VERDICTS else "unverified"


def judge_passes(records: _t.Sequence[dict]) -> list[dict]:
    """One entry per pass record, oldest first: its real bugs still `open`, by age since flagged
    (`AGES`); how many real bugs it found gone for the first time (`fixed`); its tokens per stage
    (`STAGES`, cache reads included), None when it logged none. And its work list: every bug on it
    by `WORK_LIST` class (`list`), how many of those were logged over `OLD_DAYS` days before the
    pass (`old`), and how many bugs on the previous pass's list it found gone (`cleared`).

    A bug is *flagged* at the first pass where it was real (`real_bug`): a pass record carries every
    bug forward with its latest verify verdict, so earlier records are what date it."""
    flagged: dict[str, _dt.date] = {}
    fixed_once: set[str] = set()
    listed: set[str] = set()
    out = []
    for r in sorted((r for r in records if r.get("kind") == "pass" and _day(r.get("date"))),
                    key=lambda r: r["date"]):
        day = _day(r["date"])
        ages = collections.Counter()
        fixed = 0
        work, old, cleared, now = collections.Counter(), 0, 0, set()
        for b in r.get("bugs") or []:
            key = b.get("key")
            if not key:
                continue
            cls = _work_list_class(b)
            if cls:
                now.add(key)
                work[cls] += 1
                logged = _day(b.get("logged")) or _day(b.get("first_seen"))
                old += bool(logged and (day - logged).days > OLD_DAYS)
            elif key in listed and _gone(b):
                cleared += 1
            if key not in flagged and real_bug(b):
                flagged[key] = day
            if key not in flagged:
                continue
            if b.get("status") == "open":
                ages[_age_bucket((day - flagged[key]).days)] += 1
            elif _gone(b) and key not in fixed_once:
                fixed_once.add(key)
                fixed += 1
        listed = now
        spent = ((r.get("run") or {}).get("spend") or {}).get("tokens") or {}
        stages = {k: _token_sum(spent.get(k)) for k in STAGES}
        out.append({"date": r["date"], "open": {k: ages[k] for k, _ in AGES}, "fixed": fixed,
                    "tokens": stages if sum(stages.values()) else None,
                    "list": {k: work[k] for k, _, _ in WORK_LIST}, "old": old, "cleared": cleared})
    return out


# ── 2. render ──────────────────────────────────────────────────────────────────────────────────



esc = _style.esc


def _fmt_day(d: str) -> str:
    day = _dt.date.fromisoformat(d)
    return f"{day:%b} {day.day}"


def _week_label(monday: str) -> str:
    start = _dt.date.fromisoformat(monday)
    return f"{_fmt_day(monday)}–{_fmt_day((start + _dt.timedelta(days=6)).isoformat())}"


def _mtok(n: float) -> str:
    """A token count in millions, as labelled: `6.5M`; `0.04M` below a tenth of a million."""
    m = n / 1e6
    return f"{m:.1f}M" if m >= 0.1 or m == 0 else f"{m:.2f}M"


def describe(data: dict) -> str:
    """The chart in words: the SVG's `<desc>`, for a screen reader or anyone who can't see the bars."""
    if not data["weeks"] and not data.get("passes"):
        return "No reviews logged yet."
    parts = [] if drawn_weeks(data) or data.get("passes") else ["The first week is still running."]
    for w in drawn_weeks(data):
        f = w["findings"]
        split = "; ".join(f"{name}: {sum(w['by_reviewer'][r].values())} findings, "
                          f"{w['by_reviewer'][r]['fixed_pre_commit']} fixed before commit"
                          + (f", median wait {w['wait_s'][r]:g} s" if w["wait_s"][r] is not None else "")
                          + (f", {_mtok(w['reviewer_tokens'][r])} tokens" if w["reviewer_tokens"] else "")
                          for r, name, _ in REVIEWERS)
        fx = w.get("fix_sessions") or {}
        fixing = (" Fix sessions: " + ", ".join(f"{fx[k]} {name}" for k, name, _, _ in FIX_OUTCOMES) + "."
                  if sum(fx.values()) else "")
        judging = (f" Fix sessions: {_mtok(w['fix_tokens'])} tokens." if w.get("fix_tokens") else "") \
            + (f" Judge: {_mtok(w['judge_tokens'])} tokens." if w.get("judge_tokens") else "")
        thin_why = " (partial)" if w["partial"] else \
            f" (under {LOW_SESSIONS} sessions)" if w["sessions"] < LOW_SESSIONS else ""
        parts.append(f"Week of {_week_label(w['week'])}{thin_why}: "
                     f"{w['changes']} changes reviewed across {w['sessions']} sessions, {w['prs']} PRs merged; "
                     f"{sum(f.values())} findings, "
                     + ", ".join(f"{f[k]} {label}" for k, label, _ in OUTCOMES) + f" ({split})."
                     + fixing + judging)
    for p in drawn_passes(data):   # what c draws, like drawn_weeks for the rest
        parts.append(f"Judge pass of {_fmt_day(p['date'])}: {sum(p['list'].values())} bugs on the work list ("
                     + ", ".join(f"{p['list'][k]} {name}" for k, name, _ in WORK_LIST)
                     + f"), {p['old']} logged over {OLD_DAYS // 7} weeks before it; {p['cleared']} fixed since the "
                     "last pass.")
    return " ".join(parts)


def _total(c: dict) -> int:
    return sum(c.values())


def _fixed(w: dict, r: str) -> float | None:
    """The share of the week's findings fixed before commit; None when it had none."""
    c = w["by_reviewer"][r]
    return 100 * c["fixed_pre_commit"] / _total(c) if _total(c) else None


def drawn_weeks(data: dict) -> list[dict]:
    """The weeks the picture (and its `<desc>`) shows: ended ones, from the first with
    `LOW_SESSIONS` sessions on, the last `MAX_WEEKS`. The rest are in the JSON."""
    weeks = [w for w in data["weeks"] if not w["ongoing"]]
    while weeks[1:] and weeks[0]["sessions"] < LOW_SESSIONS:
        weeks = weeks[1:]
    return weeks[-MAX_WEEKS:]


def drawn_passes(data: dict) -> list[dict]:
    """The passes panel c draws: from `WORK_LIST_FROM`, the last `MAX_PASSES`."""
    return [p for p in data.get("passes") or [] if p["date"] >= WORK_LIST_FROM and "list" in p][-MAX_PASSES:]


def _window(weeks: list[dict], passes: list[dict]) -> tuple[_dt.date, _dt.date] | None:
    """The days the panels cover: the first drawn week's Monday (or an earlier pass) to the last
    drawn week's Sunday (or a later pass). The header and footer say this span, nothing wider."""
    days = [_dt.date.fromisoformat(p["date"]) for p in passes]
    if weeks:
        days += [_dt.date.fromisoformat(weeks[0]["week"]),
                 _dt.date.fromisoformat(weeks[-1]["week"]) + _dt.timedelta(days=6)]
    return (min(days), max(days)) if days else None


def drawn_span(data: dict) -> tuple[_dt.date, _dt.date] | None:
    """`_window` of what `render_svg` draws: the dates the header, footer and push message give."""
    return _window(drawn_weeks(data), drawn_passes(data))


def thin(w: dict) -> bool:
    """A week drawn hollow and dashed, with a `*`: only partly logged, or too few sessions to lean on."""
    return w["partial"] or w["sessions"] < LOW_SESSIONS


_ticks = _style.ticks


#: Rough text widths at the chart's sizes, to keep labels apart: px per character.
_CHAR_W = {9: 5.0, 10: 5.6, 11: 5.9}
#: Panel geometry, from the panel's title baseline: plot top and bottom (room for two legend rows).
#: The gap between stacked segments. A legend row's height.
_TOP, _BOT = 48, 186
_LEGEND_ROW = 15
_GAP = 1.5


class _Axes:
    """One panel's frame: its letter and title, a legend row, a y axis with round ticks and its label,
    and one x slot per label (dates). `at(i, v)` is slot i's centre at value v."""

    def __init__(self, add, *, x: float, y: float, w: float, letter: str, title: str, ylabel: str,
                 labels: list[str], peak: float, legend: list[tuple[str, str, str]] = (),
                 legend_title: str | None = None, xlabel: str | None = None, percent: bool = False):
        self.add, self.n = add, len(labels)
        self.top, self.bot = y + _TOP, y + _BOT
        self.ax, x1 = x + 52, x + w - 6
        add(f'<text x="{x:.1f}" y="{y:.1f}" font-size="15" font-weight="700">{esc(letter)}</text>')
        add(f'<text x="{x + 18:.1f}" y="{y:.1f}" font-size="13">{esc(title)}</text>')
        lx = x + 18
        if legend_title:
            add(f'<text x="{lx:.1f}" y="{y + 23:.1f}" font-size="11" fill="{_style.DIM}">{esc(legend_title)}</text>')
            lx += _CHAR_W[11] * len(legend_title) + 8
        ly = y
        for kind, name, colour in legend:
            item = 19 + _CHAR_W[11] * len(name)
            if lx + item > x + w and lx > x + 18:   # past the panel's edge: a second row
                lx, ly = x + 18, ly + _LEGEND_ROW
            if kind == "box":
                add(f'<rect x="{lx + 3:.1f}" y="{ly + 14:.1f}" width="10" height="10" fill="{colour}"/>')
            else:
                add(f'<line x1="{lx:.1f}" x2="{lx + 16:.1f}" y1="{ly + 19:.1f}" y2="{ly + 19:.1f}" stroke="{colour}" '
                    f'stroke-width="2"/>')
                add(f'<circle cx="{lx + 8:.1f}" cy="{ly + 19:.1f}" r="3" fill="{colour}"/>')
            add(f'<text x="{lx + 19:.1f}" y="{ly + 23:.1f}" font-size="11">{esc(name)}</text>')
            lx += item + 12
        self.top += ly - y   # a wrapped legend's rows push the plot's top down; its baseline stays put
        ticks = _ticks(peak, percent=percent)
        self.peak = ticks[-1]
        add(f'<path d="M{self.ax:.1f},{self.top:.1f} V{self.bot:.1f} H{x1:.1f}" fill="none" '
            f'stroke="{_style.DIM}" stroke-width="1"/>')
        for t in ticks:
            ty = self.y(t)
            add(f'<line x1="{self.ax - 4:.1f}" x2="{self.ax:.1f}" y1="{ty:.1f}" y2="{ty:.1f}" stroke="{_style.DIM}"/>')
            add(f'<text x="{self.ax - 7:.1f}" y="{ty + 4:.1f}" font-size="11" text-anchor="end">{t:g}</text>')
        cy = (self.top + self.bot) / 2
        add(f'<text x="{x + 12:.1f}" y="{cy:.1f}" font-size="11" text-anchor="middle" '
            f'transform="rotate(-90 {x + 12:.1f} {cy:.1f})">{esc(ylabel)}</text>')
        self.slot = (x1 - self.ax - 6) / max(self.n, 1)
        self.x0 = self.ax + 6
        # a date under every slot while they fit, else every k-th, always the newest
        widest = max((len(s) for s in labels), default=0) * _CHAR_W[11] + 3
        every = max(1, math.ceil(widest / self.slot))
        for i, label in enumerate(labels):
            px = self.px(i)
            add(f'<line x1="{px:.1f}" x2="{px:.1f}" y1="{self.bot:.1f}" y2="{self.bot + 4:.1f}" stroke="{_style.DIM}"/>')
            if (self.n - 1 - i) % every == 0:
                add(f'<text x="{px:.1f}" y="{self.bot + 17:.1f}" font-size="11" text-anchor="middle">{esc(label)}</text>')
        if xlabel:
            add(f'<text x="{(self.ax + x1) / 2:.1f}" y="{self.bot + 34:.1f}" font-size="11" '
                f'text-anchor="middle">{esc(xlabel)}</text>')

    def px(self, i: int) -> float:
        return self.x0 + self.slot * (i + 0.5)

    def y(self, v: float) -> float:
        return self.bot - (self.bot - self.top) * v / self.peak

    def events(self, weeks: list[dict]) -> None:
        """`EVENTS` as dotted rules, numbered at the top, where each day falls in its week's slot."""
        mondays = [_dt.date.fromisoformat(w["week"]) for w in weeks]
        for k, (day, _) in enumerate(EVENTS, 1):
            i = next((i for i, m in enumerate(mondays) if m <= day < m + _dt.timedelta(days=7)), None)
            if i is None:
                continue
            ex = self.px(i) - self.slot / 2 + self.slot * (day.weekday() + 0.5) / 7
            self.add(f'<line x1="{ex:.1f}" x2="{ex:.1f}" y1="{self.top:.1f}" y2="{self.bot:.1f}" '
                     f'stroke="{_style.NEUTRAL}" stroke-dasharray="1.5 2.5"/>')
            self.add(f'<text x="{ex:.1f}" y="{self.top - 3:.1f}" font-size="9" text-anchor="middle" '
                     f'fill="{_style.DIM}">{k}</text>')

    def star(self, px: float, py: float, colour: str) -> None:
        """The `*` beside a point or above a baseline: thin data, or none logged."""
        self.add(f'<text x="{px:.1f}" y="{py:.1f}" font-size="15" font-weight="700" fill="{colour}">*</text>')


def _lines(axes: _Axes, series: list[tuple[str, list, list]]) -> None:
    """Line series: (colour, value per slot (None = no point), hollow per slot). A hollow point has a
    `*` beside it and the segments touching it are dashed. Under MIN_LINE_WEEKS slots the points
    aren't joined and carry their values instead."""
    n, add = axes.n, axes.add
    joined = n >= MIN_LINE_WEEKS
    for k, (colour, vals, hollow) in enumerate(series):
        for i in range(n - 1 if joined else 0):
            if vals[i] is None or vals[i + 1] is None:
                continue
            dash = ' stroke-dasharray="4 3"' if hollow[i] or hollow[i + 1] else ""
            add(f'<line x1="{axes.px(i):.1f}" y1="{axes.y(vals[i]):.1f}" x2="{axes.px(i + 1):.1f}" '
                f'y2="{axes.y(vals[i + 1]):.1f}" stroke="{colour}" stroke-width="1.75"{dash}/>')
        for i, v in enumerate(vals):
            if v is None:
                continue
            px, py = axes.px(i), axes.y(v)
            fill = f'fill="{_style.SURFACE}" stroke-width="1.5"' if hollow[i] else f'fill="{colour}" stroke-width="0"'
            add(f'<circle cx="{px:.1f}" cy="{py:.1f}" r="3.5" stroke="{colour}" {fill}/>')
            if hollow[i]:
                axes.star(px + 5, py + 1, colour)
            if not joined:   # its number beside it: above the slot's highest dot, below the rest
                top_k = max(range(len(series)), key=lambda j: (series[j][1][i] is not None, series[j][1][i] or 0, -j))
                add(f'<text x="{px + (16 if hollow[i] else 7):.1f}" y="{py + (-6 if k == top_k else 14):.1f}" '
                    f'font-size="11" fill="{colour}">{v:.0f}</text>')


def _bars(axes: _Axes, stacks: list[list[tuple[float, str]] | None], *, hollow: list[bool] | None = None,
          above: list[tuple[tuple[str, ...], str | tuple[str, ...]] | None] | None = None) -> None:
    """Stacked bars: per slot, (value, fill) bottom-up, or None for no data (a `*` at the baseline).
    Segments are split by a 1.5 px gap of surface. A hollow slot's segments are outlines with a `*`.
    `above`: lines of text, in a colour (or one per line), printed over a slot's stack."""
    add = axes.add
    bw = min(30.0, axes.slot * 0.62)
    for i, stack in enumerate(stacks):
        px = axes.px(i)
        if stack is None:
            axes.star(px - 4, axes.bot - 3, _style.DIM)
            continue
        base = 0.0
        for v, fill in stack:
            if not v:
                continue
            ytop, ybot = axes.y(base + v), axes.y(base) - (_GAP if base else 0)
            look = f'fill="none" stroke="{fill}" stroke-width="1.5"' if hollow and hollow[i] else f'fill="{fill}"'
            add(f'<rect x="{px - bw / 2:.1f}" y="{ytop:.1f}" width="{bw:.1f}" height="{max(ybot - ytop, 0.5):.1f}" {look}/>')
            base += v
        top = axes.y(base)
        if hollow and hollow[i]:
            axes.star(px + bw / 2 + 1, top + 10, _style.DIM)
        if above and above[i]:
            lines, colour = above[i]
            colours = colour if isinstance(colour, tuple) else (colour,) * len(lines)
            for k, (text, c) in enumerate(zip(lines, colours)):
                add(f'<text x="{px:.1f}" y="{top - 4 - 11 * (len(lines) - 1 - k):.1f}" font-size="10" '
                    f'font-weight="700" text-anchor="middle" fill="{c}">{esc(text)}</text>')


def _pass_labels(p: dict, slot: float, pal: dict[str, str]) -> tuple[tuple[str, ...], str] | None:
    """`N old` (dim) over `N fixed` (the darker blue: sky blue text is too faint on the light surface)
    above a pass's bar: how many on its list were logged over `OLD_DAYS` days before it, and how many
    on the last pass's list it found gone. Just the numbers when the words don't fit the slot."""
    lines = (f"{p['old']} old", f"{p['cleared']} fixed")
    fits = max(len(t) for t in lines) * _CHAR_W[10] <= slot - 2
    return (lines if fits else (f"{p['old']}", f"{p['cleared']}")), (_style.DIM, pal["blue"])


def render_svg(data: dict, *, palette: dict[str, str] | None = None) -> str:
    """The chart. Same `data`, same bytes: no clock, no random ids, fixed number formatting."""
    pal = palette or load_hex()
    W, H = 1280, 708
    left = 20
    # the week still running is in the JSON, not the picture: the judge-pass panels can't show a pass
    # that hasn't happened, so the week panels don't show a week that hasn't ended either. The thin
    # weeks before logging got going stay out too: they'd only stretch the axis. A thin week after
    # that is drawn, hollow, with a `*`.
    weeks = drawn_weeks(data)
    out: list[str] = []
    add = out.append
    title = "Agent pre-commit reviews"
    add(f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" role="img" '
        f'aria-labelledby="t d" font-family="{_style.FONT}" fill="{INK}">')
    add(f'<title id="t">{esc(title)}</title>')
    add(f'<desc id="d">{esc(describe(data))}</desc>')
    add(_style.surface(W, H))
    add(f'<text x="{left}" y="30" font-size="17" font-weight="700">{esc(title)}</text>')
    span = drawn_span(data)
    since = (f"Since {_fmt_day(span[0].isoformat())}, {span[0].year} · the reviewer prompts still change most weeks"
             if span else "Nothing logged yet")
    add(f'<text x="{left}" y="50" font-size="12">{esc(since)}</text>')

    if not weeks:
        empty = "The first week is still running." if data["weeks"] else "No reviews logged yet."
        add(f'<text x="{W // 2}" y="{H // 2}" font-size="15" text-anchor="middle">{esc(empty)}</text>')
        add(_footer(None, 0, left, H))
        add("</svg>")
        return "\n".join(out) + "\n"

    gap = 40
    col = (W - 2 * left - 2 * gap) / 3
    xs = [left + k * (col + gap) for k in range(3)]
    row = (96, 376)
    hollow = [thin(w) for w in weeks]
    days = [_fmt_day(w["week"]) for w in weeks]
    reviewer_legend = [("line", _SHORT[r], pal[swatch]) for r, _, swatch in REVIEWERS]

    def by_reviewer(value) -> list:
        return [(pal[swatch], [value(w, r) for w in weeks], hollow) for r, _, swatch in REVIEWERS]

    def peak(series) -> float:
        return max([v for _, vals, _ in series for v in vals if v is not None] or [1])

    # a: counts
    counts = [(INK, [w["changes"] for w in weeks], hollow), (pal[PR_SWATCH], [w["prs"] for w in weeks], hollow)]
    a = _Axes(add, x=xs[0], y=row[0], w=col, letter="a", title="Changes reviewed and PRs merged, per week",
              ylabel="Count per week", labels=days, peak=peak(counts),
              legend=[("line", "changes reviewed", INK), ("line", "PRs merged", pal[PR_SWATCH])])
    a.events(weeks)
    _lines(a, counts)
    # b: fixed before commit
    b = _Axes(add, x=xs[1], y=row[0], w=col, letter="b", title="Fixed before commit, per week",
              ylabel="Fixed before commit (%)", labels=days, peak=100, percent=True, legend=reviewer_legend)
    b.events(weeks)
    _lines(b, by_reviewer(_fixed))
    # c: the work list at each pass, by where each bug stands
    passes = drawn_passes(data)
    if passes:
        fill = {k: pal.get(f, f) for k, _, f in WORK_LIST}
        tops = [sum(p["list"].values()) for p in passes]
        c = _Axes(add, x=xs[2], y=row[0], w=col, letter="c", title="Work list at each judge pass",
                  ylabel="Bugs", labels=[_fmt_day(p["date"]) for p in passes], peak=max(tops) * 1.2 or 1,
                  xlabel="Judge pass", legend=[("box", name, fill[k]) for k, name, _ in WORK_LIST])
        _bars(c, [[(p["list"][k], fill[k]) for k, _, _ in WORK_LIST] for p in passes],
              above=[_pass_labels(p, c.slot, pal) for p in passes])
    else:
        _note(add, xs[2], row[0], "c", "Work list at each judge pass", "No judge pass yet.")
    # d: fix sessions per week
    fx = [w.get("fix_sessions") or {} for w in weeks]
    if any(sum(f.values()) for f in fx):
        totals = [sum(f.values()) for f in fx]
        d = _Axes(add, x=xs[0], y=row[1], w=col, letter="d", title="Fix sessions: bugs taken, per week",
                  ylabel="Bugs (label: share fixed)", labels=days, peak=max(totals) * 1.12 or 1,
                  xlabel="Week starting",
                  legend=[("box", name, pal.get(sw, sw)) for _, name, sw, _ in FIX_OUTCOMES])
        d.events(weeks)
        _bars(d, [[(f.get(k, 0), pal.get(sw, sw)) for k, _, sw, _ in FIX_OUTCOMES] for f in fx],
              above=[((f"{round(100 * f.get('fixed', 0) / t)}%",), _style.DIM) if t else None
                     for f, t in zip(fx, totals)])
    else:
        _note(add, xs[0], row[1], "d", "Fix sessions: bugs taken, per week", "No fix session in these weeks.")
    # e: review wait
    wait = by_reviewer(lambda w, r: w["wait_s"][r])
    e = _Axes(add, x=xs[1], y=row[1], w=col, letter="e", title="Pre-commit review wait, per week",
              ylabel="Median wait (s)", labels=days, peak=peak(wait), xlabel="Week starting",
              legend=reviewer_legend)
    e.events(weeks)
    _lines(e, wait)
    # f: tokens per week, the reviewers', the fix sessions' and the judge's, once a whole week of the
    # reviewers' is logged
    if any(w["reviewer_tokens"] for w in weeks):
        def stack(w):
            parts = [(w["reviewer_tokens"][r] / 1e6, pal[swatch]) for r, _, swatch in REVIEWERS] \
                if w["reviewer_tokens"] else []
            rest = [((w.get(k) or 0) / 1e6, fill) for k, _, fill in OTHER_TOKENS]
            return parts + rest if parts or any(v for v, _ in rest) else None
        tt = [sum(v for v, _ in stack(w) or []) for w in weeks]
        began = week_of(_dt.date.fromisoformat(data["tokens_from"])).isoformat()
        f = _Axes(add, x=xs[2], y=row[1], w=col, letter="f", title="Tokens per week",
                  ylabel="Million tokens", labels=days, peak=max(tt) * 1.12 or 1, xlabel="Week starting",
                  legend=[("box", _SHORT[r], pal[swatch]) for r, _, swatch in REVIEWERS]
                  + [("box", name, fill) for _, name, fill in OTHER_TOKENS])
        f.events(weeks)
        _bars(f, [stack(w) for w in weeks],
              hollow=[h or w["week"] == began for h, w in zip(hollow, weeks)],
              above=[((f"{t:.0f}M" if t >= 10 else _mtok(t * 1e6),), _style.DIM) if t else None for t in tt])
    else:
        since = (f"logged since {_fmt_day(data['tokens_from'])} (#1807)" if data.get("tokens_from")
                 else "not logged yet (#1807)")
        _note(add, xs[2], row[1], "f", f"Reviewer tokens: {since}",
              "Each review now logs its tokens and cost. Once a whole",
              "week is logged, this panel plots the reviewers',",
              "the fix sessions' and the judge's tokens per week.")
    add(_footer(span, weeks[0].get("sessions_since", 0), left, H, fix_tokens_from=data.get("fix_tokens_from")))
    add("</svg>")
    return "\n".join(out) + "\n"


def _note(add, x: float, y: float, letter: str, title: str, *lines: str) -> None:
    """A panel slot with text instead of a plot."""
    add(f'<text x="{x:.1f}" y="{y:.1f}" font-size="15" font-weight="700">{esc(letter)}</text>')
    add(f'<text x="{x + 18:.1f}" y="{y:.1f}" font-size="13">{esc(title)}</text>')
    for k, line in enumerate(lines):
        add(f'<text x="{x + 18:.1f}" y="{y + 30 + 17 * k:.1f}" font-size="12" fill="{_style.DIM}">{esc(line)}</text>')


def _footer(span: tuple[_dt.date, _dt.date] | None, sessions: int, x: int, H: int, *,
            fix_tokens_from: str | None = None) -> str:
    """`span`: `_window`; `sessions`: distinct ones in the drawn weeks; `fix_tokens_from`: the first day
    a fix session logged its tokens (the weeks before it lack them)."""
    fixes = (f"fix sessions' from {_fmt_day(fix_tokens_from)}" if fix_tokens_from
             else "fix sessions' not logged yet")
    through = (f"Data through {_fmt_day(span[1].isoformat())} · {sessions} sessions"
               if span else "No data yet")
    lines = (
        "Fan-out audit: does a fix need making elsewhere too · Convention check: does new code copy a helper or "
        "sit in the wrong place",
        "Result review: does a change make a result wrong · Plan review: does a parked plan hold up against the code",
        f"* beside a hollow point or bar: a week only partly logged, or under {LOW_SESSIONS} sessions · * on its own: "
        "no tokens logged · tokens include cache reads; " + fixes,
        "c: every bug open or not yet judged, by verify's verdict · above each bar: old = logged over "
        f"{OLD_DAYS // 7} weeks before, fixed = on the last pass's list and gone now",
        "Dotted rules: " + " · ".join(f"{k} {_fmt_day(day.isoformat())} {what}" for k, (day, what) in enumerate(EVENTS, 1)),
        f"{through} · how it is counted: docs/ai-assist/AGENT_RECORD.md",
    )
    return "\n".join(f'<text x="{x}" y="{H - 12 - 16 * (len(lines) - 1 - k)}" font-size="11">{esc(t)}</text>'
                     for k, t in enumerate(lines))


# ── 3. publish ─────────────────────────────────────────────────────────────────────────────────

class GitRefused(RuntimeError):
    """A `git` call outside the allowlist: the pass runs on the owner's credentials."""


class GitError(RuntimeError):
    pass


_SHA = re.compile(r"^[0-9a-f]{40}$")
_COMMIT_MSG = re.compile(r"^chart: (data through \d{4}-\d{2}-\d{2}|no data yet)$")


def allowed(args: _t.Sequence[str]) -> bool:
    """The plumbing `publish` needs and nothing else: write a blob, a tree and a parentless commit,
    read the branch, and force-push a commit to `judge-assets` — never another ref."""
    args = list(args)
    if args == ["hash-object", "-w", "--stdin"] or args == ["mktree"]:
        return True
    if args == ["ls-remote", "origin", REF]:
        return True
    if len(args) == 4 and args[0] == "commit-tree" and _SHA.match(args[1]) and args[2] == "-m" \
            and _COMMIT_MSG.match(args[3]):
        return True
    if len(args) == 4 and args[:3] == ["push", "--force", "origin"]:
        src, _, dst = args[3].partition(":")
        return bool(_SHA.match(src)) and dst == REF
    return False


class Git:
    """Every `git` call `publish` makes. `run(args, input)` does it (a fake in tests); `dry` runs the
    read (`ls-remote`) and the local object writes, and collects the push as `planned`."""

    def __init__(self, repo: pathlib.Path = _REPO,
                 run: _t.Callable[[list[str], str | None], str] | None = None, *, dry: bool = False):
        self.repo, self.dry = repo, dry
        self._run = run or self._default_run
        self.planned: list[list[str]] = []

    def _default_run(self, args: list[str], input: str | None) -> str:
        git = shutil.which("git") or "git"
        try:
            proc = subprocess.run([git, *args], cwd=str(self.repo), capture_output=True, text=True,
                                  encoding="utf-8", input=input, timeout=120, check=False)
        except (OSError, subprocess.TimeoutExpired) as e:
            raise GitError(f"git {args[0]} failed: {e}") from e
        if proc.returncode != 0:
            raise GitError(f"git {args[0]} exited {proc.returncode}: {(proc.stderr or proc.stdout).strip()[-400:]}")
        return proc.stdout

    def __call__(self, *args: str, input: str | None = None) -> str:
        args = list(args)
        if not allowed(args):
            raise GitRefused(f"git {' '.join(args[:3])} is not on the chart's allowlist")
        if self.dry and args[0] == "push":
            self.planned.append(args)
            return ""
        return self._run(args, input)


BRANCH_README = """# judge-assets

Generated by the weekly judge (`scripts/judge/chart.py`). One commit, force-pushed each week:
history is not kept here. Do not edit; do not merge into `main`.

- `effectiveness.svg` — the weekly chart: per week, and per judge pass.
- `findings-flow.svg` — where every finding went, start to finish (`flow_chart.py`).
- `week-by-area.svg` — every week by area: its share of prompts and of the maintainer's asks, PRs
  merged by who started them, the real bugs found in them (`week_chart.py`).
- `effectiveness.json` — the numbers behind them (aggregates only; the flow's under `flow`, the week's
  under `week`).

All three are shown, with method and limits, in `docs/ai-assist/AGENT_RECORD.md` on `main`.
"""


def chart_dir() -> pathlib.Path:
    return state_dir() / "chart"


def publish(svg: str, data: dict, *, git: Git, state_path: pathlib.Path,
            others: _t.Mapping[str, str] | None = None) -> dict:
    """Put `svg`, the `others` (file name → SVG: the flow and week charts) and `data` on `judge-assets`
    as its only commit. Returns what happened: `{"pushed": sha}` or `{"skipped": why}`. Raises on a
    failed git call; `update` catches it."""
    others = dict(others or {})
    digest = hashlib.sha256((svg + "".join(others[k] for k in sorted(others))).encode("utf-8")).hexdigest()
    try:
        last = json.loads(state_path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        last = {}
    remote = (git("ls-remote", "origin", REF).split() or [None])[0]
    if last.get("svg_sha256") == digest and remote and remote == last.get("commit"):
        return {"skipped": "unchanged"}
    files = {"README.md": BRANCH_README, DATA_NAME: json.dumps(data, indent=2, sort_keys=True) + "\n",
             SVG_NAME: svg, **others}
    entries = []
    for name in sorted(files):
        blob = git("hash-object", "-w", "--stdin", input=files[name]).strip()
        entries.append(f"100644 blob {blob}\t{name}\n")
    tree = git("mktree", input="".join(entries)).strip()
    span = drawn_span(data)   # the footer's date, not the log's last day (that includes the running week)
    message = f"chart: data through {span[1].isoformat()}" if span else "chart: no data yet"
    commit = git("commit-tree", tree, "-m", message).strip()
    git("push", "--force", "origin", f"{commit}:{REF}")
    if git.dry:
        return {"planned": commit}
    write_json_atomic(state_path, {"svg_sha256": digest, "commit": commit})
    return {"pushed": commit}


#: The timeline's PR fields (files come from `git log`, which has every PR), and room for all of them.
_HISTORY_FIELDS, _HISTORY_LIMIT = "number,title,headRefName,mergedAt,mergeCommit", 20000
#: The history beside the SVG, one row per week and area (`week_chart.CSV_FIELDS`).
HISTORY_CSV = "effort-by-week-area.csv"
#: The maintainer's ceiling on Dev process's share of prompts; the file ships unset.
CEILING_PATH = _REPO / "docs" / "ai-assist" / _week.CEILING_NAME


def pr_files(*, repo: pathlib.Path = _REPO, ref: str = "HEAD") -> dict[str, list[dict]]:
    """Each first-parent commit's changed files with their line counts, by commit sha."""
    log = git_output("log", ref, "--first-parent", "--numstat", "--format=@@%H", cwd=str(repo)) or ""
    out: dict[str, list[dict]] = {}
    cur: list[dict] | None = None
    for line in log.splitlines():
        if line.startswith("@@"):
            cur = out.setdefault(line[2:], [])
        elif line.strip() and cur is not None:
            parts = line.split("\t", 2)
            if len(parts) != 3:
                continue
            path = re.sub(r"\{[^{}]*=> ([^{}]*)\}", r"\1", parts[2]).replace("//", "/").split(" => ")[-1]
            cur.append({"path": path, "additions": 0 if parts[0] == "-" else int(parts[0]),
                        "deletions": 0 if parts[1] == "-" else int(parts[1])})
    return out


def real_bugs(records: _t.Sequence[dict]) -> list[dict]:
    """Every bug any pass holds, at its newest record, that is real: its branch and when it was logged."""
    newest: dict[str, dict] = {}
    for r in records:
        for b in r.get("bugs") or []:
            if b.get("key"):
                newest[b["key"]] = b
    return [{"branch": b.get("branch"), "logged": b.get("logged")} for b in newest.values() if real_bug(b)]


def history_data(events: _t.Sequence[dict], records: _t.Sequence[dict], *,
                 prs: _t.Callable[..., list[dict] | None] = merged_prs_since,
                 files: _t.Callable[[], dict[str, list[dict]]] | None = None,
                 requests: _t.Callable[[], list[dict]] | None = None, repo: pathlib.Path = _REPO,
                 as_of: _dt.date | None = None, ceiling_path: pathlib.Path = CEILING_PATH) -> dict | None:
    """`week_chart.history` from every merged PR, its files from `git log`, the request store, the
    recital's runs and every pass's real bugs. None when `gh` can't list the PRs."""
    merged = prs(None, cwd=str(repo), fields=_HISTORY_FIELDS, limit=_HISTORY_LIMIT)
    if merged is None:
        return None
    by_sha = (files or (lambda: pr_files(repo=repo)))()
    rows = []
    for p in merged:
        sha = (p.get("mergeCommit") or {}).get("oid")
        if sha in by_sha:
            rows.append({**p, "files": by_sha[sha]})
    runs = [e for e in events if str(e.get("event", "")).endswith("_run") and e.get("branch")]
    last = (records[-1].get("run") or {}).get("ts") if records else None
    return _week.history(rows, (requests or _request_records)(), real_bugs(records), {e["branch"] for e in runs},
                         as_of=as_of or _dt.date.today(), recital_from=min((e["ts"] for e in runs), default=None),
                         last_pass=last, ceiling=_week.load_ceiling(ceiling_path))


def update(*, push: bool, repo: pathlib.Path = _REPO, git: Git | None = None, dry: bool = False,
           out_dir: pathlib.Path | None = None) -> dict:
    """Render from the local log and records, write the files beside the log, and push if asked.
    Never raises: what happened, or the error, comes back as a dict for the pass's record."""
    try:
        events, records = list(read_events()), _record.pass_records()
        data = aggregate(events, records,
                         prompt_edits=doc_edits(PROMPT_DOCS, repo=repo), rule_edits=doc_edits(RULE_DOCS, repo=repo),
                         prs=pr_merges(repo=repo), as_of=_dt.date.today(),
                         fix_rows=read_events(_review.auto_path()))
        svg = render_svg(data)
        span = drawn_span(data)   # the flow figure ends where this one does
        data["flow"] = _flow.aggregate(events, records, through=span and span[1].isoformat())
        others = {_flow.FLOW_NAME: _flow.render_svg(data["flow"])}
        week = history_data(events, records, repo=repo)
        out_dir = out_dir or chart_dir()
        out_dir.mkdir(parents=True, exist_ok=True)
        if week is not None:
            data["week"] = week
            others[_week.WEEK_NAME] = _week.render_svg(week)
            csv_path = out_dir / HISTORY_CSV
            old = csv_path.read_text(encoding="utf-8") if csv_path.exists() else ""
            with write_atomic(csv_path) as f:
                f.write(_week.merge_csv(old, week))
        for name, text in ((SVG_NAME, svg), *others.items()):
            with write_atomic(out_dir / name) as f:
                f.write(text)
        write_json_atomic(out_dir / DATA_NAME, data, indent=2, sort_keys=True)
        result: dict = {"path": str(out_dir / SVG_NAME), "weeks": len(data["weeks"])}
        if push or dry:
            g = git or Git(repo, dry=dry)
            result.update(publish(svg, data, git=g, state_path=out_dir / "pushed.json", others=others))
            if dry:
                result["calls"] = [" ".join(c) for c in g.planned]
        return result
    except Exception as e:  # noqa: BLE001 — a chart failure must never fail the judge
        return {"error": f"{type(e).__name__}: {e}"}


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--push", action="store_true", help=f"publish to the `{BRANCH}` branch")
    ap.add_argument("--dry-run", action="store_true", help="render, and print the push without making it")
    ap.add_argument("--out", type=pathlib.Path, help=f"where to write the SVG + JSON (default {chart_dir()})")
    args = ap.parse_args(argv)
    result = update(push=args.push and not args.dry_run, dry=args.dry_run, out_dir=args.out)
    print(json.dumps(result, indent=2))
    return 1 if "error" in result else 0


if __name__ == "__main__":
    sys.exit(main())
