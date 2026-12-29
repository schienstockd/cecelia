"""Tests for `scripts/judge/chart.py` — the README's effectiveness chart.

Design: docs/ai-assist/AGENT_RECORD.md. No test runs `git`: `Git` gets `FakeRemote`, which keeps the
objects and the one remote ref in memory, so a test can delete the branch or fail the push and check
what the next run does.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import datetime as dt
import hashlib
import importlib.util
import json
import os
import pathlib
import re
import tempfile
import unittest
from unittest import mock

from cecelia.tests.test_judge_issues import FakeGitHub, issues as gh_issues

_REPO = pathlib.Path(__file__).resolve().parents[3]


def _load_chart():
    spec = importlib.util.spec_from_file_location("chart", _REPO / "scripts" / "judge" / "chart.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class FakeRemote:
    """git plumbing in memory: objects by a hash of their content, and `origin`'s `judge-assets` ref.
    `fail_push` makes the next push fail. Every call is kept in `calls`."""

    def __init__(self):
        self.objects: dict[str, str] = {}
        self.ref: str | None = None
        self.calls: list[list[str]] = []
        self.fail_push = False

    def _put(self, text: str) -> str:
        sha = hashlib.sha1(text.encode("utf-8")).hexdigest()
        self.objects[sha] = text
        return sha

    def __call__(self, args, input):
        self.calls.append(list(args))
        if args[0] == "hash-object":
            return self._put(input) + "\n"
        if args[0] == "mktree":
            return self._put("tree\n" + input) + "\n"
        if args[0] == "commit-tree":
            # a real commit carries a timestamp: two commits of one tree differ
            return self._put(f"commit {args[1]} {args[3]} {len(self.calls)}") + "\n"
        if args[0] == "ls-remote":
            return f"{self.ref}\t{args[2]}\n" if self.ref else ""
        if args[0] == "push":
            if self.fail_push:
                self.fail_push = False
                raise RuntimeError("remote: permission denied")
            self.ref = args[3].split(":")[0]
            return ""
        raise AssertionError(f"unexpected git call {args}")

    def pushes(self) -> list[list[str]]:
        return [c for c in self.calls if c[0] == "push"]


def _ev(event, ts, payload=None, *, session="s1", branch="b", commit="c" * 40):
    return {"event": event, "ts": ts, "payload": payload or {}, "session": session, "branch": branch,
            "commit": commit, "schema_version": 1, "source": "live", "pr": None}


def _week(*, day="2026-10-06", sessions=12):
    """A week of reviews: `sessions` sessions, one change each, three findings with outcomes."""
    rows = []
    for i in range(sessions):
        rows += [_ev("fanout_audit_run", f"{day}T0{i % 10}:00:00Z", {"duration_s": 10}, session=f"s{i}", commit=f"{i:040d}"),
                 _ev("convention_check_run", f"{day}T0{i % 10}:00:01Z", {"duration_s": 10}, session=f"s{i}",
                     commit=f"{i:040d}")]
    rows += [_ev("fanout_audit_finding", f"{day}T01:00:00Z", {"slug": "fanout-1", "marker": "confirmed"}),
             _ev("fanout_audit_finding", f"{day}T01:30:00Z", {"slug": "fanout-1", "marker": "confirmed"}),   # a rerun
             _ev("convention_check_finding", f"{day}T02:00:00Z", {"slug": "conv-2", "marker": "should reuse"}),
             _ev("fanout_audit_finding", f"{day}T03:00:00Z", {"slug": "fanout-3", "marker": "confirmed"}),
             _ev("fanout_audit_finding_resolved", f"{day}T01:40:00Z", {"slug": "fanout-1", "outcome": "fixed_pre_commit"}),
             _ev("convention_check_finding_resolved", f"{day}T02:10:00Z", {"slug": "conv-2", "outcome": "false_positive"})]
    return rows


class _Fixture(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.tmp = pathlib.Path(tmp.name)
        env = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(self.tmp / "events.jsonl")})
        env.start()
        self.addCleanup(env.stop)
        self.c = _load_chart()
        # nor the real `gh`: `update` reads the issues
        self.github = FakeGitHub()
        gh = mock.patch.object(self.c._issues, "_default_run", self.github)
        gh.start()
        self.addCleanup(gh.stop)
        self.remote = FakeRemote()
        # never the real git: a test that forgot its fake would push to the real repo
        guard = mock.patch.object(self.c.Git, "_default_run",
                                  lambda _self, args, input: self.fail(f"reached the real git: {args}"))
        guard.start()
        self.addCleanup(guard.stop)

    def git(self, **kw):
        return self.c.Git(self.tmp, run=self.remote, **kw)


class AggregateTest(_Fixture):
    def test_empty_history_renders_a_chart_that_says_so(self):
        data = self.c.aggregate([], [])
        self.assertEqual(data["weeks"], [])
        svg = self.c.render_svg(data)
        self.assertIn("No reviews logged yet.", svg)
        self.assertTrue(svg.startswith("<svg") and svg.rstrip().endswith("</svg>"))

    def test_one_week_counts_changes_sessions_and_outcomes_once_per_slug(self):
        data = self.c.aggregate(_week(), [])
        [w] = data["weeks"]
        self.assertEqual(w["week"], "2026-10-05")
        self.assertEqual((w["changes"], w["sessions"]), (12, 12))
        self.assertEqual(w["findings"], {"fixed_pre_commit": 1, "filed": 0, "shipped_with_finding": 0, "false_positive": 1,
                                         "dropped_no_action": 0, "none": 1})
        self.assertTrue(w["partial"])   # nothing logged after it: still filling up

    def test_an_errored_reviewer_and_a_redteam_slug_count_for_nothing(self):
        rows = [_ev("fanout_audit_run", "2026-10-06T00:00:00Z", {"duration_s": 180, "error": "timeout"}),
                _ev("fanout_audit_finding", "2026-10-06T00:00:00Z", {"slug": "fanout-c8482224"})]
        [w] = self.c.aggregate(rows, [])["weeks"]
        self.assertEqual((w["changes"], sum(w["findings"].values())), (0, 0))

    def test_a_result_review_finding_counts_under_its_own_reviewer(self):
        rows = _week() + [_ev("result_review_finding", "2026-10-06T02:00:00Z",
                              {"slug": "result-00000001", "marker": "reproduced"})]
        [w] = self.c.aggregate(rows, [])["weeks"]
        self.assertEqual(sum(w["findings"].values()), 4)
        self.assertEqual(sum(w["by_reviewer"]["result"].values()), 1)

    def test_a_fix_on_one_branch_does_not_catch_what_another_shipped(self):
        # slugs carry no branch: feat/x shipped the line, feat/y flagged the same line and fixed it.
        # `rules.tally` counts it shipped (`rules.resolutions`); the chart must agree.
        rows = [_ev("fanout_audit_finding", "2026-10-06T01:00:00Z", {"slug": "fanout-9", "marker": "confirmed"},
                    branch="feat/x"),
                _ev("fanout_audit_finding_resolved", "2026-10-06T01:10:00Z",
                    {"slug": "fanout-9", "outcome": "shipped_with_finding"}, branch="feat/x"),
                _ev("fanout_audit_finding", "2026-10-06T02:00:00Z", {"slug": "fanout-9", "marker": "confirmed"},
                    branch="feat/y"),
                _ev("fanout_audit_finding_resolved", "2026-10-06T02:10:00Z",
                    {"slug": "fanout-9", "outcome": "fixed_pre_commit"}, branch="feat/y")]
        [w] = self.c.aggregate(rows, [])["weeks"]
        self.assertEqual((w["findings"]["shipped_with_finding"], w["findings"]["fixed_pre_commit"]), (1, 0))

    def test_an_unknown_outcome_is_bucketed_not_echoed(self):
        rows = _week() + [_ev("fanout_audit_finding_resolved", "2026-10-06T05:00:00Z",
                              {"slug": "fanout-3", "outcome": "<script>evil</script>"})]
        data = self.c.aggregate(rows, [])
        self.assertEqual(data["weeks"][0]["findings"]["none"], 1)
        self.assertNotIn("evil", self.c.render_svg(data))

    def test_weeks_between_have_zeros_and_only_the_last_is_partial(self):
        rows = _week(day="2026-09-28") + _week(day="2026-10-13")
        weeks = self.c.aggregate(rows, [])["weeks"]
        self.assertEqual([w["week"] for w in weeks], ["2026-09-28", "2026-10-05", "2026-10-12"])
        self.assertEqual(weeks[1]["changes"], 0)
        self.assertEqual([w["partial"] for w in weeks], [False, False, True])

    def test_a_rubric_change_is_noted_on_its_week_and_not_before_logging(self):
        rows = _week(day="2026-09-28") + _week(day="2026-10-06")
        edits = [dt.date(2026, 9, 1), dt.date(2026, 9, 29), dt.date(2026, 10, 7), dt.date(2026, 10, 8)]
        data = self.c.aggregate(rows, [], prompt_edits=edits, rule_edits=[dt.date(2026, 10, 7)])
        self.assertEqual([w["prompt_edits"] for w in data["weeks"]], [1, 2])
        self.assertEqual([w["rule_edits"] for w in data["weeks"]], [0, 1])

    def test_a_week_that_ended_before_the_run_is_whole(self):
        rows = _week(day="2026-09-28") + _week(day="2026-10-11")
        self.assertEqual([w["partial"] for w in self.c.aggregate(rows, [])["weeks"]], [False, True])
        whole = self.c.aggregate(rows, [], as_of=dt.date(2026, 10, 12))["weeks"]
        self.assertEqual([w["partial"] for w in whole], [False, False])

    def test_a_low_session_week_is_drawn_hollow_and_dashed_with_a_star(self):
        # the low week's findings under their own slugs, so they count in its week
        low_rows = [{**e, "payload": {**e["payload"], "slug": e["payload"]["slug"] + "-low"}} if "slug" in e["payload"]
                    else e for e in _week(day="2026-10-06", sessions=3)]
        rows = _week(day="2026-09-28") + low_rows + _week(day="2026-10-13")
        data = self.c.aggregate(rows, [], as_of=dt.date(2026, 10, 20))
        low = data["weeks"][1]
        self.assertEqual(self.c._fixed(low, "fanout"), 50)   # a rate still, drawn hollow
        with mock.patch.object(self.c, "MIN_LINE_WEEKS", 1):   # lines, to see the dashes
            svg = self.c.render_svg(data)
        hollow = re.compile(r'<circle[^>]*fill="#fafaf7"')
        # panel a: changes + PRs; c and d: two reviewers each
        self.assertEqual(len(hollow.findall(svg)), 6)
        self.assertEqual(svg.count(">*</text>"), 7)   # one beside each hollow point, and b's hollow bar
        self.assertIn('stroke-dasharray="4 3"', svg)
        with mock.patch.object(self.c, "MIN_LINE_WEEKS", 1):
            whole = self.c.render_svg(self.c.aggregate(_week(day="2026-09-28") + _week(day="2026-10-06"), [],
                                                       as_of=dt.date(2026, 10, 20)))
        self.assertFalse(hollow.findall(whole))
        self.assertNotIn("dasharray", whole)
        self.assertNotIn(">*</text>", whole)

    def test_a_week_with_no_findings_has_no_fixed_share(self):
        rows = [_ev("fanout_audit_run", "2026-10-06T00:00:00Z", {"duration_s": 10})]
        [w] = self.c.aggregate(rows, [])["weeks"]
        self.assertIsNone(self.c._fixed(w, "fanout"))

    def test_review_wait_is_the_median_of_clean_runs_per_reviewer(self):
        rows = [_ev("fanout_audit_run", f"2026-10-06T0{i}:00:00Z", {"duration_s": d}, commit=f"{i:040d}")
                for i, d in enumerate((10, 30, 50, 20))]
        rows += [_ev("fanout_audit_run", "2026-10-06T09:00:00Z", {"duration_s": 180, "error": "timeout"}),
                 _ev("convention_check_run", "2026-10-06T09:00:00Z", {"duration_s": 12.25})]
        [w] = self.c.aggregate(rows, [])["weeks"]
        self.assertEqual(w["wait_s"], {"fanout": 25.0, "convention": 12.2, "result": None, "plan": None})
        [none] = self.c.aggregate([_ev("fanout_audit_run", "2026-10-06T00:00:00Z")], [])["weeks"]
        self.assertEqual(none["wait_s"], {"fanout": None, "convention": None, "result": None, "plan": None})

    def test_reviewer_tokens_are_summed_per_week_from_when_logging_began(self):
        tok = {"input": 1, "cache_write": 10, "cache_read": 100, "output": 1000}
        rows = _week(day="2026-09-28") + _week(day="2026-10-06") + [
            _ev("fanout_audit_run", "2026-10-07T00:00:00Z", {"duration_s": 5, "tokens": tok}),
            _ev("fanout_audit_run", "2026-10-07T01:00:00Z", {"duration_s": 5, "error": "x", "tokens": tok}),
            _ev("convention_check_run", "2026-10-08T00:00:00Z", {"duration_s": 5, "tokens": tok})]
        data = self.c.aggregate(rows, [], as_of=dt.date(2026, 10, 20))
        self.assertEqual(data["tokens_from"], "2026-10-07")
        self.assertEqual([w["reviewer_tokens"] for w in data["weeks"]],
                         [None, {"fanout": 2222, "convention": 1111, "result": 0, "plan": 0}])

    def test_under_min_line_weeks_the_points_are_dots_with_their_values_not_joined(self):
        def weeks(n):
            days = ("2026-09-28", "2026-10-05", "2026-10-12", "2026-10-19")[:n]
            rows = [r for d in days for r in _week(day=d)]
            return self.c.render_svg(self.c.aggregate(rows, [], as_of=dt.date(2026, 10, 27)))
        joins = re.compile(r'<line x1="[\d.]+" y1="[\d.]+" x2="[\d.]+" y2="[\d.]+" stroke="#\w+" stroke-width="1.75"')
        few = weeks(self.c.MIN_LINE_WEEKS - 1)
        self.assertFalse(joins.findall(few))
        self.assertIn(">12</text>", few)   # 12 changes reviewed, printed beside its dot
        self.assertTrue(joins.findall(weeks(self.c.MIN_LINE_WEEKS)))

    def test_no_text_of_a_record_or_an_issue_gets_out(self):
        records = [{"kind": "pass", "date": "2026-10-09", "bugs": [
            {"key": "fanout-1", "status": "open", "desc": "/home/x/secret.py", "verify": {"verdict": "fix"}}]}]
        row = {"title": "secret title", "body": "secret body", "labels": [{"name": "agent-found"}],
               "created_at": "2026-10-06T00:00:00Z", "closed_at": None}
        data = self.c.aggregate(_week(), records, issues=[row])
        self.assertEqual(data["weeks"][0]["issues"], {"open": 1, "wrong": 0, "opened": 1, "fixed": 0, "unfixed": 0})
        self.assertNotIn("secret", self.c.render_svg(data) + json.dumps(data))

    def test_merged_prs_are_merge_commits_and_squash_subjects(self):
        log = ("2026-10-07 Merge pull request #12 from x/y\n"
               "2026-10-07 fix(thing): a squash merge (#13)\n"
               "2026-10-06 a direct commit\n"
               "2026-10-06 mentions (#14) mid-subject\n"
               "2026-09-01 Merge pull request #1 from old/branch\n")
        prs = self.c.pr_dates(log)
        self.assertEqual(prs, [dt.date(2026, 9, 1), dt.date(2026, 10, 7), dt.date(2026, 10, 7)])
        weeks = self.c.aggregate(_week(), [], prs=prs)["weeks"]
        self.assertEqual([w["prs"] for w in weeks], [2])  # the September one predates logging

    def test_findings_are_split_by_reviewer(self):
        w = self.c.aggregate(_week(), [])["weeks"][0]
        self.assertEqual(sum(w["by_reviewer"]["fanout"].values()), 2)
        self.assertEqual(w["by_reviewer"]["fanout"]["fixed_pre_commit"], 1)
        self.assertEqual(w["by_reviewer"]["convention"]["false_positive"], 1)
        self.assertEqual(w["findings"]["fixed_pre_commit"] + w["findings"]["false_positive"] + w["findings"]["none"], 3)

def _issue(created, closed=None, *labels, **over):
    """An issue as GitHub's REST list gives it, the fields the chart reads."""
    return {"title": "t", "labels": [{"name": x} for x in labels or ("agent-found",)], "created_at": f"{created}T12:00:00Z",
            "closed_at": closed and f"{closed}T12:00:00Z", **over}


class IssuesAndTokensTest(_Fixture):
    def test_an_issue_is_open_from_the_day_it_was_filed_to_the_day_it_closed(self):
        rows = [_issue("2026-10-04"), _issue("2026-10-05"),
                _issue("2026-10-01", "2026-10-04"), _issue("2026-10-01", "2026-10-05"),
                _issue("2026-09-01", "2026-09-27"), _issue("2026-09-01", "2026-09-28"),
                _issue("2026-10-01", None, "judge-bug", "fix")]
        # filed on the 5th: not yet; closed on the 5th: still open; closed Sep 28 to Oct 4: this week's
        self.assertEqual(self.c.open_issues(rows, dt.date(2026, 10, 4)),
                         {"open": 3, "wrong": 0, "opened": 4, "fixed": 0, "unfixed": 2})

    def test_a_close_counts_as_fixed_only_when_completed(self):
        rows = [_issue("2026-10-02", None, "agent-found", "wrong-result"),
                _issue("2026-09-01", "2026-10-02", state_reason="completed"),
                _issue("2026-09-01", "2026-10-03", state_reason="not_planned")]
        self.assertEqual(self.c.open_issues(rows, dt.date(2026, 10, 4)),
                         {"open": 1, "wrong": 1, "opened": 1, "fixed": 1, "unfixed": 1})

    def test_only_the_judges_issues_count(self):
        rows = [_issue("2026-10-01", None, "enhancement"), _issue("2026-10-01", None, "judge-bug", "test-gap"),
                _issue("2026-10-01", pull_request={"url": "u"})]
        self.assertEqual(self.c.open_issues(rows, dt.date(2026, 10, 4)),
                         {"open": 0, "wrong": 0, "opened": 0, "fixed": 0, "unfixed": 0})

    def test_the_issue_panel_pairs_opened_with_closed_and_says_how_many_are_open(self):
        rows = [_issue("2026-10-01"), _issue("2026-10-08"), _issue("2026-10-08"),
                _issue("2026-10-01", "2026-10-08", state_reason="completed"),
                _issue("2026-10-01", "2026-10-09", state_reason="not_planned")]
        weeks = _week(day="2026-09-28") + _week(day="2026-10-06")
        svg = self.c.render_svg(self.c.aggregate(weeks, [], as_of=dt.date(2026, 10, 20), issues=rows))
        fills = {self.c.load_hex().get(f, f): name for _, name, f in self.c.ISSUE_FLOW}
        top = svg.index(">Issues opened and closed<")
        panel = svg[top:svg.index(">Bugs the fix sessions took<", top)]
        bars = [fills[f] for h, f in re.findall(r'<rect x="[\d.]+" y="[\d.]+" width="[\d.]+" height="([\d.]+)" '
                                                r'fill="(#\w+)"/>', panel) if h != "10"]
        self.assertEqual(bars, ["opened", "opened", "fixed", "closed without a fix"])
        self.assertEqual(re.findall(r'font-weight="700" text-anchor="middle" fill="#\w+">(\d+)</text>', panel), ["3", "3"])
        self.assertIn("Issues: 2 opened, 1 fixed, 1 closed without a fix; 3 open at its end.", svg)

    def test_a_render_that_couldnt_read_github_says_so(self):
        svg = self.c.render_svg(self.c.aggregate(_week(), [], as_of=dt.date(2026, 10, 12)))
        self.assertIn("GitHub couldn&#x27;t be read for this render.", svg.replace("&#39;", "&#x27;").replace("couldn't", "couldn&#x27;t"))

    def test_verifys_and_the_weekly_passes_tokens_join_their_week_in_the_token_panel(self):
        tok = {"input": 0, "cache_write": 500_000, "cache_read": 1_000_000, "output": 0}
        rtok = {"input": 0, "cache_write": 0, "cache_read": 2_000_000, "output": 0}
        records = [{"kind": "pass", "date": "2026-10-07", "run": {"spend": {"tokens": {"rules": tok, "total": tok}}}}]
        reviews = [_ev("fanout_audit_run", "2026-09-28T00:00:00Z", {"duration_s": 5, "tokens": rtok})]
        data = self.c.aggregate(reviews + _week(day="2026-09-28") + _week(day="2026-10-06"), records,
                                as_of=dt.date(2026, 10, 20),
                                fix_rows=[{"ts": "2026-10-08T21:00:00Z", "step": "verify", "tokens": tok}])
        self.assertEqual([w["judge_tokens"] for w in data["weeks"]], [None, 3_000_000])
        self.assertEqual([w["fix_tokens"] for w in data["weeks"]], [None, None])   # verify isn't a fix session
        svg = self.c.render_svg(data)
        neutral = self.c._style.NEUTRAL
        judge = re.findall(rf'<rect x="[\d.]+" y="[\d.]+" width="[\d.]+" height="([\d.]+)" fill="{neutral}"/>',
                           svg[svg.index(">Tokens</text>"):])
        self.assertEqual(len([h for h in judge if h != "10"]), 1)   # Oct 5's week; the legend swatch is 10 high
        self.assertIn(">3.0M</text>", svg)
        self.assertIn("Judge: 3.0M tokens.", svg)

    def test_a_fix_session_s_tokens_join_its_week_in_the_token_panel_once_per_session(self):
        rtok = {"input": 0, "cache_write": 0, "cache_read": 2_000_000, "output": 0}
        session = {"input": 0, "cache_write": 1_000_000, "cache_read": 3_000_000, "output": 0}
        fix_rows = [{"ts": "2026-10-07T01:00:00Z", "key": "k1", "outcome": "fixed"},   # a bug's outcome row
                    {"ts": "2026-10-07T01:00:00Z", "key": "k2", "outcome": "left", "tokens": session},   # not a session's
                    {"ts": "2026-10-07T01:00:01Z", "refs": ["B1", "B2"], "tokens": session}]   # `auto_fix._log_tokens`
        reviews = [_ev("fanout_audit_run", "2026-09-28T00:00:00Z", {"duration_s": 5, "tokens": rtok})]
        data = self.c.aggregate(reviews + _week(day="2026-09-28") + _week(day="2026-10-06"), [],
                                as_of=dt.date(2026, 10, 20), fix_rows=fix_rows)
        self.assertEqual([w["fix_tokens"] for w in data["weeks"]], [None, 4_000_000])
        self.assertEqual(data["fix_tokens_from"], "2026-10-07")
        svg = self.c.render_svg(data)
        dim = self.c._style.DIM
        fix = re.findall(rf'<rect x="[\d.]+" y="[\d.]+" width="[\d.]+" height="([\d.]+)" fill="{dim}"/>', svg)
        self.assertEqual(len([h for h in fix if h != "10"]), 1)   # Oct 5's week; the legend swatch is 10 high
        self.assertIn(">fix sessions</text>", svg)
        self.assertIn("Fix sessions: 4.0M tokens.", svg)
        self.assertIn("fix sessions&#x27; from Oct 7", svg.replace("&#39;", "&#x27;"))

    def test_fix_sessions_count_by_outcome_in_the_week_they_were_logged(self):
        rows = [{"ts": "2026-09-29T01:00:00Z", "key": o, "outcome": o} for o in ("fixed", "landed", "left", "not_real")] \
            + [{"ts": "2026-10-07T01:00:00Z", "key": o, "outcome": o} for o in ("expired", "failed", "left")]
        data = self.c.aggregate(_week(day="2026-09-28") + _week(day="2026-10-06"), [], as_of=dt.date(2026, 10, 20),
                                fix_rows=rows)
        self.assertEqual([w["fix_sessions"] for w in data["weeks"]], [
            {"fixed": 2, "left": 1, "not_real": 1},
            {"fixed": 0, "left": 1, "not_real": 1}])   # a failed session is tried again: not an outcome
        svg = self.c.render_svg(data)
        self.assertIn(">50%</text>", svg)
        self.assertIn(">0%</text>", svg)
        self.assertIn("Fix sessions: 2 fixed, 1 handed back, 1 not real / expired.", svg)
        self.assertIn("No fix session in these weeks.", self.c.render_svg(
            self.c.aggregate(_week(day="2026-09-28"), [], as_of=dt.date(2026, 10, 20))))

    def test_a_bug_counts_once_a_week_and_not_while_a_later_night_goes_on_with_it(self):
        def row(key, outcome, **over):
            return {"ts": "2026-09-29T01:00:00Z", "key": key, "outcome": outcome, **over}
        rows = [row("twice", "left", stage="staged"), row("twice", "fixed"),
                row("cut", "left", stage="recital"), row("ci", "left", stage="ci-infra"), row("pr", "left", stage="limit"),
                row("spent", "left", stage="recital", resumes=2), row("again", "left", stage="limit", resumed=True)]
        data = self.c.aggregate(_week(day="2026-09-28"), [], as_of=dt.date(2026, 10, 20), fix_rows=rows)
        self.assertEqual(data["weeks"][0]["fix_sessions"], {"fixed": 1, "left": 2, "not_real": 0})

    def test_the_answers_panel_stacks_each_outcome_to_the_whole(self):
        summed = [o for _, _, outcomes in self.c.ANSWERS for o in outcomes]
        self.assertCountEqual(summed, [k for k, _, _ in self.c.OUTCOMES])

    def test_events_are_dotted_rules_in_the_week_they_fall_in(self):
        self.c.EVENTS = ((dt.date(2026, 10, 8), "something changed"), (dt.date(2027, 1, 1), "not drawn yet"))
        svg = self.c.render_svg(self.c.aggregate(_week(day="2026-09-28") + _week(day="2026-10-06"), [],
                                                 as_of=dt.date(2026, 10, 20)))
        rules = re.findall(r'<line x1="([\d.]+)" x2="\1" y1="[\d.]+" y2="[\d.]+" stroke="#\w+" '
                           r'stroke-dasharray="1.5 2.5"/>', svg)
        self.assertEqual(len(rules), 3)   # a, c and d: b has none, e, f and g are notes here
        for text in ("1  Oct 8", "something changed", "2  Jan 1", "not drawn yet"):
            self.assertIn(f">{text}</text>", svg)


class RenderTest(_Fixture):
    def test_the_week_still_running_is_in_the_json_not_the_picture(self):
        rows = _week(day="2026-09-28") + _week(day="2026-10-06")
        data = self.c.aggregate(rows, [], as_of=dt.date(2026, 10, 7))
        self.assertEqual([w["ongoing"] for w in data["weeks"]], [False, True])
        svg = self.c.render_svg(data)
        self.assertIn(">Sep 28<", svg)
        self.assertNotIn(">Oct 5<", svg)
        self.assertNotIn("Week of Oct 5", svg)   # nor in the <desc>
        ended = self.c.render_svg(self.c.aggregate(rows, [], as_of=dt.date(2026, 10, 12)))
        self.assertIn(">Oct 5<", ended)

    def test_header_and_footer_say_the_drawn_span(self):
        # a thin leading week and the running week aren't drawn, so the dates and sessions leave them out
        rows = _week(day="2026-09-23", sessions=3) + _week(day="2026-09-29") + _week(day="2026-10-06") \
            + _week(day="2026-10-13", sessions=5)
        svg = self.c.render_svg(self.c.aggregate(rows, [], as_of=dt.date(2026, 10, 14)))
        self.assertIn("Since Sep 28, 2026 ·", svg)
        self.assertIn("Data through Oct 11 · 12 sessions", svg)   # _week reuses session ids week to week

    def test_only_a_running_week_says_so(self):
        data = self.c.aggregate(_week(day="2026-10-06"), [], as_of=dt.date(2026, 10, 7))
        self.assertIn("The first week is still running.", self.c.render_svg(data))
        self.assertIn("<desc id=\"d\">The first week is still running.</desc>", self.c.render_svg(data))

    def test_the_token_slot_is_a_note_until_a_whole_week_of_reviewer_tokens_is_logged(self):
        tok = {"input": 0, "cache_write": 0, "cache_read": 300_000, "output": 0}
        logged = [_ev("fanout_audit_run", "2026-10-13T00:00:00Z", {"duration_s": 5, "tokens": tok})]
        base = _week(day="2026-09-28") + _week(day="2026-10-06")
        ongoing = self.c.render_svg(self.c.aggregate(base + logged, [], as_of=dt.date(2026, 10, 14)))
        self.assertIn("Reviewer tokens: logged since Oct 13 (#1807)", ongoing)
        self.assertNotIn(">Tokens</text>", ongoing)
        self.assertIn("Reviewer tokens: not logged yet", self.c.render_svg(self.c.aggregate(base, [])))
        whole = self.c.render_svg(self.c.aggregate(base + logged + _week(day="2026-10-20"), [],
                                                   as_of=dt.date(2026, 10, 27)))
        self.assertIn(">Tokens</text>", whole)
        self.assertIn(">0.3M</text>", whole)

    def test_every_legend_and_label_ends_inside_the_picture(self):
        # Four full reviewer names overran slot f's legend past the right edge ("Plan r").
        tok = {"input": 0, "cache_write": 0, "cache_read": 300_000, "output": 0}
        logged = [_ev("fanout_audit_run", "2026-10-13T00:00:00Z", {"duration_s": 5, "tokens": tok})]
        svg = self.c.render_svg(self.c.aggregate(_week(day="2026-09-28") + _week(day="2026-10-06") + logged
                                                 + _week(day="2026-10-20"), [], as_of=dt.date(2026, 10, 27)))
        self.assertIn(">Tokens</text>", svg)
        width = float(re.search(r'viewBox="0 0 ([\d.]+) ', svg).group(1))
        for x, size, text in re.findall(r'<text x="([\d.]+)" y="[\d.]+" font-size="(9|10|11)">([^<]+)</text>', svg):
            end = float(x) + self.c._CHAR_W[int(size)] * len(text)
            self.assertLessEqual(end, width, f"{text!r} ends at {end:.0f}, past {width:.0f}")

    def test_thin_weeks_before_logging_got_going_are_in_the_json_not_the_picture(self):
        rows = _week(day="2026-09-21", sessions=3) + _week(day="2026-09-28") + _week(day="2026-10-06")
        data = self.c.aggregate(rows, [], as_of=dt.date(2026, 10, 20))
        self.assertEqual(data["weeks"][0]["week"], "2026-09-21")
        svg = self.c.render_svg(data)
        self.assertNotIn(">Sep 21<", svg)
        self.assertIn(">Sep 28<", svg)
        only = self.c.render_svg(self.c.aggregate(_week(day="2026-09-21", sessions=3), [],
                                                  as_of=dt.date(2026, 10, 20)))
        self.assertIn(">Sep 21<", only)  # all there is: still drawn

    def test_same_numbers_same_bytes(self):
        data = self.c.aggregate(_week(), [], as_of=dt.date(2026, 10, 12))
        self.assertEqual(self.c.render_svg(data), self.c.render_svg(json.loads(json.dumps(data))))

    def test_axis_ticks_are_round_and_cover_the_data(self):
        self.assertEqual(self.c._ticks(234), [0, 100, 200, 300])
        self.assertEqual(self.c._ticks(89), [0, 25, 50, 75, 100])
        self.assertEqual(self.c._ticks(33), [0, 10, 20, 30, 40])
        self.assertEqual(self.c._ticks(0), [0, 1])
        self.assertEqual(self.c._ticks(3), [0, 1, 2, 3])
        self.assertEqual(self.c._ticks(3, percent=True), [0, 25, 50, 75, 100])

    def test_text_is_escaped_for_xml(self):
        self.assertEqual(self.c.esc('a<b & "c"\x07'), "a&lt;b &amp; &quot;c&quot;")

    def test_the_numbers_are_in_the_description(self):
        svg = self.c.render_svg(self.c.aggregate(_week(), [], as_of=dt.date(2026, 10, 12)))
        self.assertIn('role="img"', svg)
        self.assertIn("12 changes reviewed across 12 sessions, 0 PRs merged; 3 findings, 1 fixed before commit", svg)

    def test_the_svg_parses(self):
        import xml.etree.ElementTree as ET
        rows = _week(day="2026-09-28", sessions=3) + _week(day="2026-10-06")
        ET.fromstring(self.c.render_svg(self.c.aggregate(rows, [{"kind": "pass", "date": "2026-10-09", "bugs": []}])))


class PublishTest(_Fixture):
    def setUp(self):
        super().setUp()
        self.data = self.c.aggregate(_week(), [], as_of=dt.date(2026, 10, 12))   # the week has ended: drawn
        self.svg = self.c.render_svg(self.data)
        self.state = self.tmp / "chart" / "pushed.json"

    def publish(self, svg=None, **kw):
        return self.c.publish(svg or self.svg, self.data, git=self.git(**kw), state_path=self.state)

    def test_first_run_pushes_one_parentless_commit_to_judge_assets(self):
        result = self.publish()
        self.assertIn("pushed", result)
        [push] = self.remote.pushes()
        self.assertEqual(push, ["push", "--force", "origin", f"{result['pushed']}:refs/heads/judge-assets"])
        [commit] = [c for c in self.remote.calls if c[0] == "commit-tree"]
        self.assertNotIn("-p", commit)
        tree = self.remote.objects[commit[1]]
        self.assertEqual([line.split("\t")[1] for line in tree.splitlines()[1:]],
                         ["README.md", "effectiveness.json", "effectiveness.svg"])

    def test_the_week_chart_is_published_beside_the_weekly_one_and_a_change_pushes(self):
        week = self.c._week.render_svg(self.c._week.history([], [], [], set(), as_of=dt.date(2026, 12, 8),
                                                            recital_from=None, last_pass=None))
        others = {"week-by-area.svg": week}
        result = self.c.publish(self.svg, self.data, git=self.git(), state_path=self.state, others=others)
        [commit] = [c for c in self.remote.calls if c[0] == "commit-tree"]
        tree = self.remote.objects[commit[1]]
        names = [line.split("\t")[1] for line in tree.splitlines()[1:]]
        self.assertIn("week-by-area.svg", names)
        self.assertIn("pushed", result)
        changed = {**others, "week-by-area.svg": week.replace("prompts went", "prompts  went")}
        self.assertIn("pushed", self.c.publish(self.svg, self.data, git=self.git(), state_path=self.state,
                                               others=changed))

    def test_an_empty_history_is_published_too(self):
        empty = self.c.aggregate([], [])
        result = self.c.publish(self.c.render_svg(empty), empty, git=self.git(), state_path=self.state)
        self.assertIn("pushed", result)

    def test_a_byte_identical_chart_is_not_pushed_again(self):
        self.publish()
        self.assertEqual(self.publish(), {"skipped": "unchanged"})
        self.assertEqual(len(self.remote.pushes()), 1)

    def test_the_push_message_gives_the_footers_date(self):
        # the log runs to Oct 13, inside the week still running; the footer and the message stop at Oct 11
        data = self.c.aggregate(_week() + _week(day="2026-10-13", sessions=1), [], as_of=dt.date(2026, 10, 14))
        self.c.publish(self.c.render_svg(data), data, git=self.git(), state_path=self.state)
        [commit] = [c for c in self.remote.calls if c[0] == "commit-tree"]
        self.assertEqual(commit[3], "chart: data through 2026-10-11")

    def test_a_changed_chart_is_pushed(self):
        self.publish()
        self.assertIn("pushed", self.publish(svg=self.svg.replace("per week", "per week ")))
        self.assertEqual(len(self.remote.pushes()), 2)

    def test_a_deleted_branch_is_pushed_again(self):
        self.publish()
        self.remote.ref = None
        self.assertIn("pushed", self.publish())

    def test_a_failed_push_raises_and_records_nothing_so_the_next_run_retries(self):
        self.remote.fail_push = True
        with self.assertRaises(RuntimeError):
            self.publish()
        self.assertFalse(self.state.exists())
        self.assertIn("pushed", self.publish())

    def test_dry_run_plans_the_push_without_making_it(self):
        result = self.publish(dry=True)
        self.assertIn("planned", result)
        self.assertEqual(self.remote.pushes(), [])
        self.assertFalse(self.state.exists())


class AllowlistTest(_Fixture):
    def test_only_judge_assets_can_be_pushed(self):
        sha = "a" * 40
        self.assertTrue(self.c.allowed(["push", "--force", "origin", f"{sha}:refs/heads/judge-assets"]))
        for args in (["push", "--force", "origin", f"{sha}:refs/heads/main"],
                     ["push", "--force", "origin", f"{sha}:refs/heads/judge-assets", "--tags"],
                     ["push", "--force", "origin", "HEAD:refs/heads/judge-assets"],
                     ["push", "--force", "origin", f"{sha}:main"],
                     ["push", "origin", "main"],
                     ["commit-tree", sha, "-p", "HEAD"],
                     ["commit-tree", sha, "-m", "anything else"],
                     ["checkout", "main"], ["reset", "--hard"], ["ls-remote", "origin", "refs/heads/main"]):
            with self.subTest(args=args):
                self.assertFalse(self.c.allowed(args))
                with self.assertRaises(self.c.GitRefused):
                    self.git()(*args)


class UpdateTest(_Fixture):
    def setUp(self):
        super().setUp()
        # nor this machine's real transcripts: the week chart counts the prompts in them
        for p in (mock.patch.object(self.c, "_request_records", lambda: []),
                  mock.patch.object(self.c, "merged_prs_since", lambda *a, **k: None)):   # nor its merged PRs
            p.start()
            self.addCleanup(p.stop)
        (self.tmp / "events.jsonl").write_text("".join(json.dumps(e) + "\n" for e in _week()), encoding="utf-8")

    def test_update_writes_the_files_and_pushes(self):
        result = self.c.update(push=True, git=self.git(), out_dir=self.tmp / "out")
        self.assertIn("pushed", result)
        self.assertTrue((self.tmp / "out" / "effectiveness.svg").is_file())
        self.assertEqual(json.loads((self.tmp / "out" / "effectiveness.json").read_text(encoding="utf-8"))["weeks"][0]["changes"], 12)

    def test_update_counts_the_owners_issues_and_a_github_failure_still_draws_the_rest(self):
        self.github.add("t", labels=("agent-found",), created="2026-10-01T00:00:00Z")
        self.c.update(push=False, git=self.git(), out_dir=self.tmp / "out")
        read = lambda: json.loads((self.tmp / "out" / "effectiveness.json").read_text(encoding="utf-8"))  # noqa: E731
        self.assertEqual(read()["weeks"][0]["issues"]["open"], 1)

        def down(args, input):
            raise gh_issues.GhError("gh api exited 1: HTTP 401: Bad credentials")
        with mock.patch.object(self.c._issues, "_default_run", down):
            result = self.c.update(push=False, git=self.git(), out_dir=self.tmp / "out")
        self.assertNotIn("error", result)
        self.assertIsNone(read()["weeks"][0]["issues"])

    def test_a_push_failure_comes_back_as_an_error_not_a_raise(self):
        self.remote.fail_push = True
        result = self.c.update(push=True, git=self.git(), out_dir=self.tmp / "out")
        self.assertIn("permission denied", result["error"])

    def test_without_push_no_git_runs(self):
        self.c.update(push=False, git=self.git(), out_dir=self.tmp / "out")
        self.assertEqual(self.remote.calls, [])


if __name__ == "__main__":
    unittest.main()
