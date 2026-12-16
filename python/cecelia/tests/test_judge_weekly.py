"""Tests for `scripts/judge/weekly.py` — the weekly judge pass.

Design: docs/ai-assist/WEEKLY_JUDGE.md. No test spawns `claude`, `gh` or `pixi`, or touches the real
repo's git: the sweep, verify and rule steps, `pin` and `prepare_worktree` are patched or injected, and
publish gets a fake runner. The store is a temp dir.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import importlib.util
import json
import os
import pathlib
import subprocess
import sys
import unittest
from unittest import mock

from cecelia.tests.test_judge_chart import FakeRemote
from cecelia.tests.test_judge_record import _bug, _Fixture

_REPO = pathlib.Path(__file__).resolve().parents[3]
_WEEKLY_PATH = _REPO / "scripts" / "judge" / "weekly.py"


def _load_weekly():
    spec = importlib.util.spec_from_file_location("weekly", _WEEKLY_PATH)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _worktrees_under(repo: pathlib.Path, root: pathlib.Path) -> list[str]:
    """The worktrees `repo` has registered under `root`, stale (`prunable`) ones included."""
    out = subprocess.run(["git", "worktree", "list", "--porcelain"], cwd=str(repo), capture_output=True,
                         text=True, encoding="utf-8", check=False).stdout
    paths = (line[len("worktree "):] for line in out.splitlines() if line.startswith("worktree "))
    return [p for p in paths if pathlib.Path(p).resolve().is_relative_to(root.resolve())]


class _WeeklyFixture(_Fixture):
    def setUp(self):
        super().setUp()
        self.w = _load_weekly()
        self.rec = self.w._record   # the module the pass writes with
        # never the real projects dir: the run-review scan and the fixture step read an empty one unless a
        # test says so. The fixture step would otherwise fall back to the dev config's projects dir and
        # cut real images into the state dir, so reaching that fallback at all fails the test
        env = mock.patch.dict(os.environ, {"CECELIA_AGENT_APP_PROJECTS": str(self.tmp / "no-projects"),
                                           self.w._fixture_requests.ENV: str(self.tmp / "no-projects")})
        env.start()
        self.addCleanup(env.stop)
        def no_config(*_a, **_k):
            raise AssertionError("a test reached the dev config's projects dir")
        cfg = mock.patch.object(self.w._fixture_requests, "configured_projects", no_config)
        cfg.start()
        self.addCleanup(cfg.stop)
        # never the real `gh`: the issue layout is the default, and a test that reached it would file,
        # close and comment on the real repo. A test that wants issues passes a fake `Gh`
        def no_gh(args, input):
            raise AssertionError(f"a test reached the real gh: gh {' '.join(args[:3])}")
        guard = mock.patch.object(self.w._issues, "_default_run", no_gh)
        guard.start()
        self.addCleanup(guard.stop)
        # a live pass reads the agent-found issues through that `gh`: none here, unless a test passes `agent_found=`
        intake = mock.patch.object(self.w, "_default_intake", lambda events, ts, write: ([], {}))
        intake.start()
        self.addCleanup(intake.stop)
        # never the real coherence tools: a live pass would run npx/uvx over the checkout. A test that wants
        # counts passes `coherence=`
        self.counted = []
        coh = mock.patch.object(self.w._coherence, "run",
                                lambda root, **_k: self.counted.append(root) or {"counts": {"clones": 1}})
        coh.start()
        self.addCleanup(coh.stop)
        # never the real `git push` either: the chart step pushes to `judge-assets` unless `--no-pr`.
        # Every `chart.Git` talks to an in-memory remote instead
        self.chart_remote = FakeRemote()
        chart_guard = mock.patch.object(self.w._chart.Git, "_default_run",
                                        lambda _self, args, input: self.chart_remote(args, input))
        chart_guard.start()
        self.addCleanup(chart_guard.stop)
        # never the real repo's git: `main()` runs a live pass, whose `pin` fetches and whose
        # `prepare_worktree` adds `<state_dir>/judge-worktree` to the repo the tests run in. The state
        # dir is a temp dir, so each run left a `prunable` worktree in the real repo. The fakes record
        # instead; `WorktreeTest` runs `real_prepare_worktree` on a repo of its own
        self.pinned, self.prepared = [], []
        self.real_prepare_worktree = self.w.prepare_worktree
        for name, fake in (("pin", lambda ref, repo=None: self.pinned.append(ref) or "0" * 40),
                           ("prepare_worktree", lambda path, sha, repo=None: self.prepared.append(path))):
            p = mock.patch.object(self.w, name, fake)
            p.start()
            self.addCleanup(p.stop)
        # the guard: no worktree of the real repo under this test's temp dir (other sessions add
        # and remove worktrees of the same repo meanwhile, so a before/after diff would be flaky)
        self.addCleanup(lambda: self.assertEqual(_worktrees_under(self.w._REPO, self.tmp), []))
        self.swept = {}

        self.fail_steps: dict = {}   # step → error its judge "failed" with

        def sweep(events, *, date, sha, previous, judge=None, merged_prs=None, meter=None, failures=None,
                  rerun=None):
            self.swept.update(previous=previous, sha=sha, rerun=rerun, events=list(events))
            if isinstance(self.fail_steps.get("sweep"), BaseException):
                raise self.fail_steps["sweep"]
            if self.fail_steps.get("sweep"):
                failures["sweep"] = self.fail_steps["sweep"]
            meter.update(input=10, cache_write=0, cache_read=2000, output=300, models=["claude-sonnet-5-5"])
            return [_bug("B1"), _bug("B2", verify={"verdict": "decide", "date": date})], 0.4

        def verify(bugs, *, date, sha, agent=None):
            return bugs, {"groups": 1, "verified": 1, "failed": 0, "waiting": 0, "usd": 2.0,
                          "tokens": {"input": 5, "cache_write": 1000, "cache_read": 50000, "output": 4000,
                                     "models": ["claude-opus-5-5"]}}

        def propose(events, *, date, assign=None, meter=None, failures=None, answered=None):
            self.answered = answered
            if self.fail_steps.get("rules"):
                failures["rules"] = self.fail_steps["rules"]
                return [], [], {"agent_made": 0, "legacy": 0, "unknown": 0}, 0.0
            meter.update(input=1, output=200)
            rows = [{"rule": "CLAUDE.md → *Testing*", "findings": 4, "sessions": 3, "agent_made": 4, "legacy": 0}]
            props = [{"id": "P1", "kind": "tighten", "rule": rows[0]["rule"], "summary": "s", "sources": ["a"]}]
            return rows, props, {"agent_made": 4, "legacy": 0, "unknown": 0}, 0.5

        def plan_postmortem(events, *, date, sha, history=(), judge=None, meter=None, failures=None, answered=None):
            self.plan_pm_args = {"history": history, "answered": answered}
            return {"edits": 0, "judged": [], "cases": [], "noise": 0}, list(self.plan_props), 0.0

        self.plan_props: list = []
        for mod, name, fn in ((self.w._bugs, "sweep", sweep), (self.w._verify, "verify", verify),
                              (self.w._rules, "propose", propose),
                              (self.w._plan_postmortem, "run", plan_postmortem)):
            p = mock.patch.object(mod, name, fn)
            p.start()
            self.addCleanup(p.stop)

    def run_pass(self, **kw):
        return self.w.weekly(ref="HEAD", live=False, date=kw.pop("date", "2026-10-05"), **kw)


class WeeklyTest(_WeeklyFixture):
    def test_agent_found_issues_join_the_sweep_and_a_closed_one_ends_its_bug(self):
        row = {"event": "agent_found_issue", "ts": "2026-10-04T00:00:00Z", "payload": {"key": "issue-5", "number": 5}}
        record = self.run_pass(agent_found=lambda events, ts, write: ([row], {1: "not_planned"}))
        self.assertIn(row, self.swept["events"])
        self.assertNotIn("agent_found", record["run"].get("failed") or {})

    def test_a_failing_intake_is_said_and_the_pass_goes_on(self):
        def down(events, ts, write):
            raise RuntimeError("HTTP 502")
        record = self.run_pass(agent_found=down)
        self.assertIn("HTTP 502", record["run"]["failed"]["agent_found"])
        self.assertEqual(len(record["bugs"]), 2)

    def test_a_live_pass_mutates_untested_functions_in_its_pinned_worktree(self):
        self.run_pass()
        self.assertIsNone(self.swept["rerun"])   # no worktree at the pinned SHA: nothing to mutate in
        wt = pathlib.Path(self.tmp) / "wt"
        self.w.weekly(ref="HEAD", live=True, worktree=wt, date="2026-10-05")
        calls = []
        with mock.patch.object(self.w._bugs, "default_rerun", lambda *a, **kw: calls.append((a, kw)) or {}):
            self.swept["rerun"]("m.py", 3, 5)
        (args, kw), = calls
        self.assertEqual((args, kw["root"]), (("m.py", 3, 5), wt))
        self.assertFalse(any(k.startswith("PIXI_") for k in kw["env"]))   # the worktree's own env, not ours

    def test_a_live_pass_counts_coherence_in_its_pinned_worktree_and_a_dry_one_does_not(self):
        self.assertNotIn("coherence", self.run_pass())
        self.assertEqual(self.counted, [])
        wt = pathlib.Path(self.tmp) / "wt"
        record = self.w.weekly(ref="HEAD", live=True, worktree=wt, date="2026-10-05")
        self.assertEqual(self.counted, [wt])
        self.assertEqual(record["coherence"]["counts"], {"clones": 1})
        self.assertEqual(self.rec.validate(record), [])
        self.assertIn("## Coherence counts", self.rec.render_markdown(record))

    def test_a_pass_makes_a_valid_record_with_its_spend_summed(self):
        record = self.run_pass()
        self.assertEqual(self.rec.validate(record), [])
        self.assertEqual(record["run"]["sha"], self.swept["sha"])
        self.assertEqual(record["run"]["spend"]["total_usd"], 2.9)
        self.assertEqual(record["queue"], [{"kind": "bug", "ref": "B2"}])
        self.assertEqual(record["proposals"][0]["kind"], "tighten")
        self.assertEqual((record["run"]["rules_window_days"], record["run"]["min_sessions"]), (30, 3))
        self.assertEqual(record["run"]["swept"], ["fanout", "convention", "result", "test_value"])   # the next pass reads it

    def test_tokens_are_kept_per_step_and_summed(self):
        tok = self.run_pass()["run"]["spend"]["tokens"]
        self.assertEqual(tok["total"], {"input": 16, "cache_write": 1000, "cache_read": 52000, "output": 4500,
                                        "models": ["claude-opus-5-5", "claude-sonnet-5-5"]})
        self.assertEqual(tok["rules"], {"input": 1, "output": 200})
        md = self.rec.render_markdown(self.run_pass())
        self.assertIn("| Tokens | 4.5k out · 16 in (+ cache read 52.0k, cache write 1.0k) — sweep 2.3k · "
                      "verify 55.0k · rules 201 |", md)

    def test_owner_answers_go_into_the_previous_record_before_its_bugs_are_carried(self):
        prev = self.build("2026-09-28", bugs=[_bug("B1")])
        self.rec.write(prev)
        self.w._review.append_review("bug_status", "2026-09-28", "B1", "wont_fix")
        stored = self.tmp / "judge-runs" / "2026-09-28.json"
        self.run_pass(persist=False)
        self.assertEqual(self.rec.load(stored)["bugs"][0]["status"], "open")       # a dry run writes nothing
        self.assertEqual(self.swept["previous"]["bugs"][0]["status"], "wont_fix")
        self.run_pass()
        self.assertEqual(self.rec.load(stored)["bugs"][0]["status"], "wont_fix")

    def test_an_answer_to_an_older_record_given_after_the_last_pass_reaches_its_bug(self):
        self.rec.write(self.build("2026-09-21", bugs=[_bug("B1")]))
        self.rec.write(self.build("2026-09-28", bugs=[_bug("B3", key="fanout-b1")]))
        self.w._review.append_review("bug_status", "2026-09-21", "B1", "wont_fix")   # now: after 09-28's pass
        self.assertEqual(self.w._review.applied_pass_records()[-1]["bugs"][0]["status"], "wont_fix")   # judge-review's view
        self.run_pass()
        self.assertEqual(self.swept["previous"]["bugs"][0]["status"], "wont_fix")

    def test_an_answer_to_a_rule_proposal_reaches_the_rules_step(self):
        rule = "CLAUDE.md → *Testing*"
        self.rec.write(self.build("2026-09-28", proposals=[
            {"id": "P1", "kind": "tighten", "rule": rule, "summary": "s", "sources": ["a"]}]))
        row = self.w._review.append_review("rule_status", "2026-09-28", "P1", "rejected")
        self.run_pass()
        self.assertEqual(self.answered, {rule: row["ts"]})

    def test_a_crash_still_writes_a_failure_record_and_its_pr(self):
        def crash(**kwargs):
            kwargs["state"].update(stage="verify", sha="abc123")
            raise RuntimeError("agent down")
        with mock.patch.object(self.w, "weekly", crash), \
                mock.patch.object(self.w, "publish", return_value="url") as publish:
            self.assertEqual(self.w.main(["--no-issues", "--date", "2026-10-05"]), 1)
        self.assertEqual(publish.call_args.args[0]["kind"], "failure")
        rec = self.rec.load(self.tmp / "judge-runs" / "2026-10-05.json")
        self.assertEqual((rec["kind"], rec["run"]["stage"], rec["run"]["sha"]), ("failure", "verify", "abc123"))

    def _limited(self, retry_left, message="You've hit your session limit · resets 1:40am (Australia/Sydney)"):
        self.fail_steps["sweep"] = self.w._judge.RateLimited(message)
        with mock.patch.dict(os.environ, {"JUDGE_RETRY_LEFT": str(retry_left)}), \
                mock.patch.object(self.w, "publish", return_value="url") as publish:
            code = self.w.main(["--no-issues", "--date", "2026-10-05"])
        self.assertEqual(self.prepared, [self.tmp / "judge-worktree"])   # the live pass, against the fake
        return code, publish, json.loads(self.w.ratelimit_path().read_text(encoding="utf-8"))

    def test_a_usage_limit_fails_the_pass_instead_of_recording_nothing_judged(self):
        code, publish, limit = self._limited(0)
        self.assertEqual(code, self.w.EX_TEMPFAIL)
        rec = self.rec.load(self.tmp / "judge-runs" / "2026-10-05.json")
        self.assertEqual((rec["kind"], rec["run"]["stage"]), ("failure", "bugs"))
        self.assertIn("session limit · resets 1:40am", rec["run"]["error"])
        # no attempts left: this one's failure is the PR
        self.assertEqual(publish.call_args.args[0]["kind"], "failure")
        self.assertFalse(limit["retry"])
        self.assertEqual(limit["stage"], "bugs")

    def test_a_usage_limit_with_a_retry_to_follow_opens_no_pr(self):
        # 1:40am Sydney is up to 24h off on the real clock: any reset is "close enough" here
        with mock.patch.object(self.w, "RETRY_MAX_WAIT", self.w._dt.timedelta(days=1)):
            code, publish, limit = self._limited(2)
        self.assertEqual(code, self.w.EX_TEMPFAIL)
        publish.assert_not_called()
        self.assertTrue(limit["retry"])
        reset = self.w._dt.datetime.fromisoformat(limit["reset"])
        self.assertLess(reset - self.w._dt.datetime.now(self.w._dt.timezone.utc), self.w._dt.timedelta(days=1))
        # the failure record is still written; the retry's pass record replaces it
        self.assertEqual(self.rec.load(self.tmp / "judge-runs" / "2026-10-05.json")["kind"], "failure")

    def test_a_reset_too_far_off_is_not_waited_for(self):
        with mock.patch.object(self.w, "RETRY_MAX_WAIT", self.w._dt.timedelta(minutes=1)):
            code, publish, limit = self._limited(2)
        self.assertEqual((code, limit["retry"]), (self.w.EX_TEMPFAIL, False))
        self.assertEqual(publish.call_args.args[0]["kind"], "failure")

    def test_a_failed_step_is_recorded_and_said_not_read_as_a_quiet_week(self):
        self.fail_steps.update(sweep="judge failed (exit 1): overloaded", rules="judge failed (exit 1): `boom`")
        record = self.run_pass()
        self.assertEqual(self.rec.validate(record), [])
        self.assertEqual(set(record["run"]["failed"]), {"sweep", "rules"})
        body = self.w._pr_body(record)
        self.assertIn("**The bug sweep's judge failed** (`judge failed (exit 1): overloaded`)", body)
        self.assertIn("**Rules: the judge failed** (`judge failed (exit 1): 'boom'`)", body)
        self.assertNotIn("nothing broken in enough sessions", body)
        md = self.rec.render_markdown(record)
        self.assertIn("| Failed | sweep: `judge failed (exit 1): overloaded` |", md)
        self.assertIn("The rule-mapping judge failed this pass", md)
        self.fail_steps.clear()
        self.assertNotIn("failed", self.run_pass()["run"])

    def test_a_plan_proposal_does_not_hide_a_failed_rules_step(self):
        self.fail_steps.update(rules="judge failed (exit 1): boom")
        self.plan_props = [{"id": "M1", "kind": "plan_miss", "rule": "PLAN_REVIEW.md → *Reviewer prompt* (x)",
                            "summary": "missed x in 2 plans", "sources": ["s"], "cases": []}]
        record = self.run_pass()
        self.assertEqual(self.rec.validate(record), [])
        body = self.w._pr_body(record)
        self.assertIn("**Rules: the judge failed**", body)
        self.assertIn("**Plan review: 1 proposal(s).**", body)
        self.assertNotIn("Rules: 1 proposal", body)
        self.assertIn("and **1 plan review proposal(s)**", self.w._rules_body(record))
        self.assertNotIn("~/", self.w._rules_body(record))   # a PR body names no local path

    def test_the_headline_counts_verified_bugs_and_landed_fixes(self):
        fix = {"commit": "abcdef0123" + "0" * 30, "subject": "fix: x (fanout-b1)", "pr": 1430}
        bugs = [_bug("B1", fix_landed=[fix], first_seen="2026-09-28", opened="2026-09-28"),
                _bug("B2", verify={"verdict": "fix", "date": "2026-10-05"}),
                _bug("B3", status="gone", fix_landed=[{**fix, "pr": None}]),
                _bug("B4", status="unjudged", fix_landed=[fix])]
        record = self.build("2026-10-05", bugs=bugs)
        body = self.w._pr_body(record)
        # B1 is open but no agent checked it: "verified" counts only B2
        # the confirmed one is among the fixed; the other two are still waiting on the judge
        self.assertIn("**Bugs: 2 open** (1 verified, 1 new), 1 fixed since the last pass, "
                      "2 more with a fix landed, awaiting re-check, 1 waiting for the judge.", body)
        md = self.rec.render_markdown(record)
        self.assertIn("**Fix landed:** `abcdef01` #1430 — awaiting re-check", md)
        self.assertIn("**Fix landed:** `abcdef01` — confirmed fixed", md)
        self.assertIn("A fix landed for 3 bug(s) (a commit names the bug's key): "
                      "1 confirmed fixed, 2 awaiting re-check.", md)
        self.assertIn("· `fanout-b4` — still there · fix landed `abcdef01` #1430", md)

    def test_a_landed_fix_verify_dismissed_counts_as_fixed_in_the_headline(self):
        fix = [{"commit": "abcdef0123", "subject": "fix"}]
        record = self.build("2026-10-05", bugs=[_bug("B1", status="dismissed", fix_landed=fix),
                                                _bug("B2", status="gone"), _bug("B3", status="dismissed"),
                                                # a repeated error verify found fixed stays dismissed (muted)
                                                _bug("B4", status="dismissed", repeat=True, verify={"verdict": "fixed"})])
        self.assertIn("3 fixed since the last pass, 0 waiting", self.w._pr_body(record))

    def test_the_headline_says_parked_bugs_and_the_backlog_against_the_last_pass(self):
        self.rec.write(self.build("2026-09-28", bugs=[_bug(f"B{i}", status="unjudged") for i in range(1, 4)]))
        record = self.run_pass()
        self.assertEqual(record["run"]["backlog_last"], 3)
        record["bugs"] += [_bug("B9", status="parked", verify={"verdict": "guard", "date": "2026-10-05"}),
                           _bug("B10", status="parked", verify={"verdict": "guard", "date": "2026-10-05"}, recheck="x")]
        self.assertIn("**Bugs: 2 open** (1 verified, 2 new), 2 parked (can't happen yet; 1 due a re-check), 0 fixed since the last pass, "
                      "0 waiting for the judge (last pass 3)", self.w._pr_body(record))

    def test_the_issue_mirror_reports_on_the_record_and_never_fails_the_pass(self):
        from cecelia.tests.test_judge_issues import REPO, FakeGitHub
        record = self.run_pass()
        self.rec.write(record)
        github = FakeGitHub()
        report = self.w.mirror_issues(record, gh=self.w._issues.Gh(REPO, github, sleep=lambda s: None))
        self.assertEqual(report["filed"], ["fanout-b2"])   # B2 is `decide`; B1 has no verdict yet
        self.assertEqual(self.rec.load(self.tmp / "judge-runs" / "2026-10-05.json")["run"]["issues"], report)
        github.crash_on = ["api", "user"]
        broken = self.w.mirror_issues(record, gh=self.w._issues.Gh(REPO, github, sleep=lambda s: None))
        self.assertEqual(broken, {"error": "RuntimeError: pass died"})
        self.assertEqual(self.rec.load(self.tmp / "judge-runs" / "2026-10-05.json")["run"]["issues"], broken)

    def test_an_older_record_than_the_newest_is_never_mirrored(self):
        # `judge-weekly --date <past>`: the issues follow the newest record, as `judge-issues --apply` insists
        from cecelia.tests.test_judge_issues import REPO, FakeGitHub
        self.rec.write(self.build("2026-10-12"))
        record = self.run_pass()
        self.rec.write(record)
        github = FakeGitHub()
        report = self.w.mirror_issues(record, gh=self.w._issues.Gh(REPO, github, sleep=lambda s: None))
        self.assertEqual(github.calls, [])
        self.assertIn("isn't the newest pass record (2026-10-12)", report["error"])
        # its status comment says it is superseded, not that the mirror failed
        text = self.w._issues.status_text(record, report, repo=REPO)
        self.assertIn("superseded by the pass of 2026-10-12", text)
        self.assertNotIn("mirror failed", text)
        self.assertEqual(self.rec.load(self.tmp / "judge-runs" / "2026-10-05.json")["run"]["issues"], report)

    def test_a_failure_never_replaces_a_pass_record(self):
        self.rec.write(self.build("2026-10-05"))
        with mock.patch.object(self.w, "weekly", side_effect=RuntimeError("boom")), \
                mock.patch.object(self.w, "publish") as publish:
            self.assertEqual(self.w.main(["--no-issues", "--date", "2026-10-05"]), 1)
        publish.assert_not_called()
        self.assertEqual(self.rec.load(self.tmp / "judge-runs" / "2026-10-05.json")["kind"], "pass")

    def test_a_rerun_the_same_day_replaces_its_record(self):
        record = self.run_pass()
        self.rec.write(record)
        with mock.patch.object(self.w, "weekly", return_value=record), \
                mock.patch.object(self.w, "publish", return_value="url"):
            self.assertEqual(self.w.main(["--no-issues"]), 0)
            self.assertEqual(self.w.main(["--no-issues", "--no-pr"]), 0)


    def test_the_chart_is_pushed_after_the_pass_and_not_with_no_pr(self):
        record = self.run_pass()
        with mock.patch.object(self.w, "weekly", return_value=record), \
                mock.patch.object(self.w, "publish", return_value="url"):
            self.assertEqual(self.w.main(["--no-issues", "--no-pr"]), 0)
            self.assertEqual(self.chart_remote.pushes(), [])
            self.assertEqual(self.w.main(["--no-issues"]), 0)
        [push] = self.chart_remote.pushes()
        self.assertTrue(push[3].endswith(":refs/heads/judge-assets"))
        self.assertIn("pushed", self.rec.load(self.tmp / "judge-runs" / f"{record['date']}.json")["run"]["chart"])

    def test_a_chart_crash_never_fails_the_pass(self):
        record = self.run_pass()
        with mock.patch.object(self.w, "weekly", return_value=record), \
                mock.patch.object(self.w, "publish", return_value="url"), \
                mock.patch.object(self.w._chart, "render_svg", side_effect=ValueError("bad data")):
            self.assertEqual(self.w.main(["--no-issues"]), 0)
        chart = self.rec.load(self.tmp / "judge-runs" / f"{record['date']}.json")["run"]["chart"]
        self.assertEqual(chart, {"error": "ValueError: bad data"})


class IssueLayoutTest(_WeeklyFixture):
    """The issue layout, the default (plan P4): issues + a status comment, a PR only for rules."""

    def _main(self, argv, *, proposals=True, env=None):
        record = self.run_pass()
        if not proposals:
            record["proposals"] = []
        env = env or {}
        with mock.patch.dict(os.environ, env), \
                mock.patch.object(self.w, "weekly", return_value=record), \
                mock.patch.object(self.w, "mirror_issues", return_value={"filed": []}) as mirror, \
                mock.patch.object(self.w, "publish", return_value="pr-url") as publish, \
                mock.patch.object(self.w, "close_run_prs", return_value=[]) as close, \
                mock.patch.object(self.w, "post_status", return_value="status") as status:
            if "JUDGE_ISSUES" not in env:   # the default, whatever the shell running the tests set
                os.environ.pop("JUDGE_ISSUES", None)
            code = self.w.main(argv)
        return code, mirror, publish, close, status

    def test_proposals_get_a_rules_only_pr_and_every_pass_a_status_comment(self):
        code, mirror, publish, close, status = self._main(["--issues"])
        self.assertEqual(code, 0)
        mirror.assert_called_once()
        self.assertTrue(publish.call_args.kwargs["rules_only"])
        self.assertEqual(status.call_args.kwargs["pr"], "pr-url")
        close.assert_not_called()   # publish closes the older ones itself

    def test_no_proposals_no_pr_and_the_old_record_prs_are_closed(self):
        _, _, publish, close, status = self._main(["--issues"], proposals=False)
        publish.assert_not_called()
        close.assert_called_once()
        self.assertTrue(close.call_args.kwargs["records_only"])   # an open rules PR still carries its rollup
        self.assertIsNone(status.call_args.kwargs["pr"])

    def test_a_back_dated_pass_without_proposals_closes_no_run_pr(self):
        self.rec.write(self.build("2026-10-12"))   # newer than the pass's 2026-10-05
        _, _, publish, close, _ = self._main(["--issues"], proposals=False)
        publish.assert_not_called()
        close.assert_not_called()

    def test_it_is_the_default_and_only_no_issues_or_judge_issues_0_turn_it_off(self):
        for argv, env in (([], {}), ([], {"JUDGE_ISSUES": "1"}), (["--issues"], {})):
            with self.subTest(argv=argv, env=env):
                _, mirror, publish, _, _ = self._main(argv, env=env)
                mirror.assert_called_once()
                self.assertTrue(publish.call_args.kwargs["rules_only"])
        for argv, env in ((["--no-issues"], {}), ([], {"JUDGE_ISSUES": "0"})):
            with self.subTest(argv=argv, env=env):
                _, mirror, publish, _, status = self._main(argv, env=env)
                mirror.assert_not_called()
                status.assert_not_called()
                self.assertNotIn("rules_only", publish.call_args.kwargs)

    def test_a_failed_pass_comments_on_the_status_issue_instead_of_a_failed_pr(self):
        def crash(**kwargs):
            kwargs["state"].update(stage="verify", sha="abc123")
            raise RuntimeError("agent down")
        with mock.patch.object(self.w, "weekly", crash), \
                mock.patch.object(self.w, "publish") as publish, \
                mock.patch.object(self.w, "post_status", return_value="status") as status:
            self.assertEqual(self.w.main(["--issues", "--date", "2026-10-05"]), 1)
        publish.assert_not_called()
        self.assertEqual(status.call_args.args[0]["kind"], "failure")

    def test_the_status_comment_goes_through_the_issue_mirror(self):
        from cecelia.tests.test_judge_issues import REPO, FakeGitHub
        record = self.run_pass()
        self.rec.write(record)
        github = FakeGitHub()
        line = self.w.post_status(record, {"filed": []}, gh=self.w._issues.Gh(REPO, github, sleep=lambda s: None))
        self.assertEqual(line, f"status comment on https://github.com/{REPO}/issues/1")
        self.assertIn("**Pass 2026-10-05**", github.issues[1]["comments"][0])

    def test_a_failed_status_comment_is_kept_on_the_record(self):
        from cecelia.tests.test_judge_issues import REPO, FakeGitHub
        record = self.run_pass()
        self.rec.write(record)
        github = FakeGitHub()
        github.crash_on = ["api", "user"]
        line = self.w.post_status(record, {"filed": []}, gh=self.w._issues.Gh(REPO, github, sleep=lambda s: None))
        self.assertTrue(line.startswith("status comment failed"))
        stored = self.rec.load(self.tmp / "judge-runs" / "2026-10-05.json")
        self.assertEqual(stored["run"]["status_comment"], {"error": "RuntimeError: pass died"})

    def test_the_record_is_rendered_beside_its_json(self):
        self.rec.write(self.run_pass())
        self.assertTrue((self.tmp / "judge-runs" / "2026-10-05.md").read_text(encoding="utf-8").startswith("# Weekly judge"))


class PublishTest(_WeeklyFixture):
    def _fake_run(self, open_prs):
        self.cmds = []

        def run(cmd, input=None, **kw):
            self.cmds.append((cmd, input))
            out = ""
            if cmd[1:3] == ["pr", "list"]:
                out = json.dumps(open_prs)
            elif cmd[1:3] == ["pr", "create"]:
                out = "https://github.com/o/r/pull/9\n"
            elif cmd[-1] == "recital":
                out = "_Fanout audit: skipped — docs-only diff_\n"
            return subprocess.CompletedProcess(cmd, 0, out, "")
        return run

    def test_commits_the_record_then_closes_the_older_run_pr(self):
        wt = self.tmp / "wt"
        url = self.w.publish(self.run_pass(), worktree=wt, run=self._fake_run(
            [{"number": 5, "headRefName": "judge-run/2026-09-28", "url": "u5"},
             {"number": 6, "headRefName": "feat/other", "url": "u6"}]))
        self.assertEqual(url, "https://github.com/o/r/pull/9")
        names = [" ".join(c[1:4]) for c, _ in self.cmds]
        self.assertEqual(names[0], "checkout --quiet -B")
        self.assertIn("run audit-rollup", names)
        commit = next(i for c, i in self.cmds if c[1] == "commit")
        self.assertTrue(commit.startswith("judge: run record 2026-10-05 (2 open bugs)"))
        self.assertIn("docs-only diff", commit)
        for line in ("Co-Authored-By: Claude Opus 5.5 <", "Co-Authored-By: Claude Sonnet 5.5 <",
                     "Claude-Model: claude-opus-5-5", "Claude-Model: claude-sonnet-5-5"):
            self.assertIn(line, commit)   # the models the pass ran on, never a pinned name
        body = next(i for c, i in self.cmds if c[1:3] == ["pr", "create"])
        self.assertIn("**Bugs: 2 open** (1 verified, 2 new)", body)
        self.assertIn("1 for you to decide", body)
        self.assertIn("P1 · tighten", body)
        self.assertIn("(https://claude.com/claude-code) · claude-opus-5-5, claude-sonnet-5-5", body)
        closed = [c for c, _ in self.cmds if c[1:3] == ["pr", "close"]]
        self.assertEqual([c[3] for c in closed], ["5"])             # never the unrelated PR
        self.assertTrue((wt / "docs" / "ai-assist" / "judge-runs" / "2026-10-05.md").is_file())

    def test_a_rules_only_pr_carries_the_rollup_not_the_record(self):
        wt = self.tmp / "wt"
        self.w.publish(self.run_pass(), worktree=wt, rules_only=True, run=self._fake_run(
            [{"number": 5, "headRefName": "judge-run/2026-09-28", "url": "u5"}]))
        commit = next((c, i) for c, i in self.cmds if c[1] == "commit")
        self.assertIn("--allow-empty", commit[0])
        self.assertTrue(commit[1].startswith("judge: rule proposals 2026-10-05 (1 rule)\n"))
        body = next(i for c, i in self.cmds if c[1:3] == ["pr", "create"])
        self.assertIn("P1 · tighten", body)
        self.assertNotIn("**Bugs:", body)
        self.assertFalse((wt / "docs" / "ai-assist" / "judge-runs").exists())
        self.assertEqual([c[3] for c, _ in self.cmds if c[1:3] == ["pr", "close"]], ["5"])

    def test_the_rules_pr_title_counts_rule_and_plan_proposals_apart(self):
        record = self.run_pass()
        plan = {"id": "M1", "kind": "plan_miss", "summary": "missed x in 2 plans"}
        record["proposals"] = [*record["proposals"], plan]
        self.assertEqual(self.w._rules_title(record), "judge: rule proposals 2026-10-05 (1 rule, 1 plan)")
        record["proposals"] = [plan]   # a plan-only pass still opens the PR, but has no rule proposal
        self.assertEqual(self.w._rules_title(record), "judge: rule proposals 2026-10-05 (0 rule, 1 plan)")
        self.assertTrue(self.w._rules_title(record).startswith(self.w._RULES_PREFIX))

    def test_a_back_dated_pass_leaves_the_newest_records_pr_open(self):
        # `judge-weekly --date <past>`: the newest record's PR isn't superseded by an older one
        self.rec.write(self.build("2026-10-12"))
        for rules_only in (True, False):
            with self.subTest(rules_only=rules_only):
                url = self.w.publish(self.run_pass(), worktree=self.tmp / "wt", rules_only=rules_only, run=self._fake_run(
                    [{"number": 7, "headRefName": "judge-run/2026-10-12", "url": "u7", "title": "x"}]))
                self.assertEqual(url, "https://github.com/o/r/pull/9")
                self.assertEqual([c for c, _ in self.cmds if c[1:3] == ["pr", "close"]], [])

    def test_a_pass_without_proposals_leaves_the_open_rules_pr_alone(self):
        prs = [{"number": 5, "headRefName": "judge-run/2026-09-28", "title": "judge: run record 2026-09-28 (3 open bugs)"},
               {"number": 6, "headRefName": "judge-run/2026-10-05", "title": "judge: rule proposals 2026-10-05 (1)"}]
        run = self._fake_run(prs)
        self.assertEqual(self.w.close_run_prs("superseded", run=run, records_only=True), [5])
        self.assertEqual(self.w.close_run_prs("superseded", run=run), [5, 6])   # with proposals: a new one replaces it
        self.assertIn("title", next(c for c, _ in self.cmds if c[1:3] == ["pr", "list"])[-1])

    def _gateway(self, prs, fails: dict, landed=None):
        """`_fake_run(prs)` behind a gateway answering the first `fails[(sub, verb)]` calls of that `gh`
        command with a 502, as `_run` reports it. `landed`: the PR a failed `pr create` opened anyway."""
        run = self._fake_run(prs)

        def flaky(cmd, input=None, **kw):
            key = tuple(cmd[1:3])
            if fails.get(key):
                fails[key] -= 1
                self.cmds.append((cmd, input))
                if key == ("pr", "create") and landed:
                    prs.append(landed)
                raise self.w.JudgeRunError("publish", f"{' '.join(cmd[:3])} exited 1: HTTP 502: 502 Bad Gateway "
                                                      "(https://api.github.com/graphql)")
            return run(cmd, input=input, **kw)
        sleeps = mock.patch.object(self.w.time, "sleep")
        self.sleep = sleeps.start()
        self.addCleanup(sleeps.stop)
        return flaky

    def test_a_502_on_the_pr_calls_is_retried_and_the_pass_publishes(self):
        run = self._gateway([{"number": 5, "headRefName": "judge-run/2026-09-28", "url": "u5"}],
                            {("pr", "list"): 1, ("pr", "create"): 1, ("pr", "close"): 1})
        url = self.w.publish(self.run_pass(), worktree=self.tmp / "wt", run=run)
        self.assertEqual(url, "https://github.com/o/r/pull/9")
        self.assertEqual([c[3] for c, _ in self.cmds if c[1:3] == ["pr", "close"]], ["5", "5"])
        self.assertEqual(self.sleep.call_count, 3)

    def test_a_502_on_a_create_that_landed_adopts_it_never_opens_two(self):
        run = self._gateway([], {("pr", "create"): 1},
                            landed={"number": 8, "headRefName": "judge-run/2026-10-05", "url": "u8"})
        self.assertEqual(self.w.publish(self.run_pass(), worktree=self.tmp / "wt", run=run), "u8")
        self.assertEqual(len([c for c, _ in self.cmds if c[1:3] == ["pr", "create"]]), 1)

    def test_a_502_listing_or_closing_old_run_prs_is_retried(self):
        prs = [{"number": 5, "headRefName": "judge-run/2026-09-28", "title": "judge: run record 2026-09-28 (3 open bugs)"}]
        run = self._gateway(prs, {("pr", "list"): 2, ("pr", "close"): 2})
        self.assertEqual(self.w.close_run_prs("superseded", run=run), [5])
        self.assertEqual(self.sleep.call_count, 4)

    def test_a_502_that_persists_or_a_real_failure_still_fails_publish(self):
        run = self._gateway([], {("pr", "list"): 3})
        with self.assertRaisesRegex(self.w.JudgeRunError, "502"):
            self.w.close_run_prs("superseded", run=run)

        def broken(cmd, input=None, **kw):
            raise self.w.JudgeRunError("publish", "gh pr list exited 1: HTTP 401: Bad credentials")
        with self.assertRaisesRegex(self.w.JudgeRunError, "401"):
            self.w.close_run_prs("superseded", run=broken)
        self.assertEqual(self.sleep.call_count, 2)   # the 401 is never retried

    def test_the_pr_says_bugs_waiting_for_verify(self):
        record = self.run_pass()
        record["run"]["spend"]["verify"].update(waiting=2, cap_usd=10.0)
        self.assertIn("**Verify:** 2 waiting for verify (over the $10 verify cap)", self.w._pr_body(record))
        self.assertIn("| Verify | 2 waiting for verify (over the $10 verify cap) |", self.rec.render_markdown(record))
        record["run"]["spend"]["verify"]["waiting"] = 0
        self.assertNotIn("waiting for verify", self.w._pr_body(record) + self.rec.render_markdown(record))

    def test_a_rerun_of_the_same_date_reuses_its_pr(self):
        self.w.publish(self.run_pass(), worktree=self.tmp / "wt", run=self._fake_run(
            [{"number": 7, "headRefName": "judge-run/2026-10-05", "url": "u7"}]))
        self.assertFalse([c for c, _ in self.cmds if c[1:3] in (["pr", "create"], ["pr", "close"])])

    def test_a_failure_record_skips_the_rollup_and_closes_no_older_pr(self):
        failed = self.rec.failure_record("2026-10-05", stage="bugs", error="boom", sha="abc")
        self.w.publish(failed, worktree=self.tmp / "wt", run=self._fake_run(
            [{"number": 5, "headRefName": "judge-run/2026-09-28", "url": "u5"}]))
        self.assertFalse([c for c, _ in self.cmds if "rollup" in c[-1]])
        self.assertFalse([c for c, _ in self.cmds if c[1:3] == ["pr", "close"]])   # last week's bugs stay the work list
        body = next(i for c, i in self.cmds if c[1:3] == ["pr", "create"])
        self.assertIn("**failed** at `bugs`", body)


class CleanEnvTest(_WeeklyFixture):
    def test_the_outer_pixi_activation_is_dropped(self):
        outer = {"PIXI_PROJECT_MANIFEST": "/a/pixi.toml", "CONDA_PREFIX": "/a/.pixi/envs/default",
                 "PYTHONPATH": "/a/python", "HOME": "/h",
                 "PATH": os.pathsep.join(["/a/.pixi/envs/default/bin", "/h/.pixi/bin", "/usr/bin"])}
        with mock.patch.dict(os.environ, outer, clear=True):
            env = self.w.clean_env(X="1")
        self.assertEqual(env, {"HOME": "/h", "X": "1", "PATH": os.pathsep.join(["/h/.pixi/bin", "/usr/bin"])})


@unittest.skipIf(sys.platform == "win32", "stands `true` in for pixi")
class WorktreeTest(_WeeklyFixture):
    def _git(self, *args, cwd):
        subprocess.run(["git", *args], cwd=cwd, check=True, capture_output=True)

    def test_the_worktree_is_created_then_reset_with_its_env_kept(self):
        repo = self.tmp / "repo"
        repo.mkdir()
        self._git("init", "-q", cwd=repo)
        (repo / "f.txt").write_text("one\n", encoding="utf-8")
        self._git("add", "f.txt", cwd=repo)
        self._git("-c", "user.email=t@t", "-c", "user.name=t", "commit", "-qm", "one", cwd=repo)
        sha = self.w.git_output("rev-parse", "HEAD", cwd=str(repo))
        wt = self.tmp / "wt"
        which = self.w.shutil.which
        true = which("true")   # /bin/true on Linux, /usr/bin/true on macOS
        pixi_is_true = lambda name: true if name == "pixi" else which(name)   # noqa: E731
        with mock.patch.object(self.w.shutil, "which", pixi_is_true):
            self.real_prepare_worktree(wt, sha, repo)
            (wt / "f.txt").write_text("dirty\n", encoding="utf-8")
            (wt / ".pixi").mkdir()
            (wt / "stray.txt").write_text("x", encoding="utf-8")
            self.real_prepare_worktree(wt, sha, repo)
        self.assertEqual((wt / "f.txt").read_text(encoding="utf-8"), "one\n")
        # last run's `judge-run/*` branch must not move when the worktree resets to a newer SHA
        self._git("checkout", "-q", "-B", "judge-run/old", cwd=wt)
        (repo / "f.txt").write_text("two\n", encoding="utf-8")
        self._git("-c", "user.email=t@t", "-c", "user.name=t", "commit", "-qam", "two", cwd=repo)
        new = self.w.git_output("rev-parse", "HEAD", cwd=str(repo))
        with mock.patch.object(self.w.shutil, "which", pixi_is_true):
            self.real_prepare_worktree(wt, new, repo)
        self.assertEqual(self.w.git_output("rev-parse", "judge-run/old", cwd=str(repo)), sha)
        self.assertTrue((wt / ".pixi").is_dir())
        self.assertFalse((wt / "stray.txt").exists())


if __name__ == "__main__":
    unittest.main()
