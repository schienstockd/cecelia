"""Tests for `scripts/judge/weekly.py` — the weekly judge pass.

Design: docs/ai-assist/WEEKLY_JUDGE.md. No test spawns `claude`, `gh` or `pixi`, or touches the real
repo's git: the rule and plan steps, `pin` and `prepare_worktree` are patched or injected, and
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
from cecelia.tests.test_judge_issues import FakeGitHub
from cecelia.tests.test_judge_record import _Fixture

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
        # never the real `gh`: the chart step reads the issues
        self.github = FakeGitHub()
        guard = mock.patch.object(self.w._issues, "_default_run", self.github)
        guard.start()
        self.addCleanup(guard.stop)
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
        # nor this machine's real transcripts, which the week chart counts prompts in
        for p in (mock.patch.object(self.w._chart, "_request_records", lambda: []),
                  mock.patch.object(self.w._chart, "merged_prs_since", lambda *a, **k: None)):   # nor its merged PRs
            p.start()
            self.addCleanup(p.stop)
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
        self.fail_steps: dict = {}   # step → error its judge "failed" with

        def propose(events, *, date, assign=None, meter=None, failures=None, answered=None):
            self.answered = answered
            if isinstance(self.fail_steps.get("rules"), Exception):
                raise self.fail_steps["rules"]
            if self.fail_steps.get("rules"):
                failures["rules"] = self.fail_steps["rules"]
                return [], [], {"agent_made": 0, "legacy": 0, "unknown": 0}, 0.0
            meter.update(input=1, output=200, models=["claude-opus-5-5"])
            rows = [{"rule": "CLAUDE.md → *Testing*", "findings": 4, "sessions": 3, "agent_made": 4, "legacy": 0}]
            props = [{"id": "P1", "kind": "tighten", "rule": rows[0]["rule"], "summary": "s", "sources": ["a"]}]
            return rows, props, {"agent_made": 4, "legacy": 0, "unknown": 0}, 0.5

        def plan_postmortem(events, *, date, sha, history=(), judge=None, meter=None, failures=None, answered=None):
            self.plan_pm_args = {"history": history, "answered": answered}
            return {"edits": 0, "judged": [], "cases": [], "noise": 0}, list(self.plan_props), 0.0

        self.plan_props: list = []
        for mod, name, fn in ((self.w._rules, "propose", propose),
                              (self.w._plan_postmortem, "run", plan_postmortem)):
            p = mock.patch.object(mod, name, fn)
            p.start()
            self.addCleanup(p.stop)

    def run_pass(self, **kw):
        return self.w.weekly(ref="HEAD", live=False, date=kw.pop("date", "2026-10-05"), **kw)


class WeeklyTest(_WeeklyFixture):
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
        self.assertEqual(record["run"]["spend"]["total_usd"], 0.5)
        self.assertEqual((record["bugs"], record["queue"]), ([], []))   # the bugs are the open issues
        self.assertEqual(record["proposals"][0]["kind"], "tighten")
        self.assertEqual((record["run"]["rules_window_days"], record["run"]["min_sessions"]), (30, 3))

    def test_tokens_are_kept_per_step_and_summed(self):
        record = self.run_pass()
        rules = {"input": 1, "output": 200, "models": ["claude-opus-5-5"]}
        self.assertEqual(record["run"]["spend"]["tokens"], {
            "rules": rules, "total": {**rules, "cache_write": 0, "cache_read": 0}})
        self.assertIn("| Tokens | 200 out · 1 in (+ cache read 0, cache write 0) — rules 201 |", self.rec.render_markdown(record))

    def test_an_answer_to_a_rule_proposal_reaches_the_rules_step(self):
        rule = "CLAUDE.md → *Testing*"
        self.rec.write(self.build("2026-09-28", proposals=[
            {"id": "P1", "kind": "tighten", "rule": rule, "summary": "s", "sources": ["a"]}]))
        row = self.w._review.append_review("rule_status", "2026-09-28", "P1", "rejected")
        self.run_pass()
        self.assertEqual(self.answered, {rule: row["ts"]})

    def test_a_crash_still_writes_a_failure_record_and_opens_no_pr(self):
        def crash(**kwargs):
            kwargs["state"].update(stage="rules", sha="abc123")
            raise RuntimeError("agent down")
        with mock.patch.object(self.w, "weekly", crash), mock.patch.object(self.w, "publish") as publish:
            self.assertEqual(self.w.main(["--date", "2026-10-05"]), 1)
        publish.assert_not_called()
        rec = self.rec.load(self.tmp / "judge-runs" / "2026-10-05.json")
        self.assertEqual((rec["kind"], rec["run"]["stage"], rec["run"]["sha"]), ("failure", "rules", "abc123"))

    def _limited(self, retry_left, message="You've hit your session limit · resets 1:40am (Australia/Sydney)"):
        self.fail_steps["rules"] = self.w._judge.RateLimited(message)
        with mock.patch.dict(os.environ, {"JUDGE_RETRY_LEFT": str(retry_left)}):
            code = self.w.main(["--date", "2026-10-05"])
        self.assertEqual(self.prepared, [self.tmp / "judge-worktree"])   # the live pass, against the fake
        return code, json.loads(self.w.ratelimit_path().read_text(encoding="utf-8"))

    def test_a_usage_limit_fails_the_pass_instead_of_recording_nothing_judged(self):
        code, limit = self._limited(0)
        self.assertEqual(code, self.w.EX_TEMPFAIL)
        rec = self.rec.load(self.tmp / "judge-runs" / "2026-10-05.json")
        self.assertEqual((rec["kind"], rec["run"]["stage"]), ("failure", "rules"))
        self.assertIn("session limit · resets 1:40am", rec["run"]["error"])
        self.assertFalse(limit["retry"])
        self.assertEqual(limit["stage"], "rules")

    def test_a_usage_limit_with_a_retry_to_follow_says_so(self):
        # 1:40am Sydney is up to 24h off on the real clock: any reset is "close enough" here
        with mock.patch.object(self.w, "RETRY_MAX_WAIT", self.w._dt.timedelta(days=1)):
            code, limit = self._limited(2)
        self.assertEqual(code, self.w.EX_TEMPFAIL)
        self.assertTrue(limit["retry"])
        reset = self.w._dt.datetime.fromisoformat(limit["reset"])
        self.assertLess(reset - self.w._dt.datetime.now(self.w._dt.timezone.utc), self.w._dt.timedelta(days=1))
        # the failure record is still written; the retry's pass record replaces it
        self.assertEqual(self.rec.load(self.tmp / "judge-runs" / "2026-10-05.json")["kind"], "failure")

    def test_a_reset_too_far_off_is_not_waited_for(self):
        with mock.patch.object(self.w, "RETRY_MAX_WAIT", self.w._dt.timedelta(minutes=1)):
            code, limit = self._limited(2)
        self.assertEqual((code, limit["retry"]), (self.w.EX_TEMPFAIL, False))

    def test_a_failed_step_is_recorded_and_said_not_read_as_a_quiet_week(self):
        self.fail_steps.update(rules="judge failed (exit 1): `boom`")
        record = self.run_pass()
        self.assertEqual(self.rec.validate(record), [])
        self.assertEqual(set(record["run"]["failed"]), {"rules"})
        md = self.rec.render_markdown(record)
        self.assertIn("| Failed | rules: `judge failed (exit 1): 'boom'` |", md)
        self.assertIn("The rule-mapping judge failed this pass", md)
        self.fail_steps.clear()
        self.assertNotIn("failed", self.run_pass()["run"])

    def test_the_pr_body_counts_rule_and_plan_proposals_apart_and_names_no_local_path(self):
        self.plan_props = [{"id": "M1", "kind": "plan_miss", "rule": "PLAN_REVIEW.md → *Reviewer prompt* (x)",
                            "summary": "missed x in 2 plans", "sources": ["s"], "cases": []}]
        body = self.w._pr_body(self.run_pass())
        self.assertIn("**1 rule proposal(s)**", body)
        self.assertIn("and **1 plan review proposal(s)**", body)
        self.assertIn("- M1 · plan_miss: missed x in 2 plans", body)
        self.assertNotIn("~/", body)

    def test_a_failure_never_replaces_a_pass_record(self):
        self.rec.write(self.build("2026-10-05"))
        with mock.patch.object(self.w, "weekly", side_effect=RuntimeError("boom")), \
                mock.patch.object(self.w, "publish") as publish:
            self.assertEqual(self.w.main(["--date", "2026-10-05"]), 1)
        publish.assert_not_called()
        self.assertEqual(self.rec.load(self.tmp / "judge-runs" / "2026-10-05.json")["kind"], "pass")

    def test_a_rerun_the_same_day_replaces_its_record(self):
        record = self.run_pass()
        self.rec.write(record)
        with mock.patch.object(self.w, "weekly", return_value=record), \
                mock.patch.object(self.w, "publish", return_value="url"):
            self.assertEqual(self.w.main([]), 0)
            self.assertEqual(self.w.main(["--no-pr"]), 0)


    def test_the_chart_is_pushed_after_the_pass_and_not_with_no_pr(self):
        record = self.run_pass()
        with mock.patch.object(self.w, "weekly", return_value=record), \
                mock.patch.object(self.w, "publish", return_value="url"):
            self.assertEqual(self.w.main(["--no-pr"]), 0)
            self.assertEqual(self.chart_remote.pushes(), [])
            self.assertEqual(self.w.main([]), 0)
        [push] = self.chart_remote.pushes()
        self.assertTrue(push[3].endswith(":refs/heads/judge-assets"))
        self.assertIn("pushed", self.rec.load(self.tmp / "judge-runs" / f"{record['date']}.json")["run"]["chart"])

    def test_a_chart_crash_never_fails_the_pass(self):
        record = self.run_pass()
        with mock.patch.object(self.w, "weekly", return_value=record), \
                mock.patch.object(self.w, "publish", return_value="url"), \
                mock.patch.object(self.w._chart, "render_svg", side_effect=ValueError("bad data")):
            self.assertEqual(self.w.main([]), 0)
        chart = self.rec.load(self.tmp / "judge-runs" / f"{record['date']}.json")["run"]["chart"]
        self.assertEqual(chart, {"error": "ValueError: bad data"})


class MainTest(_WeeklyFixture):
    def test_a_pr_only_when_there_are_proposals(self):
        record = self.run_pass()
        for proposals, opened in ((record["proposals"], 1), ([], 0)):
            with self.subTest(opened=opened), \
                    mock.patch.object(self.w, "weekly", return_value={**record, "proposals": proposals}), \
                    mock.patch.object(self.w, "publish", return_value="url") as publish:
                self.assertEqual(self.w.main([]), 0)
            self.assertEqual(publish.call_count, opened)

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

    def test_the_pr_carries_the_rollup_and_closes_the_older_run_pr(self):
        wt = self.tmp / "wt"
        url = self.w.publish(self.run_pass(), worktree=wt, run=self._fake_run(
            [{"number": 5, "headRefName": "judge-run/2026-09-28", "url": "u5"},
             {"number": 6, "headRefName": "feat/other", "url": "u6"}]))
        self.assertEqual(url, "https://github.com/o/r/pull/9")
        names = [" ".join(c[1:4]) for c, _ in self.cmds]
        self.assertEqual(names[0], "checkout --quiet -B")
        self.assertIn("run audit-rollup", names)
        args, commit = next((c, i) for c, i in self.cmds if c[1] == "commit")
        self.assertIn("--allow-empty", args)
        self.assertTrue(commit.startswith("judge: rule proposals 2026-10-05 (1 rule)\n"))
        self.assertIn("docs-only diff", commit)
        for line in ("Co-Authored-By: Claude Opus 5.5 <", "Claude-Model: claude-opus-5-5"):
            self.assertIn(line, commit)   # the models the pass ran on, never a pinned name
        body = next(i for c, i in self.cmds if c[1:3] == ["pr", "create"])
        self.assertIn("P1 · tighten", body)
        self.assertIn("(https://claude.com/claude-code) · claude-opus-5-5", body)
        closed = [c for c, _ in self.cmds if c[1:3] == ["pr", "close"]]
        self.assertEqual([c[3] for c in closed], ["5"])             # never the unrelated PR
        self.assertFalse((wt / "docs" / "ai-assist" / "judge-runs").exists())   # the record stays local

    def test_the_rules_pr_title_counts_rule_and_plan_proposals_apart(self):
        record = self.run_pass()
        plan = {"id": "M1", "kind": "plan_miss", "summary": "missed x in 2 plans"}
        record["proposals"] = [*record["proposals"], plan]
        self.assertEqual(self.w._title(record), "judge: rule proposals 2026-10-05 (1 rule, 1 plan)")
        record["proposals"] = [plan]   # a plan-only pass still opens the PR, but has no rule proposal
        self.assertEqual(self.w._title(record), "judge: rule proposals 2026-10-05 (0 rule, 1 plan)")

    def test_a_back_dated_pass_leaves_the_newest_records_pr_open(self):
        # `judge-weekly --date <past>`: the newest record's PR isn't superseded by an older one
        self.rec.write(self.build("2026-10-12"))
        url = self.w.publish(self.run_pass(), worktree=self.tmp / "wt", run=self._fake_run(
            [{"number": 7, "headRefName": "judge-run/2026-10-12", "url": "u7", "title": "x"}]))
        self.assertEqual(url, "https://github.com/o/r/pull/9")
        self.assertEqual([c for c, _ in self.cmds if c[1:3] == ["pr", "close"]], [])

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
        sleeps = mock.patch.object(self.w, "_sleep")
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

    def test_a_502_that_persists_or_a_real_failure_still_fails_publish(self):
        run = self._gateway([], {("pr", "list"): 3})
        with self.assertRaisesRegex(self.w.JudgeRunError, "502"):
            self.w._open_prs(run, "gh")

        def broken(cmd, input=None, **kw):
            raise self.w.JudgeRunError("publish", "gh pr list exited 1: HTTP 401: Bad credentials")
        with self.assertRaisesRegex(self.w.JudgeRunError, "401"):
            self.w._open_prs(broken, "gh")
        self.assertEqual(self.sleep.call_count, 2)   # the 401 is never retried

    def test_a_rerun_of_the_same_date_reuses_its_pr(self):
        self.w.publish(self.run_pass(), worktree=self.tmp / "wt", run=self._fake_run(
            [{"number": 7, "headRefName": "judge-run/2026-10-05", "url": "u7"}]))
        self.assertFalse([c for c, _ in self.cmds if c[1:3] in (["pr", "create"], ["pr", "close"])])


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
