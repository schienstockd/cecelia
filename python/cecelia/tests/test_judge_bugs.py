"""Tests for `scripts/judge/bugs.py` — the weekly bug sweep.

Design: docs/ai-assist/WEEKLY_JUDGE.md. The code is a throwaway
git repo; the judge, the merged-PR list and each branch's merged PRs are injected (the last is
stubbed for every test, so a default lookup can't reach `gh`). Nothing spawns `claude` or `gh`.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import contextlib
import importlib.util
import io
import pathlib
import re
import subprocess
import tempfile
import unittest
from unittest import mock

_REPO = pathlib.Path(__file__).resolve().parents[3]
_BUGS_PATH = _REPO / "scripts" / "judge" / "bugs.py"


def _load_bugs():
    spec = importlib.util.spec_from_file_location("bugs", _BUGS_PATH)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _row(event, payload, *, ts="2026-10-01T00:00:00Z", branch=None):
    return {"event": event, "ts": ts, "branch": branch, "commit": "c" * 40, "payload": payload}


def _finding(slug, file="a.py", line=2, marker="confirmed", **kw):
    return _row("fanout_audit_finding",
                {"slug": slug, "file": file, "line": line, "desc": f"desc {slug}", "marker": marker}, **kw)


def _resolved(slug, outcome, reason=None, **kw):
    return _row("fanout_audit_finding_resolved",
                {"slug": slug, "outcome": outcome} | ({"reason": reason} if reason else {}), **kw)


def _advisory(file="a.py", line=3, desc="maybe", **kw):
    return _row("fanout_audit_advisory", {"file": file, "line": line, "desc": desc, "marker": "plausible"}, **kw)


def _duplicate(slug, file="a.py", line=5, marker="should reuse", desc=None, **kw):
    return _row("convention_check_finding",
                {"slug": slug, "file": file, "line": line, "marker": marker,
                 "desc": desc or f"added a copy, closest canonical `helper` (`b.py:3`) {slug}"}, **kw)


def _run_error(key, tool="create_chain", error="400 Bad Request: unknown step", ts="2026-10-04T00:30:00Z", **kw):
    """An `agent_run_finding` row, shaped like the run harness writes it: no branch, the run's SHA."""
    return {"event": "agent_run_finding", "ts": ts, "branch": None, "commit": "d" * 40,
            "payload": {"key": key, "tool": tool, "error": error, "file": None, "line": None} | kw}


class _Repo(unittest.TestCase):
    def setUp(self):
        self.b = _load_bugs()
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.repo = pathlib.Path(tmp.name)
        self.git("init", "-q", "-b", "main")
        (self.repo / "a.py").write_text("".join(f"line {i}\n" for i in range(1, 61)), encoding="utf-8")
        self.git("add", "a.py")
        self.git("commit", "-q", "-m", "a")
        self.sha = self.git("rev-parse", "HEAD")
        self.prompts: list[str] = []
        self.heads_asked: list[str] = []

        def no_merged_prs(branch, cwd=None):   # the default lookup, so no sweep here reaches `gh`
            self.heads_asked.append(branch)
            return []
        patch = mock.patch.object(self.b, "merged_pr_heads", no_merged_prs)
        patch.start()
        self.addCleanup(patch.stop)

    def git(self, *args):
        return subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@t", *args], cwd=self.repo,
                              capture_output=True, text=True, check=True, encoding="utf-8").stdout.strip()

    def judge(self, verdict="live_bug", only=None):
        def fn(prompt):
            self.prompts.append(prompt)
            keys = re.findall(r"^(?:FINDING|DUPLICATE|UNTESTED) (\S+) ", prompt, re.M)
            return {"items": [{"key": k, "verdict": verdict, "why": "w"} for k in keys
                              if only is None or k in only]}, 0.1
        return fn

    def sweep(self, events, previous=None, judge=None, prs=(), **kw):
        return self.b.sweep(events, date="2026-10-05", sha=self.sha, previous=previous,
                            judge=judge or self.judge(), merged_prs=lambda since: list(prs),
                            repo=self.repo, **kw)

    def commit(self, path, text, msg="c"):
        (self.repo / path).parent.mkdir(parents=True, exist_ok=True)
        (self.repo / path).write_text(text, encoding="utf-8")
        self.git("add", path)
        self.git("commit", "-q", "-m", msg)
        return self.git("rev-parse", "HEAD")


class CandidatesTest(_Repo):
    def test_a_plausible_note_tagged_fixed_is_skipped_and_any_other_tag_is_judged(self):
        # recital logs the note's slug and the hook writes its resolution under it: the same key
        fixed = _advisory(file="f.py", line=7, desc="fixed one")
        fixed["payload"]["slug"] = self.b._key(fixed)
        claimed = _advisory(file="g.py", line=8, desc="claimed false")
        claimed["payload"]["slug"] = self.b._key(claimed)
        events = [fixed, _resolved(fixed["payload"]["slug"], "fixed_pre_commit"),
                  claimed, _resolved(claimed["payload"]["slug"], "false_positive", "not reachable"),
                  _advisory(file="h.py", line=9, desc="untagged")]
        keys = {c["key"] for c in self.b.candidates(events, since="2026-09-28")}
        self.assertNotIn(fixed["payload"]["slug"], keys)
        self.assertIn(claimed["payload"]["slug"], keys)
        self.assertEqual(len(keys), 2)

    def test_result_review_rows_are_swept_except_display_and_fixed_ones(self):
        rows = [_row("result_review_finding", {"slug": "result-00000001", "file": "a.py", "line": 1,
                                               "desc": "reproduced", "marker": "reproduced"}),
                _row("result_review_finding", {"slug": "result-00000002", "file": "a.py", "line": 2,
                                               "desc": "fixed", "marker": "reproduced"}),
                _row("result_review_finding_resolved", {"slug": "result-00000002", "outcome": "fixed_pre_commit"}),
                _row("result_review_advisory", {"slug": "result-00000003", "file": "b.py", "line": 3,
                                                "desc": "inferred", "marker": "inferred"}),
                _row("result_review_advisory", {"file": "c.ts", "line": 4, "desc": "ribbon", "marker": "display"})]
        keys = {c["key"] for c in self.b.candidates(rows, since="2026-09-28")}
        self.assertEqual(keys, {"result-00000001", "result-00000003"})
        # the first pass that sweeps the source reads it from the log's start (`result_since=""`)
        self.assertEqual(self.b.candidates(rows, since="2026-12-01"), [])
        keys = {c["key"] for c in self.b.candidates(rows, since="2026-12-01", result_since="")}
        self.assertEqual(keys, {"result-00000001", "result-00000003"})

    def test_an_edited_repro_is_a_shipped_reproduced_finding_on_any_branch(self):
        rows = [_row("result_review_finding", {"slug": "result-0000aaaa", "file": "a.py", "line": 1, "desc": "d",
                                               "marker": "reproduced"}, branch="first"),
                _row("result_review_finding_resolved", {"slug": "result-0000aaaa", "outcome": "fixed_pre_commit"},
                     branch="first"),
                _row("result_review_test_edited", {"slug": "result-0000aaaa", "file": "t.py", "reason": "px"},
                     ts="2026-10-02T00:00:00Z", branch="later")]
        (c,) = self.b.candidates(rows, since="2026-09-28")
        self.assertEqual((c["key"], c["marker"], c["outcome"]), ("result-0000aaaa", "reproduced", "false_positive"))
        self.assertTrue(self.b._record.shipped_reproduced(c))

    def test_a_filed_finding_is_its_issues_and_an_old_shipped_one_still_comes_back(self):
        events = [_finding("fanout-00000001"), _resolved("fanout-00000001", "filed"),
                  _finding("fanout-00000002", line=2), _resolved("fanout-00000002", "shipped_with_finding")]
        self.assertEqual([c["key"] for c in self.b.candidates(events, since="2026-10-01")], ["fanout-00000002"])

    def test_the_issue_a_reproduced_finding_was_filed_as_stays_the_owners_to_close(self):
        def issue(n):
            return {"event": "agent_found_issue", "ts": "2026-10-05T00:00:00Z", "branch": None, "commit": None,
                    "payload": {"key": f"issue-{n}", "number": n, "file": "a.py", "line": 1, "desc": "wrong"}}
        repro = dict(_finding("result-00000001"), event="result_review_finding")
        repro["payload"] = dict(repro["payload"], marker="reproduced")
        filed = dict(_resolved("result-00000001", "filed", "#7"), event="result_review_finding_resolved")
        other = [_finding("fanout-00000002"), _resolved("fanout-00000002", "filed", "#8")]
        events = [repro, *other, issue(7), issue(8)]
        def owned(events, previous=None):
            bugs, _ = self.b.sweep(events, date="2026-10-06", sha="0" * 40, previous=previous, no_judge=True)
            return bugs, {b["key"]: b.get("owner_only") for b in bugs if b.get("kind") == "agent_found"}
        self.assertEqual(owned([*events, filed])[1], {"issue-7": True, "issue-8": None})
        # taken in before the commit logged the tag: the next pass marks the bug it carries
        early, marks = owned(events)
        self.assertEqual(marks, {"issue-7": None, "issue-8": None})
        previous = {"run": {"ts": "2026-10-06T00:00:00Z"}, "bugs": early}
        self.assertEqual(owned([*events, filed], previous)[1], {"issue-7": True, "issue-8": None})
        self.assertTrue(self.b._record.shipped_reproduced({"key": "issue-7", "owner_only": True}))

    def test_only_unhandled_fanout_findings_since_the_window(self):
        events = [_finding("fanout-00000001"), _resolved("fanout-00000001", "fixed_pre_commit"),
                  _finding("fanout-00000002"), _resolved("fanout-00000002", "false_positive"),
                  _finding("fanout-00000003"), _resolved("fanout-00000003", "shipped_with_finding"),
                  _finding("fanout-00000004"),                                        # never tagged
                  _finding("fanout-00000005", ts="2026-09-01T00:00:00Z"),             # before the window
                  _duplicate("conv-00000006", marker="wrong home"),                  # comment placement: rules only
                  _advisory(), _advisory()]                                           # one key, twice
        keys = [c["key"] for c in self.b.candidates(events, since="2026-09-28")]
        # a false_positive is the agent's claim, so it's judged like a shipped one
        self.assertEqual(keys[:3], ["fanout-00000002", "fanout-00000003", "fanout-00000004"])
        self.assertEqual(len(keys), 4)
        self.assertTrue(keys[3].startswith("fanout-"))   # the advisory, keyed like recital slugs it

    def test_a_fix_on_another_branch_does_not_hide_a_shipped_finding(self):
        # two worktrees flag one file:line, so one slug; only feat/y fixed it
        events = [_finding("fanout-00000001", branch="feat/x"),
                  _resolved("fanout-00000001", "shipped_with_finding", "later", branch="feat/x"),
                  _finding("fanout-00000001", branch="feat/y", ts="2026-10-02T00:00:00Z"),
                  _resolved("fanout-00000001", "fixed_pre_commit", branch="feat/y", ts="2026-10-02T00:00:00Z")]
        (c,) = self.b.candidates(events, since="2026-09-28")
        self.assertEqual((c["branch"], c["outcome"]), ("feat/x", "shipped_with_finding"))

    def test_the_newest_resolution_on_the_branch_wins_not_the_last_row(self):
        events = [_finding("fanout-00000001", branch="feat/x"),
                  _resolved("fanout-00000001", "dropped_no_action", branch="feat/x", ts="2026-10-03T00:00:00Z"),
                  _resolved("fanout-00000001", "fixed_pre_commit", branch="feat/x", ts="2026-10-02T00:00:00Z")]
        (c,) = self.b.candidates(events, since="2026-09-28")
        self.assertEqual(c["outcome"], "dropped_no_action")

    def test_unfixed_should_reuse_findings_are_duplicates(self):
        events = [_duplicate("conv-00000001"),
                  _duplicate("conv-00000002"), _row("convention_check_finding_resolved",
                                                    {"slug": "conv-00000002", "outcome": "fixed_pre_commit"}),
                  _duplicate("conv-00000003"), _row("convention_check_finding_resolved",
                                                    {"slug": "conv-00000003", "outcome": "dropped_no_action"}),
                  _duplicate("conv-00000004", marker="wrong home"),
                  _duplicate("conv-00000005", ts="2026-09-01T00:00:00Z")]
        found = self.b.candidates(events, since="2026-09-28")
        self.assertEqual([(c["key"], c.get("kind")) for c in found],
                         [("conv-00000001", "duplicate"), ("conv-00000003", "duplicate")])
        backlog = self.b.candidates(events, since="2026-09-28", convention_since="")
        self.assertEqual([c["key"] for c in backlog], ["conv-00000005", "conv-00000001", "conv-00000003"])


def _untested(slug, file="m.py", line=3, marker="untested", fn="f", **kw):
    # the desc names the function, as `test_value.mutation_bullets` writes it
    return _row("test_value_finding", {"slug": slug, "file": file, "line": line, "marker": marker,
                                       "desc": f"`{fn}`: 2 of 4 mutants survive {slug}"}, **kw)


_M_PY = "import os\n\ndef f(a):\n    b = a + 1\n    return b * 2\n\n\ndef g(x):\n    return x - 1\n"
_SWEPT_TV = {"run": {"ts": "2026-09-28", "swept": ["fanout", "convention", "result", "test_value"]}, "bugs": []}


class UntestedTest(_Repo):
    """Recital's `untested` findings: mutated again at the pinned SHA, then judged (TEST_VALUE_PLAN P4)."""

    def setUp(self):
        super().setUp()
        self.sha = self.commit("m.py", _M_PY)
        self.reruns: list[tuple] = []

    def rerun(self, survivors=(), killed=2, fail=None):
        def fn(file, lo, hi):
            self.reruns.append((file, lo, hi))
            if fail:
                raise fail
            return {"file": file, "test_paths": ["python/cecelia/tests/test_m.py"],
                    "results": ["killed"] * killed + ["survived"] * len(survivors),
                    "survivor_detail": [{"fn": "f", "def": 3, "line": 4, "orig": o, "new": n} for o, n in survivors]}
        return fn

    def test_every_untested_finding_is_swept_whatever_its_tag(self):
        events = [_untested("tv-00000001"),
                  _untested("tv-00000002", line=8, fn="g"), _row("test_value_finding_resolved",
                                                         {"slug": "tv-00000002", "outcome": "fixed_pre_commit"}),
                  _untested("tv-00000003", marker="passes on base"),   # no base after the merge
                  _untested("tv-00000004", ts="2026-09-01T00:00:00Z")]
        found = self.b.candidates(events, since="2026-09-28")
        self.assertEqual([(c["key"], c.get("kind"), c.get("outcome")) for c in found],
                         [("tv-00000001", "untested", None), ("tv-00000002", "untested", "fixed_pre_commit")])
        backlog = self.b.candidates(events, since="2026-09-28", test_value_since="")
        self.assertEqual([c["key"] for c in backlog], ["tv-00000004", "tv-00000001", "tv-00000002"])

    def test_survivors_at_main_go_to_the_judge_beside_the_function(self):
        bugs, _ = self.sweep([_untested("tv-00000001")], previous=_SWEPT_TV,
                             rerun=self.rerun(survivors=[("a + 1", "a - 1")]))
        self.assertEqual(self.reruns, [("m.py", 3, 5)])   # the whole function, as it is at the pinned SHA
        self.assertIn("UNTESTED tv-00000001 (untested, m.py:3", self.prompts[0])
        self.assertIn("SURVIVING at main (1 of 3 mutants of `f` survive): line 4 `a + 1` → `a - 1`\n",
                      self.prompts[0])
        self.assertEqual((bugs[0]["kind"], bugs[0]["status"]), ("untested", "open"))
        self.assertEqual(bugs[0]["rerun"]["sha"], self.sha)

    def test_all_killed_is_gone_without_a_judge_call_and_unlisted_when_new(self):
        bugs, _ = self.sweep([_untested("tv-00000001")], previous=_SWEPT_TV, rerun=self.rerun())
        self.assertEqual((bugs, self.prompts), ([], []))
        carried = {**_SWEPT_TV, "bugs": [{"key": "tv-00000001", "kind": "untested", "status": "open", "file": "m.py",
                                          "line": 3, "marker": "untested", "desc": "d", "commit": "c" * 40,
                                          "first_seen": "2026-09-28"}]}
        bugs, _ = self.sweep([], previous=carried, rerun=self.rerun())
        self.assertEqual([(b["status"], b["why"]) for b in bugs], [("gone", "every mutant of `f` is killed now (2 of 2)")])
        self.assertEqual(self.prompts, [])

    def test_a_fixed_pre_commit_whose_test_kills_nothing_comes_back(self):
        events = [_untested("tv-00000001"), _row("test_value_finding_resolved",
                                                 {"slug": "tv-00000001", "outcome": "fixed_pre_commit"})]
        bugs, _ = self.sweep(events, previous=_SWEPT_TV, rerun=self.rerun(survivors=[("* 2", "* 3")]))
        self.assertIn("(tagged fixed_pre_commit)", self.prompts[0])
        self.assertEqual(bugs[0]["status"], "open")

    def test_no_rerun_a_failed_one_or_over_the_cap_waits_unjudged(self):
        events = [_untested("tv-00000001"), _untested("tv-00000002", line=9, fn="g")]
        bugs, _ = self.sweep(events, previous=_SWEPT_TV)   # no checkout at the pinned SHA
        self.assertEqual({b["status"] for b in bugs}, {"unjudged"})
        self.assertIn("no checkout at the pinned SHA", bugs[0]["why"])
        bugs, _ = self.sweep(events[:1], previous=_SWEPT_TV, rerun=self.rerun(fail=RuntimeError("pixi gone")))
        self.assertEqual((bugs[0]["status"], bugs[0]["why"]), ("unjudged", "the rerun failed: RuntimeError: pixi gone"))
        self.reruns.clear()
        clock = iter([0, self.b.RERUN_BUDGET_S])   # the first rerun starts the budget; the second finds it spent
        with mock.patch.object(self.b, "_clock", lambda: next(clock)):
            bugs, _ = self.sweep(events, previous=_SWEPT_TV, rerun=self.rerun(survivors=[("x", "y")]))
        self.assertEqual(len(self.reruns), 1)
        self.assertEqual({b["key"]: b["status"] for b in bugs}, {"tv-00000001": "open", "tv-00000002": "unjudged"})
        self.assertEqual(bugs[1]["why"], "waiting for a mutation rerun (the 180 min a pass are spent)")

    def test_a_carried_bug_takes_no_rerun_until_its_code_or_tests_change(self):
        # the queue drains: a test gap nobody fixed keeps its survivors for free, so new ones get the time
        bugs, _ = self.sweep([_untested("tv-00000001")], previous=_SWEPT_TV, rerun=self.rerun(survivors=[("x", "y")]))
        self.assertEqual(bugs[0]["rerun"]["watch"], ["m.py", "python/cecelia/tests/test_m.py"])
        carried = {**_SWEPT_TV, "bugs": [{**bugs[0], "first_seen": "2026-09-28"}]}
        self.reruns.clear()
        self.sha = self.commit("other.py", "x = 1\n")   # touches nothing it depends on
        bugs, _ = self.sweep([], previous=carried, rerun=self.rerun())
        self.assertEqual(self.reruns, [])
        self.assertEqual(bugs[0]["status"], "open")
        self.assertIn("survive): line 4 `x` → `y`", self.prompts[-1])   # the judge still sees the survivors
        self.sha = self.commit("python/cecelia/tests/test_m.py", "def test_f(): pass\n")   # a test it ran changed
        bugs, _ = self.sweep([], previous=carried, rerun=self.rerun())
        self.assertEqual(len(self.reruns), 1)
        self.assertEqual(bugs[0]["status"], "gone")

    def test_a_rerun_the_budget_cut_short_with_none_surviving_closes_nothing(self):
        row = {"results": ["killed"], "survivor_detail": [], "partial": "1 of 6 mutants run before the time budget"}
        self.assertEqual(self.b.rerun_verdict(row, "f")[:2],
                         ("failed", "the rerun was cut short: 1 of 6 mutants run before the time budget"))
        self.assertEqual(self.b.rerun_verdict({**row, "partial": None}, "f")[0], "gone")

    def test_two_findings_on_one_function_are_mutated_once(self):
        events = [_untested("tv-00000001"), _untested("tv-00000002", line=4, branch="other")]
        bugs, _ = self.sweep(events, previous=_SWEPT_TV, rerun=self.rerun(survivors=[("x", "y")]))
        self.assertEqual(len(self.reruns), 1)
        self.assertEqual([b.get("sources") for b in bugs], [["tv-00000001", "tv-00000002"]])


class SweepTest(_Repo):
    def test_a_duplicate_is_judged_beside_the_helper_it_should_reuse(self):
        self.commit("b.py", "".join(f"helper {i}\n" for i in range(1, 30)))
        self.sha = self.git("rev-parse", "HEAD")
        events = [_duplicate("conv-00000001"), _finding("fanout-00000002", line=5)]
        bugs, _ = self.sweep(events, previous={"run": {"ts": "2026-09-28", "swept": ["fanout", "convention"]}, "bugs": []})
        self.assertIn("DUPLICATE conv-00000001 (should reuse, a.py:5", self.prompts[0])
        self.assertIn("CANONICAL b.py:3\n", self.prompts[0])
        self.assertIn("helper 3", self.prompts[0])
        # same file and line as a fanout finding, but a duplicate is its own bug
        self.assertEqual({b["key"]: (b.get("kind"), b["status"]) for b in bugs},
                         {"conv-00000001": ("duplicate", "open"), "fanout-00000002": (None, "open")})
        self.assertNotIn("canonical", bugs[0])   # the excerpt is for the judge, not the record

    def test_the_first_pass_that_sweeps_conventions_takes_their_backlog(self):
        old = _duplicate("conv-00000001", ts="2026-09-01T00:00:00Z")
        before = {"run": {"ts": "2026-09-28"}, "bugs": []}   # a record from before conventions were swept
        bugs, _ = self.sweep([old], previous=before)
        self.assertEqual([b["key"] for b in bugs], ["conv-00000001"])
        after = {"run": {"ts": "2026-09-28", "swept": ["fanout", "convention"]}, "bugs": []}
        bugs, _ = self.sweep([old], previous=after)
        self.assertEqual(bugs, [])

    def test_the_judge_sees_a_false_positive_and_its_reason(self):
        events = [_finding("fanout-00000001"), _resolved("fanout-00000001", "false_positive", "caller filters it"),
                  _finding("fanout-00000002", line=40), _resolved("fanout-00000002", "false_positive")]
        bugs, _ = self.sweep(events)
        self.assertIn("desc fanout-00000001\n(tagged false_positive: caller filters it)\n", self.prompts[0])
        self.assertIn("desc fanout-00000002\n(tagged false_positive)\n", self.prompts[0])
        self.assertEqual({b["key"]: b["status"] for b in bugs},
                         {"fanout-00000001": "open", "fanout-00000002": "open"})
        self.assertEqual(bugs[0]["reason"], "caller filters it")

    def test_the_judge_sees_the_code_at_the_pinned_sha_and_its_verdicts_land(self):
        events = [_finding("fanout-00000001", line=30), _finding("fanout-00000002")]
        bugs, cost = self.sweep(events, judge=self.judge(only={"fanout-00000001"}))
        self.assertIn("   30  line 30", self.prompts[0])
        self.assertEqual([(b["id"], b["key"], b["status"]) for b in bugs],
                         [("B1", "fanout-00000001", "open"), ("B2", "fanout-00000002", "unjudged")])
        self.assertEqual(bugs[1]["why"], "not judged (the judge returned no verdict)")
        self.assertEqual(cost, 0.1)
        self.assertNotIn("excerpt", bugs[0])

    def test_the_window_opens_at_the_previous_pass(self):
        # the previous record's `run.ts` is where this pass's candidates start
        before = _finding("fanout-00000001", ts="2026-10-03T00:00:00Z")
        after = _finding("fanout-00000002", ts="2026-10-04T12:00:00Z")
        bugs, _ = self.sweep([before, after], previous={"run": {"ts": "2026-10-04T00:00:00Z"}, "bugs": []})
        self.assertEqual([b.get("sources") or [b["key"]] for b in bugs], [["fanout-00000002"]])
        bugs, _ = self.sweep([before, after])   # no previous record: the last WINDOW_DAYS
        self.assertEqual([b.get("sources") for b in bugs], [["fanout-00000001", "fanout-00000002"]])

    def test_a_missing_file_is_gone_and_an_unmerged_change_waits_without_the_judge(self):
        self.git("checkout", "-q", "-b", "feat/x")
        found = _finding("fanout-00000001", file="b.py", branch="feat/x") | {"commit": self.sha}
        twin = _finding("fanout-00000009", file="b.py", branch="feat/x") | {"commit": self.sha}
        bugs, _ = self.sweep([found, twin])   # reviewed, not committed yet: the tip is still on main
        self.assertEqual([(b["status"], b.get("sources")) for b in bugs],
                         [("unmerged", ["fanout-00000001", "fanout-00000009"])])
        (self.repo / "b.py").write_text("new\n", encoding="utf-8")
        self.git("add", "b.py")
        self.git("commit", "-q", "-m", "b")
        self.git("checkout", "-q", "main")
        events = [found, _finding("fanout-00000002", file="gone.py")]
        bugs, cost = self.sweep(events)
        # gone.py: already fixed (removed) before it was ever listed, so not listed
        self.assertEqual({b["key"]: b["status"] for b in bugs}, {"fanout-00000001": "unmerged"})
        self.assertEqual((self.prompts, cost), ([], 0.0))
        self.git("merge", "-q", "feat/x")
        self.sha = self.git("rev-parse", "HEAD")
        bugs, _ = self.sweep([], previous={"run": {"ts": "2026-10-04T00:00:00Z"}, "bugs": bugs})
        self.assertEqual([(b["key"], b["status"]) for b in bugs], [("fanout-00000001", "open")])

    def test_open_bugs_carry_until_gone_and_wont_fix_drops_out(self):
        bugs, _ = self.sweep([_finding("fanout-00000001"), _finding("fanout-00000002", line=3)])
        bugs[1]["status"] = "wont_fix"   # the owner's answer, applied before the next pass
        previous = {"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": bugs}
        again, _ = self.sweep([], previous=previous, judge=self.judge("gone"))
        self.assertEqual([(b["key"], b["status"], b["first_seen"]) for b in again],
                         [("fanout-00000001", "gone", "2026-10-05")])
        self.assertEqual(self.sweep([], previous={"run": {}, "bugs": again})[0], [])

    def test_a_new_finding_already_fixed_is_not_listed(self):
        self.assertEqual(self.sweep([_finding("fanout-00000001")], judge=self.judge("gone"))[0], [])

    def test_a_failed_judge_leaves_them_unjudged_and_carried(self):
        def boom(prompt):
            raise self.b._judge.JudgeError("no claude")
        bugs, cost = self.sweep([_finding("fanout-00000001")], judge=boom)
        self.assertEqual([(b["status"], cost) for b in bugs], [("unjudged", 0.0)])
        again, _ = self.sweep([], previous={"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": bugs})
        self.assertEqual([(b["key"], b["status"]) for b in again], [("fanout-00000001", "open")])

    def test_a_failed_judge_keeps_a_carried_open_bug_open_and_says_so(self):
        bugs, _ = self.sweep([_finding("fanout-00000001")])
        self.assertEqual(bugs[0]["status"], "open")
        bugs[0]["verify"] = {"verdict": "fix", "date": "2026-10-05"}

        def boom(prompt):
            raise self.b._judge.JudgeError("judge failed (exit 1): overloaded")
        failures: dict = {}
        again = self.b.sweep([_finding("fanout-00000002", line=40, file="b.py")], date="2026-10-12", sha=self.sha,
                             previous={"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": bugs}, judge=boom,
                             merged_prs=lambda since: [], repo=self.repo, failures=failures)[0]
        by = {b["key"]: b for b in again}
        # no evidence it was fixed: still on the work list, verdict and `opened` kept
        self.assertEqual((by["fanout-00000001"]["status"], by["fanout-00000001"]["opened"],
                          by["fanout-00000001"]["verify"]["verdict"]), ("open", "2026-10-05", "fix"))
        self.assertTrue(by["fanout-00000001"]["why"].startswith("still open; not judged"))
        self.assertEqual(failures, {"sweep": "judge failed (exit 1): overloaded"})

    def test_the_excerpt_judge_cant_dismiss_a_reproduced_result_its_author_shipped(self):
        def reproduced(slug, file="a.py", **kw):
            return _row("result_review_finding", {"slug": slug, "file": file, "line": 2, "desc": f"d {slug}",
                                                  "marker": "reproduced"}, **kw)
        events = [reproduced("result-00000001", branch="b"),
                  _row("result_review_finding_resolved", {"slug": "result-00000001", "outcome": "false_positive",
                                                          "reason": "the repro is wrong"}, branch="b"),
                  reproduced("result-00000002", file="b.py", branch="c")]   # untagged: the judge's call stands
        bugs, _ = self.sweep(events, judge=self.judge("not_a_bug"))
        by = {b["key"]: b for b in bugs}
        self.assertEqual(by["result-00000001"]["status"], "open")       # on to verify, then the owner
        self.assertIn("back to verify", by["result-00000001"]["why"])
        self.assertNotEqual(by.get("result-00000002", {}).get("status"), "open")   # dismissed, or not listed
        # merged under an older fanout finding on the same function, it still holds the merged bug open
        merged, _ = self.sweep([_finding("fanout-00000009", file="a.py", line=2, ts="2026-09-30T00:00:00Z"), *events[:2]],
                               judge=self.judge("not_a_bug"))
        (lead,) = [b for b in merged if "result-00000001" in (b.get("sources") or [b["key"]])]
        self.assertEqual((lead["key"], lead["status"], lead.get("owner_only")), ("fanout-00000009", "open", True))

    def test_the_excerpt_judge_cant_dismiss_a_bug_verify_found_live(self):
        bugs, _ = self.sweep([_finding("fanout-00000001"), _finding("fanout-00000002", line=40)])
        bugs[0]["verify"] = {"verdict": "fix", "date": "2026-10-05", "effect": "it breaks"}
        previous = {"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": bugs}
        again, _ = self.sweep([], previous=previous, judge=self.judge("not_a_bug"))
        by = {b["key"]: b for b in again}
        # verify traced it: back to verify (no verdict, so `eligible`), not dismissed
        self.assertEqual((by["fanout-00000001"]["status"], by["fanout-00000001"].get("verify")), ("open", None))
        self.assertIn("the excerpt judge disagreed (w); back to verify", by["fanout-00000001"]["why"])
        self.assertEqual(by["fanout-00000002"]["status"], "dismissed")   # unverified: the judge still decides
        self.assertEqual(self.sweep([], previous=previous, judge=self.judge("gone"))[0][0]["status"], "gone")

    def test_a_verified_bug_merged_behind_another_carried_one_still_goes_back_to_verify(self):
        # two carried bugs on one function; the verified one is second, so it must still lead the merge
        bugs, _ = self.sweep([_finding("fanout-00000001"), _finding("fanout-00000002", line=40)])
        bugs[1] = {**bugs[1], "line": 2, "verify": {"verdict": "fix", "date": "2026-10-05", "effect": "it breaks"}}
        again, _ = self.sweep([], previous={"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": bugs},
                              judge=self.judge("not_a_bug"))
        (lead,) = again
        self.assertEqual((lead["key"], lead["status"], lead.get("verify")), ("fanout-00000002", "open", None))
        self.assertIn("back to verify", lead["why"])
        self.assertEqual([a["key"] for a in lead["also"]], ["fanout-00000001"])

    def test_an_open_bug_merged_behind_an_unjudged_one_stays_open_when_the_judge_fails(self):
        # two carried bugs on one function, the open one second: a lost verdict must not drop it to unjudged
        bugs, _ = self.sweep([_finding("fanout-00000001"), _finding("fanout-00000002", line=40)])
        bugs[0]["status"] = "unjudged"
        bugs[1] = {**bugs[1], "line": 2, "opened": "2026-09-28"}

        def boom(prompt):
            raise self.b._judge.JudgeError("no claude")
        again, _ = self.sweep([], previous={"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": bugs}, judge=boom)
        (lead,) = again
        self.assertEqual((lead["key"], lead["status"], lead["opened"]), ("fanout-00000002", "open", "2026-09-28"))
        self.assertEqual([a["key"] for a in lead["also"]], ["fanout-00000001"])

    def test_a_fix_session_is_carried_one_pass(self):
        bugs, _ = self.sweep([_finding("fanout-00000001")])
        bugs[0]["fix_session"] = "2026-10-06T01:00:00Z"   # started after this pass
        nxt, _ = self.sweep([], previous={"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": bugs})
        self.assertEqual(nxt[0]["fix_session"], "2026-10-06T01:00:00Z")
        # the pass after: the session had a whole pass to land its fix, so `in-progress` comes off
        later, _ = self.sweep([], previous={"run": {"ts": "2026-10-12T00:00:00Z"}, "bugs": nxt})
        self.assertNotIn("fix_session", later[0])

    def test_a_fix_session_on_a_merged_non_lead_is_kept(self):
        # two carried bugs on one function, the session on the second (not the lead): still in progress
        bugs, _ = self.sweep([_finding("fanout-00000001"), _finding("fanout-00000002", line=40)])
        bugs[1] = {**bugs[1], "line": 2, "fix_session": "2026-10-06T01:00:00Z"}
        (lead,) = self.sweep([], previous={"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": bugs})[0]
        self.assertEqual((lead["key"], lead.get("fix_session")), ("fanout-00000001", "2026-10-06T01:00:00Z"))

    def test_an_owner_answer_on_a_merged_non_lead_is_kept(self):
        # the verified-live bug leads; the owner kept the other one `open` with a note (`apply_reviews`)
        bugs, _ = self.sweep([_finding("fanout-00000001"), _finding("fanout-00000002", line=40)])
        bugs[0]["verify"] = {"verdict": "fix", "date": "2026-10-05", "effect": "it breaks"}
        bugs[1] = {**bugs[1], "line": 2, "owner_decision": "open", "owner_answer": "fix it in the caller"}
        (lead,) = self.sweep([], previous={"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": bugs})[0]
        self.assertEqual((lead["key"], lead.get("owner_decision"), lead.get("owner_answer")),
                         ("fanout-00000001", "open", "fix it in the caller"))

    def test_a_landed_fix_on_a_merged_non_lead_still_sends_the_bug_back_to_verify(self):
        # the verified-live bug leads; a commit names the other one, which the merge must not drop
        bugs, _ = self.sweep([_finding("fanout-00000001"), _finding("fanout-00000002", line=40)])
        bugs[0]["verify"] = {"verdict": "fix", "date": "2026-10-05", "effect": "it breaks"}
        bugs[1] = {**bugs[1], "line": 2}
        previous = {"run": {"ts": "2026-10-05T00:00:00Z", "sha": self.sha}, "bugs": bugs}
        fix = self.commit("b.py", "x\n", "fix: the other (fanout-00000002)")
        self.sha = fix
        (lead,) = self.sweep([], previous=previous)[0]
        self.assertEqual(lead["key"], "fanout-00000001")
        self.assertEqual(([c["commit"] for c in lead.get("fix_landed") or []], lead.get("reverify")), ([fix], True))

    def test_a_usage_limit_is_not_swallowed(self):
        def limited(prompt):
            raise self.b._judge.RateLimited("You've hit your session limit")
        with self.assertRaises(self.b._judge.RateLimited):
            self.sweep([_finding("fanout-00000001")], judge=limited)

    def test_an_unjudged_bug_judged_open_later_is_newly_open_that_pass(self):
        spec = importlib.util.spec_from_file_location("record", _REPO / "scripts" / "judge" / "record.py")
        record = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(record)
        bugs, _ = self.sweep([_finding("fanout-00000001")], no_judge=True)
        later = self.b.sweep([], date="2026-10-12", sha=self.sha, previous={"run": {}, "bugs": bugs},
                             judge=self.judge(), merged_prs=lambda since: [], repo=self.repo)[0]
        self.assertEqual([(b["status"], b["first_seen"], b["opened"]) for b in later],
                         [("open", "2026-10-05", "2026-10-12")])
        self.assertTrue(record.newly_open(later[0], "2026-10-12"))
        # still open the pass after: not asked again
        after = self.b.sweep([], date="2026-10-19", sha=self.sha, previous={"run": {}, "bugs": later},
                             judge=self.judge(), merged_prs=lambda since: [], repo=self.repo)[0]
        self.assertEqual(after[0]["opened"], "2026-10-12")
        self.assertFalse(record.newly_open(after[0], "2026-10-19"))

    def _many(self, n):
        return [_finding(f"fanout-{i:08x}", line=i + 1) for i in range(n)]

    def test_the_sweep_batches_until_the_queue_is_empty(self):
        bugs, cost = self.sweep(self._many(2 * self.b.BATCH_ITEMS + 2), judge=self.judge("not_a_bug"))
        self.assertEqual([len(re.findall(r"^FINDING ", p, re.M)) for p in self.prompts],
                         [self.b.BATCH_ITEMS, self.b.BATCH_ITEMS, 2])
        self.assertEqual({b["status"] for b in bugs}, {"dismissed"})
        self.assertAlmostEqual(cost, 0.3)

    def test_a_call_starts_only_while_its_whole_budget_fits(self):
        def dear(prompt):   # every call spends $1: $4 with $1.50 a call stops after the third
            self.prompts.append(prompt)
            return {"items": []}, 1.0
        with mock.patch.object(self.b, "SWEEP_USD", 4.0):
            _, cost = self.sweep(self._many(5 * self.b.BATCH_ITEMS), judge=dear)
        self.assertEqual((len(self.prompts), cost), (3, 3.0))

    def test_over_the_budget_is_unjudged_not_open(self):
        with mock.patch.object(self.b, "SWEEP_USD", self.b.CALL_USD):   # one call
            bugs, _ = self.sweep(self._many(self.b.BATCH_ITEMS + 2), judge=self.judge("not_a_bug"))
        self.assertEqual(sum(b["status"] == "dismissed" for b in bugs), self.b.BATCH_ITEMS)
        waiting = [b for b in bugs if b["status"] == "unjudged"]
        self.assertEqual(len(waiting), 2)
        self.assertEqual(waiting[0]["why"], "waiting for the judge (over the $1.5 sweep budget)")

    def test_a_failed_call_ends_the_sweep_and_keeps_what_was_judged(self):
        calls = []

        def second_fails(prompt):
            calls.append(prompt)
            if len(calls) == 2:
                raise self.b._judge.JudgeError("judge failed (exit 1): overloaded")
            return self.judge("not_a_bug")(prompt)
        failures: dict = {}
        bugs, _ = self.sweep(self._many(3 * self.b.BATCH_ITEMS), judge=second_fails, failures=failures)
        self.assertEqual(len(calls), 2)
        whys = {b["why"] for b in bugs if b["status"] == "unjudged"}
        self.assertEqual((sum(b["status"] == "dismissed" for b in bugs), whys),
                         (self.b.BATCH_ITEMS, {"not judged (the judge failed)"}))
        self.assertEqual(failures, {"sweep": "judge failed (exit 1): overloaded"})

    def test_a_carried_open_bug_over_the_budget_stays_open(self):
        bugs, _ = self.sweep(self._many(self.b.BATCH_ITEMS + 2))
        for b in bugs:   # all on the work list, as if an earlier pass had judged the overflow too
            b.update(status="open", opened="2026-10-05")
        with mock.patch.object(self.b, "SWEEP_USD", self.b.CALL_USD):
            later = self.b.sweep([], date="2026-10-12", sha=self.sha, previous={"run": {}, "bugs": bugs},
                                 judge=self.judge(), merged_prs=lambda since: [], repo=self.repo)[0]
        self.assertEqual({b["status"] for b in later}, {"open"})
        self.assertEqual(sum(b["why"].startswith("still open; waiting for the judge") for b in later), 2)

    def test_landed_fixes_then_carried_open_bugs_are_judged_first(self):
        events = self._many(self.b.BATCH_ITEMS + 4)
        bugs, _ = self.sweep(events, no_judge=True)
        landed = {f"fanout-{i:08x}" for i in (self.b.BATCH_ITEMS + 2, self.b.BATCH_ITEMS + 3)}   # the newest
        carried_open = {f"fanout-{i:08x}" for i in (self.b.BATCH_ITEMS, self.b.BATCH_ITEMS + 1)}
        for b in bugs:
            if b["key"] in carried_open:
                b.update(status="open", opened="2026-10-05")
        fix = [{"commit": "abcdef0123", "subject": "fix", "pr": 1}]
        with mock.patch.object(self.b, "landed_fixes", return_value={k: fix for k in landed}), \
                mock.patch.object(self.b, "SWEEP_USD", self.b.CALL_USD):
            later = self.b.sweep([], date="2026-10-12", sha=self.sha, previous={"run": {}, "bugs": bugs},
                                 judge=self.judge("gone"), merged_prs=lambda since: [], repo=self.repo)[0]
        status = {b["key"]: b["status"] for b in later}
        self.assertEqual({k: status[k] for k in landed | carried_open}, dict.fromkeys(landed | carried_open, "gone"))
        self.assertEqual(sum(s == "unjudged" for s in status.values()), 4)   # the oldest fresh ones wait

    def _guarded(self, status="parked"):
        """One bug verify called `guard` at this repo's SHA, as the next pass gets it."""
        bugs, _ = self.sweep([_finding("fanout-00000001")])
        bugs[0].update(status=status, verify={"verdict": "guard", "date": "2026-10-05", "sha": self.sha,
                                              "effect": "no caller passes None", "trigger": "a caller passing None"})
        return {"run": {"ts": "2026-10-05T00:00:00Z", "sha": self.sha}, "bugs": bugs}

    def test_a_parked_bug_stays_parked_unjudged_until_its_file_changes(self):
        previous = self._guarded()
        self.prompts.clear()
        later = self.b.sweep([], date="2026-10-12", sha=self.sha, previous=previous, judge=self.judge(),
                             merged_prs=lambda since: [], repo=self.repo)[0]
        self.assertEqual([(b["status"], b["why"]) for b in later],
                         [("parked", "verified guard (2026-10-05): can't happen yet; live once a caller passing None")])
        self.assertEqual(self.prompts, [])   # no judge call for it

    def test_a_guard_bug_from_before_parking_is_parked(self):
        later = self.b.sweep([], date="2026-10-12", sha=self.sha, previous=self._guarded(status="open"),
                             judge=self.judge(), merged_prs=lambda since: [], repo=self.repo)[0]
        self.assertEqual([b["status"] for b in later], ["parked"])

    def test_a_parked_bug_whose_file_changed_goes_back_to_verify(self):
        previous = self._guarded()
        self.commit("b.py", "x = 1\n")   # another file: still parked
        sha = self.commit("a.py", "".join(f"line {i}\n" for i in range(1, 62)), msg="touch a")
        later = self.b.sweep([], date="2026-10-12", sha=sha, previous=previous, judge=self.judge(),
                             merged_prs=lambda since: [], repo=self.repo)[0]
        self.assertEqual([(b["status"], b["opened"], "verify" in b) for b in later], [("open", "2026-10-12", False)])
        self.assertIn("`a.py` changed since it was verified (1 commit(s)", later[0]["why"])

    def test_a_parked_bug_whose_key_a_commit_names_goes_back_to_verify(self):
        previous = self._guarded()
        sha = self.commit("b.py", "guard = True\n", msg="fix: guard the caller (fanout-00000001)")
        later = self.b.sweep([], date="2026-10-12", sha=sha, previous=previous, judge=self.judge(),
                             merged_prs=lambda since: [], repo=self.repo)[0]
        self.assertEqual([(b["status"], "verify" in b) for b in later], [("open", False)])
        self.assertIn("a commit naming its key landed", later[0]["why"])
        self.assertEqual(later[0]["fix_landed"][0]["commit"], sha)

    def test_parked_rechecks_are_capped_a_landed_fix_then_the_oldest_first(self):
        one = self._guarded()["bugs"][0]
        bugs = [{**one, "key": f"fanout-0000000{i}", "sources": [f"fanout-0000000{i}"],
                 "verify": {**one["verify"], "date": f"2026-10-0{i}"}} for i in range(1, 6)]
        previous = {"run": {"ts": "2026-10-05T00:00:00Z", "sha": self.sha}, "bugs": bugs}
        sha = self.commit("a.py", "".join(f"line {i}\n" for i in range(1, 62)), msg="fix: (fanout-00000005)")
        with mock.patch.object(self.b, "PARKED_RECHECK", 3):   # a landed fix takes no slot
            later = self.b.sweep([], date="2026-10-12", sha=sha, previous=previous, judge=self.judge(),
                                 merged_prs=lambda since: [], repo=self.repo)[0]
        status = {b["key"]: b["status"] for b in later}
        self.assertEqual(status, {"fanout-00000005": "open", "fanout-00000001": "open", "fanout-00000002": "open",
                                  "fanout-00000003": "open", "fanout-00000004": "parked"})
        waiting = next(b for b in later if b["key"] == "fanout-00000004")
        self.assertIn("waiting for a re-check slot (3 a pass)", waiting["why"])
        self.assertIn("`a.py` changed since it was verified", waiting["recheck"])
        self.assertEqual(waiting["verify"]["verdict"], "guard")   # kept: still parked, verdict and all
        # next pass, no new commits: a held-back bug whose fix landed keeps that, and goes first;
        # one verify parked again after its fix landed stays parked
        held = {**later[0], "key": "fanout-00000009", "sources": ["fanout-00000009"], "status": "parked",
                "fix_landed": [{"commit": sha}], "verify": {**one["verify"], "sha": sha}, "recheck": "a fix landed"}
        reparked = {**held, "key": "fanout-00000008", "sources": ["fanout-00000008"]}
        del reparked["recheck"]
        nxt = self.b.sweep([], date="2026-10-19", sha=sha, previous={"run": {"ts": "2026-10-12T00:00:00Z", "sha": sha},
                           "bugs": [held, reparked]}, judge=self.judge(), merged_prs=lambda since: [], repo=self.repo)[0]
        self.assertEqual([(b["key"], b["status"]) for b in nxt],
                         [("fanout-00000009", "open"), ("fanout-00000008", "parked")])
        self.assertIn("a commit naming its key landed", nxt[0]["why"])

    def test_landed_fixes_go_back_however_many_and_take_no_slot(self):
        one = self._guarded()["bugs"][0]
        bugs = [{**one, "key": f"fanout-0000000{i}", "sources": [f"fanout-0000000{i}"]} for i in range(1, 5)]
        previous = {"run": {"ts": "2026-10-05T00:00:00Z", "sha": self.sha}, "bugs": bugs}
        sha = self.commit("b.py", "g = 1\n", msg="fix: guards (fanout-00000001 fanout-00000002 fanout-00000003)")
        with mock.patch.object(self.b, "PARKED_RECHECK", 1):
            later = self.b.sweep([], date="2026-10-12", sha=sha, previous=previous, judge=self.judge(),
                                 merged_prs=lambda since: [], repo=self.repo)[0]
        self.assertEqual({b["key"]: b["status"] for b in later},
                         {"fanout-00000001": "open", "fanout-00000002": "open", "fanout-00000003": "open",
                          "fanout-00000004": "parked"})   # untouched: no trigger, stays parked

    def _in_function(self, body):
        return f"import os\n\n\ndef helper(x):\n{body}    return x\n\n\ndef other():\n    return 2\n"

    def _parked_in_function(self):
        """A parked bug on line 5, inside `helper`, verified at the current SHA."""
        sha = self.commit("f.py", self._in_function("    y = x\n"), msg="add f")
        b = {**self._guarded()["bugs"][0], "key": "fanout-0000000f", "sources": ["fanout-0000000f"], "file": "f.py",
             "line": 5, "commit": sha}
        b["verify"] = {**b["verify"], "sha": sha}
        return {"run": {"ts": "2026-10-05T00:00:00Z", "sha": sha}, "bugs": [b]}

    def test_a_parked_bug_stays_parked_when_only_other_code_in_its_file_changed(self):
        previous = self._parked_in_function()
        text = self._in_function("    y = x\n").replace("return 2", "return 3")
        sha = self.commit("f.py", "# a comment above\n" + text, msg="touch other")   # helper moved down a line too
        later = self.b.sweep([], date="2026-10-12", sha=sha, previous=previous, judge=self.judge(),
                             merged_prs=lambda since: [], repo=self.repo)[0]
        self.assertEqual([b["status"] for b in later], ["parked"])

    def test_a_parked_bug_goes_back_when_its_function_changed(self):
        previous = self._parked_in_function()
        sha = self.commit("f.py", self._in_function("    y = x\n    assert y\n"), msg="touch helper")
        later = self.b.sweep([], date="2026-10-12", sha=sha, previous=previous, judge=self.judge(),
                             merged_prs=lambda since: [], repo=self.repo)[0]
        self.assertEqual([b["status"] for b in later], ["open"])
        self.assertIn("`helper` in `f.py` changed since it was verified", later[0]["why"])

    def test_a_parked_bug_whose_file_is_gone_is_gone_for_free_and_takes_no_slot(self):
        one = self._guarded()["bugs"][0]
        other = {**one, "key": "fanout-00000002", "sources": ["fanout-00000002"], "file": "b.py",
                 "verify": {**one["verify"], "date": "2026-10-06"}}
        self.commit("b.py", "".join(f"line {i}\n" for i in range(1, 61)), msg="add b")
        previous = {"run": {"ts": "2026-10-05T00:00:00Z", "sha": self.sha}, "bugs": [one, other]}
        self.git("rm", "-q", "a.py")
        self.git("commit", "-q", "-m", "drop a")
        sha = self.commit("b.py", "".join(f"line {i}\n" for i in range(1, 62)), msg="touch b")
        self.prompts.clear()
        with mock.patch.object(self.b, "PARKED_RECHECK", 1):
            later = self.b.sweep([], date="2026-10-12", sha=sha, previous=previous, judge=self.judge(),
                                 merged_prs=lambda since: [], repo=self.repo)[0]
        self.assertEqual({b["key"]: b["status"] for b in later},
                         {"fanout-00000001": "gone", "fanout-00000002": "open"})   # the one slot went to b.py
        gone = next(b for b in later if b["status"] == "gone")
        self.assertEqual(gone["why"], f"`a.py` isn't in {sha[:8]} (parked 2026-10-05 as guard)")
        self.assertEqual(self.prompts, [])

    def test_a_parked_run_error_goes_back_when_a_run_hits_it_again(self):
        bugs, _ = self.sweep([_run_error("run-00000001", ts="2026-10-04T00:30:00Z")])
        bugs[0].update(status="parked", verify={"verdict": "guard", "date": "2026-10-05", "sha": self.sha})
        previous = {"run": {"ts": "2026-10-05T00:00:00Z", "sha": self.sha}, "bugs": bugs}
        quiet = self.b.sweep([], date="2026-10-12", sha=self.sha, previous=previous, judge=self.judge(),
                             merged_prs=lambda since: [], repo=self.repo)[0]
        again = self.b.sweep([_run_error("run-00000001", ts="2026-10-08T00:30:00Z")], date="2026-10-12",
                             sha=self.sha, previous=previous, judge=self.judge(), merged_prs=lambda since: [],
                             repo=self.repo)[0]
        self.assertEqual(([b["status"] for b in quiet], [b["status"] for b in again]), (["parked"], ["open"]))

    def test_no_judge_makes_no_call(self):
        bugs, cost = self.sweep([_finding("fanout-00000001")], no_judge=True)
        self.assertEqual(([b["status"] for b in bugs], cost, self.prompts), (["unjudged"], 0.0, []))
        self.assertEqual(bugs[0]["why"], "not judged (--no-judge)")


_PY_SRC = """import os


def helper(x):
    return x + 1


def target(a, b):
    total = 0
    for i in range(a):
        total += i
    return total * b
"""


class LandedTest(_Repo):
    """A commit since the last pass naming a carried bug's key: `fix_landed`, git only, no verdict."""

    def setUp(self):
        super().setUp()
        self.git("commit", "-q", "--allow-empty", "-m", "early: names fanout-00000001 before the last pass")
        self.sha = self.git("rev-parse", "HEAD")
        self.first, _ = self.sweep([_finding("fanout-00000001"), _finding("fanout-00000002", line=40)])
        self.previous = {"run": {"ts": "2026-10-05T00:00:00Z", "sha": self.sha}, "bugs": self.first}
        # a PR branch merged with a merge commit, a squash with `(#N)`, and a near-miss key
        self.git("checkout", "-q", "-b", "fix-fanout-00000001")
        self.fix = self.commit("a.py", "fixed\n" * 60, "fix: the thing (fanout-00000001)")
        self.git("checkout", "-q", "main")
        self.git("merge", "-q", "--no-ff", "fix-fanout-00000001", "-m",
                 "Merge pull request #12 from me/fix-fanout-00000001")
        self.squash = self.commit("b.py", "x\n", "fix: the other (fanout-00000002) (#13)")
        self.git("commit", "-q", "--allow-empty", "-m", "unrelated: fanout-000000012 is a longer key")
        self.sha = self.git("rev-parse", "HEAD")

    def test_commits_naming_a_carried_key_since_the_last_pass_are_recorded_with_their_pr(self):
        bugs, _ = self.sweep([], previous=self.previous)
        by = {b["key"]: b for b in bugs}
        self.assertEqual(by["fanout-00000001"]["fix_landed"],
                         [{"commit": self.fix, "subject": "fix: the thing (fanout-00000001)", "pr": 12}])
        self.assertEqual(by["fanout-00000002"]["fix_landed"],
                         [{"commit": self.squash, "subject": "fix: the other (fanout-00000002) (#13)", "pr": 13}])
        # evidence, not a verdict: the judge said live, so they stay open
        self.assertEqual({b["status"] for b in bugs}, {"open"})
        self.assertIn("(a commit naming this key landed: fix: the thing (fanout-00000001) "
                      f"({self.fix[:8]}))", self.prompts[-1])

    def test_a_verdict_from_before_the_fix_goes_back_to_verify_when_the_judge_cant_see_it(self):
        self.previous["bugs"] = [{**b, "verify": {"verdict": "fix", "date": "2026-10-05"}} for b in self.first]
        def boom(prompt):
            raise self.b._judge.JudgeError("down")
        for judge in (self.judge("live_bug"), boom):   # the excerpt missed the fix, or the call failed
            bugs, _ = self.sweep([], previous=self.previous, judge=judge)
            self.assertEqual([(b["status"], b["verify"]["verdict"], b.get("reverify")) for b in bugs],
                             [("open", "fix", True), ("open", "fix", True)])
        spec = importlib.util.spec_from_file_location("record", _REPO / "scripts" / "judge" / "record.py")
        record = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(record)
        md = "\n".join(record._render_bugs([{**b, "id": f"B{i}"} for i, b in enumerate(bugs, 1)]))
        self.assertIn("**Verified** (fix, 2026-10-05, before the fix landed; *re-check due*)", md)
        # verify didn't reach them (its cap): the next pass, with no new commit, still re-checks them
        later = {"run": {"ts": "2026-10-12T00:00:00Z", "sha": self.sha}, "bugs": bugs}
        again, _ = self.sweep([], previous=later)
        self.assertEqual([(len(b["fix_landed"]), b.get("reverify")) for b in again], [(1, True), (1, True)])
        # verified since (the flag gone): the old evidence isn't carried, nothing to re-check
        done = [{k: v for k, v in b.items() if k != "reverify"} for b in again]
        again, _ = self.sweep([], previous={**later, "bugs": done})
        self.assertEqual([(b.get("fix_landed"), b.get("reverify")) for b in again], [(None, None), (None, None)])

    def test_a_fix_a_nightly_verify_already_answered_for_is_not_sent_back(self):
        # the nightly top-up verified them after the fix and found them live; the record's sha didn't move
        self.previous["bugs"] = [{**b, "verify": {"verdict": "fix", "date": "2026-10-07", "landed": [self.fix, self.squash]}}
                                 for b in self.first]
        bugs, _ = self.sweep([], previous=self.previous, judge=self.judge("live_bug"))
        self.assertEqual([(b["status"], b.get("reverify")) for b in bugs], [("open", None), ("open", None)])

    def test_a_parked_bug_is_not_sent_back_by_a_commit_verify_already_answered_for(self):
        c = {"commit": "c" * 40, "subject": "guard it"}
        parked = {"key": "fanout-x", "status": "parked", "fix_landed": [c],
                  "verify": {"verdict": "guard", "date": "2026-10-07", "landed": [c["commit"]]}}
        self.assertIsNone(self.b._touched(parked, self.sha, _REPO))
        newer = {**parked, "fix_landed": [c, {"commit": "d" * 40, "subject": "again"}]}
        self.assertEqual(self.b._touched(newer, self.sha, _REPO), "a commit naming its key landed (dddddddd)")

    def test_the_judge_still_decides_gone(self):
        bugs, _ = self.sweep([], previous=self.previous, judge=self.judge("gone"))
        self.assertEqual([(b["status"], len(b["fix_landed"])) for b in bugs], [("gone", 1), ("gone", 1)])
        spec = importlib.util.spec_from_file_location("record", _REPO / "scripts" / "judge" / "record.py")
        record = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(record)
        self.assertEqual(record.landed_counts(bugs), (2, 2))

    def test_a_failed_judge_keeps_the_evidence_on_the_open_bug(self):
        def boom(prompt):
            raise self.b._judge.JudgeError("down")
        bugs, _ = self.sweep([], previous=self.previous, judge=boom)
        self.assertEqual([(b["status"], b["fix_landed"][0]["pr"]) for b in bugs], [("open", 12), ("open", 13)])

    def test_no_previous_sha_looks_for_nothing_and_old_evidence_is_not_carried(self):
        self.previous["run"].pop("sha")
        bugs, _ = self.sweep([], previous=self.previous)
        self.assertFalse([b for b in bugs if b.get("fix_landed")])
        stale = [{**b, "fix_landed": [{"commit": "f" * 40, "subject": "old"}]} for b in self.first]
        bugs, _ = self.sweep([], previous={"run": {"sha": self.sha}, "bugs": stale})
        self.assertFalse([b for b in bugs if b.get("fix_landed")])   # nothing since `sha`: found afresh

    def test_a_merge_commit_alone_names_the_key(self):
        self.assertEqual(
            self.b.landed_fixes({"fix-only"}, self.previous["run"]["sha"], self.sha, self.repo), {})
        self.git("checkout", "-q", "-b", "quiet")
        quiet = self.commit("c.py", "y\n", "change with no key")
        self.git("checkout", "-q", "main")
        self.git("merge", "-q", "--no-ff", "quiet", "-m", "Merge pull request #14 from me/fix-rep-abc123")
        merge = self.git("rev-parse", "HEAD")
        got = self.b.landed_fixes({"rep-abc123"}, self.previous["run"]["sha"], merge, self.repo)
        self.assertEqual(got, {"rep-abc123": [{"commit": merge, "pr": 14,
                                               "subject": "Merge pull request #14 from me/fix-rep-abc123"}]})
        self.assertNotIn(quiet, str(got))


class LocateTest(_Repo):
    def test_a_binary_file_is_not_gone_just_not_text(self):
        (self.repo / "x.bin").write_bytes(bytes([0x94, 0xff, 0x00, 0x80]) * 64)
        self.git("add", "x.bin")
        self.git("commit", "-q", "-m", "bin")
        sha = self.git("rev-parse", "HEAD")
        self.assertIsNone(self.b.locate({"file": "x.bin", "line": 1}, sha, self.repo)["gone"])
        self.assertEqual(self.b.locate({"file": "nope.py", "line": 1}, sha, self.repo)["gone"],
                         f"`nope.py` isn't in {sha[:8]}")

    def test_a_line_outside_any_function_is_carried_to_where_it_is_now(self):
        # a.py has no function: the window is the line's, and 200 lines added above move it to 250
        old = "".join(f"line {i}\n" for i in range(1, 61))
        moved = self.commit("a.py", "".join(f"new {i}\n" for i in range(200)) + old)
        code = self.b.locate({"file": "a.py", "line": 50, "commit": self.sha}, moved, self.repo)["code"]
        self.assertIn("  250  line 50", code)
        # rewritten in place (re-indented) while more lines arrive above: found by its own text
        lines = old.splitlines()
        lines[49] = "    line 50"
        again = self.commit("a.py", "".join(f"more {i}\n" for i in range(300)) + "\n".join(lines) + "\n")
        code = self.b.locate({"file": "a.py", "line": 50, "commit": self.sha}, again, self.repo)["code"]
        self.assertIn("  350      line 50", code)

    def test_an_untested_finding_is_found_by_the_function_it_names(self):
        # recital logs it against the commit before the change, where the new function isn't yet;
        # its line is the change's own, so the parent's a.py would put it in no function
        base = self.commit("b.py", "".join(f"x{i} = {i}\n" for i in range(1, 11)))
        added = self.commit("b.py", "".join(f"x{i} = {i}\n" for i in range(1, 11))
                            + "def added(v):\n    return v + 1\n")
        b = {"kind": "untested", "file": "b.py", "line": 12, "commit": base,
             "desc": "`added`: 1 of 3 mutants on this change's lines survive the tests ..."}
        where = self.b.locate(b, added, self.repo)
        self.assertEqual((where["symbol"], where["gone"]), ("added", None))
        self.assertIn("return v + 1", where["code"])
        # a function too long to quote whole: the window is at the finding's line, which is the
        # change's own, so it isn't carried through the change's own diff
        tail = "".join(f"z{i} = {i}\n" for i in range(600))
        before = self.commit("b.py", tail)
        big = self.commit("b.py", "".join(f"y{i} = {i}\n" for i in range(300)) + "def added(v):\n"
                          + "".join(f"    v{i} = {i}\n" for i in range(250)) + "    return v\n" + tail)
        code = self.b.locate({**b, "line": 400, "commit": before}, big, self.repo)["code"]
        self.assertIn("  400      v98 = 98", code)
        # and a function since removed is gone, not "no function to mutate again"
        removed = self.commit("b.py", "x1 = 1\n")
        self.assertEqual(self.b.locate(b, removed, self.repo)["gone"],
                         f"`added` isn't in `b.py` at {removed[:8]}")

    def test_a_duplicates_canonical_is_carried_too_unless_the_file_is_newer_than_the_finding(self):
        dup = {"file": "a.py", "line": 2, "commit": self.sha, "desc": "reuse `b.py:20` instead"}
        later = self.commit("b.py", "".join(f"helper {i}\n" for i in range(1, 41)))   # new since the finding
        self.assertIn("   20  helper 20", self.b.canonical(dup, later, self.repo))
        dup["commit"] = later
        moved = self.commit("b.py", "top\n" * 100 + "".join(f"helper {i}\n" for i in range(1, 41)))
        self.assertTrue(self.b.canonical(dup, moved, self.repo).startswith("b.py:120\n"))


class PrefilterTest(_Repo):
    def test_findings_on_a_frozen_record_are_dropped_new_and_carried(self):
        frozen = "docs/ai-assist/judge-runs/" + "2026-09-30.md"   # split: a fixture, not a doc pointer
        self.commit(frozen, "F6 open\n")
        self.sha = self.git("rev-parse", "HEAD")
        carried = {"key": "fanout-0000000a", "file": frozen, "line": 1, "desc": "d", "status": "open",
                   "first_seen": "2026-10-02"}
        bugs, _ = self.sweep([_finding("fanout-00000001", file=frozen, line=1)],
                             previous={"run": {}, "bugs": [carried]})
        self.assertEqual((bugs, self.prompts), ([], []))

    def test_findings_on_one_function_are_one_bug_listing_every_source(self):
        self.sha = self.commit("m.py", _PY_SRC)
        events = [_finding("fanout-00000001", file="m.py", line=10) | {"commit": self.sha},
                  _finding("fanout-00000002", file="m.py", line=12) | {"commit": self.sha},
                  _finding("fanout-00000003", file="m.py", line=5) | {"commit": self.sha}]
        bugs, _ = self.sweep(events)
        by = {b["key"]: b for b in bugs}
        self.assertEqual(sorted(by), ["fanout-00000001", "fanout-00000003"])
        self.assertEqual(by["fanout-00000001"]["sources"], ["fanout-00000001", "fanout-00000002"])
        self.assertEqual([a["key"] for a in by["fanout-00000001"]["also"]], ["fanout-00000002"])
        self.assertNotIn("sources", by["fanout-00000003"])
        self.assertIn("(also raised: desc fanout-00000002)", self.prompts[0])
        # the merged one carries; a source raised again next pass doesn't come back as new
        again, _ = self.sweep([_finding("fanout-00000002", file="m.py", line=12) | {"commit": self.sha}],
                              previous={"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": bugs})
        self.assertEqual(sorted(b["key"] for b in again), ["fanout-00000001", "fanout-00000003"])

    def test_two_findings_on_one_line_with_no_function_merge(self):
        bugs, _ = self.sweep([_finding("fanout-00000001", line=40), _finding("fanout-00000002", line=40)])
        self.assertEqual([(b["key"], b.get("sources")) for b in bugs],
                         [("fanout-00000001", ["fanout-00000001", "fanout-00000002"])])

    def test_findings_that_named_no_location_stay_apart(self):
        # the recital parser stores `?`:0 for each: a shared placeholder, not a shared place
        bugs, _ = self.sweep([_finding("fanout-00000001", file="?", line=0),
                              _finding("fanout-00000002", file="?", line=0)])
        self.assertEqual(sorted((b["key"], b.get("sources")) for b in bugs),
                         [("fanout-00000001", None), ("fanout-00000002", None)])

    def test_the_judge_sees_the_whole_function_even_after_its_line_moved(self):
        at = self.commit("m.py", _PY_SRC)
        self.sha = self.commit("m.py", "".join(f"# pad {i}\n" for i in range(150)) + _PY_SRC)
        self.sweep([_finding("fanout-00000001", file="m.py", line=10) | {"commit": at}])
        self.assertIn("def target(a, b):", self.prompts[0])
        self.assertIn("return total * b", self.prompts[0])
        self.assertNotIn("def helper", self.prompts[0])
        self.assertNotIn("# pad 0", self.prompts[0])

    def test_a_function_that_no_longer_exists_is_gone_without_the_judge(self):
        at = self.commit("m.py", _PY_SRC)
        self.sha = self.commit("m.py", _PY_SRC.split("def target")[0])
        bugs, cost = self.sweep([_finding("fanout-00000001", file="m.py", line=10) | {"commit": at}])
        self.assertEqual([(b["status"], b["why"]) for b in bugs],
                         [("gone", f"`target` isn't in `m.py` at {self.sha[:8]}")])
        self.assertEqual((self.prompts, cost), ([], 0.0))


class StrandedTest(_Repo):
    def setUp(self):
        super().setUp()
        self.git("checkout", "-q", "-b", "feat/x")
        self.head_oid = self.commit("f.py", "one\n", "first")
        self.git("checkout", "-q", "main")
        self.git("merge", "-q", "--no-ff", "-m", "Merge pull request #7", "feat/x")
        self.git("checkout", "-q", "feat/x")
        self.late = self.commit("f.py", "one\ntwo\n", "pushed after the merge")
        self.git("checkout", "-q", "main")
        self.git("update-ref", "refs/remotes/origin/feat/x", "feat/x")
        self.sha = self.git("rev-parse", "HEAD")
        self.pr = {"number": 7, "headRefName": "feat/x", "headRefOid": self.head_oid,
                   "mergeCommit": {"oid": self.sha}}

    def test_a_commit_pushed_after_the_merge_is_a_bug_until_it_lands(self):
        bugs, cost = self.sweep([], prs=[self.pr])
        self.assertEqual([(b["key"], b["status"], b["commits"]) for b in bugs],
                         [("stranded-pr7", "open", [self.late])])
        self.assertIn("pushed after the merge", bugs[0]["desc"])
        self.assertEqual((self.prompts, cost), ([], 0.0))
        # landed by cherry-pick (a new SHA, the same patch): gone, and not raised again
        self.git("cherry-pick", self.late)
        self.sha = self.git("rev-parse", "HEAD")
        again, _ = self.sweep([], previous={"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": bugs},
                              prs=[self.pr])
        self.assertEqual([(b["key"], b["status"]) for b in again], [("stranded-pr7", "gone")])

    def test_a_pr_merged_after_the_pinned_sha_is_not_scanned(self):
        self.sha = self.git("rev-parse", "HEAD~1")   # the pass pinned main before #7 merged
        self.assertEqual(self.sweep([], prs=[self.pr])[0], [])

    def test_nothing_after_the_merge_or_a_deleted_branch_is_not_stranded(self):
        self.assertEqual(self.sweep([], prs=[{**self.pr, "headRefOid": self.late}])[0], [])
        self.git("update-ref", "-d", "refs/remotes/origin/feat/x")
        self.assertEqual(self.sweep([], prs=[self.pr])[0], [])
        self.assertEqual(self.sweep([], prs=[{**self.pr, "headRefOid": "f" * 40}])[0], [])


class SquashLandedTest(_Repo):
    """A branch whose PR was squash-merged: main has a copy of its commits, not the commits."""

    def setUp(self):
        super().setUp()
        self.git("checkout", "-q", "-b", "feat/x")
        self.change = self.commit("b.py", "def f():\n    return 1\n", msg="add f")
        # a second commit, so the squash's patch is neither commit's (else `git cherry` lands it)
        self.head = self.commit("c.py", "g = 1\n", msg="add g")
        self.git("checkout", "-q", "main")
        self.git("merge", "-q", "--squash", "feat/x")
        self.git("commit", "-q", "-m", "add f (#5)")
        self.squash = self.sha = self.git("rev-parse", "HEAD")
        self.pr = {"number": 5, "headRefOid": self.head, "mergeCommit": {"oid": self.squash}}
        # reviewed on top of main's first commit, then committed as `change` on the kept local branch
        self.found = _finding("fanout-00000001", file="b.py", line=2, branch="feat/x") | {"commit": self.git("rev-parse", "HEAD~1")}

    def lands(self, heads, found=None, failures=None):
        bugs, _ = self.sweep([found or self.found], pr_heads=heads, failures=failures)
        return [b["status"] for b in bugs]

    def test_without_the_pr_lookup_ancestry_never_lands_a_squash(self):
        self.assertEqual(self.lands(lambda br: []), ["unmerged"])

    def test_a_change_in_a_merged_prs_head_has_landed(self):
        asked = []
        twin = _finding("fanout-00000002", file="b.py", line=1, branch="feat/x") | {"commit": self.found["commit"]}
        bugs, _ = self.sweep([self.found, twin], pr_heads=lambda br: asked.append(br) or [self.pr])
        self.assertEqual([b["status"] for b in bugs], ["open"])   # judged: one function, one bug
        self.assertEqual(asked, ["feat/x"])                        # once per branch a pass

    def after_the_merge(self):
        """A commit on `feat/x` after the head #5 merged at, and a finding reviewed on top of that head."""
        self.git("checkout", "-q", "feat/x")
        self.late = self.commit("b.py", "def f():\n    return 2\n", msg="after the merge")
        self.git("checkout", "-q", "main")
        return self.found | {"commit": self.head}

    def test_a_commit_after_the_merged_head_never_pushed_is_a_local_stranded_bug(self):
        later = self.after_the_merge()
        bugs, _ = self.sweep([later], pr_heads=lambda br: [self.pr])
        self.assertEqual([(b["key"], b["status"], b.get("local")) for b in bugs],
                         [("stranded-local-feat-x", "open", True)])   # no forever-unmerged row
        s = bugs[0]
        self.assertEqual((s["commits"], s["pr"], [w["key"] for w in s["waiting"]]), ([self.late], 5, ["fanout-00000001"]))
        self.assertIn("after #5 merged were never pushed: `", s["desc"])
        self.assertIn("after the merge (", s["desc"])   # subject and date
        self.assertIn("git branch -D feat/x", s["desc"])
        spec = importlib.util.spec_from_file_location("issues", _REPO / "scripts" / "judge" / "issues.py")
        issues = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(issues)
        self.assertFalse(issues.filed(s))   # nothing on GitHub to link

    def test_a_pushed_commit_after_the_merged_head_joins_the_stranded_pr_bug(self):
        later = self.after_the_merge()
        self.git("update-ref", "refs/remotes/origin/feat/x", self.late)
        bugs, _ = self.sweep([later], pr_heads=lambda br: [self.pr])
        self.assertEqual([(b["key"], b.get("local"), [w["key"] for w in b["waiting"]]) for b in bugs],
                         [("stranded-pr5", None, ["fanout-00000001"])])
        # carried: the finding comes back out, is still waiting, and joins the carried bug again
        again, _ = self.sweep([], previous={"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": bugs},
                              pr_heads=lambda br: [self.pr])
        self.assertEqual([(b["key"], b["status"], [w["key"] for w in b.get("waiting", [])]) for b in again],
                         [("stranded-pr5", "open", ["fanout-00000001"])])

    def test_once_the_commits_land_the_finding_is_judged_and_the_stranded_bug_is_gone(self):
        later = self.after_the_merge()
        bugs, _ = self.sweep([later], pr_heads=lambda br: [self.pr])
        self.sha = self.commit("b.py", "def f():\n    return 2\n", msg="after the merge (#6)")   # #6, squashed
        second = {"number": 6, "headRefOid": self.late, "mergeCommit": {"oid": self.sha}}
        again, _ = self.sweep([], previous={"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": bugs},
                              pr_heads=lambda br: [second, self.pr])
        self.assertEqual({b["key"]: b["status"] for b in again},
                         {"fanout-00000001": "open", "stranded-local-feat-x": "gone"})

    def test_a_commit_after_the_merged_head_whose_patch_main_has_landed(self):
        later = self.after_the_merge()
        self.sha = self.commit("b.py", "def f():\n    return 2\n", msg="picked over")   # same patch, new commit
        bugs, _ = self.sweep([later], pr_heads=lambda br: [self.pr])
        self.assertEqual([(b["key"], b["status"]) for b in bugs], [("fanout-00000001", "open")])   # judged

    def test_a_pr_merged_after_the_pinned_sha_has_not_landed(self):
        self.sha = self.git("rev-parse", "HEAD~1")
        self.assertEqual(self.lands(lambda br: [self.pr]), ["unmerged"])

    def test_a_finished_branch_lands_with_no_change_commit(self):
        # reviewed on top of the tip the PR merged at; the diff never got its own commit on the branch
        at_tip = self.found | {"commit": self.head}
        self.assertEqual(self.lands(lambda br: [], found=at_tip), ["unmerged"])
        self.assertEqual(self.lands(lambda br: [self.pr], found=at_tip), ["open"])

    def test_gh_unavailable_falls_back_to_ancestry_and_says_so(self):
        failures = {}
        self.assertEqual(self.lands(lambda br: None, failures=failures), ["unmerged"])
        self.assertIn("gh couldn't list merged PRs for 1 branch(es) (feat/x)", failures["landed"])

    def test_the_default_lookup_is_merged_pr_heads(self):
        self.assertEqual(self.lands(None), ["unmerged"])
        self.assertEqual(self.heads_asked, ["feat/x"])   # the setUp stub, never the real gh


class AgentRunTest(_Repo):
    def test_one_candidate_per_error_key_counting_its_runs(self):
        events = [_run_error("run-aaaa"), _run_error("run-aaaa", ts="2026-10-04T01:00:00Z"),
                  _run_error("run-bbbb", tool="get_cohort_qc", desc="cohort QC rejects a set uid"),
                  _row("agent_run_finding", {"tool": "set_gate"})]                     # no key: skipped
        cands = {c["key"]: c for c in self.b.candidates(events, since="2026-10-01")}
        self.assertEqual(sorted(cands), ["run-aaaa", "run-bbbb"])
        a = cands["run-aaaa"]
        self.assertEqual((a["kind"], a["runs"], a["last_seen"], a["branch"]), ("agent_run", 2, "2026-10-04T01:00:00Z", None))
        self.assertEqual(a["desc"], "`create_chain` failed: 400 Bad Request: unknown step")
        self.assertEqual(cands["run-bbbb"]["desc"], "cohort QC rejects a set uid")

    def test_an_error_without_a_file_is_open_without_the_judge_and_one_with_a_file_is_judged(self):
        events = [_run_error("run-aaaa"), _run_error("run-cccc", tool="set_gate", file="a.py", line=30)]
        bugs, _ = self.sweep(events)
        self.assertEqual({b["key"]: b["status"] for b in bugs}, {"run-aaaa": "open", "run-cccc": "open"})
        self.assertEqual(len(self.prompts), 1)
        self.assertIn("FINDING run-cccc (agent run, a.py:30", self.prompts[0])
        self.assertNotIn("run-aaaa", self.prompts[0])
        self.assertEqual(next(b for b in bugs if b["key"] == "run-aaaa")["opened"], "2026-10-05")

    def test_an_error_on_a_flagged_function_is_not_merged_into_the_finding(self):
        bugs, _ = self.sweep([_finding("fanout-00000001", line=30),
                              _run_error("run-cccc", tool="set_gate", file="a.py", line=30)])
        self.assertEqual(sorted((b["key"], b.get("sources")) for b in bugs),
                         [("fanout-00000001", None), ("run-cccc", None)])

    def test_a_verified_error_without_a_file_goes_back_to_verify_when_its_fix_lands(self):
        # no file means no excerpt judge: verify is the only thing that can call it fixed
        prev, _ = self.sweep([_run_error("run-aaaa")])
        prev = [{**b, "verify": {"verdict": "fix", "date": "2026-10-05"}} for b in prev]
        previous = {"run": {"ts": "2026-10-05T00:00:00Z", "sha": self.sha}, "bugs": prev}
        self.git("commit", "-q", "--allow-empty", "-m", "fix: say why (run-aaaa)")
        self.sha = self.git("rev-parse", "HEAD")
        bugs, _ = self.sweep([], previous=previous)
        self.assertEqual([(b["key"], b["status"], len(b.get("fix_landed") or []), b.get("reverify")) for b in bugs],
                         [("run-aaaa", "open", 1, True)])

    def test_a_carried_error_hit_again_counts_the_runs_instead_of_a_new_bug(self):
        prev, _ = self.sweep([_run_error("run-aaaa")])
        previous = {"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": prev}
        bugs, _ = self.sweep([_run_error("run-aaaa", ts="2026-10-11T00:00:00Z"),
                              _run_error("run-aaaa", ts="2026-10-12T00:00:00Z")], previous=previous)
        self.assertEqual([(b["key"], b["status"], b["runs"], b["last_seen"]) for b in bugs],
                         [("run-aaaa", "open", 3, "2026-10-12T00:00:00Z")])

    def test_a_wont_fix_error_stays_closed_and_a_fixed_one_that_returns_is_new(self):
        prev, _ = self.sweep([_run_error("run-aaaa"), _run_error("run-bbbb"), _run_error("run-cccc")])
        closed = {"run-aaaa": "wont_fix", "run-bbbb": "gone", "run-cccc": "dismissed"}
        prev = [{**b, "status": closed[b["key"]]} for b in prev]
        again = [_run_error(k, ts="2026-10-11T00:00:00Z") for k in closed]
        bugs, _ = self.sweep(again, previous={"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": prev})
        got = {b["key"]: (b["status"], b.get("muted", False), b["runs"]) for b in bugs}
        self.assertEqual(got, {"run-aaaa": ("wont_fix", True, 2), "run-bbbb": ("open", False, 1),
                               "run-cccc": ("open", False, 1)})
        bugs, _ = self.sweep([], previous={"run": {"ts": "2026-10-12T00:00:00Z"}, "bugs": bugs})
        self.assertEqual([(b["key"], b["status"]) for b in bugs],
                         [("run-bbbb", "open"), ("run-cccc", "open"), ("run-aaaa", "wont_fix")])


    def _repeat(self, runs, ts, error="HTTP 400: Invalid chain name 'a + b'"):
        return _run_error("rep-aaaa", ts=ts, kind="repeat", runs=runs, error=error, desc=f"agents hit this in {runs} runs: {error}")

    def test_a_repeated_4xx_takes_the_emitters_count_and_latest_message(self):
        events = [self._repeat(2, "2026-10-04T01:00:00Z"),
                  {**self._repeat(4, "2026-10-04T03:00:00Z", error="newer hint"), "commit": "e" * 40},
                  self._repeat(3, "2026-10-04T02:00:00Z")]   # out of order: the count never goes down
        (c,) = self.b.candidates(events, since="2026-10-01")
        self.assertEqual((c["kind"], c["marker"], c["repeat"], c["runs"], c["error"]),
                         ("agent_run", "repeated agent error", True, 4, "HTTP 400: Invalid chain name 'a + b'"))
        self.assertEqual(c["commit"], "d" * 40)   # the first sighting's: briefs say "first at commit"
        bugs, _ = self.sweep(events)
        self.assertEqual([(b["status"], b["runs"]) for b in bugs], [("open", 4)])
        self.assertIn("is the platform failing to guide them?", bugs[0]["why"])
        self.assertEqual(self.prompts, [])   # no file:line: straight to verify, like any agent-run error

    def test_a_dismissed_repeat_stays_muted_until_its_count_doubles(self):
        prev, _ = self.sweep([self._repeat(3, "2026-10-04T01:00:00Z")])
        prev = [{**b, "status": "dismissed", "verify": {"verdict": "dismiss", "effect": "the 400 names a passing name"}}
                for b in prev]
        bugs, _ = self.sweep([self._repeat(5, "2026-10-11T00:00:00Z")],
                             previous={"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": prev})
        self.assertEqual([(b["status"], b.get("muted"), b["runs"], b["closed_runs"]) for b in bugs],
                         [("dismissed", True, 5, 3)])
        self.assertEqual(bugs[0]["why"], "dismissed at 3 run(s); re-opens at 6")
        quiet, _ = self.sweep([], previous={"run": {"ts": "2026-10-12T00:00:00Z"}, "bugs": bugs})   # not hit: still muted
        self.assertEqual([(b["status"], b["closed_runs"]) for b in quiet], [("dismissed", 3)])
        bugs, _ = self.sweep([self._repeat(6, "2026-10-18T00:00:00Z")],
                             previous={"run": {"ts": "2026-10-12T00:00:00Z"}, "bugs": quiet})
        (b,) = bugs
        self.assertEqual((b["status"], b["runs"], b.get("muted"), "verify" in b, "closed_runs" in b),
                         ("open", 6, None, False, False))
        self.assertEqual(b["why"], "dismissed at 3 run(s), hit in 6 now (dismissed as: the 400 names a passing name)")

    def test_verify_keeps_a_repeat_out_of_a_runs_group(self):
        spec = importlib.util.spec_from_file_location("verify", _REPO / "scripts" / "judge" / "verify.py")
        verify = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(verify)
        common = {"kind": "agent_run", "commit": "d" * 40, "status": "open", "desc": "d"}
        groups = verify.groups([{**common, "key": "run-a"}, {**common, "key": "run-b"},
                                {**common, "key": "rep-c", "repeat": True}])
        self.assertEqual(sorted(sorted(b["key"] for b in g) for g in groups), [["rep-c"], ["run-a", "run-b"]])

    def test_a_plain_dismissed_error_is_still_not_carried(self):
        prev, _ = self.sweep([_run_error("run-aaaa")])
        bugs, _ = self.sweep([], previous={"run": {"ts": "2026-10-05T00:00:00Z"},
                                           "bugs": [{**b, "status": "dismissed"} for b in prev]})
        self.assertEqual(bugs, [])


class RenderTest(unittest.TestCase):
    def test_a_local_stranded_bug_lists_the_findings_waiting_on_it(self):
        spec = importlib.util.spec_from_file_location("record", _REPO / "scripts" / "judge" / "record.py")
        record = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(record)
        md = "\n".join(record._render_bugs([{"id": "B1", "key": "stranded-local-feat-x", "kind": "stranded", "local": True,
                                             "status": "open", "pr": 5, "branch": "feat/x", "commits": ["c" * 40],
                                             "desc": "d", "why": "w", "first_seen": "2026-10-05",
                                             "waiting": [{"key": "fanout-1", "file": "a.py", "line": 2, "desc": "wd"}]}]))
        self.assertIn("### B1 · open · stranded locally · PR #5 `feat/x` · `stranded-local-feat-x`", md)
        self.assertIn("**Waiting on them** (`fanout-1`, `a.py:2`): wd", md)

    def test_unjudged_bugs_render_apart_and_stranded_ones_name_their_pr(self):
        spec = importlib.util.spec_from_file_location("record", _REPO / "scripts" / "judge" / "record.py")
        record = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(record)
        common = {"desc": "d", "first_seen": "2026-10-05", "marker": "confirmed"}
        md = "\n".join(record._render_bugs([
            {**common, "id": "B1", "key": "stranded-pr7", "kind": "stranded", "pr": 7, "branch": "feat/x",
             "file": "", "line": 0, "status": "open", "why": "w"},
            {**common, "id": "B2", "key": "fanout-1", "file": "a.py", "line": 2, "status": "unjudged",
             "why": "waiting for the judge (over the per-pass cap)"}]))
        self.assertIn("### B1 · open · stranded · PR #7 `feat/x` · `stranded-pr7`", md)
        self.assertNotIn("### B2", md)
        self.assertIn("### Waiting for the judge\n\n- B2 · `a.py:2` · `fanout-1` — waiting for the judge", md)
        self.assertIn("1 open · 1 unjudged", md)

    def test_an_agent_run_error_names_its_tool_and_runs_and_closed_ones_are_one_line(self):
        spec = importlib.util.spec_from_file_location("record", _REPO / "scripts" / "judge" / "record.py")
        record = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(record)
        common = {"kind": "agent_run", "marker": "agent run", "tool": "create_chain", "file": None, "line": None,
                  "desc": "`create_chain` failed: 400", "first_seen": "2026-10-05", "runs": 3,
                  "logged": "2026-10-04T09:38:43Z", "last_seen": "2026-10-12T00:00:00Z", "why": "w"}
        md = "\n".join(record._render_bugs([{**common, "id": "B1", "key": "run-aaaa", "status": "open"},
                                            {**common, "id": "B2", "key": "run-bbbb", "status": "wont_fix",
                                             "muted": True}]))
        self.assertIn("### B1 · open · `agent run · create_chain` · `run-aaaa`", md)
        # both dates are run dates: the pass that listed it (`first_seen`) came after the first run
        self.assertIn("**Error** (`create_chain`, hit in 3 run(s), first hit 2026-10-04, last 2026-10-12)", md)
        self.assertNotIn("### B2", md)
        self.assertIn("- B2 · wont fix · `agent run · create_chain` · `run-bbbb` — hit in 3 run(s), last 2026-10-12", md)
        md = "\n".join(record._render_bugs([{**common, "id": "B1", "key": "rep-aaaa", "status": "open", "repeat": True,
                                             "marker": "repeated agent error"}]))
        self.assertIn("### B1 · open · `repeated agent error · create_chain` · `rep-aaaa`", md)
        self.assertIn("**Repeated error** (`create_chain`, hit in 3 run(s)", md)


class EnclosingTest(unittest.TestCase):
    def setUp(self):
        spec = importlib.util.spec_from_file_location("enclosing", _REPO / "scripts" / "judge" / "enclosing.py")
        self.e = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(self.e)

    def test_python(self):
        self.assertEqual(self.e.enclosing(_PY_SRC, 10, "m.py"), ("target", 8, 12))
        self.assertEqual(self.e.enclosing(_PY_SRC, 1, "m.py"), None)
        self.assertEqual(self.e.find(_PY_SRC, "helper", "m.py"), (4, 5))

    def test_julia(self):
        src = "module M\n\nfunction f(x)\n    if x\n        1\n    end\nend\n\ng(x) = x + 1\nend\n"
        self.assertEqual(self.e.enclosing(src, 5, "a.jl"), ("f", 3, 7))
        self.assertEqual(self.e.enclosing(src, 9, "a.jl"), ("g", 9, 9))

    def test_braces_ignore_strings_comments_and_control_flow(self):
        src = ("export function outer(a: number) {\n  if (a) {\n    const s = '}'  // }\n  }\n"
               "  return a\n}\nconst arrow = (x) => {\n  return x\n}\n")
        self.assertEqual(self.e.enclosing(src, 3, "u.ts"), ("outer", 1, 6))
        self.assertEqual(self.e.enclosing(src, 8, "u.ts"), ("arrow", 7, 9))

    def test_carry_line_through_a_diff(self):
        from cecelia.effectiveness.git_context import parse_diff
        diff = ("diff --git a/f b/f\n--- a/f\n+++ b/f\n@@ -2,0 +3,4 @@\n+a\n+b\n+c\n+d\n"
                "@@ -10,2 +14,1 @@ ctx\n-    the old ten\n-eleven\n+the new\n@@ -30 +32,0 @@\n-gone\n")
        hunks = parse_diff(diff)[0].hunks
        self.assertEqual(self.e.carry_line(hunks, 1), 1)      # above every hunk
        self.assertEqual(self.e.carry_line(hunks, 2), 2)      # the insertion is after it
        self.assertEqual(self.e.carry_line(hunks, 5), 9)      # after the 4-line insertion
        self.assertEqual(self.e.carry_line(hunks, 20), 23)    # +4, then 2 lines became 1
        self.assertEqual(self.e.carry_line(hunks, 11), 14)    # rewritten, its text nowhere: what replaced it
        self.assertEqual(self.e.carry_line(hunks, 30), 33)    # deleted, nothing replaced it: where it was
        self.assertEqual(self.e.carry_line(hunks, 40), 42)
        now = ["x"] * 30
        now[29] = "  the old ten"                             # rewritten here, re-indented: found by text
        self.assertEqual(self.e.carry_line(hunks, 10, now), 30)
        self.assertEqual(self.e.carry_line([], 7), 7)

    def test_no_language_no_function(self):
        self.assertIsNone(self.e.enclosing("a\nb\n", 1, "README.md"))


class OwnerAnswerTest(unittest.TestCase):
    def test_a_wont_fix_answer_lands_on_the_bug(self):
        spec = importlib.util.spec_from_file_location("review", _REPO / "scripts" / "judge" / "review.py")
        review = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(review)
        record = {"date": "2026-10-05", "findings": [], "proposals": [],
                  "bugs": [{"id": "B1", "status": "open"}], "queue": [{"kind": "bug", "ref": "B1"}]}
        rows = [{"record": "2026-10-05", "event": "bug_status", "ref": "B1", "value": "wont_fix"}]
        self.assertEqual(review.apply_reviews(record, rows)["bugs"][0]["status"], "wont_fix")
        self.assertEqual(review.pending(record, rows), [])
        self.assertEqual(review.describe({**record, "bugs": [{
            "id": "B1", "key": "fanout-1", "status": "open", "file": "a.py", "line": 2, "desc": "d", "why": "w"}]},
            {"kind": "bug", "ref": "B1"}, use_colour=False)[0], "  open  a.py:2  ? · fanout-1")

    def test_an_answer_to_an_older_record_given_after_the_pass_started_lands_on_the_same_key(self):
        spec = importlib.util.spec_from_file_location("review", _REPO / "scripts" / "judge" / "review.py")
        review = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(review)
        older = {"date": "2026-09-28", "run": {"ts": "2026-09-28T02:00:00Z"},
                 "bugs": [{"id": "B4", "key": "fanout-1", "status": "open"}, {"id": "B5", "key": "fanout-2", "status": "open"}]}
        prev = {"date": "2026-10-05", "run": {"ts": "2026-10-05T02:00:00Z"},
                "bugs": [{"id": "B1", "key": "fanout-1", "status": "open"}, {"id": "B2", "key": "fanout-2", "status": "open"}]}
        rows = [  # the owner was still on the older record when the 10-05 pass ran
            {"record": "2026-09-28", "event": "bug_status", "ref": "B4", "value": "wont_fix", "ts": "2026-10-05T03:00:00Z"},
            {"record": "2026-09-28", "event": "bug_work", "ref": "B4", "value": "fix_session", "ts": "2026-10-05T03:01:00Z"},
            {"record": "2026-09-28", "event": "bug_status", "ref": "B5", "value": "wont_fix", "ts": "2026-10-04T00:00:00Z"},
            {"record": "2026-10-05", "event": "bug_status", "ref": "B2", "value": "open", "ts": "2026-10-06T00:00:00Z"}]
        bugs = review.apply_reviews(prev, rows, older=[older])["bugs"]
        self.assertEqual([(b["status"], b.get("fix_session")) for b in bugs],
                         [("wont_fix", "2026-10-05T03:01:00Z"), ("open", None)])   # B5's came before: already applied
        self.assertEqual(review.apply_reviews(prev, rows)["bugs"][0]["status"], "open")   # without `older`: lost
        late = rows + [{"record": "2026-10-05", "event": "bug_status", "ref": "B1", "value": "open", "ts": "2026-10-05T04:00:00Z"}]
        self.assertEqual(review.apply_reviews(prev, late, older=[older])["bugs"][0]["status"], "open")   # the latest wins
        # judge-review doesn't offer it again either
        queued = {**prev, "queue": [{"kind": "bug", "ref": "B1"}]}
        self.assertEqual([(i["kind"], i["ref"]) for i in review.pending(queued, rows, older=[older])], [("work", "B2")])
        self.assertEqual(len(review.pending(queued, rows)), 2)

    def test_a_late_answer_to_a_bug_the_newer_pass_merged_reaches_its_lead(self):
        spec = importlib.util.spec_from_file_location("review", _REPO / "scripts" / "judge" / "review.py")
        review = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(review)
        older = {"date": "2026-09-28", "run": {"ts": "2026-09-28T02:00:00Z"},
                 "bugs": [{"id": "B4", "key": "K1", "status": "open"}, {"id": "B5", "key": "K2", "status": "open"}]}
        # the 10-05 pass folded K2 into K1's lead: K2 is only in `sources` now
        prev = {"date": "2026-10-05", "run": {"ts": "2026-10-05T02:00:00Z"},
                "bugs": [{"id": "B1", "key": "K1", "sources": ["K1", "K2"], "status": "open"}],
                "queue": [{"kind": "bug", "ref": "B1"}]}
        rows = [{"record": "2026-09-28", "event": "bug_status", "ref": "B5", "value": "open",
                 "note": "keep it, it bites", "ts": "2026-10-05T03:00:00Z"}]
        b = review.apply_reviews(prev, rows, older=[older])["bugs"][0]
        self.assertEqual((b.get("owner_decision"), b.get("owner_answer")), ("open", "keep it, it bites"))
        self.assertEqual(review.pending(prev, rows, older=[older]), [])   # not asked again
        # and the other way round: an answer to an older merged lead reaches a member that stands alone now
        merged_older = {**older, "bugs": [{"id": "B4", "key": "K1", "sources": ["K1", "K2"], "status": "open"}]}
        split = {**prev, "bugs": [{"id": "B2", "key": "K2", "status": "open"}], "queue": []}
        won = [{"record": "2026-09-28", "event": "bug_status", "ref": "B4", "value": "wont_fix", "ts": "2026-10-05T03:00:00Z"}]
        self.assertEqual(review.apply_reviews(split, won, older=[merged_older])["bugs"][0]["status"], "wont_fix")



class MainLimitTest(unittest.TestCase):
    """`pixi run judge-bugs` on the usage limit: one line with the reset time, exit 75 — no traceback."""

    def test_a_usage_limit_is_one_line_and_exit_75(self):
        b = _load_bugs()

        def limited(*a, **k):
            raise b._judge.RateLimited("You've hit your session limit · resets 1:40am (Australia/Sydney)")
        review = mock.Mock(applied_pass_records=lambda before: [])
        err = io.StringIO()
        with mock.patch.object(b, "sweep", limited), mock.patch.object(b, "read_events", return_value=[]), \
                mock.patch.object(b, "git_output", return_value="abc"), \
                mock.patch.object(b, "_load_sibling", return_value=review), contextlib.redirect_stderr(err):
            code = b.main(["--date", "2026-10-06"])
        self.assertEqual(code, 75)
        self.assertRegex(err.getvalue(), r"^judge-bugs: usage limit — lifts \S+: You've hit your session limit")
        self.assertNotIn("Traceback", err.getvalue())


if __name__ == "__main__":
    unittest.main()
