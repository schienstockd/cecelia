"""Tests for `scripts/judge/bugs.py` — how a finding was answered, and commits a merge never took.

Design: docs/ai-assist/WEEKLY_JUDGE.md. The code is a throwaway git repo. Nothing spawns `claude` or `gh`.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import pathlib
import subprocess
import tempfile
import unittest

from cecelia.tests.test_judge_issues import load_judge


def _row(event, payload, *, ts="2026-10-01T00:00:00Z", branch=None):
    return {"event": event, "ts": ts, "branch": branch, "commit": "c" * 40, "payload": payload}


class TagTest(unittest.TestCase):
    def setUp(self):
        self.b = load_judge("bugs")

    def test_a_tag_counts_on_its_own_branch_only(self):   # a slug carries no branch
        found = {"slug": "fanout-00000001", "file": "a.py", "line": 2, "marker": "confirmed"}
        resolved = self.b.branch_resolutions([_row("fanout_audit_finding_resolved", {
            "slug": "fanout-00000001", "outcome": "fixed_pre_commit"}, branch="one")])
        self.assertEqual(self.b.tag(resolved, _row("fanout_audit_finding", found, branch="one"))["outcome"], "fixed_pre_commit")
        self.assertEqual(self.b.tag(resolved, _row("fanout_audit_finding", found, branch="two")), {})

    def test_only_a_reproduced_findings_issue_is_named(self):
        rows = [_row("result_review_finding", {"slug": "result-00000001", "file": "a.py", "line": 2, "marker": "reproduced"}),
                _row("fanout_audit_finding", {"slug": "fanout-00000002", "file": "a.py", "line": 2, "marker": "confirmed"}),
                _row("result_review_finding_resolved", {"slug": "result-00000001", "outcome": "filed", "reason": "#7"}),
                _row("fanout_audit_finding_resolved", {"slug": "fanout-00000002", "outcome": "filed", "reason": "#8"})]
        self.assertEqual(self.b.reproduced_issues(rows), {7})


class _Repo(unittest.TestCase):
    def setUp(self):
        self.b = load_judge("bugs")
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.repo = pathlib.Path(tmp.name)
        self.git("init", "-q", "-b", "main")
        self.sha = self.commit("a.py", "".join(f"line {i}\n" for i in range(1, 61)))

    def git(self, *args):
        return subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@t", *args], cwd=self.repo,
                              capture_output=True, text=True, check=True, encoding="utf-8").stdout.strip()

    def commit(self, path, text, msg="c"):
        (self.repo / path).write_text(text, encoding="utf-8")
        self.git("add", path)
        self.git("commit", "-q", "-m", msg)
        return self.git("rev-parse", "HEAD")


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

    def stranded(self, oid=None, local=False):
        return self.b.stranded_commits("feat/x", oid or self.head_oid, self.sha, self.repo, local=local)

    def test_a_commit_pushed_after_the_merge_is_stranded_until_it_lands(self):
        self.assertEqual((self.stranded(), self.stranded(local=True)), ([self.late], []))
        self.git("cherry-pick", self.late)   # a new SHA, the same patch
        self.sha = self.git("rev-parse", "HEAD")
        self.assertEqual(self.stranded(), [])

    def test_a_commit_never_pushed_is_stranded_locally_until_its_branch_is_deleted(self):
        self.git("update-ref", "refs/remotes/origin/feat/x", self.head_oid)
        self.assertEqual((self.stranded(), self.stranded(local=True)), ([], [self.late]))
        self.git("branch", "-q", "-D", "feat/x")
        self.assertEqual(self.stranded(local=True), [])

    def test_nothing_after_the_merge_an_unknown_head_or_a_deleted_branch_is_not_stranded(self):
        self.assertEqual((self.stranded(self.late), self.stranded("f" * 40)), ([], []))
        self.git("update-ref", "-d", "refs/remotes/origin/feat/x")
        self.assertEqual(self.stranded(), [])


if __name__ == "__main__":
    unittest.main()
