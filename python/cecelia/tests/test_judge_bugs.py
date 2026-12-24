"""Tests for `scripts/judge/bugs.py` — what a pass carries, takes in, and finds stranded.

Design: docs/ai-assist/WEEKLY_JUDGE.md. The code is a throwaway
git repo and the merged-PR list is injected. Nothing spawns `claude` or `gh`.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import importlib.util
import pathlib
import subprocess
import tempfile
import unittest

_REPO = pathlib.Path(__file__).resolve().parents[3]
_BUGS_PATH = _REPO / "scripts" / "judge" / "bugs.py"


def _load_bugs():
    spec = importlib.util.spec_from_file_location("bugs", _BUGS_PATH)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _row(event, payload, *, ts="2026-10-01T00:00:00Z", branch=None):
    return {"event": event, "ts": ts, "branch": branch, "commit": "c" * 40, "payload": payload}


def _issue(n, ts="2026-10-05T00:00:00Z", **kw):
    """An `agent_found_issue` row, as `agent_found.intake` logs it."""
    return {"event": "agent_found_issue", "ts": ts, "branch": None, "commit": None,
            "payload": {"key": f"issue-{n}", "number": n, "file": "a.py", "line": 1, "desc": "wrong", **kw}}


def _bug(key, status="open", **kw):
    return {"id": "B1", "key": key, "status": status, "file": "a.py", "line": 2, "desc": "d", "why": "w",
            "first_seen": "2026-10-01", "opened": "2026-10-01", **kw}


def _record_module():
    spec = importlib.util.spec_from_file_location("record", _REPO / "scripts" / "judge" / "record.py")
    record = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(record)
    return record


class _Repo(unittest.TestCase):
    def setUp(self):
        self.b = _load_bugs()
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.repo = pathlib.Path(tmp.name)
        self.git("init", "-q", "-b", "main")
        self.sha = self.commit("a.py", "".join(f"line {i}\n" for i in range(1, 61)))

    def git(self, *args):
        return subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@t", *args], cwd=self.repo,
                              capture_output=True, text=True, check=True, encoding="utf-8").stdout.strip()

    def carry(self, events=(), previous=None, prs=(), taken=()):
        return self.b.carry(events, date="2026-10-05", sha=self.sha, previous=previous, taken=taken,
                            merged_prs=lambda since: list(prs), repo=self.repo)

    def commit(self, path, text, msg="c"):
        (self.repo / path).write_text(text, encoding="utf-8")
        self.git("add", path)
        self.git("commit", "-q", "-m", msg)
        return self.git("rev-parse", "HEAD")


class CarryTest(_Repo):
    def test_open_bugs_are_carried_and_ended_ones_dropped(self):
        old = [_bug(f"k-{s}", s) for s in self.b._record.BUG_STATUSES]
        self.assertEqual([(b["id"], b["key"], b["opened"]) for b in self.carry(previous={"run": {}, "bugs": old})],
                         [("B1", "k-open", "2026-10-01")])

    def test_no_reviewer_or_agent_run_row_becomes_a_bug(self):
        # answered at the commit, or filed as an issue by the intake
        rows = [_row(e, {"slug": f"s-{i}", "key": f"s-{i}", "file": "a.py", "line": 1, "marker": m, "desc": "d"},
                     ts="2026-10-05T00:00:00Z")
                for i, (e, m) in enumerate((("fanout_audit_finding", "confirmed"), ("fanout_audit_advisory", "plausible"),
                                            ("result_review_finding", "reproduced"), ("test_value_finding", "untested"),
                                            ("convention_check_finding", "should reuse"), ("agent_run_finding", None),
                                            ("result_review_test_edited", None)))]
        self.assertEqual(self.carry(rows), [])

    def test_an_issue_taken_in_is_an_open_bug_once(self):
        previous = {"run": {"ts": "2026-10-04T00:00:00Z"}, "bugs": [_bug("issue-7"), _bug("issue-8", "gone")]}
        # 7 is carried, 8 ended since it was logged, 9 was logged but its record was never written
        bugs = self.carry([_issue(7), _issue(8), _issue(9), _issue(5, ts="2026-10-01T00:00:00Z")], previous)
        self.assertEqual([(b["key"], b["status"], b["opened"]) for b in bugs],
                         [("issue-7", "open", "2026-10-01"), ("issue-9", "open", "2026-10-05")])
        self.assertEqual(bugs[1]["issue"], {"number": 9, "state": "open", "labels": ["agent-found"]})
        # taken this pass, though its bug had ended: its issue was reopened
        self.assertIn("issue-8", {b["key"] for b in self.carry([_issue(8)], previous, taken=[_issue(8)])})

    def test_the_issue_a_reproduced_finding_was_filed_as_stays_the_owners_to_close(self):
        repro = _row("result_review_finding", {"slug": "result-00000001", "file": "a.py", "line": 2, "marker": "reproduced"})
        other = _row("fanout_audit_finding", {"slug": "fanout-00000002", "file": "a.py", "line": 2, "marker": "confirmed"})
        filed = _row("result_review_finding_resolved", {"slug": "result-00000001", "outcome": "filed", "reason": "#7"})
        lesser = _row("fanout_audit_finding_resolved", {"slug": "fanout-00000002", "outcome": "filed", "reason": "#8"})
        def owned(events, previous=None):
            bugs = self.carry(events, previous)
            return bugs, {b["key"]: b.get("owner_only") for b in bugs}
        early, marks = owned([repro, other, lesser, _issue(7), _issue(8)])
        self.assertEqual(marks, {"issue-7": None, "issue-8": None})
        # taken in before the commit logged the tag: the next pass marks the bug it carries
        previous = {"run": {"ts": "2026-10-06T00:00:00Z"}, "bugs": early}
        self.assertEqual(owned([repro, other, lesser, filed], previous)[1], {"issue-7": True, "issue-8": None})

    def test_a_repeated_errors_run_count_is_the_logs_newest(self):
        row = _row("agent_run_finding", {"key": "rep-1", "kind": "repeat", "runs": 5}, ts="2026-10-03T00:00:00Z")
        previous = {"run": {}, "bugs": [_bug("issue-7", log_key="rep-1", repeat=True, runs=2), _bug("issue-8", runs=2)]}
        self.assertEqual([b["runs"] for b in self.carry([row], previous)], [5, 2])

    def test_a_fix_session_is_carried_one_pass(self):
        def kept(at):
            previous = {"run": {"ts": "2026-10-04T00:00:00Z"}, "bugs": [_bug("k", fix_session=at)]}
            return "fix_session" in self.carry(previous=previous)[0]
        self.assertTrue(kept("2026-10-04T10:00:00Z"))
        self.assertFalse(kept("2026-10-03T10:00:00Z"))

    def test_what_counts_as_a_finding_about_code(self):
        rows = [("fanout_audit_finding", "confirmed", True), ("fanout_audit_advisory", "plausible", True),
                ("result_review_finding", "reproduced", True), ("result_review_advisory", "inferred", True),
                ("result_review_advisory", "display", False), ("convention_check_finding", "should reuse", True),
                ("convention_check_finding", "wrong home", False), ("test_value_finding", "untested", True),
                ("test_value_finding", "passes on base", False), ("plan_review_finding", "wrong claim", False)]
        for event, marker, want in rows:
            with self.subTest(event=event, marker=marker):
                self.assertIs(self.b.checks_code(_row(event, {"marker": marker})), want)


class LandedTest(_Repo):
    """A commit since the last pass naming a carried bug's key: `fix_landed`, git only, no verdict."""

    def setUp(self):
        super().setUp()
        self.git("commit", "-q", "--allow-empty", "-m", "early: names fanout-00000001 before the last pass")
        self.sha = self.git("rev-parse", "HEAD")
        self.first = [_bug("fanout-00000001"), _bug("fanout-00000002", line=40)]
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
        bugs = self.carry(previous=self.previous)
        by = {b["key"]: b for b in bugs}
        self.assertEqual(by["fanout-00000001"]["fix_landed"],
                         [{"commit": self.fix, "subject": "fix: the thing (fanout-00000001)", "pr": 12}])
        self.assertEqual(by["fanout-00000002"]["fix_landed"],
                         [{"commit": self.squash, "subject": "fix: the other (fanout-00000002) (#13)", "pr": 13}])
        self.assertEqual({(b["status"], b.get("reverify")) for b in bugs}, {("open", None)})   # evidence, not a verdict

    def test_a_verdict_from_before_the_fix_goes_back_to_verify_until_it_answers(self):
        self.previous["bugs"] = [{**b, "verify": {"verdict": "fix", "date": "2026-10-05"}} for b in self.first]
        bugs = self.carry(previous=self.previous)
        self.assertEqual([(b["status"], b["verify"]["verdict"], b.get("reverify")) for b in bugs],
                         [("open", "fix", True), ("open", "fix", True)])
        md = "\n".join(_record_module()._render_bugs(bugs))
        self.assertIn("**Verified** (fix, 2026-10-05, before the fix landed; *re-check due*)", md)
        # verify didn't reach them (its cap): the next pass, with no new commit, still re-checks them
        later = {"run": {"ts": "2026-10-12T00:00:00Z", "sha": self.sha}, "bugs": bugs}
        again = self.carry(previous=later)
        self.assertEqual([(len(b["fix_landed"]), b.get("reverify")) for b in again], [(1, True), (1, True)])
        # verified since (the flag gone): the old evidence isn't carried, nothing to re-check
        done = [{k: v for k, v in b.items() if k != "reverify"} for b in again]
        again = self.carry(previous={**later, "bugs": done})
        self.assertEqual([(b.get("fix_landed"), b.get("reverify")) for b in again], [(None, None), (None, None)])

    def test_a_fix_a_nightly_verify_already_answered_for_is_not_sent_back(self):
        # the nightly top-up verified them after the fix and found them live; the record's sha didn't move
        self.previous["bugs"] = [{**b, "verify": {"verdict": "fix", "date": "2026-10-07", "landed": [self.fix, self.squash]}}
                                 for b in self.first]
        bugs = self.carry(previous=self.previous)
        self.assertEqual([(b["status"], b.get("reverify")) for b in bugs], [("open", None), ("open", None)])

    def test_no_previous_sha_looks_for_nothing_and_old_evidence_is_not_carried(self):
        self.previous["run"].pop("sha")
        bugs = self.carry(previous=self.previous)
        self.assertFalse([b for b in bugs if b.get("fix_landed")])
        stale = [{**b, "fix_landed": [{"commit": "f" * 40, "subject": "old"}]} for b in self.first]
        bugs = self.carry(previous={"run": {"sha": self.sha}, "bugs": stale})
        self.assertFalse([b for b in bugs if b.get("fix_landed")])   # nothing since `sha`: found afresh

    def test_a_commit_naming_a_member_of_a_merged_bug_lands_on_its_lead(self):
        lead = _bug("fanout-0000000a", sources=["fanout-0000000a", "fanout-00000001", "fanout-00000002"])
        bugs = self.carry(previous={**self.previous, "bugs": [lead]})
        self.assertEqual({c["commit"] for c in bugs[0].get("fix_landed") or []}, {self.fix, self.squash})

    def test_since_the_pass_a_commit_naming_a_member_reaches_its_lead(self):
        self.git("update-ref", "refs/remotes/origin/main", "HEAD")
        spec = importlib.util.spec_from_file_location("review", _REPO / "scripts" / "judge" / "review.py")
        rv = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(rv)
        lead = _bug("fanout-0000000a", sources=["fanout-0000000a", "fanout-00000001"])
        got = rv.landed_since_pass({"run": self.previous["run"], "bugs": [lead]}, {"fanout-0000000a"}, self.repo)
        self.assertEqual(got, {"fanout-0000000a": [{"commit": self.fix, "pr": 12,
                                                   "subject": "fix: the thing (fanout-00000001)"}]})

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
        bugs = self.carry(prs=[self.pr])
        self.assertEqual([(b["key"], b["status"], b["commits"]) for b in bugs],
                         [("stranded-pr7", "open", [self.late])])
        self.assertIn("pushed after the merge", bugs[0]["desc"])
        # landed by cherry-pick (a new SHA, the same patch): gone, and not raised again
        self.git("cherry-pick", self.late)
        self.sha = self.git("rev-parse", "HEAD")
        again = self.carry(previous={"run": {"ts": "2026-10-05T00:00:00Z"}, "bugs": bugs},
                           prs=[self.pr])
        self.assertEqual([(b["key"], b["status"]) for b in again], [("stranded-pr7", "gone")])

    def test_a_commit_never_pushed_is_a_local_bug_until_its_branch_is_deleted(self):
        self.git("update-ref", "refs/remotes/origin/feat/x", self.head_oid)
        bugs = self.carry(prs=[self.pr])
        self.assertEqual([(b["key"], b["status"], b["commits"], b["local"]) for b in bugs],
                         [("stranded-local-feat-x", "open", [self.late], True)])
        self.assertIn("never pushed", bugs[0]["desc"])
        self.git("branch", "-q", "-D", "feat/x")
        self.assertEqual([b["status"] for b in self.carry(previous={"run": {}, "bugs": bugs})], ["gone"])

    def test_a_pr_merged_after_the_pinned_sha_is_not_scanned(self):
        self.sha = self.git("rev-parse", "HEAD~1")   # the pass pinned main before #7 merged
        self.assertEqual(self.carry(prs=[self.pr]), [])

    def test_nothing_after_the_merge_or_a_deleted_branch_is_not_stranded(self):
        self.assertEqual(self.carry(prs=[{**self.pr, "headRefOid": self.late}]), [])
        self.git("update-ref", "-d", "refs/remotes/origin/feat/x")
        self.git("branch", "-q", "-D", "feat/x")
        self.assertEqual(self.carry(prs=[self.pr]), [])
        self.assertEqual(self.carry(prs=[{**self.pr, "headRefOid": "f" * 40}]), [])


class RenderTest(unittest.TestCase):
    def test_a_stranded_bug_names_its_pr_and_a_repeated_error_its_runs(self):
        common = {"desc": "d", "first_seen": "2026-10-05", "marker": "confirmed", "status": "open", "why": "w"}
        run = {**common, "kind": "agent_found", "log_key": "rep-aaaa", "tool": "create_chain", "file": None, "line": None, "runs": 3}
        md = "\n".join(_record_module()._render_bugs([
            {**common, "id": "B1", "key": "stranded-pr7", "kind": "stranded", "pr": 7, "branch": "feat/x"},
            {**common, "id": "B2", "key": "stranded-local-feat-x", "kind": "stranded", "local": True, "pr": 5, "branch": "feat/x"},
            {**run, "id": "B3", "key": "issue-9", "repeat": True, "issue": {"number": 9}}]))
        self.assertIn("### B1 · open · stranded · PR #7 `feat/x` · `stranded-pr7`", md)
        self.assertIn("### B2 · open · stranded locally · PR #5 `feat/x` · `stranded-local-feat-x`", md)
        self.assertIn("### B3 · open · `repeated agent error · create_chain` · `issue-9`", md)
        self.assertIn("**Repeated error** (`create_chain`, hit in 3 run(s), issue #9): d", md)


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


if __name__ == "__main__":
    unittest.main()
