"""Tests for `scripts/judge/issues.py` — the judge's GitHub issue mirror.

Design: docs/todo/JUDGE_WORKFLOW_PLAN.md (D7–D11, D14). No test runs `gh`: `Gh` gets a fake runner
that keeps a small GitHub in memory, so a test can forge, edit or close an issue the way a person
would, and then check what the next pass does.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import importlib.util
import io
import json
import pathlib
import unittest
from unittest import mock

from cecelia.tests.test_judge_record import _bug, _Fixture

_REPO = pathlib.Path(__file__).resolve().parents[3]
REPO = "owner/repo"


def _load_issues():
    spec = importlib.util.spec_from_file_location("issues", _REPO / "scripts" / "judge" / "issues.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class FakeGitHub:
    """Issues by number, and every call made. `crash_on` raises on the first call whose args start so."""

    def __init__(self, login="owner"):
        self.login, self.issues, self.calls, self.crash_on = login, {}, [], None

    def add(self, title, *, user="owner", state="open", labels=("judge-bug",)):
        n = len(self.issues) + 1
        self.issues[n] = {"title": title, "user": user, "state": state, "labels": set(labels), "body": "",
                          "locked": False, "comments": [], "reason": None}
        return n

    def __call__(self, args, input):
        self.calls.append((list(args), input))
        if self.crash_on and args[:len(self.crash_on)] == self.crash_on:
            self.crash_on = None
            raise RuntimeError("pass died")
        if args[0] == "api":
            if args[1] == "user":
                return json.dumps({"login": self.login})
            q = dict(kv.split("=") for kv in args[1].split("?")[1].split("&"))
            rows = [{"number": n, "state": i["state"], "title": i["title"], "user": {"login": i["user"]}}
                    for n, i in sorted(self.issues.items())
                    if q["labels"] in i["labels"] and i["user"] == q["creator"]]
            page, per = int(q["page"]), int(q["per_page"])
            return json.dumps(rows[(page - 1) * per:page * per])
        opts = _opts(args)
        if args[:2] == ["label", "create"]:
            return ""
        if args[:2] == ["issue", "create"]:
            n = self.add(opts["--title"][0], user=self.login, labels=opts.get("--label", []))
            self.issues[n]["body"] = input
            return f"https://github.com/{REPO}/issues/{n}\n"
        i = self.issues[int(args[2])]
        if args[1] == "lock":
            i["locked"] = True
        elif args[1] == "pin":
            i["pinned"] = True
        elif args[1] == "edit":
            i["labels"] |= set(opts.get("--add-label", []))
            i["labels"] -= set(opts.get("--remove-label", []))
            i["body"] = input if "--body-file" in args else i["body"]
        elif args[1] == "close":
            i.update(state="closed", reason=opts["--reason"][0])
            i["comments"] += opts.get("--comment", [])
        elif args[1] == "reopen":
            i["state"] = "open"
            i["comments"] += opts.get("--comment", [])
        elif args[1] == "comment":
            i["comments"].append(input)
        return ""

    def writes(self):
        return [a for a, _ in self.calls if a[0] != "api"]


def _opts(args):
    out: dict = {}
    for k, v in zip(args, args[1:]):
        if k.startswith("--"):
            out.setdefault(k, []).append(v)
    return out


def _fix(id_, **over):
    return _bug(id_, verify={"verdict": "fix", "date": "2026-10-05", "effect": "it breaks", "evidence": "a.py:3"}, **over)


class _IssuesFixture(_Fixture):
    def setUp(self):
        super().setUp()
        self.i = _load_issues()
        self.github = FakeGitHub()
        self.slept = []

    def gh(self, dry=False):
        return self.i.Gh(REPO, self.github, dry=dry, sleep=self.slept.append)

    def mirror(self, record, previous=None, dry=False, **kw):
        self.saved = []
        return self.i.mirror(record, gh=self.gh(dry), previous=previous,
                             persist=lambda r: self.saved.append(json.loads(json.dumps(r))), **kw)


class _Flaky:
    """`github` behind a gateway that answers the first `times` calls starting `prefix` with a 502, the
    way `gh` reports one. `lands`: GitHub did the write anyway (the reply was what got lost)."""

    def __init__(self, github, prefix, *, times=1, lands=False, error=None):
        self.github, self.prefix, self.times, self.lands, self.error = github, prefix, times, lands, error

    def __call__(self, args, input):
        if self.times and args[:len(self.prefix)] == self.prefix:
            self.times -= 1
            if self.lands:
                self.github(args, input)
            raise self.i.GhError(f"gh {' '.join(args[:2])} exited 1: " + (self.error or "HTTP 502: 502 Bad Gateway "
                                 "(https://api.github.com/graphql)"))
        return self.github(args, input)


class TransientTest(_IssuesFixture):
    """One GitHub 502 used to stop the whole mirror: the hiccup is GitHub's, not the record's."""

    def flaky(self, prefix, record=None, **kw):
        f = _Flaky(self.github, prefix, **kw)
        f.i = self.i
        record = record or self.build(bugs=[_fix("B1"), _fix("B2"), _fix("B3")])
        return self.i.mirror(record, gh=self.i.Gh(REPO, f, sleep=self.slept.append))

    def test_a_502_on_a_create_that_did_not_land_is_retried_and_the_rest_are_filed(self):
        report = self.flaky(["issue", "create"])
        self.assertEqual(report["filed"], ["fanout-b1", "fanout-b2", "fanout-b3"])
        self.assertEqual(sorted(i["title"].split("]")[0] for i in self.github.issues.values()),
                         ["[fanout-b1", "[fanout-b2", "[fanout-b3"])

    def test_a_502_on_a_create_that_landed_adopts_it_never_files_twice(self):
        record = self.build(bugs=[_fix("B1"), _fix("B2")])
        report = self.flaky(["issue", "create"], record, lands=True)
        self.assertEqual(len(self.github.issues), 2)
        self.assertEqual(report["filed"], ["fanout-b1", "fanout-b2"])
        self.assertEqual(record["bugs"][0]["issue"]["number"], 1)

    def test_an_idempotent_write_is_retried(self):
        self.flaky(["issue", "lock"])
        self.assertTrue(all(i["locked"] for i in self.github.issues.values()))

    def test_a_network_timeout_is_retried_like_a_502(self):
        # 2026-12-15: a TLS handshake timeout on `gh issue lock` stopped the whole mirror
        self.flaky(["issue", "lock"], error='Post "https://api.github.com/graphql": net/http: TLS handshake timeout')
        self.assertTrue(all(i["locked"] for i in self.github.issues.values()))
        for msg in ("read tcp 10.0.0.2:5->1.2.3.4:443: read: connection reset by peer", "unexpected EOF",
                    "dial tcp: lookup api.github.com: i/o timeout", "gh issue edit failed: Command timed out"):
            self.assertTrue(self.i.transient(msg), msg)
        self.assertFalse(self.i.transient("HTTP 422: Validation Failed"))

    def test_the_secondary_rate_limit_waits_a_minute_then_retries(self):
        self.flaky(["issue", "lock"], error="HTTP 403: You have exceeded a secondary rate limit")
        self.assertTrue(all(i["locked"] for i in self.github.issues.values()))
        self.assertIn(self.i.RATE_LIMIT_GAP_S, self.slept)

    def test_a_rate_limited_create_waits_a_minute_too(self):
        # a create is retried by `mirror`, not `Gh`: the same wait
        self.flaky(["issue", "create"], error="HTTP 403: You have exceeded a secondary rate limit")
        self.assertIn(self.i.RATE_LIMIT_GAP_S, self.slept)
        self.assertEqual(self.i.retry_gap("HTTP 502: Bad Gateway"), self.i.RETRY_GAP_S)

    def test_a_502_that_persists_still_fails_the_mirror(self):
        with self.assertRaises(self.i.GhError):
            self.flaky(["issue", "create"], times=99)

    def test_a_non_transient_failure_is_not_retried(self):
        class Refused:
            def __init__(s, github):
                s.github, s.n = github, 0

            def __call__(s, args, input):
                if args[:2] == ["issue", "create"]:
                    s.n += 1
                    raise self.i.GhError("gh issue create exited 1: HTTP 422: Validation Failed")
                return s.github(args, input)
        run = Refused(self.github)
        with self.assertRaises(self.i.GhError):
            self.i.mirror(self.build(bugs=[_fix("B1")]), gh=self.i.Gh(REPO, run, sleep=self.slept.append))
        self.assertEqual(run.n, 1)


class MirrorTest(_IssuesFixture):
    def test_files_fix_and_decide_bugs_only_locked_with_the_body_on_stdin(self):
        record = self.build(bugs=[_fix("B1"), _bug("B2", verify={"verdict": "decide", "date": "x", "question": "q?"}),
                                  _bug("B3", status="unjudged"), _bug("B4", status="parked", verify={"verdict": "guard"}),
                                  _bug("B5", verify={"verdict": "guard"}), _bug("B6")])
        report = self.mirror(record)
        self.assertEqual(report["filed"], ["fanout-b1", "fanout-b2"])
        self.assertEqual({n: (i["title"], sorted(i["labels"]), i["locked"]) for n, i in self.github.issues.items()},
                         {1: ("[fanout-b1] fix: a.py:3", ["fix", "judge-bug"], True),
                          2: ("[fanout-b2] decide: a.py:3", ["decide", "judge-bug"], True)})
        creates = [(a, text) for a, text in self.github.calls if a[:2] == ["issue", "create"]]
        self.assertTrue(all("--body-file" in a and a[a.index("--body-file") + 1] == "-" and text for a, text in creates))
        self.assertFalse(any("desc fanout" in x or "it breaks" in x for a, _ in creates for x in a))   # not in argv
        self.assertEqual(record["bugs"][0]["issue"]["number"], 1)
        self.assertEqual(self.saved[0]["bugs"][0]["issue"], {"status": "pending"})   # intent before the create

    def test_a_perf_or_hygiene_fix_is_not_filed_and_its_old_issue_closes(self):
        tagged = lambda id_, i: _bug(id_, verify={"verdict": "fix", "date": "x", "effect": "slow", "evidence": "a.py:3", "impact": i})  # noqa: E731
        record = self.build(bugs=[tagged("B1", "perf"), tagged("B2", "hygiene"), tagged("B3", "convention"), _fix("B4")])
        self.assertEqual(self.mirror(record)["filed"], ["fanout-b3", "fanout-b4"])
        # B4 re-verified as perf: its issue closes, not planned, and says where it went
        record["bugs"][3]["verify"]["impact"] = "perf"
        report = self.mirror(record)
        self.assertEqual(report["closed"], ["fanout-b4"])
        self.assertEqual(self.github.issues[2]["reason"], "not planned")
        self.assertIn("digest", self.github.issues[2]["comments"][-1])
        # worse again: reopened
        record["bugs"][3]["verify"]["impact"] = "user"
        self.assertEqual(self.mirror(record)["reopened"], ["fanout-b4"])

    def test_a_rerun_files_nothing_twice(self):
        record = self.build(bugs=[_fix("B1")])
        self.mirror(record)
        before = len(self.github.writes())
        report = self.mirror(record)
        self.assertEqual((report["filed"], len(self.github.writes())), ([], before))

    def test_a_forged_issue_with_the_key_is_ignored_and_ours_is_filed(self):
        self.github.add("[fanout-b1] fix: a.py:3", user="stranger")
        record = self.build(bugs=[_fix("B1")])
        self.assertEqual(self.mirror(record)["filed"], ["fanout-b1"])
        self.assertEqual(record["bugs"][0]["issue"]["number"], 2)

    def test_an_owner_edit_is_never_read_and_is_overwritten_when_the_bug_changes(self):
        record = self.build(bugs=[_fix("B1")])
        self.mirror(record)
        self.github.issues[1]["body"] = "edited by hand"
        self.mirror(record)
        self.assertEqual(self.github.issues[1]["body"], "edited by hand")   # unchanged bug: no rewrite
        record["bugs"][0]["verify"]["effect"] = "it breaks worse"
        self.assertEqual(self.mirror(record)["updated"], ["fanout-b1"])
        self.assertIn("it breaks worse", self.github.issues[1]["body"])

    def test_a_crash_between_create_and_record_is_adopted_not_duplicated(self):
        record = self.build(bugs=[_fix("B1")])
        self.github.crash_on = ["issue", "lock"]
        with self.assertRaises(RuntimeError):
            self.mirror(record)
        stored = self.saved[-1]   # what the store holds: the intent, no number
        self.assertEqual(stored["bugs"][0]["issue"], {"status": "pending"})
        report = self.mirror(stored)
        self.assertEqual((report["filed"], len(self.github.issues)), ([], 1))
        self.assertEqual(stored["bugs"][0]["issue"]["number"], 1)

    def test_a_merge_keyword_close_is_reopened_while_the_bug_is_open(self):
        record = self.build(bugs=[_fix("B1")])
        self.mirror(record)
        self.github.issues[1]["state"] = "closed"   # `fixes #1` in a merged PR
        self.assertEqual(self.mirror(record)["reopened"], ["fanout-b1"])
        self.assertEqual(self.github.issues[1]["state"], "open")

    def test_gone_closes_completed_parked_and_dismissed_close_not_planned(self):
        record = self.build(bugs=[_fix("B1"), _fix("B2"), _fix("B3")])
        self.mirror(record)
        later = self.build("2026-10-12", bugs=[
            {**record["bugs"][0], "status": "gone", "why": "the function no longer exists"},
            {**record["bugs"][1], "status": "parked", "verify": {"verdict": "guard", "trigger": "a caller"}},
            {**record["bugs"][2], "status": "dismissed", "verify": {"verdict": "dismiss", "effect": "nothing"}}])
        self.assertEqual(self.mirror(later, previous=record)["closed"], ["fanout-b1", "fanout-b2", "fanout-b3"])
        self.assertEqual([self.github.issues[n]["reason"] for n in (1, 2, 3)], ["completed", "not planned", "not planned"])
        self.assertIn("parked", self.github.issues[2]["labels"])

    def test_a_parked_issue_reopens_without_its_label_once_verified_live_again(self):
        record = self.build(bugs=[_fix("B1")])
        self.mirror(record)
        parked = self.build("2026-10-12", bugs=[{**record["bugs"][0], "status": "parked", "verify": {"verdict": "guard"}}])
        self.mirror(parked, previous=record)
        live = self.build("2026-10-19", bugs=[{**parked["bugs"][0], "status": "open",
                                               "verify": {"verdict": "fix", "effect": "live now"}}])
        self.assertEqual(self.mirror(live, previous=parked)["reopened"], ["fanout-b1"])
        self.assertEqual(sorted(self.github.issues[1]["labels"]), ["fix", "judge-bug"])

    def test_a_wont_fix_bug_no_longer_carried_closes_its_issue(self):
        record = self.build(bugs=[_fix("B1")])
        self.mirror(record)
        record["bugs"][0]["status"] = "wont_fix"   # the owner's answer, applied to that record
        self.assertEqual(self.mirror(self.build("2026-10-12"), previous=record)["closed"], ["fanout-b1"])
        self.assertEqual(self.github.issues[1]["reason"], "not planned")

    def test_an_issue_a_skipped_pass_dropped_is_closed_by_the_next_mirror(self):
        record = self.build(bugs=[_fix("B1"), _fix("B2")])
        self.mirror(record)
        record["bugs"][0]["status"] = "wont_fix"   # answered; the next pass doesn't carry it
        skipped = self.build("2026-10-12", bugs=[record["bugs"][1]])   # that pass never ran the mirror
        report = self.mirror(self.build("2026-10-19", bugs=[record["bugs"][1]]), previous=skipped)
        self.assertEqual((report["closed"], self.github.issues[1]["state"], self.github.issues[2]["state"]),
                         (["fanout-b1"], "closed", "open"))
        self.assertEqual(self.github.issues[1]["comments"], ["No longer tracked by the judge."])
        self.assertEqual(self.mirror(self.build("2026-10-19", bugs=[record["bugs"][1]]))["closed"], [])   # once

    def test_a_dropped_issue_closes_with_the_reason_the_records_still_give(self):
        record = self.build(bugs=[_fix("B1"), _fix("B2"), _fix("B3")])
        self.mirror(record)
        gone = {**record["bugs"][0], "issue": {}, "status": "gone", "why": "fixed in b.py"}   # the mapping lost
        record["bugs"][1]["status"] = "wont_fix"
        lead = {**record["bugs"][2], "sources": ["fanout-b3", "fanout-b9"]}
        self.github.add("[fanout-b9] fix: a.py:4", labels=("judge-bug",))
        self.assertEqual(self.mirror(self.build("2026-10-12", bugs=[gone, lead]), previous=record)["closed"],
                         ["fanout-b1", "fanout-b2", "fanout-b9"])
        self.assertEqual([self.github.issues[n]["comments"][-1] for n in (1, 2, 4)],
                         ["Confirmed gone by the judge: fixed in b.py",
                          "Closed as won't fix in `pixi run judge-review`.",
                          "Merged into the judge's bug `fanout-b3`."])
        self.assertEqual(self.github.issues[3]["state"], "open")

    def test_an_open_bug_waiting_for_verify_keeps_its_issue(self):
        record = self.build(bugs=[_fix("B1")])
        self.mirror(record)
        back = {k: v for k, v in record["bugs"][0].items() if k != "verify"}   # sent back to verify, over its cap
        self.assertEqual(self.mirror(self.build("2026-10-12", bugs=[back]), previous=record)["closed"], [])
        self.assertEqual(self.github.issues[1]["state"], "open")

    def test_a_close_comment_names_who_dismissed_it(self):
        record = self.build(bugs=[_fix("B1"), _fix("B2"), _fix("B3")])
        self.mirror(record)
        later = self.build("2026-10-12", bugs=[
            {**record["bugs"][0], "status": "dismissed", "owner_decision": "dismissed", "owner_answer": "ask @x"},
            {**record["bugs"][1], "status": "dismissed", "verify": {"verdict": "dismiss", "effect": "nothing breaks"}},
            {**record["bugs"][2], "status": "dismissed", "why": "the caller checks it"}])
        self.mirror(later, previous=record)
        self.assertEqual([self.github.issues[n]["comments"][-1] for n in (1, 2, 3)],
                         ["Dismissed by the owner: ask `@x`", "Dismissed by verify: nothing breaks",
                          "Dismissed by the judge: the caller checks it"])

    def test_a_landed_fix_verify_confirmed_closes_as_completed(self):
        record = self.build(bugs=[_fix("B1")])
        self.mirror(record)
        later = self.build("2026-10-12", bugs=[
            {**record["bugs"][0], "status": "dismissed", "fix_landed": [{"commit": "f" * 40, "subject": "fix"}],
             "verify": {"verdict": "dismiss", "effect": "the ribbon takes its drawn colour"}}])
        self.mirror(later, previous=record)
        self.assertEqual((self.github.issues[1]["reason"], self.github.issues[1]["comments"][-1]),
                         ("completed", "Fix confirmed by verify: the ribbon takes its drawn colour"))

    def test_a_repeated_error_verify_found_fixed_closes_as_completed(self):
        record = self.build(bugs=[_fix("B1")])
        self.mirror(record)
        later = self.build("2026-10-12", bugs=[{**record["bugs"][0], "status": "dismissed", "repeat": True,
                                                "verify": {"verdict": "fixed", "effect": "the guidance says it"}}])
        self.mirror(later, previous=record)
        self.assertEqual((self.github.issues[1]["reason"], self.github.issues[1]["comments"][-1]),
                         ("completed", "Fix confirmed by verify: the guidance says it"))

    def test_a_bug_answered_before_its_issue_existed_gets_the_answer_when_filed(self):
        record = self.build(bugs=[_bug("B1", verify={"verdict": "decide", "date": "x"}, owner_decision="open",
                                       owner_answer="keep the guard")])
        self.mirror(record)
        self.assertEqual(self.github.issues[1]["comments"], ["Your answer: keep the guard\n"])
        self.mirror(record)
        self.assertEqual(len(self.github.issues[1]["comments"]), 1)

    def test_a_landed_fix_labels_and_comments_once(self):
        record = self.build(bugs=[_fix("B1")])
        self.mirror(record)
        record["bugs"][0]["fix_landed"] = [{"commit": "c" * 40, "subject": "fix", "pr": 7}]
        self.mirror(record)
        self.mirror(record)
        self.assertIn("fix-landed", self.github.issues[1]["labels"])
        self.assertEqual(len(self.github.issues[1]["comments"]), 1)
        self.assertIn(f"https://github.com/{REPO}/pull/7", self.github.issues[1]["comments"][0])

    def test_a_landed_fix_awaiting_its_recheck_closes_with_the_commits_and_stays_closed(self):
        record = self.build(bugs=[_fix("B1")])
        self.mirror(record)
        later = self.build("2026-10-12", bugs=[{**record["bugs"][0], "reverify": True,
                                                "fix_landed": [{"commit": "c" * 40, "subject": "fix", "pr": 7}]}])
        self.assertEqual(self.mirror(later, previous=record)["closed"], ["fanout-b1"])
        i = self.github.issues[1]
        self.assertEqual((i["state"], i["reason"]), ("closed", "completed"))
        self.assertIn("`cccccccc` (#7)", i["comments"][-1])
        self.assertEqual(len(i["comments"]), 1)   # no second "a commit landed" comment
        report = self.mirror(later, previous=record)   # still waiting for verify: not reopened
        self.assertEqual((report["reopened"], report["closed"], i["state"]), ([], [], "closed"))

    def test_a_landed_fix_verify_finds_still_live_reopens(self):
        record = self.build(bugs=[_fix("B1")])
        self.mirror(record)
        landed = {**record["bugs"][0], "reverify": True, "fix_landed": [{"commit": "c" * 40, "subject": "fix"}]}
        later = self.build("2026-10-12", bugs=[landed])
        self.mirror(later, previous=record)
        checked = {k: v for k, v in later["bugs"][0].items() if k != "reverify"}   # verify answered: still `fix`
        self.assertEqual(self.mirror(self.build("2026-10-19", bugs=[checked]), previous=later)["reopened"], ["fanout-b1"])
        self.assertEqual(self.github.issues[1]["state"], "open")

    def test_a_fix_session_labels_in_progress_and_an_answer_comments_once(self):
        record = self.build(bugs=[_bug("B1", verify={"verdict": "decide", "date": "x", "question": "q?"})])
        self.mirror(record)
        record["bugs"][0].update(owner_decision="open", owner_answer="guard it at the caller, cc @someone",
                                 fix_session="2026-10-06T01:00:00Z")
        self.mirror(record)
        self.mirror(record)
        self.assertEqual(sorted(self.github.issues[1]["labels"]), ["decide", "in-progress", "judge-bug"])
        self.assertEqual(self.github.issues[1]["comments"], ["Your answer: guard it at the caller, cc `@someone`\n"])

    def test_an_answer_that_leaks_is_not_quoted(self):
        record = self.build(bugs=[_bug("B1", verify={"verdict": "decide", "date": "x"})])
        self.mirror(record)
        record["bugs"][0].update(owner_decision="open", owner_answer="it's in jFWePN")
        self.mirror(record, uids=())
        self.i.defuse = lambda text, uids=(): text   # a defuse that missed one: the backstop still holds
        record["bugs"][0]["issue"].pop("answered")
        self.mirror(record, uids={"jFWePN"})
        self.assertEqual(self.github.issues[1]["comments"][1],
                         "Answered in `pixi run judge-review` (the answer isn't shown here).\n")

    def test_an_issue_not_in_the_list_is_missing_and_left_alone(self):
        record = self.build(bugs=[_fix("B1", issue={"number": 9, "state": "open"})])
        report = self.mirror(record)
        self.assertEqual((report["missing"], self.github.writes()), (["fanout-b1"], []))

    def test_over_the_cap_waits_for_the_next_pass(self):
        record = self.build(bugs=[_fix(f"B{i}") for i in range(1, 6)])
        report = self.mirror(record, max_creates=3)
        self.assertEqual((len(report["filed"]), len(report["over_cap"])), (3, 2))
        # every write after the first waits, not only each create (a create is also a lock)
        self.assertEqual(self.slept, [self.i.WRITE_GAP_S] * (len(self.github.writes()) - 1))

    def test_an_over_cap_bug_says_it_isnt_filed_yet(self):
        record = self.build(bugs=[_fix("B1"), _fix("B2")])
        record["run"]["issues"] = self.mirror(record, max_creates=1)
        self.assertEqual(self.i.issue_note(record, record["bugs"][1], REPO),
                         "issue not filed yet: over this pass's cap; the next pass files it")
        self.assertEqual(self.i.issue_note(record, record["bugs"][0], REPO), f"https://github.com/{REPO}/issues/1")

    def test_a_dry_run_reads_but_writes_nothing(self):
        record = self.build(bugs=[_fix("B1")])
        gh = self.gh(dry=True)
        report = self.i.mirror(record, gh=gh, persist=lambda r: self.fail("dry run persisted"))
        self.assertEqual((report["filed"], self.github.writes(), self.github.issues), (["fanout-b1"], [], {}))
        self.assertIn(["issue", "create"], [c[:2] for c, _ in gh.planned])
        self.assertNotIn("issue", record["bugs"][0])


class BodyTest(_IssuesFixture):
    def test_mentions_and_references_are_defused_paths_and_uids_stripped(self):
        text = self.i.defuse("bump @primeuix/themes, see #2 and other/repo#3; `@kept #4` in code; "
                             "/home/dominik/x and C:\\Users\\dominik\\y; image jFWePN", uids={"jFWePN"})
        self.assertEqual(text, "bump `@primeuix/themes`, see `#2` and `other/repo#3`; `@kept #4` in code; "
                               "~/x and ~\\y; image <uid>")
        self.assertEqual(self.i.leaks(text, {"jFWePN"}), [])

    def test_the_backstop_holds_a_body_that_still_leaks(self):
        self.assertEqual(self.i.leaks("hi @someone about #12 from /home/me", ()),
                         ["mention @someone", "reference #12", "home path /home/me"])
        record = self.build(bugs=[_fix("B1")])
        self.i.body = lambda b, **kw: "leaks @someone\n"
        report = self.mirror(record)
        self.assertEqual((report["held"], self.github.issues), ([{"key": "fanout-b1", "why": "mention @someone"}], {}))

    def test_a_body_is_built_from_fields_and_quotes_the_finding(self):
        b = _fix("B1", desc="see @primeuix and #2")
        text = self.i.body(b, repo=REPO, sha="a" * 40)
        self.assertIn(f"[`a.py:3`](https://github.com/{REPO}/blob/{'a' * 40}/a.py#L3)", text)
        self.assertIn("> see `@primeuix` and `#2`", text)
        self.assertTrue(text.endswith("---\n" + self.i.FOOTER + "\n"))
        self.assertEqual(self.i.leaks(text), [])

    def test_the_link_is_at_the_bugs_own_commit_so_a_new_pass_changes_nothing(self):
        b = _fix("B1", commit="c" * 40)
        text = self.i.body(b, repo=REPO, sha="a" * 40)
        self.assertEqual(text, self.i.body(b, repo=REPO, sha="b" * 40))
        self.assertIn(f"(https://github.com/{REPO}/blob/{'c' * 40}/a.py#L3) at `cccccccc`", text)
        record = self.build(bugs=[b])
        self.mirror(record)
        record["run"]["sha"] = "b" * 40   # the next pass
        self.assertEqual(self.mirror(record)["updated"], [])

    def test_a_finding_logged_without_a_location_links_where_verify_found_it(self):
        ev = {"verdict": "fix", "sha": "d" * 40, "evidence": "api/src/notebooks_api.jl:72-80 treats any reply as alive"}
        b = _bug("B1", file="?", line=0, commit="c" * 40, verify=ev)
        text = self.i.body(b, repo=REPO, sha="a" * 40)
        self.assertIn(f"[`api/src/notebooks_api.jl:72`](https://github.com/{REPO}/blob/{'d' * 40}/"
                      "api/src/notebooks_api.jl#L72) at `dddddddd` (from verify; the finding named none)", text)
        self.assertEqual(self.i.title(b), "[fanout-b1] fix: api/src/notebooks_api.jl:72 (from verify)")
        bare = _bug("B2", file="?", line=0, verify={"verdict": "fix"})
        self.assertIn("**Where:** the finding named no file:line", self.i.body(bare, repo=REPO, sha="a" * 40))
        self.assertNotIn("?:0", self.i.title(bare) + self.i.body(bare, repo=REPO, sha="a" * 40))

    def test_an_agent_error_shows_its_form_not_its_message(self):
        b = _bug("B1", kind="agent_run", file=None, line=None, tool="get_cohort_qc", repeat=True, runs=4,
                 error="HTTP 400: No cohort metrics for fun 'x' in project abcDEF", template="No cohort metrics for fun",
                 desc="raw: HTTP 400 ... abcDEF")
        text = self.i.body(b, repo=REPO, sha="a" * 40)
        self.assertIn("`get_cohort_qc` failed with HTTP 400: No cohort metrics for fun, in 4 separate runs", text)
        self.assertNotIn("abcDEF", text)
        self.assertEqual(self.i.title(b), "[fanout-b1] open: repeated agent error in get_cohort_qc")

    def test_a_duplicate_says_so_in_its_title_body_and_labels(self):
        b = _bug("B1", key="conv-0000beef", kind="duplicate", marker="should reuse",
                 verify={"verdict": "fix", "effect": "two copies drift"})
        self.assertEqual(self.i.title(b), "[conv-0000beef] fix: duplicate at a.py:3")
        self.assertTrue(self.i.body(b, repo=REPO, sha="a" * 40).startswith("**Judge duplicate** `conv-0000beef`"))
        self.assertEqual(self.i._labels(b), ["judge-bug", "duplication", "fix"])
        self.assertNotIn("duplication", self.i._labels(_bug("B2", verify={"verdict": "fix"})))

    def test_an_untested_bug_is_a_test_gap(self):
        b = _bug("B1", key="tv-0000beef", kind="untested", marker="untested", verify={"verdict": "fix"})
        self.assertEqual(self.i.title(b), "[tv-0000beef] fix: untested at a.py:3")
        self.assertTrue(self.i.body(b, repo=REPO, sha="a" * 40).startswith("**Judge test gap** `tv-0000beef`"))
        self.assertEqual(self.i._labels(b), ["judge-bug", "test-gap", "fix"])


class StatusTest(_IssuesFixture):
    def test_the_status_issue_is_filed_locked_and_pinned_once_and_a_forged_one_ignored(self):
        self.github.add("Judge status", user="stranger", labels=("judge-status",))
        gh = self.gh()
        first = self.i.post_status(gh, "pass 1\n")
        second = self.i.post_status(gh, "pass 2\n")
        self.assertEqual((first, second), (2, 2))
        status = self.github.issues[2]
        self.assertEqual((status["title"], status["locked"], status.get("pinned")), ("Judge status", True, True))
        self.assertEqual(status["comments"], ["pass 1\n", "pass 2\n"])

    def test_the_comment_holds_no_finding_or_error_text(self):
        record = self.build(bugs=[_fix("B1", desc="see @someone in #3", issue={"number": 4}), _fix("B2")])
        record["run"].update(backlog_last=2, failed={"rules": "claude said /home/me/x"})
        report = {"filed": ["fanout-b1"], "held": [{"key": "fanout-b2", "why": "mention @someone"}],
                  "closed": [], "reopened": [], "updated": [], "over_cap": [], "missing": []}
        text = self.i.status_text(record, report, repo=REPO, pr="https://github.com/owner/repo/pull/9",
                                  warning="Weekly judge: the backlog grew 2 passes in a row (1 → 2 → 3 waiting)")
        self.assertIn(f"- Filed: [`fanout-b1`](https://github.com/{REPO}/issues/4)", text)
        self.assertIn("**Held** by the body backstop, not filed: `fanout-b2`", text)
        self.assertIn("**Judge failed** for: rules", text)
        self.assertIn("backlog grew 2 passes in a row", text)
        self.assertEqual(self.i.leaks(text), [])
        record["run"]["spend"]["verify"] = {"waiting": 2, "cap_usd": 10.0}
        self.assertIn("- Verify: 2 waiting for verify (over the $10 verify cap)",
                      self.i.status_text(record, report, repo=REPO))
        failed = self.rec.failure_record("2026-10-05", stage="bugs", error="boom at /home/me/x @someone", sha="abc")
        text = self.i.status_text(failed, None, repo=REPO)
        self.assertIn("**Pass 2026-10-05 failed** at `bugs`", text)
        self.assertEqual(self.i.leaks(text), [])


class OnlyNewestTest(_IssuesFixture):
    def test_apply_refuses_an_older_record_before_touching_github(self):
        self.rec.write(self.build(bugs=[_fix("B1")]))
        self.rec.write(self.build(date="2026-10-12", bugs=[_fix("B1")]))
        err = io.StringIO()
        with mock.patch.object(self.i, "Gh") as gh, mock.patch("sys.stderr", err):
            self.assertEqual(self.i.main(["--date", "2026-10-05", "--apply"]), 1)
        gh.assert_not_called()
        self.assertIn("2026-10-05 isn't the newest record (2026-10-12)", err.getvalue())


class AllowlistTest(_IssuesFixture):
    def test_only_the_mirror_calls_reach_gh(self):
        gh = self.gh()
        for bad in (["repo", "delete", REPO], ["pr", "merge", "1"], ["issue", "delete", "1"],
                    ["api", "-X", "DELETE", f"repos/{REPO}/issues/1"], ["api", "repos/other/repo/issues"],
                    ["api", f"repos/{REPO}/issues", "-f", "title=x"]):
            with self.subTest(bad=bad), self.assertRaises(self.i.GhRefused):
                gh(*bad)
        self.assertEqual(self.github.calls, [])
        gh("api", "user")
        gh("issue", "lock", "1") if self.github.add("t") else None
        self.assertEqual([c[:2] for c, _ in self.github.calls], [["api", "user"], ["issue", "lock"]])


if __name__ == "__main__":
    unittest.main()


class CloseLandedTest(_IssuesFixture):
    """The nightly settle (`--landed`): an issue whose fix is on main closes that night, not at the weekly
    pass, and reopens the night verify finds the bug still live."""

    C = {"commit": "d" * 40, "subject": "fix", "pr": 9}

    def landed(self, *keys):
        return {k: [self.C] for k in keys}

    def settle(self, record, landed=None, dry=False):
        return self.i.close_landed(record, landed if landed is not None else {}, gh=self.gh(dry))

    def filed(self, *bugs):
        record = self.build(bugs=list(bugs) or [_fix("B1"), _fix("B2")])
        self.mirror(record)
        return record

    def test_closes_only_the_issues_a_commit_names_and_marks_them_for_verify(self):
        record = self.filed()
        self.assertEqual(self.settle(record, self.landed("fanout-b1")), {"closed": ["fanout-b1"], "reopened": []})
        self.assertEqual([self.github.issues[n]["state"] for n in (1, 2)], ["closed", "open"])
        self.assertEqual(self.github.issues[1]["reason"], "completed")
        self.assertIn("`dddddddd` (#9)", self.github.issues[1]["comments"][-1])
        b1 = record["bugs"][0]
        self.assertEqual((b1["status"], b1["reverify"], b1["issue"]["state"], b1["issue"]["by"]),
                         ("open", True, "closed", "landed"))

    def test_the_weekly_mirror_after_it_neither_reopens_nor_comments_again(self):
        record = self.filed()
        self.settle(record, self.landed("fanout-b1"))
        report = self.mirror(record)
        self.assertEqual((report["reopened"], report["closed"]), ([], []))
        self.assertEqual(len(self.github.issues[1]["comments"]), 1)

    def test_a_second_night_with_the_same_commit_does_nothing(self):
        record = self.filed()
        self.settle(record, self.landed("fanout-b1"))
        n = len(self.github.writes())
        self.assertEqual(self.settle(record, self.landed("fanout-b1")), {"closed": [], "reopened": []})
        self.assertEqual(len(self.github.writes()), n)

    def test_verify_finds_it_still_live_the_next_night_reopens_and_the_same_commit_never_closes_it_again(self):
        record = self.filed()
        self.settle(record, self.landed("fanout-b1"))
        b1 = record["bugs"][0]   # the night's verify top-up: still `fix`, answered for the commit
        b1.pop("reverify")
        b1["verify"] = {**b1["verify"], "landed": [self.C["commit"]]}
        self.assertEqual(self.settle(record, self.landed("fanout-b1")), {"closed": [], "reopened": ["fanout-b1"]})
        self.assertEqual((self.github.issues[1]["state"], b1["issue"]["state"]), ("open", "open"))
        self.assertNotIn("by", b1["issue"])
        self.assertEqual(self.settle(record, self.landed("fanout-b1")), {"closed": [], "reopened": []})
        self.assertEqual((self.mirror(record)["closed"], self.github.issues[1]["state"]), ([], "open"))

    def test_a_later_commit_closes_it_again(self):
        record = self.filed()
        self.settle(record, self.landed("fanout-b1"))
        b1 = record["bugs"][0]
        b1.pop("reverify")
        b1["verify"] = {**b1["verify"], "landed": [self.C["commit"]]}
        self.settle(record, self.landed("fanout-b1"))
        later = {"commit": "e" * 40, "subject": "fix again"}
        self.assertEqual(self.settle(record, {"fanout-b1": [self.C, later]})["closed"], ["fanout-b1"])
        self.assertIn("`eeeeeeee`", self.github.issues[1]["comments"][-1])
        self.assertNotIn("`dddddddd`", self.github.issues[1]["comments"][-1])

    def test_a_named_bug_with_no_issue_gets_the_commits_so_verify_can_answer_for_them(self):
        record = self.build(bugs=[_fix("B1")])
        self.assertEqual(self.settle(record, self.landed("fanout-b1")), {"closed": [], "reopened": []})
        self.assertEqual((record["bugs"][0]["fix_landed"], record["bugs"][0]["reverify"]), ([self.C], True))
        self.assertEqual(self.mirror(record)["filed"], [])   # its fix is on main: not filed while it waits

    def test_a_utc_timestamp_is_compared_as_its_local_day(self):
        import time
        self.addCleanup(time.tzset)   # after the env patch is undone
        with mock.patch.dict("os.environ", {"TZ": "Australia/Sydney"}):
            time.tzset()
            self.assertEqual(self.i._record.local_day("2026-12-20T15:00:00Z"), "2026-12-21")
            self.assertEqual(self.i._record.local_day("2026-12-20"), "2026-12-20")

    def test_stranded_commits_never_wait_for_verify(self):
        stranded = _bug("B1", kind="stranded", fix_landed=[self.C])
        self.assertFalse(self.i.awaiting_recheck(stranded))

    def test_a_dry_run_writes_nothing_and_leaves_the_record(self):
        record = self.filed()
        before = json.dumps(record, sort_keys=True)
        n = len(self.github.writes())
        self.assertEqual(self.settle(record, self.landed("fanout-b1"), dry=True)["closed"], ["fanout-b1"])
        self.assertEqual((len(self.github.writes()), json.dumps(record, sort_keys=True)), (n, before))
