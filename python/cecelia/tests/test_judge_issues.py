"""Tests for `scripts/judge/issues.py` — the judge's allowlisted `gh`.

Design: docs/todo/JUDGE_WORKFLOW_PLAN.md (D14). No test runs `gh`: `Gh` gets `FakeGitHub`, a small GitHub in
memory whose rows have the fields of GitHub's REST issue list, so a test can forge, edit or close an issue the
way a person would. The other judge tests share it.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import importlib.util
import json
import pathlib
import unittest
from unittest import mock

_REPO = pathlib.Path(__file__).resolve().parents[3]
REPO = "owner/repo"


def load_judge(name: str):
    """`scripts/judge/<name>.py`, the copy its siblings share."""
    import sys
    if (mod := sys.modules.get(f"_judge_{name}")) is None:
        spec = importlib.util.spec_from_file_location(f"_judge_{name}", _REPO / "scripts" / "judge" / f"{name}.py")
        mod = sys.modules[spec.name] = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
    return mod


issues = load_judge("issues")


class FakeGitHub:
    """Issues and pull requests by number (GitHub's REST rows, plus `comments`), and every call made."""

    def __init__(self, login="owner"):
        self.login, self.rows, self.comments, self.calls, self.merged = login, {}, {}, [], {}
        self.now = "2026-12-28T10:00:00Z"

    def add(self, title, body="", *, user="owner", labels=("agent-found",), state="open", reason=None, pr=False,
            created=None, closed=None):
        n = len(self.rows) + 1
        self.rows[n] = {"number": n, "title": title, "body": body, "state": state, "state_reason": reason,
                        "user": {"login": user}, "labels": [{"name": x} for x in labels], "locked": False,
                        "created_at": created or self.now, "closed_at": closed,
                        **({"pull_request": {"url": f"https://api.github.com/repos/{REPO}/pulls/{n}"}} if pr else {})}
        self.comments[n] = []
        return n

    def labels(self, n):
        """Its labels but for the area, which every filing sets."""
        return {x["name"] for x in self.rows[n]["labels"] if not x["name"].startswith("area: ")}

    def __call__(self, args, input):
        self.calls.append((list(args), input))
        if args[0] == "api":
            path, _, query = args[1].partition("?")
            if path == "user":
                return json.dumps({"login": self.login})
            if "/pulls/" in path:
                n = int(path.rsplit("/", 1)[1])
                return json.dumps({"number": n, "state": "closed" if n in self.merged else "open",
                                   "merged_at": self.merged.get(n)})
            q = dict(kv.split("=") for kv in query.split("&"))
            rows = [r for _, r in sorted(self.rows.items(), reverse=True)
                    if r["user"]["login"] == q["creator"] and q["state"] in ("all", r["state"])
                    and ("labels" not in q or q["labels"] in self.labels(r["number"]))]
            page, per = int(q["page"]), int(q["per_page"])
            return json.dumps(rows[(page - 1) * per:page * per])
        opts = _opts(args)
        if args[:2] == ["label", "create"]:
            return ""
        if args[:2] == ["issue", "create"]:
            n = self.add(opts["--title"][0], input, user=self.login, labels=opts.get("--label", []))
            return f"https://github.com/{REPO}/issues/{n}\n"
        n = int(args[2])
        r = self.rows[n]
        if args[1] == "lock":
            r["locked"] = True
        elif args[1] == "edit":
            names = (self.labels(n) | set(opts.get("--add-label", []))) - set(opts.get("--remove-label", []))
            r["labels"] = [{"name": x} for x in sorted(names)]
            r["body"] = input if "--body-file" in args else r["body"]
        elif args[1] == "close":
            r.update(state="closed", state_reason=opts["--reason"][0].replace(" ", "_"), closed_at=self.now)
            self.comments[n] += opts.get("--comment", [])
        elif args[1] == "reopen":
            r.update(state="open", state_reason="reopened", closed_at=None)
            self.comments[n] += opts.get("--comment", [])
        elif args[1] == "comment":
            self.comments[n].append(input)
        return ""

    def writes(self):
        return [a for a, _ in self.calls if a[0] != "api"]


def _opts(args):
    out: dict = {}
    for k, v in zip(args, args[1:]):
        if k.startswith("--"):
            out.setdefault(k, []).append(v)
    return out


def fake_gh(github, dry=False, slept=None, held_before=None):
    return issues.Gh(REPO, github, dry=dry, sleep=(slept if slept is not None else []).append, held_before=held_before)


class HeldTest(unittest.TestCase):
    """Issues from before the hold are the maintainer's to go through: no unattended write reaches one."""

    def setUp(self):
        self.github = FakeGitHub()
        self.old = self.github.add("old", created="2026-12-23T10:00:00Z")
        self.new = self.github.add("new", created="2026-12-25T10:00:00Z")
        self.gh = fake_gh(self.github, held_before="2026-12-24T10:00:00Z")

    def test_every_kind_of_write_to_an_old_one_is_refused_and_a_new_one_takes_them(self):
        writes = [("comment", "--body-file", "-"), ("edit", "--add-label", "hit"), ("lock",), ("close", "--reason", "completed"),
                  ("reopen",)]
        self.assertEqual({w[0] for w in writes} | {"create", "pin"}, {b for a, b in issues._ALLOWED if a == "issue"})
        for verb, *rest in writes:
            with self.subTest(verb):
                with self.assertRaises(issues.GhHeld):
                    self.gh("issue", verb, str(self.old), *rest, input="x")
                self.gh("issue", verb, str(self.new), *rest, input="x")
        self.assertFalse([a for a in self.github.writes() if a[0] == "issue" and a[2] == str(self.old)])

    def test_one_github_does_not_list_is_held_unless_it_is_newer_than_all_it_does(self):
        self.github.rows[self.old]["user"]["login"] = "someone"
        self.assertEqual([self.gh.held(n) for n in (self.old, self.new, 99)], [True, False, False])

    def test_the_hold_starts_when_main_got_the_list_and_holds_everything_when_git_cannot_say(self):
        for said, before in (("2026-12-25T01:02:03+11:00", "2026-12-24T14:02:03Z"), (None, "9999")):
            with mock.patch.object(issues, "git_output", return_value=said):
                self.assertEqual(issues.held_before(), before)


class TransientTest(unittest.TestCase):
    """GitHub's hiccups are waited out; what might have landed is not repeated."""

    def flaky(self, prefix, error, times=1):
        github, slept, left = FakeGitHub(), [], [times]
        github.add("t")

        def run(args, input):
            if left[0] and args[:len(prefix)] == prefix:
                left[0] -= 1
                raise issues.GhError(f"gh {' '.join(args[:2])} exited 1: {error}")
            return github(args, input)
        return github, fake_gh(run, slept=slept), slept

    def test_a_repeatable_write_is_retried_after_a_502_or_a_network_timeout(self):
        for error in ("HTTP 502: 502 Bad Gateway (https://api.github.com/graphql)",
                      'Post "https://api.github.com/graphql": net/http: TLS handshake timeout'):
            github, gh, _ = self.flaky(["issue", "lock"], error)
            gh("issue", "lock", "1")
            self.assertTrue(github.rows[1]["locked"])

    def test_the_secondary_rate_limit_waits_a_minute(self):
        _, gh, slept = self.flaky(["issue", "lock"], "HTTP 403: You have exceeded a secondary rate limit")
        gh("issue", "lock", "1")
        self.assertIn(issues.RATE_LIMIT_GAP_S, slept)

    def test_a_create_a_refusal_or_a_502_that_persists_is_not_repeated_or_hidden(self):
        for prefix, error, times in ((["issue", "create"], "HTTP 502", 1), (["issue", "lock"], "HTTP 422: Validation Failed", 1),
                                     (["issue", "lock"], "HTTP 502", 99)):
            _, gh, _ = self.flaky(prefix, error, times)
            with self.assertRaises(issues.GhError):
                gh(*prefix, *(["1"] if prefix[1] == "lock" else ["--title", "x"]))

    def test_what_counts_as_transient(self):
        for msg in ("read tcp 10.0.0.2:5->1.2.3.4:443: read: connection reset by peer", "unexpected EOF",
                    "dial tcp: lookup api.github.com: i/o timeout", "gh issue edit failed: Command timed out"):
            self.assertTrue(issues.transient(msg), msg)
        self.assertFalse(issues.transient("HTTP 422: Validation Failed"))


class AllowlistTest(unittest.TestCase):
    def test_only_the_judges_calls_reach_gh(self):
        github = FakeGitHub()
        gh = fake_gh(github)
        for bad in (["repo", "delete", REPO], ["pr", "merge", "1"], ["issue", "delete", "1"],
                    ["api", "-X", "DELETE", f"repos/{REPO}/issues/1"], ["api", "repos/other/repo/issues"],
                    ["api", f"repos/{REPO}/issues", "-f", "title=x"], ["api", f"repos/{REPO}/pulls/1/merge"],
                    ["api", f"repos/{REPO}/pulls"], ["api", "repos/other/repo/pulls/1"]):
            with self.subTest(bad=bad), self.assertRaises(issues.GhRefused):
                gh(*bad)
        self.assertEqual(github.calls, [])
        gh.pull(3)
        self.assertEqual(github.calls[0][0], ["api", f"repos/{REPO}/pulls/3"])

    def test_a_dry_run_reads_and_only_plans_its_writes(self):
        github = FakeGitHub()
        github.add("t")
        gh = fake_gh(github, dry=True)
        gh("issue", "close", "1", "--reason", "completed")
        self.assertEqual(len(gh.issues(gh.login())), 1)
        self.assertEqual((github.writes(), len(gh.planned)), ([], 1))

    def test_a_test_without_a_fake_never_reaches_github(self):
        with self.assertRaisesRegex(issues.GhError, "no real gh"):
            issues.Gh(REPO).login()


class ListTest(unittest.TestCase):
    def test_every_page_is_read_and_a_strangers_issue_dropped(self):
        github = FakeGitHub()
        for i in range(103):
            github.add(f"t{i}")
        real = github.__call__

        def lies(args, input):   # an answer that ignored `creator`
            out = real(args, input)
            if args[0] == "api" and "page=2" in args[1]:
                return json.dumps(json.loads(out) + [{"number": 999, "user": {"login": "mallory"}}])
            return out
        got = fake_gh(lies).issues("owner", state="open")
        self.assertEqual(sorted(i["number"] for i in got), list(range(1, 104)))


if __name__ == "__main__":
    unittest.main()
