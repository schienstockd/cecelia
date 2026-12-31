"""Tests for `scripts/judge/older.py`: is a review finding older than the fix under review.

The agent is injected; only a temporary git repo is real. Nothing spawns `claude` or reaches GitHub.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import os
import pathlib
import subprocess
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness.log import append_event, read_events
from cecelia.effectiveness.recital import Finding
from cecelia.tests.test_judge_issues import load_judge

YES = {"on_base": True, "part_of_bug": False, "how": "a.py:3 is the same", "command": "", "output": "", "who_hits": "any image"}
RAN = {**YES, "command": "python t.py", "output": "0.5"}
AT = {"commit": "c" * 40, "branch": "fix-b1"}


def finding(slug="fanout-aaaa0001", file="a.py", line=3, marker="confirmed", desc="skips frame 0"):
    return Finding(file=file, line=line, marker=marker, desc=desc, slug=slug, mechanism=slug.split("-")[0])


class OlderTest(unittest.TestCase):
    def setUp(self):
        self.o = load_judge("older")
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.tmp = pathlib.Path(tmp.name)
        env = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(self.tmp / "events.jsonl")})
        env.start()
        self.addCleanup(env.stop)
        self.asked = []

    def check(self, findings, says, changed=None, places=None):
        def agent(text, *, base, main):
            self.asked.append(text)
            return {"items": [{"slug": s, **v} for s, v in says.items()]}, 0.5, {}
        with mock.patch.object(self.o, "base_agent", agent):
            return self.o.check(findings, "BUG one", changed or {}, base="a" * 40, main=self.tmp, places=places or {}, **AT)

    def test_what_shows_a_finding_to_be_older(self):
        def fix(functions, *lines, file="a.py"):
            return {file: self.o.Changed(functions, frozenset(lines))}
        inside, beside = fix([(1, 50)], 40), fix([(10, 20)], 15)   # the finding is at line 3
        for name, f, said, changed, older in (
                ("read, in code the fix leaves alone", finding(), YES, beside, True),
                ("read, in a function the fix changes", finding(), YES, inside, False),
                ("run, in a function the fix changes", finding(), RAN, inside, True),
                ("reproduced, but only read on the base", finding(marker="reproduced"), YES, {}, False),
                ("reproduced on the base", finding(marker="reproduced"), RAN, {}, True),
                ("not on the base", finding(), {**RAN, "on_base": False}, {}, False),
                ("a part of the fix's own bug", finding(), {**RAN, "part_of_bug": True}, {}, False),
                ("no answer", finding(), None, {}, False),
                ("in a line the fix changes, and wrong on the base too", finding(), RAN, fix([(1, 50)], 3), False),
                ("right beside one", finding(line=12), RAN, fix([(1, 50)], 15), False),
                ("further off in the same function", finding(line=11), RAN, fix([(1, 50)], 15), True),
                ("in a file the fix adds", finding(), RAN, {"a.py": None}, False),
                ("the review gives a short path", finding(file="a.py"), YES, fix([(1, 50)], 40, file="src/a.py"), False),
                ("no place", finding(file="?", line=None), RAN, {}, False)):
            with self.subTest(name=name):
                self.assertEqual(self.o.why_own(f, said, changed) is None, older)

    def test_changed_lines_are_the_whole_functions_a_diff_touches(self):
        def git(*args):
            return subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@t", "-c", "commit.gpgsign=false",
                                   "-c", "core.hooksPath=/dev/null", *args], cwd=self.tmp, check=True, capture_output=True, text=True).stdout
        body = ["def a():", *["    x = 1"] * 9, "    return x", "", "def b():", *["    y = 1"] * 9, "    return y", ""]
        git("init", "-q")
        for name in ("a.py", "old.py", "gone.py"):
            (self.tmp / name).write_text("\n".join(body), encoding="utf-8")
        git("add", "a.py", "old.py", "gone.py")
        git("commit", "-qm", "base")
        body[17] = "    y = 2"
        (self.tmp / "a.py").write_text("\n".join(body), encoding="utf-8")
        (self.tmp / "gone.py").unlink()
        git("mv", "old.py", "new.py")
        git("add", "-A", "a.py", "gone.py", "new.py")
        got = self.o.changed_lines(git("diff", "--cached", "-W", "--no-renames", "--no-ext-diff"))
        self.assertIsNone(got["new.py"])
        [(start, end)] = got["a.py"].functions
        self.assertEqual(got["a.py"].lines, {18})
        self.assertTrue(11 < start <= 13 and end >= 23, (start, end))   # b, not a
        self.assertNotIn("gone.py", got)

    def test_a_removed_line_counts_as_the_one_now_in_its_place(self):
        got = self.o.changed_lines("diff --git a/a.py b/a.py\n--- a/a.py\n+++ b/a.py\n@@ -1,4 +1,3 @@\n one\n-two\n three\n four\n"
                                   "@@ -9,2 +8,1 @@\n nine\n-ten\n")
        self.assertEqual(got["a.py"].lines, {2, 8})

    def test_a_line_has_the_number_it_had_before_the_fix(self):
        a = self.o.changed_lines("diff --git a/a.py b/a.py\n--- a/a.py\n+++ b/a.py\n@@ -3,3 +3,5 @@\n three\n+new\n+new\n four\n five\n"
                                 "@@ -10,3 +12,2 @@\n ten\n-eleven\n twelve\n")["a.py"]
        self.assertEqual([a.before(n) for n in (1, 3, 4, 5, 6, 7, 9, 12, 20)], [1, 3, None, None, 4, 5, 7, 10, 19])

    def test_where_a_finding_was_before_the_fix(self):
        changed = {"src/a.py": self.o.Changed([(1, 50)], frozenset({40}), ((12, 10),)), "new.py": None}
        for f, there in ((finding(file="src/a.py", line=20), "src/a.py:18"), (finding(file="a.py", line=20), "src/a.py:18"),   # a short path
                         (finding(file="b.py", line=20), "b.py:20"), (finding(file="src/a.py", line=40), None),
                         (finding(file="new.py", line=2), None), (finding(file="?", line=None), None)):
            with self.subTest(f"{f.file}:{f.line}"):
                self.assertEqual(self.o.before_fix(f, changed), there)

    def test_an_older_finding_keeps_the_place_its_own_review_gave(self):
        first = self.check([finding()], {"fanout-aaaa0001": RAN}, places={"fanout-aaaa0001": "a.py:2"})[0]
        self.assertEqual([first["fanout-aaaa0001"][k] for k in self.o.AT], ["a" * 40, "a.py:2"])
        self.assertEqual(self.check([finding()], {})[0]["fanout-aaaa0001"]["base_at"], "a.py:2")   # a later run reads the log
        owed = finding("result-bbbb0002")   # of an earlier session: no review of this one gave its place
        self.assertIsNone(self.check([owed], {owed.slug: RAN})[0][owed.slug]["base_at"])

    def test_the_agent_is_told_what_it_must_run_and_never_that_a_fix_agent_calls_it_older(self):
        older, own, cost, _ = self.check([finding(), finding("result-bbbb0002", line=40, marker="reproduced")],
                                         {"fanout-aaaa0001": YES, "result-bbbb0002": RAN})
        self.assertEqual((set(older), own, cost), ({"fanout-aaaa0001", "result-bbbb0002"}, {}, 0.5))
        self.assertIn("FINDING fanout-aaaa0001 (confirmed, a.py:3):", self.asked[0])
        self.assertIn("FINDING result-bbbb0002 (reproduced, a.py:40) MUST RUN:", self.asked[0])
        self.assertIn("BUG one", self.asked[0])

    def test_every_answer_is_logged_with_its_evidence(self):
        self.check([finding(), finding("result-bbbb0002", marker="reproduced")], {"fanout-aaaa0001": RAN, "result-bbbb0002": YES})
        rows = [r for r in read_events() if r["event"] == "base_check"]
        self.assertEqual([(r["branch"], r["commit"], r["payload"]["file"], r["payload"]["older"], r["payload"]["base"]) for r in rows],
                         [("fix-b1", "c" * 40, "a.py", True, "a" * 40), ("fix-b1", "c" * 40, "a.py", False, "a" * 40)])
        self.assertEqual(rows[0]["payload"]["output"], "0.5")
        self.assertIn("no run on the base commit", rows[1]["payload"]["why"])

    def test_a_later_run_asks_again_only_when_the_finding_or_the_change_differs(self):
        self.check([finding()], {"fanout-aaaa0001": YES})
        self.o.log(finding(), older=True, issue=41, **AT)
        older, _, cost, _ = self.check([finding()], {})
        self.assertEqual((older["fanout-aaaa0001"]["issue"], older["fanout-aaaa0001"]["who_hits"], cost), (41, "any image", 0.0))
        far = {"a.py": self.o.Changed([(1, 50)], frozenset({40}))}   # it changes that function now: reading isn't enough
        self.assertEqual(list(self.check([finding()], {"fanout-aaaa0001": YES}, far)[1]), ["fanout-aaaa0001"])
        self.check([finding()], {"fanout-aaaa0001": YES})
        near = {"a.py": self.o.Changed([(1, 50)], frozenset({4}))}   # the fix has changed beside it since
        self.assertEqual(list(self.check([finding()], {}, near)[1]), ["fanout-aaaa0001"])
        self.assertEqual(self.o.shown(**{"branch": AT["branch"], "commit": AT["commit"]}), {})
        self.assertEqual(self.check([finding(desc="another fault on that line")], {})[0], {})
        self.assertEqual(self.o.shown("fix-b1", "d" * 40), {})
        self.assertEqual(self.o.shown("fix-b2", "c" * 40), {})

    def test_what_no_answer_could_show_costs_no_agent(self):
        older, own, cost, _ = self.check([finding()], {}, {"a.py": None})
        self.assertEqual((older, list(own), cost, self.asked), ({}, ["fanout-aaaa0001"], 0.0, []))

    def test_an_agent_that_fails_shows_nothing_and_says_what_it_cost(self):
        vf = self.o._verify()
        with mock.patch.object(vf, "default_agent", side_effect=vf.VerifyError("timed out", cost=1.5)):
            with self.assertRaisesRegex(self.o.CheckFailed, "timed out") as e:
                self.o.check([finding()], "", {}, base="a" * 40, main=self.tmp, places={}, **AT)
        self.assertEqual(e.exception.cost, 1.5)
        with mock.patch.object(vf, "default_agent", return_value=({"items": []}, 1.0, {})) as agent:
            self.o.base_agent("p", base="a" * 40, main=self.tmp)
        self.assertEqual((agent.call_args.kwargs["sha"], agent.call_args.kwargs["schema"]), ("a" * 40, self.o.SCHEMA))

    def test_the_reviews_repro_files_are_named_while_they_are_there(self):
        self.assertIsNone(self.o.repro_dir("fix-b1"))
        append_event("result_review_run", {"repro_dir": str(self.tmp)}, **AT)
        self.assertEqual(self.o.repro_dir("fix-b1"), str(self.tmp))
        append_event("result_review_run", {"repro_dir": str(self.tmp / "gone")}, **AT)
        self.assertIsNone(self.o.repro_dir("fix-b1"))


if __name__ == "__main__":
    unittest.main()
