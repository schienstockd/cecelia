"""Tests for `cecelia.effectiveness.close_done` — which open sessions the maintainer is done with, and closing them.

A fake `~/.claude` and `/proc`; the kill is a recorder that removes the fake process. Run with `pixi run test-py`.
"""
from __future__ import annotations

import datetime as dt
import io
import json
import os
import pathlib
import shutil
import signal
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness import close_done as cd

NOW = dt.datetime(2026, 12, 31, 12, 0, tzinfo=dt.timezone.utc)
REPO = "lab/cecelia"


def ago(hours: float) -> str:
    return (NOW - dt.timedelta(hours=hours)).isoformat().replace("+00:00", "Z")


def typed(text: str, hours: float) -> dict:
    return {"type": "user", "timestamp": ago(hours), "origin": {"kind": "human"}, "message": {"role": "user", "content": text}}


def reply(text: str, hours: float) -> dict:
    return {"type": "assistant", "timestamp": ago(hours), "message": {"content": [{"type": "text", "text": text}]}}


def link(number: int, repo: str = REPO) -> dict:   # as Claude Code 2.1.358 writes it
    return {"type": "pr-link", "sessionId": "x", "prNumber": number, "prRepository": repo,
            "prUrl": f"https://github.com/{repo}/pull/{number}", "timestamp": ago(6)}


GREEN = [typed("ok. go ahead. merge when green", 8), link(7), reply("#7 is merged.", 5)]


class Fixture:
    """A fake `~/.claude` and `/proc`, and park + note stores that no test writes outside."""
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = pathlib.Path(tmp.name)
        self.home, self.proc = self.root / "claude", self.root / "proc"
        (self.home / "sessions").mkdir(parents=True)
        self.proc.mkdir()   # readable and empty: a machine running no session, not one with no `/proc`
        self.records, self.notes, self.killed = [], {}, []
        self.opened = []
        self.merged = [{"number": 7, "mergedAt": ago(6), "baseRefName": "main"}]
        for target, value in ((cd, {"origin_slug": lambda: REPO, "recent_prs": lambda **_k: self.opened,
                                    "merged_prs_since": lambda *_a, **_k: self.merged, "pr_url_state": lambda _u: self.elsewhere}),
                              (cd.park, {"load": lambda folder=None: self.records, "released_texts": lambda _s: {cd.park.DEFAULT_MESSAGE}}), (cd.work, {"load_notes": lambda: self.notes})):
            patch = mock.patch.multiple(target, **value)
            patch.start()
            self.addCleanup(patch.stop)
        self.elsewhere = "MERGED"
        env = mock.patch.dict(os.environ, XDG_CACHE_HOME=str(self.root / "cache"))
        env.start()
        self.addCleanup(env.stop)

    def open(self, entries, *, pid=11, idle=5.0, **meta) -> str:
        sid = f"s{pid}"
        (self.proc / str(pid)).mkdir(parents=True, exist_ok=True)
        (self.proc / str(pid) / "stat").write_text(f"{pid} (claude) S 1 " + "0 " * 17 + "777 0", encoding="utf-8")
        (self.home / "sessions" / f"{pid}.json").write_text(json.dumps(
            {"pid": pid, "sessionId": sid, "procStart": "777", "cwd": "/ws", "name": "plots", "status": "idle",
             "kind": "interactive", "entrypoint": "cli", "statusUpdatedAt": int((NOW.timestamp() - idle * 3600) * 1000), **meta}),
            encoding="utf-8")
        path = self.home / "projects" / "-ws" / f"{sid}.jsonl"
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("".join(json.dumps(e, separators=(",", ":")) + "\n" for e in entries), encoding="utf-8")
        return sid

    def kill(self, pid, sig):
        self.killed.append((pid, sig))
        shutil.rmtree(self.proc / str(pid))

    def closes(self, **kw) -> int:
        self.out = io.StringIO()
        return cd.close_done(now=NOW, home=self.home, proc=self.proc, kill=self.kill, out=self.out, **kw)


class CloseDoneTest(Fixture, unittest.TestCase):
    def test_a_window_told_to_merge_when_green_closes_once_merged(self):
        for words in ("ok. go ahead. merge when green", "merge when gren and then fast forward", "merge it once it's green",
                      "commit, open the PR with auto-merge"):
            with self.subTest(words):
                self.killed.clear()
                self.open([typed(words, 8), *GREEN[1:]])
                self.assertEqual(self.closes(), 1)
                self.assertEqual(self.killed, [(11, signal.SIGTERM)])
                self.assertIn("closed plots (merged #7); claude --resume s11", self.out.getvalue())

    def test_a_dry_run_closes_nothing(self):
        self.open(GREEN)
        self.assertEqual(self.closes(dry=True), 1)
        self.assertEqual(self.killed, [])

    def test_what_keeps_a_window_open(self):
        cases = {
            "nobody said merge when green": [typed("ok. go ahead", 8), *GREEN[1:]],
            "typed in since the merge": [*GREEN, typed("and now the legend", 5.5), reply("Done.", 5)],
            "asks something": [*GREEN[:2], reply("#7 is merged. Should I do the legend too?", 5)],
            "needs a decision": [*GREEN[:2], reply("#7 is merged.\n- **NEEDS YOU: which colour**", 5)],
            "set itself a timer": [{"type": "assistant", "timestamp": ago(20), "message": {"content": [
                {"type": "tool_use", "name": "CronCreate", "input": {}}]}}, *GREEN],
            "no PR": [GREEN[0], reply("Done.", 5)],
            "a release said so": [typed(cd.park.DEFAULT_MESSAGE, 8), *GREEN[1:]],
            "an ask's release said so": [typed("fix the axis\n\n" + cd.park.DEFAULT_MESSAGE, 8), *GREEN[1:]],
            "a paste said so": [typed("read this\n<pasted_content id=\"a1\">\nmerge when green\n</pasted_content id=\"a1\">", 8), *GREEN[1:]],
            "only a session said so": [{**GREEN[0], "origin": {"kind": "peer"}}, typed("go on", 8), *GREEN[1:]],
        }
        for why, entries in cases.items():
            with self.subTest(why):
                self.open(entries)
                self.assertEqual(self.closes(), 0)
        for why, meta in {"idle for less than 3 h": {"idle": 2.9}, "working": {"status": "busy"},
                          "waits for a command": {"status": "shell"}}.items():
            with self.subTest(why):
                self.open(GREEN, **meta)
                self.assertEqual(self.closes(), 0)
        self.open([*GREEN, link(8)])
        for why, state in {"another PR is open": {"opened": [{"number": 8}]}, "GitHub can't say": {"opened": None},
                           "not on main": {"merged": [{**self.merged[0], "baseRefName": "feat/a"}]},
                           "on hold": {"notes": {"session-s11": {"hold": "until spring"}}},
                           "its PR is on hold": {"notes": {"pr-7": {"hold": "until spring"}}}}.items():
            with self.subTest(why), mock.patch.multiple(self, **state):
                self.assertEqual(self.closes(), 0)
        self.open([*GREEN, link(3, "lab/other")])
        for state in ("OPEN", None):
            with self.subTest(elsewhere=state), mock.patch.object(self, "elsewhere", state):
                self.assertEqual(self.closes(), 0)
        self.assertEqual(self.killed, [])
        self.assertEqual(self.closes(), 1)   # each of the above was the only thing in the way

    def test_a_parked_window_closes_even_if_it_asks(self):
        sid = self.open([typed("plan the plots", 8), reply("Shall I start?", 5)])
        self.records = [{"session": sid, "parked_at": ago(4), "releases": []}]
        self.assertEqual(self.closes(), 1)
        self.assertIn("(parked)", self.out.getvalue())
        self.open([typed("plan the plots", 8), typed("wait, one more thing", 3.5), reply("Yes.", 3.4)], idle=3.4)
        self.assertEqual(self.closes(), 0)   # they came back to it

    def test_a_pid_that_is_another_program_now_is_left_alone(self):
        self.open(GREEN)
        s, = cd.live_sessions(self.home, self.proc)
        (self.proc / "11" / "stat").write_text("11 (vim) S 1 " + "0 " * 17 + "999 0", encoding="utf-8")
        self.assertFalse(cd.close_window(s, self.home, self.proc, self.kill))
        self.open(GREEN, status="busy")   # typed in since it was listed
        self.assertFalse(cd.close_window(s, self.home, self.proc, self.kill))
        self.assertEqual(self.killed, [])

    def test_a_background_session_ends_the_way_the_list_ends_it(self):
        self.open(GREEN, kind="bg")
        with mock.patch.object(cd.work, "stop_over", return_value=True) as stop:
            self.assertEqual(self.closes(), 1)
        self.assertEqual((stop.call_args.args, self.killed), (("s11",), []))


class EndSessionTest(Fixture, unittest.TestCase):
    """`end_session` — the same end said by hand (`d` in the work list). None of the rules above apply: the
    maintainer has read the session and is through with it."""
    def setUp(self):
        super().setUp()
        self.notes_dir, self.parked = self.root / "work", self.root / "parked"
        self.stopped = []

    def park_record(self, sid, **fields):
        self.records.append({"session": sid, "name": "arc", "cwd": "/ws",
                             "releases": [{"message": "go on", "at": ago(30)}], **fields})

    def ends(self, sid, stops=True):
        with mock.patch.object(cd, "resolve_claude_bin", return_value="/bin/claude"), \
                mock.patch.object(cd.park, "background_agents",
                                  return_value=[{"id": "run1", "sessionId": sid, "pid": 11}]), \
                mock.patch.object(cd.park, "stop_run", side_effect=lambda short, *_a: self.stopped.append(short) is None and stops):
            return cd.end_session(sid, home=self.home, proc=self.proc, kill=self.kill,
                                  folder=self.notes_dir, parked=self.parked)

    def note(self, sid):
        path = self.notes_dir / f"session-{sid}.json"
        return json.loads(path.read_text(encoding="utf-8")) if path.exists() else None

    def finished(self, sid):
        """When the session's park record was closed, or None if `end_session` left it alone."""
        path = self.parked / f"{sid}.json"
        return json.loads(path.read_text(encoding="utf-8")).get("finished") if path.exists() else None

    def test_it_stops_a_background_run_closes_the_record_and_notes_the_session(self):
        sid = self.open([*GREEN, reply("Shall I post the three issues?", 1)], kind="bg")
        self.park_record(sid)
        ended = self.ends(sid)
        self.assertEqual((ended.stopped, self.stopped), (True, ["run1"]))
        self.assertIn(cd.work.FINISHED, self.note(sid))     # its row is off the list for good
        self.assertTrue(self.finished(sid))                 # no release or resume starts it again
        self.assertEqual(self.killed, [])

    def test_the_end_is_noted_to_the_microsecond(self):
        """`follow_ends` weighs it against transcript times, which carry fractions of a second. Rounded down
        to the whole second, a last word said just before the end would read as said after it, and the row
        the maintainer ended would come back."""
        sid = self.open(GREEN, kind="bg")
        before = dt.datetime.now().astimezone()
        self.assertEqual(self.ends(sid).stopped, True)
        self.assertGreaterEqual(dt.datetime.fromisoformat(self.note(sid)[cd.work.FINISHED]), before)

    def test_a_window_ends_mid_turn_too(self):
        sid = self.open(GREEN, status="busy")               # `close_done` would leave this one alone
        self.assertEqual(self.ends(sid).stopped, True)
        self.assertEqual(self.killed, [(11, signal.SIGTERM)])
        self.assertIn(cd.work.FINISHED, self.note(sid))

    def test_a_session_nothing_runs_is_ended_by_its_record_and_its_note(self):
        self.park_record("gone")
        ended = self.ends("gone")
        self.assertEqual((ended.stopped, ended.how, self.stopped), (True, "nothing was running it", []))
        self.assertIn(cd.work.FINISHED, self.note("gone"))
        self.assertTrue(self.finished("gone"))

    def test_a_session_whose_liveness_cannot_be_read_is_not_ended(self):
        """`live_sessions` says None where there is no `/proc` to read (macOS, Windows). Nothing is known to
        have stopped, so nothing is noted: "no session file" and "cannot look" must not read the same."""
        self.park_record("unknown")
        with mock.patch.object(cd, "live_sessions", return_value=None):
            ended = self.ends("unknown")
        self.assertEqual((ended.stopped, ended.how), (False, "could not tell what runs it"))
        self.assertIsNone(self.note("unknown"))
        self.assertIsNone(self.finished("unknown"))   # nothing is undone, so the console can say the row stays

    def test_a_run_that_will_not_stop_leaves_the_row_on_the_list(self):
        sid = self.open(GREEN, kind="bg")
        self.park_record(sid)
        ended = self.ends(sid, stops=False)
        self.assertEqual((ended.stopped, self.stopped), (False, ["run1"]))
        self.assertIsNone(self.note(sid))       # a hidden row whose session can still act is what `d` ends
        self.assertIsNone(self.finished(sid))   # and all of it happens or none of it: the record stays open too


if __name__ == "__main__":
    unittest.main()
