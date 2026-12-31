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


class CloseDoneTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = pathlib.Path(tmp.name)
        self.home, self.proc = self.root / "claude", self.root / "proc"
        (self.home / "sessions").mkdir(parents=True)
        self.records, self.notes, self.killed = [], {}, []
        self.opened = []
        self.merged = [{"number": 7, "mergedAt": ago(6), "baseRefName": "main"}]
        for target, value in ((cd, {"origin_slug": lambda: REPO, "recent_prs": lambda **_k: self.opened,
                                    "merged_prs_since": lambda *_a, **_k: self.merged, "pr_url_state": lambda _u: self.elsewhere}),
                              (cd.park, {"load": lambda: self.records, "released_texts": lambda _s: {cd.park.DEFAULT_MESSAGE}}), (cd.work, {"load_notes": lambda: self.notes})):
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


if __name__ == "__main__":
    unittest.main()
