"""Tests for `cecelia.effectiveness.open_sessions` — the open Claude Code sessions, kept across a reboot.

A fake `~/.claude` and `/proc`: a session is live when its pid's start time matches its session file, and a
reboot is a new boot id with no process left. Run with `pixi run test-py`.
"""
from __future__ import annotations

import datetime as dt
import io
import json
import os
import pathlib
import re
import shutil
import subprocess
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness import night, open_sessions as osess
from cecelia.tests.test_park import quiet_starts

T0 = dt.datetime(2026, 12, 30, 10, 0, tzinfo=dt.timezone(dt.timedelta(hours=11)))


def hours(n: float) -> dt.datetime:
    return T0 + dt.timedelta(hours=n)


class OpenSessionsTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = pathlib.Path(tmp.name)
        self.home, self.proc, self.folder = self.root / "claude", self.root / "proc", self.root / "open"
        (self.home / "sessions").mkdir(parents=True)
        self.where = {"home": self.home, "proc": self.proc, "folder": self.folder}
        env = {k: v for k, v in os.environ.items() if k != "CLAUDE_CODE_SESSION_ID"}
        env.update(CECELIA_EFFECTIVENESS_LOG=str(self.root / "events.jsonl"), XDG_CACHE_HOME=str(self.root / "cache"))
        patch = mock.patch.dict(os.environ, env, clear=True)
        patch.start()
        self.addCleanup(patch.stop)
        self.boot("boot-1")

    def boot(self, name: str) -> None:
        """A reboot: no process survives, the session files do (nothing removes them when the power goes)."""
        shutil.rmtree(self.proc, ignore_errors=True)
        path = self.proc / "sys/kernel/random/boot_id"
        path.parent.mkdir(parents=True)
        path.write_text(name + "\n", encoding="utf-8")

    def open(self, pid: int, name: str, *, status: str = "idle", kind: str = "interactive", transcript: bool = True,
             model: str = "claude-opus-5-6", **meta) -> str:
        sid = f"{name}-0001"
        (self.proc / str(pid)).mkdir()
        (self.proc / str(pid) / "stat").write_text(f"{pid} (claude) S 1 " + "0 " * 17 + "777 0", encoding="utf-8")
        (self.home / "sessions" / f"{pid}.json").write_text(json.dumps(
            {"pid": pid, "sessionId": sid, "procStart": "777", "cwd": "/ws", "name": name, "status": status,
             "kind": kind, "entrypoint": "cli", **meta}), encoding="utf-8")
        if transcript:
            path = self.home / "projects" / "-ws" / f"{sid}.jsonl"
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(json.dumps({"type": "assistant", "cwd": "/ws/worktree", "message": {
                "model": model, "content": [{"type": "text", "text": "Done."}]}}) + "\n", encoding="utf-8")
        return sid

    def close(self, pid: int) -> None:
        shutil.rmtree(self.proc / str(pid))
        (self.home / "sessions" / f"{pid}.json").unlink()

    def save(self, h: float, **kw):
        return osess.save(now=hours(h), **self.where, **kw)

    def waiting(self, h: float) -> list[str]:
        return [r["name"] for r in osess.before_reboot(now=hours(h), **self.where)]

    def test_what_was_open_before_the_reboot_is_listed_after_it(self):
        self.open(11, "plots")
        self.open(12, "drawing", kind="bg", model="claude-haiku-5-5")
        self.save(0)
        self.assertEqual(self.waiting(0), [])   # still running
        self.boot("boot-2")
        self.save(1)   # the tick after login finds nothing open, and must not lose the list
        got = {r["name"]: r for r in osess.before_reboot(now=hours(1), **self.where)}
        self.assertEqual(set(got), {"plots", "drawing"})
        # the launch folder, not the worktree it worked in: a resume finds its transcript from there
        self.assertEqual((got["plots"]["cwd"], got["plots"]["kind"]), ("/ws", "window"))
        self.assertEqual((got["drawing"]["model"], got["drawing"]["kind"]), ("claude-haiku-5-5", "background"))

    def test_a_session_closed_before_the_last_save_is_not_listed(self):
        self.open(11, "plots")
        self.open(12, "finished")
        self.save(0)
        self.close(12)
        self.save(0.25)
        self.boot("boot-2")
        self.assertEqual(self.waiting(1), ["plots"])

    def test_windows_closed_after_pause_stay_on_the_list(self):
        self.open(11, "plots")
        self.open(12, "drawing")
        self.save(0, pausing=True)
        self.close(12)
        self.save(0.25)   # a tick while the windows are being closed
        self.boot("boot-2")
        self.assertEqual(sorted(self.waiting(1)), ["drawing", "plots"])

    def test_a_pause_with_no_reboot_wears_off(self):
        self.open(11, "plots")
        self.open(12, "drawing")
        self.save(0, pausing=True)
        self.close(12)
        self.save(13)
        self.boot("boot-2")
        self.assertEqual(self.waiting(14), ["plots"])

    def test_one_opened_again_leaves_the_list_even_once_closed(self):
        self.open(11, "plots")
        self.open(12, "drawing")
        self.save(0)
        self.boot("boot-2")
        self.open(21, "plots")
        self.assertEqual(self.waiting(1), ["drawing"])
        self.save(1)
        self.close(21)
        self.open(22, "other")
        self.save(2)
        self.assertEqual(self.waiting(2), ["drawing"])

    def test_one_not_opened_survives_a_second_reboot_for_two_weeks(self):
        self.open(11, "plots")
        self.open(12, "drawing")
        self.save(0)
        self.boot("boot-2")
        self.open(21, "plots")
        self.save(1)
        self.boot("boot-3")
        self.assertEqual(self.waiting(2), ["plots", "drawing"])   # newest boot first
        self.assertEqual(self.waiting(24 * 14 + 0.5), ["plots"])

    def test_sessions_that_cannot_be_opened_again_are_left_out(self):
        self.open(11, "empty", transcript=False)
        self.open(12, "spare", kind="bg", spare=True)
        self.open(13, "reviewer", entrypoint="sdk-cli")
        self.assertEqual(self.save(0), [])
        self.assertFalse(self.folder.exists())

    def test_the_model_is_found_behind_a_long_idle_tail(self):
        self.open(11, "plots")
        path = self.home / "projects" / "-ws" / "plots-0001.jsonl"
        with path.open("a", encoding="utf-8") as f:
            f.writelines(json.dumps({"type": "system", "cwd": "/ws", "content": "x" * 1000}) + "\n" for _ in range(200))
        self.assertEqual(self.save(0)[0]["model"], "claude-opus-5-6")

    def test_without_proc_nothing_is_saved(self):
        shutil.rmtree(self.proc)
        self.assertIsNone(self.save(0))
        self.assertEqual(self.waiting(1), [])

    def test_pause_names_what_a_reboot_would_interrupt(self):
        self.open(11, "plots")
        self.open(12, "drawing", status="shell")
        caller = self.open(13, "here", status="busy")
        self.open(14, "thinking", status="busy")
        out = io.StringIO()
        with mock.patch.dict(os.environ, {"CLAUDE_CODE_SESSION_ID": caller}):
            self.assertEqual(osess.pause(out, **self.where), 0)
        text = out.getvalue()
        self.assertIn("saved 4 open sessions", text)
        self.assertIn("interrupt 2:", text)
        self.assertIn("drawing: a background command is running", text)
        self.assertIn("thinking: working", text)

    def test_only_a_session_the_reboot_cut_off_is_told_to_go_on(self):
        self.open(11, "plots")
        self.open(12, "drawing", status="shell")
        self.open(13, "thinking", status="busy")
        caller = self.open(14, "here", status="busy")
        with mock.patch.dict(os.environ, {"CLAUDE_CODE_SESSION_ID": caller}):
            self.save(0, pausing=True)
        self.boot("boot-2")
        self.ends("thinking", self.TOOL)
        got = {r["name"]: osess.go_on(r, self.home) for r in osess.before_reboot(now=hours(1), **self.where)}
        self.assertEqual((got["plots"], got["here"], osess.go_on({"session": "saved before `cut`"}, self.home)), ("", "", ""))
        self.assertIn("last ran: a background command is running.", got["drawing"])
        self.assertIn("last ran: working.", got["thinking"])

    TOOL = {"type": "assistant", "message": {"stop_reason": "tool_use", "content": [{"type": "tool_use"}]}}

    def ends(self, name, *entries):
        path = self.home / "projects" / "-ws" / f"{name}-0001.jsonl"
        path.write_text("".join(json.dumps(e) + "\n" for e in entries), encoding="utf-8")

    def test_the_transcript_outranks_the_last_save_on_whether_a_turn_was_cut_off(self):
        def user(text, **kw):
            return {"type": "user", "message": {"content": text}, **kw}
        done = {"type": "assistant", "message": {"stop_reason": "end_turn", "content": [{"type": "text", "text": "Done."}]}}
        result = user([{"type": "tool_result", "content": "ok"}])
        left = [user("<command-name>/exit</command-name>"), user("<local-command-stdout>Bye!</local-command-stdout>")]
        summary = user("This session is being continued", isCompactSummary=True)
        dialog = {"type": "assistant", "message": {"stop_reason": "tool_use", "content": [
            {"type": "tool_use", "name": "AskUserQuestion"}]}}
        self.open(11, "plots")
        for entries, cut in (([done], False), ([self.TOOL], True), ([self.TOOL, result], True), ([done, user("go ahead")], True),
                             ([done, *left], False), ([done, user("<bash-input>pixi run pause</bash-input>"), user("<bash-stdout>saved</bash-stdout>")], False), ([self.TOOL, *left], True), ([done, user("x", isMeta=True)], False),
                             ([self.TOOL, user("[Request interrupted by user for tool use]")], False),
                             ([dialog], False), ([self.TOOL, summary], None), ([done, summary, *left], None), ([], None)):   # None: as saved
            self.ends("plots", *entries)
            for saved in ("", "working"):
                with self.subTest(entries=entries, saved=saved):
                    self.assertEqual(osess.cut_off({"session": "plots-0001", "cut": saved}, self.home),
                                     saved if cut is None else "working" if cut else "")

    def test_a_command_running_beside_a_question_waits_for_the_answer(self):
        rec = {"session": "gone", "cut": "a background command is running"}
        self.assertEqual(osess.go_on({**rec, "asks": ["Merge it?"]}, self.home), "")
        self.assertIn("rebooted", osess.go_on({**rec, "asks": []}, self.home))

    def test_reopen_keeps_the_model_of_a_window_and_never_resumes_a_running_session(self):
        self.open(11, "plots")
        self.save(0)
        self.boot("boot-2")
        rec, = osess.before_reboot(now=hours(1), **self.where)
        quiet_starts(self, self.home)
        ran = []

        def run(argv, says="backgrounded · plots-00", **kw):
            ran.append((argv[1:], kw.get("cwd")))
            return subprocess.CompletedProcess(argv, 0 if says else 1, says, "No conversation found")
        at = {"run": run, "home": self.home, "proc": self.proc}
        resume = ["--bg", "--resume", "plots-0001"]
        with mock.patch.object(osess.park, "_BACKGROUNDED", re.compile(r"backgrounded · (\S+)")):   # this test's ids aren't hex
            self.assertIsNone(osess.reopen(rec, "claude", **at))
            self.assertEqual(ran.pop(), ([*resume, "--model", "claude-opus-5-6"], "/ws"))
            self.assertIsNone(osess.reopen(rec, "claude", "go on", **at))
            self.assertEqual(ran.pop()[0][-3:], ["--model", "claude-opus-5-6", "go on"])
            job = self.home / "jobs" / "plots-00"   # it was in the background before: a flag would copy it
            job.mkdir(parents=True)
            self.assertIsNone(osess.reopen(rec, "claude", **at))
            self.assertEqual(ran.pop(), (resume, "/ws"))
            said = osess.reopen(rec, "claude", **{**at, "run": lambda a, **kw: run(a, "", **kw)})
            self.assertEqual(said, "No conversation found")
            for detail, told in (("out of memory", "crashed on start: out of memory"),
                                 ("Claude Code is updating", osess.park.RESTART_SERVICE)):
                (job / "state.json").write_text(json.dumps(
                    {"state": "failed", "detail": detail, "updatedAt": "2099-01-01T00:00:00Z"}), encoding="utf-8")
                self.assertIn(told, osess.reopen(rec, "claude", **at))   # `claude --bg` itself exits 0
            (job / "state.json").unlink()
            ran.clear()
            copies = {**at, "run": lambda a, **kw: run(a, "[]" if a[1] == "agents" else "backgrounded · other", **kw)}
            with mock.patch.object(osess.park, "resolve_claude_bin", return_value="claude"):   # none on CI
                self.assertIn("a copy (other), which is stopped again", osess.reopen(rec, "claude", **copies))
            self.assertIn(["stop", "other"], [argv for argv, _ in ran])
        ran.clear()
        self.open(21, "plots")
        self.assertIn("in a window", osess.reopen(rec, "claude", **at))
        self.close(21)
        self.open(22, "plots", kind="bg")
        self.assertIsNone(osess.reopen(rec, "claude", **at))   # attach can open it as it is
        self.assertEqual(ran, [])

    def test_one_whose_conversation_was_removed_is_not_listed(self):
        self.open(11, "plots")
        self.save(0)
        self.boot("boot-2")
        (self.home / "projects" / "-ws" / "plots-0001.jsonl").unlink()
        self.assertEqual(self.waiting(1), [])

    def test_the_list_gives_the_command_that_opens_each(self):
        self.open(11, "plots")
        self.save(0)
        self.boot("boot-2")
        out = io.StringIO()
        osess.show(out, now=hours(1), **self.where)
        self.assertIn("cd /ws && claude --resume plots-0001 --model claude-opus-5-6", out.getvalue())

    def test_the_night_tick_saves_and_a_failed_save_does_not_stop_it(self):
        for error in (None, ValueError("bad file")):
            with mock.patch.object(osess, "save", side_effect=error) as save, \
                    mock.patch.object(night, "upkeep"), mock.patch.object(night, "tick") as tick, \
                    mock.patch("cecelia.effectiveness.close_done.close_done", side_effect=error) as close, \
                    mock.patch("sys.stdout", io.StringIO()):
                self.assertEqual(night.main([]), 0)
            save.assert_called_once_with()
            close.assert_called_once_with()
            tick.assert_called_once_with()


if __name__ == "__main__":
    unittest.main()
