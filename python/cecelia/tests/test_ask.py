"""Tests for `cecelia.effectiveness.ask` — `pixi run ask`, and the ask records it adds to `park.py`.

No test reaches the real `claude`, `gh`, `pixi` or clipboard: the runner is a fake and `merged` is
patched. The fake's `claude --bg -n <name>` output and `claude agents --json` entry are copied from
Claude Code 2.1.336's real output (a throwaway Haiku session started in a worktree, 2026-12-04).

Design: docs/todo/ASK_QUEUE_PLAN.md (P1). Run with `pixi run test-py`.
"""
from __future__ import annotations

import io
import json
import pathlib
import subprocess
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness import ask, park
from cecelia.tests.test_park import CrashingClaude, quiet_starts

SID = "be343c05-b9bc-429e-a169-fbeec8fdf28e"
#: `claude --bg -n ask-probe "<prompt>"`'s stdout, as 2.1.336 prints it.
STARTED = ("Starting background service…\nbackgrounded · be343c05 · ask-probe\n"
           "  claude agents             list sessions\n  claude attach be343c05    open in this terminal\n")


def agent(name: str, **kw) -> dict:
    """One `claude agents --json` entry, as 2.1.336 lists the session it just started."""
    return {"pid": 147855, "id": "be343c05", "cwd": "/ws/cecelia-ask-x", "kind": "background",
            "startedAt": 1796349181948, "sessionId": SID, "name": name, "status": "idle", "state": "done", **kw}


class FakeRun:
    """`claude` (agents lists whatever was started), `pixi run bootstrap-worktree` (makes the
    folder), and the clipboard readers."""

    def __init__(self, root: pathlib.Path, *, clip: bytes = b"", worktree_rc: int = 0, live: list[dict] | None = None):
        self.root, self.clip, self.worktree_rc, self.calls = root, clip, worktree_rc, []
        self.live = list(live or [])

    def __call__(self, argv, **kw):
        self.calls.append((list(argv), kw.get("cwd")))
        if argv[:3] == ["pixi", "run", "bootstrap-worktree"]:
            if self.worktree_rc == 0:
                (self.root.parent / f"cecelia-{argv[3]}").mkdir()
            return subprocess.CompletedProcess(argv, self.worktree_rc, None, None)
        if argv[0] in ("wl-paste", "xclip"):
            return subprocess.CompletedProcess(argv, 0 if self.clip else 1, self.clip, b"")
        if argv[1:3] == ["agents", "--json"]:
            return subprocess.CompletedProcess(argv, 0, json.dumps(self.live), "")
        if argv[1] == "--bg":
            if argv[2] == "-n":
                self.live.append(agent(argv[3]))
            return subprocess.CompletedProcess(argv, 0, STARTED, "")
        if argv[1] == "stop":
            self.live = [a for a in self.live if a["id"] != argv[2]]
        return subprocess.CompletedProcess(argv, 0, "", "")

    def claude(self) -> list[tuple[list[str], str | None]]:
        return [(a[1:], cwd) for a, cwd in self.calls if a[0] == "/bin/claude" and a[1:3] != ["agents", "--json"]]


class AskTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        base = pathlib.Path(tmp.name)
        self.dir, self.repo = base / "parked", base / "ws" / "cecelia"
        self.repo.mkdir(parents=True)
        self.home = base / "home"
        quiet_starts(self, self.home)
        self.shots = base / "asks"
        for p in (mock.patch.object(park, "resolve_claude_bin", return_value="/bin/claude"),
                  mock.patch.object(park, "merged", return_value=False),
                  mock.patch.object(ask, "git_output", return_value=str(self.repo)),
                  mock.patch.object(ask, "asks_dir", return_value=self.shots),
                  mock.patch.object(ask.shutil, "which", side_effect=lambda c: f"/usr/bin/{c}"),
                  # a minute per stamp: an answer comes after the start, never in the same second
                  mock.patch.object(park, "_now", side_effect=(f"2026-12-04T{10 + i // 60:02d}:{i % 60:02d}:00+11:00"
                                                               for i in range(1000)))):
            p.start()
            self.addCleanup(p.stop)

    def ask(self, fake: FakeRun, text: str = "the legend overlaps the plot", **kw) -> tuple[int, str, dict]:
        out = io.StringIO()
        rc = ask.new_ask(text, run=fake, folder=self.dir, out=out, **kw)
        recs = park.load(self.dir)
        return rc, out.getvalue(), recs[0] if recs else {}

    def test_an_ask_starts_a_named_session_in_its_own_worktree_on_its_own_branch(self):
        fake = FakeRun(self.repo)
        rc, out, rec = self.ask(fake)
        self.assertEqual(rc, 0)
        name, wt = rec["name"], str((self.repo.parent / f"cecelia-{rec['name']}").resolve())
        self.assertEqual((name, rec["branch"], rec["worktree"], rec["ask_kind"]), (f"ask-{rec['ask']}", name, wt, park.ASK_BUG))
        self.assertEqual(fake.calls[0], (["pixi", "run", "bootstrap-worktree", name], str(self.repo)))
        (argv, cwd), = fake.claude()
        self.assertEqual((argv[:3], cwd), (["--bg", "-n", name], wt))
        # the ask first, then the branch it stays on, then park's release line, last
        self.assertTrue(argv[3].startswith("the legend overlaps the plot\n\n"))
        self.assertTrue(argv[3].endswith(f"Work in {wt} on branch `{name}`; don't create another branch. {park.told(park.DEFAULT_MESSAGE)}"))
        self.assertEqual(rec["session"], SID)   # looked up by the short id `--bg` printed
        self.assertFalse(park.waiting(rec))      # the start is a release: 20:00 never sends it again
        self.assertIn("claude attach be343c05", out)
        self.assertEqual(park.released_texts(SID, self.dir), {" ".join(argv[3].split("\n\n", 1)[1].split())})

    def test_park_waits_for_the_release_and_starts_it_then(self):
        fake = FakeRun(self.repo)
        rc, out, rec = self.ask(fake, later=True)
        self.assertEqual((rc, fake.claude(), rec["session"]), (0, [], ""))
        self.assertTrue(park.waiting(rec))
        self.assertIn("20:00", out)
        park.release(self.dir, run=fake, out=io.StringIO())
        self.assertEqual([a[:3] for a, _ in fake.claude()], [["--bg", "-n", rec["name"]]])
        self.assertEqual(park.load(self.dir)[0]["session"], SID)
        park.release(self.dir, run=fake, out=io.StringIO())   # started once is started
        self.assertEqual(len(fake.claude()), 1)

    def test_an_ask_whose_start_crashes_stays_parked_for_the_release(self):
        fake = FakeRun(self.repo)
        rc, out, rec = self.ask(CrashingClaude(fake, self.home, "be343c05"))
        self.assertEqual((rc, rec["releases"], rec["session"]), (1, [], ""))
        self.assertTrue(park.waiting(rec))

    def test_one_file_per_ask_for_its_whole_life(self):
        fake = FakeRun(self.repo)
        _, _, rec = self.ask(fake)
        self.assertEqual([p.name for p in self.dir.glob("*.json")], [f"{rec['ask']}.json"])
        # parked again from its attached window: the same record, its ask fields kept
        again = park.park_record(SID, cwd=rec["cwd"], worktree=rec["worktree"], branch=rec["branch"], name="",
                                 message=park.DEFAULT_MESSAGE, now="2099-01-01T00:00:00+11:00", folder=self.dir)
        park.save(again, self.dir)
        self.assertEqual([p.name for p in self.dir.glob("*.json")], [f"{rec['ask']}.json"])
        self.assertEqual((again["ask"], again["ask_kind"], again["name"]), (rec["ask"], park.ASK_BUG, rec["name"]))

    def test_a_failed_worktree_starts_nothing_and_leaves_no_record(self):
        fake = FakeRun(self.repo, worktree_rc=1)
        rc, out, rec = self.ask(fake)
        self.assertEqual((rc, rec, fake.claude()), (1, {}, []))
        self.assertIn("nothing started", out)

    def test_screenshots_are_copied_outside_the_repo_and_named_by_path(self):
        src = self.repo.parent / "shot.PNG"
        src.write_bytes(b"\x89PNG one")
        fake = FakeRun(self.repo, clip=b"\x89PNG two")
        _, _, rec = self.ask(fake, images=[str(src)], clip=True)
        folder = self.shots / rec["ask"]
        self.assertEqual(((folder / "1.png").read_bytes(), (folder / "clip.png").read_bytes()), (b"\x89PNG one", b"\x89PNG two"))
        self.assertEqual(rec["prompt"].splitlines()[1:], [f"[Image: {folder / '1.png'}]", f"[Image: {folder / 'clip.png'}]"])

    def test_an_empty_clipboard_or_a_missing_image_stops_before_the_worktree(self):
        for kw in ({"clip": True}, {"images": ["/nonexistent.png"]}):
            with self.subTest(**kw):
                fake = FakeRun(self.repo)
                rc, out, _ = self.ask(fake, **kw)
                self.assertEqual((rc, park.load(self.dir)), (2, []))
                self.assertNotIn("bootstrap-worktree", str(fake.calls))

    def test_an_answer_goes_now_and_stays_in_the_ledger(self):
        fake = FakeRun(self.repo)
        _, _, rec = self.ask(fake)
        fake.live = [agent(rec["name"])]   # stopped on its question, idle in the background
        out = io.StringIO()
        self.assertEqual(ask.answer(rec["ask"], "use the default colours", run=fake, folder=self.dir, out=out), 0)
        self.assertEqual(fake.claude()[-2:], [(["stop", "be343c05"], None),
                                              (["--bg", "--resume", SID, "use the default colours"], rec["worktree"])])
        rec = park.load(self.dir)[0]
        self.assertEqual(rec["releases"][-1]["answer"], True)
        self.assertNotIn("use the default colours", park.released_texts(SID, self.dir))   # his words, kept
        self.assertNotIn("answering", rec)

    def test_an_answer_to_a_busy_session_waits_for_the_release_and_is_still_marked_his(self):
        fake = FakeRun(self.repo)
        _, _, rec = self.ask(fake)
        fake.live = [agent(rec["name"], status="busy")]
        park.save({**rec, "start_failed": "crashed on start: x", "copies": park.MAX_COPIES}, self.dir)
        out = io.StringIO()
        ask.answer(f"ask-{rec['ask']}", "use the default colours", run=fake, folder=self.dir, out=out)
        self.assertIn("20:00", out.getvalue())
        self.assertTrue(park.waiting(park.load(self.dir)[0]))
        self.assertEqual(park.failed_starts(park.load(self.dir)), [])   # that was the last run's start
        fake.live = [agent(rec["name"])]
        park.release(self.dir, run=fake, out=io.StringIO())
        self.assertEqual(park.load(self.dir)[0]["releases"][-1]["answer"], True)

    def test_an_answer_to_an_ask_not_started_or_unknown_is_refused(self):
        fake = FakeRun(self.repo)
        _, _, rec = self.ask(fake, later=True)
        for ref in (rec["ask"], "nope"):
            with self.subTest(ref=ref):
                self.assertEqual(ask.answer(ref, "x", run=fake, folder=self.dir, out=io.StringIO()), 1)
        self.assertEqual(fake.claude(), [])

    def test_an_answer_finds_a_session_whose_id_was_not_listed_at_the_start(self):
        fake = FakeRun(self.repo)
        _, _, rec = self.ask(fake)
        rec["session"] = ""   # `claude agents --json` didn't list it yet when it started
        park.save(rec, self.dir)
        fake.live = [agent(rec["name"])]
        self.assertEqual(ask.answer(rec["ask"], "use the default colours", run=fake, folder=self.dir, out=io.StringIO()), 0)
        self.assertEqual(fake.claude()[-1][0], ["--bg", "--resume", SID, "use the default colours"])
        self.assertEqual(park.load(self.dir)[0]["session"], SID)

    def test_a_start_whose_id_is_listed_late_still_gets_its_session(self):
        fake = FakeRun(self.repo)
        real = fake.__call__
        looks = []

        def slow_daemon(argv, **kw):   # the first look comes back empty
            if argv[1:3] == ["agents", "--json"] and fake.claude() and not looks:
                looks.append(1)
                return subprocess.CompletedProcess(argv, 0, "[]", "")
            return real(argv, **kw)
        with mock.patch.object(park.time, "sleep") as slept:
            _, _, rec = self.ask(slow_daemon)
        self.assertEqual((rec["session"], slept.call_count), (SID, 1))

    def test_finish_and_a_re_park_find_an_ask_saved_without_its_session(self):
        fake = FakeRun(self.repo)
        _, _, rec = self.ask(fake)
        rec["session"] = ""
        park.save(rec, self.dir)
        # parked from its attached window: the same record, found by its name
        again = park.park_record(SID, cwd=rec["cwd"], worktree=rec["worktree"], branch=rec["branch"], name=rec["name"],
                                 message=park.DEFAULT_MESSAGE, now="2099-01-01T00:00:00+11:00", folder=self.dir)
        self.assertEqual((again["ask"], len(again["releases"])), (rec["ask"], 1))
        # the night tidy fills the id from the list, so it stops the run it says it stopped
        park.merged.return_value = True
        fake.live = [agent(rec["name"])]
        park.finish(self.dir, run=fake, out=io.StringIO())
        self.assertEqual(fake.claude()[-1][0], ["stop", "be343c05"])
        self.assertEqual(park.load(self.dir)[0]["session"], SID)

    def test_the_ledger_finds_an_ask_saved_without_its_session_by_the_live_sessions_name(self):
        fake = FakeRun(self.repo)
        _, _, rec = self.ask(fake)
        texts = park.released_texts(SID, self.dir)
        rec["session"] = ""
        park.save(rec, self.dir)
        with mock.patch.object(park, "session_name", return_value="cecelia-47"):
            self.assertEqual(park.released_texts(SID, self.dir), set())
        with mock.patch.object(park, "session_name", return_value=rec["name"]):
            self.assertEqual(park.released_texts(SID, self.dir), texts)
        # kept: a rescan after the session exited still finds it
        with mock.patch.object(park, "session_name", return_value=None):
            self.assertEqual(park.released_texts(SID, self.dir), texts)

    def test_a_plain_parked_session_is_unchanged(self):
        rec = park.park_record("ed431782-41f2-4903-b1bf-bcb0e5e08164", cwd="/ws", worktree="/ws/wt", branch="fix/x",
                               name="cecelia-47", message=park.DEFAULT_MESSAGE, now="2026-12-03T11:00:00+11:00", folder=self.dir)
        self.assertNotIn("ask_kind", rec)
        park.save(rec, self.dir)
        self.assertEqual([p.name for p in self.dir.glob("*.json")], ["ed431782-41f2-4903-b1bf-bcb0e5e08164.json"])


if __name__ == "__main__":
    unittest.main()
