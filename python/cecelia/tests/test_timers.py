"""Tests for `cecelia.effectiveness.timers` — `pixi run install-timers`.

No test reaches the real `systemctl`: the runner is a fake, and every path is a temp folder.
Run with `pixi run test-py`.
"""
from __future__ import annotations

import io
import pathlib
import subprocess
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness import timers


class FakeSystemctl:
    def __init__(self, rc: int = 0):
        self.rc, self.calls = rc, []

    def __call__(self, argv, **kw):
        self.calls.append(argv[1:])
        return subprocess.CompletedProcess(argv, self.rc, "", "boom" if self.rc else "")


class InstallTimersTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = pathlib.Path(tmp.name)
        self.worktree, self.dest = root / "judge-worktree", root / "systemd-user"
        self.units = self.worktree / timers.UNITS_SUBDIR
        self.units.mkdir(parents=True)
        for name in ("park-resume.service", "park-resume.timer", "weekly-judge.service", "weekly-judge.timer", "README.md"):
            (self.units / name).write_text(name, encoding="utf-8")
        p = mock.patch.object(timers.shutil, "which", return_value="/bin/systemctl")
        p.start()
        self.addCleanup(p.stop)

    def install(self, fake: FakeSystemctl, **kw) -> tuple[int, str]:
        out = io.StringIO()
        rc = timers.install(self.worktree, self.dest, run=fake, out=out, **kw)
        return rc, out.getvalue()

    def test_copies_become_links_into_the_worktree_and_timers_are_enabled(self):
        self.dest.mkdir()
        (self.dest / "park-resume.timer").write_text("old copy", encoding="utf-8")
        drop_in = self.dest / "weekly-judge.service.d"
        drop_in.mkdir()
        fake = FakeSystemctl()
        rc, _ = self.install(fake)
        self.assertEqual(rc, 0)
        names = sorted(p.name for p in self.dest.iterdir() if p.is_symlink())
        self.assertEqual(names, ["park-resume.service", "park-resume.timer", "weekly-judge.service", "weekly-judge.timer"])
        self.assertEqual((self.dest / "park-resume.timer").read_text(encoding="utf-8"), "park-resume.timer")   # main's, not the copy
        self.assertTrue(drop_in.is_dir())   # a drop-in folder stays
        self.assertEqual(fake.calls, [["--user", "daemon-reload"],
                                      ["--user", "enable", "--now", "park-resume.timer", "weekly-judge.timer"]])

    def test_a_link_follows_the_worktree_after_a_reset(self):
        self.install(FakeSystemctl())
        (self.units / "park-resume.timer").write_text("main moved", encoding="utf-8")
        self.assertEqual((self.dest / "park-resume.timer").read_text(encoding="utf-8"), "main moved")

    def test_running_again_changes_nothing(self):
        self.install(FakeSystemctl())
        out = io.StringIO()
        self.assertEqual(timers.link_units(timers.unit_files(self.worktree), self.dest, out=out), [])

    def test_dry_run_touches_nothing(self):
        fake = FakeSystemctl()
        rc, out = self.install(fake, dry_run=True)
        self.assertEqual(rc, 0)
        self.assertIn("would link", out)
        self.assertFalse(self.dest.exists())
        self.assertEqual(fake.calls, [])

    def test_a_unit_main_removed_is_stopped_disabled_and_unlinked_before_the_reload(self):
        self.install(FakeSystemctl())
        (self.units / "park-resume.timer").unlink()   # retired on main; the reset removed it
        stranger = self.dest / "other.timer"   # someone else's broken link: not ours to touch
        stranger.symlink_to(self.worktree.parent / "elsewhere" / "other.timer")
        fake = FakeSystemctl()
        rc, out = self.install(fake)
        self.assertEqual(rc, 0)
        self.assertFalse((self.dest / "park-resume.timer").is_symlink())
        self.assertTrue(stranger.is_symlink())
        self.assertEqual(fake.calls[:3], [["--user", "stop", "park-resume.timer"], ["--user", "disable", "park-resume.timer"],
                                          ["--user", "daemon-reload"]])
        self.assertIn("retired  park-resume.timer", out)

    def test_links_only_enables_nothing(self):
        # the sync after each reset: a timer the maintainer disabled by hand stays off
        fake = FakeSystemctl()
        rc, out = self.install(fake, links_only=True)
        self.assertEqual(rc, 0)
        self.assertTrue((self.dest / "weekly-judge.timer").is_symlink())
        self.assertEqual(fake.calls, [["--user", "daemon-reload"]])
        self.assertNotIn("timers on", out)

    def test_no_worktree_or_a_failed_systemctl_says_so(self):
        out = io.StringIO()
        self.assertEqual(timers.install(self.worktree.parent / "missing", self.dest, run=FakeSystemctl(), out=out), 2)
        self.assertIn("judge worktree", out.getvalue())
        rc, out2 = self.install(FakeSystemctl(rc=1))
        self.assertEqual(rc, 1)
        self.assertIn("daemon-reload failed", out2)



class UnitPathTest(unittest.TestCase):
    """Every judge unit that sets PATH reaches the repo's Node through fnm, ahead of /usr/bin.

    pixi has no nodejs: a pass that ends in `judge-review --auto` runs `bootstrap-worktree` (`npm ci`)
    and fix sessions that run vitest, and the system's /usr/bin/node is older than `.node-version`.
    """
    FNM = "%h/.local/share/fnm/aliases/default/bin"

    def test_every_unit_path_puts_fnm_before_the_system_node(self):
        units = sorted((pathlib.Path(__file__).resolve().parents[3] / timers.UNITS_SUBDIR).glob("*.service"))
        self.assertTrue(units)
        for unit in units:
            for line in unit.read_text(encoding="utf-8").splitlines():
                if line.startswith("Environment=PATH="):
                    path = line.removeprefix("Environment=PATH=").split(":")
                    with self.subTest(unit=unit.name):
                        self.assertIn(self.FNM, path)
                        self.assertLess(path.index(self.FNM), path.index("/usr/bin"))


if __name__ == "__main__":
    unittest.main()
