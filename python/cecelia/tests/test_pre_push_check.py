"""Tests for `scripts/pre_push_check.py` — the pre-push hook that stops a merged PR's branch coming back.
The PR lookup is passed in, so no test reaches GitHub."""
from __future__ import annotations

import importlib.util
import os
import pathlib
import subprocess
import sys
import tempfile
import unittest

_REPO = pathlib.Path(__file__).resolve().parents[3]
_spec = importlib.util.spec_from_file_location("pre_push_check", _REPO / "scripts" / "pre_push_check.py")
H = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = H
_spec.loader.exec_module(H)

NEW, OLD, ZERO = "a" * 40, "b" * 40, "0" * 40


def push(branch, sha=NEW):
    return [f"refs/heads/local {sha} refs/heads/{branch} {ZERO}"]


def lookup(**by_branch):
    return lambda b: by_branch.get(b.replace("/", "_"), [])


class RefusalsTest(unittest.TestCase):
    def test_new_commits_on_a_merged_prs_branch_are_refused(self):
        msgs = H.refusals(push("feat/x"), lookup(feat_x=[{"number": 9, "state": "MERGED", "headRefOid": OLD}]))
        self.assertEqual(len(msgs), 1)
        self.assertIn("PR #9", msgs[0])
        self.assertIn("merged", msgs[0])

    def test_a_closed_pr_counts_too(self):
        self.assertTrue(H.refusals(push("x"), lookup(x=[{"number": 1, "state": "CLOSED", "headRefOid": OLD}])))

    def test_open_pr_no_pr_and_gh_failing_all_pass(self):
        open_ = [{"number": 1, "state": "MERGED", "headRefOid": OLD}, {"number": 2, "state": "OPEN", "headRefOid": OLD}]
        self.assertEqual(H.refusals(push("x"), lookup(x=open_)), [])
        self.assertEqual(H.refusals(push("x"), lookup()), [])
        self.assertEqual(H.refusals(push("x"), lambda b: None), [])

    def test_re_pushing_the_merged_head_passes(self):
        self.assertEqual(H.refusals(push("x"), lookup(x=[{"number": 1, "state": "MERGED", "headRefOid": NEW}])), [])

    def test_deletes_and_tags_are_not_looked_up(self):
        def boom(_):
            raise AssertionError("looked up")
        lines = [f"(delete) {ZERO} refs/heads/x {OLD}", f"refs/tags/v1 {NEW} refs/tags/v1 {ZERO}"]
        self.assertEqual(H.refusals(lines, boom), [])


class FileRefusalTest(unittest.TestCase):
    def test_vendor_microscopy_and_weights_are_refused_anywhere(self):
        for p in ("data/mouse47.czi", "test-data/acquisition/x.lif", "a/b.ome.tif", "models/net.pth"):
            self.assertIsNotNone(H.file_refusal(p, 10), p)

    def test_array_data_passes_only_under_test_data(self):
        self.assertIsNone(H.file_refusal("test-data/projects/P/0/I/ccidImage.ome.zarr/0/0/0/0/0", 10))
        self.assertIsNone(H.file_refusal("test-data/graph-cross/T.h5ad", 10))
        self.assertIsNotNone(H.file_refusal("projects/P/0/I/ccidImage.ome.zarr/0/0/0", 10))
        self.assertIsNotNone(H.file_refusal("docs/todo/labelProps/B.h5ad", 10))

    def test_images_pass_only_where_a_page_or_the_app_shows_them(self):
        self.assertIsNone(H.file_refusal("user-docs/images/gating.png", 10))
        self.assertIsNone(H.file_refusal("frontend/public/icons/cecelia-16.png", 10))
        self.assertIsNone(H.file_refusal("user-docs/movies/tcell.mp4", 10))
        self.assertIn("MB", H.file_refusal("user-docs/movies/tcell.mp4", 3 * 1024 * 1024))
        self.assertIsNone(H.file_refusal("docs/todo/gui-audit/4kS67f_gate.jpg", 10))   # a plan's named evidence
        # the class this exists for: a new screenshot beside a plan, or a capture pasted anywhere
        self.assertIsNotNone(H.file_refusal("docs/todo/gui-audit/new_capture.jpg", 10))
        self.assertIsNotNone(H.file_refusal("frontend/public/screen.png", 10))
        self.assertIsNotNone(H.file_refusal("docs/demo.mp4", 10))

    def test_size_cap_spares_lockfiles(self):
        big = 3 * 1024 * 1024
        self.assertIn("MB", H.file_refusal("docs/ai-assist/EFFECTIVENESS.md", big))
        for p in ("pixi.lock", "frontend/package-lock.json", "app/Manifest.toml"):
            self.assertIsNone(H.file_refusal(p, big), p)

    def test_allow_takes_exact_paths_and_dir_prefixes(self):
        files = [("docs/todo/m/a.png", 1), ("docs/todo/m/b.png", 1), ("docs/todo/x.png", 1)]
        self.assertEqual(len(H.file_refusals(files)), 1)
        self.assertIn("3 file(s)", H.file_refusals(files)[0])
        self.assertIn("1 file(s)", H.file_refusals(files, ["docs/todo/m/"])[0])
        self.assertEqual(H.file_refusals(files, ["docs/todo/m/", "docs/todo/x.png"]), [])
        self.assertNotEqual(H.file_refusals(files, ["docs/todo/m"]), [])   # no slash = exact path only


class PushedFilesTest(unittest.TestCase):
    """A real repo and a bare remote: only commits the remote lacks count, and a file added then
    deleted on the branch still counts (the history carries it)."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        root = pathlib.Path(self.tmp.name)
        self.remote, self.repo = root / "remote.git", root / "repo"
        env = {**os.environ, "GIT_AUTHOR_NAME": "t", "GIT_AUTHOR_EMAIL": "t@t", "GIT_COMMITTER_NAME": "t",
               "GIT_COMMITTER_EMAIL": "t@t", "GIT_CONFIG_GLOBAL": os.devnull, "GIT_CONFIG_NOSYSTEM": "1"}
        self.git = lambda *a: subprocess.run(["git", *a], cwd=self.repo, env=env, check=True,
                                             capture_output=True, text=True).stdout.strip()
        subprocess.run(["git", "init", "-q", "--bare", str(self.remote)], check=True, env=env)
        self.repo.mkdir()
        self.git("init", "-q", "-b", "main")
        self.git("remote", "add", "origin", str(self.remote))
        self.commit("old.png", b"x")             # already on the remote: never looked at again
        self.git("push", "-q", "--no-verify", "origin", "main")

    def tearDown(self):
        self.tmp.cleanup()

    def commit(self, name, data):
        (self.repo / name).write_bytes(data)
        self.git("add", name)
        self.git("commit", "-q", "-m", name)

    def test_new_commits_only_and_deleted_files_still_count(self):
        self.commit("notes.md", b"hello")
        self.commit("leak.czi", b"\0" * 100)
        self.git("rm", "-q", "leak.czi")
        self.git("commit", "-q", "-m", "drop")
        head = self.git("rev-parse", "HEAD")
        files = dict(H.pushed_files([f"refs/heads/main {head} refs/heads/main {'0' * 40}"], "origin",
                                    cwd=str(self.repo)))
        self.assertEqual(files, {"notes.md": 5, "leak.czi": 100})
        self.assertIn("leak.czi", H.file_refusals(files.items())[0])

    def test_a_delete_push_reads_nothing(self):
        self.assertEqual(H.pushed_files([f"(delete) {'0' * 40} refs/heads/x {OLD}"], "origin", cwd=str(self.repo)), [])


class ConventionRefusalTest(unittest.TestCase):
    """The check runs a made-up test module in a throwaway repo, never this repo's own."""

    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.dir = pathlib.Path(tmp.name)
        self.git("init", "-q")
        self.head = self.commit("self.assertEqual([], ['the made-up place'])")

    def git(self, *args):
        return subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@t", *args], cwd=self.dir, check=True,
                              capture_output=True, text=True).stdout.strip()

    def write(self, line):
        (self.dir / "test_made_up.py").write_text(
            f"import unittest\nclass T(unittest.TestCase):\n    def test_it(self):\n        {line}\n", encoding="utf-8")

    def commit(self, line):
        self.write(line)
        self.git("add", "test_made_up.py")
        self.git("commit", "-q", "-m", "x")
        return self.git("rev-parse", "HEAD")

    def check(self, lines):
        return H.convention_refusals(lines, cwd=str(self.dir), tests=self.dir, names=("test_made_up",))

    def test_a_broken_convention_is_refused_with_what_it_says(self):
        msgs = self.check(push("x", self.head))
        self.assertEqual(len(msgs), 1)
        self.assertIn("the made-up place", msgs[0])
        self.assertNotIn("uncommitted", msgs[0])

    def test_uncommitted_changes_are_named_as_a_possible_cause(self):
        self.write("self.fail('half done')")
        self.assertIn("uncommitted", self.check(push("x", self.head))[0])

    def test_a_push_of_anything_but_the_checked_out_commit_is_not_checked(self):
        for lines in (push("x", OLD), [f"(delete) {ZERO} refs/heads/x {OLD}"],
                      [f"refs/tags/v1 {self.head} refs/tags/v1 {ZERO}"]):
            self.assertEqual(self.check(lines), [])

    def test_passing_or_unable_to_run_lets_the_push_through(self):
        for line in ("pass", "import no_such_module_here"):
            with self.subTest(line=line):
                self.assertEqual(self.check(push("x", self.commit(line))), [])


if __name__ == "__main__":
    unittest.main()
