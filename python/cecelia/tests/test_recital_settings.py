"""`recital.json` and its reader (`cecelia.effectiveness.settings`): a typo is an error, a reviewer
left out is off and said to be, and the recital's own code names no path of this project."""
import ast
import json
import os
import pathlib
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness import licence_check, recital, settings, test_value
from cecelia.effectiveness.log import default_log_path, read_events

ROOT = pathlib.Path(__file__).resolve().parents[3]
LEAST = {"log": "~/x/events.jsonl", "reviewers": {"fanout": "prompts/fanout.md"},
         "commands": {"recital": "recital", "install_hooks": "recital init"}}
CHECK = {"name": "odd", "title": "Odd check", "run": "checks:look", "slug": "odd", "markers": ["odd one"]}
DIFF = ("diff --git a/a.py b/a.py\n--- a/a.py\n+++ b/a.py\n@@ -1 +1,2 @@\n x = 1\n+y = 2\n")


class ParseTest(unittest.TestCase):
    def test_this_repositorys_file_names_documents_that_exist(self):
        said = settings.load(ROOT)
        self.assertEqual(set(said.reviewers), set(settings.REVIEWERS))
        for doc in said.reviewers.values():
            self.assertTrue((ROOT / doc).is_file(), doc)

    def test_what_is_wrong_is_named(self):
        for change, said in (({"reviewer": {}}, "unknown key reviewer"),
                             ({"reviewers": {"fanuot": "x"}}, "fanuot"),
                             ({"commands": {"recital": "x"}}, "install_hooks"),
                             ({"commands": {**LEAST["commands"], "instal": "x"}}, "instal"),
                             ({"log": ""}, "`log`"), ({"result_paths": "a"}, "`result_paths`"),
                             ({"result_paths": [""]}, "`result_paths`"),
                             ({"reviewers": {"result": "x"}}, "needs `result_paths`"),
                             ({"reviewers": {"plan": "x"}}, "needs `plans`"),
                             ({"checks": [{"name": "a", "title": "A"}]}, "`checks` 1: missing run"),
                             ({"checks": [{**CHECK, "slugg": "x"}]}, "`checks` 1: unknown key slugg"),
                             ({"checks": [CHECK, CHECK]}, "check `odd`: the name"),
                             ({"checks": [{**CHECK, "name": "fanout_audit"}]}, "check `fanout_audit`: the name"),
                             ({"checks": [{**CHECK, "slug": "conv"}]}, "check `odd`: the slug"),
                             ({"checks": [{**CHECK, "markers": []}]}, "go together"),
                             ({"checks": [{**CHECK, "run": "checks.odd"}]}, "`module:function`"),
                             ({"checks": [{**CHECK, "beside_reviewers": "yes"}]}, "true or false"),
                             ({"push": {"array_files": [".npy"]}}, "needs `array_folder`"),
                             ({"push": {"tests": ["test_a"]}}, "needs `tests_folder`"),
                             ({"pull_requests": {"max_words": "150"}}, "`max_words` has to be a number")):
            with self.subTest(change=change), self.assertRaisesRegex(settings.SettingsError, said):
                settings.parse({**LEAST, **change})
        with self.assertRaisesRegex(settings.SettingsError, "missing log"):
            settings.parse({k: v for k, v in LEAST.items() if k != "log"})
        self.assertEqual(settings.parse(LEAST).reviewers, LEAST["reviewers"])


class OtherProjectTest(unittest.TestCase):
    """A repository that isn't this one, with its own `recital.json`."""

    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.repo = pathlib.Path(tmp.name).resolve() / "other"
        (self.repo / "src").mkdir(parents=True)
        (self.repo / "prompts").mkdir()
        (self.repo / "prompts" / "fanout.md").write_text("look for copies", encoding="utf-8")
        subprocess.run(["git", "init", "-q", str(self.repo)], check=True)
        here = os.getcwd()
        self.addCleanup(os.chdir, here)
        os.chdir(self.repo / "src")
        self.log = self.repo / "log" / "events.jsonl"
        env = mock.patch.dict(os.environ)
        env.start()
        self.addCleanup(env.stop)
        os.environ.pop("CECELIA_EFFECTIVENESS_LOG", None)
        self.write()

    def write(self, **change):
        (self.repo / settings.FILE).write_text(json.dumps({**LEAST, "log": str(self.log), **change}), encoding="utf-8")
        settings._read.cache_clear()

    def test_its_log_is_its_own(self):
        self.assertEqual(default_log_path(), self.log)
        os.environ["CECELIA_EFFECTIVENESS_LOG"] = "/elsewhere.jsonl"
        self.assertEqual(default_log_path(), pathlib.Path("/elsewhere.jsonl"))

    def test_only_its_reviewers_run_and_the_others_are_said_to_be_off(self):
        prompts = []

        def fake(prompt):
            prompts.append(prompt)
            return "no fanout audit needed"

        with mock.patch.object(recital, "_current_pr", return_value=None):
            body = recital.run_recital(DIFF, claude_runner=fake)
        self.assertEqual(len(prompts), 1)
        self.assertTrue(prompts[0].startswith("Read `prompts/fanout.md` and follow"))
        for title in ("Convention check", "Result review", "Plan review"):
            self.assertIn(f"_{title}: off — no such reviewer in `recital.json`_", body)
        self.assertIn("fanout_audit_run", [e["event"] for e in read_events(self.log)])

    def test_a_broken_file_stops_the_recital_and_still_gives_a_message(self):
        self.write(reviewrs={})
        with self.assertRaisesRegex(recital.RecitalError, "unknown key reviewrs"):
            recital.run_recital(DIFF, claude_runner=lambda p: self.fail("asked"))
        self.assertIn("unknown key reviewrs", settings.command("recital"))

    def test_a_command_it_does_not_have_is_left_out_of_a_message(self):
        self.assertEqual(settings.command("recital"), "`recital`")
        self.assertEqual(settings.command("file_finding"), "")

    def test_without_the_file_it_gets_no_recital_rather_than_this_projects(self):
        (self.repo / settings.FILE).unlink()
        with self.assertRaisesRegex(recital.RecitalError, "no `recital.json` in"):
            recital.run_recital(DIFF, claude_runner=lambda p: self.fail("asked"))
        self.assertEqual(settings.load(), settings.load(ROOT))   # the console's log, from any folder

    def test_in_any_worktree_of_its_clone_the_code_reads_its_own_file(self):
        # the Bash guard: the main checkout's code, in a worktree whose file is older (none) or newer
        clone, tree = self.repo.parent / "clone", self.repo.parent / "tree"
        pkg = clone / "python" / "cecelia" / "effectiveness"
        pkg.mkdir(parents=True)
        git = ["git", "-C", str(clone), "-c", "user.name=t", "-c", "user.email=t@example.org"]
        subprocess.run(["git", "init", "-q", str(clone)], check=True)
        subprocess.run([*git, "commit", "-q", "--allow-empty", "-m", "x"], check=True,
                       env={**os.environ, "CECELIA_SKIP_RECITAL_CHECK": "1"})
        subprocess.run([*git, "worktree", "add", "-q", str(tree)], check=True)
        (clone / settings.FILE).write_text(json.dumps({**LEAST, "log": "/the/clone's"}), encoding="utf-8")
        os.chdir(tree)
        with mock.patch.object(settings, "__file__", str(pkg / "settings.py")):
            self.assertEqual(settings.load().log, "/the/clone's")
            (tree / settings.FILE).write_text(json.dumps({**LEAST, "a_later_key": 1}), encoding="utf-8")
            self.assertEqual(settings.load().log, "/the/clone's")
            with self.assertRaisesRegex(settings.SettingsError, "no such prompt in .*tree: prompts/fanout.md"):
                settings.load(strict=True)   # a reviewer reads its prompt in the worktree
            os.chdir(self.repo)
            self.assertEqual(settings.load().log, str(self.log))   # another project keeps its own

    def test_a_copy_of_the_code_without_git_reads_its_own(self):
        # as the test value check and the result review make them: linked or exported files, no `.git`
        copy = self.repo.parent / "copy"
        pkg = copy / "python" / "cecelia" / "effectiveness"
        pkg.mkdir(parents=True)
        (copy / settings.FILE).write_text(json.dumps({**LEAST, "log": "/the/copy's"}), encoding="utf-8")
        os.chdir(copy)
        with mock.patch.object(settings, "__file__", str(pkg / "settings.py")):
            self.assertEqual(settings.load().log, "/the/copy's")

    def test_a_prompt_that_is_not_there_stops_the_recital(self):
        self.write(reviewers={"fanout": "prompts/fanuot.md"})
        with self.assertRaisesRegex(recital.RecitalError, "no such prompt in .*: prompts/fanuot.md"):
            recital.run_recital(DIFF, claude_runner=lambda p: self.fail("asked"))

    def test_a_check_that_is_not_there_stops_the_recital_before_a_reviewer_runs(self):
        self.write(checks=[{**CHECK, "run": "no_such_module:look"}])
        with self.assertRaisesRegex(recital.RecitalError, "no `no_such_module:look`"):
            recital.run_recital(DIFF, claude_runner=lambda p: self.fail("asked"))

    def in_project(self, code, *args, **env):
        """Run `code` in the project in a process of its own: slugs and event names are read at import."""
        return subprocess.run([sys.executable, "-c", code, *args], cwd=self.repo, capture_output=True, text=True,
                              encoding="utf-8", env={**os.environ, "PYTHONPATH": str(ROOT / "python"), "PYTHONUTF8": "1", **env})

    def test_its_own_check_is_run_logged_and_asked_for_at_the_commit(self):
        (self.repo / "checks.py").write_text(
            "def look(diff, branch, settings, options):\n"
            "    assert diff.startswith('diff --git') and settings.log and options == {'deep': 1}\n"
            "    return '- **a.py:2** \u2014 y is odd [**odd one**]\\n\\n_Odd check: run_'\n", encoding="utf-8")
        self.write(checks=[CHECK])
        ran = self.in_project("import sys\nfrom cecelia.effectiveness import recital\n"
                              "recital._current_pr = lambda: None\n"
                              "print(recital.run_recital(sys.argv[1], claude_runner=lambda p: 'no fanout audit needed',"
                              " options={'deep': 1}))", DIFF)
        self.assertEqual(ran.returncode, 0, ran.stderr)
        (row,) = [e for e in read_events(self.log) if e["event"] == "odd_finding"]
        slug = row["payload"]["slug"]
        self.assertRegex(slug, r"^odd-[0-9a-f]{8}$")
        self.assertIn(f"- [{slug}] **a.py:2** — y is odd [**odd one**]", ran.stdout)
        self.assertNotIn("Inventory check", ran.stdout)   # this repository's checks stay here

        def commit(said):
            (self.repo / "msg").write_text(f"subject\n\n{said}\n{ran.stdout}", encoding="utf-8")
            return self.in_project("import runpy, sys\nsys.argv = sys.argv[1:]\nrunpy.run_path(sys.argv[0], run_name='__main__')",
                                   str(ROOT / ".claude" / "hooks" / "check_commit_recital.py"), "--commit-msg",
                                   str(self.repo / "msg"), CLAUDECODE="")
        refused = commit("")
        self.assertEqual(refused.returncode, 1, refused.stderr)
        self.assertIn("**odd one**", refused.stderr)
        self.assertIn("(from `recital`)", refused.stderr)   # its own command, not this repository's
        self.assertEqual(commit(f"[{slug}: fixed_pre_commit]").returncode, 0)
        self.assertEqual([e["payload"]["slug"] for e in read_events(self.log) if e["event"] == "odd_finding_resolved"], [slug])

    def push(self):
        """What the push hook says to a first push of this project's HEAD."""
        head = subprocess.run(["git", "rev-parse", "HEAD"], cwd=self.repo, capture_output=True, text=True, check=True).stdout.strip()
        return self.in_project(
            "import io, sys\nsys.path.insert(0, sys.argv[1])\nimport pre_push_check as p\np.merged_pr_heads = lambda *a, **k: []\n"
            "sys.stdin = io.StringIO(sys.argv[2])\nsys.argv = ['x', 'origin']\nsys.exit(p.main())",
            str(ROOT / "scripts"), f"refs/heads/x {head} refs/heads/x {'0' * 40}")

    def test_a_push_is_checked_in_its_own_repository_by_its_own_rules(self):
        for name in ("plate.raw", "movie.czi"):   # the second is a type only this repository refuses
            (self.repo / name).write_text("x", encoding="utf-8")
        for args in (["add", "plate.raw", "movie.czi"], ["commit", "-q", "-m", "x"]):
            subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@example.org", *args], cwd=self.repo, check=True,
                           env={**os.environ, "CECELIA_SKIP_RECITAL_CHECK": "1"})
        self.write(push={"raw_files": [".raw"], "raw_files_are": "a plate reader's file"})
        said = self.push()
        self.assertEqual(said.returncode, 1, said.stderr)
        self.assertIn("plate.raw — a plate reader's file", said.stderr)
        self.assertNotIn("movie.czi", said.stderr)
        self.write()
        self.assertEqual(self.push().returncode, 0)
        (self.repo / settings.FILE).unlink()
        said = self.push()
        self.assertEqual(said.returncode, 1)
        self.assertIn("no `recital.json` in", said.stderr)

    def test_an_unreadable_file_gives_no_result_paths(self):
        self.write(reviewrs={})
        self.assertEqual(recital.repo_result_paths(self.repo), [])


class OneListTest(unittest.TestCase):
    """What `recital.json` repeats from a check's own module."""

    def test_the_test_value_markers_and_the_lockfiles(self):
        said = settings.load(ROOT)
        check = next(c for c in said.checks if c.name == "test_value")
        self.assertEqual(check.markers, (test_value.PASSES_ON_BASE, test_value.UNTESTED, test_value.NO_BROWSER_TEST))
        self.assertEqual(check.title, test_value.TITLE)
        self.assertEqual(said.push.no_size_limit, licence_check.LOCKFILES)

    def test_every_check_and_the_push_question_exist(self):
        said = settings.load(ROOT)
        for what in (*(c.run for c in said.checks), said.push.file_check):
            self.assertTrue(callable(settings.function(what, ROOT)), what)
        for name in said.push.tests:
            self.assertTrue((ROOT / said.push.tests_folder / f"{name}.py").is_file(), name)


class SameLogTest(unittest.TestCase):
    def test_the_nights_shell_scripts_name_the_same_folder(self):
        log = settings.load(ROOT).log.replace("~", "$HOME", 1)
        for script in ("scripts/judge/cron_pass.sh", "scripts/agent_eval/cron_night.sh"):
            self.assertIn(f"${{CECELIA_EFFECTIVENESS_LOG:-{log}}}", (ROOT / script).read_text(encoding="utf-8"), script)


class NoProjectNamesTest(unittest.TestCase):
    def test_the_recitals_code_holds_no_path_of_this_project(self):
        tree = ast.parse(pathlib.Path(recital.__file__).read_text(encoding="utf-8"))
        docs = {id(n.body[0].value) for n in ast.walk(tree)
                if isinstance(n, (ast.Module, ast.FunctionDef, ast.ClassDef)) and n.body and isinstance(n.body[0], ast.Expr)}
        found = [(n.lineno, n.value) for n in ast.walk(tree) if isinstance(n, ast.Constant) and isinstance(n.value, str)
                 and id(n) not in docs and any(x in n.value for x in ("docs/", "frontend", "pixi run", "app/src", "cecelia"))]
        self.assertEqual(found, [], "put it in recital.json (effectiveness/settings.py)")


if __name__ == "__main__":
    unittest.main()
