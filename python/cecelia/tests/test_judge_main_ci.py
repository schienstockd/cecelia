"""Tests for `scripts/judge/main_ci.py`: is `main` red, and what goes on the console and into an issue.
`gh` is a fake with the shapes GitHub answered on 2026-12-31. Run with `pixi run test-py`."""
import datetime as dt
import importlib.util
import io
import json
import pathlib
import subprocess
import tempfile
import unittest

_REPO = pathlib.Path(__file__).resolve().parents[3]
_spec = importlib.util.spec_from_file_location("main_ci", _REPO / "scripts" / "judge" / "main_ci.py")
M = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(M)

UNITTEST = ("FAIL: test_done (test_work_list.ViewTest.test_done)\n"
            "AssertionError: 'session' != 'pr-7'\n")


class FailingTestsTest(unittest.TestCase):
    def test_each_suites_log_names_its_test_once(self):
        vitest = "\x1b[31m FAIL \x1b[39m src/utils/gpuErrors.test.ts > a > b\n"
        julia = "gating: Test Failed at D:\\a\\app\\test\\gating.jl:12\n"
        self.assertEqual(M.failing_tests(UNITTEST * 2 + vitest + julia),
                         ["test_done (test_work_list)", "gpuErrors.test.ts", "gating.jl"])

    def test_a_crashed_shell_names_none(self):
        self.assertEqual(M.failing_tests("##[error]Process completed with exit code -1073741502.\n test_x ... ok"), [])


class WatchTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.path = pathlib.Path(tmp.name) / "main_ci.json"
        self.runs, self.jobs, self.logs = {"push": [], "schedule": []}, {}, {}
        self.calls, self.filed, self.down = [], [], False

    def run_of(self, n, conclusion="failure", event="push", jobs=(), attempt=1):
        self.runs[event].insert(0, {"id": n, "run_attempt": attempt, "conclusion": conclusion, "head_sha": f"{n}" * 40,
                                    "updated_at": "2026-12-30T21:32:20Z", "html_url": f"https://x/{n}"})
        self.jobs[n] = [{"id": f"{n}{i}", "name": name, "conclusion": c} for i, (name, c, _) in enumerate(jobs)]
        self.logs.update({f"{n}{i}": log for i, (_, _, log) in enumerate(jobs)})

    def sh(self, argv, cwd, **_):
        url = argv[2]
        self.calls.append(url)
        if self.down:
            return subprocess.CompletedProcess(argv, 1, "", "HTTP 502")
        if "/jobs?" in url:
            body = {"jobs": self.jobs[int(url.split("/")[-2])]}
        else:
            body = {"workflow_runs": self.runs["schedule" if "event=schedule" in url else "push"]}
        return subprocess.CompletedProcess(argv, 0, json.dumps(body), "")

    def log(self, job):
        self.calls.append(f"{job['id']}/logs")
        return self.logs[job["id"]]

    def file(self, found):
        self.filed.append(found)
        return 100 + len(self.filed), "filed"

    def watch(self, file=None):
        return M.watch(_REPO, out=io.StringIO(), sh=self.sh, log=self.log, file=file, path=self.path,
                       now=dt.datetime(2026, 12, 31, tzinfo=dt.timezone.utc))

    def test_a_red_push_is_written_and_filed_once(self):
        self.run_of(1, jobs=[("ubuntu — py", "failure", UNITTEST), ("windows — py", "failure", UNITTEST)])
        self.assertEqual(self.watch()[0]["tests"], ["test_done (test_work_list)"])   # by day: no issue
        self.assertEqual(self.filed, [])
        self.watch(self.file)
        self.watch(self.file)
        self.assertEqual(len(self.filed), 1)
        self.assertIn("\nHit: the push of 111111111, https://x/1", self.filed[0]["text"])
        self.assertEqual(len([c for c in self.calls if c.endswith("/logs")]), 2)   # read once, not every tick
        self.assertEqual(json.loads(self.path.read_text(encoding="utf-8"))["runs"]["push"]["filed"], {"test_done (test_work_list)": 101})

    def test_a_later_green_run_clears_it_and_a_cancelled_one_does_not(self):
        self.run_of(1, jobs=[("ubuntu — py", "failure", UNITTEST)])
        self.run_of(2, "cancelled")
        self.run_of(3, jobs=[("macos — py", "cancelled", "")])   # GitHub calls a run without a runner failed
        self.assertEqual([r["id"] for r in self.watch()], [[1, 1]])
        self.run_of(4, "success")
        self.assertEqual(self.watch(), [])

    def test_a_nightly_failure_is_filed_once_two_in_a_row_name_it(self):
        self.run_of(1, event="schedule", jobs=[("macos — py", "failure", UNITTEST)])
        self.assertEqual(len(self.watch(self.file)), 1)
        self.assertEqual(self.filed, [])
        self.run_of(2, event="schedule", jobs=[("macos — py", "failure", UNITTEST)])
        self.watch(self.file)
        self.assertEqual(len(self.filed), 1)

    def test_a_job_that_names_no_test_is_shown_but_not_filed(self):
        self.run_of(1, event="schedule", jobs=[("windows — API", "failure", "##[error]exit code 1")])
        self.assertEqual(self.watch(self.file)[0]["jobs"], ["windows — API"])
        self.assertEqual(self.filed, [])

    def test_github_down_keeps_the_last_answer(self):
        self.run_of(1, jobs=[("ubuntu — py", "failure", UNITTEST)])
        self.watch()
        self.down = True
        self.assertEqual(len(self.watch()), 1)

    def test_a_refused_issue_is_tried_again(self):
        self.run_of(1, jobs=[("ubuntu — py", "failure", UNITTEST)])
        def refuse(_):
            raise RuntimeError("HTTP 422")
        self.assertEqual(len(self.watch(refuse)), 1)
        self.watch(self.file)
        self.assertEqual(len(self.filed), 1)

    def test_the_issue_points_at_the_test(self):
        run = {"event": "push", "sha": "a" * 40, "url": "u"}
        name = "test_the_issue_points_at_the_test"
        where = M.issue(run, f"{name} (test_judge_main_ci)", _REPO)["where"]
        path, _, line = where.partition(":")
        self.assertIn(f"def {name}(", (_REPO / path).read_text(encoding="utf-8").splitlines()[int(line) - 1])
        self.assertIsNone(M.issue(run, "gating.jl", _REPO)["where"])


if __name__ == "__main__":
    unittest.main()
