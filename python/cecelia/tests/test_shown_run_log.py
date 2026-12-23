"""The run history a docs copy shows (`scripts/agent_eval/app_project.py` `shown_run_log`): the newest
finished run of each function asked for, and nothing about who ran it or on which machine. The copy's
screens are published (`user-docs/posters/`)."""
from __future__ import annotations

import importlib.util
import json
import pathlib
import sys
import tempfile
import unittest

_REPO = pathlib.Path(__file__).resolve().parents[3]
sys.path.insert(0, str(_REPO / "scripts" / "agent_eval"))


def _app_project():
    spec = importlib.util.spec_from_file_location("agent_eval_app_project_history",
                                                  _REPO / "scripts" / "agent_eval" / "app_project.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _run(fun, at, status="done", **more):
    return {"fun": fun, "at": at, "status": status, "by": "someone", "author": {"name": "someone"},
            "handChecked": {"by": "someone"}, "userChecked": {"by": "someone"}, "usage": {"host": "a-machine", "peakGiB": 2},
            "gates": [{"path": "/qc", "hash": "h", "uid": "OLDUID"}], **more}


class TestShownRunLog(unittest.TestCase):
    def _shown(self, entries, funs):
        with tempfile.TemporaryDirectory() as d:
            (pathlib.Path(d) / "runlog.json").write_text(json.dumps(entries), encoding="utf-8")
            return _app_project().shown_run_log(pathlib.Path(d), funs)

    def test_newest_finished_run_of_each_function_oldest_first(self):
        got = self._shown([_run("seg", "2026-01-02", taskId="new"), _run("seg", "2026-01-01", taskId="old"),
                           _run("seg", "2026-01-03", status="failed", taskId="failed"),
                           _run("drift", "2026-01-01", taskId="d"), _run("other", "2026-01-01")], ["seg", "drift"])
        self.assertEqual([(e["fun"], e["taskId"]) for e in got], [("drift", "d"), ("seg", "new")])

    def test_names_no_person_machine_or_source_gate(self):
        [e] = self._shown([_run("seg", "2026-01-01")], ["seg"])
        text = json.dumps(e)
        for leak in ("someone", "a-machine", "OLDUID"):
            self.assertNotIn(leak, text)
        self.assertEqual(e["usage"], {"peakGiB": 2})
        self.assertEqual(e["gates"], [{"path": "/qc", "hash": "h"}])

    def test_no_log_shows_nothing(self):
        with tempfile.TemporaryDirectory() as d:
            self.assertEqual(_app_project().shown_run_log(pathlib.Path(d), ["seg"]), [])


if __name__ == "__main__":
    unittest.main()
