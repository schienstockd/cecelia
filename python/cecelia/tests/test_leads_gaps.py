"""scripts/leads_gaps.py: gaps of several runs grouped, crashes apart. Rows as api/src/leads/gaps.jl writes them."""
import contextlib
import importlib.util
import io
import json
import pathlib
import tempfile
import unittest

_REPO = pathlib.Path(__file__).resolve().parents[3]
_spec = importlib.util.spec_from_file_location("leads_gaps", _REPO / "scripts" / "leads_gaps.py")
leads_gaps = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(leads_gaps)


def _gap(missing, kind, text, measure="", lag="", times=1, source="claude", turn=1):
    return {"at": "2026-12-28T10:00:00", "row": "gap", "source": source, "turn": turn, "missing": missing, "kind": kind,
            "measure": measure, "lag": lag, "text": text, "times": times}


class LeadsGaps(unittest.TestCase):
    def test_groups_over_runs_and_levels(self):
        ledgers = {
            "P1/r1": [_gap("comparison", "event", "Do cells slow down after a contact?", "live.cell.speed", "2 min"),
                   _gap("data", "", "Only 2 replicates hold both", "area", times=5, source="refused")],
            "P2/r2": [_gap("comparison", "event", "Do cells speed up after a pause?", "live.track.speed"),
                   {"row": "refused", "code": "engine", "asked": {}, "reason": "This could not be computed"},
                   {"row": "refused", "code": "request", "asked": {}, "reason": "Name the measure"}],
        }
        groups, crashes = leads_gaps.group(ledgers)
        # two runs before five times in one
        self.assertEqual([(g["missing"], g["kind"], g["measure"], len(g["runs"]), g["times"]) for g in groups],
                         [("comparison", "event", "speed", 2, 2), ("data", "", "area", 1, 5)])
        self.assertEqual(groups[0]["texts"], ["Do cells slow down after a contact? (2 min)", "Do cells speed up after a pause?"])
        self.assertEqual(crashes, [{"run": "P2/r2", "reason": "This could not be computed"}])

    def test_names_the_runs_that_were_not_asked(self):
        out = leads_gaps.report({"P1/none": [{"row": "gapsAsked", "error": ""}, {"row": "end", "state": "done"}],
                                 "P1/answered": [_gap("comparison", "event", "Do cells slow down after a contact?")],
                                 "P1/old": [{"row": "refused", "asked": {}, "reason": "r"}, {"row": "end", "state": "done"}],
                                 "P1/failed": [{"row": "gapsAsked", "error": "Claude did not answer"}]})
        self.assertIn("2 run(s) were not asked", out)
        self.assertTrue(out.endswith("P1/old, P1/failed"))

    def test_two_projects_come_before_many_runs_of_one(self):
        often, wide = _gap("comparison", "event", "Often?"), _gap("comparison", "spread", "Wide?")
        ledgers = {"P1/r1": [often], "P1/r2": [often], "P1/r3": [often, wide], "P2/r1": [wide]}
        self.assertEqual([g["kind"] for g in leads_gaps.group(ledgers)[0]], ["spread", "event"])

    def test_reads_every_project_or_those_named(self):
        with tempfile.TemporaryDirectory() as d:
            folder, other = (pathlib.Path(d) / p / "leads" for p in ("P1", "P3"))
            folder.mkdir(parents=True)
            other.mkdir(parents=True)
            (pathlib.Path(d) / "P2").mkdir()   # never searched
            row = json.dumps(_gap("measure", "other", "Do cells carry CD69?", "CD69"), ensure_ascii=False)
            (folder / "r1.jsonl").write_text(row + "\n" + row[:20], encoding="utf-8")   # cut off in its last line
            (other / "r1.jsonl").write_text(row + "\n", encoding="utf-8")   # the same run id in another project
            out, err = io.StringIO(), io.StringIO()
            with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
                self.assertEqual(leads_gaps.main(["P1", "--projects-dir", d]), 0)
                self.assertEqual(leads_gaps.main(["P2", "--projects-dir", d]), 1)
                both = io.StringIO()
                with contextlib.redirect_stdout(both):
                    self.assertEqual(leads_gaps.main(["--projects-dir", d]), 0)
            self.assertIn("measure · other · cd69  [1 run(s), 1x: P1]", out.getvalue())
            self.assertIn("2 run(s) in 2 project(s)", both.getvalue())
            self.assertIn("measure · other · cd69  [2 run(s), 2x: P1, P3]", both.getvalue())
            self.assertIn("No Find leads runs", err.getvalue())


if __name__ == "__main__":
    unittest.main()
