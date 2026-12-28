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
            "r1": [_gap("comparison", "event", "Do cells slow down after a contact?", "live.cell.speed", "2 min"),
                   _gap("data", "", "Only 2 replicates hold both", "area", times=5, source="refused")],
            "r2": [_gap("comparison", "event", "Do cells speed up after a pause?", "live.track.speed"),
                   {"row": "refused", "code": "engine", "asked": {}, "reason": "This could not be computed"},
                   {"row": "refused", "code": "request", "asked": {}, "reason": "Name the measure"}],
        }
        groups, crashes = leads_gaps.group(ledgers)
        # two runs before five times in one
        self.assertEqual([(g["missing"], g["kind"], g["measure"], len(g["runs"]), g["times"]) for g in groups],
                         [("comparison", "event", "speed", 2, 2), ("data", "", "area", 1, 5)])
        self.assertEqual(groups[0]["texts"], ["Do cells slow down after a contact? (2 min)", "Do cells speed up after a pause?"])
        self.assertEqual(crashes, [{"run": "r2", "reason": "This could not be computed"}])

    def test_reads_a_project_and_says_when_there_is_none(self):
        with tempfile.TemporaryDirectory() as d:
            folder = pathlib.Path(d) / "P1" / "leads"
            folder.mkdir(parents=True)
            row = json.dumps(_gap("measure", "other", "Do cells carry CD69?", "CD69"), ensure_ascii=False)
            (folder / "r1.jsonl").write_text(row + "\n" + row[:20], encoding="utf-8")   # cut off in its last line
            out, err = io.StringIO(), io.StringIO()
            with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
                self.assertEqual(leads_gaps.main(["P1", "--projects-dir", d]), 0)
                self.assertEqual(leads_gaps.main(["P2", "--projects-dir", d]), 1)
            self.assertIn("measure · other · cd69  [1 run(s), 1x]", out.getvalue())
            self.assertIn("No Find leads runs", err.getvalue())


if __name__ == "__main__":
    unittest.main()
