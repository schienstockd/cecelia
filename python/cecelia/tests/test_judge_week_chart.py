"""Tests for `scripts/judge/week_chart.py` — the week by area: PRs merged, who started them, real bugs.

PR rows have the shape `gh pr list --json number,title,headRefName,mergedAt,files` returns; request
records the shape `request_block.capture` writes. Nothing calls `gh` or reads the real store.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import importlib.util
import pathlib
import unittest
import xml.etree.ElementTree as ET

_REPO = pathlib.Path(__file__).resolve().parents[3]


def _load(name):
    spec = importlib.util.spec_from_file_location(name, _REPO / "scripts" / "judge" / f"{name}.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


wk = _load("week_chart")
END = "2026-12-08T13:00:00Z"
BRIEF = "Work bug B12 from the weekly judge record of 2026-12-01: the gate drops a cell."


def _pr(number, branch, merged, *paths, title="Change"):
    return {"number": number, "title": title, "headRefName": branch, "mergedAt": merged,
            "files": [{"path": p, "additions": n, "deletions": 0} for p, n in paths]}


def _rec(session, ask, branch, *texts, approvals=0, captured="20261205T000000Z", pr=None):
    return {"repo": "o/r", "branch": branch, "session": session, "ask": ask, "captured": captured,
            "status": "pending", "prompts": [{"ts": ask, "text": t} for t in texts],
            "approvals": [{"ts": ask, "text": "yes"}] * approvals, **({"pr": pr} if pr else {})}


def _row(data, area):
    return next(r for r in data["areas"] if r["area"] == area)


class AreaTest(unittest.TestCase):
    def test_the_area_with_most_changed_lines_wins(self):
        files = [{"path": "app/src/gating/transforms.jl", "additions": 80, "deletions": 5},
                 {"path": "frontend/src/plots/Scatter.vue", "additions": 10, "deletions": 0}]
        self.assertEqual(wk.area_of(files), "Populations & clusters")

    def test_files_every_pr_touches_say_nothing(self):
        files = [{"path": "CHANGELOG.md", "additions": 400, "deletions": 0},
                 {"path": "docs/inventory/PYTHON.md", "additions": 300, "deletions": 0},
                 {"path": "app/src/viewer_state.jl", "additions": 3, "deletions": 0}]
        self.assertEqual(wk.area_of(files), "Viewer")

    def test_the_title_settles_two_close_areas(self):
        files = [{"path": "app/src/plotting/hist.jl", "additions": 20, "deletions": 0},
                 {"path": "app/src/gating/pops.jl", "additions": 18, "deletions": 0}]
        self.assertEqual(wk.area_of(files), "Plots & board")   # 21 changed lines against 19
        self.assertEqual(wk.area_of(files, "Gate names survive a rename"), "Populations & clusters")

    def test_the_first_matching_rule_names_a_file(self):
        self.assertEqual(wk.file_area("app/src/gating/plot_gate.jl"), "Populations & clusters")
        self.assertEqual(wk.file_area("python/cecelia/effectiveness/chart_helpers.py"), "Dev process")

    def test_a_changelog_only_pr_is_release_and_nothing_known_is_the_fallback(self):
        self.assertEqual(wk.area_of([{"path": "CHANGELOG.md", "additions": 3, "deletions": 0}]), "Release & install")
        self.assertEqual(wk.area_of([{"path": "LICENSE", "additions": 1, "deletions": 0}]), "Tasks & app shell")


class OriginTest(unittest.TestCase):
    def test_who_started_a_pr(self):
        pr = _pr(1, "feat/x", END)
        self.assertEqual(wk.origin_of(pr, []), "none")
        self.assertEqual(wk.origin_of(pr, [_rec("s", "a", "feat/x", "make the gate keep its name")]), "you")
        self.assertEqual(wk.origin_of(pr, [_rec("s", "a", "feat/x", BRIEF)]), "brief")
        self.assertEqual(wk.origin_of(pr, [_rec("s", "a", "feat/x")]), "none")   # no typed prompt
        self.assertEqual(wk.origin_of(_pr(2, "fix-fanout-1a2b3c4d", END),
                                      [_rec("s", "a", "fix-fanout-1a2b3c4d", "also the sibling")]), "brief")
        self.assertEqual(wk.origin_of(_pr(3, "fix-fanout-1a2b3c4d", END), []), "auto")   # the unattended auto-fix

    def test_a_shell_command_does_not_make_a_session_a_brief(self):
        rec = _rec("s", "a", "feat/x", "<bash-input>pixi run park</bash-input>", "make the gate keep its name")
        self.assertEqual(wk.origin_of(_pr(1, "feat/x", END), [rec]), "you")


class AggregateTest(unittest.TestCase):
    def test_the_week_is_the_seven_days_before_the_pass(self):
        prs = [_pr(1, "a", "2026-12-01T12:59:59Z", ("app/src/gating/x.jl", 1)),
               _pr(2, "b", "2026-12-01T13:00:00Z", ("app/src/gating/x.jl", 1)),
               _pr(3, "c", "2026-12-08T12:59:59Z", ("app/src/gating/x.jl", 1)),
               _pr(4, "d", END, ("app/src/gating/x.jl", 1))]
        data = wk.aggregate(prs, [], [], end=END)
        self.assertEqual((data["start"], data["end"], data["prs"]), ("2026-12-01", "2026-12-08", 2))

    def test_prompts_count_once_per_ask_in_the_area_of_its_first_pr(self):
        prs = [_pr(1, "feat/gate", "2026-12-03T00:00:00Z", ("app/src/gating/x.jl", 10)),
               _pr(2, "feat/view", "2026-12-04T00:00:00Z", ("app/src/viewer_state.jl", 10))]
        recs = [_rec("s1", "2026-12-02T00:00:00.000Z", "feat/gate", "one", "two", approvals=1,
                     captured="20261202T000000Z"),
                _rec("s1", "2026-12-02T00:00:00.000Z", "feat/view", "one", "two", "three", approvals=1,
                     captured="20261203T000000Z")]
        data = wk.aggregate(prs, recs, [], end=END)
        self.assertEqual(_row(data, "Populations & clusters")["prompts"], 4)   # the newest record: 3 typed + 1 approval
        self.assertEqual(_row(data, "Viewer")["prompts"], 0)
        self.assertEqual(data["prompts"], 4)
        self.assertEqual(_row(data, "Viewer")["prs"], {"you": 1, "brief": 0, "auto": 0, "none": 0})

    def test_a_brief_is_not_counted_as_a_prompt(self):
        prs = [_pr(1, "fix-fanout-1a2b3c4d", "2026-12-03T00:00:00Z", ("app/src/gating/x.jl", 10))]
        data = wk.aggregate(prs, [_rec("s", "2026-12-02T00:00:00.000Z", "fix-fanout-1a2b3c4d", BRIEF, "and the test")],
                            [], end=END)
        self.assertEqual(_row(data, "Populations & clusters")["prompts"], 1)

    def test_real_bugs_count_on_their_prs_branch_in_its_origin(self):
        prs = [_pr(1, "feat/gate", "2026-12-03T00:00:00Z", ("app/src/gating/x.jl", 10)),
               _pr(2, "fix-fanout-1a2b3c4d", "2026-12-04T00:00:00Z", ("app/src/gating/y.jl", 10))]
        recs = [_rec("s", "2026-12-02T00:00:00.000Z", "feat/gate", "keep the name")]
        data = wk.aggregate(prs, recs, ["feat/gate", "feat/gate", "fix-fanout-1a2b3c4d", "feat/elsewhere"], end=END)
        row = _row(data, "Populations & clusters")
        self.assertEqual(row["bugs"], {"you": 2, "brief": 0, "auto": 1, "none": 0})
        self.assertEqual(row["prs"], {"you": 1, "brief": 0, "auto": 1, "none": 0})

    def test_a_backfilled_record_matches_by_pr_number(self):
        prs = [_pr(7, "feat/x", "2026-12-03T00:00:00Z", ("app/src/gating/x.jl", 10))]
        data = wk.aggregate(prs, [_rec("s", "2026-12-02T00:00:00.000Z", "", "ask", pr=7)], [], end=END)
        self.assertEqual(_row(data, "Populations & clusters")["prs"]["you"], 1)


class RenderTest(unittest.TestCase):
    def test_same_data_same_bytes_valid_svg_and_no_branch_or_title(self):
        prs = [_pr(1, "feat/secret-branch", "2026-12-03T00:00:00Z", ("app/src/gating/x.jl", 10),
                   title="Gate for the Smith lab")]
        data = wk.aggregate(prs, [_rec("s", "2026-12-02T00:00:00.000Z", "feat/secret-branch", "ask")], [], end=END)
        svg = wk.render_svg(data)
        self.assertEqual(svg, wk.render_svg(data))
        ET.fromstring(svg)
        self.assertNotIn("secret-branch", svg)
        self.assertNotIn("Smith", svg)
        self.assertIn("Week to 8 Dec 2026 · 1 prompts → 1 PRs", svg)

    def test_each_origin_has_its_own_colour_in_both_panels(self):
        prs = [_pr(1, "feat/a", "2026-12-03T00:00:00Z", ("app/src/gating/x.jl", 10)),
               _pr(2, "fix-fanout-1a2b3c4d", "2026-12-03T00:00:00Z", ("app/src/gating/y.jl", 10)),
               _pr(3, "deps", "2026-12-03T00:00:00Z", ("app/src/gating/z.jl", 10)),
               _pr(4, "fix-conv-1a2b3c4d", "2026-12-03T00:00:00Z", ("app/src/gating/w.jl", 10))]
        recs = [_rec("s1", "a1", "feat/a", "ask"), _rec("s2", "a2", "fix-conv-1a2b3c4d", "and the test")]
        pal = {"blue": "#000001", "sky_blue": "#000002", "reddish_purple": "#000003", "grey": "#000004"}
        data = wk.aggregate(prs, recs, ["feat/a", "fix-conv-1a2b3c4d", "fix-fanout-1a2b3c4d", "deps"], end=END)
        self.assertEqual(_row(data, "Populations & clusters")["prs"], {"you": 1, "brief": 1, "auto": 1, "none": 1})
        svg = wk.render_svg(data, palette=pal)
        for colour in pal.values():   # one legend swatch and one bar in each panel
            self.assertEqual(svg.count(f'fill="{colour}"'), 3, colour)

    def test_an_empty_week_renders(self):
        ET.fromstring(wk.render_svg(wk.aggregate([], [], [], end=END)))


class WeekDataTest(unittest.TestCase):
    def setUp(self):
        self.c = _load("chart")

    def test_no_pass_or_no_gh_gives_none(self):
        self.assertIsNone(self.c.week_data([], prs=lambda *a, **k: []))
        self.assertIsNone(self.c.week_data([{"run": {"ts": END}, "bugs": []}], prs=lambda *a, **k: None,
                                           requests=lambda: []))

    def test_the_newest_pass_sets_the_week_and_its_real_bugs(self):
        asked = {}

        def prs(since, **kw):
            asked.update(since=since, **kw)
            return [_pr(1, "feat/gate", "2026-12-03T00:00:00Z", ("app/src/gating/x.jl", 10))]
        old = {"run": {"ts": "2026-12-01T13:00:00Z"}, "bugs": []}
        new = {"run": {"ts": END}, "bugs": [{"branch": "feat/gate", "verify": {"verdict": "fix"}, "status": "open"},
                                            {"branch": "feat/gate", "verify": {"verdict": "dismiss"}, "status": "open"}]}
        data = self.c.week_data([old, new], prs=prs, requests=lambda: [])
        self.assertEqual(asked["since"], "2026-11-30")
        self.assertIn("files", asked["fields"])
        self.assertEqual(data["end"], "2026-12-08")
        self.assertEqual(sum(_row(data, "Populations & clusters")["bugs"].values()), 1)


if __name__ == "__main__":
    unittest.main()
