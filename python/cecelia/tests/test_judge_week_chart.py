"""Tests for `scripts/judge/week_chart.py` — every week by area: shares, PRs by who started them, real bugs.

PR rows have the shape `gh pr list --json number,title,headRefName,mergedAt,files` returns; request
records the shape `request_block.capture` writes. Nothing calls `gh` or reads the real store.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import datetime as dt
import importlib.util
import pathlib
import tempfile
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


def _row(data, area, week="2026-11-30"):
    return next(r for r in data["rows"] if r["area"] == area and r["week"] == week)


def _hist(prs, recs=(), bugs=(), reviewed=(), *, as_of=dt.date(2026, 12, 9), recital_from="2026-09-01T00:00:00Z",
          last_pass="2026-12-31T00:00:00Z", ceiling=None):
    return wk.history(prs, list(recs), list(bugs), reviewed, as_of=as_of, recital_from=recital_from,
                      last_pass=last_pass, ceiling=ceiling)


GATE = ("app/src/gating/x.jl", 10)
STORE = "2026-11-30T00:00:00.000Z"   # a Monday: the store's first ask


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


class HistoryTest(unittest.TestCase):
    def test_weeks_run_from_the_first_merge_to_today_and_only_this_week_is_not_whole(self):
        data = _hist([_pr(1, "a", "2026-11-18T00:00:00Z", GATE)])
        self.assertEqual([f["week"] for f in data["weeks"]], ["2026-11-16", "2026-11-23", "2026-11-30", "2026-12-07"])
        self.assertEqual([f["whole"] for f in data["weeks"]], [True, True, True, False])
        self.assertEqual(len(data["rows"]), 4 * len(wk.AREAS))   # one row per week and area, empty ones too

    def test_before_the_store_began_who_started_a_pr_and_the_prompts_are_unknown_not_zero(self):
        prs = [_pr(1, "feat/old", "2026-11-24T00:00:00Z", GATE), _pr(2, "feat/new", "2026-12-01T00:00:00Z", GATE)]
        data = _hist(prs, [_rec("s", STORE, "feat/new", "keep the gate")])
        old, new = _row(data, "Populations & clusters", "2026-11-23"), _row(data, "Populations & clusters")
        self.assertEqual((old["prs"], old["prs_you"], old["prompts"]), (1, None, None))
        self.assertEqual((new["prs"], new["prs_you"], new["prompts"]), (1, 1, 1))

    def test_a_store_that_began_mid_week_counts_from_the_next_monday(self):
        recs = [_rec("s", "2026-11-25T03:00:00.000Z", "feat/a", "ask")]
        data = _hist([_pr(1, "feat/a", "2026-11-26T00:00:00Z", GATE)], recs)
        self.assertEqual([f["origin_recorded"] for f in data["weeks"]], [False, True, True])

    def test_prompts_count_once_per_ask_in_the_week_and_area_of_its_first_pr(self):
        prs = [_pr(1, "feat/gate", "2026-12-01T00:00:00Z", GATE),
               _pr(2, "feat/view", "2026-12-02T00:00:00Z", ("app/src/viewer_state.jl", 10))]
        recs = [_rec("s1", STORE, "feat/gate", "one", "two", approvals=1, captured="20261130T000000Z"),
                _rec("s1", STORE, "feat/view", "one", "two", "three", approvals=1, captured="20261201T000000Z")]
        data = _hist(prs, recs)
        self.assertEqual(_row(data, "Populations & clusters")["prompts"], 4)   # the newest record: 3 typed + 1 approval
        self.assertEqual(_row(data, "Populations & clusters")["asks"], 1)
        self.assertEqual(_row(data, "Viewer")["prompts"], 0)
        self.assertEqual(_row(data, "Viewer")["prs_you"], 1)

    def test_a_brief_is_not_counted_as_a_prompt(self):
        prs = [_pr(1, "fix-fanout-1a2b3c4d", "2026-12-01T00:00:00Z", GATE)]
        data = _hist(prs, [_rec("s", STORE, "fix-fanout-1a2b3c4d", BRIEF, "and the test")])
        self.assertEqual(_row(data, "Populations & clusters")["prompts"], 1)
        self.assertEqual(_row(data, "Populations & clusters")["prs_brief"], 1)

    def test_a_backfilled_record_matches_by_pr_number(self):
        data = _hist([_pr(7, "feat/x", "2026-12-01T00:00:00Z", GATE)], [_rec("s", STORE, "", "ask", pr=7)])
        self.assertEqual(_row(data, "Populations & clusters")["prs_you"], 1)

    def test_a_real_bug_lands_on_the_first_pr_from_its_branch_merged_after_it_was_logged(self):
        prs = [_pr(1, "deps", "2026-11-17T00:00:00Z", GATE), _pr(2, "deps", "2026-12-01T00:00:00Z", GATE)]
        bugs = [{"branch": "deps", "logged": "2026-11-25T00:00:00Z"}, {"branch": "elsewhere", "logged": ""}]
        data = _hist(prs, bugs=bugs, reviewed={"deps"})
        self.assertEqual(_row(data, "Populations & clusters", "2026-11-16")["real_bugs"], 0)
        self.assertEqual(_row(data, "Populations & clusters")["real_bugs"], 1)

    def test_bugs_are_unknown_before_the_recital_and_pending_until_the_judge_has_had_two_weeks(self):
        prs = [_pr(1, "a", "2026-11-10T00:00:00Z", GATE), _pr(2, "b", "2026-12-01T00:00:00Z", GATE)]
        data = _hist(prs, bugs=[{"branch": "b", "logged": "2026-11-30T00:00:00Z"}], reviewed={"a", "b"},
                     recital_from="2026-11-12T00:00:00Z", last_pass="2026-12-08T13:00:00Z")
        self.assertEqual([f["bugs"] for f in data["weeks"]], ["none", "settled", "pending", "pending", "pending"])
        self.assertIsNone(_row(data, "Populations & clusters", "2026-11-09")["real_bugs"])
        self.assertEqual(_row(data, "Populations & clusters")["real_bugs"], 1)

    def test_a_pr_no_recital_ran_on_counts_no_bugs(self):
        data = _hist([_pr(1, "a", "2026-12-01T00:00:00Z", GATE)], bugs=[{"branch": "a", "logged": ""}])
        row = _row(data, "Populations & clusters")
        self.assertEqual((row["prs_reviewed"], row["real_bugs"]), (0, 0))

    def test_shares_are_of_the_weeks_recorded_prompts_and_asks(self):
        prs = [_pr(1, "feat/gate", "2026-12-01T00:00:00Z", GATE),
               _pr(2, "feat/view", "2026-12-02T00:00:00Z", ("app/src/viewer_state.jl", 10))]
        recs = [_rec("s1", STORE, "feat/gate", "one", "two", "three"),
                _rec("s2", "2026-11-30T01:00:00.000Z", "feat/view", "one")]
        sh = wk.shares(_hist(prs, recs))
        self.assertEqual(sh["Populations & clusters"][0], {"prompts": 75.0, "you": 50.0})
        self.assertEqual(sh["Viewer"][0], {"prompts": 25.0, "you": 50.0})
        self.assertEqual(sh["Viewer"][1], {"prompts": None, "you": None})   # a week with no asks has no share


class CsvTest(unittest.TestCase):
    def test_unknowns_are_blank_and_a_rerun_never_duplicates(self):
        data = _hist([_pr(1, "a", "2026-11-24T00:00:00Z", GATE)], [_rec("s", STORE, "b", "ask")])
        text = wk.to_csv(data)
        rows = text.splitlines()
        self.assertEqual(rows[0].split(","), list(wk.CSV_FIELDS))
        first = next(r for r in rows if r.startswith("2026-11-23,Populations"))
        self.assertTrue(first.endswith(f",1,,,,,0,0,{data['rules']}"), first)   # one PR, origin columns blank
        self.assertEqual(wk.merge_csv(text, data), text)
        self.assertNotIn("feat", text)

    def test_a_row_the_sources_no_longer_reach_is_kept_unless_the_rules_changed(self):
        old = _hist([_pr(1, "a", "2026-11-03T00:00:00Z", GATE)], as_of=dt.date(2026, 11, 4))
        new = _hist([_pr(2, "b", "2026-11-30T00:00:00Z", GATE)])
        merged = wk.merge_csv(wk.to_csv(old), new)
        self.assertIn("2026-11-02,Populations & clusters", merged)
        self.assertEqual(merged.count("2026-11-30,Populations & clusters"), 1)
        stale = wk.to_csv(old).replace(old["rules"], "otherrules")
        self.assertNotIn("2026-11-02", wk.merge_csv(stale, new))


class CeilingTest(unittest.TestCase):
    def test_a_missing_or_unset_file_has_no_ceiling_and_a_set_one_is_read(self):
        with tempfile.TemporaryDirectory() as d:
            path = pathlib.Path(d) / wk.CEILING_NAME
            self.assertIsNone(wk.load_ceiling(path))
            path.write_text("# nothing set\n", encoding="utf-8")
            self.assertIsNone(wk.load_ceiling(path))
            path.write_text('dev_process_ceiling = "a lot"\n', encoding="utf-8")
            self.assertIsNone(wk.load_ceiling(path))
            path.write_text("dev_process_ceiling = 30\n", encoding="utf-8")
            self.assertEqual(wk.load_ceiling(path), 30.0)

    def test_the_shipped_file_parses(self):
        wk.load_ceiling(_REPO / "docs" / "ai-assist" / wk.CEILING_NAME)


class RenderTest(unittest.TestCase):
    def test_same_data_same_bytes_valid_svg_and_no_branch_or_title(self):
        prs = [_pr(1, "feat/secret-branch", "2026-12-01T00:00:00Z", GATE, title="Gate for the Smith lab")]
        data = _hist(prs, [_rec("s", STORE, "feat/secret-branch", "ask")])
        svg = wk.render_svg(data)
        self.assertEqual(svg, wk.render_svg(data))
        ET.fromstring(svg)
        self.assertNotIn("secret-branch", svg)
        self.assertNotIn("Smith", svg)

    def test_unrecorded_weeks_are_grey_and_each_origin_has_its_colour(self):
        prs = [_pr(1, "feat/old", "2026-11-24T00:00:00Z", GATE), _pr(2, "feat/a", "2026-12-01T00:00:00Z", GATE),
               _pr(3, "fix-fanout-1a2b3c4d", "2026-12-01T00:00:00Z", GATE)]
        pal = {"blue": "#000001", "sky_blue": "#000002", "reddish_purple": "#000003", "grey": "#000004",
               "orange": "#000005", "vermillion": "#000006"}
        svg = wk.render_svg(_hist(prs, [_rec("s", STORE, "feat/a", "ask")]), palette=pal)
        self.assertEqual(svg.count('fill="#000001"'), 2)   # the legend and one bar
        self.assertEqual(svg.count('fill="#000003"'), 2)
        self.assertGreaterEqual(svg.count(f'fill="{wk._style.NEUTRAL_LIGHT}"'), 2)

    def test_the_dev_process_row_is_marked_only_when_its_recent_share_is_over_the_ceiling(self):
        dev = ("scripts/judge/x.py", 10)
        prs = [_pr(1, "feat/d", "2026-12-01T00:00:00Z", dev), _pr(2, "feat/g", "2026-12-01T00:00:00Z", GATE)]
        recs = [_rec("s1", STORE, "feat/d", "a", "b", "c"), _rec("s2", "2026-11-30T01:00:00.000Z", "feat/g", "d")]
        data = _hist(prs, recs, as_of=dt.date(2026, 12, 9))
        [row] = [r for r in wk.summary(data) if r["area"] == "Dev process"]
        self.assertEqual(row["recent"], 75.0)   # whole weeks only: the week of 30 Nov
        self.assertIn("no ceiling set", wk.render_svg(data))
        self.assertNotIn("▲ 75%", wk.render_svg(data))
        self.assertIn("▲ 75%", wk.render_svg(_hist(prs, recs, as_of=dt.date(2026, 12, 9), ceiling=50)))
        self.assertNotIn("▲ 75%", wk.render_svg(_hist(prs, recs, as_of=dt.date(2026, 12, 9), ceiling=80)))

    def test_weeks_before_the_store_get_no_share_column_and_a_small_sample_no_fill(self):
        prs = [_pr(1, "feat/old", "2026-11-24T00:00:00Z", GATE), _pr(2, "feat/a", "2026-12-01T00:00:00Z", GATE)]
        data = _hist(prs, [_rec("s", STORE, "feat/a", "ask")])
        [pop] = [r for r in wk.summary(data) if r["area"] == "Populations & clusters"]
        self.assertEqual([c["week"] for c in pop["cells"]], ["2026-11-30", "2026-12-07"])
        self.assertEqual(pop["cells"][0]["share"], 100.0)
        svg = wk.render_svg(data)
        self.assertNotIn("% of 1 prompts", svg)   # one prompt is under MIN_PROMPTS: no filled cell
        self.assertEqual(wk.summary(data)[0]["area"], "Populations & clusters")   # largest share first

    def test_bugs_per_ten_prs_count_only_settled_weeks_and_need_five_reviewed(self):
        prs = [_pr(i, f"b{i}", "2026-11-03T00:00:00Z", GATE) for i in range(6)]
        prs.append(_pr(9, "late", "2026-12-01T00:00:00Z", GATE))
        bugs = [{"branch": "b0", "logged": ""}, {"branch": "b1", "logged": ""}, {"branch": "late", "logged": ""}]
        data = _hist(prs, bugs=bugs, reviewed={f"b{i}" for i in range(6)} | {"late"},
                     last_pass="2026-12-08T13:00:00Z")
        [pop] = [r for r in wk.summary(data) if r["area"] == "Populations & clusters"]
        self.assertEqual((pop["bugs"], pop["reviewed"]), (2, 6))
        self.assertAlmostEqual(pop["per10"], 10 * 2 / 6)
        [view] = [r for r in wk.summary(data) if r["area"] == "Viewer"]
        self.assertIsNone(view["per10"])

    def test_an_empty_history_renders(self):
        ET.fromstring(wk.render_svg(_hist([])))


class HistoryDataTest(unittest.TestCase):
    def setUp(self):
        self.c = _load("chart")

    def test_no_gh_gives_none(self):
        self.assertIsNone(self.c.history_data([], [], prs=lambda *a, **k: None, files=dict, requests=list))

    def test_every_merged_pr_is_listed_and_joined_to_its_files_by_merge_commit(self):
        asked = {}

        def prs(since, **kw):
            asked.update(since=since, **kw)
            return [{"number": 1, "title": "x", "headRefName": "feat/gate", "mergedAt": "2026-12-01T00:00:00Z",
                     "mergeCommit": {"oid": "abc"}},
                    {"number": 2, "title": "y", "headRefName": "feat/gone", "mergedAt": "2026-12-01T00:00:00Z",
                     "mergeCommit": {"oid": "not-on-main"}}]
        events = [{"event": "fanout_audit_run", "branch": "feat/gate", "ts": "2026-11-01T00:00:00Z"}]
        records = [{"run": {"ts": "2026-12-31T00:00:00Z"},
                    "bugs": [{"key": "k", "branch": "feat/gate", "logged": "2026-11-30T00:00:00Z",
                              "verify": {"verdict": "fix"}, "status": "open"},
                             {"key": "k2", "branch": "feat/gate", "verify": {"verdict": "dismiss"}, "status": "open"}]}]
        data = self.c.history_data(events, records, prs=prs, files=lambda: {"abc": [{"path": GATE[0],
                                   "additions": 10, "deletions": 0}]}, requests=list, as_of=dt.date(2026, 12, 2),
                                   ceiling_path=pathlib.Path("/nonexistent"))
        self.assertIsNone(asked["since"])
        self.assertNotIn("files", asked["fields"])
        row = _row(data, "Populations & clusters")
        self.assertEqual((row["prs"], row["prs_reviewed"], row["real_bugs"]), (1, 1, 1))


if __name__ == "__main__":
    unittest.main()
