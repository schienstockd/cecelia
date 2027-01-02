"""Co-driving runs (scripts/agent_eval/codrive_run.py, docs/todo/CODRIVE_RUNS_PLAN.md P0): the turn
driver against a stand-in `claude` that answers over stream-json, the per-turn split and verdicts, the
read-backs against a mocked API, and the `gates` copy. No real `claude`, no app, no network.

The stand-in's lines are real `claude -p --output-format stream-json` events (an agent run's trace,
2026-12-18), trimmed to the fields the harness reads."""
from __future__ import annotations

import base64
import importlib.util
import json
import pathlib
import sys
import tempfile
import unittest
from unittest import mock

_REPO = pathlib.Path(__file__).resolve().parents[3]
sys.path.insert(0, str(_REPO / "scripts" / "agent_eval"))


def _load(name):
    key = f"agent_eval_{name}"
    if key in sys.modules:
        return sys.modules[key]
    spec = importlib.util.spec_from_file_location(key, _REPO / "scripts" / "agent_eval" / f"{name}.py")
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    spec.loader.exec_module(mod)
    return mod


codrive_run = _load("codrive_run")
app_project = _load("app_project")
SID = "fe90b310-b866-448d-af7a-f9117c66b1cc"


def _call(tid: str, tool: str, args: dict) -> str:
    return json.dumps({"type": "assistant", "message": {"model": "claude-opus-5-5", "type": "message", "role": "assistant",
                       "content": [{"type": "tool_use", "id": tid, "name": tool, "input": args, "caller": {"type": "direct"}}]},
                       "session_id": SID})


def _answer(tid: str, body: dict, error: bool = False) -> str:
    return json.dumps({"type": "user", "message": {"role": "user", "content": [
        {"tool_use_id": tid, "type": "tool_result", "content": [{"type": "text", "text": json.dumps(body)}],
         **({"is_error": True} if error else {})}]}, "session_id": SID})


def _said(text: str) -> str:
    return json.dumps({"type": "assistant", "message": {"model": "claude-opus-5-5", "type": "message", "role": "assistant",
                       "content": [{"type": "text", "text": text}]}, "session_id": SID})


def _result(total: float) -> str:
    return json.dumps({"type": "result", "subtype": "success", "stop_reason": "end_turn", "session_id": SID,
                       "total_cost_usd": total, "num_turns": 2, "result": "done"})


OBS = "mcp__cecelia-observer__"
TURNS = [
    [json.dumps({"type": "system", "subtype": "init", "session_id": SID, "model": "claude-opus-5-5", "tools": [],
                 "mcp_servers": [{"name": "cecelia-observer", "status": "connected"}]}),
     _call("toolu_1", OBS + "open_in_viewer", {"project_uid": "P", "image_uid": "I"}),
     _answer("toolu_1", {"opened": True}), _said("It is open."), _result(0.30)],
    [_call("toolu_2", OBS + "get_viewer_screenshot", {"project_uid": "P", "image_uid": "I"}),
     _answer("toolu_2", {"png": None}), _said("Here."), _result(0.55)],
    [_call("toolu_3", OBS + "add_roi_set", {"project_uid": "P", "image_uid": "I", "rois": []}),
     _answer("toolu_3", {"error": "rois must not be empty"}, error=True), _result(0.71)],
]

FAKE_CLAUDE = """
import json, sys
turns = json.load(open(sys.argv[1], encoding="utf-8"))
asks = []
for i, line in enumerate(sys.stdin):
    asks.append(json.loads(line)["message"]["content"])
    if i >= len(turns):
        break
    for out in turns[i]:
        print(out, flush=True)
json.dump(asks, open(sys.argv[2], "w", encoding="utf-8"))
"""


def _drive(d: pathlib.Path, turns: list[list[str]], asks: list[str]):
    (d / "turns.json").write_text(json.dumps(turns), encoding="utf-8")
    (d / "fake.py").write_text(FAKE_CLAUDE, encoding="utf-8")
    seen = []
    session = codrive_run.drive([sys.executable, str(d / "fake.py"), str(d / "turns.json"), str(d / "asks.json")],
                                asks, d / "trace.jsonl", d / "stderr.log", d, 30,
                                lambda i, lines, marks: seen.append((i, len(lines), list(marks))))
    return session, seen


class TestDrive(unittest.TestCase):
    def test_sends_each_ask_after_the_previous_result_and_checks_between(self):
        with tempfile.TemporaryDirectory() as t:
            d = pathlib.Path(t)
            asks = ["open it", "show me", "mark them"]
            session, seen = _drive(d, TURNS, asks)
            self.assertEqual(json.loads((d / "asks.json").read_text(encoding="utf-8")), asks)
            self.assertEqual(session["exitCode"], 0)
            self.assertEqual(session["marks"], [0, 5, 9])
            self.assertEqual([r["total_cost_usd"] for r in session["results"]], [0.30, 0.55, 0.71])
            # each check ran right after its turn's result, before the next ask's lines
            self.assertEqual(seen, [(0, 5, [0]), (1, 9, [0, 5]), (2, 12, [0, 5, 9])])
            self.assertEqual(len((d / "trace.jsonl").read_text(encoding="utf-8").splitlines()), 12)

    def test_a_session_that_ends_early_leaves_the_rest_unsent(self):
        with tempfile.TemporaryDirectory() as t:
            d = pathlib.Path(t)
            session, seen = _drive(d, TURNS[:1], ["open it", "show me", "mark them"])
            self.assertEqual(len(session["results"]), 1)
            self.assertEqual([i for i, *_ in seen], [0])


class TestTurns(unittest.TestCase):
    SCRIPT = {"turn": [{"ask": "open it", "expect": ["open_in_viewer"]},
                       {"ask": "show me", "expect": [["set_viewer_view", "mark_cells"]]},
                       {"ask": "mark them", "expect": ["add_roi_set"]},
                       {"ask": "go to two", "expect": ["seek_roi"]}]}

    def test_split_puts_each_call_in_the_turn_it_was_made_in(self):
        lines = [ln + "\n" for turn in TURNS for ln in turn]
        exs = codrive_run.split_turns(lines, [0, 5, 9], ["open it", "show me", "mark them"])
        self.assertEqual([[c["name"] for c in ex["calls"]] for ex in exs],
                         [["open_in_viewer"], ["get_viewer_screenshot"], ["add_roi_set"]])
        self.assertEqual(exs[0]["said"], ["It is open."])
        self.assertTrue(exs[2]["calls"][0]["isError"])

    def test_verdict_per_turn(self):
        lines = [ln + "\n" for turn in TURNS for ln in turn]
        session = {"lines": lines, "marks": [0, 5, 9], "results": [{}, {}, {}]}
        checks = {0: [{"kind": "ack", "ok": True, "detail": ""}]}
        rows = codrive_run.summarise(self.SCRIPT, session, checks)
        self.assertEqual([r["verdict"] for r in rows], ["pass", "wrong tool", "tool error", "not reached"])
        self.assertEqual(rows[1]["called"], ["get_viewer_screenshot"])
        self.assertIn("rois must not be empty", rows[2]["errors"][0])

    def test_only_the_budget_cap_cuts_a_turn(self):
        lines = [ln + "\n" for turn in TURNS for ln in turn]
        session = {"lines": lines, "marks": [0, 5, 9], "results": [{"subtype": "error_during_execution"}]}
        rows = codrive_run.summarise(self.SCRIPT, session, {0: [{"kind": "ack", "ok": True, "detail": ""}]})
        self.assertIsNone(rows[0]["cut"])
        self.assertEqual(rows[0]["verdict"], "pass")

    def test_a_turn_the_budget_cap_ended_is_not_reached_not_the_tools_fault(self):
        # the result event `claude -p --max-budget-usd` sends when the cap fires (captured 2026-12-19, Haiku)
        cap = {"type": "result", "subtype": "error_max_budget_usd", "is_error": True, "stop_reason": "end_turn",
               "total_cost_usd": 0.0184256, "errors": ["Reached maximum budget ($0.00001)"]}
        lines = [ln + "\n" for turn in TURNS for ln in turn]
        session = {"lines": lines, "marks": [0, 5, 9], "results": [{"subtype": "success"}, cap]}
        rows = codrive_run.summarise(self.SCRIPT, session, {0: [{"kind": "ack", "ok": True, "detail": ""}]})
        self.assertEqual([r["verdict"] for r in rows], ["pass", "not reached", "not reached", "not reached"])
        self.assertEqual(rows[1]["cut"], "error_max_budget_usd")
        self.assertEqual(rows[1]["called"], ["get_viewer_screenshot"])   # what it did before the cut stays listed

    def test_a_turn_the_api_or_the_limit_cut_off_is_not_reached_and_the_error_is_not_the_agents_words(self):
        for said in ("API Error: 500 Internal server error.", "You've hit your session limit · resets 3pm"):
            turn = [json.dumps({"type": "assistant", "message": {"model": "<synthetic>", "content": [
                {"type": "text", "text": said}]}}) + "\n"]
            session = {"lines": turn, "marks": [0], "results": [{"type": "result", "is_error": True, "result": said}]}
            row = codrive_run.summarise(self.SCRIPT, session, {})[0]
            self.assertEqual((row["verdict"], row["cut"], row["said"]), ("not reached", said, ""))

    def test_a_failed_check_is_wrong_state_and_no_reading_is_unchecked(self):
        ok_call = [{"name": "add_roi_set", "isError": False, "result": "{}"}]
        self.assertEqual(codrive_run.verdict(["add_roi_set"], ok_call, [{"ok": False}]), "wrong state")
        self.assertEqual(codrive_run.verdict(["add_roi_set"], ok_call, [{"ok": None}]), "unchecked")
        self.assertEqual(codrive_run.verdict(["add_roi_set"], ok_call, []), "unchecked")
        self.assertEqual(codrive_run.verdict(["add_roi_set"], ok_call, [{"ok": True}, {"ok": None}]), "pass")

    def test_every_expected_tool_must_be_called_and_a_list_is_any_one_of(self):
        rois = {"name": "get_rois", "isError": False, "result": "{}"}
        seek = {"name": "seek_roi", "isError": False, "result": "{}"}
        bad_note = {"name": "add_plot_note", "isError": True, "result": "too long"}
        canvas = {"name": "add_to_canvas", "isError": False, "result": "{}"}
        # reading the ROIs without going to one is not the pick "take me to the second one" needs
        self.assertEqual(codrive_run.verdict(["seek_roi"], [rois], []), "wrong tool")
        self.assertEqual(codrive_run.verdict(["seek_roi"], [rois, seek], []), "unchecked")
        self.assertEqual(codrive_run.verdict(["add_to_canvas", "add_plot_note"], [canvas], []), "wrong tool")
        self.assertEqual(codrive_run.verdict(["add_to_canvas", "add_plot_note"], [canvas, bad_note], []), "tool error")
        mark = {"name": "mark_cells", "isError": False, "result": "{}"}
        self.assertEqual(codrive_run.verdict([["set_viewer_view", "mark_cells"]], [mark], []), "unchecked")
        # the app's own refusal is a failed call though the MCP did not mark it: it fails the turn alone,
        # and is listed on the turn when another call then met it
        refused = {"name": "set_viewer_view", "isError": False, "result": json.dumps({"error": "unknown overlay CD20 B"})}
        self.assertEqual(codrive_run.verdict([["set_viewer_view", "mark_cells"]], [refused], []), "tool error")
        self.assertEqual(codrive_run.verdict([["set_viewer_view", "mark_cells"]], [refused, mark], []), "unchecked")


class TestFailedCalls(unittest.TestCase):
    def test_an_app_refusal_counts_as_a_tool_error_in_the_run_summary(self):
        run_app = _load("run_app")
        lines = [_call("toolu_9", OBS + "set_viewer_view", {"project_uid": "P", "image_uid": "I", "view": {}}),
                 _answer("toolu_9", {"error": "overlays.populations: no row CD20 B"}),
                 _call("toolu_10", OBS + "get_rois", {"project_uid": "P", "image_uid": "I"}),
                 _answer("toolu_10", {"rois": [], "suffixes": []}), _result(0.1)]
        with tempfile.TemporaryDirectory() as t:
            p = pathlib.Path(t) / "trace.jsonl"
            p.write_text("\n".join(lines) + "\n", encoding="utf-8")
            self.assertEqual(run_app.summarise_trace(p, "SRC")["toolErrors"], 1)
        self.assertFalse(codrive_run.trace_view.failed(False, "not json"))
        self.assertTrue(codrive_run.trace_view.failed(True, "{}"))


class TestRecord(unittest.TestCase):
    def test_writes_the_record_and_its_table(self):
        lines = [ln + "\n" for turn in TURNS for ln in turn]
        session = {"lines": lines, "marks": [0, 5, 9], "results": [{}, {}, {}]}
        rec = {"script": "s.toml", "startedAt": "2026-12-19 10:00", "codeSha": "abcdef123", "budgetUsd": 3.0,
               "costUsd": 0.71, "wallS": 40, "exitCode": 0, "timedOut": False, "canary": {"intact": True},
               "turns": codrive_run.summarise(TestTurns.SCRIPT, session, {0: [{"kind": "ack", "ok": True, "detail": "opened"}]})}
        with tempfile.TemporaryDirectory() as t:
            codrive_run.write_record(pathlib.Path(t), rec)
            md = (pathlib.Path(t) / "codrive.md").read_text(encoding="utf-8")
            self.assertEqual(json.loads((pathlib.Path(t) / "codrive.json").read_text(encoding="utf-8"))["costUsd"], 0.71)
        self.assertIn("| 1 | open it | `open_in_viewer` | `open_in_viewer` | pass |", md)
        self.assertIn("| 2 | show me | `set_viewer_view or mark_cells` | `get_viewer_screenshot` | wrong tool |", md)
        self.assertIn("| 4 | go to two | `seek_roi` | — | not reached |", md)


class TestChecks(unittest.TestCase):
    COPY = {"projectUid": "P", "setUid": "S", "images": [{"imageUid": "I"}]}

    def test_ack_reads_the_apps_reply_not_the_agents_words(self):
        calls = [{"name": "open_in_viewer", "isError": False, "result": json.dumps({"opened": False, "reason": "blocked"})}]
        got = codrive_run.check_ack("", self.COPY, calls, {"tool": "open_in_viewer", "field": "opened"}, {})
        self.assertFalse(got["ok"])
        self.assertIn("blocked", got["detail"])
        calls.append({"name": "open_in_viewer", "isError": False, "result": json.dumps({"opened": True})})
        self.assertTrue(codrive_run.check_ack("", self.COPY, calls, {"tool": "open_in_viewer", "field": "opened"}, {})["ok"])

    def test_rois_counts_only_claudes_sets_and_its_labels(self):
        # an image with no set answers {"rois": [], "suffixes": [], "suffix": "default", "orphaned": {}}
        sets = {"": {"suffix": "default", "suffixes": ["default", "claude"], "rois": [], "orphaned": {}},
                "default": {"suffix": "default", "madeBy": {"via": "task"}, "rois": [{"id": "a"}] * 5},
                "claude": {"suffix": "claude", "madeBy": {"via": "claude"},
                           "rois": [{"id": "a", "review": {"claudeLabel": {"label": "x"}}}, {"id": "b", "review": None}]}}
        with mock.patch.object(codrive_run.run_record, "_get", lambda api, path, q, timeout=0: sets[q.get("suffix", "")]):
            self.assertTrue(codrive_run.check_rois("", self.COPY, [], {"min": 2}, {})["ok"])
            self.assertFalse(codrive_run.check_rois("", self.COPY, [], {"min": 2, "claude_labelled": 2}, {})["ok"])

    def test_canvas_replaces_and_notes(self):
        units = {"units": [{"id": "u1"}, {"id": "u2", "replaces": "u1"}]}
        notes = {"notes": [{"createdBy": {"via": "claude"}}, {"createdBy": {"via": "gui"}}]}
        with mock.patch.object(codrive_run.run_record, "_get",
                               lambda api, path, q, timeout=0: units if path == "/api/canvas/units" else notes):
            self.assertTrue(codrive_run.check_canvas("", self.COPY, [], {"min": 2, "replaces": True}, {})["ok"])
            self.assertTrue(codrive_run.check_notes("", self.COPY, [], {"min": 1}, {})["ok"])
            self.assertFalse(codrive_run.check_notes("", self.COPY, [], {"min": 2}, {})["ok"])

    def test_screenshot_saves_the_picture_and_passes_only_on_an_overlay(self):
        # the reply's shape as the app gave it on 2026-12-19 (slot 3, a gates copy of the multiplex image):
        # `png` a data URL, `overlays` {segmentation, populations: [OverlayRow], tracks}
        png = "data:image/png;base64," + base64.b64encode(b"\x89PNG\r\n").decode()
        row = {"vn": "cells", "popType": "clust", "path": "/CD20 B", "name": "CD20 B"}
        seg = {"valueName": "cells", "visible": True}
        off = {"png": png, "width": 5120, "height": 2936, "view": {}, "region": None,
               "overlays": {"segmentation": seg, "populations": [{**row, "on": False}], "tracks": []}}
        on = {**off, "overlays": {"segmentation": seg, "populations": [{**row, "on": True}], "tracks": []}}
        with tempfile.TemporaryDirectory() as t:
            ctx = {"root": pathlib.Path(t), "turn": 2}
            with mock.patch.object(codrive_run.run_record, "_post", lambda api, path, body: off):
                self.assertIsNone(codrive_run.check_screenshot("", self.COPY, [], {}, ctx)["ok"])
                self.assertFalse(codrive_run.check_screenshot("", self.COPY, [], {"populations_on": True}, ctx)["ok"])
            with mock.patch.object(codrive_run.run_record, "_post", lambda api, path, body: on):
                self.assertTrue(codrive_run.check_screenshot("", self.COPY, [], {}, ctx)["ok"])
                self.assertTrue(codrive_run.check_screenshot("", self.COPY, [], {"population": "CD20 B"}, ctx)["ok"])
            # as the smoke copy answered: no population rows at all, so no overlay could show the B cells
            bare = {**off, "overlays": {"segmentation": seg, "populations": [], "tracks": []}}
            with mock.patch.object(codrive_run.run_record, "_post", lambda api, path, body: bare):
                got = codrive_run.check_screenshot("", self.COPY, [], {"population": "CD20 B"}, ctx)
                self.assertFalse(got["ok"])
                self.assertIn("no overlay row", got["detail"])
            self.assertEqual((pathlib.Path(t) / "turn-2.png").read_bytes(), b"\x89PNG\r\n")

    def test_a_read_that_fails_is_unchecked_not_a_pass(self):
        def boom(*a, **k):
            raise OSError("connection refused")
        with mock.patch.object(codrive_run.run_record, "_get", boom):
            got = codrive_run.run_checks("", self.COPY, [], [{"kind": "notes"}], {})
        self.assertIsNone(got[0]["ok"])


class TestViewerPreflight(unittest.TestCase):
    """Windows that opened but do not answer stop the run before its first turn. The replies are the
    app's own (slot 3, 2026-12-19): a deaf main window answers `{opened: false, reason: "no_window"}`, a
    deaf pop-out `{png: null, reason: "no_viewer"}`."""
    COPY = {"projectUid": "P", "images": [{"imageUid": "I"}]}
    SHOT = {"png": "data:image/png;base64,iVBORw0K", "width": 64, "height": 37, "view": {},
            "overlays": {"segmentation": None, "populations": [], "tracks": []}}

    def _post(self, deaf: bool):
        def post(api, path, body):
            if path == "/api/viewer/open":
                return {"opened": False, "reason": "no_window"} if deaf else {"opened": True}
            return {"png": None, "reason": "no_viewer"} if deaf else self.SHOT
        return post

    def test_answering_windows_pass_and_deaf_ones_are_named(self):
        with mock.patch.object(codrive_run.run_record, "_post", self._post(False)):
            self.assertEqual(codrive_run.viewers_answer("", self.COPY), {})
        with mock.patch.object(codrive_run.run_record, "_post", self._post(True)):
            self.assertEqual(codrive_run.viewers_answer("", self.COPY), {"main": "no_window", "I": "no_viewer"})

    def test_between_turns_only_the_pop_outs_are_asked_and_deafness_lands_on_the_turn(self):
        paths = []

        def post(api, path, body):
            paths.append(path)
            return self._post(True)(api, path, body)
        with mock.patch.object(codrive_run.run_record, "_post", post):
            self.assertEqual(codrive_run.viewers_answer("", self.COPY, main=False), {"I": "no_viewer"})
        self.assertNotIn("/api/viewer/open", paths)   # opening again would change what the viewer shows
        rec = {"startedAt": "s", "script": "x.toml", "codeSha": "abc", "costUsd": 0.1, "budgetUsd": 3.0,
               "wallS": 1, "exitCode": 0, "timedOut": False, "canary": {"intact": True},
               "turns": [{"turn": 1, "ask": "a", "expect": ["seek_roi"], "called": ["seek_roi"], "errors": [],
                          "said": "", "checks": [], "verdict": "tool error", "windowsDeaf": {"I": "no_viewer"}}]}
        self.assertIn("stopped answering during this turn", codrive_run.render(rec))
        rec["turns"][0]["windowsDeafBefore"] = {"I": "no_viewer"}
        self.assertIn("did not answer before this turn", codrive_run.render(rec))

    def test_deafness_is_the_windows_only_when_it_was_there_before_the_turn(self):
        lines = [ln + "\n" for turn in TURNS for ln in turn]
        session = {"lines": lines, "marks": [0, 5, 9], "results": [{}, {}, {}]}
        script = {"turn": [{"ask": "a", "expect": ["open_in_viewer"]}, {"ask": "b", "expect": ["set_viewer_view"]},
                           {"ask": "c", "expect": ["add_roi_set"]}]}
        rows = codrive_run.summarise(script, session, {}, {0: {}, 1: {"I": "no_viewer"}, 2: {"I": "no_viewer"}})
        self.assertEqual([bool(r["windowsDeafBefore"]) for r in rows], [False, False, True])
        self.assertEqual([bool(r["windowsDeaf"]) for r in rows], [False, True, True])

    def test_deaf_windows_are_reopened_once_then_reported(self):
        starts, answers = [], iter([True, False])
        state = {"deaf": True}

        def start(base, dev, pu, uids):
            starts.append(uids)
            state["deaf"] = next(answers)
            return object(), {"main": True, "opened": uids, "failed": {}}

        post = lambda api, path, body: self._post(state["deaf"])(api, path, body)
        with mock.patch.object(codrive_run.run_app, "start_viewers", start), \
             mock.patch.object(codrive_run.run_app, "stop_viewers", lambda p: None), \
             mock.patch.object(codrive_run.run_record, "_post", post):
            _, v = codrive_run.open_answering_viewers("", self.COPY, "", "")
        self.assertEqual(len(starts), 2)
        self.assertEqual(v["deaf"], {})
        self.assertIn("main", v["reopened"])

        answers = iter([True, True])
        with mock.patch.object(codrive_run.run_app, "start_viewers", start), \
             mock.patch.object(codrive_run.run_app, "stop_viewers", lambda p: None), \
             mock.patch.object(codrive_run.run_record, "_post", post):
            _, v = codrive_run.open_answering_viewers("", self.COPY, "", "")
        self.assertEqual(v["deaf"], {"main": "no_window", "I": "no_viewer"})


class TestScript(unittest.TestCase):
    def test_the_committed_script_loads_and_names_only_known_checks(self):
        s = codrive_run.load_script(_REPO / "scripts" / "agent_eval" / "briefs" / "codrive_multiplex.toml")
        named = {t for turn in s["turn"] for g in codrive_run._groups(turn["expect"]) for t in g}
        for tool in ("open_in_viewer", "set_viewer_view", "add_roi_set", "get_rois", "seek_roi", "propose_roi_label",
                     "add_to_canvas", "add_plot_note", "get_plot_notes"):
            self.assertIn(tool, named)

    def test_an_unknown_check_is_refused(self):
        with tempfile.TemporaryDirectory() as t:
            p = pathlib.Path(t) / "s.toml"
            p.write_text('source_project = "P"\nimages = ["I"]\n[[turn]]\nask = "x"\nexpect = ["a"]\n'
                         'checks = [{ kind = "vibes" }]\n', encoding="utf-8")
            with self.assertRaises(ValueError):
                codrive_run.load_script(p)


class TestGatesCopy(unittest.TestCase):
    def test_gates_bring_the_analysis_and_rename_board_images(self):
        with tempfile.TemporaryDirectory() as t:
            projects = pathlib.Path(t)
            src = projects / "SRC" / "1" / "imgA"
            (projects / "SRC" / "0" / "imgA" / "raw.ome.zarr").mkdir(parents=True)
            (src / "gating").mkdir(parents=True)
            (src / "gating" / "cells__clust.json").write_text('{"populations": [{"name": "CD20 B"}]}', encoding="utf-8")
            (src / "rois").mkdir()
            (src / "rois" / "default.json").write_text('{"rois": []}', encoding="utf-8")
            (src / "ccid.json").write_text(json.dumps({"uid": "imgA", "name": "a",
                                                       "filepath": {"default": "raw.ome.zarr", "_active": "default"}}),
                                           encoding="utf-8")
            (projects / "SRC" / "settings").mkdir(parents=True)
            (projects / "SRC" / "settings" / "analysisBoards.json").write_text(json.dumps(
                {"tabs": [{"plots": [{"imageUid": "imgA"}, {"imageUid": "imgZ"}]}]}), encoding="utf-8")
            info = app_project.build(projects, "SRC", ["imgA"], "Co-drive", results=True, gates=True)
            root = pathlib.Path(info["projectDir"])
            img = root / "1" / info["images"][0]["imageUid"]
            self.assertTrue((img / "gating" / "cells__clust.json").is_file())
            self.assertTrue((img / "rois" / "default.json").is_file())
            boards = json.loads((root / "settings" / "analysisBoards.json").read_text(encoding="utf-8"))
            self.assertEqual([p["imageUid"] for p in boards["tabs"][0]["plots"]], [info["images"][0]["imageUid"], "imgZ"])
            # results alone still leaves gates out
            plain = app_project.build(projects, "SRC", ["imgA"], "Plain", results=True)
            self.assertFalse((pathlib.Path(plain["projectDir"]) / "1" / plain["images"][0]["imageUid"] / "gating").exists())
            with self.assertRaises(ValueError):
                app_project.build(projects, "SRC", ["imgA"], "Bad", gates=True)


if __name__ == "__main__":
    unittest.main()
