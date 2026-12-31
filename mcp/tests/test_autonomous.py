"""The autonomous surface's guard: project lock, route allow-list, output-name prefix, spec lookup."""
import asyncio
import base64
import json
import os
import unittest
from unittest import mock

from cecelia_mcp import autonomous as au
from cecelia_mcp.client import DisallowedRoute

DEFS = {"segment": [
    # `task` is the internal id; agents and chains use `fun_name`
    {"task": "cellposeSegment", "fun_name": "segment.cellpose", "scope": "image", "params": [
        {"key": "valueName", "type": "valueNameInput", "namespace": "labels", "default": "default"},
        {"key": "models", "type": "group", "params": [{"key": "cellDiameter", "type": "int"}]},
    ]},
], "tracking": [
    {"task": "bayesianTrackMeasures", "fun_name": "tracking.bayesian_track_measures", "params": [
        {"key": "valueName", "type": "valueNameSelection", "field": "labels", "default": "default"},
        {"key": "popsToTrack", "type": "popSelection", "default": []},
    ]},
]}


class FindSpec(unittest.TestCase):
    def test_matches_fun_name_not_internal_task_id(self):
        self.assertEqual(au.find_spec(DEFS, "segment.cellpose")["task"], "cellposeSegment")
        self.assertIsNone(au.find_spec(DEFS, "segment.cellposeSegment"))
        self.assertIsNone(au.find_spec(DEFS, "nope.cellpose"))


class OutputNames(unittest.TestCase):
    def test_no_prefix_allows_everything(self):
        self.assertEqual(au.output_name_violations(DEFS["segment"][0], {}, ""), [])

    def test_named_output_needs_prefix(self):
        spec = DEFS["segment"][0]
        self.assertTrue(au.output_name_violations(spec, {"valueName": "cells"}, "agent"))
        self.assertEqual(au.output_name_violations(spec, {"valueName": "agentCells"}, "agent"), [])

    def test_downstream_writes_into_input_set_and_pops(self):
        spec = DEFS["tracking"][0]
        self.assertTrue(au.output_name_violations(spec, {"valueName": "OTI"}, "agent"))
        bad = au.output_name_violations(spec, {"valueName": "agentOTI", "popsToTrack": ["OTI/qc"]}, "agent")
        self.assertEqual(len(bad), 1)
        self.assertEqual(au.output_name_violations(
            spec, {"valueName": "agentOTI", "popsToTrack": ["agentOTI/qc", "/qc"]}, "agent"), [])


class Overwrite(unittest.TestCase):
    """An unattended run may only replace its OWN outputs: `overwrite: true` needs the session prefix
    on every name the task writes, and is refused outright when there is no prefix."""
    SPEC = {"task": "cellposeSegment", "fun_name": "segment.cellpose", "params": [
        {"key": "outputValueName", "type": "valueNameInput", "namespace": "labels", "default": "default"},
        {"key": "overwrite", "type": "bool", "default": False},
    ]}

    def test_refused_outright_without_a_prefix(self):
        bad = au.output_name_violations(self.SPEC, {"outputValueName": "agentA", "overwrite": True}, "")
        self.assertEqual(len(bad), 1)
        self.assertIn("overwrite=true is refused", bad[0])
        self.assertIn("choose a new output name", bad[0])
        # without the toggle, no prefix still means no check at all
        self.assertEqual(au.output_name_violations(self.SPEC, {"outputValueName": "default"}, ""), [])

    def test_refused_on_a_name_outside_the_prefix(self):
        bad = au.output_name_violations(self.SPEC, {"outputValueName": "default", "overwrite": True}, "agent")
        self.assertTrue(any("overwrite=true on outputValueName='default' is refused" in b for b in bad))
        self.assertTrue(any("choose a new output name" in b for b in bad))

    def test_allowed_on_the_sessions_own_output(self):
        self.assertEqual(au.output_name_violations(
            self.SPEC, {"outputValueName": "agentSeg", "overwrite": True}, "agent"), [])

    def test_check_task_raises_lock_violation(self):
        c = au.AutonomousClient()
        c._definitions = {"segment": [self.SPEC]}
        with mock.patch.dict(os.environ, {au.PREFIX_ENV: ""}):
            with self.assertRaises(au.LockViolation) as cm:
                c.check_task("segment.cellpose", {"outputValueName": "x", "overwrite": True})
        self.assertIn("segment.cellpose: overwrite=true is refused", str(cm.exception))


class Lock(unittest.TestCase):
    def test_unset_lock_refuses_everything(self):
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: ""}):
            with self.assertRaises(au.LockViolation):
                au.check_project("abc123")

    def test_other_project_refused(self):
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "copy01"}):
            au.check_project("copy01")
            with self.assertRaises(au.LockViolation):
                au.check_project("tSJpBI")

    def test_request_checks_route_then_project(self):
        c = au.AutonomousClient("http://127.0.0.1:1")
        with self.assertRaises(DisallowedRoute):
            c._request("POST", "/api/chains/save", body={"projectUid": "copy01"})
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "copy01"}):
            with self.assertRaises(au.LockViolation):
                c._request("GET", "/api/gating/stats", {"projectUid": "tSJpBI"})

    def test_write_routes_are_gating_and_figures_only(self):
        writes = {path for m, path in au.AUTONOMOUS_ROUTES if m != "GET"}
        self.assertTrue(writes)
        # gates and figures — both create-only or Claude's own only, checked on the server
        self.assertTrue(all(p.startswith(("/api/gating/pop/", "/api/figures/")) for p in writes))
        # no-GUI mode's creation routes are a separate set, and additive (no delete/rename/move)
        self.assertFalse(au.NO_GUI_ROUTES & au.AUTONOMOUS_ROUTES)
        self.assertTrue(all(p.endswith(("/create", "/register")) for _, p in au.NO_GUI_ROUTES))


class NoGuiLock(unittest.TestCase):
    """No-GUI mode (CECELIA_MCP_NO_GUI=1, HEADLESS_MODE_PLAN D2): the lock is the named project plus
    the projects this session created, and creation routes open — only there."""

    def setUp(self):
        au._session_projects.clear()
        self.addCleanup(au._session_projects.clear)

    def test_created_project_joins_the_lock_only_in_no_gui_mode(self):
        au.allow_session_project("new001")
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "named1", "CECELIA_MCP_NO_GUI": "1"}):
            au.check_project("named1")
            au.check_project("new001")
            with self.assertRaisesRegex(au.LockViolation, "pixi run chat"):
                au.check_project("other1")
        # the eval sandbox: a session project never widens the lock
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "named1", "CECELIA_MCP_NO_GUI": ""}):
            with self.assertRaises(au.LockViolation):
                au.check_project("new001")

    def test_new_project_session_starts_empty_and_says_how_to_start(self):
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "", "CECELIA_MCP_NO_GUI": "1"}):
            with self.assertRaisesRegex(au.LockViolation, "create_project"):
                au.check_project("abc123")
            self.assertEqual(au.allowed_projects(), [])

    def test_creation_routes_open_only_in_no_gui_mode(self):
        c = au.AutonomousClient("http://127.0.0.1:1")
        with mock.patch.dict(os.environ, {"CECELIA_MCP_NO_GUI": ""}):
            with self.assertRaises(DisallowedRoute):
                c._request("POST", "/api/projects/create", body={"name": "x"})
        with mock.patch.dict(os.environ, {"CECELIA_MCP_NO_GUI": "1", au.PROJECT_ENV: "named1"}), \
                mock.patch.object(au, "http_json", return_value={"uid": "s1"}) as http:
            c._request("POST", "/api/sets/create", body={"projectUid": "named1", "name": "a"})
            self.assertEqual(http.call_count, 1)
            with self.assertRaises(au.LockViolation):        # still inside the lock
                c._request("POST", "/api/sets/create", body={"projectUid": "other1", "name": "a"})

    def test_create_project_adds_it_to_the_lock(self):
        c = au.AutonomousClient("http://x")
        reply = {"project": {"uid": "new001", "name": "Expt", "path": "/p/new001"}}
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "", "CECELIA_MCP_NO_GUI": "1"}), \
                mock.patch.object(au, "http_json", return_value=reply):
            self.assertEqual(c.create_project("Expt")["projectUid"], "new001")
            au.check_project("new001")

    def test_register_names_the_paths_it_skipped(self):
        import tempfile
        c = au.AutonomousClient("http://x")
        with tempfile.NamedTemporaryFile(suffix=".tif") as f, \
                mock.patch.dict(os.environ, {au.PROJECT_ENV: "named1", "CECELIA_MCP_NO_GUI": "1"}), \
                mock.patch.object(au, "http_json", return_value={"images": [
                    {"uid": "i1", "name": "a", "filepath": f.name}]}) as http:
            got = c.register_images("named1", "s1", [f.name, "/no/such.tif", "rel.tif"])
            self.assertEqual(got["skipped"], ["/no/such.tif", "rel.tif"])
            self.assertEqual(got["images"][0]["imageUid"], "i1")
            self.assertEqual(http.call_args[0][4]["filepaths"], [f.name])
            with self.assertRaisesRegex(au.ApiError, "absolute path"):
                c.register_images("named1", "s1", ["rel.tif"])

    def test_switch_rejects_a_typo(self):
        from cecelia_mcp.no_gui import no_gui_enabled
        with mock.patch.dict(os.environ, {"CECELIA_MCP_NO_GUI": "yes"}):
            with self.assertRaises(ValueError):
                no_gui_enabled()


class NoGuiTools(unittest.TestCase):
    """The creation tools exist only in no-GUI mode: the eval sandbox's agent never sees them."""

    def _tool_names(self, no_gui: str) -> set[str]:
        import importlib
        from cecelia_mcp import autonomous_server
        with mock.patch.dict(os.environ, {"CECELIA_MCP_NO_GUI": no_gui}):
            mod = importlib.reload(autonomous_server)
            names = {t.name for t in asyncio.run(mod.mcp.list_tools())}
            text = mod.INSTRUCTIONS
        importlib.reload(autonomous_server)
        return names, text

    def test_registered_and_named_only_with_the_switch(self):
        creation = {"create_project", "create_set", "register_images"}
        names, text = self._tool_names("")
        self.assertFalse(creation & names)
        self.assertNotIn("register_images", text)
        names, text = self._tool_names("1")
        self.assertTrue(creation <= names)
        for t in creation | {"importImages.omezarr"}:
            self.assertIn(t, text)

    def test_its_own_tools_are_the_listed_ones(self):
        # tools.json `autonomous` = this server's own tools (all of them with no GUI); the rest it
        # registers are the observer's gating + figure toolsets, listed once under `observer`.
        from cecelia_mcp import tool_kinds
        names, _ = self._tool_names("1")
        self.assertEqual(sorted(tool_kinds.AUTONOMOUS), sorted(names - set(tool_kinds.OBSERVER)))
        self.assertIn("add_gate", names & set(tool_kinds.OBSERVER))


class GuiMode(unittest.TestCase):
    """GUI mode (CECELIA_MCP_GUI=1, docs/todo/AGENT_GUI_RUNS_PLAN.md): the plugin's server in a GUI user's
    own session. Locked per call to the project open in the app; refuses runs that change the user's results
    or what their images open on, or that would replace an existing output (the server's /api/tasks/write-check)."""

    GUI = {"CECELIA_MCP_GUI": "1", "CECELIA_MCP_NO_GUI": "", au.PROJECT_ENV: ""}
    PROJECTS = {"projects": [{"uid": "older1", "lastOpenedAt": "2026-11-27T10:00:00"},
                             {"uid": "open01", "lastOpenedAt": "2026-11-28T09:00:00"},
                             {"uid": "never1"}]}
    DEFS = {"clustRegions": [{"task": "clustRegions", "fun_name": "clustRegions.cluster", "scope": "image",
                              "params": [{"key": "valueNameSuffix", "type": "valueNameInput",
                                          "namespace": "regions", "default": "default"}]}]}

    def _client(self, check: dict):
        c = au.AutonomousClient("http://x")
        replies = {"/api/projects": self.PROJECTS, "/api/tasks/definitions": self.DEFS,
                   "/api/tasks/write-check": check}
        return c, mock.patch.object(c, "_request", side_effect=lambda m, r, *a, **k: replies[r])

    def test_the_lock_is_the_project_open_in_the_app(self):
        c, req = self._client({})
        with mock.patch.dict(os.environ, self.GUI), req:
            self.assertEqual(c.gui_project(), "open01")
            c.check_project("open01")
            with self.assertRaisesRegex(au.LockViolation, "not the one open in Cecelia"):
                c.check_project("older1")
        with mock.patch.dict(os.environ, self.GUI):
            with self.assertRaisesRegex(au.LockViolation, "no project is open"):
                au.check_project("open01", "")

    def test_a_new_regions_suffix_runs(self):
        c, req = self._client({"output": {"name": "gBT", "ns": "regions", "into": False,
                                          "key": "valueNameSuffix"}})
        with mock.patch.dict(os.environ, self.GUI), req, \
                mock.patch.object(c, "_ws_send", return_value=[]) as ws:
            out = c.run_task("open01", "clustRegions.cluster", {"valueNameSuffix": "gBT"}, ["img1"])
        self.assertEqual(ws.call_count, 1)
        self.assertEqual(out["tasks"][0]["status"], "submitted")

    def test_a_taken_suffix_is_refused_with_a_free_one(self):
        c, req = self._client({"output": {"name": "gBT", "ns": "regions", "into": False,
                                          "key": "valueNameSuffix"},
                               "replaces": {"img1": {"name": "gBT", "taskId": "t0"}}, "free": "gBT_2"})
        with mock.patch.dict(os.environ, self.GUI), req, mock.patch.object(c, "_ws_send") as ws:
            with self.assertRaisesRegex(au.LockViolation, "valueNameSuffix='gBT_2'"):
                c.run_task("open01", "clustRegions.cluster", {"valueNameSuffix": "gBT"}, ["img1"])
        ws.assert_not_called()

    def test_without_gui_mode_nothing_asks_the_write_check(self):
        c, req = self._client({"replaces": {"img1": {}}})
        with mock.patch.dict(os.environ, {"CECELIA_MCP_GUI": "", au.PROJECT_ENV: "open01"}), req as r, \
                mock.patch.object(c, "_ws_send", return_value=[]):
            c.run_task("open01", "clustRegions.cluster", {"valueNameSuffix": "gBT"}, ["img1"])
        self.assertNotIn("/api/tasks/write-check", [call.args[1] for call in r.call_args_list])

    def test_a_chain_tracking_into_the_users_set_is_refused(self):
        c = au.AutonomousClient("http://x")
        seg = {"output": {"name": "B", "ns": "labels", "into": True, "key": "valueName"}}
        replies = {"/api/projects": self.PROJECTS, "/api/tasks/definitions": DEFS,
                   "/api/chains/get": {"name": "seg", "nodes": [
                       {"id": "n1", "fn": "segment.cellpose", "params": {"valueName": "B"}}]},
                   "/api/tasks/write-check": seg}
        with mock.patch.dict(os.environ, self.GUI), \
                mock.patch.object(c, "_request", side_effect=lambda m, r, *a, **k: replies[r]), \
                mock.patch.object(c, "_ws_send") as ws:
            with self.assertRaisesRegex(au.LockViolation, "label set 'B'"):
                c.run_chain("open01", "seg", ["img1"])
        ws.assert_not_called()

    def _run_segment_then_track(self, *, edges, seg_extra=None, track_name="cellsP1"):
        """run_chain on segment → track, each node answered as /api/tasks/write-check answers it on an image
        where no `cellsP1` exists yet: the track has no `aiMade`."""
        c = au.AutonomousClient("http://x")
        chain = {"name": "frag", "edges": edges, "nodes": [   # listed track first: order is the edges', not the list's
            {"id": "track", "fn": "tracking.bayesian_track_measures", "params": {"valueName": track_name}},
            {"id": "pass1", "fn": "segment.cellpose", "params": {"valueName": "cellsP1"}}]}
        checks = {"segment.cellpose": {"output": {"name": "cellsP1", "ns": "labels", "into": False,
                                                  "key": "valueName"}, "measures": True, **(seg_extra or {})},
                  "tracking.bayesian_track_measures": {"output": {"name": track_name, "ns": "labels", "into": True,
                                                                  "key": "valueName"}}}
        replies = {"/api/projects": self.PROJECTS, "/api/tasks/definitions": DEFS, "/api/chains/get": chain,
                   "/api/chains/runs": {"runs": [{"chainName": "frag", "runId": "r1", "createdAt": 9e12}]}}

        def request(method, route, params=None, body=None, **kw):
            return checks[body["funName"]] if route == "/api/tasks/write-check" else replies[route]
        with mock.patch.dict(os.environ, self.GUI), mock.patch.object(c, "_request", side_effect=request), \
                mock.patch.object(c, "_ws_send", return_value=[{"type": "chain:run:started"}]) as ws:
            try:
                return c.run_chain("open01", "frag", ["img1"]), ws
            except au.LockViolation as e:
                return str(e), ws

    def test_a_chain_may_track_into_the_set_its_own_upstream_step_creates(self):
        out, ws = self._run_segment_then_track(edges=[{"from": "pass1", "to": "track"}])
        self.assertEqual(out["runId"], "r1")
        self.assertEqual(ws.call_count, 1)

    def test_a_chain_step_is_still_refused_when_no_upstream_step_creates_its_set(self):
        into_users = "which the user made"
        for why, kw in {
            "parallel branch": {"edges": []},
            "maker runs after": {"edges": [{"from": "track", "to": "pass1"}]},
            "another set": {"edges": [{"from": "pass1", "to": "track"}], "track_name": "Bcells"},
            "maker replaces an existing set": {"edges": [{"from": "pass1", "to": "track"}],
                                               "seg_extra": {"replaces": {"img1": {}}}},
        }.items():
            with self.subTest(why):
                out, ws = self._run_segment_then_track(**kw)
                self.assertIn(into_users, out)
                ws.assert_not_called()

    def test_reload_modules_reports_what_changed_and_rereads_the_specs(self):
        c, _ = self._client({})
        c._definitions = {"old": []}
        reply = {"dir": "/m", "modules": [{"path": "/m/a.jl"}], "loaded": ["/m/b.jl"], "removed": [], "skipped": ["/m/a.jl"],
                 "failed": [{"path": "/m/c.jl", "error": "x"}], "clashes": [], "runnerStale": ["/m/a.jl"],
                 "runnerRestartRequired": True}
        with mock.patch.dict(os.environ, self.GUI), mock.patch.object(c, "_request", return_value=reply) as req:
            out = c.reload_modules()
        self.assertEqual(req.call_args.args[:2], ("POST", "/api/tasks/custom-modules/reload"))
        self.assertEqual(out, {"dir": "/m", "loaded": ["/m/b.jl"], "removed": [], "clashes": [],
                               "failed": [{"path": "/m/c.jl", "error": "x"}],
                               "restartNeeded": True, "stale": ["/m/a.jl"]})
        self.assertIsNone(c._definitions)

    def test_a_task_missing_from_the_cached_specs_is_looked_up_again(self):
        """2026-12-22: the user can press Reload in the app, which this server never hears about."""
        spec = {"fun_name": "segment.gapPieces", "params": []}
        for why, cached in {"written since": {}, "loaded since": {"segment": [{**spec, "notLoaded": True}]}}.items():
            with self.subTest(why):
                c = au.AutonomousClient("http://x")
                c._definitions = cached
                with mock.patch.object(c, "_request", return_value={"segment": [spec]}) as req:
                    self.assertEqual(c.check_task("segment.gapPieces", {}), spec)
                    c.check_task("segment.gapPieces", {})
                self.assertEqual(req.call_count, 1)   # a known task is not fetched again

    def test_a_task_that_is_not_loaded_or_unknown_is_refused_by_name(self):
        c = au.AutonomousClient("http://x")
        served = {"segment": [{"fun_name": "segment.gapPieces", "params": [], "notLoaded": True}]}
        with mock.patch.object(c, "_request", return_value=served):
            with self.assertRaisesRegex(au.ApiError, "not loaded.*reload_modules"):
                c.check_task("segment.gapPieces", {})
            with self.assertRaisesRegex(au.ApiError, "unknown task 'segment.nope'"):
                c.check_task("segment.nope", {})

    def test_gui_routes_open_only_in_gui_mode(self):
        c = au.AutonomousClient("http://127.0.0.1:1")
        with mock.patch.dict(os.environ, {"CECELIA_MCP_GUI": ""}):
            with self.assertRaises(DisallowedRoute):
                c._request("GET", "/api/projects")
        self.assertFalse(au.GUI_ROUTES & au.AUTONOMOUS_ROUTES)

    def test_switch_rejects_a_typo_and_both_modes(self):
        from cecelia_mcp.gui_mode import gui_mode_enabled
        with mock.patch.dict(os.environ, {"CECELIA_MCP_GUI": "yes"}):
            with self.assertRaises(ValueError):
                gui_mode_enabled()
        with mock.patch.dict(os.environ, {"CECELIA_MCP_GUI": "1", "CECELIA_MCP_NO_GUI": "1"}):
            with self.assertRaises(ValueError):
                gui_mode_enabled()


class RecordRoiMovies(unittest.TestCase):
    """record_roi_movies sends the viewer's Record → ROIs request (`QuickMovie.vue` `recordRois`) with no
    viewer: `sockets.jl` `handle_movie_record` reads `rois` and hands it to `run_roi_offline`."""

    GUI = GuiMode.GUI

    def _record(self, frames=(), **kw):
        c = au.AutonomousClient("http://x")
        args = dict(project_uid="open01", image_uid="img1", roi_set="blebHits", roi_ids=[],
                    label_set="", version="", fps=15, pad_frames=2, sheet="also", suffix="",
                    label_contour=1)
        args.update(kw)
        with mock.patch.dict(os.environ, self.GUI), \
                mock.patch.object(c, "_request", side_effect=lambda m, r, *a, **k: GuiMode.PROJECTS), \
                mock.patch.object(c, "_ws_send", return_value=list(frames)) as ws:
            out = c.record_roi_movies(**args)
        return out, ws

    def test_the_request_is_the_viewers_roi_record(self):
        out, ws = self._record(roi_ids=["r1", "r2"], label_set="Bcells", pad_frames=99, fps=0)
        msg = ws.call_args.args[0]
        self.assertEqual(msg["type"], "movie:record")
        self.assertEqual((msg["projectUid"], msg["imageUid"]), ("open01", "img1"))
        self.assertEqual(msg["rois"], {"suffix": "blebHits", "ids": ["r1", "r2"], "sheet": True,
                                       "sheetOnly": False, "padFrames": 99})
        self.assertEqual(msg["labelValueNames"], ["Bcells"])
        self.assertEqual(msg["valueNames"], [])          # empty = the image's default version
        self.assertEqual(msg["fps"], 1)
        self.assertTrue(msg["numbered"])                 # a taken name is numbered, never replaced
        self.assertEqual(out["tasks"][0], {"taskId": msg["taskId"], "imageUid": "img1", "scope": "image",
                                           "status": "submitted", "log": []})

    def test_no_label_set_sends_no_masks(self):
        _, ws = self._record(sheet="")
        msg = ws.call_args.args[0]
        self.assertEqual(msg["labelValueNames"], [])
        self.assertEqual((msg["rois"]["sheet"], msg["rois"]["sheetOnly"]), (False, False))

    def test_sheet_only(self):
        _, ws = self._record(sheet="only")
        self.assertEqual((ws.call_args.args[0]["rois"]["sheet"], ws.call_args.args[0]["rois"]["sheetOnly"]),
                         (True, True))

    def test_an_immediate_failure_is_reported(self):
        out, _ = self._record(frames=[{"type": "task:log", "line": "[ERROR] no ROI set 'x' on this image"},
                                      {"type": "task:status", "status": "failed"}])
        self.assertEqual(out["tasks"][0]["status"], "failed")
        self.assertIn("no ROI set", out["tasks"][0]["log"][0])

    def test_refusals_send_nothing(self):
        for kw, why in [({"project_uid": "older1"}, "not the one open"), ({"roi_set": ""}, "name the ROI set"),
                        ({"sheet": "yes"}, "sheet must be")]:
            with self.subTest(kw=kw), self.assertRaisesRegex(au.LockViolation, why):
                self._record(**kw)


class GuiWriteRefusals(unittest.TestCase):
    """What a GUI-mode run may write, from /api/tasks/write-check's answer (gui_mode.write_refusals)."""

    def _bad(self, output, **extra):
        from cecelia_mcp.gui_mode import write_refusals
        return write_refusals("t.x", {"output": output, **extra})

    def test_runs_that_only_add_run(self):
        self.assertEqual(self._bad({"name": "gBT", "ns": "regions"}), [])
        self.assertEqual(self._bad({"name": "default", "ns": "", "into": False}), [])   # a new image
        self.assertEqual(self._bad({"name": "registered", "ns": ""}, effect="new-image"), [])  # register
        # a new segmentation, measured or not: Claude's run never makes it the active set (run_by_ai)
        self.assertEqual(self._bad({"name": "B", "ns": "labels"}), [])
        self.assertEqual(self._bad({"name": "B", "ns": "labels"}, measures=True), [])
        # measuring or tracking into a set Claude made changes only Claude's work
        self.assertEqual(self._bad({"name": "B", "ns": "labels", "into": True}, aiMade=True), [])

    def test_hand_edits_on_claudes_own_set_are_the_users(self):
        bad = self._bad({"name": "B", "ns": "labels", "into": True}, aiMade=True, trackEdits={"i1": 2, "i2": 1})
        self.assertEqual(len(bad), 1)
        self.assertIn("3 track edit(s)", bad[0])

    def test_what_changes_the_users_results_is_refused(self):
        self.assertTrue(self._bad({"name": "B", "ns": "labels", "into": True}))        # tracking into the user's B
        # measuring where the image's default segmentation is unclear (label_props_active_pin)
        bad = self._bad({"name": "B", "ns": "labels"}, measures=True, defaultUnclear=["i2", "i1"])
        self.assertEqual(len(bad), 1)
        self.assertIn("i1, i2", bad[0])
        self.assertTrue(self._bad({"name": "smoothed", "ns": ""}))                     # undeclared effect
        self.assertTrue(self._bad({"name": "denoised", "ns": ""}, effect="new-version"))
        self.assertTrue(self._bad({"name": "default", "ns": "", "into": True}))        # rewrites its input

    def test_a_run_naming_no_output_runs_only_on_new_declared_columns(self):
        from cecelia_mcp.gui_mode import write_refusals
        self.assertTrue(write_refusals("segment.correct", {}))                         # nothing declared
        cols = ["live.cell.hmm.state.s4"]
        self.assertEqual(write_refusals("behaviour.hmm", {"columns": cols}), [])
        bad = write_refusals("behaviour.hmm", {"columns": cols, "columnsTaken": {"i2": cols, "i1": cols}})
        self.assertEqual(len(bad), 1)
        self.assertIn("live.cell.hmm.state.s4", bad[0])
        self.assertIn("i1, i2", bad[0])

    def test_a_write_into_the_users_set_runs_when_all_it_writes_is_new(self):
        # track measures: the task answers every column it writes or drops (`task_written_columns`)
        into = {"name": "B", "ns": "labels", "into": True}
        cols = ["live.cell.speed", "live.track.speed"]
        self.assertEqual(self._bad(into, columns=cols), [])
        bad = self._bad(into, columns=cols, columnsTaken={"i1": ["live.track.speed"]})
        self.assertEqual(len(bad), 1)
        self.assertIn("live.track.speed", bad[0])
        self.assertIn("let the user run it", bad[0])
        # columns never excuse what else the run would replace, and Claude's own set needs none of this
        self.assertTrue(self._bad(into, columns=cols, replaces={"i1": {}}))
        self.assertEqual(self._bad(into, columns=cols, columnsTaken={"i1": cols}, aiMade=True), [])

    def test_a_replace_names_the_images_and_the_free_name(self):
        bad = self._bad({"name": "gBT", "ns": "regions", "key": "valueNameSuffix"},
                        replaces={"i2": {}, "i1": {}}, free="gBT_2")
        self.assertEqual(len(bad), 1)
        self.assertIn("i1, i2", bad[0])
        self.assertIn("valueNameSuffix='gBT_2'", bad[0])

    def test_a_kept_analysis_replace_names_its_run_folder(self):
        from cecelia_mcp.gui_mode import write_refusals
        bad = write_refusals("analysis.afVsOld", {
            "output": {"name": "run1", "ns": "analysis", "key": "run"},
            "replaces": {"i1": {}, "i2": {}}, "free": "run1_2"})
        self.assertEqual(len(bad), 1)
        self.assertIn("analyses/afVsOld/run1", bad[0])
        self.assertIn("run='run1_2'", bad[0])
        self.assertNotIn("image(s)", bad[0])   # one project folder, not a per-image output
        self.assertNotIn("partial", bad[0])     # no `finished` field: nothing claimed about the folder

    def test_a_kept_analysis_replace_says_an_unfinished_run_is_partial(self):
        from cecelia_mcp.gui_mode import write_refusals
        check = {"output": {"name": "run1", "ns": "analysis", "key": "run"},
                 "replaces": {"i1": {}}, "free": "run1_2"}
        bad = write_refusals("analysis.afVsOld", {**check, "finished": False})
        self.assertIn("never finished (no _run.json): its tables are partial", bad[0])
        self.assertIn("run='run1_2'", bad[0])
        self.assertNotIn("partial", write_refusals("analysis.afVsOld", {**check, "finished": True})[0])


class GuiTools(unittest.TestCase):
    """GUI mode registers the run and wait tools (and run_scratch) only — gating and figures stay the observer's."""

    def test_only_the_run_tools(self):
        import importlib
        from cecelia_mcp import autonomous_server
        with mock.patch.dict(os.environ, {"CECELIA_MCP_GUI": "1", "CECELIA_MCP_NO_GUI": ""}):
            mod = importlib.reload(autonomous_server)
            names = {t.name for t in asyncio.run(mod.mcp.list_tools())}
            text = mod.INSTRUCTIONS
        importlib.reload(autonomous_server)
        self.assertEqual(names, {"get_lock", "run_task", "wait_for_tasks", "run_chain", "wait_for_chain",
                                 "run_scratch", "promote_scratch", "reload_modules", "replace_gate",
                                 "record_roi_movies"})
        self.assertIn("approving each call", text)
        self.assertIn("free name", text)


class RunChainStoredName(unittest.TestCase):
    def test_runs_under_the_name_the_server_stored(self):
        # create_chain repairs "Drift + segment" to "Drift segment"; an agent that then runs the name
        # it SENT must still start the stored chain — the GET resolves it, chain:run must use the result
        c = au.AutonomousClient("http://x")
        replies = {"/api/chains/get": {"name": "Drift segment", "nodes": []},
                   "/api/chains/runs": {"runs": [{"chainName": "Drift segment", "runId": "r1",
                                                  "createdAt": 9e12}]}}
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "copy01"}), \
                mock.patch.object(c, "_request", side_effect=lambda m, r, *a, **k: replies[r]), \
                mock.patch.object(c, "_ws_send", return_value=[{"type": "chain:run:started"}]) as ws:
            out = c.run_chain("copy01", "Drift + segment", ["img1"])
        self.assertEqual(ws.call_args[0][0]["chain"], "Drift segment")
        self.assertEqual((out["chain"], out["runId"]), ("Drift segment", "r1"))


# Shape copied from a stored chain file (settings/chains/*.json, served raw by /api/chains/get):
# node ids are `<fn>.<ms>`, edges `{from, to}`, the start dot is `startTargets`.
DRIFT, DENOISE, SEG = ("cleanupImages.driftCorrect.1", "cleanupImages.denoise.2",
                       "segment.coastalMeasure.3")
STARTED_AT_SEG = {"name": "Segment", "nodes": [
    {"id": DRIFT, "fn": "cleanupImages.driftCorrect", "params": {}},
    {"id": DENOISE, "fn": "cleanupImages.denoise", "params": {}},
    {"id": SEG, "fn": "segment.coastalMeasure", "params": {}}],
    "edges": [{"from": DRIFT, "to": DENOISE}, {"from": DENOISE, "to": SEG}],
    "startTargets": [SEG]}


class RunChainChecksOnlyWhatRuns(unittest.TestCase):
    def test_steps_before_the_start_dot_are_not_run(self):
        self.assertEqual([n["id"] for n in au.nodes_that_run(STARTED_AT_SEG)], [SEG])

    def test_a_start_mid_chain_keeps_everything_downstream(self):
        self.assertEqual([n["id"] for n in au.nodes_that_run({**STARTED_AT_SEG, "startTargets": [DENOISE]})],
                         [DENOISE, SEG])

    def test_no_start_or_a_stale_one_runs_the_whole_chain(self):
        # the executor falls back to the whole chain, so the guard must check every step
        for targets in ([], ["gone.1"]):
            self.assertEqual(len(au.nodes_that_run({**STARTED_AT_SEG, "startTargets": targets})), 3)

    def test_run_chain_does_not_refuse_a_step_that_will_not_run(self):
        c = au.AutonomousClient("http://x")
        replies = {"/api/chains/get": STARTED_AT_SEG, "/api/chains/runs": {"runs": []}}
        checked = []
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "copy01"}), \
                mock.patch.object(c, "_request", side_effect=lambda m, r, *a, **k: replies[r]), \
                mock.patch.object(c, "check_task", side_effect=lambda fn, p: checked.append(fn)), \
                mock.patch.object(c, "check_writes"), \
                mock.patch.object(au.time, "sleep"), \
                mock.patch.object(c, "_ws_send", return_value=[{"type": "chain:run:started"}]):
            c.run_chain("copy01", "Segment", ["img1"])
        self.assertEqual(checked, ["segment.coastalMeasure"])


class WaitChainManualStep(unittest.TestCase):
    def test_a_run_parked_for_a_person_is_settled_not_finished(self):
        # nothing queued or running, but a manual step waits: wait_chain must stop (no point polling)
        # and must not report the run as finished
        c = au.AutonomousClient("http://x")
        replies = {"/api/chains/run": {"chainName": "c", "nodes": [],
                                       "imageStates": {"img1": {"seg": "done", "gate": "waiting"}}},
                   "/api/tasks": []}
        with mock.patch.object(c, "_request", side_effect=lambda m, r, *a, **k: replies[r]):
            out = c.wait_chain("copy01", "r1", timeout_s=60, poll_s=0)
        self.assertTrue(out["waiting"])
        self.assertFalse(out["finished"])


class TaskStatesHistoryFallback(unittest.TestCase):
    def test_a_capped_history_is_read_whole_before_giving_up(self):
        c = au.AutonomousClient("http://x")
        c._launched["t1"] = ("tSJpBI", "segment.cellpose", "img1", "2026-10-27T10:00:00")
        row = {"fun": "segment.cellpose", "imageUid": "img1", "at": "2026-10-27T10:00:05", "runStatus": "failed"}
        def reply(method, route, params=None, *a, **k):
            if route == "/api/tasks/history":
                # narrowed on the route, not paged project-wide
                assert params["fun"] == "segment.cellpose" and params["imageUid"] == "img1", params
                return ({"history": [row], "total": 201, "truncated": False} if params["limit"] == 201
                        else {"history": [], "total": 201, "truncated": True})
            return []
        with mock.patch.object(c, "_request", side_effect=reply):
            self.assertEqual({"t1": "failed"}, c.task_states(["t1"]))

    def test_a_skipped_row_is_not_the_outcome(self):
        # a set-scope launch (uid "") that dropped an excluded member: its `skipped` row is newer and
        # matches fun + time, but it is not a run — the task stays unknown until a real run row lands
        c = au.AutonomousClient("http://x")
        c._launched["t1"] = ("tSJpBI", "behaviour.hmm", "", "2026-10-27T10:00:00")
        skip = {"fun": "behaviour.hmm", "imageUid": "img9", "at": "2026-10-27T10:00:01",
                "runStatus": "skipped", "reason": "image excluded from further processing"}
        reply = lambda m, route, *a, **k: ({"history": [skip], "total": 0, "truncated": False}
                                           if route == "/api/tasks/history" else [])
        with mock.patch.object(c, "_request", side_effect=reply):
            self.assertEqual({"t1": "unknown"}, c.task_states(["t1"]))


class RequireMeasured(unittest.TestCase):
    def test_refuses_when_api_resolves_a_different_value_name(self):
        c = au.AutonomousClient("http://x")
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "copy01"}), \
                mock.patch.object(c, "_request", return_value={"valueName": "default"}) as req:
            with self.assertRaisesRegex(au.ApiError, "no measurements"):
                c.add_gate("copy01", "img", "T", "pos", {"kind": "rectangle"})
            self.assertEqual(req.call_count, 1)          # never reached the write
        with mock.patch.object(c, "_request", return_value={"valueName": "T"}):
            c._require_measured("copy01", "img", "T")

    def test_a_write_keeps_to_the_label_set_prefix(self):
        c = au.AutonomousClient("http://x")
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "copy01", au.PREFIX_ENV: "agent"}), \
                mock.patch.object(c, "_request", return_value={"valueName": "T"}) as req:
            with self.assertRaisesRegex(au.LockViolation, "starting with 'agent'"):
                c.delete_gate("copy01", "img", "T", "/pos")
            req.assert_not_called()
            c.gate_stats("copy01", "img", "T", "/pos")   # a read of another label set is fine


class GatingWrites(unittest.TestCase):
    def test_writes_go_to_the_claude_scoped_routes(self):
        # never /api/gating/pop/add, set-gate or delete — those change the user's populations too
        c = au.AutonomousClient("http://x")
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "copy01"}), \
                mock.patch.object(c, "_require_measured"), \
                mock.patch.object(c, "_request", return_value={"ok": True}) as req:
            c.add_gate("copy01", "img", "T", "pos", {"kind": "rectangle"}, dry_run=True)
            self.assertEqual(req.call_args[0][:2], ("POST", "/api/gating/pop/add-gate"))
            self.assertTrue(req.call_args.kwargs["body"]["dryRun"])
            c.add_boolean_pop("copy01", "img", "T", "notpos", not_pops=["/pos"])
            self.assertEqual(req.call_args[0][:2], ("POST", "/api/gating/pop/add-boolean"))
            c.add_filter_pop("copy01", "img", "T", "big", [{"measure": "area", "fun": "gt", "values": 50}])
            self.assertEqual(req.call_args[0][:2], ("POST", "/api/gating/pop/add-filter"))
            c.add_cluster_pops("copy01", "img", "T", "movement", [{"name": "fast", "clusters": [0, 2]}],
                               pop_type="trackclust")
            self.assertEqual(req.call_args[0][:2], ("POST", "/api/gating/pop/add-cluster-pops"))
            self.assertEqual(req.call_args.kwargs["body"]["popType"], "trackclust")
            c.set_cluster_pops("copy01", "img", "T", "movement", [{"path": "/fast", "clusters": [0]}],
                               pop_type="trackclust")
            self.assertEqual(req.call_args[0][:2], ("POST", "/api/gating/pop/set-cluster-pops"))
            c.set_gate("copy01", "img", "T", "/pos", {"kind": "rectangle"})
            self.assertEqual(req.call_args[0][:2], ("POST", "/api/gating/pop/set-own-gate"))
            self.assertEqual(req.call_args.kwargs["body"]["path"], "/pos")
            c.delete_gate("copy01", "img", "T", "/pos")
            self.assertEqual(req.call_args[0][:2], ("POST", "/api/gating/pop/delete-own"))
        for route in ("/api/gating/pop/add", "/api/gating/pop/set-gate", "/api/gating/pop/delete"):
            self.assertNotIn(("POST", route), au.AUTONOMOUS_ROUTES)


class ReplaceGate(unittest.TestCase):
    """replace_gate moves a gate set_gate refuses — only where the user approves each call, and only at
    the count the call names."""

    def test_never_offered_to_the_unattended_runner(self):
        import importlib
        from cecelia_mcp import autonomous_server
        with mock.patch.dict(os.environ, {"CECELIA_MCP_GUI": "", "CECELIA_MCP_NO_GUI": ""}):
            mod = importlib.reload(autonomous_server)
            names = {t.name for t in asyncio.run(mod.mcp.list_tools())}
        importlib.reload(autonomous_server)
        self.assertNotIn("replace_gate", names)
        self.assertIn("set_gate", names)

    def test_dry_run_then_the_approved_count_or_nothing(self):
        c = au.AutonomousClient("http://x")
        calls = []

        def answer(method, route, body=None, **_):
            calls.append(body)
            return {"ok": True, "count": 120, "dryRun": body["dryRun"]}
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "copy01"}), \
                mock.patch.object(c, "_require_measured"), \
                mock.patch.object(c, "_request", side_effect=answer):
            # no expect_count: the dry run alone
            self.assertTrue(c.replace_gate("copy01", "img", "T", "/qc", {"kind": "rectangle"})["dryRun"])
            self.assertEqual([b["dryRun"] for b in calls], [True])
            self.assertTrue(all(b["supersede"] and b["path"] == "/qc" for b in calls))
            # a count other than the one approved: refused, nothing written
            calls.clear()
            with self.assertRaises(au.ApiError) as e:
                c.replace_gate("copy01", "img", "T", "/qc", {"kind": "rectangle"}, expect_count=119)
            self.assertEqual(e.exception.status, 409)
            self.assertEqual([b["dryRun"] for b in calls], [True])
            # the approved count: written
            calls.clear()
            self.assertFalse(c.replace_gate("copy01", "img", "T", "/qc", {"kind": "rectangle"},
                                            expect_count=120)["dryRun"])
            self.assertEqual([b["dryRun"] for b in calls], [True, False])


class GatingPictures(unittest.TestCase):
    def _client(self, reply):
        c = au.AutonomousClient("http://x")
        return c, mock.patch.object(c, "_request", return_value=reply)

    def test_gate_plot_decodes_the_png_and_sends_the_transform(self):
        c, req = self._client({"png": base64.b64encode(b"PNGBYTES").decode(), "n": 3, "gates": []})
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "copy01"}), \
                mock.patch.object(c, "_require_measured") as measured, req as r:
            png, meta = c.gate_plot("copy01", "img", "T", "mean_intensity_2", "area",
                                    {"kind": "asinh", "cof": 5}, "/qc")
        self.assertEqual((png, meta), (b"PNGBYTES", {"n": 3, "gates": []}))
        measured.assert_called_once()
        method, route, q = r.call_args[0][:3]
        self.assertEqual((method, route), ("GET", "/api/gating/plot-image"))
        self.assertEqual((q["xt"], q["xcof"], q["yt"], q["ycof"], q["pop"]), ("asinh", 5, "asinh", 5, "/qc"))
        self.assertIn((method, route), au.AUTONOMOUS_ROUTES)

    def test_gate_histogram_relays_the_summary_route(self):
        # the numbers come from Julia (`axis_summary` / `grid_summary`) — the client only relays
        c, req = self._client({"n": 3, "x": {"n": 3}, "y": {"n": 3}, "grid": {"n": 3}})
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "copy01"}), \
                mock.patch.object(c, "_require_measured") as measured, req as r:
            out = c.gate_histogram("copy01", "img", "T", "mean_intensity_2", "area",
                                   {"kind": "asinh", "cof": 5}, "/qc", 30)
        self.assertEqual(out["grid"], {"n": 3})
        measured.assert_called_once()
        method, route, q = r.call_args[0][:3]
        self.assertEqual((method, route), ("GET", "/api/gating/summary"))
        self.assertEqual((q["xt"], q["xcof"], q["pop"], q["bins"]), ("asinh", 5, "/qc", 30))
        self.assertIn((method, route), au.AUTONOMOUS_ROUTES)

    def test_cells_view_only_sends_what_was_asked(self):
        c, req = self._client({"png": base64.b64encode(b"P").decode(), "t": 4})
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "copy01"}), \
                mock.patch.object(c, "_require_measured"), req as r:
            c.gate_cells_view("copy01", "img", "T", "/qc", -1, None, "")
            q = r.call_args[0][2]
            self.assertFalse({"t", "channels", "imageVersion"} & set(q))
            c.gate_cells_view("copy01", "img", "T", "/qc", 7, [2, 3], "driftCorrected")
            q = r.call_args[0][2]
        self.assertEqual((q["t"], q["channels"], q["imageVersion"]), (7, "2,3", "driftCorrected"))
        self.assertIn(("GET", "/api/gating/cells-image"), au.AUTONOMOUS_ROUTES)

    def test_gate_plot_overlays_go_as_camel_case_json_and_each_layer_is_guarded(self):
        # the route reads `overlays` as a JSON list of {imageUid?, valueName?, pop} (gating_overlays.jl
        # `_parse_overlays`); a layer's own image + segmentation is read, so it passes the guard too
        c, req = self._client({"png": base64.b64encode(b"P").decode(), "layers": [], "skipped": []})
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "copy01"}), \
                mock.patch.object(c, "_require_measured") as measured, req as r:
            c.gate_plot("copy01", "img", "B", "volume", "histogram", None, "/cells",
                        [{"value_name": "B2", "pop": "/cells"}, {"image_uid": "other", "pop": "root"}])
            q = r.call_args[0][2]
            self.assertEqual(json.loads(q["overlays"]),
                             [{"valueName": "B2", "pop": "/cells"}, {"imageUid": "other", "pop": "root"}])
            self.assertEqual(q["y"], "histogram")
            self.assertEqual([a[0][1:3] for a in measured.call_args_list],
                             [("img", "B"), ("img", "B2"), ("other", "B")])
            # no overlays → no key: an old picture's request is unchanged
            c.gate_plot("copy01", "img", "B", "volume", "area", None, "/cells")
            self.assertNotIn("overlays", r.call_args[0][2])
            # a key the route can't read is refused, not dropped
            with self.assertRaises(ValueError):
                c.gate_plot("copy01", "img", "B", "volume", "area", None, "/cells", [{"population": "/x"}])


class GatingPicturesShared(unittest.TestCase):
    def test_observer_and_autonomous_send_the_same_read(self):
        # one request builder and one docstring for both servers — they cannot drift apart
        from cecelia_mcp import autonomous_server, server
        from cecelia_mcp.client import ALLOWED_ROUTES, CeceliaClient
        reply = {"png": base64.b64encode(b"P").decode(), "n": 1}
        obs, auto = CeceliaClient("http://x"), au.AutonomousClient("http://x")
        args = ("copy01", "img", "T", "mean_intensity_0", "area", {"kind": "log", "floor": 2}, "/qc")
        with mock.patch.dict(os.environ, {au.PROJECT_ENV: "copy01"}), \
                mock.patch.object(obs, "_request", return_value=reply) as r1, \
                mock.patch.object(auto, "_request", return_value=reply) as r2, \
                mock.patch.object(auto, "_require_measured"):
            self.assertEqual(obs.gate_plot(*args), auto.gate_plot(*args))
        self.assertEqual(r1.call_args, r2.call_args)
        self.assertIn(("GET", "/api/gating/plot-image"), ALLOWED_ROUTES)
        self.assertIn(("GET", "/api/gating/cells-image"), ALLOWED_ROUTES)
        for mod in (server, autonomous_server):
            tools = {t.name: t for t in asyncio.run(mod.mcp.list_tools())}
            self.assertTrue(tools["gate_plot"].description.startswith("The gate plot as an image"))
            self.assertTrue(tools["gate_cells_view"].description.startswith("The image with populations"))

    def test_both_servers_register_the_one_gating_toolset(self):
        # the same tools, the same argument schemas, the same text — defined once in gating_views.py
        from cecelia_mcp import autonomous_server, server
        from cecelia_mcp.client import ALLOWED_ROUTES
        from cecelia_mcp import gating_views as gv
        def gating(mod):
            return {t.name: (t.description, t.input_schema) for t in asyncio.run(mod.mcp.list_tools())
                    if t.name in {"gate_histogram", "gate_plot", "gate_cells_view", "gate_examples",
                                  "gate_stats", "add_gate", "add_boolean_pop", "add_filter_pop", "add_cluster_pops", "set_cluster_pops", "set_gate",
                                  "delete_gate", "copy_gating"}}
        obs, auto = gating(server), gating(autonomous_server)
        self.assertEqual(len(obs), 13)
        self.assertEqual(obs, auto)
        self.assertTrue(gv.GATING_ROUTES <= ALLOWED_ROUTES)
        self.assertTrue(gv.GATING_ROUTES <= au.AUTONOMOUS_ROUTES)


if __name__ == "__main__":
    unittest.main()
