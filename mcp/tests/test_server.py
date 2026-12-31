"""Server-level checks: the MCP server imports cleanly and actually REGISTERS the expected tools.

Complements test_client.py (which covers the HTTP client in isolation). Importing `server` is
side-effect-free — the client is constructed lazily and `mcp.run()` only fires under `__main__` — so
this just asserts the wiring: e.g. `get_repl_api` is exposed as a tool, not merely defined. Needs
`mcp` in the env, so it runs under `pixi run test-mcp`.
"""
import asyncio
import json
import pathlib
import re
import unittest
import unittest.mock

from cecelia_mcp import guidance, server


class ServerToolRegistrationTest(unittest.TestCase):
    def setUp(self):
        # MCPServer.list_tools() is the async protocol accessor → the registered Tool objects.
        self.names = {t.name for t in asyncio.run(server.mcp.list_tools())}

    def test_get_repl_api_is_registered(self):
        self.assertIn("get_repl_api", self.names)

    def test_expected_read_and_write_tools_registered(self):
        for tool in (
            "get_project_info", "list_images", "find_object", "get_task_history",
            "get_module_params", "get_plot_catalogue", "get_analysis_lineage", "get_methods_report", "get_populations",
            "get_measure_summary", "get_behaviour_summary", "get_cluster_summary",
            "get_region_clusters", "get_contact_stats", "get_spatial_patterns",   # split of former get_spatial_stats
            "get_proximity_profiles",
            "get_chains", "get_cohort_qc", "get_repl_api", "get_session_briefing",
            "get_recent_logs", "read_lab_log", "append_lab_log", "create_notebook",
            "set_notebook_description", "revise_notebook", "list_notebooks", "get_notebook",
            "create_chain",
            "get_guide",                    # the in-app guides + recipes as text
            "get_acquisition_knowledge",    # per-technology stages, symptoms, sources, microscope feature names
            "get_task_catalogue",           # what each step is for (on unless CECELIA_MCP_DISCOVERY=off)
            "mark_tracks", "mark_cells",   # bidir point-out (BIDIR_CONTEXT_PLAN PR #4)
            "point_at_ui", "mark_freeform", # bidir point-out UI + freeform (PR #5)
            "mark_tile", "get_landscape",   # bidir landscape overlay (PR #6, Decision 14 reframe)
            "mark_plot",                    # bidir plot point-out (PR #4b)
            "select_on_plot",               # LINKED_BRUSHING follow-up — multi-source track/cell selection

            "list_open_plots",                   # bidir PR #8 — live plot registry discovery
            "seek_viewer",                  # RUBBER_DUCK_FIT_PLAN P2A — imperative jump to (t, z) without a mark/capture
            "open_in_viewer", "seek_roi",   # show an image in the viewer / go to one ROI of a set
            "get_viewer_screenshot", "set_viewer_view",   # look at / adjust the open viewer
            "get_plot_image", "set_plot_view",   # look at / adjust an open plot panel
            "get_thumbnails",           # a set's images as one montage (server-side render, no GUI needed)
            "gate_plot", "gate_cells_view", # gating as pictures (shared with the autonomous server)
            "add_gate",                     # ONE proposed gate, additive only (POST /api/gating/pop/add-gate)
            "add_boolean_pop",              # ONE proposed combination of existing pops (POST .../add-boolean)
            "add_filter_pop",               # ONE proposed filter pop, AND-ed rules (POST .../add-filter)
            "add_cluster_pops",             # a run's clusters grouped into pops, set-wide (POST .../add-cluster-pops)
            "set_cluster_pops",             # regroup Claude's own cluster pops, set-wide (POST .../set-cluster-pops)
            "open_analysis_board_plot",     # RUBBER_DUCK_FIT_PLAN P2B — navigate main window to an existing board carrying a plot spec
            "get_recent_captures", "get_capture",   # bidir share-in (BIDIR_CONTEXT_PLAN PR #3)
            "get_capture_landscape_tiles",          # landscape drill-down (LANDSCAPE Phase 6 follow-up)
            "get_object_ids",   # bidir follow-up: real cell/track ids for mark_cells / mark_tracks
            "register_push_target",   # bidir Part 5: explicit re-pair (auto-pair via middleware)
            "list_blackboard_entries", "read_blackboard_entry",   # bidir Part 4 (Blackboard) — reads
            "create_blackboard_entry", "revise_blackboard_entry", # bidir Part 4 (Blackboard) — writes
            "set_blackboard_status",                              # PROJECT_MEMORY_PLAN P1 — status flip (no snapshot)
            "set_blackboard_outcome",                             # PROJECT_MEMORY_PLAN P4 — outcome tag good|bad + required note
            "set_blackboard_section_outcome",                     # AGENT_RUN_REVIEW_PLAN P2 — propose a verdict on one section
            "search_blackboard",                                  # PROJECT_MEMORY_PLAN P2 — substring search over titles+bodies
            "add_plot_note", "get_plot_notes",                    # WORKBENCH_PLAN step 3 — notes on a canvas plot
            "check_claim", "state_claim",                         # claim recital — read checks / state a claim
        ):
            self.assertIn(tool, self.names)

    def test_get_capture_returns_image_and_envelope(self):
        # Wiring, not text: the tool must actually split the API's data-URL frame into an Image
        # content block AND the envelope, so Claude both SEES the frame and reads the address.
        original = server._client.get_capture
        # a 1x1 png (base64) — smallest legal payload
        png_b64 = ("iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAAD"
                   "UlEQVR4nGNgYGD4DwABBAEAfbLI3wAAAABJRU5ErkJggg==")
        server._client.get_capture = lambda uid, cid: {
            "capture": {"captureId": cid, "surface": "viewer_frame",
                        "address": {"projectUid": uid, "imageUid": "IMG1"}},
            "frame": f"data:image/png;base64,{png_b64}",
        }
        try:
            out = server.get_capture("NRUBxU", "cap-20260918T140000-abcdef")
        finally:
            server._client.get_capture = original
        self.assertEqual(2, len(out))
        # first block is the Image content, second is the envelope dict
        from mcp.server.mcpserver import Image
        self.assertIsInstance(out[0], Image)
        self.assertEqual({"captureId": "cap-20260918T140000-abcdef",
                          "surface": "viewer_frame",
                          "address": {"projectUid": "NRUBxU", "imageUid": "IMG1"}}, out[1])

    def test_get_thumbnails_returns_image_and_cells(self):
        # The montage must reach Claude as an Image block AND the cell map that ties a tile to an
        # image — without the cells, "row 1, col 2 looks off" names nothing.
        png_b64 = ("iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAAD"
                   "UlEQVR4nGNgYGD4DwABBAEAfbLI3wAAAABJRU5ErkJggg==")
        seen = {}

        def fake(uid, set_uid, value_name, contrast, size=None, offset=0):
            seen.update(uid=uid, set_uid=set_uid, contrast=contrast, offset=offset)
            return {"png": f"data:image/png;base64,{png_b64}", "contrast": contrast,
                    "cells": [{"index": 0, "row": 0, "col": 0, "imageUid": "IMG1", "name": "a",
                               "included": True}], "truncated": False}

        with unittest.mock.patch.object(server._client, "get_thumbnails", fake):
            out = server.get_thumbnails("P", "S")
        from mcp.server.mcpserver import Image
        self.assertIsInstance(out[0], Image)
        self.assertEqual("IMG1", out[1]["cells"][0]["imageUid"])
        self.assertNotIn("png", out[1])
        self.assertEqual({"uid": "P", "set_uid": "S", "contrast": "shared", "offset": 0}, seen)

        # an error reply (no png) comes back as the metadata alone, never a broken Image
        with unittest.mock.patch.object(server._client, "get_thumbnails",
                                        lambda *a, **k: {"error": "No images in this set at offset 0"}):
            out = server.get_thumbnails("P", "S")
        self.assertEqual([{"error": "No images in this set at offset 0"}], out)

    def test_get_capture_slims_landscape_tiles(self):
        # A capture with a fat v2 landscape must come back with the slim tile shape: prelude
        # (channelNames + popMap), per-tile positional channels + [popKey, count] pop pairs,
        # dropped row/col/stats. The stored envelope stays fat — this transform happens on the
        # tool response only. See mcp/cecelia_mcp/landscape_slim.py for the shape spec.
        original = server._client.get_capture
        fat_landscape = {
            "grid": {"cols": 2, "rows": 2}, "legend": [], "schemaVersion": 2,
            "tiles": [
                {"id": "A1", "row": 0, "col": 0, "category": "dark",
                 "stats": {"intensity": 0, "peak": 0, "variance": 0, "edges": 0},
                 "channels": {"GFP": {"mean": 0.5, "snr": 12.0},
                              "TOM": {"mean": 0.1, "snr": 3.0}},
                 "segCount": 3,
                 "pops": [{"path": "/live/tnaive", "name": "T naive", "count": 2}]},
                {"id": "B1", "row": 0, "col": 1, "category": "mixed",
                 "stats": {"intensity": 0.5, "peak": 0.9, "variance": 0.2, "edges": 0.1},
                 "channels": {"GFP": {"mean": 0.4, "snr": 8.0}}},
            ],
        }
        server._client.get_capture = lambda uid, cid: {
            "capture": {"captureId": cid, "landscape": fat_landscape},
            "frame": "",
        }
        try:
            out = server.get_capture("NRUBxU", "cap-20260921T092735-bd47d6")
        finally:
            server._client.get_capture = original
        env = out[-1]           # the envelope block sits after the (absent) Image block
        ls = env["landscape"]
        self.assertEqual(["GFP", "TOM"], ls["channelNames"])
        self.assertEqual({"0": {"path": "/live/tnaive", "name": "T naive"}}, ls["popMap"])
        t0 = ls["tiles"][0]
        self.assertEqual("A1", t0["id"])
        self.assertNotIn("row", t0)                     # dropped: derivable from id
        self.assertNotIn("col", t0)
        self.assertNotIn("stats", t0)                   # dropped: superseded by channels
        self.assertEqual([0.5, 12.0, 0.1, 3.0], t0["channels"])  # positional [m, s, m, s]
        self.assertEqual(3, t0["segCount"])
        self.assertEqual([["0", 2]], t0["pops"])
        # Tile 2 has only GFP — the prelude has both, but the tile's array only carries GFP's
        # two numbers, positional to the tile's own channel-name order.
        t1 = ls["tiles"][1]
        self.assertEqual([0.4, 8.0], t1["channels"])
        self.assertNotIn("pops", t1)                    # sparsity carries through

    def test_get_capture_never_exposes_capture_path(self):
        # The file-based escape hatch was dropped: slim + `get_capture_landscape_tiles` cover
        # every reader task, and a fat form re-introduces the truncation risk slim exists to
        # avoid. If the API ever ships `capturePath` again, the tool must not forward it.
        original = server._client.get_capture
        server._client.get_capture = lambda uid, cid: {
            "capture": {"captureId": cid, "surface": "viewer_frame"},
            "frame": "",
            "capturePath": "/should/not/leak.json",
        }
        try:
            out = server.get_capture("NRUBxU", "cap-x")
        finally:
            server._client.get_capture = original
        env = out[-1]
        self.assertNotIn("capturePath", env)

    def test_get_capture_landscape_tiles_filters_by_id(self):
        # The drill-down tool returns a filtered subset in the same slim shape.
        original = server._client.get_capture
        server._client.get_capture = lambda uid, cid: {
            "capture": {"captureId": cid, "landscape": {
                "grid": {"cols": 2, "rows": 2}, "legend": [], "schemaVersion": 2,
                "tiles": [
                    {"id": "A1", "row": 0, "col": 0, "category": "dark", "segCount": 3},
                    {"id": "B1", "row": 0, "col": 1, "category": "mixed", "segCount": 5},
                ],
            }}, "frame": "",
        }
        try:
            out = server.get_capture_landscape_tiles(
                "NRUBxU", "cap-20260921T092735-bd47d6", tile_ids=["B1"])
        finally:
            server._client.get_capture = original
        self.assertEqual(1, len(out["landscape"]["tiles"]))
        self.assertEqual("B1", out["landscape"]["tiles"][0]["id"])

    def test_get_capture_landscape_tiles_filters_by_bbox(self):
        # bbox is frame-relative 0..1 coords; the tool converts to grid col/row and includes any
        # intersecting tile. Left half of a 2×2 grid → col 0 only → A1 + A2.
        original = server._client.get_capture
        server._client.get_capture = lambda uid, cid: {
            "capture": {"captureId": cid, "landscape": {
                "grid": {"cols": 2, "rows": 2}, "legend": [], "schemaVersion": 2,
                "tiles": [
                    {"id": "A1", "row": 0, "col": 0, "category": "dark"},
                    {"id": "B1", "row": 0, "col": 1, "category": "mixed"},
                    {"id": "A2", "row": 1, "col": 0, "category": "dark"},
                    {"id": "B2", "row": 1, "col": 1, "category": "mixed"},
                ],
            }}, "frame": "",
        }
        try:
            out = server.get_capture_landscape_tiles(
                "NRUBxU", "cap-20260921T092735-bd47d6", bbox=[0.0, 0.0, 0.45, 1.0])
        finally:
            server._client.get_capture = original
        ids = sorted(t["id"] for t in out["landscape"]["tiles"])
        self.assertEqual(["A1", "A2"], ids)

    def test_spatial_split_returns_only_its_own_slice(self):
        # get_region_clusters and get_contact_stats share the /api/analysis/spatial route; each must
        # strip the OTHER key from every per-image entry, so an LLM asking about niches doesn't get
        # the pair matrix and vice versa. Envelope + headers pass through.
        original = server._client.get_spatial_stats
        server._client.get_spatial_stats = lambda p, i, s: {
            "projectUid": p,
            "images": [
                {"imageUid": "IMG1", "regionRuns": [{"valueName": "base", "suffix": "r1"}],
                 "contactStats": [{"suffix": "n1", "pairs": []}],
                 "patternStats": [{"suffix": "p1", "records": []}],
                 "proximityStats": [{"suffix": "x1", "records": []}]},
                {"imageUid": "IMG2", "regionRuns": [], "contactStats": [], "patternStats": [],
                 "proximityStats": []},
            ],
        }
        try:
            regions = server.get_region_clusters("NRUBxU")
            contacts = server.get_contact_stats("NRUBxU")
            patterns = server.get_spatial_patterns("NRUBxU")
            proximity = server.get_proximity_profiles("NRUBxU")
        finally:
            server._client.get_spatial_stats = original
        self.assertEqual("NRUBxU", regions["projectUid"])
        for im in regions["images"]:
            self.assertIn("regionRuns", im)
            self.assertNotIn("contactStats", im)
        for im in contacts["images"]:
            self.assertIn("contactStats", im)
            self.assertNotIn("regionRuns", im)
            self.assertNotIn("patternStats", im)
        for im in patterns["images"]:
            self.assertIn("patternStats", im)
            self.assertNotIn("regionRuns", im)
            self.assertNotIn("contactStats", im)
        for im in regions["images"]:
            self.assertNotIn("patternStats", im)
        for im in proximity["images"]:
            self.assertIn("proximityStats", im)
            self.assertNotIn("patternStats", im)
            self.assertNotIn("contactStats", im)
        for im in patterns["images"] + contacts["images"] + regions["images"]:
            self.assertNotIn("proximityStats", im)
        # header field (imageUid) preserved
        self.assertEqual("IMG1", regions["images"][0]["imageUid"])
        self.assertEqual("IMG1", contacts["images"][0]["imageUid"])

    def test_open_analysis_board_plot_resolves_zero_one_and_many(self):
        # RUBBER_DUCK_FIT_PLAN P2B — the resolver is where the "ask when ambiguous" discipline
        # lives, and it has to fire BEFORE dispatching a navigate. 0 matches, 1 match, >1 matches
        # each return a distinct shape so Claude's guidance branches deterministically.
        boards = {"boards": [
            {"name": "Speed by treatment", "plots": [
                {"ref": "track_measures", "measure": "live.track.speed", "pops": ["B/qc/_tracked"]},
                {"ref": "hmm_state_freq"},
            ]},
            {"name": "Speed detail", "plots": [
                {"ref": "track_measures", "measure": "live.track.speed", "pops": ["T/qc/_tracked"]},
            ]},
            {"name": "Contacts", "plots": [
                {"ref": "contact_matrix"},
            ]},
        ]}
        orig_boards = server._client.get_analysis_boards
        nav_calls: list = []
        orig_nav = server._client.navigate_viewer
        server._client.get_analysis_boards = lambda uid: boards
        server._client.navigate_viewer = lambda uid, path, board_name="": (
            nav_calls.append((uid, path, board_name)) or {"ok": True}
        )
        try:
            # 0 matches — no navigate dispatched.
            r0 = server.open_analysis_board_plot("P", "does_not_exist")
            self.assertEqual({"ok": False, "reason": "no_matching_board"}, r0)
            self.assertEqual([], nav_calls)

            # >1 matches on the same spec id — ambiguous, no navigate.
            r_many = server.open_analysis_board_plot("P", "track_measures")
            self.assertFalse(r_many["ok"])
            self.assertEqual(2, len(r_many["ambiguous"]))
            self.assertEqual(
                {"Speed by treatment", "Speed detail"},
                {b["name"] for b in r_many["ambiguous"]},
            )
            self.assertEqual([], nav_calls)

            # Filtering by pop disambiguates to exactly one — navigate fires.
            r1 = server.open_analysis_board_plot("P", "track_measures", pop="B/qc/_tracked")
            self.assertEqual({"ok": True, "board": "Speed by treatment"}, r1)
            self.assertEqual(1, len(nav_calls))
            self.assertEqual(("P", "/analysis", "Speed by treatment"), nav_calls[0])

            # A single-hit spec id also navigates.
            nav_calls.clear()
            r1b = server.open_analysis_board_plot("P", "contact_matrix")
            self.assertEqual({"ok": True, "board": "Contacts"}, r1b)
            self.assertEqual([("P", "/analysis", "Contacts")], nav_calls)
        finally:
            server._client.get_analysis_boards = orig_boards
            server._client.navigate_viewer = orig_nav

    def test_no_tool_can_start_work(self):
        # Claude designs, the user runs. No OBSERVER tool may launch a chain or submit a task — enforced
        # by the transport (launching is a WS message; this server speaks HTTP) but asserted here so
        # adding one is a deliberate act with a failing test in front of it. Starting work is the
        # separate cecelia-autonomous server's, and in a GUI user's session (the plugin, GUI mode) only
        # within its refusals — test_autonomous.py GuiMode / GuiWriteRefusals.
        for forbidden in ("run_chain", "start_chain", "start_chain_run", "submit_task", "run_task",
                          "rename_chain", "delete_chain", "save_chain"):
            self.assertNotIn(forbidden, self.names)

    def test_list_projects_is_registered(self):
        # What makes "check my current project" resolvable without the user pasting a uid.
        self.assertIn("list_projects", self.names)

    def test_the_uid_lookup_is_reachable_before_a_project_is_known(self):
        # The other half of resolving a project: the user quotes an image/set uid and nothing says
        # which project it is in. That has to be findable from the ALWAYS-in-context instructions —
        # if it is only named in the briefing, the session has to have opened a project first, which
        # is exactly the state a bare uid does not have. (Sweeping list_images over every project is
        # what this replaces.)
        self.assertIn("find_object", self.names)
        self.assertIn("find_object", guidance.SERVER_INSTRUCTIONS)


class GetGuideTest(unittest.TestCase):
    """get_guide serves the committed guides.json (rendered from the frontend guides)."""

    def test_catalogue_lists_the_intravital_recipe(self):
        out = server.get_guide()
        rows = {g["id"]: g for g in out["guides"]}
        self.assertEqual("recipe", rows["intravital-timelapse"]["kind"])
        self.assertEqual("guide", rows["track-cells"]["kind"])
        self.assertNotIn("text", rows["track-cells"])

    def test_catalogue_lists_dataset_calls_with_their_issue_link(self):
        rows = {g["id"]: g for g in server.get_guide()["guides"]}
        self.assertEqual("dataset-call", rows["cluster-grouping-highplex"]["kind"])
        self.assertIn("github.com/schienstockd/cecelia/issues/new",
                      server.get_guide("cluster-grouping-highplex")["text"])
        # the briefing tells Claude when to use them, and where everything else goes
        self.assertIn("dataset-call", guidance.BRIEFING_GUIDANCE)
        self.assertIn("request-a-feature", guidance.BRIEFING_GUIDANCE)
        self.assertIn("feature_request.yml", server.get_guide("request-a-feature")["text"])

    def test_how_to_plot_is_one_lookup(self):
        # "how do I plot X?" — the catalogue entry names each plot's question, page and spec id, and the
        # briefing sends Claude there
        rows = {g["id"]: g for g in server.get_guide()["guides"]}
        self.assertEqual("plots", rows["which-plot"]["kind"])
        text = server.get_guide("which-plot")["text"]
        self.assertIn("## Behaviour (`/behaviour`)", text)
        self.assertIn("`track_cluster_frequency`", text)
        self.assertIn("Board key `trackPaths`", text)
        self.assertIn('get_guide("which-plot")', guidance.BRIEFING_GUIDANCE)

    def test_one_guide_carries_its_function(self):
        out = server.get_guide("segment-by-motion")
        self.assertIn("segment.coastalMeasure", out["text"])

    def test_unknown_id_names_the_known_ones(self):
        with self.assertRaises(server.ToolError) as cm:
            server.get_guide("nope")
        self.assertIn("intravital-timelapse", str(cm.exception))


class TruncationIsSaidTest(unittest.TestCase):
    """A capped result says it was capped — a silently cut list or log reads as the whole of it."""

    def test_task_log_cut_says_so_in_its_first_line(self):
        reply = {"exists": True, "content": "[t] line 5\n", "bytes": 11, "totalBytes": 145, "truncated": True}
        with unittest.mock.patch.object(server._client, "get_task_log", lambda *a: reply):
            log = server.get_task_log("p", "i1", "segment.cellpose")
        first, rest = log.split("\n", 1)
        self.assertEqual("[showing the last 11 of 145 bytes — pass max_bytes=0 for the whole log]", first)
        self.assertEqual("[t] line 5\n", rest)

    def test_task_log_default_cap_reaches_the_api(self):
        seen = []
        def fake(*a):
            seen.append(a)
            return {"exists": True, "content": "x", "truncated": False}
        with unittest.mock.patch.object(server._client, "get_task_log", fake):
            self.assertEqual("x", server.get_task_log("p", "i1", "f"))
        self.assertEqual(server._TASK_LOG_MAX_BYTES, seen[0][3])

    def test_task_history_carries_total_and_truncated(self):
        reply = {"projectUid": "p", "count": 1, "total": 2, "truncated": True, "history": [{"fun": "f"}]}
        with unittest.mock.patch.object(server._client, "get_task_history", lambda *a: reply):
            out = server.get_task_history("p", 1)
        self.assertEqual({"count": 1, "total": 2, "truncated": True, "history": [{"fun": "f"}]}, out)

    def test_task_history_passes_its_filters_to_the_route(self):
        seen = []
        def fake(*a):
            seen.append(a)
            return {"history": []}
        with unittest.mock.patch.object(server._client, "get_task_history", fake):
            server.get_task_history("p", image_uid="i1", fun="segment.cellpose", output_name="Bcells")
        self.assertEqual(("p", 100, "i1", "segment.cellpose", "Bcells"), seen[0])


class ToolErrorSurfacingTest(unittest.TestCase):
    """mcp 2.x hides any non-`ToolError` message behind `Error executing tool <name>`. The client's
    `ApiError` text is written for the model ("cannot reach Cecelia API … Is `pixi run dev`
    running?"), so `_tool` must carry it through."""

    def test_an_api_error_reaches_the_model(self):
        from cecelia_mcp.client import ApiError
        from mcp.server.mcpserver.exceptions import ToolError, UnexpectedToolError

        def boom():
            raise ApiError(0, "cannot reach Cecelia API")
        with unittest.mock.patch.object(server._client, "get_projects", boom):
            with self.assertRaises(ToolError) as cm:
                asyncio.run(server.mcp.call_tool("list_projects", {}))
        self.assertNotIsInstance(cm.exception, UnexpectedToolError)
        self.assertIn("cannot reach Cecelia API", str(cm.exception))

    def test_add_gate_refusals_reach_the_model(self):
        # A 409 (name taken) / 404 (no such parent) is something to act on — pick another name, fix
        # the path — so its message must reach the model, not "Error executing tool add_gate".
        from cecelia_mcp.client import ApiError
        from mcp.server.mcpserver.exceptions import ToolError
        args = {"project_uid": "P", "image_uid": "I", "value_name": "B", "parent": "/qc", "name": "dim",
                "gate": {"kind": "rectangle", "x_channel": "a", "y_channel": "b",
                         "x_min": 0, "x_max": 1, "y_min": 0, "y_max": 1}}
        for status, msg in ((409, "already exists"), (404, "Population not found")):
            def refuse(*a, status=status, msg=msg, **kw):
                raise ApiError(status, msg)
            with unittest.mock.patch.object(server._client, "add_gate", refuse):
                with self.assertRaises(ToolError) as cm:
                    asyncio.run(server.mcp.call_tool("add_gate", args))
            self.assertIn(f"HTTP {status}: {msg}", str(cm.exception))

    def test_observer_add_gate_takes_the_autonomous_arguments(self):
        # One shape for "add a gate" on both servers, so a gate (and a run record) reads the same
        import inspect
        from cecelia_mcp import autonomous_server
        sig = lambda f: [(p.name, p.default) for p in inspect.signature(f).parameters.values()]   # noqa: E731
        self.assertEqual(sig(server.add_gate), sig(autonomous_server.add_gate))

    def test_wrapping_keeps_the_argument_schema(self):
        tools = {t.name: t for t in asyncio.run(server.mcp.list_tools())}
        self.assertIn("project_uid", tools["get_project_info"].input_schema["properties"])


class ToolListTest(unittest.TestCase):
    """tools.json is the one list of tools: the observer registers exactly its `observer` names, and each
    tool's MCP hints say what its kind says — read-only for reads, destructive only for edit/run."""

    def setUp(self):
        from cecelia_mcp import tool_kinds
        self.kinds = tool_kinds
        self.tools = {t.name: t for t in asyncio.run(server.mcp.list_tools())}

    def test_observer_registers_exactly_the_listed_tools(self):
        # Default arms (a GUI, discovery on) register every observer tool; a gated arm only drops some.
        # `compare` is the exception: only a leads run's own session has it (LeadsRunTest).
        self.assertEqual(sorted(set(self.kinds.OBSERVER) - {"compare"}), sorted(self.tools))

    def test_every_kind_is_defined(self):
        self.assertEqual(set(), set(self.kinds.TOOL_KINDS.values()) - set(self.kinds.KINDS))
        self.assertFalse(set(self.kinds.OBSERVER) & set(self.kinds.AUTONOMOUS))   # one entry per name

    def test_hints_follow_the_kind(self):
        for name, tool in self.tools.items():
            kind, a = self.kinds.OBSERVER[name], tool.annotations
            self.assertIsNotNone(a, name)
            self.assertEqual(kind == "read", a.read_only_hint, name)
            if kind != "read":
                self.assertEqual(kind in ("edit", "run"), a.destructive_hint, name)

    def test_an_unlisted_tool_cannot_register(self):
        def not_in_the_list() -> dict:
            return {}
        with self.assertRaisesRegex(KeyError, "tools.json"):
            server._tool(not_in_the_list)


class GuidanceTest(unittest.TestCase):
    """The guidance is the server's own prompt — it must stay in step with the tools and stay small.

    This replaces a cross-file check that used to compare two hand-synced prompts (the Julia one and a
    ~900-word TypeScript one the user pasted). The TS copy is gone; the knowledge lives in guidance.py,
    so the staleness guard belongs here, where both the tool registry and the constants are importable
    rather than pattern-matched out of a file. The in-app Julia prompt keeps its own half of the guard
    in app/test/suite.jl.
    """

    # The tools the guidance deliberately does NOT name: the observer's own autonomous-loop
    # bookkeeping, which a user-facing session never drives.
    UNMENTIONED = {"poll_observations", "set_observer_active", "get_observer_stats"}

    def setUp(self):
        self.names = {t.name for t in asyncio.run(server.mcp.list_tools())}
        self.text = guidance.SERVER_INSTRUCTIONS + guidance.BRIEFING_GUIDANCE

    def test_every_tool_is_named_in_the_guidance(self):
        # An unmentioned tool is an unused one — the assistant never offers the capability. This has
        # gone stale twice in the prompt era (create_chain, then get_analysis_boards /
        # get_image_attributes), both times noticed only because the maintainer read the prompt themselves.
        missing = sorted(t for t in self.names if t not in self.text and t not in self.UNMENTIONED)
        self.assertEqual([], missing, f"tools missing from guidance.py: {missing}")
        # …and the exemption list cannot silently grow to cover a real tool: every name on it must
        # still exist, so a rename shows up here instead of quietly widening the hole.
        self.assertTrue(self.UNMENTIONED <= self.names)

    # Words in the prose that look like a tool name but are not one (fields, ids, internal helpers).
    NOT_TOOLS = {"set_uid", "run_id", "compare_by"}

    def test_model_facing_text_cites_no_internal_plan(self):
        # "Decision 9", "BIDIR_CONTEXT_PLAN", "PR #2" mean nothing to a session using these tools — it
        # cannot read the plan. The why behind a rule belongs in a code comment; the rule in the prose.
        import re
        descriptions = " ".join(t.description or "" for t in asyncio.run(server.mcp.list_tools()))
        found = sorted(set(re.findall(r"Decision \d+|[A-Z_]+_PLAN\b|PR #\d+", self.text + " " + descriptions)))
        self.assertEqual([], found, f"plan references in the guidance or tool docs: {found}")

    def test_every_tool_the_guidance_names_exists(self):
        # The reverse of the check above: a tool that was renamed or split leaves its old name in the
        # prose, and the model goes looking for it (get_spatial_stats survived its split this way).
        import re
        from cecelia_mcp import tool_kinds
        descriptions = " ".join(t.description or "" for t in asyncio.run(server.mcp.list_tools()))
        verbs = {n.split("_")[0] for n in tool_kinds.TOOL_KINDS}
        pattern = r"\b(?:" + "|".join(sorted(verbs)) + r")_[a-z_]+\b"
        named = set(re.findall(pattern, self.text + " " + descriptions))
        unknown = sorted(named - set(tool_kinds.TOOL_KINDS) - self.NOT_TOOLS)
        self.assertEqual([], unknown, f"names in the guidance or tool docs that are not tools: {unknown}")

    def test_instructions_get_the_assistant_to_the_briefing(self):
        # The one job of the always-in-context half: resolve the project, then pull the briefing. Both
        # calls are what make a bare "check my project in cecelia" work.
        self.assertIn("list_projects", guidance.SERVER_INSTRUCTIONS)
        self.assertIn("get_session_briefing", guidance.SERVER_INSTRUCTIONS)
        # …and the boundary that must hold BEFORE any tool call: it cannot start work, and it must not
        # go off configuring an MCP server it cannot reach.
        self.assertIn("START", guidance.SERVER_INSTRUCTIONS)
        self.assertIn("configure", guidance.SERVER_INSTRUCTIONS)

    def test_instructions_reach_a_session_editing_cecelia(self):
        # A session working on Cecelia's files never opens a briefing, so the always-in-context half is
        # the only place that can point it at a custom module instead of a hand edit
        # (docs/todo/USER_CLAUDE_GUIDE_PLAN.md).
        for phrase in ("custom module", "docs/CUSTOM_MODULES.md", "ccid.json", "report_issue"):
            self.assertIn(phrase, guidance.SERVER_INSTRUCTIONS)

    def test_the_briefing_has_segmentation_variants_shown_first(self):
        self.assertIn("show each segmentation variant with `show_layer` before reporting a winner",
                      " ".join(self.text.split()))

    def test_instructions_stay_short(self):
        # These sit in the system prompt of EVERY session with this server registered — and the
        # observer is registered user-scope, so most of those sessions are not about Cecelia at all.
        # Anything that can wait for the briefing waits for the briefing. A budget, not a style rule.
        self.assertLess(len(guidance.SERVER_INSTRUCTIONS.split()), 300)

    def test_the_working_rules_are_in_the_briefing_half(self):
        # The disciplines that cost real mistakes when missing. They live in the briefing (paid for
        # only once a session opens a project), not in the instructions.
        for rule in ("not four replicates",     # grouping: 4 images from 1 mouse are not 4 replicates
                     "statUnit",                # pooling every track fakes the n
                     "presses Run",             # a chain is authored inert; the user runs it
                     "beside",                  # boards/chains are add-only, never edits
                     "included: false",         # an image the user already dropped is not news
                     "excludedCount",           # …and it is not part of the cohort denominator
                     "`fun`",                   # which task's QC is talking (a probe ≠ segmentation)
                     "shared capture cap-",     # BIDIR PR #3: how Claude recognises a pushed frame
                     "CITE THE TOOL",           # RUBBER_DUCK_FIT_PLAN P3: readouts vs inference at the claim level
                     "the name is the user's call"):  # cluster profiles: describe a cluster, don't christen it
            self.assertIn(rule, guidance.BRIEFING_GUIDANCE)

    def test_the_briefing_ships_the_guidance(self):
        # Wiring, not text: the tool must actually merge `guidance` into its response, or all of the
        # above is a string nobody reads. Patched client — no server needed. The memory-slice
        # (Decision 5) also patches list_blackboard_entries / read_blackboard_entry /
        # get_recent_captures so the shape assertions below are on real merged output, not the
        # try/except degradation path.
        c = server._client
        originals = (c.get_session_briefing, c.list_blackboard_entries,
                     c.read_blackboard_entry, c.get_recent_captures)
        c.get_session_briefing = lambda uid: {"projectUid": uid, "flagged": [],
                                              "recentLabLog": [{"date": "2026-09-19",
                                                                "author": "User",
                                                                "summary": "old"}]}
        # Three open entries + one resolved. Two of the open ones are untagged and one is
        # `bad`-tagged; Decision 12 requires the `bad` one to lead the briefing slice even though
        # it's the OLDEST by id — otherwise a future session proposes on top of a known-wrong
        # thread. `Thread C (untagged, oldest)` comes last of the open ones per DESC id.
        c.list_blackboard_entries = lambda uid: {"entries": [
            {"entryId": "profile", "title": "Project profile", "current": 0,
             "updatedAt": "2026-09-20", "attachmentsCount": 0, "status": "open"},
            {"entryId": "bb-20260919T000000-abcdef", "title": "Thread A (newest, untagged)",
             "current": 1, "updatedAt": "2026-09-19", "attachmentsCount": 0,
             "status": "open"},
            {"entryId": "bb-20260918T120000-1a2b3c", "title": "Thread B (bad-tagged, middle age)",
             "current": 1, "updatedAt": "2026-09-18", "attachmentsCount": 0,
             "status": "open",
             "outcome": {"verdict": "bad",
                         "note": "wrong scan mode — cellpose diameter picked for galvo",
                         "taggedAt": "2026-09-18T12:00:00"}},
            {"entryId": "bb-20260918T000000-4d5e6f", "title": "Thread C (untagged, oldest open)",
             "current": 1, "updatedAt": "2026-09-18", "attachmentsCount": 0,
             "status": "open"},
            {"entryId": "bb-20260917T120000-0c0c0c", "title": "Lesson K (lab knowledge, oldest open)",
             "current": 0, "updatedAt": "2026-09-17", "attachmentsCount": 0,
             "status": "open", "knowledge": {"at": "2026-09-17T12:00:00"}},
            {"entryId": "bb-20260917T000000-fedcba", "title": "Thread R (resolved)",
             "current": 1, "updatedAt": "2026-09-17", "attachmentsCount": 0,
             "status": "resolved"},
        ]}
        # Profile shape matches what _ensure_profile_entry! seeds — D9 gate looks for a filled
        # Subject AND Goal section (heading + non-placeholder body). This one is filled.
        c.read_blackboard_entry = lambda uid, eid, version=None: {"entry": {
            "entryId": eid, "title": "Project profile",
            "content": ("# Project profile\n\n"
                        "## Subject\nMERTK KO/WT cohort, live intravital LN\n\n"
                        "## Goal\ntrack live CD169+ macrophages\n"),
            "current": 0, "updatedAt": "2026-09-20",
            "versions": [], "attachments": [], "status": "open",
        }}
        c.get_recent_captures = lambda uid, limit=None: {"items": [
            {"captureId": "cap-20260920T100000-aaaaaa", "createdAt": "2026-09-20T10:00:00",
             "surface": "viewer_frame", "address": {"projectUid": uid}},
            {"captureId": "cap-20260920T090000-bbbbbb", "createdAt": "2026-09-20T09:00:00",
             "surface": "plot", "address": {"projectUid": uid}},
        ]}
        try:
            out = server.get_session_briefing("NRUBxU")
        finally:
            (c.get_session_briefing, c.list_blackboard_entries,
             c.read_blackboard_entry, c.get_recent_captures) = originals
        self.assertEqual("NRUBxU", out["projectUid"])
        self.assertEqual(guidance.BRIEFING_GUIDANCE, out["guidance"])
        # Decision 5 — recentLabLog dropped from the default shape.
        self.assertNotIn("recentLabLog", out)
        # Profile body carried in full (short here; real cap is 100 KiB).
        self.assertIsInstance(out["profile"], dict)
        self.assertIn("MERTK", out["profile"]["content"])
        # Decision 9 — Subject AND Goal filled ⇒ newProject:false.
        self.assertFalse(out["newProject"])
        # Open entries: only status=open surface, and the profile itself is stripped out (it has
        # its own top-level field).
        titles = [e["title"] for e in out["openBlackboardEntries"]]
        self.assertNotIn("Thread R (resolved)", titles)
        self.assertNotIn("Project profile", titles)
        # Decision 12 tiebreak — the `bad`-tagged entry must lead, even though newer untagged
        # entries exist. Untagged entries fall to the back in stable order.
        # Lab knowledge (AGENT_RUN_REVIEW P4) leads ahead of that, flagged as such.
        self.assertEqual(titles[0], "Lesson K (lab knowledge, oldest open)")
        self.assertIs(out["openBlackboardEntries"][0]["knowledge"], True)
        self.assertEqual(titles[1], "Thread B (bad-tagged, middle age)")
        self.assertIn("Thread A (newest, untagged)", titles)
        self.assertIn("Thread C (untagged, oldest open)", titles)
        # The `bad` row still carries its outcome dict downstream (Claude reads the note).
        bad_row = out["openBlackboardEntries"][1]
        self.assertNotIn("knowledge", bad_row)
        self.assertEqual(bad_row["outcome"]["verdict"], "bad")
        self.assertIn("galvo", bad_row["outcome"]["note"])
        # Recent captures relayed with the slim shape.
        self.assertEqual(2, len(out["recentCaptures"]))
        for c_row in out["recentCaptures"]:
            self.assertIn("captureId", c_row)
            self.assertIn("surface", c_row)


class ProfileAuthoredGateTest(unittest.TestCase):
    """PROJECT_MEMORY_PLAN Decision 9 — the section-content heuristic that flips `newProject`.

    Kept as a unit test on `_profile_is_authored` (not just on the briefing shape) because the
    placeholder markers live in TWO places: the Julia seed body (`_BB_PROFILE_PLACEHOLDER_BODY`
    in api/src/blackboard_api.jl) and this Python check. A drift between them makes newProject
    always fire, which turns the greet-first flow into a nag.
    """
    # The exact placeholder body the Julia writer seeds — copied here so a rename on the Julia
    # side breaks this test, not a real session.
    PLACEHOLDER = (
        "# Project profile\n\n"
        "## Subject\n"
        "_(a short description of what this data is — whose project, what tissue, what preparation)_\n\n"
        "## Goal\n"
        "_(what you're trying to answer with this project — the science question)_\n\n"
        "## Modality\n"
        "_(e.g. resonant intravital, spinning-disk fixed, light-sheet organoid)_\n"
    )

    def test_placeholder_body_is_not_authored(self):
        self.assertFalse(server._profile_is_authored({"content": self.PLACEHOLDER}))

    def test_missing_profile_is_not_authored(self):
        self.assertFalse(server._profile_is_authored(None))
        self.assertFalse(server._profile_is_authored({"content": ""}))

    def test_only_subject_filled_is_not_authored(self):
        body = ("## Subject\nMERTK cohort\n\n"
                "## Goal\n_(what you're trying to answer with this project)_\n")
        self.assertFalse(server._profile_is_authored({"content": body}))

    def test_both_filled_is_authored(self):
        body = ("## Subject\nMERTK cohort\n\n"
                "## Goal\nTrack CD169+ macrophages\n")
        self.assertTrue(server._profile_is_authored({"content": body}))

    def test_optional_section_filled_alone_is_not_authored(self):
        # Modality filled but Subject/Goal still placeholders ⇒ still newProject.
        body = ("## Subject\n_(a short description)_\n\n"
                "## Goal\n_(what you're trying to answer)_\n\n"
                "## Modality\nresonant intravital\n")
        self.assertFalse(server._profile_is_authored({"content": body}))


class OutcomeRankTest(unittest.TestCase):
    """PROJECT_MEMORY_PLAN Decision 12 — the rank function that keys the tiebreak in the briefing
    slice and mirrors `_bb_outcome_rank` in `api/src/blackboard_api.jl`. Kept as its own testset
    so a drift between the Python and Julia rank keys shows up here instead of as a mysterious
    ordering flip in a real briefing."""
    def test_bad_wins(self):
        self.assertEqual(server._outcome_rank({"verdict": "bad", "note": "…"}), 0)
    def test_good_middle(self):
        self.assertEqual(server._outcome_rank({"verdict": "good", "note": "…"}), 1)
    def test_untagged_last(self):
        self.assertEqual(server._outcome_rank(None), 2)
        self.assertEqual(server._outcome_rank({}), 2)
    def test_string_verdict_accepted(self):
        # Some paths (registry mirror, list-endpoint absent-when-untagged) may hand the rank
        # a bare "good"/"bad" string rather than the full dict; both must resolve.
        self.assertEqual(server._outcome_rank("bad"), 0)
        self.assertEqual(server._outcome_rank("good"), 1)
        self.assertEqual(server._outcome_rank(""), 2)
    def test_stable_sort_between_ranks(self):
        rows = [
            {"id": "a", "outcome": None},
            {"id": "b", "outcome": {"verdict": "bad"}},
            {"id": "c", "outcome": None},
            {"id": "d", "outcome": {"verdict": "good"}},
            {"id": "e", "outcome": {"verdict": "bad"}},
        ]
        rows.sort(key=lambda r: server._outcome_rank(r.get("outcome")))
        # bad rows first (in original order: b, e), then good (d), then untagged (a, c).
        self.assertEqual([r["id"] for r in rows], ["b", "e", "d", "a", "c"])


class StainClassifierTest(unittest.TestCase):
    """PROJECT_MEMORY_PLAN Phase 5.1 — channel-name → stain-class classifier used by the entry
    fingerprint. Pinned so a class rename or a new pattern surfaces here rather than as a silent
    change in what gets banked into `meta.fingerprint.stain_classes`. The full contract lives in
    `docs/inventory/fingerprint_extractors.md`; update both in the same change."""

    def test_membrane_prefix(self):
        self.assertEqual(server._classify_stain("mem-TOM"), "membrane")
        self.assertEqual(server._classify_stain("mem_gfp"), "membrane")

    def test_nucleus_prefix_and_dyes(self):
        self.assertEqual(server._classify_stain("nuc-GFP"), "nucleus")
        self.assertEqual(server._classify_stain("DAPI"), "nucleus")
        self.assertEqual(server._classify_stain("Hoechst-33342"), "nucleus")

    def test_cd_marker(self):
        # Ailsa's CD169-Kat lands as macrophage_or_marker (coarse immune-marker bucket).
        self.assertEqual(server._classify_stain("CD169-Kat"), "macrophage_or_marker")
        self.assertEqual(server._classify_stain("CD8"), "macrophage_or_marker")

    def test_reporter_bare(self):
        # Bare reporter, no organelle prefix, lands as "reporter" — not membrane / nucleus.
        self.assertEqual(server._classify_stain("GFP"), "reporter")
        self.assertEqual(server._classify_stain("RFP"), "reporter")

    def test_structural_and_autofl(self):
        self.assertEqual(server._classify_stain("SHG"), "structural")
        self.assertEqual(server._classify_stain("autofluorescence"), "autofluorescence")

    def test_unknown_is_signal_not_bug(self):
        # A channel name the map hasn't seen resolves to "unknown". That's a valid fingerprint
        # value — the retrieval side reads it as "no signal on this dimension", not as an error.
        self.assertEqual(server._classify_stain("random-probe-42"), "unknown")
        self.assertEqual(server._classify_stain(""), "unknown")
        self.assertEqual(server._classify_stain(None), "unknown")


class ModalityClassifierTest(unittest.TestCase):
    """PROJECT_MEMORY_PLAN Phase 5.2 — filename → modality classifier used by v2 fingerprints.
    Pinned so a new lab's convention (or a regex regression) surfaces here rather than as a
    silent shift in what gets banked. The human contract is
    `docs/inventory/fingerprint_extractors.md`."""

    def test_resonant_convention_hits_2p(self):
        # Ailsa's `-res_` convention — the specific marker P5.0 audit chose.
        self.assertEqual(server._classify_modality(
            {"oriPath": "/data/M2b-MERTK_KAT-SWHL-GFP-Tom-res_0001.tif"}), "2p")

    def test_direct_two_photon_callouts(self):
        for path in ("cell_2p.ome.tif", "sample_two-photon.tif", "MULTIPHOTON_stack.tif"):
            self.assertEqual(server._classify_modality({"oriPath": path}), "2p",
                             msg=f"expected 2p for {path}")

    def test_confocal(self):
        self.assertEqual(server._classify_modality({"oriPath": "confocal_stack.tif"}), "confocal")
        self.assertEqual(server._classify_modality({"oriPath": "cell_conf_01.tif"}), "confocal")

    def test_spinning_disk_and_lightsheet(self):
        self.assertEqual(server._classify_modality({"oriPath": "s-CSU-001.tif"}), "spinning_disk")
        self.assertEqual(server._classify_modality({"oriPath": "spinning-disk_007.tif"}),
                         "spinning_disk")
        self.assertEqual(server._classify_modality({"oriPath": "lightsheet_e11.tif"}), "lightsheet")
        self.assertEqual(server._classify_modality({"oriPath": "spim-sample.tif"}), "lightsheet")

    def test_widefield(self):
        self.assertEqual(server._classify_modality({"oriPath": "sample_widefield.tif"}), "widefield")

    def test_unknown_when_nothing_matches(self):
        # A filename with no modality tokens returns "unknown" — retrieval treats this as
        # "no signal on this dimension" and the fingerprint OMITS the modality field.
        self.assertEqual(server._classify_modality({"oriPath": "sample_001.tif"}), "unknown")

    def test_fallback_to_name(self):
        # oriPath missing → fall back to the display name. This is what happens on a legacy
        # image without an oriPath recorded (never blocks the fingerprint).
        self.assertEqual(server._classify_modality({"oriPath": None, "name": "M2b-res_0001"}),
                         "2p")


class TissueContextTest(unittest.TestCase):
    """PROJECT_MEMORY_PLAN Phase 5.2 — profile-prose → tissue-context parse. Reads the profile's
    Subject section only; the seeded placeholder counts as no content (matches
    `_profile_section_has_content` discipline)."""

    def _profile(self, subject: str) -> str:
        return f"# Project profile\n\n## Subject\n{subject}\n\n## Goal\nsomething\n"

    def test_germinal_centre_both_spellings(self):
        self.assertEqual(server._infer_tissue_context(
            self._profile("intravital 2P of germinal centres in MERTK mice")), "germinal_centre")
        self.assertEqual(server._infer_tissue_context(
            self._profile("germinal center reaction, GC macrophages")), "germinal_centre")

    def test_common_tissues(self):
        for subject, expected in [
            ("Ailsa's spleen flowcyto sort", "spleen"),
            ("bone marrow explants",         "bone_marrow"),
            ("kidney intravital",            "kidney"),
            ("lung alveolar imaging",        "lung"),
            ("brain cortex slice",           "brain"),
            ("gut intestinal Peyer's patch", "gut"),
            ("skin dermis whole mount",      "skin"),
            ("lymph node draining",          "lymph_node"),
        ]:
            self.assertEqual(server._infer_tissue_context(self._profile(subject)), expected,
                             msg=f"subject={subject!r}")

    def test_unauthored_profile_is_none(self):
        # Seeded placeholder text counts as no content — return None so the fingerprint field is
        # left absent (a fresh project isn't wrongly stamped as "unknown tissue").
        placeholder = ("# Project profile\n\n## Subject\n"
                       "_(a short description of what this data is)_\n\n## Goal\n"
                       "_(what you're trying to answer)_\n")
        self.assertIsNone(server._infer_tissue_context(placeholder))
        self.assertIsNone(server._infer_tissue_context(""))
        self.assertIsNone(server._infer_tissue_context(None))

    def test_authored_but_off_vocab_is_unknown(self):
        # A subject that IS filled in but doesn't mention a vocabulary tissue lands as "unknown"
        # — signal, not error. Distinguished from an unauthored profile which returns None.
        self.assertEqual(server._infer_tissue_context(
            self._profile("Ailsa's very-specific niche experiment")), "unknown")


class InferFingerprintTest(unittest.TestCase):
    """PROJECT_MEMORY_PLAN Phase 5.1/5.2 — `_infer_fingerprint` snapshots the active image's
    context into the schema banked with a new Blackboard entry. Guards checked here: unresolvable
    image ⇒ None (best-effort, entry still creates), stain classes de-duped + sorted, modality +
    tissue absent when they resolve to "unknown", version stamped."""

    def _patch(self, image_meta, profile_content: str | None = ""):
        # `_infer_fingerprint` reads through `_client.get_image_meta` AND (v2)
        # `_client.read_blackboard_entry` for the profile parse. Both are stubbed here so the
        # tests stay pure-logic.
        image_patch = unittest.mock.patch.object(
            server._client, "get_image_meta",
            return_value={"image": image_meta})
        if profile_content is None:
            profile_patch = unittest.mock.patch.object(
                server._client, "read_blackboard_entry",
                side_effect=RuntimeError("no profile"))
        else:
            profile_patch = unittest.mock.patch.object(
                server._client, "read_blackboard_entry",
                return_value={"entry": {"content": profile_content}})
        return image_patch, profile_patch

    def test_no_image_uid_is_none(self):
        self.assertIsNone(server._infer_fingerprint("proj", None))
        self.assertIsNone(server._infer_fingerprint("proj", ""))

    def test_full_snapshot_v2(self):
        image_patch, profile_patch = self._patch({
            "sizeC":           4,
            "activeValueName": "denoised",
            "channelNames":    ["mem-TOM", "nuc-GFP", "CD169-Kat", "unknown-probe"],
            "oriPath":         "/data/M2b-MERTK_KAT-SWHL-GFP-Tom-res_0001.tif",
        }, profile_content=(
            "# Project profile\n\n## Subject\n"
            "intravital 2P of germinal centres in MERTK mice\n\n## Goal\nx\n"))
        with image_patch, profile_patch:
            fp = server._infer_fingerprint("proj", "img1")
        self.assertEqual(fp["v"], server._BB_FINGERPRINT_VERSION)
        self.assertEqual(fp["channel_count"], 4)
        self.assertEqual(fp["pipeline_stage"], "denoised")
        self.assertEqual(fp["stain_classes"],
                         ["macrophage_or_marker", "membrane", "nucleus", "unknown"])
        # v2 fields — inferred from oriPath + profile Subject
        self.assertEqual(fp["modality"], "2p")
        self.assertEqual(fp["tissue_context"], "germinal_centre")

    def test_modality_and_tissue_absent_when_unknown(self):
        # A filename with no modality tokens AND a profile with no vocab tissue → both v2 fields
        # OMITTED from the fingerprint (retrieval reads absence as "no signal on this dimension",
        # NOT as a bucket key "unknown|unknown|…").
        image_patch, profile_patch = self._patch({
            "sizeC": 2, "activeValueName": "default",
            "channelNames": ["c1", "c2"],
            "oriPath": "/data/sample_001.tif",
        }, profile_content="# Project profile\n\n## Subject\n_(a placeholder)_\n")
        with image_patch, profile_patch:
            fp = server._infer_fingerprint("proj", "img1")
        self.assertNotIn("modality", fp)
        self.assertNotIn("tissue_context", fp)

    def test_missing_image_fields_pass_through(self):
        image_patch, profile_patch = self._patch({
            "sizeC": None, "activeValueName": "", "channelNames": [], "oriPath": "",
        }, profile_content="")
        with image_patch, profile_patch:
            fp = server._infer_fingerprint("proj", "img1")
        self.assertEqual(fp, {"v": server._BB_FINGERPRINT_VERSION})

    def test_profile_read_failure_does_not_break_fingerprint(self):
        # Profile fetch throws → tissue absent, other fields still populated. Best-effort: the
        # entry still creates with the image-derived context.
        image_patch, profile_patch = self._patch({
            "sizeC": 4, "activeValueName": "denoised",
            "channelNames": ["mem-TOM"],
            "oriPath": "res_stack.tif",
        }, profile_content=None)
        with image_patch, profile_patch:
            fp = server._infer_fingerprint("proj", "img1")
        self.assertEqual(fp["modality"], "2p")
        self.assertNotIn("tissue_context", fp)

    def test_backend_failure_is_none(self):
        with unittest.mock.patch.object(server._client, "get_image_meta",
                                         side_effect=RuntimeError("backend down")):
            self.assertIsNone(server._infer_fingerprint("proj", "img1"))


class FingerprintBucketKeyTest(unittest.TestCase):
    """PROJECT_MEMORY_PLAN Phase 5.2 — canonical bucket key. Two fingerprints share a bucket iff
    every dimension we key on matches. Missing fields on either side become "*", so a v1 entry
    (no modality) buckets with a v2 entry whose modality resolved to "unknown"."""

    def test_same_fingerprint_same_key(self):
        fp = {"v": 2, "channel_count": 4, "stain_classes": ["membrane", "nucleus"],
              "pipeline_stage": "denoised", "modality": "2p", "tissue_context": "germinal_centre"}
        self.assertEqual(server._fingerprint_bucket_key(fp),
                         server._fingerprint_bucket_key(dict(fp)))

    def test_stain_class_order_matters_for_the_key(self):
        # The stain_classes field is stored SORTED by _infer_fingerprint, so a bucket-key mismatch
        # from a reversed list means a bug on the writer side. Pinned so a future ordering change
        # surfaces here.
        fp_sorted   = {"v": 2, "stain_classes": ["membrane", "nucleus"]}
        fp_reversed = {"v": 2, "stain_classes": ["nucleus", "membrane"]}
        self.assertNotEqual(server._fingerprint_bucket_key(fp_sorted),
                            server._fingerprint_bucket_key(fp_reversed))

    def test_v1_and_v2_unknown_fall_into_same_bucket(self):
        # A v1 entry has no `modality` field; a v2 entry that resolved to "unknown" ALSO has no
        # modality field (dropped by _infer_fingerprint). Both should bucket together — the
        # retrieval-side benefit of "unknown = absent".
        v1 = {"v": 1, "channel_count": 4, "stain_classes": ["membrane"],
              "pipeline_stage": "denoised"}
        v2 = {"v": 2, "channel_count": 4, "stain_classes": ["membrane"],
              "pipeline_stage": "denoised"}
        self.assertEqual(server._fingerprint_bucket_key(v1),
                         server._fingerprint_bucket_key(v2))

    def test_different_pipeline_stage_different_bucket(self):
        # The core invariant: same context but different pipeline stage = different failure mode.
        fp_a = {"v": 2, "pipeline_stage": "denoised"}
        fp_b = {"v": 2, "pipeline_stage": "flowTom"}
        self.assertNotEqual(server._fingerprint_bucket_key(fp_a),
                            server._fingerprint_bucket_key(fp_b))


class MineGuardrailsTest(unittest.TestCase):
    """PROJECT_MEMORY_PLAN Phase 5.2 — group bad-tagged entries by fingerprint bucket; only
    clusters at ≥ N=3 members surface. Below-threshold buckets stay silent so the briefing
    doesn't cry wolf on a small corpus."""

    def _entry(self, entry_id: str, verdict: str | None, fp: dict | None,
               note: str = "why", tagged_at: str = "2026-09-21T10:00:00") -> dict:
        e = {"entryId": entry_id, "title": entry_id}
        if verdict is not None:
            e["outcome"] = {"verdict": verdict, "note": note, "taggedAt": tagged_at}
        if fp is not None:
            e["fingerprint"] = fp
        return e

    def test_empty_corpus_no_guardrails(self):
        self.assertEqual(server._mine_guardrails([]), [])

    def test_below_threshold_is_silent(self):
        fp = {"v": 2, "channel_count": 4, "pipeline_stage": "flowTom"}
        entries = [
            self._entry("bb-1", "bad", fp),
            self._entry("bb-2", "bad", fp),
        ]
        # 2 < 3 → silent. The plan's D5 says "one is coincidence, two is a hint, three is a
        # pattern"; below-threshold clusters stay off the briefing.
        self.assertEqual(server._mine_guardrails(entries), [])

    def test_at_threshold_surfaces(self):
        fp = {"v": 2, "channel_count": 4, "pipeline_stage": "flowTom",
              "stain_classes": ["membrane", "nucleus"], "modality": "2p"}
        entries = [
            self._entry("bb-1", "bad", fp, note="cellpose diameter too big"),
            self._entry("bb-2", "bad", fp, note="cellpose diameter too small"),
            self._entry("bb-3", "bad", fp, note="split failed on merged objects"),
        ]
        out = server._mine_guardrails(entries)
        self.assertEqual(len(out), 1)
        cluster = out[0]
        self.assertEqual(cluster["count"], 3)
        self.assertEqual(cluster["fingerprint"], fp)
        self.assertEqual({e["entryId"] for e in cluster["entries"]}, {"bb-1", "bb-2", "bb-3"})

    def test_good_and_untagged_dont_count(self):
        # Guardrails are the failure surface. `good`-tagged and untagged entries share the same
        # bucket key but must NOT contribute to the threshold — otherwise a well-behaved topic
        # would fire a spurious guardrail.
        fp = {"v": 2, "pipeline_stage": "flowTom"}
        entries = [
            self._entry("bb-1", "bad",  fp),
            self._entry("bb-2", "good", fp),
            self._entry("bb-3", None,   fp),
        ]
        self.assertEqual(server._mine_guardrails(entries), [])

    def test_entries_without_fingerprint_ignored(self):
        # Legacy pre-P5.1 (or entries created without image_uid) have no fingerprint. Skip them —
        # nothing to bucket against; a note that isn't keyable can't be a guardrail.
        entries = [
            self._entry("bb-1", "bad", None),
            self._entry("bb-2", "bad", None),
            self._entry("bb-3", "bad", None),
        ]
        self.assertEqual(server._mine_guardrails(entries), [])

    def test_different_buckets_reported_separately(self):
        fp_a = {"v": 2, "pipeline_stage": "flowTom", "channel_count": 4}
        fp_b = {"v": 2, "pipeline_stage": "denoised", "channel_count": 4}
        entries = [
            self._entry(f"bb-a{i}", "bad", fp_a) for i in range(3)
        ] + [
            self._entry(f"bb-b{i}", "bad", fp_b) for i in range(3)
        ]
        out = server._mine_guardrails(entries)
        self.assertEqual(len(out), 2)
        # Both clusters at threshold; each carries its own fingerprint representative.
        stages = {c["fingerprint"]["pipeline_stage"] for c in out}
        self.assertEqual(stages, {"flowTom", "denoised"})

    def test_newest_first_within_cluster(self):
        fp = {"v": 2, "pipeline_stage": "flowTom"}
        entries = [
            self._entry("bb-old", "bad", fp, tagged_at="2026-09-01T10:00:00"),
            self._entry("bb-mid", "bad", fp, tagged_at="2026-09-10T10:00:00"),
            self._entry("bb-new", "bad", fp, tagged_at="2026-09-20T10:00:00"),
        ]
        out = server._mine_guardrails(entries)
        self.assertEqual([e["entryId"] for e in out[0]["entries"]],
                         ["bb-new", "bb-mid", "bb-old"])


class BriefingSliceGuardrailsTest(unittest.TestCase):
    """The `_memory_briefing_slice` surfaces `guardrails` in addition to the P4 fields. Wired here
    so a future refactor of the slice doesn't drop the field silently."""

    def test_briefing_carries_guardrails_key(self):
        fp = {"v": 2, "pipeline_stage": "flowTom", "channel_count": 4}
        list_return = {"entries": [
            {"entryId": f"bb-{i}", "title": f"t{i}", "current": 0, "updatedAt": "x",
             "attachmentsCount": 0, "status": "open",
             "outcome":     {"verdict": "bad", "note": "n", "taggedAt": f"2026-09-2{i}"},
             "fingerprint": fp} for i in range(3)
        ]}
        with unittest.mock.patch.object(server._client, "list_blackboard_entries",
                                         return_value=list_return), \
             unittest.mock.patch.object(server._client, "read_blackboard_entry",
                                         return_value={"entry": {"content": ""}}), \
             unittest.mock.patch.object(server._client, "get_recent_captures",
                                         return_value={"items": []}):
            slc = server._memory_briefing_slice("proj")
        self.assertIn("guardrails", slc)
        self.assertEqual(len(slc["guardrails"]), 1)
        self.assertEqual(slc["guardrails"][0]["count"], 3)


class DiscoveryToggleQcTest(unittest.TestCase):
    """`CECELIA_MCP_DISCOVERY=off` (TASK_DISCOVERY_PLAN Decision 9) drops the `seg.*` QC findings
    from every tool that returns QC; anything else, and the default, passes through untouched."""

    QC = {"segment.cellpose/seg": {"funName": "segment.cellpose", "metrics": {"nCells": 9},
                                   "findings": [{"level": "info", "code": "seg.fragmented"},
                                                {"level": "warn", "code": "segment.no_cells"}]},
          "cleanupImages.driftCorrect/default": {"findings": [{"level": "warn", "code": "drift.jump"}]}}
    LOG = "[INFO] Segmentation complete.\n[QC] segmented 9 cell(s).\n[QC] seg.fragmented: Objects …"

    def _call(self, env, fn, *args):
        meta = {"image": {"uid": "i1", "qc": self.QC}}
        with unittest.mock.patch.dict("os.environ", env, clear=False), \
             unittest.mock.patch.object(server._client, "get_image_meta", lambda *a: meta), \
             unittest.mock.patch.object(server._client, "list_images",
                                        lambda *a: {"images": [meta["image"]]}), \
             unittest.mock.patch.object(server._client, "get_task_log",
                                        lambda *a: {"exists": True, "content": self.LOG}):
            return fn(*args)

    @staticmethod
    def _codes(qc):
        return sorted(f["code"] for d in qc.values() for f in d["findings"])

    def test_off_drops_seg_findings_everywhere(self):
        off = {"CECELIA_MCP_DISCOVERY": "off"}
        qc = self._call(off, server.get_qc_metrics, "p", "i1")
        self.assertEqual(self._codes(qc), ["drift.jump", "segment.no_cells"])
        self.assertEqual(qc["segment.cellpose/seg"]["metrics"], {"nCells": 9})   # metrics kept
        self.assertEqual(self._codes(self._call(off, server.get_image_info, "p", "i1")["qc"]),
                         ["drift.jump", "segment.no_cells"])
        self.assertEqual(self._codes(self._call(off, server.list_images, "p")[0]["qc"]),
                         ["drift.jump", "segment.no_cells"])
        log = self._call(off, server.get_task_log, "p", "i1", "segment.cellpose")
        self.assertNotIn("seg.fragmented", log)
        self.assertIn("[QC] segmented 9 cell(s).", log)
        # the source payload is not mutated (the client may cache it)
        self.assertEqual(len(self.QC["segment.cellpose/seg"]["findings"]), 2)

    def test_off_drops_cleanup_facts(self):
        """CLEANUP_FACTS_PLAN D7: the off arm does not see the per-channel / drift facts; on does."""
        facts = {"channels": [{"index": 0, "name": "GFP", "zeroPct": 0.0, "clippedPct": 0.0}], "drift": []}
        meta = {"image": {"uid": "i1", "qc": self.QC, "cleanupFacts": facts}}
        def call(env, fn, *args):
            with unittest.mock.patch.dict("os.environ", env, clear=False), \
                 unittest.mock.patch.object(server._client, "get_image_meta", lambda *a: meta), \
                 unittest.mock.patch.object(server._client, "list_images",
                                            lambda *a: {"images": [meta["image"]]}):
                return fn(*args)
        off = {"CECELIA_MCP_DISCOVERY": "off"}
        self.assertNotIn("cleanupFacts", call(off, server.get_image_info, "p", "i1"))
        self.assertNotIn("cleanupFacts", call(off, server.list_images, "p")[0])
        self.assertIn("cleanupFacts", meta["image"])                      # source not mutated
        on = {"CECELIA_MCP_DISCOVERY": "on"}
        self.assertEqual(call(on, server.get_image_info, "p", "i1")["cleanupFacts"], facts)

    def test_image_info_leaves_the_note_to_get_image_notes(self):
        """The note has one tool, so the claim review withholds it by withholding get_image_notes."""
        meta = {"image": {"uid": "i1", "name": "a", "note": "failed drift correction"}}
        with unittest.mock.patch.object(server._client, "get_image_meta", lambda *a: meta):
            self.assertNotIn("note", server.get_image_info("p", "i1"))
            self.assertEqual(server.get_image_notes("p", "i1"), "failed drift correction")
        self.assertIn("note", meta["image"])                              # source not mutated

    def test_default_and_on_keep_them(self):
        import os
        for env in ({}, {"CECELIA_MCP_DISCOVERY": "on"}):
            with unittest.mock.patch.dict("os.environ", {}, clear=False):
                os.environ.pop("CECELIA_MCP_DISCOVERY", None)        # unset = the default (on)
                qc = self._call(env, server.get_qc_metrics, "p", "i1")
                log = self._call(env, server.get_task_log, "p", "i1", "segment.cellpose")
            self.assertIn("seg.fragmented", self._codes(qc))
            self.assertIn("seg.fragmented", log)


class NoGuiSurfaceTest(unittest.TestCase):
    """No-GUI mode (CECELIA_MCP_NO_GUI=1, HEADLESS_MODE_PLAN P2): the tools that read or drive the GUI
    are not registered, and the briefing says what replaces the GUI's half of the rules."""

    GUI_ONLY = {"mark_tracks", "mark_cells", "select_on_plot", "point_at_ui", "mark_freeform", "list_open_plots",
                "mark_plot", "open_analysis_board_plot", "seek_viewer", "open_in_viewer", "seek_roi", "mark_tile", "get_landscape",
                "get_viewer_screenshot", "set_viewer_view", "get_plot_image", "set_plot_view", "arrange_plots",
                "get_recent_captures", "get_capture", "get_capture_landscape_tiles", "register_push_target",
                "poll_observations", "set_observer_active", "get_observer_stats"}

    def _load(self, no_gui: str):
        import importlib
        import os
        with unittest.mock.patch.dict(os.environ, {"CECELIA_MCP_NO_GUI": no_gui}):
            g = importlib.reload(guidance)
            s = importlib.reload(server)
            names = {t.name for t in asyncio.run(s.mcp.list_tools())}
            out = (names, g.SERVER_INSTRUCTIONS, g.BRIEFING_GUIDANCE)
        importlib.reload(guidance)
        importlib.reload(server)
        return out

    def test_gui_tools_only_with_a_gui(self):
        names, _, briefing = self._load("")
        self.assertTrue(self.GUI_ONLY <= names)
        self.assertNotIn("NO GUI", briefing)
        names, instructions, briefing = self._load("1")
        self.assertFalse(self.GUI_ONLY & names)
        self.assertIn("get_session_briefing", names)          # the reading half is untouched
        for phrase in ("NO GUI", "run_chain", "create_project", "pixi run console", "need the GUI"):
            self.assertIn(phrase, briefing)
        self.assertIn("no GUI", instructions)
        self.assertLess(len(instructions.split()), 300)


class LeadsRunTest(unittest.TestCase):
    """`compare` exists only in the session of a leads run's first turn (CECELIA_LEADS_RUN), and its calls
    carry that run's id from the environment, not from anything the model passes."""

    def _load(self, run: str):
        import importlib
        import os
        with unittest.mock.patch.dict(os.environ, {"CECELIA_LEADS_RUN": run}):
            s = importlib.reload(server)
            tools = {t.name: t for t in asyncio.run(s.mcp.list_tools())}
            sent = []
            with unittest.mock.patch.object(s._client, "_request", lambda m, p, params=None, body=None: sent.append((m, p, body)) or {"id": "c1"}):
                s.compare("live.track.speed", ["T/a", "T/b"], granularity="track")
        importlib.reload(server)
        return tools, sent

    def test_no_run_no_tool(self):
        self.assertNotIn("compare", self._load("")[0])

    def test_a_run_has_it_and_its_id_comes_from_the_environment(self):
        tools, sent = self._load("20260101T000000000-abcd")
        self.assertIn("compare", tools)
        self.assertNotIn("run", " ".join(tools["compare"].input_schema["properties"]))
        self.assertEqual([("POST", "/api/leads/compare",
                           {"runId": "20260101T000000000-abcd", "measure": "live.track.speed", "pops": ["T/a", "T/b"],
                            "granularity": "track", "popType": "live"})], sent)


class PopulationsNarrowTest(unittest.TestCase):
    """`get_populations(value_names=, pop_type=, fields=)` cuts a whole-set reply that overflows one tool
    result. The per-pop keys are `_pop_summary`'s and the image header `_observer_image_header`'s
    (app/src/ai/populations.jl, observer_summary.jl)."""

    @staticmethod
    def _pop(path, vn, pt, **kw):
        return {"path": path, "name": path.rsplit("/", 1)[-1], "parent": path.rsplit("/", 1)[0] or "/",
                "popType": pt, "valueName": vn, "colour": "#fff", "isTrack": False,
                "gate": {"kind": "polygon", "vertices": [[0, 0], [1, 0], [1, 1]]} if pt == "flow" else None,
                "filter": {"measure": "clusters.t", "fun": "in", "values": [3]} if pt == "clust" else None,
                "boolean": None, "trackClassOf": None, "stale": None, **kw}

    def setUp(self):
        self.REPLY = {"projectUid": "p", "images": [
            {"uid": "i1", "name": "a", "included": True, "truncated": False, "populations": [
                self._pop("/qc", "tissues", "flow"), self._pop("/c1", "tissues", "clust"),
                self._pop("/T", "cells", "flow")]},
            {"uid": "i2", "name": "b", "included": True, "truncated": False, "populations": [
                self._pop("/c1", "tissues", "clust", stale="re-run")]}]}

    def _pops(self, **kw):
        with unittest.mock.patch.object(server._client, "get_populations", lambda *a: self.REPLY):
            return server.get_populations("p", set_uid="s", **kw)

    def test_default_is_unchanged(self):
        self.assertEqual(self._pops(), self.REPLY)

    def test_value_name_and_type_cut_per_image(self):
        out = self._pops(value_names=["tissues"], pop_type="clust")
        self.assertEqual([[p["path"] for p in im["populations"]] for im in out["images"]], [["/c1"], ["/c1"]])
        self.assertEqual(out["images"][1]["populations"][0]["stale"], "re-run")
        self.assertEqual(len(self.REPLY["images"][0]["populations"]), 3)     # source not mutated

    def test_fields_keep_path_and_drop_the_geometry(self):
        out = self._pops(value_names=["cells"], fields=["popType"])
        self.assertEqual(out["images"][0]["populations"], [{"path": "/T", "popType": "flow"}])
        self.assertEqual(out["images"][1]["populations"], [])
        self.assertEqual({k for k in out["images"][0] if k != "populations"},
                         {"uid", "name", "included", "truncated"})

    def test_an_identical_list_points_at_the_first_image(self):
        same = [self._pop("/qc", "cells", "flow"), self._pop("/qc/T", "cells", "flow")]
        self.REPLY = {"projectUid": "p", "images": [
            {"uid": "i1", "name": "a", "included": True, "populations": same},
            {"uid": "i2", "name": "b", "included": False, "populations": [dict(p) for p in same]},
            {"uid": "i3", "name": "c", "included": True, "populations": same[:1]}]}
        out = self._pops()
        self.assertEqual(out["images"][0]["populations"], same)
        self.assertEqual(out["images"][1], {"uid": "i2", "name": "b", "included": False, "populationsSameAs": "i1"})
        self.assertEqual(out["images"][2]["populations"], same[:1])          # differs → kept whole
        # after narrowing, lists that only differed in a dropped field become one
        out = self._pops(fields=["popType"])
        self.assertEqual(out["images"][1]["populationsSameAs"], "i1")

    def test_unknown_names_list_the_valid_ones(self):
        for kw, bad, valid in ((dict(value_names=["tisues"]), "tisues", "cells, tissues"),
                               (dict(pop_type="gate"), "gate", "clust, flow"),
                               (dict(fields=["geometry"]), "geometry", "boolean")):
            with self.assertRaises(server.ToolError) as cm:
                self._pops(**kw)
            self.assertIn(repr(bad), str(cm.exception))
            self.assertIn(valid, str(cm.exception))


class ReadOutputFiltersTest(unittest.TestCase):
    """`get_image_info(fields=…)` and `get_cluster_summary(run=…)` cut an output too big for one tool
    result down to what was asked; the default is unchanged, and an unknown name is an error naming the
    valid ones, never an empty result."""

    META = {"image": {"uid": "i1", "name": "a", "note": "n", "channelNames": ["GFP"],
                      "acquisition": {"lasers": [1, 2]}, "runLog": ["x"] * 3}}

    CLUSTERS = {
        "projectUid": "p",
        "images": [
            {"uid": "i1", "clusters": [
                {"valueName": "base", "suffix": "solo", "granularity": "cell", "nClusters": 2},
                {"valueName": "base", "suffix": "mv", "granularity": "cell", "nClusters": 3,
                 "run": "mv@cell:base@i1"},
                {"valueName": "base", "suffix": "mv", "granularity": "track", "nClusters": 4,
                 "run": "mv@track:base@i1"}]},
            {"uid": "i2", "clusters": [
                {"valueName": "base", "suffix": "mv", "granularity": "track", "nClusters": 5,
                 "run": "mv@track:base@i1"}]},
            {"uid": "i3", "clusters": []},
        ],
        "featuresByRun": {"solo": ["a"], "mv@cell:base@i1": ["b"], "mv@track:base@i1": ["c"]},
        "profiles": [{"run": "solo", "clusters": ["0"]}, {"run": "mv@cell:base@i1", "clusters": ["0"]},
                     {"run": "mv@track:base@i1", "clusters": ["0"]}],
        "runs": {"solo": {"params": {}}, "mv@cell:base@i1": {"params": {"resolution": 1.0}}},
    }

    def _info(self, **kw):
        with unittest.mock.patch.object(server._client, "get_image_meta", lambda *a: self.META):
            return server.get_image_info("p", "i1", **kw)

    def _clusters(self, **kw):
        with unittest.mock.patch.object(server._client, "get_cluster_summary", lambda *a: self.CLUSTERS):
            return server.get_cluster_summary("p", **kw)

    # the top-level keys `GET /api/images/meta` returned for a multiplex image on 2026-12-20 (slot 3)
    REAL_KEYS = {
        "acquisition", "acquisitionMissing", "activeLabelSet", "activeValueName", "attr", "branchLabels",
        "channelNames", "cleanupFacts", "clusterSuffixes", "cropSource", "dataSource", "derivedFrom",
        "extraMeta", "filepath", "filepaths", "gatedValueNames", "included", "intensitySources",
        "labelPropsNames", "labels", "name", "note", "oriPath", "patternSuffixes", "physicalSizeUnit",
        "physicalSizeX", "physicalSizeY", "physicalSizeZ", "physicalSizeZCorrected", "proximitySuffixes",
        "qc", "rating", "regionEdgeSuffixes", "regionSuffixes", "roiSuffixes", "runLog", "sizeC", "sizeT",
        "sizeZ", "spatialGraphs", "statsSuffixes", "status", "timeIncrement", "timeIncrementUnit",
        "trackValueNames", "uid"}

    def test_image_info_doc_names_only_real_keys(self):
        # an agent's first `fields` call copies the docstring: a key named there that the record does
        # not have fails that call (#3138: every agent run asked for "channels")
        doc = server.get_image_info.__doc__
        head = doc.split("and for a crop")[0]
        example = re.search(r"e\.g\. (\[[^\]]*\])", doc).group(1)
        named = set(re.findall(r"`(\w+)`", head)) | set(json.loads(example))
        self.assertTrue(named)
        self.assertEqual(named - self.REAL_KEYS, set())

    def test_other_tools_point_at_real_image_info_keys(self):
        # `get_module_params`' table sends an agent to "get_image_info → `<key>`" for a param's candidates
        src = pathlib.Path(server.__file__).read_text(encoding="utf-8")
        pointed = set(re.findall(r"get_image_info → `(\w+)`", src))
        self.assertTrue(pointed)
        self.assertEqual(pointed - self.REAL_KEYS, set())

    def test_image_info_default_is_every_field_but_the_note(self):
        self.assertEqual(set(self._info()), {"uid", "name", "channelNames", "acquisition", "runLog"})

    def test_image_info_fields_returns_only_those_keys(self):
        self.assertEqual(self._info(fields=["channelNames", "name"]), {"channelNames": ["GFP"], "name": "a"})

    def test_image_info_unknown_field_names_the_valid_ones(self):
        for bad in ("chanels", "note"):                    # the note stays get_image_notes'
            with self.assertRaises(server.ToolError) as cm:
                self._info(fields=["channelNames", bad])
            msg = str(cm.exception)
            self.assertIn(repr(bad), msg)
            for k in ("acquisition", "channelNames", "runLog", "uid"):
                self.assertIn(k, msg)

    def test_cluster_summary_default_is_unchanged(self):
        self.assertEqual(self._clusters(), self.CLUSTERS)

    def test_cluster_summary_run_by_bare_suffix(self):
        out = self._clusters(run="solo")
        self.assertEqual([im["uid"] for im in out["images"]], ["i1"])     # images without it dropped
        self.assertEqual([e["suffix"] for e in out["images"][0]["clusters"]], ["solo"])
        self.assertEqual(out["featuresByRun"], {"solo": ["a"]})
        self.assertEqual([p["run"] for p in out["profiles"]], ["solo"])
        self.assertEqual(out["runs"], {"solo": {"params": {}}})
        self.assertEqual(out["projectUid"], "p")
        self.assertEqual(len(self.CLUSTERS["images"]), 3)                # source not mutated

    def test_cluster_summary_run_by_qualified_key(self):
        out = self._clusters(run="mv@track:base@i1")
        self.assertEqual([im["uid"] for im in out["images"]], ["i1", "i2"])
        self.assertEqual([e["nClusters"] for im in out["images"] for e in im["clusters"]], [4, 5])
        self.assertEqual(out["featuresByRun"], {"mv@track:base@i1": ["c"]})
        self.assertEqual(out["runs"], {})                                  # track runs have no lineage

    def test_cluster_summary_unknown_run_names_the_valid_ones(self):
        for bad in ("nope", "mv"):                     # a shared suffix is not a run: its keys are
            with self.assertRaises(server.ToolError) as cm:
                self._clusters(run=bad)
            msg = str(cm.exception)
            self.assertIn(repr(bad), msg)
            for k in ("solo", "mv@cell:base@i1", "mv@track:base@i1"):
                self.assertIn(k, msg)



class ViewerNavToolsTest(unittest.TestCase):
    """open_in_viewer / seek_roi send what the ask routes take (api/src/viewer_request.jl)."""

    def test_they_send_the_image_and_the_roi(self):
        sent = []
        with unittest.mock.patch.object(server._client, "_request", lambda *a, **k: sent.append((a, k["body"])) or {"ok": True}):
            server.open_in_viewer("P", "I")
            server.open_in_viewer("P", "I", value_name="nuc")
            server.seek_roi("P", "I", "frag", "r1")
        self.assertEqual([(("POST", "/api/viewer/open"), {"projectUid": "P", "imageUid": "I"}),
                          (("POST", "/api/viewer/open"), {"projectUid": "P", "imageUid": "I", "valueName": "nuc"}),
                          (("POST", "/api/viewer/roi"), {"projectUid": "P", "imageUid": "I", "name": "frag", "roiId": "r1"})],
                         sent)


class AddToCanvasThreadTest(unittest.TestCase):
    """add_to_canvas sends `entry` + `section` only when a thread is named (WORKBENCH_ROUNDS Decision 3)."""

    def test_thread_is_sent_only_when_named(self):
        sent = []
        with unittest.mock.patch.object(server._client, "_request", lambda *a, **k: sent.append(k["body"]) or {"ok": True}):
            server.add_to_canvas("P", "S", [{"plot": "runs"}])
            server.add_to_canvas("P", "S", [{"plot": "runs"}], entry="E1", section="s02")
        self.assertNotIn("entry", sent[0])
        self.assertEqual(("E1", "s02"), (sent[1]["entry"], sent[1]["section"]))


class RoiToolsTest(unittest.TestCase):
    """add_roi_set / propose_roi_label send what the ROI routes take (api/src/rois_api.jl)."""

    def test_add_roi_set_sends_the_candidates_as_given(self):
        sent = []
        rois = [{"objects": [11, 12], "t0": 80, "t1": 95, "reason": "split at 21:30"}]
        with unittest.mock.patch.object(server._client, "_request", lambda *a, **k: sent.append((a, k)) or {"ok": True}):
            server.add_roi_set("P", "I", rois, name="frag", value_name="cells", labels=["real", "flicker"])
        (method, path), kw = sent[0]
        self.assertEqual(("POST", "/api/rois/add"), (method, path))
        self.assertEqual({"projectUid": "P", "imageUid": "I", "name": "frag", "rois": rois, "valueName": "cells",
                          "note": "", "replace": False, "labels": ["real", "flicker"]}, kw["body"])

    def test_get_rois_by_name_never_returns_another_set(self):
        reply = {"suffix": "default", "suffixes": ["default"], "rois": [{"id": "r1", "status": "accepted"}]}
        with unittest.mock.patch.object(server._client, "_request", lambda *a, **k: reply):
            self.assertEqual({"error": "no ROI set 'frag' on this image", "suffixes": ["default"]},
                             server.get_rois("P", "I", name="frag"))
            self.assertEqual(reply, server.get_rois("P", "I"))          # no name: the image's default

    def test_propose_roi_label_only_proposes(self):
        sent = []
        with unittest.mock.patch.object(server._client, "_request", lambda *a, **k: sent.append(k["body"]) or {"ok": True}):
            server.propose_roi_label("P", "I", "frag", "r1", label="flicker", confidence=0.7, reason="rejoins",
                                     object_ids=[11], frames=[86], flag=True)
            server.propose_roi_label("P", "I", "frag", "r1", undo=True)
        label, undo = sent
        # a label goes as claudeLabel, never userLabel; the only status it can send is "flagged"
        self.assertEqual({"label": "flicker", "confidence": 0.7, "reason": "rejoins", "objectIds": [11], "frames": [86]},
                         label["claudeLabel"])
        self.assertEqual("flagged", label["status"])
        self.assertNotIn("userLabel", label)
        self.assertEqual((True, "frag", "r1"), (undo["undo"], undo["suffix"], undo["roiId"]))
        self.assertNotIn("claudeLabel", undo)

if __name__ == "__main__":
    unittest.main()
