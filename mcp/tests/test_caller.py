"""The model + session behind an MCP call: the PreToolUse hook (`caller_hook.py`) that writes a stamp
keyed by the call's `tool_use_id`, and the server half that reads it and forwards it as headers
(`caller.py`).

Transcript lines are trimmed from a real Claude Code transcript (2026-10-29): the `user` and
`assistant` entry shapes, and `cost-state`, which names OTHER models and must not be read as the caller.
"""
import asyncio
import io
import json
import os
import tempfile
import time
import unittest
from unittest import mock

from mcp.client import Client
from mcp.server.mcpserver import Context

from cecelia_mcp import caller_hook
from cecelia_mcp.caller import CallerMCPServer, caller_headers, valid_caller
from cecelia_mcp.caller_hook import TOOL_USE_META_KEY

SID = "578e0b74-c216-49f3-b993-745a618bdd7e"
TUID = "toolu_016TGvkbSgH4N7jcJAX3swXk"
USER = {"type": "user", "isSidechain": False, "sessionId": SID,
        "message": {"role": "user", "content": []}}


def _assistant(model, version="2.1.312"):
    return {"type": "assistant", "isSidechain": False, "sessionId": SID, "requestedModel": model, "version": version,
            "message": {"role": "assistant", "model": model, "type": "message", "content": []}}


COST = {"type": "cost-state", "sessionId": SID,
        "modelUsage": {"claude-haiku-5-5": {}, "claude-sonnet-5-5": {}}}


def _write(path, entries):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w", encoding="utf-8") as f:
        for e in entries:
            f.write(json.dumps(e) + "\n")


class _StampDir(unittest.TestCase):
    """Points `stamp_dir()` at a private temp folder for the test."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.stamps = os.path.join(self.tmp.name, "stamps")
        p = mock.patch.object(caller_hook, "stamp_dir", return_value=self.stamps)
        p.start()
        self.addCleanup(p.stop)
        self.addCleanup(self.tmp.cleanup)


class HookTest(_StampDir):
    def setUp(self):
        super().setUp()
        self.main = os.path.join(self.tmp.name, f"{SID}.jsonl")
        _write(self.main, [USER, _assistant("claude-opus-5-5"), USER, _assistant("claude-haiku-5-5"), COST])

    def _event(self, **kw):
        # The shape of a real PreToolUse event (Claude Code 2.1.337, 2026-12-06)
        e = {"session_id": SID, "transcript_path": self.main, "hook_event_name": "PreToolUse",
             "tool_name": "mcp__cecelia-observer__create_chain", "tool_input": {"name": "n", "nodes": [1]},
             "tool_use_id": TUID, "permission_mode": "auto"}
        e.update(kw)
        return e

    def _run_main(self, event):
        with mock.patch("sys.stdin", io.StringIO(json.dumps(event))), \
             mock.patch("sys.stdout", new_callable=io.StringIO) as out:
            caller_hook.main()
        return out.getvalue()

    def test_hook_prints_nothing_so_the_input_is_never_rewritten(self):
        # #1826 returned `updatedInput`; auto mode then refused the call ("a hook changed this call's
        # input after auto mode reviewed it"). Any stdout here could carry that, or a permissionDecision.
        out = self._run_main(self._event())
        self.assertEqual(out, "")
        self.assertNotIn("updatedInput", out)
        self.assertNotIn("permissionDecision", out)

    def test_newest_assistant_model_and_session_stamped_for_the_call(self):
        self.assertEqual(self._run_main(self._event()), "")
        self.assertEqual(caller_hook.take_stamp(TUID), {"model": "claude-haiku-5-5", "session": SID})
        self.assertEqual(caller_hook.take_stamp(TUID), {})  # read once, then gone

    def test_subagent_reads_its_own_transcript(self):
        # transcript_path is the PARENT's on a subagent call; reading it would stamp the parent's model
        sub = os.path.join(self.tmp.name, SID, "subagents", "agent-aa96c73b7695364a2.jsonl")
        _write(sub, [USER, _assistant("claude-sonnet-5-5")])
        stamp = caller_hook.caller_stamp(self._event(agent_id="aa96c73b7695364a2", agent_type="general-purpose"))
        self.assertEqual(stamp["model"], "claude-sonnet-5-5")

    def test_subagent_without_transcript_leaves_model_unknown(self):
        stamp = caller_hook.caller_stamp(self._event(agent_id="nope"))
        self.assertNotIn("model", stamp)  # never the parent's model as a guess
        self.assertEqual(stamp["session"], SID)

    def test_hostile_agent_id_does_not_escape(self):
        self.assertEqual(caller_hook.caller_transcript(self._event(agent_id="../../etc/passwd")), "")

    def test_hostile_tool_use_id_writes_nothing(self):
        self.assertFalse(caller_hook.run_hook(self._event(tool_use_id="../../x")))
        self.assertFalse(caller_hook.run_hook(self._event(tool_use_id="")))
        self.assertEqual(caller_hook.take_stamp("../../x"), {})

    def test_model_beyond_tail_window_still_found(self):
        _write(self.main, [_assistant("claude-opus-5-5"), USER])
        with mock.patch.object(caller_hook, "_TAIL_BYTES", 40):
            self.assertEqual(caller_hook.transcript_model(self.main), "claude-opus-5-5")

    def test_stamp_carries_the_claude_code_version(self):
        _write(self.main, [_assistant("claude-opus-5-5", "2.1.300"), USER, _assistant("claude-haiku-5-5")])
        self.assertEqual(caller_hook.transcript_stamp(self.main), ("claude-haiku-5-5", "2.1.312"))

    def test_fails_open_on_garbage(self):
        with mock.patch("sys.stdin", io.StringIO("not json")), \
             mock.patch("sys.stdout", new_callable=io.StringIO) as out:
            caller_hook.main()
        self.assertEqual(out.getvalue(), "")

    def test_fails_open_when_the_folder_is_not_ours(self):
        with open(self.stamps, "w", encoding="utf-8") as f:  # a file where the folder should be
            f.write("x")
        self.assertEqual(self._run_main(self._event()), "")
        self.assertEqual(caller_hook.take_stamp(TUID), {})

    def test_stale_stamps_are_swept(self):
        # A call denied after its hook ran leaves its stamp; the next hook run clears day-old ones.
        caller_hook.write_stamp("toolu_old", {"session": SID})
        old = os.path.join(self.stamps, "toolu_old.json")
        t = time.time() - caller_hook._STALE_S - 60
        os.utime(old, (t, t))
        caller_hook.write_stamp("toolu_new", {"session": SID})
        self.assertFalse(os.path.exists(old))
        self.assertEqual(caller_hook.take_stamp("toolu_new"), {"session": SID})


class ServerTest(_StampDir):
    def _probe_server(self, seen):
        srv = CallerMCPServer("t")

        @srv.tool()
        def probe(text: str) -> str:
            seen["headers"] = caller_headers()
            seen["text"] = text
            return text

        return srv

    def _call_over_mcp(self, srv, meta):
        async def go():
            async with Client(srv) as c:
                return await c.call_tool("probe", {"text": "a"}, meta=meta)
        return asyncio.run(go())

    def test_valid_caller_drops_off_shape_values(self):
        self.assertEqual(valid_caller({"model": "claude-opus-5-5", "session": SID}),
                         {"model": "claude-opus-5-5", "session": SID})
        self.assertEqual(valid_caller({"model": "evil\r\nX-Injected: 1", "session": 7}), {})

    def test_stamp_round_trip_hook_to_headers(self):
        # The hook writes the stamp under the event's tool_use_id; the server finds it through the
        # same id in the request's _meta — over a real MCP client/server pair, arguments untouched.
        transcript = os.path.join(self.tmp.name, f"{SID}.jsonl")
        _write(transcript, [USER, _assistant("claude-opus-5-5")])
        self.assertTrue(caller_hook.run_hook({"session_id": SID, "transcript_path": transcript,
                                              "tool_use_id": TUID, "tool_input": {"text": "a"}}))
        seen = {}
        self._call_over_mcp(self._probe_server(seen), {TOOL_USE_META_KEY: TUID})
        self.assertEqual(seen["headers"], {"X-Cecelia-Model": "claude-opus-5-5", "X-Cecelia-Session": SID})
        self.assertEqual(seen["text"], "a")
        self.assertEqual(caller_headers(), {})  # reset after the call
        self.assertEqual(os.listdir(self.stamps), [])  # consumed

    def test_no_stamp_no_headers(self):
        seen = {}
        self._call_over_mcp(self._probe_server(seen), {TOOL_USE_META_KEY: "toolu_none"})
        self.assertEqual(seen["headers"], {})
        seen = {}
        asyncio.run(self._probe_server(seen).call_tool("probe", {"text": "a"}, Context()))
        self.assertEqual(seen["headers"], {})  # no request context at all

    def test_headers_reach_the_request(self):
        from cecelia_mcp.caller import _CALLER
        from cecelia_mcp.client import CeceliaClient
        from tests.test_client import _patch_urlopen
        token = _CALLER.set({"model": "claude-opus-5-5", "session": SID})
        try:
            with _patch_urlopen({"ok": True}) as u:
                CeceliaClient(base_url="http://x:8080")._request(
                    "POST", "/api/blackboard/create", body={"projectUid": "", "title": "t"})
        finally:
            _CALLER.reset(token)
        req = u.call_args[0][0]
        self.assertEqual(req.get_header("X-cecelia-model"), "claude-opus-5-5")
        self.assertEqual(req.get_header("X-cecelia-session"), SID)


# One image of a real `get_measure_summary(kind="motility", value_names=["B","T"])` reply, cut to one
# summary × two measures (project 4kS67f, 2026-11-07).
_MEASURE_SUMMARY = {"projectUid": "4kS67f", "images": [{
    "uid": "LUkCpP", "name": "M1a-CD8-GFP-CD20-Tom_005", "included": True, "truncated": False,
    "summaries": [{"population": "/qc", "valueName": "B", "kind": "motility", "n": 21, "measures": [
        {"name": "num_cells", "n": 21, "median": 8.0, "q25": 6.0, "q75": 10.0},
        {"name": "live.track.speed", "n": 21, "median": 3.061, "q25": 2.1, "q75": 4.167}]}]}]}


def _compact(value):
    return json.dumps(value, separators=(",", ":"), ensure_ascii=False)


class CompactOutputTest(unittest.TestCase):
    """mcp 2.x renders a dict/list return as `indent=2` text, more than doubling it: a set-wide motility
    summary went from fitting (~40k compact) to past Claude Code's MCP output cap (~90k). Every tool
    call goes through `CallerMCPServer.call_tool`, which re-serialises that text compactly."""

    def _call(self, srv, name, args=None):
        return asyncio.run(srv.call_tool(name, args or {}, Context(mcp_server=srv)))

    def test_dict_tool_text_is_compact(self):
        srv = CallerMCPServer("t")

        @srv.tool()
        def summary() -> dict:
            return _MEASURE_SUMMARY

        out = self._call(srv, "summary")
        self.assertEqual(len(out.content), 1)
        text = out.content[0].text
        self.assertNotIn("\n", text)
        self.assertEqual(text, _compact(_MEASURE_SUMMARY))
        self.assertEqual(json.loads(text), _MEASURE_SUMMARY)

    def test_size_roughly_halves(self):
        srv = CallerMCPServer("t")
        img = _MEASURE_SUMMARY["images"][0]
        big = {**_MEASURE_SUMMARY, "images": [img] * 7}   # the measured call was 7 images

        @srv.tool()
        def summary() -> dict:
            return big

        pretty = json.dumps(big, indent=2, ensure_ascii=False)
        text = self._call(srv, "summary").content[0].text
        self.assertLess(len(text), 0.5 * len(pretty))

    def test_structured_output_is_untouched(self):
        # A `-> list[dict]` tool publishes an outputSchema and wraps its structuredContent in
        # {"result": …}; that must survive as built, only the per-item text blocks change.
        srv = CallerMCPServer("t")
        rows = [{"id": "a", "tags": ["x", "y"]}, {"id": "b", "tags": []}]

        @srv.tool()
        def plots() -> list[dict]:
            return rows

        tools = {t.name: t for t in asyncio.run(srv.list_tools())}
        self.assertIsNotNone(tools["plots"].output_schema)
        out = self._call(srv, "plots")
        self.assertEqual(out.structured_content, {"result": rows})
        self.assertEqual([b.text for b in out.content], [_compact(r) for r in rows])

    def test_plain_text_is_untouched(self):
        srv = CallerMCPServer("t")
        texts = {"log": "line one\n  indented two\n", "brace": "{ not json\n  at all"}

        @srv.tool()
        def echo(key: str) -> str:
            return texts[key]

        for key, text in texts.items():
            out = self._call(srv, "echo", {"key": key})
            self.assertEqual(out.content[0].text, text)
            self.assertEqual(out.structured_content, {"result": text})

    def test_observer_tool_reply_is_compact(self):
        # The real server, a real tool: proves the observer is built on CallerMCPServer.
        from cecelia_mcp import server
        with mock.patch.object(server._client, "get_measure_summary", return_value=_MEASURE_SUMMARY):
            out = asyncio.run(server.mcp.call_tool(
                "get_measure_summary", {"project_uid": "4kS67f", "set_uid": "XcPcu8", "kind": "motility",
                                        "value_names": ["B", "T"]}))
        self.assertNotIn("\n  ", out.content[0].text)
        self.assertEqual(json.loads(out.content[0].text), _MEASURE_SUMMARY)

    def test_autonomous_server_shares_the_hook(self):
        from cecelia_mcp import autonomous_server
        self.assertIsInstance(autonomous_server.mcp, CallerMCPServer)


if __name__ == "__main__":
    unittest.main()
