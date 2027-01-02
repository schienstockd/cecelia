"""Tests for `cecelia.effectiveness.agent_sandbox` — the containment every `claude -p` agent runs in.

The agents run with `--dangerously-skip-permissions`, so these settings are their only fence.
Run with `pixi run test-py`.
"""
import json
import os
import pathlib
import sys
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness import agent_sandbox, state
from cecelia.tests.test_park import SERVER_ERROR_ROW


def _rule_root(rule_path: str) -> pathlib.Path | None:
    """Where a path in a Claude Code permission rule points: `~/` = home, `//` = absolute. A bare
    `/x` is relative to the settings' project, so it names nothing a test can resolve: None."""
    if rule_path.startswith("~/"):
        return pathlib.Path.home() / rule_path[2:]
    if rule_path.startswith("//"):
        return pathlib.Path(rule_path[1:])
    return None


def _under(path: pathlib.Path, root: pathlib.Path | None) -> bool:
    return root is not None and path.resolve().is_relative_to(root.resolve())


def bash_read_denied(settings: dict, path: pathlib.Path) -> bool:
    """The sandbox's `denyRead` (Bash) covers `path`: an entry is `~/…` or an absolute path, and
    denies everything beneath it."""
    return any(_under(path, pathlib.Path(d).expanduser())
               for d in settings["sandbox"]["filesystem"]["denyRead"])


def read_tool_denied(settings: dict, path: pathlib.Path) -> bool:
    """A `Read(<dir>/**)` rule in `permissions.deny` covers `path` (the file tools)."""
    return any(r.startswith("Read(") and r.endswith("/**)") and _under(path, _rule_root(r[5:-4]))
               for r in settings["permissions"]["deny"])


class SandboxTest(unittest.TestCase):
    def test_bash_is_sandboxed_offline_and_home_is_write_denied(self):
        s = agent_sandbox.SANDBOX_SETTINGS
        self.assertTrue(s["sandbox"]["enabled"])
        self.assertFalse(s["sandbox"]["allowUnsandboxedCommands"])
        self.assertEqual(s["sandbox"]["network"]["deniedDomains"], ["*"])
        for rule in ("Write(~/**)", "Edit(~/**)", "Read(~/.ssh/**)", "Read(~/.claude/**)", "WebFetch"):
            self.assertIn(rule, s["permissions"]["deny"])
        # the config dir holds api-token, which drives the live backend (security audit F13)
        self.assertIn("~/.cecelia", s["sandbox"]["filesystem"]["denyRead"])
        self.assertIn("Read(~/.cecelia/**)", s["permissions"]["deny"])

    @unittest.skipIf(sys.platform == "win32", "agents run on Linux/macOS")
    def test_the_scenario_vault_is_out_of_both_reaches(self):
        # the planted answers (docs/todo/SYNTHETIC_SCENARIOS_PLAN.md Decision 4): neither a Bash `cat`
        # nor a `Read` of a key file may reach them
        key = state.scenario_vault_dir() / "s1" / "key.json"
        self.assertTrue(bash_read_denied(agent_sandbox.SANDBOX_SETTINGS, key))
        self.assertTrue(read_tool_denied(agent_sandbox.SANDBOX_SETTINGS, key))

    @unittest.skipIf(sys.platform == "win32", "agents run on Linux/macOS")
    def test_a_dev_dir_named_by_absolute_path_is_read_denied(self):
        # a dev dir given as an absolute path: a bare `Read(/abs/**)` rule is project-relative and denies nothing
        import importlib
        with tempfile.TemporaryDirectory() as d:
            try:
                with mock.patch.dict(os.environ, {"CECELIA_DEV_DIR": d}):   # DEV-DIR-OK: sets it to a temp dir, never reads it
                    fresh = importlib.reload(agent_sandbox).SANDBOX_SETTINGS
            finally:
                importlib.reload(agent_sandbox)   # back to this process's env
            token = pathlib.Path(d) / "api-token"
            self.assertTrue(bash_read_denied(fresh, token))
            self.assertTrue(read_tool_denied(fresh, token))

    def test_the_rule_reader_is_not_fooled_by_a_bare_absolute_path(self):
        # a bare absolute path in a Read rule is project-relative: it must not count as a deny
        tmp = pathlib.Path("/tmp/some-run/x")
        self.assertFalse(read_tool_denied({"permissions": {"deny": ["Read(/tmp/some-run/**)"]}}, tmp))
        self.assertTrue(read_tool_denied({"permissions": {"deny": ["Read(//tmp/some-run/**)"]}}, tmp))

    # Windows keeps its temp dir under the profile, and the Claude Code sandbox is Linux/macOS only.
    @unittest.skipIf(sys.platform == "win32", "agents run on Linux/macOS")
    def test_the_worktree_root_is_outside_home(self):
        # a `~/**` write deny would otherwise block the agent's own checkout
        self.assertFalse(agent_sandbox.WORKTREE_ROOT.resolve().is_relative_to(pathlib.Path.home().resolve()))


class StreamTest(unittest.TestCase):
    def test_tool_calls_in_order_and_the_result_event(self):
        lines = [
            {"type": "assistant", "message": {"content": [{"type": "text", "text": "hi"},
                                                          {"type": "tool_use", "name": "Read", "input": {"p": 1}}]}},
            {"type": "assistant", "message": {"content": [{"type": "tool_use", "name": "Bash", "input": None}]}},
            {"type": "result", "total_cost_usd": 0.42, "num_turns": 3, "result": "done"},
        ]
        stdout = "\n".join(json.dumps(x) for x in lines[:2]) + "\nnot json\n" + json.dumps(lines[2]) + "\n"
        sig = agent_sandbox.parse_stream_json(stdout)
        self.assertEqual(sig.tool_calls, [{"tool": "Read", "input": {"p": 1}}, {"tool": "Bash", "input": {}}])
        self.assertEqual((sig.cost_usd, sig.turns, sig.final_message, sig.parse_errors), (0.42, 3, "done", 1))
        self.assertIsNone(sig.rate_limited)

    def test_a_background_command_that_wakes_the_agent_keeps_the_answer_before_it(self):
        # event order and numbers as Claude Code 2.1 printed them for a backgrounded `sleep 8`
        text = lambda s, **kw: {"type": "assistant", "message": {"content": [{"type": "text", "text": s}]}, **kw}   # noqa: E731
        lines = [text("from a subagent", parent_tool_use_id="toolu_1"),
                 text('RESULT {"valueName": "x"}', parent_tool_use_id=None),
                 {"type": "result", "num_turns": 2, "total_cost_usd": 0.00093, "result": 'RESULT {"valueName": "x"}'},
                 {"type": "system", "subtype": "task_notification"},
                 text("noted.", parent_tool_use_id=None),
                 {"type": "result", "num_turns": 1, "total_cost_usd": 0.00108, "result": "noted."}]
        sig = agent_sandbox.parse_stream_json("\n".join(json.dumps(x) for x in lines))
        self.assertEqual(sig.texts, ['RESULT {"valueName": "x"}', "noted."])
        self.assertEqual((sig.final_message, sig.turns, sig.cost_usd), ("noted.", 3, 0.00108))

    def test_a_run_the_usage_limit_stopped_says_so(self):
        msg = "You've hit your session limit · resets 1:40am (Australia/Sydney)"
        lines = [{"type": "assistant", "message": {"content": [{"type": "tool_use", "name": "Bash", "input": {}}]}},
                 {"type": "result", "subtype": "success", "is_error": True, "total_cost_usd": 1.2, "num_turns": 7,
                  "result": msg}]
        sig = agent_sandbox.parse_stream_json("\n".join(json.dumps(x) for x in lines))
        self.assertEqual((sig.rate_limited, sig.turns, len(sig.tool_calls)), (msg, 7, 1))

    def test_a_run_cut_off_before_its_result_event_says_so(self):
        msg = "You've hit your session limit · resets 12:10am (Australia/Sydney)"
        synthetic = {"type": "assistant", "message": {"model": "<synthetic>", "content": [{"type": "text", "text": msg}]}}
        self.assertEqual(agent_sandbox.parse_stream_json(json.dumps(synthetic)).rate_limited, msg)
        # the result event, when one came, says whether it was the limit
        done = {"type": "result", "is_error": False, "result": "done"}
        prose = {"type": "assistant", "message": {"model": "claude-opus-5-5", "content": [
            {"type": "text", "text": "You've hit your session limit, the API said."}]}}
        self.assertIsNone(agent_sandbox.parse_stream_json(json.dumps(prose) + "\n" + json.dumps(done)).rate_limited)

    def test_a_run_a_server_error_cut_off_says_so_unless_the_agent_went_on(self):
        said = SERVER_ERROR_ROW["message"]["content"][0]["text"]
        streamed = {"type": "assistant", "message": SERVER_ERROR_ROW["message"]}   # without the transcript's own fields
        ended = {"type": "result", "is_error": True, "result": said}
        went_on = {"type": "assistant", "message": {"model": "claude-opus-5-5", "content": [
            {"type": "tool_use", "name": "Bash", "input": {}}]}}
        done = {"type": "result", "is_error": False, "result": "done"}
        subagents = {**streamed, "parent_tool_use_id": "toolu_1"}
        for rows, want in (([SERVER_ERROR_ROW], said), ([streamed], said), ([streamed, ended], said),
                           ([done, streamed], said), ([streamed, went_on], None), ([streamed, done], None),
                           ([went_on, subagents], None)):
            sig = agent_sandbox.parse_stream_json("\n".join(json.dumps(x) for x in rows))
            self.assertEqual((sig.api_error, sig.rate_limited), (want, None), rows)

    def test_a_refusals_exact_reset_rides_on_the_message(self):
        msg = "You've hit your weekly limit · resets Oct 30, 9am (Australia/Sydney)"
        allowed = {"type": "rate_limit_event", "rate_limit_info": {"status": "allowed", "resetsAt": 1791088200}}
        rejected = {"type": "rate_limit_event", "rate_limit_info": {"status": "rejected", "resetsAt": 1791700000,
                                                                    "rateLimitType": "seven_day"}}
        done = {"type": "result", "is_error": True, "api_error_status": 429, "result": msg}
        got = agent_sandbox.parse_stream_json("\n".join(json.dumps(x) for x in (allowed, rejected, done)))
        self.assertEqual(got.rate_limited, f"{msg}|1791700000")
        # only `allowed` events: the message as the CLI wrote it
        got = agent_sandbox.parse_stream_json("\n".join(json.dumps(x) for x in (allowed, done)))
        self.assertEqual(got.rate_limited, msg)


if __name__ == "__main__":
    unittest.main()
