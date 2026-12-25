"""Tests for `scripts/peer_audit/run.py` — `pixi run peer-audit` (docs/ai-assist/EXTERNAL_AUDITS.md →
How a Probe is run).

Nothing here starts an agent: the snapshot is taken of a throwaway git repo, and the command is only built.
"""
from __future__ import annotations

import contextlib
import importlib.util
import io
import pathlib
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

_REPO = pathlib.Path(__file__).resolve().parents[3]


def _load():
    spec = importlib.util.spec_from_file_location("peer_audit_run", _REPO / "scripts" / "peer_audit" / "run.py")
    mod = importlib.util.module_from_spec(spec)
    sys.modules["peer_audit_run"] = mod
    spec.loader.exec_module(mod)
    return mod


run = _load()


def _git(cwd, *args):
    subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@t", *args], cwd=cwd, check=True,
                   capture_output=True)


class SnapshotTests(unittest.TestCase):
    def test_snapshot_drops_claude_md_and_dot_claude_keeps_the_rest(self):
        with tempfile.TemporaryDirectory() as src, tempfile.TemporaryDirectory() as dest:
            s = pathlib.Path(src)
            for rel in ["CLAUDE.md", "app/CLAUDE.md", ".claude/hooks/h.py", "app/src/x.jl", "README.md"]:
                (s / rel).parent.mkdir(parents=True, exist_ok=True)
                (s / rel).write_text("x", encoding="utf-8")
            _git(src, "init", "-q")
            _git(src, "add", ".")
            _git(src, "commit", "-qm", "c")
            (s / "uncommitted.txt").write_text("x", encoding="utf-8")   # a worktree's edits never reach it
            out = run.snapshot(pathlib.Path(dest), ref="HEAD", repo=s)
            files = sorted(p.relative_to(out).as_posix() for p in out.rglob("*") if p.is_file())
            self.assertEqual(files, ["README.md", "app/src/x.jl"])


class PromptAndCommandTests(unittest.TestCase):
    def test_brief_fills_every_placeholder(self):
        p = run.render_brief("Tool T (github.com/x/t)", pathlib.Path("/tmp/t"), "How is Q answered?")
        self.assertIn(f"PEER X (the other tool): Tool T (github.com/x/t). Its source is at {pathlib.Path('/tmp/t')}.", p)
        self.assertIn("Narrow question: How is Q answered?", p)
        self.assertNotIn("{", p)
        self.assertIn("5. One question worth sending to PEER X's author", p)

    def test_command_is_read_only_sandboxed_and_on_the_cli_default_model(self):
        cmd = run.build_command("claude", pathlib.Path("/tmp/t"), 6.0)
        self.assertNotIn("--model", cmd)
        self.assertEqual(cmd[cmd.index("--tools") + 1], "Read,Grep,Glob,Bash")
        self.assertEqual(cmd[cmd.index("--add-dir") + 1], str(pathlib.Path("/tmp/t")))  # native separators on Windows
        for flag in ("--settings", "--strict-mcp-config", "--no-session-persistence"):
            self.assertIn(flag, cmd)
        self.assertEqual(run.build_command("claude", pathlib.Path("/tmp/t"), 6.0, "opus")[-2:], ["--model", "opus"])

    def test_the_audit_cannot_leave_a_command_in_the_background(self):
        # `run.main` drops every inherited CLAUDE_CODE_* name, so the setting has to go in after that
        done = subprocess.CompletedProcess([], 0, '{"result": "ok"}', "")
        with tempfile.TemporaryDirectory() as ext, contextlib.redirect_stdout(io.StringIO()), \
             mock.patch.object(run, "resolve_claude_bin", return_value="claude"), \
             mock.patch.object(run, "snapshot", return_value=pathlib.Path(ext)), \
             mock.patch.object(run, "run_tree", return_value=done) as spawn:
            self.assertEqual(run.main(["--ext-path", ext, "--ext-desc", "T", "--mechanism", "Q"]), 0)
        self.assertEqual(spawn.call_args.kwargs["env"]["CLAUDE_CODE_DISABLE_BACKGROUND_TASKS"], "1")


if __name__ == "__main__":
    unittest.main()
