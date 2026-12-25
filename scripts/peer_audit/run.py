"""Peer comparison: one sandboxed `claude -p` compares another tool with Cecelia on one mechanism
(docs/ai-assist/EXTERNAL_AUDITS.md → *How a Probe is run*). Clean room: the agent reads a
`git archive` of `origin/main` in a temp dir with every `CLAUDE.md` and `.claude/` removed, so it
judges both tools on the brief alone, not by Cecelia's rules. Never a worktree of yours.

    pixi run peer-audit --ext-path DIR --ext-desc "<name, one line, url>" --mechanism "<question>"
                        [--out FILE] [--budget-usd 6] [--model M] [--dry-run]

Read-only tools, `agent_sandbox.SANDBOX_SETTINGS`, no MCP servers, no session persisted. Prints the
seven-section answer (`brief.md`) and its cost; `--out` also writes it. About $0.60–0.80 a run.
"""
from __future__ import annotations

import argparse
import json
import pathlib
import shutil
import subprocess
import sys
import tempfile

from cecelia.effectiveness import agent_sandbox
from cecelia.effectiveness.claude_cli import (
    LAST_MESSAGE_ENV, RateLimited, failure_text, limit_exit, read_result, resolve_claude_bin)
from cecelia.effectiveness.proc_tree import run_tree

HERE = pathlib.Path(__file__).resolve().parent
REPO = HERE.parents[1]

TOOLS = "Read,Grep,Glob,Bash"
TIMEOUT_SEC = 1800


def render_brief(ext_desc: str, ext_path: pathlib.Path, mechanism: str) -> str:
    return (HERE / "brief.md").read_text(encoding="utf-8").format(
        ext_desc=ext_desc, ext_path=ext_path, mechanism=mechanism)


def snapshot(dest: pathlib.Path, ref: str = "origin/main", repo: pathlib.Path = REPO) -> pathlib.Path:
    """`ref` extracted into `dest`, without `CLAUDE.md` files or `.claude/`: Cecelia's rules stay out.
    An archive, not `agent_sandbox.make_detached_worktree`: no `.git` (no history or other branches to
    wander into), no `.env`, and nothing registered in the shared repo."""
    archive = subprocess.run(["git", "archive", ref], cwd=str(repo), check=True, capture_output=True)
    subprocess.run(["tar", "-x", "-C", str(dest)], input=archive.stdout, check=True)
    for p in list(dest.rglob("CLAUDE.md")) + [d for d in dest.rglob(".claude") if d.is_dir()]:
        shutil.rmtree(p) if p.is_dir() else p.unlink()
    return dest


def build_command(claude: str, ext_path: pathlib.Path, budget_usd: float, model: str | None = None) -> list[str]:
    """The CLI's default model unless `model` is given: the trial that set this procedure up ran on it."""
    cmd = [claude, "-p", "--dangerously-skip-permissions",
           "--settings", json.dumps(agent_sandbox.SANDBOX_SETTINGS), "--tools", TOOLS,
           "--add-dir", str(ext_path), "--strict-mcp-config", "--no-session-persistence",
           "--output-format", "json", "--max-budget-usd", str(budget_usd)]
    return cmd + (["--model", model] if model else [])


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--ext-path", required=True, help="a local clone of the other tool")
    ap.add_argument("--ext-desc", required=True, help="what it is, in one line, with its URL")
    ap.add_argument("--mechanism", required=True, help="the one narrow question both tools answer")
    ap.add_argument("--ref", default="origin/main")
    ap.add_argument("--out", default=None)
    ap.add_argument("--budget-usd", type=float, default=6.0)
    ap.add_argument("--model", default=None, help="default: the CLI's own")
    ap.add_argument("--dry-run", action="store_true", help="print the prompt, spawn nothing")
    a = ap.parse_args(argv)
    ext = pathlib.Path(a.ext_path).resolve()
    if not ext.is_dir():
        raise SystemExit(f"--ext-path {ext} is not a directory")
    prompt = render_brief(a.ext_desc, ext, a.mechanism)
    if a.dry_run:
        print(prompt)
        return 0
    claude = resolve_claude_bin()
    if not claude:
        raise SystemExit("claude CLI not on PATH")
    env = agent_sandbox.agent_env()
    for k in [k for k in env if k.startswith("CLAUDE_CODE_") or k in ("CLAUDECODE", "CLAUDE_PID")]:
        env.pop(k)                                           # a fresh session, not a child of this one
    agent_sandbox.WORKTREE_ROOT.mkdir(parents=True, exist_ok=True)
    tmp = pathlib.Path(tempfile.mkdtemp(prefix="peer-audit-", dir=agent_sandbox.WORKTREE_ROOT))
    try:
        proc = run_tree(build_command(claude, ext, a.budget_usd, a.model), input=prompt,
                        cwd=str(snapshot(tmp, a.ref)), env={**env, **LAST_MESSAGE_ENV},
                        text=True, encoding="utf-8", timeout=TIMEOUT_SEC)
    finally:
        shutil.rmtree(tmp, ignore_errors=True)
    try:
        out = read_result(proc)
    except RateLimited as e:
        return limit_exit("peer-audit", e)
    answer = out.get("result") if isinstance(out.get("result"), str) else ""
    if proc.returncode != 0 or out.get("is_error") or not answer:
        print(f"peer audit failed (exit {proc.returncode}): {failure_text(proc, out)}", file=sys.stderr)
        return 1
    if a.out:
        pathlib.Path(a.out).write_text(answer + "\n", encoding="utf-8")
    print(answer)
    print(f"\ncost ${float(out.get('total_cost_usd') or 0):.2f}", file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(main())
