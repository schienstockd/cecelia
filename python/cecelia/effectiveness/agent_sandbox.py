"""A contained `claude -p` agent: its sandbox settings, its throwaway checkout, its output stream.

Callers: the judge's verify agents (`scripts/judge/verify.py`) and the autonomous runs
(`scripts/agent_eval/run_overnight.py`). Both run the agent with `--dangerously-skip-permissions`,
so `SANDBOX_SETTINGS` is the agent's only fence.
"""
from __future__ import annotations

import dataclasses
import json
import os
import pathlib
import re
import shutil
import subprocess
import tempfile
import uuid

from cecelia.effectiveness.claude_cli import (limit_resets_at, rate_limit, server_error, synthetic_limit,
                                             with_reset)
from cecelia.effectiveness.state import scenario_vault_dir

#: The keyring's, ssh-agent's and gpg-agent's sockets (Linux): out of Bash's reach.
_RUNTIME = [p for p in ([f"/run/user/{os.getuid()}"] if hasattr(os, "getuid") else []) if os.path.isdir(p)]

#: Cecelia's config dirs hold `api-token` — with it, the agent could drive the live backend (security
#: audit F13). The installed app's, and a dev dir named in this process's env. Tests never need them:
#: `app/test/runtests.jl` makes its own temp config.
_CECELIA_CONFIG = ["~/.cecelia"] + [str(pathlib.Path(d).expanduser().resolve())
                                    for d in [os.environ.get("CECELIA_DEV_DIR", "").strip()] if d]


def permission_path(path: pathlib.Path) -> str:
    """`path` as a permission-rule path: `~/…` under home, `//…` (absolute) otherwise. A bare
    absolute path in a rule is read as relative to the project, so it never matches."""
    try:
        return "~/" + path.resolve().relative_to(pathlib.Path.home().resolve()).as_posix()
    except ValueError:
        return "/" + path.resolve().as_posix()


#: The synthetic scenarios' answer keys (docs/todo/SYNTHETIC_SCENARIOS_PLAN.md Decision 4). Resolved here,
#: at import, like `_CECELIA_CONFIG`; `permission_path` turns it into a `Read(…)` rule that matches.
_SCENARIO_VAULT = scenario_vault_dir().expanduser().resolve()

# Probed against Claude Code: the sandbox wraps Bash only (bubblewrap on Linux; needs an AppArmor profile
# for `bwrap` on Ubuntu 24.04); `permissions.deny` covers the file tools, and still holds under
# skip-permissions. CLAUDE.md still loads.
SANDBOX_SETTINGS = {
    "sandbox": {
        "enabled": True,
        "autoAllowBashIfSandboxed": True,
        "allowUnsandboxedCommands": False,
        "network": {"deniedDomains": ["*"]},  # `allowedDomains` is auto-approved under skip-permissions
        # Julia's caches only, so `julia --project=app` can precompile; the installed packages
        # (`environments`, `packages`, `registries`) stay read-only.
        "filesystem": {"denyRead": ["~/.ssh", "~/.gnupg", "~/.config/gh", "~/.claude", *_CECELIA_CONFIG,
                                    str(_SCENARIO_VAULT), *_RUNTIME],
                       "allowWrite": ["~/.julia/compiled", "~/.julia/logs", "~/.julia/scratchspaces"]},
    },
    "permissions": {
        "deny": ["Write(~/**)", "Edit(~/**)", "NotebookEdit(~/**)",
                 "Read(~/.ssh/**)", "Read(~/.gnupg/**)", "Read(~/.config/gh/**)",
                 "Read(~/.claude/**)", *(f"Read({permission_path(pathlib.Path(d).expanduser())}/**)" for d in _CECELIA_CONFIG),
                 f"Read({permission_path(_SCENARIO_VAULT)}/**)",
                 "WebFetch", "WebSearch"],
    },
}

#: Kept out of every sandboxed agent's env: tokens, and the session bus the keyring answers on.
CREDENTIAL_ENV = ("GH_TOKEN", "GITHUB_TOKEN", "GH_ENTERPRISE_TOKEN", "GITHUB_ENTERPRISE_TOKEN",
                  "DBUS_SESSION_BUS_ADDRESS")


#: The repo's pinned Node major (fnm and CI read the same file).
_NODE_VERSION_FILE = pathlib.Path(__file__).resolve().parents[3] / ".node-version"


def _node_major(version: str) -> int | None:
    m = re.match(r"v?(\d+)", version.strip())
    return int(m.group(1)) if m else None


def _fnm_dirs(env: dict[str, str]) -> list[pathlib.Path]:
    """Where fnm keeps its installs: `FNM_DIR` when set (fnm's own rule), else its default places."""
    if env.get("FNM_DIR"):
        return [pathlib.Path(env["FNM_DIR"])]
    home = pathlib.Path.home()
    data = pathlib.Path(env["XDG_DATA_HOME"]) if env.get("XDG_DATA_HOME") else home / ".local" / "share"
    return [data / "fnm", home / "Library" / "Application Support" / "fnm", home / ".fnm"]


def node_bin_dir(env: dict[str, str] | None = None, version_file: pathlib.Path | None = None) -> str | None:
    """A directory holding the repo's pinned Node major that a sandboxed agent can read, or None.

    The shell's `node` is often fnm's per-shell symlink under `/run/user/<uid>`, which the sandbox
    denies (`_RUNTIME`), so it is followed to its real installation; under systemd PATH has no fnm at
    all and the system node is too old for the frontend's vitest. Then fnm's own installs, newest first."""
    env = dict(os.environ if env is None else env)
    try:
        want = _node_major((version_file or _NODE_VERSION_FILE).read_text(encoding="utf-8"))
    except OSError:
        return None
    if want is None:
        return None
    found = shutil.which("node", path=env.get("PATH"))
    if found:
        real = pathlib.Path(found).resolve()
        # an fnm install names its version in its path (`node-versions/v24.16.0/…`): no spawn needed
        named = next((p.name for p in real.parents if p.parent.name == "node-versions"), None)
        if named is None:
            try:
                named = subprocess.run([str(real), "--version"], capture_output=True, text=True, timeout=10,
                                       check=False, encoding="utf-8").stdout
            except (OSError, subprocess.TimeoutExpired):
                named = ""
        if _node_major(named) == want:
            return str(real.parent)
    for d in _fnm_dirs(env):
        versions = sorted(((tuple(int(x) for x in re.findall(r"\d+", v.name)), v) for v in d.glob(f"node-versions/v{want}.*")),
                          reverse=True)
        for _, v in versions:
            bin_dir = v / "installation" / "bin"
            if (bin_dir / "node").is_file():
                return str(bin_dir)
    return None


def agent_env(**extra: str) -> dict[str, str]:
    """This process's env for a sandboxed agent: without `CREDENTIAL_ENV`, with `CECELIA_OBSERVER_NO_PAIR`
    (a throwaway session mustn't re-pair the owner's project), `PYTHONDONTWRITEBYTECODE` (the session's
    own hooks import `.claude/hooks/*.py`; a `__pycache__` they leave there reads as a change to what
    runs outside the sandbox, and `auto_fix.guard` drops the work), the repo's pinned Node first on
    PATH (`node_bin_dir`), plus `extra`."""
    env = {k: v for k, v in os.environ.items() if k not in CREDENTIAL_ENV}
    node = node_bin_dir(env)
    if node:
        env["PATH"] = os.pathsep.join([node, *(p for p in env.get("PATH", "").split(os.pathsep) if p and p != node)])
    return {**env, "CECELIA_OBSERVER_NO_PAIR": "1", "PYTHONDONTWRITEBYTECODE": "1", **extra}


#: Outside `~`: the `~/**` write denies above would otherwise block the agent's own checkout.
WORKTREE_ROOT = pathlib.Path(tempfile.gettempdir()) / "cecelia-eval"


def make_detached_worktree(repo: pathlib.Path, root: pathlib.Path, name: str, *,
                           ref: str = "HEAD") -> pathlib.Path:
    """A detached worktree of `repo` at `ref`, as `<root>/cecelia-eval-<name>-<uuid>`, with the
    repo's `.env` copied in."""
    root.mkdir(parents=True, exist_ok=True)
    dest = root / f"cecelia-eval-{name}-{uuid.uuid4().hex[:8]}"
    subprocess.run(["git", "worktree", "add", "--detach", str(dest), ref],
                   cwd=str(repo), check=True, capture_output=True, text=True, encoding="utf-8")
    env_src = repo / ".env"
    if env_src.is_file():
        shutil.copy(str(env_src), str(dest / ".env"))
    return dest


def remove_worktree(repo: pathlib.Path, dest: pathlib.Path) -> None:
    """Best-effort: `git worktree remove --force`, then remove anything left behind."""
    subprocess.run(["git", "worktree", "remove", "--force", str(dest)],
                   cwd=str(repo), check=False, capture_output=True, text=True, encoding="utf-8")
    if dest.exists():
        shutil.rmtree(str(dest), ignore_errors=True)


@dataclasses.dataclass
class StreamSignals:
    """What one `claude -p --output-format stream-json --verbose` run reports."""
    tool_calls: list[dict] = dataclasses.field(default_factory=list)
    cost_usd: float = 0.0
    turns: int = 0
    final_message: str = ""
    #: Every text the agent itself wrote (not its subagents), in order. `final_message` is only the last: a
    #: background command that finishes after the answer wakes the agent, and its closing note takes that place.
    texts: list[str] = dataclasses.field(default_factory=list)
    parse_errors: int = 0
    #: The CLI's message when the run ended on the account's usage limit (`claude_cli.rate_limit`):
    #: the run was cut short by quota, so what it left is not the agent's result.
    rate_limited: str | None = None
    #: The CLI's message when the run's last word is a server error (`claude_cli.server_error`), None when
    #: the agent went on after it: cut short too.
    api_error: str | None = None


def tool_uses(ev: dict) -> list[dict]:
    """One `stream-json` event's `tool_use` calls, `{tool, input}` each: for a reader of the live stream."""
    msg = ev.get("message")
    return [{"tool": c.get("name", ""), "input": c.get("input", {}) or {}}
            for c in ((msg.get("content", []) or []) if isinstance(msg, dict) else [])
            if isinstance(c, dict) and c.get("type") == "tool_use"]


def _texts(ev: dict) -> list[str]:
    msg = ev.get("message")
    if ev.get("type") != "assistant" or ev.get("parent_tool_use_id") or not isinstance(msg, dict):
        return []
    return [c["text"] for c in (msg.get("content") or [])
            if isinstance(c, dict) and c.get("type") == "text" and isinstance(c.get("text"), str)]


def parse_stream_json(stdout: str) -> StreamSignals:
    """Every `tool_use` block and text in order, plus the terminal `result` event's cost, turns, text and
    whether it was a usage-limit refusal (the CLI's `<synthetic>` limit turn when no result came), with
    the refusal's exact reset appended when the stream carried one (`with_reset`), or a server error
    (`api_error`). A malformed line is counted in `parse_errors` and skipped."""
    sig = StreamSignals()
    resets = None
    for line in stdout.splitlines():
        line = line.strip()
        if not line:
            continue
        try:
            ev = json.loads(line)
        except json.JSONDecodeError:
            sig.parse_errors += 1
            continue
        if not isinstance(ev, dict):
            continue
        sig.tool_calls += tool_uses(ev)
        sig.texts += _texts(ev)
        resets = limit_resets_at(ev) or resets
        sig.rate_limited = sig.rate_limited or synthetic_limit(ev)   # a run cut off with no result event
        if ev.get("type") == "result" or (ev.get("type") == "assistant" and not ev.get("parent_tool_use_id")):
            sig.api_error = server_error(ev)
        if ev.get("type") == "result":
            sig.cost_usd = float(ev.get("total_cost_usd") or 0.0)
            sig.turns += int(ev.get("num_turns") or 0)   # counted afresh per result event; the cost is a total
            if isinstance(ev.get("result"), str):
                sig.final_message = ev["result"]
            sig.rate_limited = rate_limit(ev)
    if sig.rate_limited:
        sig.rate_limited = with_reset(sig.rate_limited, resets)
    return sig
