"""Claude Code PreToolUse hook: tell the Cecelia MCP servers WHICH MODEL is calling them.

Claude Code passes an MCP server neither the model nor the agent (measured 2026-10-29, re-measured
2026-12-06 on 2.1.337: the server's env has `CLAUDE_CODE_SESSION_ID` but no model, and a spawn-time value
would go stale after `/model` anyway). A PreToolUse hook does get `session_id` + `transcript_path`, and
the transcript records the exact model on every assistant message — so this hook reads it.

How the stamp reaches the server: the hook event's `tool_use_id` is the same id Claude Code sends the
server in that call's `tools/call` request as `_meta["claudecode/toolUseId"]` (measured 2026-12-06, 2.1.337).
The hook writes `{model, session}` to `<stamp_dir()>/<tool_use_id>.json`; the server (`caller.py`) reads
and deletes that file when the call arrives. The hook finishes before the call is sent, so the file is
there in time; the key is one call, so sessions, subagents and `/model` switches can't cross.

Rules, each one measured:
- NEVER print anything. `updatedInput` (how #1826 carried the stamp) makes auto mode refuse the call —
  "a hook changed this call's input after auto mode reviewed it". `permissionDecision: "allow"` would
  auto-approve every observer call and bypass the user's permission prompts.
- A SUBAGENT's call carries `agent_id`, but `transcript_path` is still the PARENT's — reading it would
  stamp the parent's model. The subagent's own transcript is `<session>/subagents/agent-<id>.jsonl`.
  When that can't be read the model is left out: unknown, never a guess.
- Fail open. Any error writes nothing and exits 0, so the call goes through unstamped.
- A stamp whose call never ran (denied, cancelled) is left behind; each hook run deletes stamps older
  than a day (`_STALE_S`), so the folder stays a handful of small files.

Standalone on purpose (stdlib only, no package imports): the plugin and Kiwi's `--settings` run it as
a script with the install's Python. `caller.py` imports `take_stamp` from here, and the repo's
commit/PR attribution hook (`.claude/hooks/claude_attribution.py`) loads it by path for
`transcript_stamp` + `caller_transcript`.
"""
from __future__ import annotations

import json
import os
import re
import stat
import sys
import tempfile
import time

TOOL_USE_META_KEY = "claudecode/toolUseId"

_TOOL_USE_RE = re.compile(r"^[A-Za-z0-9_-]{1,128}$")
_STALE_S = 24 * 3600
_TAIL_BYTES = 512 * 1024


def _stamp_in(lines) -> tuple[str, str]:
    """`(message.model, version)` of the LAST assistant message among `lines` (newest last), or
    `("", "")`. `version` is the Claude Code version that wrote the entry ("" when absent)."""
    for line in reversed(lines):
        if '"assistant"' not in line:
            continue
        try:
            entry = json.loads(line)
            msg = entry.get("message")
        except (ValueError, AttributeError):
            continue  # a partial first line from the tail read, or not an object
        if isinstance(msg, dict) and msg.get("role") == "assistant" and msg.get("model"):
            return str(msg["model"]), str(entry.get("version") or "")
    return "", ""


def transcript_stamp(path: str) -> tuple[str, str]:
    """`(model, Claude Code version)` of the newest assistant message in a transcript (JSONL)."""
    if not path or not os.path.isfile(path):
        return "", ""
    with open(path, "rb") as f:
        f.seek(0, os.SEEK_END)
        size = f.tell()
        f.seek(max(0, size - _TAIL_BYTES))
        tail = f.read().decode("utf-8", "replace").splitlines()
        stamp = _stamp_in(tail)
        if stamp[0] or size <= _TAIL_BYTES:
            return stamp
        f.seek(0)  # one assistant message bigger than the tail window: read it all
        return _stamp_in(f.read().decode("utf-8", "replace").splitlines())


def transcript_model(path: str) -> str:
    """The model of the newest assistant message in a Claude Code transcript (JSONL), or ""."""
    return transcript_stamp(path)[0]


def caller_transcript(event: dict) -> str:
    """The transcript of whoever made THIS call — the subagent's own when `agent_id` is set."""
    path = str(event.get("transcript_path") or "")
    agent = str(event.get("agent_id") or "")
    if not agent:
        return path
    if not path.endswith(".jsonl") or not all(c.isalnum() or c in "-_" for c in agent):
        return ""
    return os.path.join(path[: -len(".jsonl")], "subagents", f"agent-{agent}.jsonl")


def stamp_dir() -> str:
    """The per-user folder the hook and the server share. Both are children of the same Claude Code
    process, so they see the same temp dir; on POSIX the name carries the uid (a shared /tmp)."""
    name = "cecelia-caller" if os.name == "nt" else f"cecelia-caller-{os.getuid()}"
    return os.path.join(tempfile.gettempdir(), name)


def _own_dir(create: bool) -> str:
    """`stamp_dir()` when it is a real folder this user owns, else "" (missing, a symlink, or planted
    by another user in a shared /tmp — then nothing is written or trusted)."""
    d = stamp_dir()
    if create:
        os.makedirs(d, mode=0o700, exist_ok=True)
    try:
        st = os.lstat(d)
    except OSError:
        return ""
    if not stat.S_ISDIR(st.st_mode):
        return ""
    if os.name != "nt" and st.st_uid != os.getuid():
        return ""
    return d


def _stamp_path(d: str, tool_use_id: str) -> str:
    return os.path.join(d, f"{tool_use_id}.json") if _TOOL_USE_RE.match(tool_use_id or "") else ""


def _sweep(d: str) -> None:
    """Delete stamps older than `_STALE_S` — calls that were denied or cancelled after the hook ran."""
    cutoff = time.time() - _STALE_S
    for e in os.scandir(d):
        try:
            if e.name.endswith((".json", ".tmp")) and e.stat(follow_symlinks=False).st_mtime < cutoff:
                os.remove(e.path)
        except OSError:
            pass


def write_stamp(tool_use_id: str, stamp: dict) -> bool:
    """Write `stamp` for the call `tool_use_id` (atomically: temp file, then rename). False when the id
    is off-shape or the folder isn't ours."""
    d = _own_dir(create=True)
    path = _stamp_path(d, tool_use_id) if d else ""
    if not path:
        return False
    _sweep(d)
    tmp = f"{path}.{os.getpid()}.tmp"
    with open(tmp, "w", encoding="utf-8") as f:
        json.dump(stamp, f)
    os.replace(tmp, path)
    return True


def take_stamp(tool_use_id: str) -> dict:
    """The stamp the hook wrote for the call `tool_use_id`, deleted once read; {} when there is none.
    Never raises — the server half fails open too."""
    try:
        d = _own_dir(create=False)
        path = _stamp_path(d, tool_use_id) if d else ""
        if not path or not os.path.isfile(path):
            return {}
        with open(path, encoding="utf-8") as f:
            stamp = json.load(f)
        os.remove(path)
        return stamp if isinstance(stamp, dict) else {}
    except (OSError, ValueError):
        return {}


def caller_stamp(event: dict) -> dict:
    """`{model?, session?}` for one PreToolUse `event` — the model off the caller's own transcript."""
    stamp = {}
    model = transcript_model(caller_transcript(event))
    session = str(event.get("session_id") or "")
    if model:
        stamp["model"] = model
    if session:
        stamp["session"] = session
    return stamp


def run_hook(event: dict) -> bool:
    """Write the stamp for this call where the server will look. Never touches the call itself."""
    stamp = caller_stamp(event)
    return bool(stamp) and write_stamp(str(event.get("tool_use_id") or ""), stamp)


def main() -> None:
    try:
        run_hook(json.load(sys.stdin))
    except Exception:
        pass  # fail open: an unstamped call beats a blocked one. Nothing is printed, ever.


if __name__ == "__main__":
    main()
