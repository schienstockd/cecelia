"""Weekly judge — one tool-less, schema-validated `claude -p` call.

The finding→rule mapping, the plan post-mortem and the impact tags judge through this. The call gets **no tools**, no MCP
servers, no CLAUDE.md and an empty working directory: everything it needs is inlined into the
prompt as data, so there is nothing for it to act on. `--json-schema` makes the answer a value
the caller can check, not prose.
"""
from __future__ import annotations

import json
import os
import pathlib
import subprocess
import sys
import tempfile

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parents[2] / "python"))
# the usage-limit reading is shared with the autonomous runs; judge callers keep reaching it as `judge.X`
from cecelia.effectiveness.claude_cli import (  # noqa: E402,F401
    EX_TEMPFAIL, MEASURED_MODEL, RESET_FALLBACK, USAGE_KEYS, RateLimited, failure_text, limit_exit, rate_limit, read_result,
    reset_at, resolve_claude_bin, tokens)
from cecelia.effectiveness.claude_cli import models as _models  # noqa: E402

CALL_USD = 0.75
TIMEOUT_SEC = 240


class JudgeError(RuntimeError):
    """A failed judge call. `RateLimited` is deliberately NOT one: the steps catch these and carry
    on, but nothing after a 429 can run either, so the pass fails instead of recording a week where
    nothing was judged."""


def usage(out: dict) -> dict:
    """One call's meter entry: its token counts (`tokens`) plus `models`, the model ids it ran on
    (what the record's commit and PR name — docs/DEV.md → *Commits*)."""
    return {**tokens(out), "models": _models(out)}


def add_tokens(meter: dict | None, counts: dict | None) -> None:
    """Add one call's counts into `meter`, in place, and union its `models`. A caller that passes no
    meter keeps nothing. Readers that sum a meter take only its numbers (`record.tokens_line`)."""
    if meter is None:
        return
    for k in USAGE_KEYS:
        meter[k] = meter.get(k, 0) + int((counts or {}).get(k, 0))
    used = (counts or {}).get("models") or []
    if used:
        meter["models"] = sorted(set(meter.get("models") or []) | set(used))


def unpack(result: tuple) -> tuple[dict, float, dict]:
    """(answer, cost, tokens) from a judge or agent callable. An injected one may return just
    (answer, cost); its tokens are zero."""
    answer, cost, *rest = result
    return answer, cost, (rest[0] if rest else {})


def call_judge(prompt: str, schema: dict, *, budget_usd: float = CALL_USD,
               timeout: float = TIMEOUT_SEC) -> tuple[dict, float, dict]:
    """Returns (structured answer, cost in USD, token counts). Raises `RateLimited` when the seat is
    out of quota, `JudgeError` on any other failure."""
    claude = resolve_claude_bin()
    if not claude:
        raise JudgeError("claude CLI not on PATH")
    try:
        with tempfile.TemporaryDirectory() as cwd:   # no repo, no CLAUDE.md, nothing to read
            proc = subprocess.run(
                [claude, "-p", "--model", MEASURED_MODEL, "--tools", "", "--safe-mode", "--strict-mcp-config", "--no-session-persistence",
                 "--output-format", "json", "--max-budget-usd", str(budget_usd), "--json-schema", json.dumps(schema)],
                input=prompt, cwd=cwd, env={**os.environ, "CECELIA_OBSERVER_NO_PAIR": "1"},
                capture_output=True, text=True, encoding="utf-8", timeout=timeout, check=False)
    except subprocess.TimeoutExpired as e:   # its text is the whole argv, which buries the reason
        raise JudgeError(f"judge call timed out after {timeout:.0f}s") from e
    except OSError as e:
        raise JudgeError(f"judge call failed: {e}") from e
    out = read_result(proc)
    answer = out.get("structured_output")
    if proc.returncode != 0 or out.get("is_error") or not isinstance(answer, dict):
        raise JudgeError(f"judge failed (exit {proc.returncode}): {failure_text(proc, out)}")
    return answer, float(out.get("total_cost_usd") or 0.0), usage(out)
