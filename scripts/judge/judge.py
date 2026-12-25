"""What the judge's steps share about a `claude -p` result: its token counts, its models, and the usage limit."""
from __future__ import annotations

import pathlib
import sys

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parents[2] / "python"))
# the usage-limit reading is shared with the autonomous runs; the judge's steps reach it as `_judge.X`
from cecelia.effectiveness.claude_cli import (  # noqa: E402,F401
    USAGE_KEYS, RateLimited, failure_text, limit_exit, read_result, tokens)
from cecelia.effectiveness.claude_cli import models as _models  # noqa: E402


def usage(out: dict) -> dict:
    """One call's meter entry: its token counts (`tokens`) plus `models`, the model ids it ran on
    (what a fix's commit and PR name — docs/DEV.md → *Commits*)."""
    return {**tokens(out), "models": _models(out)}


def add_tokens(meter: dict | None, counts: dict | None) -> None:
    """Add one call's counts into `meter`, in place, and union its `models`. A caller that passes no
    meter keeps nothing. Readers that sum a meter take only its numbers."""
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
