"""Read an agent run's stream-json trace as a transcript: its text, each tool call + a slice of the
result (errors marked), and the final result line. Safe on a trace still being written.

    python scripts/agent_eval/trace_view.py ~/.cecelia-effectiveness/app-runs/<run>/trace.jsonl [--width 300] [--tail 40]
"""
from __future__ import annotations

import argparse
import json
import sys

from cecelia.effectiveness.claude_cli import limit_resets_at, rate_limit, synthetic_limit, with_reset


def _result_text(content) -> str:
    return content if isinstance(content, str) else " ".join(
        x.get("text", "") for x in content or [] if isinstance(x, dict))


def failed(is_error: bool, text: str) -> bool:
    """Whether a tool call failed: the MCP marked it an error, or the app refused it in an ordinary
    reply, `{"error": …}` (`set_viewer_view` naming an overlay the viewer has no row for, say: the MCP
    sets `is_error` only when the call itself broke, mcp/cecelia_mcp/caller.py)."""
    if is_error:
        return True
    try:
        body = json.loads(text)
    except (TypeError, json.JSONDecodeError):
        return False
    return isinstance(body, dict) and bool(body.get("error"))


def events(path: str) -> list[dict]:
    """The trace at `path` in order: `events_from_lines` on its lines."""
    with open(path, encoding="utf-8", errors="replace") as f:
        return events_from_lines(f.readlines())


def events_from_lines(raws: list[str]) -> list[dict]:
    """Stream-json lines (a whole trace, or one turn's slice of it) in order, one dict per item: `init` {model, sessionId, tools, mcp}, `text` {text,
    rateLimited when it is the CLI's `<synthetic>` limit turn}, `call` {id, name, input}, `result` {id,
    text, isError, images: [base64 PNG]}, `final` {subtype, cost, turns, text, rateLimited (the CLI's message when the run ended on the usage limit, else
    None)}. A `rateLimited` message carries the stream's exact reset as `|<epoch>` when a refusal
    before it gave one (`claude_cli.with_reset`). Tool names lose their `mcp__<server>__` prefix."""
    out, resets = [], None
    for raw in raws:
        try:
            ev = json.loads(raw)
        except json.JSONDecodeError:
            continue
        if not isinstance(ev, dict):
            continue
        resets = limit_resets_at(ev) or resets
        if ev.get("type") == "system" and ev.get("subtype") == "init":
            out.append({"kind": "init", "model": ev.get("model"), "sessionId": ev.get("session_id"),
                        "tools": len(ev.get("tools") or []),
                        "mcp": [(s.get("name"), s.get("status")) for s in ev.get("mcp_servers") or []]})
        for b in (ev.get("message") or {}).get("content") or []:
            if not isinstance(b, dict):
                continue
            if b.get("type") == "text":
                out.append({"kind": "text", "text": b["text"], **({"rateLimited": with_reset(cut, resets)} if (cut := synthetic_limit(ev)) else {})})
            elif b.get("type") == "tool_use":
                out.append({"kind": "call", "id": b.get("id"), "name": b.get("name", "?").split("__")[-1],
                            "input": b.get("input") or {}})
            elif b.get("type") == "tool_result":
                c = b.get("content")
                images = [x["source"]["data"] for x in c if isinstance(x, dict) and x.get("type") == "image"
                          and (x.get("source") or {}).get("data")] if isinstance(c, list) else []
                out.append({"kind": "result", "id": b.get("tool_use_id"), "text": _result_text(c),
                            "isError": bool(b.get("is_error")), "images": images})
        if ev.get("type") == "result":
            out.append({"kind": "final", "subtype": ev.get("subtype"), "cost": ev.get("total_cost_usd"),
                        "turns": ev.get("num_turns"), "text": ev.get("result") or "",
                        "rateLimited": with_reset(cut, resets) if (cut := rate_limit(ev)) else None})
    return out


def lines(path: str, width: int) -> list[str]:
    out = []
    for e in events(path):
        if e["kind"] == "init":
            out.append(f"INIT model={e['model']} tools={e['tools']} mcp={e['mcp']}")
        elif e["kind"] == "text":
            out.append(("RATE-LIMITED " if e.get("rateLimited") else "TEXT ") + e["text"][: width * 3])
        elif e["kind"] == "call":
            out.append(f"CALL {e['name']} {json.dumps(e['input'])[:width]}")
        elif e["kind"] == "result":
            out.append(f"  {'ERR ' if failed(e['isError'], e['text']) else ''}→ {e['text'][:width]}")
        elif e["kind"] == "final":
            limited = " RATE-LIMITED" if e["rateLimited"] else ""
            out.append(f"RESULT {e['subtype']}{limited} cost=${e['cost']} turns={e['turns']}\n{e['text']}")
    return out


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("trace")
    ap.add_argument("--width", type=int, default=300)
    ap.add_argument("--tail", type=int, default=0)
    a = ap.parse_args(argv)
    out = lines(a.trace, a.width)
    print("\n".join(out[-a.tail:] if a.tail else out))
    return 0


if __name__ == "__main__":
    sys.exit(main())
