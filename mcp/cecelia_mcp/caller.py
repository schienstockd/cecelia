"""Which model + Claude Code session is making the current MCP call — the server half of `caller_hook.py`.

The hook writes `{model, session}` to a stamp file keyed by the call's `tool_use_id`; Claude Code sends
the same id in the `tools/call` request as `_meta["claudecode/toolUseId"]`. `CallerMCPServer.call_tool`
reads (and deletes) that stamp, holds it in a ContextVar for the length of the call, and
`client.http_json` sends it as `X-Cecelia-Model` / `X-Cecelia-Session`. The API puts them in
`author_stamp()`. The tool's arguments are never touched: rewriting them (`updatedInput`, #1826) made
auto mode refuse the call.

Values are checked here AND on the API side: they come from a file on disk, travel in a header, and
end up in project JSON. Anything off-shape is dropped — an unknown model is recorded as absent.

Both servers' tool calls pass through `CallerMCPServer.call_tool`, so it is also where every tool's text
reply is made compact JSON (`compact_json_text`): mcp 2.x pretty-prints a returned dict/list with
`indent=2`, which more than doubles it and pushed set-wide summaries past Claude Code's MCP output cap.
"""
from __future__ import annotations

import contextvars
import json
import re
from typing import Any

from mcp.server.mcpserver import MCPServer
from mcp.types import CallToolResult, TextContent

from cecelia_mcp.caller_hook import TOOL_USE_META_KEY, take_stamp

MODEL_HEADER = "X-Cecelia-Model"
SESSION_HEADER = "X-Cecelia-Session"

_MODEL_RE = re.compile(r"^[A-Za-z0-9._:\[\]-]{1,100}$")
_SESSION_RE = re.compile(r"^[A-Za-z0-9-]{1,64}$")

_CALLER: contextvars.ContextVar[dict[str, str]] = contextvars.ContextVar("cecelia_caller", default={})


def valid_caller(stamp: dict[str, Any]) -> dict[str, str]:
    """`{model?, session?}` — the valid values of a stamp only."""
    model = stamp.get("model")
    session = stamp.get("session")
    caller = {}
    if isinstance(model, str) and _MODEL_RE.match(model):
        caller["model"] = model
    if isinstance(session, str) and _SESSION_RE.match(session):
        caller["session"] = session
    return caller


def tool_use_id(context) -> str:
    """Claude Code's id for the call in progress (`_meta["claudecode/toolUseId"]`), or ""."""
    try:
        meta = context.request_context.meta
    except Exception:  # no context, or one built outside a request (tests, direct calls)
        return ""
    value = meta.get(TOOL_USE_META_KEY) if isinstance(meta, dict) else None
    return value if isinstance(value, str) else ""


def call_caller(context) -> dict[str, str]:
    """The caller of the call in progress, from the hook's stamp; {} when there is none."""
    tid = tool_use_id(context)
    return valid_caller(take_stamp(tid)) if tid else {}


def caller_headers() -> dict[str, str]:
    """The headers for the call in progress — empty outside a call, or when the hook isn't installed."""
    c = _CALLER.get()
    out = {}
    if "model" in c:
        out[MODEL_HEADER] = c["model"]
    if "session" in c:
        out[SESSION_HEADER] = c["session"]
    return out


def compact_json_text(result):
    """`result` with each text block that holds a JSON object/array re-serialised without whitespace.

    mcp 2.x renders a tool's dict/list return as `to_json(..., indent=2)` text (`func_metadata.
    _convert_to_content`); the model reads that text, so the indentation is pure cost. Re-serialising
    the text (not `structured_content`) leaves the published `outputSchema` and its validated
    `structuredContent` exactly as the library built them. Plain-text replies are untouched; a text
    reply that is itself JSON is compacted too — the same value either way.
    """
    if not isinstance(result, CallToolResult) or result.is_error:
        return result
    content = []
    for block in result.content:
        if isinstance(block, TextContent) and block.text[:1] in ("{", "[") and "\n" in block.text:
            try:
                value = json.loads(block.text)
            except ValueError:
                pass
            else:
                block = block.model_copy(update={
                    "text": json.dumps(value, separators=(",", ":"), ensure_ascii=False)})
        content.append(block)
    return result.model_copy(update={"content": content})


class CallerMCPServer(MCPServer):
    """`MCPServer` that picks up the caller stamp of every tool call, and compacts every JSON text reply
    (`compact_json_text`). Sync tools run in a worker thread (`anyio.to_thread.run_sync`), which copies
    the context — so the ContextVar set here reaches them."""

    async def call_tool(self, name, arguments, context=None):
        token = _CALLER.set(call_caller(context))
        try:
            return compact_json_text(await super().call_tool(name, arguments, context))
        finally:
            _CALLER.reset(token)
