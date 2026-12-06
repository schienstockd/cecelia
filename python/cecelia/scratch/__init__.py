"""The agent's scratch kernel: Python with state, run against one project (docs/todo/AGENT_SCRATCH_PLAN.md).

- `kernel`   the child process: one JSON request per stdin line, one JSON reply per stdout line, a
             persistent namespace preset by `cecelia.cecelia_client.scratch_env`.
- `tripwire` what a call wrote outside the session's scratch folder: an audit hook for the kernel's
             own Python-level writes, and an mtime walk of the project for anything else.

Started and supervised by the cecelia-autonomous MCP server (`cecelia_mcp.scratch`), never by the app.
"""
