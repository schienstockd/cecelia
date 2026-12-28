"""The leads run this server was started for (docs/todo/FIND_LEADS_PLAN.md).

`leads_run_id()` is THE reader of `CECELIA_LEADS_RUN`. Cecelia sets it in the MCP config of a leads run's first
turn only (`_write_observer_mcp_config(; leads_run)`, api/src/observer_api.jl). It does two things: the `compare`
tool is registered only when it is set, so no other session has the tool at all, and every call carries it, so a
comparison lands in that run's ledger without the model naming one. The server refuses a run that is over.
"""
from __future__ import annotations

import os

LEADS_RUN_ENV = "CECELIA_LEADS_RUN"


def leads_run_id() -> str:
    """The run's id, or `""` in every other session."""
    return os.environ.get(LEADS_RUN_ENV, "").strip()
