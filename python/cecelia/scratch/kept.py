"""The setup a kept analysis's `_run.py` starts with: the names its code had in scratch.

`promote_scratch` (mcp/cecelia_mcp/promote.py) writes the agent's code as `<name>_run.py` below a two-line
header that calls `kept_env()`. The Julia side (`run_kept_analysis`, app/src/tasks/kept_analysis.jl) runs
it through `run_py`, so the params file carries the project, the set's images and the run's output
folder. The names come from `scratch_env`, the ONE setup scratch uses too, so code that ran in scratch
runs here unchanged — with `SCRATCH` now the run's own folder in `<project>/analyses/`.
"""
from __future__ import annotations

import os
from pathlib import Path

from cecelia.utils import script_utils


def kept_env(params: dict | None = None) -> dict:
    """`scratch_env(projectUid, outDir)`, its `cc` cut to the run's images, plus `IMAGE_UIDS` (the run's images, in the order given),
    `PARAMS` (the run's other params) and `RUN` (its name). `os.chdir`s into the output folder, as the
    scratch kernel does, so a bare relative path lands there too."""
    from cecelia.cecelia_client import scratch_env
    os.environ.setdefault("MPLBACKEND", "Agg")   # headless, as in the scratch kernel
    p = params if params is not None else script_utils.script_params()
    if p is None:
        raise SystemExit("[ERROR] no params file (--params missing or not found)")
    out = Path(p["outDir"])
    env = scratch_env(p["projectUid"], out)
    os.chdir(out)
    uids = list(p.get("imageUids") or [])
    env["cc"].keep_only(uids)   # code that loops `cc.images` or `cc.set_images(...)` reads the run's images
    env.update({"IMAGE_UIDS": uids, "PARAMS": dict(p.get("params") or {}),
                "RUN": str(p.get("run") or "")})
    return env
