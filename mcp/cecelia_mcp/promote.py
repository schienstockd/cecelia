"""promote_scratch: keep Python explored in scratch as a module, and prove it by a clean rerun.

The agent hands over the code it wants to keep (self-contained: not the kernel's call history, whose
names are reassigned across calls). It becomes a set-scope module in the machine's modules folder, under
the `analysis` category (docs/CUSTOM_MODULES.md → *Kept analyses*):

    <modules>/analysis/<name>.json     its form: one `run` param, namespace "analysis"
    <modules>/analysis/<name>.jl       a FIXED template that calls `run_kept_analysis` (Julia)
    <modules>/analysis/<name>_run.py   a two-line header (`cecelia.scratch.kept.kept_env`) + the code

Then it runs ONCE through the autonomous `run_task`, with that mode's rules (in GUI mode a run that would
replace an existing run is refused with a free name), and the reply carries the run's files, so the agent
compares them with what it found in scratch before reporting. Its outputs land in
`<project>/analyses/<name>/<run>/`, which an export carries; its code is recorded per run (a hash, and a
copy in the project's `moduleCode/`).

A retry under the same name rewrites the spec (read live) and `_run.py` (read on every run) in place.
The `.jl` never carries the code, so it never needs a reload: a name is refused only when a `.jl` already
there differs from the template (another module's name). docs/todo/AGENT_SCRATCH_PLAN.md, Decision 7.
"""
from __future__ import annotations

import json
import re
from pathlib import Path

from cecelia.utils.atomic_io import write_atomic

CATEGORY = "analysis"
NAME_RE = re.compile(r"^[a-z][A-Za-z0-9]{0,39}$")
RUN_RE = re.compile(r"^[A-Za-z0-9_-]{1,64}$")   # `valid_uid` on the Julia side, which refuses the rest
FILES_CAP = 200
KEPT_RUN_RECORD = "_run.json"   # written last by a run that finished (`KEPT_RUN_RECORD`, app/src/tasks/kept_analysis.jl)

_JL = '''# Kept analysis `{name}`, written by promote_scratch. A fixed template: the code is {name}_run.py,
# run by `Cecelia.run_kept_analysis` (app/src/tasks/kept_analysis.jl). Edit the Python, not this file.
struct KeptAnalysis_{name} <: Cecelia.CciaTask end

Cecelia._run_task(::KeptAnalysis_{name}, imgs::Vector{{Cecelia.CciaImage}}, params::Dict{{String,Any}};
                  on_log::Function = line -> println(line), on_progress::Function = (n, t) -> nothing,
                  on_process::Function = _ -> nothing) =
    Cecelia.run_kept_analysis("{name}", joinpath(@__DIR__, "{name}_run.py"), imgs, params;
                              on_log, on_progress, on_process)

Cecelia.register_task!("{category}.{name}", KeptAnalysis_{name}(); spec = joinpath(@__DIR__, "{name}.json"))
'''

_OWNER = "# project: "   # the header line naming the project the kept code was promoted from
_PY_HEADER = '''# Kept analysis `{name}`, written by promote_scratch. The names below are scratch's (`cc`, `pd`, `np`,
# the readers) with SCRATCH = this run's folder in <project>/analyses/{name}/<run>/ and `cc` seeing only
# the run's images, plus IMAGE_UIDS, PARAMS and RUN. cecelia/scratch/kept.py.
{owner}{project}
from cecelia.scratch.kept import kept_env
globals().update(kept_env())
# ── kept code ──
'''


class PromoteError(ValueError):
    """A promotion refused before anything ran: the message says why and what to do."""


def module_files(name: str, code: str, label: str = "", project_uid: str = "") -> dict[str, str]:
    """The three files of kept analysis `name`, by file name."""
    if not NAME_RE.match(name or ""):
        raise PromoteError(f"name {name!r}: use camelCase letters and digits, starting lower-case "
                           "(e.g. afVsOldPops), at most 40 characters")
    if not (code or "").strip():
        raise PromoteError("code is empty: pass the self-contained Python to keep")
    spec = {
        "fun_name": f"{CATEGORY}.{name}",
        "label": label.strip() or name,
        "category": CATEGORY,
        "resource_pool": "cpu",
        "scope": "set",
        "description": "A kept analysis, promoted from an agent's scratch. Writes its tables and figures "
                       f"to <project>/{_analyses_rel(name, '<run>')}.",
        "params": [{"key": "run", "label": "Run name", "type": "text", "namespace": CATEGORY,
                    "default": "run1", "required": True,
                    "description": "The output folder's name. An existing run is never replaced."}],
    }
    return {
        f"{name}.json": json.dumps(spec, indent=2) + "\n",
        f"{name}.jl": _JL.format(name=name, category=CATEGORY),
        f"{name}_run.py": _PY_HEADER.format(name=name, owner=_OWNER, project=project_uid) + code.rstrip() + "\n",
    }


def _analyses_rel(name: str, run: str) -> str:
    return f"analyses/{name}/{run}"


def module_owner(run_py: str) -> str:
    """The project a `_run.py` was promoted from (its header), "" when it names none."""
    for line in run_py.splitlines()[:8]:
        if line.startswith(_OWNER):
            return line[len(_OWNER):].strip()
    return ""


def write_module(modules_dir: Path, name: str, files: dict[str, str], project_uid: str = "") -> bool:
    """Write `files` into `<modules_dir>/analysis/`. True = the `.jl` is new (the backend must load it).
    Refuses a name whose `.jl` exists with other content (another module holds it, and a loaded `.jl`
    changes only with a server restart), and a kept analysis another project promoted: the modules
    folder is the machine's, so rewriting its code would change what that project's next run does."""
    folder = Path(modules_dir) / CATEGORY
    jl = folder / f"{name}.jl"
    new = not jl.exists()
    if not new and jl.read_text(encoding="utf-8") != files[jl.name]:
        raise PromoteError(f"{CATEGORY}.{name} is another module's name ({jl}): pick a new name")
    run_py = folder / f"{name}_run.py"
    owner = module_owner(run_py.read_text(encoding="utf-8")) if run_py.exists() else ""
    if owner and owner != project_uid:
        raise PromoteError(f"{CATEGORY}.{name} is project {owner}'s kept analysis: pick a new name")
    folder.mkdir(parents=True, exist_ok=True)
    for fname, text in files.items():
        if fname.endswith(".jl") and not new:
            continue
        with write_atomic(folder / fname) as f:   # the backend includes the .jl on reload: never half-written
            f.write(text)
    return new


def remove_module(modules_dir: Path, name: str, files: dict[str, str]) -> None:
    """Take back a module whose `.jl` failed to load, so a retry starts clean."""
    for fname in files:
        (Path(modules_dir) / CATEGORY / fname).unlink(missing_ok=True)


def run_files(out_dir: Path) -> list[str]:
    """The files a run wrote, relative to its folder (capped)."""
    if not out_dir.is_dir():
        return []
    files = sorted(p.relative_to(out_dir).as_posix() for p in out_dir.rglob("*") if p.is_file())
    return files[:FILES_CAP] + ([f"… {len(files) - FILES_CAP} more"] if len(files) > FILES_CAP else [])


def promote_analysis(client, project_uid: str, name: str, code: str, set_key: str, run: str,
                     label: str, timeout_s: int) -> dict:
    """Write, load, run once on the set `set_key` (uid or name) and wait. `client` is the
    `AutonomousClient`: every request goes through its route allow-list and project lock."""
    if not RUN_RE.match(run or ""):
        raise PromoteError(f"run {run!r}: letters, digits, - and _ only")
    files = module_files(name, code, label, project_uid)
    listing = client._request("GET", "/api/images", {"projectUid": project_uid})
    sets = {s.get("uid"): s.get("name", "") for s in listing.get("sets") or []}
    set_uid = set_key if set_key in sets else next((u for u, n in sets.items() if n == set_key), None)
    if set_uid is None:
        raise PromoteError(f"set {set_key!r}: no set with that uid or name ({', '.join(sorted(sets.values()))})")
    image_uids = [im["uid"] for im in listing.get("images") or []
                  if im.get("setUid") == set_uid and im.get("included", True)]
    if not image_uids:
        raise PromoteError(f"set {set_key!r} has no included images")

    analyses = Path(client.project_dir(project_uid)) / _analyses_rel(name, "")
    if (analyses / run).exists():   # every mode, before anything is written: a kept run is never replaced
        # `<run>_2`, `<run>_3`, …: the names `run_write_check` offers (its `free`, app/src/tasks/chain/preflight.jl)
        free = next((f"{run}_{i}" for i in range(2, 100) if not (analyses / f"{run}_{i}").exists()), None)
        partial = "" if (analyses / run / KEPT_RUN_RECORD).exists() else \
            f", but never finished (no {KEPT_RUN_RECORD}: its tables are partial),"
        raise PromoteError(f"run {run!r} of {CATEGORY}.{name} exists ({analyses / run}){partial} and is never "
                           "replaced: " + (f"use run={free!r}" if free else "pick another run name"))
    modules_dir = Path(client._request("GET", "/api/tasks/custom-modules")["dir"])
    fun = f"{CATEGORY}.{name}"
    if write_module(modules_dir, name, files, project_uid):
        res = client._request("POST", "/api/tasks/custom-modules/reload", body={})
        jl = str(modules_dir / CATEGORY / f"{name}.jl")
        failed = [f.get("error", "") for f in res.get("failed") or [] if Path(f.get("path", "")) == Path(jl)]
        if failed:
            remove_module(modules_dir, name, files)
            raise PromoteError(f"{fun} did not load: {failed[0]}")
    client.forget_definitions()   # the spec is new or rewritten: read it again

    out = client.run_task(project_uid, fun, {"run": run}, image_uids, set_uid)
    tasks = out.get("tasks") or []
    reply = {"funName": fun, "run": run, "set": sets[set_uid], "images": len(image_uids),
             "module": str(modules_dir / CATEGORY / f"{name}_run.py"), "tasks": tasks}
    ids = [t["taskId"] for t in tasks if t.get("status") != "failed"]
    if ids:
        reply.update(client.wait_tasks(ids, timeout_s))
    out_dir = analyses / run
    reply["outDir"] = str(out_dir)
    if ids and set((reply.get("states") or {}).values()) == {"done"}:
        reply["files"] = [f for f in run_files(out_dir) if f != KEPT_RUN_RECORD]
    elif ids and not reply.get("finished"):   # the wait timed out: a listing now would be partial tables
        reply["note"] = ("the run has not finished: wait_for_tasks, then read the folder — a run that "
                         f"finished has {KEPT_RUN_RECORD}")
    elif ids:   # failed, cancelled, or interrupted (the backend stopped mid-run: its folder stays)
        reply["note"] = (f"the run did not finish and its folder holds partial tables (no {KEPT_RUN_RECORD}): "
                         "tell the user before anything reads it" if out_dir.exists() else
                         "the run failed and its folder was removed") + \
            " — the observer's get_task_log has the error"
    return reply
