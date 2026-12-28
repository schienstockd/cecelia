"""GUI mode: the autonomous server inside a GUI user's own Claude Code session — the Cecelia plugin
starts it (`mcp/claude-plugin/cecelia/.claude-plugin/plugin.json`) beside the observer, so Claude can START
a task or chain it designed with the user instead of handing it over for the Run button
(docs/todo/AGENT_GUI_RUNS_PLAN.md).

`gui_mode_enabled()` is THE reader of `CECELIA_MCP_GUI` (`1` on, unset or `0` off), as `no_gui_enabled()`
is of its switch. In GUI mode the autonomous server:

- locks each call to the project OPEN in Cecelia (the most recently opened one), checked per call, so a
  switch in the app moves the lock with it;
- refuses a run that changes the user's results or what their images open on: measuring or tracking
  into a label set the user made (except track measures while its tracks have none), a new image version (denoise, AF correction), any output that already
  exists (naming a free name instead), and a run whose writes `POST /api/tasks/write-check` cannot name.
  A new segmentation (measured or not: a run Claude starts never becomes the set the images open on;
  measured, it is refused on an image whose default segmentation is unclear, `defaultUnclear`),
  measuring or tracking into a set Claude made (or one an upstream step of the same chain creates), a new image (bin, crop, register) and a new cluster /
  region / HMM name run;
- offers only the run and wait tools — gating and figures stay the observer's.

Approval is Claude Code's own per-call prompt: nothing here pre-approves a tool.
"""
from __future__ import annotations

import os

from cecelia_mcp.no_gui import no_gui_enabled

GUI_ENV = "CECELIA_MCP_GUI"


def gui_mode_enabled() -> bool:
    """True when `CECELIA_MCP_GUI=1`. Any value other than `1` / `0` / unset raises, and so does GUI mode
    together with no-GUI mode: a typo or a double switch must fail at server start, not run as the
    wrong mode."""
    v = os.environ.get(GUI_ENV, "").strip()
    if v in ("", "0"):
        return False
    if v != "1":
        raise ValueError(f"{GUI_ENV}={v!r}: expected '1' or '0'")
    if no_gui_enabled():
        raise ValueError(f"{GUI_ENV}=1 and CECELIA_MCP_NO_GUI=1 together: a session is one or the other")
    return True


def new_label_set(check: dict) -> str:
    """The label set a run would CREATE on every image, from `/api/tasks/write-check`'s answer; "" when it
    writes into a set, replaces one, or makes none. In a chain, a later step may write into it."""
    out = check.get("output") or {}
    if str(out.get("ns") or "") != "labels" or out.get("into") or check.get("replaces"):
        return ""
    return str(out.get("name") or "")


def write_refusals(fun_name: str, check: dict, made_upstream: frozenset[str] = frozenset()) -> list[str]:
    """Why a GUI-mode run is refused, from `/api/tasks/write-check`'s answer. Empty = allowed.

    Allowed: a run that only ADDS — a new label set from segmentation, measured or not (a run Claude
    starts never becomes the active set: `run_by_ai`, app/src/run_log.jl), a write into a label set
    Claude made (`aiMade`) or that an upstream step of the same chain run creates (`made_upstream`:
    `aiMade` reads the images as they are now, where that set does not exist yet), a new image (bin,
    crop, register), a new region / cluster / HMM name, and a run that says every column it writes when
    none is there yet (contacts, motifs, lens scores; track measures on any tracked set).
    Refused: what changes the user's own results or what their images open on, and a run whose writes
    the check cannot name."""
    out = check.get("output") or {}
    name = str(out.get("name") or "")
    if not name:
        return _column_refusals(fun_name, check)
    ns, into = str(out.get("ns") or ""), bool(out.get("into"))
    bad = []
    if ns == "labels" and into and not check.get("aiMade") and name not in made_upstream:
        if check.get("columns"):   # the task says all it writes (track measures): a first run only adds
            bad += _column_refusals(fun_name, check)
        else:
            # writing INTO a set (measure, tracking) rebuilds or drops its columns: only Claude's own set
            bad.append(f"{fun_name} writes into the label set {name!r}, which the user made, so it changes "
                       "their cell table — segment a set of your own first, or design it (create_chain) "
                       "and let the user run it")
    edits = check.get("trackEdits") or {}
    if edits and name not in made_upstream:
        # hand edits are the user's work, also on tracks in a set Claude made
        bad.append(f"{fun_name} would replace {sum(edits.values())} track edit(s) the user made by hand in "
                   f"{name!r} — design it (create_chain) and let the user run it")
    # an image version (ns "") becomes what the image opens on; a NEW image ("new-image": bin, crop,
    # register; or a fixed `default` not written into) leaves the source alone
    new_image = check.get("effect") == "new-image" or name == "default"
    if ns == "" and (into or not new_image):
        bad.append(f"{fun_name} writes {'into ' if into else ''}the image version {name!r}, which "
                   "changes what the user's images open on — design it (create_chain) and let the user run it")
    unclear = check.get("defaultUnclear") or []
    if unclear:
        bad.append(f"{fun_name} measures, and image(s) {', '.join(sorted(unclear))} have no default "
                   "segmentation recorded while Cecelia's pages disagree on which it is, so the run would "
                   "change what they open on — leave those images out, or ask the user to star their "
                   "default label set (Image metadata dialog) first")
    reps = check.get("replaces") or {}
    if reps:
        free, key = check.get("free"), out.get("key")
        hint = f"; use {key}={free!r} instead" if free and key else ""
        if ns == "analysis":   # a kept analysis's run is one project folder, not a per-image output
            # `finished` false = the folder has no `_run.json`: the backend stopped mid-run
            # (app/src/tasks/kept_analysis.jl), the same wording as promote.py and run_kept_analysis
            partial = "" if check.get("finished", True) else \
                ", which never finished (no _run.json): its tables are partial"
            bad.append(f"{fun_name} would replace its kept run analyses/{fun_name.split('.', 1)[-1]}/{name}"
                       f"{partial}{hint}")
        else:
            bad.append(f"{fun_name} would replace the existing {name!r} on {len(reps)} image(s) "
                       f"({', '.join(sorted(reps))}){hint}")
    return bad


def _column_refusals(fun_name: str, check: dict) -> list[str]:
    """A run checked by its columns (it names no output, or writes into a set and says all it writes there):
    allowed only when they are declared and new."""
    cols = check.get("columns") or []
    if not cols:
        return [f"{fun_name} declares no output, so what it changes cannot be checked — design it "
                "(create_chain) and let the user run it"]
    taken = check.get("columnsTaken") or {}
    if taken:
        which = sorted({c for cs in taken.values() for c in cs})
        return [f"{fun_name} would overwrite the column(s) {', '.join(which)} on {len(taken)} image(s) "
                f"({', '.join(sorted(taken))}) — use a new name if a param names the column (colName, "
                "outputName), else design it (create_chain) and let the user run it"]
    return []
