"""Cecelia MCP observer server.

Exposes the running Cecelia project to Claude over stdio: project state, images, task logs, QC, and
the lab log — plus a small set of additive writes (lab-log append, notebooks, a chain TEMPLATE, an
Analysis board, one proposed gate).
No destructive mutation is possible; the enforced allow-list lives in
``cecelia_mcp.client.ALLOWED_ROUTES``.

Note the split that shapes this server: Claude can DESIGN work but never START it. ``create_chain``
authors a pipeline the user then runs from the Chains page; there is no run/submit tool, because
launching is a WebSocket message and this server speaks only HTTP.

The server also carries its own briefing — ``cecelia_mcp.guidance``. ``SERVER_INSTRUCTIONS`` goes out
with the ``initialize`` response (so a session knows to resolve the project and pull the briefing
first) and ``BRIEFING_GUIDANCE`` rides back with ``get_session_briefing``. That is what makes "check
my current project in cecelia" a sufficient prompt; **a tool added here must be named there**, or the
assistant never offers it (``mcp/tests/test_server.py`` fails if it isn't).

Run:   pixi run mcp          (or:  PYTHONPATH=mcp:python python -m cecelia_mcp.server)
Talks to the Julia API at $CECELIA_API_URL (default: this user's port slot, `loopback.default_base_url`),
so `pixi run dev` must be running. See mcp/README.md for wiring this into Claude Code.

This is Phase 1 of the arc in docs/ai-assist/OBSERVER.md. Phase 2 (write tools: submit_task,
adjust_params, acknowledge_flag) is deliberately NOT wired here.
"""
from __future__ import annotations

import base64
import functools
import json
import os
import time

from mcp.server.mcpserver import Image
from mcp.server.mcpserver.exceptions import ToolError

from cecelia.utils import loopback
from cecelia_mcp.caller import CallerMCPServer
from cecelia_mcp.agent_text import repair_escaped_newlines, repair_lines
from cecelia_mcp.client import ApiError, CeceliaClient
from cecelia_mcp.discovery import discovery_enabled
from cecelia_mcp.gating_views import register_gating_tools, with_doc
from cecelia_mcp.figure_tools import register_figure_tools
from cecelia_mcp.guidance import BRIEFING_GUIDANCE, SERVER_INSTRUCTIONS
from cecelia_mcp import issue_report
from cecelia_mcp.issue_report import failure_text
from cecelia_mcp.landscape_slim import filter_landscape_tiles, slim_landscape_for_mcp
from cecelia_mcp.leads_run import leads_run_id
from cecelia_mcp.no_gui import no_gui_enabled
from cecelia_mcp.tool_kinds import annotations_for
from cecelia_mcp.monitor import SessionMonitor
from cecelia_mcp.wsclient import api_url_to_ws, start_listener

# Lab-log author tag for observer-written entries. Matches the frontend's authorKind() 'claude'.
CLAUDE_AUTHOR = "Claude"

# The CLOSED set of author tags the observer may write under. A lab-log tag is a provenance claim —
# "who says so" — so it stays an enum here rather than becoming a free-text author field: [Claude] is
# the assistant's own reasoning, [LabArchives] is content sourced from the ELN. The tag itself is
# still injected server-side (append_lab_log!), so neither is forgeable from the prompt.
LAB_LOG_SOURCES = {"claude": CLAUDE_AUTHOR, "labarchives": "LabArchives"}

_API_URL = loopback.default_base_url()
_client = CeceliaClient(base_url=_API_URL)
_monitor = SessionMonitor()
# `instructions` reaches the client in the `initialize` response and lands in its system prompt, which
# is what makes "check my project in cecelia" enough on its own — the assistant knows to resolve the
# project and pull the briefing without the user pasting a prompt. Kept short on purpose; the long
# form is delivered by get_session_briefing. See cecelia_mcp/guidance.py for the split and its budget.
mcp = CallerMCPServer("cecelia-observer", instructions=SERVER_INSTRUCTIONS)


# ── Discovery toggle (TASK_DISCOVERY_PLAN Decision 9) ────────────────────────────────────────────
# `CECELIA_MCP_DISCOVERY=off` runs the agent WITHOUT the discovery information, so a guide run can
# measure what it changes. For QC that means the `seg.*` findings (segmentation results that point
# back to Cleanup) are dropped from everything this server returns. Read per call, not at import.
def _discovery_on() -> bool:
    return discovery_enabled()


_DISCOVERY_QC_PREFIX = "seg."


def _strip_discovery_qc(qc):
    """An image payload's `qc` (`{"fun/valueName": {findings: [...], ...}}`) with the `seg.*`
    findings removed when discovery is off; unchanged (same object) when it is on."""
    if _discovery_on() or not isinstance(qc, dict):
        return qc
    out = {}
    for key, doc in qc.items():
        if isinstance(doc, dict) and isinstance(doc.get("findings"), list):
            doc = {**doc, "findings": [f for f in doc["findings"]
                                       if not str((f or {}).get("code", "")).startswith(_DISCOVERY_QC_PREFIX)]}
        out[key] = doc
    return out


def _strip_discovery_image(img):
    """An image payload with its `qc` passed through `_strip_discovery_qc` and its `cleanupFacts`
    (per-channel zero / clipped %, per-run drift — CLEANUP_FACTS_PLAN D7) dropped."""
    if _discovery_on() or not isinstance(img, dict):
        return img
    out = {k: v for k, v in img.items() if k != "cleanupFacts"}
    if "qc" in out:
        out["qc"] = _strip_discovery_qc(out["qc"])
    return out


def _strip_discovery_log(text: str) -> str:
    """A task log without the `[QC] seg.…` lines the segmenters write (`bank_segment_qc!`)."""
    if _discovery_on() or not text:
        return text
    return "\n".join(l for l in text.split("\n")
                     if not l.lstrip().startswith("[QC] " + _DISCOVERY_QC_PREFIX))


_DISCOVERY_DOC = (" Each task also carries `purpose` (what it is for) and `useWhen` / `notWhen`"
                  " (properties of the method that decide whether it is the right step at all) — read"
                  " them before tuning a parameter.")


def _fill_discovery_slot(fn) -> None:
    """Fill a tool docstring's `{discovery}` slot — empty in the `--discovery off` arm, so the tool text
    does not describe fields that arm never receives."""
    if fn.__doc__ and "{discovery}" in fn.__doc__:
        fn.__doc__ = fn.__doc__.replace("{discovery}", _DISCOVERY_DOC if discovery_enabled() else "")


def _tool(fn):
    """`@mcp.tool()`, with every failure passed to the model as `ToolError`.

    mcp 2.x shows the model only `Error executing tool <name>` for any other exception, which would
    hide the client's messages written for it ("cannot reach Cecelia API … Is `pixi run dev`
    running?", the API's own `{error: …}`, a disallowed route). A server error or a crash also says
    to call report_issue (`issue_report.failure_text`): that is where a session decides whether to
    work around Cecelia.
    """
    _fill_discovery_slot(fn)
    @functools.wraps(fn)
    def wrapped(*args, **kwargs):
        try:
            return fn(*args, **kwargs)
        except ToolError:
            raise
        except Exception as e:
            raise ToolError(failure_text(e)) from e
    # Its kind (tools.json) as MCP's read-only / destructive hints — and a tool missing there fails here.
    return mcp.tool(annotations=annotations_for(fn.__name__))(wrapped)


def _tool_if(enabled: bool):
    """`@_tool`, registered only when `enabled`. For a tool an experiment arm must not see at all — not
    see fail (the `--discovery off` guide-run arm; TASK_DISCOVERY_PLAN Decision 9)."""
    return _tool if enabled else (lambda fn: fn)


# A tool that reads or drives the GUI (the viewer, a mounted plot, a capture, the push pairing): not
# registered in no-GUI mode, where there is no GUI for it to reach (no_gui.py).
_gui_tool = _tool_if(not no_gui_enabled())

# The one tool of a leads run's first turn (leads_run.py): registered in no other session.
_leads_tool = _tool_if(bool(leads_run_id()))


def _noting_repairs(out, repaired: list[str]):
    """Say on the reply which text arguments arrived with literal `\\n` and were stored with real
    newlines (`agent_text.py`) — the write still happened; this only tells the model why its text
    differs from what it sent."""
    if repaired and isinstance(out, dict):
        out = {**out, "repairedEscapedNewlines": repaired}
    return out


@_tool
def list_projects() -> list:
    """Every Cecelia project on this machine, MOST-RECENTLY-OPENED FIRST — so for "my project" / "my
    current project" with no id given, the first entry is the one the user is working in. Name it back
    to them instead of asking for a uid (they mostly do not know it; it is in the app's title bar).

    `lastOpenedAt` is stamped when a project is OPENED in Cecelia, so the order tracks what the user
    has actually been looking at — not when the data was created. Two caveats worth stating out loud
    rather than guessing past: a project the user opened in a different install/projects dir is not
    here, and if they switch projects in the app mid-session this order goes stale. If the top entry
    is not the obvious match for what they asked about, say what you found and let them pick."""
    return [
        {"uid": p.get("uid"), "name": p.get("name"),
         "lastOpenedAt": p.get("lastOpenedAt"), "createdAt": p.get("createdAt")}
        for p in _client.get_projects().get("projects", [])
    ]


@_tool
def find_object(query: str, limit: int = 50) -> dict:
    """WHICH PROJECT a uid belongs to — call this the moment the user quotes an id you have no project
    for ("what happened to image p6t4mC?", a uid in a note, a filename, a lab-log line). Every other
    tool here needs a `project_uid`; a uid on its own does not carry one, so without this the only way
    to find it was list_images over every project until one matched. One call instead.

    `query` is a uid OR a name fragment:
      - a UID matches EXACTLY (case-sensitive) — image, set or project alike;
      - if nothing matches, it falls back to a case-insensitive substring search over image, set and
        project NAMES, so "shows me the mertk one" is answerable too.

    Returns {query, matchedBy: "uid"|"name", count, truncated, matches: [...]}, each match {kind:
    "image"|"set"|"project", uid, name, projectUid, projectName, + setUid/setName/status/included for
    an image, imageCount for a set}. Take `projectUid` from the match and carry on with the normal
    tools (get_image_info, get_session_briefing, …).

    `count: 0` means it is in NO project on this machine — say that rather than guessing at a
    near-match; a uid the user pasted from elsewhere may belong to another install or projects dir.
    Names are not unique, so a name search can return several matches across projects — offer them,
    don't pick. `truncated: true` means more matched than `limit`: narrow the query rather than
    presenting the list as complete."""
    return _client.find_object(query, limit)


@_tool
def get_project_info(project_uid: str) -> dict:
    """Project summary: name, kind, image count, its sets, a per-status breakdown, and `excludedCount`
    — how many images are EXCLUDED (included:false). An excluded image is a silent member: it still
    sits in the set as "done", so anything counting "images in the set" (cohort denominators, figures)
    is over by that many. If excludedCount > 0, check list_images/get_image_notes for which and why."""
    data = _client.list_images(project_uid)
    statuses: dict[str, int] = {}
    excluded = 0
    for img in data.get("images", []):
        s = img.get("status", "?")
        statuses[s] = statuses.get(s, 0) + 1
        if img.get("included") is False:
            excluded += 1
    return {
        "projectUid": project_uid,
        "name": data.get("name"),
        "imageCount": data.get("count"),
        "sets": data.get("sets"),
        "statusBreakdown": statuses,
        "excludedCount": excluded,
    }


@_tool
def list_images(project_uid: str) -> list:
    """Every image in the project: uid, name, processing status, which set it belongs to, `attr` (its
    attribute ASSIGNMENT, e.g. `{"Mouse": "3", "Location": "b"}`), and `included` — false means
    EXCLUDED from analysis (a silent member; downstream/cohort counts should drop it). An excluded
    image that is still "done" is intentional but easy to miss — get_image_notes says why. `rating`
    is the user's mark: "good" (starred), "caution" (kept, but they doubt it — say so when its
    numbers carry a conclusion), or "" (not rated).

    Use `attr` to size the groups before choosing a cross-image plot: get_image_attributes says what you
    MAY group by, this says how many images land in each group once the excluded ones are dropped. A
    group of one is not a comparison."""
    return [_strip_discovery_image(i) for i in _client.list_images(project_uid).get("images", [])]


@_tool
def get_image_info(project_uid: str, image_uid: str, fields: list[str] | None = None) -> dict:
    """One image's full metadata: `channelNames`, `sizeC`, `sizeZ`, `sizeT`, `physicalSizeX`,
    `physicalSizeY`, `physicalSizeZ`, `physicalSizeUnit`, `labelPropsNames`, `qc`, `runLog`, and for a crop `cropSource` {uid, valueName, box} — add box x0/y0/z0/t0 to map its coordinates
    into the source (-1 = axis kept whole). `acquisition` (when the source format has a reader) holds
    the microscope settings as recorded, and its `technology` (two-photon, widefield, ...) and `system`
    (the microscope): lasers + transmission %, Bright Z (`enabled` says whether the stored ramp was
    applied), scanner timing, detector HV/gain/offset and emission filter per channel, the dichroic
    slots as recorded (`Empty` = nothing in that slot); on a camera, `camera` (binning, bit depth) and
    per channel exposureMs, gain, filterCube, illuminationIntensity; and when it was acquired. `cleanupFacts` is
    what was measured in the file at import, per channel: zero / clipped %, and where measured a
    `profile` of per-depth (`byZ`) and per-frame (`byT`) p50, p99, zero fraction and clipped count.
    Read both against get_acquisition_knowledge. `dataSource` is where the data came from (citation,
    doi, url, licence; `from` "image" or "set"; `confirmed` false = a suggestion import made from a
    repository ID) or null when unknown: cite it for someone else's images, and never guess one when
    it is null. The user's note is not here: get_image_notes reads it
    (one tool, so a turn that must not see the analyst's notes withholds just that one).

    `fields` = the top-level keys to return (e.g. ["channelNames", "acquisition"]) when the whole record is
    more than you need; omit it for everything. An unknown key is an error listing the valid ones."""
    img = _strip_discovery_image(_client.get_image_meta(project_uid, image_uid).get("image", {}))
    if not isinstance(img, dict):
        return img
    info = {k: v for k, v in img.items() if k != "note"}
    return _only_keys(info, fields, "field") if fields else info


def _only_keys(d: dict, keys: list[str], what: str) -> dict:
    """`d` cut to `keys`; an unknown key is a `ToolError` naming the valid ones, never an empty result."""
    unknown = [k for k in keys if k not in d]
    if unknown:
        raise ToolError(f"unknown {what} {', '.join(map(repr, unknown))}; valid: {', '.join(sorted(d))}")
    return {k: d[k] for k in keys}


@_tool
def get_image_notes(project_uid: str, image_uid: str) -> str:
    """The user-written note for an image ('' if none) — the user's own words, first-class context."""
    img = _client.get_image_meta(project_uid, image_uid).get("image", {})
    return img.get("note", "") or ""


@_tool
def get_qc_metrics(project_uid: str, image_uid: str) -> dict:
    """Per-image QC flags/metrics computed after tasks run ({} if none yet). For "is THIS image an
    outlier vs the rest of the set?", use get_cohort_qc instead — a single image's number means little
    without the cohort."""
    img = _client.get_image_meta(project_uid, image_uid).get("image", {})
    return _strip_discovery_qc(img.get("qc", {}) or {})


@_tool
def get_thumbnails(project_uid: str, set_uid: str, value_name: str | None = None,
                       contrast: str = "shared", offset: int = 0) -> list:
    """Every image of a set side by side — ONE montage picture (≤ 64 tiles, timepoint 0, z
    max-projected) plus `cells`: `[{index, row, col, imageUid, name, included, error}]` (`error` null unless unreadable), row/col
    0-based from the top left, so a tile you point at maps to an image.

    Look before a step runs over the whole set: an empty field, a dead or saturated channel, a
    different tissue or a much dimmer image is visible here and in no metric. `contrast="shared"`
    (default) draws every image with the SAME contrast per channel name, pooled over the set, in
    the palette `channels` lists (a marker keeps one colour even where images order channels differently) (`{index, colour, name, lo, hi}`) — so a tile that looks different IS
    different. `contrast="image"` draws each the way its viewer shows it (its own contrast and
    colours); use it to see content, not to compare brightness.

    A different-looking tile is a question for the user ("image 6 is much noisier — a different
    acquisition, or a raw version?"), never a reason to drop it. `value_name` picks the version
    (omit for each image's active one); `truncated: true` ⇒ more images — call again with
    `offset`. Read-only."""
    r = _client.get_thumbnails(project_uid, set_uid, value_name, contrast, offset=offset)
    url = r.get("png") or ""
    meta = {k: v for k, v in r.items() if k != "png"}
    if not url.startswith("data:image/png;base64,"):
        return [meta]
    return [Image(data=base64.b64decode(url.split(",", 1)[1]), format="png"), meta]


@_tool
def get_cohort_qc(project_uid: str, set_uid: str, fun_name: str, value_name: str | None = None) -> dict:
    """Cohort QC for one task across a set's images — the way to spot an outlier run ("image 7 has 8×
    fewer cells than the cohort"). Aggregates the objective metric each task banks, over the set's
    INCLUDED images, into mean/SD + z-scored outliers.

    `set_uid` comes from get_project_info's `sets` / list_images' per-image set. `fun_name` must be a
    metric producer (else the call errors AND lists the current valid funs). A COMPOSITE that ran as one
    task (e.g. "segment.cellposeMeasure") is answered from its steps, keyed per step:
       {funName, parts: [...], byStep: {"segment.cellpose": <reply>, "segment.measureLabels": <reply>}}
    — each <reply> is what asking for that step alone returns. Check the fun of WHATEVER
    task actually ran (from get_task_history) — e.g. if you just clustered, check clustPops/clustTracks,
    not segmentation. The metric producers:
      - "segment.cellpose"           → nCells
      - "segment.measureLabels"      → nCells
      - "segment.branching"          → nBranches, meanBranchLength, anisotropy
      - "tracking.bayesian_tracking" → nTracks, meanTrackLength, nTrackedCells
      - "tracking.track_measures"    → nTracks, meanSpeed, meanDisplacement
      - "behaviour.hmm_states"       → nDecoded, nStates, dominantStateFrac
      - "behaviour.hmm_transitions"  → nTransitions, nDistinctTransitions
      - "clustPops.cluster"          → nCells, nClusters, largestClusterFrac
      - "clustTracks.cluster"        → nTracks, nClusters, largestClusterFrac

    **LEAVE value_name UNSET** unless you have a specific one. A task banks its QC under a value_name,
    and different tasks use different ones: segment/tracking bank under "default", but CLUSTERING banks
    PER LABEL SET (e.g. "T" and "B" — T-cells and B-cells). With no value_name, this returns every one
    the fun actually banked, so you don't have to know the suffix:
       {funName, valueNames: [...], byValueName: {"T": <doc>, "B": <doc>}}
    (that is why a bare clustering query used to come back empty — it defaulted to "default", where
    clustering banks nothing). Pass an explicit value_name only to get that single label set's <doc>.

    Most metrics are COUNTS, but a few are ratios in 0–1 (`anisotropy`, `dominantStateFrac`,
    `largestClusterFrac`, `fracAggregated`, `fracInContact`) — quote those as fractions, not totals.
    `anisotropy` is structural directionality: 0 = uniform, 1 = non-uniform; real fibrous tissue
    sits around 0.1–0.4, so a low value is not a defect.

    Each <doc> is {funName, valueName, nIncluded, metrics: {<key>: {n, median, mad, mean, sd, threshold,
    outliers: {imageUid: {value, z|relDev}}}}}. Outliers use a robust modified z-score (median/MAD) —
    the entry carries `z` (that score); when the cohort has no spread (MAD 0, ≥half identical) it
    carries `relDev` (relative departure) instead. Either way a clear outlier flags even at n=3. An
    `outliers` map with entries is the flag worth a note — name the image, the LABEL SET, its value, and
    the cohort median (numbers in the detail). `n` < 3 ⇒ too few images to judge. Advisory; reads current data.
    One metric is a CATEGORY, not a count: `motionDims` (tracks measured in 2 or 3 dimensions). Its
    `median` is the set's most common value (null on a tie), and an outlier entry is {value, majority}:
    say the image was measured in <value>D while most of the set was <majority>D, so its speeds and
    angles aren't comparable with the rest.

    GATES: fun_name "gating.flow" (cell gates) or "gating.track" (track gates) checks the set's
    hand-drawn gates instead — computed, not banked, and nothing is written. Same {funName, valueNames,
    byValueName} shape, but <doc>.metrics keys are the kinds of problem — `missingColumn` (a gate reads a
    column the image lacks), `emptyPop` (empty here, has cells on other images), `pctOutlier` (% of
    parent far from the set) — and each outlier entry is {pops: [...]}. Name the image and the pops; an
    empty or odd population can be real biology, so say "check the gate", not "the gate is wrong"."""
    return _client.get_cohort_qc(project_uid, set_uid, fun_name, value_name)


@_tool
def check_claim(project_uid: str, set_uid: str, populations: list[str], measure: str,
                unit_attrs: list[str] | None = None, group_attrs: list[str] | None = None) -> dict:
    """The claim recital's rule checks: before a comparison leaves Cecelia as a claim ("T cells move
    faster than B cells"), does the RECORD let it be made? Read-only, no model, no significance test.

    Scope: the set, the populations compared (pop paths, e.g. ["B/qc", "T/qc"]), the measure
    ("live.track.speed") and `unit_attrs`, the image attributes whose values together name one
    replicate — the statistical unit (["Mouse"], or ["Mouse", "Location"] when each site in each mouse
    counts once). Leave it unset only if the claim really has none — that is itself a finding.
    `group_attrs`: the image attributes whose values are the compared groups (["Panel"]: panel A vs
    B) when the claim compares groups of images rather than populations — the plot's compare
    attribute. On a set with an experiment design (get_experiment_design), the design's group and
    replicate are the defaults to pass; a claim that departs from them is allowed, and noted.

    Returns {findings, checks, ran, skipped, notCompared, nRows, nUsed}. `checks` is one line per check
    ({id, state: ok|warn|skipped, text}) — read it first: it is the list of facts. Each finding has
    level, code, short, long and detail {stage, check, provenance, evidence}; the same finding for
    several populations is one (pop "B and T", evidence pops/byPop). Stages: S0 record gaps (image excluded, no data,
    unit blank, params — preprocessing included — or track dims not recorded), S1 consistency (a
    setting differing across images — preprocessing steps and parent gates included — or between the
    compared populations, `claim.confounded` when it splits them completely; `claim.dims_differ` when
    they were measured in 2D vs 3D on the same image), S2
    conventions (no unit, too few units for a per-unit test, several images per unit, uncalibrated;
    the design: an exploratory set, an unconfirmed design, a group or replicate other than the
    design's). With `group_attrs`, S1 also names an attribute the groups can't be told apart from
    (`claim.group_confounded`: each date holds one panel).
    `ran` / `skipped` say what was checked: no findings is NOT a pass when checks were skipped.
    Report findings as questions back to the analyst ("this comparison can't support the claim yet,
    because…"), with the finding's `long` text as the options. Never as a verdict on the biology."""
    return _client.check_claim(project_uid, set_uid, populations, measure, unit_attrs, group_attrs)


@_tool
def state_claim(project_uid: str, set_uid: str, populations: list[str], measure: str, text: str,
                unit_attrs: list[str] | None = None, entry_id: str | None = None,
                group_attrs: list[str] | None = None) -> dict:
    """Record a claim the USER states ("T cells move faster than B cells") as a Blackboard entry listing
    the check_claim results by category (Images, Processing record, Same processing, Replicates, Units)
    — each problem with what to do. The checks are mechanical, so they carry no good / bad marks.
    Only when the user asks to state or record a claim; never for your own reading of the data.

    Same scope as check_claim, plus `text`, the claim in the user's words. With `entry_id` it
    restates an existing claim: changed text or scope starts a new round (earlier rounds stay listed
    on the entry — rewording to fit the data is a new round, not a fix); unchanged just re-checks.
    Returns {entryId, round, findings, ran, skipped}. Nothing is blocked or certified: say what the
    findings ask of the analysis, and which checks did not run."""
    return _client.state_claim(project_uid, set_uid, populations, measure, text, unit_attrs, entry_id, group_attrs)


@_leads_tool
def compare(measure: str, pops: list[str], groups: list[str] | None = None, granularity: str = "cell",
            pop_type: str = "live") -> dict:
    """Compare one measure between two groups of cells, with one value per replicate of the design.

    Two `pops` ("<segmentation>/<path>") compare two populations of the same images. One population with two
    `groups` compares it between two values of the design's group. `granularity`: "cell" or "track" (every
    `live.track.*` measure is per track). `pop_type`: as listed with the population.

    Returns {id, first, second, values, effect (second minus first), percent, nAgree, nReplicates, p, holds,
    checks: [{check, at, status: passed | failed | notRun, note}], comparisonsSoFar}. Cite `id`. `{refused}` says
    what to change; it is not counted. Every other call is, also a repeat."""
    return _client.compare(leads_run_id(), measure, pops, groups, granularity, pop_type)


# Observed task logs run to ~19 KB today; the cap keeps a log that keeps growing from crowding out
# the rest of a session.
_TASK_LOG_MAX_BYTES = 20_000


@_tool
def get_task_log(project_uid: str, image_uid: str, fun: str, max_bytes: int = _TASK_LOG_MAX_BYTES) -> str:
    """Raw log text for one task function (e.g. "segment.cellpose") on one image; '' if never run.
    The log is cumulative — every run of that fun on that image appends to it — so only the last
    `max_bytes` come back, newest at the end. When it was cut, the first line says how much was left
    out; pass `max_bytes=0` for the whole log."""
    r = _client.get_task_log(project_uid, image_uid, fun, max_bytes)
    if not r.get("exists"):
        return ""
    text = _strip_discovery_log(r.get("content", ""))
    if r.get("truncated"):
        text = (f"[showing the last {r.get('bytes')} of {r.get('totalBytes')} bytes — "
                f"pass max_bytes=0 for the whole log]\n" + text)
    return text


@_tool
def get_task_history(project_uid: str, limit: int = 100, image_uid: str = "", fun: str = "",
                     output_name: str = "") -> dict:
    """Recent task runs, newest first: `{count, total, truncated, history}`. **This is where the
    settings behind an output live** — "which params made the Bcells segmentation on image X?" is
    `image_uid` + `output_name="Bcells"` (add `fun`, e.g. "segment.coastalMeasure", to pin the task).
    Each filter is exact, any combination; they narrow the rows BEFORE `limit` and `total` apply, and
    a filtered read also reaches runs rotated out of the recent window. Unfiltered, a busy project's
    older runs sit far beyond the first 100 rows — filter rather than raise `limit`, and never read
    the project folder for params. Each row's `outputName` is what that run wrote; its `valueName` is
    usually the INPUT version it read (a segmentation of `denoised` that wrote `Bcells`).
    `truncated: true` means `limit` cut the list — `total` runs exist, raise `limit` to see older
    ones. `skipped` rows (below) ride along inside the window but are not runs: they count in neither
    `limit` nor `total`, so `count` can exceed `limit`. Each `history` row: `imageUid`, `imageName`, `fun`,
    `valueName`, `at` (timestamp), `status` (the image's current status), **`runStatus`** — that run's
    outcome, `outputName` — and **`params`**, the params that run used (the tuning trail; `{}` on older runs). Pair
    `params` with get_module_params + get_cohort_qc to suggest a param adjustment on an outlier: what
    was tried, the valid range, the direction to try. It is "what was tried", not a params→outcome
    relationship — suggest, don't predict.

    `runStatus` is one of `done` · `failed` · `cancelled` · `interrupted` · `running` · `skipped`.
    All but the first two mean **no output was produced**, so never read a result as belonging to one:
      * `cancelled` — someone stopped it.
      * `interrupted` — its process died mid-run (a backend/runner Ctrl-C or crash). Nobody chose this
        and nobody was told; a user staring at a half-finished batch asking "what happened to the other
        three?" is answered HERE and almost nowhere else.
      * `running` — live right now, outcome not yet known.
      * `skipped` — asked for and never dispatched; `reason` says why (e.g. the image is excluded).
        Not a run: its `params` were never tried, so leave it out of any tuning trail.
    A long-running `fun` that keeps coming back `interrupted` is worth raising as a workflow problem
    (work is being lost to restarts), not as a param problem.

    Watch `runStatus`: the same `fun` showing `"failed"` repeatedly on one image is a stuck point worth
    flagging (e.g. "hmm failed 5x on image KDIeEm — want to look at the params?"). **This is the place
    to catch repeated failures** — a failed task leaves little other trace, and the live-pattern
    detector (`poll_observations`) starts empty each run, so it won't have older failures. Cross-check
    `get_task_log` / `get_recent_logs` for the actual error before surfacing."""
    r = _client.get_task_history(project_uid, limit, image_uid, fun, output_name)
    out = {k: r.get(k) for k in ("count", "total", "truncated", "history")}
    return issue_report.note_failed_runs(
        out, any((h or {}).get("runStatus") == "failed" for h in out.get("history") or []))


# report_issue — the session's exit when Cecelia is the problem (issue_report.py has the why).
# One server process is one session, so this is the "already reported" memory a stuck loop runs into.
_REPORTED: dict[str, str] = {}
_REPORT_LOG_BYTES = 6000


def _reports_dir() -> str:
    """Where drafts go: `<config_dir>/issue-reports/`, beside the user's other Cecelia config."""
    return os.path.join(loopback.config_dir(), "issue-reports")


def _report_context(project_uid: str, image_uid: str, fun: str) -> dict:
    """What the server attaches to a report: the running version, the platform, and — when the report
    names a run — that run's params and log tail, plus the names to redact from the public link.
    Each part is best-effort: a report about an app that will not answer must still be writable."""
    ctx: dict = {"version": None, "platform": issue_report.pixi_platform(), "params": None,
                 "log": "", "names": [project_uid, image_uid]}
    try:
        ctx["version"] = _client.get_version().get("version")
    except ApiError:
        pass
    if project_uid:
        try:
            ctx["names"] += [p.get("name") for p in _client.get_projects().get("projects", [])
                             if p.get("uid") == project_uid]
        except ApiError:
            pass
    if project_uid and image_uid and fun:
        try:
            # newest RUN of this fun on this image; a `skipped` row rides along but never ran
            row = next((h for h in _client.get_task_history(project_uid, 1, image_uid, fun).get("history") or []
                        if h.get("runStatus") != "skipped"), None)
            if row:
                ctx["params"] = row.get("params")
                ctx["names"].append(row.get("imageName"))
            ctx["log"] = _client.get_task_log(project_uid, image_uid, fun, _REPORT_LOG_BYTES).get("content", "")
        except ApiError:
            pass
    ctx["names"] = [n for n in ctx["names"] if n]
    return ctx


@_tool
def report_issue(kind: str, title: str, tried: str, observed: str, expected: str, workaround: str,
                 workaround_note: str = "", project_uid: str = "", image_uid: str = "", fun: str = "",
                 patch: str = "") -> dict:
    """Report a Cecelia bug or gap INSTEAD of working around it. Call it when a Cecelia tool or task
    fails in a way that looks like Cecelia's fault, gives a result that cannot be right, or cannot do
    what the user needs — before hand-editing Cecelia's code, ccid.json or stores, writing data
    files yourself, or scripting around these tools.

    `kind`: bug · missing · unclear-docs · unexpected-result. `title`: one line. `tried`: the calls
    and arguments. `observed` / `expected`: what happened, what should have. `workaround`, what you do
    next: `stopped` · `proceeding-user-asked` · `proceeding-unasked`, and `workaround_note` says what
    the workaround is. Pass `project_uid` + `image_uid` + `fun` (e.g. "segment.cellpose") when it is
    about a run: the run's settings and log tail are attached. `patch`: a diff, only if you have one.

    Saves a full draft on this machine and returns its `draft` path and an `issueUrl`: the public bug
    form, prefilled, with paths, project and image names redacted. Give the user both. They review
    and submit it; never submit it yourself. The same report twice in a session is not saved again."""
    if kind not in issue_report.KINDS:
        raise ToolError(f"kind must be one of {', '.join(issue_report.KINDS)}")
    if workaround not in issue_report.WORKAROUNDS:
        raise ToolError(f"workaround must be one of {', '.join(issue_report.WORKAROUNDS)}")
    fp = issue_report.fingerprint(kind, tried, observed, expected, fun)
    if fp in _REPORTED:
        return {"duplicate": True, "draft": _REPORTED[fp],
                "next": "Already reported in this session. Do not report it again or work around it: "
                        "tell the user it is blocked on this report, and stop."}
    ctx = _report_context(project_uid, image_uid, fun)
    r = {"id": fp, "at": time.strftime("%Y-%m-%d %H:%M"), "kind": kind, "title": title.strip(),
         "tried": tried, "observed": observed, "expected": expected, "workaround": workaround,
         "workaround_note": workaround_note, "fun": fun, "patch": patch,
         **{k: ctx[k] for k in ("version", "platform", "params", "log")}}
    draft = issue_report.save_draft(_reports_dir(), r)
    _REPORTED[fp] = draft
    nxt = ("Tell the user what broke and give them the draft path and the link; they submit it. "
           + ("Then carry on with the workaround they asked for." if workaround == "proceeding-user-asked"
              else "Then stop: do not work around it unless the user asks you to."))
    return {"id": fp, "draft": draft, "issueUrl": issue_report.issue_url(r, ctx["names"]), "next": nxt}


@_tool
def get_module_params(category: str = "", fun_name: str = "", project_uid: str = "",
                      image_uids: list[str] | None = None, set_uid: str = "") -> dict:
    """Task PARAMETER SPECS — the valid range / default / type of every task's params. Read this before
    suggesting a parameter change, so the suggestion is IN RANGE and names the real param `key`.

    Returns `{category: [{fun_name, label, params: [{key, label, type, default, tip}]}]}` — trimmed to
    the suggestion-relevant fields (UI-widget plumbing is stripped).{discovery} Numeric knobs (`type` int/float)
    also carry `min`/`max`/`step`. Pass `category` (the part before the dot in a fun_name — e.g.
    "tracking" for "tracking.bayesian_tracking") to get just that module; omit it for all modules.
    `notLoaded` on a task: a custom module whose code Cecelia has not loaded, so it cannot run yet.
    Pass `fun_name` (e.g. "segment.cellpose") for ONE task — a whole module can be too large to read.

    **A `group` or `section` param NESTS its real knobs under its own `params`** — cellpose's diameter and
    channel assignment live inside its `models` group, not at the top level. When you set one, send it
    nested the same way (`{"models": {"cellDiameter": 30}}`); that is how the Chains page stores it and how
    the task reads it. Read the LABEL as well as the key: a unit usually lives there (`cellDiameter` is
    labelled "Cell diameter (µm)", so its default of 10 is 10 µm, not 10 px).

    **Lengths (`unit` "um"/"um2") have image-dependent defaults.** Without images they are per-µm
    reference values tuned at 0.3 µm/px; on finer data (SIM, confocal) the form and a run scale them
    down (cellpose diameter 10 → 1 µm on SIM). Pass `project_uid` + `image_uids` (or `set_uid`) for the
    defaults of THAT data — the task's `umDefaults` says which you got. Before restating a length in a
    chain, read it with the images; leaving it out lets each image's run fill its own scaled default.

    A `select` param also carries `options` — its full list of legal values. Use one of them verbatim
    rather than echoing the default; anything else is not a value the task can take.

    **Selection params name live project state, which is NOT in the spec** — their candidates are absent
    here by design, so resolve them per project before you set one (this is where an under-informed guess
    usually happens). `type` (plus `field` / `accepts`) tells you which tool answers it:

      | param `type`             | what it wants                  | get the candidates from |
      |--------------------------|--------------------------------|-------------------------|
      | `channelSelection`       | a channel of the image         | get_image_info → `channelNames` |
      | `channelRoles`           | `{channel: role}`, one role each (roles in `options`) | get_image_info → `channelNames` |
      | `valueNameSelection`     | a versioned field's value_name | get_image_info (`field`, e.g. filepaths/labels) + get_analysis_lineage → `segmentations` |
      | `popSelection`           | a population path              | get_populations (`accepts` = the pop types it takes) |
      | `labelPropsColsSelection`| measure columns                | get_measure_summary → the `measures` names |
      | `motionDimsSelection`    | motion dims                    | leave at `auto` unless the user says otherwise |

    Two honest limits. A value_name a LATER node will create does not exist yet (segment writes the label
    set that tracking then reads) — so read the chain's own wiring for those, not the project. And a
    population produced by a node in the same chain cannot be resolved at author time at all; leave it and
    say so. Project-independent; static package specs (plus any user drop-in modules). Suggest, cite the
    current value + range + QC; the user runs it — you don't."""
    return _client.get_module_params(category or None, fun_name or None, project_uid or None,
                                     image_uids or None, set_uid or None)


@_tool_if(discovery_enabled())
def get_task_catalogue(stage: str = "") -> dict:
    """WHICH STEP? Every task's one-line `purpose` plus `useWhen` / `notWhen`, grouped by pipeline stage
    (import → cleanup → edit → train → segment → track → behaviour → cluster → spatial → export).

    Returns `{stages: [{stage, tasks: [{fun_name, label, purpose, useWhen, notWhen}]}]}` — small enough
    to read whole. Read it BEFORE choosing a step, and again when a result looks wrong: a problem at one
    step (fragmented cells, noisy objects) is often fixed at an EARLIER one, and this is where that is
    said. Pass `stage` (e.g. "cleanup") for one stage. Then get_module_params(fun_name=…) for the
    chosen task's parameters. Project-independent; read-only."""
    try:
        return _client.get_task_catalogue(stage or None)
    except ValueError as e:
        raise ToolError(str(e)) from e


@_tool
def get_plot_catalogue(module: str = "") -> list:
    """The plot types the analysis board can render — use this to SUGGEST a visualization ("plot the HMM
    state frequencies as a bar chart") or to pick the chart for a notebook.

    Returns `[{id, label, module, family, chartTypes, dataSource:{popType, granularity, measure,
    measureOptions}, scopeModes, …}]`. `chartTypes` = the applicable charts (boxplot/violin/bar/
    histogram/…); `dataSource` = what data it needs (population type, granularity, measure);
    `scopeModes` = per_image / summarised (pooled across a set). Pass `module` to narrow to one module
    page's plots; omit for all. Project-independent; read-only. These are the board's OWN plots — for a
    notebook you reproduce the equivalent with AlgebraOfGraphics (see get_repl_api)."""
    return _client.get_plot_catalogue(module or None)


@_tool
def add_analysis_board(project_uid: str, name: str, plots: list, template: str = "",
                       compare_by: str = "") -> dict:
    """ADD one Analysis board to the project — a figure the user opens on the /analysis page.

    Additive and one board per call: this cannot modify, rename, reorder or delete any board. It lands
    BESIDE the user's own boards and they delete it in one click, so a board you got wrong costs them a
    click, not their work. 409 if the name is taken (pick another; never try to replace theirs).

    `plots` is a list, in reading order, of:
      {plot, measure?, chart?, pops?, groupBy?, statUnit?, imageAgg?, perPop?}
      - `plot`     the plot-spec id from get_plot_catalogue (e.g. "track_measures"). REQUIRED.
      - `chart`    one the spec offers ("boxplot", "violin", …); defaults to its first.
      - `measure`  one the spec carries (e.g. "live.track.speed"); defaults to the spec's own.
      - `pops`     populations as "valueName/pop" — EXACTLY as get_populations and get_analysis_boards
                   report them (e.g. "B/qc/_tracked"). A population that does not exist is rejected.
      - `groupBy`  a categorical column to split by (e.g. "live.cell.hmm.state.movement"). This splits
                   the plot by a measured VALUE; it is not the experimental grouping (see below).
      - **`popType` is NOT a field here.** It is DERIVED from the populations you name. get_analysis_boards
        reports one because that is what got stored — do not copy it back: a `popType` that disagrees
        with a population's own type produced a board where every panel said "Select one or more
        populations", and the request is now rejected rather than written.
      - `statUnit` "individual" (every cell/track a point), "image" (each image collapsed to one
                   `imageAgg`, "mean"/"median"/"sum" — sum = the image's total, e.g. the summed area
                   of its specks) or "replicate" (each replicate of the set's experiment
                   design, e.g. each mouse) or "unit" (each design unit inside a replicate, e.g. each
                   location; the test then counts locations). PREFER "image" when per-image n is
                   small — pooling every track across images treats one image's 400 tracks as 400
                   replicates. On a set with a design, leave `statUnit` and `compare_by` unset: the
                   board then compares the design's group with its replicate as the unit.
      - `perPop`   one of the plot's `pops`, which then becomes the denominator instead of a series:
                   each image's value is divided by that population's count in the image ("specks in
                   contact per nucleus" = Population summary, pops [the specks, the nuclei], perPop
                   the nuclei; "their area per nucleus" = Cell properties, measure "area", statUnit
                   "image", imageAgg "sum"). Only for an image's count or total, not a mean.
      - `title`    optional slot caption, on any plot.
    `plot` may instead be a board VIEW key — the plots that are not specs — with its own fields:
      - "gatingStrategy" {image?, valueName?, popType?, pop?, hierarchy?} — the gates leading to `pop`
        (popType "live" for a segmentation's gates); `hierarchy: true` draws every gate below it.
      - "trackPaths" {pops?, mode?: paths|star|rose} · "trackDiagnostics" {pops?} — tracked populations.
      - "popPositions" {pops?, frame?} — where the populations' cells sit on the image (x/y), at one frame;
        any population type, but ONE type per plot (regions, or behaviour clusters, not both).
      - "hmmStateCards" {valueName?, hmmCol?} · "motifCards" {valueName?} — example-cell cards.
      - "figure" {name} — a rendered figure (list_figures for the names), shown as made.
      - "analysis" {name, run, file?} — one finished kept analysis run's tables and figures
        (list_notebooks `keptAnalyses` lists the runs); `file` picks which one shows first.
      - clustering plots "clusterMap", "heatmap" (cell or track clustering) and "hmmStates", "hmmTransitions",
        "cellCards" (track clustering only) {suffix, popType?: clust|trackclust} — `suffix` is the run
        (get_cluster_summary). ONE run per board: a second suffix needs a second board. Here popType
        names the clustering family and IS a field (trackOnly views default to "trackclust").
        "clusterMap" also takes `basis: umap|diffmap`: diffmap lays a TRACK run out on its two named
        diffusion axes instead of the UMAP.
    `template` is "<cols>x<rows>" (e.g. "2x2"); omitted picks a grid that fits. The comic plates are
    GUI-only. Grid areas, styling and captions are the user's — you choose which plots, in what order.

    RESOLVE WHAT IS RESOLVABLE FIRST, like create_chain. get_analysis_boards for what they already
    built (match their measures and populations rather than inventing your own, and don't rebuild a
    board that exists — two boards differing only in `statUnit` are NOT duplicates); get_populations
    for the exact pop strings; get_plot_catalogue for the spec ids and the charts each offers;
    get_measure_summary for whether a measure has the n to be worth plotting; get_image_attributes +
    list_images' `attr` before anything cross-image. Pick the canonical clustering run rather than
    guessing among leftovers, and drop excluded images.

    `compare_by` is what the board compares ACROSS IMAGES — board-level, so it governs every plot on it:
      - omitted        the app's default: one image at a time. A board with no `compare_by` is NOT a
                       cross-image figure, whatever its plots are.
      - "per_image"    one series per image
      - "summarised"   the whole set pooled into one series
      - an ATTRIBUTE NAME (e.g. "Mouse") groups images sharing that value into one series labelled by
        it — the experimental comparison. Two may be combined: "Treatment,Mouse".
    **This is the difference between a board and a figure.** If the user asks "does X differ between
    mice/treatments", the answer is `compare_by="Mouse"`, not a per-image board with a caveat. Take the
    name from get_image_attributes (the server rejects one the project does not have) and size the
    groups with list_images' `attr` FIRST: grouping by an axis where each group holds one image is not a
    comparison, and you should say so instead of drawing it.

    The reply's `resolvedPops: [{plot, asked, stored}]` lists every population the board stored under a
    DIFFERENT path than you named (1-based `plot`) — e.g. `P14/_tracked`, which the picker hides when
    tracking ran on a gate, is stored as `P14/P14qc/_tracked`, the same tracks. Empty when nothing was
    substituted. Tell the user the stored name when it is not empty.

    A spec the project cannot plot comes back 422 with a message naming what WAS available — read it
    and resubmit rather than reporting failure. What no validation can check is INTENT: a well-formed
    board built on the wrong clustering run is still wrong, and it is yours to get right. So say in
    chat which values you read from the data and which you defaulted, and tell the user the board was
    added beside their own. Also give it a PLAIN name — write "Behaviour & tracking", never "&amp;";
    you cannot rename it afterwards."""
    return _client.add_analysis_board(project_uid, name, plots, template, compare_by)


@_tool
def add_to_canvas(project_uid: str, set_uid: str, plots: list, page: str = "workbench",
                  entry: str = "", section: str = "") -> dict:
    """ADD plots to the plot canvas of one page for one set. `page` "workbench" (default) is the
    /workbench page, where the user and you discuss a set on one free canvas; a module page's canvas is
    named by its key: "segment", "phenotype", "behaviourAnalysis", "spatialAnalysis", or a custom
    module's category. NOT the Analysis page: when the user says "the workbench", use page "workbench",
    and use add_analysis_board only when they ask for a board on the Analysis page.

    Additive: it cannot move or remove anything on a canvas, yours included. The plots appear on that
    page without a reload, marked as yours (✦), beside what the user placed; they move or close them
    like their own. `set_uid` is the set whose canvas gets them (list_images reports each image's set);
    it is never read from what the user has open, so name it.

    A module page takes only its own summary plots, the ones its "+ Plot" picker offers (get_plot_catalogue
    with that page as `module`), with a popType that page offers; a plot from another page, or a view below,
    is refused with where it goes. The Workbench takes any summary plot and the views below.

    `plots` takes exactly the entries add_analysis_board takes (plot, measure, chart, pops, groupBy,
    statUnit, imageAgg, perPop, title), validated the same way, plus `replaces`. On the Workbench, these
    views too:
      - "gatingStrategy", "trackPaths", "trackDiagnostics", "popPositions", "hmmStateCards",
        "motifCards", "figure" — the fields as in add_analysis_board;
      - "runs" (the set's task runs, as the Task Manager lists them) — no fields. There is no images
        unit: the Workbench page lists the set's images in its own table, so don't add one;
      - "populations" — one image's population tree, gates and counts, read-only: optional `image`
        (an image uid; default the set's first) and `popType` ("flow" gated cells, default, or "track");
      - "analysis" — one finished kept analysis run's tables and figures (promote_scratch keeps them):
        `name` and `run`, both required, and optional `file` it wrote to open on (list_notebooks
        `keptAnalyses` lists the runs);
      - "scratch" — a figure, table or plot spec YOU wrote with run_scratch (PNG, SVG, JPG, CSV, TSV, or a
        save_plot `.plot.json`, drawn in Cecelia's style), to show the
        user a plot Cecelia does not have: `file` (a path from the reply's scratch_files_created, or
        `<session>/<name>` under scratch/), optional `title`. Marked "Scratch" and not kept: it never
        goes on a board, and it is gone when scratch is swept. A number you report from it still needs
        promote_scratch. A unit shows the file as it was when added.
    The clustering views are not on the Workbench; put those on a board.

    `replaces`: the id of a unit you added earlier on the same page, of the same plot (the reply's `added`
    lists the ids).
    Use it for a redraw: the user's open canvas swaps that plot in place, where they put it, instead of
    adding a second one. A summary redraw that names no `pops` draws the populations (and popType) of the
    unit it replaces, and the open panel keeps the ones it draws (the user may have changed them); name
    `pops` to draw others. Replace the latest unit of a chain, not one already replaced. Without it, every
    add is a new plot.

    `entry` + `section`: when you iterate with the user on the Workbench (a few figures, their verdict,
    the next try), each add is one round of a thread, and the thread is a Blackboard entry. Name the
    entry and the `### sNN · ` section this round answers; write that section (its question) first with
    create_blackboard_entry / revise_blackboard_entry, or the add is refused. The Workbench's Rounds view
    then shows the round under its question, and the verdict and outcome you write there beside it. An
    add without them is a loose round.

    There is no `compare_by`: what the plots compare across images is the canvas's own control,
    which follows the set's experiment design when it has one. Leave `statUnit` unset on such a set.
    Name what you added and which values you defaulted. The reply's `resolvedPops` is as in
    add_analysis_board."""
    return _client.add_to_canvas(project_uid, set_uid, plots, page, entry, section)


@_tool
def get_analysis_boards(project_uid: str) -> dict:
    """The Analysis boards this project already has, and WHAT EACH ONE SHOWS — read this before
    proposing a figure, so you extend the user's thinking instead of rebuilding it.

    Returns `boards: [{name, cols, rows, compareBy?, poolGroups?, plots: [{slot, kind, ref, measure?, chart?, popType?,
    groupBy?, statUnit?, imageAgg?, perPop?, wholePops?, sharedImages?, lead?, pops?, highlight?, features?, title?}]}]`. `ref` is the plot-spec
    id (summary) or interactive view key; `pops` are the plotted populations as `valueName/pop`. Empty
    slots are omitted, so `plots: []` means a board exists but is blank. A SUMMARY, not the stored
    layout — grid geometry and styling are the user's and are not exposed.

    `statUnit` is the SUMMARY LEVEL, and two boards that differ only there are NOT duplicates:
    "individual" plots every cell/track as its own point, "image" collapses each image to one
    `imageAgg` (e.g. mean) value first, "replicate" each replicate of the set's experiment design
    (e.g. each mouse), "unit" each design unit inside one (e.g. each location) — the same measures asked at two different levels, which is a
    normal and deliberate pair to keep side by side. Read it before saying a board repeats another.
    It is stored explicitly and removed where a plot has no summary level, so an ABSENT `statUnit`
    means exactly that — not "left at the default". `imageAgg` ("mean"/"median"/"sum") comes with it and
    says how each image is collapsed; `perPop`, when set, is the population each image is divided by.
    `wholePops`: a cell in two of the populations counts in each. `sharedImages`: images that hold only some of a
    replicate's populations (or groupBy levels) are left out. `lead`: the find-leads finding a plot was opened for.

    Use it to (a) not duplicate a board that already answers the question, (b) match the measures and
    populations the user already chose rather than inventing your own, and (c) name a new board so it
    reads beside theirs. `get_analysis_lineage` also lists board names; this is the plot detail."""
    return _client.get_analysis_boards(project_uid)


@_tool
def get_image_attributes(project_uid: str, set_uid: str, image_uids: str = "") -> dict:
    """The per-image ATTRIBUTES on a set — `{attrs: [{name, values}]}`, e.g.
    `[{name: "Mouse", values: ["1","2","3","4"]}, {name: "Location", values: ["a","b","c","d"]}]`.

    These are the axes a plot can GROUP BY. Without them you can only plot per-image or pooled, which
    throws away the comparison the experiment was designed around — four images from one mouse are not
    four replicates. Check this before proposing any cross-image plot, and say which attribute you
    grouped by and why.

    `set_uid` comes from get_project_info's `sets`; attributes are a SET-level concept, so a single
    image has none and an empty `attrs` means the set was never annotated (offer per-image or pooled,
    and say the grouping is unavailable rather than inventing one from filenames). Optional
    `image_uids` (comma-separated) narrows to a subset. Values are the DISTINCT values present, not
    the per-image assignment — for which image has which value, use list_images. Read-only."""
    return _client.get_image_attributes(project_uid, set_uid, image_uids or None)


@_tool
def get_experiment_design(project_uid: str, set_uid: str) -> dict:
    """The set's EXPERIMENT DESIGN — the question it answers and which image attributes are its group,
    unit and parents — with the grid placing each image: `{design, version, hash, grid, history}`.

    `design`: `{question, expect (unsure|same|higher|lower), expectIn (the group value for higher /
    lower), mode (designed|exploratory), status (inferred|confirmed), group, unit, parents,
    plannedParents, plannedUnits}`. `unit = []` means the
    image is the unit; `parents` are the replicates above it, outermost first (e.g. Date, Mouse).
    `grid.cells` is one row per group × parent with its units; `grid.groups` gives n parents / units /
    images per group; `grid.unassigned` lists images with a blank role attribute; `grid.missingAttrs`
    names role attributes no image has yet; `grid.confounded` names attributes every value of which falls
    in one group (e.g. each group imaged on its own days) — a group difference cannot be told apart
    from them, so say so with any comparison.

    When a set has a design, compare by its group, count n by its parents (or its units when there are
    no parents), and say so; a choice that departs from it is the user's to make, not yours. `status:
    inferred` means nobody confirmed it — say that. `mode: exploratory` means the set was declared not
    to test a question: describe, don't test. `design: null` = the set has none: fall back to
    get_image_attributes and say the design is not set. Read-only."""
    return _client.get_experiment_design(project_uid, set_uid)


@_tool
def get_analysis_lineage(project_uid: str, image_uid: str = "", set_uid: str = "") -> dict:
    """The synthesized ANALYSIS LINEAGE — how each image's data was produced, so you don't have to ask
    the user to re-explain the workflow. Scope with `image_uid` (one image) or `set_uid` (one set);
    omit both for the whole project.

    Returns:
      - `images`: per image `{uid, name, included, steps, segmentations, tracked, clusterRuns, gatedPops,
        stale, staleUnknown}`.
        - `steps`: the ordered pipeline from the run log — each `{stage, fun, valueName, status, at}`.
          `stage` ∈ import/cleanup/edit/segment/track/gate/behaviour/cluster/other; `status` is "done",
          "failed", "cancelled", "interrupted" or "running" — only a "done" step wrote its `valueName`.
          Runs that were skipped (never dispatched) are not listed. This IS the "denoised → segmented →
          tracked → clustered" story, in order.
        - `segmentations`: the label-set value_names; `tracked`: those with a per-track table.
        - `clusterRuns`: `[{suffix, granularity, valueNames}]` — each clustering run and the label sets it
          clustered together; a suffix shared by separate runs (cell vs track, or segmentations clustered
          separately) is listed once per run.
        - `gatedPops`: `[{valueName, popType, n, pops}]` — gate-defined populations (names/counts only).
        - `stale`: outputs whose producing run read an input a LATER run replaced (a re-smooth under a
          segmentation, a re-segmentation under its tracking) — `{name, ns?, into?, run, because,
          summary}`; `because` is the chain of why, each link `{read, replacedBy}`, `{read, madeBy}`
          (that maker is itself stale) or `{gate, changed}` (a gate it read has moved or gone since). Tell the user before quoting numbers from one. `staleUnknown`:
          outputs the record cannot judge (`reason` says why: a maker from before inputs were recorded,
          or a version read whose possible makers disagree) — unknown, not stale.
      - `chains`: wired chain templates `[{name, tasks}]` — which steps were pipelined vs ad-hoc.
      - `boards`: analysis-board tab NAMES (best-effort). For what each board actually plots, use
        get_analysis_boards — this is the cheap name-only view.
      - `rollup`: `{pipeline, divergences}` — the common stage sequence across images, and which images
        diverge (missing a stage the others ran, or excluded). Start here to spot the odd image out.

    Summary-level only (names/counts/order — no raw cell/track rows). Reads current on-disk state."""
    out = _client.get_analysis_lineage(project_uid, image_uid or None, set_uid or None)
    return issue_report.note_failed_runs(
        out, any((st or {}).get("status") == "failed"
                 for im in out.get("images") or [] for st in (im or {}).get("steps") or []))


@_tool
def get_methods_report(project_uid: str, set_uid: str = "", run_id: str = "",
                       image_uids: list[str] | None = None) -> dict:
    """A DRAFT Methods section, assembled by code from the project record — the same text the user gets
    from the board's Export menu (Methods) and the chain Live view. Give ONE scope: `run_id` (a chain
    run, from get_chains / the Live view: its nodes with status and timing, cohort QC), `set_uid`, or
    `image_uids`.

    Returns `{markdown, table, scope}`: `markdown` opens with a draft banner and lists every step with its
    non-default parameters, which steps Claude or Kiwi started (with the recorded model, or "model not
    recorded"), and the Cecelia version on the runs; `table` is the parameter table it is written from.

    Quote or polish this text; never add a step, parameter or model it does not state — anything
    missing from it is missing from the record, so say so. Read-only."""
    return _client.get_methods_report(project_uid, set_uid or None, run_id or None, image_uids or None)


@_tool
def get_populations(project_uid: str, image_uid: str = "", set_uid: str = "",
                    value_names: list[str] | None = None, pop_type: str = "",
                    fields: list[str] | None = None) -> dict:
    """Population DEFINITIONS per image — the detail behind lineage's `gatedPops`. Use this to know what
    a population actually MEANS: its gate geometry, filter rule or combination, and where it sits in the tree. Scope
    with `image_uid` / `set_uid`, or omit both for the whole project.

    Per image `populations` is a flat list; each: `{path, name, parent, popType, valueName, colour,
    isTrack, gate, filter, boolean, stale}`.
      - `stale` (else null): it, or a cluster pop it is built on (above it, or one it combines or
        excludes), picked its cluster ids before that clustering was re-run, so they may now be other
        groups. Its counts are suspect until the named pop is re-picked (set_cluster_pops).
      - `path`/`parent` give the tree (a pop's cells are its gate/filter/combination ∩ its parent).
      - `popType`: flow/track = gate-drawn; clust/trackclust/region = cluster pops; branch = filters on
        skeleton branches (e.g. `branch-type`).
      - `gate` (flow/track): `{kind: rectangle|polygon|slice|quadrant, x_channel, y_channel, x_transform,
        y_transform, …geometry}` — the drawn gate on two channels. null for filter pops. slice / quadrant
        are split gates: one divider (`vertices`, or `centre` + 4 `arms`), one pop per region (`side` ±1 /
        `quadrant` 1–4), linked by `group`. range / bisector are 1D gates on ONE channel (x_channel =
        y_channel): `lo`/`hi`, or a `cut` with `side` 1 above / -1 at-or-below; a bisector `rule`
        `{kind: valley, lo, hi}` puts the cut at the parent's density valley in that window, per image.
      - `filter` (clust/trackclust/region/branch, and flow filter pops): `{measure, fun, values, default_all}`
        plus `conditions: [{measure, fun, values}, …]` when several rules are AND-ed (then `measure`/`fun`/
        `values` repeat only the first) — e.g. a cluster pop is `{measure: "clusters.movement", fun: "in",
        values: [3]}`, which also ties it to that clustering run. Reproduce a flow one with add_filter_pop, a
        cluster one (clust/trackclust/region) with add_cluster_pops.
      - `boolean` (a combined pop — gate and filter both null): `{op: and|or, pops: [paths], not: [paths]}`
        = the `pops` combined with `op`, minus every `not`, ∩ parent ("qc except OTI" = parent /qc,
        pops [], not [/qc/OTI]). Reproduce one with add_boolean_pop, never by drawing a gate.
    `truncated: true` means the list was capped (many pops); the definitions are cheap sidecar reads.
    An image whose list is IDENTICAL to an earlier image's carries `populationsSameAs: <that uid>`
    instead of a copy (a set gated alike repeats one tree per image).

    Definitions only — membership COUNTS (n cells/tracks per pop) are not here (they need computing gates
    over the full table); that's the measure summary. Reads current on-disk state.

    NARROW A SET-WIDE CALL — a whole set's definitions (every image × every pop, polygon vertices
    included) can be more than reaches you in one result: `value_names` = the segmentations you need
    (e.g. ["tissues"]), `pop_type` = one type ("clust", "flow", …), `fields` = the per-population keys
    to keep (e.g. ["parent", "popType", "filter", "stale"]; `path` is always kept). An unknown value
    name, type or field is an error listing the valid ones. Omitted, the reply is as above."""
    out = _client.get_populations(project_uid, image_uid or None, set_uid or None)
    out = _narrow_populations(out, value_names, pop_type, fields) if (value_names or pop_type or fields) else out
    return _share_repeated_populations(out)


def _share_repeated_populations(out: dict) -> dict:
    """`out` with each image's `populations` that repeats an earlier image's exactly replaced by
    `populationsSameAs: <uid>` — 16 movies gated alike were 16 copies of one tree, 36 KB of a result."""
    first: dict[str, str] = {}
    images = []
    for im in out.get("images") or []:
        pops = im.get("populations")
        key = json.dumps(pops, sort_keys=True) if pops else None
        if key is not None and key in first:
            images.append({**{k: v for k, v in im.items() if k != "populations"}, "populationsSameAs": first[key]})
            continue
        if key is not None and im.get("uid"):
            first[key] = im["uid"]
        images.append(im)
    return {**out, "images": images} if "images" in out else out


def _narrow_populations(out: dict, value_names, pop_type: str, fields) -> dict:
    """`out` with each image's `populations` cut to `value_names` / `pop_type`, each pop to `fields`."""
    pops = [p for im in out.get("images") or [] for p in im.get("populations") or []]
    for what, asked, have in (("value name", value_names or [], {p.get("valueName") for p in pops}),
                              ("pop type", [pop_type] if pop_type else [], {p.get("popType") for p in pops}),
                              ("field", fields or [], {k for p in pops for k in p})):
        unknown = [a for a in asked if a not in have]
        if unknown:
            raise ToolError(f"unknown {what} {', '.join(map(repr, unknown))}; valid: "
                            f"{', '.join(sorted(map(str, have))) or 'none in this scope'}")
    keep = None if not fields else ["path", *[f for f in fields if f != "path"]]

    def one(p):
        return {k: p[k] for k in keep if k in p} if keep else p
    images = [{**im, "populations": [one(p) for p in im.get("populations") or []
                                     if (not value_names or p.get("valueName") in value_names)
                                     and (not pop_type or p.get("popType") == pop_type)]}
              for im in out.get("images") or []]
    return {**out, "images": images}


# The gating toolset — gate_histogram, gate_plot, gate_cells_view, gate_examples, gate_stats, add_gate,
# add_boolean_pop, add_filter_pop, add_cluster_pops, set_cluster_pops, set_gate, delete_gate — defined ONCE in gating_views.py and registered by the autonomous server too.
# Writes change only what Claude drew (the server checks `createdBy`).
globals().update(register_gating_tools(_tool, _client))

# The figure toolset — add_figure, set_figure, delete_figure, list_figures — defined ONCE in
# figure_tools.py and registered by the autonomous server too. Writes change only Claude's own figures.
globals().update(register_figure_tools(_tool, _client))


@_tool
def get_measure_summary(project_uid: str, image_uid: str = "", set_uid: str = "",
                        kind: str = "", value_names: list[str] | None = None) -> dict:
    """Phenotype + motility SUMMARIES per population — what the cells/tracks actually look like. Use this
    for "how bright is CD8 in the T/_qc cells", "how fast do the tracked B cells move", cross-image
    comparisons of a measure. Scope with `image_uid` / `set_uid` (prefer one — this touches cell data,
    so it's heavier than lineage/populations); omit both for the whole project.

    NARROW A SET-WIDE CALL: `kind` = "motility" (tracks: speed, displacement, straightness, …) or
    "phenotype" (per-cell intensities + morphology), and `value_names` = the segmentations you need
    (e.g. ["B", "T"]). Motility for two segmentations across a 7-image set (43 population summaries) is
    ~40k characters and fits; the same set unnarrowed is ~75k, at or past the cap on what reaches you.
    Size grows with images × populations × measures — pass `image_uid` when one image will do.

    Summarised over the MEANINGFUL populations, not the raw segmentation (most labels are usually gated
    out): the user's gated pops when present (e.g. `T/_qc`), else the base `_tracked` population (all
    tracked cells), else all cells. Per image, `summaries` is a list; each:
      `{population, valueName, kind: phenotype|motility, n, measures: [{name, n, median, q25, q75, mean}], stale}`.
      - `stale` (else null): as in get_populations — the population is built on cluster ids picked before a
        re-run of their clustering, so its stats are of whatever those ids mean now.
      - `kind` "phenotype" = per-cell channel intensities (named by channel) + morphology (area, …);
        "motility" = per-track `live.track.*` (speed, displacement, trackLength, straightness, …).
      - A gated cell pop yields BOTH a phenotype row (its cells) and, when tracked, a motility row (its
        tracks). `n` is the cell/track count the stats are over.
    `truncated: true` means the population×measure list was capped. Summary-level only — medians and
    quantiles, never raw cell/track rows. Reads current on-disk state."""
    return _client.get_measure_summary(project_uid, image_uid or None, set_uid or None,
                                       kind or None, value_names or None)


@_tool
def get_behaviour_summary(project_uid: str, image_uid: str = "", set_uid: str = "") -> dict:
    """HMM BEHAVIOUR distribution per image — how the tracked cells split across behaviour states, and
    their transitions. Scope with `image_uid` / `set_uid`; omit both for the whole project.

    Per image, `behaviour` is a list; each entry is one HMM column of one segmentation:
      - `kind` "state": `{valueName, column, n, nStates, distribution: [{value, n, fraction}]}` — the
        fraction of cells in each state (e.g. 0.42 Directed / 0.35 Scanning / 0.23 Meandering). `n` is
        the number of DECODED cells (untracked cells have no state and are excluded). `fit` is the
        run's fit record — `{numStates, modelMeasurements, logLik, aic, bic, nObs, converged}`, the
        same on every image of the run, null for runs fitted before it was recorded. Only the
        `modelMeasurements` drove the states. To compare state counts, lay out runs that differ only
        in numStates by log-likelihood (an elbow); AIC/BIC keep falling with more states on movement
        data, so never pick the count from them alone.
      - `kind` "transitions": `{valueName, column, n, nDistinct, distribution: [top transitions]}` —
        e.g. "1_2" is a 1→2 transition; distribution is the top-N by frequency, `nDistinct` the total.
    An image collapsed into one state, or a very different dominant-state fraction from its peers, is
    worth flagging. Summary-level (distributions, not raw rows). Reads current on-disk state."""
    return _client.get_behaviour_summary(project_uid, image_uid or None, set_uid or None)


@_tool
def get_cluster_summary(project_uid: str, image_uid: str = "", set_uid: str = "", run: str = "") -> dict:
    """CLUSTERING summary per image — for each clustering run, how the cells/tracks landed. Scope with
    `image_uid` / `set_uid`; omit both for the whole project.

    Per image, `clusters` is a list, one entry per (segmentation × run):
      `{valueName, suffix, granularity: cell|track, nClusters, n, largestFrac, sizes: [{value, n,
      fraction}], run?}`, and a top-level `featuresByRun: {run => features}`.
      - `suffix` names the run (e.g. "movement"/"test"); `granularity` "cell" = clustPops, "track" =
        clustTracks. The measure list a run clustered on is in `featuresByRun[run]`, given once — not
        repeated per entry. The run key is the bare `suffix` unless two runs share it (segmentations
        clustered SEPARATELY under one name, or a cell + a track run): then each is
        `suffix@granularity:segmentations@images` and the entry carries it as `run`.
      - ONE run on SEVERAL `valueName`s is ONE JOINT run over those segmentations: clustering pools the
        selected populations, so cluster 3 means the same thing on each of them and any named cluster
        populations are shared across them all (get_populations lists those names under EVERY member
        segmentation). Read the sizes per valueName, but the run once. Different `run` keys on one
        suffix are unrelated clusterings — cluster 3 of one is not cluster 3 of the other.
      - `largestFrac` near 1.0: the image really is that uniform, or a rare group is hidden in the cluster —
        a run that gives more clusters tells. A very low `nClusters` vs peers is worth flagging.
      - The reverse happens too: one large group can come back as SEVERAL clusters, so the number of
        clusters is not the number of types.

    WHAT DEFINES EACH CLUSTER — top-level `profiles`, one per RUN (pooled over every image + segmentation
    it ran on, even when you scoped to one image): `{run, suffix, granularity, imageUids, valueNames, clusters,
    n, features: [{feature, z}], missingFeatures}` — the numbers the cluster heatmap shows. `z[i]` is
    cluster `clusters[i]`'s mean of that feature, z-scored ACROSS the run's clusters (row mean 0, sd 1;
    null = undefined), so it is relative: +1.5 = "highest of these clusters", not "fast" in µm/s. Read a
    cluster down its column: the features with the largest |z| are what push it apart from the others
    (e.g. high `live.track.speed` + `live.track.straightness`, low `…hmm.state.movement.1`). `n` = tracks
    (or cells) per cluster, summed over the run; `clusters` ids match `sizes[].value` ("0" ↔ "0.0").
    `missingFeatures` = recorded features the tables no longer carry. Describe a cluster by its
    features; a NAME ("scanning", "arrested") is the user's call — propose, never assert. With few
    clusters the z-scores are coarse (3 clusters ⇒ values near ±1).

    REFINE RUNS — top-level `runs: {run => {params, refines?: {pop, run}, stale?}}` (cell runs).
    `params.resolution` is the Leiden resolution the run used (absent on runs recorded before it was).
    A run with `refines` clustered ONLY the cells of cluster population `pop` of run `run` — usually at a
    higher resolution, to split a mixed population ("gating with clustering"); its z-scores are across
    ITS clusters, i.e. differences inside that population. Its populations sit under `pop` in the tree
    (add_cluster_pops places them there). `stale` = why it no longer matches its source (the source
    population picks other clusters, its run was re-run or deleted) — say so before reading it.
    Summary-level (sizes + per-cluster means, not raw cluster assignments). Reads current on-disk
    state.

    `run` = ONE run's key (as `featuresByRun` / `profiles` name it, for the same scope) when the whole
    summary is more than you need: every section then holds only that run, and images it is not on are
    left out. An unknown key is an error listing the valid ones."""
    out = _client.get_cluster_summary(project_uid, image_uid or None, set_uid or None)
    return _one_cluster_run(out, run) if run else out


def _one_cluster_run(out: dict, run: str) -> dict:
    # A per-image entry names its run in `run` only when that is not its bare suffix (the Julia
    # `_collect_cluster_cols!`), so its key is `run`, else `suffix`.
    def key(e):
        return e.get("run") or e.get("suffix")
    images = out.get("images") or []
    profiles = out.get("profiles") or []
    valid = ({key(e) for im in images for e in im.get("clusters") or []}
             | set(out.get("featuresByRun") or {}) | set(out.get("runs") or {})
             | {p.get("run") for p in profiles})
    valid.discard(None)
    if run not in valid:
        raise ToolError(f"unknown run {run!r}; valid: {', '.join(sorted(valid)) or '(no clustering runs in scope)'}")
    kept = []
    for im in images:
        entries = [e for e in im.get("clusters") or [] if key(e) == run]
        if entries:
            kept.append({**im, "clusters": entries})
    return {
        **out,
        "images": kept,
        "featuresByRun": {k: v for k, v in (out.get("featuresByRun") or {}).items() if k == run},
        "profiles": [p for p in profiles if p.get("run") == run],
        "runs": {k: v for k, v in (out.get("runs") or {}).items() if k == run},
    }


# the per-image analysis slices of /api/analysis/spatial — one MCP tool each
_SPATIAL_SLICES = ("regionRuns", "contactStats", "patternStats", "proximityStats")


def _spatial_only(keep: str, project_uid: str, image_uid: str, set_uid: str) -> dict:
    # Orthogonal analyses share one backend route; each MCP tool returns ONLY its own slice, so an
    # LLM asking about niches doesn't get the pair matrix and vice versa. Envelope + headers kept.
    envelope = _client.get_spatial_stats(project_uid, image_uid or None, set_uid or None)
    imgs = envelope.get("images") or []
    drop = set(_SPATIAL_SLICES) - {keep}
    return {
        **{k: v for k, v in envelope.items() if k != "images"},
        "images": [{k: v for k, v in im.items() if k not in drop} for im in imgs],
    }


@_tool
def get_region_clusters(project_uid: str, image_uid: str = "", set_uid: str = "") -> dict:
    """SPATIAL REGION clustering per image — neighbourhood-composition niches. Scope with `image_uid` /
    `set_uid`; omit both for the whole project.

    A region label is "what cell types surround each cell" — orthogonal to the phenotype cluster
    (get_cluster_summary), and a cell carries both. Per image, `regionRuns` is a list, one per
    (segmentation × region run):
      `{valueName, suffix, nRegions, n, largestFrac, sizes: [{value, n, fraction}]}`.
      - `suffix` is the run id.
      - `largestFrac` near 1.0: the tissue really is mostly one niche, or a rare one is hidden in it — a run
        that gives more regions tells. A very low `nRegions` vs peers is worth flagging.
      - The reverse happens too: one large niche can come back as SEVERAL regions, so the number
        of regions is not the number of niches.
      - `composition`: how many cells of each named cell-cluster population sit in each region —
        `{popType, pops, regions, counts}`, `counts[i][j]` = cells of `pops[i]` in `regions[j]` (regions
        read by the names the user gave them). null when the segmentation has no cluster populations.
        Divide by the column total for "what is region R made of", by the row total for "where does
        this type live". Compare images by these per-image fractions, never pooled cells.
    Use this to answer "what spatial niches exist in this tissue" and "how many B cells are in which
    region"; pair with get_contact_stats for
    "who co-localises with whom". Summary-level, reads current on-disk state (region columns in the
    per-image label props)."""
    return _spatial_only("regionRuns", project_uid, image_uid, set_uid)


@_tool
def get_contact_stats(project_uid: str, image_uid: str = "", set_uid: str = "") -> dict:
    """PAIRWISE cell-type CONTACT statistics per image — which populations selectively co-localise or
    avoid each other. Scope with `image_uid` / `set_uid`; omit both for the whole project.

    Per image, `contactStats` is a list, one per neighbourStats run:
      `{suffix, graphSuffix, basis: [populations], nCells, nEdges, coverage, nPermutations, shufflePops,
      pairs: [{popA, popB, observed, expected, logOdds, zScore, pValue, significant,
      association: associated|avoided}]}`.
      - `logOdds` is the CODEX observed-vs-expected contact log-odds ratio — the EFFECT SIZE: > 0 =
        the two cell types selectively ASSOCIATE (co-localise), < 0 = they AVOID each other.
      - `zScore` / `pValue` are the SIGNIFICANCE, from `nPermutations` random relabellings of the
        same neighbour graph: they answer "is this more than a random arrangement of these cell
        types would give?". Both are null when the test was skipped (nPermutations = 0), in which
        case logOdds is descriptive only.
      - `shufflePops` non-empty = the CONDITIONAL null: only those populations' labels were shuffled,
        the rest held in place (e.g. CD69+ vs CD69− T cells shuffled, targets fixed → "do CD69+ T cells
        touch targets more than T cells in general?"). `expected` is then that null's exact mean, and
        a pair with no shuffled member has p = 1 by construction — read only pairs that involve one.
      - `pValue` cannot go below 1/(nPermutations+1), so p at that floor means "no permutation
        matched it", not p=0.
      - `coverage` is the fraction of the graph's cells that were in `basis` — a low value means
        the statistics cover a small slice of the graph.
    Use this to answer "which cell types co-localise or avoid each other, and is it real?"; pair with
    get_region_clusters for the niches those cells sit in. Summary-level, reads current on-disk
    state (spatialStats sidecars)."""
    return _spatial_only("contactStats", project_uid, image_uid, set_uid)


@_tool
def get_spatial_patterns(project_uid: str, image_uid: str = "", set_uid: str = "") -> dict:
    """ONE population's spatial PATTERN per image — is it clustered, randomly placed or spread out
    among the cells of a neighbour graph? Scope with `image_uid` / `set_uid`; omit both for the whole
    project.

    Per image, `patternStats` is a list, one per spatialPattern run:
      `{suffix, graphSuffix, nPermutations, rMax, records: [{pop, nTarget, nReference, targetFraction,
      coverage, nnObserved, nnExpected, nnRatio, zScore, pValue, significant, ceR, hullSize, nDims}]}`.
      - The REFERENCE is the graph's cells, so "random" means "spread like the cells the graph was
        built over", not uniform over the tissue. Say which graph when you report it.
      - `nnRatio` (headline): mean nearest-neighbour distance between the population's cells divided
        by its mean under random relabelling of the graph's cells. 1 = random, < 1 = clustered,
        > 1 = dispersed; `pValue` from `nPermutations` relabellings (floor 1/(n+1)).
      - `ceR` is the classic Clark–Evans R against complete spatial randomness in the graph's convex
        hull — DESCRIPTIVE only (no edge correction); quote nnRatio for the test.
      - `targetFraction` near 1 means the graph holds little but this population, so there is nothing
        to compare against.
    To compare GROUPS (e.g. treatment), compare per-image `nnRatio` across images with the image as
    the unit, not pooled cells; pair with get_image_attributes for the groups. Summary-level, reads
    current on-disk state (spatialPattern sidecars)."""
    return _spatial_only("patternStats", project_uid, image_uid, set_uid)


@_tool
def get_proximity_profiles(project_uid: str, image_uid: str = "", set_uid: str = "") -> dict:
    """Which populations sit NEAR A STRUCTURE (a germinal centre, follicle, vessel, aggregate), or
    where they peak ACROSS A REGION EDGE (tissue, follicle), in distance bands, per image. Scope with
    `image_uid` / `set_uid`; omit both for the whole project.

    Per image, `proximityStats` is a list, one per proximityProfile run:
      `{suffix, distanceSource, edgeName, maxInside, maxOutside, nPlaced, densityArea, tissueEdge,
      densityUnit, structurePops, pops, referencePops, bands, bandWidth, nStructureCells, nCounted, nReference,
      waves: [{pop, nCells, peakBand, peakLo, peakHi, peakShare, peakDensity, centroid, fwhm, onset, rank,
      waveValue}],
      records: [{pop, band, lo, hi, side?, image?, region?, n, nBand, fraction, imageFraction, log2Enrichment,
      area?, density?}]}`.
      - `distanceSource` "structure": distance to the NEAREST structure cell (centroids, µm); structure
        cells are never counted. `bands` run nearest first; the last is everything beyond the last edge.
      - `distanceSource` "regionEdge": the SIGNED distance to regionEdge run `edgeName` (negative inside,
        positive outside); bands run both sides of 0, deepest inside first, and the region's own cells
        ARE counted. A side with `maxInside`/`maxOutside` > 0 stops there (cells beyond are left out),
        else it ends in an open band. On a movie every cell-frame counts once, pooled over frames.
        `nPlaced` = counted cells in a band.
      - Density (regionEdge runs): `area` = the band's area (µm², µm³ on a stack, summed over a movie's
        frames) — over the image (`densityArea` "image") or inside tissue outline `tissueEdge` ("tissue",
        so empty slide is no area); `density` = the population's cells per mm² (mm³) of it, `densityUnit`
        says which. `densityUnit` null = no area was measured (a regionEdge run saved before shapes were,
        or an image size it could not read — the QC says which); then records carry no `area`/`density`.
      - `waves`, per population, over the CLOSED bands, read off `waveValue`: "density" when the run has
        band areas inside a tissue outline (`densityArea` "tissue"), else "share" (a share is closed: in a dense
        core everything else reads depleted; area over the whole image counts empty slide).
        `peakBand` (highest value), `centroid` (value-weighted band midpoint, µm), `fwhm` (µm of the
        adjacent bands ≥ half the peak), `onset` (µm where 10% of the cumulative value, from the inside,
        is reached), `rank` (1 = smallest centroid); `peakShare` = the share in the peak band, `peakDensity` its
        density there (only when `waveValue` is "density"). Absent on runs written before these existed.
      - Shares are of the REFERENCE cells (`referencePops`; by default `<vn>/root` of each segmentation
        holding a counted cell in that image, so it can differ between images; plus the counted cells). `nBand` = reference cells in the band. `fraction` = the
        population's share of them; `imageFraction` = its share over all bands.
        `log2Enrichment` (headline) = log2 of their ratio, pseudocount 0.5: > 0 = more of it near the
        structure than over all bands, < 0 = fewer. In a band with few cells a rare population can read > 0
        with `n` = 0 (the pseudocount): read `n` beside it. Name the reference when you report it.
      - `nCounted` = distinct cells of `pops`; `nReference` = reference cells in the bands.
      - A band with few cells (`nBand` < 20) is descriptive only.
    To compare GROUPS (e.g. treatment), compare per-image `log2Enrichment` for one population and band
    with the image as the unit, not pooled cells; pair with get_image_attributes for the groups.
    Summary-level, reads current on-disk state (proximity sidecars)."""
    return _spatial_only("proximityStats", project_uid, image_uid, set_uid)


@_tool
def get_chains(project_uid: str) -> dict:
    """The project's CHAINS (the Chains page) — the wired analysis pipelines and their runs. Use this to see the
    INTENDED pipeline (which task feeds which) and which chains were actually executed — the run log is a
    recent capped window, so a pipeline that ran earlier may have no dated steps, but its chain is here.

    Returns:
      - `templates`: `[{name, nodes: [{id, fun, scope}], edges: [{from, to}], startTargets}]` — the wired
        DAG per chain (`fun` is the task, `scope` image/set/incremental; `edges` are node→node). This is
        the configured pipeline, distinct from what the run log shows actually ran.
      - `runs`: recent chain executions, newest first — `{id, chainName, at, imageCount, nodeStatus,
        reusedNodes}`; `nodeStatus` counts node outcomes across images (done/failed/skipped/…). A run with
        `failed` nodes is a pipeline that broke partway — cross-check get_task_log. `reusedNodes` = how
        many of the `done` nodes reused an earlier run's output and ran nothing in this run
        (`done - reusedNodes` actually ran).
    Project-level (no image/set scope). Reads current on-disk state."""
    out = _client.get_chains(project_uid)
    return issue_report.note_failed_runs(
        out, any(((r or {}).get("nodeStatus") or {}).get("failed", 0) > 0 for r in out.get("runs") or []))


@_tool
def suggest_chain(project_uid: str, image_uids: list[str], keep: list[str] | None = None,
                  retrain: bool = False) -> dict:
    """A chain template built MECHANICALLY from what already ran on `image_uids` (the exemplars) — the
    same answer as the whiteboard's "From history…" dialog. Use it when the user wants the rest of
    their images processed "the same way": start from this, not from your own reading of the history.

    It takes the latest successful run of each step, wires steps by the names they read and write,
    reuses trained models, and inserts a `gate.manual_gate` step wherever a gated population is read
    (gating can't be automated — the run waits there for the user).

    Returns:
      - `template` — `{name, nodes: [{id, fn, scope, params, …}], edges, startTargets}`
      - `finalOutputs` — `[{id, fn, output, kept}]`: the end results. An exemplar's abandoned experiment
        looks the same as a kept result, so ASK which to keep; pass their ids as `keep` to rebuild.
      - `conflicts` — `[{nodeId, param, values: {imageUid: value}}]`: the exemplars used different
        values. The template holds the latest; never pick for the user — show the values and ask.
        A `null` value means that exemplar's run LEFT THE PARAM OUT (a µm default the server scales to
        each image, or a param the run predates): if the user picks it, DROP the key from the node's
        `params` — never write `param: null` (create_chain drops a null param for you, too).
      - `notReplayed` (left out, with why), `reusedModels`, `gateSteps`, `valid` + `error`.

    Follow the SAME steps as the dialog, so a chain you build and one the user builds there are
    comparable: exemplars → this tool → ask which `finalOutputs` to keep (rebuild with `keep`) → ask
    each conflict → create_chain with the template's nodes/edges as returned. Your part on top, all
    optional: explain the chain in plain language; flag a param that looks tuned to one image (a
    threshold, a diameter) or a conflict where one exemplar is the odd one out; propose a name.

    If you change ANYTHING relative to the suggestion — a node added or dropped, a param, an edge —
    list every change and why when you hand it over. An unlisted difference makes the two paths
    incomparable. Read-only; nothing here runs anything."""
    return _client.suggest_chain(project_uid, image_uids, keep, retrain)


_BRIEFING_OPEN_ENTRIES_MAX = 8    # Decision 5 — briefing carries up to this many open blackboard entries
_BRIEFING_RECENT_CAPTURES = 5     # Decision 5 — briefing carries up to this many recent captures

# Decision 9 — the two profile sections that must be filled before the briefing treats the project
# as authored. Matches the heading text seeded by _BB_PROFILE_PLACEHOLDER_BODY in
# api/src/blackboard_api.jl; keep the two in step or the newProject check will always fire.
_PROFILE_REQUIRED_SECTIONS = ("Subject", "Goal")


def _profile_section_has_content(body: str, heading: str) -> bool:
    """True if the `## <heading>` section in `body` has at least one line that isn't blank and isn't
    the seeded placeholder marker (`_(…)_` italic parenthetical). Section runs from the heading to
    the next `## ` heading or EOF. Cheap string scan — the placeholder body is <1 KiB, real profiles
    cap at 100 KiB."""
    import re
    m = re.search(rf'^##\s+{re.escape(heading)}\s*$', body, re.MULTILINE)
    if not m:
        return False
    start = m.end()
    nxt = re.search(r'^##\s+', body[start:], re.MULTILINE)
    section = body[start:start + nxt.start()] if nxt else body[start:]
    for line in section.split("\n"):
        s = line.strip()
        if not s:
            continue
        # Seeded placeholder line: `_(…)_`. Stripped, it counts as unfilled.
        if s.startswith("_(") and s.endswith(")_"):
            continue
        return True
    return False


def _profile_is_authored(profile: dict | None) -> bool:
    """Decision 9 gate: profile counts as authored iff Subject AND Goal have real content beyond the
    seeded placeholder. Missing profile ⇒ not authored (fresh project state)."""
    if not profile:
        return False
    body = profile.get("content", "") or ""
    return all(_profile_section_has_content(body, h) for h in _PROFILE_REQUIRED_SECTIONS)


# PROJECT_MEMORY_PLAN Phase 5.1 fingerprint schema version. Written into every fingerprint at
# create time so a future retrieval pass can dispatch on the schema (`v`) instead of guessing.
# Keep in step with `_BB_FINGERPRINT_VERSION` in `api/src/blackboard_api.jl`.
#   v1 (2026-09-21): channel_count + stain_classes + pipeline_stage — image-derived only
#   v2 (2026-09-21): + modality (filename regex) + tissue_context (profile-prose parse)
# v1 entries stay valid — retrieval treats missing fields as "no signal on that dimension" rather
# than requiring backfill.
_BB_FINGERPRINT_VERSION = 2

# Channel-name / filename / profile vocabulary tables. Full rationale + when to bump the schema
# lives in `docs/inventory/fingerprint_extractors.md`; keep this file and that doc in step.
_STAIN_CLASS_PATTERNS: tuple[tuple[str, str], ...] = (
    (r"^mem[-_]",           "membrane"),
    (r"^nuc[-_]",           "nucleus"),
    (r"^cyto[-_]",          "cytoplasm"),
    (r"^cd\d+[-_a-z]*",     "macrophage_or_marker"),   # CD169-Kat, CD8, CD4… — coarse "immune marker" bucket
    (r"(^|[-_])dapi",       "nucleus"),
    (r"(^|[-_])hoechst",    "nucleus"),
    (r"(^|[-_])tomato\b",   "membrane"),
    (r"(^|[-_])gfp\b",      "reporter"),
    (r"(^|[-_])rfp\b",      "reporter"),
    (r"(^|[-_])yfp\b",      "reporter"),
    (r"(^|[-_])shg\b",      "structural"),             # second-harmonic — collagen / fibre
    (r"(^|[-_])autofl",     "autofluorescence"),
)

# Filename → modality vocabulary. Applied to the basename of `oriPath` (or the display `name` if
# oriPath is absent). First match wins. `resonant` is Ailsa's `-res_` convention — see the
# inventory doc for scope + why we don't split resonant vs galvo 2P.
_MODALITY_PATTERNS: tuple[tuple[str, str], ...] = (
    (r"(^|[-_])res(?:[-_.]|$)",                        "2p"),
    (r"2p|two[-_]?photon|multiphoton",                 "2p"),
    (r"confocal|(^|[-_])conf(?:[-_.]|$)",              "confocal"),
    (r"spinning[-_]?disk|(^|[-_])(sdc|csu)(?:[-_.]|$)","spinning_disk"),
    (r"light[-_]?sheet|(^|[-_])(lsfm|spim)(?:[-_.]|$)","lightsheet"),
    (r"widefield|(^|[-_])wf(?:[-_.]|$)",               "widefield"),
)

# Profile-prose → tissue-context vocabulary. Case-insensitive substring search over the profile
# entry's Subject SECTION only (grepping the whole body catches copy-pasted references from
# unrelated entries and fires the wrong bucket).
_TISSUE_PATTERNS: tuple[tuple[str, str], ...] = (
    (r"germinal cent(?:re|er)|\bgc\b",              "germinal_centre"),
    (r"lymph node|\bln\b",                          "lymph_node"),
    (r"spleen|splenic",                             "spleen"),
    (r"liver|hepatic",                              "liver"),
    (r"kidney|renal",                               "kidney"),
    (r"gut|intestin|small bowel|colon",             "gut"),
    (r"skin|dermal|epiderm",                        "skin"),
    (r"lung|pulmonary|alveol",                      "lung"),
    (r"bone marrow|\bbm\b",                         "bone_marrow"),
    (r"brain|cortex|cerebell",                      "brain"),
    (r"thymus|thymic",                              "thymus"),
)


def _classify_stain(name: str) -> str:
    """Map a channel name to a coarse stain-class label. Unknown ⇒ "unknown" — that's a signal
    ("this project's naming convention isn't in the map"), not a bug. The class list is deliberately
    coarse (membrane / nucleus / macrophage_or_marker / …); fingerprint retrieval matches on classes,
    not raw names, so a project using `plasma-TOM` and a project using `mem-TOM` both hit "membrane"
    without needing a per-lab dictionary.
    """
    import re
    if not name:
        return "unknown"
    s = name.strip().lower()
    for pattern, klass in _STAIN_CLASS_PATTERNS:
        if re.search(pattern, s):
            return klass
    return "unknown"


def _classify_modality(image_info: dict) -> str:
    """Map an image's filename (basename of `oriPath`, then `name` fallback) to a coarse
    acquisition-modality label. Same discipline as `_classify_stain`: first match wins,
    "unknown" means "convention not in the map yet", not an error. OME `Instrument` isn't
    preserved on import (extraMeta empty), so filename is the only signal we have."""
    import os
    import re
    ori = image_info.get("oriPath") or image_info.get("name") or ""
    if not isinstance(ori, str) or not ori:
        return "unknown"
    base = os.path.basename(ori).lower()
    for pattern, modality in _MODALITY_PATTERNS:
        if re.search(pattern, base):
            return modality
    return "unknown"


# Profile Subject section is where "what this data is — tissue + preparation" lives; see
# `_BB_PROFILE_PLACEHOLDER_BODY` in `api/src/blackboard_api.jl`.
_PROFILE_SUBJECT_HEADING = "Subject"


def _profile_subject_text(profile_content: str) -> str:
    """Slice a profile body down to the Subject section (heading text only). Returns "" if the
    section is missing or contains only the seeded placeholder — matches the discipline used by
    `_profile_section_has_content` (both live off the same profile shape)."""
    import re
    if not profile_content:
        return ""
    lines = profile_content.split("\n")
    out: list[str] = []
    in_section = False
    heading_re = re.compile(r"^#{1,6}\s+(.+?)\s*$")
    for line in lines:
        m = heading_re.match(line)
        if m:
            in_section = m.group(1).strip().lower() == _PROFILE_SUBJECT_HEADING.lower()
            continue
        if in_section:
            s = line.strip()
            if not s or (s.startswith("_(") and s.endswith(")_")):
                # seeded placeholder line — treated as no content, same as _profile_section_has_content
                continue
            out.append(s)
    return " ".join(out)


def _infer_tissue_context(profile_content: str | None) -> str | None:
    """Scan the profile's Subject section for a coarse tissue-context label. Returns the first
    match or None (no match / no profile / seeded placeholder only). None → the fingerprint field
    is left ABSENT (not stamped as "unknown") because a profile that hasn't been authored yet is
    a different signal from "authored, tissue not in vocab"."""
    import re
    if not profile_content:
        return None
    subject = _profile_subject_text(profile_content).lower()
    if not subject:
        return None
    for pattern, tissue in _TISSUE_PATTERNS:
        if re.search(pattern, subject):
            return tissue
    return "unknown"


def _load_profile_content(project_uid: str) -> str | None:
    """Read the project's profile entry body. Returns None on any read failure — the caller
    treats that as "no profile parse available" and leaves the field absent from the fingerprint.
    Kept as a helper so `_infer_fingerprint` doesn't grow a nested try/except."""
    try:
        entry = _client.read_blackboard_entry(project_uid, "profile").get("entry", {})
    except Exception:
        return None
    return entry.get("content", "") or ""


def _infer_fingerprint(project_uid: str, image_uid: str | None) -> dict | None:
    """Snapshot the entry's context into a Blackboard-entry fingerprint (PROJECT_MEMORY_PLAN P5.1
    + P5.2). Returns None ONLY when `image_uid` is missing / unresolvable — the entry is still
    created, just without a fingerprint.

    Fields (v2 — 2026-09-21):
      - `v`               — schema version, always `_BB_FINGERPRINT_VERSION`
      - `channel_count`   — from `sizeC`                              [v1]
      - `stain_classes`   — sorted, de-duped `_classify_stain(names)` [v1]
      - `pipeline_stage`  — from `activeValueName`                    [v1]
      - `modality`        — `_classify_modality(image_info)`          [v2, absent if "unknown"]
      - `tissue_context`  — `_infer_tissue_context(profile.subject)`  [v2, absent if missing]

    v1 entries on disk stay valid — retrieval treats an absent v2 field as "no signal on that
    dimension" rather than requiring a backfill. Modality / tissue are OMITTED when they resolve
    to "unknown"/None; a fingerprint with just `v` records the intent ("this entry was created
    with an image in mind") even when every dimension is silent.
    """
    if not image_uid:
        return None
    try:
        info = _client.get_image_meta(project_uid, image_uid).get("image", {})
    except Exception:
        return None
    if not info:
        return None
    channels = info.get("channelNames") or []
    classes = sorted({_classify_stain(c) for c in channels if isinstance(c, str)})
    fp: dict = {"v": _BB_FINGERPRINT_VERSION}
    size_c = info.get("sizeC")
    if isinstance(size_c, int) and size_c > 0:
        fp["channel_count"] = size_c
    if classes:
        fp["stain_classes"] = classes
    stage = info.get("activeValueName")
    if isinstance(stage, str) and stage:
        fp["pipeline_stage"] = stage
    # v2 additions: modality from filename, tissue from profile prose. Both absent-when-unknown so
    # a bucket keyed on `(modality=None, tissue=None)` doesn't collect every under-annotated entry
    # in the project into a single false cluster.
    modality = _classify_modality(info)
    if modality and modality != "unknown":
        fp["modality"] = modality
    tissue = _infer_tissue_context(_load_profile_content(project_uid))
    if tissue and tissue != "unknown":
        fp["tissue_context"] = tissue
    return fp


# PROJECT_MEMORY_PLAN Decision 5 — a bucket needs at least this many `bad`-tagged entries before
# it surfaces as a guardrail. Below threshold means "one-off failure, no pattern yet"; above
# threshold means "we've hit this shape ≥N times and it should influence the next proposal."
# Kept at N=3 (the archived brainstorm's D5) — one is coincidence, two is a hint, three is a
# pattern. Below-threshold buckets stay silent so the briefing doesn't cry wolf on a small corpus.
_GUARDRAIL_MIN_ENTRIES = 3

# Cap on the guardrail entries returned per bucket. If a bucket has hundreds of members, the
# briefing shouldn't dump every note — Claude only needs enough context to know the shape of the
# failure. The most-recent-first ordering keeps the surfaced entries the freshest.
_GUARDRAIL_ENTRIES_PER_BUCKET_MAX = 6


def _fingerprint_bucket_key(fp: dict) -> str:
    """Canonical string key for grouping fingerprints. A bucket is defined by the exact combination
    of (modality, tissue_context, pipeline_stage, stain_classes, channel_count); a field absent
    from the fingerprint becomes "*" so a v1 entry (no modality) can still bucket with a v2 entry
    whose modality resolved to "unknown" (also dropped from the stored fp).

    Deliberately exact match, not fuzzy: a two-attempt "hit this before" surface is cheap to
    read and easy for the user to eyeball. A fuzzy similarity function is a follow-up if exact
    matching fragments the corpus too much in practice.
    """
    parts = [
        str(fp.get("modality", "*")),
        str(fp.get("tissue_context", "*")),
        str(fp.get("pipeline_stage", "*")),
        ",".join(fp.get("stain_classes", []) or []) or "*",
        str(fp.get("channel_count", "*")),
    ]
    return "|".join(parts)


def _mine_guardrails(entries: list[dict],
                     min_entries: int = _GUARDRAIL_MIN_ENTRIES) -> list[dict]:
    """Group entries with BOTH a `bad` outcome AND a fingerprint by canonical bucket key; return
    clusters that clear the recurrence threshold. Each cluster:
        `{bucket, fingerprint, count, entries: [{entryId, title, note, taggedAt}]}`
    where `fingerprint` is the first fingerprint that landed in the bucket (representative — all
    fingerprints in a bucket share the same bucket key by construction).

    Intra-project only — the caller feeds one project's entries at a time (PROJECT_MEMORY_PLAN
    D8 defers cross-project federation to `IMMUNEMAP_IMPORT_PLAN`). Entries without a fingerprint
    (legacy pre-P5.1, or created without an `image_uid`) are ignored — nothing to bucket against.
    """
    from collections import defaultdict
    buckets: dict[str, list[dict]] = defaultdict(list)
    representative: dict[str, dict] = {}
    for e in entries:
        outcome = e.get("outcome")
        if not (isinstance(outcome, dict) and outcome.get("verdict") == "bad"):
            continue
        fp = e.get("fingerprint")
        if not isinstance(fp, dict):
            continue
        key = _fingerprint_bucket_key(fp)
        buckets[key].append({
            "entryId":  e.get("entryId", ""),
            "title":    e.get("title", ""),
            "note":     outcome.get("note", ""),
            "taggedAt": outcome.get("taggedAt", ""),
        })
        representative.setdefault(key, fp)
    out: list[dict] = []
    for key, members in sorted(buckets.items()):
        if len(members) < min_entries:
            continue
        # Newest first inside a bucket — a fresh recurrence is more informative than a stale one,
        # and the cap keeps the briefing readable.
        members.sort(key=lambda m: m.get("taggedAt", ""), reverse=True)
        out.append({
            "bucket":      key,
            "fingerprint": representative[key],
            "count":       len(members),
            "entries":     members[:_GUARDRAIL_ENTRIES_PER_BUCKET_MAX],
        })
    return out


def _outcome_rank(outcome) -> int:
    """PROJECT_MEMORY_PLAN Decision 12 tiebreak: `bad` < `good` < untagged.
    A `bad` verdict is a known trap a future session must see BEFORE proposing on the same topic —
    it sorts first so the top of any bucket (briefing open-entries, search results) leads with it.
    Untagged means "no signal" (Decision 11 D4) and sits below any explicit verdict.
    Accepts the wire dict (`{verdict, note, taggedAt}`), a bare verdict string, or `None`/missing.
    Mirrors `_bb_outcome_rank` in `api/src/blackboard_api.jl`; keep the two in step.
    """
    if isinstance(outcome, dict):
        verdict = outcome.get("verdict", "")
    elif isinstance(outcome, str):
        verdict = outcome
    else:
        verdict = ""
    return {"bad": 0, "good": 1}.get(verdict, 2)


def _memory_briefing_slice(project_uid: str) -> dict:
    """Compose the PROJECT_MEMORY_PLAN Decision 5 briefing slice: profile body + open Blackboard
    entries + last N captures. Split out so `get_session_briefing` stays legible, and so each
    upstream call's failure degrades independently rather than blanking the whole memory slice.
    Every field's default is empty/None — a fresh project with no memory yet gets an honest shape,
    not a placeholder.
    """
    profile = None
    open_entries: list[dict] = []
    try:
        entries = _client.list_blackboard_entries(project_uid).get("entries", [])
    except Exception:
        entries = []
    for entry in entries:
        entry_id = entry.get("entryId")
        if entry_id == "profile":
            # Fetch the full body — the profile is the "what is this project" record; a truncated
            # snippet would defeat the point. It's capped at 100 KiB per Blackboard invariants.
            try:
                full = _client.read_blackboard_entry(project_uid, "profile")
                body = full.get("entry", {})
                profile = {
                    "content":   body.get("content", ""),
                    "updatedAt": body.get("updatedAt", ""),
                    "status":    body.get("status", "open"),
                }
            except Exception:
                profile = None
            continue
        if entry.get("status", "open") != "open":
            continue
        row = {
            "entryId":          entry_id,
            "title":            entry.get("title", ""),
            "updatedAt":        entry.get("updatedAt", ""),
            "attachmentsCount": entry.get("attachmentsCount", 0),
        }
        # Decision 12 — surface `outcome` on the open-entries slice so Claude can lead with a
        # `bad`-tagged thread instead of proposing on top of something known-wrong. Absent on
        # untagged rows (matches the list API's absent-when-untagged shape).
        outcome = entry.get("outcome")
        if outcome:
            row["outcome"] = outcome
        # AGENT_RUN_REVIEW_PLAN P4 — an entry a person marked as lab knowledge for this project.
        if entry.get("knowledge"):
            row["knowledge"] = True
        open_entries.append(row)
    # Decision 12 tiebreak — sort open entries by outcome rank (bad < good < untagged) with the
    # incoming list order as the stable secondary key (already newest-first from the list API).
    # Applied BEFORE the cap so a `bad`-tagged entry at position 9 of the list still lands in
    # the top-8 briefing slice instead of getting truncated off.
    # Lab knowledge leads: it is what a person wrote down for every session on this project.
    open_entries.sort(key=lambda r: (not r.get("knowledge"), _outcome_rank(r.get("outcome"))))
    open_entries = open_entries[:_BRIEFING_OPEN_ENTRIES_MAX]

    try:
        captures = _client.get_recent_captures(
            project_uid, _BRIEFING_RECENT_CAPTURES).get("items", [])[:_BRIEFING_RECENT_CAPTURES]
    except Exception:
        captures = []
    recent_captures = [{
        "captureId": c.get("captureId"),
        "createdAt": c.get("createdAt"),
        "surface":   c.get("surface"),
    } for c in captures]

    # PROJECT_MEMORY_PLAN P5.2 — guardrails. Mine the FULL entries list (not just open ones), since
    # a `bad`-tagged entry that's since been resolved/parked is still a known trap. Empty when no
    # bucket clears the recurrence threshold — a fresh project reads clean.
    guardrails = _mine_guardrails(entries)

    # Claim recital — the open claims re-checked against the current record (nothing written).
    try:
        open_claims = _client.get_open_claims(project_uid).get("claims", [])[:_BRIEFING_OPEN_ENTRIES_MAX]
    except Exception:
        open_claims = []

    return {
        # PROJECT_MEMORY_PLAN Decision 9 — newProject is TRUE when the profile hasn't been filled
        # in past its seeded placeholder (Subject + Goal are what the briefing enforces). Guidance
        # tells Claude to greet + ask before proposing anything in that state.
        "newProject":            not _profile_is_authored(profile),
        "profile":               profile,
        "openBlackboardEntries": open_entries,
        "recentCaptures":        recent_captures,
        "guardrails":            guardrails,
        "openClaims":            open_claims,
    }


@_tool
def get_session_briefing(project_uid: str) -> dict:
    """Startup context for THIS session — call this FIRST when a chat begins, so you're oriented without
    the user re-explaining. Returns:
      - `projectName`, `imageCount`, `excludedCount` (how many of them are EXCLUDED from analysis —
        subtract before quoting a cohort size)
      - `flagged`: images with a warn/fail QC finding (same source as the app's image table) —
        `[{uid, name, worst: warn|fail, included, findings: [{level, short, fun}]}]`.
        **`included: false` means the user already dropped that image** — do not lead with its
        anomalies; they are usually WHY it was dropped. Lead with the flagged images that still count,
        and mention the excluded ones as already handled.
        `fun` is the task whose QC banked the finding: check it before believing a number. A probe or
        example module banking a hardcoded threshold looks exactly like a real pipeline finding
        otherwise ("4 images measured 0 cells" once came from a test probe, not segmentation).
      - `profile`: the project's Blackboard profile entry —
        `{content, updatedAt, status}` — full markdown body, capped at 100 KiB. `null` if the
        project has no blackboard yet (it will after the first list_blackboard_entries call, so this
        is usually a fresh-project state). READ IT — this is what the profile exists for; don't
        skip past it.
      - `newProject` (bool): TRUE when the profile hasn't been filled in past its seeded
        placeholder (Subject and Goal are the two required sections). When TRUE, don't
        propose anything until you've greeted the user and asked them to describe subject + goal;
        a briefing with no signal to lean on is worse than one that admits it needs signal.
      - `openBlackboardEntries`: up to 8 entries with status="open" — `[{entryId, title,
        updatedAt, attachmentsCount, outcome?, knowledge?}]`. What's currently on the table across
        sessions. `knowledge: true` marks lab knowledge the user wrote down for this project; those
        come first. Then by outcome: `bad`-tagged first, then `good`, then
        untagged; newer-first within each group. Reach for `read_blackboard_entry` on any that
        look relevant to what the user is about to ask; if a row carries `outcome.verdict:
        "bad"`, its `outcome.note` is what a prior session learned went wrong — lead with it.
      - `openClaims`: claims the user stated (state_claim), each re-checked against the CURRENT
        record — `[{entryId, title, round, open: [{sectionId, short}], closed: [sectionId], new:
        [short]}]`. `closed` findings no longer apply (the analysis changed): say so. `open` ones
        still do: raise them before building on the claim. Nothing here is written until the
        claim is restated.
      - `recentCaptures`: up to 5 shared frames, newest-first — `[{captureId, createdAt, surface}]`.
        Same shape as `get_recent_captures` minus the address (call `get_capture(captureId)` for
        the address + pixels when a specific one matters).

      - `guidance`: HOW TO WORK WITH THIS PROJECT — the disciplines that span tools (what to check
        before proposing any figure or cross-image comparison, and the rules for the few things you can
        write). Read it before you propose anything; it is written to be followed, not summarised.

    Deliberately DROPPED from the default response: the 7-day
    lab-log slice. The lab-log is a chronological record whose value is post-hoc; the durable
    "what's on the table" signal now comes from open Blackboard entries. `read_lab_log(project_uid)`
    is still available for the chronological view when a specific question needs it.

    Use this to open with what matters ("3 of 12 images flagged; 2 have too few tracks; profile
    says CD169 macrophages under MERTK KO — is that still the focus today?") and to pick up where
    the last session left off (open Blackboard entries + profile). Then ask the user which
    direction to take. Read-only."""
    # The guidance rides along with the briefing rather than sitting in the server instructions: it is
    # ~600 words that only matter once a session actually opens a project, and the observer is
    # registered user-scope, so in the instructions it would be in context for every unrelated `claude`
    # session on the machine. Server-side, not pasted by the user — that is the whole point (see
    # guidance.py). Merged into the response so one call orients AND briefs.
    base = _client.get_session_briefing(project_uid)
    # PROJECT_MEMORY_PLAN Decision 5 — recentLabLog drops out of the default; the durable memory
    # comes from the profile + open Blackboard entries. read_lab_log still serves the chronological
    # view on demand.
    base.pop("recentLabLog", None)
    return {**base, **_memory_briefing_slice(project_uid), "guidance": BRIEFING_GUIDANCE}


@_tool
def get_labarchives_context(project_uid: str) -> dict:
    """The project's LabArchives (ELN) context IN FULL — what the experiment is, as recorded in the
    lab notebook. The session briefing carries only the section headings + gaps; call this when you
    need the text.

    Returns `{source: {notebookName, url, …}, syncedAt, sections: [{heading, lines, sourceDate, url}],
    cohort: [{attr, value, n}], gaps: [{attr, value, declared, present}]}`.

    `gaps` is the important part and is DERIVED live, never stored: arms the ELN says exist that the
    project has no images for. Image attribute levels come from the images PRESENT, so a deleted arm
    leaves no trace inside cecelia — the ELN is the only record that the comparison was ever planned.
    Treat a gap as a real absence, but NOT as an error: it can mean not-yet-imaged, failed QC, or
    deliberately dropped, and those are indistinguishable from here. Ask, don't assume — and when the
    user explains it, append that reason with append_lab_log(source="labarchives").

    Empty (`present: false`) simply means nobody has linked a notebook to this project yet. Read-only."""
    return _client.get_labarchives_context(project_uid)


@_tool
def get_repl_api() -> dict:
    """The Cecelia REPL / notebook data-access surface — read THIS before writing any `using Cecelia`
    code (a Pluto notebook, a REPL snippet). It is the ground truth for the interface; do not guess
    function names or signatures.

    Returns:
      - `api`: `[{name, exported, documented, doc}]` — the notebook-safe read accessors
        (load_project, images, image, pop_df, label_props + the fluent view, track_props,
        plot_summary_data, …) with their LIVE docstrings (signatures + kwargs). Generated by
        introspecting the running package, so it can never be stale.
      - `doc`: the docs/REPL.md cookbook — the load→navigate→read idiom, the `|>` label-props chain,
        and the NOTEBOOK WRITE RULES (figures/CSV only; never .h5ad / QC store / lab log / ccid.json).

    Population paths/types are project-specific — get those from get_populations, not here. This tool is
    project-independent (the interface is the same for every project). Read-only."""
    return _client.get_repl_api()


# The in-app guides and recipes as text — rendered from frontend/src/lib/guides by guideText.ts and
# committed beside this file (a vitest file snapshot keeps the copy in step with the source).
_GUIDES_PATH = os.path.join(os.path.dirname(__file__), "guides.json")


@_tool
def get_guide(guide_id: str = "") -> dict:
    """The app's own how-to: the same guides and recipes a user follows in Cecelia's Guides dialog.

    Without `guide_id`: the catalogue `[{id, kind, title, summary}]`. `kind` "recipe" is a whole
    pipeline for one kind of data (e.g. "intravital-timelapse"), with each step's reason and every
    guide it uses inlined; "guide" is one page or task; "dataset-call" is a capability waiting only for
    a real dataset, to build it or to test a built one — its text says what data would do and gives the issue link;
    "request" (`request-a-feature`) is the feature-request form for everything else; "plots"
    (`which-plot`) is every plot and view with the question it answers, its page, charts and how to make
    it — the place to answer "how do I plot X?". With `guide_id`: `{id, kind, title, text}`,
    the text as Markdown. Task guides name the function they run (`Runs: segment.coastalMeasure`)
    and the parameters worth setting. The steps are written for the GUI ("pick it from the
    dropdown"); the function name and parameters are what a REPL / run_task caller needs.
    Project-independent. Read-only."""
    with open(_GUIDES_PATH, encoding="utf-8") as f:
        entries = json.load(f)
    if not guide_id:
        return {"guides": [{k: e[k] for k in ("id", "kind", "title", "summary")} for e in entries]}
    for e in entries:
        if e["id"] == guide_id:
            return {k: e[k] for k in ("id", "kind", "title", "text")}
    raise ToolError(f"no guide {guide_id!r}; known: {', '.join(e['id'] for e in entries)}")


# Acquisition knowledge, one file per layer so a microscope or an imaging technology is added without
# touching code (docs/todo/MICROSCOPE_PROFILES_PLAN.md): `technologies/<id>.json` (stages, symptoms,
# checks, cited sources — what the light path is), `scopes/<id>.json` (one microscope model: its
# technology and its names for the features that fix a stage), `modes/<id>.json` (an acquisition mode
# on top of any technology — cyclic multiplex: its own symptoms), `sources.json` (shared citations).
# Hand-written, committed beside this file (docs/todo/ACQUISITION_ADVISOR_PLAN.md → P3).
_ACQUISITION_KNOWLEDGE_DIR = os.path.join(os.path.dirname(__file__), "acquisition_knowledge")


def _knowledge_files(kind: str) -> list[dict]:
    d = os.path.join(_ACQUISITION_KNOWLEDGE_DIR, kind)
    out = []
    for name in sorted(os.listdir(d)):
        if name.endswith(".json"):
            with open(os.path.join(d, name), encoding="utf-8") as f:
                out.append(json.load(f))
    return out


def acquisition_technologies() -> dict[str, dict]:
    """Every technology file, resolved: one with `extends` takes its base's stages, replaces the ones
    it lists by key, and orders them by its `stageOrder` — so a variant (Airyscan on confocal) states
    only what differs, and the shared advice is written once."""
    raw = {t["technology"]: t for t in _knowledge_files("technologies")}

    def resolve(name: str, seen: tuple = ()) -> dict:
        t = raw[name]
        base_name = t.get("extends")
        if not base_name:
            return t
        if base_name in seen or base_name not in raw:
            raise ValueError(f"technology {name!r} extends unknown or circular {base_name!r}")
        base = resolve(base_name, seen + (name,))
        by_key = {st["key"]: st for st in base["stages"]} | {st["key"]: st for st in t["stages"]}
        order = t.get("stageOrder") or [st["key"] for st in base["stages"]]
        return {**t, "stages": [by_key[k] for k in order]}

    return {name: resolve(name) for name in raw}


@_tool
def get_acquisition_knowledge(system: str = "", technology: str = "", modes: list[str] | None = None) -> dict:
    """Acquisition knowledge for reading an image's acquisition, per imaging technology (two-photon,
    confocal, airyscan, widefield, ...). Pass BOTH from get_image_info's `acquisition`:
    `system` (e.g. "FV4000", "LSM 980") and `technology` — one microscope can run several (an LSM 980
    does confocal and Airyscan), and the image's own technology picks the advice. With only `system`,
    its profile's first technology is used; with only `technology`, every profile running it. With neither, returns the index —
    which technologies and microscopes have knowledge — and nothing else.

    Resolved, it returns that technology's light-path `stages` (keys match get_image_info's settings and
    the metadata dialog) with what each does and its `symptoms` — each with `explanation`, `check` (which
    recorded setting or measured number shows it), `alternatives` (other causes, often biology),
    `sources` (ids into `sources`, with DOIs) and `qcCodes` (the task QC finding codes that measure it —
    get_qc_metrics). `scopes` gives the matching microscope's name for the feature that fixes a stage
    (e.g. FV4000 → Bright Z), `verified: false` until a facility confirms it — say so when you pass one
    on — and `seenInFiles`, what the lab's own files record for it. A system with no profile returns
    `unknownSystem`: do not borrow another technology's advice for it. `modes` — get_image_info's
    `acquisition.modes` (e.g. ["tiled", "cyclic"]) — adds `modes`: the symptoms of each acquisition mode
    that has knowledge (cyclic multiplex: blank cycles and AF the scanner subtracted, cycle
    registration, tissue lost over cycles), same shape as a stage's symptoms; they apply on top of the
    technology's. Project-independent. Read-only."""
    techs = acquisition_technologies()
    scopes = _knowledge_files("scopes")
    mode_files = {m["mode"]: m for m in _knowledge_files("modes")}
    index = {"technologies": [{"technology": k, "summary": t["summary"]} for k, t in techs.items()],
             "microscopes": [{"system": s["system"], "technologies": s["technologies"]} for s in scopes],
             "modes": [{"mode": k, "summary": m["summary"]} for k, m in mode_files.items()]}
    wanted = [m for m in (str(x).lower() for x in (modes or [])) if m in mode_files]
    matched = [s for s in scopes if system and s["system"].lower() == system.lower()]
    tech = technology.lower() or (matched[0]["technologies"][0] if matched else "")
    with open(os.path.join(_ACQUISITION_KNOWLEDGE_DIR, "sources.json"), encoding="utf-8") as f:
        sources = json.load(f)
    mode_out = [mode_files[m] for m in wanted]
    mode_cited = {sid for m in mode_out for sym in m["symptoms"] for sid in sym["sources"]}
    if tech not in techs:
        out = dict(index)
        if mode_out:
            out["modes"] = mode_out
            out["sources"] = {k: v for k, v in sources.items() if k in mode_cited}
            out["available"] = index
        if system and not matched:
            out["unknownSystem"] = system
        if technology:
            out["unknownTechnology"] = technology
        return out
    t = techs[tech]
    cited = {sid for st in t["stages"] for sym in st["symptoms"] for sid in sym["sources"]} | mode_cited
    out = {
        "technology": tech, "summary": t["summary"], "status": t["status"], "stages": t["stages"],
        "sources": {k: v for k, v in sources.items() if k in cited},
        "scopes": [s for s in (matched if system else scopes) if tech in s["technologies"]],
        "available": index,
    }
    if mode_out:
        out["modes"] = mode_out
    if system and not matched:
        out["unknownSystem"] = system
    return out


@_tool
def read_lab_log(project_uid: str) -> str:
    """The full lab-log markdown for the project — the accumulated cross-session memory."""
    return _client.read_lab_log(project_uid).get("content", "")


@_tool
def list_notebooks(project_uid: str) -> dict:
    """List a project's notebooks (name, file, description, current version) plus the shipped examples.
    Use it to find the `file` for get_notebook / set_notebook_description when the user refers to a
    notebook by name.

    `keptAnalyses` lists the project's kept analyses (promote_scratch: Python kept as module
    `analysis.<name>`), one entry per run: `{name, run, outDir, finished, images, files, at, sha256}`
    (`sha256`: the code the run ran, when its run log still has it). Their
    tables are in `outDir`; `finished: false` = the run never finished and its tables are partial."""
    return _client.list_notebooks(project_uid)


@_tool
def get_notebook(project_uid: str, file: str) -> dict:
    """Read a notebook's CURRENT Pluto source — including the user's own edits — so you can help when
    they're stuck ("can you have a look?"). Returns {file, scope, content}. `file` is the notebook
    filename (from list_notebooks / create_notebook, e.g. "speed.jl").

    TEACHING FLOW — the user is likely new to Julia. Read the source, explain what's wrong in plain
    terms, and walk them through the fix so they learn to do it themselves; suggest corrected cells for
    them to paste. Do NOT overwrite their notebook. If they ask you to make the changes for them,
    default to creating a NEW notebook version with create_notebook (a new name, e.g. "<name>-v2") and
    tell them first: "I'll make a new notebook version." — the original and their edits stay intact."""
    return _client.get_notebook(project_uid, file)


@_tool
def append_lab_log(project_uid: str, lines: list[str], source: str = "claude") -> dict:
    """Append a dated, tagged entry to the lab log. Append-only — never edits existing content.

    `lines` is one or more markdown lines. `source` picks the author tag, and is a CLOSED set:
      - `claude` (default) → `[Claude]` — your own reasoning, observations, methodology notes.
      - `labarchives` → `[LabArchives]` — a CHANGE sourced from the ELN. Use this only for a delta
        (a new page, an edited protocol, a cohort that moved) or for a human's explanation of a gap.
        The tag is a provenance claim, so the server REJECTS it (409) on a project with no notebook
        linked — call set_labarchives_context first, or append as `claude`.
        The current state belongs in set_labarchives_context, NOT in a log entry: the log is the
        dated record of what changed, the sidecar is what is true now.

    One of the writes the observer can make (with set_labarchives_context, create_notebook and
    set_notebook_description); all are non-destructive to project data.
    """
    author = LAB_LOG_SOURCES.get(str(source).strip().lower())
    if author is None:
        return {"error": f"unknown source {source!r}; expected one of {sorted(LAB_LOG_SOURCES)}"}
    lines, fixed = repair_lines(lines)
    return _noting_repairs(_client.append_lab_log(project_uid, author, lines),
                           ["lines"] if fixed else [])


@_tool
def set_labarchives_context(project_uid: str, source: dict, sections: list,
                            cohort: list | None = None) -> dict:
    """REPLACE the project's LabArchives context sidecar — the experimental background a future
    session (and the app's lab-log panel) reads to get oriented.

    Cecelia CANNOT read LabArchives itself: the connector is authenticated in the user's own Claude
    session, and the backend deliberately holds no credentials. So you are the sync — read the ELN
    with the LabArchives tools, then call this. A session with no LabArchives access still gets the
    context, because it reads what you stored here.

    - `source`: `{notebookId, notebookName, url, pageIds: [...]}` — the notebook/page(s) this came
      from. Set it EXPLICITLY from what the user pointed you at; never guess a notebook from the
      project name (searching one project name across a notebook returned 175 hits spanning 8 years).
    - `sections`: `[{heading, lines: [...], sourceDate, url}]` — the orientation, in a few short
      lines per section (Setup / Question / Protocol / Raw data). Max 12 sections, 12 lines each.
      Summarise; do not paste notebook pages.
    - `cohort`: `[{attr, value, n}]` — the experimental design AS THE ELN DECLARES IT, keyed to the
      project's image attributes (e.g. `{"attr": "Treatment", "value": "WT", "n": 6}`). This is what
      makes the gap check work, so include it whenever the notebook states a cohort — cecelia diffs
      it against the images and derives what's missing.

    This REPLACES the sidecar (it mirrors the ELN as of now; a merge would let a deleted section
    linger). It never touches the lab log — record a CHANGE there separately with
    append_lab_log(source="labarchives"). Confirm with the user before the first sync of a project."""
    fixed = False
    if isinstance(sections, list):
        repaired_sections = []
        for sec in sections:
            if isinstance(sec, dict) and "lines" in sec:
                new_lines, did = repair_lines(sec["lines"])
                fixed = fixed or did
                sec = {**sec, "lines": new_lines}
            repaired_sections.append(sec)
        sections = repaired_sections
    return _noting_repairs(
        _client.set_labarchives_context(project_uid, source, sections, cohort or []),
        ["sections.lines"] if fixed else [])


@_tool
def list_blackboard_entries(project_uid: str) -> dict:
    """List this project's BLACKBOARD entries — shared thinking the user and you have iterated on
    across sessions, one entry per topic (Markdown + attached captureIds). Returns newest-first
    `{entries: [{entryId, title, current, updatedAt, attachmentsCount, status}]}`. Use before
    writing a new entry so you extend the topic the user already opened instead of creating a
    parallel one.

    `status` is one of `open` (still on the table), `resolved` (topic settled, entry kept as record),
    `parked` (deliberately set aside). The reserved entry `entryId="profile"` is auto-created and
    sorts to the top — it's the project's durable "what is this project" record (subject, cohort,
    goal, key channels). Read it FIRST when you open a project so you don't rediscover context
    the profile already carries. Update it via `revise_blackboard_entry` as your understanding
    deepens; retire a done thread via `set_blackboard_status(..., "resolved")`.

    Distinct from CHAINS (executable pipelines) and NOTEBOOKS (analysis code) — a blackboard entry
    is prose + diagrams; nothing here starts work."""
    return _client.list_blackboard_entries(project_uid)


@_tool
def read_blackboard_entry(project_uid: str, entry_id: str, version: int | None = None) -> dict:
    """Read a BLACKBOARD entry's current Markdown (or a snapshotted `version`). Returns
    `{entry: {entryId, title, content, current, updatedAt, versions, attachments, status}}`.
    `content` is the Markdown; `versions` is the list of snapshot ids you can pass to `version=`
    to read an older revision. `status` (open|resolved|parked) describes the LIVE entry — it's
    entry-level metadata, not versioned per snapshot, so a `version=` read returns the CURRENT
    status either way. Reach for this before `revise_blackboard_entry` so you propose the change
    on top of what actually exists, not a memory of it. `entry_id="profile"` reads the project's
    profile entry (auto-created, one per project)."""
    return _client.read_blackboard_entry(project_uid, entry_id, version)


@_tool
def create_blackboard_entry(project_uid: str, title: str, content_md: str,
                            attach_capture_ids: list[str] | None = None,
                            image_uid: str | None = None,
                            kiwi_refs: dict | None = None) -> dict:
    """Create a new BLACKBOARD entry — a shared idea worth keeping across sessions. Distinct from a
    CHAIN (executable, needs the user to Run) and a NOTEBOOK (analysis code the user opens and
    edits). This is prose + Mermaid diagrams (triple-backtick `mermaid` fences render on the
    frontend); nothing here starts work.

    `title` — ONE short label (capped at 200 chars); shown in the entries list and Kiwi.
    `content_md` — Markdown body, ≤ 100 KiB, with real line breaks (not `\\n` escapes). Attach
    captured frames by id when the visual is load-bearing: `attach_capture_ids=[capX, capY]` — an unknown id is silently dropped (validated
    against the captures on disk at write time), so a stale reference doesn't fail the write. Two or
    more claims the user could judge separately: one `### s01 · <claim>` heading each (`s02`, …) —
    each section gets its own good / bad / unsure verdict.
    `image_uid` — optional; when the entry is ABOUT a specific image, pass its uid so a small
    context fingerprint (channel count, stain classes, pipeline stage) is snapshotted into the
    entry's meta. Set once at create; if the image is unknown or unresolvable, the entry is still
    created — the fingerprint is best-effort, not a gate.
    `kiwi_refs` — optional per-ref sidecar for a saved
    Kiwi turn: a `{refKey: {ref, label, snapshot?, savedAt}}` map keyed by canonical refKey. Only
    the six fragile ref kinds (population/cells/tracks/plot/tile/ui) carry a snapshot; the other
    kinds resolve-or-say-"gone" and don't need one. Almost never used from an MCP client — this is
    the frontend's Kiwi Save button's channel; passed through to the server for shape/byte checks.

    Create when the user asks to "record" / "keep" / "add to the board" a concept the two of you
    have been developing. Don't create speculatively — an unused entry sits in the list forever.
    Follow-up edits go through `revise_blackboard_entry`, which snapshots the pre-edit content so
    nothing is lost. Say "it's on the Blackboard" when you're done, no more."""
    content_md, fixed = repair_escaped_newlines(content_md)
    fingerprint = _infer_fingerprint(project_uid, image_uid)
    return _noting_repairs(
        _client.create_blackboard_entry(project_uid, title, content_md,
                                        attach_capture_ids, fingerprint, kiwi_refs),
        ["content_md"] if fixed else [])


@_tool
def add_plot_note(project_uid: str, text: str, plot_id: str = "", unit_id: str = "", set_uid: str = "") -> dict:
    """ADD a short note to ONE plot on a canvas: a sticky the user sees as a badge on that plot, on any
    page (the Workbench, a module page, gating). One remark per note, at most 140 characters; say the
    rest in chat. Name the plot by `plot_id` (its plotId from list_open_plots: an open plot) or, for a
    plot you just added with add_to_canvas, by `unit_id` (from its reply's `added`) with `set_uid`.
    Only when there is something worth leaving on the plot itself (a doubt, a caveat, what to check);
    not a log of what you did. The same text already open on that plot is refused.

    The user resolves a note, never you: there is no tool for it, and set_blackboard_status refuses a
    note. A note is a Blackboard entry, so read_blackboard_entry reads it too."""
    return _client.add_plot_note(project_uid, text, plot_id, unit_id, set_uid)


@_tool
def get_plot_notes(project_uid: str, prefix: str = "") -> dict:
    """READ the notes on canvas plots: the user's and yours, open and resolved, newest first →
    `{notes: [{entryId, text, status, plotId?, unitId?, setUid?, createdBy, createdAt}]}`. `createdBy.via`
    "claude" is yours. `prefix` narrows to one canvas (a plotId prefix, e.g. "summary:phenotype:<setUid>:")
    or one set's agent units (its set uid). Read them when the user points you at a plot or asks what is
    noted; an open note from the user is a question or a doubt for you to take up."""
    return _client.get_plot_notes(project_uid, prefix)


@_tool
def revise_blackboard_entry(project_uid: str, entry_id: str, content_md: str,
                            attach_capture_ids: list[str] | None = None,
                            note: str = "") -> dict:
    """Rewrite a BLACKBOARD entry's Markdown body. The server SNAPSHOTS the current content first
    (as a restorable version, visible in Kiwi / the /blackboard page's history), then overwrites —
    real versioning, nothing lost. Do NOT create a "<title>-v2" copy; that bypasses versioning
    and clutters the list.

    Flow: read the current entry with `read_blackboard_entry` first, propose the change to the
    user, THEN call this with the FULL new `content_md` (not a diff; real line breaks, not `\\n`
    escapes). Keep each `### sNN ·`
    section's id when you reword it and number new sections on from the highest — a verdict is
    stored against the id. Don't drop a section the user marked (`sectionOutcomes` on the read)
    without saying so; if a revise does, the reply's `removedMarked` lists them — tell the user
    which, with their note. `attach_capture_ids` is
    optional — OMIT to keep the entry's existing attachment set; pass an explicit list (possibly
    empty) to REPLACE it. Attachments are versioned per-snapshot: a later read at `version=N`
    returns the attachment set that was live when v<N> was captured. `note` is a short changelog
    line for a future history view; safe to include but not user-visible today.

    No-op skip: if both `content_md` AND the resolved attachment list are byte-for-byte the same
    as the current live state, the server returns `unchanged:true` and does NOT create a
    snapshot — resending the same payload doesn't clutter the history.

    404 if the entry doesn't exist. Use `create_blackboard_entry` for a brand-new entry."""
    content_md, fixed = repair_escaped_newlines(content_md)
    note, note_fixed = repair_escaped_newlines(note)
    return _noting_repairs(
        _client.revise_blackboard_entry(project_uid, entry_id, content_md,
                                        attach_capture_ids, note),
        ["content_md"] * fixed + ["note"] * note_fixed)


@_tool
def set_blackboard_status(project_uid: str, entry_id: str, status: str) -> dict:
    """Flip a BLACKBOARD entry's status without touching its content. `status` is one of `open`
    (still on the table), `resolved` (topic settled — the entry stays as a record but drops out of
    the "what's open" briefing), `parked` (deliberately set aside — same drop-out, different
    semantics). Returns `{ok:true, status}` — or `{ok:true, status, unchanged:true}` if the entry
    was already in that state.

    Does NOT create a snapshot — status is entry-level metadata, not a content revision. Use
    `revise_blackboard_entry` for content changes; use this to close a done thread, park an idea,
    or reopen one you had retired. Reach for it when: the topic of an entry has been resolved in
    this session (a decision was locked, a bug was fixed, a finding was acted on) → `"resolved"`;
    when the topic is deliberately set aside for later without deleting the entry → `"parked"`; to
    revive a parked/resolved entry that has come back up → `"open"`. Don't blanket-close entries
    as noise — a real transition, not housekeeping.

    Parking or resolving keeps the scratch figures you added to the Workbench naming this entry
    (`add_to_canvas` with `entry`): each becomes a capture in the entry's attachments, so it outlives
    the scratch sweep; the reply's `kept` counts the new ones.

    404 if the entry doesn't exist. Never deletes; delete stays user-driven."""
    return _client.set_blackboard_status(project_uid, entry_id, status)


@_tool
def set_blackboard_outcome(project_uid: str, entry_id: str, verdict: str, note: str) -> dict:
    """Tag a BLACKBOARD entry with a good-or-bad OUTCOME so future sessions know whether to trust the
    thread it captured. `verdict` is `"good"` (the finding / suggestion held up on real data) or
    `"bad"` (it didn't). `note` is REQUIRED — a verdict without an explanation is useless in a
    future briefing; write the WHY plainly (e.g. "wrong segmentation params — used galvo defaults
    on a resonant-scanning image"). Returns `{ok:true, outcome:{verdict, note, taggedAt}}` — or
    `{..., unchanged:true}` if verdict + note are byte-identical to what's already stored.

    Does NOT create a snapshot — outcome is entry-level metadata (like status), separate from
    content revisions. Use this when: a suggestion you or the user acted on turned out right → tag
    `"good"` with what confirmed it; a suggestion the entry describes was wrong or misled the work
    → tag `"bad"` with what failed and why. Editing an existing tag is fine — call again with the
    new verdict and note.

    404 if the entry doesn't exist. 400 on: an empty note; a verdict other than good/bad; a note
    over 2 KiB — keep the explanation to a couple of sentences, not a whole write-up (the
    Blackboard entry body is where the long form goes).
    Additive; never deletes."""
    note, fixed = repair_escaped_newlines(note)
    return _noting_repairs(_client.set_blackboard_outcome(project_uid, entry_id, verdict, note),
                           ["note"] if fixed else [])


@_tool
def set_blackboard_section_outcome(project_uid: str, entry_id: str, section_id: str, verdict: str,
                                   note: str = "", cause: str | None = None) -> dict:
    """PROPOSE a verdict on ONE section of a BLACKBOARD entry — a claim in a note
    (`### s02 · cluster 4 is debris`), a decision in an agent run's record
    (`### d07 · gate · yDfwP7 · …`), or a reviewer-added miss (`### m02 · …`). `section_id` is the
    heading's id (`"s02"`, `"d07"`); `verdict` is `"good"`, `"bad"` or `"unsure"`; `note` says why and is
    REQUIRED for `"bad"`. On an agent run's record (`agentRun`) a `"bad"` also needs `cause`: `"guide"`
    (the guide didn't say it), `"platform"` (the information existed but the agent couldn't see it)
    or `"agent"` (the guide and tools were enough). Leave `cause` out on any other verdict or entry —
    it is refused there (400). Read the entry first (`read_blackboard_entry`: its `sectionOutcomes`
    holds the verdicts so far; an old `bad` may have no cause).

    Your verdict is stored as a PROPOSAL (stamped as from Claude): the user sees it next to their own
    and only theirs count in the "k of N marked" score. A section the user has already marked is theirs — the
    call returns 409, and the right move is to tell them what you would change, not to retry.
    Returns `{ok, sectionId, outcome:{verdict, note, by, at}}`. 404 when the section does not exist.
    Metadata only; no snapshot."""
    note, fixed = repair_escaped_newlines(note)
    return _noting_repairs(
        _client.set_blackboard_section_outcome(project_uid, entry_id, section_id, verdict, note, cause),
        ["note"] if fixed else [])


@_tool
def search_blackboard(project_uid: str, query: str,
                      status: str | None = None, limit: int | None = None) -> dict:
    """Search this project's BLACKBOARD entries. Case-insensitive substring over titles AND bodies;
    title matches are returned before body matches, newest-first within each. Returns
    `{results: [{entryId, title, snippet, status, updatedAt, matchType}]}` capped at `limit`
    (default 10, max 50). `matchType` is `"title"` or `"body"`; `snippet` is ±40 chars around the
    first hit.

    `status` optional (`"open"|"resolved"|"parked"`) — filter to entries in that state; omit for
    all. Use this to check "has this come up before in this project" BEFORE: proposing a phenotype
    label that sounds familiar; suggesting a processing step for an unfamiliar image; writing a
    new blackboard entry that might restate an existing one. Not reflexively on every session —
    reach for it when there's a specific thing to check. If the search returns nothing, the topic
    is genuinely new; if it returns a hit, `read_blackboard_entry` for the full context before
    proposing on top of it.

    Substring, not semantic: a query typed slightly differently from what an entry says won't
    match. If nothing comes back, try a shorter or differently-worded query before concluding the
    topic is new."""
    return _client.search_blackboard(project_uid, query, status, limit)


@_tool
def create_notebook(project_uid: str, name: str, cells: list[str], description: str = "") -> dict:
    """Create a Pluto NOTEBOOK from Julia cell sources — to answer a "give me the data / plot this"
    request with a runnable, editable artifact the user then owns. Read get_repl_api FIRST so the code
    uses the real accessors and the notebook write rules (figures/CSV only; never .h5ad / QC / lab log).

    `cells` = a list of Julia cell sources (one string per cell), e.g. loading via `init_object` /
    `pop_df` / `track_props`, computing a DataFrame, an AlgebraOfGraphics+CairoMakie plot, and a
    `CSV.write` export. The env-activation cell is prepended automatically, so DON'T include it; your
    first cell is typically `using Cecelia, DataFrames, AlgebraOfGraphics, CairoMakie, CSV`.

    `description` = ONE short line (a title-ish phrase shown in the notebook table), NOT a paragraph —
    e.g. "T/B-cell speed over time". It's capped server-side; keep it tight.

    CREATE-ONLY: 409 if `name` already exists — never overwrites (pick a new name, or use
    revise_notebook to make a new version of an existing one). After creating, tell the user it's ready
    in the **Notebooks page** — an open page auto-refreshes; if theirs was already open and doesn't show
    it, they can hit refresh. They open it, edit/iterate in Pluto (you can guide them + suggest corrected
    cells to paste), and once happy they run it without you. Non-destructive. Suggest, then create on the
    user's ask — don't spam notebooks. To reword its description afterwards, use set_notebook_description.

    REVISIONS: when the user asks you to change an EXISTING notebook, read it with get_notebook, then
    call revise_notebook — do NOT create a "<name>-v2" copy. revise_notebook snapshots the current
    notebook (a restorable version on the Notebooks page) then updates it in place, so it uses the real
    versioning and nothing is lost. Say so first: "I'll make a new version." Prefer teaching them the
    edit over doing it for them."""
    return _client.create_notebook(project_uid, name, cells, description)


@_tool
def set_notebook_description(project_uid: str, file: str, description: str) -> dict:
    """Update a notebook's description — ONE short line (title-ish, not a paragraph; capped server-side).
    Shown in the Notebooks page. Use this to reword the blurb after create_notebook — e.g. the user asks
    to make it briefer — instead of recreating the notebook. Edits ONLY the description string in the
    registry sidecar; the notebook's cells are untouched. `file` is the notebook filename create_notebook
    returned (e.g. "speed.jl"); a bare name works too. 404 if it doesn't exist. Non-destructive."""
    return _client.set_notebook_description(project_uid, file, description)


@_tool
def revise_notebook(project_uid: str, file: str, cells: list[str], description: str = "") -> dict:
    """Make a NEW VERSION of an EXISTING notebook — the correct way to change one the user already has.
    The server SNAPSHOTS the current notebook first (a restorable version, visible under History on the
    Notebooks page) then overwrites its cells, so it uses the real versioning and nothing is lost. Do
    NOT create a "<name>-v2" copy — that bypasses versioning and clutters the list.

    Flow: read the current notebook with get_notebook, tell the user "I'll make a new version", then call
    this with the full new `cells` (same rules as create_notebook — env-activation cell is prepended;
    figures/CSV only). `file` is the existing notebook's filename (bare name works; .jl appended). 409 if
    it doesn't exist — use create_notebook for a brand-new one. `description` optional (one short line,
    capped) — only changes it if you pass a non-empty value. Non-destructive: the pre-revision state is
    always snapshotted, so the user can Restore it.

    Every cell you add or change lands DISABLED (`disabledCells` in the reply counts them): Pluto shows
    it greyed out and does not run it until the user enables it. Tell them so — "the changed cells are
    disabled; read them and enable each in Pluto (cell menu → Enable cell)"."""
    return _client.revise_notebook(project_uid, file, cells, description)


@_tool
def create_chain(project_uid: str, name: str, nodes: list, edges: list,
                 start_targets: list | None = None) -> dict:
    """DESIGN a chain — the wired pipeline for a project. You author it; **you cannot run
    it**. There is no run tool: starting a chain is the user's act, on the Chains page. Say so
    when you're done ("it's on the Chains page — have a look and press Run when it looks right"),
    and never imply it has started. (Exception: a session that also has the separate
    cecelia-autonomous server — an unattended run, or one with no GUI — starts it with that server's
    run_chain; with no GUI, once the user says so.)

    `name` — letters, numbers, spaces, `.` `_` `-`; max 64 characters. Anything else (`+`, `(…)`, `/`)
    is REPAIRED to spaces, not refused: the reply's `name` is the name it was stored under, and
    `renamedFrom` (present only when it changed) is what you sent. Use the returned `name` when you
    refer to the chain — in chat, and in run_chain.

    `nodes` = `[{id, fn, params?, scope?, barrier_policy?, resource_pool?}]`:
      - `id` — any short unique string ("seg", "track"); `edges` reference these.
      - `fn` — a registered fun_name from get_module_params (e.g. "segment.cellpose"). A typo is
        rejected, not silently accepted.
      - `params` — **SPARSE: set only what you mean to change.** Every param you omit is filled from
        the task's spec default when the user opens the chain, so restating defaults is noise. Read
        get_module_params first so the keys are real and numbers are in range. A `null` value is
        dropped before sending — the same as omitting the param (the server fills its default, a µm
        one at each image's scale).
      - `scope` — omit it. It defaults from the task's own spec, so a set-scope (picnic) task like
        behaviour.hmm or clustTracks.cluster becomes a picnic node on its own.
      - `resource_pool` — omit unless you mean it (cpu / gpu / io / hpc); the task spec knows.
    `edges` = `[{from, to}]` — node id → node id, i.e. "to runs after from". Leave `start_targets`
    unset: the server fills it with the chain's roots, which is what makes the Chains page's start dot
    appear. Pass it only to start a run PART-WAY in (then only that node and its descendants run).

    BEFORE you call this, resolve what is resolvable — a chain built without these is a guess, and the
    guesses land on the user:
      0. "Do the rest the same way"? suggest_chain first — it builds the template from what ran on their
         exemplar images; your job is then the review, not the reconstruction.
      1. get_chains — the pipelines they already wired. Match their conventions and their task choices.
      2. get_analysis_lineage — what actually ran on these images, in order, and the `value_name`s it
         wrote. This is how you get the pipeline they really use (e.g. denoise BEFORE drift correction)
         and which stages are already done, instead of assuming a textbook order.
      3. get_module_params — param keys, ranges, and a `select`'s legal `options`.
      4. **get_image_info on one of the target images — for the CHANNELS.** A `channelSelection` param
         (a drift-correction reference channel, cellpose's cell/nuc channels) is unusable without them,
         and leaving it empty ships a node that cannot work. Its docstring has the full
         param-type → source table; use it rather than leaving a selection param blank.

    Then say in chat which values you took from where. A param you set from real project state and a
    param you left at its default are very different things to the person pressing Run.

    Returns `{ok, name, nodeCount, renamedFrom?}`.

    CREATE-ONLY: 409 if `name` (after repair) exists — it can never overwrite a chain the user wired. To offer an
    alternative to an existing chain, create a NEW one named for what it does (not "-v2"), tell them
    it sits **beside** the original, and let them compare the two on the canvas and delete the loser.
    You cannot rename or delete a chain; both are the user's, in the GUI.

    The server validates the shape (unknown fn, dangling edge, cycle, out-of-range param → 400 naming
    the offender — fix and retry). It CANNOT validate intent: nothing here checks that you wired
    tracking after a segmentation that exists, and selection params (`valueName`, population pickers)
    name project state the spec doesn't list. So the user reading the graph before Run is doing real
    work — write the chain to be read, and flag in chat anything you had to guess."""
    return _client.create_chain(project_uid, name, nodes, edges, start_targets)


@_gui_tool
def mark_tracks(project_uid: str, image_uid: str, value_name: str, track_ids: list[int],
                focus_id: int | None = None, label: str = "", ttl_s: int = 300) -> dict:
    """Highlight a set of TRACKS on the user's viewer — your "look at THESE tracks" pointer.

    Reuses the same setter the TrackSchemeView "Show" button drives (`setTrackHighlight`): the
    listed track ids are outlined by the WebGPU shader, and `focus_id` (optional) is drawn
    distinct so the user's eye lands on the one that matters. `label` (optional) rides along in
    the mark envelope so the correction cockpit + gating plots can label the pointer.

    EPHEMERAL: `ttl_s` defaults to 5 min.
    Nothing about a mark is persisted; a process restart on the backend clears them all. This is
    for "point at what I just said", not for saving a state — use `add_analysis_board` /
    `create_notebook` if the finding is worth keeping.

    Scope is per (image_uid, value_name) because track ids are per-vn — a mark on `flowTom`'s
    track 42 must not narrow `default`'s track 42, which is a different cell. Pick the
    value_name that carried the tracks (see `get_analysis_lineage` if you're not sure).

    Returns `{ok: true, markerId}`. The id is short-lived — no follow-up read is needed; the
    frontend paints on receipt.
    """
    return _client.mark_tracks(project_uid, image_uid, value_name, track_ids, focus_id, label, ttl_s)


@_gui_tool
def mark_cells(project_uid: str, image_uid: str, value_name: str, label_ids: list[int],
               focus_id: int | None = None, label: str = "", ttl_s: int = 300) -> dict:
    """Outline a set of CELLS on the user's viewer — your "look at THESE cells" pointer.

    `label_ids` are cell/label ids from the segmentation `value_name`. Reuses the correction
    cockpit's `setPickHighlight` setter; `focus_id` (optional) is the one distinct cell within
    the outlined set. Same EPHEMERAL contract as `mark_tracks` — 5-min default TTL, in-memory
    only.

    When to pick this vs `mark_tracks`: if you're pointing at OBJECTS AT A TIMEPOINT (segmented
    cells the user is looking at in the viewer's mask), use this. If you're pointing at whole
    TRAJECTORIES over time, use `mark_tracks`. A tracked cell has both; usually you want tracks.

    Scope is per (image_uid, value_name). Returns `{ok: true, markerId}`.
    """
    return _client.mark_cells(project_uid, image_uid, value_name, label_ids, focus_id, label, ttl_s)


@_gui_tool
def select_on_plot(project_uid: str, kind: str, sources: list[dict],
                   focus_id: int | None = None, label: str = "", ttl_s: int = 300) -> dict:
    """Highlight a MULTI-SOURCE set of tracks or cells — the reverse of a user's plot brush.

    Use this when you want the SAME set of dots that a lasso on the plot would produce: several
    `(image_uid, value_name, pop)` scopes each carrying their own id list, delivered as ONE bag
    write so every subscribed plot lights up atomically and the viewer's own outline follows in
    the same paint. Preferred over N sequential `mark_tracks` / `mark_cells` calls when the target
    spans more than one image or population — sequential calls clear-and-set the bag, so only the
    last one survives.

    `kind` is the OBJECT kind: `"track"` (mirrors `mark_tracks`, `setTrackHighlight`) or `"cell"`
    (mirrors `mark_cells`, `setPickHighlight`).

    `sources` is a non-empty list of `{imageUid, valueName, pop?, ids}`:
      - `imageUid`  — the source image (required; per-vn track/label ids are per-image)
      - `valueName` — the segmentation the ids live under (required)
      - `pop`       — optional population path; empty broadens the highlight to every dot in
                      `(imageUid, valueName)` regardless of pop (same fallback the boxplot renderer
                      uses for `mark_tracks` / `mark_cells`). Provide when you want to narrow to
                      one population under a segmentation that has several.
      - `ids`       — non-empty list of track ids or label ids under this source.

    When to pick this vs `mark_tracks` / `mark_cells`: single-image, single-vn → those two are
    slightly friendlier. Two or more scopes, or a pooled cross-image plot → this one. The single
    tools are unchanged.

    EPHEMERAL: 5-min default TTL, in-memory only — same contract as the rest of the mark family.

    Returns `{ok: true, markerId}`.
    """
    return _client.select_on_plot(project_uid, kind, sources, focus_id, label, ttl_s)


@_gui_tool
def point_at_ui(project_uid: str, anchor: str, label: str = "", ttl_s: int = 300) -> dict:
    """Point at a UI CONTROL on the user's screen — your "click here" pointer.

    `anchor` is a `data-guide` id (`"layout.plotsSection"`, `"nav.settings"`) or a route in
    `nav:/<path>` form (`"nav:/segment"`). The frontend resolves it via
    `utils/guideAnchor.ts::resolveAnchor` and paints a small pointer beside the element — same
    resolution scheme the onboarding guides already use. If the anchor doesn't resolve (element
    off-screen, panel collapsed) the pointer waits until it does.

    EPHEMERAL: 5-min default TTL.

    When to use this vs `mark_tracks` / `mark_cells`: those point at DATA (specific cells or
    trajectories); this points at CONTROLS ("click this button", "look at that section"). Prefer
    naming a section (`layout.plotsSection`) over a single button — the anchor may shift as the
    app changes, but sections are stable.

    Returns `{ok: true, markerId}`. No follow-up needed — the frontend paints on receipt.
    """
    return _client.mark_ui(project_uid, anchor, label, ttl_s)


@_gui_tool
def mark_freeform(project_uid: str, capture_id: str, overlay: list,
                  label: str = "", ttl_s: int = 300) -> dict:
    """Draw a FREEFORM overlay on a stored CAPTURE — your "look right HERE" pointer.

    `capture_id` is a `cap-…` id from `get_recent_captures`. The frontend renders the marks ON
    the frozen shared frame in the pop-out viewer (which stays visible after Save), so the user
    sees exactly the same frame you're pointing at.

    `overlay` is a list of `{kind: "rect"|"poly"|"stroke"|"circle"|"arrow", geom, label?}`.
    Coordinates are 0..1 in the FRAME's own space — the same coord system `get_capture` returns
    the user's overlay in, so a "point-at-what-you-shared" round-trip is exact. `geom` per kind:
    rect = `{x, y, w, h}`, poly / stroke = `{pts: [[x, y], …]}`, circle = `{cx, cy, r}`,
    arrow = `{x1, y1, x2, y2}`. Keep values in [0, 1].

    EPHEMERAL: 5-min default TTL. When to use this vs `mark_tracks` / `mark_cells`: those point at
    identified objects. Use `mark_freeform` when there's no id — you saw something in a capture
    that the segmentation didn't pick up, or you want to circle a REGION rather than a specific
    cell. If the user hasn't shared a frame yet, ask them to (Share in the viewer window)
    rather than making up a captureId.

    Returns `{ok: true, markerId}`.
    """
    return _client.mark_freeform(project_uid, capture_id, overlay, label, ttl_s)


@_gui_tool
def list_open_plots(project_uid: str) -> list[dict]:
    """Every plot panel currently MOUNTED in the user's browser for this project — call this
    BEFORE `mark_plot` when the user says "the UMAP" / "that heatmap" and you don't already have
    a `plot_id` in hand from a capture envelope.

    Each entry: `{plotId, family, title, route, clientId, projectUid, ts, content, cellKeys?,
    bboxScreen?}`. `plotId` is what `mark_plot` wants; `family` + `title` + `route` disambiguate
    when the user has more than one panel of the same family. `content` is a small bag of
    panel-specific discriminators — summary panels expose `measure`, `chartType`, `popType`,
    `statsEnabled`. Use it to pick the right panel when several share a family, e.g. four
    "Track measures" panels distinguished by `content.measure` (speed / displacement / duration
    / trackLength). Always present, possibly `{}`. A `clientId` groups panels by browser tab —
    a second tab open on the same project will list its own panels alongside.

    For NUMERIC questions about a plot (which is most significant, ranking, cell counts), call
    the matching data tool — `get_behaviour_summary`, `get_measure_summary`, `get_cluster_summary`,
    `get_region_clusters` / `get_contact_stats` / `get_spatial_patterns` — and correlate its output back to each `plot_id` via `content`, rather
    than reading numbers out of a shared frame.

    Includes panels on pages the user has navigated away from: the app keeps visited pages
    mounted, so `route` is how you tell which page a panel is on. A `mark_plot` on another page
    stays unseen until the user returns there.

    Empty list if the user has no browser open on this project, or has no plot panels open
    (the analysis / cluster / gate pages are where they live — module pages without a plot bag
    return nothing). Session-only, no persistence; a browser reload re-populates on mount.
    """
    return _client.list_open_plots(project_uid)


@_gui_tool
def get_plot_image(project_uid: str, plot_id: str, max_side: int = 1600) -> list:
    """LOOK at one of the user's open plots: the picture the panel exports (plot only, light theme —
    what canvas Share and the board PDF use), as the user has it set up: colouring, populations,
    axes, facets. `plot_id` comes from `list_open_plots`. Also returns `settings` — what `set_plot_view`
    can change on this plot: `{<name>: {value, options?, multi?}}` (`{}` = none).

    `max_side` caps the picture's long side in px (never upscales). Nothing changes.
    `{reason: "not_open"}` ⇒ no panel of that id is open: `list_open_plots` again, or
    `open_analysis_board_plot` and ask the user to look (a Workbench plot: they may be in its Rounds
    view, so ask them to switch it to Canvas). `{reason: "not_on_screen"}` ⇒ the panel's
    page is open but hidden behind another: ask the user to switch to it. `{error}` ⇒ the panel has
    nothing drawn yet (still loading): say so, don't retry in a loop. For numbers, use the data
    tools (see `list_open_plots`); this is for what the plot LOOKS like — where groups sit, overlap, split.
    """
    r = _client.get_plot_image(project_uid, plot_id, max_side)
    url = r.get("png") or ""
    if not url:
        return [{k: v for k, v in r.items() if k != "png"}]
    meta = {k: v for k, v in r.items() if k != "png"}
    return [Image(data=base64.b64decode(url.split(",", 1)[1]), format="png"), meta]


@_gui_tool
def set_plot_view(project_uid: str, plot_id: str, settings: dict) -> dict:
    """CHANGE how one of the user's open plots is drawn — what its own controls change: a UMAP's
    colouring (`colourBy`, `colourPops`, `colourAttr`, `colourFeature`), facets, layout; a summary chart's `chartType`,
    `measure`, `statUnit` … Each name and value must be one `get_plot_image`'s `settings` lists for
    this plot (take one first); a multi setting takes the full list, e.g.
    `{"colourBy": "population", "colourPops": ["trackclust::B/movement/fast", …]}`.
    A summary plot also lists `pops`: the populations it draws, as "valueName/pop" exactly as
    get_populations names them, e.g. `{"pops": ["Tcells/qc/OTI/_tracked", …]}`. On a canvas where one
    selection drives every plot, setting it first gives each plot its own copy of that selection (the
    canvas's per-plot scope, as the user's switch does, so nothing else drawn changes), then sets this one.
    Tell the user when that happens: from then on their own population ticks change only the active plot.

    PARTIAL — only the names given change. SAVED as that plot's settings on its board, like a change
    the user makes by hand — so change only what they asked for, or what you need to look at and
    say so. Never touches data, gates or the populations themselves. Returns `{settings}` after the change
    (`rejected` = names refused and why; the others still applied); `{reason: "not_open" |
    "not_on_screen"}` as `get_plot_image`. Then `get_plot_image` to see the result.
    """
    return _client.set_plot_view(project_uid, plot_id, settings)


@_gui_tool
def arrange_plots(project_uid: str, rows: list) -> dict:
    """LAY OUT the plots on one open canvas (the Workbench, or a module page's summary-plot canvas —
    ids starting `summary:`; not the gating, clustering or model canvases, nor a board) in rows —
    "organise the plots". `rows` is a list of rows, top to bottom, each a list of plot ids left to
    right, as list_open_plots gives them (all on ONE canvas), e.g.
    `[["summary:workbench:S:3", "summary:workbench:S:8"], ["summary:workbench:S:4", …]]`.

    Each row splits the canvas width; every row gets the same height, as the user's Tile does. Plots
    you leave out go in rows below, so none ends up under another. Positions and sizes only, as Tile:
    nothing is closed or changed — the user's plots included. Saved like the user's own Tile,
    so do it when they ask, and say which plots went where (a plot that does not help, name it and let
    them close it). Returns `{arranged, unknown?}` (`unknown`: ids not open on that canvas), or
    `{reason: "not_open" | "not_on_screen"}` as `get_plot_image`."""
    return _client.arrange_plots(project_uid, rows)


@_gui_tool
def mark_plot(project_uid: str, family: str, plot_id: str,
              u: float, v: float,
              cell: str = "", label: str = "", ttl_s: int = 300) -> dict:
    """Point at a spot on a PLOT panel — your "look at THIS peak / cell / feature" pointer.

    Use this after `get_recent_captures` returns a plot capture, or after the user has shared a
    plot canvas and you want to point at a specific spot within one panel (a peak on a histogram,
    a cluster on a UMAP, a bright cell on a strip / cell-card image, a heatmap cell).

    `family` is the plot family:
      `gate-scatter` — flow-cytometry gating scatter tile (single-cell).
      `pairs-matrix` / `gating-strategy` — a tile in a gating montage (`cell="<pane-key>"`).
      `cluster-map`  — cluster map (UMAP embedding). Faceted: address a facet with `cell="<facet-label>"`.
      `heatmap`      — cluster heatmap (Observable Plot; the pointer lands on the axis rect).
      `hmm-states` / `hmm-transitions` — HMM behaviour plot's axis rect.
      `summary`      — summary panel (histogram, boxplot, violin, …) via PlotChart's axis rect.
      `image-strip`  — image-strip cell (address one with `cell="cell=<index>"`).
      `cell-cards` / `motif-cards` — a card in a `CardsPanel` grid (`cell="<card.path>"`).
    `plot_id` is the panel's `persistKey` from a capture envelope (or the frontend's live one).

    `u`, `v` are 0..1 in the family's own frame — the frame is the drawn plot area, not the
    outer panel (so `(0.5, 0.5)` lands on the scatter's midpoint, not the axis-label gutter).
    Cross-family: `frontend/src/plots/frame.ts` normalises so a mark projects onto the actual
    plot area regardless of the family's rendering idiom.

    `cell` optionally addresses a sub-frame for multi-cell families — one image cell, one facet,
    one pairs-matrix tile, one card. Omit for single-cell plots.

    EPHEMERAL: 5-min default TTL. Returns `{ok: true, markerId}`. No follow-up needed — the
    frontend paints on receipt.
    """
    return _client.mark_plot(project_uid, family, plot_id, u, v, cell, label, ttl_s)


@_gui_tool
def open_analysis_board_plot(project_uid: str, plot_spec_id: str,
                             measure: str = "", pop: str = "") -> dict:
    """Open an Analysis board that contains a specific plot — your "pull up the UMAP" pointer
    when the board isn't on the user's screen yet. Navigates the MAIN window to `/analysis`
    and selects the matching tab; the pop-out viewer is untouched.

    `plot_spec_id` is the `ref` field from `get_analysis_boards` (equivalently, the plot-spec
    id from `get_plot_catalogue`, e.g. `"track_measures"`). Optional filters — `measure`
    (matches the plot's `measure` field, e.g. `"live.track.speed"`) and `pop` (a
    `valueName/pop` string, e.g. `"B/qc/_tracked"`) — narrow the match when the user has
    multiple boards carrying the same plot spec.

    Resolution is deterministic and happens BEFORE any browser call:
      - 0 matches → `{ok: false, reason: "no_matching_board"}`. Offer to create
        one with `add_analysis_board`, or ask the user which existing board they meant — never
        add one without saying what you're adding.
      - 1 match → dispatch the navigate. Returns `{ok: true, board: "<name>"}`.
      - >1 matches → `{ok: false, ambiguous: [{name, plots: [...]}, ...]}`. Ask the user which
        one; do NOT pick arbitrarily.

    Fire-and-forget on the browser side: if no window is open on this project, the WS frame
    reaches nobody and the tool still returns `{ok: true, board: "..."}` because the
    server can't tell. Only assume the nav landed when the user confirms.

    Distinct from `list_open_plots`, which reports what's ALREADY on screen. This is for pointing at
    something the user hasn't opened.
    """
    boards = _client.get_analysis_boards(project_uid).get("boards", [])
    matches: list[dict] = []
    for b in boards:
        for slot in b.get("plots", []):
            if slot.get("ref") != plot_spec_id:
                continue
            if measure and slot.get("measure") != measure:
                continue
            if pop and pop not in (slot.get("pops") or []):
                continue
            matches.append(b)
            break
    if not matches:
        return {"ok": False, "reason": "no_matching_board"}
    if len(matches) > 1:
        return {"ok": False, "ambiguous": [
            {"name": m.get("name", ""), "plots": m.get("plots", [])} for m in matches
        ]}
    board_name = matches[0].get("name", "")
    _client.navigate_viewer(project_uid, "/analysis", board_name=board_name)
    return {"ok": True, "board": board_name}


@_gui_tool
def open_in_viewer(project_uid: str, image_uid: str, value_name: str = "") -> dict:
    """SHOW an image in the user's viewer window, as the eye in their image table does: an open viewer
    switches to it, or a new one opens. `value_name` picks the segmentation (default: the image's own).

    `{opened: true}`, then `get_viewer_screenshot` to see it (it waits for the first frame).
    `{opened: false, reason: "blocked"}` ⇒ the browser refused a new window (it opens one only on a
    click): ask the user to open the image, point_at_ui at the image table. `reason: "no_window"` ⇒ no
    Cecelia window is on this project. Only open an image a data tool or the user named — it replaces
    what the viewer showed.
    """
    return _client.open_in_viewer(project_uid, image_uid, value_name)


@_gui_tool
def seek_roi(project_uid: str, image_uid: str, name: str, roi_id: str) -> dict:
    """GO TO one ROI in the user's viewer: its ROI list opens on set `name`, the ROI's row is selected
    and the viewer moves to its box and frames, as their click on the row does. Their review keys then
    act on it — the verdict stays theirs (nothing here accepts or rejects).

    `roi_id` from `get_rois` (or `add_roi_set`'s set). Returns `{roi: {id, rank, t0, t1, box}, view}`
    as it landed; `{error}` names a set or ROI the image does not have; `{reason: "no_viewer"}` ⇒ no
    viewer shows that image (`open_in_viewer` first). Walk a set with it when the user asks to go
    through it together, one ROI per turn.
    """
    return _client.seek_roi(project_uid, image_uid, name, roi_id)


@_gui_tool
def seek_viewer(project_uid: str, image_uid: str,
                t: int | None = None, z: int | None = None) -> dict:
    """Move the user's VIEWER to a specific frame — your "look at t=40" imperative when you want
    to prompt them to check something at a coordinate you already know, without needing a
    capture or a segmentation id to point at.

    Distinct from `mark_*`: those are ephemeral overlay pointers on the CURRENT view; this
    changes what the viewer is showing. Not "look at this cell", but "seek to this frame".

    At least ONE of `t` (timepoint index) or `z` (z-plane index) must be set. Leave the other
    unset to preserve the current value — e.g. `seek_viewer(t=40)` on a 3D+t movie keeps the
    user's z-plane. Camera pan/zoom and per-channel visibility are preserved (same channel as
    a Kiwi Refocus click on a legacy capture).

    Best-effort: if no browser window is open on this project, the command reaches nobody and
    returns `{ok: true}` anyway (fire-and-forget). If you can't tell whether the seek landed,
    ask the user in prose ("could you jump to t=40 and check the middle-right region?") rather
    than assuming.

    Use this AFTER a data tool tells you the frame worth looking at — a QC outlier from
    `get_cohort_qc`, an anomalous frame from `get_capture_landscape_tiles`, a per-track event
    from `get_behaviour_summary`. Do NOT call this on a hunch; the user's attention is the
    scarcest resource in the whole loop.
    """
    return _client.seek_viewer(project_uid, image_uid, t, z)


@_gui_tool
def get_viewer_screenshot(project_uid: str, image_uid: str, max_side: int = 1600) -> list:
    """LOOK at the user's open viewer: the picture its Share ▾ → Save image makes (the image with
    its overlays, scale bar and timestamp; no controls), plus the `view` it shows as JSON.

    `view` = `{camera: {center, zoom, angles, perspective}, dims: {ndisplay: 2|3, current_step:
    [t, z]}, layers: {<channel>: {visible, contrast_limits: [lo, hi], colormap}}, canvas}` — the
    same shape `set_viewer_view` takes, so read it, change a field, send it back.

    `overlays` = `{segmentation: {valueName, visible} | null, popTypes: {flow: true, clust: false, …},
    populations: [{vn, popType, path, name, on}], tracks: [...]}` — the rows `set_viewer_view` switches.
    `popTypes` is every pop-type switch this image has (the panel's "On the image"): a type that is off
    lists NO rows, so a cluster population you need is missing until you switch `clust` on.

    `max_side` caps the picture's long side in px (never upscales). Waits for the frame to finish
    loading. Nothing changes. With the channel lens on (2D) there is a `lens` too: `{pinned, x, y, r}`
    (level-0 px; pinned = the user parked it on the tissue), `channels` it draws (none = a spotlight:
    the view inside, the rest dimmed), `cells` inside and `pops` `[{name, n, share}]` (gated + cell
    clusters, share of `cells`); when drawn, `trackClusters` `{tracks, pops}` (share of the clustered
    tracks inside) and `regions` `{pops}` (share of `cells`); `missingLayers` `[{layer, state, task}]` says
    why a group is absent — `notDrawn` (the layer is off: not "none here") or `notRun` (`task` makes it)
    — the user's "look at the lens" means this. `region` `{xy: {X: [lo, hi], Y: [lo, hi]}, z, t,
    ndisplay, capped?}` is the level-0 box on screen (capped per side, as the task preview reads it) —
    run_scratch's `show_layer` takes it as `bounds`. `{reason: "no_viewer"}` ⇒ no viewer of that image is open: ask the
    user to open it. `{error: "no frame drawn …"}` ⇒ the viewer shows nothing yet (3D still loading,
    or stuck): tell the user, don't retry in a loop. Use it to check what a change looks like, not to
    guess from numbers.
    """
    r = _client.get_viewer_screenshot(project_uid, image_uid, max_side)
    url = r.get("png") or ""
    if not url:
        return [{k: v for k, v in r.items() if k != "png"}]
    meta = {k: v for k, v in r.items() if k != "png"}
    return [Image(data=base64.b64decode(url.split(",", 1)[1]), format="png"), meta]


@_gui_tool
def set_viewer_view(project_uid: str, image_uid: str, view: dict) -> dict:
    """CHANGE the user's open viewer live: contrast, which channels show, 2D/3D, timepoint, camera.

    `view` is PARTIAL — only the fields you name change, the rest stay as the user has them:
      • `{"layers": {"GFP": {"contrast_limits": [120, 2400]}}}` — one channel's contrast (raw values)
      • `{"layers": {"CTV": {"visible": false}}}` — hide a channel
      • `{"layers": {"CD3": {"colormap": "magenta"}}}` — a channel's colour: a name (red, green, blue,
        cyan, magenta, yellow, gray, bop orange, bop purple, …) or "#rrggbb"; anything else (viridis)
        ⇒ `{error}` naming the field, nothing changed
      • `{"dims": {"ndisplay": 3}}` — 3D; `{"dims": {"current_step": [40]}}` — timepoint 40, same z
      • `{"camera": {"zoom": 2, "angles": [30, 0, 0]}}` — zoom / tilt (3D angles in degrees)
      • `{"lens": {"x": 1200, "y": 800, "r": 150, "channels": ["CD3", "CD20"]}}` — pin the channel
        lens there (level-0 px, 2D only; `channels` omitted = keep the picks, [] = a spotlight);
        `{"lens": false}` switches it off
      • `{"camera": {"center": [z, y, x], "zoom": 4}}` — look at that level-0 pixel (frame a box: its
        centre, zoom = `view.canvas.height` / the box's height in px)
      • `{"overlays": {"segmentation": false}}` — the outlines off; `{"overlays": {"populations": {"/T": true},
        "tracks": {"/T": true}}}` — a population's points / track ribbons on or off, by path or name
      • `{"overlays": {"popTypes": {"clust": true}, "populations": {"B cells": true}}}` — switch a pop
        type on (as the panel's switch does; every population of an off type is unlisted), then show
        one of its populations, in one call
    Channel names, current values and the overlay rows (`overlays`, with `popTypes` on / off) come from
    `get_viewer_screenshot`; take one first. An unknown channel colour, pop type or population ⇒ `{error}`
    naming it (and the population types that are off), nothing changed.

    Applied through the same restore a keyframe uses, and SAVED as that image's viewer settings
    like a change the user makes by hand — so change only what they asked for. Overlays (outlines,
    tracks, populations) are not part of a view; a pop-type switch is the user's per-set panel
    setting, like theirs. Returns `{view, overlays}` as it landed (`unknownLayers`
    lists names that matched no channel); `{reason: "no_viewer"}` ⇒ none open. Then
    `get_viewer_screenshot` to see the result.
    """
    return _client.set_viewer_view(project_uid, image_uid, view)


@_gui_tool
def mark_tile(project_uid: str, image_uid: str, cell_id: str,
              label: str = "", ttl_s: int = 300) -> dict:
    """Highlight ONE landscape/grid TILE on the viewer — your "look at THIS region" pointer when
    there is no segmented object to name.

    `cell_id` is a spreadsheet-style grid label ("B3", "H8") — the same ids `get_landscape`
    returns and the same ids the SoM grid on the viewer paints. Use this after `get_landscape`
    tells you a tile is worth attention (e.g. its category is `bright-textured` in a region where
    the user hasn't noticed yet), or when you want to point at a REGION rather than an identified
    cell / track. Prefer `mark_cells` / `mark_tracks` when a segmentation id exists — a tile
    highlight is a coarser pointer, and using it when a specific cell is meant is misleading.

    EPHEMERAL: 5-min default TTL. Returns `{ok: true, markerId}`.
    """
    return _client.mark_tile(project_uid, image_uid, cell_id, label, ttl_s)


@_gui_tool
def get_landscape(project_uid: str, image_uid: str) -> dict:
    """The LANDSCAPE of what the user's viewer shows RIGHT NOW — tile-level map + measured data.

    Asks the open viewer of `image_uid` to compute it for this call; the user's Landscape overlay
    toggle plays no part. Same shape and same tile geometry as a capture's `landscape` (see
    `get_capture`: tile ids, `viewport.view`, `channels` / `segCount` / `pops` / `tracks`), plus the
    `t` / `z` / `valueName` the viewer was on. To look at another frame, `seek_viewer` first.

    Use it BEFORE reasoning from raw pixels — "C4: 12 cells, high on the T-cell channel" beats "I
    looked at the RGB and guessed". Then `mark_tile(cell_id="C4")` to point back at a region.
    `category` (`dark` / `bright-uniform` / `bright-textured` / `edge` / `mixed`) is a cheap read of
    the rendered pixels, not a segmentation.

    `{landscape: null, reason: "no_viewer"}` ⇒ no viewer of that image is open: say so, ask the user
    to open it (or share a capture); do not invent tiles.
    """
    return slim_landscape_for_mcp(_client.get_landscape(project_uid, image_uid))


@_gui_tool
def get_recent_captures(project_uid: str, limit: int = 10) -> list:
    """What the user has SHARED with you from their viewer — the "look at this" surface (BIDIR).

    A capture is a frozen viewer frame + a drawing overlay the user marked on it, addressed by
    project / image / t / z / extent so you never have to ask "which image". Returned NEWEST-FIRST
    as `[{captureId, createdAt, surface, address}, …]` — metadata only, no pixels; call
    get_capture(captureId) for the frame + overlay themselves.

    Call this when the user says "look at this" / "I just shared something" / when your last
    message asked them to point at something on the viewer, or when you notice they've gone quiet
    after being asked to. Empty list ⇒ nothing new; don't invent a capture.

    `address` is what disambiguates the frame: `{projectUid, imageUid?, valueName?, t?, z?,
    extentUm?}`. Use it exactly as authored — don't re-ask for an image uid a capture already
    carries. `surface` is `"viewer_frame"` for now; slabs (video), UI and plot captures will
    appear as `"viewer_slab"` / `"ui"` / `"plot"` in later PRs of the same feature.
    """
    return _client.get_recent_captures(project_uid, limit).get("items", [])


@_gui_tool
def get_capture(project_uid: str, capture_id: str) -> list:
    """The full envelope of ONE capture — the pixels the user shared PLUS what they drew on top.

    JSON envelope with the address, overlay marks, any view-state snapshot, an optional
    `landscape` field (tile-level semantic map, snapshotted at share time), and a
    `notes` field (free-text context the user typed alongside the frame).

    READ ALL FOUR. `notes` is the user's own words about the capture — "look at the T-cell
    channel here, segmentation looks under-called". It is the PRIORITY signal — if the user
    took the trouble to type it, address what they said before commenting on anything you
    noticed independently. Empty string when nothing was typed.

    The image tells you what they're looking at, the overlay tells you WHERE they're pointing,
    the address tells you which image / t / z it is, and the landscape gives you a rough semantic
    prior over the tiles before you squint at raw RGB. Every viewer capture carries one, whether
    or not the user had the overlay on; it is absent (or null) on plot captures and older ones.

    TILE IDS ARE POSITIONS IN THE CAPTURED PNG. `landscape.grid = {cols, rows}` cuts the frame
    into equal tiles; the letter is the column (A = left edge), the number the row (1 = top edge),
    so "A1" is the top-left tile and "C4" the 3rd column, 4th row. Viewport coords, not image
    coords: after a zoom, a tile is that share of what was on screen.

    The measured fields (`channels`, `segCount`, `pops`, `tracks`) cover the SAME tiles: they are
    computed over `landscape.viewport.view = {x0, y0, x1, y1}`, the level-0 image rectangle on screen
    — so a tile spans `(x1-x0)/cols × (y1-y0)/rows` image px. In physical units, one tile is
    `address.extentUm.x / cols` by `address.extentUm.y / rows` (the visible extent; absent when the
    image is uncalibrated). Parts of the view off the image have no `channels`. A rotated or
    perspective 3D view has no flat rectangle, so its landscape is category-only (schemaVersion 1)
    — say so rather than counting from the pixels.

    TIME. `address.t` is the frame index; `address.timeS = {elapsed, interval}` (seconds) gives real
    time when the image has a frame interval — quote that, not the index, for "how long".

    Landscape schema is versioned:
      - `schemaVersion: 1` — category-only. `tiles[i] = {id, row, col, category, stats}`.
      - `schemaVersion: 2` — augmented with backend-only per-tile fields, ALL sparse by
        visibility (each appears only if the matching layer was on at share time):
          • `tiles[i].channels = {<channelName>: {mean, snr}}` — per-channel mean + SNR from
            the raw multi-channel plane, untangling the colour-blend. A yellow tile might read
            "high mean on Tcells, low mean on SHG" even when its category is `bright-textured`.
            `mean` is in [0, 1] of the channel's fixed display range (`sourceRun.channels.range`),
            so it does not shift when something bright enters elsewhere in the view.
          • `tiles[i].segCount` — how many segmented objects have a centroid inside this tile
            at the shown t. The "5 vs 12 cells" answer a downsampled composite can't give.
          • `tiles[i].pops = [{path, name, count, layer}]` — which populations occupy this tile at
            the shown t, one entry per pop with count > 0, from every segmentation and pop type the
            viewer draws. `layer` indexes `sourceRun.pops` — that entry's `valueName` is the
            segmentation (older captures have no `layer` and count only the pop manager's one set).
            To mark member cells, call `mark_cells` with that `valueName` as `value_name`; `path`
            names the pop within it. Populations with 0 count in a tile are ABSENT — infer nothing from a
            missing entry beyond "not visible here or not toggled on".
          • `tiles[i].tracks = {count, meanDuration?, meanSpeed?}` — per-tile tracks summary.
            `count` = distinct tracks with a cell in this tile at t; `meanDuration` = mean
            full-lifetime frame count across those tracks; `meanSpeed` = mean instantaneous
            per-cell speed here at t (absent when the segmentation has no `live.cell.speed`).
            The "is anything moving in this region" answer the static composite can't give.

    Prefer these fields over guessing from the composite when v2 is available: `channels` for
    "which channel dominates this bright tile", `segCount` for "how densely populated is this
    region", `pops` for "which cell type sits here", `tracks` for "is there motion here".
    A missing field on a v2 tile means the corresponding layer was off — fall back to your
    visual read, don't infer zero.

    A v2 landscape may also carry `sourceRun` at the landscape (not tile) level — a per-field
    bag naming the run/vn/version that produced each augmented field:
      • `sourceRun.segCount = {valueName, labelsVersion}` — the label_props vn + resolved vN
      • `sourceRun.pops     = [{valueName, popType, gatingMtime}]` — one per pop layer counted, with
        its gating file's on-disk mtime (older captures: a single object)
      • `sourceRun.tracks   = {valueName, labelsVersion}`
      • `sourceRun.channels = {valueName, imageVersion, level, range, rangeSource}` — pyramid
        level read; `range = {<channelName>: [lo, hi]}` the window each mean is normalised by,
        `rangeSource` `viewer` (saved contrast) or `sampled` (older captures: no range, and means
        normalised per frame — not comparable)
    Use these to answer "which run produced this number", or to compare two capture envelopes
    and see whether the underlying gating map / re-tracked h5ad moved between shares. Channel
    means compare across captures only where `range` matches.

    A v2 landscape also carries `viewport` describing how the compute reduced Z, so a tile's
    counts and channel stats read consistently with the viewer that produced them:
      • `viewport.renderMode = 'plane'` — viewer was showing a single Z slice; centroids were
         filtered to `zLo ≤ round(centroid_z) ≤ zHi` (typically ±1 around the shown plane) and
         channels are the single-plane means. So `segCount: 8` means "8 objects in this tile,
         on or immediately adjacent to the visible slice", NOT "8 through the whole stack".
      • `viewport.renderMode = 'volume'` — viewer was showing a MIP; centroids were filtered to
         the slab bounds the viewer's Z slider had set (`zLo..zHi`), and channels are the
         per-pixel MIP across that slab. `segCount: 8` means "8 objects in this XY tile,
         summed across the MIP'd Z range".
    For a 2D image, renderMode is always 'plane' and the filter is a no-op. When comparing
    tile counts across two captures, check `viewport` first — same tile ID at same t under
    different renderMode / zLo / zHi legitimately produces different numbers.

    `capture_id` is what get_recent_captures returns as `captureId`. 404 if it doesn't exist (a
    hallucinated id, a project the user has since deleted, or a capture from a different install
    — the storage is per-project, not per-user).

    Overlay `kind` is one of `"rect" | "poly" | "stroke" | "circle" | "arrow"`; `geom` is
    payload-relative (0..1 in the frame's own coord space) — the caller (frontend) authored
    them, and their exact rendering is not this tool's concern.

    Multi-panel plot captures (surface `"plot"` from the module-page canvas Share) also carry a
    `panels: [{panelId, position:{x,y,w,h}, plotRef, dataSlice}]` field on the envelope. `position`
    is in the composite PNG's own CSS-px frame (top-left origin), so a mark in the overlay can be
    matched to the panel it sits over. `plotRef` names the plot spec + its ui state (measure,
    chart type…) at capture time; `dataSlice` names the images / segmentations / series involved.
    Use these to answer "which panel is which" rather than guessing from the image alone.

    LANDSCAPE COMPRESSION FOR MCP DELIVERY. A v2 landscape's tile bag is compressed before it
    leaves this tool, so the whole envelope fits under Claude Code's tool-result token cap. The
    stored envelope on disk keeps the fat form (Kiwi + frontend read that); the shape you see:
      • `landscape.channelNames: [str, …]` — union of channel names across tiles, first-seen order.
      • `landscape.popMap: {"<key>": {path, name, valueName?, popType?}}` — union of the visible pops, each
        resolved to its segmentation + pop type (a tile pop's `layer`).
      • Per-tile `channels: [mean, snr, mean, snr, …]` positional to `channelNames`
        (channel `i`'s stats live at indices `2i, 2i+1`).
      • Per-tile `pops: [[popKey, count], …]` — `popKey` is the string index into `popMap`.
      • Dropped from every tile: `row`, `col` (derivable from `id` via the cellLabel A1/B2 grid),
        `stats` (frontend-computed leftovers superseded by `channels` + `category` for augmented
        tiles).
      • Everything else (`id`, `category`, `segCount`, `tracks`) is verbatim.
    If a landscape is still too big to fit — a 64×64 grid with dense pops on a heavy image —
    use `get_capture_landscape_tiles(project_uid, capture_id, tile_ids=[...])` or `bbox=[x1,y1,x2,y2]`
    to fetch just the tiles under a marked region, still in the same slim shape.
    """
    envelope = _client.get_capture(project_uid, capture_id)
    frame_url = envelope.get("frame") or ""
    frame_b64 = frame_url.split(",", 1)[1] if frame_url.startswith("data:") else ""
    blocks: list = []
    if frame_b64:
        try:
            blocks.append(Image(data=base64.b64decode(frame_b64), format="png"))
        except Exception:  # noqa: BLE001 — a corrupt frame must not sink the envelope; keep going
            pass
    # Compress the capture envelope's landscape tile bag before returning — a 32×32
    # augmented v2 landscape serialises to ~640 KB, well past Claude Code's tool-result
    # token cap, and the peer session saw the tail sliced. The slim transform keeps every
    # field a reader actually needs (see landscape_slim.slim_landscape_for_mcp for the
    # shape). Fat form still lives on disk and in Kiwi.
    capture = envelope.get("capture", {})
    slim = slim_landscape_for_mcp(capture) if isinstance(capture, dict) else capture
    blocks.append(slim)
    return blocks


@_gui_tool
def get_capture_landscape_tiles(project_uid: str, capture_id: str,
                                tile_ids: list[str] | None = None,
                                bbox: list[float] | None = None) -> dict:
    """Fetch a SUBSET of a capture's landscape tiles — drill-down when `get_capture` is truncated.

    A dense landscape (32×32 with many populations, or 64×64 anywhere) can still overflow
    Claude Code's tool-result token cap even after the compression `get_capture` applies. This
    tool returns just the tiles you name, in the same slim shape `get_capture` returns for the
    landscape section — see that tool's LANDSCAPE COMPRESSION FOR MCP DELIVERY note.

    Pick one:
      • `tile_ids=["A1", "B2", ...]` — spreadsheet-style ids from a previous
        `get_capture`. Use when you already know which tiles matter.
      • `bbox=[x1, y1, x2, y2]` — frame-relative coords in 0..1 (same coord system the overlay
        marks use). Use when you have a mark from `mark_freeform` or a `stroke` in the
        capture's overlay and want the tiles UNDER that mark. The tool clamps to the grid and
        includes any tile the rectangle intersects.
    Both absent ⇒ returns the entire landscape (equivalent to `get_capture`'s landscape section).
    Both present ⇒ `tile_ids` wins (explicit list beats bbox).

    Returns a dict `{captureId, landscape: {grid, legend, channelNames?, popMap?, tiles: [...]}}`
    — just the landscape section, filtered. The other envelope fields (address, viewStateSnapshot,
    overlay, sourceRun, viewport) are NOT re-shipped here — call `get_capture` once for those,
    then use this tool for per-region tile detail. `viewport` still governs what the counts mean;
    the reduction rules on `get_capture`'s note apply to these tiles too.

    404 when the capture doesn't exist. Empty `tiles: []` when the filter matches nothing.
    """
    envelope = _client.get_capture(project_uid, capture_id)
    capture = envelope.get("capture") if isinstance(envelope, dict) else None
    if not isinstance(capture, dict):
        return {"captureId": capture_id, "landscape": {"tiles": []}}
    slim = filter_landscape_tiles(capture, tile_ids=tile_ids, bbox=bbox)
    return {"captureId": capture_id, "landscape": slim.get("landscape") or {"tiles": []}}


@_gui_tool
def register_push_target(project_uid: str, session_label: str = "") -> dict:
    """Pair THIS Claude Code session with a Cecelia project for cross-session push (BIDIR Part 5).

    You RARELY need to call this by hand — every other tool with a `project_uid` auto-pairs on
    its first call per session, so a fresh session pairs the moment you check the project.
    Call this explicitly when: (a) the user asks you to re-pair after a session restart on
    Cecelia's side, or (b) they've spun up a new Claude session and want push delivery for a
    project you haven't touched yet.

    Reads `CLAUDE_CODE_MESSAGING_SOCKET` + `CLAUDE_CODE_MESSAGING_TOKEN` (exported by Claude
    Code v2.1.224+) from this process's env — no arguments beyond `project_uid` are needed. If
    those env vars are missing, this session isn't reachable for push and the tool errors; the
    frontend's clipboard/toast fallback stays active as designed. `session_label` (optional)
    labels the pairing in the frontend's "paired" chip; defaults to the first 8 chars of the
    session id.

    Once paired, Cecelia can push a plain-text capture-arrived
    notification directly to this session over its inbox socket, so you learn about a shared
    frame without the user leaving the viewer. This is a NOTIFICATION channel only — pairing
    doesn't grant any new code or execution access.

    Returns `{ok: true}` on success.
    """
    return _client.register_push_target(project_uid, session_label)


@_tool
def get_object_ids(project_uid: str, image_uid: str, value_name: str,
                   kind: str = "cells", limit: int = 200, sample: bool = False) -> dict:
    """Real cell / track ids for a segmentation — call this BEFORE mark_cells / mark_tracks.

    The point-out tools take literal ids (`labels=[…]` for cells, `trackIds=[…]` for tracks).
    Without this tool you'd be guessing — ids are per-vn and start at whatever the segmentation
    banked, not necessarily 1. A mark on an id that doesn't exist renders as nothing.

    `kind`: `"cells"` (per-cell label ids from `label_props`) or `"tracks"` (per-track ids from
    `track_props`, one row per track). A segmentation with no tracks returns `ids=[]`, `total=0`.

    Payload is capped at `limit` (default 200, max 5000) so a 50-000-cell segmentation doesn't
    ship half a MB per call. Response reports `total` + `truncated` so you know when you're
    seeing a slice. Set `sample=True` to get a stride-uniform sample across the WHOLE population
    (deterministic — same call, same sample) — useful when you want coverage rather than "the
    first 200 which are all in one corner".

    Returns `{kind, valueName, ids: [Int, …], total, truncated, sampled}`.
    """
    return _client.get_object_ids(project_uid, image_uid, value_name, kind, limit, sample)


@_tool
def get_rois(project_uid: str, image_uid: str, name: str = "", objects: bool = False) -> dict:
    """An image's ROI sets — a "Find ROIs" run's or one you added with add_roi_set — merged with the
    person's review of each ROI. `name` picks the set (default: `default`, else the first); `suffixes`
    lists them all. Each ROI: `id`, `rank`, `t0`–`t1`, `box` (inclusive level-0 px), `centroid`,
    `objectLabels`, `reason` (yours, on a set you added), `status` (pending / accepted / rejected /
    flagged / claude-labelled) and `review` (`userLabel`, `note`, `claudeLabel`). `labels` are the
    review labels the set offers; `madeBy.via == "claude"` marks a set you added. `objects=True`
    adds each ROI's objects with their frame and place. Read the person's verdicts here before
    you count events or report a rate. A `name` the image has no set of is an error, never another set."""
    out = _client.get_rois(project_uid, image_uid, name, objects)
    # the list route falls back to the image's default set for the viewer's remembered name; asked by
    # name, another set's ROIs and verdicts would be counted as this one's
    if name and isinstance(out, dict) and out.get("suffix") != name:
        return {"error": f"no ROI set {name!r} on this image", "suffixes": out.get("suffixes", [])}
    return out


@_tool
def add_roi_set(project_uid: str, image_uid: str, rois: list[dict], name: str = "claude",
                value_name: str = "", labels: list[str] | None = None, note: str = "",
                replace: bool = False) -> dict:
    """Save candidate events you found (a scratch detector, a table, your own look) as an ROI SET on
    one image, for the person to step through in the viewer's ROI list: each row jumps the viewer to
    the frames and place and outlines the objects; they accept / reject / label by key, and record
    movies or figures of the ROIs from the viewer's Movie section (*View | ROIs*). The same list a
    "Find ROIs" run makes — use it whenever you have more than a couple of places to show.

    `rois`, in rank order (≤ 500), each with any of:
      - `objects`: label ids in `value_name` (get_object_ids / pop tables) — their frames and places
        are read from the segmentation, so an id it does not have is refused
      - `t0`, `t1`: frames (default: the objects' first and last frame) — widen them to show what
        happens before and after
      - `box`: {x0, x1, y0, y1, z0, z1} inclusive level-0 px, or `center` {x, y, z} + `radius` px;
        default: the objects padded by a few pixels
      - `reason`: one short line — why this is a candidate (shown on the row)
      - `score`: your ranking number
    `labels`: the review choices offered, e.g. ["real", "flicker", "unsure"] (default: of interest,
    artefact, unsure). `note`: one line on what the set is (how you found the candidates).
    `name` never overwrites: a taken name gets `_001`, … — the reply's `suffix` is the name used.
    `replace=True` rewrites a set YOU added (reviews of unchanged ROIs stay); anyone else's is refused,
    and so is a replace that would move or change an ROI the person already reviewed.
    One set per image; for many images, one call each with the same `name`. Tell the person where
    to look: the viewer's ROIs section, set `<suffix>`."""
    return _client.add_roi_set(project_uid, image_uid, name, rois, value_name, labels, note, replace)


@_tool
def propose_roi_label(project_uid: str, image_uid: str, name: str, roi_id: str, label: str = "",
              confidence: float = 0.5, reason: str = "", object_ids: list[int] | None = None,
              frames: list[int] | None = None, flag: bool = False, undo: bool = False) -> dict:
    """Propose a verdict on one ROI of a set (`name`, `roi_id` from get_rois): `label` is one of the
    set's `labels`, with `confidence` 0–1, a one-line `reason`, and the `object_ids` / `frames` (inside
    the ROI) it rests on. It shows as your column beside the person's; it never accepts, rejects or
    sets their label. `flag=True` marks an undecided ROI for a second look. `undo=True` reverts your
    latest change on it. Label only what you actually looked at (a figure or the viewer)."""
    if undo:
        change: dict = {"undo": True}
    else:
        change = {}
        if label:
            change["claudeLabel"] = {"label": label, "confidence": confidence, "reason": reason,
                                     "objectIds": list(object_ids or []), "frames": list(frames or [])}
        if flag:
            change["status"] = "flagged"
    return _client.propose_roi_label(project_uid, image_uid, name, roi_id, change)


@_tool
def get_recent_logs(level: str = "", source: str = "", limit: int = 100) -> list:
    """Recent lines from the app's console — everything the backend SIDE says, newest last.

    This is where a **Julia-side task crash lands** (e.g. a task that dies before its Python
    subprocess starts) — it does NOT appear in `get_task_log`, which only captures the Python
    process's stdout. When `poll_observations` shows a `repeat_attempts` / a task keeps failing but
    the task log looks empty, call this to find the actual error.

    Each record is `{seq, ts, level, source, message, detail?}`. Two fields are worth using:

    - **`detail` carries the formatted stacktrace** for anything logged with an exception. The
      `message` is the one-line summary; if you are diagnosing, read `detail`.
    - **`source` says which process spoke** — `backend` (the Julia server), `napari` (viewer bridge
      :7655), `preview` (task-preview worker :7656), `runner` (detached task runner :7657),
      `notebooks` (Pluto :7660). A Python traceback from any of the children arrives as ONE record
      with the frames in `detail`. Pass `source` to filter to one of them.

    `level` optionally filters to "info" / "warn" / "error" (default: all). `limit` caps how many of
    the most-recent lines are returned. It's a process-wide ring buffer (~500 records, not persisted,
    not per-project), so it's for *live/recent* diagnosis, not historical forensics.
    """
    logs = _client.get_recent_logs().get("logs", [])
    if level:
        logs = [l for l in logs if str(l.get("level", "")).lower() == level.lower()]
    if source:
        logs = [l for l in logs if str(l.get("source", "")).lower() == source.lower()]
    return logs[-limit:] if limit and limit > 0 else logs


@_gui_tool
def poll_observations(project_uid: str) -> dict:
    """Drain the observer's pending observations since the last poll — the "sit next to me" signal.

    Call this periodically while watching a project. Returns `{observations, stats}`:

    `observations` is a list (often empty — most of the time nothing is worth surfacing) of:
    - `repeat_attempts`: the same function has run >3 times on one image this session
      (`imageUid`, `fn`, `attempts`, `completed`/`failed` tallies, `lastOutcome`). This is the core
      signal — surface it: "you've run cellpose on this image N times; want to talk through the goal?"
    - `image_note_added`: the user added a note to an image (`imageUid`, `note`) — ask *why* if the
      decision looks unusual; the answer belongs in the lab log.
    - `lab_log_entry_added`: a user (non-[Claude]) lab-log entry appeared (`summary`).

    `stats` reports the session throttle/cost state (`surfacedCount`, `surfaceCap`, `throttled`,
    `estimatedTokens`, `enabled`). Once `surfaceCap` observations have been surfaced, the observer
    goes quiet: `observations` stays empty and further patterns are appended to the lab log silently
    (so nothing is lost) — see `stats.throttled`. When `enabled` is false (see `set_observer_active`)
    `observations` is always empty.

    Empty `observations` ⇒ stay silent.
    """
    observations = _monitor.poll(project_uid)
    # Throttle-suppressed observations are flushed to the lab log silently, so a busy session still
    # records its patterns without spending chat tokens narrating them (OBSERVER.md §6).
    suppressed = _monitor.drain_for_log()
    if suppressed:
        _flush_to_lab_log(project_uid, suppressed)
    return {"observations": observations, "stats": _monitor.stats()}


@_gui_tool
def set_observer_active(active: bool) -> dict:
    """Turn the live observer on or off (the off switch, per OBSERVER.md §6).

    When off, `poll_observations` surfaces nothing — but attempt counting keeps running in the
    background, so turning it back on resumes with full history. Use this if the observer becomes
    noisy or the user wants to work undisturbed. Returns the current session stats.
    """
    _monitor.set_enabled(active)
    return _monitor.stats()


@_gui_tool
def get_observer_stats() -> dict:
    """The observer's running per-session state without draining anything: whether it's `enabled`,
    how many observations were `surfacedCount` (vs the `surfaceCap`), whether it's `throttled`, and a
    rough `estimatedTokens` cost. The token figure is an ESTIMATE (surfaced x ~2.5k) — the server
    can't see Claude's real usage — meant as a running gauge, not a bill."""
    return _monitor.stats()


def _flush_to_lab_log(project_uid: str, suppressed: list) -> None:
    """Append throttle-suppressed observations to the lab log as one compact [Claude] block. Best-
    effort — never let a lab-log write failure break a poll."""
    lines = ["_(observer throttled — logged silently, not surfaced)_"]
    for obs in suppressed:
        if obs.get("type") == "repeat_attempts":
            lines.append(f"- repeat: `{obs.get('fn')}` on image {obs.get('imageUid')} "
                         f"x{obs.get('attempts')} ({obs.get('completed')} ok / {obs.get('failed')} failed)")
        elif obs.get("type") == "image_note_added":
            lines.append(f"- note on image {obs.get('imageUid')}: {obs.get('note')}")
        elif obs.get("type") == "lab_log_entry_added":
            lines.append(f"- user log entry: {obs.get('summary')}")
    try:
        _client.append_lab_log(project_uid, CLAUDE_AUTHOR, lines)
    except Exception:  # noqa: BLE001 — best-effort; a poll must not fail on a lab-log write error
        pass


def main():
    # Best-effort: subscribe to the API's WS event stream so the monitor can detect patterns. If the
    # backend isn't up yet the listener reconnects on its own; the read tools work regardless.
    start_listener(_monitor, api_url_to_ws(_API_URL))
    mcp.run(transport="stdio")


if __name__ == "__main__":
    main()
