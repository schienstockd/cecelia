"""cecelia-autonomous: the MCP server that STARTS work beside the read-only observer — start work, wait
for it, draw gates. Three callers: the agent-eval runner (`scripts/agent_eval/run_app.py`) starts it with
``CECELIA_MCP_PROJECT`` set to a disposable project; the chat launcher (`chat.py`, ``CECELIA_MCP_NO_GUI=1``)
for a user with no GUI at all; and the Cecelia plugin (``CECELIA_MCP_GUI=1``, `gui_mode.py`) in a GUI
user's own session, where it offers only the run and wait tools, each call approved by the user.
The guard and its allow-list live in ``cecelia_mcp.autonomous``.

Run:   CECELIA_MCP_PROJECT=<uid> [CECELIA_MCP_PREFIX=agent] PYTHONPATH=mcp:python python -m cecelia_mcp.autonomous_server
"""
from __future__ import annotations

import functools

from mcp.server.mcpserver.exceptions import ToolError

from cecelia_mcp.autonomous import (AutonomousClient, LockViolation, allowed_projects, locked_project,
                                    required_prefix, scratch_enabled, user_approves_each_call)
from cecelia_mcp.caller import CallerMCPServer
from cecelia_mcp.issue_report import failure_text, note_failed_runs
from cecelia_mcp.gating_views import register_gating_tools
from cecelia_mcp.figure_tools import register_figure_tools
from cecelia_mcp.gui_mode import gui_mode_enabled
from cecelia_mcp.no_gui import no_gui_enabled
from cecelia_mcp.promote import PromoteError, promote_analysis
from cecelia_mcp.scratch import ScratchError, ScratchSupervisor
from cecelia_mcp.tool_kinds import annotations_for

INSTRUCTIONS = (
    "Runs analysis in ONE Cecelia project (the locked one) without a human at the keyboard. Use it "
    "beside cecelia-observer: the observer READS (lineage, measures, task logs, behaviour) and "
    "DESIGNS (create_chain); this server STARTS work (run_task, run_chain), WAITS for it "
    "(wait_for_tasks, wait_for_chain) and GATES (gate_histogram → add_gate dry_run + gate_examples → "
    "add_gate → gate_cells_view; add_boolean_pop for 'X but not Y' / 'X or Y'; add_filter_pop for rules on measures; add_cluster_pops to group a run's clusters, set_cluster_pops to regroup yours). "
    "Run pipelines as chains (create_chain → run_chain) so the Chains page holds what "
    "ran; run_task is for a single task outside a chain. Everything you do is recorded."
)
# No-GUI mode (no_gui.py): the user is at the keyboard and there is no GUI, so this server is also
# how data gets in. Only then are the three creation tools registered at all.
NO_GUI_INSTRUCTIONS = (
    " There is NO GUI in this session: the user works only through you. New data comes in with "
    "create_project → create_set → register_images (absolute file paths), then run_task "
    "`importImages.omezarr` over the new image uids to convert them — nothing is analysable before "
    "that import is done. Projects you create join this session's lock."
)
# GUI mode (gui_mode.py): the user's own session, the app open, each call approved at the keyboard.
GUI_INSTRUCTIONS = (
    "Starts work in the project the user has OPEN in Cecelia, with them approving each call: run_task / "
    "run_chain what you designed together (the observer's create_chain), then wait_for_tasks / "
    "wait_for_chain. The run shows in their Task Manager, where they can cancel it. Refused here, and "
    "for the user to run instead: anything that changes their results or what their images open on "
    "(measuring or tracking into a label set THEY made, except track measures on tracks that have none; a "
    "new image version such as denoising), a run "
    "whose output can't be checked, and any run that would replace an existing output — the refusal "
    "names a free name to use instead. A new segmentation (measured or not: your runs never become the "
    "set their images open on; a measure is refused on an image whose default is unclear), measuring or tracking into a set you made, a new image (bin, crop, "
    "register) and a new cluster, region or HMM name run. A chain that segments and then tracks or measures "
    "its own new set runs. Before a long or GPU run, say what it is and roughly how "
    "long it takes. replace_gate moves a gate the observer's set_gate refuses (the user's, or one a run read) — "
    "only when they asked you to redo it: dry run, old → new count to them, then the call with expect_count. "
    "record_roi_movies renders an ROI set as movies onto their Movies page — the way to show candidate "
    "events as movies."
)
# Both of those modes (scratch_enabled) also get run_scratch and promote_scratch.
SCRATCH_INSTRUCTIONS = (
    " run_scratch runs Python against the project's data with the readers preset, and keeps its state "
    "between calls (preview_task there tries segmentation settings on a region): use it to explore, not to report — before you answer, promote_scratch the code behind "
    "each number you report. promote_scratch keeps a scratch analysis as a module and reruns it "
    "clean, so its tables live in the project. After you write a custom module (docs/CUSTOM_MODULES.md), "
    "reload_modules loads it: never ask the user to press Reload."
)
if no_gui_enabled():
    INSTRUCTIONS += NO_GUI_INSTRUCTIONS
if gui_mode_enabled():
    INSTRUCTIONS = GUI_INSTRUCTIONS
if scratch_enabled():
    INSTRUCTIONS += SCRATCH_INSTRUCTIONS

_client = AutonomousClient()   # this user's backend: loopback.default_base_url()
mcp = CallerMCPServer("cecelia-autonomous", instructions=INSTRUCTIONS)


def _tool(fn):
    @functools.wraps(fn)
    def wrapped(*args, **kwargs):
        try:
            return fn(*args, **kwargs)
        except ToolError:
            raise
        except (LockViolation, ScratchError, PromoteError) as e:
            raise ToolError(str(e)) from e
        except Exception as e:   # a server error or crash also points at report_issue
            raise ToolError(failure_text(e)) from e
    return mcp.tool(annotations=annotations_for(fn.__name__))(wrapped)   # its kind, from tools.json


@_tool
def get_lock() -> dict:
    """Which project this session may run work in, and the output-name prefix it must use (empty =
    none). Call first; every other tool refuses a different project. `projectUids` lists every
    allowed project — in a session with no GUI, the projects it created join it; with the GUI
    (`gui: true`) it is the project open in Cecelia, and follows the user when they switch."""
    if gui_mode_enabled():
        open_uid = _client.gui_project()
        return {"projectUid": open_uid, "projectUids": [open_uid] if open_uid else [],
                "prefix": "", "noGui": False, "gui": True}
    return {"projectUid": locked_project(), "projectUids": allowed_projects(),
            "prefix": required_prefix(), "noGui": no_gui_enabled(), "gui": False}


def _no_gui_tool(fn):
    """A tool that exists only in no-GUI mode — the eval sandbox never sees it."""
    return _tool(fn) if no_gui_enabled() else fn


@_no_gui_tool
def create_project(name: str) -> dict:
    """Create a new, empty project (named `name`, unique) and add it to this session's lock. Returns
    `{projectUid}`. Then create_set, register_images, and run_task `importImages.omezarr`."""
    return _client.create_project(name)


@_no_gui_tool
def create_set(project_uid: str, name: str) -> dict:
    """Create a set (a group of images, e.g. one experiment or one condition) in the project. Returns
    `{setUid}`. A set name must be unique in the project."""
    return _client.create_set(project_uid, name)


@_no_gui_tool
def register_images(project_uid: str, set_uid: str, paths: list[str]) -> dict:
    """Add image files to a set — absolute paths to microscopy files (.czi, .lif, .nd2, .ims, .tif,
    .ome.tiff …) on this machine. Returns `{images: [{imageUid, name}], skipped}`; `skipped` lists
    paths that are not existing files. The images are PENDING until converted: run_task
    `importImages.omezarr` with their uids (get_module_params lists its params; the defaults suit
    most files), then wait_for_tasks."""
    return _client.register_images(project_uid, set_uid, paths)


@_tool
def run_task(project_uid: str, fun_name: str, params: dict, image_uids: list[str],
             set_uid: str = "") -> dict:
    """Start ONE task, exactly as the module page's Run button does. `fun_name` is `category.task`
    (get_module_params on the observer lists them with every param's key/default/range — pass the
    params you mean; omitted ones take the spec default). To TRY segmentation settings first, run_scratch's
    `preview_task` runs the same compute on a small region in seconds. Image-scope tasks start once per image;
    set-scope tasks (e.g. `behaviour.hmm`) start once with all `image_uids` + `set_uid`.

    Returns `{tasks: [{taskId, imageUid, status, log}]}` — `status` is "submitted" or "failed" (an
    immediate refusal; `log` says why). Then call wait_for_tasks with the ids. A task that NAMES an
    output (a segmentation, an HMM column) is refused unless the name carries the session prefix.
    A segmentation under a name the image already has is refused with a free one to use instead — use
    it. `overwrite: true` is refused unless every output carries the prefix (only this session's own
    outputs). In a GUI session, a run that measures or tracks into a label set the user made, mints an
    image version or declares no output it can be checked by is refused, and so is any run that would
    replace an existing output — that refusal also names a free one. A run that only adds new cell-table
    columns it declares (HMM states, cell contacts, motifs, lens scores, a first track_measures on the
    user's tracks) runs. A lens query scores every image of its region run, not only `image_uids`: tell the
    user so before you start one. Whether a run is allowed is this server's
    call: try it, rather than tell the user it would be refused. A new segmentation, measured or
    not, runs: a run you start never becomes the set the user's images open on. A measure is refused
    on an image whose default segmentation is unclear (no default recorded, pages disagree).
    A file or folder param (`labelsPath`, `outDir`, …) must be a path inside the project's folder or
    the default export folder; any other path fails the task, naming the param. Leave `outDir` empty
    for the default."""
    out = _client.run_task(project_uid, fun_name, params, image_uids, set_uid)
    return note_failed_runs(out, any(t.get("status") == "failed" for t in out.get("tasks") or []))


@_tool
def wait_for_tasks(task_ids: list[str], timeout_s: int = 900) -> dict:
    """Block until every task in `task_ids` reaches a terminal state (done / failed / cancelled /
    interrupted) or `timeout_s` passes (max 1800). Returns `{finished, states: {taskId: status}}`.
    A task's log is the observer's get_task_log(project, image, fun)."""
    out = _client.wait_tasks(task_ids, min(max(timeout_s, 10), 1800))
    return note_failed_runs(out, "failed" in (out.get("states") or {}).values())


@_tool
def run_chain(project_uid: str, chain_name: str, image_uids: list[str]) -> dict:
    """Run a chain (authored with the observer's create_chain) over `image_uids` — the
    same `chain:run` the Chains page's Run button sends. Every node's params are checked against the
    lock first. A node's file or folder param outside the project fails that node, as in run_task.
    With the GUI open, a step may write into a label set an upstream step of the chain creates (segment →
    track). Any other set the user made is refused, as in run_task, except a first track_measures on its
    tracks. A lens query step also scores the other images of its region run: tell the user first.
    Returns `{runId}`; then wait_for_chain. To change a chain, create a new one under a
    new name (create_chain never overwrites) and run that — both stay on the Chains page as the record."""
    return _client.run_chain(project_uid, chain_name, image_uids)


@_tool
def wait_for_chain(project_uid: str, run_id: str, timeout_s: int = 1800) -> dict:
    """Block until chain run `run_id` stops (no node queued or running) or `timeout_s` passes (max
    3600). Returns per-image node statuses — `failed` / `skipped` nodes are where to look; the
    observer's get_task_log has the error. `waiting: true` = parked at a manual step for a person:
    not finished, and nothing here can continue it."""
    out = _client.wait_chain(project_uid, run_id, min(max(timeout_s, 10), 3600))
    return note_failed_runs(out, any(s == "failed" for nodes in (out.get("imageStates") or {}).values()
                                     for s in (nodes or {}).values()))


def _approved_tool(fn):
    """A tool that exists only where a user approves each call (GUI mode, no-GUI chat) — never in the eval
    runner, which has no unapproved code path (`user_approves_each_call`): run_scratch, promote_scratch,
    reload_modules, replace_gate."""
    return _tool(fn) if user_approves_each_call() else fn


# This session's scratch kernel: one per MCP server process, i.e. per Claude session (scratch.py).
_scratch = ScratchSupervisor(_client.project_dir)


@_approved_tool
def run_scratch(code: str, reset: bool = False, timeout_s: int = 300) -> dict:
    """Run Python against this session's Cecelia project and see the result — for EXPLORING: finding a
    number, checking a hunch, prototyping a step. A kernel: names you define stay for the next call
    (`reset=true` starts a clean namespace). The project is the one open in Cecelia (no GUI: this
    session's project). The first call starts the kernel (a few seconds).

    Preset: `cc` the project — `cc.sets` {set uid: {name, images: [uids]}}, `cc.images` {uid: image},
    `cc.image(uid_or_name)`, `cc.set_images(set_uid_or_name)`; per image `.name`, `.set_name`, `.attr`,
    `.task_dir`, `.channel_names`, `.label_props(value_name)` (its cell table: `.view_cols([...])`,
    `.view_centroid_cols()`, `.filter_by_label(ids)`, `.as_df()`; intensity columns by channel name),
    `.pop_df(pops, cols, value_name, pop_type)` (a flow / clust / region population's cells on one
    existing segmentation, membership from Cecelia's gates), `.pixels(value_name=None)` /
    `.labels(value_name)` (the image / mask store as pyramid levels, level 0 first, `.axes` names them;
    slice what you need), `.gate_df(df, value_name)` (the gates drawn on that segmentation, applied to a
    table of your own: a boolean column per population), `.client`.
    `SCRATCH` (a Path): this session's folder in the project — save tables and figures there (matplotlib
    is headless: `savefig(SCRATCH / "x.png")`, then read the PNG with your file tools; to show it to the
    user, add_to_canvas with view "scratch" and that file). For a plot the user should see in
    Cecelia's own style, `save_plot(spec, df, "name")` checks an Observable Plot spec (marks and
    transforms by name, no code; refused with every reason) and writes `SCRATCH/name.plot.json`; show it
    the same way. Shape and allowed names: docs/PLOTS.md → Agent plot specs. To show label ids you
    computed over a region in the user's open viewer: `show_layer(image, labels, bounds, name=…,
    source=px)` — `bounds` `{axis: (lo, hi)}` in level-0 px, or the `region` get_viewer_screenshot
    replies with; `source` the `.pixels()` you read (else the active version, named in the reply). It
    is drawn in the mask slot marked ✦ (a task preview or a run the user watches still wins), a second
    call under the name replaces it, and only the user closes it. To show one channel you computed (a
    denoised channel, say) in place of its source: `show_layer(image, plane, bounds, kind="image",
    channel="CD8", name=…, source=px)` — `channel` an index or a channel name; the values must fit the
    source's dtype unchanged (scale and cast first; refused otherwise). It is badged "✦ scratch" on
    that channel, a task preview of the same channel wins, and it is independent of a labels layer.
    To try a segmentation task's settings: `preview_task(image, "segment.cellpose", params, bounds, name=…,
    measure=True)` — the task's own compute on a region, normalised as the full run, in seconds instead of a
    run over the image. One z plane; `T` may be a range; params as run_task's, omitted ones as the run fills
    them. It shows the labels itself and returns `labels`, `counts`, `notes` and `table` (for `gate_df`; on
    a z-stack it has no `area`, only `plane_area`). Show
    every variant you compare, each under its own `name`, before you report a winner. SCRATCH is a working
    folder: an export drops it, and it is deleted 30 days after its last write (`scratch_kept_until` in
    the reply). Also `pd`, `np`,
    `LabelPropsView`, `PopUtils`. Read cell tables and images through these readers, never a raw .h5ad.

    The reply: `output` (stdout + stderr), `value` (the last line's value, if it is an expression; a
    DataFrame as shape + head), `error` (the traceback), the files the call made or changed in SCRATCH,
    `kept` (what it returned or saved is not kept), `labels_not_shown` (it made labels the user has not seen), `wrote_outside_scratch` (your code's own writes elsewhere —
    scratch never writes into the project)
    and `changed_during_this_call_by_anyone` (a walk of the project; it does not see writes inside a
    .zarr store). Output over ~20k characters is cut: write big things to a
    file. One call at a time; past `timeout_s` the call is stopped and the namespace may be partial.

    Scratch is for finding a number, never for reporting one: before you answer, promote_scratch the
    code behind each number you report, so it reruns clean and its table lands in the project's
    analyses/ (or report it from a registered step, a tool or a notebook). Calling it indicative does
    not keep it."""
    project_uid = _client.scratch_project()
    return _scratch.run(project_uid, code, reset=reset, timeout_s=timeout_s)


@_approved_tool
def promote_scratch(name: str, code: str, image_set: str, run: str = "run1", label: str = "",
                    timeout_s: int = 1800) -> dict:
    """Keep an analysis you found in scratch, and prove it by a clean rerun: `code` becomes a kept
    analysis — a set-scope module `analysis.<name>` in the user's modules folder — and runs ONCE on the
    set `image_set` (uid or name) through run_task, with run_task's rules, then waits for it.

    `code` is self-contained Python, not the kernel's history: a fresh process runs it with the names
    run_scratch presets (`cc`, `pd`, `np`, the readers), `SCRATCH` pointing at the run's own folder
    `<project>/analyses/<name>/<run>/`, plus `IMAGE_UIDS` (the set's included images), `PARAMS` and
    `RUN`. There `cc` sees only those images (`cc.images`, `cc.sets`, `cc.set_images`), so the run, its
    record and a rerun on another set cover the same images; a set named in the code that the run is not
    on is an error. Save every table and figure to SCRATCH. Seed anything random (`random_state=`,
    `np.random.default_rng(0)`): a rerun must give the same numbers. That folder goes with an export; scratch/ does not.
    `name` is camelCase (`afVsOldPops`). Calling again under the same name rewrites the code; give a new
    `run` — an existing run is never replaced (the refusal names a free run name). The modules folder is
    the machine's: a name another project's kept analysis holds is refused.

    Returns run_task's tasks, wait_for_tasks' `states`, `outDir` and the `files` the run wrote. Check those
    files against what you found in scratch before you report: a number you report from them names the
    file and `analysis.<name>` run `<run>`. A failed run's error is in the observer's get_task_log."""
    project_uid = _client.scratch_project()
    return promote_analysis(_client, project_uid, name, code, image_set, run, label,
                            min(max(timeout_s, 10), 1800))


@_approved_tool
def reload_modules() -> dict:
    """Load the custom modules you just wrote into the user's modules folder (docs/CUSTOM_MODULES.md), so
    run_task and chains can use them: what Settings → Custom modules → Reload does. Say what the module does
    before you call it. promote_scratch loads its own.

    Returns `loaded` and `removed` (paths), `failed` (`{path, error}`: fix the file and call again) and
    `clashes` (a task name another module already holds). A new `.jl` loads; an edit to a `.json` or a
    `_run.py` needs no reload; an edit to a `.jl` that is already loaded does NOT take effect until the user
    restarts Cecelia (`restartNeeded`, `stale`), so get the `.jl` right first and keep the logic in `_run.py`."""
    return _client.reload_modules()


@_approved_tool
def record_roi_movies(project_uid: str, image_uid: str, roi_set: str, roi_ids: list[str] | None = None,
                      label_set: str = "", version: str = "", fps: int = 15, pad_frames: int = 2,
                      sheet: str = "also", suffix: str = "", label_contour: int = 1) -> dict:
    """Render movies of an ROI set (add_roi_set's, or a Find ROIs run's) onto the project's Movies
    page — the viewer's Record → ROIs, without the viewer. When the user asks to SEE candidate events
    as movies, this is the way: never a renderer of your own, never files copied into movies/.

    One mp4 per ROI: a crop about twice its box, its z planes (max over them) and its frames ±
    `pad_frames` (0–60), drawn
    with the image's own channel colours and contrast, a timestamp and a scale bar. `roi_ids` picks
    ROIs (get_rois lists them; empty = the whole set, by rank). `label_set` outlines that
    segmentation (empty = no outlines; `label_contour` is the outline width, 0 = filled); `version` the
    image version (empty = the default). `sheet`: "also" adds one contact-sheet movie of every ROI,
    "only" makes just the sheet, "" none. `suffix` is added to the file names. A taken name gets a
    number — nothing is replaced. One image per call; for a set on several images, one call each.

    Returns run_task's shape: `{tasks: [{taskId, status, log}]}`; then wait_for_tasks. The movies are
    tagged `roi` and the set's name, so the user finds them on the Movies page by the set's name."""
    out = _client.record_roi_movies(project_uid, image_uid, roi_set, roi_ids or [], label_set, version,
                                    fps, pad_frames, sheet, suffix, label_contour)
    return note_failed_runs(out, any(t.get("status") == "failed" for t in out.get("tasks") or []))


@_approved_tool
def replace_gate(project_uid: str, image_uid: str, value_name: str, path: str, gate: dict,
                 expect_count: int | None = None) -> dict:
    """MOVE any gate — the user's, or one a clustering, tracking or HMM run read — where set_gate refuses
    (`not_claude_made`, `used_by_runs`). Only for a gate the user asked you to redo. Two calls: without
    `expect_count` it is a dry run (the new count, nothing written); tell the user old → new count, then
    call again with `expect_count` = that count. That call re-checks it and refuses (409) if the gate
    would hold any other number. `gate` has add_gate's shape. The reply is add_gate's plus `superseded`:
    the user's populations it changed and the tasks that read them — those results are now stale
    (lineage shows them); say which need a re-run."""
    return _client.replace_gate(project_uid, image_uid, value_name, path, gate, expect_count)


# The gating toolset — the observer's, defined ONCE in gating_views.py. This server's client adds the
# project lock, the output-name prefix and the measured-segmentation check (`_gating_guard`).
# The figure toolset (figure_tools.py) — the observer's too; the project lock applies through `_request`.
# Not in GUI mode: the observer beside it already offers both, and a second copy of every gating tool
# would only split which one Claude picks.
if not gui_mode_enabled():
    globals().update(register_gating_tools(_tool, _client))
    globals().update(register_figure_tools(_tool, _client))


def main():
    mcp.run()


if __name__ == "__main__":
    main()
