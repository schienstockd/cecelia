"""The AUTONOMOUS surface: what an unattended agent needs beyond the observer — start a task or a
chain, wait for it, and draw a gate — behind its own allow-list and a hard project lock.

The observer (``client.py``) stays read-only by construction: it speaks HTTP only, and launching is
a WebSocket message. This module is the deliberate, separate exception, served by its own MCP server
(``autonomous_server.py``) that a session gets ONLY when it is started with the lock set:

  ``CECELIA_MCP_PROJECT``  the one project uid every call may touch (required — unset = refuse all)
  ``CECELIA_MCP_PREFIX``   optional: every output a run NAMES (segmentation, HMM column, cluster
                           suffix …) and every label set a downstream task writes INTO must start
                           with it, so an agent's results are never confused with the user's

Fixed-name cleanup outputs (``afCorrected``, ``driftCorrected``, ``denoised``) can't be prefixed —
the specs don't offer a name — which is why the lock is a whole PROJECT: the agent works in a
disposable one (``scripts/agent_eval/app_project.py`` builds it), never in the user's.

No-GUI mode (``pixi run chat``, ``CECELIA_MCP_NO_GUI=1``, ``no_gui.py``; docs/todo/HEADLESS_MODE_PLAN.md
D2) is the one other shape: an INTERACTIVE session, the user at the keyboard approving each call. There the lock is
the project the launcher named (may be unset — "new project") plus every project this session
created, and the session may create projects, sets and images (``NO_GUI_ROUTES``). Without the
switch those routes stay refused and the lock is exactly as above.

GUI mode (``CECELIA_MCP_GUI=1``, ``gui_mode.py``; docs/todo/AGENT_GUI_RUNS_PLAN.md) is the third: the
Cecelia plugin starts this server in a GUI user's own session. The lock is the project OPEN in the app,
checked per call; a run that changes the user's results or what their images open on, or that would
replace an existing output (``POST /api/tasks/write-check``), is refused (`gui_mode.write_refusals`). Only ``GUI_ROUTES`` are added.

Stdlib + ``websockets`` (already a dependency of the observer's listener).
"""
from __future__ import annotations

import json
import os
import secrets
import string
import time

from cecelia_mcp import gating_views as gv
from cecelia_mcp import figure_tools as ft
from cecelia.cecelia_client import project_folder
from cecelia.utils import loopback
from cecelia_mcp.client import ApiError, DisallowedRoute, claude_headers, http_json
from cecelia_mcp.gui_mode import gui_mode_enabled, new_label_set, write_refusals
from cecelia_mcp.no_gui import no_gui_enabled
from cecelia_mcp.wsclient import api_url_to_ws, ssl_kwargs

PROJECT_ENV = "CECELIA_MCP_PROJECT"
PREFIX_ENV = "CECELIA_MCP_PREFIX"

# (method, path) → the ONLY routes the autonomous server may call. Writes are gating only, and only
# inside the locked project; starting work is WebSocket (`task:run`, `chain:run`), not on this list.
AUTONOMOUS_ROUTES = frozenset({
    ("GET", "/api/tasks"),              # in-flight snapshot (queued/running)
    ("GET", "/api/tasks/recent"),       # terminal outcomes of recently finished tasks
    ("GET", "/api/tasks/history"),      # the on-disk run log (fallback once `recent` has rolled)
    ("GET", "/api/tasks/definitions"),  # task specs — the guard reads output-name declarations here
    ("GET", "/api/images"),             # the project's images + sets (to resolve a set uid)
    ("GET", "/api/chains/get"),         # a chain template (the guard checks every node the start dot runs)
    ("GET", "/api/chains/runs"),        # chain runs, newest first
    ("GET", "/api/chains/run"),         # one run's per-image node status
    ("GET", "/api/gating/channels"),    # gateable columns of a segmentation (`_gating_guard`)
}) | gv.GATING_ROUTES | ft.FIGURE_ROUTES   # figures (figure_tools.py) — writes are Claude's own only
                                        # the gating toolset's, the observer's too: its writes change
                                        # only what Claude drew (add-gate / add-boolean / add-filter /
                                        # set-own-gate / delete-own / copy-own)

# Allowed ONLY in no-GUI mode (`no_gui_enabled()`): getting data in, which the GUI's import wizard
# does there. Each is additive — a new project, a new set, new pending images.
NO_GUI_ROUTES = frozenset({
    ("POST", "/api/projects/create"),   # WRITE — a new project (joins this session's lock)
    ("POST", "/api/sets/create"),       # WRITE — a new set in an allowed project
    ("POST", "/api/images/register"),   # WRITE — pending images; importImages.omezarr converts them
})

# Allowed ONLY in GUI mode (`gui_mode_enabled()`): which project is open, and what a run would write.
GUI_ROUTES = frozenset({
    ("GET", "/api/projects"),           # most recently opened first — the project open in the app
    ("POST", "/api/tasks/write-check"), # read-only: what a run would write, and whether it replaces
})

# Allowed in GUI and no-GUI mode, the two where run_scratch is offered: where the projects live, so the
# scratch kernel can be given `<project>/scratch/<session>/` (scratch.py). Read-only.
SCRATCH_ROUTES = frozenset({
    ("GET", "/api/projects"),
    # promote_scratch (promote.py) and reload_modules: where the machine's modules live, and loading new ones
    ("GET", "/api/tasks/custom-modules"),
    ("POST", "/api/tasks/custom-modules/reload"),   # WRITE-ish — includes newly dropped `.jl` files
})

def user_approves_each_call() -> bool:
    """A user at the keyboard approves each call: GUI mode and no-GUI chat. Never the agent-eval
    runner, which is unattended. What only a user's approval may allow — run_scratch, replace_gate —
    is offered here and nowhere else."""
    return gui_mode_enabled() or no_gui_enabled()


def scratch_enabled() -> bool:
    """run_scratch is offered where a user approves each call and the agent has its own file tools."""
    return user_approves_each_call()


_TERMINAL = {"done", "failed", "cancelled", "interrupted", "skipped"}
_UID_ALPHABET = string.ascii_letters + string.digits


def new_task_id() -> str:
    return "".join(secrets.choice(_UID_ALPHABET) for _ in range(6))


class LockViolation(RuntimeError):
    """A call outside the locked project, or an output name without the required prefix."""


def locked_project() -> str:
    return os.environ.get(PROJECT_ENV, "").strip()


def required_prefix() -> str:
    return os.environ.get(PREFIX_ENV, "").strip()


# Projects this session created (no-GUI mode only) — they join the lock. In-process: the MCP server
# lives exactly as long as the Claude session, which is the scope D2 means.
_session_projects: set[str] = set()


def allow_session_project(project_uid: str) -> None:
    _session_projects.add(project_uid)


def allowed_projects() -> list[str]:
    lock = locked_project()
    extra = sorted(_session_projects) if no_gui_enabled() else []
    return ([lock] if lock else []) + [p for p in extra if p != lock]


def check_project(project_uid: str, gui_project: str = "") -> None:
    if gui_mode_enabled():
        if not gui_project:
            raise LockViolation("no project is open in Cecelia — ask the user to open the one to work in")
        if project_uid != gui_project:
            raise LockViolation(f"project {project_uid!r} is not the one open in Cecelia "
                                f"({gui_project!r}); this session may only run work there")
        return
    allowed = allowed_projects()
    if not allowed:
        if no_gui_enabled():
            raise LockViolation("this session has no project yet — create one with create_project, "
                                "or restart `pixi run chat <project>` to work in an existing one")
        raise LockViolation(f"{PROJECT_ENV} is not set — the autonomous server refuses every call")
    if project_uid in allowed:
        return
    if no_gui_enabled():
        raise LockViolation(f"project {project_uid!r} is not one this session may work in "
                            f"({', '.join(allowed)}); restart `pixi run chat <project>` to work "
                            "in another")
    raise LockViolation(f"project {project_uid!r} is not the locked project {allowed[0]!r}; "
                        "this session may only run work in that one")


# ── the output-name guard ──────────────────────────────────────────────────────────────────────────

def _flat_params(spec_params):
    for p in spec_params or []:
        if not isinstance(p, dict):
            continue
        if p.get("type") in ("section", "group"):
            yield from _flat_params(p.get("params"))
        else:
            yield p


def find_spec(definitions: dict, fun_name: str) -> dict | None:
    """The task spec for `fun_name` (`segment.cellpose`) out of /api/tasks/definitions
    ({category: [spec, …]}). Match the spec's own `fun_name`: its `task` key is the internal id
    (`cellposeSegment`), not the name agents and chains use."""
    cat = fun_name.partition(".")[0]
    for spec in definitions.get(cat, []) or []:
        if isinstance(spec, dict) and spec.get("fun_name") == fun_name:
            return spec
    return None


def _pop_value_names(value) -> list[str]:
    """Value names named by a population selection (`"vn/path"` entries); bare paths name none."""
    items = value if isinstance(value, list) else [value]
    out = []
    for it in items:
        s = str(it or "")
        if "/" in s and not s.startswith("/"):
            out.append(s.split("/", 1)[0])
    return out


def _named_output(p: dict) -> bool:
    key = p.get("key")
    return bool(p.get("namespace")) or key == "outputValueName" or key == "colName"


def overwrite_violations(spec: dict, params: dict, prefix: str) -> list[str]:
    """Why `overwrite: true` is refused: an unattended run may only replace its OWN outputs. With no
    prefix nothing here is provably the session's, so the toggle is refused outright; with one, every
    name the task writes must carry it. A taken name is refused by the app with a free name to use
    instead — that is the agent's move, never flipping the toggle on the user's data."""
    if not any(p.get("key") == "overwrite" for p in _flat_params(spec.get("params"))):
        return []
    if params.get("overwrite") is not True:
        return []
    fix = "choose a new output name (the refusal suggests a free one) instead of overwriting"
    if not prefix:
        return [f"overwrite=true is refused: this session has no output prefix, so nothing it could "
                f"replace is its own — {fix}"]
    bad = []
    for p in _flat_params(spec.get("params")):
        if p.get("key") and _named_output(p):
            value = str(params.get(p["key"], p.get("default")) or "")
            if not value.startswith(prefix):
                bad.append(f"overwrite=true on {p['key']}={value!r} is refused: only outputs starting "
                           f"with {prefix!r} are this session's — {fix}")
    return bad


def nodes_that_run(template: dict) -> list[dict]:
    """The chain's nodes a run will execute: the start dot's targets and everything downstream of them.
    Mirrors `_prune_to_start` (app/src/tasks/chain/execute.jl) so the guard checks exactly what the
    executor runs — a step drawn before the start dot writes nothing. No targets, or only stale ones,
    run the whole chain there, so every node is checked here too."""
    nodes = template.get("nodes", []) or []
    ids = {n.get("id") for n in nodes}
    succ: dict = {}
    for e in template.get("edges", []) or []:
        succ.setdefault(e.get("from"), []).append(e.get("to"))
    targets = template.get("startTargets", template.get("start_targets")) or []
    stack = [t for t in targets if t in ids]
    run = set()
    while stack:
        nid = stack.pop()
        if nid not in run:
            run.add(nid)
            stack.extend(succ.get(nid, []))
    return [n for n in nodes if n.get("id") in run] if run else nodes


def upstream_of(template: dict, node_id: str) -> set[str]:
    """Ids of every node that finishes before `node_id` starts: its ancestors along the edges. A node on a
    parallel branch is not one — nothing orders the two. Mirrors `_ancestors` (app/src/tasks/chain/execute.jl)."""
    pred: dict = {}
    for e in template.get("edges", []) or []:
        pred.setdefault(e.get("to"), []).append(e.get("from"))
    seen: set = set()
    stack = list(pred.get(node_id, []))
    while stack:
        nid = stack.pop()
        if nid not in seen:
            seen.add(nid)
            stack.extend(pred.get(nid, []))
    return seen


def output_name_violations(spec: dict, params: dict, prefix: str) -> list[str]:
    """Why `params` would write outside the prefix: a NAMED output (a `namespace` param, or the
    legacy `outputValueName`) without it, or a label set (`field: labels|label_props`) or a
    `vn/pop` selection outside it — downstream tasks write INTO the set they read (tracks, measures,
    HMM states) — or `overwrite: true` on anything that isn't the session's (`overwrite_violations`).
    Empty list = allowed. No prefix = only the overwrite rule applies."""
    bad = overwrite_violations(spec, params, prefix)
    if not prefix:
        return bad
    for p in _flat_params(spec.get("params")):
        key = p.get("key")
        if not key:
            continue
        value = params.get(key, p.get("default"))
        if _named_output(p):
            if not str(value or "").startswith(prefix):
                bad.append(f"{key}={value!r} (output names must start with {prefix!r})")
        elif p.get("field") in ("labels", "label_props"):
            if not str(value or "").startswith(prefix):
                bad.append(f"{key}={value!r} (only label sets starting with {prefix!r} may be written)")
        elif p.get("type") == "popSelection":
            for vn in _pop_value_names(value):
                if not vn.startswith(prefix):
                    bad.append(f"{key} names {vn!r} (populations must be in a {prefix!r} label set)")
    return bad


# ── client ─────────────────────────────────────────────────────────────────────────────────────────

class AutonomousClient(gv.GatingClient, ft.FigureClient):
    def __init__(self, base_url: str | None = None, timeout: float = 60.0):
        self.base_url = (base_url or loopback.default_base_url()).rstrip("/")
        self.timeout = timeout
        self._definitions: dict | None = None
        # task id → (project, fun, image uid, local submit time): the history fallback's lookup key,
        # since the on-disk run log carries no task id
        self._launched: dict[str, tuple[str, str, str, str]] = {}

    def _request(self, method: str, path: str, params: dict | None = None, body: dict | None = None,
                 raw: bool = False):
        if (method, path) not in AUTONOMOUS_ROUTES and not (
                no_gui_enabled() and (method, path) in NO_GUI_ROUTES) and not (
                gui_mode_enabled() and (method, path) in GUI_ROUTES) and not (
                scratch_enabled() and (method, path) in SCRATCH_ROUTES):
            raise DisallowedRoute(f"{method} {path} is not an allowed autonomous route")
        uid = (body or {}).get("projectUid") or (params or {}).get("projectUid")
        if uid is not None:
            self.check_project(str(uid))
        return http_json(self.base_url, method, path, params, body, self.timeout, raw=raw)

    def gui_project(self) -> str:
        """GUI mode: the project open in Cecelia — the most recently OPENED one (`lastOpenedAt` is
        stamped when the app opens a project). Asked per call, so switching in the app moves the lock."""
        projects = self._request("GET", "/api/projects").get("projects", []) or []
        opened = [p for p in projects if p.get("lastOpenedAt")]
        if not opened:
            return ""
        return str(max(opened, key=lambda p: str(p.get("lastOpenedAt"))).get("uid") or "")

    def check_project(self, project_uid: str) -> None:
        check_project(project_uid, self.gui_project() if gui_mode_enabled() else "")

    def scratch_project(self) -> str:
        """The project run_scratch works in: the one open in Cecelia (GUI mode), else the session's lock."""
        uid = self.gui_project() if gui_mode_enabled() else (allowed_projects() or [""])[0]
        if not uid:
            raise LockViolation("no project to work in — " + (
                "ask the user to open one in Cecelia" if gui_mode_enabled()
                else "create one with create_project, or restart `pixi run chat <project>`"))
        self.check_project(uid)
        return uid

    def project_dir(self, project_uid: str) -> str:
        """The project's folder on disk: its `path` in GET /api/projects."""
        self.check_project(project_uid)
        try:
            return project_folder(self._request("GET", "/api/projects"), project_uid)
        except KeyError as e:
            raise LockViolation(str(e.args[0])) from None

    def write_check(self, project_uid: str, fun_name: str, params: dict, image_uids: list[str]) -> dict:
        """GUI mode: what the run would write (`/api/tasks/write-check`). `{}` in the other modes."""
        if not gui_mode_enabled():
            return {}
        return self._request("POST", "/api/tasks/write-check",
                             body={"projectUid": project_uid, "funName": fun_name, "params": params,
                                   "imageUids": image_uids}) or {}

    def check_writes(self, project_uid: str, fun_name: str, params: dict, image_uids: list[str]) -> None:
        """GUI mode: refuse what `gui_mode.write_refusals` refuses (it changes the user's results, or replaces an output)."""
        if not gui_mode_enabled():
            return
        bad = write_refusals(fun_name, self.write_check(project_uid, fun_name, params, image_uids))
        if bad:
            raise LockViolation("; ".join(bad))

    def forget_definitions(self) -> None:
        """Read the task specs again on next use: a module was just written or reloaded."""
        self._definitions = None

    def reload_modules(self) -> dict:
        """Load module files dropped in the modules folder since the last load (Settings → Custom modules →
        Reload). Only what this call changed or what stops a module working; the full list is the app's."""
        res = self._request("POST", "/api/tasks/custom-modules/reload", body={})
        self.forget_definitions()
        out = {k: res.get(k) or [] for k in ("dir", "loaded", "removed", "failed", "clashes")}
        out["restartNeeded"] = bool(res.get("runnerRestartRequired"))
        if res.get("runnerStale"):
            out["stale"] = res["runnerStale"]
        return out

    def definitions(self) -> dict:
        if self._definitions is None:
            self._definitions = self._request("GET", "/api/tasks/definitions")
        return self._definitions

    def check_task(self, fun_name: str, params: dict) -> dict:
        spec = find_spec(self.definitions(), fun_name)
        if spec is None or spec.get("notLoaded"):   # the cached specs may predate the module, or its load
            self.forget_definitions()
            spec = find_spec(self.definitions(), fun_name)
        if spec is not None and spec.get("notLoaded"):
            raise ApiError(400, f"{fun_name!r} is written but not loaded — load it with reload_modules, or ask "
                                "the user to press Settings → Custom modules → Reload if you do not have that "
                                "tool; a load error shows there")
        if spec is None:
            raise ApiError(400, f"unknown task {fun_name!r} — get_module_params lists them as "
                                "`category.task`")
        bad = output_name_violations(spec, params, required_prefix())
        if bad:
            raise LockViolation(f"{fun_name}: " + "; ".join(bad))
        return spec

    # ── getting data in (no-GUI mode only — NO_GUI_ROUTES) ──
    def create_project(self, name: str) -> dict:
        got = self._request("POST", "/api/projects/create", body={"name": name})
        proj = got.get("project") or {}
        uid = str(proj.get("uid") or "")
        if not uid:
            raise ApiError(500, f"project create returned no uid: {got}")
        allow_session_project(uid)
        return {"projectUid": uid, "name": proj.get("name"), "path": proj.get("path")}

    def create_set(self, project_uid: str, name: str) -> dict:
        got = self._request("POST", "/api/sets/create", body={"projectUid": project_uid, "name": name})
        return {"setUid": got.get("uid"), "name": got.get("name")}

    def register_images(self, project_uid: str, set_uid: str, paths: list[str]) -> dict:
        # The route silently skips a path it cannot find (a GUI tolerance: the file picker only offers
        # real files). Here a typo would just vanish, so check first and name what was skipped.
        missing = [p for p in paths if not os.path.isabs(p) or not os.path.isfile(p)]
        wanted = [p for p in paths if p not in missing]
        if not wanted:
            raise ApiError(400, "none of the paths is an existing file given as an absolute path: "
                                + ", ".join(missing))
        got = self._request("POST", "/api/images/register",
                            body={"projectUid": project_uid, "setUid": set_uid, "filepaths": wanted})
        images = [{"imageUid": i.get("uid"), "name": i.get("name"), "path": i.get("filepath")}
                  for i in got.get("images") or []]
        return {"images": images, "skipped": missing}

    # ── WebSocket launch ──
    def _ws_connect(self):
        """Open the API's /ws: the scheme that last worked first, then (loopback only) the other one
        when the connect itself fails — as `loopback.open_url` and `wsclient.observe` do — remembering
        whichever answered. Covers a TLS toggle + restart after this process's last HTTP call. Only the
        connect is retried, never a send. A refused upgrade (InvalidStatus) is an answer: raised as-is."""
        from websockets.exceptions import InvalidHandshake, InvalidStatus
        from websockets.sync.client import connect
        bases = loopback.candidates(loopback.resolve(self.base_url))
        for i, base in enumerate(bases):
            ws_url = api_url_to_ws(base)
            try:
                # Claude's headers, not bare auth: the server stamps the tasks this connection starts
                # with them (run log `author`); without them an agent's run reads as launched from the app.
                ws = connect(ws_url, open_timeout=5, additional_headers=claude_headers(),
                             **ssl_kwargs(ws_url))
            except InvalidStatus:
                loopback.remember(self.base_url, base)
                raise
            except (OSError, EOFError, InvalidHandshake):  # refused / TLS mismatch / no handshake
                if i == len(bases) - 1:
                    raise
                continue
            loopback.remember(self.base_url, base)
            return ws
        raise AssertionError("unreachable: candidates() is never empty")

    def _ws_send(self, message: dict, until, wait_s: float = 4.0) -> list[dict]:
        """Send one message on the API's /ws and collect the frames `until(frame)` accepts, for up to
        `wait_s` — enough to see an immediate refusal; progress is then polled over HTTP."""
        from websockets.exceptions import WebSocketException
        seen: list[dict] = []
        try:
            with self._ws_connect() as ws:
                ws.send(json.dumps(message))
                deadline = time.time() + wait_s
                while time.time() < deadline:
                    try:
                        raw = ws.recv(timeout=max(0.05, deadline - time.time()))
                    except TimeoutError:
                        break
                    try:
                        frame = json.loads(raw)
                    except (TypeError, ValueError):
                        continue
                    if isinstance(frame, dict) and until(frame):
                        seen.append(frame)
                        if frame.get("status") in _TERMINAL or str(frame.get("type", "")).endswith(
                                ("failed", "started")):
                            break
        except (OSError, EOFError, WebSocketException) as e:  # refused upgrade / dropped mid-send: say which
            raise ApiError(0, f"cannot reach Cecelia WebSocket at {self.base_url} "
                              f"({type(e).__name__}: {e})") from e
        return seen

    def run_task(self, project_uid: str, fun_name: str, params: dict, image_uids: list[str],
                 set_uid: str = "") -> dict:
        self.check_project(project_uid)
        spec = self.check_task(fun_name, params)
        self.check_writes(project_uid, fun_name, params, image_uids)
        scope = spec.get("scope") or "image"
        launches = []
        targets = [None] if scope == "set" else image_uids
        for uid in targets:
            tid = new_task_id()
            msg = {"type": "task:run", "taskId": tid, "funName": fun_name, "projectUid": project_uid,
                   "params": params}
            if scope == "set":
                msg.update({"imageUids": image_uids, "setUid": set_uid})
            else:
                msg["imageUid"] = uid
            self._launched[tid] = (project_uid, fun_name, uid or "", time.strftime("%Y-%m-%dT%H:%M:%S"))
            frames = self._ws_send(msg, lambda f, t=tid: f.get("taskId") == t)
            failed = [f for f in frames if f.get("status") == "failed"]
            logs = [f.get("line") for f in frames if f.get("type") == "task:log" and f.get("line")]
            launches.append({"taskId": tid, "imageUid": uid, "scope": scope,
                             "status": "failed" if failed else "submitted", "log": logs[-5:]})
        return {"funName": fun_name, "tasks": launches}

    def record_roi_movies(self, project_uid: str, image_uid: str, roi_set: str, roi_ids: list[str],
                          label_set: str, version: str, fps: int, pad_frames: int, sheet: str,
                          suffix: str, label_contour: int) -> dict:
        """One mp4 per ROI of `roi_set` (+ a contact sheet): the viewer's Record → ROIs request
        (`QuickMovie.vue` `recordRois`), without a viewer — so `run_roi_offline` renders it with the
        image's own channel settings, numbers a taken name, and registers it on the Movies page."""
        self.check_project(project_uid)
        if not roi_set:
            raise LockViolation("name the ROI set to record (get_rois lists an image's sets)")
        if sheet not in ("", "also", "only"):
            raise LockViolation(f"sheet must be '', 'also' or 'only' (got {sheet!r})")
        tid = new_task_id()
        msg = {"type": "movie:record", "taskId": tid, "projectUid": project_uid, "imageUid": image_uid,
               "fps": min(max(int(fps), 1), 60), "suffix": suffix,
               "numbered": True,   # never replaces a movie: a taken name gets a number
               "valueNames": [version] if version else [],
               "labelValueNames": [label_set] if label_set else [],
               "labelContour": max(int(label_contour), 0),
               "rois": {"suffix": roi_set, "ids": list(roi_ids), "sheet": bool(sheet),
                        "sheetOnly": sheet == "only",
                        "padFrames": int(pad_frames)}}   # the server clamps it (`ROI_PAD_MAX`)
        self._launched[tid] = (project_uid, "movie:record", image_uid, time.strftime("%Y-%m-%dT%H:%M:%S"))
        frames = self._ws_send(msg, lambda f: f.get("taskId") == tid)
        failed = any(f.get("status") == "failed" for f in frames)
        logs = [f.get("line") for f in frames if f.get("type") == "task:log" and f.get("line")]
        return {"funName": "movie:record",
                "tasks": [{"taskId": tid, "imageUid": image_uid, "scope": "image",
                           "status": "failed" if failed else "submitted", "log": logs[-5:]}]}

    def run_chain(self, project_uid: str, chain_name: str, image_uids: list[str]) -> dict:
        self.check_project(project_uid)
        template = self._request("GET", "/api/chains/get", {"projectUid": project_uid, "name": chain_name})
        # The server repairs a name its filename guard refuses ("a + b" is stored as "a b") and the GET
        # resolves the sent name the same way — run under the STORED name so chain:run finds it too.
        chain_name = str(template.get("name") or chain_name)
        problems = []
        checks: dict = {}   # node id → (fun, its write check), for the nodes that passed check_task
        for node in nodes_that_run(template):
            fn = node.get("fn") or node.get("fun") or ""
            try:
                self.check_task(fn, node.get("params") or {})
                checks[node.get("id")] = (fn, self.write_check(project_uid, fn, node.get("params") or {},
                                                               image_uids))
            except (LockViolation, ApiError) as e:
                problems.append(f"node {node.get('id')}: {e}")
        if gui_mode_enabled():
            # each check sees the images as they are now; a set a step of THIS run creates is Claude's own
            made = {nid: new_label_set(check) for nid, (_, check) in checks.items()}
            for nid, (fn, check) in checks.items():
                upstream = frozenset(filter(None, (made.get(a) for a in upstream_of(template, nid))))
                bad = write_refusals(fn, check, upstream)
                if bad:
                    problems.append(f"node {nid}: {'; '.join(bad)}")
        if problems:
            raise LockViolation("chain refused — " + " | ".join(problems))
        started_at = time.time()
        frames = self._ws_send({"type": "chain:run", "projectUid": project_uid, "chain": chain_name,
                                "imageUids": image_uids},
                               lambda f: str(f.get("type", "")).startswith("chain:run"))
        failed = [f for f in frames if f.get("type") == "chain:run:failed"]
        if failed:
            raise ApiError(400, failed[-1].get("error") or "chain run refused")
        run_id = ""
        for _ in range(20):                       # the run.json lands a moment after `started`
            runs = self._request("GET", "/api/chains/runs", {"projectUid": project_uid}).get("runs", [])
            mine = [r for r in runs if r.get("chainName") == chain_name
                    and float(r.get("createdAt") or 0) >= started_at - 5]
            if mine:
                run_id = mine[0]["runId"]
                break
            time.sleep(0.5)
        return {"chain": chain_name, "runId": run_id, "imageCount": len(image_uids)}

    # ── waiting ──
    def task_states(self, task_ids: list[str]) -> dict[str, str]:
        state = {t: "unknown" for t in task_ids}
        for row in self._request("GET", "/api/tasks") or []:
            if row.get("id") in state:
                state[row["id"]] = row.get("status") or "queued"
        for row in self._request("GET", "/api/tasks/recent") or []:
            if row.get("id") in state and state[row["id"]] == "unknown":
                state[row["id"]] = row.get("status") or "done"
        # neither in flight nor in the recent ring (a runner restart, or the ring rolled): the run log
        for tid in [t for t, s in state.items() if s == "unknown" and t in self._launched]:
            proj, fun, uid, at = self._launched[tid]
            def ours(row):
                # a `skipped` row (an excluded image dropped at dispatch) shares the launch but is not
                # a run — never let it stand in for the task's outcome
                return row.get("fun") == fun and (not uid or row.get("imageUid") == uid) and \
                    str(row.get("at", "")) >= at and row.get("runStatus") != "skipped"
            # narrowed on the route (fun, and the image when there is one), so a busy project's other
            # runs never fill the page; `ours` still checks time and skipped rows
            q = {"projectUid": proj, "fun": fun, "imageUid": uid or None}
            hist = self._request("GET", "/api/tasks/history", {**q, "limit": 200})
            row = next((r for r in hist.get("history", []) if ours(r)), None)
            if row is None and hist.get("truncated"):   # the run may sit past the cap: read them all
                hist = self._request("GET", "/api/tasks/history", {**q, "limit": hist.get("total")})
                row = next((r for r in hist.get("history", []) if ours(r)), None)
            if row is not None:
                state[tid] = row.get("runStatus") or row.get("status") or "done"
        return state

    def wait_tasks(self, task_ids: list[str], timeout_s: float, poll_s: float = 5.0) -> dict:
        t0 = time.time()
        while True:
            st = self.task_states(task_ids)
            if all(s in _TERMINAL for s in st.values()) or time.time() - t0 > timeout_s:
                return {"finished": all(s in _TERMINAL for s in st.values()), "states": st,
                        "waitedS": round(time.time() - t0)}
            time.sleep(poll_s)

    def chain_state(self, project_uid: str, run_id: str) -> dict:
        run = self._request("GET", "/api/chains/run", {"projectUid": project_uid, "runId": run_id})
        live = [r for r in self._request("GET", "/api/tasks") or [] if r.get("chain_run_id") == run_id]
        statuses = [s for nodes in (run.get("imageStates") or {}).values() for s in nodes.values()]
        active = bool(live) or any(s in ("queued", "running") for s in statuses)
        # A manual step parked for a person (docs/SCHEDULER.md → Manual steps): nothing runs, but the run
        # is not over — it holds until someone continues it, which this server cannot do.
        waiting = any(s == "waiting" for s in statuses)
        return {"runId": run_id, "chain": run.get("chainName"), "active": active, "waiting": waiting,
                "imageStates": run.get("imageStates"),
                "nodes": [{"id": n.get("id"), "fn": n.get("fn")} for n in run.get("nodes") or []]}

    def wait_chain(self, project_uid: str, run_id: str, timeout_s: float, poll_s: float = 5.0) -> dict:
        t0 = time.time()
        idle = 0
        while True:
            st = self.chain_state(project_uid, run_id)
            idle = 0 if st["active"] else idle + 1
            # two idle polls in a row: a node between "done" and the next one's "queued" is not the end
            if idle >= 2 or time.time() - t0 > timeout_s:
                # parked at a manual step is settled, not finished: say so instead of timing out on it
                st.update({"finished": not st["active"] and not st["waiting"],
                           "waitedS": round(time.time() - t0)})
                return st
            time.sleep(poll_s)

    # ── gating ──
    def _require_measured(self, project_uid: str, image_uid: str, value_name: str) -> None:
        """The gating routes silently swap an unknown value_name for the image's active one (a GUI
        tolerance for stale clients) — so a gate drawn on an unmeasured set would land on ANOTHER
        segmentation, and a read reports the wrong set's error. Refuse instead, and say why."""
        got = self._request("GET", "/api/gating/channels", {"projectUid": project_uid,
                                                            "imageUid": image_uid, "valueName": value_name})
        if got.get("valueName") != value_name:
            raise ApiError(400, f"{value_name!r} has no measurements (label_props) on image {image_uid} — "
                                "gating needs a measured segmentation: run a *Measure task (e.g. "
                                "segment.cellposeMeasure, or segment.measureLabels on existing labels)")

    def replace_gate(self, project_uid: str, image_uid: str, value_name: str, path: str, gate: dict,
                     expect_count: int | None = None) -> dict:
        # set-own-gate with `supersede`: the user's gate, or one a run read, moved in the one call they
        # approve. No `expect_count` = the dry run. With one, the dry run must give that count, so the
        # number the user approved is the number written — a gate that would land differently is refused.
        self._gating_guard(project_uid, image_uid, value_name, True)
        body = {**self._ids(project_uid, image_uid, value_name), "path": path, "gate": gate,
                "supersede": True}
        dry = self._request("POST", gv.SET_ROUTE, body={**body, "dryRun": True})
        if expect_count is None:
            return dry
        if dry.get("count") != expect_count:
            raise ApiError(409, f"{path!r} would hold {dry.get('count')} cells, not the expect_count "
                                f"{expect_count} this call was approved with — show the user the new "
                                "count and call again with it")
        return self._request("POST", gv.SET_ROUTE, body={**body, "dryRun": False})

    def _gating_guard(self, project_uid: str, image_uid: str, value_name: str, write: bool) -> None:
        # the project lock is `_request`'s; a write also keeps to the session's label-set prefix
        prefix = required_prefix()
        if write and prefix and not value_name.startswith(prefix):
            raise LockViolation(f"gates may only be drawn on label sets starting with {prefix!r}")
        self._require_measured(project_uid, image_uid, value_name)
