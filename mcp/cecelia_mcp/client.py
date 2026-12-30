"""Read-only HTTP client for the Cecelia Julia API, used by the MCP observer server.

Every request goes through an explicit ALLOW-LIST of (method, path) pairs. That list IS the
observer's no-mutation guarantee: the only non-GET routes permitted are ``POST /api/boards/add``
(create-only — adds ONE Analysis board beside the user's own, which they delete in one click; it
cannot modify, rename, reorder or delete a board), ``POST /api/lablog/append``
(append-only), ``POST /api/notebooks/write`` (create-only — 409 on an existing name, so it never
overwrites), ``POST /api/notebooks/describe`` (edits ONLY a notebook's own description string in the
registry sidecar — not its cells), ``POST /api/notebooks/revise`` (which SNAPSHOTS the current
notebook first — a restorable version — then overwrites its cells; it's how a notebook gets a new
version, never a "-v2" copy), ``POST /api/chains/create`` (create-only + server-validated —
writes a chain TEMPLATE the user then runs themselves), and ``POST /api/observer/labarchives/set``
(REPLACES the ELN context sidecar — a cache of an external system of record, so a rewrite loses
nothing), and the gating toolset's Claude-scoped writes (``gating_views.GATING_WRITE_ROUTES``:
``/api/gating/pop/add-gate`` creates ONE stamped gate, ``add-boolean`` ONE stamped combination of
existing populations and ``add-filter`` ONE stamped filter population, 409 on a taken name; ``copy-own``
puts one image's tree on others, never over a population of the user's; ``set-own-gate`` /
``delete-own`` change only populations Claude drew — the server refuses, 403, anything of the user's the
change would reach (the exact rule: docs/API.md → route index); the general ``/api/gating/pop/*`` routes stay off the list). All are recoverable /
non-destructive to project & analysis data: no allow-listed route can touch cell data, images, the
user's gates, or QC, revise
can't lose a notebook's content (the pre-revision state is always snapshotted), a template is
inert until a human presses Run, and an added board is one tab beside the user's own. Any attempt to call a route not on the list raises
``DisallowedRoute`` — so if a future tool ever wires in a truly destructive route it fails loudly in
tests rather than silently mutating a project.

Note what is deliberately ABSENT: there is no way to *start* a chain run. Launching is a WebSocket
message (``chain:run``) with no HTTP route at all, and this client speaks only HTTP — so "Claude
designs, the user runs" is a property of the transport, not a rule Claude has to remember. Likewise
absent: ``/api/chains/save`` (an unguarded overwrite — that route is the whiteboard saving the user's
own canvas) and ``/api/chains/rename``/``/api/chains/delete`` (renaming or removing the user's chain
is an in-place mutation; both are GUI-only).

Uses only the Python standard library (urllib) so this module — and its tests — carry no third-party
dependency; the ``mcp`` SDK is needed only by ``server.py`` which wires these calls into tools.
"""
from __future__ import annotations

import http.client
import json
import os
import urllib.error
import urllib.parse
import urllib.request

from cecelia_mcp import gating_views as gv
from cecelia_mcp import figure_tools as ft
from cecelia.utils import loopback
from cecelia_mcp.auth import auth_headers
from cecelia_mcp.caller import caller_headers
from cecelia_mcp.discovery import discovery_enabled, discovery_fields, task_catalogue
from cecelia_mcp.no_gui import no_gui_enabled

# (method, path) → the ONLY routes the observer may ever call. Read-only except the commented writes below.
# Keep this in sync with the backing routes in api/src/routes.jl; the test pins the exact write set.
ALLOWED_ROUTES = frozenset(
    {
        ("POST", "/api/canvas/add"),      # create-only: appends plots to ONE page's canvas of ONE set,
                                          # never moves/removes a unit (a `replaces` swaps the plot
                                          # of the agent's own earlier unit). Validated as a board is (422
                                          # before writing); the units go to a list the browser never
                                          # writes, so no autosave is allow-listed
        ("GET", "/api/canvas/units"),
        ("POST", "/api/boards/add"),      # WRITE 6/8 — create-only: adds ONE Analysis board, never
                                          # edits/deletes/reorders one. Server-validated against the
                                          # project (unknown plot id, chart the spec doesn't offer, a
                                          # population that doesn't exist → 422 before anything is
                                          # written), 409 on a duplicate name. NOT
                                          # /api/projects/boards, the browser's whole-document autosave
        ("GET", "/api/projects"),
        ("GET", "/api/images"),
        ("GET", "/api/images/meta"),
        ("GET", "/api/objects/find"),    # uid (or name) → WHICH project it lives in. The only read
                                         # that does not start from a projectUid; without it the
                                         # answer to "image p6t4mC" was /api/images per project
                                         # until one matched. Read-only, no lastOpenedAt bump.
        ("GET", "/api/images/tasklog"),
        ("GET", "/api/tasks/history"),
        ("GET", "/api/version"),          # the running version, stamped on a report_issue draft
        ("GET", "/api/tasks/definitions"),  # task param specs (valid ranges/defaults/types) for suggestions
        ("GET", "/api/plots/definitions"),  # available plot types (chart types, data needs, scope modes)
        ("GET", "/api/sets/experiment-design"),  # the set's design: question, group/unit/parents, grid. Read-only
        ("GET", "/api/plots/attrs"),     # per-set image ATTRIBUTES (name + distinct values) — the axes a
                                         # board can compare by; the same route the summary canvas and the
                                         # UMAP colour/facet picker use, not a second attribute surface
        ("GET", "/api/qc/cohort"),       # cohort QC: per-set mean/SD + outliers over banked metrics
        ("GET", "/api/sets/thumbnails"),  # a set's images as one thumbnail montage (read-only render)
        ("GET", "/api/claim/checks"),    # claim recital: record / consistency / convention rules for a claim scope
        ("GET", "/api/claim/open"),      # claim recital: open claim entries re-checked, nothing written (briefing)
        ("GET", "/api/analysis/lineage"),  # synthesized pipeline lineage (steps + seg/track/cluster/gating links)
        ("GET", "/api/analysis/methods"),  # draft Methods section (Markdown + parameter table), read-only
        ("GET", "/api/analysis/populations"),  # population definitions (tree + gate/filter specs)
        ("GET", "/api/analysis/measures"),  # per-pop phenotype + motility summaries (median/quantiles)
        ("GET", "/api/analysis/behaviour"),  # HMM state distribution + transition counts
        ("GET", "/api/analysis/clusters"),  # per clustering run: n clusters, sizes, largest fraction, features
        ("GET", "/api/analysis/spatial"),  # region runs + pairwise cell-type contact log-odds (association/avoidance)
        ("GET", "/api/chains/suggest"),   # read-only: a chain template built from what already ran on
                                          # some images (chain_from_history). Writes nothing — saving it
                                          # is create_chain (create-only) or the user's whiteboard
        ("GET", "/api/analysis/chains"),  # whiteboard chains: wired templates (DAG) + recent runs
        ("GET", "/api/analysis/boards"),  # existing Analysis boards + what each slot plots (summary, not layout)
        ("GET", "/api/repl/api"),        # notebook/REPL data-access surface: accessors + docstrings + cookbook
        ("GET", "/api/observer/briefing"),  # session startup context: name/count + flagged images + recent lab log
        ("GET", "/api/observer/labarchives"),  # the ELN context sidecar in full + derived cohort gaps
        ("GET", "/api/logs/recent"),     # the backend console ring (server @info/@warn/@error)
        ("GET", "/api/lablog"),
        ("GET", "/api/notebooks"),         # list a project's notebooks (file, description, version)
        ("GET", "/api/notebooks/content"),  # read a notebook's current source (the "have a look" flow)
        ("GET", "/api/viewer/captures"),   # bidir share-in: newest-first list of what the user shared
        ("GET", "/api/viewer/capture"),    # bidir share-in: one capture envelope + inlined PNG frame
        ("GET", "/api/labels/ids"),        # bidir follow-up: enumerate cell/track ids so mark_cells / mark_tracks stop guessing
        ("GET", "/api/rois"),              # an image's ROI sets merged with their reviews (get_rois)
        ("POST", "/api/rois/add"),         # add-only: Claude's candidates as a NEW ROI set (taken name → _001); replaces only a set Claude made
        ("POST", "/api/rois/review"),      # propose-only for Claude: claudeLabel + flag; accept/reject/label/note are the person's (409)
        ("GET", "/api/viewer/plots"),      # bidir PR #8 — live plot registry; discover mounted panels so mark_plot's plot_id isn't guessed
        ("GET", "/api/blackboard"),        # bidir Part 4 — list a project's blackboard entries (title + version + updatedAt)
        ("GET", "/api/blackboard/entry"),  # bidir Part 4 — read one entry's Markdown (optionally at a snapshot version)
        # /api/blackboard/search is POST (see below) — a substring query with an optional status filter
        # NB: /api/viewer/capture (POST) is NOT allow-listed. Captures are AUTHORED by the frontend
        # Share button; Claude only READS them. Keeping the write off the observer's surface prevents
        # a fabricated "the user shared this" from ever landing in the project's captures dir.
        ("POST", "/api/lablog/append"),  # write 1/8 — append-only, server-guarded
        ("POST", "/api/notebooks/write"),  # write 2/8 — create-only (409 on existing); serialises cells to a Pluto notebook
        ("POST", "/api/notebooks/describe"),  # write 3/8 — edits ONLY a notebook's description string (registry sidecar); not its content
        ("POST", "/api/notebooks/revise"),  # write 4/8 — SNAPSHOTS the current notebook (restorable), then overwrites its cells (real versioning, no "-v2" copies)
        ("POST", "/api/leads/compare"),  # append-only: one computed comparison → a row in a leads run's
                                         # ledger. Answers only the run this server was started for
                                         # (leads_run.py), and only while it is looking
        ("POST", "/api/claim/state"),    # claim recital: state / restate a claim as a Blackboard entry with its checks
        ("POST", "/api/blackboard/create"),  # bidir Part 4 — new Markdown entry (title + content_md + optional attach_capture_ids)
        ("POST", "/api/blackboard/revise"),  # bidir Part 4 — SNAPSHOTS current content, then overwrites (real versioning, no "-v2" copies)
        ("POST", "/api/blackboard/status"),  # PROJECT_MEMORY_PLAN D3 — flip entry status open|resolved|parked (no snapshot; metadata-only)
        ("POST", "/api/blackboard/outcome"), # PROJECT_MEMORY_PLAN D11 — tag entry good|bad + required note (no snapshot; metadata-only)
        ("POST", "/api/blackboard/section-outcome"),  # AGENT_RUN_REVIEW_PLAN D7 — PROPOSE a verdict on one section; never replaces a person's (409)
        ("POST", "/api/blackboard/plot-note"),  # WORKBENCH_PLAN step 3 — a NEW note on one canvas plot
                                                 # (anchor checked, ≤140 chars); the user resolves it, never Claude (409)
        ("GET", "/api/blackboard/plot-notes"),
        ("POST", "/api/blackboard/search"),  # PROJECT_MEMORY_PLAN D4 — case-insensitive substring over title+body; title matches beat body matches
        # NB: /api/blackboard/{restore,prune,delete} are NOT allow-listed — those are user-driven
        # via Kiwi / the /blackboard page, matching the notebooks discipline (Claude never restores
        # a version FOR the user, and never deletes their notes).
        ("POST", "/api/chains/create"),  # write 5/8 — create-only (409 on existing) + server-validated; authors a chain template the USER then runs. NOT /api/chains/save, which overwrites
        ("POST", "/api/observer/labarchives/set"),  # write 7/8 — REPLACES the LabArchives context
                                          # sidecar (a cache of an external system of record, so a
                                          # rewrite loses nothing; LabArchives is itself versioned).
                                          # Touches no project or analysis data, and never the lab
                                          # log — a change worth keeping is appended there separately.
        # bidir point-out (BIDIR_CONTEXT_PLAN Part 3, PR #4). Marks are EPHEMERAL: a 5-min-default
        # TTL, in-memory only, no persistence. Not "writes" in the destructive sense — nothing on
        # disk changes — but they DO reach the running viewer (via WS `viewer:mark`), so they earn a
        # place on the allow-list rather than sneaking through as a read.
        ("POST", "/api/viewer/marks/tracks"),   # highlight a set of track ids on the open viewer
        ("POST", "/api/viewer/marks/cells"),    # outline a set of label ids (cells) on the mask
        ("POST", "/api/viewer/marks/ui"),       # point at a UI anchor (a data-guide id or a nav path)
        ("POST", "/api/viewer/marks/freeform"), # freeform overlay on a stored capture (cap-…) — 0..1 frame-relative coords
        ("POST", "/api/viewer/marks/tile"),     # highlight ONE landscape/grid tile (e.g. "B3") — no overlay geometry, the grid is the shape
        ("POST", "/api/viewer/marks/plot"),     # bidir PR #4b: point at a spot on a PLOT panel (family + plotId + 0..1 (u,v) + optional sub-cell)
        ("POST", "/api/viewer/marks/select"),   # LINKED_BRUSHING follow-up: multi-source track/cell selection Claude → plot brush + viewer highlight (reverse of the plot-brush emit shape)
        ("POST", "/api/viewer/seek"),           # RUBBER_DUCK_FIT_PLAN P2: imperative "look at frame (t, z)" — no mark, no capture; reuses pendingViewState.focus
        ("POST", "/api/viewer/navigate"),       # RUBBER_DUCK_FIT_PLAN P2B: navigate main window to a route (+ optional board tab); MCP resolves ambiguity before calling
        ("POST", "/api/viewer/landscape/request"),  # ASK the open viewer for its landscape now (WS `viewer:landscape-request`); nothing on disk changes
        ("POST", "/api/viewer/screenshot"),  # ASK the open viewer for its Save-image picture now; nothing changes
        ("POST", "/api/viewer/plots/image"), # ASK an open plot panel for its export picture now; nothing changes
        ("POST", "/api/viewer/plots/arrange"),  # lay one canvas's open plots out in rows, as Tile does (positions only; nothing closes)
        ("POST", "/api/viewer/plots/view"),  # change an open plot's settings (colouring, chart …) like its own controls (its answer: the settings after)
        ("POST", "/api/viewer/view"),        # change the open viewer's contrast / channels / 3D / camera / overlays (its answer: the view it landed on)
        ("POST", "/api/viewer/open"),        # the main window shows an image in the viewer, as the image table's eye does; nothing on disk changes
        ("POST", "/api/viewer/roi"),         # the open viewer selects one ROI in its list and moves to it; nothing is reviewed
        # NB: /api/viewer/reply is the BROWSER's answer to either — never on this surface.
        # bidir Part 5 (push pairing) — BIDIR_PUSH_PLAN PR #1. Ties this session's inbox socket
        # + auth token to the project so PR #2's Julia writer can push a capture-arrived
        # notification directly. Auto-called by middleware on any tool with a project_uid so a
        # fresh session pairs on first use without the user typing anything.
        ("POST", "/api/push/target"),
    }
) | ft.FIGURE_ROUTES | gv.GATING_ROUTES   # figures (figure_tools.py: render + delete-own, Claude's own only)
                       # + the gating toolset (gating_views.py), shared with the autonomous server. Its
                       # writes are Claude-scoped: add-gate / add-boolean / add-filter create ONE stamped gate /
                       # combination / filter pop (409 on a taken name, 404/422 before anything is written); copy-own puts a tree
                       # on other images, skipping any that holds the user's; set-own-gate / delete-own
                       # change only populations Claude drew — every one the change reaches (the
                       # subtree; for a move, also combinations built on it) must carry a Claude
                       # `createdBy`, else 403. NOT /api/gating/pop/add, set-gate,
                       # delete, rename or move, which act on the user's populations


# Routes that ask a browser window and wait for its answer (`_…_TIMEOUT_S` in api/src/viewer_request.jl
# and landscape_api.jl, ≤ 30 s), then reply `{reason: "no_viewer" | "not_on_screen" | …}` themselves.
# The client waits ASK_TIMEOUT_S on these, so that reply arrives before it gives up; a route that
# waits longer than ASK_TIMEOUT_S − 5 s fails tests/test_ask_timeouts.py.
ASK_ROUTES = frozenset({
    "/api/viewer/landscape/request", "/api/viewer/screenshot", "/api/viewer/view",
    "/api/viewer/open", "/api/viewer/roi",
    "/api/viewer/plots/image", "/api/viewer/plots/view", "/api/viewer/plots/arrange",
})
ASK_TIMEOUT_S = 45.0
# A comparison reads every image's cells and waits its turn behind the ones asked at the same time. Giving up
# early would lose the answer, not the ledger row it already counts for.
COMPARE_TIMEOUT_S = 600.0

# Per-param fields worth keeping for a suggestion: the key to name it, its type, the valid range, the
# default, and the human label/tip. Everything else in a task spec — top-level UI plumbing
# (env/resource_pool/task/category) and per-param widget internals (option lists, field bindings,
# visibility conditions) — is bloat Claude doesn't need, so `get_module_params` strips it at the MCP
# boundary. The shared /api/tasks/definitions route is untouched (the frontend still gets full specs).
_PARAM_KEEP = ("key", "label", "type", "default", "min", "max", "step", "tip",
               # `unit` ("um" / "um2") marks a length whose default scales with the image (`_um_note`)
               "unit",
               # `field`/`accepts` say WHAT a selection param wants (which versioned field, which pop
               # types; `popScope` is the legacy cells-vs-tracks form custom modules may still use). The option LIST is live project state, not in the spec, so these are the only
               # hint available for the params that matter most when wiring a chain — which
               # segmentation feeds which tracking. Without them a selection param is just a name.
               "field", "accepts", "popScope")

# A `select`'s enum is short (2–6 entries across every task spec today); this is a bloat backstop, not a
# real limit. Keeping the whole list matters — a truncated enum reads as "these are the valid values".
_MAX_SELECT_OPTIONS = 24


def _trim_param(p: dict) -> dict:
    """One param spec → the fields worth keeping (see `_PARAM_KEEP`), plus `options` for a `select` and
    the CHILDREN of a `group` / `section`.

    A `select`'s `options` is a SHORT static enum and the only statement of its legal values — and the
    server validates against it (`_validate_leaf` in app/src/tasks/task.jl), so without it the caller can
    only echo the default or get a 400. That is different from the project-derived pickers
    (channelSelection / popSelection / valueNameSelection), whose candidates are live project state, are
    not in the spec at all, and have to be looked up per project — see `get_module_params`' docstring for
    which tool answers which. Capped so a pathological list can't bloat the payload.

    **Recursion is not optional.** `group` and `section` params hold their real knobs in a nested
    `params` list, and `params` is not a kept field — so a non-recursive trim reported `{"key": "models",
    "type": "group"}` and NOTHING inside it. For cellpose that hid every meaningful knob (`cellDiameter`
    with its µm label and 1–500 range, `cellChannels`, `nucChannels`, `model`), which is exactly the set
    an author needs. The server validates nested params (`_validate_params_against_spec` recurses), so
    hiding them also meant a 400 was reachable on a param the caller could not see.
    """
    out = {k: p[k] for k in _PARAM_KEEP if k in p}
    if p.get("type") == "select" and isinstance(p.get("options"), list):
        out["options"] = [
            o.get("value") if isinstance(o, dict) else o
            for o in p["options"][:_MAX_SELECT_OPTIONS]
        ]
    if p.get("type") in ("group", "section") and isinstance(p.get("params"), list):
        out["params"] = [_trim_param(c) for c in p["params"] if isinstance(c, dict)]
    return out


def _has_um_param(params) -> bool:
    return any(isinstance(p, dict) and (p.get("unit") in ("um", "um2") or _has_um_param(p.get("params")))
               for p in params or [])


def _um_note(spec: dict) -> dict:
    """`{"umDefaults": …}` for a task with a length (`unit`) param, else `{}`. The defaults of those
    params scale with the image's pixel size (app/src/tasks/task/um_scale.jl); the server applies the
    scale when the call names images and stamps `umScale` — this only says which the reader has."""
    if "umScale" in spec:
        return {"umDefaults": f"µm defaults at ×{spec['umScale']:g} for these images' pixel size, as the "
                              "form fills them; min/max stay the ×1 reference range (a length runs at any "
                              "value ≥ 0)"}
    if _has_um_param(spec.get("params")):
        return {"umDefaults": "per-µm reference values (tuned at 0.3 µm/px); finer images scale them "
                              "down — pass image_uids or set_uid for this data's defaults"}
    return {}


def _trim_module_params(raw: dict) -> dict:
    """Reduce raw task definitions to `{category: [{fun_name, label, notLoaded?, purpose?, useWhen?,
    notWhen?, params: [{<kept fields>}]}]}`. The three discovery fields are dropped when discovery is off."""
    on = discovery_enabled()
    out = {}
    for category, specs in (raw or {}).items():
        out[category] = [
            {
                "fun_name": spec.get("fun_name", ""),
                "label": spec.get("label", ""),
                # what the function is FOR within its module (Segment / Measure / Correct …)
                **({"group": spec["group"]} if spec.get("group") else {}),
                # a FIXED output version (driftCorrected, afCorrected …) — the name the next step
                # reads; tasks that let the user name their output carry a `namespace` param instead
                **({"writes": spec["outputValueName"]} if spec.get("outputValueName") else {}),
                # a module whose form exists but whose code is not loaded: it cannot run yet
                **({"notLoaded": True} if spec.get("notLoaded") else {}),
                # what the task is for, when to use it and when not (TASK_DISCOVERY_PLAN Decision 1)
                **(discovery_fields(spec) if on else {}),
                **_um_note(spec),
                "params": [_trim_param(p) for p in spec.get("params", [])],
            }
            for spec in specs if not spec.get("retired")        # kept to read old runs; it refuses to run
        ]
    return out


def _drop_null_params(node):
    """A copy of chain `node` without its `None` params (an omitted param, which the server fills)."""
    if not isinstance(node, dict) or not isinstance(node.get("params"), dict):
        return node
    return {**node, "params": {k: v for k, v in node["params"].items() if v is not None}}


def claude_headers() -> dict[str, str]:
    """Marks a request as Claude's so the server stamps what it writes `via: claude` (author_stamp),
    plus the model + session making this call when the caller hook supplied them (caller.py), plus
    auth. Every MCP request to the API carries these — HTTP here, and the autonomous `/ws` connect
    that starts tasks (the server binds them for the whole connection, so the run log's `author` says
    which model launched a run)."""
    return {"X-Cecelia-Client": "claude", **caller_headers(), **auth_headers()}


# After a route's bare 404: this process and the app are from different versions. A current app says it itself
# (`_no_route_text`, api/src/server.jl); its handlers' own 404s are about the request and stay as they are.
VERSION_MISMATCH = (" — this session's Cecelia tools and the running app are from different versions, so nothing "
                    "was done. Tell the user to restart this Claude session (and Cecelia, if the app is the older "
                    "one), then call it again.")


def http_json(base_url: str, method: str, path: str, params: dict | None = None,
              body: dict | None = None, timeout: float = 60.0, raw: bool = False):
    """The one HTTP transport for the MCP clients (observer + autonomous): JSON in, JSON (or the
    raw bytes) out, the API's `{error: …}` surfaced as `ApiError`. The caller owns its allow-list.

    On loopback the registered scheme may be stale (TLS toggled since setup): a connection-level
    failure retries once with the other scheme and remembers the one that answered — see cecelia/utils/loopback.py.
    An HTTP error status is an answer, not a scheme problem, so it never retries."""
    query = ""
    if params:
        q = {k: v for k, v in params.items() if v is not None}  # drop unset optional params
        if q:
            query = "?" + urllib.parse.urlencode(q)
    data = None
    headers = {"Accept": "application/json", **claude_headers()}
    if body is not None:
        data = json.dumps(body).encode("utf-8")
        headers["Content-Type"] = "application/json"
    try:
        with loopback.open_url(base_url, path + query, data=data, method=method, headers=headers,
                               timeout=timeout) as resp:
            payload = resp.read()
    except urllib.error.HTTPError as e:
        detail = e.read().decode("utf-8", "replace")
        try:
            detail = json.loads(detail).get("error", detail)  # surface the API's {error: …}
        except Exception:
            pass
        if e.code == 404 and detail == f"Not found: {path}":   # the router's own, from an app too old to say more
            detail += VERSION_MISMATCH
        raise ApiError(e.code, detail) from e
    except TimeoutError as e:  # the server took the connection: a slow answer, not a wrong scheme
        raise ApiError(0, f"Cecelia API at {loopback.resolve(base_url)} timed out after {timeout:g}s") from e
    except ConnectionError as e:
        raise ApiError(0, f"cannot reach Cecelia API ({e}). Is Cecelia running?") from e
    except (OSError, http.client.HTTPException) as e:
        # the connection broke mid-answer (truncated body, garbled status line, TLS read error).
        # Caught here so the agent gets a reason: anything uncaught reaches it as a bare
        # "Error executing tool …"
        raise ApiError(0, f"Cecelia API at {loopback.resolve(base_url)} broke off the reply to "
                          f"{method} {path} ({type(e).__name__}: {e})") from e
    if raw:
        return payload
    try:
        return json.loads(payload.decode("utf-8"))
    except ValueError as e:  # UnicodeDecodeError is a ValueError too
        raise ApiError(0, f"{method} {path} answered with non-JSON: {payload[:120]!r}") from e


class DisallowedRoute(RuntimeError):
    """A caller attempted a (method, path) not on ALLOWED_ROUTES."""


# Set by Cecelia in the MCP config of the headless assistant turns it spawns itself (Ask Claude, Watch,
# Kiwi — `observer_mcp_config(...; headless = true)`, app/src/ai/agent_runner.jl). A headless `claude -p`
# hands its MCP children its OWN messaging socket + token, so without this every in-app turn would
# re-pair the project to a session that exits seconds later — overwriting the user's real pairing and
# sending pushes to a dead socket. Observed 2026-09-23 (KIWI_ASSISTANT_PLAN Phase 0). The user's own
# terminal registration never carries it, so their sessions pair as before.
NO_PAIR_ENV = "CECELIA_OBSERVER_NO_PAIR"


def _pairing_disabled() -> bool:
    # no-GUI mode too: a pairing is how pushes reach the GUI, and there is none (no_gui.py)
    return os.environ.get(NO_PAIR_ENV, "") not in ("", "0") or no_gui_enabled()


class ApiError(RuntimeError):
    """The Cecelia API returned an error (or could not be reached)."""

    def __init__(self, status: int, message: str):
        super().__init__(f"HTTP {status}: {message}")
        self.status = status
        self.message = message


class CeceliaClient(gv.GatingClient, ft.FigureClient):
    def __init__(self, base_url: str | None = None, timeout: float = 30.0):
        self.base_url = (base_url or loopback.default_base_url()).rstrip("/")
        self.timeout = timeout
        # Auto-pair cache: project_uid → (socket_path, token) already POSTed for this session.
        # Skips the round-trip after the first tool call per project as long as the env vars
        # haven't rotated; a Claude Code session restart gets a new socket path (PID-named) and
        # a fresh token, so any future MCP-server subprocess spawns with new env and repairs
        # automatically. Set to None when running outside a Claude Code session (env vars
        # absent) — then _maybe_pair is a no-op.
        self._paired: dict[str, tuple[str, str]] = {}

    def _maybe_pair(self, project_uid: str) -> None:
        """If this Python process was spawned by a Claude Code session and the socket/token env
        vars are readable, register (or refresh) this project's pairing record. Called on every
        tool with a `project_uid`; no-op after the first hit per (project, socket, token). Silent
        on any failure — a broken pair must never break a read tool.
        """
        if _pairing_disabled():
            return
        socket_path = os.environ.get("CLAUDE_CODE_MESSAGING_SOCKET", "")
        token       = os.environ.get("CLAUDE_CODE_MESSAGING_TOKEN", "")
        if not socket_path or not token or not project_uid:
            return
        if self._paired.get(project_uid) == (socket_path, token):
            return
        try:
            self._request("POST", "/api/push/target", body={
                "projectUid":    project_uid,
                "socketPath":    socket_path,
                "token":         token,
                "sessionLabel":  os.environ.get("CLAUDE_CODE_SESSION_ID", "")[:8],
                "pairedFromPid": os.environ.get("CLAUDE_PID", ""),
            })
            self._paired[project_uid] = (socket_path, token)
        except Exception:  # noqa: BLE001 — pairing is best-effort, never surfaces as a tool error
            pass

    def _request(self, method: str, path: str, params: dict | None = None, body: dict | None = None):
        if (method, path) not in ALLOWED_ROUTES:
            raise DisallowedRoute(f"{method} {path} is not an allowed observer route")
        # Bidir Part 5 auto-pair: any request that names a project registers this Claude
        # session's inbox socket for that project. Skips the pairing route itself (else
        # infinite recursion). The first call per (project, socket, token) tuple triggers a
        # single POST; every subsequent call is an in-memory cache hit. Silent on failure.
        if path != "/api/push/target":
            project_uid = ""
            if isinstance(body, dict):
                project_uid = str(body.get("projectUid", "") or "")
            elif isinstance(params, dict):
                project_uid = str(params.get("projectUid", "") or "")
            if project_uid:
                self._maybe_pair(project_uid)
        timeout = max(self.timeout, ASK_TIMEOUT_S if path in ASK_ROUTES else
                      COMPARE_TIMEOUT_S if path == "/api/leads/compare" else 0.0)
        return http_json(self.base_url, method, path, params, body, timeout)

    # ── read tools ────────────────────────────────────────────────────────────────
    def get_projects(self):
        return self._request("GET", "/api/projects")

    def list_images(self, project_uid: str):
        return self._request("GET", "/api/images", {"projectUid": project_uid})

    def find_object(self, query: str, limit: int | None = None):
        # Where an object lives, given only its uid (or a fragment of its name) — the lookup every
        # other route needs a projectUid for. Server-side across all projects: an exact uid is one
        # stat per project, a name search loads each project's ccid.json files.
        return self._request("GET", "/api/objects/find", {"q": query, "limit": limit})

    def get_analysis_boards(self, project_uid: str):
        return self._request("GET", "/api/analysis/boards", {"projectUid": project_uid})

    def get_image_attributes(self, project_uid: str, set_uid: str, image_uids: str | None = None):
        params = {"projectUid": project_uid, "setUid": set_uid}
        if image_uids:
            params["imageUids"] = image_uids
        return self._request("GET", "/api/plots/attrs", params)

    def get_experiment_design(self, project_uid: str, set_uid: str):
        return self._request(
            "GET", "/api/sets/experiment-design", {"projectUid": project_uid, "setUid": set_uid}
        )

    def get_image_meta(self, project_uid: str, image_uid: str):
        return self._request(
            "GET", "/api/images/meta", {"projectUid": project_uid, "imageUid": image_uid}
        )

    def get_task_log(self, project_uid: str, image_uid: str, fun: str, max_bytes: int | None = None):
        return self._request(
            "GET",
            "/api/images/tasklog",
            {"projectUid": project_uid, "imageUid": image_uid, "fun": fun, "maxBytes": max_bytes},
        )

    def get_task_history(self, project_uid: str, limit: int | None = None, image_uid: str = "",
                         fun: str = "", output_name: str = ""):
        return self._request(
            "GET", "/api/tasks/history",
            {"projectUid": project_uid, "limit": limit, "imageUid": image_uid or None,
             "fun": fun or None, "outputName": output_name or None},
        )

    def get_version(self) -> dict:
        """`{version, installed}` of the running app."""
        return self._request("GET", "/api/version")

    def get_module_params(self, category: str | None = None, fun_name: str | None = None,
                          project_uid: str | None = None, image_uids: list[str] | None = None,
                          set_uid: str | None = None):
        # Task param SPECS (valid ranges/defaults/types), project-independent. Optional `category`
        # narrows to one module (the part before the dot in a fun_name, e.g. "tracking"); `fun_name`
        # to one task (a whole module can exceed what a tool result shows — segment is ~70 KB).
        # Trimmed to the suggestion-relevant fields (drops UI-widget plumbing) — see `_trim_module_params`.
        # Images (`image_uids` or a set) → the server scales µm defaults to them, as the form does.
        if fun_name and not category:
            category = fun_name.split(".", 1)[0]
        scope = ({"projectUid": project_uid, "imageUids": ",".join(image_uids or []) or None,
                  "setUid": set_uid} if image_uids or set_uid else {})
        out = _trim_module_params(self._request("GET", "/api/tasks/definitions",
                                                {"category": category, **scope}))
        if fun_name:
            out = {c: [s for s in specs if s["fun_name"] == fun_name] for c, specs in out.items()}
            out = {c: specs for c, specs in out.items() if specs}
        return out

    def get_task_catalogue(self, stage: str | None = None):
        # Every visible task's purpose / useWhen / notWhen by pipeline stage — see discovery.py.
        return task_catalogue(self._request("GET", "/api/tasks/definitions"), stage or "")

    def get_plot_catalogue(self, module: str | None = None):
        # Available plot types (chart types, data needs, scope modes), project-independent. Optional
        # `module` narrows to one module page's plots.
        return self._request("GET", "/api/plots/definitions", {"module": module})

    def get_cohort_qc(self, project_uid: str, set_uid: str, fun_name: str,
                      value_name: str | None = None, threshold: float | None = None):
        return self._request(
            "GET",
            "/api/qc/cohort",
            {
                "projectUid": project_uid, "setUid": set_uid, "funName": fun_name,
                "valueName": value_name, "threshold": threshold,
            },
        )

    def get_thumbnails(self, project_uid: str, set_uid: str, value_name: str | None = None,
                           contrast: str = "shared", size: int | None = None, offset: int = 0):
        # Every image of a set as one montage PNG (data URL) + a cell per tile (row/col → image).
        return self._request(
            "GET",
            "/api/sets/thumbnails",
            {
                "projectUid": project_uid, "setUid": set_uid, "valueName": value_name,
                "contrast": contrast, "size": size, "offset": offset or None,
            },
        )

    def check_claim(self, project_uid: str, set_uid: str, populations: list[str], measure: str,
                    unit_attrs: list[str] | None = None, group_attrs: list[str] | None = None):
        return self._request(
            "GET",
            "/api/claim/checks",
            {
                "projectUid": project_uid, "setUid": set_uid, "pops": loopback.query_list(populations),
                "measure": measure, "unitAttrs": loopback.query_list(unit_attrs) if unit_attrs else None,
                "groupAttrs": loopback.query_list(group_attrs) if group_attrs else None,
            },
        )

    def get_open_claims(self, project_uid: str):
        return self._request("GET", "/api/claim/open", {"projectUid": project_uid})

    def state_claim(self, project_uid: str, set_uid: str, populations: list[str], measure: str,
                    text: str, unit_attrs: list[str] | None = None, entry_id: str | None = None,
                    group_attrs: list[str] | None = None):
        body = {"projectUid": project_uid, "setUid": set_uid, "populations": populations,
                "measure": measure, "text": text}
        if unit_attrs:
            body["unitAttrs"] = unit_attrs
        if group_attrs:
            body["groupAttrs"] = group_attrs
        if entry_id:
            body["entryId"] = entry_id
        return self._request("POST", "/api/claim/state", body=body)

    def compare(self, run_id: str, measure: str, pops: list[str], groups: list[str] | None = None,
                granularity: str = "cell", pop_type: str = "live"):
        body = {"runId": run_id, "measure": measure, "pops": pops, "granularity": granularity, "popType": pop_type}
        if groups:
            body["groups"] = groups
        return self._request("POST", "/api/leads/compare", body=body)

    # Shared caller for the observer's analysis/* summary routes — same (projectUid + optional
    # image/set scope) contract for every slice, so each tool method is a one-liner over its path.
    def _analysis_summary(self, path: str, project_uid: str,
                          image_uid: str | None = None, set_uid: str | None = None):
        return self._request(
            "GET", path,
            {"projectUid": project_uid, "imageUid": image_uid, "setUid": set_uid},
        )

    def get_analysis_lineage(self, project_uid: str, image_uid: str | None = None,
                             set_uid: str | None = None):
        return self._analysis_summary("/api/analysis/lineage", project_uid, image_uid, set_uid)

    def get_methods_report(self, project_uid: str, set_uid: str | None = None,
                           run_id: str | None = None, image_uids: list[str] | None = None):
        q = {"projectUid": project_uid, "setUid": set_uid, "runId": run_id,
             "imageUids": ",".join(image_uids) if image_uids else None}
        return self._request("GET", "/api/analysis/methods", q)

    def get_populations(self, project_uid: str, image_uid: str | None = None,
                        set_uid: str | None = None):
        return self._analysis_summary("/api/analysis/populations", project_uid, image_uid, set_uid)

    def get_measure_summary(self, project_uid: str, image_uid: str | None = None,
                            set_uid: str | None = None, kind: str | None = None,
                            value_names: list[str] | None = None):
        # `kind` / `valueNames` narrow a set-wide call to what fits in one tool result
        return self._request("GET", "/api/analysis/measures",
                             {"projectUid": project_uid, "imageUid": image_uid, "setUid": set_uid,
                              "kind": kind, "valueNames": ",".join(value_names) if value_names else None})

    def get_behaviour_summary(self, project_uid: str, image_uid: str | None = None,
                              set_uid: str | None = None):
        return self._analysis_summary("/api/analysis/behaviour", project_uid, image_uid, set_uid)

    def get_cluster_summary(self, project_uid: str, image_uid: str | None = None,
                            set_uid: str | None = None):
        return self._analysis_summary("/api/analysis/clusters", project_uid, image_uid, set_uid)

    def get_spatial_stats(self, project_uid: str, image_uid: str | None = None,
                          set_uid: str | None = None):
        return self._analysis_summary("/api/analysis/spatial", project_uid, image_uid, set_uid)

    def get_chains(self, project_uid: str):
        return self._analysis_summary("/api/analysis/chains", project_uid)

    def suggest_chain(self, project_uid: str, image_uids: list[str], keep: list[str] | None = None,
                      retrain: bool = False):
        q = {"projectUid": project_uid, "imageUids": ",".join(image_uids)}
        if keep is not None:
            q["keep"] = ",".join(keep)
        if retrain:
            q["retrain"] = "1"
        return self._request("GET", "/api/chains/suggest", q)

    def get_repl_api(self):
        # Project-independent: the notebook/REPL data-access surface (accessors + docstrings + cookbook).
        return self._request("GET", "/api/repl/api")

    def get_session_briefing(self, project_uid: str):
        # Startup context for a chat session: name/count + flagged images + recent lab log.
        return self._request("GET", "/api/observer/briefing", {"projectUid": project_uid})

    def read_lab_log(self, project_uid: str):
        return self._request("GET", "/api/lablog", {"projectUid": project_uid})

    def get_labarchives_context(self, project_uid: str):
        # The FULL LabArchives context sidecar + derived cohort gaps (the briefing carries headings only).
        return self._request("GET", "/api/observer/labarchives", {"projectUid": project_uid})

    def get_recent_logs(self):
        # The backend console ring — server-level @info/@warn/@error (task crashes land here, NOT in
        # the per-image task log, which only captures the Python subprocess's stdout). Not scoped to a
        # project (it's the process-wide console).
        return self._request("GET", "/api/logs/recent")

    def list_notebooks(self, project_uid: str):
        return self._request("GET", "/api/notebooks", params={"projectUid": project_uid})

    def get_recent_captures(self, project_uid: str, limit: int | None = None):
        # Newest-first list — capture id + timestamp + surface + address only, no frame bytes.
        return self._request("GET", "/api/viewer/captures",
                             {"projectUid": project_uid, "limit": limit})

    def get_capture(self, project_uid: str, capture_id: str):
        # Full envelope + the frame inlined as a data URL (the MCP tool re-wraps it as an image
        # content block).
        return self._request("GET", "/api/viewer/capture",
                             {"projectUid": project_uid, "captureId": capture_id})

    def get_object_ids(self, project_uid: str, image_uid: str, value_name: str,
                       kind: str = "cells", limit: int = 200, sample: bool = False):
        # Enumerate real cell / track ids so `mark_cells` / `mark_tracks` don't have to guess.
        # `kind` is "cells" | "tracks"; the server rejects anything else with a 400.
        params = {"projectUid": project_uid, "imageUid": image_uid,
                  "valueName": value_name, "kind": kind, "limit": str(limit)}
        if sample:
            params["sample"] = "true"
        return self._request("GET", "/api/labels/ids", params)

    def get_rois(self, project_uid: str, image_uid: str, name: str = "", objects: bool = False):
        params = {"projectUid": project_uid, "imageUid": image_uid}
        if name:
            params["suffix"] = name
        if objects:
            params["objects"] = "1"
        return self._request("GET", "/api/rois", params)

    def add_roi_set(self, project_uid: str, image_uid: str, name: str, rois: list, value_name: str = "",
                    labels: list | None = None, note: str = "", replace: bool = False):
        body = {"projectUid": project_uid, "imageUid": image_uid, "name": name, "rois": rois,
                "valueName": value_name, "note": note, "replace": bool(replace)}
        if labels:
            body["labels"] = labels
        return self._request("POST", "/api/rois/add", body=body)

    def propose_roi_label(self, project_uid: str, image_uid: str, name: str, roi_id: str, change: dict):
        body = {"projectUid": project_uid, "imageUid": image_uid, "suffix": name, "roiId": roi_id, **change}
        return self._request("POST", "/api/rois/review", body=body)

    def get_notebook(self, project_uid: str, file: str):
        # Returns {file, scope, content} — the notebook's current Pluto source (with the user's edits).
        return self._request("GET", "/api/notebooks/content",
                             params={"projectUid": project_uid, "file": file})

    # ── the writes (all non-destructive to project & analysis data) ────────────
    def set_labarchives_context(self, project_uid: str, source: dict, sections: list,
                                cohort: list, synced_by: str = "claude"):
        # REPLACE the context sidecar. Cecelia never fetches from LabArchives itself — the connector
        # lives in the user's Claude session — so this is how the context gets in.
        return self._request(
            "POST",
            "/api/observer/labarchives/set",
            body={"projectUid": project_uid, "source": source, "sections": sections,
                  "cohort": cohort, "syncedBy": synced_by},
        )

    def mark_tracks(self, project_uid: str, image_uid: str, value_name: str,
                    track_ids: list[int], focus_id: int | None = None,
                    label: str = "", ttl_s: int | None = None):
        # Point-out at track anchors. Ephemeral by design — see BIDIR_CONTEXT_PLAN Decision 18.
        body: dict = {"projectUid": project_uid, "imageUid": image_uid, "valueName": value_name,
                      "trackIds": track_ids}
        if focus_id is not None: body["focusId"] = focus_id
        if label: body["label"] = label
        if ttl_s is not None: body["ttl_s"] = ttl_s
        return self._request("POST", "/api/viewer/marks/tracks", body=body)

    def mark_cells(self, project_uid: str, image_uid: str, value_name: str,
                   label_ids: list[int], focus_id: int | None = None,
                   label: str = "", ttl_s: int | None = None):
        # Point-out at cell/label anchors. Same shape as mark_tracks; delivers via setPickHighlight.
        body: dict = {"projectUid": project_uid, "imageUid": image_uid, "valueName": value_name,
                      "labelIds": label_ids}
        if focus_id is not None: body["focusId"] = focus_id
        if label: body["label"] = label
        if ttl_s is not None: body["ttl_s"] = ttl_s
        return self._request("POST", "/api/viewer/marks/cells", body=body)

    def mark_ui(self, project_uid: str, anchor: str,
                label: str = "", ttl_s: int | None = None):
        # Point-out at a UI ANCHOR — a `data-guide` id or a `nav:/…` route. Ephemeral, same TTL as
        # the other marks. Resolves via `utils/guideAnchor.ts::resolveAnchor` on the frontend.
        body: dict = {"projectUid": project_uid, "anchor": anchor}
        if label: body["label"] = label
        if ttl_s is not None: body["ttl_s"] = ttl_s
        return self._request("POST", "/api/viewer/marks/ui", body=body)

    def mark_freeform(self, project_uid: str, capture_id: str, overlay: list,
                      label: str = "", ttl_s: int | None = None):
        # Freeform overlay on a stored CAPTURE. `capture_id` is a "cap-…" id from
        # get_recent_captures; `overlay` is the same shape captures_api.jl accepts on share-in
        # (rect | poly | stroke | circle | arrow), coords 0..1 in the frame's own space, so a
        # "point at what you shared" round-trip is exact.
        body: dict = {"projectUid": project_uid, "target": capture_id, "overlay": overlay}
        if label: body["label"] = label
        if ttl_s is not None: body["ttl_s"] = ttl_s
        return self._request("POST", "/api/viewer/marks/freeform", body=body)

    def mark_tile(self, project_uid: str, image_uid: str, cell_id: str,
                  label: str = "", ttl_s: int | None = None):
        # Landscape/grid TILE mark — spreadsheet-style cell id (`B3`) into the same coordinate
        # system GridOverlay + LandscapeOverlay paint. No overlay geometry; the grid is the shape.
        body: dict = {"projectUid": project_uid, "imageUid": image_uid, "cellId": cell_id}
        if label: body["label"] = label
        if ttl_s is not None: body["ttl_s"] = ttl_s
        return self._request("POST", "/api/viewer/marks/tile", body=body)

    def mark_plot(self, project_uid: str, family: str, plot_id: str,
                  u: float, v: float,
                  cell: str = "", label: str = "", ttl_s: int | None = None):
        # PLOT point-out (BIDIR PR #4b). `family` names the plot family
        # (`gate-scatter` / `cluster-map` / `heatmap` / `image-strip` / `cell-cards` / …); `plot_id`
        # addresses one panel (its persistKey). `u`/`v` are 0..1 in that family's own frame
        # (`frontend/src/plots/frame.ts` — `rectFrame` / `letterboxFrame` handle the per-family
        # letterbox math so the mark lands on the plot area, not the surrounding gutter). `cell`
        # optionally addresses a sub-frame for multi-cell families (image-strip cell index,
        # facet label, pairs-matrix (row,col)).
        body: dict = {"projectUid": project_uid, "family": family, "plotId": plot_id,
                      "u": float(u), "v": float(v)}
        if cell: body["cell"] = cell
        if label: body["label"] = label
        if ttl_s is not None: body["ttl_s"] = ttl_s
        return self._request("POST", "/api/viewer/marks/plot", body=body)

    def select_on_plot(self, project_uid: str, kind: str, sources: list[dict],
                       focus_id: int | None = None, label: str = "", ttl_s: int | None = None):
        # LINKED_BRUSHING follow-up — multi-source selection Claude → plot brush + viewer highlight.
        # Reverse of the plot-brush emit shape: `sources` is
        #   [{imageUid: str, valueName: str, pop?: str, ids: [int]}]
        # so a pooled cross-image write lands atomically in ONE bag (per-source keyed) rather than
        # via N sequential mark_tracks calls that clear-and-set each other. Also mirrors per-source
        # into the viewer's own highlight setter (setTrackHighlight for kind='track', setPickHighlight
        # for kind='cell') so the open image outlines the ids using the same shader path.
        body: dict = {"projectUid": project_uid, "kind": kind, "sources": sources}
        if focus_id is not None: body["focusId"] = int(focus_id)
        if label: body["label"] = label
        if ttl_s is not None: body["ttl_s"] = ttl_s
        return self._request("POST", "/api/viewer/marks/select", body=body)

    def navigate_viewer(self, project_uid: str, path: str, board_name: str = ""):
        # RUBBER_DUCK_FIT_PLAN P2B — dispatch a Vue Router push into the main window. Ambiguity
        # (no matching board / multiple matches) is resolved BEFORE the HTTP call in the MCP tool
        # that wraps this — this endpoint only takes one target path + optional tab.
        body: dict = {"projectUid": project_uid, "path": path}
        if board_name: body["boardName"] = board_name
        return self._request("POST", "/api/viewer/navigate", body=body)

    def seek_viewer(self, project_uid: str, image_uid: str,
                    t: int | None = None, z: int | None = None):
        # RUBBER_DUCK_FIT_PLAN P2 — "look at frame (t, z)" imperative. Not a mark: no TTL, no
        # ring, no capture. The Julia handler broadcasts a `viewer:seek` WS frame that the
        # browser applies via the same `pendingViewState.focus` bag Kiwi Refocus uses. At least
        # one of `t` / `z` must be set — a seek with neither is a no-op the caller shouldn't send.
        body: dict = {"projectUid": project_uid, "imageUid": image_uid}
        if t is not None: body["t"] = int(t)
        if z is not None: body["z"] = int(z)
        return self._request("POST", "/api/viewer/seek", body=body)

    def list_open_plots(self, project_uid: str) -> list[dict]:
        # BIDIR PR #8 — read the live plot registry for a project. Populated by the frontend's
        # `useVisualPanel` (stores/plotRegistry.ts) on panel mount / unmount, keyed by persistKey.
        # Returns the `items` array directly rather than the `{items: [...]}` envelope — Claude
        # only ever wants the list; a wrapper reads as noise on the tool response.
        data = self._request("GET", "/api/viewer/plots", {"projectUid": project_uid})
        return list(data.get("items", []))

    def get_landscape(self, project_uid: str, image_uid: str):
        # Ask the viewer showing this image for its landscape NOW — the server broadcasts a
        # `viewer:landscape-request` and waits (≤ 8 s) for the viewer's answer. The overlay toggle
        # plays no part. `{landscape: null, reason: "no_viewer"}` when no viewer of it is open.
        return self._request("POST", "/api/viewer/landscape/request",
                             body={"projectUid": project_uid, "imageUid": image_uid})

    def get_viewer_screenshot(self, project_uid: str, image_uid: str, max_side: int | None = None):
        # The open viewer's Save-image composite + the view it shows; `{png: null, reason:
        # "no_viewer"}` when no viewer of it answered (≤ 15 s).
        body: dict = {"projectUid": project_uid, "imageUid": image_uid}
        if max_side: body["maxSide"] = int(max_side)
        return self._request("POST", "/api/viewer/screenshot", body=body)

    def get_plot_image(self, project_uid: str, plot_id: str, max_side: int | None = None):
        # An open plot panel's export picture; `{reason: "not_open" | "not_on_screen"}`
        # when no panel of that id is registered / none on screen answered (≤ 25 s).
        body: dict = {"projectUid": project_uid, "plotId": plot_id}
        if max_side: body["maxSide"] = int(max_side)
        return self._request("POST", "/api/viewer/plots/image", body=body)

    def set_plot_view(self, project_uid: str, plot_id: str, settings: dict):
        # A partial change of an open plot's declared settings; answers with the settings after
        # (`rejected` names the refused ones), or `{reason: "not_open" | "not_on_screen"}` (≤ 25 s).
        return self._request("POST", "/api/viewer/plots/view",
                             body={"projectUid": project_uid, "plotId": plot_id, "settings": settings})

    def arrange_plots(self, project_uid: str, rows: list):
        # Rows of plot ids on ONE canvas; the open canvas lays them out (≤ 25 s), the rest below.
        return self._request("POST", "/api/viewer/plots/arrange",
                             body={"projectUid": project_uid, "rows": rows})

    def set_viewer_view(self, project_uid: str, image_uid: str, view: dict):
        # A partial view state the viewer merges onto its own and applies; answers with the view
        # it landed on, or `{view: null, reason: "no_viewer"}` (≤ 30 s: a 3D switch reallocates).
        return self._request("POST", "/api/viewer/view",
                             body={"projectUid": project_uid, "imageUid": image_uid, "view": view})

    def open_in_viewer(self, project_uid: str, image_uid: str, value_name: str = ""):
        # The project's main window opens (or switches) the viewer to this image; `{opened: false,
        # reason: "blocked" | "no_window"}` when the browser refused a new window / no window answered.
        body: dict = {"projectUid": project_uid, "imageUid": image_uid}
        if value_name: body["valueName"] = value_name
        return self._request("POST", "/api/viewer/open", body=body)

    def seek_roi(self, project_uid: str, image_uid: str, name: str, roi_id: str):
        # The viewer showing this image selects ROI `roi_id` of set `name` and moves to it, as a row
        # click does; `{roi: null, reason: "no_viewer"}` when none answered (≤ 30 s).
        return self._request("POST", "/api/viewer/roi",
                             body={"projectUid": project_uid, "imageUid": image_uid, "name": name, "roiId": roi_id})

    def append_lab_log(self, project_uid: str, author: str, lines: list[str]):
        return self._request(
            "POST",
            "/api/lablog/append",
            body={"projectUid": project_uid, "author": author, "lines": lines},
        )

    def register_push_target(self, project_uid: str, session_label: str = ""):
        # Explicit re-pair path: reads the same env vars `_maybe_pair` would, but forces a
        # POST even when the in-memory cache says nothing changed. Used by the
        # `register_push_target` MCP tool (`server.py`) so a user can nudge a stale record
        # without waiting for the natural next tool call to auto-refresh it.
        if _pairing_disabled():
            raise ApiError(0, "pairing is disabled for app-spawned assistant turns — pair from your "
                              "own Claude Code session instead")
        socket_path = os.environ.get("CLAUDE_CODE_MESSAGING_SOCKET", "")
        token       = os.environ.get("CLAUDE_CODE_MESSAGING_TOKEN", "")
        if not socket_path or not token:
            raise ApiError(0, "no CLAUDE_CODE_MESSAGING_SOCKET/TOKEN in this process — is the MCP "
                              "server running under Claude Code v2.1.224+?")
        label = session_label or os.environ.get("CLAUDE_CODE_SESSION_ID", "")[:8]
        pid   = os.environ.get("CLAUDE_PID", "")
        out = self._request("POST", "/api/push/target", body={
            "projectUid":    project_uid,
            "socketPath":    socket_path,
            "token":         token,
            "sessionLabel":  label,
            "pairedFromPid": pid,
        })
        self._paired[project_uid] = (socket_path, token)
        return out

    def create_notebook(self, project_uid: str, name: str, cells: list[str], description: str = ""):
        # Create-only (409 if the name exists). `cells` = Julia cell sources; the env-activation cell
        # is prepended server-side, so the notebook is self-contained/runnable.
        return self._request(
            "POST",
            "/api/notebooks/write",
            body={"projectUid": project_uid, "name": name, "cells": cells, "description": description},
        )

    def set_notebook_description(self, project_uid: str, file: str, description: str):
        # Edits ONLY the notebook's description text in the registry sidecar — never its cells. `file`
        # is the notebook filename as returned by create_notebook (e.g. "speed.jl"); a bare name works
        # too (the server appends .jl). 404 if the notebook doesn't exist.
        return self._request(
            "POST",
            "/api/notebooks/describe",
            body={"projectUid": project_uid, "file": file, "description": description},
        )

    # ── Blackboard (BIDIR_CONTEXT_PLAN Part 4) ──────────────────────────────
    # Read routes (list + entry) are non-mutating; the two write routes (create + revise) are the
    # additive-only MCP surface. restore / prune / delete stay off the MCP client — those are
    # user-driven via the Kiwi / /blackboard page.
    def list_blackboard_entries(self, project_uid: str):
        return self._request("GET", "/api/blackboard", params={"projectUid": project_uid})

    def read_blackboard_entry(self, project_uid: str, entry_id: str, version: int | None = None):
        params: dict = {"projectUid": project_uid, "entryId": entry_id}
        if version is not None:
            params["version"] = str(version)
        return self._request("GET", "/api/blackboard/entry", params=params)

    def create_blackboard_entry(self, project_uid: str, title: str, content_md: str,
                                attach_capture_ids: list[str] | None = None,
                                fingerprint: dict | None = None,
                                kiwi_refs: dict | None = None):
        # `fingerprint` is a PROJECT_MEMORY_PLAN P5.1 dict inferred by the MCP layer (image context
        # snapshot); the server validates it has an integer `v` field and byte-caps it. Passed only
        # when present so an unrelated caller that doesn't infer one lands on the same wire shape as
        # before P5.1.
        # `kiwi_refs` (KIWI_CAPTURE_AND_BLACKBOARD_PLAN Decision 9) is the per-ref sidecar map for
        # a saved Kiwi turn (fragile-kind snapshots keyed by refKey). Server validates shape + byte
        # cap. Additive — MCP callers that don't produce a Kiwi turn omit it.
        body = {"projectUid": project_uid, "title": title, "content": content_md}
        if attach_capture_ids:
            body["attachments"] = attach_capture_ids
        if fingerprint:
            body["fingerprint"] = fingerprint
        if kiwi_refs:
            body["kiwiRefs"] = kiwi_refs
        return self._request("POST", "/api/blackboard/create", body=body)

    def revise_blackboard_entry(self, project_uid: str, entry_id: str, content_md: str,
                                 attach_capture_ids: list[str] | None = None, note: str = ""):
        body: dict = {"projectUid": project_uid, "entryId": entry_id, "content": content_md}
        # attachments is only sent when explicitly given — omitted → server keeps the existing set.
        # `note` is accepted by the server for a future changelog view but not stored today; we still
        # pass it so a caller can start recording it now.
        if attach_capture_ids is not None:
            body["attachments"] = attach_capture_ids
        if note:
            body["note"] = note
        return self._request("POST", "/api/blackboard/revise", body=body)

    def set_blackboard_status(self, project_uid: str, entry_id: str, status: str):
        # PROJECT_MEMORY_PLAN Decision 3. Additive metadata update; does NOT snapshot. Server rejects
        # a status value outside {open,resolved,parked} with 400 — keep the enum in sync on both sides.
        return self._request("POST", "/api/blackboard/status", body={
            "projectUid": project_uid, "entryId": entry_id, "status": status,
        })

    def set_blackboard_outcome(self, project_uid: str, entry_id: str, verdict: str, note: str):
        # PROJECT_MEMORY_PLAN Decision 11. Additive metadata update; does NOT snapshot. Verdict is
        # good | bad (server 400s on anything else); note is REQUIRED and must be non-empty (the
        # note is what future sessions actually read — a verdict without one is meaningless). No-op
        # (same verdict + same note) is idempotent and returns unchanged:true.
        return self._request("POST", "/api/blackboard/outcome", body={
            "projectUid": project_uid, "entryId": entry_id,
            "verdict": verdict, "note": note,
        })

    def set_blackboard_section_outcome(self, project_uid: str, entry_id: str, section_id: str,
                                       verdict: str, note: str, cause: str | None = None):
        # AGENT_RUN_REVIEW_PLAN Decision 7. Stamped by the server as from Claude (the client header),
        # so it is a proposal: 409 when a person has already marked the section. `cause` (GUIDE_RUNS_PLAN
        # Decision 2) is sent only when given; the server requires it with `bad` on a run record.
        body = {"projectUid": project_uid, "entryId": entry_id, "sectionId": section_id,
                "verdict": verdict, "note": note}
        if cause:
            body["cause"] = cause
        return self._request("POST", "/api/blackboard/section-outcome", body=body)

    def search_blackboard(self, project_uid: str, query: str,
                          status: str | None = None, limit: int | None = None):
        # PROJECT_MEMORY_PLAN Decision 4. Case-insensitive substring over title + body. `status`
        # optional (server rejects invalid); `limit` clamped server-side to [1, 50].
        body: dict = {"projectUid": project_uid, "query": query}
        if status:
            body["status"] = status
        if limit is not None:
            body["limit"] = int(limit)
        return self._request("POST", "/api/blackboard/search", body=body)

    def add_plot_note(self, project_uid: str, text: str, plot_id: str = "", unit_id: str = "", set_uid: str = ""):
        # WORKBENCH_PLAN step 3: a note on one canvas plot (plotId) or one of Claude's units (unitId + setUid).
        body: dict = {"projectUid": project_uid, "text": text}
        if plot_id:
            body["plotId"] = plot_id
        if unit_id:
            body["unitId"] = unit_id
            body["setUid"] = set_uid
        return self._request("POST", "/api/blackboard/plot-note", body=body)

    def get_plot_notes(self, project_uid: str, prefix: str = ""):
        params = {"projectUid": project_uid}
        if prefix:
            params["prefix"] = prefix
        return self._request("GET", "/api/blackboard/plot-notes", params=params)

    def revise_notebook(self, project_uid: str, file: str, cells: list[str], description: str = ""):
        # New version of an EXISTING notebook: the server snapshots the current one (restorable via the
        # Notebooks page History) then overwrites its cells — real versioning, not a "-v2" copy. `file`
        # is the existing notebook's filename (bare name works; server appends .jl). 409 if it doesn't
        # exist (use create_notebook for a new one). `description` optional — OMITTED from the body when
        # empty so the server keeps the notebook's existing description (it updates only when the key is
        # present; sending "" would blank it, which is why a revised notebook lost its description).
        body = {"projectUid": project_uid, "file": file, "cells": cells}
        if description:
            body["description"] = description
        return self._request("POST", "/api/notebooks/revise", body=body)

    def create_chain(self, project_uid: str, name: str, nodes: list, edges: list,
                     start_targets: list | None = None):
        # Create-only (409 if the name exists) and server-validated (400 naming the offending node or
        # edge). Writes a chain TEMPLATE only — there is no route to run it, so the user launches it
        # from the whiteboard. Params may be sparse; the whiteboard merges each task's spec defaults
        # when it loads the template.
        # A `None` param is LEFT OUT, never sent: it is how suggest_chain's conflicts say "that exemplar's
        # run left the param out" (a µm default the server scales per image), and the server stores a
        # sent null verbatim, so the task would get nothing instead of its per-image default. Same rule
        # as the dialog's applyChoices (frontend/src/utils/chainFromHistory.ts).
        nodes = [_drop_null_params(n) for n in nodes]
        template: dict = {"name": name, "nodes": nodes, "edges": edges}
        if start_targets:
            template["startTargets"] = start_targets
        return self._request("POST", "/api/chains/create",
                             body={"projectUid": project_uid, "template": template})

    def add_analysis_board(self, project_uid: str, name: str, plots: list, template: str = "",
                           compare_by: str = ""):
        # Create-only: adds ONE board and cannot modify, delete, rename or reorder any existing one
        # (409 on a duplicate name, 422 on a spec the project cannot plot). Deliberately NOT
        # /api/projects/boards, which is the browser's autosave of the WHOLE document — allow-listing
        # that would let one request replace every board in the project.
        body: dict = {"projectUid": project_uid, "name": name, "plots": plots}
        if template:
            body["template"] = template
        if compare_by:
            # board-level: what the plots compare ACROSS images (per_image / summarised / an attribute
            # name). Server-validated against the project's real attributes.
            body["compareBy"] = compare_by
        return self._request("POST", "/api/boards/add", body=body)

    def add_to_canvas(self, project_uid: str, set_uid: str, plots: list, page: str = "workbench",
                      entry: str = "", section: str = ""):
        # Create-only: appends plots to ONE page's canvas of ONE set (the set named here, never the
        # active one). 422 on a plot that page cannot show, or a thread (`entry` + `section`) the
        # Blackboard does not have, before anything is written.
        body = {"projectUid": project_uid, "setUid": set_uid, "page": page, "plots": plots}
        if entry or section:
            body.update(entry=entry, section=section)
        return self._request("POST", "/api/canvas/add", body=body)
