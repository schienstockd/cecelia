"""
Thin HTTP client for the Julia gating API — the Python *membership* source.

Julia is the sole gate evaluator (docs/POPULATION.md). Python tasks and notebooks never
re-derive membership: they ask the running API which cells belong to a population and read
the bulk measurement columns locally from the H5AD (see `label_props_utils.py`). This keeps
the logicle transform + gate logic in exactly one place and avoids a `flowutils`/`juliacall`
dependency. The same client is used in notebook development and in shipped task modules — the
API server is running in both (it is what launches production tasks).

Uses only the stdlib (`urllib`) so it adds no dependency to the napari venv.

`ProjectView` / `scratch_env` (below) are the PROJECT-level view on the same client: sets → images,
and per image its task dir, channel names, gates on a table of your own (`gate_df`) and a bound `CeceliaClient`. The agent's scratch kernel
(`cecelia.scratch.kernel`, served by the cecelia-autonomous MCP's run_scratch) presets it.
"""
import io
import json
from functools import partial
import urllib.error
import urllib.parse
from pathlib import Path

import numpy as np

from cecelia.utils import loopback
from cecelia.utils.loopback import default_base_url  # re-exported: callers import it from here


def _open_url(base_url: str, path: str, **kw):
    """`loopback.open_url`, with an error status raised as an `HTTPError` whose text is the API's own sentence (and
    its `code`), which urllib leaves as "Not Found". A path the app does not have (the router's bare 404) means this
    process and the app are from different versions, so it says to restart."""
    try:
        return loopback.open_url(base_url, path, **kw)
    except urllib.error.HTTPError as e:
        raw, why = e.read(), str(e.reason)
        err = e
    try:
        body = json.loads(raw.decode("utf-8", "replace"))
        why = body["error"] + (f" [{body['code']}]" if body.get("code") else "")
    except (ValueError, KeyError, TypeError):
        pass
    if err.code == 404 and why == f"Not found: {urllib.parse.urlsplit(path).path}":
        why += (" — these tools and the running app are from different versions, so nothing was done. Tell the user "
                "to restart this Claude session (and Cecelia, if the app is the older one), then call it again.")
    raise urllib.error.HTTPError(err.url, err.code, why, err.headers, io.BytesIO(raw))


class CeceliaClient:
    def __init__(self, base_url: str | None = None,
                 project_uid: str = None, image_uid: str = None, timeout: float = 30.0,
                 token: str | None = None):
        self.base_url = (base_url or default_base_url()).rstrip("/")
        # The API only answers its own user (app/src/api_token.jl). A task the backend spawned has the
        # token in its env; a notebook or script reads it from `<config_dir>/api-token`.
        self.token = token if token is not None else loopback.api_token()
        self.project_uid = project_uid
        self.image_uid = image_uid
        self.timeout = timeout

    # ── internal ──────────────────────────────────────────────────────────────────
    @staticmethod
    def _path(path: str, params: dict) -> str:
        q = urllib.parse.urlencode({k: v for k, v in params.items() if v is not None})
        return f"{path}?{q}"

    def _open(self, path: str, params: dict):
        """GET `path` on the backend, on whichever scheme it serves (`loopback.open_url`). An HTTP
        error status is raised with the API's reason; nothing reachable is a `ConnectionError`."""
        headers = {"Authorization": f"Bearer {self.token}"} if self.token else {}
        return _open_url(self.base_url, self._path(path, params), headers=headers,
                         timeout=self.timeout)

    def get_json(self, path: str, params: dict | None = None):
        """GET a JSON route of the backend (`/api/images`, …) and return the parsed body."""
        with self._open(path, dict(params or {})) as r:
            return json.loads(r.read().decode("utf-8"))

    def post_json(self, path: str, body: dict, timeout: float | None = None):
        """POST a JSON body to a route of the backend (`/api/viewer/scratch-layer`, …), with the token;
        returns the parsed reply. An HTTP error status is a `urllib.error.HTTPError` whose text is the API's reason.
        `timeout` (s) replaces the client's for a route that computes."""
        headers = {"Content-Type": "application/json"}
        if self.token:
            headers["Authorization"] = f"Bearer {self.token}"
        with _open_url(self.base_url, path, data=json.dumps(body).encode("utf-8"),
                       headers=headers, method="POST", timeout=timeout or self.timeout) as r:
            return json.loads(r.read().decode("utf-8"))

    def _common(self, value_name, pop_type):
        return {"projectUid": self.project_uid, "imageUid": self.image_uid,
                "valueName": value_name, "popType": pop_type}

    # ── membership ──────────────────────────────────────────────────────────────────
    def cells_in_pops(self, pop_type, pops, value_name: str = "default") -> dict:
        """Return ``{pop_path: [label_ids]}`` for one or more populations (JSON)."""
        if isinstance(pops, str):
            pops = [pops]
        params = self._common(value_name, pop_type)
        params["pops"] = loopback.query_list(pops)
        with self._open("/api/gating/membership", params) as r:
            return json.loads(r.read().decode())["membership"]

    def cells_in_pop(self, pop_type, pop, value_name: str = "default") -> np.ndarray:
        """Label IDs of a single population as an ``int32`` array (binary transfer — fast
        for low-selectivity pops at the 10^6 scale)."""
        params = self._common(value_name, pop_type)
        params["pops"] = pop
        params["binary"] = "1"
        with self._open("/api/gating/membership", params) as r:
            return np.frombuffer(r.read(), dtype="<i4")


# ── the project view ─────────────────────────────────────────────────────────────────────────────
# Reads the Julia API only — never ccid.json: `/api/images` (sets + images), `/api/projects` (the
# project's folder, `path`) and, per image and only when first asked, `/api/images/meta?taskDir=1` (channel
# names as `_image_payload` shapes them, plus the image's task dir).

def project_folder(projects_reply: dict, project_uid: str) -> str:
    """A project's folder from a `GET /api/projects` reply (each project's `path`). KeyError if absent."""
    for p in projects_reply.get("projects") or []:
        if p.get("uid") == project_uid and p.get("path"):
            return str(p["path"])
    raise KeyError(f"project {project_uid!r} is not in Cecelia's project list")


POP_DF_TYPES = ("flow", "clust", "region")   # ImageView.pop_df: membership answered as cell labels


class Levels(list):
    """A store's pyramid levels (`zarr_utils.open_as_zarr`), level 0 first, plus where they came from:
    `kind` ("image" / "labels"), `value_name`, `path` and `axes` (upper-case NGFF axis letters, or None).
    Pass it as `show_layer(..., source=…)` so the layer takes this version's geometry."""

    def __init__(self, levels, kind: str, value_name: str, path: str, axes):
        super().__init__(levels)
        self.kind, self.value_name, self.path, self.axes = kind, value_name, path, axes

    def __repr__(self):
        shape = tuple(self[0].shape) if self else ()
        return f"<{self.kind} {self.value_name!r}: {len(self)} levels, level 0 {shape} {self.axes}>"


class ImageView:
    """One image of a `ProjectView`: `uid`, `name`, `set_uid`, `set_name`, `attr`, `included`,
    `status`; `task_dir` and `channel_names` (fetched on first use); `client`, a `CeceliaClient` bound
    to this image. `label_props(vn)` opens its cell table, `pop_df(pops, …)` reads a population,
    `pixels(vn)` / `labels(vn)` its image and mask stores."""

    def __init__(self, project: "ProjectView", row: dict):
        self._project = project
        self.uid = row["uid"]
        self.name = row.get("name", "")
        self.set_uid = row.get("setUid", "")
        self.set_name = row.get("setName", "")
        self.attr = dict(row.get("attr") or {})
        self.included = bool(row.get("included", True))
        self.status = row.get("status", "")
        self.client = CeceliaClient(project._client.base_url, project_uid=project.uid, image_uid=self.uid,
                                    timeout=project._client.timeout, token=project._client.token)
        self._meta = None

    def meta(self) -> dict:
        """The image's metadata as `/api/images/meta` serves it (the GUI's image payload), plus `taskDir`."""
        if self._meta is None:
            self._meta = self.client.get_json("/api/images/meta", {
                "projectUid": self._project.uid, "imageUid": self.uid, "taskDir": "1"})["image"]
        return self._meta

    @property
    def task_dir(self) -> Path:
        """`{project}/1/{uid}` — where labelProps/ and labels/ live."""
        return Path(self.meta()["taskDir"])

    @property
    def channel_names(self) -> list:
        return list(self.meta().get("channelNames") or [])

    def _store_path(self, field: str, value_name: str, what: str) -> str:
        paths = self.meta().get(field)
        if paths is None:   # a backend from before the field: its meta has no store paths
            raise RuntimeError(f"Cecelia's backend does not serve {field}; restart it to read {what}")
        if value_name not in paths:
            raise KeyError(f"{what} {value_name!r} is not on {self.name} (it has: {', '.join(sorted(paths)) or 'none'})")
        return str(paths[value_name])

    def _levels(self, kind: str, path: str, value_name: str) -> Levels:
        from cecelia.utils import zarr_utils   # zarr: only when asked
        levels, _ = zarr_utils.open_as_zarr(path, as_dask=False)
        axes = zarr_utils.read_axes(path)
        return Levels(levels, kind, value_name, path, [str(a).upper() for a in axes] if axes else None)

    def pixels(self, value_name: str | None = None) -> Levels:
        """The image's pyramid levels, read-only zarr arrays (level 0 first; `.axes` names them, e.g.
        `['T','C','Z','Y','X']`). `value_name=None` = the version the image opens on. Slice what you
        need (`px[0][t, c, z]`) — the whole store is not read."""
        vn = value_name or self.meta().get("activeValueName") or "default"
        return self._levels("image", self._store_path("imagePaths", vn, "image version"), vn)

    def labels(self, value_name: str) -> Levels:
        """The mask of segmentation `value_name` as pyramid levels (label ids; `.axes` without C)."""
        return self._levels("labels", self._store_path("labelPaths", value_name, "segmentation"), value_name)

    def label_props(self, value_name: str = "default"):
        """The cell table of segmentation `value_name`, as a `LabelPropsView` with channel names wired:
        `.view_cols([...]).as_df()`, `.view_centroid_cols()`, `.filter_by_label(ids)`."""
        from cecelia.utils.label_props_utils import LabelPropsUtils   # anndata: only when asked
        return LabelPropsUtils(str(self.task_dir), value_name=value_name,
                               channel_names=self.channel_names).label_props_view()

    def pop_df(self, pops, cols=(), value_name: str = "default", pop_type: str = "flow"):
        """Cells of population(s) `pops` (paths like `/T/CD4`) of ONE segmentation `value_name`, with
        `cols` and a `pop` column. `pop_type` is "flow", "clust" or "region". Membership comes from the
        Julia API (`PopUtils.pop_df`), so gates are evaluated once, there. Never pools segmentations."""
        # What the membership route answers per population type is P1's membership check
        # (docs/todo/AGENT_SCRATCH_PLAN.md → Phases, P1). Until it is wired: `trackclust` answers with
        # TRACK ids, not cell labels; nothing pools across segmentations; and a misspelled value name
        # silently falls back to the active segmentation (`_resolve_vn`, api/src/gating_api.jl) — so
        # this refuses all three by name rather than return the wrong cells.
        if pop_type not in POP_DF_TYPES:
            raise ValueError(f"pop_type {pop_type!r}: pop_df reads {', '.join(POP_DF_TYPES)} populations "
                             "only here (trackclust membership is track ids, not cells)")
        have = list(self.meta().get("labelPropsNames") or [])
        if value_name not in have:
            raise ValueError(f"value_name {value_name!r} is not a segmentation of {self.name} "
                             f"(it has: {', '.join(have) or 'none'})")
        from cecelia.utils.label_props_utils import LabelPropsUtils
        from cecelia.utils.pop_utils import PopUtils
        lpu = LabelPropsUtils(str(self.task_dir), value_name=value_name, channel_names=self.channel_names)
        return PopUtils(self.client).pop_df(str(self.task_dir), lpu, pop_type, pops, cols,
                                            value_name=value_name)

    def gate_df(self, df, value_name: str = "default", pops=None):
        """This image's cell gates, drawn on segmentation `value_name`, on a table of your own (a
        segmentation tried in scratch): one boolean column per population path, on `df`'s index. Julia
        evaluates them (`POST /api/gating/evaluate-table`), transforms, density-following gates and parents
        included, on `df`'s rows alone.

        `df` needs each column the gates read, by its table name (`mean_intensity_2`) or its channel's name:
        RAW values, and positions as `centroid_x` / `centroid_y` in whole-image level-0 px, not µm. A
        missing one is an error. `pops` limits it to those paths (default: every cell population)."""
        import pandas as pd
        have = list(self.meta().get("labelPropsNames") or [])
        if value_name not in have:   # the API would fall back to the active segmentation
            raise ValueError(f"value_name {value_name!r} is not a segmentation of {self.name} "
                             f"(it has: {', '.join(have) or 'none'})")
        body = {"projectUid": self._project.uid, "imageUid": self.uid, "valueName": value_name}
        if pops:
            body["pops"] = [pops] if isinstance(pops, str) else list(pops)
        plan = self._gating_post(body)
        columns = {c: _json_column(df[_table_column(df, c, self.channel_names)]) for c in plan["needed"]}
        if not columns:   # rules that read no column: nothing to send rows with
            columns = {"label": list(range(1, len(df) + 1))}
        r = self._gating_post({**body, "columns": columns})
        out = pd.DataFrame(False, index=df.index, columns=list(plan["pops"]))
        for i, p in enumerate(plan["pops"]):
            out.iloc[r["membership"][p], i] = True
        return out

    def _gating_post(self, body: dict) -> dict:
        try:
            return self.client.post_json("/api/gating/evaluate-table", body)
        except urllib.error.HTTPError as e:
            raise ValueError(f"{self.name}: {e.reason}") from None

    def __repr__(self):
        return f"<image {self.uid} {self.name!r} set={self.set_name!r}>"


def _table_column(df, raw: str, channel_names):
    """The column of `df` holding cell-table column `raw`: that name, else its channel's display name
    (`_channel_label`), by the readers' rules: any case, never two columns, never a legacy `Ch<n>` shift."""
    if raw in df.columns:
        return raw
    from cecelia.utils.label_props_utils import (_channel_label, _channel_name_to_raw,
                                                 _legacy_placeholder_shift)
    label = _channel_label(raw, channel_names)
    if label != raw:
        siblings = [f"{raw.rsplit('_', 1)[0]}_{i}" for i in range(len(channel_names))]
        if len(_channel_name_to_raw(siblings, channel_names)[label.lower()]) > 1:
            raise ValueError(f"{label!r} names two channels; name the column {raw!r}")
        hit = [c for c in df.columns if str(c).lower() == label.lower()
               and not _legacy_placeholder_shift(str(c), label)]
        if len(hit) == 1:
            return hit[0]
    raise ValueError(f"the table has no column {raw!r}" + (f" (channel {label!r})" if label != raw else "")
                     + ", which these gates read")


def _json_column(s) -> list:
    """A column as JSON values: missing as null (`json` would write NaN), numbers as plain Python ones."""
    return [None if m else (v.item() if isinstance(v, np.generic) else v) for v, m in zip(s, s.isna())]


class ProjectView:
    """One project as the Julia API serves it: `uid`, `name`, `dir` (a Path), `sets`
    (`{set_uid: {"name", "images": [image uid, …]}}`), `images` (`{uid: ImageView}`, every set),
    `image(uid_or_name)` and `set_images(set_uid_or_name)`."""

    def __init__(self, project_uid: str, client: CeceliaClient | None = None):
        self._client = client or CeceliaClient(project_uid=project_uid)
        self.uid = project_uid
        listing = self._client.get_json("/api/images", {"projectUid": project_uid})
        self.name = listing.get("name", "")
        self.dir = Path(project_folder(self._client.get_json("/api/projects"), project_uid))
        self.images = {row["uid"]: ImageView(self, row) for row in listing.get("images") or []}
        self.sets = {s["uid"]: {"name": s.get("name", ""), "images": []} for s in listing.get("sets") or []}
        for im in self.images.values():
            self.sets.setdefault(im.set_uid, {"name": im.set_name, "images": []})["images"].append(im.uid)

    def image(self, key: str) -> ImageView:
        """An image by uid, else by exact name (an error if the name is on two images)."""
        if key in self.images:
            return self.images[key]
        hits = [im for im in self.images.values() if im.name == key]
        if len(hits) != 1:
            raise KeyError(f"{key!r}: {'no image' if not hits else f'{len(hits)} images'} with that uid or name")
        return hits[0]

    def set_images(self, key: str) -> list:
        """The images of a set, by set uid or exact set name."""
        uid = key if key in self.sets else next((u for u, s in self.sets.items() if s["name"] == key), None)
        if uid is None:
            raise KeyError(f"{key!r}: no set with that uid or name")
        return [self.images[u] for u in self.sets[uid]["images"]]

    def keep_only(self, image_uids) -> None:
        """Cut this view to `image_uids` (a kept analysis's run): `images`, each set's `images` and
        `sets` (a set with none of them left goes) then see only those, so code written against the
        whole project reads exactly the run's images."""
        keep = set(image_uids)
        missing = keep - set(self.images)
        if missing:
            raise KeyError(f"images not in project {self.uid}: {', '.join(sorted(missing))}")
        self.images = {u: im for u, im in self.images.items() if u in keep}
        for s in self.sets.values():
            s["images"] = [u for u in s["images"] if u in keep]
        self.sets = {u: s for u, s in self.sets.items() if s["images"]}

    def __repr__(self):
        return (f"<project {self.uid} {self.name!r}: {len(self.images)} images in "
                f"{len(self.sets)} sets — .sets, .images, .image(), .set_images()>")


def scratch_env(project_uid: str, scratch_dir) -> dict:
    """The names a scratch kernel starts with — the ONE setup, so scratch and the code kept from it
    read the project the same way:

    - ``cc``       the project (`ProjectView`): ``cc.sets``, ``cc.images``, ``cc.image(uid_or_name)``,
                   ``cc.set_images(set)``; per image ``.task_dir``, ``.channel_names``, ``.client``,
                   ``.label_props(value_name)`` and ``.pop_df(pops, cols, value_name, pop_type)``
                   (flow / clust / region, on one existing segmentation);
                   ``.gate_df(df, value_name)`` puts the image's gates on a table of your own
    - ``SCRATCH``  this session's folder (a Path; created) — write what you make here
    - ``pd``, ``np``
    - ``LabelPropsView``, ``PopUtils``  the readers, for a path or a client of your own
    - ``save_plot`` (spec, data=None, name="plot")  check a Plot spec and write ``SCRATCH/<name>.plot.json``,
                   which the user's canvas draws in the house style (`cecelia.scratch.plot_spec`)
    - ``show_layer`` (image, array, bounds, kind="labels", name="scratch", source=None, channel=None)
                   show a labels array (``kind="labels"``) or one channel's intensities in place of
                   source ``channel`` (``kind="image"``, an index or name) over a region in the user's
                   open viewer, marked ✦ and closed only by the user (`cecelia.scratch.layers`); per
                   image ``.pixels(value_name)`` / ``.labels(value_name)`` read the stores
    - ``preview_task`` (image, fun_name, params, bounds, name="preview", measure=False, show=True)
                   run a segmentation task's own compute on a region, one z plane, normalised as the full
                   run, and show its labels; ``measure=True`` adds a table for ``.gate_df``
                   (`cecelia.scratch.preview`)
    """
    import numpy as np
    import pandas as pd
    from cecelia.utils.label_props_utils import LabelPropsView
    from cecelia.utils.pop_utils import PopUtils
    from cecelia.scratch import layers, plot_spec, preview
    scratch = Path(scratch_dir)
    scratch.mkdir(parents=True, exist_ok=True)
    cc = ProjectView(project_uid)
    return {"cc": cc, "SCRATCH": scratch, "pd": pd, "np": np,
            "LabelPropsView": LabelPropsView, "PopUtils": PopUtils,
            "save_plot": partial(plot_spec.save_plot, scratch_dir=scratch),
            "show_layer": partial(layers.show_layer, project=cc, scratch_dir=scratch),
            "preview_task": partial(preview.preview_task, project=cc, scratch_dir=scratch)}
