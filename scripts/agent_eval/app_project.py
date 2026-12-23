"""A disposable project for an agent run against the RUNNING app (docs/todo/AGENT_OVERNIGHT_PLAN.md,
app tier): the run images of a source project copied as a fresh project, in one set, each holding
only its raw `default` version — no segmentation, gates, tracks or run log — so the agent starts
where a user would, and the source project is never written.

With `knowledge`, the source project's lab-knowledge entries (Blackboard entries a person marked as
knowledge, docs/todo/AGENT_RUN_REVIEW_PLAN.md P4) are copied in as well, and nothing else from its
Blackboard: no run records, no notes, no profile.

The copy lands in the app's projects dir (the running app lists projects by scanning it), under new
uids and a name that says what it is. `--source-project`/`--image` are read, never written.

    pixi run python scripts/agent_eval/app_project.py --projects-dir ~/cecelia-feijoa/projects \\
        --source-project tSJpBI --image yDfwP7 --image UJS0Hz --name "Agent run 2026-10-05" --out run.json [--knowledge]
"""
from __future__ import annotations

import argparse
import json
import pathlib
import secrets
import shutil
import string

from cecelia.utils import vn_versioning
from cecelia.utils.atomic_io import write_json_atomic
from cecelia.utils.label_props_utils import LabelPropsView
from cecelia.utils.measure_utils import is_measure_obs_column

_ALPHABET = string.ascii_letters + string.digits
# the run's own provenance, not the source's: re-derived by whatever the agent runs
_DROP_META = ("funParams", "funParamsByName")
# where the images came from (app/src/data_source.jl): an image's own, else its set's
_DATA_SOURCE = "data_source"


def new_uid(taken) -> str:
    while True:
        uid = "".join(secrets.choice(_ALPHABET) for _ in range(6))
        if uid not in taken:
            return uid


def raw_ccid(src: dict, uid: str, filename: str) -> dict:
    """The source image's ccid.json reduced to what an import leaves: identity, channels, physical
    metadata and the one raw `default` store."""
    names = vn_versioning.versioned_get_field_at(src, "imChannelNames", "default") or \
        vn_versioning.versioned_get_field_at(src, "imChannelNames")
    return {"uid": uid, "class": "CciaImage", "name": src.get("name", uid), "status": "done",
            "included": True, "rating": "", "note": "", "attr": {}, "branch_labels": {},
            "imChannelNames": {"default": list(names or []), "_active": "default"},
            "meta": {k: v for k, v in (src.get("meta") or {}).items() if k not in _DROP_META},
            "filepath": {"default": filename, "_active": "default"}, "labels": {}, "label_props": {}}


def set_data_sources(src_root: pathlib.Path) -> dict:
    """image uid → its set's data source, for the source project's sets that record one. The copy lands
    in a new set, so each image takes its old set's source as its own, as a crop into another set does
    (`inherit_data_source!`): a figure made from the copy still cites the data."""
    out = {}
    try:
        with open(src_root / "project.json", encoding="utf-8") as f:
            set_uids = json.load(f).get("set_uids") or []
    except FileNotFoundError:
        return out
    for set_uid in set_uids:
        try:
            with open(src_root / "1" / set_uid / "ccid.json", encoding="utf-8") as f:
                s = json.load(f)
        except FileNotFoundError:
            continue
        ds = (s.get("meta") or {}).get(_DATA_SOURCE)
        if isinstance(ds, dict):
            out.update({uid: ds for uid in s.get("image_uids") or []})
    return out


def knowledge_entries(src_root: pathlib.Path) -> list[tuple[pathlib.Path, dict]]:
    """The source project's Blackboard entries marked as lab knowledge: `(entry dir, meta)`."""
    out = []
    for d in sorted((src_root / "blackboard").glob("*/meta.json")):
        try:
            with open(d, encoding="utf-8") as f:
                meta = json.load(f)
        except (OSError, ValueError):
            continue
        if isinstance(meta.get("knowledge"), dict) and "agentRun" not in meta and (d.parent / "entry.md").exists():
            out.append((d.parent, meta))
    return out


def copy_knowledge(src_root: pathlib.Path, root: pathlib.Path) -> list[dict]:
    """Copy the knowledge entries' live text into `root`'s Blackboard as fresh entries: no history,
    no attachments (captures stay in the source), no link back to the run section a lesson came from."""
    copied, registry = [], {}
    for d, meta in knowledge_entries(src_root):
        eid = d.name
        (root / "blackboard" / eid).mkdir(parents=True)
        shutil.copyfile(d / "entry.md", root / "blackboard" / eid / "entry.md")
        kn = {k: v for k, v in meta["knowledge"].items() if k != "from"}
        new = {"entryId": eid, "title": meta.get("title", eid), "createdAt": meta.get("createdAt", ""),
               "updatedAt": meta.get("updatedAt", ""), "current": 0, "attachments": [], "snapshots": [],
               "status": "open", "knowledge": kn,
               **{k: meta[k] for k in ("createdBy", "updatedBy") if k in meta}}
        write_json_atomic(root / "blackboard" / eid / "meta.json", new, indent=2)
        registry[eid] = {"title": new["title"], "current": 0, "updatedAt": new["updatedAt"], "status": "open"}
        copied.append({"entryId": eid, "title": new["title"]})
    if registry:
        (root / "settings").mkdir(parents=True, exist_ok=True)
        write_json_atomic(root / "settings" / "blackboard.json", registry, indent=2)
    return copied


# With `results`: what segmenting and measuring left on the image, copied as is (the label stores, the
# cell table, the cached metadata, QC) and kept registered, with the image version they were made on. Never gates: those are user work, and a
# doc-shots fixture recreates the ones it shows.
_RESULT_DIRS = ("labels", "labelProps", "data", "qc")
# With `gates` on top of `results`: the user's work on that analysis too, for a run that starts from a
# finished analysis (a co-driving script, docs/todo/CODRIVE_RUNS_PLAN.md Decision 3): each image's
# gating (flow gates, cluster and region populations, `gating/{vn}[__{popType}].json`) and ROI sets
# (`rois/`, `img_rois_dir`), and the project's Analysis boards. The per-image files name no image by
# uid; a board does (`imageUid`), so its copy is renamed like a sidecar's `partOf` (`_rename_image_uids`).
_GATE_DIRS = ("gating", "rois")
_BOARDS = "analysisBoards.json"
# What `segment.afCells` adds beside the measured features ("af_ columns in the label set's base
# table", app/src/analysis_runs.jl), and the embeddings clustering runs leave in obsm: made after
# measuring, so a `measured` copy leaves them out.
_AF_VAR_PREFIX = "af_"
_EMBEDDING_PREFIX = "X_umap"


def _newest_runs(src_img_dir: pathlib.Path, key, wanted) -> list[dict]:
    """The newest `done` run per `key(entry)` in `wanted`, oldest first; none without a run log."""
    f = src_img_dir / "runlog.json"
    if not f.is_file():
        return []
    with open(f, encoding="utf-8") as fh:
        entries = json.load(fh)
    newest = {}
    for e in entries if isinstance(entries, list) else []:
        k = key(e)
        if e.get("status") == "done" and k in wanted and str(e.get("at", "")) >= str(newest.get(k, {}).get("at", "")):
            newest[k] = e
    return sorted(newest.values(), key=lambda e: str(e.get("at", "")))


def measured_run_log(src_img_dir: pathlib.Path, label_sets) -> list[dict]:
    """The run log a `measured` copy keeps: for each label set it carries, the newest `done` run that
    wrote it (`params.outputValueName`), and nothing else. A label set with no run behind it reads as
    of unknown origin in the lineage, and an agent then segments again instead of using it."""
    return _newest_runs(src_img_dir, lambda e: (e.get("params") or {}).get("outputValueName"), label_sets)


# What a run entry says about who ran it and where; a copy that is shown to others leaves it out.
_RUN_WHO = ("by", "author", "handChecked", "userChecked")


def shown_run_log(src_img_dir: pathlib.Path, funs: list[str]) -> list[dict]:
    """The run history a `history` copy shows: the newest `done` run of each function in `funs`, oldest
    first, without who ran it or on which machine. A gate a run read is matched on the copy by its path
    and hash: the copy's gates are rebuilt under new uids, and a stamped uid would read as removed."""
    out = []
    for e in _newest_runs(src_img_dir, lambda e: e.get("fun"), funs):
        e = {k: v for k, v in e.items() if k not in _RUN_WHO}
        if isinstance(e.get("usage"), dict):
            e["usage"] = {k: v for k, v in e["usage"].items() if k != "host"}
        if isinstance(e.get("gates"), list):
            e["gates"] = [{k: v for k, v in g.items() if k != "uid"} for g in e["gates"]]
        out.append(e)
    return out


def strip_to_measured(h5ad: pathlib.Path) -> None:
    """Leave a copied cell table as segmenting + measuring wrote it: the measured features (X/var,
    less the AF-corrected ones), spatial and temporal obsm, and only the obs columns measuring writes
    (`is_measure_obs_column`: the pass key, clipped-voxel counts); clusters, regions, neighbourhoods
    and gates' pops were all made later."""
    v = LabelPropsView(str(h5ad))
    v.drop_obs([c for c in v.adata.obs.columns if not is_measure_obs_column(c)])
    v.drop_obsm([k for k in v.obsm_keys() if k.startswith(_EMBEDDING_PREFIX)])
    v.set_vars({}, drop_prefix=_AF_VAR_PREFIX).save()


def _rename_part_of(props_dir: pathlib.Path, renamed: dict) -> None:
    """A clustering, motif or region run's sidecar (`*features.json`), or an HMM fit's (`*.hmmfit.json`),
    names the images it pooled (`partOf`) by uid: on a copy, the copied ones by their new uids and the rest left out, or the app
    reads the copy as outside its own run."""
    sidecars = [*props_dir.glob("*features.json"), *props_dir.glob("*.hmmfit.json")] if props_dir.is_dir() else []
    for f in sorted(sidecars):
        with open(f, encoding="utf-8") as fh:
            side = json.load(fh)
        for entry in side.values():
            if isinstance(entry, dict) and isinstance(entry.get("partOf"), list):
                entry["partOf"] = [renamed[u] for u in entry["partOf"] if u in renamed]
        write_json_atomic(f, side, indent=4)


def _rename_image_uids(node, renamed: dict):
    """Every `imageUid` in a board document, of a copied image, by its copy's uid. One of an image left
    out stays as it is: the board then shows that plot empty, as it would for a deleted image."""
    if isinstance(node, dict):
        return {k: (renamed.get(v, v) if k == "imageUid" and isinstance(v, str) else _rename_image_uids(v, renamed))
                for k, v in node.items()}
    if isinstance(node, list):
        return [_rename_image_uids(v, renamed) for v in node]
    return node


def _copy_store(src_dir: pathlib.Path, dst_dir: pathlib.Path, filepath: str) -> None:
    """Copy the image store `filepath` names, whole. A bioformats2raw import names its series
    (`ccidImage.ome.zarr/0`), and the OME-XML the tasks read sits beside it at the store's root
    (`OME/METADATA.ome.xml`, `ome_xml_utils.load_ome_xml`): copying only the series leaves a copy
    that opens in the viewer and fails the first task."""
    top = pathlib.PurePosixPath(filepath).parts[0]
    if not (dst_dir / top).exists():
        shutil.copytree(src_dir / top, dst_dir / top)


def build(projects_dir: pathlib.Path, source_project: str, image_uids: list[str], name: str,
          knowledge: bool = False, into: pathlib.Path | None = None, results: bool = False,
          attributes: bool = False, measured: bool = False, gates: bool = False,
          history: list[str] | None = None) -> dict:
    """Copy `image_uids` (in order) into one set of a new project. `images` maps each copy to its
    source image, which is how a run's record names images after the copy is deleted. `knowledge`
    lists the lab-knowledge entries carried over (always present; empty without `knowledge`). `into`
    is the projects dir the copy lands in (default: the source's) — an isolated instance's, for the
    user docs' screenshots (scripts/docshots/capture.mjs). `attributes` keeps each image's attributes
    (a scenario set's `group` / `replicate`: the experiment's design, which a user has before analysing).
    `measured` carries each segmentation as segmenting + measuring left it (the label stores and the
    cell tables, `strip_to_measured`) and nothing made after: no clusters, regions, AF correction,
    sidecars or QC. An agent run that starts after measuring and does the rest itself
    (docs/todo/RECIPE_AGENT_RUNS_PLAN.md P0). `gates` (with `results` only) adds each image's gating and
    ROI sets and the project's Analysis boards: a run that starts from a finished analysis.
    `history` (with `results` only) names the functions whose newest run each copy's log shows
    (`shown_run_log`)."""
    if history and (measured or not results):
        raise ValueError("history needs results, and not measured: a measured copy keeps its own log")
    if gates and (measured or not results):
        raise ValueError("gates needs results, and not measured: it carries the work made after measuring")
    into = into or projects_dir
    src_root = projects_dir / source_project
    srcs = []
    for image_uid in image_uids:
        with open(src_root / "1" / image_uid / "ccid.json", encoding="utf-8") as f:
            src = json.load(f)
        filename = vn_versioning.versioned_get_field_at(src, "filepath", "default")
        if not filename:
            raise SystemExit(f"{source_project}/{image_uid} has no `default` image version")
        srcs.append((image_uid, src, filename))
    taken = {p.name for p in into.iterdir()}
    proj_uid = new_uid(taken)
    taken.add(proj_uid)
    set_uid = new_uid(taken)
    taken.add(set_uid)
    root = into / proj_uid
    images = []
    set_sources = set_data_sources(src_root)
    for image_uid, src, filename in srcs:
        img_uid = new_uid(taken)
        taken.add(img_uid)
        _copy_store(src_root / "0" / image_uid, root / "0" / img_uid, filename)
        (root / "1" / img_uid).mkdir(parents=True)
        ccid = raw_ccid(src, img_uid, filename)
        if attributes:
            ccid["attr"] = dict(src.get("attr") or {})
        if _DATA_SOURCE not in ccid["meta"] and image_uid in set_sources:
            ccid["meta"][_DATA_SOURCE] = set_sources[image_uid]
        if results or measured:
            # the labels were made on the source's active version (a drift-corrected one has another
            # canvas): bring that store too and keep it active, or every outline and track is drawn
            # off the raw image
            active = vn_versioning.versioned_get_field_at(src, "filepath")
            vn = (src.get("filepath") or {}).get("_active", "default")
            if vn != "default" and active:
                _copy_store(src_root / "0" / image_uid, root / "0" / img_uid, active)
                ccid["filepath"] = {"default": filename, vn: active, "_active": vn}
            for d in (("labels",) if measured else _RESULT_DIRS + (_GATE_DIRS if gates else ())):
                if (src_root / "1" / image_uid / d).is_dir():
                    shutil.copytree(src_root / "1" / image_uid / d, root / "1" / img_uid / d)
            ccid["labels"] = src.get("labels") or {}
            ccid["label_props"] = src.get("label_props") or {}
            if history:
                shown = shown_run_log(src_root / "1" / image_uid, history)
                if shown:
                    write_json_atomic(root / "1" / img_uid / "runlog.json", shown, indent=4)
            if measured:
                kept = measured_run_log(src_root / "1" / image_uid,
                                        {k for k in ccid["labels"] if not str(k).startswith("_")})
                if kept:
                    write_json_atomic(root / "1" / img_uid / "runlog.json", kept, indent=4)
                tables = [f for k, f in ccid["label_props"].items() if not k.startswith("_") and isinstance(f, str)]
                (root / "1" / img_uid / "labelProps").mkdir(exist_ok=True)
                for f in tables:
                    if (src_root / "1" / image_uid / "labelProps" / f).is_file():
                        shutil.copy2(src_root / "1" / image_uid / "labelProps" / f, root / "1" / img_uid / "labelProps" / f)
                        strip_to_measured(root / "1" / img_uid / "labelProps" / f)
        write_json_atomic(root / "1" / img_uid / "ccid.json", ccid, indent=4)
        images.append({"imageUid": img_uid, "imageName": src.get("name", img_uid),
                       "sourceImageUid": image_uid})
    if results and not measured:
        renamed = {im["sourceImageUid"]: im["imageUid"] for im in images}
        for im in images:
            _rename_part_of(root / "1" / im["imageUid"] / "labelProps", renamed)
    if gates and (src_root / "settings" / _BOARDS).is_file():
        with open(src_root / "settings" / _BOARDS, encoding="utf-8") as fh:
            boards = json.load(fh)
        renamed = {im["sourceImageUid"]: im["imageUid"] for im in images}
        (root / "settings").mkdir(parents=True, exist_ok=True)
        write_json_atomic(root / "settings" / _BOARDS, _rename_image_uids(boards, renamed), indent=2)
    (root / "1" / set_uid).mkdir(parents=True)
    write_json_atomic(root / "1" / set_uid / "ccid.json",
                      {"uid": set_uid, "class": "CciaSet", "name": "images",
                       "image_uids": [im["imageUid"] for im in images], "meta": {}}, indent=4)
    source = {"projectUid": source_project, "imageUids": list(image_uids)}
    write_json_atomic(root / "project.json",
                      {"uid": proj_uid, "name": name, "set_uids": [set_uid], "owners": ["default"],
                       "meta": {"agentEvalSource": source}}, indent=4)
    carried = copy_knowledge(src_root, root) if knowledge else []
    return {"projectUid": proj_uid, "projectDir": str(root), "setUid": set_uid, "images": images,
            "source": source, "knowledge": carried}


def copy_images(info: dict) -> list[dict]:
    """`images` of a run.json, including the one-image shape written before 2026-10-05
    (`imageUid` / `imageName` / `source.imageUid`)."""
    if "images" in info:
        return info["images"]
    return [{"imageUid": info["imageUid"], "imageName": info.get("imageName", info["imageUid"]),
             "sourceImageUid": info["source"]["imageUid"]}]


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--projects-dir", required=True)
    ap.add_argument("--source-project", required=True)
    ap.add_argument("--image", required=True, action="append", help="repeat for each run image")
    ap.add_argument("--name", required=True)
    ap.add_argument("--out", required=True)
    ap.add_argument("--into", help="projects dir the copy lands in (default: --projects-dir)")
    ap.add_argument("--with-results", action="store_true", help="also copy segmentation, cell table and QC")
    ap.add_argument("--attributes", action="store_true", help="keep each image's attributes")
    ap.add_argument("--history", action="append", metavar="FUN",
                    help="with --with-results: show the newest run of this function (repeat)")
    ap.add_argument("--knowledge", action="store_true", help="carry the source's lab-knowledge entries")
    a = ap.parse_args(argv)
    info = build(pathlib.Path(a.projects_dir).expanduser(), a.source_project, a.image, a.name, a.knowledge,
                 pathlib.Path(a.into).expanduser() if a.into else None, a.with_results,
                 attributes=a.attributes, history=a.history)
    write_json_atomic(a.out, info, indent=2)
    print(json.dumps(info))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
