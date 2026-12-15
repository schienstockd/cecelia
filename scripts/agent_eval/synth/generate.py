"""Generate a scenario SET: groups × replicates × images from one preset, the images where an arm can see
them and the answer key in the vault (docs/todo/SYNTHETIC_SCENARIOS_PLAN.md, Decisions 3–5).

Two inputs (Decision 5): the null **pattern** (drawn fresh, or reused from an earlier set with
`pattern_from=<set id>` so every arm of a comparison shares it) and the **pixel seed** (fresh per set).
Neither is written anywhere but the vault, and nothing about them is printed.

Public, in `out_dir`: `<img>.ome.tif` per image, `set.json` (set id, design: images, groups, replicates)
and `fixture.json` (the same layout `fixture.py` writes, so `setup.py --fixture DIR` imports the set).
Names are neutral: `img01…`, groups `G1…`, a random set id.

Vault, in `<vault>/<set id>/` (`scenario_vault_dir()`): `key.json` (the set: generator version, preset
digest, seeds, null pattern, drawn values, design, image checksums, units) and per image
`<img>.key.json` (cells, tracks, contacts, drift, bleaching; the file's sha256 and the pixels' sha256,
which stays the same across rewrites while the OME UUID does not) and `<img>.labels.npz` (labels and nuclei,
with the voxel size and frame interval inside). Never a TIFF or zarr in the vault: `segment.importLabels`
reads any TIFF or zarr path an agent names.

A set whose key disagrees with its own pixels (checks.py) is not written.
"""
from __future__ import annotations

import hashlib
import json
import pathlib
import secrets
import shutil

import numpy as np
import tifffile

from cecelia.effectiveness.state import scenario_vault_dir
from cecelia.utils.atomic_io import write_atomic, write_json_atomic

from . import GENERATOR_VERSION, KEY_SCHEMA_VERSION, checks, render3d, scene2d
from .preset import draw_pattern, draw_values, load_preset
from .scene3d import _Builder

UNITS = {
    "*_um": "µm (image coordinates: drift included; z, y, x)", "t": "frame index, 0-based",
    "first / last / first_frame / last_frame": "frame index, 0-based, inclusive", "frames": "frames",
    "frame_interval_s": "s", "duration_s": "s", "voxel_size_um": "µm per voxel (z, y, x) or (y, x) in 2D",
    "expression": "biological level before bleed, relative to the population's base level",
    "snr": "mean true signal over one pixel's noise sd", "drift_um": "µm per frame, cumulative from frame 0",
    "bleach": "intensity multiplier per frame", "radii_um": "µm (z, y, x) or (y, x) in 2D",
}


class KeyDisagrees(RuntimeError):
    """The generator painted something its key does not say (an acceptance check failed)."""


def _sha256(path: pathlib.Path) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def group_names(n: int) -> list[str]:
    """A set's neutral group names, `G1`…`Gn`: what the images' `group` attribute says and the briefs list."""
    return [f"G{g + 1}" for g in range(n)]


def load_pattern(set_id: str, vault: pathlib.Path | None = None) -> dict:
    """An earlier set's null pattern, to generate another arm's set on the same draw."""
    with open((vault or scenario_vault_dir()) / set_id / "key.json", encoding="utf-8") as f:
        return json.load(f)["pattern"]


def write_ome_tif(path: pathlib.Path, image: np.ndarray, voxel_um, dt_s: float, channels: list[str]) -> None:
    md = {"Channel": {"Name": channels}, "TimeIncrement": dt_s, "TimeIncrementUnit": "s",
          "PhysicalSizeY": voxel_um[-2], "PhysicalSizeYUnit": "µm",
          "PhysicalSizeX": voxel_um[-1], "PhysicalSizeXUnit": "µm"}
    if image.ndim == 5:
        md.update(axes="TCZYX", PhysicalSizeZ=voxel_um[0], PhysicalSizeZUnit="µm")
    else:
        md.update(axes="TCYX")
    tifffile.imwrite(path, image, photometric="minisblack", ome=True, metadata=md)


def _image(preset: dict, values: dict, pattern: dict, treated: bool, seed: int) -> tuple[dict, list, float]:
    """(result, voxel_size_um, frame interval) for one image."""
    if preset["dims"] == 2:
        g = values["grid"]
        res = scene2d.generate(values, pattern, treated, seed)
        return res, [g["px_um"], g["px_um"]], float(g["frame_interval_s"])
    b = _Builder(values, pattern, treated, np.random.default_rng([seed, 0])).build()
    res = render3d.render(b, np.random.default_rng([seed, 1]))
    return res, [float(x) for x in b.voxel], b.dt


def violations(res: dict, voxel_um) -> dict:
    """checks.all_violations on one image's result (2D movies as Z = 1)."""
    labels = res["labels"] if res["labels"].ndim == 4 else res["labels"][:, None]
    nuclei = None if res["nuclei"] is None else res["nuclei"]
    vox = list(voxel_um) if len(voxel_um) == 3 else [1.0, *voxel_um]
    tracks = [{**r, "z_um": r.get("z_um", 0.0)} for r in res["tracks"]]
    return checks.all_violations(labels, nuclei, {"contacts": res["contacts"], "planted_contacts":
                                                  res["planted_contacts"], "tracks": tracks,
                                                  "voxel_size_um": vox})


def _write_image(res: dict, voxel, dt: float, channels: list[str], tif: pathlib.Path, vdir: pathlib.Path,
                 ident: dict) -> dict:
    """Check one image's key against its pixels, then write the image (public) and its key (vault)."""
    bad = {k: v for k, v in violations(res, voxel).items() if v}
    if bad:
        raise KeyDisagrees(f"{ident['name']}: " + "; ".join(f"{k}: {len(v)} (first {v[0]})" for k, v in bad.items()))
    name = ident["name"]
    write_ome_tif(tif, res["image"], voxel, dt, channels)
    arrays = {"labels": res["labels"], "voxel_size_um": np.asarray(voxel), "frame_interval_s": np.float64(dt),
              "axes": np.str_("TZYX" if res["labels"].ndim == 4 else "TYX")}
    if res["nuclei"] is not None:
        arrays["nuclei"] = res["nuclei"]
    with write_atomic(vdir / f"{name}.labels.npz", "wb") as f:
        np.savez_compressed(f, **arrays)
    sha = _sha256(tif)
    write_json_atomic(vdir / f"{name}.key.json", {
        "schema_version": KEY_SCHEMA_VERSION, **ident, "units": UNITS, "shape": list(res["image"].shape),
        "axes": "TCZYX" if res["image"].ndim == 5 else "TCYX", "voxel_size_um": voxel,
        "frame_interval_s": dt, "channels": channels, "labels_file": f"{name}.labels.npz",
        "image_sha256": sha,
        "pixels_sha256": hashlib.sha256(np.ascontiguousarray(res["image"]).tobytes()).hexdigest(),
        **{k: res[k] for k in ("cells", "tracks", "contacts", "planted_contacts", "drift_um", "bleach")}})
    return {**ident, "tif": str(tif), "sha256": sha}


def generate_set(preset_name: str, out_dir, *, pixel_seed: int | None = None, pattern_seed: int | None = None,
                 pattern_from: str | None = None, vault=None, overrides: dict | None = None,
                 groups: int | None = None, replicates: int | None = None,
                 images_per_replicate: int | None = None) -> dict:
    """Write one set. Returns the PUBLIC manifest (no seeds, no pattern, no drawn values)."""
    preset = load_preset(preset_name, overrides)
    vault = pathlib.Path(vault) if vault else scenario_vault_dir()
    design = {k: v if v is not None else preset["set"][k] for k, v in
              (("groups", groups), ("replicates", replicates), ("images_per_replicate", images_per_replicate))}
    pixel_seed = secrets.randbits(63) if pixel_seed is None else pixel_seed
    if pattern_from:
        pattern = load_pattern(pattern_from, vault)
        if pattern.get("design") != design:                 # same groups × replicates × images per arm
            raise ValueError(f"set {pattern_from} was drawn for {pattern.get('design')}, this one is {design}: "
                             "every arm of a comparison shares the design")
    else:
        pattern = draw_pattern({**preset, "set": {**preset["set"], **design}},
                               secrets.randbits(63) if pattern_seed is None else pattern_seed)
    rng = np.random.default_rng(pixel_seed)
    values, rows = draw_values(preset, rng)
    set_id = "s" + secrets.token_hex(4)
    out, vdir = pathlib.Path(out_dir), vault / set_id
    out.mkdir(parents=True, exist_ok=True)
    vdir.mkdir(parents=True, exist_ok=False)
    groups = group_names(design["groups"])
    channels = values["grid"]["channels"]

    entries, n, written = [], 0, []
    try:
        for g in range(design["groups"]):
            for r in range(design["replicates"]):
                for _ in range(design["images_per_replicate"]):
                    n += 1
                    name, seed = f"img{n:02d}", int(rng.integers(2 ** 63))
                    res, voxel, dt = _image(preset, values, pattern, g == pattern["treated_group"], seed)
                    written.append(out / f"{name}.ome.tif")
                    entries.append(_write_image(res, voxel, dt, channels, written[-1], vdir,
                                                {"name": name, "group": groups[g], "replicate": r + 1,
                                                 "seed": seed}))
    except BaseException:              # a set whose key disagrees with its pixels leaves nothing behind
        shutil.rmtree(vdir, ignore_errors=True)
        for tif in written:
            tif.unlink(missing_ok=True)
        raise

    write_json_atomic(vdir / "key.json", {
        "schema_version": KEY_SCHEMA_VERSION, "generator_version": GENERATOR_VERSION, "set_id": set_id,
        "preset": {"name": preset["name"], "recipe": preset["recipe"], "sha256": preset["_digest"],
                   "overrides": overrides or {}},
        "pixel_seed": pixel_seed, "pattern": pattern,
        "null_pattern": {k: not v for k, v in pattern["flags"].items()},
        "treated_group": groups[pattern["treated_group"]],
        "drawn": pattern["rows"] + rows, "budget": preset.get("budget", {}), "design": design,
        "images": [{**e, "tif": pathlib.Path(e["tif"]).name, "key": f"{e['name']}.key.json",
                    "labels": f"{e['name']}.labels.npz"} for e in entries],
        "units": UNITS}, indent=1)

    public_images = [{"name": e["name"], "tif": e["tif"],
                      "attributes": {"group": e["group"], "replicate": str(e["replicate"])}} for e in entries]
    manifest = {"set": set_id, "channels": channels, "design": design, "images": public_images}
    write_json_atomic(out / "set.json", manifest, indent=2)
    write_json_atomic(out / "fixture.json", {"kind": "synthetic", "set": set_id, "images": public_images}, indent=2)
    return manifest
