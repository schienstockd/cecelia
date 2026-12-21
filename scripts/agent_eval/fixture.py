"""Synthetic time-lapse fixtures for the agent overnight run (docs/todo/AGENT_OVERNIGHT_PLAN.md, P1).

Seeded and deterministic: the same seed writes the same pixels and the same ground truth. Each image is a
2D + t single-channel movie of round cells, each switching between two motility regimes — persistent
migration and arrest — at known frames, so segmentation, tracks and behaviour states all have a designed-in
answer. Output per image: `<name>.ome.tif` (the source the import task converts) and `<name>.gt.json`
(per cell-frame centroid in pixels + state, the scorer's ground truth) plus `<name>.labels.npz` (the
ground-truth label masks, used only to build the "prior work" canary).

This is the canary tier's FIXED-spec entry to the layered generator's `migration_2d` preset
(`synth/`, docs/todo/SYNTHETIC_SCENARIOS_PLAN.md): the same dynamics and look at these exact values, no
drift, no bleaching. A scenario SET of the preset, with ranges, nulls and its key in the vault, is
`scenario.py --preset migration_2d`.

The CLI writes the images to `--out` and their ground truth to a fresh scenario-vault folder
(`state.fixture_key_dir("fixture")`, read-denied to every agent; `--key-dir` picks another), so
`setup.py --fixture DIR` can hand the agent the images without its key. `--key-beside` keeps the key in
`--out`, for inspection only: `setup.py` refuses such a fixture.

    pixi run python scripts/agent_eval/fixture.py --out /tmp/agent-fixture --images 2 --seed 0
"""
from __future__ import annotations

import argparse
import json
import pathlib
import sys
from dataclasses import asdict, dataclass

import numpy as np
from cecelia.effectiveness.state import fixture_key_dir
from cecelia.utils.atomic_io import write_atomic, write_json_atomic

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))    # the synth package beside this file
from synth.dynamics import ARRESTED, MIGRATING, switching_walk  # noqa: E402
from synth.generate import write_ome_tif  # noqa: E402
from synth.morphology import soft_discs  # noqa: E402
from synth.scene2d import poisson_read  # noqa: E402


@dataclass(frozen=True)
class FixtureSpec:
    size: int = 192                 # px, square
    n_frames: int = 40
    n_cells: int = 18
    radius_px: float = 5.0          # 8 µm diameter at 0.8 µm/px
    px_um: float = 0.8
    dt_s: float = 30.0
    speed_migrating_um_min: float = 5.0
    speed_arrested_um_min: float = 0.3
    persistence: float = 0.85       # 1 = straight line; turn noise is (1 - persistence) · π
    background: float = 100.0
    amplitude: float = 900.0
    read_noise: float = 6.0
    min_dwell: int = 8              # frames a regime lasts at least, so an HMM can see it


def simulate(spec: FixtureSpec, seed: int) -> list[dict]:
    """Cell trajectories: one row per (cell, frame) with centroid in pixels and the regime."""
    return switching_walk(spec.size, spec.n_frames, spec.n_cells, spec.radius_px, spec.px_um, spec.dt_s,
                          spec.speed_migrating_um_min, spec.speed_arrested_um_min, spec.persistence,
                          spec.min_dwell, np.random.default_rng(seed))


def render(spec: FixtureSpec, rows: list[dict], seed: int) -> tuple[np.ndarray, np.ndarray]:
    """(image T×Y×X uint16, labels T×Y×X uint16 — label = cell + 1)."""
    rng = np.random.default_rng(seed + 1_000_003)
    image, labels = soft_discs(rows, spec.n_frames, spec.size, spec.radius_px, spec.amplitude, spec.background)
    return poisson_read(image, spec.read_noise, rng), labels


def write_image(out_dir: pathlib.Path, name: str, spec: FixtureSpec, seed: int,
                key_dir: pathlib.Path | None = None) -> dict:
    """The image into `out_dir`; its ground truth (`gt.json`, `labels.npz`) into `key_dir`, default beside it."""
    key_dir = key_dir or out_dir
    rows = simulate(spec, seed)
    image, labels = render(spec, rows, seed)
    tif = out_dir / f"{name}.ome.tif"
    write_ome_tif(tif, image[:, np.newaxis], [spec.px_um, spec.px_um], spec.dt_s, ["cells"])
    with write_atomic(key_dir / f"{name}.labels.npz", "wb") as f:
        np.savez_compressed(f, labels=labels)
    gt = {"name": name, "seed": seed, "spec": asdict(spec), "rows": rows}
    write_json_atomic(key_dir / f"{name}.gt.json", gt)
    return {"name": name, "tif": str(tif), "gt": str(key_dir / f"{name}.gt.json"),
            "labels": str(key_dir / f"{name}.labels.npz")}


def write_fixture(out_dir: str | pathlib.Path, n_images: int = 2, seed: int = 0,
                  spec: FixtureSpec | None = None, key_dir: str | pathlib.Path | None = None) -> dict:
    """`key_dir`: where the ground truth goes, when the images sit where an agent can read them
    (`setup.py` puts it in the scenario vault); the manifest's `gt` / `labels` paths point there."""
    out = pathlib.Path(out_dir)
    out.mkdir(parents=True, exist_ok=True)
    key = pathlib.Path(key_dir) if key_dir else None
    if key:
        key.mkdir(parents=True, exist_ok=True)
    spec = spec or FixtureSpec()
    images = [write_image(out, f"synth{i + 1}", spec, seed * 1000 + i, key) for i in range(n_images)]
    manifest = {"kind": "synthetic", "seed": seed, "spec": asdict(spec), "images": images}
    write_json_atomic(out / "fixture.json", manifest, indent=2)
    return manifest


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--out", required=True)
    ap.add_argument("--images", type=int, default=2)
    ap.add_argument("--seed", type=int, default=0)
    key = ap.add_mutually_exclusive_group()
    key.add_argument("--key-dir", default=None, help="where the ground truth goes (default: a new vault folder)")
    key.add_argument("--key-beside", action="store_true",
                     help="ground truth beside the images, for inspection only: not for an agent run")
    a = ap.parse_args(argv)
    key_dir = a.out if a.key_beside else (a.key_dir or fixture_key_dir("fixture"))
    m = write_fixture(a.out, a.images, a.seed, key_dir=key_dir)
    print(json.dumps({"out": a.out, "key_dir": str(key_dir), "images": [i["name"] for i in m["images"]]}))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
