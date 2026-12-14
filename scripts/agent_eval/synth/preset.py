"""Presets: a TOML file over the layers that holds RANGES, and the draws that turn it into one set's values.

A range is a list of exactly two numbers, `[lo, hi]`: the generator draws a value uniformly in it (an
integer when both ends are integers). Anything else is a fixed value. Vectors that are not ranges have
three or more entries (`voxel_um`, `shape`), or are strings. A table named `per_cell` or `per_channel` is
left as ranges: the layer that uses it draws per cell or per channel.

Two draws, from two seeds (docs/todo/SYNTHETIC_SCENARIOS_PLAN.md, Decision 5):

- the **pattern** (`draw_pattern`): one flag per effect in the preset's `[effects]` table (present, or a
  planted null, with `null_probability` each), the effect sizes, and which group is treated. Drawn once
  per comparison and shared by all its arms.
- the **nuisance values** (`draw_values`): every other range (counts, speeds, optics), drawn from the
  pixel seed, fresh per set.

Each draw is recorded as a row of the drawn-value table: dotted name, value, range, unit, source.
"""
from __future__ import annotations

import copy
import hashlib
import pathlib
import tomllib

import numpy as np

PRESET_DIR = pathlib.Path(__file__).resolve().parent / "presets"

#: Unit by name suffix. A preset key ends in its unit, so every drawn value carries one.
_UNIT_SUFFIXES = (
    ("_um_per_min", "µm/min"), ("_um_per_frame", "µm/frame"), ("_per_frame", "1/frame"),
    ("_um", "µm"), ("_px", "px"), ("_s", "s"), ("_vox", "voxel"), ("_frames", "frame"),
)


def unit_for(name: str) -> str:
    leaf = name.rsplit(".", 1)[-1]
    for suffix, unit in _UNIT_SUFFIXES:
        if leaf.endswith(suffix):
            return unit
    return "1"


def preset_path(name_or_path: str | pathlib.Path) -> pathlib.Path:
    p = pathlib.Path(name_or_path)
    return p if p.suffix == ".toml" else PRESET_DIR / f"{name_or_path}.toml"


def load_preset(name_or_path: str | pathlib.Path, overrides: dict | None = None) -> dict:
    """The preset as a dict, with `overrides` merged in (tests shrink a preset this way)."""
    path = preset_path(name_or_path)
    with open(path, "rb") as f:
        preset = tomllib.load(f)
    preset["_digest"] = hashlib.sha256(path.read_bytes()).hexdigest()
    return merge(preset, overrides or {})


def merge(base: dict, over: dict) -> dict:
    out = copy.deepcopy(base)
    for k, v in over.items():
        out[k] = merge(out[k], v) if isinstance(v, dict) and isinstance(out.get(k), dict) else copy.deepcopy(v)
    return out


def is_range(v) -> bool:
    return (isinstance(v, list) and len(v) == 2 and all(isinstance(x, (int, float)) for x in v)
            and not any(isinstance(x, bool) for x in v))


def _draw_one(v, rng: np.random.Generator):
    lo, hi = v
    if isinstance(lo, int) and isinstance(hi, int):
        return int(rng.integers(lo, hi + 1))
    return float(rng.uniform(lo, hi))


def resolve(tree: dict, rng: np.random.Generator, source: str, prefix: str = "",
            rows: list | None = None) -> tuple[dict, list]:
    """`tree` with every range drawn, plus one drawn-value row per range (sorted keys: same seed, same
    values, whatever order the TOML lists them in)."""
    rows = [] if rows is None else rows
    out = {}
    for k in sorted(tree):
        v, name = tree[k], f"{prefix}{k}"
        if k in ("per_cell", "per_channel"):     # ranges drawn per cell / channel by the layer using them
            out[k] = copy.deepcopy(v)
        elif isinstance(v, dict):
            out[k], _ = resolve(v, rng, source, f"{name}.", rows)
        elif is_range(v):
            out[k] = _draw_one(v, rng)
            rows.append({"name": name, "value": out[k], "range": list(v), "unit": unit_for(name),
                         "source": source})
        else:
            out[k] = copy.deepcopy(v)
    return out, rows


def draw_pattern(preset: dict, seed: int, null_probability: float | None = None) -> dict:
    """The comparison's shared draw: flags (True = the effect is planted, False = a planted null), the
    effect sizes, and which group (0-based) carries a group effect."""
    rng = np.random.default_rng(seed)
    p = preset["set"].get("null_probability", 0.3) if null_probability is None else null_probability
    effects = preset.get("effects", {})
    flags = {name: bool(rng.random() >= p) for name in sorted(effects)}
    sizes, rows = resolve(effects, rng, "pattern", "effects.")
    treated = int(rng.integers(0, max(1, preset["set"]["groups"])))
    return {"flags": flags, "effects": sizes, "rows": rows, "treated_group": treated,
            "design": {k: preset["set"][k] for k in ("groups", "replicates", "images_per_replicate")},
            "null_probability": p, "seed": seed}


def draw_values(preset: dict, rng: np.random.Generator) -> tuple[dict, list]:
    """Every range outside `[effects]`, drawn for one set."""
    body = {k: v for k, v in preset.items() if k not in ("effects", "_digest") and isinstance(v, dict)}
    return resolve(body, rng, "pixel")
