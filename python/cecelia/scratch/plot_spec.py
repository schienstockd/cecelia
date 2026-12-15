"""The kernel's side of the agent's Plot spec (`<name>.plot.json`, docs/todo/SCRATCH_VIEWS_PLAN.md → S2).

`save_plot` checks a spec against the ONE whitelist the canvas draws from
(`frontend/src/plots/scratchPlotSpec.json`) and writes it into the session's scratch folder, so the
agent hears a refusal in its own call instead of the user seeing "Plot spec refused" on the canvas.
`validate` mirrors `validateScratchPlot` (frontend/src/plots/scratchPlot.ts) reason for reason; the
shared cases in `scratchPlotSpec.cases.json` hold the two together.
"""

import json
import math
from functools import lru_cache
from pathlib import Path

from cecelia.utils.atomic_io import write_json_atomic

PLOTS_DIR = Path(__file__).resolve().parents[3] / "frontend" / "src" / "plots"
REGISTRY_PATH = PLOTS_DIR / "scratchPlotSpec.json"
SUFFIX = ".plot.json"


@lru_cache(maxsize=1)
def registry() -> dict:
    with open(REGISTRY_PATH, encoding="utf-8") as f:
        return json.load(f)


def _is_scalar(v) -> bool:
    return v is None or isinstance(v, (str, bool, int, float))


def _is_number(v) -> bool:
    return isinstance(v, (int, float)) and not isinstance(v, bool)


def _is_value(v) -> bool:
    return _is_scalar(v) or (isinstance(v, list) and all(_is_scalar(x) for x in v))


def _check_keys(where: str, obj: dict, allowed, errs: list) -> None:
    for k, v in obj.items():
        if k not in allowed:
            errs.append(f'{where}: "{k}" is not an allowed option')
        elif not _is_value(v):
            errs.append(f"{where}.{k}: must be a number, text, true/false or a list of them")


def validate(spec) -> list:
    """Every reason the spec is refused, in the order found; empty = the canvas will draw it."""
    reg = registry()
    errs: list = []
    if not isinstance(spec, dict):
        return ["the spec must be a JSON object"]
    top, scales = set(reg["topKeys"]), reg["scales"]
    errs += [f'"{k}" is not an allowed top-level key' for k in spec if k not in top]
    if "version" in spec and (not _is_number(spec["version"]) or spec["version"] != reg["version"]):
        errs.append(f"version {spec['version']} is not supported (this is version {reg['version']})")
    errs += [f"{k}: must be text" for k in ("title", "subtitle", "caption")
             if k in spec and not isinstance(spec[k], str)]
    if "grid" in spec and not isinstance(spec["grid"], bool):
        errs.append("grid: must be true/false")
    errs += [f"{k}: must be a number" for k in ("marginLeft", "marginRight", "marginTop", "marginBottom", "aspectRatio")
             if k in spec and not _is_number(spec[k])]

    data = spec.get("data")
    if not isinstance(data, list):
        errs.append("data: must be a list of rows ({column: value})")
    else:
        cap = reg["maxRows"]
        if len(data) > cap:
            errs.append(f"data: {len(data)} rows is over the {cap} cap; bin it (binX, hexbin, density) or save a PNG")
        bad = next((i for i, r in enumerate(data)
                    if not isinstance(r, dict) or not all(_is_scalar(v) for v in r.values())), None)
        if bad is not None:
            errs.append(f"data[{bad}]: a row must map column names to numbers, text, true/false or null")

    for s in scales:
        if s not in spec:
            continue
        if not isinstance(spec[s], dict):
            errs.append(f"{s}: must be an object of scale options")
            continue
        _check_keys(s, spec[s], set(reg["scaleKeys"]), errs)

    marks = spec.get("marks")
    if not isinstance(marks, list) or not marks:
        errs.append("marks: must be a non-empty list")
        return errs
    mark_keys, transforms = set(reg["markKeys"]), reg["transforms"]
    for i, m in enumerate(marks):
        at = f"marks[{i}]"
        if not isinstance(m, dict):
            errs.append(f"{at}: must be an object")
            continue
        errs += [f'{at}: "{k}" is not allowed' for k in m if k not in ("mark", "options", "transform")]
        if not isinstance(m.get("mark"), str) or m["mark"] not in reg["marks"]:
            errs.append(f'{at}.mark: "{_js(m.get("mark"))}" is not an allowed mark')
        if "options" in m:
            if not isinstance(m["options"], dict):
                errs.append(f"{at}.options: must be an object")
            else:
                _check_keys(f"{at}.options", m["options"], mark_keys, errs)
        if "transform" not in m:
            continue
        t = m["transform"]
        if not isinstance(t, dict):
            errs.append(f"{at}.transform: must be an object")
            continue
        errs += [f'{at}.transform: "{k}" is not allowed' for k in t if k not in ("name", "outputs", "options")]
        kind = transforms.get(t.get("name")) if isinstance(t.get("name"), str) else None
        if not kind:
            errs.append(f'{at}.transform.name: "{_js(t.get("name"))}" is not an allowed transform')
            continue
        if kind == "outputs":
            outs = t.get("outputs")
            if not isinstance(outs, dict) or not outs:
                errs.append(f'{at}.transform.outputs: {t["name"]} needs outputs, e.g. {{"y": "count"}}')
            else:
                for ch, red in outs.items():
                    if ch not in mark_keys:
                        errs.append(f'{at}.transform.outputs: "{ch}" is not a channel')
                    if not isinstance(red, str) or red not in reg["reducers"]:
                        errs.append(f'{at}.transform.outputs.{ch}: "{_js(red)}" is not an allowed reducer')
        elif "outputs" in t:
            errs.append(f"{at}.transform: {t['name']} takes no outputs")
        if "options" in t:
            if not isinstance(t["options"], dict):
                errs.append(f"{at}.transform.options: must be an object")
            else:
                _check_keys(f"{at}.transform.options", t["options"], set(reg["transformKeys"]), errs)
    return errs


def _js(v) -> str:
    """`String(v)` as the TS checker prints it, so both name a bad value alike."""
    return "undefined" if v is None else ("true" if v is True else "false" if v is False else str(v))


# the largest integer a browser's JSON.parse reads exactly (2**53 - 1)
MAX_SAFE_INT = 2 ** 53 - 1


def _plain(v):
    """A JSON-safe Python value: numpy scalars unwrapped, NaN/inf/NaT/NA as null (JSON has no NaN).
    A list or array cell stays a list, so `validate` refuses the row rather than drawing its text."""
    if isinstance(v, (list, tuple, set, frozenset)) or getattr(v, "ndim", 0) > 0:
        return [_plain(x) for x in v]
    if isinstance(v, dict):
        return {str(k): _plain(x) for k, x in v.items()}
    if hasattr(v, "item") and not isinstance(v, (list, dict, str)):
        try:
            v = v.item()
        except (ValueError, TypeError):
            pass
    if isinstance(v, float) and not math.isfinite(v):
        return None
    if v is not None and not isinstance(v, (str, bool, int, float)):
        try:
            import pandas as pd
            if pd.isna(v):
                return None
        except (ImportError, TypeError, ValueError):
            pass
        return str(v)
    return v


def rows(data) -> list:
    """`data` as the spec's rows: a DataFrame (its columns), a list of dicts, or None (empty)."""
    if data is None:
        return []
    if hasattr(data, "to_dict") and hasattr(data, "columns"):
        data = data.to_dict(orient="records")
    return [{str(k): _plain(v) for k, v in r.items()} if isinstance(r, dict) else r for r in data]


def _unsafe_ints(v, where="spec"):
    """(path, n) for every integer past 2^53 anywhere in the spec: JSON.parse would round it."""
    if isinstance(v, int) and not isinstance(v, bool) and abs(v) > MAX_SAFE_INT:
        yield where, v
    elif isinstance(v, dict):
        for k, x in v.items():
            yield from _unsafe_ints(x, f"{where}.{k}")
    elif isinstance(v, list):
        for i, x in enumerate(v):
            yield from _unsafe_ints(x, f"{where}[{i}]")


def save_plot(spec: dict, data=None, name: str = "plot", *, scratch_dir) -> Path:
    """Check `spec` (its `data` replaced by `data` when given) and write `<scratch_dir>/<name>.plot.json`.
    Raises ValueError listing every reason the canvas would refuse it. Returns the path written:
    show it with add_to_workbench {"plot": "scratch", "file": <path>}."""
    spec = dict(spec)
    if data is not None or "data" in spec:
        spec["data"] = rows(data if data is not None else spec.get("data"))
    errs = validate(spec)
    errs += [f"{where}: {n} is beyond what the browser reads exactly (2^53); pass it as text"
             for where, n in _unsafe_ints(spec)]
    if errs:
        raise ValueError("plot spec refused:\n- " + "\n- ".join(errs))
    stem = name[: -len(SUFFIX)] if name.endswith(SUFFIX) else name
    if not stem or Path(stem).name != stem:
        raise ValueError(f"name {name!r}: a file name inside scratch, without folders")
    out = Path(scratch_dir) / f"{stem}{SUFFIX}"
    size = len(json.dumps(spec, allow_nan=False).encode("utf-8"))
    cap = registry()["maxSpecBytes"]
    if size > cap:
        raise ValueError(f"plot spec refused: {size} bytes is over the {cap} cap; bin the data or save a PNG")
    write_json_atomic(out, spec, allow_nan=False)
    return out
