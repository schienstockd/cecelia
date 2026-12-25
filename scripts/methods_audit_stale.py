#!/usr/bin/env python3
"""Which methods audits are stale: an input they read has changed since they were written.
`docs/todo/METHODS_CODE_AUDIT_PLAN.md` → Decision 1.

    python scripts/methods_audit_stale.py              # every audit entry; prints the stale ones
    python scripts/methods_audit_stale.py --hash REF…  # block lines for these inputs, as an entry records them

An audit entry (`docs/validation/runs/*-methods-audit-*.md`) carries one fenced block tagged
`methods-audit`: a `task: <fun_name>` line, then one line per input it read, `<hash>  <ref>`:

- `path.py:name` — a top-level function, a method (`Cls.m`) or a module constant (`NAME = …`),
  spanned by `mutate_changed.py_spans`;
- `path.jl:name` — a top-level Julia definition, every line `mutate_changed.jl_owners` puts under it
  (so a docstring sitting above the NEXT definition counts as this one's: an edit there reads as a
  change here);
- `path.json#field` — a task-spec field: a top-level key (`methodsText`, `purpose`, `citations`) or
  `params.<attr>` — that attribute (`label`, `default`, …) of every param, nested ones included;
- `path.toml#a.b` — a TOML value by dotted key: `pixi.toml#pypi-dependencies.coastal` is the pinned
  revision of a callee that lives in another repo, whose functions this script cannot span.

A function's hash ignores blank and comment-only lines, so editing a whole-line comment does not make
an audit stale; any other edit to it does (a trailing comment or a docstring too: a false stale, safe), and an edit elsewhere in the same file does not. A ref that no
longer resolves is reported as gone. Exit 0 always: the report is advisory (Decision 1), the agent
part of an audit is re-run by a session (Decision 2).
"""
from __future__ import annotations

import argparse
import hashlib
import importlib.util
import json
import re
import sys
import tomllib
from pathlib import Path

_HERE = Path(__file__).resolve().parent
_spec = importlib.util.spec_from_file_location("mutate_changed", _HERE / "mutate_changed.py")
mc = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(mc)

ENTRIES_GLOB = "docs/validation/runs/*-methods-audit-*.md"
_BLOCK = re.compile(r"^```methods-audit[ \t]*\n(.*?)^```", re.M | re.S)
_LINE = re.compile(r"^([0-9a-f]{12})\s+(\S+)\s*$")
HASH_LEN = 12


def _digest(text: str) -> str:
    return hashlib.sha256(text.encode("utf-8")).hexdigest()[:HASH_LEN]


def _code_text(lines: list[str], comment: str) -> str:
    """The lines that carry code: blank and comment-only lines dropped, trailing space stripped."""
    keep = [ln.rstrip() for ln in lines if ln.strip() and not ln.strip().startswith(comment)]
    return "\n".join(keep)


def _spec_field(spec: dict, field: str):
    """A top-level key, or `params.<attr>` collected from every param (nested groups too) by key path."""
    if not field.startswith("params."):
        return spec.get(field)
    attr = field.split(".", 1)[1]
    out = {}

    def walk(params, prefix):
        for p in params or []:
            if not isinstance(p, dict):
                continue
            key = prefix + str(p.get("key", ""))
            if attr in p:
                out[key] = p[attr]
            walk(p.get("params"), key + ".")
    walk(spec.get("params"), "")
    return out


def ref_file(ref: str) -> str:
    """The repo path a ref reads: `path#field` or `path:name`."""
    return ref.split("#", 1)[0] if "#" in ref else ref.rpartition(":")[0]


def input_hash(root: Path, ref: str) -> str | None:
    """The hash of one input as it is now under `root`; None when it no longer resolves."""
    rel = ref_file(ref)
    path = root / rel
    if not rel or not path.is_file():
        return None
    if "#" in ref:
        field = ref.split("#", 1)[1]
        text = path.read_text(encoding="utf-8")
        if path.suffix == ".toml":
            value = tomllib.loads(text)
            for key in field.split("."):
                value = value.get(key) if isinstance(value, dict) else None
        else:
            value = _spec_field(json.loads(text), field)
        return None if value is None else _digest(json.dumps(value, sort_keys=True, ensure_ascii=False))
    name = ref.rpartition(":")[2]
    lines = path.read_text(encoding="utf-8").splitlines()
    if path.suffix == ".py":
        span = mc.py_spans(path).get(name)
        if span is None:
            return None
        _, start, _, end = span
        return _digest(_code_text(lines[start - 1:end], "#"))
    if path.suffix == ".jl":
        owner, _ = mc.jl_owners(path)
        mine = [lines[i - 1] for i in sorted(owner) if owner[i] == name]
        return _digest(_code_text(mine, "#")) if mine else None
    return None


def read_entry(path: Path) -> tuple[str, list[tuple[str, str]]]:
    """An entry's `(task, [(hash, ref)])` from its `methods-audit` block; empty when it has none."""
    m = _BLOCK.search(path.read_text(encoding="utf-8"))
    if not m:
        return "", []
    task, rows = "", []
    for ln in m.group(1).splitlines():
        if ln.startswith("task:"):
            task = ln.split(":", 1)[1].strip()
        elif (row := _LINE.match(ln.strip())):
            rows.append((row.group(1), row.group(2)))
    return task, rows


def stale_audits(root: Path) -> list[dict]:
    """One row per audit entry with a changed or gone input: `{entry, task, changed, gone}`. An entry
    with no hashed inputs is reported too — "no audit file without its hashes" (the plan's kill rule)."""
    out = []
    for entry in sorted(root.glob(ENTRIES_GLOB)):
        task, rows = read_entry(entry)
        changed, gone = [], []
        for h, ref in rows:
            now = input_hash(root, ref)
            if now is None:
                gone.append(ref)
            elif now != h:
                changed.append(ref)
        if changed or gone or not rows:
            out.append({"entry": entry.relative_to(root).as_posix(), "task": task,
                        "changed": changed, "gone": gone, "unhashed": not rows})
    return out


def report(rows: list[dict], checked: int) -> str:
    if not rows:
        return f"methods audits: {checked} checked, none stale"
    out = [f"methods audits: {len(rows)} of {checked} stale — re-run C1/C2 (METHODS_CODE_AUDIT_PLAN.md)"]
    for r in rows:
        out.append(f"- {r['task'] or '?'} ({r['entry']})" + (": no methods-audit block" if r["unhashed"] else ""))
        out += [f"    changed: {ref}" for ref in r["changed"]]
        out += [f"    gone: {ref}" for ref in r["gone"]]
    return "\n".join(out)


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n", 1)[0])
    ap.add_argument("--hash", nargs="+", metavar="REF", help="print block lines for these inputs")
    ap.add_argument("--root", type=Path, default=mc.ROOT, help=argparse.SUPPRESS)
    a = ap.parse_args(argv)
    if a.hash:
        for ref in a.hash:
            h = input_hash(a.root, ref)
            print(f"{h}  {ref}" if h else f"# does not resolve: {ref}")
        return 0
    rows = stale_audits(a.root)
    print(report(rows, len(list(a.root.glob(ENTRIES_GLOB)))))
    return 0


if __name__ == "__main__":
    sys.exit(main())
