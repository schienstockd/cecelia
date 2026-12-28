"""`pixi run leads-gaps -- <project uid>` — what Find leads could not test in a project, over every run, grouped.

Reads the runs' ledgers (`<project>/leads/*.jsonl`; the rows are described in api/src/leads.jl and api/src/leads/gaps.jl)
and prints the `gap` rows by what is missing, the kind of comparison and the measure, most frequent first. Then what
the engine crashed on, which is a bug and not a gap. No model, and nothing is written.
"""
from __future__ import annotations

import argparse
import pathlib
import re
import sys

_REPO = pathlib.Path(__file__).resolve().parents[1]

sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness.log import read_events  # noqa: E402
from cecelia.effectiveness.public_text import configured_projects  # noqa: E402
from cecelia.utils.loopback import config_dir  # noqa: E402


def _base(measure: str) -> str:
    """The measure without where it was read, as `_lead_measure_base` (app/src/leads/measures.jl) has it."""
    return re.sub(r"\.mean$", "", re.sub(r"^live\.(?:cell|track)\.", "", measure.strip())).lower()


def group(ledgers: dict[str, list[dict]]) -> tuple[list[dict], list[dict]]:
    """`(groups, crashes)` over `run id -> rows`. A group: `missing`, `kind`, `measure`, the `runs` it came in, `times`,
    and each distinct wording. Most runs first, then most times."""
    groups: dict[tuple, dict] = {}
    crashes: list[dict] = []
    for run, rows in ledgers.items():
        for r in rows:
            if r.get("row") == "refused" and r.get("code") == "engine":
                crashes.append({"run": run, "reason": r.get("reason", "")})
            if r.get("row") != "gap":
                continue
            measure = _base(r.get("measure", ""))
            g = groups.setdefault((r["missing"], r["kind"], measure),
                                  {"missing": r["missing"], "kind": r["kind"], "measure": measure, "runs": set(), "times": 0, "texts": []})
            g["runs"].add(run)
            g["times"] += r.get("times", 1)
            text = r["text"] + (f" ({r['lag']})" if r.get("lag") else "")
            if text not in g["texts"]:
                g["texts"].append(text)
    return sorted(groups.values(), key=lambda g: (-len(g["runs"]), -g["times"], g["missing"], g["kind"], g["measure"])), crashes


def report(ledgers: dict[str, list[dict]]) -> str:
    groups, crashes = group(ledgers)
    out = [f"{len(ledgers)} run(s), {len(groups)} kind(s) of gap"]
    for g in groups:
        what = " · ".join(x for x in (g["missing"], g["kind"], g["measure"]) if x)
        out.append(f"\n{what}  [{len(g['runs'])} run(s), {g['times']}x]")
        out += [f"  - {t}" for t in g["texts"]]
    if crashes:
        out.append("\nCrashed (a bug, not a gap):")
        out += [f"  - {c['run']}: {c['reason']}" for c in crashes]
    return "\n".join(out)


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("project", help="project uid")
    ap.add_argument("--projects-dir", type=pathlib.Path, help="default: the one this checkout's Cecelia config names")
    a = ap.parse_args(argv)
    root = a.projects_dir or configured_projects(pathlib.Path(config_dir(_REPO)))
    folder = root.expanduser() / a.project / "leads" if root else None
    files = sorted(folder.glob("*.jsonl")) if folder and folder.is_dir() else []
    if not files:
        print(f"No Find leads runs in {folder or 'an unknown projects folder: pass --projects-dir'}", file=sys.stderr)
        return 1
    print(report({f.stem: list(read_events(f)) for f in files}))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
