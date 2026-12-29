"""`pixi run leads-gaps` — what Find leads could not test, over every run of every project, grouped.

`-- <project uid> …` looks at those projects only. Reads the runs' ledgers (`<project>/leads/*.jsonl`; the rows are
described in api/src/leads.jl and api/src/leads/gaps.jl) and prints the `gap` rows by what is missing, the kind of
comparison and the measure, those in most projects first. Then the runs that were never asked, and what the engine
crashed on, which is a bug and not a gap. No model, and nothing is written.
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
    """`(groups, crashes)` over `project/run id -> rows`. A group: `missing`, `kind`, `measure`, the `runs` it came in, `times`,
    and each distinct wording. Most projects first, then most runs, then most times."""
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
    return sorted(groups.values(), key=lambda g: (-len(_projects(g["runs"])), -len(g["runs"]), -g["times"], g["missing"], g["kind"], g["measure"])), crashes


def _projects(runs) -> list[str]:
    return sorted({r.split("/")[0] for r in runs})


def report(ledgers: dict[str, list[dict]]) -> str:
    groups, crashes = group(ledgers)
    out = [f"{len(ledgers)} run(s) in {len(_projects(ledgers))} project(s), {len(groups)} kind(s) of gap"]
    for g in groups:
        what = " · ".join(x for x in (g["missing"], g["kind"], g["measure"]) if x)
        out.append(f"\n{what}  [{len(g['runs'])} run(s), {g['times']}x: {', '.join(_projects(g['runs']))}]")
        out += [f"  - {t}" for t in g["texts"]]
    silent = [r for r, rows in ledgers.items() if not any((x.get("row") == "gapsAsked" and not x.get("error"))
                                                           or (x.get("row") == "gap" and x.get("source") == "claude") for x in rows)]
    if silent:
        out.append(f"\n{len(silent)} run(s) were not asked what they could not test (older, stopped or failed), so no gap there means nothing: "
                   + ", ".join(silent))
    if crashes:
        out.append("\nCrashed (a bug, not a gap):")
        out += [f"  - {c['run']}: {c['reason']}" for c in crashes]
    return "\n".join(out)


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("projects", nargs="*", metavar="project", help="project uid (default: every project)")
    ap.add_argument("--projects-dir", type=pathlib.Path, help="default: the one this checkout's Cecelia config names")
    a = ap.parse_args(argv)
    root = a.projects_dir or configured_projects(pathlib.Path(config_dir(_REPO)))
    if not root:
        print("Unknown projects folder: pass --projects-dir", file=sys.stderr)
        return 1
    files = sorted(f for p in a.projects or ["*"] for f in root.expanduser().glob(f"{p}/leads/*.jsonl"))
    without = [p for p in a.projects if not any(f.parts[-3] == p for f in files)]
    if without or not files:
        print(f"No Find leads runs in {', '.join(without) or root}", file=sys.stderr)
    if not files:
        return 1
    print(report({f"{f.parts[-3]}/{f.stem}": list(read_events(f)) for f in files}))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
