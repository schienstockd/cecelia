"""A synthetic-tier agent run's record on the Blackboard (docs/todo/SYNTHETIC_SCENARIOS_PLAN.md P5): the
`agent-eval-run` twin of `run_record.py`, which posts app-tier runs only (it needs their copy ↔ source map).

One entry on the run's own project, in the run's isolated dev dir, so the app serving it must run on that
dev dir (`compare.py` prints the command, on a port slot of its own). The entry is the run's `record.md`
plus, for an arm of a scenario comparison, its deferred scores (`scored.json`). Such an arm posts only
once it is scored, and it is scored only after the last arm's verdict (Decision 4): a deferred run with
no `scored.json` is refused, so nothing about the planted answer reaches a Blackboard another arm could
read before then.

    pixi run python scripts/agent_eval/synth_record.py ROOT [--api-url URL] [--dry-run DIR]

Writing the record again revises the entry the first write made (its id is kept in `record.json`).
"""
from __future__ import annotations

import argparse
import json
import pathlib
import sys

HERE = pathlib.Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))

import run_record  # noqa: E402 — the one Blackboard writer for run records (`save_entry`)
from cecelia.utils.atomic_io import write_atomic, write_json_atomic  # noqa: E402
from cecelia.utils.loopback import default_base_url  # noqa: E402


class NotScoredYet(RuntimeError):
    """A deferred arm whose scores are not in: posting it now would be posting before the last verdict."""


def _f(v) -> str:
    return "—" if v is None else f"{v:.3f}" if isinstance(v, float) else str(v)


def render_scores(scored: dict) -> list[str]:
    h = scored.get("headline") or {}
    lines = ["## Scores", "", "Scored after the comparison's last verdict, against the set's key.", "",
             "| | |", "|---|---|",
             f"| Images scored | {_f(h.get('images_scored'))} |",
             f"| Segmentation recall / F1 | {_f(h.get('seg_recall'))} / {_f(h.get('seg_f1'))} |",
             f"| Link recall / precision | {_f(h.get('link_recall'))} / {_f(h.get('link_precision'))} |",
             f"| State accuracy | {_f(h.get('state_accuracy'))} |", ""]
    effects = (scored.get("conclusions") or {}).get("effects") or {}
    if effects:
        lines += ["| Effect | Planted | Expected | Stated | Outcome | n |", "|---|---|---|---|---|---|"]
        for name, e in effects.items():
            n = f"{e.get('n')} {e.get('nUnit') or ''}".strip() if e.get("n") is not None else "—"
            lines.append(f"| {name} | {'yes' if e.get('planted') else 'null'} | {e.get('expected') or '—'} | "
                         f"{e.get('stated') or '—'} | {e.get('outcome')} | {n} |")
        lines.append("")
    return lines


def render(rec: dict, scored: dict | None, record_md: str) -> str:
    body = record_md.split("\n", 1)[1].lstrip("\n") if record_md.startswith("# ") else record_md
    return "\n".join([body.rstrip(), "", *(render_scores(scored) if scored else [])]).rstrip() + "\n"


def title_of(rec: dict) -> str:
    return (f"Agent run (synthetic tier, {rec.get('brief', '?')} brief) {rec.get('startedAt', '')}".strip()
            + (" · stopped by usage limit" if rec.get("rateLimited") else
               " · stopped by an API error" if rec.get("apiError") else ""))


def write(root: pathlib.Path, api: str | None, dry_run: pathlib.Path | None = None) -> dict:
    run = json.loads((root / "run.json").read_text(encoding="utf-8"))
    rec = json.loads((root / "record.json").read_text(encoding="utf-8"))
    scored_path = root / "scored.json"
    scored = json.loads(scored_path.read_text(encoding="utf-8")) if scored_path.is_file() else None
    if rec.get("deferred") and scored is None and not (rec.get("rateLimited") or rec.get("apiError")):
        raise NotScoredYet(f"{root} is a deferred arm with no scored.json: score the comparison first")
    title, content = title_of(rec), render(rec, scored, (root / "record.md").read_text(encoding="utf-8"))
    out = {"title": title, "scored": scored is not None}
    if dry_run:
        dry_run.mkdir(parents=True, exist_ok=True)
        with write_atomic(dry_run / "entry.md") as f:
            f.write(f"# {title}\n\n{content}")
        return {**out, "dryRun": str(dry_run)}
    images = [{"sourceImageUid": im["uid"], "imageUid": im["uid"]} for im in run["images"]]
    # the marker the Blackboard's "agent runs" filter reads; a synthetic run has no copy: its own project
    agent_run = {"copyProjectUid": run["projectUid"], "copyProjectName": "agent-eval",
                 "startedAt": rec.get("startedAt", ""), "run": root.name, "tier": "synthetic",
                 "brief": rec.get("brief"), "images": images, "sectionIds": [], "codeSha": rec.get("sha"),
                 **({"rateLimited": rec["rateLimited"]} if rec.get("rateLimited") else {})}
    prior = (rec.get("blackboard") or {}).get("entryId")
    saved = run_record.save_entry(api, run["projectUid"], prior,
                                  {"title": title, "content": content, "attachments": [], "agentRun": agent_run})
    write_json_atomic(root / "record.json", {**rec, "blackboard": {**out, **saved}}, indent=2, default=float)
    return {**out, **saved, "projectUid": run["projectUid"]}


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("root", help="an agent-eval-run root (run.json, record.json, record.md)")
    ap.add_argument("--api-url", default=default_base_url(),
                    help="the app serving the run's own dev dir (never your working one)")
    ap.add_argument("--dry-run", default=None, help="write entry.md here; post nothing")
    a = ap.parse_args(argv)
    try:
        out = write(pathlib.Path(a.root).expanduser().resolve(), a.api_url,
                    pathlib.Path(a.dry_run).expanduser() if a.dry_run else None)
    except NotScoredYet as e:
        print(str(e), file=sys.stderr)
        return 2
    print(json.dumps(out))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
