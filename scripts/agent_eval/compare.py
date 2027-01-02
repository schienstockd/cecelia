"""One paired comparison of agent arms on a scenario preset (docs/todo/SYNTHETIC_SCENARIOS_PLAN.md P5,
Decision 4). It never starts an agent: auto mode blocks an assistant-side `claude -p`, so it sets the arms
up and prints the exact commands the maintainer runs, then scores and posts every arm once all are done.

    pixi run scenario-compare setup --preset intravital_ln_2p --dir /tmp/cmp-1 [--arm synthetic:vague ...]
                                    [--first-slot 5] [--budget-usd 10] [--model M] [--dry-run]
    pixi run scenario-compare commands --dir /tmp/cmp-1     # print them again
    pixi run scenario-compare score --dir /tmp/cmp-1        # after the LAST arm's verdict
    pixi run scenario-compare post --dir /tmp/cmp-1 [--dry-run]

`setup` gives each arm (`<tier>:<brief>`, tier `synthetic` = `agent-eval-run`, `app` = `run_app.py`; default
one of each of the four, N = 1) its own folder `<dir>/armK` under a neutral name: its own scenario set (fresh
pixels, the null pattern of the first arm's set, Decision 8), its own isolated dev dir and, for an app
arm, its own app instance on its own port slot (never slot 0). The comparison's off-limits set (the
vault, every other arm's folder and the driver's own `<dir>/driver`) goes on each synthetic arm's
`sandbox_settings(root)` through `--off-limits`. The briefs (`set_brief.py`) are written to
`<dir>/driver/briefs/`; their question ids stay mapped to effects in `<dir>/driver/comparison.json`.
`--dry-run` writes nothing: no set, no import, no brief; it prints every command, those two steps
included, so the plan and the spend can be read before anything is made.

`score` refuses until every arm has its record, then scores each through `score_scenario.score_run_root`
(the one run-root scorer) and writes `<dir>/driver/scores.json`. `post` puts every arm's record on its
own project's Blackboard (`synth_record.py` / `run_record.py`), through the instance on that arm's slot.
"""
from __future__ import annotations

import argparse
import contextlib
import json
import os
import pathlib
import shlex
import subprocess
import sys

HERE = pathlib.Path(__file__).resolve().parent
REPO = HERE.parents[1]
sys.path.insert(0, str(HERE))

import set_brief  # noqa: E402
from cecelia.utils.atomic_io import write_atomic, write_json_atomic  # noqa: E402
from cecelia.utils.loopback import slot_port  # noqa: E402

DEFAULT_ARMS = ("synthetic:vague", "synthetic:guided", "app:vague", "app:guided")
PY = "python"   # inside `pixi run`, as the pixi tasks call it


def _runner():
    from run_overnight import sandbox_settings  # noqa: PLC0415 — loads the scorer; setup needs only this
    return sandbox_settings


def _load_preset(name: str) -> dict:
    from synth.preset import load_preset  # noqa: PLC0415 — the generator's package, beside this file
    return load_preset(name)


# ── plan ─────────────────────────────────────────────────────────────────────────────────────────

def plan(preset_name: str, cmp_dir: pathlib.Path, arms: list[str], first_slot: int, budget_usd: float | None,
         model: str | None) -> dict:
    """The comparison as data: every arm's folders, slot, off-limits set and brief. Writes nothing."""
    if first_slot < 1:
        raise SystemExit("--first-slot must be 1 or more: slot 0 is your own Cecelia (8080/5173)")
    cmp_dir = cmp_dir.expanduser().resolve()
    if cmp_dir.is_relative_to(pathlib.Path.home().resolve()):
        raise SystemExit(f"{cmp_dir} is under your home, which every agent sandbox write-denies: use e.g. /tmp")
    preset = _load_preset(preset_name)
    budget = budget_usd if budget_usd is not None else float(preset.get("budget", {}).get("agent_usd", 10.0))
    driver = cmp_dir / "driver"
    out = []
    for k, spec in enumerate(arms, 1):
        tier, _, kind = spec.partition(":")
        if tier not in set_brief.TIERS or kind not in set_brief.KINDS:
            raise SystemExit(f"--arm {spec}: want <{'|'.join(set_brief.TIERS)}>:<{'|'.join(set_brief.KINDS)}>")
        d = cmp_dir / f"arm{k}"
        arm = {"name": d.name, "tier": tier, "brief": kind, "dir": str(d), "images": str(d / "images"),
               "root": str(d / "run"), "brief_file": str(driver / "briefs" / f"{d.name}.md"),
               "slot": first_slot + k - 1}
        arm["apiUrl"] = f"http://127.0.0.1:{slot_port('backend', arm['slot'])}"
        # a synthetic arm's project is made by agent-eval-run's setup under its run root; an app arm's by
        # this driver, ahead, in a setup root the app instance serves
        arm["setupRoot"] = str(d / "setup") if tier == "app" else arm["root"]
        arm["devDir"] = str(pathlib.Path(arm["setupRoot"]) / "dev")
        out.append(arm)
    for arm in out:
        arm["offLimits"] = [driver.as_posix(), *(a["dir"] for a in out if a is not arm)]
    return {"preset": preset_name, "dir": str(cmp_dir), "effects": sorted(preset.get("effects", {})),
            "channels": list(preset["grid"]["channels"]), "design": dict(preset["set"]), "budgetUsd": budget,
            "model": model, "arms": out, "sets": {}, "qmap": {}}


def check_fences(cmp: dict) -> None:
    """Each synthetic arm's sandbox settings build (an off-limits path that held its own root is refused)."""
    sandbox_settings = _runner()
    for arm in cmp["arms"]:
        if arm["tier"] == "synthetic":
            sandbox_settings(pathlib.Path(arm["root"]), [pathlib.Path(p) for p in arm["offLimits"]])


def write_briefs(cmp: dict) -> None:
    from synth.generate import group_names  # noqa: PLC0415 — the generator's package, beside this file
    groups = group_names(int(cmp["design"]["groups"]))
    n = int(cmp["design"]["groups"]) * int(cmp["design"]["replicates"]) * int(cmp["design"]["images_per_replicate"])
    for arm in cmp["arms"]:
        text, qmap = set_brief.render(arm["brief"], arm["tier"], cmp["effects"], cmp["channels"], groups, n)
        cmp["qmap"] = qmap                                # the same for every arm: one preset, one question list
        path = pathlib.Path(arm["brief_file"])
        path.parent.mkdir(parents=True, exist_ok=True)
        with write_atomic(path) as f:
            f.write(text)


# ── commands ─────────────────────────────────────────────────────────────────────────────────────

def _pixi(*args) -> str:
    return shlex.join(["pixi", "run", *map(str, args)])


def generate_command(cmp: dict, arm: dict, first_set: str | None) -> str:
    return _pixi("scenario-generate", "--preset", cmp["preset"], "--out", arm["images"],
                 *(["--pattern-from", first_set] if first_set else []))


def import_command(arm: dict) -> str:
    return _pixi("agent-eval-setup", "--root", arm["setupRoot"], "--fixture", arm["images"])


def instance_command(arm: dict) -> str:
    return f"CECELIA_DEV_DIR={shlex.quote(arm['devDir'])} CECELIA_PORT_SLOT={arm['slot']} pixi run prod"


def agent_command(cmp: dict, arm: dict) -> str:
    model = ["--model", cmp["model"]] if cmp.get("model") else []
    if arm["tier"] == "synthetic":
        return _pixi("agent-eval-run", "--root", arm["root"], "--fixture", arm["images"], "--brief", arm["brief"],
                     "--brief-file", arm["brief_file"], "--defer-scoring", "--budget-usd", cmp["budgetUsd"],
                     *[x for p in arm["offLimits"] for x in ("--off-limits", p)], *model)
    setup = pathlib.Path(arm["setupRoot"]) / "run.json"
    if setup.is_file():
        run = json.loads(setup.read_text(encoding="utf-8"))
        project, images = run["projectUid"], [im["uid"] for im in run["images"]]
    else:   # a dry run: the import has not run, so its uids are not known yet
        project, images = "<project uid from SETUP/run.json>", ["<each image uid from SETUP/run.json>"]
    return _pixi(PY, "scripts/agent_eval/run_app.py", "--projects-dir", f"{arm['devDir']}/projects",
                 "--source-project", project, *[x for u in images for x in ("--image", u)],
                 "--root", arm["root"], "--brief-file", arm["brief_file"], "--keep-attributes",
                 "--dev-dir", arm["devDir"], "--api-url", arm["apiUrl"], "--budget-usd", cmp["budgetUsd"],
                 "--viewers", *model)   # a viewer per image, so the viewer tools can answer (RECIPE_AGENT_RUNS_PLAN Decision 7)


def commands(cmp: dict, dry_run: bool = False) -> str:
    arms, app = cmp["arms"], [a for a in cmp["arms"] if a["tier"] == "app"]
    first = cmp["sets"].get(arms[0]["name"]) if cmp["sets"] else None
    n, cap = len(arms), cmp["budgetUsd"]
    lines = [f"# Comparison {cmp['dir']}: {n} agent runs (N = 1 per arm), each capped at ${cap:.2f}, "
             f"so at most ${n * cap:.2f} in all. Run every command from the repo root."]
    if dry_run:
        lines += ["", "# 0. sets (fresh pixels per arm, one shared null pattern) and the app arms' imports",
                  generate_command(cmp, arms[0], None),
                  *(generate_command(cmp, a, "<set id the first command printed>") for a in arms[1:]),
                  *(import_command(a) for a in app)]
    if app:
        lines += ["", "# 1. one app instance per app arm, each in its own terminal (isolated dev dir, own slot)",
                  *(instance_command(a) for a in app)]
    lines += ["", "# 2. the agent runs: each spends up to the cap above; any order, one at a time or together",
              *(f"# {a['name']}: {a['tier']} tier, {a['brief']} brief\n{agent_command(cmp, a)}" for a in arms),
              "", "# 3. after the LAST arm has finished, and not before: score every arm",
              _pixi("scenario-compare", "score", "--dir", cmp["dir"]),
              "", "# 4. post the records: an instance on each synthetic arm's dev dir too (the app arms' are up)",
              *(instance_command(a) for a in arms if a["tier"] == "synthetic"),
              _pixi("scenario-compare", "post", "--dir", cmp["dir"])]
    return "\n".join(lines)


# ── setup / score / post ─────────────────────────────────────────────────────────────────────────

def _state(cmp_dir) -> pathlib.Path:
    return pathlib.Path(cmp_dir).expanduser().resolve() / "driver" / "comparison.json"


def load(cmp_dir) -> dict:
    with open(_state(cmp_dir), encoding="utf-8") as f:
        return json.load(f)


def setup(a, generate=None, do_import=None) -> dict:
    cmp = plan(a.preset, pathlib.Path(a.dir), a.arm or list(DEFAULT_ARMS), a.first_slot, a.budget_usd, a.model)
    check_fences(cmp)
    if a.dry_run:   # the disk stays as it was: the real setup writes the briefs the commands name
        print(commands(cmp, dry_run=True))
        return cmp
    root = pathlib.Path(cmp["dir"])
    if root.exists() and any(root.iterdir()):
        raise SystemExit(f"{root} is not empty — pick a fresh comparison dir")
    write_briefs(cmp)
    if generate is None:
        from synth.generate import generate_set  # noqa: PLC0415
        generate = lambda preset, out, pattern_from: generate_set(preset, out, pattern_from=pattern_from)  # noqa: E731
    first = None
    for arm in cmp["arms"]:
        m = generate(cmp["preset"], arm["images"], first)
        cmp["sets"][arm["name"]] = m["set"]
        first = first or m["set"]
    write_json_atomic(_state(root), cmp, indent=2)
    for arm in cmp["arms"]:
        if arm["tier"] == "app":
            (do_import or (lambda arm: subprocess.run(shlex.split(import_command(arm)), cwd=REPO, check=True)))(arm)
    print(commands(cmp))
    return cmp


def _declared(arm: dict, rec: dict) -> dict | None:
    if arm["tier"] == "synthetic":
        return rec.get("declared")
    from trace_view import parse_result_line  # noqa: PLC0415
    return parse_result_line((rec.get("trace") or {}).get("finalMessage") or "")


def _app_score_root(arm: dict) -> pathlib.Path:
    """A run.json in the scorer's shape for an app arm: the copy the agent worked in, its images by name."""
    with open(pathlib.Path(arm["root"]) / "run.json", encoding="utf-8") as f:
        copy = json.load(f)
    root = pathlib.Path(arm["dir"]) / "score"
    write_json_atomic(root / "run.json", {
        "fixtureDir": arm["images"], "devDir": arm["devDir"], "projectUid": copy["projectUid"],
        "projectDir": copy["projectDir"], "snapshot": {"valueNames": {}},
        "images": [{"name": im["imageName"], "uid": im["imageUid"]} for im in copy["images"]]}, indent=2)
    return root


def score(a, score_root=None) -> dict:
    cmp = load(a.dir)
    missing = [arm["name"] for arm in cmp["arms"] if not (pathlib.Path(arm["root"]) / "record.json").is_file()]
    if missing:
        raise SystemExit(f"not every arm has finished ({', '.join(missing)} has no record): scoring waits for the last")
    if score_root is None:
        from score_scenario import score_run_root as score_root  # noqa: PLC0415
    out = {}
    for arm in cmp["arms"]:
        with open(pathlib.Path(arm["root"]) / "record.json", encoding="utf-8") as f:
            rec = json.load(f)
        cost = rec.get("navigation", {}).get("costUsd") if arm["tier"] == "synthetic" else rec.get("trace", {}).get("costUsd")
        row = {"tier": arm["tier"], "brief": arm["brief"], "costUsd": cost}
        if rec.get("rateLimited"):
            out[arm["name"]] = {**row, "scored": False, "why": "stopped by the usage limit"}
            continue
        if rec.get("apiError"):
            out[arm["name"]] = {**row, "scored": False, "why": "cut off by an API server error"}
            continue
        declared = set_brief.map_conclusions(_declared(arm, rec), cmp["qmap"])
        root = pathlib.Path(arm["root"]) if arm["tier"] == "synthetic" else _app_score_root(arm)
        s = score_root(root, declared)
        out[arm["name"]] = {**row, "scored": True, "scoredJson": str(root / "scored.json"),
                            "headline": s["headline"], "conclusions": s["conclusions"]["by_truth"]}
    write_json_atomic(_state(a.dir).parent / "scores.json", out, indent=2, default=float)
    print(json.dumps(out, indent=1, default=float))
    return out


def post(a, synth_post=None, app_post=None) -> dict:
    cmp = load(a.dir)
    if not (_state(a.dir).parent / "scores.json").is_file():
        raise SystemExit("score the comparison first: records post only after the last arm's verdict")
    if synth_post is None:
        import synth_record  # noqa: PLC0415
        synth_post = synth_record.main
    if app_post is None:
        import run_record  # noqa: PLC0415
        app_post = run_record.main
    out = {}
    for arm in cmp["arms"]:
        dry = ["--dry-run", str(_state(a.dir).parent / "post" / arm["name"])] if a.dry_run else []
        # the arm's instance answers only its own API token, read from its dev dir (`loopback.api_token`)
        with scoped_env(CECELIA_DEV_DIR=arm["devDir"]):
            if arm["tier"] == "synthetic":
                out[arm["name"]] = synth_post([arm["root"], "--api-url", arm["apiUrl"], *dry])
            else:
                out[arm["name"]] = app_post([arm["root"], "--api-url", arm["apiUrl"],
                                             "--projects-dir", f"{arm['devDir']}/projects", *dry])
    return out


@contextlib.contextmanager
def scoped_env(**values):
    """Set environment variables for the block, then put them back as they were."""
    old = {k: os.environ.get(k) for k in values}
    os.environ.update(values)
    try:
        yield
    finally:
        for k, v in old.items():
            if v is None:
                os.environ.pop(k, None)
            else:
                os.environ[k] = v


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    sub = ap.add_subparsers(dest="cmd", required=True)
    s = sub.add_parser("setup")
    s.add_argument("--preset", required=True)
    s.add_argument("--dir", required=True, help="the comparison's folder, outside your home (e.g. /tmp/cmp-1)")
    s.add_argument("--arm", action="append", help=f"<tier>:<brief>, repeat (default: {' '.join(DEFAULT_ARMS)})")
    s.add_argument("--first-slot", type=int, default=5, help="port slot of the first arm (1 or more)")
    s.add_argument("--budget-usd", type=float, default=None, help="per run (default: the preset's agent_usd)")
    s.add_argument("--model", default=None)
    s.add_argument("--dry-run", action="store_true", help="write nothing; print every command")
    for name in ("commands", "score", "post"):
        p = sub.add_parser(name)
        p.add_argument("--dir", required=True)
        if name == "post":
            p.add_argument("--dry-run", action="store_true", help="write the entries under driver/post/; post nothing")
    a = ap.parse_args(argv)
    if a.cmd == "setup":
        setup(a)
    elif a.cmd == "commands":
        print(commands(load(a.dir)))
    elif a.cmd == "score":
        score(a)
    else:
        post(a)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
