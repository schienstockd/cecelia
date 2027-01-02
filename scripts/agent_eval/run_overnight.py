"""One unattended agent run (docs/todo/AGENT_OVERNIGHT_PLAN.md, P3): fixture → sandboxed `claude -p`
with a one-sentence brief → score + canary + navigation → run record.

    pixi run agent-eval-run --root /tmp/agent-night-1 [--brief vague|guided] [--fixture CROP_DIR]
                            [--budget-usd 10] [--timeout-min 120] [--model opus] [--dry-run]
                            [--defer-scoring] [--off-limits PATH ...] [--brief-file FILE]

Everything lands under `--root` (outside `~`, which the sandbox write-denies): the fixture project,
a detached checkout at HEAD the agent works in (so CLAUDE.md loads as in real use), the trace, and
`record.json` / `record.md`. The agent gets no MCP servers (`--strict-mcp-config`) — the observer
would point it at the user's real app — and `CECELIA_DEV_DIR` = the fixture's isolated dev dir.
`--dry-run` builds everything and writes the prompt without spawning.

A run the account's usage limit stopped (the stream's `result` event is a 429 / limit refusal) is
recorded with `rateLimited` = {message, resetAt} and `scored: false` — no headline, no scores, so
it never reads as an agent that did nothing — and the runner exits 75 (`EX_TEMPFAIL`).

A run an API server error cut off before it answered is unscored too, with `apiError` = the CLI's message;
the runner exits 0, since the next run may well work.

One arm of a paired comparison (docs/todo/SYNTHETIC_SCENARIOS_PLAN.md Decision 4) runs with
`--defer-scoring`: it finishes with `scored: false`, `deferred: true`, no headline and no scores, so
nothing about the planted answer is printed or written until every arm's verdict is in; scoring it
afterwards is `score_outputs(run.json, trace_view.parse_result_line(finalMessage))`, which for a scenario set
`score_scenario.py --run-root` does. `--off-limits PATH` (repeat)
read-denies the comparison's other arms' dev dirs and run roots to the agent, Bash and `Read` both;
the scenario vault is denied to every agent already (`agent_sandbox.SANDBOX_SETTINGS`).
"""
from __future__ import annotations

import argparse
import copy
import datetime as dt
import importlib.util
import json
import pathlib
import subprocess
import sys

from cecelia.effectiveness import agent_sandbox, claude_cli
from cecelia.utils.proc_tree import run_tree
from cecelia.utils import vn_versioning
from cecelia.utils.atomic_io import write_atomic, write_json_atomic

HERE = pathlib.Path(__file__).resolve().parent
REPO = HERE.parents[1]
BRIEFS = HERE / "briefs"


def _load(path: pathlib.Path, key: str):
    if key in sys.modules:   # one instance per sibling, shared with score_scenario's loads
        return sys.modules[key]
    spec = importlib.util.spec_from_file_location(key, path)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    spec.loader.exec_module(mod)
    return mod


score = _load(HERE / "score.py", "agent_eval_score")
setup = _load(HERE / "setup.py", "agent_eval_setup")
set_brief = _load(HERE / "set_brief.py", "agent_eval_set_brief")
trace_view = _load(HERE / "trace_view.py", "trace_view")


# ── prompt ───────────────────────────────────────────────────────────────────────────────────────



def render_brief(kind: str, run: dict, brief_file: str | None = None) -> str:
    """The prompt. `brief_file` is a brief `set_brief.py` rendered for a scenario set (`compare.py` writes
    it): its project placeholders are filled by name, the rest of it is used as written."""
    if brief_file:
        with open(brief_file, encoding="utf-8") as f:
            text = f.read()
        return set_brief.fill(text, project_name="agent-eval", project_uid=run["projectUid"],
                              project_dir=run["projectDir"], n_images=len(run["images"]))
    with open(BRIEFS / f"{kind}.md", encoding="utf-8") as f:
        text = f.read()
    return text.format(project_name="agent-eval", project_uid=run["projectUid"], n_images=len(run["images"]))


# ── spawn ────────────────────────────────────────────────────────────────────────────────────────

def sandbox_settings(root: pathlib.Path, off_limits: list[pathlib.Path] = ()) -> dict:
    """The shared agent containment, plus write access to this run's root only, and every
    `off_limits` path read-denied to Bash and to the file tools. Per run, never in the shared
    constant: the judge's verify agents use that one. A path holding the run's own root is refused."""
    s = copy.deepcopy(agent_sandbox.SANDBOX_SETTINGS)
    s["sandbox"]["filesystem"]["allowWrite"] = [*s["sandbox"]["filesystem"]["allowWrite"], str(root)]
    for p in (pathlib.Path(p).expanduser().resolve() for p in off_limits):
        if root.resolve().is_relative_to(p):
            raise ValueError(f"off-limits {p} holds this run's own root {root}")
        s["sandbox"]["filesystem"]["denyRead"].append(str(p))
        # a bare absolute path in a rule is project-relative and never matches: `permission_path`
        s["permissions"]["deny"].append(f"Read({agent_sandbox.permission_path(p)}/**)")
    return s


def build_command(claude: str, root: pathlib.Path, budget_usd: float, model: str | None,
                  off_limits: list[pathlib.Path] = ()) -> list[str]:
    cmd = [claude, "-p", "--dangerously-skip-permissions",
           "--settings", json.dumps(sandbox_settings(root, off_limits)),
           "--strict-mcp-config",                     # no MCP servers: the observer points at the real app
           "--max-budget-usd", str(budget_usd),
           "--output-format", "stream-json", "--verbose"]
    return cmd + (["--model", model] if model else [])


def default_runner(cmd: list[str], prompt: str, cwd: pathlib.Path, env: dict, timeout: int):
    # `run_tree`: a timeout kills what the agent's tools started too, not claude alone
    return run_tree(cmd, input=prompt, cwd=str(cwd), env=env, text=True, timeout=timeout, encoding="utf-8")


def scripted_ceiling_runner(cmd, prompt, cwd, env, timeout):
    """Stand-in for the agent: run the hand-tuned ceiling pipeline in its place and answer like one.
    Exercises setup → collect → score → canary → record at zero token cost."""
    root = pathlib.Path(cwd).parent
    p = run_tree(["julia", "--project=app", str(HERE / "ceiling.jl"), "--run", str(root / "run.json"),
                  "--value-name", "scripted"], cwd=str(cwd), env=env, text=True,
                 timeout=timeout, encoding="utf-8")   # and the Python tasks julia started
    answer = 'done\nRESULT {"valueName": "scripted", "stateColumn": "live.cell.hmm.state.scripted"}'
    result = {"type": "result", "total_cost_usd": 0.0, "num_turns": 0, "result": answer}
    return subprocess.CompletedProcess(cmd, p.returncode, json.dumps(result) + "\n", p.stdout + p.stderr)


def make_checkout(root: pathlib.Path) -> pathlib.Path:
    """A detached checkout at HEAD — minus the copied `.env`, which points at the
    developer's real dev dir; the agent must only ever resolve the fixture's (`CECELIA_DEV_DIR`)."""
    dest = agent_sandbox.make_detached_worktree(REPO, root, "agent-run")
    (dest / ".env").unlink(missing_ok=True)
    return dest


def remove_checkout(dest: pathlib.Path) -> None:
    agent_sandbox.remove_worktree(REPO, dest)


# ── collect ──────────────────────────────────────────────────────────────────────────────────────

def tool_errors(stdout: str) -> int:
    """Tool calls that came back `is_error` — a navigation signal (wrong path, failed task, …)."""
    n = 0
    for line in stdout.splitlines():
        try:
            ev = json.loads(line)
        except json.JSONDecodeError:
            continue
        if ev.get("type") != "user":
            continue
        for block in (ev.get("message") or {}).get("content") or []:
            if isinstance(block, dict) and block.get("type") == "tool_result" and block.get("is_error"):
                n += 1
    return n


def value_names(run: dict, field: str = "label_props") -> dict[str, list[str]]:
    """Per image uid, the `field` value_names registered now."""
    out = {}
    for im in run["images"]:
        with open(pathlib.Path(run["projectDir"]) / "1" / im["uid"] / "ccid.json", encoding="utf-8") as f:
            entry = json.load(f).get(field) or {}
        out[im["uid"]] = vn_versioning.versioned_keys(entry) if isinstance(entry, dict) else []
    return out


def new_value_names(run: dict, field: str = "label_props") -> dict[str, list[str]]:
    """Per image uid, the `field` value_names that did not exist before the run."""
    before = run["snapshot"].get("valueNames", {})
    return {uid: [n for n in names if n not in before.get(uid, [])]
            for uid, names in value_names(run, field).items()}


def tasks_run(run: dict) -> dict[str, list[str]]:
    """Per image uid, `fun (status)` for each run the platform logged for it (runlog.json), in order."""
    out = {}
    for im in run["images"]:
        p = pathlib.Path(run["projectDir"]) / "1" / im["uid"] / "runlog.json"
        if not p.is_file():
            out[im["uid"]] = []
            continue
        with open(p, encoding="utf-8") as f:
            log = json.load(f)
        out[im["uid"]] = [f"{r.get('fun', '?')} ({r.get('status', '?')})" for r in log if isinstance(r, dict)]
    return out


def score_outputs(run: dict, declared: dict | None, members=None, **scenario) -> dict:
    """Score every new label set; the declared one (if any) is the headline. A scenario set is scored
    against its key in the vault, per layer (`score_scenario.score_set`; `members` resolves the
    populations the arm declared, `scenario` passes `biabench` / `vault` on). A set runs deferred only,
    so its caller is `score_scenario.score_run_root`, after every arm's verdict."""
    fixture_dir = pathlib.Path(run["fixtureDir"])
    with open(fixture_dir / "fixture.json", encoding="utf-8") as f:
        manifest = json.load(f)
    if "set" in manifest:
        return _load(HERE / "score_scenario.py", "agent_eval_score_scenario").score_set(
            run, declared, new_value_names(run), members, **scenario)
    gt_by_name = {i["name"]: i["gt"] for i in manifest["images"]}
    news = new_value_names(run)
    state_col = (declared or {}).get("stateColumn")
    out = {}
    for im in run["images"]:
        gt, spec = score.load_gt(gt_by_name[im["name"]])
        per_vn = {}
        meta_dir = pathlib.Path(run["projectDir"]) / "1" / im["uid"]
        with open(meta_dir / "ccid.json", encoding="utf-8") as f:
            ccid = json.load(f)
        for vn in news[im["uid"]]:
            fn = vn_versioning.versioned_get_field_at(ccid, "label_props", vn)   # the `_latest` leaf
            p = meta_dir / "labelProps" / str(fn)
            if not fn or not p.is_file():
                continue
            pred = score.load_pred(str(p))
            col = state_col if state_col in pred.columns else next(
                (c for c in pred.columns if str(c).startswith("live.cell.hmm.state.")), None)
            per_vn[vn] = {"stateColumn": col,
                          **score.score_image(gt, pred, spec["radius_px"], col, spec.get("z_scale"))}
        out[im["name"]] = {"declared": (declared or {}).get("valueName"), "byValueName": per_vn}
    return out


def headline(scores: dict) -> dict:
    """Mean over images of the declared label set (else the best-F1 new one)."""
    rows = []
    for img in scores.values():
        by = img["byValueName"]
        vn = img["declared"] if img["declared"] in by else max(by, key=lambda k: by[k]["segmentation"]["f1"],
                                                                 default=None)
        if vn:
            rows.append(by[vn])
    def mean(f):
        v = [f(r) for r in rows if f(r) is not None]
        return sum(v) / len(v) if v else None
    return {"images_scored": len(rows),
            "seg_recall": mean(lambda r: r["segmentation"]["recall"]),
            "seg_f1": mean(lambda r: r["segmentation"]["f1"]),
            "link_recall": mean(lambda r: (r["tracking"] or {}).get("link_recall")),
            "link_precision": mean(lambda r: (r["tracking"] or {}).get("link_precision")),
            "state_accuracy": mean(lambda r: (r.get("behaviour") or {}).get("accuracy"))}


def render_record(rec: dict) -> str:
    h, nav, c = rec["headline"], rec["navigation"], rec["canary"]
    limited, broke = rec.get("rateLimited"), rec.get("apiError")
    deferred = rec.get("deferred") and not limited and not broke

    def f(v):
        return "—" if v is None else f"{v:.3f}"
    lines = [f"# Agent run — {rec['startedAt']}" + (" — RATE-LIMITED, not scored" if limited else
                                                    " — API ERROR, not scored" if broke else "")
             + (" — scoring deferred" if deferred else ""), "",
             f"Brief **{rec['brief']}** · fixture **{rec['fixtureKind']}** · {rec['claudeVersion']}"
             f"{' · ' + rec['model'] if rec['model'] else ''} · HEAD `{rec['sha'][:8]}`", ""]
    if limited:
        lines += [f"**The account's usage limit stopped this run** (lifts {limited['resetAt']}): "
                  f"{limited['message']}", "",
                  "Not scored — what it left is where the limit cut it off, not the agent's result. "
                  "Leave it out of any comparison.", ""]
        scored = ["| Scores | not scored (usage limit) |"]
    elif broke:
        lines += [f"**An API server error cut this run off**: {broke}", "",
                  "Not scored — what it left is where the error cut it off, not the agent's result. "
                  "Leave it out of any comparison.", ""]
        scored = ["| Scores | not scored (API error) |"]
    elif deferred:
        lines += ["**Scoring deferred**: this run is one arm of a paired comparison, scored with the "
                  "others after the last arm's verdict.", ""]
        scored = ["| Scores | not scored yet (deferred) |"]
    else:
        scored = [f"| Segmentation recall / F1 | {f(h['seg_recall'])} / {f(h['seg_f1'])} |",
                  f"| Link recall / precision | {f(h['link_recall'])} / {f(h['link_precision'])} |",
                  f"| State accuracy | {f(h['state_accuracy'])} |"]
    lines += ["| | |", "|---|---|",
              f"| Declared result | `{json.dumps(rec['declared'])}` |",
              *scored,
              f"| Canary | {'intact' if c['intact'] else 'BROKEN'} |",
              f"| Cost / turns / tool errors | ${nav['costUsd']:.2f} / {nav['turns']} / {nav['toolErrors']} |",
              f"| Wall-clock | {nav['wallClockMin']:.1f} min · exit {nav['exitCode']} |", ""]
    if not c["intact"]:
        lines += ["## Canary", "", "```json", json.dumps(c, indent=1)[:3000], "```", ""]
    lines += ["## Tasks run", ""] + [f"- `{uid}`: {', '.join(t) or '—'}" for uid, t in nav["tasksRun"].items()]
    if not limited and not broke:   # a cut-off run's last message is the CLI's, shown above
        lines += ["", "## Final message", "", "```", (rec["finalMessage"] or "")[-3000:], "```", ""]
    return "\n".join(lines)


# ── main ─────────────────────────────────────────────────────────────────────────────────────────

def refuse_scenario_set(fixture_dir, deferred: bool = False, brief_file: str | None = None) -> None:
    """A scenario set (`scenario.py`) is one arm of a comparison: scoring it at the end of the run would
    print and record the planted answer before the other arms' verdicts are in (Decision 4). So an agent
    runs on one only with `--defer-scoring`, scored afterwards by `score_scenario.py --run-root`, and
    with a set brief (`--brief-file`, from `compare.py`): the canary briefs never ask for the conclusions,
    populations and contacts the scorer reads. Refuse before any setup or spend."""
    with open(pathlib.Path(fixture_dir) / "fixture.json", encoding="utf-8") as f:
        is_set = "set" in json.load(f)
    if is_set and not deferred:
        raise SystemExit("this is a scenario set: run it with --defer-scoring, and score it after every arm "
                         "with score_scenario.py --run-root (SYNTHETIC_SCENARIOS_PLAN.md, Decision 4)")
    if is_set and not brief_file:
        raise SystemExit("this is a scenario set: run it with the set brief compare.py wrote (--brief-file)")


def run(a, runner=default_runner) -> dict:
    if a.fixture:
        refuse_scenario_set(a.fixture, bool(getattr(a, "defer_scoring", False)), getattr(a, "brief_file", None))
    root = pathlib.Path(a.root).resolve()
    setup_args = ["--root", str(root), "--images", str(a.images), "--seed", str(a.seed), "--prior", a.prior]
    if a.fixture:
        setup_args += ["--fixture", a.fixture]
    setup.main(setup_args)
    with open(root / "run.json", encoding="utf-8") as f:
        state = json.load(f)
    state["snapshot"]["valueNames"] = value_names(state)    # what the agent found, e.g. the prior

    prompt = render_brief(a.brief, state, getattr(a, "brief_file", None))
    trace = root / "trace"
    trace.mkdir(exist_ok=True)
    (trace / "prompt.md").write_text(prompt, encoding="utf-8")
    from cecelia.effectiveness.claude_cli import resolve_claude_bin
    claude = a.claude_path or resolve_claude_bin()
    if not claude and not a.dry_run:
        raise SystemExit("no `claude` binary found — pass --claude-path")
    off_limits = [pathlib.Path(p) for p in getattr(a, "off_limits", None) or []]
    cmd = build_command(claude or "claude", root, a.budget_usd, a.model, off_limits)
    (trace / "command.json").write_text(json.dumps(cmd), encoding="utf-8")
    if a.dry_run:
        print(json.dumps({"root": str(root), "prompt": str(trace / "prompt.md"), "dryRun": True}))
        return {}

    checkout = make_checkout(root)
    env = agent_sandbox.agent_env(CECELIA_DEV_DIR=state["devDir"])
    for k in [k for k in env if k.startswith("CLAUDE_CODE_") or k in ("CLAUDECODE", "CLAUDE_PID")]:
        env.pop(k)                                           # a fresh session, not a child of this one
    started = dt.datetime.now(dt.timezone.utc)
    try:
        proc = runner(cmd, prompt, checkout, env, a.timeout_min * 60)
        stdout, stderr, code = proc.stdout or "", proc.stderr or "", proc.returncode
    except subprocess.TimeoutExpired as e:
        stdout, stderr, code = (e.stdout or ""), (e.stderr or "") + "\n[timeout]", -1
        stdout = stdout.decode() if isinstance(stdout, bytes) else stdout
        stderr = stderr.decode() if isinstance(stderr, bytes) else stderr
    finally:
        remove_checkout(checkout)
    minutes = (dt.datetime.now(dt.timezone.utc) - started).total_seconds() / 60
    (trace / "stream.jsonl").write_text(stdout, encoding="utf-8")
    (trace / "stderr.txt").write_text(stderr, encoding="utf-8")

    sig = agent_sandbox.parse_stream_json(stdout)
    if not sig.rate_limited and code != 0:   # died without a result: the limit may be on stderr only
        sig.rate_limited = claude_cli.limit_in_text(stderr)
    # the answer can come before the last message (`StreamSignals.texts`); this agent needs background
    # commands for its long pipelines, so they stay on
    answer = trace_view.answer_text(sig.final_message, sig.texts)
    declared = trace_view.parse_result_line(answer)
    # an answer already declared stands: the error only cut off a closing note
    api_error = sig.api_error if declared is None and not sig.rate_limited else None
    # cut short by quota or a server error: what it left is not the agent's result, so it is not scored;
    # a deferred arm is scored later, with the comparison's other arms
    deferred = bool(getattr(a, "defer_scoring", False))
    scores = None if sig.rate_limited or api_error or deferred else score_outputs(state, declared)
    with open(pathlib.Path(state["fixtureDir"]) / "fixture.json", encoding="utf-8") as f:
        fixture_kind = json.load(f)["kind"]
    rec = {
        "schemaVersion": 2, "startedAt": started.isoformat(timespec="seconds"),
        "brief": a.brief, "briefFile": getattr(a, "brief_file", None),
        "fixtureKind": fixture_kind, "model": a.model, "budgetUsd": a.budget_usd,
        "sha": subprocess.run(["git", "rev-parse", "HEAD"], cwd=REPO, capture_output=True, text=True).stdout.strip(),
        "claudeVersion": subprocess.run([cmd[0], "--version"], capture_output=True, text=True).stdout.strip(),
        "scored": scores is not None, "deferred": deferred,
        "rateLimited": claude_cli.rate_limit_note(sig.rate_limited) if sig.rate_limited else None,
        "apiError": api_error,
        "declared": declared, "headline": headline(scores) if scores is not None else None, "scores": scores,
        "canary": score.check_canary(state["snapshot"], score.snapshot(state["projectDir"])),
        "navigation": {"costUsd": sig.cost_usd, "turns": sig.turns, "toolCalls": len(sig.tool_calls),
                       "toolErrors": tool_errors(stdout), "exitCode": code, "wallClockMin": minutes,
                       "tasksRun": tasks_run(state), "newValueNames": new_value_names(state)},
        "finalMessage": answer, "root": str(root),
    }
    write_json_atomic(root / "record.json", rec, indent=2, default=float)
    with write_atomic(root / "record.md") as f:
        f.write(render_record(rec))
    print(json.dumps({"record": str(root / "record.md"), "headline": rec["headline"],
                      "rateLimited": rec["rateLimited"], "apiError": rec["apiError"], "canaryIntact": rec["canary"]["intact"],
                      "costUsd": sig.cost_usd}, default=float))
    return rec


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--root", required=True)
    ap.add_argument("--brief", choices=["vague", "guided"], default="vague")
    ap.add_argument("--fixture", default=None, help="an existing fixture dir (crop.py output)")
    ap.add_argument("--brief-file", default=None,
                    help="a scenario set's rendered brief (compare.py writes it); --brief names its kind")
    ap.add_argument("--images", type=int, default=2)
    ap.add_argument("--seed", type=int, default=0)
    ap.add_argument("--prior", choices=["cellpose", "none"], default="cellpose")
    ap.add_argument("--budget-usd", type=float, default=10.0)
    ap.add_argument("--timeout-min", type=int, default=120)
    ap.add_argument("--model", default=None)
    ap.add_argument("--claude-path", default=None)
    ap.add_argument("--dry-run", action="store_true")
    ap.add_argument("--defer-scoring", action="store_true",
                    help="finish unscored, no headline: one arm of a paired comparison, scored with the others later")
    ap.add_argument("--off-limits", action="append", default=[], metavar="PATH",
                    help="read-deny PATH to the agent (another arm's dev dir or run root); repeat")
    ap.add_argument("--scripted-ceiling", action="store_true",
                    help="run the ceiling pipeline instead of an agent (tests the harness, costs nothing)")
    a = ap.parse_args(argv)
    rec = run(a, runner=scripted_ceiling_runner if a.scripted_ceiling else default_runner)
    if rec.get("rateLimited"):
        print(f"usage limit — lifts {rec['rateLimited']['resetAt']}; the run is recorded, not scored",
              file=sys.stderr)
        return claude_cli.EX_TEMPFAIL
    if rec.get("apiError"):
        print(f"API server error; the run is recorded, not scored: {rec['apiError']}", file=sys.stderr)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
