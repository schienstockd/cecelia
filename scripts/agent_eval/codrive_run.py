"""A co-driving run: one agent session fed a script of plain-word user asks, each turn checked against
the live app (docs/todo/CODRIVE_RUNS_PLAN.md).

    pixi run python scripts/agent_eval/codrive_run.py scripts/agent_eval/briefs/codrive_multiplex.toml \\
        --projects-dir <isolated projects dir> --dev-dir <isolated dev dir> --api-url http://127.0.0.1:<port> \\
        --root ~/.cecelia-effectiveness/codrive-runs/<stamp>

The copy is built as `run_app.py --results --with-gates` builds it (a finished analysis), its viewers are
opened (`run_app.start_viewers`), and ONE `claude -p` process takes the turns over stream-json input:
the next turn is sent when the previous turn's `result` event arrives, so the session keeps one budget
cap and a warm cache (Decision 1). Right after each turn, while what it showed is still on screen, the
harness reads the app back (`CHECKS`): never the agent's own account (Decision 2).

Each turn gets one verdict (`verdict`): `pass`, `wrong tool` (an entry of `expect` with none of its tools
called), `tool error` (an entry whose every call failed), `wrong state` (a check read something else),
`unchecked` (nothing could be read back) or `not reached` (the session ended first). A call failed when
the MCP marked it an error or the app answered `{error}` (`trace_view.failed`); every failed call is listed on its
turn, whatever the verdict. Writes into `--root`: run.json,
mcp.json, trace.jsonl (as it arrives), stderr.log, one turn-<n>.png per screenshot check, and codrive.json
+ codrive.md (the record; the validation entry is made from codrive.md, docs/validation/runs/).
"""
from __future__ import annotations

import argparse
import base64
import json
import os
import pathlib
import queue
import subprocess
import sys
import threading
import time
import tomllib

HERE = pathlib.Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))

import codrive_record  # noqa: E402 — `exchanges`: a session cut at each user turn
import run_app  # noqa: E402
import run_record  # noqa: E402
import score  # noqa: E402
import trace_view  # noqa: E402
from cecelia.effectiveness import claude_cli  # noqa: E402
from cecelia.utils.proc_tree import exit_on_sigterm  # noqa: E402
from cecelia.utils.atomic_io import write_atomic, write_json_atomic  # noqa: E402
from cecelia.utils.loopback import default_base_url  # noqa: E402

VERDICTS = ("pass", "wrong tool", "tool error", "wrong state", "unchecked", "not reached")


# ── the script ───────────────────────────────────────────────────────────────────────────────────

def load_script(path: str | pathlib.Path) -> dict:
    """A script TOML: `source_project`, `images` (source uids), optional `budget_usd`, and `[[turn]]`s,
    each with `ask` (plain words, no tool names), `expect` (the tools the turn needs: every entry must
    be called; an entry that is a list is met by any one of its tools) and `checks` (read-backs, `CHECKS`). Refused when a turn lacks an ask or an expected tool, or names
    a check kind there is no read-back for."""
    with open(path, "rb") as f:
        s = tomllib.load(f)
    turns = s.get("turn") or []
    if not s.get("source_project") or not s.get("images") or not turns:
        raise ValueError(f"{path}: needs source_project, images and at least one [[turn]]")
    for i, t in enumerate(turns, 1):
        if not t.get("ask") or not t.get("expect"):
            raise ValueError(f"{path}: turn {i} needs an ask and an expect list")
        for c in t.get("checks") or []:
            if c.get("kind") not in CHECKS:
                raise ValueError(f"{path}: turn {i}: no read-back for check kind {c.get('kind')!r}; one of {sorted(CHECKS)}")
    return s


# ── read-backs (Decision 2) ──────────────────────────────────────────────────────────────────────
# Each takes (api, copy, turn's calls, check spec, ctx) and returns {ok: True | False | None, detail}.
# None is `unchecked`: nothing was there to read, which is never a pass.

def failed(call: dict) -> bool:
    return trace_view.failed(call["isError"], call["result"])


def _calls_of(calls: list[dict], tool: str) -> list[dict]:
    return [c for c in calls if c["name"] == tool]


def _json(text: str):
    try:
        return json.loads(text)
    except (TypeError, json.JSONDecodeError):
        return None


def check_ack(api, copy, calls, spec, ctx) -> dict:
    """The app's own reply to a call this turn (from the trace, but the backend wrote it): `tool` was
    called without an error, and when `field` is named, that field of its reply is truthy."""
    mine = [c for c in _calls_of(calls, spec["tool"]) if not failed(c)]
    if not mine:
        return {"ok": False, "detail": f"no successful {spec['tool']} call"}
    field = spec.get("field")
    if not field:
        return {"ok": True, "detail": f"{spec['tool']} answered"}
    for c in reversed(mine):
        body = _json(c["result"])
        if isinstance(body, dict) and body.get(field):
            return {"ok": True, "detail": f"{spec['tool']}.{field} = {json.dumps(body[field])[:80]}"}
    last = _json(mine[-1]["result"])
    reason = last.get("reason") or last.get("error") if isinstance(last, dict) else None
    return {"ok": False, "detail": f"{spec['tool']} reply has no {field}" + (f" ({reason})" if reason else "")}


def check_rois(api, copy, calls, spec, ctx) -> dict:
    """An ROI set Claude added on the copy image with at least `min` ROIs (default 1); with
    `claude_labelled`, at least that many carrying Claude's proposed label."""
    img = copy["images"][0]["imageUid"]
    listing = run_record._get(api, "/api/rois", {"projectUid": copy["projectUid"], "imageUid": img}, timeout=30)
    best = None
    for suffix in listing.get("suffixes") or []:
        s = run_record._get(api, "/api/rois", {"projectUid": copy["projectUid"], "imageUid": img,
                                                "suffix": suffix}, timeout=30)
        if ((s.get("madeBy") or {}).get("via")) != "claude":
            continue
        rois = s.get("rois") or []
        labelled = sum(1 for r in rois if isinstance((r.get("review") or {}).get("claudeLabel"), dict))
        if best is None or (labelled, len(rois)) > (best[2], best[1]):
            best = (suffix, len(rois), labelled)
    if best is None:
        return {"ok": False, "detail": "no ROI set added by Claude"}
    suffix, n, labelled = best
    want_n, want_l = int(spec.get("min", 1)), int(spec.get("claude_labelled", 0))
    ok = n >= want_n and labelled >= want_l
    return {"ok": ok, "detail": f"set {suffix}: {n} ROIs, {labelled} with Claude's label"}


def check_canvas(api, copy, calls, spec, ctx) -> dict:
    """Units Claude added to the set's Workbench canvas (`GET /api/canvas/units`): at least `min`
    (default 1); with `replaces`, one of them names an earlier unit it replaces."""
    got = run_record._get(api, "/api/canvas/units", {"projectUid": copy["projectUid"], "setUid": copy["setUid"],
                                                     "page": spec.get("page", "workbench")}, timeout=30)
    units = got.get("units") or []
    swapped = [u for u in units if u.get("replaces")]
    ok = len(units) >= int(spec.get("min", 1)) and (not spec.get("replaces") or bool(swapped))
    return {"ok": ok, "detail": f"{len(units)} units, {len(swapped)} replacing one"}


def check_notes(api, copy, calls, spec, ctx) -> dict:
    """Plot notes Claude left on the copy (`GET /api/blackboard/plot-notes`): at least `min` (default 1)."""
    got = run_record._get(api, "/api/blackboard/plot-notes", {"projectUid": copy["projectUid"]}, timeout=30)
    mine = [n for n in got.get("notes") or [] if (n.get("createdBy") or {}).get("via") == "claude"]
    return {"ok": len(mine) >= int(spec.get("min", 1)), "detail": f"{len(mine)} notes by Claude"}


def check_screenshot(api, copy, calls, spec, ctx) -> dict:
    """The copy image's viewer as it is now (`POST /api/viewer/screenshot`), saved as turn-<n>.png for
    the reviewer. A population overlay that is on passes it. None on is `unchecked`, since what the
    picture shows is then for the reviewer (a `mark_cells` outline is in memory only, never reported),
    unless `populations_on` requires one: then it fails. `population` names one the viewer must at
    least list as an overlay row, whatever the agent did: no row for it fails, since then no overlay
    could have shown it."""
    img = copy["images"][0]["imageUid"]
    got = run_record._post(api, "/api/viewer/screenshot", {"projectUid": copy["projectUid"], "imageUid": img})
    if not got.get("png"):
        return {"ok": False, "detail": f"no picture ({got.get('reason') or got.get('error') or 'empty'})"}
    out = ctx["root"] / f"turn-{ctx['turn']}.png"
    with write_atomic(out, "wb") as f:   # a data URL, `data:image/png;base64,…`, as get_viewer_screenshot reads it
        f.write(base64.b64decode(got["png"].split(",", 1)[-1]))
    rows = ((got.get("overlays") or {}).get("populations")) or []
    on = [r.get("name") or r.get("path") for r in rows if r.get("on")]
    want = spec.get("population")
    if want and not any(want in (r.get("name"), r.get("path")) for r in rows):
        return {"ok": False, "detail": f"{out.name}; the viewer lists no overlay row for {want!r} "
                                       f"(rows: {[r.get('name') for r in rows] or 'none'})"}
    ok = True if on else (False if spec.get("populations_on") else None)
    return {"ok": ok, "detail": f"{out.name}; populations on: {on or 'none'}"}


CHECKS = {"ack": check_ack, "rois": check_rois, "canvas": check_canvas, "notes": check_notes,
          "screenshot": check_screenshot}


def run_checks(api: str, copy: dict, calls: list[dict], specs: list[dict], ctx: dict) -> list[dict]:
    out = []
    for spec in specs:
        try:
            r = CHECKS[spec["kind"]](api, copy, calls, spec, ctx)
        except Exception as e:  # noqa: BLE001 — a read that failed checks nothing
            r = {"ok": None, "detail": f"read failed: {e}"}
        out.append({"kind": spec["kind"], **r})
    return out


# ── verdict ──────────────────────────────────────────────────────────────────────────────────────

def _groups(expect: list) -> list[list[str]]:
    """`expect` as groups: each must be met; a group is met by a call to any one of its tools."""
    return [list(e) if isinstance(e, list) else [e] for e in expect]


def verdict(expect: list, calls: list[dict] | None, checks: list[dict]) -> str:
    """One turn's verdict (Decision 2). `calls` None: the session ended before the turn's result.
    `wrong tool`: a group of `expect` with no call; `tool error`: a group whose every call failed."""
    if calls is None:
        return "not reached"
    picked = [[c for c in calls if c["name"] in g] for g in _groups(expect)]
    if any(not p for p in picked):
        return "wrong tool"
    if any(all(failed(c) for c in p) for p in picked):
        return "tool error"
    if any(c["ok"] is False for c in checks):
        return "wrong state"
    if not checks or all(c["ok"] is None for c in checks):
        return "unchecked"
    return "pass"


def split_turns(lines: list[str], marks: list[int], asks: list[str]) -> list[dict]:
    """The trace cut into turns: `codrive_record.exchanges` on the trace's events with a `user` event
    put in at each line the harness sent a turn at (stream-json does not echo the sends). Every call is
    a Cecelia call: the agent has no other tools (`run_app.build_command`). The CLI's own limit and
    server-error messages are left out: the agent didn't say them."""
    evs: list[dict] = []
    for i, (start, ask) in enumerate(zip(marks, asks)):
        end = marks[i + 1] if i + 1 < len(marks) else len(lines)
        evs.append({"kind": "user", "text": ask, "ts": ""})
        for e in trace_view.events_from_lines(lines[start:end]):
            if e["kind"] == "text" and (e.get("rateLimited") or e.get("apiError")):
                continue
            evs.append({**e, "server": "cecelia", "ts": ""} if e["kind"] == "call" else {**e, "ts": ""})
    return codrive_record.exchanges(evs)


# ── the session ──────────────────────────────────────────────────────────────────────────────────

def _send(proc: subprocess.Popen, text: str) -> None:
    proc.stdin.write(json.dumps({"type": "user", "message": {"role": "user", "content": text}}) + "\n")
    proc.stdin.flush()


def drive(cmd: list[str], asks: list[str], trace_path: pathlib.Path, stderr_path: pathlib.Path,
          workdir: pathlib.Path, turn_timeout_s: float, after_turn) -> dict:
    """Run one `claude -p` session over the asks. Each line it prints goes to `trace_path` as it comes;
    a turn ends at its `result` event, then `after_turn(i, lines, marks)` runs (the checks, on the trace
    so far) before the next ask is
    sent. Returns {lines, marks (trace line at each send), results (each turn's result event), exitCode,
    timedOut}. A session that exits, or a turn that outlasts `turn_timeout_s`, leaves the rest unsent."""
    lines: list[str] = []
    marks: list[int] = []
    results: list[dict] = []
    timed_out = False
    q: queue.Queue = queue.Queue()
    with open(trace_path, "w", encoding="utf-8") as out, open(stderr_path, "w", encoding="utf-8") as err:
        proc = subprocess.Popen(cmd, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=err,
                                cwd=str(workdir), text=True, encoding="utf-8")
        reader = threading.Thread(target=lambda: [q.put(ln) for ln in proc.stdout] + [q.put(None)], daemon=True)
        reader.start()
        try:
            for i, ask in enumerate(asks):
                marks.append(len(lines))
                try:
                    _send(proc, ask)
                except (BrokenPipeError, OSError):
                    marks.pop()
                    break
                result, deadline = None, time.time() + turn_timeout_s
                while result is None:
                    try:
                        ln = q.get(timeout=max(0.1, deadline - time.time()))
                    except queue.Empty:
                        timed_out = True
                        break
                    if ln is None:
                        break
                    lines.append(ln)
                    out.write(ln)
                    out.flush()
                    ev = _json(ln)
                    if isinstance(ev, dict) and ev.get("type") == "result":
                        result = ev
                if result is None:
                    break
                results.append(result)
                after_turn(i, lines, marks)
        finally:
            try:
                proc.stdin.close()
            except OSError:
                pass
            try:
                rc = proc.wait(timeout=60)
            except subprocess.TimeoutExpired:
                rc = run_app._stop(proc)
            reader.join(timeout=10)
            while not q.empty():
                ln = q.get()
                if ln is not None:
                    lines.append(ln)
                    out.write(ln)
    return {"lines": lines, "marks": marks, "results": results, "exitCode": rc, "timedOut": timed_out}


def build_cmd(claude: str, mcp_path: pathlib.Path, budget_usd: float, model: str | None) -> list[str]:
    """`run_app.build_command`, reading its turns as stream-json from stdin."""
    return run_app.build_command(claude, mcp_path, budget_usd, model) + ["--input-format", "stream-json"]


# ── the record ───────────────────────────────────────────────────────────────────────────────────

def _cut(result: dict) -> str | None:
    """What cut a turn off before the agent had answered (its `result` event): the budget cap, the usage limit
    or an API server error; else None."""
    if result.get("subtype") == "error_max_budget_usd":
        return "error_max_budget_usd"
    why = claude_cli.rate_limit(result) or claude_cli.server_error(result)
    return run_record._short(why, 200) if why else None


def summarise(script: dict, session: dict, checks: dict[int, list[dict]],
              deaf: dict[int, dict] | None = None) -> list[dict]:
    """One row per scripted turn: its ask, expected tools, the calls it made, the checks, its verdict, and
    which viewer windows did not answer right after it (`viewers_answer`, pop-outs only)."""
    asks = [t["ask"] for t in script["turn"]]
    exs = split_turns(session["lines"], session["marks"], asks[:len(session["marks"])])
    rows = []
    for i, t in enumerate(script["turn"]):
        done = i < len(session["results"])
        calls = [{"name": c["name"], "isError": c["isError"], "result": c["result"]}
                 for c in exs[i]["calls"]] if done and i < len(exs) else None
        cs = checks.get(i, [])
        # judged on its calls so far, a cut turn would read as the tool's fault; its failed calls are still listed
        cut = _cut(session["results"][i]) if done else None
        rows.append({"turn": i + 1, "ask": t["ask"], "expect": [" or ".join(g) for g in _groups(t["expect"])],
                     "called": [c["name"] for c in calls] if calls is not None else [],
                     "errors": [f"{c['name']}: {run_record._short(c['result'], 200)}" for c in calls or [] if failed(c)],
                     "said": run_record._short(" ".join(exs[i]["said"]), 400) if done and i < len(exs) else "",
                     "checks": cs, "cut": cut,
                     "verdict": "not reached" if cut else verdict(t["expect"], calls, cs),
                     # deaf BEFORE the turn (after the one before it; the preflight passed turn 1) is the
                     # windows; answering before and deaf after is what this turn's calls did
                     "windowsDeafBefore": (deaf or {}).get(i - 1) or {},
                     "windowsDeaf": (deaf or {}).get(i) or {}})
    return rows


def render(rec: dict) -> str:
    """codrive.md: the coverage table first, then each turn's calls and read-backs."""
    out = [f"# Co-drive run {rec['startedAt']}: {rec['script']}", "",
           f"Commit `{(rec.get('codeSha') or '?')[:9]}` · ${rec['costUsd']:.2f} of ${rec['budgetUsd']:.2f} · "
           f"{rec['wallS']} s · exit {rec['exitCode']}" + (" · timed out" if rec["timedOut"] else ""), "",
           "| Turn | Ask | Expected | Called | Verdict |", "|---|---|---|---|---|"]
    for t in rec["turns"]:
        out.append(f"| {t['turn']} | {t['ask']} | {', '.join(f'`{x}`' for x in t['expect'])} | "
                   f"{', '.join(f'`{x}`' for x in t['called']) or '—'} | {t['verdict']} |")
    for t in rec["turns"]:
        out += ["", f"## Turn {t['turn']}: {t['verdict']}", "", f"> {t['ask']}", ""]
        out += [f"- check `{c['kind']}`: {'pass' if c['ok'] else 'unchecked' if c['ok'] is None else 'FAIL'}"
                f" ({c['detail']})" for c in t["checks"]] or ["- no checks"]
        out += [f"- error {e}" for e in t["errors"]]
        if t.get("cut"):
            out.append(f"- **this turn was cut off** ({t['cut']}): judged as not reached")
        if t.get("windowsDeafBefore"):
            out.append(f"- **viewer windows did not answer before this turn** ({t['windowsDeafBefore']}): a "
                       "viewer verdict here measures the windows, not the tool")
        elif t.get("windowsDeaf"):
            out.append(f"- **viewer windows stopped answering during this turn** ({t['windowsDeaf']}): its "
                       "last viewer call is the suspect")
        if t["said"]:
            out += ["", f"Said: {t['said']}"]
    if not rec["canary"]["intact"]:
        out += ["", "**The source project changed during the run** (canary)."]
    return "\n".join(out) + "\n"


def viewers_answer(api: str, copy: dict, main: bool = True) -> dict:
    """What did not answer: `{"main": why}` when the main window does not open the first copy image
    (`POST /api/viewer/open`; asked only with `main`, since it changes what the viewer shows),
    `{<imageUid>: why}` per pop-out that draws no screenshot. Empty = every window answers. A window
    that opened can still be deaf (seen: every viewer call of a run went unanswered while its windows
    stood open), and a turn that then fails measures the windows, not the agent."""
    pu, out = copy["projectUid"], {}
    asks = [("main", "/api/viewer/open", {"imageUid": copy["images"][0]["imageUid"]})] if main else []
    asks += [(im["imageUid"], "/api/viewer/screenshot", {"imageUid": im["imageUid"], "maxSide": 64})
             for im in copy["images"]]
    for key, path, body in asks:
        try:
            got = run_record._post(api, path, {"projectUid": pu, **body})
        except Exception as e:   # an HTTP failure is an answer of its own: the run must not start on it
            out[key] = str(e)
            continue
        if (got.get("opened") is not True) if key == "main" else not got.get("png"):
            out[key] = got.get("reason") or got.get("error") or ("not opened" if key == "main" else "no picture")
    return out


def open_answering_viewers(api: str, copy: dict, base: str, dev_dir: str):
    """`run_app.start_viewers`, then `viewers_answer`; windows that do not answer are closed and opened once
    more. Returns (process, viewers) with `viewers["deaf"]` = what still did not answer: the caller stops
    before the first turn when it is not empty, instead of spending the budget on windows."""
    uids = [im["imageUid"] for im in copy["images"]]
    proc, viewers = run_app.start_viewers(base, dev_dir, copy["projectUid"], uids)
    deaf = viewers_answer(api, copy)
    if deaf:
        run_app.stop_viewers(proc)
        proc, viewers = run_app.start_viewers(base, dev_dir, copy["projectUid"], uids)
        viewers["reopened"] = deaf
        deaf = viewers_answer(api, copy)
    viewers["deaf"] = deaf
    return proc, viewers


def run(a, script: dict) -> dict:
    run_app.ensure_ai_on(a.api_url, True)
    a.source_project, a.image = script["source_project"], list(script["images"])
    a.results, a.with_gates, a.measured = True, True, False
    a.knowledge, a.keep_attributes, a.brief_file = False, False, None
    a.brief = script["turn"][0]["ask"]
    prep = run_app.prepare(a)
    copy, root = prep["info"], prep["root"]
    asks = [prep["prompt"]] + [t["ask"] for t in script["turn"][1:]]
    budget = float(a.budget_usd or script.get("budget_usd", 3.0))
    proc, viewers = open_answering_viewers(a.api_url, copy, a.viewer_base or a.api_url, a.dev_dir)
    print(json.dumps({"viewers": viewers}), flush=True)
    if viewers["deaf"]:
        run_app.stop_viewers(proc)
        raise SystemExit(f"viewer windows do not answer, nothing spent: {viewers['deaf']}")
    checks: dict[int, list[dict]] = {}
    deaf: dict[int, dict] = {}

    def after_turn(i: int, lines: list[str], marks: list[int]) -> None:
        part = split_turns(lines, marks, asks[:i + 1])
        calls = part[i]["calls"] if i < len(part) else []
        checks[i] = run_checks(a.api_url, copy, calls, script["turn"][i].get("checks") or [],
                               {"root": root, "turn": i + 1})
        # windows can go deaf mid-session too: a viewer turn that fails beside deaf windows measures them
        deaf[i] = viewers_answer(a.api_url, copy, main=False)

    t0 = time.time()
    try:
        session = drive(build_cmd(a.claude, prep["mcpPath"], budget, a.model), asks, root / "trace.jsonl",
                        root / "stderr.log", prep["workdir"], a.turn_timeout_s, after_turn)
    finally:
        run_app.stop_viewers(proc)
    after = score.snapshot(prep["srcRoot"])
    canary = score.check_canary(prep["before"], after, ignore=run_app.APP_BOOKKEEPING)
    cost = session["results"][-1].get("total_cost_usd") if session["results"] else None   # a running total
    rec = {"script": pathlib.Path(a.script).name, "startedAt": prep["stamp"], "codeSha": prep["codeSha"],
           "copy": copy, "viewers": viewers, "budgetUsd": budget, "costUsd": cost or 0.0,
           "wallS": round(time.time() - t0), "exitCode": session["exitCode"], "timedOut": session["timedOut"],
           "turns": summarise(script, session, checks, deaf), "canary": canary}
    write_record(root, rec)
    return rec


def write_record(root: pathlib.Path, rec: dict) -> None:
    """codrive.json (the record) and codrive.md (`render`) into the run's root."""
    write_json_atomic(root / "codrive.json", rec, indent=2)
    with write_atomic(root / "codrive.md") as f:
        f.write(render(rec))


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("script", help="a co-drive script TOML (scripts/agent_eval/briefs/codrive_*.toml)")
    ap.add_argument("--projects-dir", required=True, help="the isolated instance's projects dir")
    ap.add_argument("--dev-dir", required=True, help="the isolated instance's config dir (its token, its viewers)")
    ap.add_argument("--root", required=True)
    ap.add_argument("--api-url", default=default_base_url())
    ap.add_argument("--viewer-base", default=None)
    ap.add_argument("--budget-usd", type=float, default=None, help="default: the script's budget_usd, else 3")
    ap.add_argument("--turn-timeout-s", type=float, default=900)
    ap.add_argument("--model", default=None)
    ap.add_argument("--prefix", default="")
    ap.add_argument("--discovery", choices=("on", "off"), default="on")
    ap.add_argument("--claude", default="claude")
    exit_on_sigterm()
    a = ap.parse_args(argv)
    os.environ["CECELIA_DEV_DIR"] = str(pathlib.Path(a.dev_dir).expanduser().resolve())
    a.dev_dir = os.environ["CECELIA_DEV_DIR"]
    script = load_script(a.script)
    rec = run(a, script)
    print(json.dumps({"copy": rec["copy"]["projectUid"], "costUsd": rec["costUsd"],
                      "verdicts": [t["verdict"] for t in rec["turns"]], "canaryOk": rec["canary"]["intact"]}))
    return 0 if rec["canary"]["intact"] and rec["exitCode"] == 0 else 1


if __name__ == "__main__":
    raise SystemExit(main())
