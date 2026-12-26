#!/usr/bin/env python3
"""Do authors reject real findings? Four weekly samples, checked by verify (docs/todo/JUDGE_BACKLOG_PLAN.md, S6).

Every reviewer finding is answered at its commit (D1), which makes a wrong "not real" or "minor" easy to write. For
four weeks from the day that rule merged (`START`), 15 random fanout and result findings a week tagged `false_positive` or
`dropped_no_action`, on branches that merged, go to `verify.py`. It isn't told what the author said. One that is a
live wrong result was rejected wrongly: it is counted, and filed as an issue. Anything else is only counted.

A finding tagged `dropped_no_action: the maintainer kept it, …` is listed, not sampled: the maintainer confirms it,
or says they never kept it (`--disown`), which counts and files it too.

`--nightly` is a step of the fix window (`cron_pass.sh`): it draws the week that ended, and checks what no agent has
answered yet. This script and that step go when the four weeks are over.

    pixi run judge-rejections                      # the count so far, and what the maintainer is said to have kept
    pixi run judge-rejections -- --disown <slug>   # "I never kept that one"
"""
from __future__ import annotations

import argparse
import datetime as _dt
import importlib.util as _importlib_util
import json
import pathlib
import random
import re
import sys
import typing as _t

_REPO = pathlib.Path(__file__).resolve().parents[2]
sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness.git_context import git_output, merged_pr_heads  # noqa: E402
from cecelia.effectiveness.log import read_events  # noqa: E402
from cecelia.effectiveness.state import state_dir  # noqa: E402
from cecelia.utils.atomic_io import write_json_atomic  # noqa: E402


def _load_sibling(name: str):
    if (mod := sys.modules.get(f"_judge_{name}")) is None:   # one copy, so its exceptions are one class
        spec = _importlib_util.spec_from_file_location(f"_judge_{name}", pathlib.Path(__file__).parent / f"{name}.py")
        mod = sys.modules[spec.name] = _importlib_util.module_from_spec(spec)
        spec.loader.exec_module(mod)
    return mod


_agent_found = _load_sibling("agent_found")
_backlog = _load_sibling("backlog")
_bugs = _load_sibling("bugs")
_issues = _load_sibling("issues")
_judge = _load_sibling("judge")
_verify = _load_sibling("verify")

#: When S1 (#3289) merged: from here on every finding had to be answered.
START = _dt.datetime(2026, 12, 23, 23, 18, 30, tzinfo=_dt.timezone.utc)
WEEKS, WEEK, SAMPLE = 4, _dt.timedelta(days=7), 15
#: This many wrong rejections mean authors reject wrongly (the plan's kill criterion).
TOO_MANY = 2
#: What one night may spend on it.
CAP_USD = 15.0
REJECTED = ("false_positive", "dropped_no_action")
_KEPT = re.compile(r"^\W*the maintainer kept (?:it|this)\b", re.I)
_FINDINGS = ("fanout_audit_finding", "fanout_audit_advisory", "result_review_finding", "result_review_advisory")
_TAGS = ("fanout_audit_finding_resolved", "result_review_finding_resolved")


def state_path() -> pathlib.Path:
    return state_dir() / "rejections.json"


def read_state(path: pathlib.Path | None = None) -> dict:
    """`weeks`: one `{drawn, sample}` per week drawn, each sampled finding with its `verify` and issue `number` once
    it has them; `disowned`: slug → the issue it was filed as."""
    try:
        return json.loads((path or state_path()).read_text(encoding="utf-8"))
    except FileNotFoundError:   # any other error stops the run: a new draw would lose the weeks already drawn
        return {"weeks": [], "disowned": {}}


def write_state(state: dict, path: pathlib.Path | None = None) -> None:
    write_json_atomic(path or state_path(), state, indent=1)


def _when(ts: str) -> _dt.datetime:
    return _dt.datetime.fromisoformat(ts.replace("Z", "+00:00"))


def rejected(events: _t.Iterable[dict]) -> list[dict]:
    """The rejected findings since `START`, oldest first and one per slug: `slug`, `branch`, `ts` and `outcome` of the
    branch's last tag, `kept` (the maintainer did), and the finding's `file`, `line` and `desc`."""
    events = list(events)
    findings: dict[str, list[dict]] = {}
    for r in events:
        if r.get("event") in _FINDINGS and (r.get("payload") or {}).get("slug"):
            findings.setdefault(r["payload"]["slug"], []).append(r)
    out: dict[str, dict] = {}
    for branch, tags in _bugs.branch_resolutions(r for r in events if r.get("event") in _TAGS).items():
        for slug, row in tags.items():
            p, rows = row["payload"], findings.get(slug)
            if p.get("outcome") not in REJECTED or _when(row["ts"]) < START or not rows or not branch:
                continue
            said = ([r for r in rows if r.get("branch") == branch] or rows)[-1]["payload"]
            one = {"slug": slug, "branch": branch, "ts": row["ts"], "outcome": p["outcome"],
                   "kept": bool(_KEPT.match(p.get("reason") or "")), "reason": p.get("reason") or "",
                   "file": said.get("file"), "line": said.get("line"), "desc": said.get("desc") or ""}
            if slug not in out or one["ts"] < out[slug]["ts"]:
                out[slug] = one
    return sorted(out.values(), key=lambda f: f["ts"])


def draw(state: dict, events: _t.Iterable[dict], now: _dt.datetime, *, heads: _t.Callable = merged_pr_heads,
         rng: random.Random | None = None) -> bool:
    """Add the sample of each week that ended to `state`; False when GitHub couldn't say what merged (asked again the
    next night). A sample is taken from everything rejected by the week's end and not sampled before, so a branch that
    merges a week later still gets its turn."""
    ended = min(WEEKS, (now - START) // WEEK)
    merged: dict[str, list[dict] | None] = {}
    pool = [f for f in rejected(events) if not f["kept"]] if len(state["weeks"]) < ended else []
    while len(state["weeks"]) < ended:
        end = START + (len(state["weeks"]) + 1) * WEEK
        had = {f["slug"] for w in state["weeks"] for f in w["sample"]}
        left = [f for f in pool if f["slug"] not in had and _when(f["ts"]) < end]
        (rng or random.Random()).shuffle(left)
        sample = []
        for f in left:
            if len(sample) == SAMPLE:
                break
            if f["branch"] not in merged:
                merged[f["branch"]] = heads(f["branch"], cwd=str(_REPO))
            prs = merged[f["branch"]]
            if prs is None:
                return False
            if any(p.get("mergedAt") and _when(p["mergedAt"]) >= _when(f["ts"]) for p in prs):
                sample.append(f)
        state["weeks"].append({"drawn": _backlog.stamp(now), "sample": sample})
    return True


def wrongly(f: dict) -> bool:
    """A sampled finding verify calls a live wrong result."""
    v = f.get("verify") or {}
    return v.get("verdict") in ("fix", "decide") and bool(v.get("wrong_result"))


def hit_by_ordinary_use(f: dict) -> bool:
    """Reported beside the count, which keeps `wrongly` for all four weeks; only such a one becomes an issue
    (docs/todo/ISSUE_FILING_PLAN.md D1)."""
    return (f.get("verify") or {}).get("ordinary") is not False


def _title(f: dict) -> str:
    first = re.split(r"(?<=[.!?])\s", " ".join(f["desc"].replace("`", "").replace("**", "").split()), maxsplit=1)[0]
    return (first if len(first) <= 100 else first[:97].rsplit(" ", 1)[0] + " …").rstrip(".")


def file_one(gh: "_issues.Gh", f: dict, uids: _t.Collection[str], *, backlog_path: pathlib.Path | None = None) -> int:
    """The issue of a wrongly rejected finding; verify's answer, when it has one, goes on it, so it isn't asked twice."""
    v = f.get("verify") or {}
    text = (f"{_agent_found.WRONG_RESULT}: {_agent_found.clip(v.get('effect') or f['desc'], 25)}"
            + (f"\n{_agent_found.WHO}: {_agent_found.clip(v['who_hits'], 20)}" if v.get("who_hits") else ""))
    found = (f"{f['desc']}\n\nA reviewer found this and it was rejected at its commit; " + (
        "a later check of such rejections found it real." if v else "the maintainer says they never agreed to that."))
    where = f"{f['file']}:{f['line']}" if f.get("file") and f.get("line") else None
    n, what = _agent_found.file_issue(gh, title=_title(f), text=text, where=where, uids=uids, found=found)
    if v and what in ("filed", "reopened"):
        _backlog.settle_verdict(gh, {"number": n, "id": f"#{n}", "verify": v, "wrong_result": True, "hit": False,
                                     "own": False}, uids, backlog_path)
    return n


def nightly(gh: "_issues.Gh", *, sha: str, now: _dt.datetime, until: float | None = None, cap_usd: float = CAP_USD,
            events: _t.Sequence[dict] | None = None, heads: _t.Callable = merged_pr_heads,
            agent: _t.Callable | None = None, rng: random.Random | None = None, path: pathlib.Path | None = None,
            backlog_path: pathlib.Path | None = None, auto_log: pathlib.Path | None = None) -> dict:
    """Draw what is due, verify what waits, file what was rejected wrongly. The verify summary, and `asked`: whether
    GitHub could say what merged."""
    state = read_state(path)
    drawn = len(state["weeks"])
    asked = draw(state, read_events() if events is None else events, now, heads=heads, rng=rng)
    if len(state["weeks"]) > drawn:
        write_state(state, path)
    sampled = [f for w in state["weeks"] for f in w["sample"]]
    todo = [{"id": f["slug"], "key": f["slug"], "marker": "a reviewer's finding", "kind": "fanout",
             **{k: f[k] for k in ("file", "line", "desc")}} for f in sampled if not f.get("verify")]
    answered, summary = _verify.verify(todo, date=now.date().isoformat(), sha=sha, agent=agent, cap_usd=cap_usd, until=until)
    if any(summary["tokens"].values()):   # what the effectiveness chart counts as the judge's
        _load_sibling("review").append_auto({"step": "verify", "tokens": summary["tokens"]}, auto_log)
    by_slug = {f["slug"]: f for f in sampled}
    for b in answered:
        by_slug[b["key"]]["verify"] = b["verify"]
    if answered:
        write_state(state, path)
    uids = _issues.known_uids()
    for f in sampled:
        if wrongly(f) and hit_by_ordinary_use(f) and not f.get("number"):
            try:
                f["number"] = file_one(gh, f, uids, backlog_path=backlog_path)
            except (_agent_found.AgentFoundError, _issues.GhError) as e:   # tried again the next night
                print(f"judge-rejections: {f['slug']} not filed: {str(e)[:200]}", file=sys.stderr)
                continue
            write_state(state, path)
    return {**summary, "asked": asked}


def disown(gh: "_issues.Gh", slug: str, *, events: _t.Sequence[dict] | None = None, path: pathlib.Path | None = None) -> int:
    """File a finding the maintainer is said to have kept and didn't; its issue. Verify looks at it like any other."""
    state = read_state(path)
    f = next((f for f in rejected(read_events() if events is None else events) if f["slug"] == slug and f["kept"]), None)
    if f is None:
        raise _agent_found.AgentFoundError(f"{slug}: no finding tagged `the maintainer kept it` since {START:%d %b %Y}")
    if slug not in state["disowned"]:
        state["disowned"][slug] = file_one(gh, f, _issues.known_uids())
        write_state(state, path)
    return state["disowned"][slug]


def report(events: _t.Sequence[dict], path: pathlib.Path | None = None) -> str:
    """The weeks so far, the wrong rejections with their issues, and what the maintainer is said to have kept."""
    state = read_state(path)
    sampled = [f for w in state["weeks"] for f in w["sample"]]
    checked = [f for f in sampled if f.get("verify")]
    bad = [f for f in checked if wrongly(f)]
    count = len(bad) + len(state["disowned"])
    lines = [f"Rejections checked: {len(checked)} of {len(sampled)} sampled, {len(state['weeks'])} of {WEEKS} weeks drawn."]
    said: dict[str, int] = {}
    for f in checked:
        said[f["verify"]["verdict"]] = said.get(f["verify"]["verdict"], 0) + 1
    if said:
        lines.append("Verify said: " + ", ".join(f"{n} {k}" for k, n in sorted(said.items())) + ".")
    lines.append(f"Rejected wrongly: {count}" + (f" ({TOO_MANY} or more: authors reject wrongly)." if count >= TOO_MANY else "."))
    if bad:
        lines.append(f"Ordinary use would hit {sum(map(hit_by_ordinary_use, bad))} of the {len(bad)} the sample found; the others are counted, not filed.")
    lines += [f"  #{f['number']}  {f['slug']}  {_title(f)}" if f.get("number") else
              f"  {'not filed yet' if hit_by_ordinary_use(f) else 'nobody hits it'}  {f['slug']}  {_title(f)}" for f in bad]
    lines += [f"  #{n}  {slug}  (never kept by the maintainer)" for slug, n in state["disowned"].items()]
    kept = [f for f in rejected(events) if f["kept"] and f["slug"] not in state["disowned"]]
    if kept:
        lines.append(f"\nSaid to be kept by the maintainer: {len(kept)}. For one that wasn't: `pixi run judge-rejections -- --disown <slug>`.")
        lines += [f"  {f['slug']}  {f['file']}:{f['line']}  {_title(f)}\n    {f['reason']}" for f in kept]
    return "\n".join(lines)


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--nightly", action="store_true", help="the fix window's step: draw, verify, file")
    ap.add_argument("--until", type=float, default=None, help="--nightly: start no agent after this time (epoch seconds)")
    ap.add_argument("--cap", type=float, default=CAP_USD, help="--nightly: total budget, USD")
    ap.add_argument("--disown", metavar="SLUG", help="the maintainer never kept this one: count it and file it")
    args = ap.parse_args(argv)
    if not args.nightly and not args.disown:
        print(report(read_events()))
        return 0
    try:
        gh = _issues.unattended()
        if args.disown:
            print(f"filed: {_issues.issue_url(gh.repo, disown(gh, args.disown))}")
            return 0
        done = nightly(gh, sha=git_output("rev-parse", "origin/main", cwd=str(_REPO)), until=args.until, cap_usd=args.cap,
                       now=_dt.datetime.now(_dt.timezone.utc).replace(microsecond=0))
    except (_agent_found.AgentFoundError, _issues.GhError) as e:
        print(f"judge-rejections: {str(e)[:300]}", file=sys.stderr)
        return 1
    if not done["asked"]:
        print("judge-rejections: GitHub couldn't say which branches merged; the week is drawn another night", file=sys.stderr)
    print(f"judge-rejections: {done['verified']} checked, {done['failed']} failed, {done['waiting']} waiting · ${done['usd']:.2f}")
    print(report(read_events()))
    return _judge.limit_exit("judge-rejections", done["limited"]) if done["limited"] else 0


if __name__ == "__main__":
    sys.exit(main())
