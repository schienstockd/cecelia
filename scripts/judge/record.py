#!/usr/bin/env python3
"""Weekly judge — run records: one JSON per pass, rendered to markdown.

A record says how often each rule was broken and what to tighten, with the pass's counts. The JSON is
the source; the markdown is rendered from it and never edited. Records live in
`~/.cecelia-effectiveness/judge-runs/` (beside `events.jsonl`, so they follow
`CECELIA_EFFECTIVENESS_LOG` in tests). Those before December 2026 also list the bugs: open bugs are
GitHub issues now (`backlog.py`), and the last such record is where its answers were taken from.

Usage:
    pixi run judge-record 2026-10-06     # re-render a stored record
"""
from __future__ import annotations

import argparse
import json
import pathlib
import sys
import typing as _t

_REPO = pathlib.Path(__file__).resolve().parents[2]

sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness.claude_cli import USAGE_KEYS  # noqa: E402
from cecelia.effectiveness.judge_staleness import judge_store  # noqa: E402
from cecelia.utils.atomic_io import write_atomic, write_json_atomic  # noqa: E402

SCHEMA_VERSION = 1
#: `tighten` / `ratchet` from the rules step; `plan_*` from the plan post-mortem (`plan_postmortem.KINDS`).
PROPOSAL_KINDS = ("tighten", "ratchet", "plan_miss", "plan_noise", "plan_dismissed")
RULE_KINDS = ("tighten", "ratchet")


def rule_proposals(record: dict) -> list[dict]:
    """The rules step's proposals (`P…`): a CLAUDE.md section to tighten or ratchet."""
    return [p for p in record.get("proposals") or [] if p.get("kind") in RULE_KINDS]


def plan_proposals(record: dict) -> list[dict]:
    """The plan post-mortem's proposals (`M…`): an edit to the plan review prompt or conventions."""
    return [p for p in record.get("proposals") or [] if p.get("kind") not in RULE_KINDS]
#: `unjudged`, `unmerged` and `parked` are in older records only.
BUG_STATUSES = ("open", "unjudged", "unmerged", "parked", "gone", "dismissed", "wont_fix")

_HOW_TO_USE = (
    "To tighten a rule, take a proposal under *Rules*. Generated from `{json}`; edit the JSON, never this page.")
#: What a live bug costs a user, from verify (`impact`), worst first. Judged by what it does,
#: not by who raised it.
IMPACTS = ("result", "user", "convention", "perf", "hygiene")
#: The impacts whose green fix PR merges on its own (`auto_fix.merges_itself`): a `result` one changes
#: what an analysis reports, so the owner reads it first.
AUTO_MERGE_IMPACTS = ("user", "convention")


def impact(b: dict) -> str | None:
    """The bug's impact from its verdict; None when verify gave none (a verdict from before the tag)."""
    v = (b.get("verify") or {}).get("impact")
    return v if v in IMPACTS else None


def impact_rank(b: dict) -> int:
    """Sort key, worst first; an untagged bug after those a user or the next change would meet."""
    i = impact(b)
    return IMPACTS.index(i) if i else IMPACTS.index("perf")


_RULES_HOW_TO = (
    "Reviewer findings in the last {days} days, mapped to the CLAUDE.md rule each one breaks. "
    "*Agent's code* is a mistake in the reviewed diff; *older code* was there before it. Only findings "
    "that shipped count: one fixed before its commit is *caught*. A "
    "proposal needs {n} different sessions: `tighten` (agents keep missing the rule: reword it, or make "
    "it a mechanical check) or `ratchet` (old code keeps the shape alive: a test that bans it).")


class RecordError(ValueError):
    pass


def store_root() -> pathlib.Path:
    return judge_store()


def build(date: str, *, ts: str, sha: str, rules: _t.Sequence[dict],
          proposals: _t.Sequence[dict], spend: dict, bugs: _t.Sequence[dict] = (), agent_causes: _t.Sequence[dict] = (),
          fixture_requests: dict | None = None, coherence: dict | None = None,
          plan_postmortem: dict | None = None) -> dict:
    """The record for the pass on `date`, started at `ts`. `bugs`: none since December 2026. `agent_causes`: run reviews' `agent` causes per guide (`run_reviews.py`).
    `fixture_requests`: open fixture requests and candidate COUNTS (`fixture_requests.summary`) —
    the record is published, so never image names. `coherence`: whole-repo counts (`coherence.trend`).
    `plan_postmortem`: the plan post-mortem's judged changes and cases (`plan_postmortem.run`)."""
    return {
        "schema_version": SCHEMA_VERSION, "kind": "pass", "date": date,
        "run": {"ts": ts, "sha": sha, "spend": spend},
        "bugs": list(bugs), "rules": list(rules), "proposals": list(proposals),
        "queue": [],
        **({"agent_causes": list(agent_causes)} if agent_causes else {}),
        **({"fixture_requests": fixture_requests} if fixture_requests and fixture_requests.get("requests") else {}),
        **({"coherence": coherence} if coherence else {}),
        **({"plan_postmortem": plan_postmortem} if plan_postmortem is not None else {}),
    }


def failure_record(date: str, *, stage: str, error: str, sha: str | None = None) -> dict:
    """The minimal record a crashed pass still leaves, so the gap is visible."""
    return {"schema_version": SCHEMA_VERSION, "kind": "failure", "date": date,
            "run": {"stage": stage, "error": error, "sha": sha}}


_REQUIRED = {
    "": ("schema_version", "kind", "date", "run", "bugs", "rules", "proposals", "queue"),
    "run": ("ts", "sha", "spend"),
    "proposal": ("id", "kind", "rule", "summary", "sources"),
    "bug": ("id", "key", "status", "file", "line", "desc", "why", "first_seen"),
    "failure_run": ("stage", "error", "sha"),
}


def validate(record: dict) -> list[str]:
    """Every problem with `record`, as readable strings; `[]` when it's valid."""
    errs: list[str] = []

    def need(obj: dict, where: str, keys: _t.Iterable[str]) -> None:
        errs.extend(f"{where or 'record'}: missing `{k}`" for k in keys if k not in obj)

    if record.get("schema_version") != SCHEMA_VERSION:
        return [f"schema_version {record.get('schema_version')!r}, this code reads {SCHEMA_VERSION}"]
    if record.get("kind") == "failure":
        need(record, "", ("date", "run"))
        need(record.get("run", {}), "run", _REQUIRED["failure_run"])
        return errs
    need(record, "", _REQUIRED[""])
    need(record.get("run", {}), "run", _REQUIRED["run"])
    for p in record.get("proposals", []):
        need(p, f"proposal {p.get('id', '?')}", _REQUIRED["proposal"])
        if p.get("kind") not in PROPOSAL_KINDS:
            errs.append(f"proposal {p.get('id', '?')}: kind {p.get('kind')!r} not in {PROPOSAL_KINDS}")
    ids = {b.get("id") for b in record.get("bugs", [])}
    for b in record.get("bugs", []):
        if b.get("kind") != "stranded":   # a stranded commit has a PR, not a file:line
            need(b, f"bug {b.get('id', '?')}", _REQUIRED["bug"])
        if b.get("status") not in BUG_STATUSES:
            errs.append(f"bug {b.get('id', '?')}: status {b.get('status')!r} not in {BUG_STATUSES}")
    for item in record.get("queue", []):
        if item.get("kind") != "bug" or item.get("ref") not in ids:
            errs.append(f"queue: {item!r} names no bug")
    return errs


def load(path: pathlib.Path) -> dict:
    """Read and validate one record; a missing file or another schema is a clear error, not a KeyError."""
    if not path.is_file():
        raise RecordError(f"no run record at {path}")
    try:
        record = json.loads(path.read_text(encoding="utf-8"))
    except ValueError as e:
        raise RecordError(f"{path} is not JSON: {e}") from e
    errs = validate(record)
    if errs:
        raise RecordError(f"{path}:\n  " + "\n  ".join(errs))
    return record


def pass_records(before: str | None = None) -> list[dict]:
    """Every valid pass record in the store, oldest first; only those dated before `before` if given.
    Failure records and anything that doesn't validate are skipped."""
    out = []
    for path in sorted(store_root().glob("*.json")):
        if before is not None and path.stem >= before:
            continue
        try:
            record = load(path)
        except RecordError:
            continue
        if record.get("kind") == "pass":
            out.append(record)
    return out


def spend_line(spend: dict) -> str:
    return (f"${spend.get('total_usd', 0):.2f} · "
            + (f"verify ${spend['verify_usd']:.2f} · " if spend.get("verify_usd") else "") + f"rules ${spend.get('rules_usd', 0):.2f}")


def _count(n: int) -> str:
    return f"{n / 1e6:.2f}M" if n >= 1e6 else f"{n / 1e3:.1f}k" if n >= 1e3 else str(n)


def tokens_line(spend: dict) -> str:
    """The pass's tokens, total then per step. Records from before token counting say so."""
    tok = spend.get("tokens")
    if not tok:
        return "not recorded"

    def one(t: dict) -> str:
        return (f"{_count(t.get('output', 0))} out · {_count(t.get('input', 0))} in "
                f"(+ cache read {_count(t.get('cache_read', 0))}, cache write {_count(t.get('cache_write', 0))})")
    steps = " · ".join(f"{k} {_count(sum(v.get(u, 0) for u in USAGE_KEYS))}" for k, v in tok.items()
                       if k != "total")
    return f"{one(tok.get('total') or {})} — {steps}"


def one_line(text: _t.Any, limit: int = 200) -> str:
    """An error message as one short line: whitespace collapsed, backticks dropped (it goes in code
    spans), cut at `limit`."""
    flat = " ".join(str(text).replace("`", "'").split())
    return flat if len(flat) <= limit else flat[:limit - 1] + "…"


def _cell(text: _t.Any) -> str:
    return str(text if text is not None else "—").replace("|", "\\|").replace("\n", " ")


#: The recital parser's file for a finding that named no location (`recital.py`: `("?", 0)`).
NO_FILE = "?"


def bug_location(b: dict) -> str:
    """Where a bug is, as plain text: `file:line`, or the tool an agent run's error came from when there
    was no stacktrace."""
    if b.get("kind") == "stranded":   # an older record's
        return f"PR #{b.get('pr')}"
    if b.get("review"):
        return f"run review · {b.get('cause') or '?'} · {b.get('section') or '?'}"
    if not b.get("file"):
        return f"{'repeated agent error' if b.get('repeat') else 'agent run'} · {b.get('tool') or '?'}"
    if b["file"] == NO_FILE:
        return "no file:line named"
    return f"{b['file']}:{b['line']}" if b.get("line") else b["file"]


def _render_bugs(bugs: _t.Sequence[dict]) -> list[str]:
    """An older pass's bugs, one line each: the JSON has the rest."""
    return ["## Bugs", "", "Open bugs are GitHub issues now (`backlog.py`). This pass listed:", "",
            *(f"- {b['id']} · {b['status']} · `{bug_location(b)}` · `{b['key']}`" for b in bugs), ""]


def _render_rules(record: dict) -> list[str]:
    rules = record.get("rules", [])
    failed = (record["run"].get("failed") or {}).get("rules")
    if failed:
        return [f"The rule-mapping judge failed this pass (`{one_line(failed)}`): nothing was tallied, "
                "so no proposals. The next pass maps the same window."]
    if not rules:
        return ["No reviewer findings mapped to a rule."]
    window, need = record["run"].get("rules_window_days", "?"), record["run"].get("min_sessions", "?")
    out = [_RULES_HOW_TO.format(days=window, n=need), "",
           "| Rule | Findings | Sessions | Agent's code | Older code | Caught |", "|---|---|---|---|---|---|"]
    out += [f"| {_cell(r['rule'])} | {r['findings']} | {r['sessions']} | {r['agent_made']} | {r['legacy']} "
            f"| {r.get('caught', '–')} |" for r in rules]
    out.append("")
    rule_props = rule_proposals(record)
    for p in rule_props:
        out += [f"- **{p['id']} · {p['kind']}** — {p['summary']}",
                f"  - Sources: {', '.join(f'`{s}`' for s in p['sources'])}"]
    if not rule_props:
        out.append(f"No rule reached {need} sessions.")
    return out


_AGENT_CAUSES_HOW_TO = (
    "Run review sections a person marked bad with cause `agent`: the guide and tools were enough. They stay "
    "on the record; a guide whose notes span 2+ runs may share one gap — compare the notes, and if they "
    "describe the same mistake, the guide needs the step.")


def _render_fixture_requests(record: dict) -> list[str]:
    fr = record["fixture_requests"]
    out = ["Data tests need and no committed fixture has (`test-data/NEEDS.toml`). Candidates are listed "
           "locally only — `pixi run judge-fixtures` — and the pass cuts one per request into a local staging "
           "dir, never the repo. `pixi run fixture-accept -- <id>` moves a cut you have looked at into "
           "`test-data/`; committing it is yours: it is lab data.", ""]
    if not fr.get("configured"):
        out += ["No source projects configured (`CECELIA_FIXTURE_SOURCE_PROJECTS`, or `[dirs] projects` in "
                "the judge worktree's Cecelia config), so nothing was matched.", ""]
    if fr.get("cuts_ready"):
        out += [f"**{fr['cuts_ready']} cut(s) ready for review** — `pixi run judge-review` asks about each.", ""]
    cut_note = {"ready": " · cut ready", "failed": " · every candidate failed to cut (local `failed.json`)"}
    for r in fr["requests"]:
        how = "synthetic — an agent builds it" if r.get("synthetic") else (
            f"{r['candidates']} candidate image(s)" if fr.get("configured") else "not matched")
        confirm = f" · confirm by eye: {', '.join(r['confirm'])}" if r.get("confirm") and r["candidates"] else ""
        out.append(f"- `{r['id']}` — {how}{confirm}{cut_note.get(r.get('cut'), '')}")
    return out + [""]


_COHERENCE_LABELS = {
    "clones": "Copied blocks (jscpd)", "cycles": "Frontend import cycles (madge)",
    "py_dead": "Python dead code (vulture)", "routes_uncalled": "Routes with no caller",
    "inventory_stale": "Inventory names not in source"}


def _render_coherence(record: dict) -> list[str]:
    c = record["coherence"]
    prev = c.get("previous") or {}
    out = ["Whole-repo counts at the pinned SHA (`scripts/judge/coherence.py`). Counts only: nothing here is "
           "queued. A check rising two passes running means a shape is spreading; ban it with a ratchet "
           "test (`docs/todo/CONSISTENCY_COHERENCE_AUDIT.md` §6).", "",
           "| Check | Count | Last pass | Change |", "|---|---|---|---|"]
    for k, n in c["counts"].items():
        last = prev.get(k)
        change = f"{n - last:+d}" if n is not None and last is not None else "–"
        out.append(f"| {_COHERENCE_LABELS.get(k, k)} | {'–' if n is None else n} | "
                   f"{'–' if last is None else last} | {change} |")
    if c.get("rising"):
        out += ["", "**Rising two passes running:** " + ", ".join(_COHERENCE_LABELS.get(k, k) for k in c["rising"])]
    for k, why in (c.get("errors") or {}).items():
        out.append(f"- {_COHERENCE_LABELS.get(k, k)} didn't count: `{_cell(one_line(why))}`")
    return out + [""]


def _render_agent_causes(record: dict) -> list[str]:
    out = [_AGENT_CAUSES_HOW_TO, ""]
    for g in record.get("agent_causes", []):
        name = f"`{g['guide']}`" if g.get("guide") else "no guide named"
        out += [f"### {name} — {g['runs']} run(s){' · possible guide gap' if g.get('gap') else ''}", ""]
        out += [f"- run {n.get('run') or n['entry']} · {n['section']}"
                + (f" · {n['heading']}" if n.get("heading") else "") + f": {n['note']}" for n in g["notes"]]
        out.append("")
    return out


def render_markdown(record: dict) -> str:
    if record.get("kind") == "failure":
        run = record["run"]
        return (f"# Weekly judge — {record['date']} — FAILED\n\n"
                f"The pass stopped at **{run['stage']}**.\n\n"
                f"- Pinned SHA: {run['sha'] or 'not pinned yet'}\n"
                f"- Error: `{_cell(run['error'])}`\n\n"
                "Next action: read the cron log in `~/.cecelia-effectiveness/cron/`, fix the cause, "
                "and rerun `pixi run judge-weekly`.\n")
    run = record["run"]
    out = [f"# Weekly judge — {record['date']}", "",
           _HOW_TO_USE.format(json=f"{record['date']}.json"), "",
           "| | |", "|---|---|",
           f"| Pinned SHA | `{run['sha']}` |",
           f"| Tokens | {tokens_line(run['spend'])} |",
           f"| Spend (list price) | {spend_line(run['spend'])} |",
           *(f"| Failed | {step}: `{_cell(one_line(why))}` |" for step, why in (run.get("failed") or {}).items()),
           "",
           *(_render_bugs(record["bugs"]) if record["bugs"] else []),
           "## Rules", "", *_render_rules(record)]
    if record.get("agent_causes"):
        out += ["", "## Agent causes per guide", "", *_render_agent_causes(record)]
    if record.get("fixture_requests"):
        out += ["", "## Fixture requests", "", *_render_fixture_requests(record)]
    if record.get("coherence"):
        out += ["", "## Coherence counts", "", *_render_coherence(record)]
    if "plan_postmortem" in record:
        out += ["", "## Plan post-mortem", "", *_render_plan_postmortem(record)]
    return "\n".join(out) + "\n"


_PLAN_PM_HOW_TO = (
    "Merged changes that edited a parked plan, judged against the plan reviews that ran on it "
    "(`scripts/judge/plan_postmortem.py`). *Vindicated*: a finding tagged through that the edit fixed "
    "after all. *Miss*: the edit corrects an error the review saw and didn't flag. *Noise* (counted, not "
    "listed): `false_positive` tags no edit has proved wrong. A pattern in 2+ plans becomes an `M` proposal.")


def _render_plan_postmortem(record: dict) -> list[str]:
    pm = record["plan_postmortem"]
    failed = (record["run"].get("failed") or {}).get("plan_postmortem")
    out = [_PLAN_PM_HOW_TO, "",
           f"{pm.get('edits', 0)} plan edit(s) to judge, {len(pm.get('judged') or [])} judged, "
           f"{len(pm.get('cases') or [])} new case(s), {pm.get('noise', 0)} noise tag(s) in the window."]
    if failed:
        out += ["", f"The judge failed (`{one_line(failed)}`): the edits not judged wait for the next pass."]
    plan_props = plan_proposals(record)
    if pm.get("cases") or plan_props:
        out.append("")
    for c in pm.get("cases") or []:
        out.append(f"- **{c['kind']}** · `{c['plan']}` · {c.get('marker')} · `{c['sha'][:12]}` — "
                   f"{one_line(c.get('what', ''))}" + (f" *Lesson:* {one_line(c['lesson'])}" if c.get("lesson") else ""))
    for p in plan_props:
        out.append(f"- **{p['id']} · {p['kind']}** — {p['summary']}")
    return out


def write(record: dict, *, force: bool = False) -> pathlib.Path:
    """Validate, then write the record and its markdown to the local store; the JSON's path."""
    errs = validate(record)
    if errs:
        raise RecordError("record is invalid:\n  " + "\n  ".join(errs))
    dest = store_root() / f"{record['date']}.json"
    if dest.exists() and not force:
        raise RecordError(f"{dest} exists; pass --force to replace it")
    dest.parent.mkdir(parents=True, exist_ok=True)
    write_json_atomic(dest, record, indent=2, ensure_ascii=False)
    with write_atomic(dest.with_suffix(".md"), encoding="utf-8") as fh:   # the record to read; the JSON is the source
        fh.write(render_markdown(record))
    return dest


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("date")
    args = ap.parse_args(argv)
    try:
        print(f"  wrote {write(load(store_root() / f'{args.date}.json'), force=True)}")
    except RecordError as e:
        print(f"judge-record: {e}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
