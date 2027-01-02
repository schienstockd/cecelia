"""Backfill a session's Workbench rounds onto the Blackboard from its transcript
(docs/todo/WORKBENCH_ROUNDS_PLAN.md → P4, Decision 11), for a session that iterated on the Workbench
before an add could name its Blackboard thread. Written by this script, never by Claude, as the co-drive
record is: it quotes what the transcript holds and judges nothing.

One entry per session (`sourceKey` `backfill:<sessionId>`), one `### sNN` section per add call
(`add_to_workbench` / `add_to_canvas`) that has no thread of its own, `sNN` being the call's position
among all the session's add calls. A section quotes the message that led to the add, its figures and
what the session said until the next message. A successful add's units are linked to their section; a
refused add's files are added now, dated at the call, unless the session added them later, a backfill
unit already holds them, or the file is gone or was rewritten after the call (the section says which).
Everything is derived from the transcript, the entry and the units, so a re-run only appends what is new.

    pixi run workbench-backfill [transcript.jsonl | sessionId] [--project UID] [--dry-run DIR]

With no transcript it backfills the Claude Code session it runs under
(`.claude/skills/workbench-backfill/SKILL.md`). `--dry-run DIR` writes entry.md and plan.json (the adds
and links it would make) to DIR and posts nothing.
"""
from __future__ import annotations

import argparse
import collections
import json
import pathlib
import re
import sys
import urllib.error

HERE = pathlib.Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))

import codrive_record as cr  # noqa: E402 — the transcript reader (`events`) and session lookup
import run_record  # noqa: E402 — the API helpers (auth headers, never the MCP client)
from cecelia.utils.atomic_io import write_atomic, write_json_atomic  # noqa: E402
from cecelia.utils.loopback import default_base_url  # noqa: E402

ADD_TOOLS = ("add_to_workbench", "add_to_canvas")
SECTION_RE = re.compile(r"^### (s\d{2,}) · ", re.MULTILINE)
FILE_LINE_RE = re.compile(r"^- `(?P<file>[^`]+)` — (?P<what>.+)$", re.MULTILINE)
USER_MAX, SAID_MAX, HEAD_MAX = 1500, 1200, 120


# ── transcript → add calls ───────────────────────────────────────────────────────────────────────

def _scratch_rel(f: str) -> str:
    """A file as the session named it → relative to the project's scratch/, the form a unit stores."""
    f = f.replace("\\", "/")
    i = f.rfind("/scratch/")
    return f[i + len("/scratch/"):] if i >= 0 else f.lstrip("./")


def _result_json(text: str) -> dict:
    d = run_record._json(text)
    return d if isinstance(d, dict) else {}


def add_calls(evs: list[dict]) -> list[dict]:
    """Every add call in order: {n, id, ts, setUid, projectUid, entry, section, ok, added, error, files:
    [{file, title}], you, said, finished}. `n` counts every add call (refused ones too); `finished` is
    false for a call with no later message or command of yours yet (left for the next run)."""
    results = {e["id"]: e for e in evs if e["kind"] == "result"}
    out: list[dict] = []
    you, user_seen = "", 0
    for e in evs:
        if e["kind"] in ("user", "generated"):       # a slash command ends the exchange too, but isn't your words
            you = e["text"] if e["kind"] == "user" else "" if e["label"] else you
            user_seen += 1
            for c in out:
                c["finished"] = True if c["_user"] < user_seen else c["finished"]
            continue
        if e["kind"] == "text":
            if out and out[-1]["_user"] == user_seen:
                out[-1]["said"].append(e["text"])      # what the session said after its latest add, until your next message
            continue
        if e["kind"] != "call" or not e["server"].startswith("cecelia") or e["name"] not in ADD_TOOLS:
            continue
        inp = e["input"] or {}
        r = results.get(e["id"]) or {"text": "", "isError": True}
        body = _result_json(r["text"])
        ok = not r["isError"] and body.get("ok") is True
        files = [{"file": _scratch_rel(str(p["file"])), "title": str(p.get("title") or "")}
                 for p in (inp.get("plots") or []) if isinstance(p, dict) and isinstance(p.get("file"), str)
                 and p.get("plot", "scratch") == "scratch"]
        out.append({"n": len(out) + 1, "id": e["id"], "ts": e["ts"], "name": e["name"],
                    "projectUid": str(inp.get("project_uid") or ""), "setUid": str(inp.get("set_uid") or ""),
                    "entry": str(inp.get("entry") or ""), "section": str(inp.get("section") or ""),
                    "ok": ok, "added": [str(x) for x in body.get("added") or []] if ok else [],
                    "error": "" if ok else (r["text"] or "no result").strip().splitlines()[0][:300],
                    "files": files, "you": you, "said": [], "finished": False, "_user": user_seen})
    return out


def _iso_ms(ts: str) -> str:
    """A transcript time in the one ISO form the server reads (`…:SS.sssZ`)."""
    m = re.match(r"^(\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2})(?:\.(\d+))?Z$", ts or "")
    return f"{m.group(1)}.{(m.group(2) or '').ljust(3, '0')[:3]}Z" if m else ts


def sid(n: int) -> str:
    return f"s{n:02d}"


# ── placement ────────────────────────────────────────────────────────────────────────────────────

def written_sections(texts: list[str]) -> set[str]:
    """Section ids in the entry's live text or any snapshot: a section the user deleted is not written again."""
    return {m.group(1) for t in texts for m in SECTION_RE.finditer(t or "")}


def stated_placement(text: str) -> dict[str, str]:
    """file → the section the entry already places it in ("added here", or "added in sNN")."""
    out: dict[str, str] = {}
    parts = re.split(r"(?m)^(?=### s\d{2,} · )", text or "")
    for part in parts:
        m = SECTION_RE.match(part)
        if not m:
            continue
        for fl in FILE_LINE_RE.finditer(part):
            what = fl.group("what")
            if what.startswith(("retried in", "not added")):
                continue   # placed elsewhere, or a refusal: a later call may still add it
            to = re.match(r"added in (s\d{2,})", what)
            out.setdefault(fl.group("file"), to.group(1) if to else m.group(1))
    return out


def plan(calls: list[dict], session: str, bf_entry: str, entries: dict[str, str], units: list[dict],
         links: list[dict], written: set[str], stated: dict[str, str]) -> dict:
    """What to write, add and link. `entries` is entryId → title of the entries that exist; `units` /
    `links` the sets' units and link records (each carrying its `setUid`). Returns
    {sections: [{call, lines}], adds: [{call, setUid, file, title}], links: [{setUid, unitId, entry, section}],
    skipped: [n]} — `lines` are the per-file lines of a section, filled after the adds ran."""
    done = [c for c in calls if c["finished"]]
    threaded = {c["n"] for c in done if c["ok"] and c["entry"] in entries and c["entry"] != bf_entry}
    own = [c for c in done if c["n"] not in threaded]
    own_ids = {c["n"] for c in own}

    def where(n: int) -> str:
        c = next(x for x in done if x["n"] == n)
        return sid(n) if n in own_ids else f"{entries.get(c['entry'], c['entry'])} {c['section']}"

    held: dict[str, dict] = {}                       # file → the backfill unit of this session holding it
    for u in units:
        b = u.get("backfill") or {}
        if isinstance(b, dict) and b.get("session") == session:
            held.setdefault(_scratch_rel(str((u.get("state") or {}).get("file", ""))), u)

    lines: dict[int, list[str]] = collections.defaultdict(list)
    adds: list[dict] = []
    refused = [c for c in own if not c["ok"]]
    by_file: dict[str, list[dict]] = collections.defaultdict(list)
    for c in refused:
        for f in c["files"]:
            by_file[f["file"]].append(c)
    for f, cs in by_file.items():
        open_cs = []
        for c in cs:
            retry = next((x for x in done if x["ok"] and x["n"] > c["n"] and any(g["file"] == f for g in x["files"])), None)
            if retry:
                lines[c["n"]].append(f"- `{f}` — retried in {where(retry['n'])}")
            else:
                open_cs.append(c)
        if not open_cs:
            continue
        h = held.get(f)
        target = (int(h["backfill"]["call"]) if h else None) or \
                 (int(stated[f][1:]) if f in stated else None) or open_cs[-1]["n"]
        for c in open_cs:
            if c["n"] != target:
                lines[c["n"]].append(f"- `{f}` — added in {sid(target)}")
            elif h is None and sid(c["n"]) not in written:
                title = next((g["title"] for g in c["files"] if g["file"] == f), "")
                adds.append({"call": c["n"], "setUid": c["setUid"], "file": f, "title": title, "at": _iso_ms(c["ts"])})
            elif h is not None:
                lines[c["n"]].append(_added_line(f))

    # links: every unit of a section call resolves to that section of the backfill entry
    want: dict[str, tuple[str, str]] = {}            # unitId → (setUid, section)
    for c in own:
        for uid_ in c["added"]:
            want[uid_] = (c["setUid"], sid(c["n"]))
    for f, u in held.items():
        want[str(u["id"])] = (str(u.get("setUid", "")), sid(int(u["backfill"]["call"])))
    unit_by_id = {str(u["id"]): u for u in units}
    out_links = []
    for unit_id, (set_uid, section) in want.items():
        u = unit_by_id.get(unit_id)
        if u is None:
            continue                                 # a unit no longer on the server is not linked
        if resolves_to(u, links, entries) == (bf_entry, section):
            continue
        out_links.append({"setUid": str(u.get("setUid") or set_uid), "unitId": unit_id,
                          "entry": bf_entry, "section": section})

    sections = [{"call": c["n"], "lines": lines.get(c["n"], [])} for c in own if sid(c["n"]) not in written]
    return {"sections": sections, "adds": adds, "links": out_links,
            "skipped": sorted(threaded), "pending": [c["n"] for c in calls if not c["finished"]]}


def resolves_to(u: dict, links: list[dict], entries: dict[str, str]) -> tuple[str, str] | None:
    """A unit's thread: its own entry and section if that entry exists, else its newest link whose entry does."""
    if u.get("entry") in entries:
        return (u["entry"], u.get("section", ""))
    for lk in reversed(links):
        if lk.get("unitId") == u.get("id") and lk.get("entryId") in entries:
            return (lk["entryId"], lk.get("section", ""))
    return None


# ── rendering ────────────────────────────────────────────────────────────────────────────────────

def _quote(text: str, cap: int) -> str:
    return run_record._quote(run_record._short(text.strip(), cap))


def _when(ts: str) -> str:
    return ts[:16].replace("T", " ") if ts else "?"


def render_section(c: dict, lines: list[str]) -> str:
    names = [f["title"] or f["file"].rsplit("/", 1)[-1] for f in c["files"]] or ["(no scratch figure)"]
    head = run_record._short(", ".join(names), HEAD_MAX)
    out = [f"### {sid(c['n'])} · {_when(c['ts'])} · {head}", ""]
    if c["you"]:
        out += [_quote(c["you"], USER_MAX), ""]
    if c["ok"]:
        out.append(f"On the Workbench ({len(c['added'])} added).")
    else:
        out.append(f"Refused: {c['error']}")
    out += lines
    said = "\n\n".join(c["said"])
    if said:
        out += ["", _quote(said, SAID_MAX)]
    return "\n".join(out) + "\n"


def intro(session: str, calls: list[dict]) -> str:
    start = min((c["ts"] for c in calls if c["ts"]), default="")
    return (f"The Workbench rounds of session `{session}` (from {_when(start)}), one section per add, "
            "quoted from its transcript by `workbench-backfill`. Mark each round; nothing here is a verdict.\n")


# ── API ──────────────────────────────────────────────────────────────────────────────────────────

class Api:
    """The few routes the backfill uses, with the caller's auth headers (never the MCP client)."""

    def __init__(self, base: str):
        self.base = base

    def get(self, path: str, **query):
        return run_record._get(self.base, path, {k: v for k, v in query.items() if v is not None})

    def post(self, path: str, body: dict):
        return run_record._post(self.base, path, body)


def _http_reason(e: urllib.error.HTTPError) -> str:
    """Why the route refused an add, short: the two refusals a recovered call meets by name, else the
    route's own `error` text (a 422 names what is wrong), else the status."""
    try:
        body = json.loads(e.read().decode("utf-8"))
    except (ValueError, AttributeError):
        return str(e.code)
    if body.get("code") == "written_after_call":
        return "written after the call"
    if body.get("code") == "invalid_canvas_spec" and "must exist" in str(body.get("error", "")):
        return "gone from scratch"
    return str(body.get("error") or e.code)


def _entries(api, project: str) -> tuple[dict[str, str], dict[str, str]]:
    """entryId → title of every entry, and session → entryId of the backfill records (newest first wins)."""
    rows = (api.get("/api/blackboard", projectUid=project) or {}).get("entries", [])
    backfills: dict[str, str] = {}
    for e in rows:
        if e.get("backfill"):
            backfills.setdefault(str(e["backfill"]), str(e["entryId"]))
    return {str(e["entryId"]): str(e.get("title", "")) for e in rows}, backfills


def _entry_texts(api, project: str, entry: str) -> tuple[str, list[str]]:
    live = (api.get("/api/blackboard/entry", projectUid=project, entryId=entry) or {}).get("entry") or {}
    texts = [str(live.get("content", ""))]
    for v in live.get("versions") or []:
        old = (api.get("/api/blackboard/entry", projectUid=project, entryId=entry, version=v) or {}).get("entry") or {}
        texts.append(str(old.get("content", "")))
    return texts[0], texts


NEW = "(new)"   # the backfill entry's id in a plan made before the entry exists


def run(path: pathlib.Path, api, project: str | None = None, dry_run: pathlib.Path | None = None) -> dict:
    evs = cr.events(str(path))
    session = str(next((e.get("sessionId") for e in evs if e.get("sessionId")), "") or path.stem)
    calls = add_calls(evs)
    if not calls:
        return {"session": session, "message": "nothing to backfill: the session added nothing to a canvas"}
    project = project or collections.Counter(c["projectUid"] for c in calls if c["projectUid"]).most_common(1)[0][0]
    calls = [c for c in calls if c["projectUid"] in ("", project)]
    title = f"Workbench rounds — session {session[:8]}"
    sets = sorted({c["setUid"] for c in calls if c["setUid"]})

    entries, backfills = _entries(api, project) if api is not None else ({}, {})
    bf = backfills.get(session, "")
    live, texts = _entry_texts(api, project, bf) if bf else ("", [])
    units, links = [], []
    for s in sets:
        got = api.get("/api/canvas/units", projectUid=project, setUid=s) if api is not None else {}
        units += [{**u, "setUid": s} for u in (got or {}).get("units", [])]
        links += [{**lk, "setUid": s} for lk in (got or {}).get("links", [])]
    p = plan(calls, session, bf or NEW, entries, units, links, written_sections(texts), stated_placement(live))
    if not p["sections"] and not p["links"] and not p["adds"]:
        msg = "nothing new to backfill" if bf else "nothing to backfill: every add is in a thread of its own"
        return {"session": session, "entryId": bf, "message": msg, "skipped": p["skipped"], "pending": p["pending"]}

    by_call = {c["n"]: c for c in calls}
    planned: dict[int, list[str]] = collections.defaultdict(list)
    for a in p["adds"]:
        planned[a["call"]].append(_added_line(a["file"]))

    def sections_text(lines: dict[int, list[str]]) -> str:
        return "".join("\n" + render_section(by_call[s["call"]], s["lines"] + lines[s["call"]]) for s in p["sections"])

    if dry_run:
        dry_run.mkdir(parents=True, exist_ok=True)
        with write_atomic(dry_run / "entry.md") as f:
            f.write(f"# {title}\n\n{(live or intro(session, calls)) + sections_text(planned)}")
        write_json_atomic(dry_run / "plan.json", {**p, "session": session, "projectUid": project, "entryId": bf or NEW},
                          indent=2)
        return {"session": session, "dryRun": str(dry_run), "entryId": bf or NEW, "sections": len(p["sections"]),
                "adds": len(p["adds"]), "links": len(p["links"]), "skipped": p["skipped"], "pending": p["pending"]}

    if not bf:
        made = api.post("/api/blackboard/create", {"projectUid": project, "title": title,
                                                   "content": intro(session, calls), "sourceKey": f"backfill:{session}"})
        bf = str(made["entryId"])
        live = live or intro(session, calls)
    # the sections first, so every add and link below names a section the entry has
    note = f"workbench-backfill: {len(p['sections'])} round(s)"
    content = live + sections_text(planned)
    if content != live:
        api.post("/api/blackboard/revise", {"projectUid": project, "entryId": bf, "content": content, "note": note})
    refused: dict[tuple[int, str], str] = {}
    for a in p["adds"]:
        body = {"projectUid": project, "setUid": a["setUid"], "entry": bf, "section": sid(a["call"]),
                "plots": [{"plot": "scratch", "file": a["file"], **({"title": a["title"]} if a["title"] else {})}],
                "at": a["at"], "backfill": {"session": session, "call": a["call"]}}
        try:
            api.post("/api/canvas/add", body)
        except urllib.error.HTTPError as e:
            refused[(a["call"], a["file"])] = _http_reason(e)
    for s in sorted({lk["setUid"] for lk in p["links"]}):
        api.post("/api/canvas/link", {"projectUid": project, "setUid": s,
                                      "links": [{"unitId": lk["unitId"], "entry": bf, "section": lk["section"]}
                                                for lk in p["links"] if lk["setUid"] == s]})
    if refused:   # say why in the section this run just wrote, in place of "added here"
        for (n, f), why in refused.items():
            planned[n] = [f"- `{f}` — not added: {why}" if ln == _added_line(f) else ln for ln in planned[n]]
        api.post("/api/blackboard/revise", {"projectUid": project, "entryId": bf,
                                            "content": live + sections_text(planned), "note": note})
    return {"session": session, "entryId": bf, "title": title, "sections": len(p["sections"]),
            "adds": len(p["adds"]) - len(refused), "refused": len(refused), "links": len(p["links"]),
            "skipped": p["skipped"], "pending": p["pending"]}


def _added_line(f: str) -> str:
    return f"- `{f}` — added here"


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("transcript", nargs="?", default=None,
                    help="a Claude Code transcript (.jsonl) or its session id (default: the session this runs under)")
    ap.add_argument("--project", default=None, help="the project (default: the one most add calls name)")
    ap.add_argument("--api-url", default=default_base_url())
    ap.add_argument("--dry-run", default=None, help="write entry.md + plan.json here; post nothing")
    ap.add_argument("--offline", action="store_true", help="with --dry-run: read nothing from Cecelia either")
    a = ap.parse_args(argv)
    dry = pathlib.Path(a.dry_run).expanduser() if a.dry_run else None
    api = None if (dry and a.offline) else Api(a.api_url)
    print(json.dumps(run(cr.resolve(a.transcript), api, a.project, dry)))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
