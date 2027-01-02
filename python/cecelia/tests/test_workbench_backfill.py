"""Tests for `scripts/agent_eval/workbench_backfill.py`: a session's Workbench rounds backfilled onto the
Blackboard from its transcript (docs/todo/WORKBENCH_ROUNDS_PLAN.md P4, Decision 11).

The transcript is synthetic, in the interactive format, with the add calls' inputs and results copied
from a real session's: a refused call's result is the plain-string error the MCP returns, a successful
one the route's JSON as a text block. The API is a fake that keeps the routes' rules the script relies
on (`api/src/blackboard_api.jl`, `api/src/routes/project.jl`): a `backfill:` source key finds its entry
again, an add or a link must name a section the entry has, an add refuses a figure written after the
call, a link already in place is not made again."""
from __future__ import annotations

import importlib.util
import io
import json
import pathlib
import re
import sys
import tempfile
import unittest
import urllib.error

_REPO = pathlib.Path(__file__).resolve().parents[3]
sys.path.insert(0, str(_REPO / "scripts" / "agent_eval"))   # it imports its siblings by name
_spec = importlib.util.spec_from_file_location("agent_eval_workbench_backfill",
                                               _REPO / "scripts" / "agent_eval" / "workbench_backfill.py")
wb = importlib.util.module_from_spec(_spec)
sys.modules["agent_eval_workbench_backfill"] = wb
_spec.loader.exec_module(wb)

SESSION = "823e5068-0000-4000-8000-000000000001"
TOOL = "mcp__plugin_cecelia_cecelia-observer__"
SCRATCH = "/mnt/data/cecelia/projects/P1/scratch/"


class Transcript:
    """A session, one line at a time: your messages, the session's text, its add calls and their results."""

    def __init__(self):
        self.lines: list[dict] = [{"type": "permission-mode", "mode": "default"}]
        self.n = 0
        self.minute = 0

    def _ts(self) -> str:
        self.minute += 1
        return f"2026-12-18T05:{self.minute:02d}:00.000Z"

    def you(self, text: str):
        self.lines.append({"type": "user", "timestamp": self._ts(), "sessionId": SESSION, "origin": {"kind": "human"},
                           "message": {"role": "user", "content": text}})
        return self

    def say(self, text: str):
        self.lines.append({"type": "assistant", "timestamp": self._ts(), "sessionId": SESSION,
                           "message": {"role": "assistant", "model": "claude-test", "content": [{"type": "text", "text": text}]}})
        return self

    def add(self, files: list[str], added: list[str] | None = None, error: str | None = None, entry: str = "",
            section: str = "", tool: str = "add_to_canvas"):
        """One add call; `added` (unit ids) for a success, else `error` (the refusal's text)."""
        self.n += 1
        tid = f"toolu_{self.n:02d}"
        inp = {"project_uid": "P1", "set_uid": "S1",
               "plots": [{"plot": "scratch", "file": SCRATCH + f, "title": f"title of {f}"} for f in files]}
        if entry:
            inp.update(entry=entry, section=section)
        self.lines.append({"type": "assistant", "timestamp": self._ts(), "sessionId": SESSION,
                           "message": {"role": "assistant", "model": "claude-test",
                                       "content": [{"type": "tool_use", "id": tid, "name": TOOL + tool, "input": inp}]}})
        if added is not None:
            content = [{"type": "text", "text": json.dumps({"ok": True, "setUid": "S1", "page": "workbench", "added": added,
                                                            "units": len(added), "resolvedPops": []})}]
            err = False
        else:
            content, err = f"Error executing tool {tool}: HTTP 404: {error or 'Not found: /api/workbench/add'}", True
        self.lines.append({"type": "user", "timestamp": self._ts(), "sessionId": SESSION,
                           "message": {"role": "user", "content": [{"type": "tool_result", "tool_use_id": tid,
                                                                     "content": content, "is_error": err}]}})
        return self

    def write(self, d: pathlib.Path) -> pathlib.Path:
        p = d / f"{SESSION}.jsonl"
        p.write_text("".join(json.dumps(x) + "\n" for x in self.lines), encoding="utf-8")
        return p


def _http(code: int, body: dict) -> urllib.error.HTTPError:
    return urllib.error.HTTPError("http://x", code, "refused", {}, io.BytesIO(json.dumps(body).encode()))


class FakeCecelia:
    """The routes the script calls, in memory."""
    SECTION = re.compile(r"^### (s\d{2,}) · ", re.MULTILINE)

    def __init__(self):
        self.entries: dict[str, dict] = {}       # id → {title, content, versions: [text], backfill?}
        self.sources: dict[str, str] = {}
        self.units: list[dict] = []
        self.links: list[dict] = []
        self.late: set[str] = set()              # scratch files written after any call
        self.gone: set[str] = set()
        self.calls: list[tuple[str, dict]] = []
        self.next_id = 0

    def unit(self, uid: str, file: str, **kw) -> dict:
        u = {"id": uid, "kind": "interactive", "ref": "scratch", "at": "2026-12-18T05:00:00Z",
             "state": {"file": file}, **kw}
        self.units.append(u)
        return u

    def entry(self, title: str, content: str = "") -> str:
        self.next_id += 1
        eid = f"E{self.next_id}"
        self.entries[eid] = {"title": title, "content": content, "versions": []}
        return eid

    # ── reads ──
    def get(self, path: str, **q):
        if path == "/api/blackboard":
            return {"entries": [{"entryId": k, "title": e["title"], **({"backfill": e["backfill"]} if "backfill" in e else {})}
                                for k, e in reversed(self.entries.items())]}
        if path == "/api/blackboard/entry":
            e = self.entries[q["entryId"]]
            if "version" in q:
                return {"entry": {"content": e["versions"][int(q["version"]) - 1]}}
            return {"entry": {"content": e["content"], "versions": list(range(1, len(e["versions"]) + 1))}}
        if path == "/api/canvas/units":
            return {"units": [dict(u) for u in self.units], "kept": [], "links": [dict(lk) for lk in self.links]}
        raise AssertionError(path)

    # ── writes ──
    def _has_section(self, eid: str, sec: str) -> bool:
        return eid in self.entries and sec in self.SECTION.findall(self.entries[eid]["content"])

    def post(self, path: str, body: dict):
        self.calls.append((path, body))
        if path == "/api/blackboard/create":
            key = body["sourceKey"]
            if self.sources.get(key) in self.entries:
                return {"ok": True, "entryId": self.sources[key], "existing": True}
            eid = self.entry(body["title"], body["content"])
            self.entries[eid]["backfill"] = key.split(":", 1)[1]
            self.sources[key] = eid
            return {"ok": True, "entryId": eid}
        if path == "/api/blackboard/revise":
            e = self.entries[body["entryId"]]
            e["versions"].append(e["content"])
            e["content"] = body["content"]
            return {"ok": True}
        if path == "/api/canvas/add":
            assert self._has_section(body["entry"], body["section"]), "an add names a section the entry has"
            f = wb._scratch_rel(body["plots"][0]["file"])
            if f in self.gone:
                raise _http(422, {"error": f'plots[1]: "{f}" is not a figure … (it must exist …)', "code": "invalid_canvas_spec"})
            if f in self.late:
                raise _http(422, {"error": f"`{f}` was written after the call", "code": "written_after_call"})
            u = self.unit(f"B{len(self.units)}", f, at=body["at"], backfill=body["backfill"], entry=body["entry"],
                          section=body["section"])
            return {"ok": True, "added": [u["id"]]}
        if path == "/api/canvas/link":
            n = 0
            for lk in body["links"]:
                assert self._has_section(lk["entry"], lk["section"]), "a link names a section the entry has"
                u = next(x for x in self.units if x["id"] == lk["unitId"])
                if wb.resolves_to(u, self.links, self.entries) != (lk["entry"], lk["section"]):
                    self.links.append({"unitId": lk["unitId"], "entryId": lk["entry"], "section": lk["section"]})
                    n += 1
            return {"ok": True, "linked": n}
        raise AssertionError(path)

    def record(self) -> dict:
        return next(e for e in self.entries.values() if "backfill" in e)

    def thread(self, uid: str):
        u = next(x for x in self.units if x["id"] == uid)
        return wb.resolves_to(u, self.links, self.entries)


class BackfillTest(unittest.TestCase):
    def setUp(self):
        self.tmp = pathlib.Path(tempfile.mkdtemp())
        self.api = FakeCecelia()

    def run_on(self, t: Transcript, **kw) -> dict:
        return wb.run(t.write(self.tmp), self.api, **kw)

    def sections(self) -> dict[str, str]:
        text = self.api.record()["content"]
        parts = re.split(r"(?m)^(?=### s\d{2,} · )", text)
        return {m.group(1): p for p in parts if (m := re.match(r"### (s\d{2,}) · ", p))}

    def adds(self) -> list[dict]:
        return [b for p, b in self.api.calls if p == "/api/canvas/add"]

    def test_success_links_refusal_added_at_its_time(self):
        t = (Transcript().you("try the snug setting").add(["a/one.png"], added=["U1"]).say("one looks right")
             .you("now trim").add(["a/two.png"]).say("the route is gone").you("ok"))
        self.api.unit("U1", "a/one.png")
        out = self.run_on(t)
        secs = self.sections()
        self.assertEqual(list(secs), ["s01", "s02"])
        self.assertIn("> try the snug setting", secs["s01"])
        self.assertIn("> one looks right", secs["s01"])
        self.assertIn("Refused: Error executing tool add_to_canvas: HTTP 404", secs["s02"])
        self.assertIn("- `a/two.png` — added here", secs["s02"])
        bf = out["entryId"]
        self.assertEqual(self.api.thread("U1"), (bf, "s01"))                    # the existing unit is linked
        [add] = self.adds()
        call2 = [x for x in t.lines if x["type"] == "assistant" and "tool_use" in json.dumps(x)][1]
        self.assertEqual(add["at"], call2["timestamp"])                          # dated at the call
        self.assertEqual(add["backfill"], {"session": SESSION, "call": 2})
        self.assertEqual(self.api.thread(self.api.units[-1]["id"]), (bf, "s02"))

    def test_redrawn_or_gone_file_says_why(self):
        t = Transcript().you("go").add(["a/late.png", "a/gone.png"]).you("next")
        self.api.late.add("a/late.png")
        self.api.gone.add("a/gone.png")
        out = self.run_on(t)
        s = self.sections()["s01"]
        self.assertIn("- `a/late.png` — not added: written after the call", s)
        self.assertIn("- `a/gone.png` — not added: gone from scratch", s)
        self.assertEqual((out["adds"], out["refused"]), (0, 2))
        self.assertEqual(len(self.api.units), 0)

    def test_threaded_success_skipped_refused_one_kept(self):
        other = self.api.entry("Threshold", "### s01 · q\n")
        t = (Transcript().you("go").add(["a/x.png"], added=["U1"], entry=other, section="s01")
             .add(["a/y.png"], entry=other, section="s01", error="entry has no section").you("next"))
        self.api.unit("U1", "a/x.png", entry=other, section="s01")
        out = self.run_on(t)
        self.assertEqual(out["skipped"], [1])
        self.assertEqual(list(self.sections()), ["s02"])                        # s01 is in its own thread: a gap
        self.assertEqual(self.api.thread("U1"), (other, "s01"))
        self.assertEqual([a["plots"][0]["file"] for a in self.adds()], ["a/y.png"])   # as a unit stores it

    def test_refused_then_retried_not_added_and_refused_twice_added_once(self):
        other = self.api.entry("Threshold", "### s04 · q\n")
        t = (Transcript().you("go").add(["a/r.png"]).add(["a/twice.png"]).say("again").you("retry")
             .add(["a/r.png"], added=["U9"], entry=other, section="s04").add(["a/twice.png"]).you("ok"))
        self.api.unit("U9", "a/r.png", entry=other, section="s04")
        self.run_on(t)
        secs = self.sections()
        self.assertIn("- `a/r.png` — retried in Threshold s04", secs["s01"])
        self.assertIn("- `a/twice.png` — added in s04", secs["s02"])            # the latest refused call holds it
        self.assertIn("- `a/twice.png` — added here", secs["s04"])
        self.assertEqual([a["section"] for a in self.adds()], ["s04"])

    def test_rerun_after_growth_keeps_every_section_and_adds_nothing_twice(self):
        t = Transcript().you("go").add(["a/p.png"]).add(["a/q.png"], added=["U1"]).you("more")
        self.api.unit("U1", "a/q.png")
        self.run_on(t)
        first = dict(self.sections())
        # the session went on: p refused again, then retried successfully; a new figure refused
        t.add(["a/p.png"]).add(["a/p.png"], added=["U2"]).add(["a/new.png"]).you("done")
        self.api.unit("U2", "a/p.png")
        self.run_on(t)
        secs = self.sections()
        for k, v in first.items():
            self.assertEqual(secs[k].strip(), v.strip())                         # never rewritten
        self.assertEqual(list(secs), ["s01", "s02", "s03", "s04", "s05"])
        self.assertIn("- `a/p.png` — retried in s04", secs["s03"])               # the session's own retry
        self.assertEqual([a["plots"][0]["file"] for a in self.adds()], ["a/p.png", "a/new.png"])
        self.assertEqual(self.api.thread("U2"), (self.api.sources[f"backfill:{SESSION}"], "s04"))
        # refused once more with nothing after it: the backfill unit of s01 already holds it
        t.add(["a/p.png", "a/q.png"]).you("last")
        self.run_on(t)
        s6 = self.sections()["s06"]
        self.assertIn("- `a/p.png` — added in s01", s6)
        self.assertIn("- `a/q.png` — added here", s6)                            # q was never refused before
        self.assertEqual(len(self.adds()), 3)

    def test_rerun_after_entry_deleted_relinks_instead_of_adding(self):
        t = Transcript().you("go").add(["a/d.png"]).add(["a/d.png"]).add(["a/ok.png"], added=["U1"]).you("next")
        self.api.unit("U1", "a/ok.png")
        self.run_on(t)
        held = self.api.units[-1]
        self.assertEqual(held["backfill"]["call"], 2)                            # refused twice, added once
        old = self.api.sources[f"backfill:{SESSION}"]
        del self.api.entries[old]                                                # the user deleted the record
        out = self.run_on(t)
        new = out["entryId"]
        self.assertNotEqual(new, old)
        self.assertEqual(len(self.adds()), 1)                                    # nothing added again
        self.assertEqual(self.api.thread(held["id"]), (new, "s02"))              # linked to its own call's section
        self.assertEqual(self.api.thread("U1"), (new, "s03"))
        self.assertIn("- `a/d.png` — added in s02", self.sections()["s01"])

    def test_rerun_keeps_the_users_edit_and_nothing_new_changes_nothing(self):
        t = Transcript().you("go").add(["a/e.png"]).you("next")
        self.run_on(t)
        rec = self.api.record()
        rec["content"] = rec["content"].replace("added here", "added here (good one)")   # the user's edit
        n = len(self.api.calls)
        out = self.run_on(t)
        self.assertEqual(out["message"], "nothing new to backfill")
        self.assertEqual(len(self.api.calls), n)
        self.assertIn("(good one)", rec["content"])

    def test_deleted_section_stays_deleted_and_stated_placement_kept(self):
        t = Transcript().you("go").add(["a/f.png"]).add(["a/g.png"]).you("next")
        self.run_on(t)
        rec = self.api.record()
        rec["versions"].append(rec["content"])
        rec["content"] = re.sub(r"(?ms)^### s01 · .*?(?=^### s02)", "", rec["content"])   # the user removed s01
        t.add(["a/g.png"]).you("again")
        self.run_on(t)
        secs = self.sections()
        self.assertNotIn("s01", secs)                                            # in a snapshot: not written again
        self.assertIn("- `a/g.png` — added in s02", secs["s03"])                 # where the entry already put it
        self.assertEqual(len(self.adds()), 2)

    def test_an_unfinished_exchange_waits(self):
        t = Transcript().you("go").add(["a/h.png"]).say("here it is")
        out = self.run_on(t)
        self.assertEqual(out["pending"], [1])
        self.assertEqual(self.api.calls, [])
        t.you("thanks")
        self.assertEqual(self.run_on(t)["sections"], 1)

    def test_a_slash_command_ends_the_exchange_but_is_never_quoted_as_yours(self):
        command = "<command-message>workbench-backfill</command-message>\n<command-name>/workbench-backfill</command-name>"
        t = Transcript().you("go").add(["a/h.png"]).you(command).add(["a/i.png"]).you("<bash-input>ls</bash-input>")
        calls = wb.add_calls(wb.cr.events(str(t.write(self.tmp))))
        self.assertEqual([(c["you"], c["finished"]) for c in calls], [("go", True), ("", True)])

    def test_nothing_to_backfill_makes_no_entry(self):
        other = self.api.entry("Threshold", "### s01 · q\n")
        t = Transcript().you("go").add(["a/x.png"], added=["U1"], entry=other, section="s01").you("next")
        self.api.unit("U1", "a/x.png", entry=other, section="s01")
        out = self.run_on(t)
        self.assertIn("nothing to backfill", out["message"])
        self.assertEqual(self.api.calls, [])

    def test_dry_run_posts_nothing(self):
        t = Transcript().you("go").add(["a/one.png"], added=["U1"]).add(["a/two.png"]).you("next")
        self.api.unit("U1", "a/one.png")
        d = self.tmp / "dry"
        out = self.run_on(t, dry_run=d)
        self.assertEqual(self.api.calls, [])
        self.assertEqual((out["sections"], out["adds"], out["links"]), (2, 1, 1))
        plan = json.loads((d / "plan.json").read_text(encoding="utf-8"))
        self.assertEqual(plan["links"][0]["unitId"], "U1")
        self.assertIn("### s02 · ", (d / "entry.md").read_text(encoding="utf-8"))

    def test_resolves_through_a_link_when_its_own_entry_is_gone(self):
        u = {"id": "U1", "entry": "GONE", "section": "s01"}
        links = [{"unitId": "U1", "entryId": "B", "section": "s02"}, {"unitId": "U1", "entryId": "GONE2", "section": "s09"}]
        self.assertEqual(wb.resolves_to(u, links, {"B": "t"}), ("B", "s02"))
        self.assertEqual(wb.resolves_to(u, links, {"B": "t", "GONE": "t"}), ("GONE", "s01"))
        self.assertIsNone(wb.resolves_to(u, links, {}))


if __name__ == "__main__":
    unittest.main()
