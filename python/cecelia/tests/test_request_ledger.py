"""The request ledger's publishing half (`cecelia.effectiveness.request_ledger`,
docs/todo/REQUEST_LEDGER_PLAN.md P1b).

Pinned here:
- **One entry per ask, headed by its first merged PR,** its other PRs listed under it, then the newest
  record's scrubbed block (never its raw prompts); records with no ask, of another repo, or whose PR
  hasn't merged are not offered.
- **Only typed prompts:** a brief code wrote (judge-review's) or a `!` command is dropped from a stored
  record and the block rebuilt; an ask with nothing typed has no entry.
- **Nothing is public before the read:** a run writes a local draft; only `publish` pushes or opens a PR,
  with the draft as it was left, and an entry it can't read back or that leaks stops it whole.
- **One at a time:** a waiting draft or an open `requests/*` PR makes the run a no-op.
- **After the merge,** offered records whose entry survived become `published`, cut ones `withheld`,
  and a cut ask never comes back.
- **The backfill** writes one record per create, never a second for the same session, ask and branch.
- **Recovery:** each run adds a merged PR the guard didn't record, once, never from before the
  guard's first record (that past is `--backfill`'s) and never for an ask already cut.
- **`--dry-run`** writes nothing: no store change, no worktree, no push, no PR.

Git is real, in a temp repo with a bare `origin` (no network, no hooks); `gh` is a fake behind the
module's injectable `run` and `heads`, its JSON shaped like `gh pr list --json` output (the judge
tests' fixtures: `number`, `headRefName`, `title`, ISO `…Z` times). Transcripts reuse the P1a test's
builders (real line structure, made-up text).
"""
from __future__ import annotations

import datetime
import io
import json
import pathlib
import re
import subprocess
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness import areas
from cecelia.effectiveness import request_block as rb
from cecelia.effectiveness import request_ledger as rl
from cecelia.effectiveness import request_page as page
from cecelia.tests.test_request_block import OK_URL, bash, human, result, write

REPO = "example-org/example-repo"
_STATE = tempfile.TemporaryDirectory()
_env = mock.patch.dict("os.environ", {"CECELIA_EFFECTIVENESS_LOG": str(pathlib.Path(_STATE.name) / "events.jsonl")})


def setUpModule():
    _env.start()


def tearDownModule():
    _env.stop()
    _STATE.cleanup()


def git(*args: str, cwd: pathlib.Path) -> str:
    return subprocess.run(["git", *args], cwd=str(cwd), check=True, capture_output=True, text=True,
                          encoding="utf-8").stdout.strip()


def pr(number: int, branch: str, created: str, merged: str | None = "2026-11-21T03:00:00Z", state: str = "MERGED") -> dict:
    return {"number": number, "state": state, "headRefName": branch, "title": f"Change {number}",
            "createdAt": created, "mergedAt": merged, "headRefOid": "a" * 40,
            "mergeCommit": {"oid": "b" * 40} if merged else None}


class FakeGh:
    """`heads` and `run` for the module: git runs for real, `gh` answers from `prs` / `open`."""

    def __init__(self, prs: list[dict], open_prs: list[dict] | None = None):
        self.prs, self.open, self.calls, self.created = prs, open_prs or [], [], []
        self.create_fails = False

    def heads(self, branch: str, cwd=None, state: str = "merged", prefix: str | None = None):
        self.calls.append(("heads", branch, state, prefix))
        if prefix is not None:
            return [p for p in (self.prs + self.open if state == "all" else self.open) if p["headRefName"].startswith(prefix)]
        return [p for p in self.prs if p["headRefName"] == branch and (state == "all" or p["state"] == state.upper())]

    def run(self, cmd, *, cwd=None, input=None, check=True):
        self.calls.append(tuple(cmd[:3]))
        if cmd[0] == "gh" and cmd[1:3] == ["pr", "create"]:
            if self.create_fails:
                raise RuntimeError("gh pr create exited 1: HTTP 502")
            self.created.append({"head": cmd[cmd.index("--head") + 1], "body": input})
            return subprocess.CompletedProcess(cmd, 0, "https://github.com/example-org/example-repo/pull/900\n", "")
        if cmd[0] == "gh" and cmd[1:3] == ["pr", "view"]:
            hit = next((p for p in self.prs if p["number"] == int(cmd[3])), None)
            return subprocess.CompletedProcess(cmd, 0 if hit else 1, json.dumps(hit), "")
        assert cmd[0] == "git", cmd
        return rl.default_run(cmd, cwd=cwd, input=input, check=check)


class LedgerBase(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.dir = pathlib.Path(tmp.name)
        self.store = self.dir / "state" / "requests"
        self.origin = self.dir / "origin.git"
        self.repo = self.dir / "checkout"
        git("init", "--quiet", "--bare", "-b", "main", str(self.origin), cwd=self.dir)
        git("clone", "--quiet", str(self.origin), str(self.repo), cwd=self.dir)
        (self.dir / "nohooks").mkdir()
        for k, v in (("user.name", "Test"), ("user.email", "test@example.invalid"), ("commit.gpgsign", "false"),
                     ("core.hooksPath", str(self.dir / "nohooks"))):
            git("config", k, v, cwd=self.repo)
        (self.repo / "README.md").write_text("x\n", encoding="utf-8")
        git("add", "README.md", cwd=self.repo)
        git("commit", "--quiet", "-m", "init", cwd=self.repo)
        git("push", "--quiet", "origin", "HEAD:main", cwd=self.repo)

    def record(self, session: str, ask: str, captured: str, branch: str, block: str = "", *,
               repo: str = REPO, status: str = "pending", prompts: str = "raw prompt text") -> pathlib.Path:
        path = rb.record_path(self.store, repo, session, ask, captured)
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(json.dumps({
            "repo": repo, "branch": branch, "session": session, "ask": ask, "captured": captured, "cwd": "",
            "status": status, "approvals": [{"ts": ask, "text": "go ahead"}],
            "prompts": [{"ts": ask, "text": prompts}] if ask else [],
            "block": block or f"{rb.HEADING}\n\n**{ask}**\n\n> scrubbed ask of {session}\n"}), encoding="utf-8")
        return path

    def generate(self, gh: FakeGh, **kw) -> tuple[int, str]:
        out = io.StringIO()
        kw.setdefault("today", datetime.date(2026, 12, 1))
        kw.setdefault("home", self.dir / "claude")   # never the real ~/.claude
        rc = rl.generate(store=self.store, repo_dir=str(self.repo), repo=REPO, heads=gh.heads, run=gh.run,
                         out=out, **kw)
        return rc, out.getvalue()

    def publish(self, gh: FakeGh, day: str = "2026-12-01", edit=lambda text: text, kind: str = "draft") -> tuple[int, str]:
        """`edit` the waiting draft as the maintainer would, then publish it."""
        path = rl.draft_path(self.store, kind)
        path.write_text(edit(path.read_text(encoding="utf-8")), encoding="utf-8")
        out = io.StringIO()
        rc = rl.publish(store=self.store, repo_dir=str(self.repo), repo=REPO, heads=gh.heads, run=gh.run, uids=(),
                        today=datetime.date.fromisoformat(day), out=out)
        return rc, out.getvalue()

    def statuses(self) -> dict[str, str]:
        return {pathlib.Path(r["_path"]).name: r["status"] for r in rb.records(self.store)}

    def origin_file(self, branch: str, name: str = "2026-11.md") -> str:
        return git("show", f"{branch}:docs/requests/{name}", cwd=self.origin)


class EntriesTest(LedgerBase):
    def test_one_entry_per_ask_with_all_its_prs_and_the_newest_block(self):
        old = self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a", f"{rb.HEADING}\n\n> old block\n")
        new = self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T050000Z", "feat/b", f"{rb.HEADING}\n\n> new block\n")
        self._with_prompts(old, "old block")
        self._with_prompts(new, "new block, at /mnt/share/x")
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z"), pr(12, "feat/b", "2026-11-20T05:01:00Z")])
        rc, out = self.generate(gh, dry_run=True)
        self.assertEqual(rc, 0)
        self.assertEqual(out.count("<!-- request: s1/2026-11-20T01:00:00.000Z -->"), 1)
        self.assertIn("> new block", out)
        self.assertNotIn("old block", out)
        self.assertNotIn("go ahead", out)          # never `approvals`
        self.assertIn("### #11 Change 11 (merged 21 Nov)\n\n- also #12 Change 12 (merged 21 Nov)\n\n**", out)
        self.assertIn("> new block, at <path>", out)   # scrubbed today, from the raw prompts
        self.assertNotIn("/mnt/share", out)

    def test_entries_follow_the_merge_dates_not_the_asks(self):
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        self.record("s2", "2026-11-21T01:00:00.000Z", "20261121T013000Z", "feat/b")
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z", "2026-11-25T00:00:00Z"),
                     pr(12, "feat/b", "2026-11-21T01:31:00Z", "2026-11-22T00:00:00Z")])
        rc, out = self.generate(gh, dry_run=True)
        self.assertLess(out.index("### #12 Change 12"), out.index("### #11 Change 11"))

    def _with_prompts(self, path: pathlib.Path, *texts: str) -> None:
        rec = json.loads(path.read_text(encoding="utf-8"))
        rec["prompts"] = [{"ts": f"2026-11-20T01:0{i}:00.000Z", "text": t} for i, t in enumerate(texts)]
        path.write_text(json.dumps(rec), encoding="utf-8")

    def test_a_judge_brief_or_a_shell_command_is_not_an_ask(self):
        brief = ("Work bug B49 (`fanout-d630dc1a`) from the weekly judge record of 2026-12-01 "
                 "(`/state/judge-runs/2026-12-01.json`).\n\nWhere: `a.jl:3`")
        only = self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        self._with_prompts(only, brief, "<bash-input>pixi run park</bash-input>")
        mixed = self.record("s2", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/b")
        self._with_prompts(mixed, brief, "the fix also needs the legend renamed")
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z"), pr(12, "feat/b", "2026-11-20T01:31:00Z")])
        offer = rl.entries(rb.records(self.store), rl.PrFinder(gh.heads, gh.run, None), REPO, uids=())
        self.assertEqual([e.key for e in offer], ["s2/2026-11-20T01:00:00.000Z"])
        self.assertIn("> the fix also needs the legend renamed", offer[0].item().plain())
        self.assertNotIn("judge record", offer[0].item().plain())

    def test_a_block_withheld_for_an_unknown_uid_is_rebuilt(self):
        path = self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a", f"{rb.HEADING}\n\n{rb.WITHHELD}\n")
        self._with_prompts(path, "the data is in Zq4Rt8 on the other box")
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z")])
        [entry] = rl.entries(rb.records(self.store), rl.PrFinder(gh.heads, gh.run, None), REPO, uids=())
        self.assertIn("> the data is in <uid> on the other box", entry.item().plain())
        self.assertNotIn(rb.WITHHELD, entry.item().plain())

    def test_a_stored_block_todays_check_flags_is_rebuilt(self):
        path = self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a",
                           f"{rb.HEADING}\n\n> check /mnt/staging/Lab/someone\n")
        self._with_prompts(path, "check /mnt/staging/Lab/someone")
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z")])
        [entry] = rl.entries(rb.records(self.store), rl.PrFinder(gh.heads, gh.run, None), REPO, uids=())
        self.assertIn("> check <path>", entry.item().plain())

    def test_records_with_no_ask_another_repo_or_no_merged_pr_are_skipped(self):
        self.record("s1", "", "20261120T013000Z", "feat/a")
        self.record("s2", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/b", repo="other/repo")
        self.record("s3", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/c")   # still open
        self.record("s4", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/d")   # reused branch: old PR only
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z"), pr(12, "feat/b", "2026-11-20T01:31:00Z"),
                     pr(13, "feat/c", "2026-11-20T01:31:00Z", None, "OPEN"), pr(14, "feat/d", "2026-10-01T00:00:00Z")])
        rc, out = self.generate(gh, dry_run=True)
        self.assertEqual(rc, 0)
        self.assertNotIn("<!-- request:", out)
        self.assertIn("no pending ask with a merged PR", out)

    def test_a_month_of_asks_is_offered_whole(self):
        for i in range(65):
            self.record(f"s{i:02d}", f"2026-11-{10 + i // 10:02d}T0{i % 10}:00:00.000Z", "20261101T000000Z", f"feat/{i}")
        gh = FakeGh([pr(100 + i, f"feat/{i}", "2026-11-02T00:00:00Z") for i in range(65)])
        rc, out = self.generate(gh, dry_run=True)
        keys = [line for line in out.splitlines() if line.startswith("<!-- request:")]
        self.assertEqual((len(keys), len(set(keys))), (65, 65))
        self.assertEqual(keys[0], "<!-- request: s00/2026-11-10T00:00:00.000Z -->")

    def test_a_backfilled_record_with_no_branch_matches_by_pr_number(self):
        path = self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "")
        rec = json.loads(path.read_text(encoding="utf-8"))
        path.write_text(json.dumps({**rec, "pr": 11}), encoding="utf-8")
        rc, out = self.generate(FakeGh([pr(11, "feat/x", "2026-11-20T01:31:00Z")]), dry_run=True)
        self.assertIn("### #11 Change 11", out)


class RunTest(LedgerBase):
    def test_dry_run_touches_nothing(self):
        path = self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        before = path.read_bytes()
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z")])
        rc, out = self.generate(gh, dry_run=True)
        self.assertEqual(rc, 0)
        self.assertIn("### #11 Change 11", out)
        self.assertFalse(rl.draft_path(self.store).exists())
        self.assertEqual(path.read_bytes(), before)
        self.assertFalse(rl.offered_path(self.store).exists())
        self.assertEqual(gh.created, [])
        self.assertFalse([c for c in gh.calls if c[0] in ("git", "gh")], gh.calls)   # only reads through `heads`
        self.assertEqual(git("branch", "--list", "requests/*", cwd=self.origin), "")

    def test_an_open_ledger_pr_makes_the_run_a_no_op(self):
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z")],
                    open_prs=[pr(800, "requests/2026-11-24", "2026-11-24T00:00:00Z", None, "OPEN")])
        rc, out = self.generate(gh)
        self.assertEqual(rc, 0)
        self.assertIn("#800 (requests/2026-11-24) is still open", out)
        self.assertEqual(gh.created, [])
        self.assertEqual(git("branch", "--list", "requests/*", cwd=self.origin), "")
        self.assertEqual(set(self.statuses().values()), {"pending"})

    def test_an_open_offer_on_any_branch_makes_the_run_a_no_op(self):
        # entries offered from a branch outside requests/ (the first batch rode in a fix/ PR) are still
        # pending while it is open: a second ledger PR would offer them again, and both merging doubles them
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        rl.offered_path(self.store).write_text(json.dumps(
            {"fix/ledger": {"keys": ["s1/2026-11-20T01:00:00.000Z"], "records": [], "texts": {}}}), encoding="utf-8")
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z"),
                     pr(700, "fix/ledger", "2026-11-24T00:00:00Z", None, "OPEN")])
        rc, out = self.generate(gh)
        self.assertEqual(rc, 0)
        self.assertIn("fix/ledger is still open", out)
        self.assertEqual(gh.created, [])
        self.assertEqual(set(self.statuses().values()), {"pending"})

    def test_a_run_writes_a_draft_here_and_nothing_public(self):
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z")])
        rc, out = self.generate(gh)
        self.assertEqual(rc, 0, out)
        self.assertIn("<!-- request: s1/2026-11-20T01:00:00.000Z -->", rl.draft_path(self.store).read_text(encoding="utf-8"))
        self.assertEqual(gh.created, [])
        self.assertEqual(git("branch", "--list", "requests/*", cwd=self.origin), "")
        self.assertIn(str(rl.draft_path(self.store)), rl.waiting_line(self.store))
        rl.draft_path(self.store).write_text("half read", encoding="utf-8")
        self.assertIn("a draft is waiting", self.generate(gh)[1])
        self.assertEqual(rl.draft_path(self.store).read_text(encoding="utf-8"), "half read")   # never rebuilt

    def test_publish_opens_one_ledger_pr_from_its_own_worktree(self):
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z")])
        self.generate(gh)
        rc, out = self.publish(gh)
        self.assertEqual(rc, 0, out)
        self.assertEqual([c["head"] for c in gh.created], ["requests/2026-12-01"])
        text = self.origin_file("requests/2026-12-01")
        self.assertTrue(text.startswith("# Requests, November 2026\n"))
        self.assertIn('<summary><a href="https://github.com/example-org/example-repo/pull/11">#11</a> Change 11 · 21 Nov</summary>', text)
        self.assertIn("<!-- request: s1/2026-11-20T01:00:00.000Z -->", text)
        self.assertEqual(git("status", "--porcelain", cwd=self.repo), "")   # the checkout is untouched
        self.assertEqual(len(git("worktree", "list", cwd=self.repo).splitlines()), 1)   # its worktree is gone
        offered = json.loads(rl.offered_path(self.store).read_text(encoding="utf-8"))
        self.assertEqual(offered["requests/2026-12-01"]["keys"], ["s1/2026-11-20T01:00:00.000Z"])
        self.assertIsNone(rl.waiting_line(self.store))

    def test_an_entry_cut_from_the_draft_is_never_public_and_never_comes_back(self):
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a", prompts="keep this")
        self.record("s2", "2026-11-21T01:00:00.000Z", "20261121T013000Z", "feat/b", prompts="cut this")
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z"), pr(12, "feat/b", "2026-11-21T01:31:00Z")])
        self.generate(gh)
        rc, out = self.publish(gh, edit=lambda text: re.sub(r"### #12.*?s2/\S+ -->\n", "", text, flags=re.S))
        self.assertIn("1 kept, 0 rewritten, 1 cut of 2", out)
        text = self.origin_file("requests/2026-12-01")
        self.assertIn("keep this", text)
        self.assertNotIn("cut this", text)
        self.assertEqual(sorted(self.statuses().values()), ["pending", "withheld"])
        rl.offered_path(self.store).unlink()
        self.record("s2", "2026-11-21T01:00:00.000Z", "20261122T013000Z", "feat/c", prompts="cut this")   # the session's next PR
        self.generate(FakeGh([*gh.prs, pr(13, "feat/c", "2026-11-22T01:31:00Z")]))
        self.assertNotIn("cut this", rl.draft_path(self.store).read_text(encoding="utf-8"))

    def test_a_draft_that_leaks_or_cant_be_read_back_publishes_nothing(self):
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z")])
        self.generate(gh)
        draft = rl.draft_path(self.store).read_text(encoding="utf-8")
        for edit, why in ((lambda _: draft.replace("raw prompt text", "mail someone@example.org"), "must not be public"),
                          (lambda _: draft.replace("<!-- request: s1/2026-11-20T01:00:00.000Z -->", ""), "has lost its"),
                          (lambda _: draft.replace("-->", "-->\n").replace("request: s1/", "request: s9/"), "was not made with")):
            rc, out = self.publish(gh, edit=edit)
            self.assertEqual(rc, 1)
            self.assertIn(why, out)
        self.assertEqual(gh.created, [])
        self.assertEqual(git("branch", "--list", "requests/*", cwd=self.origin), "")
        self.assertEqual(set(self.statuses().values()), {"pending"})
        self.assertEqual(self.publish(gh, edit=lambda _: draft)[0], 0)   # the draft is still there to put right

    def test_a_create_that_failed_here_is_published_again_from_the_same_draft(self):
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        prs = [pr(11, "feat/a", "2026-11-20T01:31:00Z")]
        gh = FakeGh(prs)
        self.generate(gh)
        gh.create_fails = True
        with self.assertRaises(RuntimeError):
            self.publish(gh)
        opened = FakeGh([*prs, pr(900, "requests/2026-12-01", "2026-12-01T00:00:00Z", None, "OPEN")])
        self.assertIn("requests/2026-12-01 is still open", self.publish(opened)[1])   # it opened after all
        self.assertEqual(opened.created, [])
        never = FakeGh(prs)   # GitHub has no such PR: the same draft, over the branch left behind
        self.assertEqual(self.publish(never)[0], 0)
        self.assertEqual([c["head"] for c in never.created], ["requests/2026-12-01"])

    def test_a_create_that_failed_here_and_merged_is_not_published_twice(self):
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        prs = [pr(11, "feat/a", "2026-11-20T01:31:00Z")]
        gh = FakeGh(prs)
        self.generate(gh)
        gh.create_fails = True
        with self.assertRaises(RuntimeError):
            self.publish(gh)
        git("fetch", "--quiet", "origin", cwd=self.repo)
        git("push", "--quiet", "origin", "origin/requests/2026-12-01:main", cwd=self.repo)
        merged = pr(900, "requests/2026-12-01", "2026-12-01T00:00:00Z")
        merged["mergeCommit"] = {"oid": git("rev-parse", "origin/requests/2026-12-01", cwd=self.repo)}
        after = FakeGh([*prs, merged])
        rc, out = self.publish(after, day="2026-12-02")
        self.assertEqual((rc, after.created), (0, []), out)
        self.assertIn("1 entries of this draft were published or cut already", out)
        self.assertIsNone(rl.waiting_line(self.store))


class ReformatTest(LedgerBase):
    OLD = ("# Requests, November 2026\n\nold header\n\n### #11 Gate names (merged 20 Nov)\n\n- also #12 More (merged 21 Nov)\n\n"
           "**2026-11-20 12:00**\n\n> GET <path> failed\n\n**2026-11-20 12:05**\n\n> ok. build.\n\n<!-- request: s1/a -->\n\n"
           "### #13 Another (merged 22 Nov)\n\n**2026-11-21 12:00**\n\n> check QzTRYL\n\n<!-- request: s2/b -->\n")

    def setUp(self):
        super().setUp()
        (self.repo / rl.LEDGER_DIR).mkdir(parents=True)
        (self.repo / rl.LEDGER_DIR / "2026-11.md").write_text(self.OLD, encoding="utf-8")
        self.push("old ledger")
        self.published = self.record("s2", "b", "20261121T013000Z", "feat/b", status="published")

    def push(self, message: str) -> None:
        git("add", "docs", cwd=self.repo)
        git("commit", "--quiet", "-m", message, cwd=self.repo)
        git("push", "--quiet", "origin", "HEAD:main", cwd=self.repo)

    def reformat(self, gh: FakeGh) -> str:
        out = io.StringIO()
        self.assertEqual(rl.reformat(store=self.store, repo_dir=str(self.repo), repo=REPO, heads=gh.heads, run=gh.run,
                                     uids=(), out=out), 0, out.getvalue())
        return out.getvalue()

    def test_the_published_months_come_back_folded_without_what_was_cut(self):
        gh = FakeGh([])
        self.reformat(gh)
        draft = rl.draft_path(self.store, "reformat").read_text(encoding="utf-8")
        self.assertLess(draft.index("### #13"), draft.index("### #11"))   # the one to check is first
        self.assertIn("- #11 2026-11-20 12:05: ok. build.", draft)
        rc, out = self.publish(gh, kind="reformat", edit=lambda text: re.sub(r"### #13.*?s2/b -->\n", "", text, flags=re.S))
        self.assertEqual(rc, 0, out)
        text = self.origin_file("requests/2026-12-01")
        self.assertIn("> GET &lt;path> failed", text)   # GitHub would drop `<path>` as an unknown tag
        self.assertIn('- also <a href="https://github.com/example-org/example-repo/pull/12">#12</a> More · 21 Nov', text)
        for gone in ("old header", "ok. build.", "QzTRYL", "### "):
            self.assertNotIn(gone, text)
        self.assertEqual(list(self.statuses().values()), ["withheld"])

    def test_the_page_keeps_merge_order_and_never_shows_which_entries_were_marked(self):
        gh = FakeGh([])
        with unittest.mock.patch.object(rl, "area_of", return_value="Viewer"):
            self.reformat(gh)
        self.assertEqual(self.publish(gh, kind="reformat")[0], 0)
        text = self.origin_file("requests/2026-12-01")
        self.assertLess(text.index("#11</a>"), text.index("#13</a>"))   # the draft had the marked #13 first
        self.assertNotIn(page.FLAGGED, text)

    def test_a_month_file_that_changed_since_the_draft_is_not_overwritten(self):
        gh = FakeGh([])
        self.reformat(gh)
        with open(self.repo / rl.LEDGER_DIR / "2026-11.md", "a", encoding="utf-8") as f:
            f.write("\n### #14 New (merged 23 Nov)\n\n> x\n\n<!-- request: s3/c -->\n")
        self.push("a later entry")
        rc, out = self.publish(gh, kind="reformat")
        self.assertEqual((rc, gh.created), (1, []))
        self.assertIn("changed since this draft was made", out)

    def test_new_entries_wait_for_the_reformat(self):
        self.record("s4", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z")])
        self.generate(gh)
        rc, out = self.publish(gh)
        self.assertEqual((rc, gh.created), (1, []))
        self.assertIn("publish the reformat first", out)


class ConsoleLineTest(unittest.TestCase):
    def test_the_agents_pane_says_a_draft_waits(self):
        from cecelia.effectiveness import console
        draft = rl.draft_path(rb.store_dir())
        self.assertIsNone(console.ledger_line())
        draft.write_text("x", encoding="utf-8")
        self.addCleanup(draft.unlink)
        state = console.DashboardState()
        state.ledger = console.ledger_line()
        shown = console.render_dashboard(state, pathlib.Path("events.jsonl"), width=400, height=40, use_colour=False, agents_only=True)
        self.assertIn(f"request ledger to read: {draft}", shown)


class PrFilesTest(LedgerBase):
    def test_a_squash_and_a_merge_commit_both_give_their_pr_its_files(self):
        def commit(name: str, *message: str) -> None:
            (self.repo / name).write_text("x\n", encoding="utf-8")
            git("add", name, cwd=self.repo)
            git("commit", "--quiet", *message, cwd=self.repo)

        commit("a.py", "-m", "Squashed (#11)")
        git("checkout", "--quiet", "-b", "feat/b", cwd=self.repo)
        commit("b.py", "-m", "work")
        git("checkout", "--quiet", "main", cwd=self.repo)
        git("merge", "--quiet", "--no-ff", "-m", "Merge pull request #12 from example-org/feat/b", "feat/b", cwd=self.repo)
        files = areas.pr_files(repo=self.repo, by_number=True)
        self.assertEqual({n: [f["path"] for f in fs] for n, fs in files.items()}, {"11": ["a.py"], "12": ["b.py"]})


class PageTest(unittest.TestCase):
    def item(self, key: str, n: int, body: str = "> x") -> page.Item:
        return page.Item(key, f"#{n} Title {n} (merged 1 Dec)", [], body)

    def test_new_entries_join_their_area_and_leave_the_others_as_they_were(self):
        first = page.add_entries("", "# H\n", [self.item("a", 1), self.item("b", 2)], {"a": "Viewer", "b": "Dev process"}, REPO)
        self.assertLess(first.index("## Dev process"), first.index("## Viewer"))
        second = page.add_entries(first, "# H\n", [self.item("c", 3)], {"c": "Viewer"}, REPO)
        self.assertEqual(list(page.published(second)), ["b", "a", "c"])
        self.assertEqual(second.count("## Viewer"), 1)
        self.assertEqual(page.published(second)["a"], page.published(first)["a"])

    def test_a_prompt_cant_close_its_own_fold(self):
        text = page.add_entries("", "# H\n", [self.item("a", 1, "> </details>\n> `<b>` stays"), self.item("b", 2)],
                                {"a": "Viewer", "b": "Viewer"}, REPO)
        self.assertIn("> &lt;/details>", text)
        self.assertIn("`<b>` stays", text)
        self.assertEqual(list(page.published(text)), ["a", "b"])

    def test_only_prompts_that_ask_for_nothing_are_noise(self):
        for said in ("ok. build.", "what's the plan going forward", "[Request interrupted by user]", "commit pr. watch ci",
                     "[pasted]", "work through this whole arc autonomously."):
            self.assertTrue(page.is_noise(said), said)
        for said in ("ok. do v3", "drop it", "is there another option to allow this on ubuntu", "single by default",
                     "yes put the two back.", "[screenshot] this looks odd", "can we fix the open issues"):
            self.assertFalse(page.is_noise(said), said)

    def test_an_ask_of_nothing_but_noise_keeps_its_prompts(self):
        body = "**2026-11-20 12:00**\n\n> ok. build.\n\n**2026-11-20 12:01**\n\n> [Request interrupted by user]"
        kept, dropped = page.trim(body)
        self.assertEqual(kept, "**2026-11-20 12:00**\n\n> ok. build.")
        self.assertEqual(dropped, ["2026-11-20 12:01: [Request interrupted by user]"])

    def test_what_to_check(self):
        self.assertEqual(page.checks("on the Blue Box for x", ["blue box"]), ["blue box"])
        self.assertEqual(page.checks("project QzTRYL, qc/Abc-<path>, day3.czi"), ["Abc-<path>", "QzTRYL", "day3.czi"])
        self.assertEqual(page.checks("GitHub shows Viewer and <path> for the plot"), [])
        self.assertEqual(page.checks("on <host>, fe80::1 or 10.1.x.x, at 12:30:45 on 0.2.15"), ["<host>", "fe80::1", "10.1.x.x"])

    def test_likely_names_are_checked(self):
        words = {"Alice", "Julia", "Mark", "mark", "ask", "with", "about", "and", "the", "plot", "talked"}
        self.assertEqual(page.checks("ask alice about the Julia plot. Talked with Nguyen and mark", (), words), ["alice", "Nguyen"])
        kw = dict(title="T", terms=[], terms_file="f")
        item = self.item("a", 1, "> ask alice")
        self.assertIn("**Check:** `alice`", page.draft([item], {"a": "Viewer"}, [], words=words, **kw))
        self.assertIn("names weren't looked for", page.draft([item], {"a": "Viewer"}, [], **kw))


class SettleTest(LedgerBase):
    def test_after_the_merge_kept_entries_publish_and_a_cut_one_never_comes_back(self):
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        self.record("s2", "2026-11-21T01:00:00.000Z", "20261121T013000Z", "feat/b")
        prs = [pr(11, "feat/a", "2026-11-20T01:31:00Z"), pr(12, "feat/b", "2026-11-21T01:31:00Z")]
        gh = FakeGh(prs)
        self.generate(gh)
        self.assertEqual(self.publish(gh)[0], 0)
        # the maintainer cuts s2's entry, adds a keyless note, and merges
        text = self.origin_file("requests/2026-12-01")
        kept = text.split("<details>")
        cut = "<details>".join(part for part in kept if "s2/" not in part)
        (self.repo / "docs" / "requests").mkdir(parents=True)
        (self.repo / "docs" / "requests" / "2026-11.md").write_text(cut + "\n<details>\n<summary>a note</summary>\n\nno key here\n\n</details>\n", encoding="utf-8")
        git("add", "docs", cwd=self.repo)
        git("commit", "--quiet", "-m", "ledger", cwd=self.repo)
        git("push", "--quiet", "origin", "HEAD:main", cwd=self.repo)
        ledger = pr(900, "requests/2026-12-01", "2026-12-01T00:00:00Z", "2026-12-02T00:00:00Z")
        ledger["mergeCommit"] = {"oid": git("rev-parse", "HEAD", cwd=self.repo)}
        prs.append(ledger)
        # a later PR of the cut ask
        self.record("s2", "2026-11-21T01:00:00.000Z", "20261125T013000Z", "feat/c")
        prs.append(pr(13, "feat/c", "2026-11-25T01:31:00Z"))
        rc, out = self.generate(FakeGh(prs), today=datetime.date(2026, 12, 8))
        self.assertEqual(rc, 0, out)
        self.assertEqual(self.statuses(), {
            "20261120T010000Z--20261120T013000Z.json": "published",
            "20261121T010000Z--20261121T013000Z.json": "withheld",
            "20261121T010000Z--20261125T013000Z.json": "withheld"})
        self.assertIn("warning: 1 entries in '# Requests, November 2026' have no request key", out)
        self.assertIn("settled requests/2026-12-01: 1 kept, 0 rewritten, 1 cut of 2", out)
        self.assertIn("no pending ask with a merged PR", out)   # nothing comes back
        self.assertEqual(json.loads(rl.offered_path(self.store).read_text(encoding="utf-8")), {})

    def _offer_and_merge(self, edit=lambda text: text, *, fetched: bool = True) -> list[dict]:
        """Open a ledger PR for two asks, then merge `edit(its file)` into origin/main (or, with
        `fetched=False`, leave the local origin/main behind it, as a failed fetch does)."""
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        self.record("s2", "2026-11-21T01:00:00.000Z", "20261121T013000Z", "feat/b")
        prs = [pr(11, "feat/a", "2026-11-20T01:31:00Z"), pr(12, "feat/b", "2026-11-21T01:31:00Z")]
        self.generate(FakeGh(prs))
        self.assertEqual(self.publish(FakeGh(prs))[0], 0)
        merged = edit(self.origin_file("requests/2026-12-01"))
        (self.repo / "docs" / "requests").mkdir(parents=True)
        (self.repo / "docs" / "requests" / "2026-11.md").write_text(merged, encoding="utf-8")
        git("add", "docs", cwd=self.repo)
        git("commit", "--quiet", "-m", "ledger", cwd=self.repo)
        oid = git("rev-parse", "HEAD", cwd=self.repo)
        git("push", "--quiet", "origin", "HEAD:main", cwd=self.repo)
        if not fetched:   # the checkout's origin/main stays at the commit before the merge
            git("update-ref", "refs/remotes/origin/main", "HEAD~1", cwd=self.repo)
        ledger = pr(900, "requests/2026-12-01", "2026-12-01T00:00:00Z", "2026-12-02T00:00:00Z")
        ledger["mergeCommit"] = {"oid": oid}
        return prs + [ledger]

    def test_a_merged_ledger_the_local_ref_lacks_waits_instead_of_reading_as_all_cut(self):
        prs = self._offer_and_merge(fetched=False)
        gh = FakeGh(prs)
        real = gh.run
        gh.run = lambda cmd, **kw: (subprocess.CompletedProcess(cmd, 1, "", "offline")
                                    if cmd[:2] == ["git", "fetch"] else real(cmd, **kw))
        rc, out = self.generate(gh, today=datetime.date(2026, 12, 8))
        self.assertEqual(rc, 0, out)
        self.assertEqual(set(self.statuses().values()), {"pending"})
        self.assertIn("settling waits", out)
        self.assertIn("requests/2026-12-01", json.loads(rl.offered_path(self.store).read_text(encoding="utf-8")))

    def test_a_rewritten_entry_publishes_and_is_counted_as_rewritten(self):
        prs = self._offer_and_merge(lambda text: text.replace("Change 12", "Change twelve"))
        rc, out = self.generate(FakeGh(prs), today=datetime.date(2026, 12, 8))
        self.assertEqual(rc, 0, out)
        self.assertEqual(set(self.statuses().values()), {"published"})
        self.assertIn("settled requests/2026-12-01: 1 kept, 1 rewritten, 0 cut of 2", out)

    def test_a_ledger_pr_closed_unmerged_leaves_its_records_pending(self):
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        prs = [pr(11, "feat/a", "2026-11-20T01:31:00Z")]
        self.generate(FakeGh(prs))
        self.assertEqual(self.publish(FakeGh(prs))[0], 0)
        prs.append(pr(900, "requests/2026-12-01", "2026-12-01T00:00:00Z", None, "CLOSED"))
        gh = FakeGh(prs)
        rc, out = self.generate(gh, today=datetime.date(2026, 12, 8))
        self.assertEqual(set(self.statuses().values()), {"pending"})
        self.assertIn("### #11 Change 11", rl.draft_path(self.store).read_text(encoding="utf-8"))   # offered again


class MergedPrHeadsTest(unittest.TestCase):
    def ask(self, *args, **kw) -> tuple[list[str], list[dict] | None]:
        from cecelia.effectiveness import git_context
        listed = [pr(800, "requests/2026-11-24", "2026-11-24T00:00:00Z", None, "OPEN"),
                  pr(801, "requests-cleanup", "2026-11-24T00:00:00Z", None, "OPEN")]   # `head:` is a word prefix
        seen = []

        def fake(cmd, **_):
            seen.extend(cmd)
            return subprocess.CompletedProcess(cmd, 0, json.dumps(listed), "")
        with mock.patch.object(git_context.shutil, "which", return_value="gh"), \
                mock.patch.object(git_context.subprocess, "run", fake):
            return seen, git_context.merged_pr_heads(*args, **kw)

    def test_the_prefix_mode_searches_and_keeps_only_that_prefix(self):
        cmd, prs = self.ask("", state="open", prefix=rl.REQUESTS_PREFIX)
        self.assertIn("head:requests/", cmd)
        self.assertNotIn("--head", cmd)
        self.assertEqual([p["number"] for p in prs], [800])

    def test_the_branch_mode_is_unchanged_and_asks_for_the_ledger_fields(self):
        cmd, prs = self.ask("feat/a")
        self.assertEqual(cmd[cmd.index("--head") + 1], "feat/a")
        self.assertEqual(cmd[cmd.index("--state") + 1], "merged")
        self.assertTrue({"title", "createdAt", "mergedAt", "headRefOid", "mergeCommit"}
                        <= set(cmd[cmd.index("--json") + 1].split(",")))
        self.assertEqual(len(prs), 2)


class BackfillTest(LedgerBase):
    def transcript(self, home: pathlib.Path) -> pathlib.Path:
        stem = re.sub(r"[^A-Za-z0-9]", "-", str(self.dir))
        sid = "5f0c2a7e-1b3d-4e8f-9a6b-0c1d2e3f4a5b"
        return write(home / "projects" / f"{stem}-checkout" / f"{sid}.jsonl", [
            human("2026-11-20T01:00:00.000Z", "the sidebar toggle hides the wrong panel"),
            bash("2026-11-20T01:30:00.000Z", "toolu_a", "gh pr create --head feat/a --title 'Fix it' --body-file b.md"),
            result("2026-11-20T01:31:00.000Z", "toolu_a", OK_URL),
            # no `--head`, and the session started outside a checkout: `gitBranch` is `HEAD` (as in most real ones)
            {**bash("2026-11-20T02:30:00.000Z", "toolu_b", "gh pr create --title 'Its test' --body-file b.md"),
             "gitBranch": "HEAD"},
            result("2026-11-20T02:31:00.000Z", "toolu_b", OK_URL.replace("41", "42")),
            human("2026-11-21T01:00:00.000Z", "no PR came of this one"),
        ])

    def backfill(self, home: pathlib.Path, dry_run: bool = False) -> str:
        out = io.StringIO()
        self.assertEqual(rl.backfill(dry_run=dry_run, store=self.store, repo_dir=str(self.repo), repo=REPO,
                                     home=home, uids=(), out=out), 0)
        return out.getvalue()

    def test_one_record_per_create_and_never_a_duplicate(self):
        home = self.dir / "claude"
        t = self.transcript(home)
        self.assertIn("2 records over 1 asks", self.backfill(home, dry_run=True))
        self.assertEqual(rb.records(self.store), [])   # the dry run wrote nothing
        self.backfill(home)
        recs = rb.records(self.store)
        self.assertEqual(sorted((r["branch"], r.get("pr")) for r in recs), [("", 42), ("feat/a", 41)])   # no branch: the generator asks by number
        self.assertEqual({r["ask"] for r in recs} | {r["status"] for r in recs},
                         {"2026-11-20T01:00:00.000Z", "pending"})
        self.assertEqual(recs[0]["session"], t.stem)
        self.assertIn("0 records over 0 asks", self.backfill(home))   # a second run adds nothing
        self.assertEqual(len(rb.records(self.store)), 2)

    def test_a_create_the_guard_already_recorded_is_not_backfilled(self):
        home = self.dir / "claude"
        t = self.transcript(home)
        self.record(t.stem, "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        self.assertIn("1 records over 1 asks", self.backfill(home))
        self.assertEqual(len(rb.records(self.store)), 2)

    def test_creates_of_another_repo_are_not_backfilled(self):
        home = self.dir / "claude"
        self.transcript(home)
        out = io.StringIO()
        rl.backfill(store=self.store, repo_dir=str(self.repo), repo="other/repo", home=home, uids=(), out=out)
        self.assertIn("0 records", out.getvalue())



class RecoverTest(LedgerBase):
    """A create the guard didn't record (it couldn't resolve the directory: `cd $W && gh pr create`)
    is recovered from the transcript by the weekly run, once, and only from when the guard began."""

    transcript = BackfillTest.transcript

    def gh(self) -> FakeGh:
        return FakeGh([pr(41, "feat/a", "2026-11-20T01:31:00Z"), pr(42, "feat/b", "2026-11-20T02:31:00Z")])

    def test_a_merged_pr_the_guard_missed_is_recovered_once(self):
        t = self.transcript(self.dir / "claude")
        self.record(t.stem, "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")   # the guard saw #41 only
        rc, out = self.generate(self.gh(), dry_run=True)
        self.assertIn("recovered 1 merged PR(s) the guard didn't record: #42 (dry run: not written)", out)
        self.assertIn("### #41 Change 41", out)
        self.assertIn("- also #42 Change 42", out)
        self.assertEqual(len(rb.records(self.store)), 1)   # the dry run wrote nothing
        self.generate(self.gh())
        [rec] = [r for r in rb.records(self.store) if r.get("source") == "recovered"]
        self.assertEqual((rec["pr"], rec["status"]), (42, "pending"))
        self.assertEqual(rl.recover(rb.records(self.store), rl.PrFinder(self.gh().heads, self.gh().run, str(self.repo)),
                                    REPO, str(self.repo), datetime.datetime(2026, 11, 17, tzinfo=datetime.timezone.utc),
                                    home=self.dir / "claude", uids=()), [])   # a second run adds nothing

    def test_nothing_before_the_guard_began_is_recovered(self):
        self.transcript(self.dir / "claude")
        rc, out = self.generate(self.gh(), dry_run=True)   # no guard record at all: that past is --backfill's
        self.assertNotIn("recovered", out)
        self.record("s9", "2026-11-25T01:00:00.000Z", "20261125T013000Z", "feat/z")   # the guard began after
        rc, out = self.generate(self.gh(), dry_run=True)
        self.assertNotIn("recovered", out)

    def test_an_ask_already_cut_is_not_recovered(self):
        t = self.transcript(self.dir / "claude")
        self.record(t.stem, "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a", status=rb.CUT)
        rc, out = self.generate(self.gh(), dry_run=True)
        self.assertNotIn("recovered", out)


class NightlyTest(LedgerBase):
    """The nightly window's run: a draft a calendar month, and the recovery step on its own week."""

    transcript = BackfillTest.transcript

    def nightly(self, gh: FakeGh, day: str) -> tuple[int, str]:
        out = io.StringIO()
        rc = rl.nightly(store=self.store, repo_dir=str(self.repo), repo=REPO, heads=gh.heads, run=gh.run, out=out,
                        today=datetime.date.fromisoformat(day), home=self.dir / "claude")
        return rc, out.getvalue()

    def merged(self) -> list[dict]:
        return [pr(41, "feat/a", "2026-11-20T01:31:00Z"), pr(42, "feat/b", "2026-11-20T02:31:00Z")]

    def test_one_draft_a_month_and_the_next_month_another(self):
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        gh = FakeGh(self.merged())
        self.assertEqual(self.nightly(gh, "2026-12-01")[0], 0)
        self.assertIn("made on 2026-12-01 and waits to be read", self.nightly(gh, "2026-12-02")[1])
        rl.draft_path(self.store).unlink()
        self.assertNotIn("waits", self.nightly(gh, "2026-12-03")[1])
        self.assertFalse(rl.draft_path(self.store).exists())
        self.nightly(gh, "2027-01-01")
        self.assertTrue(rl.draft_path(self.store).exists())
        self.assertEqual(gh.created, [])   # the night publishes nothing

    def test_a_draft_read_late_doesnt_cost_the_next_month_its_own(self):
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        gh = FakeGh(self.merged())
        self.nightly(gh, "2026-12-26")
        self.nightly(gh, "2027-01-01")   # December's still waits
        rl.draft_path(self.store).unlink()
        self.nightly(gh, "2027-01-04")
        self.assertTrue(rl.draft_path(self.store).exists())

    def test_a_missed_pr_is_recovered_while_a_ledger_pr_is_open_and_once_a_week(self):
        t = self.transcript(self.dir / "claude")
        self.record(t.stem, "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")   # the guard saw #41 only
        still_open = [pr(900, "requests/2026-11-19", "2026-11-19T00:00:00Z", None, "OPEN")]
        gh = FakeGh(self.merged(), still_open)
        with unittest.mock.patch.object(rl, "recover", wraps=rl.recover) as recover:
            rc, out = self.nightly(gh, "2026-11-26")
            self.assertEqual((rc, recover.call_count, gh.created), (0, 1, []), out)
            self.assertIn("recovered 1 merged PR(s) the guard didn't record: #42", out)
            self.nightly(gh, "2026-12-02")   # day 6
            self.assertEqual(recover.call_count, 1)
            self.nightly(gh, "2026-12-03")
            self.assertEqual(recover.call_count, 2)
        self.assertEqual([r["pr"] for r in rb.records(self.store) if r.get("source") == "recovered"], [42])

    def test_when_github_cant_be_asked_it_says_so_and_opens_nothing(self):
        gh = FakeGh(self.merged())
        with unittest.mock.patch.object(gh, "heads", return_value=None):
            rc, out = self.nightly(gh, "2026-12-01")
        self.assertEqual((rc, gh.created), (1, []))
        self.assertIn("couldn't list", out)


if __name__ == "__main__":
    unittest.main()
