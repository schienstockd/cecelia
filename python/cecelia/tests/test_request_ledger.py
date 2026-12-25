"""The request ledger's publishing half (`cecelia.effectiveness.request_ledger`,
docs/todo/REQUEST_LEDGER_PLAN.md P1b).

Pinned here:
- **One entry per ask, headed by its first merged PR,** its other PRs listed under it, then the newest
  record's scrubbed block (never its raw prompts); records with no ask, of another repo, or whose PR
  hasn't merged are not offered.
- **Only typed prompts:** a brief code wrote (judge-review's) or a `!` command is dropped from a stored
  record and the block rebuilt; an ask with nothing typed has no entry.
- **At most 60 entries,** by merge date; the rest wait.
- **One ledger PR at a time:** an open `requests/*` PR makes the run a no-op.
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

from cecelia.effectiveness import request_block as rb
from cecelia.effectiveness import request_ledger as rl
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
        self.assertIn("> the fix also needs the legend renamed", offer[0].text())
        self.assertNotIn("judge record", offer[0].text())

    def test_a_block_withheld_for_an_unknown_uid_is_rebuilt(self):
        path = self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a", f"{rb.HEADING}\n\n{rb.WITHHELD}\n")
        self._with_prompts(path, "the data is in Zq4Rt8 on the other box")
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z")])
        [entry] = rl.entries(rb.records(self.store), rl.PrFinder(gh.heads, gh.run, None), REPO, uids=())
        self.assertIn("> the data is in <uid> on the other box", entry.text())
        self.assertNotIn(rb.WITHHELD, entry.text())

    def test_a_stored_block_todays_check_flags_is_rebuilt(self):
        path = self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a",
                           f"{rb.HEADING}\n\n> check /mnt/staging/Lab/someone\n")
        self._with_prompts(path, "check /mnt/staging/Lab/someone")
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z")])
        [entry] = rl.entries(rb.records(self.store), rl.PrFinder(gh.heads, gh.run, None), REPO, uids=())
        self.assertIn("> check <path>", entry.text())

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
        self.assertIn(f"==> {rl.LEDGER_DIR}/2026-11.md", out)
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

    def test_a_run_opens_one_ledger_pr_from_its_own_worktree(self):
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        gh = FakeGh([pr(11, "feat/a", "2026-11-20T01:31:00Z")])
        rc, out = self.generate(gh)
        self.assertEqual(rc, 0, out)
        self.assertEqual([c["head"] for c in gh.created], ["requests/2026-12-01"])
        self.assertIn("read and cut before merging", gh.created[0]["body"].lower())
        text = self.origin_file("requests/2026-12-01")
        self.assertTrue(text.startswith("# Requests, November 2026\n"))
        self.assertIn("<!-- request: s1/2026-11-20T01:00:00.000Z -->", text)
        self.assertEqual(git("status", "--porcelain", cwd=self.repo), "")   # the checkout is untouched
        self.assertEqual(len(git("worktree", "list", cwd=self.repo).splitlines()), 1)   # its worktree is gone
        offered = json.loads(rl.offered_path(self.store).read_text(encoding="utf-8"))
        self.assertEqual(offered["requests/2026-12-01"]["keys"], ["s1/2026-11-20T01:00:00.000Z"])


    def test_a_create_that_failed_here_but_opened_the_pr_is_settled_not_offered_twice(self):
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        prs = [pr(11, "feat/a", "2026-11-20T01:31:00Z")]
        gh = FakeGh(prs)
        gh.create_fails = True
        with self.assertRaises(RuntimeError):
            self.generate(gh)
        opened = FakeGh([*prs, pr(900, "requests/2026-12-01", "2026-12-01T00:00:00Z", None, "OPEN")])
        _, out = self.generate(opened, today=datetime.date(2026, 12, 2))
        self.assertIn("requests/2026-12-01 is still open", out)
        self.assertEqual(opened.created, [])
        never = FakeGh(prs)   # GitHub has no such PR: the next night offers them again
        self.assertEqual(self.generate(never, today=datetime.date(2026, 12, 2))[0], 0)
        self.assertEqual([c["head"] for c in never.created], ["requests/2026-12-02"])


class SettleTest(LedgerBase):
    def test_after_the_merge_kept_entries_publish_and_a_cut_one_never_comes_back(self):
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        self.record("s2", "2026-11-21T01:00:00.000Z", "20261121T013000Z", "feat/b")
        prs = [pr(11, "feat/a", "2026-11-20T01:31:00Z"), pr(12, "feat/b", "2026-11-21T01:31:00Z")]
        gh = FakeGh(prs)
        self.assertEqual(self.generate(gh)[0], 0)
        # the maintainer cuts s2's entry, adds a keyless note, and merges
        text = self.origin_file("requests/2026-12-01")
        kept = text.split("### ")
        cut = "### ".join(part for part in kept if "s2/" not in part)
        (self.repo / "docs" / "requests").mkdir(parents=True)
        (self.repo / "docs" / "requests" / "2026-11.md").write_text(cut + "### a note\n\nno key here\n", encoding="utf-8")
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
        self.assertIn("warning: entry 'a note' has no request key", out)
        self.assertIn("settled requests/2026-12-01: 1 kept, 0 rewritten, 1 cut of 2", out)
        self.assertIn("no pending ask with a merged PR", out)   # nothing comes back
        self.assertEqual(json.loads(rl.offered_path(self.store).read_text(encoding="utf-8")), {})

    def _offer_and_merge(self, edit=lambda text: text, *, fetched: bool = True) -> list[dict]:
        """Open a ledger PR for two asks, then merge `edit(its file)` into origin/main (or, with
        `fetched=False`, leave the local origin/main behind it, as a failed fetch does)."""
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        self.record("s2", "2026-11-21T01:00:00.000Z", "20261121T013000Z", "feat/b")
        prs = [pr(11, "feat/a", "2026-11-20T01:31:00Z"), pr(12, "feat/b", "2026-11-21T01:31:00Z")]
        self.assertEqual(self.generate(FakeGh(prs))[0], 0)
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
        self.assertEqual(self.generate(FakeGh(prs))[0], 0)
        prs.append(pr(900, "requests/2026-12-01", "2026-12-01T00:00:00Z", None, "CLOSED"))
        gh = FakeGh(prs)
        rc, out = self.generate(gh, today=datetime.date(2026, 12, 8))
        self.assertEqual(set(self.statuses().values()), {"pending"})
        self.assertEqual([c["head"] for c in gh.created], ["requests/2026-12-08"])   # offered again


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
    """The nightly window's run: a ledger PR a calendar month, and the recovery step on its own week."""

    transcript = BackfillTest.transcript

    def nightly(self, gh: FakeGh, day: str) -> tuple[int, str]:
        out = io.StringIO()
        rc = rl.nightly(store=self.store, repo_dir=str(self.repo), repo=REPO, heads=gh.heads, run=gh.run, out=out,
                        today=datetime.date.fromisoformat(day), home=self.dir / "claude")
        return rc, out.getvalue()

    def merged(self) -> list[dict]:
        return [pr(41, "feat/a", "2026-11-20T01:31:00Z"), pr(42, "feat/b", "2026-11-20T02:31:00Z")]

    def test_one_ledger_pr_a_month_and_the_next_month_another(self):
        self.record("s1", "2026-11-20T01:00:00.000Z", "20261120T013000Z", "feat/a")
        gh = FakeGh(self.merged())
        self.assertEqual(self.nightly(gh, "2026-12-01")[0], 0)
        self.assertEqual([c["head"] for c in gh.created], ["requests/2026-12-01"])
        gh.prs.append(pr(900, "requests/2026-12-01", "2026-12-01T00:00:00Z", None, "CLOSED"))
        self.assertIn("this month's ledger PR is #900", self.nightly(gh, "2026-12-02")[1])
        self.assertEqual(len(gh.created), 1)
        self.nightly(gh, "2027-01-01")
        self.assertEqual([c["head"] for c in gh.created], ["requests/2026-12-01", "requests/2027-01-01"])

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
