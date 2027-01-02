"""The PR `## Request` block (`cecelia.effectiveness.request_block`, docs/todo/REQUEST_LEDGER_PLAN.md P1a)
and its capture in the Bash guard (`.claude/hooks/claude_attribution.py` → `record_request`).

Pinned here:
- **The window starts after the last create that succeeded.** A blocked or failed create doesn't
  move it, so the retry carries the same prompts. A create a subagent ran counts too.
- **Only what a person typed.** Tool results, task notifications, compaction summaries, `/compact`
  and a headless run's prompt are not requests; approval boilerplate is dropped, anything more is
  kept whole.
- **Scrubbed, then checked.** Screenshots, pastes and user reports become placeholders; home paths,
  uids, `@name`, `#N` and IPs are rewritten; what `leaks` still finds withholds the whole block.
- **Grouped by ask.** A create with no new prompt belongs to the session's latest ask; only a session
  with no human prompt at all is `No human request`.
- **The guard never blocks.** It records the create `pending` in the local store (a temp dir here,
  never the real `~/.cecelia-effectiveness`) with its branch, and any error is swallowed.

The transcript entries copy the STRUCTURE of real Claude Code 2.1.333 lines (field names, `origin`,
`promptSource`, `turnOrigin`, content shapes, Bash `tool_result` + `toolUseResult`); every text in
them is made up.
"""
from __future__ import annotations

import importlib.util
import json
import pathlib
import re
import subprocess
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness import public_text
from cecelia.effectiveness import request_block as rb

_REPO = pathlib.Path(__file__).resolve().parents[3]
#: Every test's store and `pr_ceiling` read stays out of the real `~/.cecelia-effectiveness`.
_STATE = tempfile.TemporaryDirectory()
_env = mock.patch.dict("os.environ", {"CECELIA_EFFECTIVENESS_LOG": str(pathlib.Path(_STATE.name) / "events.jsonl")})


def setUpModule():
    _env.start()


def tearDownModule():
    _env.stop()
    _STATE.cleanup()
SID = "5f0c2a7e-1b3d-4e8f-9a6b-0c1d2e3f4a5b"
UID = "Qx7Lm2"   # a made-up image uid
_n = iter(range(10_000))


def _base(ts: str) -> dict:
    i = next(_n)
    return {"parentUuid": f"00000000-0000-4000-8000-{i:012d}", "isSidechain": False, "uuid": f"10000000-0000-4000-8000-{i:012d}",
            "timestamp": ts, "userType": "external", "entrypoint": "cli", "cwd": "/tmp/checkout",
            "sessionId": SID, "version": "2.1.333", "gitBranch": "feat/example"}


def human(ts: str, content, source: str = "typed") -> dict:
    return {**_base(ts), "promptId": "p", "type": "user", "message": {"role": "user", "content": content},
            "permissionMode": "auto", "origin": {"kind": "human"}, "promptSource": source,
            "turnOrigin": "human", "turnPromptId": "p", "turnPosition": {"promptIndex": 1, "turnIndex": 1}}


def notification(ts: str, text: str) -> dict:
    return {**_base(ts), "promptId": "n", "type": "user", "message": {"role": "user", "content": text},
            "permissionMode": "auto", "origin": {"kind": "task-notification", "producer": "session-task"},
            "promptSource": "system", "rowSource": "recorded", "turnOrigin": "task_notification"}


def compact(ts: str) -> dict:
    return {**_base(ts), "promptId": "c", "type": "user", "message": {"role": "user", "content": "Summary of earlier work."},
            "isVisibleInTranscriptOnly": True, "isCompactSummary": True}


def local_command(ts: str) -> dict:
    return {**_base(ts), "promptId": "l", "type": "user",
            "message": {"role": "user", "content": "<command-name>/compact</command-name>\n"
                                                   "<command-message>compact</command-message>\n<command-args></command-args>"}}


def headless(ts: str, text: str) -> dict:
    return {**_base(ts), "promptId": "h", "type": "user", "message": {"role": "user", "content": text},
            "promptSource": "sdk", "entrypoint": "sdk-cli"}


def bash(ts: str, tid: str, command: str) -> dict:
    return {**_base(ts), "type": "assistant", "requestId": "req_x",
            "message": {"model": "claude-opus-5-5", "id": "msg_x", "type": "message", "role": "assistant",
                        "content": [{"type": "tool_use", "id": tid, "name": "Bash",
                                     "input": {"command": command, "description": "Open the pull request"}}]}}


def result(ts: str, tid: str, out: str, error: bool = False) -> dict:
    return {**_base(ts), "promptId": "p", "type": "user",
            "message": {"role": "user", "content": [{"tool_use_id": tid, "type": "tool_result", "content": out,
                                                      "is_error": error}]},
            "toolUseResult": ({"stdout": out, "stderr": "", "interrupted": False, "isImage": False,
                               "noOutputExpected": False} if not error else f"Error: {out}"),
            "sourceToolAssistantUUID": "x"}


CREATE = "gh pr create --title 'Add the widget' --body-file /tmp/body.md"
OK_URL = "https://github.com/example-org/example-repo/pull/41"


def write(path: pathlib.Path, entries: list[dict]) -> pathlib.Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    # real transcripts are compact JSON (`"type":"user"`), which `_entries` pre-filters on
    path.write_text("".join(json.dumps(e, separators=(",", ":")) + "\n" for e in entries), encoding="utf-8")
    return path


def texts(block: str) -> list[str]:
    return re.findall(r"^> (.*)$", block, re.M)


class WindowTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.dir = pathlib.Path(self.tmp.name)

    def tearDown(self):
        self.tmp.cleanup()

    def test_the_window_starts_after_the_last_successful_create(self):
        t = write(self.dir / f"{SID}.jsonl", [
            human("2026-11-20T01:00:00.000Z", "the sidebar toggle hides the wrong panel"),
            bash("2026-11-20T01:30:00.000Z", "toolu_a", CREATE),
            result("2026-11-20T01:30:05.000Z", "toolu_a", f"Warning: 1 uncommitted change\n{OK_URL}\n"),
            human("2026-11-20T02:00:00.000Z", "now make the legend wrap"),
        ])
        ws = rb.windows(t)
        self.assertEqual([w.pr for w in ws], [41, None])
        self.assertEqual(texts(rb.block(ws[0].prompts)), ["the sidebar toggle hides the wrong panel"])
        self.assertEqual(texts(rb.request_block(t, uids=())), ["now make the legend wrap"])

    def test_a_create_continued_over_lines_counts_with_its_branch(self):
        t = write(self.dir / f"{SID}.jsonl", [
            bash("2026-11-20T01:30:00.000Z", "toolu_a", "gh pr \\\n  create --head \\\n  feat/a --body-file b.md"),
            result("2026-11-20T01:30:05.000Z", "toolu_a", OK_URL)])
        self.assertEqual([(c.branch, c.pr) for c in rb._scan(t)[1]], [("feat/a", 41)])

    def test_a_blocked_or_failed_create_does_not_move_the_window(self):
        t = write(self.dir / f"{SID}.jsonl", [
            human("2026-11-20T01:00:00.000Z", "rename the export button"),
            bash("2026-11-20T01:30:00.000Z", "toolu_a", CREATE),
            result("2026-11-20T01:30:01.000Z", "toolu_a", "check_commit_recital: BLOCKED — add the footer", error=True),
            bash("2026-11-20T01:31:00.000Z", "toolu_b", "git push -u origin HEAD && " + CREATE),
            # a failed create can still print a PR url ("already exists: …"), and a push prints pull/new/…
            result("2026-11-20T01:31:04.000Z", "toolu_b",
                   "remote: https://github.com/example-org/example-repo/pull/new/feat/example\n"
                   f"a pull request for branch already exists: {OK_URL}", error=True),
            bash("2026-11-20T01:32:00.000Z", "toolu_c", "git push -u origin HEAD"),
            result("2026-11-20T01:32:04.000Z", "toolu_c",
                   "remote: https://github.com/example-org/example-repo/pull/new/feat/example"),
        ])
        self.assertEqual([w.pr for w in rb.windows(t)], [None])
        self.assertEqual(texts(rb.request_block(t, uids=())), ["rename the export button"])

    def test_a_create_a_subagent_ran_moves_the_window(self):
        t = write(self.dir / f"{SID}.jsonl", [
            human("2026-11-20T01:00:00.000Z", "split the settings page in two"),
            human("2026-11-20T03:00:00.000Z", "then shorten the tooltip"),
        ])
        sub = {**bash("2026-11-20T02:00:00.000Z", "toolu_s", CREATE), "isSidechain": True, "agentId": "a1b2c3"}
        write(self.dir / SID / "subagents" / "agent-a1b2c3.jsonl",
              [sub, {**result("2026-11-20T02:00:03.000Z", "toolu_s", OK_URL), "isSidechain": True}])
        self.assertEqual(texts(rb.request_block(t, uids=())), ["then shorten the tooltip"])

    def test_a_create_with_no_new_prompt_belongs_to_the_latest_ask(self):
        t = write(self.dir / f"{SID}.jsonl", [
            human("2026-11-20T01:00:00.000Z", "split the export into two phases. work through them autonomously"),
            bash("2026-11-20T01:30:00.000Z", "toolu_a", CREATE),
            result("2026-11-20T01:30:05.000Z", "toolu_a", OK_URL),
            human("2026-11-20T01:40:00.000Z", "merge when green"),   # approval only: no new ask
            bash("2026-11-20T02:30:00.000Z", "toolu_b", CREATE),
            result("2026-11-20T02:30:05.000Z", "toolu_b", OK_URL.replace("41", "42")),
            human("2026-11-20T03:00:00.000Z", "now rename the second phase"),
            bash("2026-11-20T03:30:00.000Z", "toolu_c", CREATE),
            result("2026-11-20T03:30:05.000Z", "toolu_c", OK_URL.replace("41", "43")),
        ])
        done, current = rb.asks(rb.windows(t))
        self.assertEqual([(a.key, a.prs) for a in done],
                         [("2026-11-20T01:00:00.000Z", [41, 42]), ("2026-11-20T03:00:00.000Z", [43])])
        # a fourth create with nothing new is the latest ask's, not "No human request"
        self.assertEqual(current.key, "2026-11-20T03:00:00.000Z")
        self.assertEqual(texts(rb.request_block(t, uids=())), ["now rename the second phase"])

    def test_only_what_a_person_typed(self):
        t = write(self.dir / f"{SID}.jsonl", [
            human("2026-11-20T01:00:00.000Z", "make the scale bar thicker"),
            notification("2026-11-20T01:10:00.000Z", "<task-notification>background job finished</task-notification>"),
            compact("2026-11-20T01:20:00.000Z"),
            local_command("2026-11-20T01:21:00.000Z"),
            {**human("2026-11-20T01:22:00.000Z", "a subagent prompt"), "isSidechain": True},
        ])
        self.assertEqual(texts(rb.request_block(t, uids=())), ["make the scale bar thicker"])

    def test_a_headless_session_has_no_human_request(self):
        t = write(self.dir / f"{SID}.jsonl", [headless("2026-11-20T01:00:00.000Z", "Fix the bug the record names.")])
        self.assertEqual(rb.request_block(t, uids=()), f"{rb.HEADING}\n\n{rb.NO_HUMAN}\n")

    def test_each_prompt_carries_its_local_time(self):
        t = write(self.dir / f"{SID}.jsonl", [human("2026-11-20T01:00:00.000Z", "add a reset button")])
        self.assertRegex(rb.request_block(t, uids=()), r"\*\*2026-11-2\d \d\d:\d\d\*\*\n\n> add a reset button")


class SessionLookupTest(unittest.TestCase):
    def test_a_session_is_found_by_path_or_id(self):
        from cecelia.effectiveness.claude_sessions import session_transcripts
        with tempfile.TemporaryDirectory() as d:
            t = write(pathlib.Path(d) / "projects" / "-some-dir" / f"{SID}.jsonl", [])
            self.assertEqual(session_transcripts(SID, pathlib.Path(d)), [t])
            self.assertEqual(session_transcripts(str(t), pathlib.Path(d)), [t])
            self.assertEqual(session_transcripts("../x", pathlib.Path(d)), [])
            self.assertEqual(session_transcripts("", pathlib.Path(d)), [])


class PromptTest(unittest.TestCase):
    def test_approval_boilerplate_is_dropped(self):
        for text in ("ok", "go ahead", "ok. go ahead", "commit pr", "merge when green",
                     "commit pr. watch ci and merge conflicts. merge when green",
                     "watch ci and merge conflicts. fix if necessary. merge when green.",
                     "Work through this autonomously. Commit PR when ready.", "merge both when green",
                     "continue to work through autonomously. watch ci and merge conflict. merge when\n  green"):
            self.assertEqual(rb.prompt_text(text), "", text)

    def test_a_prompt_that_adds_anything_is_kept_whole(self):
        for text in ("ok. go ahead with the second option", "merge conflicts",
                     "yes. check the failure and commit pr", "commit pr. then rename the column"):
            self.assertEqual(rb.prompt_text(text), text)

    def test_a_trailing_run_of_approvals_is_cut_and_the_ask_kept(self):
        self.assertEqual(rb.prompt_text("the tooltip is too long. drop it. commit pr when ready. watch ci and "
                                        "merge conflicts. fix if necessary. merge when green"),
                         "the tooltip is too long. drop it.")
        self.assertEqual(rb.prompt_text("the first row looks good. let's do that"), "the first row looks good.")
        # an approval word inside the ask, with no sentence break before it, stays
        self.assertEqual(rb.prompt_text("is the top row ok"), "is the top row ok")

    def test_screenshots_and_pastes_become_placeholders(self):
        content = [{"type": "text", "text": "[Image #3] the label overlaps here"},
                   {"type": "image", "source": {"type": "base64", "media_type": "image/png", "data": "AAAA"}},
                   {"type": "image", "source": {"type": "base64", "media_type": "image/png", "data": "BBBB"}}]
        self.assertEqual(rb.prompt_text(content), "[screenshot] [screenshot] the label overlaps here")
        pasted = 'compare with this\n<pasted_content id="ab12">\nline one\nline two\nline three\n</pasted_content id="ab12">\n\nthoughts?'
        self.assertEqual(rb.prompt_text(pasted), "compare with this\n[pasted]\n\nthoughts?")

    def test_a_user_report_is_withheld_whole(self):
        self.assertEqual(rb.prompt_text("work the new file in user-reports/ about the crash"), "[worked a user report]")
        self.assertEqual(rb.prompt_text("there is a fresh User Report, triage it"), "[worked a user report]")

    def test_a_brief_code_wrote_or_a_shell_command_is_not_a_prompt(self):
        for text in ("Work bug B60 (`result-7a153c3d`) from the weekly judge record of 2026-12-01 (`/x.json`).\n\nWhere: y",
                     "Work these 8 bugs from the weekly judge record of 2026-12-01 (`/x.json`) in one session.",
                     "Work bug #3354 from the judge's list of open issues.\n\nWhere: y",
                     "Work these 2 bugs from the judge's list of open issues in one session.",
                     "Work rule proposal P1 from the weekly judge record of 2026-12-01 (`/x.json`).",
                     "<bash-input>pixi run park</bash-input>", "<bash-stdout>parked</bash-stdout><bash-stderr></bash-stderr>",
                     "/compact", " /compact\n"):
            self.assertEqual(rb.split_prompt(text), ("", ""), text)
        # a typed ask that mentions the judge record, or starts with a path, is still an ask
        self.assertEqual(rb.prompt_text("/home is full, why"), "/home is full, why")
        self.assertEqual(rb.prompt_text("why did B49 from the weekly judge record of 2026-12-01 not merge"),
                         "why did B49 from the weekly judge record of 2026-12-01 not merge")

    def test_system_reminders_are_stripped(self):
        self.assertEqual(rb.prompt_text("shorten it<system-reminder>injected</system-reminder>"), "shorten it")


class ScrubTest(unittest.TestCase):
    def test_home_paths_uids_mentions_refs_and_hosts_are_rewritten(self):
        p = [rb.Prompt("2026-11-20T01:00:00.000Z",
                       f"open /home/someone/data/{UID} on 10.1.2.3, ask @someone, like #12")]
        self.assertEqual(texts(rb.block(p, {UID})), ["open <path> on <host>, ask `@someone`, like `#12`"])

    def test_an_address_that_ends_a_sentence_is_rewritten(self):
        p = [rb.Prompt("2026-11-20T01:00:00.000Z", "log in to 10.1.2.3. then version 5.1.0.95.1 and 0.2.15")]
        self.assertEqual(texts(rb.block(p)), ["log in to <host>. then version 5.1.0.95.1 and 0.2.15"])
        self.assertEqual(public_text.leaks("log in to 10.1.2.3.", strict=True), ["address 10.1.2.3"])

    def test_session_ids_tilde_paths_and_bare_pr_numbers_are_rewritten(self):
        p = [rb.Prompt("2026-11-20T01:00:00.000Z", "check session 5f0c2a7e-1b3d-4e8f-9a6b-0c1d2e3f4a5b. "
                       "the files are in ~/Downloads/some-folder. 2625 ci is red and 1906 has merge conflicts")]
        self.assertEqual(texts(rb.block(p, pr_max=3000)),
                         ["check session <session>. the files are in <path>. <pr> ci is red and <pr> has merge conflicts"])

    def test_a_pr_number_ending_a_sentence_is_rewritten(self):
        for text, want in (("did pr 2159. it has merge conflicts", "did pr <pr>. it has merge conflicts"),
                           ("2159.json merged", "2159.json merged"), ("pr 21.5 merged", "pr 21.5 merged")):
            self.assertEqual(texts(rb.block([rb.Prompt("2026-11-20T01:00:00.000Z", text)], pr_max=3000)), [want])

    def test_absolute_paths_outside_home_become_placeholders(self):
        for text, want in (("check /mnt/staging/Lab/someone/run1.lif please", "check <path> please"),
                           ("the data is in /media/user/Drive/projects/.", "the data is in <path>."),
                           ("see https://example.org/a/b?x=1. and docs/todo/REQUEST_LEDGER_PLAN.md", "see <link>. and docs/todo/REQUEST_LEDGER_PLAN.md"),
                           ("audit www.example.org/page, then smb://share/lab", "audit <link>, then <link>"),
                           ("check cecelia.readthedocs.io/en/latest/x.html now", "check <link> now"),
                           ("HTTPS://Example.org/a and https://github.com/foo/bar#12 and https://x.org/@someone/p",
                            "<link> and <link> and <link>"),
                           ("see example.org.", "see <link>."),
                           ("edit request_block.py and README.md", "edit request_block.py and README.md"),
                           ("run /compact then", "run /compact then"),
                           ("open '/mnt/staging/Some Lab/cell types' now", "open '<path>' now"),
                           ('see "~/Downloads/TMP/new mock.pdf"', 'see "<path>"')):
            self.assertEqual(texts(rb.block([rb.Prompt("2026-11-20T01:00:00.000Z", text)])), [want], text)

    def test_ordinary_numbers_are_kept(self):
        for text in ("make the tiles 512 px", "we have 3 images from 2025", "the 1024 cells merged into one",
                     "pr 4000 is past the newest one"):
            p = [rb.Prompt("2026-11-20T01:00:00.000Z", text)]
            self.assertEqual(texts(rb.block(p, pr_max=3000)), [text])

    def test_a_uid_no_projects_dir_knows_becomes_a_placeholder(self):
        for text, want in (("the data is in Zq4Rt8 on the other box", "the data is in <uid> on the other box"),
                           ("compare with xKqWeR and 9kUlhM", "compare with <uid> and <uid>")):
            self.assertEqual(texts(rb.block([rb.Prompt("2026-11-20T01:00:00.000Z", text)])), [want], text)
        # a CamelCase word is not a uid
        self.assertEqual(texts(rb.block([rb.Prompt("2026-11-20T01:00:00.000Z", "open it on GitHub")])),
                         ["open it on GitHub"])

    def test_what_the_scrubber_misses_withholds_the_block(self):
        p = [rb.Prompt("2026-11-20T01:00:00.000Z", "mail someone@example.org about it")]
        self.assertEqual(rb.block(p), f"{rb.HEADING}\n\n{rb.WITHHELD}\n")
        p = [rb.Prompt("2026-11-20T01:00:00.000Z", "ok"), rb.Prompt("2026-11-20T01:01:00.000Z",
                                                                    "cc first.last+tag@lab.example.edu")]
        self.assertEqual(rb.block(p), f"{rb.HEADING}\n\n{rb.WITHHELD}\n")   # one leak withholds them all

    def test_the_strict_rules_are_off_for_the_judge(self):
        # the judge's issue bodies quote loopback addresses as code facts: unchanged for them
        self.assertEqual(public_text.leaks("binds 127.0.0.1 per ~/.cecelia"), [])
        self.assertEqual(public_text.defuse("binds 127.0.0.1 per ~/.cecelia"), "binds 127.0.0.1 per ~/.cecelia")
        self.assertEqual(public_text.leaks("binds 127.0.0.1", strict=True), ["address 127.0.0.1"])
        self.assertEqual(public_text.leaks("version 1.2.3 of it", strict=True), [])

    def test_known_uids_reads_the_projects_dir_it_is_given(self):
        with tempfile.TemporaryDirectory() as d:
            (pathlib.Path(d) / "Pr0jAb" / "1" / UID).mkdir(parents=True)
            (pathlib.Path(d) / "not-a-uid").mkdir()
            self.assertEqual(public_text.known_uids(pathlib.Path(d)), {"Pr0jAb", UID})
            self.assertEqual(public_text.known_uids(None), set())


class StoreTest(unittest.TestCase):
    """The local store: one `pending` record per create, under its repo, session and ask."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.dir = pathlib.Path(self.tmp.name)
        self.store = self.dir / "requests"

    def tearDown(self):
        self.tmp.cleanup()

    def test_a_capture_is_pending_under_its_repo_session_and_ask(self):
        t = write(self.dir / f"{SID}.jsonl", [human("2026-11-20T01:00:00.000Z", "add a reset button")])
        path = rb.capture(t, session=SID, repo="example-org/example-repo", branch="feat/example",
                          store=self.store, uids=(), now=1_795_000_000.0)
        self.assertEqual(path.relative_to(self.store).parts[:2], ("example-org__example-repo", SID))
        self.assertTrue(path.name.startswith("20261120T010000Z--"))
        rec = json.loads(path.read_text(encoding="utf-8"))
        self.assertEqual((rec["status"], rec["branch"], rec["ask"]), ("pending", "feat/example", "2026-11-20T01:00:00.000Z"))
        self.assertEqual(texts(rec["block"]), ["add a reset button"])
        self.assertEqual([r["session"] for r in rb.records(self.store)], [SID])

    def test_a_capture_keeps_the_approvals_in_its_window_only(self):
        t = write(self.dir / f"{SID}.jsonl", [
            human("2026-11-20T00:50:00.000Z", "ok. go ahead"),   # before the first PR: not this window
            human("2026-11-20T01:00:00.000Z", "add a reset button"),
            bash("2026-11-20T01:30:00.000Z", "toolu_a", CREATE),
            result("2026-11-20T01:30:05.000Z", "toolu_a", OK_URL),
            human("2026-11-20T02:00:00.000Z", "now the undo button. merge when green"),
            human("2026-11-20T02:10:00.000Z", "ok go ahead"),
            human("2026-11-20T02:20:00.000Z", "commit pr when ready. watch ci and merge conflicts. merge when green"),
        ])
        path = rb.capture(t, session=SID, repo="example-org/example-repo", store=self.store, uids=(),
                          now=1_795_000_000.0)
        rec = json.loads(path.read_text(encoding="utf-8"))
        self.assertEqual([a["text"] for a in rec["approvals"]], [   # a cut tail counts too
            "merge when green", "ok go ahead",
            "commit pr when ready. watch ci and merge conflicts. merge when green"])
        self.assertEqual(texts(rec["block"]), ["now the undo button."])
        self.assertEqual([p["text"] for p in rec["prompts"]], ["now the undo button."])

    def test_the_store_follows_the_effectiveness_log(self):
        self.assertEqual(rb.store_dir(), pathlib.Path(_STATE.name) / "requests")


def _load(name: str, path: pathlib.Path):
    spec = importlib.util.spec_from_file_location(name, path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class GuardTest(unittest.TestCase):
    """`record_request` records the create in the store, from the MAIN transcript, and never blocks."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.dir = pathlib.Path(self.tmp.name)
        self.repo = self.dir / "checkout"
        self.repo.mkdir()
        subprocess.run(["git", "init", "-q", "-b", "main", str(self.repo)], check=True)
        subprocess.run(["git", "-C", str(self.repo), "remote", "add", "origin",
                        "git@github.com:example-org/example-repo.git"], check=True)
        self.attr = _load("_attr_request_under_test", _REPO / ".claude" / "hooks" / "claude_attribution.py")
        self.transcript = write(self.dir / f"{SID}.jsonl", [human("2026-11-20T01:00:00.000Z", "add a reset button")])
        self.store = self.dir / "requests"
        self._store = mock.patch.object(rb, "store_dir", lambda: self.store)
        self._store.start()
        self._uids = mock.patch.object(public_text, "local_uids", lambda repo=None: set())
        self._uids.start()

    def tearDown(self):
        self._uids.stop()
        self._store.stop()
        self.tmp.cleanup()

    def test_a_create_is_recorded_from_the_main_transcript(self):
        # a subagent runs the create: the event still names the main transcript, plus `agent_id`
        event = {"session_id": SID, "transcript_path": str(self.transcript), "agent_id": "a1b2c3"}
        self.attr.record_request(CREATE, str(self.repo), event)
        [rec] = rb.records(self.store)
        self.assertEqual((rec["repo"], rec["session"], rec["branch"], rec["status"]),
                         ("example-org/example-repo", SID, "main", "pending"))
        self.assertEqual(texts(rec["block"]), ["add a reset button"])
        self.assertFalse((self.repo / ".git" / "request-block.md").exists())   # not the worktree's git dir

    def test_the_head_flag_names_the_branch(self):
        event = {"session_id": SID, "transcript_path": str(self.transcript)}
        self.attr.record_request(CREATE + " --head example-org:feat/other", str(self.repo), event)
        self.assertEqual([r["branch"] for r in rb.records(self.store)], ["feat/other"])
        self.assertEqual(self.attr.create_head("gh pr create -H feat/x --title t"), "feat/x")
        self.assertIsNone(self.attr.create_head(CREATE))

    def test_a_separator_inside_the_title_keeps_the_create(self):
        # #2802, #2818: `[^;&|]` cut the segment at the title's `;`, its quote never closed, and the
        # create went unrecorded
        cmd = "gh pr create --head feat/sweep --title \"Sweep scratch; narrow a reply\" --body-file b.md 2>&1 | tail -1"
        [seg] = [m.group(0) for m in self.attr.GH_PR_SEGMENT.finditer(cmd)]
        self.assertTrue(seg.endswith("--body-file b.md 2>"), seg)
        self.attr.record_request(seg, str(self.repo), {"session_id": SID, "transcript_path": str(self.transcript)})
        self.assertEqual([r["branch"] for r in rb.records(self.store)], ["feat/sweep"])

    def test_the_head_flag_stops_at_a_shell_separator(self):
        for cmd in ("gh pr create --head fix/csv; echo done", "gh pr create -H fix/csv&& echo", "(gh pr create --head fix/csv)"):
            self.assertEqual(rb._HEAD_FLAG.search(cmd)[1], "fix/csv", cmd)

    def test_only_on_create(self):
        event = {"session_id": SID, "transcript_path": str(self.transcript)}
        self.attr.record_request("gh pr edit 41 --body x", str(self.repo), event)
        self.attr.record_request("gh api repos/o/r/pulls -f body=x", str(self.repo), event)
        self.assertEqual(rb.records(self.store), [])

    def test_errors_fail_open(self):
        for event in ({"transcript_path": str(self.dir / "missing.jsonl")}, {"transcript_path": 5}, {}):
            self.assertIsNone(self.attr.record_request(CREATE, str(self.repo), event))
        with mock.patch.object(rb, "windows", side_effect=RuntimeError("boom")):
            self.assertIsNone(self.attr.record_request(CREATE, str(self.repo),
                                                       {"transcript_path": str(self.transcript)}))

    def test_the_hook_allows_the_call_whatever_the_capture_does(self):
        hook = _load("_recital_request_under_test", _REPO / ".claude" / "hooks" / "check_commit_recital.py")
        event = {"tool_name": "Bash", "tool_input": {"command": CREATE}, "cwd": str(self.repo),
                 "session_id": SID, "transcript_path": str(self.transcript)}
        with mock.patch.object(hook, "_load_tool_call", lambda: event), \
                mock.patch.object(hook, "_pr_segments", lambda command, cwd: iter([(CREATE, str(self.repo), 0, str(self.repo))])), \
                mock.patch.object(hook, "read_guard", return_value=None), \
                mock.patch.object(hook.attribution, "record_request", side_effect=RuntimeError("boom")) as capture:
            self.assertEqual(hook.main([]), hook._EXIT_ALLOW)
        capture.assert_called_once()


class ReleasedPromptTest(unittest.TestCase):
    """`pixi run release` resumes a parked session with a message that the transcript stores exactly
    like a typed prompt (`origin.kind: "human"`, `entrypoint: "cli"`, seen on Claude Code 2.1.335), so
    the parked record's `releases` are what tell them apart."""

    def test_a_prompt_release_sent_is_neither_the_ask_nor_an_approval(self):
        from cecelia.effectiveness import park
        with tempfile.TemporaryDirectory() as tmp:
            path = write(pathlib.Path(tmp) / f"{SID}.jsonl", [
                human("2026-12-03T10:00:00.000Z", "fix the gate colours"),
                human("2026-12-03T20:00:05.000Z", park.DEFAULT_MESSAGE),
                human("2026-12-03T21:00:00.000Z", "ok. go ahead")])
            self.assertEqual([p.text for p in rb.scan(path)[0]][:2], ["fix the gate colours", park.DEFAULT_MESSAGE])
            park.save({"session": SID, "parked_at": "2026-12-03T11:00:00+11:00",
                       "releases": [{"message": park.DEFAULT_MESSAGE, "at": "2026-12-03T20:00:00+11:00", "id": "ed431782"}]})
            self.addCleanup((park.parked_dir() / f"{SID}.json").unlink, missing_ok=True)
            prompts = rb.scan(path)[0]
        self.assertEqual([(p.text, p.approval) for p in prompts],
                         [("fix the gate colours", ""), ("", "ok. go ahead")])

    def test_an_asks_first_prompt_is_the_ask_without_its_appended_release_text(self):
        """`pixi run ask` starts the session with the ask, its screenshots by path, then the release
        text; an answer sent with `ask --answer` is his, so it stays."""
        from cecelia.effectiveness import park
        appended = f"Work in /home/me/ws/cecelia-ask-1a2b3c on branch `ask-1a2b3c`; don't create another branch. {park.DEFAULT_MESSAGE}"
        with tempfile.TemporaryDirectory() as tmp:
            path = write(pathlib.Path(tmp) / f"{SID}.jsonl", [
                human("2026-12-04T10:00:00.000Z", "the legend overlaps the plot.\n"
                      "[Image: /home/me/.cecelia-effectiveness/asks/1a2b3c/clip.png]\n\n" + appended),
                human("2026-12-04T11:00:00.000Z", "use the default colours")])
            park.save({"ask": "1a2b3c", "session": SID, "parked_at": "2026-12-04T21:00:00+11:00", "releases": [
                {"message": appended, "at": "2026-12-04T21:00:00+11:00", "id": "be343c05"},
                {"message": "use the default colours", "at": "2026-12-04T22:00:00+11:00", "id": "be343c05", "answer": True}]})
            self.addCleanup((park.parked_dir() / "1a2b3c.json").unlink, missing_ok=True)
            prompts = rb.scan(path)[0]
        self.assertEqual([(p.text, p.approval) for p in prompts],
                         [("the legend overlaps the plot. [screenshot]", ""), ("use the default colours", "")])


if __name__ == "__main__":
    unittest.main()
