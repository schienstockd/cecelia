"""Tests for the .claude/hooks/check_commit_recital.py hook.

The hook is text-pattern presence-checking on a `git commit` command. The invariants pinned
here are the ones that would either silently let an unfixed finding through, or block a
legitimate commit:

- **A commit with N findings and N outcomes passes.**
- **A commit with more findings than outcomes blocks** — the specific hole the hook exists to
  close. Named in the block message so the agent knows what to fix.
- **A commit with no findings at all passes** — the reviewer said everything's fine, no
  disclosure needed.
- **Non-`git commit` Bash calls pass** unchanged — the hook must not block routine work.
- **`CECELIA_SKIP_RECITAL_CHECK=1` bypasses** — real emergencies.
- **Malformed stdin degrades to allow, not block** — a bug in the hook must not wedge git.
- **Bare word `false_positive` in prose without a colon-reason does NOT count as an outcome
  tag** — otherwise the reviewer's own scoping doc, or a comment mentioning the term, would
  spuriously satisfy the check.
"""
from __future__ import annotations

import contextlib
import importlib.util
import json
import io
import os
import pathlib
import shlex
import subprocess
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness import append_event, read_events

_HOOK_PATH = pathlib.Path(__file__).resolve().parents[3] / ".claude" / "hooks" / "check_commit_recital.py"


def _load_hook():
    spec = importlib.util.spec_from_file_location("check_commit_recital", _HOOK_PATH)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class CheckTest(unittest.TestCase):
    def setUp(self):
        self.hook = _load_hook()
        # Existing outcome-tag tests don't exercise the SHA-anchored real-review gate; force
        # `_current_head_sha` to None so that gate degrades to allow. Tests for the SHA gate
        # itself live in SHAAnchoredCheckTest below.
        self._sha_patch = mock.patch.object(self.hook, "_current_head_sha", return_value=None)
        self._sha_patch.start()
        self.addCleanup(self._sha_patch.stop)

    def _check(self, command: str):
        return self.hook.check(command)

    def test_non_commit_command_passes(self):
        self.assertIsNone(self._check("ls -la"))
        self.assertIsNone(self._check("python -m unittest"))
        self.assertIsNone(self._check("git status"))

    def test_marker_quoted_in_backticks_needs_no_tag(self):
        # Same rule as the recital parser: a quoted marker is prose about the grammar.
        self.assertIsNone(self._check(
            "fix: parser accepts `[**confirmed**, no action]` and `[**should reuse**]`"))

    def test_wrong_home_finding_needs_a_tag(self):
        # `[wrong home]` is outcome-tagged like `should reuse` — the hook's marker set comes from
        # recital's `MARKERS`, so the new marker can't be emitted there and slip past here.
        self.assertIsNotNone(self._check(
            "git commit -m '- **a.jl:3** — rejected alternative in source [**wrong home**]'"))
        self.assertIsNone(self._check(
            "git commit -m '- **a.jl:3** — rejected alternative [**wrong home**] [fixed_pre_commit]'"))

    def test_git_commit_with_no_findings_passes(self):
        self.assertIsNone(self._check("git commit -m 'small fix'"))

    def test_git_commit_with_matching_outcomes_passes(self):
        msg = """git commit -m '
        - **file.jl:42** — foo shape [**confirmed**] [fixed_pre_commit]
        - **file.jl:99** — bar shape [**should reuse**] [dropped_no_action: user-requested]
        '"""
        self.assertIsNone(self._check(msg))

    def test_git_commit_with_missing_outcome_blocks(self):
        # One finding, zero outcomes.
        msg = "git commit -m 'body: - **file:1** foo [**confirmed**]'"
        reason = self._check(msg)
        self.assertIsNotNone(reason)
        self.assertIn("1 reviewer finding", reason)
        self.assertIn("only 0 outcome tag", reason)
        self.assertIn("CECELIA_SKIP_RECITAL_CHECK", reason)

    def test_multiple_findings_need_multiple_outcomes(self):
        # 3 findings, 2 outcomes — under-count blocks.
        msg = """git commit -m '
        - x [**confirmed**] [fixed_pre_commit]
        - y [**should reuse**] [false_positive: not-actually-canonical]
        - z [**confirmed**]
        '"""
        self.assertIsNotNone(self._check(msg))

    def test_bare_false_positive_word_does_not_count(self):
        # Prose or code mentioning `false_positive` (no colon+reason) must NOT satisfy the check.
        msg = "git commit -m 'foo [**confirmed**] the false_positive rate is fine'"
        self.assertIsNotNone(self._check(msg))

    def test_shipped_with_finding_is_no_longer_accepted(self):
        for tag in ("[shipped_with_finding: later]", "[fanout-abcd1234: shipped_with_finding: later]"):
            self.assertIsNotNone(self._check(f"git commit -m 'foo [**confirmed**] {tag}'"), tag)
        self.assertIn("no longer accepted", self._check(
            "git commit -m 'foo [**confirmed**] [fanout-abcd1234: shipped_with_finding: later]'"))

    def test_a_finding_a_later_round_raises_again_under_its_slug_needs_one_tag(self):
        bullet = "- [plan-abcd1234] **x_PLAN.md:3** — no null [**design flaw**]\n"
        self.assertIsNone(self._check(f"{bullet}{bullet}[plan-abcd1234: fixed_pre_commit]"))
        other = bullet.replace("abcd1234", "abcd9999")
        self.assertIsNotNone(self._check(f"{bullet}{other}[plan-abcd1234: fixed_pre_commit]"))

    def test_fixed_pre_commit_bare_counts(self):
        # fixed_pre_commit stands alone (no reason needed) — the fix is in the diff itself.
        msg = "git commit -m 'foo [**confirmed**] [fixed_pre_commit]'"
        self.assertIsNone(self._check(msg))

    def test_dropped_no_action_with_reason_counts(self):
        # The 4th outcome, previously missing from the hook's copy of the vocabulary.
        # A finding honestly tagged this way must pass, otherwise the agent is forced to
        # mis-tag it as `false_positive` to get past the gate — defeating the whole point.
        msg = "git commit -m 'foo [**confirmed**] [dropped_no_action: session ended before triage]'"
        self.assertIsNone(self._check(msg))

    def test_vocabulary_matches_effectiveness_log_module(self):
        # The hook accepts every tag the log module accepts but the retired ones — no divergent copies.
        # `filed` has its own checks (FiledTest).
        # (The reverse direction — hook accepts tags the log doesn't — is caught by log.py's own
        # UnknownOutcomeError test in test_effectiveness_log.py.)
        from cecelia.effectiveness.log import OUTCOME_VOCABULARY, RETIRED_OUTCOMES

        for tag in OUTCOME_VOCABULARY - RETIRED_OUTCOMES - {"filed"}:
            body = f"[**confirmed**] [{tag}]" if tag == "fixed_pre_commit" else f"[**confirmed**] [{tag}: reason]"
            msg = f"git commit -m '{body}'"
            self.assertIsNone(self._check(msg), f"vocabulary tag not accepted: {tag}")

    def test_heredoc_style_message_is_checked(self):
        # The heredoc lives inside -m "$(cat <<'EOF' ... EOF)"; the hook sees the literal command
        # string, and every marker appears in it — so the check works despite no shell expansion.
        msg = """git commit -m "$(cat <<'EOF'
        summary line

        - **file.jl:10** foo [**confirmed**] [fixed_pre_commit]
        - **file.vue:20** bar [**should reuse**] [false_positive: bespoke by design]

        _Sibling-call audit: run_
        EOF
        )" """
        self.assertIsNone(self._check(msg))

    def test_subshell_git_commit_is_checked(self):
        # `cd path && git commit` — the hook matches on the substring, not just prefix.
        msg = "cd /some/path && git commit -m 'foo [**confirmed**]'"
        self.assertIsNotNone(self._check(msg))

    def test_git_commit_amend_is_checked(self):
        msg = "git commit --amend -m 'foo [**confirmed**]'"
        self.assertIsNotNone(self._check(msg))

    # ------- P3 (FINDINGS_EMISSION_PLAN.md) — slug-paired outcome tags -------

    def test_slug_paired_outcome_counts_as_outcome(self):
        msg = "git commit -m 'foo [**confirmed**] [fanout-abcd1234: fixed_pre_commit]'"
        self.assertIsNone(self._check(msg))

    def test_a_tagged_plausible_note_passes_but_never_stands_in_for_a_required_tag(self):
        body = ("- [fanout-aaaa0001] **a.py:1** — sibling [**confirmed**]\n"
                "- [fanout-bbbb0002] **b.py:2** — maybe [**plausible**]\n")
        ok = f"git commit -m '{body}[fanout-aaaa0001: fixed_pre_commit] [fanout-bbbb0002: fixed_pre_commit]'"
        self.assertIsNone(self._check(ok))
        swapped = f"git commit -m '{body}[fanout-bbbb0002: fixed_pre_commit]'"
        self.assertIsNotNone(self._check(swapped))

    def test_conv_slug_pair_counts(self):
        msg = "git commit -m 'foo [**should reuse**] [conv-11112222: false_positive: not canonical]'"
        self.assertIsNone(self._check(msg))

    def test_mixed_bare_and_paired_outcomes_both_count(self):
        # Two findings, one bare tag and one slug pair — total covers both.
        msg = """git commit -m '
        - a [**confirmed**] [fixed_pre_commit]
        - b [**should reuse**] [conv-abcdef00: dropped_no_action: a nit]
        '"""
        self.assertIsNone(self._check(msg))

    def test_duplicate_slug_blocks(self):
        # Same slug quoted twice — the same finding can't have two outcomes. Block explicitly
        # so the author fixes the message before shipping.
        msg = """git commit -m '
        - a [**confirmed**] [fanout-abcd1234: fixed_pre_commit]
        - b [**confirmed**] [fanout-abcd1234: false_positive]
        '"""
        reason = self._check(msg)
        self.assertIsNotNone(reason)
        self.assertIn("Duplicate slug", reason)
        self.assertIn("fanout-abcd1234", reason)

    def test_slug_pair_without_a_reason_blocks(self):
        # Every outcome but `fixed_pre_commit` explains itself: nothing reads the finding
        # again, so the reason is what says why it was no bug, or why it doesn't matter.
        for outcome in ("false_positive", "dropped_no_action"):
            reason = self._check(f"git commit -m 'foo [**confirmed**] [fanout-abcd1234: {outcome}]'")
            self.assertIsNotNone(reason, outcome)
            self.assertIn(f"[fanout-abcd1234: {outcome}]", reason)
            self.assertIn("no reason", reason)
        self.assertIsNotNone(self._check("git commit -m 'foo [**confirmed**] [fanout-abcd1234: false_positive:  ]'"))

    def test_slug_pair_reason_may_hold_colons_and_backticks(self):
        msg = "git commit -m 'foo [**confirmed**] [fanout-abcd1234: false_positive: `a.py:12` filters it: see `keep()`]'"
        self.assertIsNone(self._check(msg))
        self.assertEqual(self.hook._parse_pairs(msg),
                         [("fanout-abcd1234", "false_positive", "`a.py:12` filters it: see `keep()`")])

class ResolutionWritingTest(unittest.TestCase):
    """P3: slug-paired outcomes get written to the effectiveness log as resolution rows.

    These are the rows the rollup joins to pending `_finding` rows via slug — the whole
    reason the plan-doc calls the hook the 'load-bearing bit' of turning telemetry into
    evidence.
    """

    def setUp(self):
        self.hook = _load_hook()
        self._tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmp.cleanup)
        self.log_path = pathlib.Path(self._tmp.name) / "events.jsonl"
        self._env_patch = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(self.log_path)})
        self._env_patch.start()
        self.addCleanup(self._env_patch.stop)

    def _events(self):
        return list(read_events(self.log_path))

    def test_fanout_slug_pair_writes_finding_resolved_row(self):
        msg = "git commit -m 'foo [**confirmed**] [fanout-abcd1234: fixed_pre_commit]'"
        n = self.hook.write_resolutions(msg, pr="#1400")
        self.assertEqual(n, 1)
        events = self._events()
        self.assertEqual(len(events), 1)
        row = events[0]
        self.assertEqual(row["event"], "fanout_audit_finding_resolved")
        self.assertEqual(row["payload"]["slug"], "fanout-abcd1234")
        self.assertEqual(row["payload"]["outcome"], "fixed_pre_commit")
        self.assertNotIn("reason", row["payload"])
        self.assertEqual(row["pr"], "#1400")

    def test_reason_lands_on_the_resolution_row(self):
        msg = "git commit -m 'foo [**confirmed**] [fanout-abcd1234: false_positive: the caller already filters it ]'"
        self.hook.write_resolutions(msg, pr=None)
        self.assertEqual(self._events()[0]["payload"],
                         {"slug": "fanout-abcd1234", "outcome": "false_positive",
                          "reason": "the caller already filters it"})

    def test_conv_slug_pair_writes_convention_check_finding_resolved(self):
        msg = "git commit -m 'foo [**should reuse**] [conv-11112222: false_positive]'"
        self.hook.write_resolutions(msg, pr=None)
        events = self._events()
        self.assertEqual(events[0]["event"], "convention_check_finding_resolved")
        self.assertEqual(events[0]["pr"], None)

    def test_multiple_pairs_write_multiple_rows(self):
        msg = """git commit -m '
        - a [**confirmed**] [fanout-11111111: fixed_pre_commit]
        - b [**confirmed**] [fanout-22222222: dropped_no_action: a nit]
        - c [**should reuse**] [conv-33333333: false_positive: bespoke]
        '"""
        n = self.hook.write_resolutions(msg, pr="#1401")
        self.assertEqual(n, 3)
        events = self._events()
        self.assertEqual(len(events), 3)
        slugs = {e["payload"]["slug"] for e in events}
        self.assertEqual(slugs, {"fanout-11111111", "fanout-22222222", "conv-33333333"})

    def test_branch_field_lands_on_resolution_row(self):
        # The hook captures the current branch so the rollup can resolve `pr` even when
        # `write_resolutions` is called with `pr=None` (typical — first commit of a new PR
        # runs before `gh pr view` returns anything).
        msg = "git commit -m 'foo [**confirmed**] [fanout-abcd1234: fixed_pre_commit]'"
        self.hook.write_resolutions(msg, pr=None, branch="feat/log-branch-capture")
        row = self._events()[0]
        self.assertEqual(row["branch"], "feat/log-branch-capture")
        self.assertIsNone(row["pr"])

    def test_bare_outcome_tags_do_not_write_rows(self):
        # Legacy bare form has no slug, so no resolution row is possible.
        msg = "git commit -m 'foo [**confirmed**] [fixed_pre_commit]'"
        n = self.hook.write_resolutions(msg, pr=None)
        self.assertEqual(n, 0)
        self.assertEqual(self._events(), [])

    def test_non_commit_command_does_not_write(self):
        # `ls` — no git commit at all; nothing should be written even if it happens to contain
        # a slug pair (unlikely, but bounds-check).
        msg = "ls [fanout-abcd1234: fixed_pre_commit]"
        # write_resolutions doesn't itself gate on `git commit`; that's main()'s job. This test
        # documents that the caller (main) checks first. See test below for the main-level gate.
        n = self.hook.write_resolutions(msg, pr=None)
        self.assertEqual(n, 1)  # write_resolutions IS permissive by design

    def test_wrong_prefix_slug_does_not_write(self):
        # A syntactically pair-shaped tag with an unknown mechanism prefix (`xyz-…`) doesn't
        # match `_SLUG_PAIR`, so no row lands. Defensive: keeps garbage out of the log.
        msg = "git commit -m 'foo [xyz-abcd1234: fixed_pre_commit]'"
        n = self.hook.write_resolutions(msg, pr=None)
        self.assertEqual(n, 0)
        self.assertEqual(self._events(), [])


class SHAAnchoredCheckTest(unittest.TestCase):
    """The SHA-anchored real-review gate.

    A findings-carrying commit must have at least one recital `_run` row in the effectiveness
    log whose `commit` matches HEAD-at-hook-time (i.e. the parent SHA of the commit being made).
    Catches:
    - hand-typed recital body with no real `pixi run recital` invocation (no `_run` row exists);
    - a `_run` from before a rebase (SHA no longer matches the new parent);
    - a `_run` from a different branch tip (SHA doesn't match).

    Degrades to allow when HEAD SHA can't be captured — the hook must not block on its own
    failure to reach git.
    """

    def setUp(self):
        self.hook = _load_hook()
        self._tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmp.cleanup)
        self.log_path = pathlib.Path(self._tmp.name) / "events.jsonl"
        self._env_patch = mock.patch.dict(
            os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(self.log_path)},
        )
        self._env_patch.start()
        self.addCleanup(self._env_patch.stop)
        b = mock.patch.object(self.hook, "_current_branch", return_value="feat/x")
        b.start()
        self.addCleanup(b.stop)

    def _msg_with_finding(self) -> str:
        return "git commit -m 'foo [**confirmed**] [fanout-abcd1234: fixed_pre_commit]'"

    def _patch_head(self, sha: str | None):
        p = mock.patch.object(self.hook, "_current_head_sha", return_value=sha)
        p.start()
        self.addCleanup(p.stop)

    def test_findings_with_matching_run_passes(self):
        head = "b" * 40
        self._patch_head(head)
        append_event("fanout_audit_run", {"duration_s": 1.0}, commit=head, branch="feat/x")
        self.assertIsNone(self.hook.check(self._msg_with_finding()))

    def test_any_reviewers_run_counts(self):   # a project may run only some of them
        for i, event in enumerate(("convention_check_run", "result_review_run", "plan_review_run")):
            with self.subTest(event=event):
                head = str(i) * 40
                self._patch_head(head)
                self.assertIsNotNone(self.hook.check(self._msg_with_finding()))
                append_event(event, {"duration_s": 0.0}, commit=head, branch="feat/x")
                self.assertIsNone(self.hook.check(self._msg_with_finding()))

    def test_findings_with_no_run_at_all_blocks(self):
        head = "c" * 40
        self._patch_head(head)
        # log is empty
        reason = self.hook.check(self._msg_with_finding())
        self.assertIsNotNone(reason)
        self.assertIn("no matching `_run` row", reason)
        self.assertIn(head[:8], reason)

    def test_findings_with_run_for_different_sha_blocks(self):
        head = "d" * 40
        other = "e" * 40
        self._patch_head(head)
        append_event("fanout_audit_run", {"duration_s": 1.0}, commit=other)
        append_event("convention_check_run", {"duration_s": 1.0}, commit=other)
        reason = self.hook.check(self._msg_with_finding())
        self.assertIsNotNone(reason)
        self.assertIn("no matching `_run` row", reason)

    def test_findings_with_null_commit_run_blocks(self):
        # Legacy rows written before this feature carry `commit: null`; they must not satisfy
        # the SHA gate for the current HEAD. Blocks so a stale log can't grandfather.
        head = "f" * 40
        self._patch_head(head)
        append_event("fanout_audit_run", {"duration_s": 1.0}, commit=None)
        self.assertIsNotNone(self.hook.check(self._msg_with_finding()))

    def test_convention_run_alone_also_satisfies(self):
        # Either mechanism's `_run` counts — a recital run always emits both, so any one
        # matching row proves recital fired.
        head = "1" * 40
        self._patch_head(head)
        append_event("convention_check_run", {"duration_s": 1.0}, commit=head, branch="feat/x")
        self.assertIsNone(self.hook.check(self._msg_with_finding()))

    def test_no_findings_skips_sha_gate_entirely(self):
        # A trivial commit (no findings) never touches the SHA gate — even if the log is empty
        # and HEAD is known, it must pass. The gate is scoped to "findings-carrying commit."
        self._patch_head("2" * 40)
        self.assertIsNone(self.hook.check("git commit -m 'small fix'"))

    def test_head_sha_none_degrades_to_allow(self):
        # `git rev-parse HEAD` failed — the hook cannot verify the review anchor, so it must
        # allow rather than block on its own failure. Prevents a broken CI from wedging git.
        self._patch_head(None)
        # No `_run` rows at all, but head_sha=None → pass.
        self.assertIsNone(self.hook.check(self._msg_with_finding()))

    def test_missing_log_file_blocks_findings_commit(self):
        # First-ever recital hasn't been run → log doesn't exist → no matching row exists.
        # A findings-bearing commit in that state IS the failure mode we want to catch
        # (someone hand-typed recital text without invoking `pixi run recital`).
        head = "3" * 40
        self._patch_head(head)
        # log_path is set in setUp but the file itself is never created here.
        self.assertFalse(self.log_path.exists())
        self.assertIsNotNone(self.hook.check(self._msg_with_finding()))

    def test_finding_event_row_does_not_satisfy_sha_gate(self):
        # Only `_run` rows count. A `_finding` row on its own must not pass the gate — if
        # someone wrote finding rows directly to the log without a matching `_run`, we still
        # want to catch that as an incomplete recital.
        head = "4" * 40
        self._patch_head(head)
        append_event(
            "fanout_audit_finding",
            {"file": "x", "line": 1, "desc": "y", "slug": "fanout-abcd1234", "marker": "confirmed"},
            commit=head,
        )
        self.assertIsNotNone(self.hook.check(self._msg_with_finding()))


class FiledTest(unittest.TestCase):
    """`filed: #N` is for a wrong result in a file the branch leaves alone: checked against a real branch."""

    def setUp(self):
        self.hook = _load_hook()
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.repo = pathlib.Path(tmp.name) / "repo"
        self.repo.mkdir()
        env = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(pathlib.Path(tmp.name) / "events.jsonl")})
        env.start()
        self.addCleanup(env.stop)
        self._git("init", "-q", "-b", "main")
        for name in ("committed.py", "staged.py", "untouched.py", "main_only.py", "old_name.py"):
            self._write(name, "x = 1\n" * 5 + name)
        self._git("add", ".")
        self._commit("base")
        self._git("checkout", "-q", "-b", "feat/x")
        self._write("committed.py", "x = 2\n")
        self._git("add", ".")
        self._commit("work")
        self._git("checkout", "-q", "main")   # main moves on after the branch forked
        self._write("main_only.py", "x = 3\n")
        self._git("add", ".")
        self._commit("main moves")
        self._git("update-ref", "refs/remotes/origin/main", "main")
        self._git("checkout", "-q", "feat/x")
        self._write("staged.py", "x = 2\n")
        self._git("mv", "old_name.py", "new_name.py")
        self._git("add", ".")
        cwd = os.getcwd()
        os.chdir(self.repo)
        self.addCleanup(os.chdir, cwd)
        self.head = self.hook._current_head_sha()
        append_event("fanout_audit_run", {"duration_s": 1.0}, commit=self.head, branch="feat/x")

    def _git(self, *args):
        subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@t", "-c", "commit.gpgsign=false", *args],
                       cwd=self.repo, check=True, capture_output=True)

    def _commit(self, msg):
        self._git("-c", "core.hooksPath=/dev/null", "commit", "-q", "-m", msg)

    def _write(self, name, text):
        (self.repo / name).write_text(text, encoding="utf-8")

    def _check(self, file: str, reason: str = "#12"):
        append_event("fanout_audit_finding", {"slug": "fanout-aaaaaaaa", "file": file, "line": 1, "desc": "d",
                                              "marker": "confirmed"}, commit=self.head, branch="feat/x")
        return self.hook.check(f"x [**confirmed**] [fanout-aaaaaaaa: filed: {reason}]")

    def test_a_file_the_branch_leaves_alone_can_be_filed(self):
        self.assertIsNone(self._check("untouched.py"))
        self.assertIsNone(self._check("untouched.py", "#12 the mean is wrong"))

    def test_a_file_only_main_changed_since_can_be_filed(self):
        self.assertIsNone(self._check("main_only.py"))

    def test_a_file_the_branch_changes_cannot(self):
        for file in ("staged.py", "committed.py", "old_name.py", "new_name.py", "./staged.py"):
            reason = self._check(file)
            self.assertIsNotNone(reason, file)
            self.assertIn("this branch changes", reason)

    def _shown_older(self, older=True, **over):
        append_event("base_check", {"slug": "fanout-aaaaaaaa", "file": "staged.py", "older": older},
                     **{"commit": self.head, "branch": "feat/x", **over})

    @staticmethod
    def _night(value="true"):
        """The environment git gives the hook when `git -c cecelia.nightFix=…` runs the commit."""
        return mock.patch.dict(os.environ, {"GIT_CONFIG_PARAMETERS": f"'cecelia.nightfix'='{value}'"})

    def test_an_interactive_commit_cannot_file_an_older_finding_in_a_changed_file(self):
        self._shown_older()   # even with a night fix's row for it, or the setting left in a config file
        self.assertIn("this branch changes", self._check("staged.py"))
        self._git("config", "cecelia.nightFix", "true")
        self.assertIn("this branch changes", self._check("staged.py"))

    def test_a_night_fix_can_file_only_what_was_shown_to_be_older(self):
        with self._night():
            self.assertIn("this branch changes", self._check("staged.py"))
            for over in ({"older": False}, {"branch": "feat/y"}, {"commit": "0" * 40}):
                self._shown_older(**over)
                self.assertIn("this branch changes", self._check("staged.py"), over)
            self._shown_older()
            self.assertIsNone(self._check("staged.py"))
            self.assertIn("no issue number", self._check("staged.py", "later"))
            self._shown_older(older=False)   # the last answer counts
            self.assertIn("this branch changes", self._check("staged.py"))
        with self._night("false"):
            self._shown_older()
            self.assertIn("this branch changes", self._check("staged.py"))

    def test_git_passes_the_night_setting_to_its_hook(self):
        hooks = self.repo.parent / "hooks"
        hooks.mkdir()
        (hooks / "commit-msg").write_text("#!/bin/sh\ngit config --show-scope --get cecelia.nightFix > ../seen || true\n", encoding="utf-8")
        (hooks / "commit-msg").chmod(0o755)
        self._git("-c", f"core.hooksPath={hooks}", "-c", "cecelia.nightFix=true", "commit", "-q", "-m", "x")
        self.assertEqual((self.repo.parent / "seen").read_text(encoding="utf-8"), "command\ttrue\n")

    def test_it_needs_the_issue_number(self):
        for reason in ("later", "12", "issue #12"):
            self.assertIn("no issue number", self._check("untouched.py", reason))

    def test_a_finding_with_no_file_cannot(self):
        self.assertIn("no file for it", self._check("?"))

    def test_the_bare_form_does_not_count(self):
        self.assertIsNotNone(self.hook.check("x [**confirmed**] [filed: #12]"))


class SlugFormGateTest(unittest.TestCase):
    """Bare tags write nothing to the log, so when recital slugged findings for HEAD the hook
    requires the slug form."""

    def setUp(self):
        self.hook = _load_hook()
        self._tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmp.cleanup)
        self.log_path = pathlib.Path(self._tmp.name) / "events.jsonl"
        self._env_patch = mock.patch.dict(
            os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(self.log_path)},
        )
        self._env_patch.start()
        self.addCleanup(self._env_patch.stop)
        b = mock.patch.object(self.hook, "_current_branch", return_value="feat/x")
        b.start()
        self.addCleanup(b.stop)
        self.head = "e" * 40
        p = mock.patch.object(self.hook, "_current_head_sha", return_value=self.head)
        p.start()
        self.addCleanup(p.stop)
        append_event("fanout_audit_run", {"duration_s": 1.0}, commit=self.head, branch="feat/x")

    def _emit_finding(self, slug: str, commit: str | None = None):
        append_event(
            "fanout_audit_finding",
            {"slug": slug, "file": "x.py", "line": 1, "desc": "d", "marker": "confirmed"},
            commit=commit or self.head, branch="feat/x",
        )

    def test_bare_tag_with_logged_slug_blocks_and_names_it(self):
        self._emit_finding("fanout-11111111")
        reason = self.hook.check("git commit -m 'x [**confirmed**] [fixed_pre_commit]'")
        self.assertIsNotNone(reason)
        self.assertIn("fanout-11111111", reason)

    def test_slug_form_passes(self):
        self._emit_finding("fanout-11111111")
        self.assertIsNone(self.hook.check(
            "git commit -m 'x [**confirmed**] [fanout-11111111: fixed_pre_commit]'"))

    def test_bare_tag_without_logged_slugs_passes(self):
        # Legacy path: recital logged no findings for HEAD, so bare tags are all there is.
        self.assertIsNone(self.hook.check("git commit -m 'x [**confirmed**] [fixed_pre_commit]'"))

    def test_already_resolved_slug_does_not_block_bare_tag(self):
        self._emit_finding("fanout-11111111")
        append_event("fanout_audit_finding_resolved",
                     {"slug": "fanout-11111111", "outcome": "fixed_pre_commit"}, commit=self.head, branch="feat/x")
        self.assertIsNone(self.hook.check("git commit -m 'x [**confirmed**] [fixed_pre_commit]'"))

    def test_slug_pair_alone_is_not_treated_as_bare(self):
        # the outcome word inside the pair isn't a bare tag
        self._emit_finding("fanout-11111111")
        self.assertIsNone(self.hook.check(
            "git commit -m 'x [**confirmed**] [fanout-11111111: fixed_pre_commit]'"))

    def _emit_note(self, slug: str, **extra):
        append_event("fanout_audit_advisory", {"slug": slug, "file": "x.py", "line": 1, "desc": "d",
                                               "marker": "plausible", **extra}, commit=self.head, branch="feat/x")

    def test_a_plausible_note_needs_its_tag(self):
        self._emit_note("fanout-33333333", tag_required=True)
        reason = self.hook.check("git commit -m 'x'")
        self.assertIn("fanout-33333333", reason)
        self.assertIn("plausible", reason)
        self.assertIsNone(self.hook.check("git commit -m 'x [fanout-33333333: dropped_no_action: a nit]'"))

    def test_a_note_logged_before_tags_were_required_blocks_nothing(self):
        # a session mid-branch whose recital ran before the rule: its rows carry no `tag_required`
        self._emit_note("fanout-33333333")
        self.assertIsNone(self.hook.check("git commit -m 'x'"))

    def test_slug_on_other_branch_same_sha_does_not_block(self):
        append_event("fanout_audit_finding", {"slug": "fanout-22222222", "file": "x.py",
                     "line": 1, "desc": "d", "marker": "confirmed"},
                     commit=self.head, branch="other-worktree")
        self.assertIsNone(self.hook.check("git commit -m 'x [**confirmed**] [fixed_pre_commit]'"))

    def test_run_from_other_branch_same_sha_does_not_satisfy_gate_2(self):
        self.log_path.unlink()
        append_event("fanout_audit_run", {"duration_s": 1.0}, commit=self.head,
                     branch="other-worktree")
        self.assertIsNotNone(self.hook.check(
            "git commit -m 'x [**confirmed**] [fanout-11111111: fixed_pre_commit]'"))

    def test_slug_on_other_head_does_not_block(self):
        self._emit_finding("fanout-11111111", commit="f" * 40)
        self.assertIsNone(self.hook.check("git commit -m 'x [**confirmed**] [fixed_pre_commit]'"))


class UntaggedSlugGateTest(unittest.TestCase):
    """Gate 3: every `_finding` recital logged for this change needs a slug tag, whether or not
    the message still quotes the finding. A fixed finding trimmed from the message must say
    `fixed_pre_commit` — nothing closes it on the agent's behalf."""

    def setUp(self):
        self.hook = _load_hook()
        self._tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmp.cleanup)
        self.log_path = pathlib.Path(self._tmp.name) / "events.jsonl"
        self._env_patch = mock.patch.dict(
            os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(self.log_path)},
        )
        self._env_patch.start()
        self.addCleanup(self._env_patch.stop)
        self.head, self.branch = "a" * 40, "feat/x"
        for name, value in (("_current_head_sha", lambda: self.head),
                            ("_current_branch", lambda: self.branch)):
            patch = mock.patch.object(self.hook, name, side_effect=value)
            patch.start()
            self.addCleanup(patch.stop)

    def _emit_finding(self, slug: str, commit: str | None = None,
                      event: str = "fanout_audit_finding", branch: str = "feat/x"):
        append_event(
            event,
            {"slug": slug, "file": "x.py", "line": 7, "desc": "d", "marker": "confirmed"},
            commit=commit or self.head, branch=branch,
        )

    def test_finding_trimmed_from_the_message_blocks_and_names_it(self):
        self._emit_finding("fanout-11111111")
        reason = self.hook.check("fix: the thing, finding fixed and not mentioned")
        self.assertIsNotNone(reason)
        self.assertIn("fanout-11111111", reason)
        self.assertIn("x.py:7 (confirmed)", reason)

    def test_tagged_slug_passes_without_its_finding_line(self):
        self._emit_finding("fanout-22222222")
        self.assertIsNone(self.hook.check("fix: thing [fanout-22222222: fixed_pre_commit]"))

    def test_every_logged_slug_needs_its_own_tag(self):
        self._emit_finding("fanout-77777777")
        self._emit_finding("conv-99999999", event="convention_check_finding")
        reason = self.hook.check("fix [fanout-77777777: fixed_pre_commit]")
        self.assertIn("conv-99999999", reason)
        self.assertNotIn("fanout-77777777", reason)

    def test_slug_resolved_by_an_earlier_commit_on_the_branch_passes(self):
        self._emit_finding("fanout-33333333")
        append_event("fanout_audit_finding_resolved",
                     {"slug": "fanout-33333333", "outcome": "fixed_pre_commit"},
                     commit=self.head, branch="feat/x")
        self.assertIsNone(self.hook.check("later unrelated commit"))

    def test_finding_on_a_different_head_is_ignored(self):
        # it belongs to that HEAD's commit
        self._emit_finding("fanout-44444444", commit="d" * 40)
        self.assertIsNone(self.hook.check("commit against new head"))

    def test_missing_head_or_branch_degrades_to_allow(self):
        # without both, this worktree's findings can't be told from another's on the same base
        self._emit_finding("fanout-55555555")
        self.branch = None
        self.assertIsNone(self.hook.check("no tag"))
        self.branch, self.head = "feat/x", None
        self.assertIsNone(self.hook.check("no tag"))

    def test_other_branch_on_same_base_sha_does_not_block(self):
        # parallel worktrees off one main tip share a parent SHA
        self._emit_finding("fanout-7d998e9e", branch="module-keepalive")
        self.branch = "card-reshuffle"
        self.assertIsNone(self.hook.check("no tag"))

    def test_other_branch_resolution_does_not_hide_this_branch_finding(self):
        # Slugs carry no branch: two worktrees flagging the same file:line share one.
        self._emit_finding("fanout-bbbbbbbb")
        append_event("fanout_audit_finding_resolved",
                     {"slug": "fanout-bbbbbbbb", "outcome": "fixed_pre_commit"},
                     commit=self.head, branch="other-worktree")
        self.assertIn("fanout-bbbbbbbb", self.hook.check("no tag"))

    def test_deliberate_drop_is_a_tag(self):
        self._emit_finding("fanout-cccccccc")
        self.assertIsNone(self.hook.check("x [fanout-cccccccc: dropped_no_action: out of scope, filed #9]"))


class GuardTest(unittest.TestCase):
    """PreToolUse guard: only ensures the git hook can't be skipped. It never reads the message
    and never writes the log — the 2026-09-30 failure was the in-command checks writing fake
    resolution rows from a test heredoc that merely contained `git commit` + a slug pair."""

    def setUp(self):
        self.hook = _load_hook()

    def _guard(self, command: str, hooks_path: str | None = ".githooks", in_repo: bool = True):
        def fake_git(*args, cwd=None):
            if args[:2] == ("config", "--get"):
                return hooks_path
            if args == ("rev-parse", "--show-toplevel"):  # this checkout: carries the marker
                return str(self.hook._REPO_ROOT) if in_repo else None
            if args[:1] == ("rev-parse",):
                return ".git" if in_repo else None
            return None
        with mock.patch.object(self.hook, "_git", side_effect=fake_git):
            return self.hook.guard(command, cwd="/x")

    def test_non_commit_passes_without_touching_git(self):
        with mock.patch.object(self.hook, "_git", side_effect=AssertionError("no git call")):
            self.assertIsNone(self.hook.guard("ls -la && grep -rn foo .", cwd="/x"))

    def test_heredoc_mentioning_a_slug_pair_is_not_checked_or_logged(self):
        # The guard allows it (hooks active) and nothing reads the text as a message.
        cmd = "cat > t.py <<'EOF'\ncheck(\"git commit -m 'x [fanout-11111111: fixed_pre_commit]'\")\nEOF"
        self.assertIsNone(self._guard(cmd))

    def test_commit_with_hooks_active_passes(self):
        self.assertIsNone(self._guard("cd wt && git commit -q -F msg.txt"))

    def test_commit_without_hooks_path_blocks(self):
        reason = self._guard("git commit -m x", hooks_path=None)
        self.assertIsNotNone(reason)
        self.assertIn("install-git-hooks", reason)

    def test_outside_a_repo_allows(self):
        self.assertIsNone(self._guard("git commit -m x", hooks_path=None, in_repo=False))

    def test_no_verify_and_dash_n_block(self):
        self.assertIsNotNone(self._guard("git commit --no-verify -m x"))
        self.assertIsNotNone(self._guard("git commit -n -m x"))
        self.assertIsNotNone(self._guard("git -c core.hooksPath=/dev/null commit -m x"))

    def test_dash_n_outside_the_commit_segment_is_fine(self):
        self.assertIsNone(self._guard("git commit -m x && git log -n 1"))
        self.assertIsNone(self._guard("git commit -m x | head -n 5"))

    def test_a_separator_inside_the_message_does_not_end_the_segment(self):
        # `[^;&|]` stopped at the quoted `;`, so the `--no-verify` after it went unseen
        self.assertIsNotNone(self._guard('git commit -m "fix a; then b" --no-verify'))
        self.assertIsNotNone(self._guard("git commit -m 'x & y' -n"))
        self.assertIsNone(self._guard('git commit -m "a; b" && git log -n 1'))


class GuardScopeTest(unittest.TestCase):
    """The guard only applies to commits into a cecelia checkout. A session started here also
    commits in unrelated repos (a bug-report repo with no `.githooks`), where it could never pass.
    Real throwaway repos, both with `core.hooksPath` unset; only `cecelia` carries the marker."""

    def setUp(self):
        self.hook = _load_hook()
        self._tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmp.cleanup)
        self.root = pathlib.Path(self._tmp.name)
        # Keep the user's global/system git config (it may set core.hooksPath) out of the repos.
        env = mock.patch.dict(os.environ, {"GIT_CONFIG_GLOBAL": os.devnull, "GIT_CONFIG_NOSYSTEM": "1"})
        env.start()
        self.addCleanup(env.stop)
        for name in ("cecelia", "other"):
            (self.root / name).mkdir()
            self.assertIsNotNone(self.hook._git("init", "-q", cwd=str(self.root / name)))
        marker = self.root / "cecelia" / self.hook._RECITAL_MARKERS[1]
        marker.parent.mkdir(parents=True)
        marker.write_text("", encoding="utf-8")
        (self.root / "cecelia" / "sub").mkdir()
        self.cecelia, self.other = str(self.root / "cecelia"), str(self.root / "other")
        # Quoted as a real shell command must carry them: an unquoted Windows `C:\…` loses its
        # backslashes in bash (and in shlex), so it would name a different, nonexistent dir.
        self.sh_cecelia, self.sh_other, self.sh_root = map(
            shlex.quote, (self.cecelia, self.other, str(self.root)))

    def test_git_bash_drive_paths_map_to_windows_drives(self):
        self.assertEqual(self.hook._native_path("/c/Users/x", windows=True), "C:/Users/x")
        self.assertEqual(self.hook._native_path("/d", windows=True), "D:/")
        self.assertEqual(self.hook._native_path("/cc/x", windows=True), "/cc/x")
        self.assertEqual(self.hook._native_path("/c/Users/x", windows=False), "/c/Users/x")

    @unittest.skipUnless(os.name == "nt", "`/c/…` is an ordinary absolute path off Windows")
    def test_git_bash_drive_path_in_command(self):
        drive, rest = os.path.splitdrive(pathlib.Path(self.cecelia).resolve().as_posix())
        msys = f"/{drive[0].lower()}{rest}"
        self.assertIsNotNone(self.hook.guard(f"cd {shlex.quote(msys)} && git commit -m x", cwd=self.other))
        self.assertIsNotNone(self.hook.guard(f"git -C {shlex.quote(msys)} commit -m x", cwd=self.other))

    def test_other_repo_commit_allowed(self):
        self.assertIsNone(self.hook.guard("git add x && git commit -m x && git push", cwd=self.other))
        self.assertIsNone(self.hook.guard("git commit --no-verify -m x", cwd=self.other))

    def test_cecelia_commit_blocks_when_hooks_path_unset(self):
        self.assertIn("install-git-hooks", self.hook.guard("git commit -m x", cwd=self.cecelia))
        # A subdirectory resolves to the same toplevel.
        self.assertIsNotNone(self.hook.guard("git commit -m x", cwd=f"{self.cecelia}/sub"))

    def test_another_projects_commit_is_told_its_own_command(self):
        (pathlib.Path(self.other) / "recital.json").write_text(json.dumps(
            {"log": "x", "reviewers": {}, "commands": {"recital": "r", "install_hooks": "recital init"}}), encoding="utf-8")
        self.assertIn("Run `recital init` once", self.hook.guard(f"git -C {self.sh_other} commit -m x", cwd=self.cecelia))

    def test_a_pr_named_by_repo_gets_the_rules_of_the_project_it_is_in(self):
        other = pathlib.Path(self.other)
        (other / "recital.json").write_text(json.dumps(
            {"log": "x", "reviewers": {}, "commands": {"recital": "r", "install_hooks": "i"},
             "pull_requests": {"max_words": 3}}), encoding="utf-8")
        for repo, where in (("o/other", self.other), ("o/this", str(self.hook._REPO_ROOT))):
            with mock.patch.object(self.hook, "origin_slug", side_effect=lambda d: "o/other" if d == self.other else "o/this"):
                ((_, _, _, project),) = self.hook._pr_segments(f"gh pr create -R {repo} --body x", self.other)
                self.assertEqual(project, where)
                said = self.hook.length_guard(f"gh pr create -R {repo} --body 'one two three four'", self.other)
                self.assertEqual("at most 3" in (said or ""), repo == "o/other")
                self.assertEqual(list(self.hook._pr_segments("gh pr create -R o/third --body x", self.other)), [])

    def test_cecelia_commit_passes_once_hooks_installed(self):
        self.hook._git("config", "core.hooksPath", ".githooks", cwd=self.cecelia)
        self.assertIsNone(self.hook.guard("git commit -m x", cwd=self.cecelia))
        self.assertIsNotNone(self.hook.guard("git commit -n -m x", cwd=self.cecelia))

    def test_cd_into_other_repo_is_allowed(self):
        # The reported case: session cwd is a cecelia checkout, the commit isn't.
        self.assertIsNone(self.hook.guard(f"cd {self.sh_other} && git commit -m x", cwd=self.cecelia))
        self.assertIsNone(self.hook.guard("cd ../other && git commit -m x", cwd=self.cecelia))

    def test_cd_into_cecelia_blocks(self):
        self.assertIsNotNone(self.hook.guard(f"cd {self.sh_cecelia} && git commit -m x", cwd=self.other))
        self.assertIsNotNone(self.hook.guard("cd ../cecelia; cd sub && git commit -m x", cwd=self.other))

    def test_git_dash_c(self):
        self.assertIsNone(self.hook.guard(f"git -C {self.sh_other} commit -m x", cwd=self.cecelia))
        self.assertIsNotNone(self.hook.guard(f"git -C {self.sh_cecelia} commit -m x", cwd=self.other))
        # Relative `-C` composes on top of a preceding `cd`.
        self.assertIsNotNone(self.hook.guard(f"cd {self.sh_root} && git -C cecelia commit -m x",
                                             cwd=self.other))

    def test_global_c_option_naming_commit_is_not_the_subcommand(self):
        self.assertIsNone(self.hook.guard(
            f"git -c commit.gpgsign=false -C {self.sh_other} commit -m x", cwd=self.cecelia))

    def test_each_commit_in_a_chain_is_judged_on_its_own_dir(self):
        cmd = f"git -C {self.sh_other} commit -m x && git -C {self.sh_cecelia} commit -m y"
        self.assertIsNotNone(self.hook.guard(cmd, cwd=self.other))

    def test_unresolvable_dir_falls_back_to_session_cwd(self):
        # Fail closed: when the text doesn't pin the dir, the session cwd is checked as if it
        # were cecelia — the pre-scoping behaviour, marker not consulted.
        for cmd in ('cd "$WT" && git commit -m x', "cd $(mktemp -d) && git commit -m x",
                    "cd - && git commit -m x", f"git --git-dir={self.other}/.git commit -m x",
                    f"GIT_DIR={self.other}/.git git commit -m x"):
            with self.subTest(cmd=cmd):
                self.assertIsNotNone(self.hook.guard(cmd, cwd=self.cecelia))

    def test_unresolvable_dir_from_a_non_repo_cwd_allows(self):
        # Unchanged from before: the fallback only blocks when the session cwd is a repo.
        self.assertIsNone(self.hook.guard('cd "$WT" && git commit -m x', cwd=str(self.root)))

    def test_a_cd_in_quoted_text_does_not_move_the_commit(self):
        o = self.sh_other
        for lead in (f'git commit -m "a; cd {o}"', f'git commit -m "note\n\ncd {o}\n"', f"echo 'x\ncd {o}'",
                     f'echo "say \\"hi\\"; cd {o}"', f"echo $'it\\'s; cd {o}'", f"true  # it's; cd {o}",
                     f"cat > m.txt <<'EOF'\nit's\ncd {o}\nEOF", f'git commit -m "$(cat <<EOF\na "quoted" word\ncd {o}\nEOF\n)"'):
            with self.subTest(lead):
                self.assertEqual(self.hook._commit_target(lead + "\n", len(lead) + 1, "git commit -m x", self.cecelia),
                                 self.cecelia)
                self.assertIsNotNone(self.hook.guard(f"{lead}\ngit commit -m x --no-verify", cwd=self.cecelia))

    def test_a_flag_after_an_escaped_or_unpaired_quote_is_still_seen(self):
        self.hook._git("config", "core.hooksPath", ".githooks", cwd=self.cecelia)
        for msg in ("don\\'t","$'don\\'t'", "\"$(cat <<'EOF'\nan inch: 1\"\nEOF\n)\""):
            with self.subTest(msg):
                self.assertIsNone(self.hook.guard(f"git commit -m {msg}", cwd=self.cecelia))
                self.assertIsNotNone(self.hook.guard(f"git commit -m {msg} --no-verify", cwd=self.cecelia))

    def test_a_command_continued_over_lines_is_still_checked(self):
        for cmd in ("git \\\n  commit -m x --no-verify", f"git -C {self.sh_cecelia} \\\n  commit -m x --no-verify",
                    "git commit -m x \\\n  --no-verify",
                    f"git -C {self.sh_other} commit -m x  # note \\\ngit commit -m y --no-verify",
                    "bash <<'EOF'\ngit \\\n  commit -m x --no-verify\nEOF",
                    "out=\"$(git \\\n  commit -m x --no-verify)\"",
                    "gh pr \\\n  create --title t --body 'no footer'",
                    "gh api \\\n  repos/o/r/pulls -f title=t -f body='no footer'"):
            with self.subTest(cmd), mock.patch.object(self.hook, "record_requests"), \
                    mock.patch.object(self.hook.attribution, "caller_stamp", return_value={"model": "m"}), \
                    mock.patch.object(self.hook, "_load_tool_call", return_value={
                        "tool_name": "Bash", "tool_input": {"command": cmd}, "cwd": self.cecelia}):
                self.assertEqual(self.hook.main([]), 2)

    def test_joining_continued_lines_does_not_hide_the_next_line(self):
        for cmd in ("true  # note \\\ncd /b", "cat > f <<'EOF'\ncd /a\nend \\\nEOF\ncd /b"):
            with self.subTest(cmd):
                self.assertEqual(self.hook.join_continued_lines(cmd), cmd)
        self.assertEqual(self.hook.join_continued_lines("a \\\n b '\\\n' \\\\\nc"), "a  b '' \\\\\nc")

    def test_a_flag_named_in_a_message_does_not_lose_the_directory(self):
        cmd = 'git commit -m "document --git-dir"'
        self.assertEqual(self.hook._commit_target(cmd, 0, cmd, self.cecelia), self.cecelia)

    def test_a_real_cd_after_quoted_text_or_with_a_quoted_path_still_counts(self):
        odd = self.root / "dir; x"
        odd.mkdir()
        for lead, want in ((f'git commit -m "note (cd into it)" && cd {self.sh_other} && ', self.other),
                           (f"true  # don't\ncd {self.sh_other} && echo 'x' && ", self.other),
                           (f"cat <<<x\ncd {self.sh_other} && ", self.other),
                           (f"echo $((1<<n))\ncd {self.sh_other} && ", self.other),
                           (f"cat > m.txt <<'EOF'\nit's\nEOF\ncd {self.sh_other} && ", self.other),
                           (f"cd {shlex.quote(str(odd))} && ", str(odd))):
            with self.subTest(lead):
                self.assertEqual(self.hook._commit_target(lead, len(lead), "git commit -m x", self.cecelia), want)


class CommitMsgHookTest(unittest.TestCase):
    """git `commit-msg` entry point: gates run on the real message file; resolutions written."""

    def setUp(self):
        self.hook = _load_hook()
        self._tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmp.cleanup)
        self.log_path = pathlib.Path(self._tmp.name) / "events.jsonl"
        env = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(self.log_path)})
        env.start()
        self.addCleanup(env.stop)
        # These tests run inside Claude Code (CLAUDECODE=1); the agent gate has its own tests.
        os.environ.pop("CLAUDECODE", None)
        self.head = "9" * 40
        # Nothing staged unless a test says so: the repro gate reads the git index, and the real one
        # (a branch that deletes a RESULT-REVIEW repro) would block these commits.
        for name, value in (("_current_head_sha", self.head), ("_current_branch", "feat/x"),
                            ("_current_pr", None), ("_in_sequencer_commit", False),
                            ("_staged_changed_files", []), ("_staged_added_files", [])):
            p = mock.patch.object(self.hook, name, return_value=value)
            p.start()
            self.addCleanup(p.stop)

    def _msg_file(self, text: str) -> str:
        path = pathlib.Path(self._tmp.name) / "COMMIT_EDITMSG"
        path.write_text(text, encoding="utf-8")
        return str(path)

    def _resolved(self):
        return [e for e in read_events(self.log_path) if e["event"].endswith("_resolved")]

    def test_slug_pair_in_message_file_writes_resolution(self):
        append_event("fanout_audit_run", {"duration_s": 1.0}, commit=self.head, branch="feat/x")
        append_event("fanout_audit_finding", {"slug": "fanout-abcd1234", "file": "x.py",
                     "line": 1, "desc": "d", "marker": "confirmed"},
                     commit=self.head, branch="feat/x")
        rc = self.hook.main(["--commit-msg", self._msg_file(
            "fix: thing\n\n- [fanout-abcd1234: fixed_pre_commit] x [**confirmed**]\n")])
        self.assertEqual(rc, 0)
        self.assertEqual([(e["payload"]["slug"], e["payload"]["outcome"]) for e in self._resolved()],
                         [("fanout-abcd1234", "fixed_pre_commit")])

    def test_a_commit_changing_the_result_reviews_repro_needs_false_positive(self):
        repro = "# RESULT-" "REVIEW: result-0000aaaa\ndef test_two_groups_get_their_own_flow(): ...\n"
        with mock.patch.object(self.hook, "_staged_changed_files", return_value=["python/cecelia/tests/test_r.py"]), \
                mock.patch.object(self.hook, "_head_text", return_value=repro):
            blocked = self.hook.main(["--commit-msg", self._msg_file("fix: relax the flow test\n")])
            self.assertEqual(blocked, 1)
            allowed = self.hook.main(["--commit-msg", self._msg_file(
                "test: the repro expected px\n\n[result-0000aaaa: false_positive: the repro expects px, the spec is um]\n")])
            self.assertEqual(allowed, 0)
        (row,) = [e["payload"] for e in read_events(self.log_path) if e["event"] == "result_review_test_edited"]
        self.assertEqual((row["slug"], row["file"]), ("result-0000aaaa", "python/cecelia/tests/test_r.py"))

    def test_held_tests_names_an_edited_repro_before_any_commit(self):
        repro = "# RESULT-" "REVIEW: result-0000aaaa\n@test f() == 1\n"
        for staged, code in ((repro.replace("== 1", "== 2"), 1), (repro + "@test g()\n", 0)):
            out = io.StringIO()
            with mock.patch.object(self.hook, "_staged_changed_files", return_value=["t.jl"]), \
                    mock.patch.object(self.hook, "_staged_text", return_value=staged), \
                    mock.patch.object(self.hook, "_head_text", return_value=repro), contextlib.redirect_stdout(out):
                self.assertEqual(self.hook.main(["--held-tests"]), code)
            self.assertEqual(out.getvalue(), "`t.jl` holds the repro for `result-0000aaaa`\n" if code else "")

    def test_moving_a_repro_into_a_file_of_its_own_needs_no_tag(self):
        # A repro committed inside a big test file holds the whole file; moving it into its own file,
        # marker in the header, is the sanctioned way out. Left behind, or marker lower down: still held.
        old, new = "app/test/suite/big.jl", "app/test/suite/rr_x.jl"
        marker = "# RESULT-" "REVIEW: result-0000bbbb"
        head = {old: f"a = 1\n@test f()   {marker}\n"}

        def run(staged: dict[str, str]) -> int:
            with mock.patch.object(self.hook, "_staged_changed_files", return_value=[old]), \
                    mock.patch.object(self.hook, "_head_text", side_effect=lambda p: head.get(p, "")), \
                    mock.patch.object(self.hook, "_staged_added_files", return_value=[p for p in staged if p != old]), \
                    mock.patch.object(self.hook, "_staged_text", side_effect=lambda p: staged.get(p, "")):
                return self.hook.main(["--commit-msg", self._msg_file("test: move the repro\n")])

        self.assertEqual(run({old: "a = 1\n", new: f"{marker}\n@test f()\n"}), 0)
        # left behind AND edited (an edit that keeps every assertion line is not held at all)
        self.assertEqual(run({old: f"a = 1\n@test f() == 2   {marker}\n", new: f"{marker}\n@test f()\n"}), 1)
        self.assertEqual(run({old: "a = 1\n", new: "\n" * 8 + f"@test f()   {marker}\n"}), 1)
        self.assertEqual(run({old: "a = 1\n"}), 1)

    def test_an_edit_that_keeps_every_assertion_needs_no_tag(self):
        # A repro whose fake backend had to change shape (a real `Response` instead of `{ok, json}`)
        # still expects the same thing, and so does one with a new test added beside it; changing or
        # dropping an assertion is still an edit.
        path = "frontend/src/stores/raceRepro.test.ts"
        head = ("// RESULT-" "REVIEW: result-0000cccc\n"
                "const reply = () => ({ ok: true, json: async () => ({ count: 1 }) })\n"
                "it('keeps the newest count', async () => {\n"
                "  expect(store.counts['/A']).toEqual({ count: 100 })\n"
                "  expect(stale)\n    .toBe(false)\n})\n")

        def run(staged: str) -> int:
            with mock.patch.object(self.hook, "_staged_changed_files", return_value=[path]), \
                    mock.patch.object(self.hook, "_head_text", return_value=head), \
                    mock.patch.object(self.hook, "_staged_text", return_value=staged):
                return self.hook.main(["--commit-msg", self._msg_file("test: real Response in the stub\n")])

        stub_only = head.replace("({ ok: true, json: async () => ({ count: 1 }) })",
                                 "new Response(JSON.stringify({ count: 1 }), { status: 200 })")
        self.assertEqual(run(stub_only), 0)
        self.assertEqual(run(stub_only.replace("{ count: 100 }", "{ count: 1 }")), 1)
        self.assertEqual(run(stub_only.replace("    .toBe(false)", "    .toBe(true)")), 1)
        self.assertEqual(run(stub_only + "  expect(other).toBe(1)\n"), 0)   # added beside it
        self.assertEqual(run(stub_only.replace("  expect(stale)\n", "") + "  expect(stale)\n"), 0)   # moved
        self.assertEqual(run(stub_only.replace("  expect(stale)\n", "")), 1)   # one dropped
        self.assertEqual(run(stub_only.replace("RESULT-" "REVIEW: result-0000cccc", "")), 1)
        self.assertEqual(run(""), 1)   # deleted

    def test_a_new_testset_in_a_shared_suite_file_needs_no_tag(self):
        # 2026-12-11, B86: an unattended fix added a testset to app/test/suite/chain.jl, which also holds
        # four repros lower down, and the gate stopped its commit though no repro line changed
        path = "app/test/suite/chain.jl"
        head = ("@testset \"chain\" begin\n  @test a == 1\n"
                "  # RESULT-" "REVIEW: result-84fa9e9d\n  @test run_chain(c) == 2\nend\n")
        added = head + "@testset \"same name replaces\" begin\n  @test length(nodes) == 2\nend\n"
        with mock.patch.object(self.hook, "_staged_changed_files", return_value=[path]), \
                mock.patch.object(self.hook, "_head_text", return_value=head):
            with mock.patch.object(self.hook, "_staged_text", return_value=added):
                self.assertEqual(self.hook.main(["--commit-msg", self._msg_file("fix: b\n")]), 0)
            with mock.patch.object(self.hook, "_staged_text",
                                   return_value=added.replace("run_chain(c) == 2", "run_chain(c) == 3")):
                self.assertEqual(self.hook.main(["--commit-msg", self._msg_file("fix: b\n")]), 1)

    def test_a_file_without_the_marker_is_not_held(self):
        with mock.patch.object(self.hook, "_staged_changed_files", return_value=["a.py"]), \
                mock.patch.object(self.hook, "_head_text", return_value="def f(): ...\n"):
            self.assertEqual(self.hook.main(["--commit-msg", self._msg_file("fix: a\n")]), 0)

    def test_untagged_finding_blocks_with_exit_1(self):
        append_event("fanout_audit_run", {"duration_s": 1.0}, commit=self.head, branch="feat/x")
        rc = self.hook.main(["--commit-msg", self._msg_file("x [**confirmed**]\n")])
        self.assertEqual(rc, 1)
        self.assertEqual(self._resolved(), [])

    def test_comment_lines_are_ignored(self):
        # git strips `#` lines from the commit; a commented-out finding must not count.
        rc = self.hook.main(["--commit-msg", self._msg_file(
            "small fix\n# - x [**confirmed**]\n")])
        self.assertEqual(rc, 0)

    def test_merge_commit_is_skipped_entirely(self):
        append_event("fanout_audit_finding", {"slug": "fanout-abcd1234", "file": "x.py",
                     "line": 1, "desc": "d", "marker": "confirmed"},
                     commit=self.head, branch="feat/x")
        with mock.patch.object(self.hook, "_in_sequencer_commit", return_value=True):
            rc = self.hook.main(["--commit-msg", self._msg_file("Merge branch 'main'\n")])
        self.assertEqual(rc, 0)   # gate 3 would block on the untagged finding without the skip
        self.assertEqual(self._resolved(), [])

    def test_agent_commit_without_recital_run_blocks(self):
        # Session 3658f232 (2026-09-30): no findings, copied check trailer, no recital — passed.
        with mock.patch.dict(os.environ, {"CLAUDECODE": "1"}):
            rc = self.hook.main(["--commit-msg", self._msg_file(
                "fix: thing\n\nConvention check: no findings. Inventory check: run\n")])
        self.assertEqual(rc, 1)

    def _stamped(self, subject: str = "fix: thing") -> str:
        from cecelia.effectiveness.recital import recital_stamp
        return f"{subject}\n\n_Fanout audit: no fanout audit needed_\n\n{recital_stamp('feat/x', self.head)}\n"

    def test_agent_commit_with_recital_run_passes(self):
        append_event("convention_check_run", {"duration_s": 1.0}, commit=self.head, branch="feat/x")
        with mock.patch.dict(os.environ, {"CLAUDECODE": "1"}):
            rc = self.hook.main(["--commit-msg", self._msg_file(self._stamped())])
        self.assertEqual(rc, 0)

    def test_agent_commit_with_run_but_no_recital_body_blocks(self):
        # Recital ran, but the message was built from the wrong temp file and carried no body.
        append_event("convention_check_run", {"duration_s": 1.0}, commit=self.head, branch="feat/x")
        body = pathlib.Path(self._tmp.name) / "recital-body.md"
        with mock.patch.dict(os.environ, {"CLAUDECODE": "1"}), \
                mock.patch.object(self.hook, "recital_body_path", return_value=body):
            reason = self.hook.agent_recital_gate("fix: thing\n\nReservations: none.\n")
            rc = self.hook.main(["--commit-msg", self._msg_file("fix: thing\n\nReservations: none.\n")])
        self.assertEqual(rc, 1)
        self.assertIn("_Recital stamp:", reason)
        self.assertIn(str(body), reason)

    def test_human_commit_needs_no_stamp(self):
        append_event("convention_check_run", {"duration_s": 1.0}, commit=self.head, branch="feat/x")
        rc = self.hook.main(["--commit-msg", self._msg_file("fix: thing\n")])
        self.assertEqual(rc, 0)

    def test_agent_gate_ignores_other_branch_run(self):
        append_event("fanout_audit_run", {"duration_s": 1.0}, commit=self.head, branch="other")
        with mock.patch.dict(os.environ, {"CLAUDECODE": "1"}):
            rc = self.hook.main(["--commit-msg", self._msg_file("fix: thing\n")])
        self.assertEqual(rc, 1)

    def test_human_commit_needs_no_recital(self):
        rc = self.hook.main(["--commit-msg", self._msg_file("fix: thing\n")])
        self.assertEqual(rc, 0)

    def test_skip_env_bypasses(self):
        with mock.patch.dict(os.environ, {"CECELIA_SKIP_RECITAL_CHECK": "1"}):
            rc = self.hook.main(["--commit-msg", self._msg_file("x [**confirmed**]\n")])
        self.assertEqual(rc, 0)


class ForeignStampTest(unittest.TestCase):
    """Gate 0: a message carrying recital output for a DIFFERENT change blocks.

    The incident: two sessions sharing one scratchpad each ran `pixi run recital > <same
    path>`. Both shells opened (and truncated) the file before either wrote; each wrote from
    offset 0 through its own descriptor, so the shorter, later write replaced only the head of
    the longer one. The file read as run B's body + the tail of run A's, and the session that
    committed it shipped another change's review as its evidence.
    """

    def setUp(self):
        self.hook = _load_hook()
        self.head = "d" * 40
        for name, value in (("_current_head_sha", self.head), ("_current_branch", "feat/mine")):
            p = mock.patch.object(self.hook, name, return_value=value)
            p.start()
            self.addCleanup(p.stop)
        from cecelia.effectiveness.recital import recital_stamp
        self.stamp = recital_stamp

    def _body(self, branch: str, sha: str, n: int) -> str:
        return ("_Fanout audit: run_\n" + f"evidence for {branch}\n" * n
                + self.stamp(branch, sha) + "\n")

    def test_own_stamp_passes(self):
        self.assertIsNone(self.hook.check("subject\n\n" + self._body("feat/mine", self.head, 1)))

    def test_no_stamp_passes(self):
        # the manual fallback protocol carries no stamp
        self.assertIsNone(self.hook.check("subject\n\n_Fanout audit: run_\n"))

    def test_unknown_parts_pass(self):
        self.assertIsNone(self.hook.check("x\n" + self.stamp(None, None)))

    def test_other_branch_blocks(self):
        reason = self.hook.check("x\n" + self._body("feat/other", self.head, 1))
        self.assertIsNotNone(reason)
        self.assertIn("different change", reason)

    def test_other_parent_sha_blocks(self):
        self.assertIsNotNone(self.hook.check("x\n" + self._body("feat/mine", "e" * 40, 1)))

    def test_spliced_shared_file_blocks(self):
        # Reproduce the splice itself, then check the hook on what the reader would paste.
        with tempfile.TemporaryDirectory() as td:
            path = pathlib.Path(td) / "recital.txt"
            other = open(path, "w", encoding="utf-8")   # session A's `>` (truncates)
            mine = open(path, "w", encoding="utf-8")    # session B's `>` (truncates, empty)
            other.write(self._body("feat/other", "e" * 40, 20)); other.close()   # A finishes first
            mine.write(self._body("feat/mine", self.head, 2)); mine.close()      # B, shorter
            spliced = path.read_text(encoding="utf-8")
        self.assertTrue(spliced.startswith(self._body("feat/mine", self.head, 2)))
        self.assertIn(self.stamp("feat/other", "e" * 40), spliced)              # A's tail survived
        self.assertIsNotNone(self.hook.check("subject\n\n" + spliced))


if __name__ == "__main__":
    unittest.main()
