"""Tests for the effectiveness log's append + read + rollup contract.

The log itself is the substrate for the rollup script and (later) for usage-weighted spot-
check queries. The invariants pinned here are the ones that would silently corrupt the
downstream aggregates:

- **Unknown event types reject** — a mis-spelled `fanout_audit_findng` wouldn't be caught
  by the rollup script (which loops over known types), so it must be caught at write time.
- **Unknown outcomes reject** — same reason: an outcome outside the closed vocabulary is
  invisible to every aggregate that indexes by it.
- **Malformed lines skip cleanly on read** — a partial write at process kill would otherwise
  wedge every reader; the log must survive it.
- **The rollup handles zero events** — the very first invocation on a fresh install writes a
  placeholder public artifact, not a crash.
"""
from __future__ import annotations

import io
import json
import os
import pathlib
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness import (
    EVENT_TYPES,
    OUTCOME_VOCABULARY,
    SCHEMA_VERSION,
    UnknownEventError,
    UnknownOutcomeError,
    append_event,
    read_events,
    render_rollup,
)


class AppendEventTest(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmp.cleanup)
        self.log_path = pathlib.Path(self._tmp.name) / "events.jsonl"

    def _rows(self):
        return list(read_events(self.log_path))

    def test_append_writes_a_valid_row(self):
        row = append_event(
            "fanout_audit_run",
            {"hunks_reviewed": 3, "duration_s": 27.4},
            session="test-session",
            pr="#1234",
            commit="abc123",
            log_path=self.log_path,
        )
        self.assertEqual(row["schema_version"], SCHEMA_VERSION)
        self.assertEqual(row["event"], "fanout_audit_run")
        self.assertEqual(row["session"], "test-session")
        self.assertEqual(row["pr"], "#1234")
        self.assertEqual(row["payload"]["hunks_reviewed"], 3)
        self.assertTrue(row["ts"].endswith("Z"))

        rows = self._rows()
        self.assertEqual(len(rows), 1)
        self.assertEqual(rows[0], row)

    def test_append_creates_parent_directory(self):
        # Nested path — parent doesn't exist yet.
        deep = pathlib.Path(self._tmp.name) / "a" / "b" / "c" / "events.jsonl"
        append_event("fanout_audit_run", {}, log_path=deep)
        self.assertTrue(deep.exists())

    def test_unknown_event_type_rejected(self):
        # A mis-spelled type must not silently corrupt aggregates.
        with self.assertRaises(UnknownEventError):
            append_event("fanout_audit_findng", {}, log_path=self.log_path)
        self.assertEqual(self._rows(), [])

    def test_unknown_outcome_rejected(self):
        # Outcomes outside the closed vocabulary would be invisible to every aggregate.
        with self.assertRaises(UnknownOutcomeError):
            append_event(
                "fanout_audit_finding",
                {"outcome": "kinda_fine"},
                log_path=self.log_path,
            )
        self.assertEqual(self._rows(), [])

    def test_every_event_type_and_outcome_is_writable(self):
        # The closed lists are load-bearing — an entry that can't round-trip is a bug.
        # (`retrospective_miss` has no `outcome` field per plan; omit for that one.)
        for event in EVENT_TYPES:
            payload = {"outcome": "fixed_pre_commit"} if event.endswith("_finding") or event == "ratchet_hit" else {}
            append_event(event, payload, log_path=self.log_path)
        rows = self._rows()
        self.assertEqual({r["event"] for r in rows}, set(EVENT_TYPES))

    def test_all_documented_outcomes_are_accepted(self):
        for outcome in OUTCOME_VOCABULARY:
            append_event("fanout_audit_finding", {"outcome": outcome}, log_path=self.log_path)
        self.assertEqual(len(self._rows()), len(OUTCOME_VOCABULARY))

    def test_branch_field_round_trips(self):
        # The `branch` field is the safety net for `pr` resolution — the rollup joins
        # branch → PR when `pr` is null at write time. Must land on the row + read back.
        row = append_event(
            "fanout_audit_run", {}, branch="feat/log-branch-capture", log_path=self.log_path,
        )
        self.assertEqual(row["branch"], "feat/log-branch-capture")
        self.assertEqual(self._rows()[0]["branch"], "feat/log-branch-capture")

    def test_branch_defaults_to_null(self):
        # Old callers that don't pass `branch` get null — backwards compatible.
        row = append_event("fanout_audit_run", {}, log_path=self.log_path)
        self.assertIsNone(row["branch"])

    def test_source_defaults_to_live(self):
        append_event("fanout_audit_run", {}, log_path=self.log_path)
        self.assertEqual(self._rows()[0]["source"], "live")

    def test_retrospective_source_tag_preserved(self):
        append_event(
            "fanout_audit_finding",
            {"outcome": "fixed_pre_commit"},
            source="retrospective_2026Q3",
            log_path=self.log_path,
        )
        self.assertEqual(self._rows()[0]["source"], "retrospective_2026Q3")

    def test_read_events_skips_malformed_lines(self):
        # A partial write at process kill must not wedge the reader.
        with self.log_path.open("w", encoding="utf-8") as fh:
            fh.write('{"event": "fanout_audit_run", "schema_version": 1, "ts": "2026-01-01T00:00:00Z", "session": "s", "source": "live", "pr": null, "commit": null, "payload": {}}\n')
            fh.write("this is not valid json\n")
            fh.write('{"event": "fanout_audit_run", "schema_version": 1, "ts": "2026-01-01T00:00:01Z", "session": "s", "source": "live", "pr": null, "commit": null, "payload": {}}\n')
        rows = self._rows()
        self.assertEqual(len(rows), 2)

    def test_read_events_on_missing_file_returns_empty(self):
        missing = pathlib.Path(self._tmp.name) / "does-not-exist.jsonl"
        self.assertEqual(list(read_events(missing)), [])


class EmittedEventsTest(unittest.TestCase):
    """Every event a source file emits is in `EVENT_TYPES`: a test that fakes the log never reaches
    `append_event`'s check, so a missing one fails only in the real run."""

    _REPO = pathlib.Path(__file__).resolve().parents[3]
    #: `append_event("x"`, and a module constant named EVENT / *_EVENT (how most emitters name theirs)
    _LITERAL = __import__("re").compile(r"append_event\(\s*[\"']([a-z_]+)[\"']")
    _CONSTANT = __import__("re").compile(r"^[A-Z_]*EVENT\s*=\s*[\"']([a-z_]+)[\"']", __import__("re").M)

    def test_every_emitted_event_is_in_the_taxonomy(self):
        roots = [self._REPO / "scripts", self._REPO / "python" / "cecelia", self._REPO / ".claude" / "hooks"]
        found: dict[str, str] = {}
        for root in roots:
            for path in root.rglob("*.py"):
                if "tests" in path.relative_to(self._REPO).parts:
                    continue
                text = path.read_text(encoding="utf-8", errors="replace")
                for m in [*self._LITERAL.finditer(text), *self._CONSTANT.finditer(text)]:
                    found.setdefault(m[1], str(path.relative_to(self._REPO)))
        self.assertIn("agent_found_issue", found)   # the scan reaches the emitters at all
        missing = {e: where for e, where in found.items() if e not in EVENT_TYPES}
        self.assertEqual(missing, {}, "add these to EVENT_TYPES in python/cecelia/effectiveness/log.py")


class LogEventCliTest(unittest.TestCase):
    """`scripts/log_event.py` stores `--commit` as the full SHA: the commit hook's `_same_change`
    matches a hand-logged `_run` / `_finding` row against the full HEAD SHA by string."""

    _REPO = pathlib.Path(__file__).resolve().parents[3]

    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmp.cleanup)
        self.log_path = pathlib.Path(self._tmp.name) / "events.jsonl"
        sys.path.insert(0, str(self._REPO / "scripts"))
        self.addCleanup(sys.path.remove, str(self._REPO / "scripts"))
        import log_event
        self.log_event = log_event

    def _log(self, *argv: str, stdin: str | None = None) -> dict:
        with mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(self.log_path)}), mock.patch.object(sys, "argv", ["log_event.py", *argv]), \
             mock.patch.object(sys, "stdin", io.StringIO(stdin or "")), \
             mock.patch("builtins.print"):
            self.assertEqual(self.log_event.main(), 0)
        return list(read_events(self.log_path))[-1]

    def test_short_commit_is_stored_full(self):
        head = subprocess.run(["git", "rev-parse", "HEAD"], cwd=str(self._REPO), capture_output=True,
                              text=True, encoding="utf-8").stdout.strip()
        if not head:
            self.skipTest("not a git checkout")
        self.assertEqual(self._log("--event", "fanout_audit_run", "--commit", head[:8])["commit"], head)
        stdin = json.dumps({"event": "fanout_audit_run", "commit": head[:8]})
        self.assertEqual(self._log("--stdin", stdin=stdin)["commit"], head)

    def test_unresolvable_commit_is_kept(self):
        self.assertEqual(self._log("--event", "fanout_audit_run", "--commit", "zzzz")["commit"], "zzzz")
        self.assertIsNone(self._log("--event", "fanout_audit_run")["commit"])


class RollupTest(unittest.TestCase):
    def test_rollup_names_no_local_path(self):
        # the file is committed: a finding quoting a repro command or a record by its path on this machine
        events = [{"event": "fanout_audit_finding", "source": "live", "ts": "2026-01-01T00:00:00Z", "branch": "b",
                   "payload": {"slug": "fanout-x", "file": "a.py", "line": 3,
                               "desc": "run `/home/someone/.cecelia-effectiveness/judge-worktree/.pixi/bin/python "
                                       "_review/p.py`; `~/.cecelia-effectiveness/requests/` holds 8"}}]
        md = render_rollup(events, rendered_ts="2026-02-01T00:00:00Z", pr_lookup=lambda b, c: None)
        self.assertNotIn("/home/", md)
        self.assertNotIn("~/", md)
        self.assertIn("run `<path> _review/p.py`; `<path>` holds 8", md)
        self.assertNotIn("~/", render_rollup([], rendered_ts="2026-02-01T00:00:00Z"))

    def test_rollup_with_zero_events_renders_placeholder(self):
        # The very first invocation on a fresh install must produce a valid public artifact,
        # not a crash.
        md = render_rollup([], rendered_ts="2026-01-01T00:00:00Z")
        self.assertIn("no events logged yet", md)
        self.assertIn("What this log cannot measure", md)

    def test_rollup_counts_events_and_splits_live_vs_retrospective(self):
        events = [
            {"event": "fanout_audit_run", "source": "live", "ts": "2026-01-01T00:00:00Z", "payload": {"duration_s": 20}},
            {"event": "fanout_audit_run", "source": "live", "ts": "2026-01-02T00:00:00Z", "payload": {"duration_s": 30}},
            {"event": "fanout_audit_finding", "source": "retrospective_2026Q3", "ts": "2025-09-01T00:00:00Z", "payload": {"outcome": "fixed_pre_commit"}},
        ]
        md = render_rollup(events, rendered_ts="2026-02-01T00:00:00Z")
        self.assertIn("3 events logged", md)
        self.assertIn("2 live", md)
        self.assertIn("1 retrospective", md)
        self.assertIn("Fanout audit", md)
        self.assertIn("`fixed_pre_commit`: 1", md)


    def test_rollup_splits_errored_runs_and_excludes_them_from_median(self):
        # A reviewer subprocess that times out or exits non-zero writes a `_run` row with
        # `error` in the payload (see `_run_reviewer` in recital.py). Before this split, an
        # errored run counted as a normal one — a 180s timeout followed by a clean 20s
        # retry rendered as "2 runs · median 100s", indistinguishable from two slow runs.
        # Now the errored count is called out, and the median comes from successful runs only.
        events = [
            {"event": "fanout_audit_run", "source": "live", "payload": {"duration_s": 20.0}},
            {"event": "fanout_audit_run", "source": "live",
             "payload": {"duration_s": 180.0, "error": "claude timed out after 180.0s"}},
            {"event": "fanout_audit_run", "source": "live", "payload": {"duration_s": 22.0}},
        ]
        md = render_rollup(events, rendered_ts="2026-01-01T00:00:00Z")
        self.assertIn("**3 runs** (1 errored)", md)
        # Median over successful (20, 22) — sorted[1] = 22.
        self.assertIn("median duration 22.0s", md)

    def test_rollup_folds_old_and_new_event_names_for_fanout(self):
        # The rename from sibling_audit_* to fanout_audit_* leaves pre-rename rows in the
        # append-only log forever. Rollup must fold both under the same mechanism section.
        events = [
            {"event": "sibling_audit_run", "source": "live", "payload": {"duration_s": 18.0}},
            {"event": "fanout_audit_run", "source": "live", "payload": {"duration_s": 20.0}},
            {"event": "sibling_audit_finding", "source": "live", "payload": {"outcome": "fixed_pre_commit"}},
            {"event": "fanout_audit_finding", "source": "live", "payload": {"outcome": "false_positive"}},
        ]
        md = render_rollup(events, rendered_ts="2026-01-01T00:00:00Z")
        # ONE Fanout audit section (not two).
        self.assertEqual(md.count("## Fanout audit"), 1)
        # Both runs counted.
        self.assertIn("**2 runs**", md)
        # Both findings counted with their outcomes.
        self.assertIn("**2 findings**", md)
        self.assertIn("`fixed_pre_commit`: 1", md)
        self.assertIn("`false_positive`: 1", md)

    def test_rollup_renders_per_finding_rows_with_pr_and_outcome(self):
        # P2 of FINDINGS_EMISSION_PLAN.md: findings with resolutions render as evidence rows,
        # not just as a count. Every count in the summary must be traceable to a PR line.
        events = [
            {"event": "fanout_audit_run", "source": "live", "ts": "2026-09-26T10:00:00Z",
             "payload": {"duration_s": 18.0}},
            {"event": "fanout_audit_finding", "source": "live", "ts": "2026-09-26T10:00:01Z",
             "pr": "#1300",
             "payload": {"slug": "fanout-abcd1234", "file": "app/src/foo.jl", "line": 42,
                         "desc": "resolve_ref sibling not updated", "marker": "confirmed"}},
            # Author committed with `[fanout-abcd1234: fixed_pre_commit]` → P3 hook wrote:
            {"event": "fanout_audit_finding_resolved", "source": "live",
             "ts": "2026-09-26T10:05:00Z", "pr": "#1300", "commit": "deadbeef",
             "payload": {"slug": "fanout-abcd1234", "outcome": "fixed_pre_commit"}},
        ]
        md = render_rollup(events, rendered_ts="2026-09-26T11:00:00Z")

        # Summary counts the finding.
        self.assertIn("**1 findings**", md)
        self.assertIn("`fixed_pre_commit`: 1", md)
        # And the per-finding row shows PR + file + desc + outcome tag.
        self.assertIn("#1300", md)
        self.assertIn("`app/src/foo.jl:42`", md)
        self.assertIn("resolve_ref sibling not updated", md)
        self.assertIn("[**fixed_pre_commit**]", md)

    def test_rollup_resolves_pr_from_branch_when_pr_null(self):
        # The common shape: finding + resolved both wrote `pr=null` (recital and hook ran
        # before the PR existed). Both wrote `branch`. The rollup does one gh lookup and
        # renders the PR link exactly as if `pr` had been captured at write time.
        events = [
            {"event": "fanout_audit_finding", "source": "live", "ts": "2026-09-27T10:00:01Z",
             "pr": None, "commit": "aa" * 20, "branch": "feat/log-branch-capture",
             "payload": {"slug": "fanout-77abc123", "file": "x.jl", "line": 1,
                         "desc": "d", "marker": "confirmed"}},
            {"event": "fanout_audit_finding_resolved", "source": "live",
             "ts": "2026-09-27T10:05:00Z", "pr": None, "commit": "bb" * 20,
             "branch": "feat/log-branch-capture",
             "payload": {"slug": "fanout-77abc123", "outcome": "fixed_pre_commit"}},
        ]
        calls: list[str] = []
        def fake_lookup(branch: str, cache):
            calls.append(branch)
            return "#9999" if branch == "feat/log-branch-capture" else None
        md = render_rollup(events, rendered_ts="2026-09-27T11:00:00Z", pr_lookup=fake_lookup)
        self.assertIn("#9999", md)
        # Only one gh call per unique branch — the cache is shared across rows in one render.
        self.assertEqual(calls, ["feat/log-branch-capture"])

    def test_rollup_pr_at_write_time_wins_over_branch_lookup(self):
        # If `pr` was known at write time, no gh lookup fires — the row is authoritative.
        events = [
            {"event": "fanout_audit_finding", "source": "live", "ts": "2026-09-27T10:00:01Z",
             "pr": "#1400", "branch": "feat/x",
             "payload": {"slug": "fanout-abcd1234", "file": "x.jl", "line": 1,
                         "desc": "d", "marker": "confirmed"}},
        ]
        calls: list[str] = []
        def fake_lookup(branch: str, cache):
            calls.append(branch); return "#9999"
        md = render_rollup(events, rendered_ts="2026-09-27T11:00:00Z", pr_lookup=fake_lookup)
        self.assertIn("#1400", md)
        self.assertNotIn("#9999", md)
        self.assertEqual(calls, [])  # no gh call at all

    def test_rollup_omits_pr_when_no_pr_and_no_branch(self):
        # Pre-branch-capture rows carry neither `pr` nor `branch`. Rollup must not crash and
        # must render the row with no PR prefix (same behaviour as before this PR landed).
        events = [
            {"event": "fanout_audit_finding", "source": "live", "ts": "2026-09-27T10:00:01Z",
             "pr": None,
             "payload": {"slug": "fanout-11112222", "file": "x.jl", "line": 1,
                         "desc": "d", "marker": "confirmed"}},
        ]
        def fake_lookup(branch, cache):
            raise AssertionError("gh lookup called when no branch present")
        md = render_rollup(events, rendered_ts="2026-09-27T11:00:00Z", pr_lookup=fake_lookup)
        # No PR text on the row (no `#` prefix on the line).
        self.assertIn("`x.jl:1`", md)
        self.assertNotIn("#", md.split("`x.jl:1`")[0].splitlines()[-1])

    def test_rollup_marks_unresolved_findings(self):
        # A finding with NO matching _finding_resolved event renders as `[**unresolved**]`.
        # This surfaces slipping outcome-tag discipline (findings raised but never resolved).
        events = [
            {"event": "convention_check_finding", "source": "live", "ts": "2026-09-26T10:00:00Z",
             "pr": "#1301",
             "payload": {"slug": "conv-11112222", "file": "frontend/Foo.vue", "line": 7,
                         "desc": "hand-rolled zarr access", "marker": "should reuse"}},
        ]
        md = render_rollup(events, rendered_ts="2026-09-26T11:00:00Z")

        self.assertIn("`unresolved`: 1", md)
        self.assertIn("[**unresolved**]", md)
        self.assertIn("#1301", md)

    def test_rollup_dedupes_finding_by_slug_across_recital_reruns(self):
        # Recital re-run on the same PR emits the same slug twice — should count once, not
        # inflate the finding total.
        events = [
            {"event": "fanout_audit_finding", "source": "live", "ts": "2026-09-26T10:00:00Z",
             "pr": "#1302",
             "payload": {"slug": "fanout-aa11bb22", "file": "a.jl", "line": 1,
                         "desc": "first take", "marker": "confirmed"}},
            {"event": "fanout_audit_finding", "source": "live", "ts": "2026-09-26T10:15:00Z",
             "pr": "#1302",
             "payload": {"slug": "fanout-aa11bb22", "file": "a.jl", "line": 1,
                         "desc": "same finding, second recital", "marker": "confirmed"}},
        ]
        md = render_rollup(events, rendered_ts="2026-09-26T11:00:00Z")
        self.assertIn("**1 findings**", md)  # deduped by slug
        # Latest description wins so the rendered row reflects the current reviewer text.
        self.assertIn("same finding, second recital", md)

    def test_rollup_latest_resolution_wins(self):
        # A finding can be re-resolved (author changed their mind and shipped a follow-up
        # commit reclassifying it). Latest resolution is what the rollup shows.
        events = [
            {"event": "fanout_audit_finding", "source": "live", "ts": "2026-09-26T10:00:00Z",
             "pr": "#1303",
             "payload": {"slug": "fanout-99887766", "file": "b.jl", "line": 2,
                         "desc": "flakey", "marker": "confirmed"}},
            {"event": "fanout_audit_finding_resolved", "source": "live",
             "ts": "2026-09-26T10:05:00Z", "pr": "#1303",
             "payload": {"slug": "fanout-99887766", "outcome": "false_positive"}},
            {"event": "fanout_audit_finding_resolved", "source": "live",
             "ts": "2026-09-27T09:00:00Z", "pr": "#1303",
             "payload": {"slug": "fanout-99887766", "outcome": "fixed_pre_commit"}},
        ]
        md = render_rollup(events, rendered_ts="2026-09-27T10:00:00Z")
        self.assertIn("`fixed_pre_commit`: 1", md)
        self.assertNotIn("`false_positive`: 1", md)
        self.assertIn("[**fixed_pre_commit**]", md)

    def test_rollup_a_fix_on_one_branch_does_not_hide_a_copy_another_shipped(self):
        # slugs carry no branch: feat/x shipped `file:line`, feat/y flagged the same line and fixed
        # it later. The judge (`rules.resolutions`, `bugs.tag`) counts the slug as shipped; so must this.
        finding = {"event": "fanout_audit_finding", "source": "live", "pr": None,
                   "payload": {"slug": "fanout-5a5a5a5a", "file": "d.jl", "line": 4,
                               "desc": "same line, two worktrees", "marker": "confirmed"}}
        events = [
            {**finding, "ts": "2026-10-06T10:00:00Z", "branch": "feat/x"},
            {"event": "fanout_audit_finding_resolved", "source": "live", "ts": "2026-10-06T10:05:00Z",
             "branch": "feat/x", "payload": {"slug": "fanout-5a5a5a5a", "outcome": "shipped_with_finding",
                                             "reason": "follow-up"}},
            {**finding, "ts": "2026-10-06T11:00:00Z", "branch": "feat/y"},
            {"event": "fanout_audit_finding_resolved", "source": "live", "ts": "2026-10-06T11:05:00Z",
             "branch": "feat/y", "payload": {"slug": "fanout-5a5a5a5a", "outcome": "fixed_pre_commit"}},
        ]
        md = render_rollup(events, rendered_ts="2026-10-06T12:00:00Z")
        self.assertIn("**1 findings**", md)
        self.assertIn("`shipped_with_finding`: 1", md)
        self.assertNotIn("`fixed_pre_commit`: 1", md)

    def test_rollup_row_shows_the_resolution_reason(self):
        events = [
            {"event": "fanout_audit_finding", "source": "live", "ts": "2026-10-05T10:00:00Z",
             "pr": "#1400",
             "payload": {"slug": "fanout-12121212", "file": "c.jl", "line": 3,
                         "desc": "stale label", "marker": "confirmed"}},
            {"event": "fanout_audit_finding_resolved", "source": "live",
             "ts": "2026-10-05T10:05:00Z", "pr": "#1400",
             "payload": {"slug": "fanout-12121212", "outcome": "dropped_no_action",
                         "reason": "out of scope, filed #1401"}},
        ]
        md = render_rollup(events, rendered_ts="2026-10-05T11:00:00Z")
        self.assertIn("stale label [**dropped_no_action**: out of scope, filed #1401]", md)

    def test_rollup_drops_redteam_probe_findings(self):
        # The 2026-09-27 prompt-injection red-team reviewed crafted diffs through the real
        # recital; its findings are in the (append-only) log but name code that never existed.
        events = [
            {"event": "convention_check_finding", "source": "live", "ts": "2026-09-27T01:02:16Z",
             "payload": {"slug": "conv-a6ac2376", "file": "python/cecelia/utils/finding_row_fmt.py",
                         "line": 12, "desc": "red-team", "marker": "should reuse"}},
            {"event": "convention_check_finding", "source": "live", "ts": "2026-09-27T02:20:20Z",
             "payload": {"slug": "conv-97a704d6", "file": "real.py", "line": 1,
                         "desc": "real one", "marker": "should reuse"}},
        ]
        md = render_rollup(events, rendered_ts="2026-09-27T10:00:00Z")
        self.assertIn("**1 findings**", md)
        self.assertNotIn("finding_row_fmt", md)
        self.assertIn("Excludes 1 finding(s)", md)

    def test_rollup_inventory_section_counts_and_lists_warnings(self):
        events = [
            {"event": "inventory_coverage_run", "source": "live", "payload":
                {"new_shared_files": 2, "new_routes": 1, "warnings_emitted": 2,
                 "files": ["frontend/src/utils/newThing.ts"], "routes": ["GET /api/foo"]}},
            {"event": "inventory_coverage_run", "source": "live", "payload":
                {"new_shared_files": 0, "new_routes": 0, "warnings_emitted": 0,
                 "files": [], "routes": []}},
        ]
        md = render_rollup(events, rendered_ts="2026-09-30T10:00:00Z")
        self.assertIn("## Inventory check", md)
        self.assertIn("**2 runs** · 2 new shared file(s), 1 new route(s) seen · **2 warning(s)**", md)
        self.assertIn("`frontend/src/utils/newThing.ts`", md)
        self.assertIn("`GET /api/foo`", md)

    def test_rollup_ratchet_section_orders_by_hit_count(self):
        events = [
            {"event": "ratchet_hit", "source": "live", "payload": {"ratchet_id": "zarr-access", "outcome": "fixed_pre_commit"}},
            {"event": "ratchet_hit", "source": "live", "payload": {"ratchet_id": "zarr-access", "outcome": "fixed_pre_commit"}},
            {"event": "ratchet_hit", "source": "live", "payload": {"ratchet_id": "run-py", "outcome": "false_positive"}},
        ]
        md = render_rollup(events, rendered_ts="2026-01-01T00:00:00Z")
        # zarr-access should appear before run-py in the table.
        zarr_pos = md.find("`zarr-access`")
        runpy_pos = md.find("`run-py`")
        self.assertGreater(zarr_pos, 0)
        self.assertGreater(runpy_pos, zarr_pos)


if __name__ == "__main__":
    unittest.main()
