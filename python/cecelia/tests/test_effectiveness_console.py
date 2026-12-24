"""Tests for the recital-side live console (`pixi run recital-console`).

Pinned invariants — the ones that would silently drift the console away from what a reader
comes to it for:

- **Findings render marker + slug + file:line + description** — the whole point of the console
  is that the reader can see WHAT was flagged without opening the roundup. Losing any of those
  fields breaks that.
- **Meta rows are dropped, not rendered as blanks** — `plan_logged`/`prompt_logged` carry no
  per-run signal; padding them into the stream would drown the flags.
- **The `--stream` mode is byte-for-byte plain** — auto-set when stdout isn't a TTY, so
  `pixi run recital-console | tee out.log` produces a file no ANSI stripper is needed for.
- **`--since` grammar accepts the readable forms** — `1h`/`30m`/`today`/ISO. A typo raises
  rather than silently matching zero events.
- **The follow loop survives partial writes and rotations** — a malformed line is skipped,
  a truncated file resets the offset. Same contract as `read_events`.
- **Legacy `sibling_audit_*` folds under the same `fanout` label** — the log is append-only
  and pre-rename rows live in it forever; two adjacent labels for the same mechanism would
  be a UX regression.
"""

from __future__ import annotations

import datetime as _dt
import io
import json
import os
import pathlib
import tempfile
import threading
import time
import unittest
from unittest import mock

from cecelia.effectiveness import append_event, console
from cecelia.effectiveness.palette import PALETTE
from cecelia.effectiveness.console import (
    DashboardState,
    _parse_since,
    _tail,
    follow_events,
    format_event,
    main,
    render_dashboard,
)


def _finding(**kw) -> dict:
    """Build a `fanout_audit_finding` event with sensible defaults — one place to tweak."""
    payload = {
        "slug": "fanout-abcd1234",
        "file": "python/cecelia/effectiveness/log.py",
        "line": 121,
        "desc": "guard not casefolded — twin below still raises on mixed-case",
        "marker": "confirmed",
    }
    payload.update(kw.pop("payload", {}))
    return {
        "event": "fanout_audit_finding",
        "ts": "2026-09-27T10:00:00Z",
        "pr": "#1263",
        "branch": None,
        "commit": None,
        "session": "test-session",
        "source": "live",
        "schema_version": 1,
        "payload": payload,
        **kw,
    }


class FormatEventTest(unittest.TestCase):
    def test_finding_row_carries_all_reader_fields(self):
        # marker + slug + file:line + description are the four things a reader comes here for.
        line = format_event(_finding(), use_colour=False)
        self.assertIsNotNone(line)
        # Marker in brackets so it reads as a tag, not part of the description.
        self.assertIn("[confirmed]", line)
        self.assertIn("fanout-abcd1234", line)
        self.assertIn("python/cecelia/effectiveness/log.py:121", line)
        self.assertIn("guard not casefolded", line)
        # Compact mechanism tag ("fnut") sits in the leftmost column.
        self.assertIn("fnut", line)
        # PR context anchors the row to the change (compact `#1263` — no `pr=` prefix).
        self.assertIn("#1263", line)

    def test_finding_without_description_still_renders(self):
        # Some retrospective rows have no `desc`. The row must still print (head line only) —
        # dropping it would hide the fact that the finding was raised.
        line = format_event(_finding(payload={"desc": ""}), use_colour=False)
        self.assertIsNotNone(line)
        self.assertIn("fanout-abcd1234", line)
        self.assertNotIn("↳", line)

    def test_run_row_shows_duration_and_context(self):
        event = {
            "event": "convention_check_run",
            "ts": "2026-09-27T10:01:00Z",
            "pr": None, "branch": "feat/preview-send-fix", "commit": "abc1234deadbeef",
            "session": "s", "source": "live", "schema_version": 1,
            "payload": {"duration_s": 51.2},
        }
        line = format_event(event, use_colour=False)
        self.assertIn("conv", line)
        self.assertIn("RUN", line)
        self.assertIn("51.2s", line)
        # Branch drops its `feat/` prefix — the eye is looking for the slug, not the type.
        self.assertIn("preview-send-fix", line)
        self.assertNotIn("feat/", line)
        # Commit is compacted as `@abc1234` (7 chars, matches `git log --oneline`).
        self.assertIn("@abc1234", line)
        self.assertNotIn("deadbeef", line)

    def test_errored_run_renders_as_ERR_verb(self):
        # `recital.py::_run_reviewer` puts the exception string on `payload.error` when the
        # reviewer subprocess fails hard (timeout, non-zero exit) but still emits the `_run`
        # row so the fold stays legible. The console must distinguish an errored spawn from
        # a genuine multi-minute review — otherwise a 180s "RUN 3m 00s" reads as reviewer
        # work when it was actually a claude timeout.
        event = {
            "event": "fanout_audit_run", "ts": "2026-09-27T10:00:00Z",
            "pr": None, "branch": None, "commit": None,
            "session": "s", "source": "live", "schema_version": 1,
            "payload": {"duration_s": 180.0, "error": "claude timed out after 180.0s"},
        }
        line = format_event(event, use_colour=False)
        self.assertIn("ERR", line)
        self.assertNotIn("RUN", line)
        # Duration still shown — the reader wants to know how long the errored run took.
        self.assertIn("3m 00s", line)

    def test_claude_md_eval_error_verdict_renders_as_ERR(self):
        # `claude_md_eval_run` uses `payload.verdict == "error"` for the same signal in a
        # different field. Same UI, one source of truth for what "errored" means to the reader.
        event = {
            "event": "claude_md_eval_run", "ts": "2026-09-27T10:00:00Z",
            "pr": None, "branch": None, "commit": None,
            "session": "s", "source": "live", "schema_version": 1,
            "payload": {"duration_s": 45.0, "verdict": "error", "prompt_id": "p"},
        }
        line = format_event(event, use_colour=False)
        self.assertIn("ERR", line)

    def test_errored_inventory_check_run_still_renders(self):
        # Quiet inventory-check runs are normally dropped (no warnings, no new shared files),
        # but if the mechanism ERRORED that IS the signal — must not be silently swallowed.
        event = {
            "event": "inventory_coverage_run", "ts": "2026-09-27T10:00:00Z",
            "pr": None, "branch": None, "commit": None,
            "session": "s", "source": "live", "schema_version": 1,
            "payload": {"duration_s": 0.05, "new_shared_files": 0, "warnings_emitted": 0,
                        "files": [], "error": "inventory check crashed"},
        }
        line = format_event(event, use_colour=False)
        self.assertIsNotNone(line)
        self.assertIn("ERR", line)

    def test_normal_run_still_shows_RUN(self):
        # Regression guard — a healthy run with no error field must keep saying RUN.
        event = {
            "event": "fanout_audit_run", "ts": "2026-09-27T10:00:00Z",
            "pr": None, "branch": None, "commit": None,
            "session": "s", "source": "live", "schema_version": 1,
            "payload": {"duration_s": 60.0},
        }
        line = format_event(event, use_colour=False)
        self.assertIn("RUN", line)
        self.assertNotIn("ERR", line)

    def test_timestamp_rendered_in_local_time(self):
        # The log stores UTC (`log.py::_iso_now`); a Sydney reader (UTC+10/+11) glancing at
        # a UTC clock on the console was reading "20:00" for something they ran at 06:00.
        # `_fmt_hms` must convert to local for display. Pin by comparing to the local
        # rendering of the same instant computed here, so the test passes in every zone
        # (CI runs in UTC — where local == UTC — and this still holds).
        ev = {"event": "fanout_audit_run", "ts": "2026-09-27T10:00:00Z",
              "pr": None, "branch": None, "commit": None,
              "session": "s", "source": "live", "schema_version": 1,
              "payload": {"duration_s": 5.0}}
        expected_hms = (_dt.datetime(2026, 9, 27, 10, 0, 0, tzinfo=_dt.timezone.utc)
                        .astimezone().strftime("%H:%M:%S"))
        line = format_event(ev, use_colour=False)
        self.assertIn(expected_hms, line)

    def test_inventory_check_signal_run_renders(self):
        # A run with warnings OR new shared files renders — the counts are the signal.
        event = {
            "event": "inventory_coverage_run", "ts": "2026-09-27T10:02:00Z",
            "pr": None, "branch": None, "commit": None,
            "session": "s", "source": "live", "schema_version": 1,
            "payload": {"duration_s": 0.02, "new_shared_files": 3, "warnings_emitted": 1,
                        "files": ["frontend/src/utils/x.ts"]},
        }
        line = format_event(event, use_colour=False)
        self.assertIsNotNone(line)
        self.assertIn("invt", line)
        self.assertIn("1 warn", line)
        self.assertIn("3 new", line)

    def test_retired_citation_currency_rows_still_render(self):
        # The check is retired but its rows stay in the log — history must keep rendering.
        event = {
            "event": "citation_currency_run", "ts": "2026-09-27T10:02:00Z",
            "pr": None, "branch": None, "commit": None,
            "session": "s", "source": "live", "schema_version": 1,
            "payload": {"duration_s": 0.1, "citations_indexed": 26,
                        "staged_files_checked": 13, "warnings_emitted": 1},
        }
        line = format_event(event, use_colour=False)
        self.assertIn("cite", line)
        self.assertIn("1 warn", line)
        self.assertIn("13 staged", line)
        self.assertNotIn("26", line)  # citations_indexed is constant — never shown

    def test_resolved_row_shows_outcome_and_slug(self):
        event = {
            "event": "fanout_audit_finding_resolved", "ts": "2026-09-27T10:05:00Z",
            "pr": "#1263", "branch": None, "commit": None,
            "session": "s", "source": "live", "schema_version": 1,
            "payload": {"slug": "fanout-abcd1234", "outcome": "fixed_pre_commit"},
        }
        line = format_event(event, use_colour=False)
        self.assertIn("RSLV", line)  # abbreviated so all verbs occupy the same column
        self.assertIn("fixed_pre_commit", line)
        self.assertIn("fanout-abcd1234", line)

    def test_ratchet_hit_shows_ratchet_id_and_outcome(self):
        event = {
            "event": "ratchet_hit", "ts": "2026-09-27T10:03:00Z",
            "pr": None, "branch": None, "commit": None,
            "session": "s", "source": "live", "schema_version": 1,
            "payload": {"ratchet_id": "zarr-access", "outcome": "fixed_pre_commit"},
        }
        line = format_event(event, use_colour=False)
        self.assertIn("ratc", line)
        self.assertIn("HIT", line)
        self.assertIn("zarr-access", line)
        self.assertIn("fixed_pre_commit", line)

    def test_agent_run_finding_shows_kind_and_tool(self):
        # No marker / file / line on these rows — the kind and the tool stand in, not `? ?:?`.
        base = {"event": "agent_run_finding", "ts": "2026-10-05T05:04:57Z",
                "pr": None, "branch": None, "commit": "310b051", "session": "s",
                "source": "live", "schema_version": 1}
        repeat = format_event({**base, "payload": {
            "key": "rep-1", "kind": "repeat", "runs": 3, "tool": "gate_plot", "desc": "d"}},
            use_colour=False)
        self.assertIn("agnt", repeat)
        self.assertIn("[repeat ×3]  gate_plot", repeat)
        error = format_event({**base, "payload": {"key": "run-1", "tool": "set_gate", "desc": "d"}},
                             use_colour=False)
        self.assertIn("[error]  set_gate", error)
        traced = format_event({**base, "payload": {
            "key": "run-2", "tool": "set_gate", "file": "app/x.jl", "line": 4, "desc": "d"}},
            use_colour=False)
        self.assertIn("app/x.jl:4", traced)
        review = format_event({**base, "payload": {
            "key": "rev-1", "kind": "review", "tool": None, "file": None, "line": None,
            "cause": "guide", "section": "d03", "desc": "d"}}, use_colour=False)
        self.assertIn("[review]  guide · d03", review)

    def test_sibling_audit_legacy_event_renders_under_fanout_label(self):
        # Pre-rename rows live in the append-only log forever — CLAUDE.md and rollup.py fold
        # them under the same header, the console must too or the reader sees two mechanisms
        # (`sibling` AND `fanout`) for what is actually the same one.
        event = {
            "event": "sibling_audit_finding", "ts": "2026-09-27T10:00:00Z",
            "pr": None, "branch": None, "commit": None,
            "session": "s", "source": "live", "schema_version": 1,
            "payload": {"slug": "legacy-1", "file": "x.jl", "line": 1,
                        "desc": "pre-rename row", "marker": "confirmed"},
        }
        line = format_event(event, use_colour=False)
        # The mechanism tag — the leftmost fixed column — reads as `fnut` (fanout), not any
        # legacy label. (A slug carrying `sibling` is separately legal; this just checks the tag.)
        mechanism_column = line.split("FIND")[0]
        self.assertIn("fnut", mechanism_column)
        self.assertNotIn("sibling", mechanism_column)

    def test_meta_rows_return_none(self):
        # plan_logged / prompt_logged carry no per-run signal — padding them into the stream
        # would drown the flags the reader is here for.
        for name in ("plan_logged", "prompt_logged", "attention_tick"):
            event = {"event": name, "ts": "2026-09-27T10:00:00Z", "payload": {},
                     "pr": None, "branch": None, "commit": None, "session": "s",
                     "source": "live", "schema_version": 1}
            self.assertIsNone(format_event(event, use_colour=False),
                              f"{name} should not render a line")

    def test_no_colour_mode_emits_no_ansi(self):
        # `pixi run recital-console | tee out.log` must produce a file that reads cleanly with
        # no ANSI stripping. If any escape leaks through, that guarantee is broken.
        line = format_event(_finding(), use_colour=False)
        self.assertNotIn("\033[", line)

    def test_colour_mode_emits_ansi(self):
        # Regression guard on the flag itself — trivial, but a bug that silently drops all
        # colour would go unnoticed until someone opened the console interactively.
        line = format_event(_finding(), use_colour=True)
        self.assertIn("\033[", line)


class ResultReviewRowsTest(unittest.TestCase):
    """The third reviewer's rows: own label, path-gated skips kept out of the run count."""

    @staticmethod
    def _run(valve=None):
        return {"event": "result_review_run", "ts": "2026-11-03T10:00:00Z", "pr": None, "branch": "b",
                "commit": None, "payload": {"duration_s": 70.0, **({"escape_valve": valve} if valve else {})}}

    def test_a_finding_is_labelled_rslt(self):
        line = format_event(_finding(event="result_review_finding",
                                     payload={"slug": "result-0000aaaa", "marker": "reproduced"}), use_colour=False)
        self.assertIn("rslt", line)
        self.assertIn("[reproduced]", line)

    def test_a_path_gated_skip_is_quiet_and_a_reused_review_says_so(self):
        self.assertIsNone(format_event(self._run("no_result_paths"), use_colour=False))
        self.assertIn("unchanged diff", format_event(self._run("unchanged_diff"), use_colour=False))
        self.assertIn("1m", format_event(self._run(), use_colour=False))

    def test_the_reviewers_list_first_then_the_mechanical_checks(self):
        labels = ["mlnt", "test", "rslt", "invt", "conv", "fnut", "zzzz", "plnr"]
        self.assertEqual(sorted(labels, key=console._mech_rank),
                         ["fnut", "conv", "rslt", "plnr", "test", "invt", "mlnt", "zzzz"])

    def test_skips_count_apart_from_runs(self):
        tally = console._Tally()
        for valve in (None, "no_result_paths", "no_result_paths"):
            tally.add(self._run(valve))
        row = console._tally_lines(tally, "rslt", 10_000, use_colour=False)[0]
        self.assertIn("1 run", row)
        self.assertIn("2 skipped", row)


class ChangelogCheckRowsTest(unittest.TestCase):
    """The changelog check's rows: `chlg`, quiet when no default changed, a warning when one did."""

    @staticmethod
    def _run(changed, warned):
        return {"event": "changelog_check_run", "ts": "2026-11-03T10:00:00Z", "pr": None, "branch": "b", "commit": None,
                "payload": {"defaults_changed": changed, "warnings_emitted": warned, "duration_s": 0.01}}

    def test_a_run_with_no_default_changed_is_quiet_and_a_warning_shows(self):
        self.assertIsNone(format_event(self._run(0, 0), use_colour=False))
        line = format_event(self._run(1, 1), use_colour=False)
        self.assertIn("chlg", line)
        self.assertIn("1 warn", line)
        self.assertIn("1 default(s) changed", line)

    def test_it_counts_in_the_tally(self):
        tally = console._Tally()
        tally.add(self._run(0, 0))
        self.assertIn("1 run", console._tally_lines(tally, "chlg", 10_000, use_colour=False)[0])

    def test_quiet_mechanisms_share_one_row_and_a_flagged_one_keeps_its_own(self):
        # Three checks that only ran → one `by mechanism` row; one with a finding → its own row.
        state = console.DashboardState()
        for name in ("inventory_coverage_run", "maintainability_lint_run", "changelog_check_run"):
            state.tally.add({"event": name, "payload": {}})
        state.tally.add({"event": "fanout_audit_run", "payload": {}})
        state.tally.add({"event": "fanout_audit_finding", "payload": {"marker": "confirmed"}})
        out = console.render_dashboard(state, pathlib.Path("x"), width=200, height=60, use_colour=False)
        block = out.split("by mechanism", 1)[1].split("\n\n", 1)[0].splitlines()[1:]
        self.assertEqual(len(block), 2, block)
        self.assertIn("fnut", block[0])
        self.assertIn("1 confirmed", block[0])
        self.assertEqual(block[1], "  invt · mlnt · chlg · 1 run, nothing flagged")

    def test_a_wrapped_row_keeps_a_findings_group_together_and_breaks_one_too_wide_at_comma_or_arrow(self):
        tally = console._Tally()
        tally.add({"event": "convention_check_run", "payload": {}})
        for marker in ("should reuse", "should reuse", "wrong home"):
            tally.add({"event": "convention_check_finding", "payload": {"marker": marker}})
        tally.add({"event": "convention_check_finding_resolved", "payload": {"outcome": "fixed_pre_commit"}})
        # `2 should reuse, 1 wrong home → 1 fixed` is 38 wide: under the 8-column indent it fits 46 whole …
        self.assertEqual(console._tally_lines(tally, "conv", 46, use_colour=False),
                         ["  conv  1 run", "        2 should reuse, 1 wrong home → 1 fixed"])
        # … and on a 30-column one it breaks after the comma, then before the arrow.
        self.assertEqual(console._tally_lines(tally, "conv", 30, use_colour=False),
                         ["  conv  1 run", "        2 should reuse,", "        1 wrong home → 1 fixed"])
        self.assertEqual(console._tally_lines(tally, "conv", 24, use_colour=False),
                         ["  conv  1 run", "        2 should reuse,", "        1 wrong home",
                          "        → 1 fixed"])

    def test_the_frame_is_never_wider_than_a_narrow_terminal(self):
        # Drawn wider than the pane, every long row wraps back to column 0.
        with mock.patch.object(console.shutil, "get_terminal_size",
                               return_value=os.terminal_size((45, 30))):
            self.assertEqual(console._terminal_size()[0], 45)

    def test_quiet_row_counts_per_label_when_they_differ(self):
        tally = console._Tally()
        for name in ("inventory_coverage_run", "inventory_coverage_run", "licence_check_run"):
            tally.add({"event": name, "payload": {}})
        self.assertEqual(console._quiet_lines(tally, ["invt", "licn"], 200, use_colour=False),
                         ["  invt 2 · licn 1 · runs, nothing flagged"])

    def test_a_row_wider_than_the_terminal_wraps_under_its_counts_instead_of_losing_its_tail(self):
        tally = console._Tally()
        tally.add({"event": "fanout_audit_run", "payload": {}})
        tally.add({"event": "fanout_audit_finding", "payload": {"marker": "confirmed"}})
        tally.add({"event": "fanout_audit_advisory", "payload": {"marker": "plausible"}})
        tally.add({"event": "fanout_audit_run", "payload": {"escape_valve": "x"}})
        # `  fnut  1 run · 1 skipped · 1 confirmed · 1 plausible` is 51 columns wide.
        lines = console._tally_lines(tally, "fnut", 30, use_colour=False)
        self.assertEqual(lines, ["  fnut  1 run · 1 skipped", "        1 confirmed",
                                 "        1 plausible"])
        self.assertTrue(all(len(line) <= 30 for line in lines))


class TestValueRowsTest(unittest.TestCase):
    """The test-value check's rows: `test`, quiet when it found nothing, its count when it did."""

    @staticmethod
    def _run(findings):
        # Payload shape copied from a real `test_value_run` row in the effectiveness log.
        return {"event": "test_value_run", "ts": "2026-12-05T03:49:11Z", "pr": None, "branch": "b", "commit": None,
                "payload": {"duration_s": 1.21, "findings": findings, "on_base": {"fe": True}}}

    def test_a_run_with_no_findings_is_quiet_and_a_count_shows(self):
        self.assertIsNone(format_event(self._run(0), use_colour=False))
        line = format_event(self._run(2), use_colour=False)
        self.assertIn("test", line)
        self.assertIn("2 finding(s)", line)

    def test_a_broken_run_still_shows_as_err(self):
        # Field shapes from test_value.py: a sub-check that raised, and a mutation run killed at its cap.
        for extra in ({"errors": ["mutation: RuntimeError: boom"]}, {"mutation_timeout": 600.0}):
            run = self._run(0)
            run["payload"].update(extra)
            line = format_event(run, use_colour=False)
            self.assertIsNotNone(line, extra)
            self.assertIn("ERR", line)


class ParseSinceTest(unittest.TestCase):
    def test_relative_units(self):
        now = _dt.datetime.now(_dt.timezone.utc)
        # 1h ≈ now - 1 hour, within a small delta (the parser calls `datetime.now` internally).
        got = _parse_since("1h")
        self.assertLess(abs((now - _dt.timedelta(hours=1) - got).total_seconds()), 5)
        for spec in ("30m", "45s", "2d"):
            self.assertLess(_parse_since(spec), now)

    def test_today_is_midnight_utc(self):
        # `today` = UTC midnight of the current day, so a `--since today` run on a fresh
        # morning still shows yesterday-evening's work if the user runs after midnight-local.
        got = _parse_since("today")
        self.assertEqual((got.hour, got.minute, got.second), (0, 0, 0))

    def test_iso_timestamp(self):
        got = _parse_since("2026-01-15T12:34:56Z")
        self.assertEqual(got.year, 2026)
        self.assertEqual(got.month, 1)
        self.assertEqual(got.hour, 12)

    def test_typo_raises(self):
        # A typo (like `1hour` instead of `1h`) must fail loud, not silently match nothing.
        for bad in ("1hour", "yesterday", "abc", ""):
            with self.assertRaises(ValueError, msg=f"{bad!r} should raise"):
                _parse_since(bad)


class TailTest(unittest.TestCase):
    def _events(self, n: int, start_min: int = 0):
        return [
            {"event": "fanout_audit_run",
             "ts": f"2026-09-27T10:{start_min + i:02d}:00Z",
             "payload": {"duration_s": 1.0}}
            for i in range(n)
        ]

    def test_tail_n_returns_last_n(self):
        events = self._events(10)
        got = _tail(events, 3, None)
        self.assertEqual([e["ts"] for e in got],
                         ["2026-09-27T10:07:00Z", "2026-09-27T10:08:00Z", "2026-09-27T10:09:00Z"])

    def test_tail_zero_returns_all(self):
        events = self._events(5)
        self.assertEqual(len(_tail(events, 0, None)), 5)

    def test_since_beats_tail(self):
        # --since overrides --tail for the backlog: if the user asks for "today" they want
        # every event today even if that's more than 50.
        events = self._events(10)
        cutoff = _dt.datetime(2026, 9, 27, 10, 7, 0, tzinfo=_dt.timezone.utc)
        got = _tail(events, 3, cutoff)
        # All events at or after 10:07 — three of them (07, 08, 09).
        self.assertEqual(len(got), 3)
        self.assertTrue(all(e["ts"] >= "2026-09-27T10:07" for e in got))


class FollowEventsTest(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmp.cleanup)
        self.log_path = pathlib.Path(self._tmp.name) / "events.jsonl"

    def test_reads_events_appended_after_start(self):
        # Prime with one event, note the offset, then append two more.
        append_event("fanout_audit_run", {"duration_s": 1.0}, log_path=self.log_path)
        offset = self.log_path.stat().st_size
        append_event("fanout_audit_run", {"duration_s": 2.0}, log_path=self.log_path)
        append_event("convention_check_run", {"duration_s": 3.0}, log_path=self.log_path)
        got = list(follow_events(self.log_path, start_offset=offset,
                                 stop_after_one_pass=True))
        self.assertEqual(len(got), 2)
        self.assertEqual(got[0]["event"], "fanout_audit_run")
        self.assertEqual(got[1]["event"], "convention_check_run")

    def test_skips_malformed_lines(self):
        # A partial write at process kill must not wedge the follow loop — same contract as
        # `read_events`. Simulated by writing a raw broken line to the file.
        with self.log_path.open("w", encoding="utf-8") as fh:
            fh.write(json.dumps({"event": "fanout_audit_run", "payload": {}}) + "\n")
            fh.write("{malformed\n")
            fh.write(json.dumps({"event": "convention_check_run", "payload": {}}) + "\n")
        got = list(follow_events(self.log_path, start_offset=0, stop_after_one_pass=True))
        self.assertEqual(len(got), 2)

    def test_survives_truncation(self):
        # Log rotation → the file shrinks. The generator resets its offset to 0 and keeps
        # reading, instead of infinitely waiting for the old offset to be reached.
        append_event("fanout_audit_run", {"duration_s": 1.0}, log_path=self.log_path)
        big_offset = self.log_path.stat().st_size * 10  # pretend we'd read further
        # Truncate + write a new event.
        self.log_path.write_text(
            json.dumps({"event": "convention_check_run", "payload": {}}) + "\n",
            encoding="utf-8",
        )
        got = list(follow_events(self.log_path, start_offset=big_offset,
                                 stop_after_one_pass=True))
        self.assertEqual(len(got), 1)
        self.assertEqual(got[0]["event"], "convention_check_run")

    def test_follow_yields_after_delay(self):
        # End-to-end: prime the log with one event (so the generator has a known EOF offset
        # to start from), start the worker, then append two more from the main thread. The
        # worker must pick them up before the timeout. Short poll interval + tight timeout
        # so it can't hang CI.
        append_event("fanout_audit_run", {"duration_s": 0.5}, log_path=self.log_path)
        start = self.log_path.stat().st_size
        results: list[dict] = []
        gen_done = threading.Event()

        def _run():
            for event in follow_events(self.log_path, poll_interval=0.05,
                                       start_offset=start):
                results.append(event)
                if len(results) >= 2:
                    gen_done.set()
                    return

        worker = threading.Thread(target=_run, daemon=True)
        worker.start()
        time.sleep(0.1)
        append_event("fanout_audit_run", {"duration_s": 1.0}, log_path=self.log_path)
        append_event("convention_check_run", {"duration_s": 2.0}, log_path=self.log_path)
        self.assertTrue(gen_done.wait(timeout=5.0), "follow loop didn't pick up new events")
        worker.join(timeout=1.0)
        self.assertEqual(len(results), 2)


class MainTest(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmp.cleanup)
        self.log_path = pathlib.Path(self._tmp.name) / "events.jsonl"
        # The agents pane reads Claude Code's session files; point it at an empty folder, not
        # the machine's real sessions.
        env = mock.patch.dict(os.environ, {"CLAUDE_CONFIG_DIR": self._tmp.name})
        env.start()
        self.addCleanup(env.stop)
        # …and never ask the real `gh` for the PR/CI columns.
        gh = mock.patch.object(console, "recent_prs", return_value=None)
        gh.start()
        self.addCleanup(gh.stop)

    def test_no_follow_stream_prints_backlog_and_exits(self):
        # Non-TTY / --stream path: append-only formatted event stream, no dashboard.
        append_event("fanout_audit_run", {"duration_s": 1.0},
                     pr="#1263", log_path=self.log_path)
        append_event("fanout_audit_finding",
                     {"slug": "fanout-x", "file": "a.py", "line": 1,
                      "desc": "hello", "marker": "confirmed"},
                     pr="#1263", log_path=self.log_path)
        buf = io.StringIO()
        rc = main(["--no-follow", "--log-path", str(self.log_path), "--stream"],
                  stdout=buf, is_tty=False)
        self.assertEqual(rc, 0)
        out = buf.getvalue()
        self.assertIn("RUN", out)
        self.assertIn("FIND", out)  # abbreviated verb
        self.assertIn("hello", out)
        # `--stream` forces no colour.
        self.assertNotIn("\033[", out)

    def test_no_follow_dashboard_paints_once(self):
        # TTY dashboard path: on --no-follow it paints the dashboard once and exits. The
        # painted frame must include the title + counters, so a user can see the whole shape
        # of the log in one glance.
        append_event("fanout_audit_run", {"duration_s": 1.0}, log_path=self.log_path)
        append_event("fanout_audit_finding",
                     {"slug": "fanout-x", "file": "a.py", "line": 1,
                      "desc": "clone the guard casefold", "marker": "confirmed"},
                     log_path=self.log_path)
        buf = io.StringIO()
        rc = main(["--no-follow", "--log-path", str(self.log_path)],
                  stdout=buf, is_tty=True)
        self.assertEqual(rc, 0)
        out = buf.getvalue()
        # Title + section headers present.
        self.assertIn("Cecelia recital console", out)
        self.assertIn("by mechanism", out)
        self.assertIn("recent findings", out)
        self.assertIn("activity", out)
        # Counters land — 1 run + 1 confirmed finding.
        self.assertIn("1 run", out)
        self.assertIn("1 confirmed", out)
        # Cursor is restored on exit — otherwise the terminal is broken after `pixi run`.
        self.assertIn("\033[?25h", out)

    def test_live_repaint_overwrites_instead_of_clearing(self):
        # Clearing the screen before each 0.5 s repaint flashed a blank frame. The live frame
        # homes the cursor and clears each line as it rewrites it, and the trailing `\033[J`
        # wipes what a taller old frame left below.
        out = console.overwrite_frame("title\nrow\n")
        self.assertNotIn("\033[2J", out)
        self.assertTrue(out.startswith("\033[?2026h\033[H\033[Ktitle\n\033[Krow\n\033[J"))
        self.assertTrue(out.endswith("\033[J\033[?2026l"))

    def test_a_plausible_fix_stays_advisory_when_its_note_is_older_than_the_window(self):
        # The resolution row carries no advisory marker; if the note's `_advisory` row fell
        # before `--tail`, the fix must still not be counted as a required resolution.
        append_event("fanout_audit_advisory",
                     {"slug": "fanout-0000000a", "file": "b.jl", "line": 2, "desc": "d",
                      "marker": "plausible"}, log_path=self.log_path)
        append_event("fanout_audit_run", {"duration_s": 1.0}, log_path=self.log_path)
        append_event("fanout_audit_finding_resolved",
                     {"slug": "fanout-0000000a", "outcome": "fixed_pre_commit"},
                     log_path=self.log_path)
        buf = io.StringIO()
        with mock.patch.object(console, "_terminal_size", return_value=(120, 40)):
            main(["--no-follow", "--tail", "2", "--log-path", str(self.log_path)],
                 stdout=buf, is_tty=True)
        out = buf.getvalue()
        self.assertIn("1 run", out)
        self.assertNotIn("resolved", out)
        self.assertNotIn("1 fixed", out)

    def test_a_followed_stream_reports_a_judge_state_change(self):
        # A followed stream runs for days: a judge failure that lands after startup must be
        # appended, and a later good pass must say the warning cleared — once each, not per event.
        store = self.log_path.parent / "judge-runs"
        store.mkdir()
        today = _dt.datetime.now(_dt.timezone.utc).date()

        def record(kind, days_ago):   # each pass writes its own dated record, as the judge does
            day = today - _dt.timedelta(days=days_ago)
            (store / f"{day}.json").write_text(json.dumps({"kind": kind}), encoding="utf-8")

        record("pass", 2)
        events = [{"event": "fanout_audit_run", "ts": "2026-09-27T10:00:00Z", "payload": {}}]

        def fake_follow(*_a, **_kw):
            yield events[0]
            record("failure", 1)
            yield events[0]
            yield events[0]
            record("pass", 0)
            yield events[0]

        buf = io.StringIO()
        with mock.patch.object(console, "follow_events", fake_follow), \
                mock.patch.object(console, "auto_run_line", return_value=None):
            console._run_stream_mode([], self.log_path, out=buf, use_colour=False,
                                     follow=True, width=120)
        lines = buf.getvalue().splitlines()
        self.assertEqual(sum("pass failed" in ln for ln in lines), 1)
        self.assertEqual(lines.count(console.JUDGE_CLEARED_LINE), 1)
        self.assertLess(next(i for i, ln in enumerate(lines) if "pass failed" in ln),
                        lines.index(console.JUDGE_CLEARED_LINE))


class DashboardTest(unittest.TestCase):
    """The pure renderer — build a state, ask for a frame, assert on the frame."""

    def _state_with(self, events: list[dict]) -> DashboardState:
        state = DashboardState()
        for e in events:
            state.add(e)
        return state

    def test_header_is_compact_totals_runs_plain_errored_red(self):
        # Header carries three totals only; breakdowns live in the by-mechanism rows.
        # Run count is uncoloured; only `(N errored)` is red.
        from cecelia.effectiveness.palette import VERMILLION
        row = {"pr": None, "branch": None, "commit": None, "session": "s", "source": "live",
               "schema_version": 1, "ts": "2026-09-27T10:00:00Z"}
        events = [dict(row, event="fanout_audit_run", payload={"duration_s": 1.0}),
                  dict(row, event="fanout_audit_run", payload={"duration_s": 1.0, "error": "x"})]
        for i, outcome in enumerate(["fixed_pre_commit", "shipped_with_finding",
                                     "false_positive", "dropped_no_action"]):
            slug = f"fanout-0000000{i}"
            events.append(dict(row, event="fanout_audit_finding", payload={
                "slug": slug, "file": "a.jl", "line": i, "desc": "d", "marker": "confirmed"}))
            events.append(dict(row, event="fanout_audit_finding_resolved",
                               payload={"slug": slug, "outcome": outcome}))
        colour = render_dashboard(self._state_with(events), pathlib.Path("/tmp/x"),
                                  width=120, use_colour=True).splitlines()[1]
        self.assertTrue(colour.startswith("2 runs"))
        self.assertIn(f"{VERMILLION} (1 errored)", colour)
        plain = render_dashboard(self._state_with(events), pathlib.Path("/tmp/x"),
                                 width=120, use_colour=False).splitlines()[1]
        self.assertEqual(plain, "2 runs (1 errored) · 4 findings · 4 resolved")
        # advisory notes are counted apart from the findings
        events.append(dict(row, event="fanout_audit_advisory", payload={
            "file": "a.jl", "line": 9, "desc": "d", "marker": "plausible"}))
        plain = render_dashboard(self._state_with(events), pathlib.Path("/tmp/x"),
                                 width=120, use_colour=False).splitlines()[1]
        self.assertEqual(plain, "2 runs (1 errored) · 4 findings + 1 advisory · 4 resolved")

    def test_a_tagged_plausible_fix_is_counted_apart_from_the_required_resolutions(self):
        # Advisories are counted apart: a plausible note's fix must not lift "resolved" past the
        # required findings, or the header stops saying how many are still open.
        row = {"pr": None, "branch": None, "commit": None, "session": "s", "source": "live",
               "schema_version": 1, "ts": "2026-09-27T10:00:00Z"}
        events = [dict(row, event="fanout_audit_run", payload={"duration_s": 1.0}),
                  dict(row, event="fanout_audit_finding", payload={
                      "slug": "fanout-00000001", "file": "a.jl", "line": 1, "desc": "d", "marker": "confirmed"}),
                  dict(row, event="fanout_audit_advisory", payload={
                      "slug": "fanout-0000000a", "file": "b.jl", "line": 2, "desc": "d", "marker": "plausible"}),
                  dict(row, event="fanout_audit_advisory", payload={
                      "slug": "fanout-0000000b", "file": "c.jl", "line": 3, "desc": "d", "marker": "plausible"}),
                  dict(row, event="fanout_audit_finding_resolved",
                       payload={"slug": "fanout-0000000a", "outcome": "fixed_pre_commit"}),
                  dict(row, event="fanout_audit_finding_resolved",
                       payload={"slug": "fanout-0000000b", "outcome": "false_positive", "reason": "x"})]
        out = render_dashboard(self._state_with(events), pathlib.Path("/tmp/x"),
                               width=120, use_colour=False).splitlines()
        self.assertEqual(out[1], "1 run · 1 finding + 2 advisory (2 answered)")
        fanout_row = next(ln for ln in out if "confirmed" in ln)
        self.assertIn("1 confirmed", fanout_row)
        self.assertIn("2 plausible → 1 tagged fixed · 1 tagged false pos", fanout_row)
        self.assertNotIn("→ 1 fixed", fanout_row.split("2 plausible")[0])

    def test_mechanism_row_is_compact(self):
        # Markers carry the finding count, `→` short outcome words; no `N findings` total and
        # no full vocabulary names (the fnut row ran past 120 columns with them).
        row = {"pr": None, "branch": None, "commit": None, "session": "s", "source": "live",
               "schema_version": 1, "ts": "2026-09-27T10:00:00Z"}
        events = [dict(row, event="fanout_audit_run", payload={"duration_s": 1.0}),
                  dict(row, event="fanout_audit_run", payload={"duration_s": 1.0, "error": "x"})]
        for i, outcome in enumerate(["fixed_pre_commit", "fixed_pre_commit", "false_positive",
                                     "false_positive", "dropped_no_action"]):
            slug = f"fanout-0000000{i}"
            events.append(dict(row, event="fanout_audit_finding", payload={
                "slug": slug, "file": "a.jl", "line": i, "desc": "d", "marker": "confirmed"}))
            events.append(dict(row, event="fanout_audit_finding_resolved",
                               payload={"slug": slug, "outcome": outcome}))
        out = render_dashboard(self._state_with(events), pathlib.Path("/tmp/x"),
                               width=120, use_colour=False)
        fnut = next(l for l in out.splitlines() if l.strip().startswith("fnut"))
        self.assertEqual(fnut.strip(),
                         "fnut  2 runs (1 errored) · 5 confirmed → 2 fixed · 2 false pos · 1 dropped")

    def test_empty_state_renders_placeholder(self):
        # A freshly-installed log with no events yet: dashboard still paints, tells the user
        # nothing has landed. A blank screen would look like a broken tool.
        state = DashboardState()
        out = render_dashboard(state, pathlib.Path("/tmp/x"), width=100, use_colour=False)
        self.assertIn("Cecelia recital console", out)
        self.assertIn("no events yet", out)
        self.assertIn("waiting for events", out)

    def test_counters_sum_across_mechanisms(self):
        events = [
            {"event": "fanout_audit_run", "ts": "2026-09-27T10:00:00Z",
             "payload": {"duration_s": 10.0}, "pr": None, "branch": None, "commit": None,
             "session": "s", "source": "live", "schema_version": 1},
            {"event": "convention_check_run", "ts": "2026-09-27T10:01:00Z",
             "payload": {"duration_s": 5.0}, "pr": None, "branch": None, "commit": None,
             "session": "s", "source": "live", "schema_version": 1},
            {"event": "fanout_audit_finding", "ts": "2026-09-27T10:00:00Z",
             "payload": {"slug": "f1", "file": "a.jl", "line": 1, "desc": "d",
                         "marker": "confirmed"},
             "pr": None, "branch": None, "commit": None,
             "session": "s", "source": "live", "schema_version": 1},
            {"event": "convention_check_finding", "ts": "2026-09-27T10:01:00Z",
             "payload": {"slug": "c1", "file": "b.py", "line": 2, "desc": "d",
                         "marker": "should reuse"},
             "pr": None, "branch": None, "commit": None,
             "session": "s", "source": "live", "schema_version": 1},
        ]
        out = render_dashboard(self._state_with(events), pathlib.Path("/tmp/x"),
                               width=120, use_colour=False)
        # Header totals — sum across mechanisms so the eye lands on total volume first.
        self.assertIn("2 runs", out)
        self.assertIn("2 findings", out)
        self.assertIn("1 confirmed", out)
        self.assertIn("1 should reuse", out)
        # Per-mechanism rows both present.
        self.assertIn("fnut", out)
        self.assertIn("conv", out)

    def test_counters_split_errored_runs(self):
        # Header + by-mechanism row must both call out errored runs — otherwise a failed
        # reviewer (timeout / non-zero exit) is folded into the same "N runs" tally as a
        # clean pass. Matches the split in `rollup.py::_mechanism_section`.
        events = [
            {"event": "fanout_audit_run", "ts": "2026-09-27T10:00:00Z",
             "payload": {"duration_s": 20.0}, "pr": None, "branch": None, "commit": None,
             "session": "s", "source": "live", "schema_version": 1},
            {"event": "fanout_audit_run", "ts": "2026-09-27T10:01:00Z",
             "payload": {"duration_s": 180.0, "error": "claude timed out after 180.0s"},
             "pr": None, "branch": None, "commit": None,
             "session": "s", "source": "live", "schema_version": 1},
        ]
        out = render_dashboard(self._state_with(events), pathlib.Path("/tmp/x"),
                               width=120, use_colour=False)
        self.assertIn("2 runs (1 errored)", out)

    def test_counters_split_errored_runs_via_verdict_field(self):
        # `claude_md_eval_run` signals errors via `payload.verdict == "error"` rather than
        # `payload.error`. Header/tally must recognise it — otherwise a verdict-error run
        # rendered as `ERR` in the per-row stream but as a clean pass in the counter.
        events = [
            {"event": "claude_md_eval_run", "ts": "2026-09-27T10:00:00Z",
             "payload": {"duration_s": 20.0, "verdict": "pass"},
             "pr": None, "branch": None, "commit": None,
             "session": "s", "source": "live", "schema_version": 1},
            {"event": "claude_md_eval_run", "ts": "2026-09-27T10:01:00Z",
             "payload": {"duration_s": 45.0, "verdict": "error"},
             "pr": None, "branch": None, "commit": None,
             "session": "s", "source": "live", "schema_version": 1},
        ]
        out = render_dashboard(self._state_with(events), pathlib.Path("/tmp/x"),
                               width=120, use_colour=False)
        self.assertIn("2 runs (1 errored)", out)

    def test_good_and_bad_colours_mean_one_thing(self):
        # Pass/fail, done, fixed/unresolved: blue against vermillion, not green against red (red-green
        # colour blindness loses that pair). And "good" is only good: no mechanism label wears it.
        self.assertNotEqual(console._GOOD, PALETTE["bluish_green"])
        self.assertEqual(console._OUTCOME_COLOUR["fixed_pre_commit"], console._GOOD)
        self.assertEqual(console._OUTCOME_COLOUR["unresolved"], console._RED)
        self.assertNotIn(console._GOOD, {c for _, c in console._MECHANISM_STYLE.values()})

    def test_findings_pane_shows_descriptions(self):
        # The whole cockpit point: recent findings render with their wrapped description so
        # the reader sees WHAT was flagged without opening the roundup.
        events = [
            {"event": "fanout_audit_finding", "ts": "2026-09-27T10:00:00Z",
             "payload": {"slug": "f1", "file": "log.py", "line": 121,
                         "desc": "twin guard not casefolded — mixed-case outcome still raises",
                         "marker": "confirmed"},
             "pr": "#1263", "branch": None, "commit": None,
             "session": "s", "source": "live", "schema_version": 1},
        ]
        out = render_dashboard(self._state_with(events), pathlib.Path("/tmp/x"),
                               width=120, use_colour=False)
        self.assertIn("recent findings", out)
        self.assertIn("twin guard not casefolded", out)
        self.assertIn("log.py:121", out)
        self.assertIn("#1263", out)

    def test_findings_pane_puts_ref_on_its_own_row(self):
        # `file:line` + `branch@commit` overran the terminal and wrapped mid-word; the ref
        # moves under the head line, ahead of the description.
        events = [
            {"event": "convention_audit_finding", "ts": "2026-09-27T10:00:00Z",
             "payload": {"slug": "c1", "file": "python/cecelia/effectiveness/console.py",
                         "line": 79, "desc": "no entry here", "marker": "wrong home"},
             "pr": None, "branch": "feat/maintainability-lint", "commit": "d1d7119abc",
             "session": "s", "source": "live", "schema_version": 1},
        ]
        out = render_dashboard(self._state_with(events), pathlib.Path("/tmp/x"),
                               width=100, use_colour=False)
        lines = out.splitlines()
        head = next(i for i, ln in enumerate(lines) if "console.py:79" in ln)
        self.assertNotIn("maintainability-lint", lines[head])
        self.assertEqual(lines[head + 1].strip(), "maintainability-lint@d1d7119")
        self.assertIn("↳ no entry here", lines[head + 2])

    def test_findings_pane_lists_advisory_rows(self):
        # `plausible` / `potential duplicate` arrive as `_advisory` rows (no slug) and must
        # show in the findings pane like any finding.
        events = [
            {"event": "fanout_audit_advisory", "ts": "2026-10-01T00:36:21Z",
             "payload": {"file": "console.py", "line": 509,
                         "desc": "activity pane still inlines the ref", "marker": "plausible"},
             "pr": None, "branch": None, "commit": None,
             "session": "s", "source": "live", "schema_version": 1},
        ]
        state = self._state_with(events)
        self.assertEqual(len(state.findings), 1)
        out = render_dashboard(state, pathlib.Path("/tmp/x"), width=120, use_colour=False)
        self.assertIn("plausible", out)
        self.assertIn("console.py:509", out)
        self.assertIn("activity pane still inlines the ref", out)
        self.assertIn("console.py:509", format_event(events[0], use_colour=False))

    def test_frame_fits_declared_height(self):
        # The whole reason `height` exists: the frame must fit the viewport, or the top of
        # the dashboard scrolls off-screen and the counters are invisible. Pack in a mix of
        # runs + findings and confirm the rendered frame is ≤ height rows.
        events = []
        for i in range(15):
            events.append({
                "event": "fanout_audit_run", "ts": f"2026-09-27T10:{i:02d}:00Z",
                "payload": {"duration_s": 1.0}, "pr": None, "branch": None, "commit": None,
                "session": "s", "source": "live", "schema_version": 1,
            })
        for i in range(8):
            events.append({
                "event": "fanout_audit_finding", "ts": f"2026-09-27T11:{i:02d}:00Z",
                "payload": {"slug": f"f{i}", "file": "x.py", "line": i,
                            "desc": ("a very long description that will surely wrap several times "
                                     "if not capped, which is exactly the failure we are pinning here ") * 3,
                            "marker": "confirmed"},
                "pr": None, "branch": None, "commit": None,
                "session": "s", "source": "live", "schema_version": 1,
            })
        state = self._state_with(events)
        for h in (25, 40, 60):
            out = render_dashboard(state, pathlib.Path("/tmp/x"),
                                   width=100, height=h, use_colour=False)
            n_lines = out.count("\n") + 1
            self.assertLessEqual(n_lines, h,
                                 f"frame overflows at height={h}: got {n_lines} lines")

    def test_findings_pane_is_bounded(self):
        # 20 findings in → the pane holds the most recent MAX_FINDINGS only. Bounded pane
        # is what keeps the dashboard readable on a busy day.
        events = []
        for i in range(20):
            events.append({
                "event": "fanout_audit_finding", "ts": f"2026-09-27T10:{i:02d}:00Z",
                "payload": {"slug": f"f{i}", "file": "x.py", "line": i,
                            "desc": f"finding {i}", "marker": "confirmed"},
                "pr": None, "branch": None, "commit": None,
                "session": "s", "source": "live", "schema_version": 1,
            })
        state = self._state_with(events)
        # The state itself bounds — the render just walks whatever's in the deque.
        self.assertLessEqual(len(state.findings), console._MAX_FINDINGS)
        out = render_dashboard(state, pathlib.Path("/tmp/x"), width=120, use_colour=False)
        # Newest survives, oldest evicted.
        self.assertIn("finding 19", out)
        self.assertNotIn("finding 0 ", out)

    def test_extra_height_goes_to_findings_not_activity(self):
        # A taller terminal unfolds the findings' descriptions; the activity pane stays at
        # `_ACTIVITY_ROWS` instead of soaking up the extra rows.
        events = [{
            "event": "fanout_audit_run", "ts": f"2026-09-27T10:{i:02d}:00Z",
            "payload": {"duration_s": 1.0}, "pr": None, "branch": None, "commit": None,
            "session": "s", "source": "live", "schema_version": 1,
        } for i in range(30)]
        events += [{
            "event": "fanout_audit_finding", "ts": f"2026-09-27T11:0{i}:00Z",
            "payload": {"slug": f"f{i}", "file": "x.py", "line": i,
                        "desc": " ".join(f"word{j}" for j in range(200)) + f" END{i}",
                        "marker": "confirmed"},
            "pr": None, "branch": None, "commit": None,
            "session": "s", "source": "live", "schema_version": 1,
        } for i in range(2)]
        state = self._state_with(events)

        def panes(h):
            lines = render_dashboard(state, pathlib.Path("/tmp/x"), width=100, height=h,
                                     use_colour=False).splitlines()
            act = next(i for i, ln in enumerate(lines) if ln.startswith("── activity"))
            return "\n".join(lines[:act]), lines[act + 1:]

        short_findings, short_activity = panes(40)
        tall_findings, tall_activity = panes(70)
        self.assertEqual(len(short_activity), console._ACTIVITY_ROWS)
        self.assertEqual(len(tall_activity), console._ACTIVITY_ROWS)
        self.assertNotIn("END1", short_findings)  # capped with `…` at 40 rows
        self.assertIn("END0", tall_findings)       # both descriptions in full at 70
        self.assertIn("END1", tall_findings)

    def test_single_row_lines_clip_instead_of_wrapping(self):
        # A long `file:line` + branch ref used to wrap onto a second terminal row; activity
        # rows and finding head lines are one line each, cut to the width with `…`.
        events = [{
            "event": "fanout_audit_finding", "ts": "2026-09-27T11:00:00Z",
            "payload": {"slug": "f0", "file": "frontend/src/components/" + "x" * 60 + ".vue",
                        "line": 21, "desc": "d", "marker": "confirmed"},
            "pr": None, "branch": "eval-setup-findings", "commit": "9a05fa4",
            "session": "s", "source": "live", "schema_version": 1,
        }]
        for use_colour in (False, True):
            out = render_dashboard(self._state_with(events), pathlib.Path("/tmp/" + "p" * 80),
                                   width=80, use_colour=use_colour)
            lines = out.splitlines()
            self.assertTrue(all(len(console._ANSI_RE.sub("", ln)) <= 80 for ln in lines))
            act = next(i for i, ln in enumerate(lines) if "── activity" in ln)
            head = next(i for i, ln in enumerate(lines) if "── recent findings" in ln) + 1
            for i in (act + 1, head):  # activity row + the findings pane's head line
                row = console._ANSI_RE.sub("", lines[i])
                self.assertEqual(len(row), 80)
                self.assertTrue(row.endswith("…"))

    def test_findings_that_outgrow_the_pane_scroll(self):
        # Every held finding is reachable with PgDn; the pane says which key shows the rest.
        events = [_finding(ts=f"2026-09-27T10:{i:02d}:00Z",
                           payload={"slug": f"f{i}", "line": i, "desc": f"finding {i}"})
                  for i in range(12)]
        state = self._state_with(events)

        def frame():
            return render_dashboard(state, pathlib.Path("/tmp/x"), width=120, height=30,
                                    use_colour=False)
        top = frame()
        self.assertIn("finding 11", top)
        self.assertNotIn("finding 0\n", top)
        self.assertIn("more line(s) · PgDn", top)
        self.assertLessEqual(top.count("\n") + 1, 30)
        state.findings_offset = 10 ** 6   # far past the end: clamped to it
        end = frame()
        self.assertIn("finding 0\n", end)
        self.assertIn("more line(s) · PgUp", end)
        self.assertNotIn("PgDn", end)
        self.assertLessEqual(end.count("\n") + 1, 30)
        state.findings_offset -= state.findings_page   # one PgUp from the end moves at once
        self.assertNotEqual(frame(), end)

    def test_right_arrow_shows_every_description_in_full(self):
        long = " ".join(f"word{j}" for j in range(200))
        state = self._state_with([_finding(payload={"desc": long + " END"})])

        def frame():
            return render_dashboard(state, pathlib.Path("/tmp/x"), width=100, height=30,
                                    use_colour=False)
        capped = frame()
        self.assertNotIn("END", capped)
        self.assertIn("recent findings · → full text", capped)
        state.findings_expanded = True
        full = frame()
        self.assertIn("recent findings · ← cut text", full)
        self.assertIn("more line(s) · PgDn", full)   # full text outgrows the pane: it scrolls
        state.findings_offset = 10 ** 6
        self.assertIn("END", frame())

    def test_no_expand_hint_when_nothing_is_cut(self):
        out = render_dashboard(self._state_with([_finding()]), pathlib.Path("/tmp/x"), width=120,
                               use_colour=False)
        self.assertNotIn("full text", out)

    def test_no_collapse_hint_when_the_collapsed_view_is_already_full(self):
        # 8 description lines: past the 3-line cap, but a tall terminal unfolds them all anyway
        state = self._state_with([_finding(payload={"desc": " ".join(f"word{j}" for j in range(80))})])
        state.findings_expanded = True
        out = render_dashboard(state, pathlib.Path("/tmp/x"), width=100, height=60, use_colour=False)
        self.assertIn("word79", out)
        self.assertNotIn("cut text", out)

    def test_clip_leaves_short_lines_alone(self):
        self.assertEqual(console._clip("\x1b[1mabc\x1b[0m", 10), "\x1b[1mabc\x1b[0m")


class MechanicalRunVisibilityTest(unittest.TestCase):
    def _row(self, event, payload):
        return {"event": event, "ts": "2026-09-30T02:33:21Z", "payload": payload, "pr": None,
                "branch": "b", "commit": "d6257c9b", "session": "s", "source": "live",
                "schema_version": 1}

    def test_quiet_inventory_run_is_dropped(self):
        # 0 new files, 0 warnings — no reader signal; the `invt N runs` tally row says it ran.
        self.assertIsNone(format_event(self._row("inventory_coverage_run",
                                                 {"duration_s": 0.005, "new_shared_files": 0,
                                                  "warnings_emitted": 0}), use_colour=False))

    def test_maintainability_lint_run_renders_under_its_own_label(self):
        # Its own cyan `mlnt` column, like the other mechanical check — not the grey fallback.
        line = format_event(self._row("maintainability_lint_run",
                                      {"duration_s": 0.005, "files_checked": 4,
                                       "warnings_emitted": 1}), use_colour=False)
        self.assertIn("mlnt RUN", line)
        self.assertIn("4 checked", line)
        self.assertIn("1 warn", line)

    def test_inventory_run_with_new_files_renders(self):
        line = format_event(self._row("inventory_coverage_run",
                                      {"duration_s": 0.005, "new_shared_files": 2,
                                       "warnings_emitted": 1}), use_colour=False)
        self.assertIn("invt RUN", line)
        self.assertIn("2 new", line)

    def test_quiet_citation_run_still_dropped(self):
        self.assertIsNone(format_event(self._row("citation_currency_run",
                                                 {"duration_s": 0.1, "staged_files_checked": 0,
                                                  "warnings_emitted": 0}), use_colour=False))


class ScrollTest(unittest.TestCase):
    """The scroll window + key decoding both full-screen consoles share."""

    def test_scroll_step(self):
        self.assertEqual([console.scroll_step(k, 7) for k in (console.PGUP, console.PGDN, console.UP,
                                                             console.DOWN, console.LEFT, "q")],
                         [-7, 7, -console.WHEEL_ROWS, console.WHEEL_ROWS, 0, 0])

    def test_short_content_is_untouched(self):
        self.assertEqual(console.scroll_window(["a", "b"], 5, 3, use_colour=False), (["a", "b"], 0, 3))

    def test_window_marks_what_is_above_and_below(self):
        lines = [str(i) for i in range(10)]
        rows, offset, page = console.scroll_window(lines, 5, 0, use_colour=False)
        self.assertEqual((rows[:4], offset, page), (["0", "1", "2", "3"], 0, 3))
        self.assertEqual(rows[4].strip(), "↓ 6 more line(s) · PgDn")
        rows, offset, _ = console.scroll_window(lines, 5, 3, use_colour=False)
        self.assertEqual([r.strip() for r in rows],
                         ["↑ 3 more line(s) · PgUp", "3", "4", "5", "↓ 4 more line(s) · PgDn"])
        rows, offset, _ = console.scroll_window(lines, 5, 99, use_colour=False)
        self.assertEqual(offset, 6)
        self.assertEqual([r.strip() for r in rows], ["↑ 6 more line(s) · PgUp", "6", "7", "8", "9"])
        self.assertEqual(console.scroll_window(lines, 5, -4, use_colour=False)[1], 0)

    def test_keys_decode(self):
        self.assertEqual(console.decode_key("\x1b[5~"), console.PGUP)
        self.assertEqual(console.decode_key("\x1b[6~\x1b[6~"), console.PGDN)   # two presses, one read
        self.assertEqual(console.decode_key("\x1b[B"), console.DOWN)
        self.assertEqual(console.decode_key("\x1b[A\x1b[A\x1b[A"), console.UP)   # a wheel notch: one key
        self.assertEqual(console.decode_key("\x1b[3~"), "")
        self.assertEqual(console.decode_key("\x1b[C"), console.RIGHT)
        self.assertEqual(console.decode_key("\x1bOD"), console.LEFT)
        self.assertEqual(console.decode_key("q"), "q")


if __name__ == "__main__":
    unittest.main()
