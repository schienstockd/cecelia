"""Live console for the AI-assist effectiveness log — the recital-side twin of `pixi run console`.

`pixi run console` (`api/task_console.jl`) is the read-only live view of scheduler tasks over the
API WebSocket. This is the same shape one level up: a read-only live view of the reviewer
agents (fanout audit + convention check + inventory check) as they emit `_run` / `_finding` /
`_finding_resolved` rows to `~/.cecelia-effectiveness/events.jsonl`. Same conventions as the task
console: default is a TTY-friendly colour stream, `--stream` (auto-set when stdout isn't a TTY)
falls back to plain text so `pixi run recital-console | tee out.log` gives a clean file.

The alternative that this replaces is `tail -fn+1 ~/.cecelia-effectiveness/events.jsonl | jq`,
which shows every raw field of every row. The console filters to the recital-relevant events,
renders each as one short line (findings get an indented second line for the description), and
colour-codes by mechanism and marker so the flagged rows stand out at a glance — the point
being to see WHAT was flagged without reading the full markdown roundup.

Not shared with `_render_finding_rows` in `rollup.py`: that renders markdown grouped by outcome
across the whole log, this renders one ANSI row per event as it lands. Both read the payload
fields the same way (`file`, `line`, `desc`, `marker`, `slug`, `outcome`) — the shape contract
lives in `log.py::EVENT_TYPES` and the payload docs in `docs/todo/EFFECTIVENESS_LOG_PLAN.md`.
"""

from __future__ import annotations

import argparse
import collections
import datetime as _dt
import json
import os
import pathlib
import re
import select
import shutil
import sys
import textwrap
import time
import typing as _t

from .agents import AgentRow, PrCache, agent_rows, session_badge
from .claude_sessions import live_sessions
from .git_context import recent_prs
from . import auto_run, park
from .judge_staleness import JudgeWarning
from .log import OUTCOME_DISPLAY_ORDER, OUTCOME_VOCABULARY, default_log_path, is_errored_run, read_events
from .recital import ADVISORY_MARKERS, TAGGABLE_ADVISORY

if _t.TYPE_CHECKING:
    from .work_view import WorkView

# ── Palette ────────────────────────────────────────────────────────────────────────────────
# Swatches loaded from `share/console_palette.json` via `palette.py`, so this console and
# `api/task_console.jl` render as one system with no drift between "green" here and
# "green" there. Semantic mapping (which swatch is "confirmed", which is "fixed") stays
# local — the task console maps the same swatches to "running"/"queued"/etc.
#
# Truecolor SGR — the standard ANSI 8-colour red/green a terminal theme decides for the
# user isn't necessarily CVD-safe. Source & rationale: `palette.py` docstring.
from .palette import (
    BLUE as _BLUE,
    BLUISH_GREEN as _BLUISH_GREEN,
    GREY as _GREY,
    ORANGE as _ORANGE,
    REDDISH_PURPLE as _REDDISH_PURPLE,
    SKY_BLUE as _SKY_BLUE,
    VERMILLION as _VERMILLION,
    YELLOW as _YELLOW,
)

#: What a followed stream appends when an earlier judge warning no longer holds.
JUDGE_CLEARED_LINE = "Judge: earlier warning cleared"

_RESET = "\033[0m"
_BOLD = "\033[1m"
_DIM = "\033[2m"

# Legacy aliases — call sites below reference `_RED`/`_MAGENTA` by their standard
# names; rebinding to the CVD-safe swatch is a one-line swap for each. The names stay because
# the semantic (alert / distinctive) is what matters at the use site, not the exact hue.
_RED = _VERMILLION
# Positive (pass, done, fixed, resolved) is blue, not green: it always sits beside red's
# negative, and red against green is the pair red-green colour blindness loses. Asked for
# 2026-10-15.
_GOOD = _SKY_BLUE
_MAGENTA = _REDDISH_PURPLE


def _col(code: str, s: str, *, use_colour: bool) -> str:
    return f"{code}{s}{_RESET}" if use_colour else s


_ANSI_RE = re.compile(r"\x1b\[[0-9;]*m")


def _clip(line: str, width: int) -> str:
    """Cut `line` to `width` visible columns, ending in `…` — ANSI escapes don't count.

    For one-row-per-event panes: a row that wraps pushes the pane past its budget.
    """
    visible = _ANSI_RE.sub("", line)
    if len(visible) <= width:
        return line
    out, shown = [], 0
    for tok in re.split(f"({_ANSI_RE.pattern})", line):
        if _ANSI_RE.fullmatch(tok):
            out.append(tok)
        elif shown < width - 1:
            out.append(tok[:width - 1 - shown])
            shown += len(out[-1])
    return "".join(out) + "…" + (_RESET if _ANSI_RE.search(line) else "")


# ── Scrolling — shared with `pixi run judge-review`, whose cards outgrow the screen the same way.
#: Named keys; every other key reads as its one character.
PGUP, PGDN, UP, DOWN, LEFT, RIGHT, RESIZE = "pgup", "pgdn", "up", "down", "left", "right", "resize"
_NAMED_KEYS = {"\x1b[5~": PGUP, "\x1b[6~": PGDN, "\x1b[A": UP, "\x1b[B": DOWN, "\x1b[D": LEFT,
               "\x1b[C": RIGHT, "\x1bOA": UP, "\x1bOB": DOWN, "\x1bOD": LEFT,
               "\x1bOC": RIGHT}   # `O` form: a terminal in application-cursor mode
#: Rows one ↑/↓ scrolls. On the alternate screen the terminal sends the mouse wheel as ↑/↓
#: (VTE, xterm, kitty, Konsole) — a notch arrives as one read of several arrows, read as one key.
WHEEL_ROWS = 3
#: The terminal's alternate screen, as a pager uses: the wheel scrolls the view, and quitting
#: puts the shell back.
ENTER_ALT_SCREEN, LEAVE_ALT_SCREEN = "\033[?1049h", "\033[?1049l"

#: How every `overwrite_frame` begins: synchronized output on, cursor home.
FRAME_START = "\033[?2026h\033[H"


def overwrite_frame(frame: str) -> str:
    """`frame` as a repaint over the previous one, for a live view on the alternate screen.

    Clearing the screen first (`\033[2J`) shows a blank screen between two frames, which
    flickers at a twice-a-second repaint. This homes the cursor and overwrites instead: each
    line is cleared just before it's written (`\033[K` at its start, so a line the full width
    of the terminal keeps its last character) and `\033[J` clears whatever the old frame left
    below. Synchronized output (`\033[?2026h`…`l`) asks the terminal to show the frame at once;
    one that doesn't know it ignores it.
    """
    *lines, last = frame.split("\n")
    body = "".join(f"\033[K{line}\n" for line in lines) + (f"\033[K{last}" if last else "")
    return FRAME_START + body + "\033[J\033[?2026l"


def scroll_step(key: str, page: int) -> int:
    """How far `key` moves a `scroll_window` offset: a page for PgUp/PgDn, `WHEEL_ROWS` for ↑/↓
    (the wheel), 0 for any other key."""
    return {PGUP: -page, PGDN: page, UP: -WHEEL_ROWS, DOWN: WHEEL_ROWS}.get(key, 0)


def decode_key(got: str) -> str:
    """One terminal read → a key: PgUp/PgDn and the arrows by name, any other escape sequence as "",
    so its trailing letter can't pass as a key; else the first character."""
    if got.startswith("\x1b"):
        return next((name for seq, name in _NAMED_KEYS.items() if got.startswith(seq)), "")
    return got[:1]


def poll_key(fd: int, timeout: float) -> str | None:
    """The key pressed on `fd` (already in cbreak mode) within `timeout` seconds, else None.
    End of input — a closed terminal or Ctrl-D — raises `EOFError`."""
    if not select.select([fd], [], [], timeout)[0]:
        return None
    got = os.read(fd, 32).decode("utf-8", errors="ignore")
    if not got or got[0] == "\x04":
        raise EOFError
    return decode_key(got)


def scroll_window(lines: list[str], height: int, offset: int, *,
                  use_colour: bool) -> tuple[list[str], int, int]:
    """`lines` cut to `height` rows from `offset` rows in, a dim row naming the key for what is
    above or below. Returns `(rows, offset clamped to the content, page step)`."""
    page = max(1, height - 2)
    if len(lines) <= height or height < 3:
        return lines[:max(0, height)], 0, page
    last = len(lines) - (height - 1)   # the offset that shows the end, under one `↑` row
    offset = max(0, min(offset, last))
    above = ([_col(_DIM, f"    ↑ {offset} more line(s) · PgUp", use_colour=use_colour)]
             if offset else [])
    if offset == last:
        return above + lines[offset:], offset, page
    shown = lines[offset:offset + height - len(above) - 1]
    below = len(lines) - offset - len(shown)
    return (above + shown + [_col(_DIM, f"    ↓ {below} more line(s) · PgDn", use_colour=use_colour)],
            offset, page)


# ── Event → (short_label, colour) — leftmost fixed-width tag, so mechanisms line up as a
# category column. Same grouping as rollup.py; four-letter labels keep the row tight enough
# to fit description hints on the same line most of the time.
_MECH_WIDTH = 4
_MECHANISM_STYLE: dict[str, tuple[str, str]] = {
    "fanout_audit": ("fnut", _BLUE),
    "sibling_audit": ("fnut", _BLUE),  # pre-rename rows fold under the same header (see rollup.py)
    "convention_check": ("conv", _MAGENTA),
    "result_review": ("rslt", _BLUISH_GREEN),
    "plan_review": ("plnr", _ORANGE),
    # Mechanical (test_value.py), but its `untested` findings get tagged like a reviewer's, so it
    # sits with them. Grey: every distinct swatch is taken.
    "test_value": ("test", _GREY),
    # Grey, not sky blue: sky blue is the console's "good" (`_GOOD`), and a label in it read as a pass.
    "inventory_coverage": ("invt", _GREY),
    "maintainability_lint": ("mlnt", _GREY),
    "changelog_check": ("chlg", _GREY),
    "licence_check": ("licn", _GREY),
    "methods_audit_check": ("maud", _GREY),
    "citation_currency": ("cite", _GREY),  # retired check — old log rows still render
    "ratchet_hit": ("ratc", _YELLOW),
    "agent_run": ("agnt", _RED),  # platform errors an unattended agent run hit (run_findings.py)
    "claude_md_eval": ("cmd ", _GREY),  # retired eval — old log rows still render
    "human_override": ("ovrd", _GREY),
    "retrospective_miss": ("miss", _RED),
    "plan_logged": ("plan", _GREY),
    "prompt_logged": ("prmt", _GREY),
    "attention_tick": ("attn", _GREY),
}


def _mechanism_of(event: str) -> tuple[str, str]:
    """Return (short_label, colour) for an event name. Unknown events fall back to grey."""
    for prefix, style in _MECHANISM_STYLE.items():
        if event == prefix or event.startswith(prefix + "_"):
            return style
    return (event[:_MECH_WIDTH].ljust(_MECH_WIDTH), _GREY)


#: Tally row order: as `_MECHANISM_STYLE` lists them (the reviewers, then the mechanical checks), and a
#: label it doesn't know last, alphabetically.
_MECH_ORDER: dict[str, int] = {}
for _label, _ in _MECHANISM_STYLE.values():
    _MECH_ORDER.setdefault(_label.strip(), len(_MECH_ORDER))


def _mech_rank(label: str) -> tuple[int, str]:
    return (_MECH_ORDER.get(label, len(_MECH_ORDER)), label)


#: Reverse index: short label (`fnut`/`conv`/…) → colour. Built at import so a tally row (which
#: knows only the label, not the source event name) can pick the same colour the event stream
#: used. Kept as a mapping instead of a second `_mechanism_of("cite_run")` walk — that lookup
#: would fail, because the event prefix is `inventory_coverage` and the label is `invt`.
_LABEL_COLOUR: dict[str, str] = {label.strip(): colour for label, colour in _MECHANISM_STYLE.values()}


def _is_finding(event: str) -> bool:
    """A finding row — outcome-tagged `_finding` or advisory `_advisory` (plausible /
    potential duplicate). Both render in the findings pane; only a `_finding` must be tagged."""
    return event.endswith(("_finding", "_advisory"))


def _marker_of(payload: dict) -> str:
    """A finding's marker. Reviewer findings carry `marker`; an `agent_run_finding` carries
    none — its `kind` ("repeat") is the marker, and no kind means a straight platform error."""
    if "marker" in payload:
        return payload["marker"]
    if "tool" in payload:
        return payload.get("kind") or "error"
    return "?"


def _marker_text(payload: dict) -> str:
    """The marker as shown — a repeat says how many runs hit it (`repeat ×3`)."""
    runs = payload.get("runs")
    return f"{_marker_of(payload)} ×{runs}" if runs else _marker_of(payload)


def _where_of(payload: dict) -> str:
    """`file:line`, the tool an agent-run finding hit when no stacktrace named repo code, or a run
    review's cause and section (`scripts/judge/run_reviews.py`)."""
    if payload.get("kind") == "review":
        return f"{payload.get('cause', '?')} · {payload.get('section', '?')}"
    if "file" not in payload and "tool" in payload:
        return payload["tool"]
    return f"{payload.get('file', '?')}:{payload.get('line', '?')}"


def _colour_for_label(label: str) -> str:
    return _LABEL_COLOUR.get(label.strip(), _GREY)


# ── Outcome / marker colours — the marker on a finding says how confident the reviewer is;
# the outcome on a resolved row says what the author did about it. Colours cover every entry
# in the shared `OUTCOME_DISPLAY_ORDER` from `log.py` (both renderers walk that list).
#
# RED is reserved for genuine error conditions (errored reviewer runs, unresolved outcomes,
# retrospective misses) — mirroring `api/task_console.jl` where red = `failed`. A confirmed
# finding is actionable but not an error, so it uses the warning hue; `should reuse` /
# `plausible` are advisory and use the attention hue.
_MARKER_COLOUR: dict[str, str] = {
    "confirmed": _ORANGE,              # warning semantic — reviewer confirms; act on it
    "should reuse": _YELLOW,           # attention semantic — reviewer suggests a better path
    "wrong home": _YELLOW,             # attention semantic — content belongs in another doc
    "plausible": _YELLOW,              # advisory — fanout fit unverified
    "potential duplicate": _YELLOW,    # advisory — convention fit unverified
    "reproduced": _ORANGE,             # result review ran something that shows the wrong result
    "inferred": _YELLOW,               # advisory — result review read it from code only
    "display": _GREY,                  # listed only — changes what is drawn, not a result
    "wrong claim": _ORANGE,            # plan review: the source contradicts the plan
    "already exists": _YELLOW,         # plan review: built, or designed in another plan
    "design flaw": _ORANGE,            # plan review: a decision fails at its own goal
    "scope": _GREY,                    # plan review advisory — cut or add
    "answered": _GREY,                 # plan review advisory — open question already answered
    "unverified": _YELLOW,             # plan review advisory — unmerged code unreachable
    "error": _ORANGE,                  # agent run hit a platform error (5xx, no error text)
    "repeat": _YELLOW,                 # same 4xx across separate agent runs — guidance gap
}
_OUTCOME_COLOUR: dict[str, str] = {
    "fixed_pre_commit": _GOOD,
    "filed": _YELLOW,
    "shipped_with_finding": _YELLOW,
    "false_positive": _GREY,
    "dropped_no_action": _GREY,
    "unresolved": _RED,
}
#: Short outcome words for the by-mechanism rows — the full vocabulary names
#: (`dropped_no_action`) ran one row past 120 columns once a mechanism had three outcomes.
#: The full names stay on the activity pane's RSLV rows, which the eye reads one at a time.
_OUTCOME_SHORT: dict[str, str] = {
    "fixed_pre_commit": "fixed",
    "filed": "filed",
    "shipped_with_finding": "shipped",
    "false_positive": "false pos",
    "dropped_no_action": "dropped",
    "unresolved": "unresolved",
    "no_outcome": "no outcome",
}


def _fmt_hms(ts: str) -> str:
    """Trim ISO timestamp to HH:MM:SS in the reader's local time.

    The log stores UTC (see `log.py::_iso_now`). The console reads it in a local terminal,
    where a UTC clock looked odd next to the machine's own — a reviewer that ran at 15:00
    local rendered as "05:00" for a Sydney reader, which broke the "when did this happen"
    intuition. `.astimezone()` with no arg converts to the process's local zone.
    """
    try:
        return _dt.datetime.fromisoformat(ts.replace("Z", "+00:00")).astimezone().strftime("%H:%M:%S")
    except (ValueError, AttributeError):
        return ts[-8:] if ts else "--:--:--"


def _parse_since(spec: str) -> _dt.datetime:
    """Parse `--since` spec (e.g. `1h`, `30m`, `2d`, `today`, an ISO timestamp) → UTC datetime.

    Simple grammar — the plans call for readable knobs, not a full date lib. Raises `ValueError`
    on anything that doesn't match, so a typo fails loud at CLI parse time rather than silently
    matching zero events.
    """
    spec = spec.strip()
    now = _dt.datetime.now(_dt.timezone.utc)
    if spec.lower() == "today":
        return now.replace(hour=0, minute=0, second=0, microsecond=0)
    # `--since 1H` reads as `1h` — case-fold only for the relative-unit grammar; the ISO
    # form is case-sensitive (`fromisoformat` rejects a lowercase `t` / `z`).
    m = re.fullmatch(r"(\d+)([smhd])", spec.lower())
    if m:
        n = int(m.group(1))
        unit = m.group(2)
        delta = {"s": _dt.timedelta(seconds=n), "m": _dt.timedelta(minutes=n),
                 "h": _dt.timedelta(hours=n), "d": _dt.timedelta(days=n)}[unit]
        return now - delta
    # Fall through to ISO parse (with or without trailing Z).
    return _dt.datetime.fromisoformat(spec.replace("Z", "+00:00"))


def _ts_dt(ts: str) -> _dt.datetime | None:
    """Parse the row's `ts` into a UTC datetime; None on failure (row is kept anyway)."""
    try:
        return _dt.datetime.fromisoformat(ts.replace("Z", "+00:00"))
    except (ValueError, AttributeError):
        return None


def _fmt_ago(ts: str, now: _dt.datetime | None = None) -> str:
    """How long ago `ts` was, in its largest whole unit — `40s` / `13m` / `2h` / `3d`; "?" when
    `ts` doesn't parse."""
    then = _ts_dt(ts)
    if then is None or then.tzinfo is None:
        return "?"
    s = max(0, int(((now or _dt.datetime.now(_dt.timezone.utc)) - then).total_seconds()))
    for unit, size in (("d", 86400), ("h", 3600), ("m", 60)):
        if s >= size:
            return f"{s // size}{unit}"
    return f"{s}s"


def _fmt_duration(seconds: float) -> str:
    """Compact duration — `0.1s` / `12.3s` / `1m 23s`. Matches the roundup's `median N.Ns`."""
    if seconds < 60:
        return f"{seconds:.1f}s"
    m, s = divmod(int(seconds), 60)
    return f"{m}m {s:02d}s"


def _fmt_context(event: dict) -> str:
    """Compact anchor to the change under review — `#1263 feat/foo@abc1234`.

    PR wins over branch (a PR uniquely names both), so once a branch has an open PR the row
    shrinks to `#1263@abc1234`. `commit` is truncated to 7 chars to match `git log --oneline`.
    Branches with a `type/` prefix (`feat/`, `fix/`, `trace/`) drop the prefix — the type is
    already implicit in the mechanism (e.g. `fnut` on a `fix/` branch), and the trailing
    slug is what the eye is looking for.
    """
    parts = []
    pr = event.get("pr")
    branch = event.get("branch") or ""
    commit = (event.get("commit") or "")[:7]
    if pr:
        parts.append(pr)
    elif branch:
        # Drop the leading `type/` if present — noise in the console context column.
        short = branch.split("/", 1)[1] if "/" in branch else branch
        parts.append(short)
    if commit:
        parts.append(f"@{commit}" if parts else commit)
    return "".join(parts) if len(parts) == 2 else " ".join(parts)


# Column widths — fixed so rows read as a table.
_VERB_WIDTH = 4       # RUN/FIND/RSLV/HIT/MISS — abbreviated so the column is uniform
_DESC_INDENT = 6      # matches `HH:MM:SS  TAG  ` prefix visually
_DEFAULT_WIDTH = 100  # hard-wrap target for the description; overridable by --width

#: How often (seconds) the dashboard redraws when nothing new has landed. Matches the task
#: console's 0.5s throttle — fast enough that a Ctrl-C feels responsive, slow enough to
#: not chew CPU on an idle log.
_REFRESH_TICK = 0.5

#: How many recent events / findings the dashboard panes hold. `pixi run console` bounds its
#: EVENTS at 200 and LOGS at 400; recital is much lower-volume, so smaller caps suffice.
_MAX_EVENTS = 40
_MAX_FINDINGS = 12

#: Activity pane height — fixed, not a share of the terminal. The run stream is context;
#: the findings pane is what the console is for, so extra rows go there.
_ACTIVITY_ROWS = 10

#: Description lines a finding starts with; raised while every held finding still fits.
_FINDING_DESC_LINES = 3

#: How often (seconds) the agents pane re-reads sessions, git and the log. Session state changes
#: without a log event, so it can't ride on the event drain; one refresh costs ~70 ms.
_AGENTS_REFRESH = 5.0


class _Tally:
    """Rolling counters over the events the console has seen — the equivalent of
    `task_console.jl::TALLY` for the recital side.

    Grouped by mechanism (`fnut`/`conv`/`cite`/`ratc`), each mechanism carries:
      - `runs`: how many `_run` events landed (including the ones we dropped as quiet), except those
        with an `escape_valve` (the reviewer didn't spawn): those count in `skipped`.
      - `errored_runs`: subset of `runs` classified as errored by `log.is_errored_run`.
        Kept separately so a failed reviewer isn't rendered as a clean pass; parallels the
        split in `rollup.py::_mechanism_section`.
      - `findings`: total finding events, broken down by marker (`confirmed`/`should reuse`).
      - `resolved`: total `_finding_resolved` events, broken down by outcome — required findings only.
      - `advisory_resolved`: the resolutions of advisory notes (older ones needed no tag),
        kept apart so `resolved` never counts more than the required findings it resolves.
        A resolution row carries no advisory marker, so it is sorted by its slug: pass
        `advisory_slugs` (see `advisory_slugs`) from the whole log, or a note older than the
        seeded window would have its fix counted as a required resolution.

    So a reader glancing at the tally sees: how much work the reviewers did, how much of it
    flagged something, and what the author did about it — the three questions the `_run`
    stream alone doesn't answer.
    """

    def __init__(self, advisory_slugs: _t.Iterable[str] = ()) -> None:
        self.runs: dict[str, int] = {}
        self.skipped: dict[str, int] = {}
        self.errored_runs: dict[str, int] = {}
        self.findings: dict[str, dict[str, int]] = {}
        self.resolved: dict[str, dict[str, int]] = {}
        self.advisory_resolved: dict[str, dict[str, int]] = {}
        self._advisory_slugs: set[str] = set(advisory_slugs)

    def _key(self, event_name: str) -> str:
        label, _ = _mechanism_of(event_name)
        return label.strip()

    def add(self, event: dict) -> None:
        name = event.get("event", "")
        payload = event.get("payload", {}) or {}
        key = self._key(name)
        if name.endswith("_run") and payload.get("escape_valve"):
            self.skipped[key] = self.skipped.get(key, 0) + 1
        elif name.endswith("_run"):
            self.runs[key] = self.runs.get(key, 0) + 1
            if is_errored_run(payload):
                self.errored_runs[key] = self.errored_runs.get(key, 0) + 1
        elif name.endswith("_finding_resolved"):
            outcome = payload.get("outcome", "unresolved")
            bucket = (self.advisory_resolved if payload.get("slug") in self._advisory_slugs
                      else self.resolved).setdefault(key, {})
            bucket[outcome] = bucket.get(outcome, 0) + 1
        elif _is_finding(name):
            if name.endswith("_advisory") and payload.get("slug"):
                self._advisory_slugs.add(payload["slug"])
            marker = _marker_of(payload)
            self.findings.setdefault(key, {})[marker] = self.findings.get(key, {}).get(marker, 0) + 1
        elif name == "ratchet_hit":
            self.findings.setdefault(key, {})["hit"] = self.findings.get(key, {}).get("hit", 0) + 1
            outcome = payload.get("outcome")
            if outcome:
                self.resolved.setdefault(key, {})[outcome] = self.resolved.get(key, {}).get(outcome, 0) + 1

    def is_empty(self) -> bool:
        return not (self.runs or self.skipped or self.findings or self.resolved)


#: Advisory markers, and those that need a tag all the same.
_ADVISORY = {m for ms in ADVISORY_MARKERS.values() for m in ms}
_TAGGABLE = {m for ms in TAGGABLE_ADVISORY.values() for m in ms}


def _tally_lines(tally: _Tally, mech: str, width: int, *, use_colour: bool) -> list[str]:
    """One mechanism's tally, colour-coded, fitted to `width`: a row that would run off-screen
    continues on the next line, under the counts, instead of losing its tail to `…`."""
    tag, parts = _tally_parts(tally, mech, use_colour=use_colour)
    return _pack(f"  {tag}  ", parts, width, use_colour=use_colour)


#: How `_pack` joins a segment to the one before it: ` · ` between counts and outcomes, `,` between
#: the markers of one mechanism, ` → ` from them to their outcomes.
_DOT, _COMMA, _ARROW = " · ", ", ", " → "


def _pack(head: str, parts: _t.Sequence[str | tuple[str, str]], width: int, *,
          use_colour: bool) -> list[str]:
    """Join `parts` after `head`, breaking onto lines indented to `head`'s width.

    A string part starts a group and is joined with ` · `; a `(joiner, text)` pair continues
    the group before it (`2 confirmed`, `→ 1 fixed`, `· 1 shipped`). A group that doesn't fit
    on the line moves to the next whole; only a group wider than a line breaks inside, where a
    `,` stays on the line it ends and a `→` starts the next. A segment wider than a line is clipped.
    """
    indent = " " * len(_ANSI_RE.sub("", head))
    groups: list[list[tuple[str, str]]] = []
    for part in parts:
        if isinstance(part, tuple) and groups:
            groups[-1].append(part)
        else:
            groups.append([(_DOT, part[1] if isinstance(part, tuple) else part)])

    def vis(s: str) -> int:
        return len(_ANSI_RE.sub("", s))

    lines: list[str] = []
    cur, cur_w = head, len(indent)

    def add(joiner: str, text: str, first: bool) -> None:
        nonlocal cur, cur_w
        if first:
            cur, cur_w = cur + text, cur_w + vis(text)
        else:
            cur, cur_w = cur + _col(_DIM, joiner, use_colour=use_colour) + text, cur_w + len(joiner) + vis(text)

    def newline(joiner: str = "") -> None:
        nonlocal cur, cur_w
        lines.append(cur + (_col(_DIM, ",", use_colour=use_colour) if joiner == _COMMA else ""))
        lead = joiner.lstrip() if joiner == _ARROW else ""
        cur = indent + (_col(_DIM, lead, use_colour=use_colour) if lead else "")
        cur_w = len(indent) + len(lead)

    for g, group in enumerate(groups):
        g_w = sum(len(j) + vis(t) for j, t in group) - len(_DOT)   # its first joiner isn't drawn
        at_start = cur_w == len(indent)
        if not at_start and cur_w + len(_DOT) + g_w > width:
            newline()
            at_start = True
        for k, (joiner, text) in enumerate(group):
            if k == 0:
                add(_DOT, text, first=at_start)
            elif cur_w + len(joiner) + vis(text) <= width:
                add(joiner, text, first=False)
            else:
                newline(joiner)
                add(joiner, text, first=True)
    lines.append(cur)
    return [_clip(line, width) for line in lines]


def _tally_parts(tally: _Tally, mech: str, *, use_colour: bool) -> tuple[str, list[str | tuple[str, str]]]:
    """The mechanism's coloured label and its segments, grouped as `_pack` reads them."""
    label = mech + " " * (_MECH_WIDTH - len(mech))
    tag = _col(_colour_for_label(mech), label, use_colour=use_colour)
    parts: list[str | tuple[str, str]] = []
    runs = tally.runs.get(mech, 0)
    if runs:
        errored = tally.errored_runs.get(mech, 0)
        run_txt = f"{runs} run{'' if runs == 1 else 's'}"
        if errored:
            run_txt += _col(_RED, f" ({errored} errored)", use_colour=use_colour)
        parts.append(run_txt)
    if tally.skipped.get(mech):
        parts.append(_col(_DIM, f"{tally.skipped[mech]} skipped", use_colour=use_colour))
    # `5 confirmed → 2 fixed · 2 false pos · 1 dropped`: markers name the findings (no
    # separate `N findings` total — it's the sum of the markers), `→` leads to what was done.
    fnd = tally.findings.get(mech, {})
    required = {m: n for m, n in fnd.items() if m not in _ADVISORY}
    advisory = {m: n for m, n in fnd.items() if m in _ADVISORY}
    if fnd:
        markers = [
            _col(_MARKER_COLOUR.get(marker, _YELLOW), f"{n} {marker}", use_colour=use_colour)
            for marker, n in sorted(required.items(), key=lambda x: -x[1])]
        res = tally.resolved.get(mech, {})
        outcomes = [
            _col(_OUTCOME_COLOUR.get(o, _GREY), f"{res[o]} {_OUTCOME_SHORT.get(o, o)}",
                 use_colour=use_colour)
            for o in (*OUTCOME_DISPLAY_ORDER, *sorted(set(res) - set(OUTCOME_DISPLAY_ORDER)))
            if res.get(o)]
        if required:
            # Each marker and outcome its own segment, so a narrow pane can break between any two.
            parts.append(markers[0])
            parts.extend((_COMMA, m) for m in markers[1:])
            if outcomes:
                parts.append((_ARROW, outcomes[0]))
                parts.extend((_DOT, o) for o in outcomes[1:])
        # Advisory notes apart: older ones needed no tag, so their outcomes don't join the ones above.
        adv = tally.advisory_resolved.get(mech, {})
        answers = [_col(_OUTCOME_COLOUR.get(o, _GREY), f"{adv[o]} tagged {_OUTCOME_SHORT.get(o, o)}",
                        use_colour=use_colour) for o in OUTCOME_DISPLAY_ORDER if adv.get(o)]
        for marker, n in sorted(advisory.items(), key=lambda x: -x[1]):
            parts.append(_col(_MARKER_COLOUR.get(marker, _YELLOW), f"{n} {marker}", use_colour=use_colour))
            if answers and marker in _TAGGABLE:
                parts.append((_ARROW, answers[0]))
                parts.extend((_DOT, a) for a in answers[1:])
    elif tally.resolved.get(mech):
        # Resolutions whose findings fell outside the seeded window — still worth a count.
        res = tally.resolved[mech]
        parts.extend(
            _col(_OUTCOME_COLOUR.get(o, _GREY), f"{n} {_OUTCOME_SHORT.get(o, o)}",
                 use_colour=use_colour) for o, n in res.items())
    return tag, parts


def _is_quiet(tally: _Tally, mech: str) -> bool:
    """Ran, and nothing else to say: no skip, no errored run, no finding, no resolution."""
    return bool(tally.runs.get(mech)) and not (
        tally.skipped.get(mech) or tally.errored_runs.get(mech) or tally.findings.get(mech)
        or tally.resolved.get(mech) or tally.advisory_resolved.get(mech))


def _quiet_lines(tally: _Tally, mechs: _t.Sequence[str], width: int, *, use_colour: bool) -> list[str]:
    """The quiet mechanisms on one row. Recital runs the mechanical checks together, so their
    counts usually match and the row says it once — `invt · mlnt · chlg · 99 runs, nothing
    flagged`; counts that differ (a window reaching back before a check existed) go per label."""
    counts = {tally.runs[m] for m in mechs}
    tags = [_col(_colour_for_label(m), m, use_colour=use_colour) for m in mechs]
    if len(counts) == 1:
        n = counts.pop()
        cells = tags
        tail = f"{n} run{'' if n == 1 else 's'}, nothing flagged"
    else:
        cells = [t + f" {tally.runs[m]}" for t, m in zip(tags, mechs)]
        tail = "runs, nothing flagged"
    return _pack("  ", [*cells, _col(_DIM, tail, use_colour=use_colour)], width, use_colour=use_colour)


def advisory_slugs(events: _t.Iterable[dict]) -> set[str]:
    """The slugs of every `_advisory` row in `events` — read over the full log, not the seeded
    window, so `_Tally` can sort a resolution whose note fell before the window."""
    return {(e.get("payload") or {}).get("slug") for e in events
            if e.get("event", "").endswith("_advisory") and (e.get("payload") or {}).get("slug")}


class DashboardState:
    """The state one dashboard frame renders from — tally + recent events + recent findings.

    Same shape as `task_console.jl`'s in-memory state (TASKS/TALLY/EVENTS/LOGS): counters
    updated on every event, plus two bounded ring buffers for the scrolling panes at the
    bottom. Findings are held as raw event dicts (not pre-rendered strings) so the pane can
    re-wrap them if the terminal width changes between frames. `findings_offset` is how far
    PgDn has scrolled the findings pane; each frame clamps it and sets `findings_page`, the step.
    `findings_expanded` (→, ← undoes) shows every description in full instead of capped.
    """

    def __init__(self, *, max_events: int = _MAX_EVENTS, max_findings: int = _MAX_FINDINGS,
                 advisory_slugs: _t.Iterable[str] = ()):
        self.tally = _Tally(advisory_slugs)
        self.events: collections.deque[dict] = collections.deque(maxlen=max_events)
        self.findings: collections.deque[dict] = collections.deque(maxlen=max_findings)
        self.started_at = _dt.datetime.now(_dt.timezone.utc)
        self.last_event_ts: str | None = None
        self.findings_offset = 0
        self.findings_page = 1
        self.findings_expanded = False
        #: `judge-review --auto`'s (kind, line) from `auto_run.status_line`; None = no run to show.
        self.auto_run: tuple[str, str] | None = None
        #: The request ledger draft waiting to be read (`request_ledger.waiting_line`), same shape.
        self.ledger: tuple[str, str] | None = None
        #: Agents-pane rows; None = no pane (no sessions, or liveness can't be checked here).
        self.agents: list[AgentRow] | None = None
        self.agents_note: str | None = None
        #: Sessions parked and waiting for the 20:00 release (`park.py`), by name.
        self.parked: list[str] = []
        #: Those whose last start failed (`park.failed_starts`), as "name: why".
        self.not_started: list[str] = []
        #: Released sessions the CLI stopped (usage limit, API error) and nothing has resumed yet
        #: (`park.stalled`), as "name: why".
        self.stalled: list[str] = []
        #: Released sessions that ended on something for the maintainer (`park.waiting_on_you`), as "name: what".
        self.needs_you: list[str] = []
        #: `pixi run agents` only (in `recital-console` the arrows drive the findings pane, whose
        #: rows carry the session badge instead): → shows each session's recap and recital findings with outcomes;
        #: PgUp/PgDn scroll it (`agents_offset`, step `agents_page`).
        self.agents_expanded = False
        self.agents_offset = 0
        self.agents_page = 1

    def add(self, event: dict) -> None:
        self.tally.add(event)
        # Only push to the event pane if the event has a renderable line (i.e. not a meta row
        # `format_event` would drop). Otherwise the pane fills with invisible rows — the same
        # noise reduction reason `format_event` returns None on those.
        if _is_finding(event.get("event", "")):
            self.findings.append(event)
        self.events.append(event)
        self.last_event_ts = event.get("ts") or self.last_event_ts


def refresh_agents(state: "DashboardState", log_path: pathlib.Path,
                   prs: _t.Iterable[dict] = ()) -> None:
    """Re-read live sessions and their branches' recital state into `state.agents`; `prs` is the
    newest-first PR list the PR/CI columns join against."""
    state.auto_run = auto_run_line()
    state.ledger = ledger_line()
    records = park.load()
    state.parked = [r.get("name") or r["session"][:8] for r in records if park.waiting(r)]
    state.not_started = [f"{r.get('name') or r['session'][:8]}: {why}" for r, why in park.failed_starts(records)]
    sessions = live_sessions()
    busy = {s.session_id for s in sessions or () if s.status == "busy"}
    state.stalled = [f"{r.get('name') or r['session'][:8]}: {why}" for r, why in park.stalled(records, busy)]
    state.needs_you = [f"{r.get('name') or r['session'][:8]}: {why}" for r, why in park.waiting_on_you(records, busy)]
    if sessions is None:
        state.agents, state.agents_note = [], "can't list sessions on this OS (needs /proc)"
    elif not sessions:
        state.agents, state.agents_note = [], "no live Claude Code sessions"
    else:
        state.agents, state.agents_note = agent_rows(sessions, list(read_events(log_path)), prs), None


def auto_run_line() -> tuple[str, str] | None:
    """`judge-review --auto`'s line, or None; never fails the console over its state file."""
    try:
        return auto_run.status_line()
    except (OSError, ValueError, TypeError):
        return None


def ledger_line() -> tuple[str, str] | None:
    """The line for a request ledger draft that waits to be read, or None."""
    from . import request_ledger   # here: it pulls in git and gh helpers the console has no use for
    line = request_ledger.waiting_line()
    return ("waiting", line) if line else None


#: Running in blue, died or waiting for the maintainer in the warning yellow, finished dim.
_AUTO_RUN_COLOUR = {"running": _BLUE, "died": _YELLOW, "waiting": _YELLOW, "finished": _DIM}


def _auto_run_row(line: tuple[str, str], width: int, *, use_colour: bool) -> str:
    kind, text = line
    return _clip(_col(_AUTO_RUN_COLOUR.get(kind, _DIM), text, use_colour=use_colour), width)


def _fit(text: str, n: int) -> str:
    """`text` padded or cut (with `…`) to exactly `n` columns."""
    return f"{text:<{n}}" if len(text) <= n else text[:n - 1] + "…"


#: Marks a session `pixi run judge-review` opened; the pane header explains it when one is shown.
JUDGE_MARK = "*"


#: Marks `judge-review --auto`'s fix agent (unattended: nothing to answer).
AUTO_MARK = "^"


#: Marks a background job: the daemon keeps it alive with no window, so it outlives the terminal
#: that was showing it — end it with `kill <pid>` when its work is done.
BG_MARK = "&"


def _name_cell(row: AgentRow) -> str:
    """The name in 12 columns, a mark right after it (kept when cut): `^` for judge-review's
    `--auto` fix agent, `*` for a session judge-review opened, `&` for a background job."""
    mark = AUTO_MARK if row.auto else JUDGE_MARK if row.judge else BG_MARK if row.bg else ""
    if not mark:
        return _fit(row.name, 12)
    name = row.name if len(row.name) <= 11 else row.name[:10] + "…"
    return f"{name + mark:<12}"


def _agent_line(row: AgentRow, *, cols: tuple[int, int], use_colour: bool) -> str:
    """One table row — idle in yellow (waiting for the maintainer), open findings in orange (the commit
    hook will block on them). `cols` = the worktree and branch column widths."""
    if not row.readable:
        return _col(_DIM, f"    {_fit(row.name, 12)} {'?':<6} {'—':<8} (session file unreadable)",
                    use_colour=use_colour)
    # `asks` (its last reply is a question to the maintainer; magenta, apart from idle's yellow) replaces
    # the state, then `done` (merged, not working: close the window, then prune the worktree),
    # then `recite` (its commit's recital reviewers are running — minutes, not a stuck turn).
    status = (_col(_MAGENTA, f"{'asks':<6}", use_colour=use_colour) if row.asks else
              _col(_GOOD, f"{'done':<6}", use_colour=use_colour) if row.done else
              _col(_BLUE, f"{'recite':<6}", use_colour=use_colour) if row.recital else
              _col(_YELLOW if row.status == "idle" else _GREY, f"{row.status:<6}", use_colour=use_colour))
    where = f"{_fit(row.worktree or '—', cols[0])} {_fit(row.branch or '—', cols[1])}"
    # The badge the session's own statusline shows (`scripts/statusline_badge.py`): which window.
    name = (session_badge(row.session_id, slot=row.badge, use_colour=use_colour) if row.session_id
            else " ") + " " + _name_cell(row)
    status += " " + context_bar(row.context_pct, use_colour=use_colour)
    if not row.branch:
        return f"  {name} {status} {where}"
    open_ = _col(_ORANGE if row.open_findings else _GREY, f"{row.open_findings:>4}", use_colour=use_colour)
    pr = f"#{row.pr}" if row.pr else "—"
    word, colour = _pr_word(row)
    return (f"  {name} {status} {where} {row.rounds:>8} {open_}  {pr:<6} "
            + _col(colour, word, use_colour=use_colour))


#: Context fill at which the `ctx` column turns amber, then red; below it stays grey.
_CONTEXT_WARN, _CONTEXT_HIGH = 60, 80
#: No full block: `█` fills the whole cell and touches the row above.
_BAR_LEVELS = "▁▂▃▄▅▆▇"


def context_bar(pct: float | None, *, use_colour: bool) -> str:
    """`▄▁▁ 15%`: three cells, each a third of the scale filled in sevenths, then the percent —
    one scale (`used_percentage`, of the full window) for both. `—` when unknown. 8 columns."""
    if pct is None:
        return f"{'—':<8}"
    pct = min(100.0, max(0.0, pct))
    cells = "".join(_BAR_LEVELS[round(min(1.0, max(0.0, pct / 100 * 3 - i)) * (len(_BAR_LEVELS) - 1))]
                    for i in range(3))
    colour = _RED if pct >= _CONTEXT_HIGH else _ORANGE if pct >= _CONTEXT_WARN else _GREY
    return _col(colour, f"{cells} {round(pct):>3}%", use_colour=use_colour)


def _pr_word(row: AgentRow) -> tuple[str, str]:
    """The `ci` column: CI state while the PR is open — `conflict` instead when it conflicts with
    its base, since its CI says nothing until it is rebased — else what happened to the PR."""
    if row.pr_state in ("MERGED", "CLOSED"):
        return row.pr_state.lower(), _DIM
    if row.conflict:
        return "conflict", _RED
    return {"fail": ("fail", _RED), "running": ("running", _YELLOW),
            "pass": ("pass", _GOOD)}.get(row.ci or "", ("", _GREY))


#: Outcome order in the detail view's count line: what still needs work first.
_DETAIL_OUTCOMES = ("unresolved", *(o for o in OUTCOME_DISPLAY_ORDER if o in OUTCOME_VOCABULARY))


def _agent_detail(row: AgentRow, width: int, *, use_colour: bool) -> list[str]:
    """The → view under one session: Claude Code's recap of it (when one is current) with its
    age — a busy session may have moved on since — then outcome
    counts, then each finding as the recital console's findings pane draws it
    (`_render_finding_block`: head line + description capped at `_FINDING_DESC_LINES`), its
    outcome in front and the agent's reason under it."""
    pad = " " * 6
    lines = []
    if row.recap:
        ts, text = row.recap
        recap = _wrap_desc(text, width=width - len(pad), indent=" " * 16,
                           first_prefix=_col(_DIM, f"recap {_fmt_ago(ts) + ' ago':<10}", use_colour=use_colour))
        lines.extend(pad + line for line in recap.splitlines())
    if not row.branch:
        return lines
    if not row.findings:
        return [*lines, _col(_DIM, pad + "no recital findings", use_colour=use_colour)]
    words = {**_OUTCOME_SHORT, "unresolved": "open"}
    counts = {o: sum(out == o for _, out, _ in row.findings) for o in _DETAIL_OUTCOMES}
    lines.extend(_pack(pad, [_col(_OUTCOME_COLOUR.get(o, _GREY) if n else _DIM, f"{n} {words[o]}",
                                  use_colour=use_colour) for o, n in counts.items()],
                       width, use_colour=use_colour))
    gutter = pad + " " * 10      # under the outcome word
    for finding, outcome, res in row.findings:
        block = _render_finding_block(finding, width=width - len(gutter), use_colour=use_colour,
                                      desc_line_cap=_FINDING_DESC_LINES, context=False)
        word = _col(_OUTCOME_COLOUR.get(outcome, _GREY), f"{words.get(outcome, outcome):<10}",
                    use_colour=use_colour)
        lines.append(pad + word + block[0])
        lines.extend(gutter + line for line in block[1:])
        reason = ((res or {}).get("payload") or {}).get("reason")
        if reason:
            why = _wrap_desc(" ".join(reason.split()), width=width - len(gutter) - 2,
                             indent=" " * (_DESC_INDENT + 2),
                             first_prefix=" " * _DESC_INDENT + _col(_DIM, "why ", use_colour=use_colour))
            lines.extend(gutter + line for line in why.splitlines()[:_FINDING_DESC_LINES])
    return lines


def agents_block(state: "DashboardState", width: int, *, use_colour: bool,
                 keys: bool = False) -> list[str]:
    """`── agents ──` header, a column-title row and one row per session; [] when there is no pane.

    `keys`: ← / → open and close this pane's detail view (`pixi run agents`), so the header says so;
    in `recital-console` the arrows belong to the findings pane.

    `ctx` = how full the session's context is (`context_bar`); `recitals` = `pixi run recital` runs
    on the session's branch; `open` = their findings with no outcome tag yet."""
    if state.agents is None:
        return []
    # Name, status, context, the counts, PR and CI take 63 columns; worktree and branch share the
    # rest, each no wider than its longest value (or its title), so 80 columns still fit.
    share = max(8, (width - 63) // 2)
    cols = (min(share, max([8, *(len(r.worktree or "—") for r in state.agents)])),
            min(share, max([6, *(len(r.branch or "—") for r in state.agents)])))
    rows = []
    for r in state.agents:
        rows.append(_clip(_agent_line(r, cols=cols, use_colour=use_colour), width))
        if state.agents_expanded:
            rows.extend(_agent_detail(r, width, use_colour=use_colour))
    if rows:
        title = (f"    {'agent':<12} {'state':<6} {'ctx':<8} {_fit('worktree', cols[0])} {_fit('branch', cols[1])}"
                 f" {'recitals':>8} {'open':>4}  {'pr':<6} ci")
        rows.insert(0, _clip(_col(_DIM, title, use_colour=use_colour), width))
    if state.agents_note:
        rows.append(_col(_DIM, f"  {state.agents_note}", use_colour=use_colour))
    if state.parked:
        rows.append(_clip(_col(_DIM, f"  {len(state.parked)} parked", use_colour=use_colour), width))
    for line in state.needs_you:
        rows.append(_clip(_col(_YELLOW, f"  needs you {line}", use_colour=use_colour), width))
    for line in state.not_started:
        rows.append(_clip(_col(_YELLOW, f"  not started {line}", use_colour=use_colour), width))
    for line in state.stalled:
        rows.append(_clip(_col(_YELLOW, f"  stalled {line}", use_colour=use_colour), width))
    if any(park.REFUSED_WHY in line for line in (*state.not_started, *state.stalled)):   # not clipped: see it
        rows.append(_col(_YELLOW, f"  restart it: {park.RESTART_SERVICE}", use_colour=use_colour))
    hint = ("" if not (keys and state.agents) else
            " · ← counts only" if state.agents_expanded else " · → recaps + findings")
    if any(r.judge for r in state.agents or ()):
        hint += f" · {JUDGE_MARK} judge-review"
    if any(r.auto for r in state.agents or ()):
        hint += f" · {AUTO_MARK} judge-review --auto"
    if any(r.bg for r in state.agents or ()):
        hint += f" · {BG_MARK} background, no window"
    return [_hr("agents" + hint, width, use_colour=use_colour), *rows, ""]


def _hr(label: str, width: int, *, use_colour: bool) -> str:
    """`── label ─────────` divider — same look as task_console.jl's `── activity ──`."""
    dash_count = max(0, width - len(label) - 4)
    return _col(_DIM, _clip(f"── {label} " + "─" * dash_count, width), use_colour=use_colour)


def _finding_head_line(event: dict, *, use_colour: bool, with_context: bool = True) -> str:
    """Head-line rendering of a `_finding` event — no description, for the activity pane.

    Extracted because both the activity pane (head only) and the findings pane (head + desc)
    render it, and keeping the ordering/spacing in one place stops the two panes from
    drifting apart visually. `with_context=False` drops the trailing branch/commit anchor —
    the findings pane gives it its own row, since `file:line` + a branch name overran the
    terminal width and the head line wrapped mid-word.
    """
    label, colour = _mechanism_of(event.get("event", ""))
    payload = event.get("payload", {}) or {}
    marker_col = _MARKER_COLOUR.get(_marker_of(payload), _YELLOW)
    ctx = _fmt_context(event) if with_context else ""
    ctx_str = "  " + _col(_DIM, ctx, use_colour=use_colour) if ctx else ""
    return (f"{_col(_GREY, _fmt_hms(event.get('ts', '')), use_colour=use_colour)} "
            f"{_col(colour, label, use_colour=use_colour)} "
            f"{_col(_BOLD, 'FIND'.ljust(_VERB_WIDTH), use_colour=use_colour)} "
            f"{_col(marker_col, _marker_text(payload), use_colour=use_colour)}  "
            f"{_where_of(payload)}"
            f"{ctx_str}")


def _finding_badge(row: AgentRow, *, use_colour: bool) -> str:
    """The session's badge and its name without the `cecelia-` every window shares (`● 99`): the
    colours run out past 7 live sessions, so the name is what tells two apart."""
    name = row.name.removeprefix("cecelia-")
    return (session_badge(row.session_id, slot=row.badge, use_colour=use_colour) + " "
            + _col(_BOLD, name, use_colour=use_colour))


def _finding_badges(agents: _t.Iterable[AgentRow], findings: _t.Sequence[dict], *,
                    use_colour: bool) -> list[str]:
    """Per finding, the badge of the live session that raised it ("" when none is live), so it
    reads back to its row in the agents pane. The row's `session` names it, and outlives the
    session moving to another branch; rows logged as `unknown` (no `CLAUDE_CODE_SESSION_ID`)
    fall back to whichever live session is on the row's branch."""
    agents = [r for r in agents if r.session_id]
    by_session = {r.session_id: _finding_badge(r, use_colour=use_colour) for r in agents}
    by_branch = {r.branch: _finding_badge(r, use_colour=use_colour) for r in agents if r.branch}
    return [by_session.get(f.get("session") or "", "") if f.get("session") not in (None, "", "unknown")
            else by_branch.get(f.get("branch") or "", "") for f in findings]


def _render_finding_block(event: dict, *, width: int, use_colour: bool,
                          desc_line_cap: int, context: bool = True, badge: str = "") -> list[str]:
    """One finding for the findings pane — head + wrapped description, description capped.

    `desc_line_cap` bounds how many wrapped lines a single description contributes; anything
    beyond that is elided with `…`. Without a per-finding cap one long description eats the
    whole pane and pushes the counters off-screen — the failure this whole refactor exists
    to fix. The branch/commit anchor sits on its own row under the head, aligned with the
    description text — it doesn't count against `desc_line_cap`. `context=False` drops that
    anchor row — the agents pane lists findings under their session's row, which names the branch.
    `badge` leads the anchor row: which live session is on that branch (`_finding_badge`).
    """
    # Head and ref rows clip to the width like activity rows; only the description wraps.
    out = [_clip(_finding_head_line(event, use_colour=use_colour, with_context=False), width)]
    indent = " " * _DESC_INDENT
    ctx = _fmt_context(event) if context else ""
    if ctx:
        out.append(_clip(indent + (badge + " " if badge else "  ") + _col(_DIM, ctx, use_colour=use_colour),
                         width))
    desc = ((event.get("payload") or {}).get("desc") or "").strip()
    if not desc or desc_line_cap <= 0:
        return out
    first = indent + _col(_DIM, "↳ ", use_colour=use_colour)
    wrapped = _wrap_desc(" ".join(desc.split()), width=width - 2,
                         indent=indent + "  ", first_prefix=first).splitlines()
    if len(wrapped) > desc_line_cap:
        wrapped = wrapped[:desc_line_cap - 1] + [indent + "  " + _col(_DIM, "…", use_colour=use_colour)]
    out.extend(wrapped)
    return out


def counter_lines(state: DashboardState, width: int, *, use_colour: bool) -> list[str]:
    """`N runs · N findings · N resolved` over the seeded window."""
    total_runs = sum(state.tally.runs.values())
    total_errored = sum(state.tally.errored_runs.values())
    # Advisory findings are counted apart: most in the log predate their required tag, so together
    # the header would read as a backlog of untagged findings.
    advisory = sum(n for v in state.tally.findings.values()
                   for m, n in v.items() if m in _ADVISORY)
    total_findings = sum(sum(v.values()) for v in state.tally.findings.values()) - advisory
    confirmed = sum(v.get("confirmed", 0) for v in state.tally.findings.values())
    total_resolved = sum(sum(v.values()) for v in state.tally.resolved.values())
    advisory_answered = sum(sum(v.values()) for v in state.tally.advisory_resolved.values())
    # Totals only, three segments max — the per-marker / per-outcome breakdown lives in the
    # by-mechanism rows, and spelling it out here ran the line off-screen as outcomes piled
    # up. Run count is plain (the rows below colour it by mechanism); only `errored` is red.
    header_parts: list[str] = []
    if total_runs:
        run_txt = f"{total_runs} run{'' if total_runs == 1 else 's'}"
        if total_errored:
            run_txt += _col(_RED, f" ({total_errored} errored)", use_colour=use_colour)
        header_parts.append(run_txt)
    if total_findings or advisory:
        txt = f"{total_findings} finding{'' if total_findings == 1 else 's'}"
        header_parts.append(_col(_ORANGE if confirmed else _YELLOW,
                                 txt + (f" + {advisory} advisory" if advisory else "")
                                 + (f" ({advisory_answered} answered)" if advisory_answered else ""),
                                 use_colour=use_colour))
    if total_resolved:
        header_parts.append(_col(_GOOD, f"{total_resolved} resolved", use_colour=use_colour))
    return (_pack("", header_parts, width, use_colour=use_colour) if header_parts else
            [_col(_DIM, "no events yet", use_colour=use_colour)])


def mechanism_lines(state: DashboardState, width: int, *, use_colour: bool) -> list[str]:
    """One row per mechanism that flagged or skipped something, then one for those that only ran."""
    seen_mechs = sorted(set(state.tally.runs) | set(state.tally.skipped) | set(state.tally.findings)
                        | set(state.tally.resolved), key=_mech_rank)
    # A mechanism that only ran — nothing skipped, errored or flagged — says one number;
    # those share a row (`invt 99 · mlnt 99 · …`) instead of a row each.
    quiet = [m for m in seen_mechs if _is_quiet(state.tally, m)]
    out = [line for mech in seen_mechs if mech not in quiet
           for line in _tally_lines(state.tally, mech, width, use_colour=use_colour)]
    return out + (_quiet_lines(state.tally, quiet, width, use_colour=use_colour) if quiet else [])


def findings_pane(state: DashboardState, width: int, height: int, *, use_colour: bool) -> list[str]:
    """The `── recent findings ──` header and `height` rows of findings, scrolled by
    `state.findings_offset`; descriptions unfold as far as the height allows."""
    newest = list(reversed(state.findings))  # newest first — a fresh flag lands on top
    badges = _finding_badges(state.agents or (), newest, use_colour=use_colour)

    def _blocks(cap: int) -> list[list[str]]:
        return [_render_finding_block(f, width=width, use_colour=use_colour, desc_line_cap=cap,
                                      badge=b) for f, b in zip(newest, badges)]

    # Uncap descriptions one line at a time while every held finding still fits, so a
    # tall terminal shows full text instead of `…`; stop once nothing more unfolds.
    cap, blocks = _FINDING_DESC_LINES, _blocks(_FINDING_DESC_LINES)
    while True:
        wider = _blocks(cap + 1)
        if wider == blocks or sum(map(len, wider)) > height:
            break
        cap, blocks = cap + 1, wider
    full = _blocks(10 ** 6)
    cut = full != blocks   # the collapsed view, `blocks`, hides some text
    if state.findings_expanded:
        blocks = full
    findings_block, state.findings_offset, state.findings_page = scroll_window(
        [row for block in blocks for row in block], height, state.findings_offset,
        use_colour=use_colour)
    # the hint only when the key changes something: a cut description, or the expanded view
    hint = "" if not cut else " · ← cut text" if state.findings_expanded else " · → full text"
    return [_hr("recent findings" + hint, width, use_colour=use_colour), *findings_block]


def activity_lines(state: DashboardState, width: int, n: int, *, use_colour: bool) -> list[str]:
    """The newest `n` events, one row each."""
    out: list[str] = []
    for e in reversed(state.events):
        if len(out) >= n:
            break
        if _is_finding(e.get("event", "")):
            row = _finding_head_line(e, use_colour=use_colour)
        else:
            rendered = format_event(e, use_colour=use_colour, width=width - 2)
            if not rendered:
                continue  # dropped meta event; don't count toward the cap
            # First line only — a finding block's second line is already covered
            # by the findings pane above.
            row = rendered.splitlines()[0]
        out.append(_clip(row, width))
    if not state.events:
        out.append(_col(_DIM, "  waiting for events…", use_colour=use_colour))
    return out


def render_dashboard(state: DashboardState, log_path: pathlib.Path, *,
                     width: int, height: int = 40, use_colour: bool = True,
                     judge_warning: str | None = None, agents_only: bool = False) -> str:
    """Build the full-screen dashboard as one string, sized to fit `height` rows.

    `agents_only` (`pixi run agents`) renders the title and the agents pane and nothing else.

    Layout (mirrors `task_console.jl::render()`):
      - Title line: name · log path · current local time
      - Header counters: total runs · total findings by marker · total resolved by outcome
      - `judge_warning`, when given: last night did no work, or a coherence count jumped (`judge_staleness`)
      - `── by mechanism ──` block: one row per mechanism that flagged or skipped something
        (wrapping when it outgrows the width), then one shared row for those that only ran
      - `── recent findings ──` pane: newest N findings with capped descriptions, scrolled by
        PgUp/PgDn (`state.findings_offset`) when they outgrow it
      - `── activity ──` pane: newest M event lines

    Height budgeting — the same problem the task console solves: fixed chrome (title + counter
    line + section headers + blanks) is subtracted first. The activity pane gets a fixed
    `_ACTIVITY_ROWS` (a third of the remainder on a short terminal); the findings pane — the
    "what was flagged" the cockpit exists for — takes every other row, unfolding descriptions
    as height allows; what still doesn't fit scrolls. On a tiny terminal the activity pane
    collapses to zero and the findings pane keeps what fits; below that only the counters remain.
    """
    # Local time — matches per-event rows (`_fmt_hms`), so the reader compares like-for-like.
    now = _dt.datetime.now().strftime("%Y-%m-%d %H:%M:%S")

    # ── Chrome (unbudgeted — a terminal that can't fit the counters isn't usable anyway) ──
    title = _col(_BOLD, "Cecelia agents" if agents_only else "Cecelia recital console",
                 use_colour=use_colour)
    # The agents view reads three sources (sessions, git, the log), so naming one path misleads.
    path_str = "" if agents_only else _col(_DIM, str(log_path), use_colour=use_colour) + "   "
    time_str = _col(_GREY, now, use_colour=use_colour)
    chrome: list[str] = [_clip(f"{title}  {path_str}{time_str}", width)]
    if agents_only:
        chrome += [_auto_run_row(x, width, use_colour=use_colour) for x in (state.auto_run, state.ledger) if x]
    if agents_only:
        pane, state.agents_offset, state.agents_page = scroll_window(
            agents_block(state, width, use_colour=use_colour, keys=True), height - len(chrome) - 1,
            state.agents_offset, use_colour=use_colour)
        return "\n".join(chrome + [""] + pane)

    chrome.extend(counter_lines(state, width, use_colour=use_colour))
    if judge_warning:
        chrome.append(_clip(_col(_YELLOW, judge_warning, use_colour=use_colour), width))
    chrome += [_auto_run_row(x, width, use_colour=use_colour) for x in (state.auto_run, state.ledger) if x]
    chrome.append("")
    chrome.extend(agents_block(state, width, use_colour=use_colour))

    # By-mechanism block (compact — still counts as chrome so it
    # doesn't compete with the findings pane for the row budget).
    if mechanisms := mechanism_lines(state, width, use_colour=use_colour):
        chrome += [_hr("by mechanism", width, use_colour=use_colour), *mechanisms, ""]

    # ── Budgeted panes ────────────────────────────────────────────────────────────────────
    # `budget` = rows left after chrome and the two pane headers.
    have_findings = bool(state.findings)
    header_rows = (1 if have_findings else 0) + 1  # findings header + activity header
    budget = max(0, height - len(chrome) - header_rows)
    # Activity is fixed at `_ACTIVITY_ROWS`, shrinking to a third on a short terminal so the
    # findings pane keeps priority; findings take everything else.
    activity_budget = min(_ACTIVITY_ROWS, budget // 3 if have_findings else budget)

    findings_block: list[str] = []
    if have_findings and budget > activity_budget:
        findings_budget = budget - activity_budget
        findings_block = findings_pane(state, width, findings_budget, use_colour=use_colour)

    activity_block: list[str] = [_hr("activity", width, use_colour=use_colour)]
    if activity_budget <= 0:
        activity_block = []  # terminal too small for both panes; drop activity entirely
    else:
        activity_block += activity_lines(state, width, activity_budget, use_colour=use_colour)

    return "\n".join(chrome + findings_block + activity_block)


def _wrap_desc(desc: str, *, width: int, indent: str, first_prefix: str) -> str:
    """Wrap a description with a hanging indent so it reads as one paragraph, not raw reflow.

    The terminal's own wrap breaks mid-word and re-continues at column 0, which reads as a
    new event — the whole reason the raw `tail | jq` view was hard to skim. `textwrap` gives
    us a proper hanging indent (`indent` on every line after the first).
    """
    desc = " ".join(desc.split())  # collapse internal whitespace incl. newlines
    return textwrap.fill(
        desc, width=width,
        initial_indent=first_prefix,
        subsequent_indent=indent,
        break_long_words=False,
        break_on_hyphens=False,
    )


#: Mechanical (non-reviewer) recital checks → (payload key counting what was checked, its word
#: on the console row). `citation_currency_run` is the retired check — kept so old rows render.
_MECHANICAL_RUN_COUNT: dict[str, tuple[str, str]] = {
    "inventory_coverage_run": ("new_shared_files", "new"),
    "maintainability_lint_run": ("files_checked", "checked"),
    "changelog_check_run": ("defaults_changed", "default(s) changed"),
    "licence_check_run": ("packages_checked", "package(s) checked"),
    "methods_audit_check_run": ("audits_checked", "audit(s) checked"),
    "test_value_run": ("findings", "finding(s)"),
    "citation_currency_run": ("staged_files_checked", "staged"),
}


def format_event(event: dict, *, use_colour: bool = True,
                 width: int = _DEFAULT_WIDTH) -> str | None:
    """Render one event row as a printable console line, or return None to skip.

    Return contract — None means "don't print this row". Rows carrying no reviewer signal
    (`plan_logged`/`prompt_logged`, quiet mechanical-check runs) are dropped rather than
    padded with placeholder text, on the same principle that motivates the console over
    `tail | jq`: less noise, not more.
    """
    name = event.get("event", "")
    label, colour = _mechanism_of(name)
    ts = _col(_GREY, _fmt_hms(event.get("ts", "")), use_colour=use_colour)
    tag = _col(colour, label, use_colour=use_colour)
    payload = event.get("payload", {}) or {}
    context = _fmt_context(event)
    ctx_str = "  " + _col(_DIM, context, use_colour=use_colour) if context else ""

    def _verb(v: str) -> str:
        return _col(_BOLD, v.ljust(_VERB_WIDTH), use_colour=use_colour)

    if _is_finding(name):
        marker_col = _MARKER_COLOUR.get(_marker_of(payload), _YELLOW)
        marker_str = _col(marker_col, f"[{_marker_text(payload)}]", use_colour=use_colour)
        slug = payload.get("slug", "")
        slug_str = _col(_DIM, slug, use_colour=use_colour) if slug else ""
        head = f"{ts} {tag} {_verb('FIND')} {marker_str}  {_where_of(payload)}  {slug_str}{ctx_str}"
        desc = (payload.get("desc") or "").strip()
        if not desc:
            return head
        indent = " " * _DESC_INDENT
        first = indent + _col(_DIM, "↳ ", use_colour=use_colour)
        # Colour codes don't count against textwrap's width — measure with plain first-indent.
        wrapped = _wrap_desc(desc, width=width, indent=indent + "  ", first_prefix=first)
        return f"{head}\n{wrapped}"

    if name.endswith("_finding_resolved"):
        outcome = payload.get("outcome", "?")
        outcome_col = _OUTCOME_COLOUR.get(outcome, _GREY)
        outcome_str = _col(outcome_col, outcome, use_colour=use_colour)
        slug = payload.get("slug", "")
        slug_str = _col(_DIM, slug, use_colour=use_colour) if slug else ""
        return f"{ts} {tag} {_verb('RSLV')} {outcome_str}  {slug_str}{ctx_str}"

    if name.endswith("_run"):
        duration = payload.get("duration_s")
        dur_str = _fmt_duration(duration) if isinstance(duration, (int, float)) else "?"
        # Errored reviewer runs (timeout / non-zero exit / `verdict:"error"`) render as
        # `ERR` in red so the reader can tell a failed spawn from a genuine slow review.
        # See `is_errored_run` for the shared definition — the header tally uses the same.
        errored = is_errored_run(payload)
        run_verb = _col(_RED, "ERR ", use_colour=use_colour) if errored \
            else _verb("RUN")
        if name in _MECHANICAL_RUN_COUNT:
            # Signal-only extras — a quiet mechanical-check run (0 warnings, 0 files checked)
            # has nothing for a reader to act on, so drop the whole row. Same principle for
            # empty convention / fanout runs: the `_finding` rows carry the signal, `_run`
            # says only "the reviewer ran" and matters chiefly when there are counts to
            # eyeball. Errored runs render regardless — an ERR row IS the signal.
            count_key, count_word = _MECHANICAL_RUN_COUNT[name]
            warnings = payload.get("warnings_emitted", 0) or 0
            checked = payload.get(count_key, 0) or 0
            if warnings == 0 and checked == 0 and not errored:
                return None
            extras = []
            if warnings:
                extras.append(_col(_YELLOW, f"{warnings} warn", use_colour=use_colour))
            if checked:
                extras.append(f"{checked} {count_word}")
            extras_str = "  " + "  ".join(extras) if extras else ""
            return f"{ts} {tag} {run_verb} {dur_str}{extras_str}{ctx_str}"
        # A reviewer that didn't spawn: a path-gated skip is quiet, a reused review says so.
        valve = payload.get("escape_valve")
        if valve and not errored:
            return None if valve == "no_result_paths" else \
                f"{ts} {tag} {_verb('RUN')} {_col(_DIM, valve.replace('_', ' '), use_colour=use_colour)}{ctx_str}"
        # For fanout/convention runs the timing is the whole `_run` payload — findings render
        # separately. Suppress extras to keep the row narrow.
        return f"{ts} {tag} {run_verb} {dur_str}{ctx_str}"

    if name == "ratchet_hit":
        rid = payload.get("ratchet_id", "?")
        outcome = payload.get("outcome", "")
        outcome_str = "  " + _col(_OUTCOME_COLOUR.get(outcome, _GREY),
                                  outcome, use_colour=use_colour) if outcome else ""
        return f"{ts} {tag} {_verb('HIT')} {rid}{outcome_str}{ctx_str}"

    if name == "retrospective_miss":
        bug_class = payload.get("bug_class", "?")
        return f"{ts} {tag} {_verb('MISS')} {bug_class}{ctx_str}"

    # Silently drop meta rows (plan_logged/prompt_logged/attention_tick — they carry no per-run
    # signal a reviewer would flag). Unknown events fall through here too so a schema addition
    # doesn't crash an already-running console; they can be re-mapped explicitly when useful.
    return None


def _tail(events: _t.Sequence[dict], n: int, since: _dt.datetime | None) -> list[dict]:
    """Apply the initial-backlog filter — `--since` beats `--tail` when both are supplied.

    The typical run is `--tail 50` (last N events), but on a busy day the user wants "today"
    instead, and `--since today` should show ALL of today's rows even if that is more than
    50. Symmetric to `journalctl` conventions.
    """
    if since is not None:
        return [e for e in events if (_ts_dt(e.get("ts", "")) or since) >= since]
    if n <= 0:
        return list(events)
    return list(events)[-n:]


def _drain_new_events(log_path: pathlib.Path, offset: int) -> tuple[list[dict], int]:
    """One non-blocking pass: read new events since `offset`, return (events, new_offset).

    Handles the three invariants both the `follow_events` generator and the dashboard's
    tick loop need: rotation reset (file shrank → reseek to 0), partial-line JSON skip
    (a torn write at process kill isn't fatal), and the utf-8 encoding pin the CLAUDE.md
    Windows-compat rule requires. Returning `(events, offset)` lets a caller drive the
    tail on its own clock — the tick loop wants a synchronous drain per repaint, not the
    blocking generator.

    A missing file returns `([], offset)` unchanged, so a caller that hits a rare race
    against log rotation just retries next tick.
    """
    try:
        size = log_path.stat().st_size
    except FileNotFoundError:
        return [], offset
    if size < offset:
        offset = 0  # rotated or truncated — reread from the top
    if size <= offset:
        return [], offset
    events: list[dict] = []
    with log_path.open("r", encoding="utf-8") as fh:
        fh.seek(offset)
        for line in fh:
            line = line.strip()
            if not line:
                continue
            try:
                events.append(json.loads(line))
            except json.JSONDecodeError:
                continue
        offset = fh.tell()
    return events, offset


def follow_events(
    log_path: pathlib.Path,
    *,
    poll_interval: float = 0.5,
    start_offset: int | None = None,
    stop_after_one_pass: bool = False,
) -> _t.Iterator[dict]:
    """Yield new events as they land in `log_path`. Starts at `start_offset` bytes.

    `stop_after_one_pass` is the seam that lets tests drive the loop without a real clock —
    they set it True, and the generator returns after emitting the events already on disk.
    Production leaves it False, so the loop runs until the process is interrupted.

    Rotated / truncated file → the offset resets to 0, so the console keeps working across a
    log rotation. A malformed line (partial write at process kill) is skipped silently by
    `read_events`; the same generator handles the follow case, so the behaviour is identical
    to the batch reader — the failure that motivated this is a partial jsonl line wedging
    every downstream consumer at once. Both invariants live in `_drain_new_events`.
    """
    if not log_path.exists():
        # Wait for the file to appear — the log is created on first `append_event`, which may
        # not have happened yet on a fresh install.
        if stop_after_one_pass:
            return
        while not log_path.exists():
            time.sleep(poll_interval)

    offset = start_offset if start_offset is not None else log_path.stat().st_size
    while True:
        events, offset = _drain_new_events(log_path, offset)
        yield from events
        if stop_after_one_pass:
            return
        time.sleep(poll_interval)


def _build_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(
        prog="recital-console",
        description=(
            "Live view of the AI-assist effectiveness log — the recital-side twin of "
            "`pixi run console`. TTY: full-screen dashboard (counters + recent findings + "
            "activity pane). Non-TTY / --stream: append-only formatted event stream, one "
            "row per event. Auto-picks the right mode based on stdout."
        ),
    )
    p.add_argument("--tail", type=int, default=50, metavar="N",
                   help="Seed the state from the last N events on startup (default: 50; "
                        "0 = whole history). Both modes use it.")
    p.add_argument("--since", metavar="SPEC",
                   help="Seed the state from events at or after this time (1h, 30m, 2d, "
                        "today, or an ISO timestamp). Overrides --tail for the backlog.")
    p.add_argument("--no-follow", action="store_true",
                   help="Print the seed state and exit; don't wait for new events. In TTY "
                        "mode this renders the dashboard once and exits.")
    p.add_argument("--stream", action="store_true",
                   help="Force append-only stream mode (no dashboard, no ANSI). Auto-enabled "
                        "when stdout isn't a TTY, so `... | tee out.log` works out of the box.")
    p.add_argument("--log-path", type=pathlib.Path,
                   help="Override the log path (default: $CECELIA_EFFECTIVENESS_LOG or "
                        "~/.cecelia-effectiveness/events.jsonl).")
    p.add_argument("--agents", action="store_true",
                   help="Show only the agents pane: one row per live Claude Code session "
                        "(`pixi run agents`).")
    p.add_argument("--work", action="store_true",
                   help="Print the work list once and exit: what waits for you, is stuck, or runs. "
                        "On a terminal it is the console's screen.")
    p.add_argument("--width", type=int, default=0, metavar="COLS",
                   help="Wrap descriptions at COLS (default: terminal width, min 60).")
    return p


def _terminal_size(default: tuple[int, int] = (_DEFAULT_WIDTH, 40)) -> tuple[int, int]:
    """Return `(cols, rows)`. Never wider than the terminal — a frame drawn wider than a narrow
    pane wraps every long row back to column 0; the floors only keep the arithmetic sane."""
    try:
        size = shutil.get_terminal_size(default)
        return (max(20, size.columns), max(15, size.lines))
    except (ValueError, OSError):
        return default


def _terminal_width(default: int = _DEFAULT_WIDTH) -> int:
    return _terminal_size((default, 40))[0]


def _run_stream_mode(seed_events: _t.Iterable[dict], log_path: pathlib.Path,
                     *, out: _t.TextIO, use_colour: bool, follow: bool, width: int) -> int:
    """Append-only formatted event stream. What `... | tee out.log` produces.

    A followed stream can run for days, so the judge warning is re-checked on every event and a
    change is appended as a new line — a new one, or `judge warning cleared` once it no longer
    holds. The stream can't take back a printed line; it can only say what changed.
    """
    judge = JudgeWarning((log_path or default_log_path()).parent)
    judge_warning = judge.get()
    if judge_warning:
        print(_col(_YELLOW, judge_warning, use_colour=use_colour), file=out, flush=True)
    for line in filter(None, (auto_run_line(), ledger_line())):
        print(_auto_run_row(line, width, use_colour=use_colour), file=out, flush=True)
    for event in seed_events:
        line = format_event(event, use_colour=use_colour, width=width)
        if line is not None:
            print(line, file=out, flush=True)
    if not follow:
        return 0
    try:
        start = log_path.stat().st_size if log_path.exists() else 0
        for event in follow_events(log_path, start_offset=start):
            now = judge.get()
            if now != judge_warning:
                judge_warning = now
                print(_col(_YELLOW, now, use_colour=use_colour) if now
                      else _col(_BLUISH_GREEN, JUDGE_CLEARED_LINE, use_colour=use_colour),
                      file=out, flush=True)
            line = format_event(event, use_colour=use_colour, width=width)
            if line is not None:
                print(line, file=out, flush=True)
    except KeyboardInterrupt:
        pass
    return 0


def _run_dashboard_mode(seed_events: _t.Iterable[dict], log_path: pathlib.Path,
                        *, out: _t.TextIO, follow: bool, key_fd: int | None = None,
                        agents_only: bool = False,
                        advisory_slugs: _t.Iterable[str] = ()) -> int:
    """Full-screen dashboard — poll + repaint on every _REFRESH_TICK, plus SIGWINCH.

    The refresh tick exists to keep the title line's `HH:MM:SS` clock alive when nothing
    lands AND to pick up terminal resizes (each `_paint()` re-reads `_terminal_size()`).
    The earlier implementation blocked on the follow generator, which yields nothing on
    an idle log — so a resize sat un-noticed until the next event. Same repaint model as
    `api/task_console.jl` now: the 2s snapshot loop repaints unconditionally, WS events
    trigger throttled repaints on top. Here the tick is 0.5s and events are polled from
    the log file on the same tick.

    SIGWINCH (Unix only) sets a flag that the tick loop clears with an immediate repaint,
    so a resize is snappy rather than waiting up to _REFRESH_TICK. Windows / non-main
    thread falls back to tick-latency, which is imperceptible in practice.

    `key_fd` (the terminal, POSIX) is read in cbreak mode during the sleep; each key repaints at
    once. Following, it runs on the alternate screen, where the terminal turns the wheel into ↑/↓.

    With keys the screen is the work list (`work_view.WorkView`), whose panes show the findings, runs
    and activity; `render_dashboard` is what is drawn without keys (`--no-follow`, Windows).
    Opening a conversation hands the terminal over (`_on_normal_screen`) and takes it back when that ends.
    """
    state = DashboardState(advisory_slugs=advisory_slugs)
    for event in seed_events:
        state.add(event)
    # re-read when a night or coherence file lands: a console left open for days must drop an old line
    judge = JudgeWarning((log_path or default_log_path()).parent)
    judge_warning = judge.get()
    # A one-shot frame waits for the PR list; a live one fetches it in the background (~3 s).
    pr_cache = PrCache() if follow else None
    refresh_agents(state, log_path, pr_cache.get() if pr_cache else recent_prs() or ())
    agents_at = time.monotonic()

    last_frame = [""]
    view: WorkView | None = None   # the work list, once the keys that drive it are known to work

    def _paint() -> None:
        width, height = _terminal_size()
        # The `-1` on height reserves one row for the trailing newline — otherwise the last
        # row of the dashboard sits under the terminal's own bottom line and the topmost row
        # is scrolled off. `\033[?25l` hides the cursor so it doesn't jitter mid-paint;
        # restored on exit.
        frame = (view.render(width, height - 1, judge_warning=judge_warning) if view is not None else
                 render_dashboard(state, log_path, width=width, height=height - 1,
                                  use_colour=True, judge_warning=judge_warning,
                                  agents_only=agents_only)) + "\n"
        if follow:
            # Live, on the alternate screen: overwrite in place (`overwrite_frame`), and skip
            # a tick whose frame is unchanged — the clock moves once a second, the tick is 0.5 s.
            if frame == last_frame[0]:
                return
            last_frame[0] = frame
            out.write("\033[?25l" + overwrite_frame(frame))
        else:
            # One frame on the normal screen: clear the viewport AND the scrollback
            # (`\033[3J`) so Shift-PgUp shows no earlier output above it.
            out.write("\033[?25l\033[2J\033[3J\033[H" + frame)
        out.flush()

    if not follow:
        # Leave the last frame on the normal screen; still restore cursor.
        _paint()
        out.write("\033[?25h")
        out.flush()
        return 0
    out.write(ENTER_ALT_SCREEN)

    # SIGWINCH handler — sets a flag, doesn't paint from the signal (a paint mid-signal
    # can interleave with the tick's paint, corrupting the frame). The tick loop notices
    # the flag on its next iteration and repaints immediately.
    resize_pending = [False]
    _signal_mod = None
    _prev_winch = None
    try:
        import signal as _signal_mod  # Windows lacks SIGWINCH (AttributeError below)
        _prev_winch = _signal_mod.signal(
            _signal_mod.SIGWINCH, lambda *_: resize_pending.__setitem__(0, True)
        )
    except (AttributeError, ValueError):
        # AttributeError → Windows (no SIGWINCH). ValueError → not the main thread.
        # In both cases we fall back to tick-latency resize response.
        _signal_mod = None

    saved_tty, tty_fd = None, key_fd
    if key_fd is not None:
        try:
            import termios
            import tty
            saved_tty = termios.tcgetattr(key_fd)
            tty.setcbreak(key_fd)   # keys without Enter or echo; Ctrl-C still interrupts
        except (ImportError, OSError):   # Windows (no termios), or not a terminal after all
            key_fd = None
    if key_fd is not None and not agents_only:
        from .work_view import WorkView   # here: it draws with this module's helpers
        view = WorkView(state=state)
    _paint()

    def _on_normal_screen(call: _t.Callable[[], None]) -> None:
        """Run `call` with the terminal as the shell had it, then take the screen back."""
        termios.tcsetattr(tty_fd, termios.TCSADRAIN, saved_tty)
        out.write("\033[?25h" + LEAVE_ALT_SCREEN)
        out.flush()
        try:
            call()
        except KeyboardInterrupt:   # Ctrl-C there ends that, not the console
            pass
        finally:
            tty.setcbreak(tty_fd)
            out.write(ENTER_ALT_SCREEN)
            last_frame[0] = ""

    offset = log_path.stat().st_size if log_path.exists() else 0
    try:
        while True:
            # Drain any new events from the log without blocking, then repaint. Reuses
            # `_drain_new_events` — same rotation-reset + partial-line + utf-8 invariants
            # `follow_events` runs on, so the two consumers can't drift.
            events, offset = _drain_new_events(log_path, offset)
            for event in events:
                state.add(event)
            if time.monotonic() - agents_at >= _AGENTS_REFRESH:
                refresh_agents(state, log_path, pr_cache.get())
                judge_warning = judge.get()
                agents_at = time.monotonic()
            if resize_pending[0]:
                last_frame[0] = ""   # the terminal may have reflowed the old frame: paint anyway
            _paint()
            resize_pending[0] = False
            # Sleep in small slices so SIGWINCH can shorten the wait — a signal interrupts
            # `time.sleep` on most Unixes but not all (glibc pre-2.24 didn't), and we want
            # the resize response to be snappy either way.
            slept = 0.0
            slice_ = 0.05
            while slept < _REFRESH_TICK and not resize_pending[0]:
                slept += slice_
                if key_fd is None:
                    time.sleep(slice_)
                    continue
                try:
                    key = poll_key(key_fd, slice_)
                except EOFError:   # the terminal is gone; keep painting, stop reading
                    key_fd = None
                    continue
                if agents_only:   # the keys drive the agents pane: there is no findings pane
                    if scroll_step(key, state.agents_page):
                        state.agents_offset += scroll_step(key, state.agents_page)
                        break
                    if key in (LEFT, RIGHT):
                        state.agents_expanded, state.agents_offset = key == RIGHT, 0
                        break
                    continue
                if key and view is not None:
                    call = view.press(key)
                    if call is not None:
                        _on_normal_screen(call)
                    break
    except KeyboardInterrupt:
        pass
    finally:
        if saved_tty is not None:
            termios.tcsetattr(tty_fd, termios.TCSADRAIN, saved_tty)
        if _signal_mod is not None and _prev_winch is not None:
            try:
                _signal_mod.signal(_signal_mod.SIGWINCH, _prev_winch)
            except (AttributeError, ValueError):
                pass
        # Restore the cursor and the shell's screen no matter how we exit — leaving it hidden
        # across a `pixi run` is the worst debug session I never want to repeat.
        out.write("\033[?25h" + LEAVE_ALT_SCREEN)
        out.flush()
    return 0


def main(argv: _t.Sequence[str] | None = None,
         *, stdout: _t.TextIO | None = None,
         is_tty: bool | None = None) -> int:
    """Entry point. `stdout`/`is_tty` are test seams — production uses `sys.stdout`.

    Return code convention: 0 on clean exit (Ctrl-C or end of --no-follow); non-zero only on
    a bad CLI arg (argparse handles the exit itself).
    """
    args = _build_parser().parse_args(argv)
    out = stdout if stdout is not None else sys.stdout
    tty = is_tty if is_tty is not None else out.isatty()

    log_path = args.log_path or default_log_path()
    since = _parse_since(args.since) if args.since else None
    width = args.width if args.width > 0 else _terminal_width()

    events = list(read_events(log_path))
    seed = _tail(events, args.tail, since)

    if args.work:
        from .work_view import snapshot
        print(snapshot(width), file=out)
        return 0
    if args.agents and (args.stream or not tty):
        # Piped: one plain snapshot of the pane — a session list has no event stream to follow.
        state = DashboardState()
        refresh_agents(state, log_path, recent_prs() or ())
        print("\n".join(agents_block(state, width, use_colour=False)).rstrip(), file=out)
        return 0
    if args.stream or not tty:
        # Pipe-friendly append-only view. Colour is off by default when piped (a `| tee`
        # target should be plain), on when explicitly connected to a TTY-but-forced-stream.
        return _run_stream_mode(seed, log_path, out=out,
                                use_colour=tty and not args.stream,
                                follow=not args.no_follow, width=width)

    keys = stdout is None and not args.no_follow and sys.stdin.isatty()
    return _run_dashboard_mode(seed, log_path, out=out, follow=not args.no_follow,
                               key_fd=sys.stdin.fileno() if keys else None,
                               agents_only=args.agents, advisory_slugs=advisory_slugs(events))


if __name__ == "__main__":
    raise SystemExit(main())
