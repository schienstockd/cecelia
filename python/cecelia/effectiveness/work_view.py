"""The work list on screen: drawing, the selected row, and what each key does.

One screen: the rows, and under them a pane about the selected row, or (`f`, `l`) all recent findings,
or the runs and the activity. `console.py` owns the terminal. It paints `WorkView.render` and passes keys
to `WorkView.press`, which returns a call to make on the normal screen (open a conversation, ask for a
hold's reason) or None. What live sessions and the log say comes from the console's `DashboardState`.
"""
from __future__ import annotations

import datetime as _dt
import pathlib
import re
import shutil
import subprocess
import threading
import typing as _t

from . import close_done, open_sessions, park, stranded, work
from .agents import AgentRow, PrCache, session_badge
from .claude_cli import resolve_claude_bin
from .claude_sessions import session_transcripts
from .console import (_ANSI_RE, _BLUISH_GREEN, _BOLD, _CONTEXT_HIGH, _CONTEXT_WARN, _DIM, _GOOD, _GREY, _MAGENTA, _ORANGE, _RED, _RESET,
                      _YELLOW, DOWN, LEFT, PGDN, PGUP, RIGHT, UP, DashboardState, _agent_detail, _auto_run_row, _clip,
                      _col, _finding_head_line, _fit, _hr, _pack, _pr_word, _wrap_desc, activity_lines, counter_lines,
                      findings_pane, mechanism_lines, scroll_step, scroll_window)
from .git_context import main_checkout

#: Seconds between two readings: each asks GitHub twice.
REFRESH = 30.0
#: Seconds between two looks for worktrees nobody is on: one takes about 15.
STRAYS = 300.0
#: A reading older than this says so: the ones after it failed.
LATE = _dt.timedelta(minutes=3)
_COLOUR = {work.NEEDS_YOU: _MAGENTA, work.STUCK: _RED, work.RUNNING: _GOOD, work.PARKED: _YELLOW,
           work.REBOOT: _YELLOW, work.NOBODY: _ORANGE, work.IDLE: _GREY, work.HOLD: _DIM, work.MERGED: _DIM, work.ENDED: _YELLOW}
#: The key of the one-line row that stands for `work.TO_LOOK_OVER` while they are folded.
FOLDED = "to look over"
#: The selected row: a slate bar. It sets the text colour too, so it reads in a light theme as well.
_SELECTED = "\033[48;2;52;58;70m\033[38;2;238;238;238m"
#: Swapped colours, so it is a filled block.
_CHIP = _BLUISH_GREEN + _BOLD + "\033[7m"
#: Rows the pane under the list keeps, header included, while the list has to scroll; a terminal with
#: fewer than twice that for both has no pane.
PANE_ROWS = 9
FINDINGS, RUNS = "f", "l"
#: `{d}` is what `d` does to the selected row: "done" takes a PR's row off the list, "end session" ends a
#: session for good (`_end`). The two are one key because both mean "I am through with this".
KEYS = "Enter open, Ctrl+Z back   g PR   h hold   d {d}   f findings   l runs"
#: Stands first in every footer: `n` works whatever is selected or open.
NEW = "n new session"
#: Stands before `KEYS` while there are sessions a reboot closed.
ALL_BACK = "a all sessions back"
_PANE_KEYS = {FINDINGS: "↑↓ select   f close   l runs and activity   PgUp PgDn scroll   → full text",
              RUNS: "↑↓ select   l close   f all findings   PgUp PgDn scroll"}
#: How a question starts, left out of a row so its point shows; the pane has it whole.
_OPENING = re.compile(r"^(\(\d+ questions\) )?(?:\d+\. )?(?:do you want me to|want me to|shall I|should I) ", re.I)
_WHY = {work.IDLE: "last said", work.REBOOT: "was", work.HOLD: "on hold", work.STUCK: "stuck"}


def _columns(works: _t.Sequence[work.Work], width: int) -> tuple[int, int]:
    """How wide the title and the worktree are: the worktree as its longest name, up to 24."""
    tree = min(24, max([8, *(len(_tree(w)) for w in works)]), max(8, width // 5))
    return max(16, min(56, (width - tree - 25) * 45 // 100)), tree


def _tree(w: work.Work) -> str:
    return w.worktree.removeprefix("cecelia-") or "—"


def _where(w: work.Work, *, use_colour: bool) -> str:
    """Where the conversation is, in 6 columns: its own `window`, a filled `bg` for the background, from where
    `Enter` opens it here, `closed` for one it brings back first, or `auto` for the automatic fix run, which has
    none; blank when none is open."""
    if not w.session_id or w.ended:
        return " " * 6
    if w.reopen:
        return _col(_YELLOW, "closed", use_colour=use_colour)
    if w.auto:
        return _col(_GREY, "auto  ", use_colour=use_colour)
    return (_col(_CHIP, " bg ", use_colour=use_colour) + "  " if w.bg else _col(_GREY, "window", use_colour=use_colour))


def _rule(name: str, width: int, colour: str, *, use_colour: bool) -> str:
    """The dashboard's `── name ─────` divider (`console._hr`), with the name in `colour`."""
    name = _fit(name, width - 6).rstrip() if len(name) > width - 6 else name
    dashes = "─" * max(0, width - len(name) - 4)
    return (_col(_DIM, "── ", use_colour=use_colour) + _col(colour, name, use_colour=use_colour)
            + _col(_DIM, f" {dashes}", use_colour=use_colour))


class WorkView:
    def __init__(self, folder: pathlib.Path | None = None, *, run: _t.Callable = subprocess.run,
                 ask: _t.Callable[[str], str] = input, snapshots: PrCache | None = None,
                 state: DashboardState | None = None):
        self._folder, self._run, self._ask = folder, run, ask
        self._state = state or DashboardState()
        conflicts, strays = work.Conflicts(), PrCache(STRAYS, stranded.read)

        def read() -> list[work.Snapshot] | None:
            snap = work.gather(conflicts, folder, strays.get(), stranded.main_kept())
            return None if snap is None else [snap]

        self._cache = snapshots or PrCache(REFRESH, read)   # a background thread; a failed read keeps the last
        self._snap: work.Snapshot | None = None
        self._works: list[work.Work] = []
        self._selected = ""
        self._top = 0            # the first line of the list on screen, while it is longer than its room
        self._at = 0             # the selected row's place, for when that row goes away
        self._unfolded = False
        self._pane = ""          # FINDINGS or RUNS while that replaces the selected row's pane
        self._back = ""          # the row to go back to when that closes
        self._full = False       # the row's pane shows every finding with its text
        self._offset, self._page = 0, 1   # how far the pane is scrolled, and by how much a key does
        self._told = ""          # the row whose pane, with what `d` stops, is on screen
        self._sure: tuple | None = None   # what the last key, a `d`, asked to confirm
        self._stop_lines = 0     # how many lines that takes, at the top of the pane
        self._last: dict[str, str] = {}   # the end of each such session's last reply, per reading
        self._stopping: threading.Thread | None = None
        self._bringing: threading.Thread | None = None   # `a` at work
        self._stopped: dict[str, _dt.datetime] = {}   # when `d` stopped a session, until a reading knows it
        self._blank = ""         # the session `n` started last, until something is sent in it
        self.message = ""

    def _load(self) -> None:
        got = _t.cast("list[work.Snapshot]", self._cache.get())
        if got and got[0] is not self._snap:
            self._snap, self._last = got[0], {}
            self._note()

    def _note(self) -> None:
        if self._snap is not None:
            at = self._snap.at
            gone = {f"session-{sid}" for sid, when in self._stopped.items() if at is None or at < when}
            self._works = [w for w in work.apply_notes(self._snap, work.load_notes(self._folder)) if w.key not in gone]

    def _keys(self) -> list[str]:
        """The rows the cursor can stand on, top to bottom."""
        over = [w.key for w in self._works if w.section in work.TO_LOOK_OVER]
        hidden = (*work.TO_LOOK_OVER, *((work.IDLE,) if self._pane else ()))
        return ([w.key for w in self._works if w.section not in hidden]
                + ([FOLDED] if over else []) + (over if self._unfolded else []))

    def _place(self) -> list[str]:
        keys = self._keys()
        if self._selected in keys:
            self._at = keys.index(self._selected)
        elif keys:
            self._at = min(self._at, len(keys) - 1)
            self._selected = keys[self._at]
        return keys

    def _row_at(self) -> work.Work | None:
        return next((w for w in self._works if w.key == self._selected), None)

    def _agent(self, w: work.Work) -> AgentRow | None:
        """The live session behind a row, as the console read it last."""
        return next((r for r in self._state.agents or () if w.session_id and r.session_id == w.session_id), None)

    # ── Drawing ────────────────────────────────────────────────────────────────────────────

    def _mark(self, key: str, line: str, width: int, *, use_colour: bool) -> str:
        """`line`, as a bar across the screen when the cursor is on it (without colours: a `›`)."""
        if key != self._selected:
            return line
        plain = _ANSI_RE.sub("", line)
        if not use_colour:
            return "›" + plain[1:]
        # each colour inside ends with a reset, which would end the bar too
        return _SELECTED + line.replace(_RESET, _RESET + _SELECTED) + " " * (width - len(plain)) + _RESET

    def _row(self, w: work.Work, width: int, cols: tuple[int, int], *, use_colour: bool) -> str:
        def col(code: str, text: str) -> str:
            return _col(code, text, use_colour=use_colour)
        agent = self._agent(w)
        badge = session_badge(agent.session_id, slot=agent.badge, use_colour=use_colour) if agent else " "
        pct = agent.context_pct if agent else None
        fill = _GREY if pct is None or pct < _CONTEXT_WARN else _ORANGE if pct < _CONTEXT_HIGH else _RED
        why = _OPENING.sub(r"\1", w.why) if w.section == work.NEEDS_YOU else w.why
        said = [col(_COLOUR[w.section], x) for x in (why, *w.notes) if x]
        if agent and agent.recital:
            said.insert(0, col(_GOOD, "recital running"))
        if agent and agent.open_findings and w.section not in work.TO_LOOK_OVER:
            said.insert(0, col(_ORANGE, f"{agent.open_findings} open finding{'s' if agent.open_findings != 1 else ''}"))
        line = (f"  {badge} {_fit(w.title, cols[0])} "
                + _where(w, use_colour=use_colour) + f" {_fit(_tree(w), cols[1])} "
                + col(fill, "    " if pct is None else f"{round(pct):>3}%") + " "
                + col(_GREY, f"{f'#{w.pr}' if w.pr else '—':<6}") + " " + col(_DIM, " · ").join(said))
        return self._mark(w.key, _clip(line, width), width, use_colour=use_colour)

    def _head(self, width: int, judge_warning: str | None, *, use_colour: bool) -> list[str]:
        """The title line, how many rows each section has, and what went wrong or waits to be read."""
        def warn(text: str) -> str:
            return _clip(_col(_YELLOW, text, use_colour=use_colour), width)
        now, state = _dt.datetime.now().strftime("%Y-%m-%d %H:%M:%S"), self._state
        out = [_clip(f"{_col(_BOLD, 'Cecelia recital console', use_colour=use_colour)}   "
                     f"{_col(_GREY, now, use_colour=use_colour)}", width)]
        if self._snap is None:
            out.append(_col(_DIM, "reading GitHub and the sessions…", use_colour=use_colour))
        else:
            counts = [(s, sum(w.section == s for w in self._works)) for s in work.SECTIONS]
            out += _pack("", [_col(_COLOUR[s], f"{n} {s}", use_colour=use_colour) for s, n in counts if n]
                         or [_col(_DIM, "nothing open", use_colour=use_colour)], width, use_colour=use_colour)
            if self._snap.at is not None and (late := _dt.datetime.now(_dt.timezone.utc) - self._snap.at) > LATE:
                out.append(warn(f"{int(late.total_seconds() // 60)} min old, GitHub does not answer"))
        if judge_warning:
            out.append(warn(judge_warning))
        if self._snap is not None and self._snap.main_kept:
            out.append(warn(self._snap.main_kept))
        if state.auto_run and state.auto_run[0] == "died":
            out.append(_auto_run_row(state.auto_run, width, use_colour=use_colour))
        if state.ledger:
            # broken at its ` · ` where it is too long: it ends in the command to type
            parts = state.ledger[1].replace(str(pathlib.Path.home()), "~").split(" · ")
            out += _pack("", [_col(_YELLOW, x, use_colour=use_colour) for x in parts], width, use_colour=use_colour)
        out += [warn(f"not started {line}") for line in state.not_started]
        if any(park.REFUSED_WHY in line for line in (*state.not_started, *state.stalled)):   # not clipped: see it
            out.append(_col(_YELLOW, f"restart it: {park.RESTART_SERVICE}", use_colour=use_colour))
        if state.agents_note and not state.agents:
            out.append(_clip(_col(_DIM, state.agents_note, use_colour=use_colour), width))
        return out

    def lines(self, width: int, *, use_colour: bool) -> tuple[list[str], int]:
        """Every line of the sections, a blank one between two, and which line the cursor is on."""
        self._place()
        out: list[str] = []
        cursor = 0
        cols = _columns(self._works, width)

        def rows(works: _t.Iterable[work.Work]) -> None:
            nonlocal cursor
            for w in works:
                if w.key == self._selected:
                    cursor = len(out)
                out.append(self._row(w, width, cols, use_colour=use_colour))

        for section in work.SECTIONS:
            here = [w for w in self._works if w.section == section]
            if not here or section in work.TO_LOOK_OVER:
                continue
            out += [""] if out else []
            out.append(_rule(section, width, _BOLD + _COLOUR[section], use_colour=use_colour))
            if section == work.IDLE and self._pane:
                text = f"    {len(here)} row{'s' if len(here) != 1 else ''}, back when the pane below closes"
                out.append(_clip(_col(_DIM, text, use_colour=use_colour), width))
            else:
                rows(here)
        over = [w for w in self._works if w.section in work.TO_LOOK_OVER]
        if over:
            out += [*([""] if out else []), _rule(FOLDED, width, _BOLD + _DIM, use_colour=use_colour)]
            if self._selected == FOLDED:
                cursor = len(out)
            counts = [_col(_COLOUR[s], f"{n} {s}", use_colour=use_colour) for s in work.TO_LOOK_OVER
                      if (n := sum(w.section == s for w in over))]
            hints = ["← fold" if self._unfolded else "→ list"]
            hints += ["d marks the merged ones done"] if any(w.section == work.MERGED for w in over) else []
            text = "    " + " · ".join([*counts, *(_col(_DIM, x, use_colour=use_colour) for x in hints)])
            out.append(self._mark(FOLDED, _clip(text, width), width, use_colour=use_colour))
            if self._unfolded:
                rows(over)
        return out, cursor

    def _window(self, lines: list[str], cursor: int, height: int, *, use_colour: bool) -> list[str]:
        """`height` of the lines, moved only as far as the cursor needs; a dim line at an end says how many
        rows are beyond it, so nothing is off the screen without a word."""
        if len(lines) <= height or height < 5:
            self._top = 0 if len(lines) <= height else max(0, min(cursor, len(lines) - height))
            return lines[self._top:self._top + height]
        # two lines of margin above: the hint, and the header of the cursor's section
        self._top = max(0, min(self._top, cursor - 2, len(lines) - height))
        self._top = max(self._top, cursor - height + 2) if cursor < len(lines) - 1 else len(lines) - height
        shown = lines[self._top:self._top + height]

        def rows(part: list[str]) -> int:
            return sum(_ANSI_RE.sub("", line)[:1] in (" ", "›") for line in part if line)
        if self._top:
            shown[0] = _col(_DIM, f"    ↑ {rows(lines[:self._top + 1])} more", use_colour=use_colour)
        if self._top + height < len(lines):
            shown[-1] = _col(_DIM, f"    ↓ {rows(lines[self._top + height - 1:])} more", use_colour=use_colour)
        return shown

    def _titles(self, width: int, *, use_colour: bool) -> str:
        title, tree = _columns(self._works, width)
        return _clip(_col(_DIM, f"    {'':<{title}} {'open':<6} {_fit('worktree', tree)}  ctx pr", use_colour=use_colour), width)

    def _about(self, w: work.Work, width: int, *, use_colour: bool) -> list[str]:
        """What the pane says of one row: all it asks or last said, its session, branch, PR and findings."""
        out: list[str] = []

        def field(name: str, text: str, colour: str = "") -> None:
            if text:
                first = "  " + _col(_DIM, f"{name:<11}", use_colour=use_colour)
                lines = _wrap_desc(text, width=width - 1, indent=" " * 13, first_prefix=" " * 13).splitlines()
                body = [_col(colour, x[13:], use_colour=use_colour) if colour else x[13:] for x in lines]
                out.extend((first if i == 0 else " " * 13) + x for i, x in enumerate(body))

        for sid in self._ends(w):
            its = next((x for x in self._snap.works if x.key == f"session-{sid}"), w) if self._snap else w
            if sid not in self._last:
                self._last[sid] = " ".join(work.last_reply(sid)[-3:])[-400:]
            field("d stops", f"{its.session_name}, whose last reply ends: {self._last[sid] or '(none to read)'}")
        self._stop_lines = len(out)
        agent = self._agent(w)
        # a PR's row can wait for them without a question: green, and nobody set it to merge
        label = _WHY.get(w.section, "asks" if w.section == work.NEEDS_YOU and (w.asks or not w.pr) else "now")
        said = w.asks if w.section == work.NEEDS_YOU and w.asks else (w.why,)
        if w.section == work.REBOOT and len(w.asks) > 1:   # the row has only the first
            said = (w.why, *w.asks[1:])
        for text in said:
            field("" if len(out) > self._stop_lines else label, text, _COLOUR[w.section] if w.section != work.HOLD else "")
        for text in w.notes:
            field("note", text)
        if w.session_id:
            where = ("closed, Enter opens it here" if w.reopen else "ended, Enter opens it again" if w.ended
                     else "the automatic fix run, no window" if w.auto
                     else "in the background" if w.bg else "in its own window")
            field("session", f"{w.session_name} · {where}" + (" · opened by judge-review" if agent and agent.judge else ""))
        if w.stray:
            field("folder", w.stray.path)
            field("Enter", "" if w.stray.held else "starts a background session that finishes it; it asks before it commits")
        field("branch", w.branch + (f" in {w.worktree}" if w.worktree else "") if w.branch else w.worktree)
        if w.pr:
            word, colour = _pr_word(agent) if agent and agent.pr == w.pr else ("", "")
            field("pr", f"#{w.pr}" + (f" {word}" if word else ""), colour)
        if agent and agent.branch:
            n = agent.open_findings
            field("recitals", f"{agent.rounds} run{'s' if agent.rounds != 1 else ''} · "
                  + (f"{n} open finding{'s' if n != 1 else ''}" if n else "nothing open")
                  + (" · → all of them with their text" if agent.findings else ""), _ORANGE if n else "")
            for finding, outcome, _ in agent.findings:
                if outcome == "unresolved":
                    desc = " ".join(((finding.get("payload") or {}).get("desc") or "").split())
                    head = _finding_head_line(finding, use_colour=use_colour, with_context=False)
                    out.append(_clip(f"  {head}  {_col(_DIM, desc, use_colour=use_colour)}", width))
        return out

    def _bottom(self, width: int, height: int, *, use_colour: bool) -> list[str]:
        """The pane under the list, `height` rows with its header."""
        state, row = self._state, self._row_at()
        if self._pane == FINDINGS:
            state.findings_offset = self._offset
            if not state.findings:
                return [_hr("recent findings", width, use_colour=use_colour), _col(_DIM, "    none", use_colour=use_colour)]
            out = findings_pane(state, width, height - 1, use_colour=use_colour)
            self._offset, self._page = state.findings_offset, state.findings_page
            return out
        if self._pane == RUNS:
            title = _hr("runs", width, use_colour=use_colour)
            body = counter_lines(state, width, use_colour=use_colour)
            if state.auto_run:
                body.append(_auto_run_row(state.auto_run, width, use_colour=use_colour))
            body += mechanism_lines(state, width, use_colour=use_colour)
            body += ["", _hr("activity", width, use_colour=use_colour)]
            body += activity_lines(state, width, len(state.events), use_colour=use_colour)
        elif row is None:
            return []
        else:
            title = _rule(row.title, width, _BOLD, use_colour=use_colour)
            agent = self._agent(row)
            body = (_agent_detail(agent, width, use_colour=use_colour) if self._full and agent
                    else self._about(row, width, use_colour=use_colour))
        shown, self._offset, self._page = scroll_window(body, height - 1, self._offset, use_colour=use_colour)
        if row and not self._pane and not (self._full and self._agent(row)) and not self._offset and (
                len(body) < height or self._stop_lines < height - 1):   # the last line may be the scroll hint
            self._told = row.key
        return [title, *shown]

    def render(self, width: int, height: int, *, use_colour: bool = True, judge_warning: str | None = None) -> str:
        """The screen in `height` rows: the title stays on top and the keys at the bottom, the cursor's
        line always shows, and the pane has what the list leaves, at least `PANE_ROWS` (two fifths for `f`, `l`)."""
        self._load()
        self._told = ""
        head = [*self._head(width, judge_warning, use_colour=use_colour),
                self._titles(width, use_colour=use_colour) if self._works else ""]
        lines, cursor = self.lines(width, use_colour=use_colour)
        room = max(1, height - 2 - len(head))
        least = max(PANE_ROWS, room * 2 // 5) if self._pane else PANE_ROWS
        has_pane = room >= 2 * PANE_ROWS and (self._pane or self._row_at() is not None)
        for_list = room - least - 1 if has_pane else room
        lines = self._window(lines, cursor, for_list, use_colour=use_colour)
        body = lines
        if has_pane:
            body = [*lines, "", *self._bottom(width, room - len(lines) - 1, use_colour=use_colour)]
        row = self._row_at()
        named = KEYS.format(d="end session" if row is not None and work.session_of(row.key) else "done")
        keys = _PANE_KEYS.get(self._pane) or (f"{ALL_BACK}   {named}" if self._closed() else named)
        foot = _clip(self.message, width) if self.message else _clip(_col(_DIM, f"{NEW}   {keys}", use_colour=use_colour), width)
        return "\n".join([*head, *body, *[""] * (room - len(body)), "", foot])

    # ── Keys ───────────────────────────────────────────────────────────────────────────────

    def _switch(self, pane: str) -> None:
        """Open `pane`, or close it when it is the open one, and go back to the row it was opened from."""
        if not self._pane:
            self._back = self._selected
        self._pane = "" if self._pane == pane else pane
        if not self._pane and self._back:
            self._selected = self._back
        self._offset = 0

    def press(self, key: str) -> _t.Callable[[], None] | None:
        """Do what `key` says. What needs the terminal comes back as a call for the console to make."""
        self.message = ""
        sure, self._sure = self._sure, None   # any other key cancels
        if key in (FINDINGS, RUNS):
            self._switch(key)
            return None
        if key in (PGUP, PGDN):
            self._offset = max(0, self._offset + scroll_step(key, self._page))
            return None
        if self._pane == FINDINGS and key in (LEFT, RIGHT):
            self._state.findings_expanded, self._offset = key == RIGHT, 0
            return None
        if key == "a":
            return self._all_back()
        if key == "n":
            return self._new()
        keys = self._place()
        if not keys:
            return None
        row = self._row_at()
        step = {UP: -1, DOWN: 1}.get(key)
        if step:
            self._at = max(0, min(self._at + step, len(keys) - 1))
            self._selected = keys[self._at]
            self._back = ""
            if not self._pane:
                self._offset, self._full = 0, False
        elif key in (LEFT, RIGHT):
            if row is None or (key == LEFT and not self._full and row.section in work.TO_LOOK_OVER):
                self._unfolded, self._selected = key == RIGHT, FOLDED
            elif not self._pane:
                self._full, self._offset = key == RIGHT and self._agent(row) is not None, 0
        elif row is None:
            if key == "\n":
                self._unfolded = not self._unfolded
            elif key == "d":
                done = [w for w in self._works if w.section == work.MERGED]
                for w in done:
                    work.save_note(w.key, {"done": w.stamp}, self._folder)
                self._note()
                self.message = f"{len(done)} marked done" if done else "none merged: → lists the others, d there marks one done"
        elif key == "\n":
            return self._open(row)
        elif key == "g":
            self._github(row)
        elif key == "d":
            self._done(row, sure)
        elif key == "h":
            return self._hold(row)
        return None

    def _ends(self, row: work.Work) -> list[str]:
        """The sessions `d` on this row stops: those over with it, but one on hold."""
        notes = work.load_notes(self._folder)
        return [sid for sid in row.over if not (notes.get(f"session-{sid}") or {}).get("hold")]

    def _end(self, row: work.Work, sid: str, sure: tuple | None) -> None:
        """`d` on a session's own row: end that session (`close_done.end_session`). Its last reply has to show below
        first — what it asks is what ending it answers — and a second `d` confirms. A session, unlike a PR, is the
        maintainer's to end, so "off the list" and "over" are one act: nothing they left brings its row back. `sid` is
        the session the row's key names, which a parked row carries in its key alone (`work.session_of`)."""
        if self._stopping is not None and self._stopping.is_alive():
            self.message = "still ending one"
            return
        if self._told != row.key:
            self.message = "d ends this session, so its last reply has to show below first: close f, l or →, or make the window taller"
            return
        ask = (row.key, row.stamp, ())   # a reading in between can change what `d` does
        if sure != ask:
            self._sure = ask
            why = {work.NEEDS_YOU: ", though it still waits for you", work.HOLD: ", and ends its hold"}.get(row.section, "")
            runs = "nothing brings it back" if row.ended else "it stops, and no release or reboot brings it back"
            # a parked ask that never started has its name in the key, where a session has its id: nothing to resume
            kept = "" if sid == row.session_name else f"; the conversation is kept: claude --resume {sid}"
            self.message = f"d again: ends this session{why} and takes its row off the list for good — {runs}{kept}"
            return
        said = f"ended: {row.title}"
        self.message = f"{said} · ending it"

        def end() -> None:
            how = close_done.end_session(sid, run=self._run, folder=self._folder)
            if how.stopped:
                self._stopped[sid] = _dt.datetime.now(_dt.timezone.utc)
            self._note()
            self.message = f"{said} · {how.how}" if how.stopped else f"{row.title}: {how.how}, so its row stays"
        self._stopping = threading.Thread(target=end, daemon=True)
        self._stopping.start()

    def _done(self, row: work.Work, sure: tuple | None) -> None:
        """Take a PR's or a worktree's row off the list, and stop the sessions over with it — a session's own row goes
        to `_end` instead, parked ones included: its key names the session even where there is nothing to open. The row comes back when it changes (its `stamp`), which for a PR is its state. One on hold or
        with a session to stop wants a second `d`. Not `_ask`, which would cover the last reply the pane shows."""
        if row.pr and row.stamp == "OPEN":
            self.message = f"#{row.pr} is still open: h puts it on hold"
            return
        if sid := work.session_of(row.key):
            return self._end(row, sid, sure)
        # only where the pane shows what each last said: a request without a `?` looks like nothing asked
        over, said = self._ends(row), f"done: {row.title}"
        if over and self._told != row.key:
            over = []
        what = "its session" if len(over) == 1 else f"its {len(over)} sessions"
        ask = (row.key, row.stamp, tuple(over))   # a reading in between can change what `d` does
        why = {work.NEEDS_YOU: "though it still waits for you", work.HOLD: "and ends its hold"}.get(row.section)
        if row.stray and row.stray.held:   # `_hold` says how to end that one
            why = "its worktree stays locked"
        if (over or why or row.session_id and not row.ended) and sure != ask:
            self._sure = ask
            stays = why or f"its session stays {'closed' if row.reopen else 'open'}"
            self.message = (f"d again: stops {what} and takes this row off the list (the conversation is kept)" + (f", {why}" if why else "")
                            if over else f"d again: takes this row off the list, {stays}")
            return
        work.save_note(row.key, {"done": row.stamp}, self._folder)
        self._note()
        self.message = said
        if not over:
            return
        # in a thread: a stop is waited for
        self.message = f"{said} · stopping {what}"

        def stop() -> None:
            left = 0
            for sid in over:
                if work.stop_over(sid, self._run):
                    self._stopped[sid] = _dt.datetime.now(_dt.timezone.utc)
                else:
                    left += 1
            self._note()
            self.message = f"{said} · " + (f"{left} of {len(over)} still open: working, asking or waiting for something, or the stop failed" if left
                                           else f"stopped {what}")
        self._stopping = threading.Thread(target=stop, daemon=True)
        self._stopping.start()

    def _hold(self, row: work.Work) -> _t.Callable[[], None] | None:
        if row.stray and row.stray.held:
            self.message = f"held by its lock: git worktree unlock {row.stray.path}"
            return None
        if row.section == work.HOLD:
            work.end_hold(row.key, self._folder)
            self._note()
            self.message = f"no longer on hold: {row.title}"
            return None

        def ask() -> None:
            try:
                reason = self._ask(f"Hold \"{row.title}\". Why? (\"until #123\" ends it when that PR merges; empty: no hold) ").strip()
            except EOFError:
                reason = ""
            if reason:
                work.save_note(row.key, work.hold_note(reason), self._folder)
                self._note()
                self.message = f"on hold: {row.title}"
        return ask

    def _wrap_up(self, row: work.Work, stray: stranded.Stray) -> _t.Callable[[], None] | None:
        """Start a background session that finishes the worktree's work, after a yes."""
        claude = resolve_claude_bin()
        if claude is None or stray.held:
            self.message = "can't find claude" if claude is None else f"held: {stray.held}"
            return None

        def start() -> None:
            try:
                yes = self._ask(f"Start a background session to finish {stray.name}? It asks you before it commits. (y) ")
            except EOFError:
                yes = ""
            if yes.strip().lower() not in ("y", "yes"):
                return
            try:
                short, why = park.start_background([claude, "--bg", "-n", f"finish-{stray.name.removeprefix('cecelia-')}",
                                                    stranded.wrap_up_prompt(stray.path, stray.refs)], stray.path, run=self._run)
            except park.ServiceRefused:
                short, why = None, f"{park.REFUSED_WHY}; restart it: {park.RESTART_SERVICE}"
            self.message = f"started: {row.title}, listed at the next reading" if short else f"can't start it: {why}"
        return start

    def _attach(self, claude: str, short: str) -> None:
        """Open a background session here. Ctrl+Z in the conversation ends this call; the session keeps running."""
        if self._run([claude, "attach", short], check=False).returncode:
            self.message = f"claude attach {short} failed"

    def _new(self) -> _t.Callable[[], None] | None:
        """Start an empty background session in the folder that holds the checkouts, and open it. One nothing was
        sent in yet is opened again instead: it may hold a draft, and empty ones would pile up in the list."""
        claude, main = resolve_claude_bin(), main_checkout()
        if claude is None or main is None:
            self.message = "can't find claude" if claude is None else "can't find the main checkout"
            return None

        def start() -> None:
            print("starting a session …", flush=True)
            agents = park.background_agents(self._run) if self._blank else []
            if agents is None:   # it may be there still, with a draft
                self.message = "can't list the background sessions: press n again"
                return
            last = next((a for a in agents if a.get("id") == self._blank), None)
            if last is None or session_transcripts(str(last.get("sessionId"))):   # none before its first message
                try:
                    short, why = park.start_background([claude, "--bg"], str(main.parent), run=self._run)
                except park.ServiceRefused:
                    short, why = None, f"{park.REFUSED_WHY}; restart it: {park.RESTART_SERVICE}"
                if not short:
                    self.message = f"can't start a session: {why}"
                    return
                self._blank = short
            self.message = "the new session is listed at the next reading"
            self._attach(claude, self._blank)
        return start

    def _open(self, row: work.Work) -> _t.Callable[[], None] | None:
        if row.stray:
            return self._wrap_up(row, row.stray)
        if row.session_id and (row.bg or row.reopen):
            claude = resolve_claude_bin()
            if claude is None:
                self.message = "can't find claude"
                return None

            if row.reopen and self._bringing and self._bringing.is_alive():
                self.message = "still bringing them back"   # a second resume of one that is just starting makes a copy
                return None

            def attach() -> None:
                if row.reopen:
                    print(f"opening {row.title} …", flush=True)
                    if failed := open_sessions.reopen(row.reopen, claude, run=self._run):
                        self.message = f"can't open {row.title}: {failed}"
                        return
                    open_sessions.save()   # so that it leaves the list even if it is closed before the next tick
                self._attach(claude, row.session_id[:8])
            return attach
        if row.auto:
            self.message = "the automatic fix run works on it, in no window" + (" · g shows the PR" if row.pr else "")
        elif row.session_id:
            self.message = f"open in its own window: {row.session_name}" + (" · g shows the PR" if row.pr else "")
        elif row.pr:
            self._github(row)
        else:
            self.message = "parked: the night run goes on with it, from 20:00"
        return None

    def _closed(self) -> list[dict]:
        """The records of the sessions a reboot closed, without those on hold, ended or marked done."""
        records = self._snap.reboot if self._snap is not None else ()
        if not records:
            return []
        notes = work.load_notes(self._folder)
        held = {w.session_id for w in self._works if w.section == work.HOLD}
        mine = {r["session"]: notes.get(f"session-{r['session']}") or {} for r in records}
        return [r for r in records if r["session"] not in held and not mine[r["session"]].get("hold")
                and not mine[r["session"]].get(work.FINISHED)
                and mine[r["session"]].get("done") != str(r.get("last_seen") or "")]

    def _all_back(self) -> _t.Callable[[], None] | None:
        """Bring every session a reboot closed back, after a yes; those it cut off are told to go on."""
        records, claude = self._closed(), resolve_claude_bin()
        if self._bringing and self._bringing.is_alive():
            self.message = "still bringing them back"
        elif not records:
            self.message = "no session from before a reboot is waiting"
        elif claude is None:
            self.message = "can't find claude"
        else:
            return lambda: self._bring(records, claude)
        return None

    def _bring(self, records: list[dict], claude: str) -> None:
        cut = {r["session"]: r for r in records if open_sessions.go_on(r)}
        for r in cut.values():
            print(f"  goes on: {r['name']} ({open_sessions.cut_off(r)})")
        n = len(records)
        try:
            yes = self._ask(f"Bring {n} session{'s' if n != 1 else ''} back in the background? "
                            f"{len(cut) or 'None'} of them go{'es' if len(cut) == 1 else ''} on working, the others stay idle. (y) ")
        except EOFError:
            yes = ""
        if yes.strip().lower() not in ("y", "yes"):
            return
        self.message = f"bringing {n} back"

        def bring() -> None:
            failed: list[str] = []
            for i, rec in enumerate(records, 1):   # one at a time: each start is watched for a crash
                why = open_sessions.reopen(rec, claude, open_sessions.go_on(rec), run=self._run)
                if why and park.REFUSED_WHY in why:   # nor would any other start
                    self.message = f"{i - 1 - len(failed)} of {n} back, then: {why}"
                    break
                failed += [f"{rec['name']}: {why}"] if why else []
                self.message = f"bringing them back: {i} of {n}"
            else:
                self.message = f"{n - len(failed)} of {n} back" + (f", not {'; '.join(failed)}" if failed else "")
            open_sessions.save()   # so that they leave the list even if closed before the next tick
        self._bringing = threading.Thread(target=bring, daemon=True)
        self._bringing.start()

    def _github(self, row: work.Work) -> None:
        gh = shutil.which("gh")
        if not row.pr:
            self.message = "no PR yet"
        elif gh is None or self._run([gh, "pr", "view", str(row.pr), "--web"], check=False, stdin=subprocess.DEVNULL,
                                     stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL).returncode:
            self.message = f"can't open #{row.pr} in the browser"
        else:
            self.message = f"#{row.pr} is in your browser"


def snapshot(width: int, folder: pathlib.Path | None = None) -> str:
    """The list once, for a pipe, with the merged ones written out."""
    snap = work.gather(work.Conflicts(), folder, stranded.read() or (), stranded.main_kept())
    if snap is None:
        return "can't list the PRs: `gh` did not answer"
    view = WorkView(folder, snapshots=PrCache(float("inf"), lambda: None))
    view._snap, view._unfolded, view._selected = snap, True, "-"
    view._note()
    return "\n".join([*view._head(width, None, use_colour=False), view._titles(width, use_colour=False),
                      *view.lines(width, use_colour=False)[0]])
