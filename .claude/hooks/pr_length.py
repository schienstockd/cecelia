"""A PR description is short, and each issue it fixes has a line saying what now works. How short, and where the
project writes its rules: `pull_requests` in `recital.json`.

Wired into the Bash guard in `check_commit_recital.py` (`length_guard`). Not counted: the attribution
footer, lines that only name issues (`Refs #12`), the first `FIX_WORDS` words on a fixed issue's line, code blocks and
HTML comments."""
from __future__ import annotations

import re

from cecelia.effectiveness.attribution import FOOTER   # on the path: `check_commit_recital.py` loads this
from cecelia.effectiveness.public_text import CLOSES, ISSUE_REF
from cecelia.effectiveness.settings import PullRequests, load
from cecelia.utils.github_text import CODE_SPAN

#: Free words on each fixed issue's line, so a PR fixing eight still has room for `Not checked:`. As `auto_fix.SAID_WORDS`.
FIX_WORDS = 40
_NOT_COUNTED = re.compile(r"```.*?(?:```|\Z)|<!--.*?-->", re.S)
_ISSUE_LINE = re.compile(r"^\W*refs?\b[\s:]*(?:#\d+(?:,|\s|and|\.)*)+$", re.I)
#: The line to write instead, one per issue; `auto_fix.pr_body` writes the same.
FIX_LINE = "- Fixes #N: **fixed** — <what now works, in one sentence>"
_FIX_START = re.compile(rf"\W*{CLOSES.pattern}", re.I)
_WORD, _WORDS = re.compile(r"\w"), re.compile(r"\w+")


def _said(line: str) -> list[str] | None:
    """What a line that closes an issue says besides that (`fixed` and `and` say nothing); None when it closes none."""
    line = "" if line.lstrip().startswith(">") else CODE_SPAN.sub(lambda m: m[0].replace("#", ""), line)
    if not CLOSES.search(line):
        return None
    rest = _WORDS.findall(ISSUE_REF.sub(" ", CLOSES.sub(" ", line)))
    return [w for w in rest if w.lower() not in ("fixed", "and")]


def words(body: str) -> int:
    n = 0
    for ln in _NOT_COUNTED.sub("", body).splitlines():
        if ln.strip().startswith(FOOTER) or _ISSUE_LINE.match(ln):
            continue
        counted = sum(1 for w in ln.split() if _WORD.search(w))
        n += max(0, counted - FIX_WORDS) if _FIX_START.match(ln) else counted
    return n


def bare_fixes(body: str) -> list[str]:
    """The lines that say `Fixes #N` and not what was fixed."""
    return [ln.strip() for ln in _NOT_COUNTED.sub("", body).splitlines() if _said(ln) == []]


def problem(body: str | None, rules: PullRequests | None = None) -> str | None:
    """None when `body` is short enough and says what each fixed issue was, else what to change."""
    rules = rules or load().pull_requests
    see = f" {rules.rules}." if rules.rules else ""
    if bare := bare_fixes(body or ""):
        return (f"this PR description says {', '.join(f'`{ln}`' for ln in bare)} and not what was fixed. Write one line per issue: "
                f"`{FIX_LINE}`, and don't say it again below.{see}")
    n = words(body or "")
    if n <= rules.max_words:
        return None
    return (f"this PR description has {n} words, at most {rules.max_words} (aim for {rules.aim_words}). Say what changes for the user, then "
            "only the lines that apply: `Results:`, `Look at:`, `Not checked:`, `Left: #N`. Cut test counts, function "
            f"names and review rounds: the commit message has them. Two changes in it: open two PRs.{see}")
