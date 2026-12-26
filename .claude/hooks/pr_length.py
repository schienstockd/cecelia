"""A PR description is short: `MAX_WORDS` at most, `AIM_WORDS` to aim for (docs/DEV.md → Pull requests).

Wired into the Bash guard in `check_commit_recital.py` (`length_guard`). Not counted: the attribution
footer, lines that only name issues (`Fixes #12`), code blocks and HTML comments."""
from __future__ import annotations

import re

from cecelia.effectiveness.attribution import FOOTER   # on the path: `check_commit_recital.py` loads this

AIM_WORDS, MAX_WORDS = 120, 150
_NOT_COUNTED = re.compile(r"```.*?(?:```|\Z)|<!--.*?-->", re.S)
_ISSUE_LINE = re.compile(r"^\W*(?:fix(?:es|ed)?|clos(?:es|ed|e)|resolv(?:es|ed|e)|refs?)\b[\s:]*(?:#\d+(?:,|\s|and|\.)*)+$", re.I)
_WORD = re.compile(r"\w")


def words(body: str) -> int:
    lines = _NOT_COUNTED.sub("", body).splitlines()
    kept = [ln for ln in lines if not ln.strip().startswith(FOOTER) and not _ISSUE_LINE.match(ln)]
    return sum(1 for w in " ".join(kept).split() if _WORD.search(w))


def problem(body: str | None) -> str | None:
    """None when `body` is short enough, else what to cut."""
    n = words(body or "")
    if n <= MAX_WORDS:
        return None
    return (f"this PR description has {n} words, at most {MAX_WORDS} (aim for {AIM_WORDS}). Say what changes for the user, then "
            "only the lines that apply: `Results:`, `Look at:`, `Not checked:`, `Left: #N`, `Fixes #N`. Cut test counts, function "
            "names and review rounds: the commit message has them. Two changes in it: open two PRs. docs/DEV.md → Pull requests.")
