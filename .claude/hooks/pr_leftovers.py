"""A PR description that says something was found and left unfixed must point where it went.

Agents used to list what they saw and didn't fix only in the PR description ("left as is",
"out of scope", "pre-existing"). Nothing tracked it: the maintainer found it by reading the PR,
then had to go back to the agent. Now each such line needs one of:

- an issue: `#123`, an issues URL, or `issue-123`;
- a word that it is minor (`minor`, `not a wrong result`). A recital finding needs it too: nothing looks at its slug again;
- a reason it stays: by design / deliberate / intended / as the brief says, or one of the files that hold work
  for later (`pull_requests.left_in` in `recital.json`).

A heading such as `## Not in this PR` makes every list item under it need one, up to the first line
that isn't a list item.
Test counts ("6 broken (pre-existing)"), code blocks and quotes are skipped. Wired into the Bash
guard in `check_commit_recital.py` (`leftover_guard`); what to do about one: `pull_requests.left_rules`.
"""
from __future__ import annotations

import re

from cecelia.effectiveness.settings import PullRequests, load   # on the path: `check_commit_recital.py` loads this

#: What says a defect was seen and not fixed.
LEFTOVER = re.compile(
    r"\b(?:not fixed|did ?n[o']t fix|not (?:addressed|touched)|left (?:as is|alone|unfixed|for (?:the|a|later))"
    r"|out of scope|not in this PR|pre-existing(?! fix)|known gaps?|noted, not fixed|separate (?:root cause|PR|issue))\b",
    re.I)
#: Where it went, or why it stays.
POINTER = re.compile(
    r"(?:#\d+\b|/issues/\d+|\bissue-\d+\b"
    r"|\bby design\b|\bdeliberate(?:ly)?\b|\bintended\b|\bon purpose\b|\bas the brief\b"
    r"|\bminor\b|\bnot a (?:bug|defect|wrong result)\b|\bfalse alarm\b)", re.I)
_BULLET = re.compile(r"^(?:[-*+]|\d+[.)])\s")
#: A test-run count line: "29656 pass, 6 broken (pre-existing)".
_COUNTS = re.compile(r"\d+\s+(?:pass(?:ed)?|broken|fail(?:ed|s)?)\b", re.I)
_HEADING = re.compile(r"^\s{0,3}(?:#{1,6}\s|\*\*[^*]+\*\*\s*$)")
#: How many offending lines the block message quotes.
SHOWN = 5

#: What to do about one, in a project that doesn't say (`pull_requests.left_rules`).
FIX = "Put its issue's #number on the line, or say why it stays: it is minor, or by design."


def unpointed(body: str, rules: PullRequests | None = None) -> list[str]:
    """The lines of `body` that say something was left unfixed and name no issue or reason."""
    files = (rules or load().pull_requests).left_in
    holds = re.compile("|".join(re.escape(g).replace(r"\*", r"\S+") for g in files) or r"(?!)", re.I)

    def points(line: str) -> bool:
        return bool(POINTER.search(line) or holds.search(line))

    out, fenced, section = [], False, False
    for raw in body.splitlines():
        line = raw.strip()
        if line.startswith("```"):
            fenced = not fenced
            continue
        if fenced or not line or line.startswith(">"):
            continue
        if _HEADING.match(raw):
            section = bool(LEFTOVER.search(line)) and not points(line)
            continue
        item = bool(_BULLET.match(line))
        section = section and item
        if _COUNTS.search(line) or points(line):
            continue
        if section or LEFTOVER.search(line):
            out.append(line)
    return out


def problem(body: str | None, rules: PullRequests | None = None) -> str | None:
    """None when every leftover line points somewhere, else the block message."""
    rules = rules or load().pull_requests
    bad = unpointed(body or "", rules)
    if not bad:
        return None
    shown = "\n".join(f"  - {ln[:160]}" for ln in bad[:SHOWN]) + (f"\n  … and {len(bad) - SHOWN} more" if len(bad) > SHOWN else "")
    return f"this PR description leaves {len(bad)} found defect(s) with no issue:\n{shown}\n\n{rules.left_rules or FIX}"
