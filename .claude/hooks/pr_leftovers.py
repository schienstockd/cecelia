"""A PR description that says something was found and left unfixed must point where it went.

Agents used to list what they saw and didn't fix only in the PR description ("left as is",
"out of scope", "pre-existing"). Nothing tracked it: the maintainer found it by reading the PR,
then had to go back to the agent. Now each such line needs one of:

- an issue: `#123`, an issues URL, or `issue-123` (file one with `pixi run agent-found`);
- a recital slug (`fanout-…`, `result-…`, …): its tag in the commit says why it was left or where it
  was filed, and the weekly judge re-checks one called wrong or minor;
- a word that it is minor (`minor`, `not a wrong result`): `agent-found` takes only a wrong result, or a
  defect someone hit;
- a reason it stays: by design / deliberate / intended / as the brief says, or the plan, TODO or
  FUTURE entry that holds it (a `docs/todo` plan, `docs/TODO.md`, `docs/FUTURE.md`).

A heading such as `## Not in this PR` makes every list item under it need one, up to the first line
that isn't a list item.
Test counts ("6 broken (pre-existing)"), code blocks and quotes are skipped. Wired into the Bash
guard in `check_commit_recital.py` (`leftover_guard`); rule in CLAUDE.md → *Found, not fixed*.
"""
from __future__ import annotations

import re

#: What says a defect was seen and not fixed.
LEFTOVER = re.compile(
    r"\b(?:not fixed|did ?n[o']t fix|not (?:addressed|touched)|left (?:as is|alone|unfixed|for (?:the|a|later))"
    r"|out of scope|not in this PR|pre-existing(?! fix)|known gaps?|noted, not fixed|separate (?:root cause|PR|issue))\b",
    re.I)
#: Where it went, or why it stays.
POINTER = re.compile(
    r"(?:#\d+\b|/issues/\d+|\bissue-\d+\b|\b(?:fanout|conv|result|tv|plan)-[0-9a-f]{8}\b"
    r"|\bby design\b|\bdeliberate(?:ly)?\b|\bintended\b|\bon purpose\b|\bas the brief\b"
    r"|\bminor\b|\bnot a (?:bug|defect|wrong result)\b|\bfalse alarm\b"
    r"|docs/todo/\S+\.md|docs/(?:TODO|FUTURE)\.md)", re.I)
_BULLET = re.compile(r"^(?:[-*+]|\d+[.)])\s")
#: A test-run count line: "29656 pass, 6 broken (pre-existing)".
_COUNTS = re.compile(r"\d+\s+(?:pass(?:ed)?|broken|fail(?:ed|s)?)\b", re.I)
_HEADING = re.compile(r"^\s{0,3}(?:#{1,6}\s|\*\*[^*]+\*\*\s*$)")
#: How many offending lines the block message quotes.
SHOWN = 5

FIX = ("File each wrong result, and each defect someone hit, that you didn't fix with `pixi run agent-found "
       "-- --where path:line --body-file <file>` (first line: the title; then a `Wrong result: …` or `Hit: …` "
       "line) and put its #number on the line. Neither: say it is minor, and why. A recital finding you left: "
       "name its slug (its tag says why). Kept on purpose: say so (by design, or the "
       "docs/todo plan that holds it). CLAUDE.md → Git & commits → *Found, not fixed*.")


def unpointed(body: str) -> list[str]:
    """The lines of `body` that say something was left unfixed and name no issue, slug or reason."""
    out, fenced, section = [], False, False
    for raw in body.splitlines():
        line = raw.strip()
        if line.startswith("```"):
            fenced = not fenced
            continue
        if fenced or not line or line.startswith(">"):
            continue
        if _HEADING.match(raw):
            section = bool(LEFTOVER.search(line)) and not POINTER.search(line)
            continue
        item = bool(_BULLET.match(line))
        section = section and item
        if _COUNTS.search(line) or POINTER.search(line):
            continue
        if section or LEFTOVER.search(line):
            out.append(line)
    return out


def problem(body: str | None) -> str | None:
    """None when every leftover line points somewhere, else the block message."""
    bad = unpointed(body or "")
    if not bad:
        return None
    shown = "\n".join(f"  - {ln[:160]}" for ln in bad[:SHOWN]) + (f"\n  … and {len(bad) - SHOWN} more" if len(bad) > SHOWN else "")
    return f"this PR description leaves {len(bad)} found defect(s) with no issue:\n{shown}\n\n{FIX}"
