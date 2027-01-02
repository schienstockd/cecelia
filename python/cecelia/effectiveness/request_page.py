"""The request ledger's text (docs/todo/REQUEST_LEDGER_PLAN.md, decision 7), no git and no `gh`:

- the **draft** the maintainer reads on this machine before anything is public (`draft`, `parse_plain`):
  plain entries, those with something to check first, then the rest by area, then what was dropped;
- the **month page** (`add_entries`, `render_month`): one folded line per ask, under its area.

A plain entry is `### #N title (merged D Mon)`, its other PRs as `- also #M …`, the prompts, then its
`<!-- request: key -->` line. That is also how the month files read before December 25, 2026, so
`parse_plain` reads both.
"""
from __future__ import annotations

import dataclasses
import html
import re
import typing as _t

from cecelia.effectiveness import public_text
from cecelia.effectiveness import request_block as rb
from cecelia.effectiveness.areas import AREAS
from cecelia.utils.github_text import show_tags

ENTRY_HEADING = "### "
KEY = re.compile(r"<!--\s*request:\s*(\S+?)\s*-->")
FLAGGED = "**Check:**"
_LEAD = re.compile(r"#(\d+) (.*?)(?: \(merged ([^()]*)\))?\Z")
_ALSO = "- also "
#: A prompt's own line above its quote (`request_block.block`).
_STAMP = re.compile(r"(?m)^\*\*(\d{4}-\d\d-\d\d \d\d:\d\d|\?)\*\*$")
_FOLD = re.compile(r"^<details>\n.*?^</details>$", re.S | re.M)


@dataclasses.dataclass
class Item:
    """One ask as the ledger shows it. `lead` and `also`: its PRs, `#N title (merged D Mon)`."""
    key: str
    lead: str
    also: list[str]
    body: str

    @property
    def number(self) -> int:
        m = _LEAD.match(self.lead)
        return int(m[1]) if m else 0

    def plain(self, checks: _t.Sequence[str] = ()) -> str:
        also = "".join(f"{_ALSO}{a}\n" for a in self.also)
        marks = f"{FLAGGED} {', '.join(f'`{c}`' for c in checks)}\n\n" if checks else ""
        return (f"{ENTRY_HEADING}{self.lead}\n\n" + marks + (f"{also}\n" if also else "")
                + f"{self.body.strip()}\n\n<!-- request: {self.key} -->\n")

    def folded(self, repo: str) -> str:
        """The published form. GitHub links no `#N` in a file, and drops an unknown tag (`<path>`), so
        the links are written out and every `<` outside code is escaped."""
        also = "".join(f"{_ALSO}{_pr_link(a, repo)}\n" for a in self.also)
        return (f"<details>\n<summary>{_pr_link(self.lead, repo)}</summary>\n\n" + (f"{also}\n" if also else "")
                + f"{show_tags(self.body.strip())}\n\n<!-- request: {self.key} -->\n\n</details>\n")


def _pr_link(lead: str, repo: str) -> str:
    m = _LEAD.match(lead)
    if not m:
        return html.escape(lead, quote=False)
    title = html.escape(m[2], quote=False).replace("`", "")   # a summary is HTML: backticks would show
    return f'<a href="https://github.com/{repo}/pull/{m[1]}">#{m[1]}</a> {title}' + (f" · {m[3]}" if m[3] else "")


class DraftError(ValueError):
    """An entry in an edited draft that can't be read back: nothing is published."""


def parse_plain(text: str) -> list[Item]:
    """The plain entries in `text`, in order. What stands between an entry's key line and the next
    entry (an area heading, the list of dropped prompts) isn't part of either."""
    out, seen = [], set()
    for section in re.split(rf"(?m)^(?={re.escape(ENTRY_HEADING)})", text):
        if not section.startswith(ENTRY_HEADING):
            continue
        lead, _, rest = section[len(ENTRY_HEADING):].partition("\n")
        found = KEY.search(rest)
        if not found:
            raise DraftError(f"entry {lead!r} has lost its `<!-- request: … -->` line")
        if not _LEAD.match(lead.strip()):
            raise DraftError(f"entry {lead!r} doesn't start with its PR number")
        if found[1] in seen:
            raise DraftError(f"entry {lead!r} is in there twice")
        seen.add(found[1])
        lines = [ln for ln in rest[:found.start()].splitlines() if not ln.startswith(FLAGGED)]
        out.append(Item(found[1], lead.strip(), [ln[len(_ALSO):].strip() for ln in lines if ln.startswith(_ALSO)],
                        "\n".join(ln for ln in lines if not ln.startswith(_ALSO)).strip()))
    return out


# ── noise ───────────────────────────────────────────────────────────────────────────────────────

_INTERRUPTED = re.compile(r"\[Request interrupted by user[^\]]*\]")
#: What a prompt can be made of and still ask for nothing: it moves the session on. A question about the
#: work, or a choice between options (`ok. do v3`), isn't here: it steers.
_CHATTER = (r"(?:ok|ko|yes|yeah|right|and|now|please|all good|looks fine"
            r"|(?:let'?s |can we |can you |ok )?(?:do |go |go ahead with )?(?:build|start|try|fix|check|add|move|commit)"
            r"(?: (?:it|this|that|these|them|both|building))?(?: again| now)?"
            r"|let'?s (?:get started|get going)|you can start|get started|do the fix|do both|try the box again|keep going"
            r"|(?:work|wokr|workt)(?: through)? (?:this|the) whole arc autonomously"
            r"|(?:is|are) (?:everything|it|we|all) done(?: with this arc)?(?: now)?|still running\??|all merged"
            r"|(?:so[.,]? )?what'?s (?:the|your) (?:question|status|(?:game )?plan(?: (?:going forward|ahead|going ahead))?)"
            r"|where are we now|on release|continue on release(?: tonight)?|not now|brief and clean"
            r"|(?:commit pr|merge)(?: (?:everything|the whole arc|this whole arc))(?: when green)?"
            r"|same pr|one pr|new pr|separate pr|here is sonnet(?: on this)?|here sonnet|sonnet|\[pasted\]|\[screenshot\])")
_NOISE = re.compile(rf"{_CHATTER}(?:[\s.,;:!?]+{_CHATTER})*[\s.,;:!?]*")


def is_noise(prompt: str) -> bool:
    """Only process talk (`ok. build`, `what's the plan`), a bare paste, or an interrupt marker."""
    text = " ".join(_INTERRUPTED.sub(" ", prompt).lower().replace("’", "'").split())
    return not text.strip(" .,;:!?") or rb.is_approval(text) or bool(_NOISE.fullmatch(text))


def trim(body: str) -> tuple[str, list[str]]:
    """(`body` without its noise, each dropped prompt as `time: text`). An ask made only of noise keeps
    its prompts: its PR would leave the ledger with them. An interrupt marker goes either way."""
    parts = _STAMP.split(body)
    if len(parts) < 3:
        return body, []
    kept, dropped = [], []
    for when, quote in zip(parts[1::2], parts[2::2]):
        said = "\n".join(ln[1:].strip() for ln in quote.splitlines() if ln.startswith(">")).strip()
        (dropped if is_noise(said) else kept).append((when, quote.strip(), said))
    if not kept:
        kept = [d for d in dropped if _INTERRUPTED.sub("", d[2]).strip()]
        dropped = [d for d in dropped if d not in kept]
    if not kept:
        return body, []
    return ("\n\n".join(f"**{w}**\n\n{q}" for w, q, _ in kept),
            [f"{w}: {' '.join(s.split())}" for w, _, s in dropped])


# ── what to check first ─────────────────────────────────────────────────────────────────────────

#: Named in the draft's header, in this order, so an entry with no mark isn't read as cleared.
CHECKS: tuple[tuple[str, re.Pattern], ...] = (
    ("words next to a removed path", re.compile(r"[\w-]+<path>|<path>[\w-]+")),
    ("ID-like strings", re.compile(r"(?<![\w<`/])(?=[A-Za-z0-9]{6}(?![\w>]))(?=[A-Za-z0-9]*[A-Z])(?=[A-Za-z0-9]*[a-z])"
                                   r"(?![A-Z][a-z]+\b)(?!GitHub\b|OpenAI\b)[A-Za-z0-9]{6}")),
    ("data file names", re.compile(r"[\w.-]+\.(?:czi|lif|oib|oif|oir|nd2|ims|tiff?|zarr|h5ad|xlsx?|csv|fcs)\b", re.I)),
    ("IP addresses", re.compile(r"<host>|(?<![\w:])(?:(?:[0-9a-f]{1,4}:){7}[0-9a-f]{1,4}|[0-9a-f]{1,4}(?::[0-9a-f]{1,4})*::"
                                r"(?:[0-9a-f]{1,4}(?::[0-9a-f]{1,4})*)?)(?![\w:])|(?<![\w.])\d{1,3}(?:\.(?:\d{1,3}|x)){3}"
                                r"(?!\w|\.\w)", re.I)),
    ("access words", re.compile(r"\b(?:passwords?|passphrase|api[ -]?keys?|secrets?|credentials?|authorized_keys|allowusers"
                                r"|sshd?|user ?names?|accounts?|vpn|\w+@\w+|\w+\.local)\b", re.I)),
    ("people and unpublished work", re.compile(r"\b(?:collaborat\w+|colleagues?|supervisors?|students?|postdocs?|unpublished"
                                               r"|manuscript|patients?|(?:dr|prof)\.? [a-z]+)\b", re.I)),
)

#: Names of tools, methods, months and days: in the word list like a person's name, but never one here.
_NOT_NAMES = frozenset(
    "cecelia claude gemini anthropic julia python fiji firefox chrome chromium ubuntu linux wayland windows mac macos nvidia "
    "olympus leica zeiss leiden bayesian gaussian euclidean cartesian boolean poisson markov otsu venus nan github google "
    "english january february march april may june july august september october november december jan feb mar apr jun jul "
    "aug sep sept oct nov dec monday tuesday wednesday thursday friday saturday sunday mon tue wed thu fri sat sun".split())
_WORD = re.compile(r"(?<![\w`<@/.-])[^\W\d_]{3,}(?![\w>@/-]|\.\w)")


def names(text: str, words: _t.Collection[str]) -> list[str]:
    """Words in `text` that may be a person's name: `words` (a system word list) knows them only with a
    capital (`alice`), or not at all and they are written like a name mid-sentence (`with Nguyen`). A name
    that is also an ordinary word (`mark`, `grace`) isn't found."""
    found = []
    for m in _WORD.finditer(text):
        w, low = m[0], m[0].lower()
        if low in _NOT_NAMES or low in words or (w.isupper() and len(w) > 1):
            continue
        mid_sentence = re.search(r"[\w,'’)] \Z", text[:m.start()])
        if low.capitalize() in words or (w == low.capitalize() and mid_sentence):
            found.append(w)
    return found


def checks(text: str, terms: _t.Iterable[str] = (), words: _t.Collection[str] = ()) -> list[str]:
    """What in `text` the maintainer should look at: the private `terms`, each `CHECKS` hit and, given a
    word list, each of `names`, as written, once. A hint, never a clearance."""
    found: dict[str, None] = {}
    for t in terms:
        for m in re.finditer(rf"(?<!\w){re.escape(t)}(?!\w)", text, re.I):
            found.setdefault(m[0].lower())
    for _, rx in CHECKS:
        for m in rx.finditer(text):
            if not any(m[0].lower() == f.lower() for f in found):
                found.setdefault(m[0])
    for n in names(text, words) if words else ():
        if not any(n.lower() == f.lower() for f in found):
            found.setdefault(n)
    return [f.replace("`", "") for f in found]


# ── the draft ───────────────────────────────────────────────────────────────────────────────────

def by_area(items: _t.Iterable[Item], areas: _t.Mapping[str, str]) -> list[tuple[str, list[Item]]]:
    """(area, its items in the order given), in `AREAS` order; `areas`: item key → area."""
    out: dict[str, list[Item]] = {a: [] for a in AREAS}
    for i in items:
        out[areas[i.key]].append(i)
    return [(a, found) for a, found in out.items() if found]


def draft(items: _t.Sequence[Item], areas: _t.Mapping[str, str], dropped: _t.Sequence[str], *,
          title: str, terms: _t.Sequence[str], terms_file: str, words: _t.Collection[str] = ()) -> str:
    marks = {i.key: list(dict.fromkeys(checks(i.lead, terms) + checks(i.body, terms, words))) for i in items}   # a title is public already
    first = [i for i in items if marks[i.key]]
    rest = [i for i in items if not marks[i.key]]
    names = "; ".join([f"your {len(terms)} private terms (`{terms_file}`)"] + [n for n, _ in CHECKS]
                      + (["likely names of people"] if words else []))
    unread = "" if words else "**No word list on this machine, so people's names weren't looked for.** "
    out = [f"# {title}\n",
           "Only on this machine so far. **Cut** an entry by deleting it, from its `###` line to its "
           "`<!-- request: … -->` line; a cut entry is never offered again. **Rewrite** by editing the text and "
           "keeping that line. Then `pixi run requests -- --publish` opens the public PR with what is left.\n",
           f"**{len(first)} of {len(items)} entries have something to check**, listed first. Looked for: {names}. "
           f"{unread}Anything else, such as a name that is also a word (`mark`), only your read will catch.\n",
           f"# Check these first ({len(first)})\n"]
    out += [i.plain(marks[i.key]) for i in first]
    out.append(f"# The rest, by area ({len(rest)})\n")
    for area, found in by_area(rest, areas):
        out.append(f"## {area}\n")
        out += [i.plain() for i in found]
    out.append(f"# Dropped as noise ({len(dropped)})\n")
    out.append("Not published. To keep one, copy it into its entry.\n")
    out += [f"- {d}" for d in dropped]
    return "\n".join(out).rstrip("\n") + "\n"


# ── the month page ──────────────────────────────────────────────────────────────────────────────

def is_plain(page: str) -> bool:
    """A month file from before the folded layout."""
    return bool(re.search(rf"(?m)^{re.escape(ENTRY_HEADING)}#\d", page))


def _folds(page: str) -> dict[str, list[str]]:
    """Each area's folded entries, as written."""
    out: dict[str, list[str]] = {}
    parts = re.split(r"(?m)^## (.+)$", page)
    for area, body in zip(parts[1::2], parts[2::2]):
        out.setdefault(area.strip(), []).extend(_FOLD.findall(body))
    return out


def published(page: str) -> dict[str, str]:
    """Each request key in a month file → its entry as written, in either layout."""
    if is_plain(page):
        return {i.key: i.plain() for i in parse_plain(page)}
    return {k: fold for folds in _folds(page).values() for fold in folds for k in KEY.findall(fold)}


def count(page: str) -> int:
    """How many entries a month file holds, with a key or not."""
    return len(re.findall(rf"(?m)^{re.escape(ENTRY_HEADING)}#\d", page)) if is_plain(page) else len(_FOLD.findall(page))


def render_month(header: str, folds: _t.Mapping[str, _t.Sequence[str]]) -> str:
    out = [header.rstrip("\n") + "\n"]
    for area in [a for a in AREAS if folds.get(a)] + [a for a in folds if a not in AREAS and folds[a]]:
        out.append(f"## {area}\n")
        out += [f.rstrip("\n") + "\n" for f in folds[area]]
    return "\n".join(out)


def add_entries(page: str, header: str, items: _t.Iterable[Item], areas: _t.Mapping[str, str], repo: str) -> str:
    """`page` with `items` added at the end of their areas; `page` "" starts the month."""
    if is_plain(page):
        raise DraftError("the month file still has the old layout: publish the reformat first "
                         "(`pixi run requests -- --reformat`)")
    folds = _folds(page)
    for i in items:
        folds.setdefault(areas[i.key], []).append(i.folded(repo))
    return render_month(header, folds)
