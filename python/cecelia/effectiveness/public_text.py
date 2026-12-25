"""Text bound for a public GitHub page, made safe: the one scrubber + backstop for prose written from
local records. Used by the judge's issues (`scripts/judge/issues.py`) and the PR
`## Request` block (`request_block`).

`defuse` rewrites what can be rewritten (`@name` and `#N` into code spans, home paths to `~`, uids
to `<uid>`; with `strict`, IPs, session ids, `~/` paths and bare PR numbers too), and `leaks` is the
backstop: anything it still finds means the text is not published.
"""
from __future__ import annotations

import os
import pathlib
import re
import tomllib
import typing as _t

CODE_SPAN = re.compile(r"(```.*?```|`[^`\n]*`)", re.S)
MENTION = re.compile(r"(?<![\w`])@[A-Za-z0-9][\w-]*(?:/[\w.-]+)?")
#: What closes an issue on GitHub when the PR description, or a commit that reaches main, says it.
CLOSES = re.compile(r"\b(fix(?:es|ed)?|close[sd]?|resolve[sd]?)(\s*:?\s+)"
                    r"(?:(?:[\w.-]+/[\w.-]+)?#|GH-|https://github\.com/[\w.-]+/[\w.-]+/issues/)(\d+)\b", re.I)
ISSUE_REF = re.compile(r"(?<![\w&`])(?:[\w.-]+/[\w.-]+)?#\d+\b|\bGH-\d+\b")
HOME = re.compile(r"(?:/home/|/Users/|[A-Za-z]:\\Users\\)[^/\\\s`]+")
IPV4 = re.compile(r"(?<![\w.])(?:(?:25[0-5]|2[0-4]\d|1?\d?\d)\.){3}(?:25[0-5]|2[0-4]\d|1?\d?\d)(?!\w|\.\w)")   # a sentence's full stop isn't part of it
SESSION_ID = re.compile(r"\b[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}\b")
TILDE_PATH = re.compile(r"(?<![\w/])~[/\\](?:[^\s`'\")\]]*[^\s`'\")\].,;:!?])?")   # a sentence's full stop stays
#: An absolute path of two or more segments outside home (`/mnt/staging/<lab>/…`, `/media/<user>/…`):
#: share, drive and collaborator names. Not a URL's path (after `host/`) or a `~/` path.
ROOT_PATH = re.compile(r"(?<![\w.:/~<>])/[\w.-]+/(?:[^\s`'\")\]]*[^\s`'\")\].,;:!?])?")
#: A link: a scheme (`https://`, `smb://`, any case), `www.`, or a bare host on a common web TLD
#: (`cecelia.readthedocs.io/…`; a file name such as `x.py` or `README.md` is not one).
_TLD = r"(?:com|org|net|io|edu|gov|ac|au|uk|de|ch|nl|fr|eu|us|ca|jp|cn|ai|dev|app|co|info|me|ly|be|se|no|dk|nz)"
URL = re.compile(rf"(?:\b[a-z][a-z0-9+.-]*://|\bwww\.|(?<![@\w.-])[a-z0-9-]+(?:\.[a-z0-9-]+)*\.{_TLD}\b(?=/|[\s,;:!?)]|\.?$))"
                 r"(?:[^\s`'\"<>)\]]*[^\s`'\"<>)\].,;:!?])?", re.I)
#: A quoted path, whole: a folder name with a space in it is one path, not a path and some words.
QUOTED_PATH = re.compile(r"""(['"])(?:~[/\\]|/[\w.-]+/)[^'"\n]*\1""")
_BARE_NUMBER = re.compile(r"(?<![\w.#/<-])(\d{2,5})(?![\w%/>-]|\.\w)")
_LINK_WORDS = frozenset({"is", "has", "was", "still", "just", "got", "now"})
_PR_WORD = re.compile(r"prs?|pull|ci|merged?|merges|merging|landed|rebased?|conflicts?|checks?|fails?|failing|failed|red|green")
EMAIL = re.compile(r"[\w.+-]+@[A-Za-z0-9-]+(?:\.[A-Za-z0-9-]+)*\.[A-Za-z]{2,}")
#: The hidden reminders Claude Code adds to a typed prompt.
REMINDER = re.compile(r"<system-reminder>.*?</system-reminder>", re.S)
#: The tags Claude Code puts round text pasted into a prompt, and what stands in for a paste.
PASTE_TAG = re.compile(r"</?pasted_content[^>]*>")
PASTED = "[pasted]"
_PASTE_BLOCK = re.compile(r"<pasted_content[^>]*>.*?(?:</pasted_content[^>]*>|\Z)", re.S)
_UID = re.compile(r"[A-Za-z0-9]{6}")
#: The agent app's projects dir (the dev config's) when `CECELIA_AGENT_APP_PROJECTS` is unset.
DEFAULT_AGENT_APP_PROJECTS = "~/cecelia-feijoa/projects"


def agent_app_projects() -> pathlib.Path:
    """The projects dir agent runs and the judge read: `CECELIA_AGENT_APP_PROJECTS`, else
    `DEFAULT_AGENT_APP_PROJECTS`."""
    return pathlib.Path(os.environ.get("CECELIA_AGENT_APP_PROJECTS") or DEFAULT_AGENT_APP_PROJECTS).expanduser()


def known_uids(projects: pathlib.Path | None) -> set[str]:
    """Project, set and image uids under one projects dir (`{projects}/{proj}/1/{uid}`); empty when
    it is None or missing. A caller with more than one dir unions the sets."""
    if projects is None or not projects.is_dir():
        return set()
    names = {p.name for p in projects.glob("*")} | {p.name for p in projects.glob("*/1/*")}
    return {n for n in names if _UID.fullmatch(n)}


def configured_projects(config: pathlib.Path) -> pathlib.Path | None:
    """`[dirs] projects` in the Cecelia config dir `config` (`custom.toml`), or None."""
    try:
        with open(config / "custom.toml", "rb") as f:
            p = tomllib.load(f).get("dirs", {}).get("projects")
    except (OSError, tomllib.TOMLDecodeError):
        return None
    return pathlib.Path(p).expanduser() if isinstance(p, str) and p.strip() else None


def local_uids(repo: str | os.PathLike | None = None) -> set[str]:
    """Every uid this machine knows: the dev config's projects dir (`config_dir` via `repo`'s
    `.env`, `configured_projects`) and the agent app's (`agent_app_projects`)."""
    from cecelia.utils.loopback import config_dir   # lazy: loopback pulls in ssl/urllib
    return known_uids(configured_projects(pathlib.Path(config_dir(repo)))) | known_uids(agent_app_projects())


#: What a path becomes: `defuse(strict=True)` and `no_local_paths`.
PATH_PLACEHOLDER = "<path>"


def no_local_paths(text: str) -> str:
    """Home paths (`/home/<user>/…`, `/Users/…`, `C:\\Users\\…`) and `~/` paths → `PATH_PLACEHOLDER`,
    and nothing else (`defuse` also rewrites `@name`, `#N` and uids, which a committed file keeps): a
    committed file or a PR body names repo-relative paths only. Used by the effectiveness rollup and
    the judge."""
    return TILDE_PATH.sub(PATH_PLACEHOLDER, HOME.sub("~", text))


def hide_pastes(text: str) -> str:
    """Each pasted block, tags and text, → `PASTED`: a paste is someone else's words (a reply, a
    report), not the ask. `codrive_record` keeps the text and swaps only the tags (`PASTE_TAG`)."""
    return _PASTE_BLOCK.sub(PASTED, text)


def _pr_numbers(text: str, pr_max: int | None) -> list[re.Match]:
    """Bare PR numbers: 2–5 digits, at most `pr_max` (the newest PR known, when known), right next to
    a PR word in the same sentence: the word before (`pr 2625`, `prs 12 and`), or the word after,
    skipping one `is`/`has`/`was`/`still` (`2625 ci is red`, `1906 has merge conflicts`,
    `1910 merged`). A count, a pixel size or a year has no such neighbour (`512 px`, `1024 cells
    merged` — the noun sits between — `in 2025`)."""
    out = []
    word = lambda w: w.strip(",;:()'\"").lower()   # noqa: E731
    for m in _BARE_NUMBER.finditer(text):
        n = int(m[1])
        if n < 1 or (pr_max is not None and n > pr_max):
            continue
        before = re.split(r"[.!?\n]", text[:m.start()])[-1].split()[-1:]
        after = [word(w) for w in re.split(r"[.!?\n]", text[m.end():])[0].split()[:2]]
        if after and after[0] in _LINK_WORDS:
            after = after[1:]
        if any(_PR_WORD.fullmatch(word(w)) for w in before + after[:1]):
            out.append(m)
    return out


_SIX = re.compile(r"(?<![\w<])[A-Za-z0-9]{6}(?![\w>])")


def _is_uid_like(t: str) -> bool:
    """A six-character token that looks like a Cecelia uid no local projects dir knows (data on
    another machine): a digit with both cases (`Qx7Lm2`), or two lower→upper turns (`jFWePN`). Words
    such as `GitHub` or `OpenAI` have one turn and no digit."""
    turns = len(re.findall(r"[a-z][A-Z]", t))
    mixed = bool(re.search(r"\d", t) and re.search(r"[a-z]", t) and re.search(r"[A-Z]", t))
    return mixed or turns >= 2


def _uid_like(text: str) -> list[str]:
    return [t for t in _SIX.findall(text) if _is_uid_like(t)]


def show_tags(text: str) -> str:
    """`text` with every `<` outside code escaped: GitHub drops a tag it doesn't know, so a placeholder
    (`<path>`, `<uid>`) or a quoted `<name>` would vanish from the page."""
    parts = CODE_SPAN.split(text)
    parts[::2] = [p.replace("<", "&lt;") for p in parts[::2]]
    return "".join(parts)


def closes(body: str) -> set[int]:
    """The issues a PR's description closes: not one named in code or in a quoted line."""
    own = "\n".join(ln for ln in "".join(CODE_SPAN.split(body or "")[::2]).splitlines() if not ln.lstrip().startswith(">"))
    return {int(m[3]) for m in CLOSES.finditer(own)}


def quiet_closing(text: str) -> str:
    """`text` with no `fixes #N` GitHub would act on: `fixes issue N`. For quoted prose (a review, a finding, an
    agent's summary) that goes in a commit message or a PR description."""
    return CLOSES.sub(r"\1\2issue \3", text or "")


def defuse(text: str, uids: _t.Collection[str] = (), *, strict: bool = False, pr_max: int | None = None) -> str:
    """Prose safe for a public body: `@name` and `#N` outside code go inside a code span, where GitHub
    neither notifies nor cross-links; home paths become `~`; uids become `<uid>`. `strict` (the
    request ledger) also turns IPv4 addresses into `<host>`, session ids into `<session>`, `~/` paths
    and absolute paths (`ROOT_PATH`) into `<path>`, links (`URL`) into `<link>`, bare PR numbers (`_pr_numbers`, up to `pr_max`) into `<pr>`, and uid-shaped tokens
    no projects dir knows (`_is_uid_like`: a lab-box or deleted project) into `<uid>`."""
    if strict:   # first: a link's `@name`, `#N` or uid is part of the link, not left behind it
        text = URL.sub("<link>", text or "")
    parts = CODE_SPAN.split(text or "")
    for i in range(0, len(parts), 2):   # even parts are outside code
        parts[i] = ISSUE_REF.sub(lambda m: f"`{m[0]}`", MENTION.sub(lambda m: f"`{m[0]}`", parts[i]))
    out = HOME.sub("~", "".join(parts))
    for u in uids:
        out = re.sub(rf"\b{re.escape(u)}\b", "<uid>", out)
    if strict:
        out = QUOTED_PATH.sub(lambda m: f"{m[1]}<path>{m[1]}", out)
        out = TILDE_PATH.sub(PATH_PLACEHOLDER, SESSION_ID.sub("<session>", IPV4.sub("<host>", out)))
        out = ROOT_PATH.sub(PATH_PLACEHOLDER, out)
        out = _SIX.sub(lambda m: "<uid>" if _is_uid_like(m[0]) else m[0], out)
        for m in reversed(_pr_numbers(out, pr_max)):
            out = out[:m.start(1)] + "<pr>" + out[m.end(1):]
    return out


def leaks(text: str, uids: _t.Collection[str] = (), *, strict: bool = False, pr_max: int | None = None) -> list[str]:
    """The backstop: what a filled body still carries that it mustn't. Any hit and it isn't published.
    `strict` (the request ledger): also IPv4 and email addresses, session ids, `~/` paths, bare PR
    numbers, and uid-shaped tokens (`_uid_like`; strict `defuse` rewrites them). Off for the judge's bodies,
    which quote loopback addresses as code facts."""
    prose = CODE_SPAN.sub("", text)
    found = [f"mention {m}" for m in MENTION.findall(prose)] + [f"reference {m}" for m in ISSUE_REF.findall(prose)]
    found += [f"home path {m}" for m in HOME.findall(text)]
    found += [f"uid {u}" for u in uids if re.search(rf"\b{re.escape(u)}\b", text)]
    if strict:
        found += [f"address {m}" for m in IPV4.findall(text)] + [f"email {m}" for m in EMAIL.findall(text)]
        found += [f"session {m}" for m in SESSION_ID.findall(text)] + [f"path {m}" for m in TILDE_PATH.findall(text)]
        found += [f"path {m}" for m in ROOT_PATH.findall(text)] + [f"link {m}" for m in URL.findall(text)]
        found += [f"pr number {m[1]}" for m in _pr_numbers(text, pr_max)] + [f"uid-like {t}" for t in _uid_like(text)]
    return found
