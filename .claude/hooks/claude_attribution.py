#!/usr/bin/env python3
"""Which Claude wrote this commit / PR: the same model + session record `author_stamp()` keeps for
Claude's project writes (#1826), applied to the repo's own history.

The `Co-Authored-By: Claude <model>` trailer and the PR footer are typed by the agent from its
instructions. That gives the display name at best (the PR footer named no model at all), and a
copied or pinned line goes stale the way docs/DEV.md describes. This module records it from the
source instead.

Where the facts come from (measured 2026-10-30, Claude Code 2.1.312):
- A Bash command's env carries `CLAUDECODE=1`, `CLAUDE_CODE_SESSION_ID` and `AI_AGENT`
  (`claude-code_2-1-312_agent`), but NOT the model, and a subagent's env is identical to its
  parent's. Only the PreToolUse event says WHO is calling (`agent_id`).
- The caller's transcript records `message.model` and `version` on every assistant entry.
  `caller_hook.py` (the Cecelia plugin's MCP stamp hook) already reads it, subagent-aware; this
  loads it by path rather than keeping a second reader.

Two halves, both run from `check_commit_recital.py` (which owns the PreToolUse + `commit-msg`
wiring, so no second hook registration is needed):
- **PreToolUse**, on a `git commit` into a cecelia checkout: `record` writes the caller's stamp
  to `<git-dir>/cecelia-claude-author.json` (per worktree). On `gh pr create|edit` with a body, or
  `gh api` on a PR's own endpoint: `unreadable` blocks a body that can't be read as it will be sent (a reply's too), and `pr_body_problem` until it ends with
  `footer(stamp)`, naming the exact line. On `gh pr create`, `record_request` also records the
  ask behind it in the request ledger's local store (nothing is required or published).
- **`commit-msg`**: `stamp_commit_msg` adds `Claude-Model` / `Claude-Code` / `Claude-Session`
  trailers to an agent commit (`CLAUDECODE=1` + a `Co-Authored-By: Claude` trailer). The model
  comes only from a fresh stamp of the same session; without one it's left out, never guessed
  (a subagent's env can't tell its model from the parent's).
  The same stamp corrects a lone Claude `Co-Authored-By` naming another model (`fix_coauthor`).

Fail open everywhere: an attribution bug must never block a commit.
"""
from __future__ import annotations

import importlib.util
import json
import os
import pathlib
import re
import shlex
import sys
import time

_REPO_ROOT = pathlib.Path(__file__).resolve().parents[2]
_CALLER_HOOK = _REPO_ROOT / "mcp" / "cecelia_mcp" / "caller_hook.py"
sys.path.insert(0, str(_REPO_ROOT / "python"))
from cecelia.effectiveness.attribution import (  # noqa: E402
    coauthor_line, footer, reply_line, reply_phrase, trailer_lines)
from cecelia.effectiveness.git_context import git_dir as _git_dir, git_output  # noqa: E402
from cecelia.utils.atomic_io import write_json_atomic  # noqa: E402

STAMP_FILE = "cecelia-claude-author.json"
#: A stamp older than this belongs to some earlier commit command, not this one.
MAX_AGE_S = 600
_COAUTHOR_CLAUDE = re.compile(r"^Co-Authored-By:\s*Claude\b", re.I | re.M)
#: A whole Claude co-author line (Anthropic's address), the one `fix_coauthor` may rewrite.
_COAUTHOR_CLAUDE_LINE = re.compile(r"^Co-Authored-By:\s*Claude\b[^\n]*<noreply@anthropic\.com>[ \t]*$",
                                   re.I | re.M)
_AI_AGENT = re.compile(r"claude-code_(\d+(?:-\d+)+)")

_hook = None


def _caller_hook():
    global _hook
    if _hook is None:
        spec = importlib.util.spec_from_file_location("_cecelia_caller_hook", _CALLER_HOOK)
        _hook = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(_hook)
    return _hook


def caller_stamp(event: dict) -> dict[str, str]:
    """`{model, version, session}` of whoever made this PreToolUse call; unknown fields left out."""
    hook = _caller_hook()
    model, version = hook.transcript_stamp(hook.caller_transcript(event))
    stamp = {"model": model, "version": version, "session": str(event.get("session_id") or "")}
    return {k: v for k, v in stamp.items() if v}


def env_version(env: dict) -> str:
    """The Claude Code version from a Bash command's env (`AI_AGENT=claude-code_2-1-312_agent`)."""
    m = _AI_AGENT.search(env.get("AI_AGENT", ""))
    return m.group(1).replace("-", ".") if m else ""


def record(event: dict, cwd: str | None) -> None:
    """PreToolUse half: leave the caller's stamp where `commit-msg` in that checkout will find it."""
    try:
        git_dir = _git_dir(cwd)
        stamp = caller_stamp(event)
        if git_dir is not None and stamp.get("model"):
            write_json_atomic(git_dir / STAMP_FILE, {**stamp, "at": time.time()})
    except Exception:  # noqa: BLE001 — fail open
        pass


def fresh_stamp(git_dir: pathlib.Path | None, env: dict, now: float) -> dict:
    """The PreToolUse stamp for THIS session's commit, `{}` when there is none, it is another
    session's, or it is older than `MAX_AGE_S`."""
    try:
        stamp = json.loads((git_dir / STAMP_FILE).read_text(encoding="utf-8")) if git_dir else {}
    except (OSError, ValueError):
        return {}
    session = env.get("CLAUDE_CODE_SESSION_ID", "")
    if (isinstance(stamp, dict) and session and stamp.get("session") == session
            and 0 <= now - float(stamp.get("at") or 0) <= MAX_AGE_S):
        return stamp
    return {}


def is_agent_commit(message: str, env: dict) -> bool:
    """Claude Code ran the commit (`CLAUDECODE=1`) and the message declares a Claude co-author."""
    return env.get("CLAUDECODE") == "1" and bool(_COAUTHOR_CLAUDE.search(message))


def trailers(stamp: dict, env: dict) -> list[str]:
    """`Key: value` trailers (`attribution.trailer_lines`) for an agent commit, from `fresh_stamp`
    (the model) and the env (session; version when the stamp has none)."""
    return trailer_lines({"model": stamp.get("model", ""),
                          "version": stamp.get("version", "") or env_version(env),
                          "session": env.get("CLAUDE_CODE_SESSION_ID", "")})


def fix_coauthor(message: str, stamp: dict) -> str:
    """`message` with its Claude co-author line naming the stamp's model. The line is typed from the
    agent's instructions, so a subagent on another model copies its parent's name, and the commit
    would contradict its own `Claude-Model`. Only a message with exactly ONE such line is touched:
    two (a parent and a subagent both credited) can't be told apart."""
    if not stamp.get("model") or len(_COAUTHOR_CLAUDE_LINE.findall(message)) != 1:
        return message
    return _COAUTHOR_CLAUDE_LINE.sub(coauthor_line(stamp), message, count=1)


def stamp_commit_msg(message_path: str, env: dict | None = None) -> None:
    """`commit-msg` half: correct the Claude co-author line (`fix_coauthor`), then add the trailers
    to the message file in place (git's own trailer logic)."""
    env = os.environ if env is None else env
    try:
        path = pathlib.Path(message_path)
        message = path.read_text(encoding="utf-8", errors="replace")
        if not is_agent_commit(message, env):
            return
        stamp = fresh_stamp(_git_dir(None), env, time.time())
        fixed = fix_coauthor(message, stamp)
        if fixed != message:
            path.write_text(fixed, encoding="utf-8")
        lines = trailers(stamp, env)
        if not lines:
            return
        # `--no-divider`: a recital body carries `---` lines, which git otherwise reads as the start
        # of a patch and puts the trailers above
        argv = ["interpret-trailers", "--in-place", "--no-divider", "--if-exists", "replace"]
        for line in lines:
            argv += ["--trailer", line]
        git_output(*argv, message_path)
    except Exception:  # noqa: BLE001 — fail open
        pass


#: The rest of a shell segment: up to the next `;`, `&`, `|` or newline that isn't inside quotes, so
#: a PR title "a; b" or a quoted multi-line `--body` stays in its segment. A stray unpaired quote
#: ends the segment there (it then reads as if cut short, never as running on).
SEGMENT_REST = r"""(?:\$'(?:\\.|[^'\\])*'|"(?:\\.|[^"\\])*"|'[^']*'|\\[^\n]|[^;&|\n"'\\])*"""
#: `-R owner/name`, which `gh` takes before or after `pr` / `issue`.
_REPO = r"(?:(?:-R\s*|--repo[=\s]\s*)\S+\s+)?"
#: `gh pr create|edit …` or `gh api …`, up to the next shell separator.
GH_PR_SEGMENT = re.compile(rf"\bgh\s+{_REPO}(?:pr\s+{_REPO}(?:create|edit)|api)\b" + SEGMENT_REST)
#: A PR's own endpoint (`repos/o/r/pulls`, `…/pulls/12`): not its comments or reviews, whose
#: attribution line is the public-reply one (docs/DEV.md → *Agent-authored public replies*).
_PULLS_ENDPOINT = re.compile(r"(?:^|/)pulls(?:/\d+)?/?$")
#: `gh api` flags whose next word is their value, not the endpoint.
_API_VALUE_FLAGS = frozenset({"-X", "--method", "-H", "--header", "-f", "--raw-field", "-F", "--field",
                              "--input", "-q", "--jq", "-t", "--template", "--hostname", "--cache",
                              "-p", "--preview"})


def _read(where: str, path: str) -> str | None:
    try:
        return pathlib.Path(where, os.path.expanduser(path)).read_text(encoding="utf-8")
    except OSError:
        return None


#: Short `gh` flags that take a value, which may be glued on (`-Fbody.md`).
_SHORT_VALUE = re.compile(r"-[FbfRHtX](?=.)")


def _words(segment: str) -> list[str] | None:
    """`segment`'s words, with a flag and its glued value apart (`--body-file=x`, `-Fx`); None when unparseable."""
    try:
        raw = shlex.split(segment)
    except ValueError:
        return None
    out: list[str] = []
    for w in raw:
        if w.startswith("--") and "=" in w:
            out += w.split("=", 1)
        elif _SHORT_VALUE.match(w):
            out += [w[:2], w[2:].removeprefix("=")]
        else:
            out.append(w)
    return out


def _flag(words: list[str], *names: str) -> str | None:
    """The value of the first of these flags in `_words`, None when none is there."""
    return next((nxt for w, nxt in zip(words, [*words[1:], ""]) if w in names), None)


def _api_body(words: list[str], where: str, endpoint_re: re.Pattern = _PULLS_ENDPOINT) -> str | None:
    """The `body` a `gh api` call sets on an endpoint `endpoint_re` matches: `-f/--raw-field body=…`,
    `-F/--field body=…` (`@file` read; `@-` is stdin, unread) or `--input <file.json>`."""
    args = words[2:]
    endpoint = next((w for i, w in enumerate(args)
                     if not w.startswith("-") and not (i and args[i - 1] in _API_VALUE_FLAGS)), "")
    if not endpoint_re.search(endpoint.split("?", 1)[0]):
        return None
    for i, w in enumerate(words):
        nxt = words[i + 1] if i + 1 < len(words) else ""
        if w in ("-f", "--raw-field", "-F", "--field") and nxt.startswith("body="):
            value = nxt[len("body="):]
            if w in ("-F", "--field") and value.startswith("@"):
                return None if value == "@-" else _read(where, value[1:])
            return value
        if w == "--input" and nxt and nxt != "-":
            try:
                body = json.loads(_read(where, nxt) or "null")
            except ValueError:
                return None
            return body.get("body") if isinstance(body, dict) and isinstance(body.get("body"), str) else None
    return None


def _body(segment: str, where: str, endpoint_re: re.Pattern = _PULLS_ENDPOINT) -> str | None:
    """The body a `gh <issue|pr> <verb>` segment sets with `--body` / `--body-file`, or a `gh api`
    segment on an `endpoint_re` endpoint; None when it sets none / can't be read (stdin `-`, an
    unparseable command, a missing file)."""
    words = _words(segment)
    if words is None:
        return None
    if words[1:2] == ["api"]:
        return _api_body(words, where, endpoint_re)
    path = _flag(words, "--body-file", "-F")
    if path is not None:
        return None if path in ("", "-") else _read(where, path)
    return _flag(words, "--body", "-b")


def body_path(segment: str, endpoint_re: re.Pattern = _PULLS_ENDPOINT) -> str | None:
    """The file a PR, issue or reply segment reads its body from, as typed; None when it reads none."""
    words = _words(segment) or []
    if words[1:2] != ["api"]:
        return _flag(words, "--body-file", "-F")
    if not any(endpoint_re.search(w.split("?", 1)[0]) for w in words[2:]):
        return None
    fields = [v for f, v in zip(words, words[1:]) if f in ("-F", "--field") and v.startswith("body=@")]
    return _flag(words, "--input") or (fields[0][len("body=@"):] if fields else None)


def repo_flag(segment: str) -> str | None:
    """The `owner/name` a `gh` segment names with `-R` / `--repo`."""
    return re.sub(r"^(?:https?://)?github\.com/", "", _flag(_words(segment) or [], "-R", "--repo") or "") or None


#: What to do instead, on every refusal below.
OWN_STEP = ("Write the body to a file in its own Bash call, then send it in the next one with literal paths: "
            "`cd /path/to/worktree && gh pr create --title … --body-file /path/to/<branch>.md`.")
#: A command's parts: `$'…'` and `'…'` (nothing expands in them), `"…"`, an escape, an expansion, or one character.
_SHELL_PART = re.compile(r"""\$'(?:\\.|[^'\\])*'|'[^']*'|"(?:\\.|[^"\\])*"|\\.|\$[\w({]|.""", re.S)
_EXPANSION = re.compile(r"(?<!\\)(?:\$[\w({]|`)")


def _expands(segment: str) -> bool:
    """The shell fills in part of `segment` (`$x`, `$(…)`, a backtick) before running it."""
    return any(_EXPANSION.search(p) for p in _SHELL_PART.findall(segment) if not p.startswith(("'", "$'")))


def unreadable(segment: str, where: str | None, endpoint_re: re.Pattern = _PULLS_ENDPOINT) -> str | None:
    """None when this PR, issue or reply segment sets no body, or one the guards can read as it will be sent;
    else why not. `where` None: its folder isn't a literal path."""
    words = _words(segment)
    if words is None:
        return f"this `gh` command can't be read (an unpaired quote). {OWN_STEP}"
    if words[1:2] == ["api"]:
        if not any(endpoint_re.search(w.split("?", 1)[0]) for w in words[2:]):
            return None
        path = body_path(segment, endpoint_re)
        text = next((v for f, v in zip(words, words[1:])
                     if f in ("-f", "--raw-field", "-F", "--field") and v.startswith("body=")), None)
        if path is None and text is None:
            return None
    else:
        creates = GH_PR_CREATE.match(segment) is not None
        if creates and any(w.startswith("--fill") for w in words):
            return f"`--fill` pastes the commit messages into the PR description. {OWN_STEP}"
        path, text = body_path(segment), _flag(words, "--body", "-b")
        if path is None and text is None:
            return f"this PR has no description. {OWN_STEP}" if creates and not {"--web", "-w"} & set(words) else None
    if where is None:
        return f"the folder this runs in isn't a literal path, so its body can't be checked. {OWN_STEP}"
    if path is None:
        return (f"the shell still fills in part of this command (`$…` or a backtick), so its body can't be checked. {OWN_STEP}"
                if _expands(segment) else None)
    if path == "-":
        return f"a body on stdin can't be checked. {OWN_STEP}"
    if "$" in path or "`" in path:
        return f"the body's path (`{path}`) isn't literal, so it can't be checked. {OWN_STEP}"
    if _read(where, path) is None:
        return f"there is no body at `{path}` yet. {OWN_STEP}"
    return None


def pr_body_problem(segment: str, where: str, stamp: dict) -> str | None:
    """None when this `gh pr` / `gh api` segment's PR body names the calling model, else what to add."""
    if not stamp.get("model"):
        return None  # unknown model: nothing to require
    body = _body(segment, where)
    if body is None or footer(stamp) in body:
        return None
    return ("this PR body doesn't name the model that wrote it. End it with this line (it "
            f"replaces the bare Claude Code footer):\n\n{footer(stamp)}\n")


#: Checked before `record_request` imports `request_block` (whose `GH_PR_CREATE` is the same
#: pattern), so the package is loaded only on a create, not on every Bash call the hook sees.
GH_PR_CREATE = re.compile(rf"\bgh\s+{_REPO}pr\s+{_REPO}create\b")


def create_head(segment: str) -> str | None:
    """The branch a `gh pr create` segment names with `--head` / `-H` (`owner:branch` → `branch`)."""
    return (_flag(_words(segment) or [], "--head", "-H") or "").split(":", 1)[-1] or None


def record_request(segment: str, where: str, event: dict) -> None:
    """The request ledger's capture (docs/todo/REQUEST_LEDGER_PLAN.md, decision 2): on a
    `gh pr create` segment, record the ask behind it, `pending`, in the local store
    (`request_block.capture`, `requests/` under `state_dir()`), with the PR's branch (`--head`, else
    the checkout's current branch): only PreToolUse hooks exist, so the PR number is never seen here. Read from the MAIN session's
    transcript (the event's `transcript_path`, also when a subagent runs the create: its own
    transcript has no human prompts). Never touches the PR body, never blocks; fails open."""
    try:
        transcript = event.get("transcript_path")
        if not GH_PR_CREATE.search(segment) or not transcript:
            return
        from cecelia.effectiveness import request_block  # here: an import error fails open too
        from cecelia.effectiveness.git_context import origin_slug
        request_block.capture(pathlib.Path(os.path.expanduser(transcript)),
                              session=str(event.get("session_id") or pathlib.Path(transcript).stem),
                              repo=origin_slug(str(_REPO_ROOT) if repo_flag(segment) else where) or pathlib.Path(where).name,
                              branch=create_head(segment) or git_output("branch", "--show-current", cwd=where) or "",
                              cwd=where)
    except Exception:  # noqa: BLE001 — fail open
        pass


#: Public text under the owner's account other than a PR body: `gh issue|pr comment`,
#: `gh pr review`, `gh issue create|edit`, or `gh api`.
GH_REPLY_SEGMENT = re.compile(
    rf"\bgh\s+{_REPO}(?:(?:issue|pr)\s+{_REPO}comment|pr\s+{_REPO}review|issue\s+{_REPO}(?:create|edit)|api)\b" + SEGMENT_REST)
#: Comment and review endpoints (`issues/5/comments`, `pulls/5/reviews`, `issues/comments/9`,
#: `pulls/5/comments/9/replies`) and an issue's own (`issues`, `issues/5`): not a PR's body.
REPLY_ENDPOINT = re.compile(r"(?:^|/)(?:(?:comments|reviews|replies)(?:/\d+)?|issues(?:/\d+)?)/?$")
_ISSUE_SEGMENT = re.compile(rf"\bgh\s+{_REPO}issue\s+{_REPO}(?:create|edit)\b|(?:^|/)issues(?:/\d+)?/?(?:\s|$)")


def reply_problem(segment: str, where: str, stamp: dict) -> str | None:
    """None when this reply / issue segment's body carries the attribution naming the calling model,
    else what to add. Any repo: the rule covers every public surface under the owner's account."""
    if not stamp.get("model"):
        return None  # unknown model: nothing to require
    body = _body(segment, where, REPLY_ENDPOINT)
    if body is None or reply_phrase(stamp) in " ".join(body.split()):
        return None
    lead = ("this goes out under the owner's GitHub account but doesn't say Claude wrote it, with "
            f"which model: `{reply_phrase(stamp)}`.")
    if _ISSUE_SEGMENT.search(segment):
        return (f"{lead} An issue from a user report ends with the footer in docs/USER_REPORTS.md, "
                "with that model filled in.")
    return (f"{lead} End it with (add `— as was the fix in #<pr>` when there is one):"
            f"\n\n---\n\n{reply_line(stamp)}\n")

