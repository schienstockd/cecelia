"""Which parts of a Bash command are text, not commands: heredoc bodies, quoted runs, comments.

The Bash guards read a command as text to find its `cd`, `git commit` and `gh pr` steps
(`.claude/hooks/check_commit_recital.py`, `worktree_cd_guard`). Each `mask_*` returns `command` with those
parts blanked to `_`, the same length, so an offset in the result still indexes the original. A regex
reading, not a parser: a heredoc is only blanked when its closing word is there.
"""
from __future__ import annotations

import re

#: A heredoc: its `<<WORD` line, and its body up to the line that is WORD alone.
_HEREDOC = re.compile(r"((?<!<)<<-?[ \t]*(['\"]?)(\w+)\2[^\n]*\n)(.*?)(?=^[ \t]*\3[ \t]*$)", re.S | re.M)
#: An escaped character, a quoted run, or a comment, whichever starts first.
_QUOTED = re.compile(r"""\\.|\$'(?:\\.|[^'\\])*'|'[^']*'|"(?:\\.|[^"\\])*"|(?<![^\s;&|(])\#[^\n]*""", re.S)


def join_continued_lines(command: str) -> str:
    """`command` with its backslash-newlines removed, in quotes and heredocs too: `$(git \\⏎ commit)` and
    `bash <<EOF` run what they hold. Kept where joining would hide the next line: after a comment, and
    before a heredoc's closing word. Offsets shift, so join before finding any step."""
    keep = {m.end() - 1 for m in _QUOTED.finditer(mask_heredocs(command)) if m[0][0] == "#"}
    keep |= {m.end() - 2 for m in _HEREDOC.finditer(command)}
    return re.sub(r"(?<!\\)((?:\\\\)*)\\\n", lambda m: m[0] if m.end() - 2 in keep else m[1], command)


def mask_heredocs(command: str) -> str:
    """Heredoc bodies blanked."""
    return _HEREDOC.sub(lambda m: m[1] + "_" * len(m[4]), command)


def mask_comments(command: str) -> str:
    """Heredoc bodies and comments blanked, quoted text kept."""
    return _QUOTED.sub(lambda m: "_" * len(m[0]) if m[0][0] == "#" else m[0], mask_heredocs(command))


def mask_quoted(command: str) -> str:
    """Everything the shell reads as text blanked: heredoc bodies, comments, quoted runs."""
    return _QUOTED.sub(lambda m: "_" * len(m[0]), mask_heredocs(command))
