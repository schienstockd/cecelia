"""Text on a GitHub page: what counts as code, and how a `<name>` stays visible.

Standard library only: the Claude hooks import it with the system `python3`, outside the pixi environment.
"""
from __future__ import annotations

import re

CODE_SPAN = re.compile(r"(```.*?```|`[^`\n]*`)", re.S)


def show_tags(text: str) -> str:
    """`text` with every `<` outside code escaped: GitHub drops a tag it doesn't know, so a placeholder
    (`<path>`, `<uid>`) or a quoted `<name>` would vanish from the page."""
    parts = CODE_SPAN.split(text)
    parts[::2] = [p.replace("<", "&lt;") for p in parts[::2]]
    return "".join(parts)
