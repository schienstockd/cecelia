"""Methods audit check — a changed input makes a methods audit stale (`docs/todo/METHODS_CODE_AUDIT_PLAN.md`).

A methods audit (`docs/validation/runs/*-methods-audit-*.md`) says that a step's Methods text matches
the code it read, and records a hash per function, spec field and dependency pin it read. This check
names every audit whose recorded input the staged diff changes, so the session changing the step
re-reads the text in the same PR. An audit that was already stale before the diff is not repeated;
`scripts/methods_audit_stale.py` lists those, and holds the hashing. Advisory; never blocks.
"""
from __future__ import annotations

import fnmatch
import importlib.util
import tempfile
import time
import typing as _t
from dataclasses import dataclass, field
from pathlib import Path

from .git_context import git_output as _git_output
from .git_context import parse_diff, repo_root
from .log import append_event

_TITLE = "Methods audit check"
_SCRIPT = "scripts/methods_audit_stale.py"
_CHECKOUT = Path(__file__).resolve().parents[3]   # this code's own, not the repo the cwd is in


@dataclass(frozen=True)
class StaleAudit:
    task: str
    entry: str
    refs: list[str] = field(default_factory=list)


def _stale_script() -> _t.Any:
    spec = importlib.util.spec_from_file_location("methods_audit_stale", _CHECKOUT / _SCRIPT)
    mod = importlib.util.module_from_spec(spec)   # type: ignore[arg-type]
    spec.loader.exec_module(mod)   # type: ignore[union-attr]
    return mod


def _show(spec: str) -> str | None:
    return _git_output("show", spec, errors="replace")


def stale_from(touched: _t.Collection[str], entries: _t.Collection[str],
               show: _t.Callable[[str], str | None] = _show) -> list[StaleAudit]:
    """The audits among `entries` with an input that the staged version of a `touched` file moved off
    its recorded hash. Both sides are read through git (`:path`, `HEAD:path`): unstaged edits are not
    in this commit."""
    mas = _stale_script()
    out = []
    with tempfile.TemporaryDirectory() as tmp:
        roots = {":": Path(tmp) / "staged", "HEAD:": Path(tmp) / "head"}

        def hash_at(side: str, ref: str) -> str | None:
            rel = mas.ref_file(ref)
            path = roots[side] / rel
            if not path.exists():
                text = show(side + rel)
                if text is None:
                    return None
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_text(text, encoding="utf-8")   # MAINT-EXEMPT: temp dir, gone after the check
            try:
                return mas.input_hash(roots[side], ref)
            except (SyntaxError, ValueError):   # a file that doesn't parse, on either side
                return None

        for entry in sorted(entries):
            text = show(":" + entry)
            if text is None:
                continue
            page = Path(tmp) / "entry.md"
            page.write_text(text, encoding="utf-8")   # MAINT-EXEMPT: temp dir, gone after the check
            task, rows = mas.read_entry(page)
            moved = []
            for recorded, ref in rows:
                if mas.ref_file(ref) in touched:
                    now = hash_at(":", ref)
                    if now != recorded and now != hash_at("HEAD:", ref):
                        moved.append(ref)
            if moved:
                out.append(StaleAudit(task, entry, moved))
    return out


def _staged_entries() -> list[str]:
    folder, pattern = _stale_script().ENTRIES_GLOB.rsplit("/", 1)
    files = (_git_output("ls-files", "--", folder, cwd=str(repo_root())) or "").splitlines()
    return [f for f in files if fnmatch.fnmatch(f.rsplit("/", 1)[-1], pattern)]


def format_section(stale: _t.Sequence[StaleAudit], checked: int) -> str:
    if not stale:
        return (f"_{_TITLE}: run — {checked} audit(s), none made stale_" if checked
                else f"_{_TITLE}: skipped — no methods audit_")
    lines = [f"_{_TITLE} (evidence):_", ""]
    lines += [f"- audit stale: `{a.task}`, re-run C1/C2 — changed: {', '.join(f'`{r}`' for r in a.refs)} "
              f"(`{a.entry}`)." for a in stale]
    lines += ["", "Re-read the step's Methods text and tips against the new code, correct what no longer holds, then "
                  f"record the new hashes in the entry (`python {_SCRIPT} --hash <ref>…`).", "", f"_{_TITLE}: run_"]
    return "\n".join(lines)


def run_methods_audit_check(
    diff: str,
    *,
    entries: _t.Collection[str] | None = None,
    show: _t.Callable[[str], str | None] = _show,
    pr: str | None = None,
    commit: str | None = None,
    branch: str | None = None,
) -> str:
    """Check the staged diff, emit one `methods_audit_check_run` event, return the markdown section."""
    start = time.monotonic()
    entries = _staged_entries() if entries is None else entries
    stale = stale_from({fd.path for fd in parse_diff(diff)}, entries, show)
    append_event(
        "methods_audit_check_run",
        {"audits_checked": len(entries), "warnings_emitted": len(stale),
         "findings": [{"task": a.task, "path": a.entry, "refs": a.refs} for a in stale],
         "duration_s": round(time.monotonic() - start, 3)},
        pr=pr, commit=commit, branch=branch,
    )
    return format_section(stale, len(entries))
