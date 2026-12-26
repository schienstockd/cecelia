"""`pixi run ask "<text>"` — hand a bug ask to a background Claude Code session instead of a window.

- `ask "<text>" [--image <file>…] [--clip] [--park]` makes a worktree (`bootstrap-worktree ask-<id>`,
  branch `ask-<id>`), saves any screenshot under `state_dir()/asks/<id>/` (outside every repo), and
  writes a parked record (`park.py`, `ask_kind` `bug`) named by the ask id. Without `--park` it starts
  the session now (`claude --bg -n ask-<id>`); with it, the 20:00 release starts it.
- The session is told the ask, the screenshots by path, which branch to stay on, and park's release
  line (`DEFAULT_MESSAGE`: the whole arc, merge when green, no check-ins). The branch and release
  lines come last, so the request ledger cuts them off and keeps the ask (`request_block`).
- `ask --answer <id> "<text>"` (or `--file <answers.md>`) sends an answer to an ask that stopped on a
  question: the record is parked again with the text and released at once; a session that is busy or
  open in a window gets it at the 20:00 release. The ledger keeps an answer: it is his ask, not boilerplate.

Its row shows in `pixi run agents` and `pixi run recital-console` as `ask-<id>`, flagged `asks` when
it stopped on a question; `park-finish` stops it once its PR merged, and `prune-worktrees` takes the
worktree.

Design: docs/todo/ASK_QUEUE_PLAN.md (P1).
"""
from __future__ import annotations

import argparse
import pathlib
import secrets
import shutil
import subprocess
import sys
import typing as _t

from cecelia.effectiveness import park
from cecelia.effectiveness.git_context import git_output
from cecelia.effectiveness.state import state_dir

Runner = _t.Callable[..., subprocess.CompletedProcess]

#: Clipboard readers, Wayland first: each prints the clipboard's PNG to stdout or fails.
CLIPBOARD = (["wl-paste", "--type", "image/png"], ["xclip", "-selection", "clipboard", "-t", "image/png", "-o"])


def asks_dir() -> pathlib.Path:
    return state_dir() / "asks"


def branch_line(worktree: str, branch: str) -> str:
    """Pins the branch: a brief's phases stay on one branch, and `park.merged` falls back to the
    recorded branch when the session's checkout is gone or detached."""
    return f"Work in {worktree} on branch `{branch}`; don't create another branch."


def save_images(ask_id: str, images: _t.Sequence[str], clip: bool, *, run: Runner = subprocess.run,
                folder: pathlib.Path | None = None) -> list[pathlib.Path]:
    """Copy the screenshots (and the clipboard's image) under `asks/<id>/`; raises ValueError on a
    missing file or an empty clipboard."""
    dest = (folder or asks_dir()) / ask_id
    out = []
    for i, src in enumerate(images, 1):
        p = pathlib.Path(src).expanduser()
        if not p.is_file():
            raise ValueError(f"no such image: {src}")
        dest.mkdir(parents=True, exist_ok=True)
        out.append(pathlib.Path(shutil.copyfile(p, dest / f"{i}{p.suffix.lower() or '.png'}")))
    if clip:
        png = next((proc.stdout for argv in CLIPBOARD if shutil.which(argv[0])
                    for proc in [run(argv, capture_output=True, timeout=10, check=False)]
                    if proc.returncode == 0 and proc.stdout), None)
        if not png:
            raise ValueError("no image on the clipboard (tried wl-paste and xclip)")
        dest.mkdir(parents=True, exist_ok=True)
        (dest / "clip.png").write_bytes(png)
        out.append(dest / "clip.png")
    return out


def ask_prompt(text: str, images: _t.Sequence[pathlib.Path]) -> str:
    """The ask as the session reads it: his text, then each screenshot as `[Image: <path>]` (the
    ledger shows it as `[screenshot]`, as it does a pasted one)."""
    return "\n".join([text.strip(), *(f"[Image: {p}]" for p in images)])


def make_worktree(name: str, *, run: Runner = subprocess.run) -> pathlib.Path | None:
    """`pixi run bootstrap-worktree <name>` beside this checkout (its output shows, it takes a few
    minutes); the worktree's path, or None when it failed."""
    root = git_output("rev-parse", "--show-toplevel")
    if not root:
        print("ask: run it inside a Cecelia checkout", file=sys.stderr)
        return None
    proc = run(["pixi", "run", "bootstrap-worktree", name], cwd=root, check=False)
    path = (pathlib.Path(root).parent / f"cecelia-{name}").resolve()
    return path if proc.returncode == 0 and path.is_dir() else None


def new_ask(text: str, *, images: _t.Sequence[str] = (), clip: bool = False, later: bool = False,
            run: Runner = subprocess.run, folder: pathlib.Path | None = None, out: _t.TextIO = sys.stdout) -> int:
    ask_id = secrets.token_hex(3)
    name = f"ask-{ask_id}"
    try:
        shots = save_images(ask_id, images, clip, run=run)
    except ValueError as e:
        print(f"ask: {e}", file=out)
        return 2
    worktree = make_worktree(name, run=run)
    if worktree is None:
        print(f"ask: couldn't make the worktree for {name}; nothing started", file=out)
        return 1
    rec = {"ask": ask_id, "ask_kind": park.ASK_BUG, "session": "", "name": name, "cwd": str(worktree),
           "worktree": str(worktree), "branch": name, "prompt": ask_prompt(text, shots),
           "message": f"{branch_line(str(worktree), name)} {park.DEFAULT_MESSAGE}",
           "parked_at": park._now(), "releases": []}
    park.save(rec, folder)
    if later:
        print(f"{name}: parked, starts {park.release_when()} (now: `pixi run release`)", file=out)
        return 0
    return park.release(folder, run=run, out=out, only=ask_id)


def find(ref: str, folder: pathlib.Path | None = None) -> dict | None:
    """An ask record by id, `ask-<id>` name, or session id prefix."""
    ref = ref.removeprefix("ask-")
    return next((r for r in park.load(folder) if r.get("ask") and
                 (r["ask"] == ref or r["session"] and r["session"].startswith(ref))), None)


def answer(ref: str, text: str, *, run: Runner = subprocess.run, folder: pathlib.Path | None = None,
           out: _t.TextIO = sys.stdout) -> int:
    rec = find(ref, folder)
    if rec is None:
        print(f"ask: no ask {ref} (`pixi run parked` lists them)", file=out)
        return 1
    park.fill_session(rec, park.background_agents(run) or [], folder)   # started, its id not listed then
    if not rec["session"]:
        print(f"ask: {rec['name']} hasn't started yet, or its session can't be found;"
              f" `claude attach` it instead", file=out)
        return 1
    rec.update(message=text.strip(), parked_at=park._now(), answering=True)
    for old in ("finished", "start_failed", "copies"):   # the last run's, not this one's
        rec.pop(old, None)
    park.save(rec, folder)
    rc = park.release(folder, run=run, out=out, only=park.key(rec))
    if park.waiting(next(r for r in park.load(folder) if park.key(r) == park.key(rec))):
        print(f"{rec['name']}: the answer goes {park.release_when()} (now: `pixi run release`)", file=out)
    return rc


def main(argv: _t.Sequence[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("text", nargs="?", help="the ask, or the answer with --answer")
    ap.add_argument("--image", nargs="+", default=[], metavar="FILE", help="screenshots to show it")
    ap.add_argument("--clip", action="store_true", help="also the image on the clipboard")
    ap.add_argument("--park", action="store_true", help="start it at the next release (20:00 on weeknights), not now")
    ap.add_argument("--answer", metavar="ID", help="answer the ask that stopped on a question")
    ap.add_argument("--file", metavar="MD", help="read the answer from a file")
    args = ap.parse_args(argv)
    if args.answer:
        text = pathlib.Path(args.file).read_text(encoding="utf-8") if args.file else args.text
        if not (text or "").strip():
            ap.error("--answer needs the text or --file")
        return answer(args.answer, text)
    if not (args.text or "").strip():
        ap.error("say what to fix: pixi run ask \"…\"")
    return new_ask(args.text, images=args.image, clip=args.clip, later=args.park)


if __name__ == "__main__":
    sys.exit(main())
