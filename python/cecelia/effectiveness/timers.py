"""`pixi run install-timers` — install the judge's systemd user units as links into its worktree.

The units under `scripts/judge/systemd/` run code from the judge's own worktree
(`state.judge_worktree()`), which `cron_pass.sh` resets to `origin/main` before each pass. A
copy in `~/.config/systemd/user` stays as it was the day it was copied, so every PR that changed a
schedule needed a hand copy afterwards. A link into the worktree follows main instead: the reset
changes the file, and `cron_pass.sh` reloads systemd after it.

Each `*.service` / `*.timer` in the worktree's `scripts/judge/systemd/` is linked by name, replacing a
copy or an old link (a drop-in folder such as `weekly-judge.service.d/` is left alone). A link into
that folder whose unit main removed is retired: `stop`, `disable`, unlink (only links into it, never
another broken link). Then `systemctl --user daemon-reload` and `enable --now` every timer.
`--links-only` (the sync after each reset, `cron_pass.sh`) stops after the reload: a timer the
maintainer disabled by hand stays off, and a new one waits for a run without it. Safe to run again.
Linux + systemd only, like the units themselves.

Design: docs/todo/PARK_RELEASE_PLAN.md → P2, docs/todo/NIGHT_SCHEDULER_PLAN.md (retiring); install steps in
scripts/judge/systemd/README.md.
"""
from __future__ import annotations

import argparse
import os
import pathlib
import shutil
import subprocess
import sys
import typing as _t

from cecelia.effectiveness.state import judge_worktree

Runner = _t.Callable[..., subprocess.CompletedProcess]

UNITS_SUBDIR = pathlib.Path("scripts") / "judge" / "systemd"


def user_unit_dir() -> pathlib.Path:
    base = os.environ.get("XDG_CONFIG_HOME") or str(pathlib.Path.home() / ".config")
    return pathlib.Path(base) / "systemd" / "user"


def unit_files(worktree: pathlib.Path) -> list[pathlib.Path]:
    folder = worktree / UNITS_SUBDIR
    return sorted(p for p in folder.iterdir() if p.suffix in (".service", ".timer") and p.is_file()) if folder.is_dir() else []


def link_units(units: _t.Sequence[pathlib.Path], dest: pathlib.Path, *, dry_run: bool = False,
               out: _t.TextIO = sys.stdout) -> list[str]:
    """Point `dest/<name>` at each unit; returns the names whose entry changed."""
    changed = []
    for unit in units:
        target = dest / unit.name
        if target.is_symlink() and target.resolve() == unit.resolve():   # resolve: Windows readlink adds \\?\ and short names
            continue
        was = "link" if target.is_symlink() else "copy" if target.exists() else "none"
        print(f"  {'would link' if dry_run else 'link'}  {unit.name} ({was} → {unit})", file=out)
        changed.append(unit.name)
        if dry_run:
            continue
        dest.mkdir(parents=True, exist_ok=True)
        if target.is_symlink() or target.exists():
            target.unlink()
        target.symlink_to(unit)
    return changed


def retired_links(worktree: pathlib.Path, dest: pathlib.Path) -> list[pathlib.Path]:
    """Links in `dest` into the worktree's units folder whose unit is gone (main removed it)."""
    folder = (worktree / UNITS_SUBDIR).resolve()
    out = []
    for link in sorted(dest.iterdir()) if dest.is_dir() else []:
        if not link.is_symlink() or link.suffix not in (".service", ".timer"):
            continue
        target = pathlib.Path(os.readlink(link))
        target = target if target.is_absolute() else link.parent / target
        try:   # samefile, not ==: Windows' readlink adds \\?\ and short names
            into = target.parent.samefile(folder)
        except OSError:   # its folder is gone too: not ours to judge
            into = False
        if into and not target.exists():
            out.append(link)
    return out


def install(worktree: pathlib.Path | None = None, dest: pathlib.Path | None = None, *, dry_run: bool = False,
            links_only: bool = False, run: Runner = subprocess.run, out: _t.TextIO = sys.stdout) -> int:
    worktree = worktree or judge_worktree()
    units = unit_files(worktree)
    if not units:
        print(f"install-timers: no units under {worktree / UNITS_SUBDIR}; create the judge worktree first "
              "(scripts/judge/systemd/README.md → Install)", file=out)
        return 2
    systemctl = shutil.which("systemctl")
    if systemctl is None and not dry_run:
        print("install-timers: no systemctl on this machine", file=out)
        return 2
    dest = dest or user_unit_dir()
    link_units(units, dest, dry_run=dry_run, out=out)
    gone = retired_links(worktree, dest)
    timers = [u.name for u in units if u.suffix == ".timer"]
    if dry_run:
        for link in gone:
            print(f"  would retire  {link.name} (removed on main)", file=out)
        print(f"  would daemon-reload{'' if links_only else ' and enable --now ' + ' '.join(timers)}", file=out)
        return 0
    for link in gone:   # stop before the link goes, while systemd still knows the unit
        for cmd in ("stop", "disable"):
            run([systemctl, "--user", cmd, link.name], capture_output=True, text=True, encoding="utf-8", check=False)
        link.unlink()
        print(f"  retired  {link.name} (removed on main)", file=out)
    for cmd in (["daemon-reload"], *([] if links_only else [["enable", "--now", *timers]])):
        proc = run([systemctl, "--user", *cmd], capture_output=True, text=True, encoding="utf-8", check=False)
        if proc.returncode != 0:
            print(f"install-timers: systemctl --user {cmd[0]} failed: {(proc.stderr or proc.stdout).strip()[:300]}", file=out)
            return 1
    print(f"installed {len(units)} units as links into {worktree}"
          + ("" if links_only else f"; timers on: {' '.join(timers)}"), file=out)
    return 0


def main(argv: _t.Sequence[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--dry-run", action="store_true", help="say what would change, change nothing")
    ap.add_argument("--links-only", action="store_true", help="link, retire and reload; enable nothing")
    args = ap.parse_args(argv)
    return install(dry_run=args.dry_run, links_only=args.links_only)


if __name__ == "__main__":
    sys.exit(main())
