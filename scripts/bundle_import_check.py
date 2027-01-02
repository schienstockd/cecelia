"""Do the MCP servers start from a release bundle alone?

    python scripts/bundle_import_check.py <root>       # a bundle unpacked at <root>, or a copy of one
    python scripts/bundle_import_check.py --tar-args   # the release's tar arguments, one per line

The release leaves folders out (`--exclude` in `.github/workflows/release.yml`), and a server importing
from one starts in a checkout and dies in an install. The import runs in a fresh process with only
`<root>/python` and `<root>/mcp` on the path. The environment's editable install of `cecelia` would
supply a missing folder from a checkout, so its import finder is dropped, and every loaded module has
to come from `<root>`. Needs the pixi environment (the `mcp` package).

Run by `scripts/bundle_check.sh` on the bundle it unpacked, and by `mcp/tests/test_bundle_imports.py`.
"""
from __future__ import annotations

import importlib
import os
import subprocess
import sys
from pathlib import Path

WORKFLOW = Path(__file__).resolve().parents[1] / ".github" / "workflows" / "release.yml"
TAR = "tar -czf out/cecelia.tar.gz"
SERVERS = ("cecelia_mcp.server", "cecelia_mcp.autonomous_server")
PACKAGES = ("cecelia", "cecelia_mcp")


def tar_args(workflow: Path = WORKFLOW) -> list[str]:
    """What the release hands `tar` after the archive name: the `--exclude=…` options and the paths."""
    args, reading = [], False
    for line in workflow.read_text(encoding="utf-8").splitlines():
        if not reading and TAR not in line:
            continue
        line = line if reading else line.split(TAR, 1)[1]
        reading = True
        args += line.rstrip().removesuffix("\\").split()
        if not line.rstrip().endswith("\\"):
            break
    if not args:
        raise ValueError(f"no `{TAR}` in {workflow}")
    return args


def excluded(args: list[str]) -> list[str]:
    """The folders left out, repo-relative with forward slashes."""
    return [a.removeprefix("--exclude=") for a in args if a.startswith("--exclude=")]


def check(root: Path) -> str:
    """Import both servers from `root` in a fresh process. What went wrong, or "" when they start."""
    path = os.pathsep.join(str(root / d) for d in ("python", "mcp"))
    env = {**os.environ, "PYTHONPATH": path, "PYTHONDONTWRITEBYTECODE": "1",
           "CECELIA_OBSERVER_NO_PAIR": "1"}   # never pair with a running app
    # -P: without it this script's own folder is on the path too
    p = subprocess.run([sys.executable, "-P", str(Path(__file__).resolve()), "--import-from", str(root)],
                       env=env, cwd=root, capture_output=True, text=True, encoding="utf-8", errors="replace",
                       stdin=subprocess.DEVNULL, timeout=300)
    return "" if p.returncode == 0 else (p.stderr.strip() or f"exit code {p.returncode}")


def _import_from(root: Path) -> None:
    """In the fresh process: import the servers, and fail on a module from outside `root`."""
    sys.meta_path[:] = [f for f in sys.meta_path
                        if not (getattr(f, "__module__", None) or "").startswith("__editable__")]
    for server in SERVERS:
        importlib.import_module(server)
    root = root.resolve()
    outside = []
    for name, mod in sorted(sys.modules.items()):
        if name.split(".")[0] not in PACKAGES:
            continue
        # a folder without `__init__.py` has no file, only the places it was found
        places = [mod.__file__] if getattr(mod, "__file__", None) else list(mod.__path__)
        outside += [f"{name} came from {p}" for p in places if not Path(p).resolve().is_relative_to(root)]
    if outside:
        sys.exit("loaded from outside the bundle:\n" + "\n".join(outside))


def main(argv: list[str]) -> int:
    if argv == ["--tar-args"]:
        print("\n".join(tar_args()))
        return 0
    if len(argv) == 2 and argv[0] == "--import-from":
        _import_from(Path(argv[1]))
        return 0
    if len(argv) != 1 or argv[0].startswith("-"):
        print(__doc__)
        return 2
    wrong = check(Path(argv[0]).resolve())
    print(wrong or f"{' and '.join(SERVERS)} start", file=sys.stderr if wrong else sys.stdout)
    return 1 if wrong else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
