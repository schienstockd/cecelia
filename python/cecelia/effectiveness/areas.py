"""Which area of Cecelia a PR belongs to, from the files it touched. One definition, for the judge's weekly
chart (`scripts/judge/week_chart.py`) and the request ledger's headings (`request_page`).
"""
from __future__ import annotations

import collections
import pathlib
import re
import typing as _t

from cecelia.effectiveness.git_context import PR_SUBJECT, git_output

#: The areas, in the order a tie is broken. A path (lowercased) takes the first area whose pattern it
#: matches; the order matters (`plot` in a gating file is still gating).
RULES: tuple[tuple[str, str], ...] = (
    ("Release & install", r"^pixi\.(toml|lock)$|installer|constructor|docs/(install|releasing|shipping|milestones)\.md"
                          r"|changelogsection|^\.github/workflows/release|^install\.(sh|ps1)$|citation\.cff"),
    ("Dev process", r"effectiveness/|^scripts/judge/|^\.claude/|^\.githooks/|^\.github/|docs/ai-assist/|docs/dev\.md"
                    r"|recital|judge|park_|request_|worktree|maturity|fixture_accept|test_value|^scripts/"),
    ("Notebooks & HPC", r"notebook|pluto|/hpc/|hpc_|\bhpc\b|slurm|custom_module"),
    ("Agents & AI", r"^mcp/|agent|scratch|cecelia_client|workbench|codrive|observer|claude|/ai/|_ai\b|lablog|lab_log"
                    r"|kiwi"),
    ("Record & checks", r"claim|experiment_design|cohort|stale|provenance|methods|recipe|run_sidecars|run_params"
                        r"|run_usage|/checks?\.|qc/|qc_|/qc\.|severity"),
    ("Populations & clusters", r"gating|gate|pop|cluster|region|rename_value_name|writers/|attr_rule"),
    ("Viewer", r"viewer|movie|overlay|render|landscape|slab|shader|webgpu|screenshot|graph_lines|tracking_api|napari"),
    ("Plots & board", r"plot|canvas|analysis|chart|summary|stats|figure"),
    ("Segmentation & tracking", r"segment|track|measure|label_props|cellpose|denois|shape|motility"),
    ("Images & import", r"import|acq|image|zarr|ome|metadata|channel|calib|bioformats|preview|thumbnail|filebrowser"
                        r"|storage"),
    ("Tasks & app shell", r"task|chain|scheduler|runner|run_log|jobs|modules|settings|navgroups|stores/|utils\.jl"
                          r"|server\.jl|routes|style\.css|app\.vue|main\.ts|appsidebar|appheader|config|sockets"
                          r"|preferences|modulelayout|icon|project|setbar|selectiontable|console|collapsible|guides?/"
                          r"|tips|whatsnew|user-docs/"),
)
AREAS = tuple(a for a, _ in RULES)
_RULES = tuple((a, re.compile(rx)) for a, rx in RULES)
#: Files most PRs touch whatever they are about: they say nothing about the area.
_SKIP = re.compile(r"^changelog\.md$|^docs/inventory/|^docs/todo\.md$|^docs/todo/readme\.md$|^inventory\.md$"
                   r"|^user-docs/readme\.md$|^readme\.md$|^app/src/cecelia\.jl$|^(app|api)/test/(suite|runtests)\.jl$"
                   r"|^docs/(api|ui|architecture|objectmodel|future)\.md$|^docs/ui/primitives\.md$|package(-lock)?\.json$")
#: Where a PR lands when no file or title says anything.
_FALLBACK = "Tasks & app shell"


def file_area(path: str) -> str | None:
    p = path.lower()
    return next((a for a, rx in _RULES if rx.search(p)), None)


def area_of(files: _t.Iterable[dict], title: str = "") -> str:
    """The area a PR sits in: each touched file votes its changed lines (+1) for its area, and the
    title votes as much as all the files together, so it decides between two close areas."""
    votes: collections.Counter = collections.Counter()
    for f in files:
        path = str(f.get("path", ""))
        if _SKIP.search(path.lower()):
            continue
        a = file_area(path)
        if a:
            votes[a] += int(f.get("additions") or 0) + int(f.get("deletions") or 0) + 1
    t = file_area(title)
    if t:
        votes[t] += max(sum(votes.values()), 1)
    if not votes:
        return "Release & install" if any(f.get("path") == "CHANGELOG.md" for f in files) else _FALLBACK
    top = max(votes.values())
    return next(a for a in AREAS if votes[a] == top)


def pr_files(*, repo: str | pathlib.Path, ref: str = "HEAD", by_number: bool = False) -> dict[str, list[dict]]:
    """Each first-parent commit's changed files with their line counts, by commit sha; `by_number`: by
    the PR number its subject names (`git_context.PR_SUBJECT`), the rest left out."""
    log = git_output("log", ref, "--first-parent", "--numstat", "--format=@@%H %s", cwd=str(repo),
                     timeout=120.0) or ""   # the whole history: 10 s on a busy machine
    out: dict[str, list[dict]] = {}
    cur: list[dict] | None = None
    for line in log.splitlines():
        if line.startswith("@@"):
            sha, _, subject = line[2:].partition(" ")
            number = PR_SUBJECT.search(subject)
            cur = None if by_number and not number else out.setdefault((number[1] or number[2]) if by_number else sha, [])
        elif line.strip() and cur is not None:
            parts = line.split("\t", 2)
            if len(parts) != 3:
                continue
            path = re.sub(r"\{[^{}]*=> ([^{}]*)\}", r"\1", parts[2]).replace("//", "/").split(" => ")[-1]
            cur.append({"path": path, "additions": 0 if parts[0] == "-" else int(parts[0]),
                        "deletions": 0 if parts[1] == "-" else int(parts[1])})
    return out
