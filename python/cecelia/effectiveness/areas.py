"""Which area of Cecelia a file, a PR or an issue belongs to. One table (`RULES`), for the judge's weekly chart
(`scripts/judge/week_chart.py`), the request ledger's headings (`request_page`) and the `area:` label of an issue,
whose bugs one fix session takes together (docs/todo/ISSUE_FILING_PLAN.md D5). An issue's area can be finer (`FINE`);
each finer one names the row it belongs to, so the two can't disagree.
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
    ("Dev process", r"effectiveness/|^recital\.json$|^scripts/judge/|^\.claude/|^\.githooks/|^\.github/|docs/ai-assist/|docs/dev\.md"
                    r"|recital|judge|park_|request_|worktree|maturity|fixture_accept|test_value|^scripts/"),
    ("Notebooks & HPC", r"notebook|pluto|/hpc/|hpc_|\bhpc\b|slurm|custom_module"),
    ("Agents & AI", r"^mcp/|agent|scratch|cecelia_client|workbench|codrive|observer|claude|/ai/|_ai\b|lablog|lab_log"
                    r"|kiwi"),
    ("Record & checks", r"claim|experiment_design|cohort|stale|provenance|methods|recipe|run_sidecars|run_params"
                        r"|run_usage|run_checks|/checks?\.|qc/|qc_|/qc\.|severity"),
    ("Populations & clusters", r"gating|gate|pop|cluster|region|rename_value_name|writers/|attr_rule"),
    ("Viewer", r"viewer|movie|titlecard|overlay|render|landscape|slab|shader|webgpu|screenshot|graph_lines|tracking_api|napari"),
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
#: Files most PRs touch whatever they are about: they say nothing about the area.
_SKIP = re.compile(r"^changelog\.md$|^docs/inventory/|^docs/todo\.md$|^docs/todo/readme\.md$|^inventory\.md$"
                   r"|^user-docs/readme\.md$|^readme\.md$|^app/src/cecelia\.jl$|^(app|api)/test/(suite|runtests)\.jl$"
                   r"|^docs/(api|ui|architecture|objectmodel|future)\.md$|^docs/ui/primitives\.md$|package(-lock)?\.json$")
#: Where a PR lands when no file or title says anything.
_FALLBACK = "Tasks & app shell"
#: The area of an issue whose file no rule matches.
OTHER = "other"
#: (issue area, `RULES` row, pattern on the lowercased `path`, a line break and the issue's title). The title only
#: splits one file that holds two areas.
FINE: tuple[tuple[str, str, str], ...] = (
    ("Smoothing", "Images & import", r"^.*smooth"),
    ("Tissue detection", "Images & import", r"^.*tissue"),
    ("Drift correction", "Images & import", r"^.*drift|^.*correction_utils.*\n.*\bdrift"),
    ("AF correction", "Images & import", r"^.*(?:correction_utils|af_?correct)"),
    ("Behaviour states", "Segmentation & tracking", r"^.*(?:(?:src|tasks)/behaviour/|hmm_|motif)"),
    ("Methods text", "Agents & AI", r"^.*/ai/methods_"),
    ("Spatial analysis", "Populations & clusters",
     r"^.*(?:spatial|region_?edge|proximity|cell_?contact|neighbou?r_?graph)"),
    ("Segmentation & tracking", "Segmentation & tracking", r"^app/src/tracking/"),
    ("Tasks & app shell", "Tasks & app shell", r"^frontend/src/tasks/"),
)
_FINE_RX = tuple((label, row, re.compile(rx)) for label, row, rx in FINE)
_ROW_RX = tuple((a, a, re.compile(rx)) for a, rx in RULES)


def _match(path: str, title: str = "") -> tuple[str, str] | None:
    path = path.lower()
    said = f"{path}\n{title.lower()}"
    return next(((label, row) for table, text in ((_FINE_RX, said), (_ROW_RX, path))
                 for label, row, rx in table if rx.search(text)), None)


def file_area(path: str) -> str | None:
    """The area of a file; None when no rule matches."""
    return (_match(path) or (None, None))[1]


def title_area(title: str) -> str | None:
    """The area a PR's title speaks for. Not by the finer rules: they are written for paths, and a word like
    `tissue` in a title says little."""
    return next((row for _, row, rx in _ROW_RX if rx.search(title.lower())), None)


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
    t = title_area(title)
    if t:
        votes[t] += max(sum(votes.values()), 1)
    if not votes:
        return "Release & install" if any(f.get("path") == "CHANGELOG.md" for f in files) else _FALLBACK
    top = max(votes.values())
    return next(a for a in AREAS if votes[a] == top)


def issue_area(path: str | None, title: str = "") -> str:
    """The area of an issue about `path`."""
    return (_match(path, title) or (OTHER,))[0] if path else OTHER


def label(area: str) -> str:
    return f"area: {area}"


#: Every area by its label.
LABELS = {label(a): a for a in [*(a for a, _, _ in (*_FINE_RX, *_ROW_RX)), OTHER]}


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
