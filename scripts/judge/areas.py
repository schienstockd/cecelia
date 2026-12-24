"""The areas of the code, one table: the rows of the public week chart (`week_chart.py`) and the `area:` label of an
issue, whose bugs one fix session takes together (docs/todo/ISSUE_FILING_PLAN.md D5).

A path takes the first rule that matches, so the finer ones come first. Each names the chart's row it belongs to,
so the two can't disagree. A file no rule matches is `other`.
"""
from __future__ import annotations

import re

OTHER = "other"
#: (issue area, chart row, pattern on the lowercased `path`, a line break and the issue's title). The title only
#: splits one file that holds two areas.
FINE: tuple[tuple[str, str, str], ...] = (
    ("Smoothing", "Images & import", r"^.*smooth"),
    ("Tissue detection", "Images & import", r"^.*tissue"),
    ("Drift correction", "Images & import", r"^.*drift|^.*correction_utils.*\n.*\bdrift"),
    ("AF correction", "Images & import", r"^.*(?:correction_utils|af_?correct)"),
    ("Behaviour states", "Segmentation & tracking", r"^.*(?:tasks/behaviour/|hmm_|motif)"),
    ("Methods text", "Agents & AI", r"^.*/ai/methods_"),
    ("Segmentation & tracking", "Segmentation & tracking", r"^app/src/tracking/"),
    ("Tasks & app shell", "Tasks & app shell", r"^frontend/src/tasks/"),
)
#: The chart's rows, in the order a tie is broken; the order of the patterns matters too (`plot` in a gating file is
#: still gating).
RULES: tuple[tuple[str, str], ...] = (
    ("Release & install", r"^pixi\.(toml|lock)$|installer|constructor|docs/(install|releasing|shipping|milestones)\.md"
                          r"|changelogsection|^\.github/workflows/release|^install\.(sh|ps1)$|citation\.cff"),
    ("Dev process", r"effectiveness/|^scripts/judge/|^\.claude/|^\.githooks/|^\.github/|docs/ai-assist/|docs/dev\.md"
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
_FINE_RX = tuple((label, row, re.compile(rx)) for label, row, rx in FINE)
_ROW_RX = tuple((a, a, re.compile(rx)) for a, rx in RULES)


def _match(path: str, title: str = "") -> tuple[str, str] | None:
    path = path.lower()
    said = f"{path}\n{title.lower()}"
    return next(((label, row) for table, text in ((_FINE_RX, said), (_ROW_RX, path))
                 for label, row, rx in table if rx.search(text)), None)


def chart_area(path: str) -> str | None:
    """The chart row of a file; None when no rule matches."""
    return (_match(path) or (None, None))[1]


def title_area(title: str) -> str | None:
    """The chart row a PR's title speaks for. Not by the finer rules: they are written for paths, and a word like
    `tissue` in a title says little."""
    return next((row for _, row, rx in _ROW_RX if rx.search(title.lower())), None)


def issue_area(path: str | None, title: str = "") -> str:
    """The area of an issue about `path`."""
    return (_match(path, title) or (OTHER,))[0] if path else OTHER


def label(area: str) -> str:
    return f"area: {area}"


#: Every area by its label.
LABELS = {label(a): a for a in [*(a for a, _, _ in (*_FINE_RX, *_ROW_RX)), OTHER]}
