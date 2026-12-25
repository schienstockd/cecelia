"""Effort by area, week by week — the public picture (`docs/ai-assist/AGENT_RECORD.md`) of where the
maintainer's prompts went, the PRs merged in each area of the code, who started each one, and the real
bugs the judge found in them. Published as `week-by-area.svg` (the name the one-week chart had, so its
links still work), with the counts in `effort-by-week-area.csv`.

- **Week**: Monday to Sunday (UTC) of a PR's merge. The week still running is marked `*` and drawn faint.
- **Area**: from the files a PR touched, weighted by changed lines, with its title as one more vote
  (`area_of`). Rules, not a label someone picks: a PR that spans two areas lands in the heavier one.
- **Who started it** (`origin_of`): *maintainer's ask* when the session behind the PR has a typed prompt
  in the request store; *judge brief* when that session worked a judge-review brief (a `fix-…`
  branch, or a brief among its prompts); *judge auto-fix* for a `fix-…` branch with no session
  record (the judge's unattended fixes run headless); *no recorded ask* otherwise. Before the store
  began it isn't known: None, never 0.
- **Prompts**: everything typed in the sessions behind an area's PRs (asks and approvals), each ask
  counted once, in the week and area of its first PR.
- **Real bugs**: each on the first PR from its branch merged after it was logged; unknown before the
  recital began, and *pending* until the judge has had `SETTLE_DAYS` after the week to verify.
- **Ceiling**: the maintainer's cap on Dev process's share of prompts over the last `RECENT_WEEKS` whole
  recorded weeks, from `docs/ai-assist/effort-ceiling.toml`; the row is marked when over it.

`chart.py` draws it beside the other two and publishes all three. Aggregates only: no prompt text,
path, branch or session id. Same data, same bytes.
"""
from __future__ import annotations

import collections
import datetime as _dt
import math
import pathlib
import re
import sys
import typing as _t

_REPO = pathlib.Path(__file__).resolve().parents[2]
sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness import request_block as _rb  # noqa: E402
from cecelia.effectiveness.palette import load_hex  # noqa: E402

import importlib.util as _importlib_util  # noqa: E402


def _load_sibling(name: str):
    if (mod := sys.modules.get(f"_judge_{name}")) is None:   # one copy, so its exceptions are one class
        spec = _importlib_util.spec_from_file_location(f"_judge_{name}", pathlib.Path(__file__).parent / f"{name}.py")
        mod = sys.modules[spec.name] = _importlib_util.module_from_spec(spec)
        spec.loader.exec_module(mod)
    return mod


_style = _load_sibling("figure_style")

WEEK_NAME = "week-by-area.svg"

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

ORIGINS = ("you", "brief", "auto", "none")
_ORIGIN_LABEL = {"you": "maintainer's ask", "brief": "judge brief the maintainer launched",
                 "auto": "judge auto-fix", "none": "no recorded ask"}
#: Palette swatch per origin (`palette.load_hex` names).
_ORIGIN_SWATCH = {"you": "blue", "brief": "sky_blue", "auto": "reddish_purple", "none": "grey"}
#: The branch names judge-review's briefs and the judge's auto-fix give their worktrees.
_FIX_BRANCH = re.compile(r"^fix-")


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


def _typed(r: dict) -> list[dict]:
    return [p for p in r.get("prompts") or [] if not _rb.is_generated(str(p.get("text", "")))]


def _briefed(r: dict) -> bool:
    """A judge-review brief among the prompts (a `!` shell command or a slash command is not one)."""
    return any(_rb.GENERATED_BRIEF.search(str(p.get("text", ""))) for p in r.get("prompts") or [])


def origin_of(pr: dict, recs: _t.Sequence[dict]) -> str:
    """Who started `pr`, from the request records of its branch (or its number, for a backfilled one)."""
    fix = bool(_FIX_BRANCH.match(str(pr.get("headRefName", ""))))
    if not recs:
        return "auto" if fix else "none"
    if fix or any(_briefed(r) for r in recs):
        return "brief"
    return "you" if any(_typed(r) for r in recs) else "none"


def _when(ts: str) -> _dt.datetime:
    return _dt.datetime.fromisoformat(ts.replace("Z", "+00:00"))


def _monday(d: _dt.date) -> _dt.date:
    return d - _dt.timedelta(days=d.weekday())


#: A week's bugs are settled once the judge has had this long after the week ended to verify them.
SETTLE_DAYS = 14
#: The CSV's columns, one row per week and area. Counts only: no title, branch, path or prompt text.
CSV_FIELDS = ("week", "area", "whole", "origin_recorded", "bugs", "prompts", "asks", "prs",
              "prs_you", "prs_brief", "prs_auto", "prs_none", "prs_reviewed", "real_bugs", "rules")


def rules_hash() -> str:
    """Short hash of the area rules: a row computed under other rules says so, and the run recomputes."""
    import hashlib
    text = repr((RULES, _SKIP.pattern, _FALLBACK))
    return hashlib.sha256(text.encode("utf-8")).hexdigest()[:10]


def history(prs: _t.Iterable[dict], records: _t.Sequence[dict], real_bugs: _t.Iterable[dict],
            reviewed_branches: _t.Iterable[str], *, as_of: _dt.date, recital_from: str | None,
            last_pass: str | None, ceiling: float | None = None) -> dict:
    """Every week since the first merged PR, by area. `prs`: each with `number`, `title`, `headRefName`,
    `mergedAt`, `files`. `records`: the request store. `real_bugs`: each real bug's `branch` and
    `logged` time, at its newest verdict. `reviewed_branches`: branches a recital ran on.

    What can't be known is left as None, not 0: who started a PR and the prompts before the request
    store began; bugs before the recital began, and for weeks the judge hasn't had `SETTLE_DAYS` to
    verify (`bugs` says `none`, `pending` or `settled`)."""
    prs = sorted((p for p in prs if p.get("mergedAt")), key=lambda p: (p["mergedAt"], p["number"]))
    by_branch: dict[str, list[dict]] = collections.defaultdict(list)
    by_pr: dict[int, list[dict]] = collections.defaultdict(list)
    for r in records:
        if r.get("branch"):
            by_branch[r["branch"]].append(r)
        if r.get("pr"):
            by_pr[int(r["pr"])].append(r)
    asks_from = min((r["ask"] for r in records if str(r.get("ask", "")).endswith("Z")), default=None)
    store_week = _monday(_when(asks_from).date()) if asks_from else None
    if store_week and _when(asks_from).date() != store_week:
        store_week += _dt.timedelta(days=7)    # the week it began in is only partly recorded
    recital_week = _monday(_when(recital_from).date()) + _dt.timedelta(days=7) if recital_from else None
    settled_by = _when(last_pass).date() - _dt.timedelta(days=SETTLE_DAYS) if last_pass else None
    reviewed = set(reviewed_branches)
    # each real bug on the first PR from its branch merged after it was logged (a branch name is reused)
    bug_on: collections.Counter = collections.Counter()
    heads: dict[str, list[dict]] = collections.defaultdict(list)
    for p in prs:
        heads[p["headRefName"]].append(p)
    for b in real_bugs:
        cands = heads.get(str(b.get("branch", "")), [])
        logged = b.get("logged") or ""
        hit = next((p for p in cands if p["mergedAt"] >= logged), cands[-1] if cands else None)
        if hit:
            bug_on[hit["number"]] += 1
    this_week = _monday(as_of)
    weeks: list[_dt.date] = []
    if prs:
        w = _monday(_when(prs[0]["mergedAt"]).date())
        while w <= this_week:
            weeks.append(w)
            w += _dt.timedelta(days=7)
    rows = {(w, a): {"prompts": 0, "asks": 0, "prs": 0, "prs_reviewed": 0, "real_bugs": 0,
                     **{f"prs_{o}": 0 for o in ORIGINS}} for w in weeks for a in AREAS}
    asks: dict[tuple[str, str], dict] = {}
    for p in prs:
        w = _monday(_when(p["mergedAt"]).date())
        if w not in weeks:
            continue
        a = area_of(p.get("files") or [], p.get("title", ""))
        row = rows[(w, a)]
        recs = by_branch.get(p["headRefName"], []) + [r for r in by_pr.get(p["number"], []) if not r.get("branch")]
        row["prs"] += 1
        row[f"prs_{origin_of(p, recs)}"] += 1
        if p["headRefName"] in reviewed:
            row["prs_reviewed"] += 1
            row["real_bugs"] += bug_on.get(p["number"], 0)
        for r in recs:   # an ask once, its newest record, in the week and area of its first PR
            k = (r.get("session", ""), r.get("ask", ""))
            if k not in asks:
                asks[k] = {"key": (w, a), "rec": r}
            elif r.get("captured", "") > asks[k]["rec"].get("captured", ""):
                asks[k]["rec"] = r
    for x in asks.values():
        r = x["rec"]
        rows[x["key"]]["prompts"] += len(_typed(r)) + len(r.get("approvals") or [])
        rows[x["key"]]["asks"] += 1
    flags, out = [], []
    for w in weeks:
        recorded = bool(store_week and w >= store_week)
        if not recital_week or w < recital_week:
            bugs = "none"
        else:
            bugs = "settled" if settled_by and w + _dt.timedelta(days=7) <= settled_by else "pending"
        flags.append({"week": w.isoformat(), "whole": w < this_week, "origin_recorded": recorded, "bugs": bugs})
        for a in AREAS:
            r = rows[(w, a)]
            out.append({"week": w.isoformat(), "area": a, "whole": w < this_week, "origin_recorded": recorded,
                        "bugs": bugs, "prs": r["prs"], "prs_reviewed": r["prs_reviewed"],
                        "prompts": r["prompts"] if recorded else None, "asks": r["asks"] if recorded else None,
                        **{f"prs_{o}": (r[f"prs_{o}"] if recorded else None) for o in ORIGINS},
                        "real_bugs": r["real_bugs"] if bugs != "none" else None})
    return {"weeks": flags, "areas": list(AREAS), "rows": out, "rules": rules_hash(),
            "ceiling": ceiling}


def shares(data: dict) -> dict[str, list[dict]]:
    """Per area, per week: its share of the week's prompts and of the week's PRs from the maintainer's
    asks (None where not recorded or the week had none)."""
    by_week: dict[str, list[dict]] = collections.defaultdict(list)
    for r in data["rows"]:
        by_week[r["week"]].append(r)
    out: dict[str, list[dict]] = {a: [] for a in data["areas"]}
    for f in data["weeks"]:
        rs = by_week[f["week"]]
        tp = sum(r["prompts"] or 0 for r in rs) if f["origin_recorded"] else 0
        ty = sum(r["prs_you"] or 0 for r in rs) if f["origin_recorded"] else 0
        for r in rs:
            out[r["area"]].append({"prompts": 100 * r["prompts"] / tp if tp else None,
                                   "you": 100 * r["prs_you"] / ty if ty else None})
    return out


def to_csv(data: dict) -> str:
    """The history as CSV: blank where a count isn't known, `yes`/`no` for flags, the rules hash."""
    import csv
    import io
    buf = io.StringIO()
    w = csv.DictWriter(buf, fieldnames=CSV_FIELDS, lineterminator="\n")
    w.writeheader()
    for r in data["rows"]:
        w.writerow({k: (data["rules"] if k == "rules" else "" if r.get(k) is None else "yes" if r.get(k) is True
                        else "no" if r.get(k) is False else r.get(k)) for k in CSV_FIELDS})
    return buf.getvalue()


def merge_csv(old: str, data: dict) -> str:
    """The new history, keeping any week+area row of `old` the sources no longer reach (a week whose
    PRs `gh` can't list any more), unless the area rules changed: then everything is recomputed.
    One row per week and area, so a rerun never duplicates."""
    import csv
    import io
    new_rows = list(csv.DictReader(io.StringIO(to_csv(data))))
    have = {(r["week"], r["area"]) for r in new_rows}
    kept = [r for r in csv.DictReader(io.StringIO(old or ""))
            if r.get("rules") == data["rules"] and (r.get("week"), r.get("area")) not in have]
    rows = sorted(kept + new_rows, key=lambda r: (r["week"], data["areas"].index(r["area"])
                                                  if r["area"] in data["areas"] else 99))
    buf = io.StringIO()
    w = csv.DictWriter(buf, fieldnames=CSV_FIELDS, lineterminator="\n")
    w.writeheader()
    w.writerows(rows)
    return buf.getvalue()


def load_ceiling(path: pathlib.Path) -> float | None:
    """The maintainer's ceiling on Dev process's share of prompts, in percent (`CEILING_NAME`). Missing,
    unset or not a number: None, and none is shown."""
    import tomllib
    try:
        raw = tomllib.loads(path.read_text(encoding="utf-8"))
    except (OSError, tomllib.TOMLDecodeError):
        return None
    v = raw.get("dev_process_ceiling")
    return float(v) if isinstance(v, (int, float)) and not isinstance(v, bool) else None


CEILING_NAME = "effort-ceiling.toml"
#: The area the ceiling caps: the tooling that builds Cecelia rather than Cecelia itself.
CEILING_AREA = "Dev process"


# ── the picture ─────────────────────────────────────────────────────────────────────────────────

def _day(iso: str) -> str:
    d = _dt.date.fromisoformat(iso)
    return f"{d.day} {d.strftime('%b')} {d.year}"


_UNKNOWN = "before the request store"
#: Weeks drawn: the newest this many recorded weeks in the heatmap, and of all weeks in the PR strip.
SHARE_WEEKS, PR_WEEKS = 8, 26
#: The window the "last weeks" share (and the ceiling) is taken over: whole recorded weeks only.
RECENT_WEEKS = 4
#: A cell from fewer prompts than this is noise: its number is drawn faint and the cell left unfilled.
MIN_PROMPTS = 5


def recent_weeks(data: dict) -> list[str]:
    """The window the "last weeks" share, the ceiling and the image description use: the newest
    `RECENT_WEEKS` whole recorded weeks."""
    return [f["week"] for f in data["weeks"] if f["whole"] and f["origin_recorded"]][-RECENT_WEEKS:]


def describe(data: dict) -> str:
    """The image description: per area, all PRs, and the last `RECENT_WEEKS` whole recorded weeks' prompts."""
    whole = recent_weeks(data)
    parts = []
    for a in data["areas"]:
        rs = [r for r in data["rows"] if r["area"] == a]
        recent = [r for r in rs if r["week"] in whole]
        parts.append(f"{a}: {sum(r['prs'] for r in rs)} PRs in all, "
                     f"{sum(r['prompts'] or 0 for r in recent)} prompts and "
                     f"{sum(r['prs_you'] or 0 for r in recent)} PRs from the maintainer's asks in the last "
                     f"{len(whole)} recorded weeks")
    span = f"{_day(data['weeks'][0]['week'])} to {_day(data['weeks'][-1]['week'])}" if data["weeks"] else "no weeks"
    return f"Weeks of {span}, by area. " + "; ".join(parts) + "."


def summary(data: dict) -> list[dict]:
    """Per area, in drawing order (largest share of prompts over the whole recorded weeks first): its
    share and prompts per recorded week, its PRs per week, and real bugs per 10 reviewed PRs over the
    weeks whose bugs are settled (None under 5 such PRs)."""
    rows = {(r["week"], r["area"]): r for r in data["rows"]}
    recorded = [f for f in data["weeks"] if f["origin_recorded"]][-SHARE_WEEKS:]
    whole = [f["week"] for f in recorded if f["whole"]]
    total = sum(rows[(w, a)]["prompts"] or 0 for w in whole for a in data["areas"]) or 1
    recent = recent_weeks(data)
    recent_total = sum(rows[(w, a)]["prompts"] or 0 for w in recent for a in data["areas"])
    settled = [f["week"] for f in data["weeks"] if f["bugs"] == "settled"]
    sh = shares(data)
    idx = {f["week"]: j for j, f in enumerate(data["weeks"])}
    out = []
    for a in data["areas"]:
        reviewed = sum(rows[(w, a)]["prs_reviewed"] for w in settled)
        bugs = sum(rows[(w, a)]["real_bugs"] or 0 for w in settled)
        out.append({"area": a, "share": 100 * sum(rows[(w, a)]["prompts"] or 0 for w in whole) / total,
                    "cells": [{"week": f["week"], "whole": f["whole"], "prompts": rows[(f["week"], a)]["prompts"],
                               "share": sh[a][idx[f["week"]]]["prompts"]} for f in recorded],
                    "prs": [rows[(f["week"], a)] for f in data["weeks"][-PR_WEEKS:]],
                    "bugs": bugs, "reviewed": reviewed,
                    "per10": 10 * bugs / reviewed if reviewed >= 5 else None,
                    "recent": (100 * sum(rows[(w, a)]["prompts"] or 0 for w in recent) / recent_total
                               if recent_total else None),
                    "ceiling": data.get("ceiling") if a == CEILING_AREA else None})
    order = {a: i for i, a in enumerate(data["areas"])}
    return sorted(out, key=lambda r: (-r["share"], order[r["area"]]))


def _mix(hex_a: str, hex_b: str, t: float) -> str:
    """`hex_a` → `hex_b` at `t` (0–1): the heatmap's single-hue ramp."""
    a = [int(hex_a[i:i + 2], 16) for i in (1, 3, 5)]
    b = [int(hex_b[i:i + 2], 16) for i in (1, 3, 5)]
    return "#" + "".join(f"{round(x + (y - x) * t):02x}" for x, y in zip(a, b))


def render_svg(data: dict, *, palette: dict[str, str] | None = None) -> str:
    """One row per area, read like a table: its share of the prompts each recorded week (a heatmap,
    the number in the cell), its share over the last whole weeks (with the Dev process ceiling), the PRs
    merged each week stacked by who started them,
    and real bugs per 10 PRs. Weeks before the request store aren't drawn as shares (unknown, not 0).
    Same data, same bytes."""
    pal = palette or load_hex()
    colour = {o: pal[_ORIGIN_SWATCH[o]] for o in ORIGINS}
    hue = pal["blue"]
    rows = summary(data)
    n_cells = max((len(r["cells"]) for r in rows), default=0)
    n_prs = max((len(r["prs"]) for r in rows), default=0)
    W, row_h, top = 1000, 30, 118
    label_w, cell_w, gap = 180, 40, 22
    heat_x = label_w
    int_x = heat_x + n_cells * cell_w + 8
    int_w = 92
    pr_x = int_x + int_w + gap
    bug_w = 96
    pr_w = W - 20 - bug_w - gap - pr_x
    bug_x = pr_x + pr_w + gap
    slot = pr_w / max(n_prs, 1)
    peak_share = max([c["share"] or 0 for r in rows for c in r["cells"]] + [1])
    peak_prs = max([p["prs"] for r in rows for p in r["prs"]] + [1])
    H = top + row_h * len(rows) + 72
    title = "Where the prompts went, by area"
    out = [f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" role="img" aria-labelledby="t d" '
           f'font-family="{_style.FONT}" fill="{_style.INK}">',
           f'<title id="t">{_style.esc(title)}</title>', f'<desc id="d">{_style.esc(describe(data))}</desc>',
           _style.surface(W, H),
           f'<text x="20" y="30" font-size="18" font-weight="700">{_style.esc(title)}</text>']
    x = 20.0
    for o in ORIGINS:
        out.append(f'<rect x="{x:.0f}" y="44" width="12" height="12" rx="2" fill="{colour[o]}"/>')
        out.append(f'<text x="{x + 17:.0f}" y="54" font-size="12" fill="{_style.DIM}">{_style.esc(_ORIGIN_LABEL[o])}</text>')
        x += 17 + 6.3 * len(_ORIGIN_LABEL[o]) + 18
    out.append(f'<rect x="{x:.0f}" y="44" width="12" height="12" rx="2" fill="{_style.NEUTRAL_LIGHT}"/>')
    out.append(f'<text x="{x + 17:.0f}" y="54" font-size="12" fill="{_style.DIM}">{_style.esc(_UNKNOWN)}</text>')
    hy = top - 30
    out.append(f'<text x="{heat_x}" y="{hy}" font-size="13" font-weight="600">Share of the week\'s prompts</text>')
    out.append(f'<text x="{int_x + int_w / 2:.0f}" y="{hy}" font-size="13" font-weight="600" '
               f'text-anchor="middle">Last {RECENT_WEEKS} weeks</text>')
    out.append(f'<text x="{pr_x}" y="{hy}" font-size="13" font-weight="600">PRs merged per week</text>')
    out.append(f'<text x="{bug_x + bug_w}" y="{hy}" font-size="13" font-weight="600" text-anchor="end">'
               'Bugs per 10 PRs</text>')
    cells0 = rows[0]["cells"] if rows else []
    for j, c in enumerate(cells0):
        d = _dt.date.fromisoformat(c["week"])
        label = f"{d.day} {d.strftime('%b')}" + ("" if c["whole"] else "*")
        out.append(f'<text x="{heat_x + (j + 0.5) * cell_w:.0f}" y="{top - 8}" font-size="10" fill="{_style.DIM}" '
                   f'text-anchor="middle">{label}</text>')
    prs0 = rows[0]["prs"] if rows else []
    for j, p in enumerate(prs0):
        d = _dt.date.fromisoformat(p["week"])
        if d.day <= 7:
            out.append(f'<text x="{pr_x + j * slot:.1f}" y="{top - 8}" font-size="10" fill="{_style.DIM}">'
                       f'{d.strftime("%b")}</text>')
    for i, r in enumerate(rows):
        y0 = top + i * row_h
        if i:
            out.append(f'<path d="M20,{y0} H{W - 20}" stroke="#e6e4de" stroke-width="1"/>')
        out.append(f'<text x="20" y="{y0 + 19}" font-size="13">{_style.esc(r["area"])}</text>')
        for j, c in enumerate(r["cells"]):
            cx = heat_x + j * cell_w
            v, n = c["share"], c["prompts"] or 0
            small = n < MIN_PROMPTS
            if v is not None and not small:
                t = min(v / peak_share, 1)
                fill = _mix(_style.SURFACE, hue, 0.12 + 0.88 * t)
                ink = "#ffffff" if t > 0.55 else _style.INK
                op = "" if c["whole"] else ' fill-opacity="0.55"'
                out.append(f'<rect x="{cx + 1}" y="{y0 + 2}" width="{cell_w - 2}" height="{row_h - 4}" rx="2" '
                           f'fill="{fill}"{op}><title>{_style.esc(f"{v:.0f}% of {n} prompts")}</title></rect>')
            else:
                ink = _style.DIM
            text = "–" if v is None else f"{v:.0f}"
            weight = "" if small else ' font-weight="600"'
            out.append(f'<text x="{cx + cell_w / 2:.0f}" y="{y0 + 19}" font-size="11" fill="{ink}"{weight} '
                       f'text-anchor="middle">{text}</text>')
        rt = "–" if r["recent"] is None else f'{r["recent"]:.0f}%'
        over = r["ceiling"] is not None and r["recent"] is not None and r["recent"] > r["ceiling"]
        if r["area"] == CEILING_AREA:
            cap = "no ceiling set" if r["ceiling"] is None else f'ceiling {r["ceiling"]:g}%'
            mark = "▲ " if over else ""
            ink = pal["vermillion"] if over else _style.INK
            out.append(f'<text x="{int_x + int_w / 2:.0f}" y="{y0 + 14}" font-size="12" font-weight="600" '
                       f'fill="{ink}" text-anchor="middle">{mark}{rt}</text>')
            out.append(f'<text x="{int_x + int_w / 2:.0f}" y="{y0 + 26}" font-size="9" fill="{_style.DIM}" '
                       f'text-anchor="middle">{_style.esc(cap)}</text>')
        else:
            out.append(f'<text x="{int_x + int_w / 2:.0f}" y="{y0 + 19}" font-size="12" '
                       f'text-anchor="middle">{rt}</text>')
        base = y0 + row_h - 3
        scale = (row_h - 6) / peak_prs
        for j, p in enumerate(r["prs"]):
            bx = pr_x + j * slot + 0.5
            yy = float(base)
            parts = ([(p[f"prs_{o}"], colour[o]) for o in ORIGINS] if p["origin_recorded"]
                     else [(p["prs"], _style.NEUTRAL_LIGHT)])
            out.append(f'<g><title>{_style.esc(f"week of {_day(p["week"])}: {p["prs"]} PRs")}</title>')
            for k, fill in parts:
                if k:
                    h = k * scale
                    op = "" if p["whole"] else ' fill-opacity="0.5"'
                    out.append(f'<rect x="{bx:.1f}" y="{yy - h:.1f}" width="{max(slot - 1.5, 1):.1f}" '
                               f'height="{max(h - 0.6, 0.6):.1f}" fill="{fill}"{op}/>')
                    yy -= h
            out.append("</g>")
        bug = "–" if r["per10"] is None else f'{r["per10"]:.1f}'
        out.append(f'<text x="{bug_x + bug_w}" y="{y0 + 19}" font-size="12" text-anchor="end">{bug}'
                   f'<tspan fill="{_style.DIM}" font-size="10" dx="4">({r["bugs"]} of {r["reviewed"]})</tspan></text>')
    settled = [f["week"] for f in data["weeks"] if f["bugs"] == "settled"]
    span = f"{_day(settled[0])} to {_day(settled[-1])}" if settled else "no settled week yet"
    out += [f'<text x="20" y="{H - 44}" font-size="11" fill="{_style.DIM}">Prompts: messages typed in the sessions '
            f'behind an area\'s PRs, approvals included, recorded since the request store began. Faint number: '
            f'under {MIN_PROMPTS} prompts. * week still running.</text>',
            f'<text x="20" y="{H - 29}" font-size="11" fill="{_style.DIM}">PRs: one scale for every row, the last '
            f'{PR_WEEKS} weeks. Bugs: real bugs per 10 reviewed PRs, in the weeks the judge has settled '
            f'({span}).</text>',
            f'<text x="20" y="{H - 14}" font-size="11" fill="{_style.DIM}">Last {RECENT_WEEKS} weeks: whole '
            'weeks only; ▲ over the ceiling. Area: the files each PR changed, weighted by lines, and its title.</text>',
            "</svg>"]
    return "\n".join(out) + "\n"
