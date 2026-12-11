"""Week by area — the public picture (`docs/ai-assist/AGENT_RECORD.md`) of one week: the PRs
merged in each area of the code, who started each one, and the real bugs the judge found in them.

- **Week**: the seven days up to a judge pass (`run.ts` of its record), so the bugs it counts are the
  ones that pass found and verified on those PRs' branches.
- **Area**: from the files a PR touched, weighted by changed lines, with its title as one more vote
  (`area_of`). Rules, not a label someone picks: a PR that spans two areas lands in the heavier one.
- **Who started it** (`origin_of`): *maintainer's ask* when the session behind the PR has a typed prompt
  in the request store; *judge brief* when that session worked a judge-review brief (a `fix-…`
  branch, or a brief among its prompts); *judge auto-fix* for a `fix-…` branch with no session
  record (the judge's unattended fixes run headless); *no recorded ask* otherwise. Colours by who
  acted: blues for the maintainer (a brief is one they launched), the judge's purple (the findings
  flow's), and the grey other figures give "nothing logged".
- **Prompts**: everything typed in the sessions behind an area's PRs (asks and approvals), each ask
  counted once, in the area of its first PR that week.

`chart.py` draws it beside the other two and publishes all three. Aggregates only: no prompt text,
path, branch or session id. Same data, same bytes.
"""
from __future__ import annotations

import collections
import datetime as _dt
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
    spec = _importlib_util.spec_from_file_location(f"_judge_{name}", pathlib.Path(__file__).parent / f"{name}.py")
    mod = _importlib_util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


_style = _load_sibling("figure_style")

WEEK_NAME = "week-by-area.svg"

#: The areas, in the order a tie is broken. A path (lowercased) takes the first area whose pattern it
#: matches; the order matters (`plot` in a gating file is still gating).
RULES: tuple[tuple[str, str], ...] = (
    ("Release & install", r"^pixi\.(toml|lock)$|installer|constructor|docs/(install|releasing|shipping|milestones)\.md"
                          r"|changelogsection|^\.github/workflows/release"),
    ("Dev process", r"effectiveness/|^scripts/judge/|^\.claude/|^\.githooks/|^\.github/|docs/ai-assist/|docs/dev\.md"
                    r"|recital|judge|park_|request_|worktree|maturity|fixture_accept|test_value|^scripts/"),
    ("Agents & AI", r"^mcp/|agent|scratch|cecelia_client|workbench|codrive|observer|claude|custom_module|/ai/"
                    r"|_ai\b|lablog|notebook"),
    ("Populations & clusters", r"gating|gate|pop|cluster|region|rename_value_name|writers/|attr_rule"),
    ("Viewer", r"viewer|movie|overlay|render|landscape|slab|shader|webgpu|screenshot|graph_lines|tracking_api"),
    ("Plots & board", r"plot|canvas|analysis|chart|summary|stats|figure"),
    ("Segmentation & tracking", r"segment|track|measure|label_props|cellpose|denois|shape|motility|qc/|qc_"),
    ("Images & import", r"import|acq|image|zarr|ome|metadata|channel|calib|bioformats"),
    ("Tasks & app shell", r"task|chain|scheduler|runner|run_log|jobs|modules|settings|navgroups|stores/|utils\.jl"
                          r"|server\.jl|routes"),
)
AREAS = tuple(a for a, _ in RULES)
_RULES = tuple((a, re.compile(rx)) for a, rx in RULES)
#: Files most PRs touch whatever they are about: they say nothing about the area.
_SKIP = re.compile(r"^changelog\.md$|^docs/inventory/|^docs/todo\.md$|^docs/todo/readme\.md$|^inventory\.md$"
                   r"|^user-docs/readme\.md$")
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


def aggregate(prs: _t.Iterable[dict], records: _t.Sequence[dict], real_bug_branches: _t.Iterable[str], *,
              end: str) -> dict:
    """The week ending at `end` (an ISO time: the judge pass), from the PRs merged around it (each with
    `number`, `title`, `headRefName`, `mergedAt`, `files`), the request records and the branch of each
    real bug that pass holds."""
    stop = _when(end)
    start = stop - _dt.timedelta(days=7)
    week = sorted((p for p in prs if p.get("mergedAt") and start <= _when(p["mergedAt"]) < stop),
                  key=lambda p: (p["mergedAt"], p["number"]))
    by_branch: dict[str, list[dict]] = collections.defaultdict(list)
    by_pr: dict[int, list[dict]] = collections.defaultdict(list)
    for r in records:
        if r.get("branch"):
            by_branch[r["branch"]].append(r)
        if r.get("pr"):
            by_pr[int(r["pr"])].append(r)
    bugs = collections.Counter(real_bug_branches)
    rows = {a: {"area": a, "prs": dict.fromkeys(ORIGINS, 0), "bugs": dict.fromkeys(ORIGINS, 0), "prompts": 0}
            for a in AREAS}
    area: dict[int, str] = {}
    asks: dict[tuple[str, str], list[dict]] = {}
    for p in week:
        recs = by_branch.get(p["headRefName"], []) + [r for r in by_pr.get(p["number"], []) if not r.get("branch")]
        a = area[p["number"]] = area_of(p.get("files") or [], p.get("title", ""))
        o = origin_of(p, recs)
        rows[a]["prs"][o] += 1
        rows[a]["bugs"][o] += bugs.get(p["headRefName"], 0)
        for r in recs:
            asks.setdefault((r.get("session", ""), r.get("ask", "")), []).append({**r, "_area": a})
    for rs in asks.values():   # an ask once, its newest record, in the area of its first PR this week
        newest = max(rs, key=lambda r: r.get("captured", ""))
        rows[rs[0]["_area"]]["prompts"] += len(_typed(newest)) + len(newest.get("approvals") or [])
    out = sorted(rows.values(), key=lambda r: (-sum(r["prs"].values()), AREAS.index(r["area"])))
    return {"start": start.date().isoformat(), "end": stop.date().isoformat(),
            "prs": len(week), "prompts": sum(r["prompts"] for r in out), "areas": out}


# ── the picture ─────────────────────────────────────────────────────────────────────────────────

def _day(iso: str) -> str:
    d = _dt.date.fromisoformat(iso)
    return f"{d.day} {d.strftime('%b')} {d.year}"


def describe(data: dict) -> str:
    def split(c: dict) -> str:
        return ", ".join(f"{c[o]} {_ORIGIN_LABEL[o]}" for o in ORIGINS if c[o])
    parts = [f"{r['area']}: {r['prompts']} prompts; {sum(r['prs'].values())} PRs ({split(r['prs']) or 'none'}); "
             f"{sum(r['bugs'].values())} real bugs ({split(r['bugs']) or 'none'})" for r in data["areas"]]
    return (f"The week to {_day(data['end'])}: {data['prompts']} prompts, {data['prs']} PRs merged, by area. "
            + "; ".join(parts) + ".")


def render_svg(data: dict, *, palette: dict[str, str] | None = None) -> str:
    """The chart. Same `data`, same bytes."""
    pal = palette or load_hex()
    colour = {o: pal[_ORIGIN_SWATCH[o]] for o in ORIGINS}
    rows = data["areas"]
    W, row_h, top = 1000, 30, 108
    H = top + row_h * len(rows) + 64
    label_x, count_x = 20, 300
    panels = (("PRs merged", "prs", 320, 640), ("Real bugs found in them", "bugs", 690, 980))
    title = f"Week to {_day(data['end'])} · {data['prompts']} prompts → {data['prs']} PRs"
    out = [f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" role="img" aria-labelledby="t d" '
           f'font-family="{_style.FONT}" fill="{_style.INK}">',
           f'<title id="t">{_style.esc(title)}</title>', f'<desc id="d">{_style.esc(describe(data))}</desc>',
           _style.surface(W, H),
           f'<text x="{label_x}" y="32" font-size="18" font-weight="700">{_style.esc(title)}</text>']
    lx = float(label_x)
    for o in ORIGINS:   # legend, its own row under the title: one key for both panels
        out.append(f'<rect x="{lx:.0f}" y="45" width="12" height="12" rx="2" fill="{colour[o]}"/>')
        text = _ORIGIN_LABEL[o]
        out.append(f'<text x="{lx + 18:.0f}" y="55" font-size="13" fill="{_style.DIM}">{_style.esc(text)}</text>')
        lx += 18 + 6.7 * len(text) + 28
    plot_bottom = top + row_h * len(rows)
    for name, key, x0, x1 in panels:
        peak = max([sum(r[key].values()) for r in rows] or [1])
        ticks = _style.ticks(peak)
        scale = (x1 - x0 - 30) / ticks[-1]
        out.append(f'<text x="{x0}" y="{top - 14}" font-size="14" font-weight="600">{_style.esc(name)}</text>')
        for t in ticks:
            x = x0 + t * scale
            out.append(f'<path d="M{x:.1f},{top - 4} L{x:.1f},{plot_bottom}" stroke="#e6e4de" stroke-width="1"/>')
            out.append(f'<text x="{x:.1f}" y="{plot_bottom + 16}" font-size="11" fill="{_style.DIM}" '
                       f'text-anchor="middle">{t}</text>')
        for i, r in enumerate(rows):
            y = top + i * row_h + 5
            x = float(x0)
            for o in ORIGINS:
                n = r[key][o]
                if n:
                    w = n * scale
                    out.append(f'<rect x="{x:.1f}" y="{y}" width="{max(w - 1.5, 1):.1f}" height="{row_h - 10}" '
                               f'fill="{colour[o]}"/>')
                    x += w
            out.append(f'<text x="{x + 6:.1f}" y="{y + 15}" font-size="12" fill="{_style.DIM}">'
                       f'{sum(r[key].values())}</text>')
    for i, r in enumerate(rows):
        y = top + i * row_h + 20
        out.append(f'<text x="{label_x}" y="{y}" font-size="14">{_style.esc(r["area"])}</text>')
        out.append(f'<text x="{count_x}" y="{y}" font-size="12" fill="{_style.DIM}" text-anchor="end">'
                   f'{r["prompts"]} prompts</text>')
    out += [f'<text x="{label_x}" y="{H - 24}" font-size="11" fill="{_style.DIM}">{_style.esc(_day(data["start"]))} to '
             f'{_style.esc(_day(data["end"]))}. Area: the files each PR changed, weighted by lines, and its title. '
             'Prompts: what was typed in the sessions behind an area\'s PRs.</text>',
             f'<text x="{label_x}" y="{H - 9}" font-size="11" fill="{_style.DIM}">Real bugs: found on those PRs and '
             'verified by the judge pass that ends the week. Each panel to its own scale.</text>',
             "</svg>"]
    return "\n".join(out) + "\n"
