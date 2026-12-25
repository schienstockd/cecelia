"""Maintainability lint — mechanical checks for the `docs/MAINTAINABILITY.md` rules a regex can see.

Plan: `docs/todo/MAINTAINABILITY_ENFORCEMENT_PLAN.md`. Advisory only; never blocks. Every trigger
looks at what the diff DOES, never at what a touched file already is, so old debt stays quiet:

- **Size** — a task file (`app/src/tasks/<category>/…`) crosses 200 lines, or grows ≥20 past it.
- **Incident history** — an added comment line carrying a dataset uid, a dated authorship, an
  internal phase code, or a commit SHA. A comment defending an adjacent numeric constant is
  measurement provenance, not history, and is skipped.
- **Fixture by path** — an added test line that reaches a real-data fixture by its path
  (`fixture_path(`, `api_fixture(`, a fixture uid in a string) instead of asking for the properties its
  assertions need with `fixture_for(...)`: a path says nothing about what the data can prove.
  Data-agnostic plumbing marks the line `MAINT-EXEMPT: <reason>` (`docs/DEV.md` → *Ask for
  properties, not a path*).
- **Reuse** — an added source line hand-rolling a shape that has a canonical helper (`REUSE_RULES`:
  a non-atomic write, an own `git` subprocess, a hand-built image path, a hand-rolled `<table>`, …). The same rules run when the file is written (`.claude/hooks/check_reuse_on_write.py`).
- **Repro marker** — an added `RESULT-REVIEW:` line in any code file, tests included, that is not
  in the file's header (first `MARKER_HEADER_LINES` lines) or whose slug the commit hook can't parse.
  The hook guards a whole file by its marker, so a marker inside a shared suite blocks every later
  edit to it, and an unparseable slug guards nothing (`docs/ai-assist/RESULT_REVIEW.md`: a repro is
  its own file).

A `MAINT-EXEMPT: <reason>` comment on the line (or the one above) silences an incident finding —
same shape as `INVENTORY-EXEMPT:` / `COHORT-EXEMPT:` / `DASK-OK:`.

Each sub-check earned its place on a replay over merged PRs before it was wired in; the hit rates,
and the sub-checks the replay cut, are in the plan → *Replay results*.
"""
from __future__ import annotations

import re
import time
import typing as _t
from dataclasses import dataclass

from .git_context import DiffLine, FileDiff, parse_diff
from .git_context import git_output as _git_output
from .log import REPRO_MARKER, append_event

_TITLE = "Maintainability lint"

_CODE_EXT = (".py", ".jl", ".ts", ".vue", ".js")
_HASH_COMMENT_EXT = (".py", ".jl")

#: Tests may carry dataset uids and dated fixtures on purpose.
_NOT_SOURCE = re.compile(r"(\.test\.|\.spec\.|/tests?/|/test_[^/]*$|_test\.jl$)")

_TASKS_ROOT = "app/src/tasks/"
#: Framework, not task files: the scheduler / chain / task-spec machinery and the test tasks.
_TASK_FRAMEWORK_DIRS = ("chain/", "scheduler/", "task/", "testTasks/")
SIZE_LIMIT = 200
SIZE_GROWTH = 20

_EXEMPT = re.compile(r"MAINT-EXEMPT:\s*\S")

#: Incident-history patterns, one name each so the replay can report (and cut) them separately.
_INCIDENT_PATTERNS: dict[str, re.Pattern[str]] = {
    "dated_authorship": re.compile(r"\b[A-Z][a-z]+,? \d{4}-\d{2}-\d{2}\b"),
    "phase_code": re.compile(r"\b(?:P\d{1,2} slice \d+|Phase [A-Z]\d*,? [A-Z]\d+)\b"),
    "commit_sha": re.compile(r"\bcommit [0-9a-f]{7,40}\b"),
}
#: A six-character project / image uid (real ones the replay found are pinned in
#: `test_maintainability_lint.py` → `DatasetUidTest.REAL`). Any 6-char alnum token is far too broad,
#: so require both cases and either a digit or ≥3 case flips (random uids have ~4; `setAll` /
#: `useApi` have 1–2). Then drop the word shapes the replay found: camel-case words whose every
#: segment has a vowel (`GitHub`, `SetBar`, `UiMark`; a random uid has a vowel-less segment),
#: `show3D`, `cpSAM2`.
_UID_TOKEN = re.compile(r"(?<![\w./-])[A-Za-z0-9]{6}(?![\w/-])")
_KNOWN_WORDS = frozenset({"UInt16", "UInt32", "UInt64", "Int128", "Float3"})
_CAMEL_SEGMENT = re.compile(r"[A-Z]?[a-z]+")
_WORD_WITH_DIGITS = re.compile(r"^[a-z]+(?:\d[A-Z]|[A-Z]{2,}\d?)$")

#: A numeric constant a provenance comment may defend: `const X = 0.12`, `X = 0.12`.
_NUMERIC_CONST = re.compile(r"^\s*(?:export\s+)?(?:const\s+)?[A-Za-z_][\w]*\s*(?::[^=]+)?=\s*-?[\d.]")


@dataclass(frozen=True)
class Finding:
    check: str      # "size" / "incident:<pattern>"
    path: str
    line: int | None
    detail: str


def _is_source(path: str) -> bool:
    return path.endswith(_CODE_EXT) and not _NOT_SOURCE.search(path)


def comment_text(path: str, line: str) -> str | None:
    """The comment part of one source line, or None. Line-level only: full-line comments plus a
    trailing `# …` / `// …` outside an obvious string. Docstring bodies aren't seen."""
    s = line.strip()
    if path.endswith(_HASH_COMMENT_EXT):
        if s.startswith("#"):
            return s.lstrip("#").strip()
        m = re.search(r"\s#\s(.*)$", line)
        return m.group(1) if m and line[: m.start()].count('"') % 2 == 0 else None
    if s.startswith(("//", "*", "/*")):
        return s.lstrip("/*").strip()
    m = re.search(r"\s//\s(.*)$", line)
    return m.group(1) if m and line[: m.start()].count("'") % 2 == 0 and "://" not in line else None


def _case_flips(tok: str) -> int:
    letters = [c for c in tok if c.isalpha()]
    return sum(a.isupper() != b.isupper() for a, b in zip(letters, letters[1:]))


def _is_camel_word(tok: str) -> bool:
    segs = _CAMEL_SEGMENT.findall(tok)
    return "".join(segs) == tok and all(re.search(r"[aeiouy]", sg, re.I) for sg in segs)


def looks_like_uid(tok: str) -> bool:
    if tok in _KNOWN_WORDS or not (any(c.islower() for c in tok) and any(c.isupper() for c in tok)):
        return False
    if any(c.isdigit() for c in tok):
        return not _WORD_WITH_DIGITS.match(tok)
    return _case_flips(tok) >= 3 and not _is_camel_word(tok)


def _defends_constant(hunk: list[DiffLine], i: int) -> bool:
    """True if the comment at `hunk[i]` sits on, or up to two lines above, a numeric constant —
    measurement provenance, protected by `MAINTAINABILITY.md` → *No incident history*."""
    return any(_NUMERIC_CONST.match(hunk[j].text) for j in range(i, min(i + 3, len(hunk)))
               if hunk[j].kind != "-")


def _exempt(hunk: list[DiffLine], i: int) -> bool:
    return any(_EXEMPT.search(hunk[j].text) for j in (i - 1, i) if j >= 0 and hunk[j].kind != "-")


def incident_findings(fd: FileDiff) -> list[Finding]:
    """Incident history in the comment lines this diff adds to one source file."""
    if not _is_source(fd.path):
        return []
    out: list[Finding] = []
    for hunk in fd.hunks:
        for i, ln in enumerate(hunk):
            if ln.kind != "+" or (text := comment_text(fd.path, ln.text)) is None:
                continue
            if _exempt(hunk, i) or _defends_constant(hunk, i):
                continue
            for name, pat in _INCIDENT_PATTERNS.items():
                if m := pat.search(text):
                    out.append(Finding(f"incident:{name}", fd.path, ln.lineno, m.group(0)))
            for tok in _UID_TOKEN.findall(text):
                if looks_like_uid(tok):
                    out.append(Finding("incident:dataset_uid", fd.path, ln.lineno, tok))
    return out


MARKER_HEADER_LINES = 5
_MARKER = re.compile(r"RESULT-REVIEW:\s*([A-Za-z0-9][\w-]*)")   # a slug-shaped token, not prose about it


def marker_findings(fd: FileDiff) -> list[Finding]:
    """`RESULT-REVIEW:` markers this diff adds below a code file's header, or with a slug the commit
    hook's `REPRO_MARKER` won't match."""
    if not fd.path.endswith(_CODE_EXT):
        return []
    out: list[Finding] = []
    for hunk in fd.hunks:
        for ln in hunk:
            if ln.kind != "+" or not (m := _MARKER.search(ln.text)):
                continue
            slug = m.group(1).rstrip("-")
            if not REPRO_MARKER.match(ln.text, m.start()):   # the hook's own grammar decides
                out.append(Finding("marker:slug", fd.path, ln.lineno, slug))
            elif ln.lineno is not None and ln.lineno > MARKER_HEADER_LINES:
                out.append(Finding("marker:placement", fd.path, ln.lineno, slug))
    return out


#: A test file: the fixture check reads only these.
_TEST_FILE = re.compile(r"(^|/)(app|api)/test/.*\.jl$|(^|/)python/cecelia/tests/test_[^/]*\.py$|(^|/)mcp/tests/test_[^/]*\.py$")
#: Reaching a committed fixture by path. The uids are the registered fixtures that hold data
#: (test-data/fixtures.toml); a derived one (`KDIeEm-cal`) is reached through `fixture_for` only.
_FIXTURE_BY_PATH = re.compile(r"\b(?:fixture_path|api_fixture)\(|[\"'](?:testpr|KDIeEm|CONTMESH|CtMsh1|ZARRFMT|ZV2img|ZV3img)[\"']")


def fixture_path_findings(fd: FileDiff) -> list[Finding]:
    """Added test lines that reach a fixture by its path rather than by the properties they need."""
    if not _TEST_FILE.search(fd.path):
        return []
    out: list[Finding] = []
    for hunk in fd.hunks:
        for i, ln in enumerate(hunk):
            if ln.kind != "+" or not (m := _FIXTURE_BY_PATH.search(ln.text)):
                continue
            if comment_text(fd.path, ln.text) is not None:    # prose about a fixture is not a use
                continue
            # one decision per hunk: its first use is flagged, or exempted for the whole hunk
            if not _exempt(hunk, i):
                out.append(Finding("fixture:by_path", fd.path, ln.lineno, m.group(0).strip("('\"")))
            break
    return out


@dataclass(frozen=True)
class ReuseRule:
    """One hand-rolled shape that has a canonical helper. `files` picks the files the rule reads
    (repo-relative path); `home` are the canonical implementations, where the shape is the point."""
    name: str
    files: re.Pattern[str]
    pattern: re.Pattern[str]
    fix: str
    home: tuple[str, ...] = ()


#: Spikes and figure scripts under `docs/` are throwaway code, not held to the helpers.
_PY = re.compile(r"^(?!docs/).*\.py$")
_PY_JL = re.compile(r"^(?!docs/).*\.(?:py|jl)$")
#: Outcome / marker words; two in one literal list is a hand copy of the vocabulary.
_VOCAB = r"(?:shipped_with_finding|false_positive|dropped_no_action|fixed_pre_commit|filed|should reuse|wrong home)"
_FRONT = re.compile(r"^frontend/src/.*\.(?:ts|vue)$")

#: The should-reuse shapes a regex can see. Read by recital (`lint_diff`) and, on every Edit / Write,
#: by the PreToolUse hook `.claude/hooks/check_reuse_on_write.py` — added lines only, so code already
#: in a file never fires. Candidates that fired too often on correct code are in
#: `docs/todo/MAINTAINABILITY_ENFORCEMENT_PLAN.md` → *Reuse rules*.
REUSE_RULES: tuple[ReuseRule, ...] = (
    ReuseRule(
        "atomic_write", _PY,
        re.compile(r"\.write_text\("),
        "non-atomic file write: `write_atomic` / `write_json_atomic` (`python/cecelia/utils/atomic_io.py`).",
        home=("python/cecelia/utils/atomic_io.py",),
    ),
    ReuseRule(
        "git_subprocess", _PY,
        re.compile(r"subprocess\.\w+\(\s*\[\s*['\"]git['\"]"),
        "own `git` subprocess: use `git_context.git_output` / `parse_diff` / `repo_root` "
        "(`python/cecelia/effectiveness/git_context.py`); worktrees via `agent_sandbox`.",
        home=("python/cecelia/effectiveness/git_context.py", "python/cecelia/effectiveness/agent_sandbox.py"),
    ),
    ReuseRule(
        "versioned_unwrap", _PY_JL,
        re.compile(r"\[\s*['\"]_latest['\"]\s*\]|versioned_keys\(.*is_reserved_value_name"),
        "versioned field unwrapped by hand: Py `vn_versioning.versioned_keys` / `versioned_get_field`; "
        "Jl `img_value_names(img)`.",
        home=("python/cecelia/utils/vn_versioning.py",),
    ),
    ReuseRule(
        "hand_built_path", _PY_JL,
        re.compile(r"joinpath\(\s*\w+\._dir\s*,\s*\"(?:labels|labelProps|spatialGraph|spatialStats|spatialPattern"
                   r"|proximity|regionEdges|rois|branchLabels|gating)\"|Path\.home\(\)\s*/\s*['\"]\.(?:cecelia-effectiveness|claude)['\"]"
                   r"|\*\s*\"\.partial\""),
        "path built by hand: `img_*_dir(img)` / `gating_path` (Jl), `state_dir()` / `claude_home()` (Py), "
        "`staging_store_path()` for a `.partial` store.",
        home=("app/src/model/", "python/cecelia/effectiveness/state.py",
              "python/cecelia/effectiveness/claude_sessions.py"),
    ),
    ReuseRule(
        # the same shapes the ratchet test bans in CI (`app/test/suite/ratchets.jl`), an edit earlier
        "object_dir", re.compile(r"^(?:app|api)/src/.*\.jl$"),
        re.compile(r"dirname\(\s*dirname\(\s*[A-Za-z_][\w.]*\._dir\s*\)\s*\)|basename\(\s*img_project_dir\("
                   r"|joinpath\(\s*(?:proj\w*|projects_dir\(\)\s*,\s*\w+)\s*,\s*\"[01]\"\s*,|joinpath\(\s*dirname\(\s*\w+\._dir\s*\)"),
        "image or project dir built by hand: `img_project_dir(img)` / `img_project_uid(img)` / `img_zero_dir(img)`, or "
        "`obj_meta_dir` / `obj_zero_dir(proj_dir, uid)` for one known by uid (`app/src/model/image.jl`).",
        home=("app/src/model/",),
    ),
    ReuseRule(
        "path_containment", re.compile(r"^(?!docs/).*\.jl$"),
        re.compile(r"startswith\(.*\bpath_separator\b"),
        "\"is this path inside that folder\" by hand: `path_inside(root, path)` (`app/src/utils.jl`).",
        home=("app/src/utils.jl",),
    ),
    ReuseRule(
        "outcome_vocab_literal", _PY,
        re.compile(rf"['\"]{_VOCAB}['\"]\s*,\s*['\"]{_VOCAB}['\"]"),
        "outcome / marker list typed out: import `OUTCOME_VOCABULARY` / `OUTCOME_DISPLAY_ORDER` "
        "(`effectiveness/log.py`) or `MARKERS` (`effectiveness/recital.py`).",
        home=("python/cecelia/effectiveness/log.py", "python/cecelia/effectiveness/recital.py",
              "python/cecelia/effectiveness/rollup.py", ".claude/hooks/check_commit_recital.py"),
    ),
    ReuseRule(
        "cluster_prefix_literal", re.compile(r"^(?!docs/).*\.jl$|^frontend/src/.*\.(?:ts|vue)$"),
        re.compile(r"[\"'`](?:clusters|regions)\.(?:[\"'`]|\$)"),
        "cluster-measure prefix typed out: `_cluster_measure_prefix` / `cluster_pop_suffix` (Jl), "
        "`clusterMeasure` / `clusterMeasurePrefix` / `clusterRunOf` (TS, `utils/clusterMeasure.ts`).",
        home=("app/src/gating/popmanager/clustering_colour.jl", "app/src/gating/popmanager/registry.jl",
              "frontend/src/utils/clusterMeasure.ts"),
    ),
    ReuseRule(
        "ui_table", re.compile(r"^frontend/src/.*\.vue$"),
        re.compile(r"<table\b"),
        "hand-rolled `<table>`: use `SelectionTable` with `selectionMode=\"none\"` + `#cell-<key>` slots "
        "(`docs/ui/PRIMITIVES.md`).",
        home=("frontend/src/components/SelectionTable.vue",),
    ),
    ReuseRule(
        "icon_button", re.compile(r"^frontend/src/.*\.vue$"),
        re.compile(r"<button\b[^>]*\bclass=\"(?![^\"]*\bcc-btn-icon\b)[^\"]*\bcc-btn\b[^\"]*\"[^>]*>\s*<i\b[^>]*(?:/>|></i>)\s*</button>"),
        "icon-only button without its square: `.cc-btn` + `-bare` or `-ghost` + `-icon` (`docs/ui/PRIMITIVES.md`).",
    ),
    ReuseRule(
        "text_query", _FRONT,
        re.compile(r"toLowerCase\(\)(?:\.trim\(\))?\.split\(\s*/\\s"),
        "list search by hand: `matchesQuery(fields, query)` (`utils/textQuery.ts`), the one free-text rule.",
        home=("frontend/src/utils/textQuery.ts",),
    ),
    ReuseRule(
        "subtree_prefix", _FRONT,
        re.compile(r"startsWith\([^)]*\+\s*['\"]/['\"]\s*\)"),
        "subtree test by hand: `isInSubtree(path, sub)` (`utils/popName.ts`).",
        home=("frontend/src/utils/popName.ts",),
    ),
    ReuseRule(
        "image_lookup", _FRONT,
        re.compile(r"sets\.flatMap\(\s*\(?\w+\)?\s*=>\s*\w+\.images\s*\)\.find\(|sets\.(?:value\.)?find\(.*activeSetUid"),
        "image / set looked up by walking `sets`: `project.imageByUid(uid)` / `project.activeSet()` (`stores/project.ts`).",
        home=("frontend/src/stores/project.ts",),
    ),
    ReuseRule(
        "sym_or_string_get", re.compile(r"^api/.*\.jl$"),   # the helpers live in `api/`; `app/` can't call them
        # the SAME key twice, once as Symbol and once as String — two different keys is a fallback
        re.compile(r"something\(\s*get\(\s*(\w+)\s*,\s*:(\w+)\s*,\s*nothing\)\s*,\s*get\(\s*\1\s*,\s*\"\2\""
                   r"|something\(\s*get\(\s*(\w+)\s*,\s*\"(\w+)\"\s*,\s*nothing\)\s*,\s*get\(\s*\3\s*,\s*:\4\b"
                   r"|something\(\s*get\(\s*(\w+)\s*,\s*(\w+)\s*,\s*nothing\)\s*,\s*get\(\s*\5\s*,\s*Symbol\(\6\)"),
        "Symbol-or-String key lookup by hand: `_wstr_any` / `_wbool` (`api/src/sockets.jl`), "
        "`_cfg_maybe(d, k)` (`api/src/movie_rail.jl`).",
    ),
)
_RULE_BY_NAME = {r.name: r for r in REUSE_RULES}


def _code_part(path: str, line: str) -> str:
    """The line without its comment: "" for a full-line comment, else the code before a trailing one."""
    s = line.lstrip()
    if s.startswith("#") if path.endswith(_HASH_COMMENT_EXT) else s.startswith(("//", "*", "/*", "<!--")):
        return ""
    if (c := comment_text(path, line)) is not None:
        return line[: line.rindex(c)]
    return line


def reuse_findings(fd: FileDiff, exempted: list[Finding] | None = None) -> list[Finding]:
    """Added non-test source lines that hand-roll a shape `REUSE_RULES` has a helper for. Matches
    on a `MAINT-EXEMPT` line are left out, and appended to `exempted` when given."""
    rules = [r for r in REUSE_RULES
             if r.files.search(fd.path) and not fd.path.startswith(r.home)]
    if not rules or not _is_source(fd.path):
        return []
    out: list[Finding] = []
    for hunk in fd.hunks:
        for i, ln in enumerate(hunk):
            if ln.kind != "+" or not (code := _code_part(fd.path, ln.text)).strip():
                continue
            for r in rules:
                if m := r.pattern.search(code):
                    f = Finding(f"reuse:{r.name}", fd.path, ln.lineno, m.group(0))
                    if not _exempt(hunk, i):
                        out.append(f)
                    elif exempted is not None:
                        exempted.append(f)
    return out


def reuse_fix(f: Finding) -> str:
    """What matched, the helper to use, the opt-out."""
    rule = _RULE_BY_NAME[f.check.split(":", 1)[1]]
    return f"`{f.detail}` — {rule.fix} Deliberate? mark the line `MAINT-EXEMPT: <reason>`."


def is_task_file(path: str) -> bool:
    """A file under a task category dir (`app/src/tasks/<category>/…`); top-level framework files
    (`task.jl`, `chain.jl`, …) and the framework dirs don't count."""
    if not (path.startswith(_TASKS_ROOT) and path.endswith(".jl")):
        return False
    rel = path[len(_TASKS_ROOT):]
    return "/" in rel and not rel.startswith(_TASK_FRAMEWORK_DIRS)


def size_finding(fd: FileDiff, after_lines: int) -> Finding | None:
    """A task file this diff pushes past `SIZE_LIMIT`, or grows by ≥`SIZE_GROWTH` beyond it."""
    if not is_task_file(fd.path) or fd.is_deleted:
        return None
    before = after_lines - len(fd.added) + len(fd.removed)
    if after_lines <= SIZE_LIMIT:
        return None
    if before <= SIZE_LIMIT:
        return Finding("size", fd.path, None, f"{before} → {after_lines} lines, crosses {SIZE_LIMIT}")
    if after_lines - before >= SIZE_GROWTH:
        return Finding("size", fd.path, None, f"{before} → {after_lines} lines, +{after_lines - before} past {SIZE_LIMIT}")
    return None


def lint_diff(diff: str, *, after_lines: _t.Callable[[str], int | None]) -> list[Finding]:
    """Every finding for one diff. `after_lines(path)` = the file's line count once the diff is
    applied (None if absent) — a seam so a replay can drive it against historical commits."""
    out: list[Finding] = []
    for fd in parse_diff(diff):
        out += incident_findings(fd)
        out += marker_findings(fd)
        out += fixture_path_findings(fd)
        out += reuse_findings(fd)
        # Only a task file has a size rule, and counting reads the staged copy as text: a binary
        # fixture in the diff would not decode.
        if is_task_file(fd.path) and (n := after_lines(fd.path)) is not None and (f := size_finding(fd, n)):
            out.append(f)
    return out


def _staged_lines(path: str) -> int | None:
    """Line count of the staged (index) copy — what the commit will contain, unstaged edits aside."""
    text = _git_output("show", f":{path}")
    return None if text is None else len(text.splitlines())


def format_section(findings: _t.Sequence[Finding], *, files_checked: int) -> str:
    """Standard reservations section — evidence bullets + `_<Title>: <verdict>_` tail."""
    if files_checked == 0:
        return f"_{_TITLE}: skipped — no source files_"
    if not findings:
        return f"_{_TITLE}: run — nothing flagged_"
    lines = [f"_{_TITLE} (evidence):_", ""]
    for f in findings:
        if f.check == "marker:slug":
            lines.append(
                f"- `{f.path}:{f.line}` — repro marker slug `{f.detail}` is not one the commit hook "
                f"parses, so the repro is unguarded. Use the recital slug (`result-…`)."
            )
        elif f.check == "marker:placement":
            lines.append(
                f"- `{f.path}:{f.line}` — repro marker `{f.detail}` is below the file header. The hook "
                f"guards the whole file, so every later edit to it is blocked: put the repro in its own "
                f"file with the marker at the top (`docs/ai-assist/RESULT_REVIEW.md`)."
            )
        elif f.check == "fixture:by_path":
            lines.append(
                f"- `{f.path}:{f.line}` — a test reaches a fixture by path (`{f.detail}`). Ask for what its "
                f"assertions need: `fixture_for(:cells, :calibrated, …)`; no fixture has it → file "
                f"`test-data/NEEDS.toml` and pass `need = \"<id>\"`, don't use a stand-in. Plumbing that "
                f"no data property can break: `MAINT-EXEMPT: <reason>` (`docs/DEV.md` → *Ask for properties, "
                f"not a path*)."
            )
        elif f.check.startswith("reuse:"):
            lines.append(f"- `{f.path}:{f.line}` — {reuse_fix(f)}")
        elif f.check == "size":
            lines.append(
                f"- `{f.path}` — {f.detail}. Split it along its responsibilities "
                f"(`docs/MAINTAINABILITY.md` → *Split rule*)."
            )
        else:
            kind = f.check.split(":", 1)[1].replace("_", " ")
            lines.append(
                f"- `{f.path}:{f.line}` — comment carries a {kind} (`{f.detail}`). Incident history "
                f"goes in the PR or `CHANGELOG.md`, not source; if it's load-bearing, mark the line "
                f"`MAINT-EXEMPT: <reason>`."
            )
    lines += ["", f"_{_TITLE}: run_"]
    return "\n".join(lines)


def run_maintainability_lint(
    diff: str,
    *,
    after_lines: _t.Callable[[str], int | None] | None = None,
    pr: str | None = None,
    commit: str | None = None,
    branch: str | None = None,
) -> str:
    """Lint the staged diff, emit one `maintainability_lint_run` event, return the markdown section."""
    start = time.monotonic()
    counter = after_lines or _staged_lines
    # code files, tests included: the marker check reads tests, the other checks skip them themselves
    files_checked = sum(fd.path.endswith(_CODE_EXT) for fd in parse_diff(diff))
    findings = lint_diff(diff, after_lines=counter) if files_checked else []
    append_event(
        "maintainability_lint_run",
        {
            "files_checked": files_checked,
            "warnings_emitted": len(findings),
            # Which locations, not just how many — so the log can say later whether they were acted on.
            "findings": [{"check": f.check, "path": f.path, "line": f.line, "detail": f.detail}
                         for f in findings],
            "duration_s": round(time.monotonic() - start, 3),
        },
        pr=pr,
        commit=commit,
        branch=branch,
    )
    return format_section(findings, files_checked=files_checked)
