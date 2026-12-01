"""Licence check — a new dependency must be GPL-3+ compatible (`LICENSE`: GPL-3.0-or-later).

A package added to a lockfile ships with Cecelia, and one whose licence is incompatible (GPL-2.0-only,
non-commercial, proprietary) is a release problem found late. This check runs
only when the staged diff touches a lockfile, compares the lockfile before and after, and lists every
package that is new, or whose licence changed, and is not plainly compatible. Advisory; never blocks.

Where each licence comes from:
- `pixi.lock`: the conda entry's `license`; a PyPI entry has none, so the installed package's metadata
  (`License-Expression`, `License`, the `License ::` classifiers) — not installed = unknown.
- `frontend/package-lock.json`: each package's `license`.
- `*/Manifest.toml`: none in the file, so the package's `LICENSE*` in the Julia depot, recognised by its
  opening words — not downloaded = unknown.
No network: an unknown licence is listed for a person to look up, not guessed.
"""
from __future__ import annotations

import fnmatch
import glob
import json
import os
import re
import time
import tomllib
import typing as _t
from dataclasses import dataclass

from .git_context import git_output as _git_output
from .git_context import parse_diff
from .log import append_event

_TITLE = "Licence check"
#: The lockfiles: the packages Cecelia installs. The `pre-push` size cap exempts them too.
LOCKFILES = ("pixi.lock", "*package-lock.json", "*Manifest.toml")

#: Compatible with distributing Cecelia under GPL-3.0-or-later. Matched against one SPDX id (or a
#: free-text name normalised by `_normalise`), lower-cased, `WITH <exception>` stripped.
_OK = re.compile(r"""^(
    mit(-0)?|isc|0bsd|bsd-[234]-clause(-\w+)*|apache-2\.0|zlib|zlib-acknowledgement|bzip2-[\d.]+|curl|x11|
    hpnd|ijg|python-2\.0|psf-2\.0|cnri-python|unlicense|cc0-1\.0|bsl-1\.0|blessing|tcl|mpl-2\.0|
    lgpl-[23]\.[01](-only|-or-later|\+)?|gpl-2\.0(-or-later|\+)|gpl-3\.0(-only|-or-later|\+)?|
    agpl-3\.0(-only|-or-later)?|ofl-1\.1|artistic-2\.0|ncsa|blueoak-1\.0\.0|unicode-[\w.-]+|wtfpl|
    cc-by-[34]\.0|ftl|licenseref-public-domain|public-domain
)$""", re.X)
#: Not compatible: GPL-2 without "or later", non-commercial / no-derivatives, source-available, proprietary.
_BAD = re.compile(r"""^(
    gpl-2\.0(-only)?|cc-by(-sa)?-nc.*|cc-by-nd.*|.*non-?commercial.*|sspl.*|busl.*|commons-clause|json|
    epl-1\.0|cddl-1\.[01]|cpl-1\.0|proprietary|other/proprietary.*
)$""", re.X)

#: Free-text licence names (PyPI `License`, classifiers) → SPDX, first match wins.
_NAMES: tuple[tuple[str, str], ...] = (
    (r"\blgpl|lesser general public", "lgpl-2.1"),
    (r"(gplv3\+|gpl-?3\+|v3 or later|version 3 or later)", "gpl-3.0-or-later"),
    (r"(gplv2\+|gpl-?2\+|v2 or later|version 2 or later)", "gpl-2.0-or-later"),
    (r"\bagpl|affero", "agpl-3.0"),
    (r"(gplv3|gpl-?3|gpl v3|general public license v3|general public license \(gpl\) v3)", "gpl-3.0"),
    (r"(gplv2|gpl-?2|gpl v2|general public license v2)", "gpl-2.0-only"),
    (r"^(the )?mit( license)?$|^expat", "mit"),
    (r"apache", "apache-2.0"),
    (r"^(new |modified |simplified |revised )?bsd|bsd license|3-clause bsd|bsd 3-clause", "bsd-3-clause"),
    (r"^isc", "isc"),
    (r"mozilla public license 2|mpl[- ]?2", "mpl-2.0"),
    (r"python software foundation|^psf", "psf-2.0"),
    (r"public domain", "public-domain"),
    (r"non-?commercial", "non-commercial"),
)
_CLASSIFIER = re.compile(r"^License :: (?:OSI Approved :: )?(.+)$")


def _normalise(token: str) -> str:
    t = re.sub(r"\s+with\s+.*$", "", token.strip().lower())
    if _OK.match(t) or _BAD.match(t):
        return t
    for pat, spdx in _NAMES:
        if re.search(pat, t):
            return spdx
    return t


def classify(expr: str | None) -> str:
    """'ok' | 'bad' | 'unknown' for an SPDX expression or a free-text licence name. `A OR B` is ok
    when either is; `A AND B` only when both are."""
    if not expr or not expr.strip():
        return "unknown"
    rank = {"bad": 0, "unknown": 1, "ok": 2}
    best = "bad"
    for alt in re.split(r"\s+or\s+", expr.replace("(", " ").replace(")", " "), flags=re.I):
        worst = "ok"
        for tok in re.split(r"\s+and\s+", alt.strip(), flags=re.I):
            t = _normalise(tok)
            s = "ok" if _OK.match(t) else "bad" if _BAD.match(t) else "unknown"
            worst = min(worst, s, key=rank.__getitem__)
        best = max(best, worst, key=rank.__getitem__)
    return best


@dataclass(frozen=True)
class Package:
    name: str
    kind: str            # conda | pypi | npm | julia
    version: str
    licence: str | None  # as recorded (or looked up); None = not known


# ── lockfile readers: text → {(kind, name): Package} ───────────────────────────────────────────────

def _read_pixi(text: str) -> dict[tuple[str, str], Package]:
    import yaml   # pixi env dependency; only needed when pixi.lock changed
    out: dict[tuple[str, str], Package] = {}
    for p in (yaml.safe_load(text) or {}).get("packages", []):
        if "conda" in p:
            stem = re.sub(r"\.(conda|tar\.bz2)$", "", p["conda"].rsplit("/", 1)[-1])
            parts = stem.rsplit("-", 2)
            name, version = (parts[0], parts[1]) if len(parts) == 3 else (stem, "")
            out[("conda", name)] = Package(name, "conda", version, p.get("license"))
        elif "pypi" in p and "name" in p and not str(p["pypi"]).startswith("."):   # skip the local package
            out[("pypi", p["name"].lower())] = Package(p["name"], "pypi", str(p.get("version", "")), p.get("license"))
    return out


def _read_npm(text: str) -> dict[tuple[str, str], Package]:
    out: dict[tuple[str, str], Package] = {}
    for key, p in (json.loads(text).get("packages") or {}).items():
        if not key or p.get("link"):
            continue
        name = key.rsplit("node_modules/", 1)[-1]
        lic = p.get("license")
        lic = lic.get("type") if isinstance(lic, dict) else lic
        out[("npm", name)] = Package(name, "npm", p.get("version", ""), lic)
    return out


def _read_julia(text: str) -> dict[tuple[str, str], Package]:
    out: dict[tuple[str, str], Package] = {}
    for name, entries in (tomllib.loads(text).get("deps") or {}).items():
        e = entries[0] if isinstance(entries, list) else entries
        if "git-tree-sha1" in e:   # a stdlib has none
            out[("julia", name)] = Package(name, "julia", e.get("version", ""), None)
    return out


def _reader(path: str) -> _t.Callable[[str], dict[tuple[str, str], Package]]:
    return _read_pixi if path == "pixi.lock" else _read_npm if path.endswith("package-lock.json") else _read_julia


# ── lookups for licences the lockfile doesn't carry ────────────────────────────────────────────────

def pypi_licence(name: str) -> str | None:
    """The installed distribution's licence, or None (not installed in this env, or no field)."""
    import importlib.metadata as md
    try:
        meta = md.metadata(name)
    except md.PackageNotFoundError:
        return None
    if meta.get("License-Expression"):
        return meta["License-Expression"]
    lic = (meta.get("License") or "").strip()
    if lic and len(lic) < 100 and "\n" not in lic:
        return lic
    named = [m.group(1) for c in meta.get_all("Classifier") or [] if (m := _CLASSIFIER.match(c))
             and m.group(1) != "OSI Approved"]
    return " AND ".join(named) or None


#: A LICENSE file's opening words → SPDX. GPL-2 text without "or later" stays unknown: the notice that
#: says so lives in the source headers, not the licence text.
_LICENCE_TEXT = (
    (r"\bmit\b|permission is hereby granted, free of charge", "MIT"),
    (r"apache license\s+version 2\.0", "Apache-2.0"),
    (r"mozilla public license,? (version|v\.?) ?2\.0", "MPL-2.0"),
    (r"gnu lesser general public license", "LGPL-2.1"),
    (r"gnu general public license\s+version 3", "GPL-3.0"),
    (r"redistribution and use in source and binary forms", "BSD-3-Clause"),
    (r"boost software license", "BSL-1.0"),
    (r"this is free and unencumbered software", "Unlicense"),
)


def julia_licence(name: str, depot: str | None = None) -> str | None:
    """The licence of `name`'s newest download in the Julia depot, recognised by its text; None if
    not downloaded or not recognised."""
    depot = depot or (os.environ.get("JULIA_DEPOT_PATH", "").split(os.pathsep)[0] or os.path.expanduser("~/.julia"))
    files = glob.glob(os.path.join(depot, "packages", name, "*", "LICEN[CS]E*"))
    if not files:
        return None
    with open(max(files, key=os.path.getmtime), encoding="utf-8", errors="replace") as f:
        head = " ".join(f.read(3000).lower().split())
    return next((spdx for pat, spdx in _LICENCE_TEXT if re.search(pat, head)), None)


# ── the check ──────────────────────────────────────────────────────────────────────────────────────

@dataclass(frozen=True)
class Flag:
    path: str
    pkg: Package
    verdict: str          # bad | unknown
    was: str | None = None   # the licence before, when it changed


def lockfiles_touched(diff: str) -> list[str]:
    return [fd.path for fd in parse_diff(diff)
            if not fd.is_deleted and any(fnmatch.fnmatch(fd.path, g) for g in LOCKFILES)]


def _show(spec: str) -> str:
    return _git_output("show", spec, errors="replace") or ""


def lockfile_versions(path: str) -> tuple[str, str]:
    """(before, after) of `path`: HEAD vs the index; when they match (a diff of a commit already made,
    `recital --stdin`), HEAD~1 vs HEAD."""
    staged, head = _show(f":{path}"), _show(f"HEAD:{path}")
    if staged and staged != head:
        return head, staged
    return _show(f"HEAD~1:{path}"), head


def flags_for(path: str, before: str, after: str,
              lookup: _t.Callable[[Package], str | None] | None = None) -> tuple[int, list[Flag]]:
    """(packages new or relicensed, the ones not plainly compatible)."""
    read = _reader(path)
    old = read(before) if before.strip() else {}
    new = read(after)
    look = lookup or _default_lookup
    changed, flags = 0, []
    for key, pkg in sorted(new.items()):
        prev = old.get(key)
        if prev is not None and (prev.licence == pkg.licence):
            continue
        changed += 1
        if pkg.licence is None:
            pkg = Package(pkg.name, pkg.kind, pkg.version, look(pkg))
        verdict = classify(pkg.licence)
        if verdict != "ok":
            flags.append(Flag(path, pkg, verdict, prev.licence if prev else None))
    return changed, flags


def _default_lookup(pkg: Package) -> str | None:
    if pkg.kind == "pypi":
        return pypi_licence(pkg.name)
    if pkg.kind == "julia":
        return julia_licence(pkg.name)
    return None


def format_section(checked: int, flags: _t.Sequence[Flag], touched: bool) -> str:
    if not touched:
        return f"_{_TITLE}: skipped — no lockfile changed_"
    if not checked:
        return f"_{_TITLE}: run — no new or relicensed package_"
    if not flags:
        return f"_{_TITLE}: run — {checked} new package(s), all GPL-3+ compatible_"
    lines = [f"_{_TITLE} (evidence):_", ""]
    for f in flags:
        lic = f"`{f.pkg.licence}`" if f.pkg.licence else "licence unknown"
        was = f" (was `{f.was}`)" if f.was else ""
        verdict = "**not GPL-3+ compatible**" if f.verdict == "bad" else "look it up"
        lines.append(f"- `{f.path}` — `{f.pkg.name}` {f.pkg.version} ({f.pkg.kind}): {lic}{was} — {verdict}")
    lines += ["", "Cecelia ships under GPL-3.0-or-later (`LICENSE`); a dependency it installs must be compatible. "
                  "An incompatible one, or one whose licence you can't find, is the maintainer's call before it "
                  "is committed.", "", f"_{_TITLE}: run_"]
    return "\n".join(lines)


def run_licence_check(
    diff: str,
    *,
    versions: _t.Callable[[str], tuple[str, str]] | None = None,
    lookup: _t.Callable[[Package], str | None] | None = None,
    pr: str | None = None,
    commit: str | None = None,
    branch: str | None = None,
) -> str:
    """Check the staged diff, emit one `licence_check_run` event, return the markdown section."""
    start = time.monotonic()
    touched = lockfiles_touched(diff)
    checked, flags = 0, []
    for path in touched:
        n, f = flags_for(path, *(versions or lockfile_versions)(path), lookup=lookup)
        checked += n
        flags += f
    append_event(
        "licence_check_run",
        {"lockfiles": touched, "packages_checked": checked, "warnings_emitted": len(flags),
         "findings": [{"path": f.path, "name": f.pkg.name, "kind": f.pkg.kind, "version": f.pkg.version,
                       "licence": f.pkg.licence, "verdict": f.verdict} for f in flags],
         "duration_s": round(time.monotonic() - start, 3)},
        pr=pr, commit=commit, branch=branch,
    )
    return format_section(checked, flags, bool(touched))
