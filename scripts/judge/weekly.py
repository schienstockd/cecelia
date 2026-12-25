#!/usr/bin/env python3
"""Weekly judge — the pass: pin, tally the rules, count, record, publish.

Design: docs/ai-assist/WEEKLY_JUDGE.md. The bugs aren't its work: they are the open issues
(`backlog.py`), which the nightly fix window verifies and fixes.

Python does everything deterministic: the lock, pinning `origin/main`, the persistent worktree, the
record and the PR. `claude -p` is used for the finding→rule mapping (`rules.py`) and the plan
post-mortem (`plan_postmortem.py`), each capped.

A crash at any stage still writes a failure record, so a missing week is visible rather than silent.
So does a usage limit (`judge.RateLimited`): no later call could run, and a record where nothing
was judged would read like a quiet week. That one exits `EX_TEMPFAIL` and leaves the reset time in
`judge-ratelimit.json`; `cron_pass.sh` waits for it and reruns the pass. A step whose judge failed any
other way still records, and the record says which step didn't run (`run.failed`).

Usage:
    pixi run judge-weekly                  # pin origin/main, tally, record; a PR when there are proposals
    pixi run judge-weekly -- --no-pr       # write the record; no PR
    pixi run judge-weekly -- --dry-run     # print the record; write nothing
"""
from __future__ import annotations

import argparse
import datetime as _dt
import importlib.util as _importlib_util
import json
import os
import pathlib
import shutil
import subprocess
import sys
import time
import typing as _t

_REPO = pathlib.Path(__file__).resolve().parents[2]

sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness.attribution import footer, run_lines  # noqa: E402
from cecelia.effectiveness import read_events  # noqa: E402
from cecelia.effectiveness import public_text as _public_text  # noqa: E402
from cecelia.effectiveness.git_context import git_output  # noqa: E402
from cecelia.effectiveness.state import judge_worktree, state_dir, try_lock  # noqa: E402
from cecelia.utils.atomic_io import write_json_atomic  # noqa: E402


def _load_sibling(name: str):
    if (mod := sys.modules.get(f"_judge_{name}")) is None:   # one copy, so its exceptions are one class
        spec = _importlib_util.spec_from_file_location(f"_judge_{name}", pathlib.Path(__file__).parent / f"{name}.py")
        mod = sys.modules[spec.name] = _importlib_util.module_from_spec(spec)
        spec.loader.exec_module(mod)
    return mod


_record = _load_sibling("record")
_review = _load_sibling("review")
_rules = _load_sibling("rules")
_judge = _load_sibling("judge")
_run_reviews = _load_sibling("run_reviews")
_fixture_requests = _load_sibling("fixture_requests")
_coherence = _load_sibling("coherence")
_plan_postmortem = _load_sibling("plan_postmortem")
_issues = _load_sibling("issues")
_chart = _load_sibling("chart")


#: Exit code of a pass stopped by the usage limit (sysexits `EX_TEMPFAIL`): `cron_pass.sh` retries it.
EX_TEMPFAIL = _judge.EX_TEMPFAIL
#: A reset further off than this isn't waited for: that attempt is the last.
#: `cron_pass.sh` follows the `retry` this decides; it holds no rule of its own.
RETRY_MAX_WAIT = _dt.timedelta(hours=8)


class JudgeRunError(RuntimeError):
    def __init__(self, stage: str, message: str):
        super().__init__(message)
        self.stage = stage


# ── deterministic steps ────────────────────────────────────────────────────────────────────────

def ratelimit_path() -> pathlib.Path:
    """Where a pass stopped by the usage limit says when it lifts, for `cron_pass.sh`."""
    return state_dir() / "judge-ratelimit.json"


def _note_rate_limit(error: Exception, stage: str) -> bool:
    """Write `judge-ratelimit.json` (`reset`, `message`, `retry`, `stage`); returns whether the wrapper
    will rerun the pass: it has attempts left (`JUDGE_RETRY_LEFT`) and the reset is close enough."""
    now = _dt.datetime.now(_dt.timezone.utc)
    reset = _judge.reset_at(str(error), now)
    try:
        left = int(os.environ.get("JUDGE_RETRY_LEFT") or 0)
    except ValueError:
        left = 0
    retry = left > 0 and reset - now <= RETRY_MAX_WAIT
    path = ratelimit_path()
    path.parent.mkdir(parents=True, exist_ok=True)
    write_json_atomic(path, {"reset": reset.isoformat(), "message": str(error), "retry": retry, "stage": stage})
    print(f"  usage limit: lifts {reset.isoformat()}; "
          + ("the wrapper retries then" if retry else "no retry follows"), file=sys.stderr)
    return retry


def default_worktree() -> pathlib.Path:
    return judge_worktree()


_PIXI_ENV_PREFIXES = ("PIXI_", "CONDA_")


def clean_env(**extra: str) -> dict:
    """`os.environ` without the activation of the pixi env this script runs in.

    The pass itself runs under `pixi run`, and every command it starts in the pinned
    worktree would otherwise inherit that activation: `PIXI_PROJECT_MANIFEST` (pixi warns and
    may pick the wrong manifest), `PYTHONPATH` and the env's `bin/` on `PATH` (so `import cecelia`
    could load this checkout instead of the pinned one).
    """
    env = {k: v for k, v in os.environ.items()
           if not k.startswith(_PIXI_ENV_PREFIXES) and k != "PYTHONPATH"}
    env["PATH"] = os.pathsep.join(p for p in os.environ.get("PATH", "").split(os.pathsep)
                                  if "/.pixi/envs/" not in p.replace("\\", "/"))   # either separator
    return {**env, **extra}


def _run(cmd: list[str], *, cwd: pathlib.Path, stage: str, env: dict | None = None,
         timeout: float | None = None, input: str | None = None) -> subprocess.CompletedProcess:
    try:
        proc = subprocess.run(cmd, cwd=str(cwd), env=env if env is not None else clean_env(), capture_output=True, text=True, input=input,
                              encoding="utf-8", timeout=timeout, check=False)
    except (OSError, subprocess.TimeoutExpired) as e:
        raise JudgeRunError(stage, f"{cmd[0]} failed: {e}") from e
    if proc.returncode != 0:
        raise JudgeRunError(stage, f"{' '.join(cmd[:3])} exited {proc.returncode}: "
                                     f"{(proc.stderr or proc.stdout or '').strip()[-600:]}")
    return proc


#: The retries' wait; a test patches this, not `time.sleep`, which every thread of its process shares.
_sleep = time.sleep


def _gh_retry(run: _t.Callable[..., subprocess.CompletedProcess], cmd: list[str], **kw) -> subprocess.CompletedProcess:
    """`run(cmd)` for a `gh pr` call safe to repeat (a read, or `pr close`), tried again after a
    transient GitHub failure (`HTTP 502`, …) as `issues.Gh` does: one 502 must not fail the pass."""
    for attempt in range(_issues.RETRIES + 1):
        try:
            return run(cmd, **kw)
        except JudgeRunError as e:
            if not (_issues.transient(str(e)) and attempt < _issues.RETRIES):
                raise
            _sleep(_issues.retry_gap(str(e)))
    raise AssertionError("unreachable")


def _open_prs(run: _t.Callable[..., subprocess.CompletedProcess], gh: str) -> list[dict]:
    return json.loads(_gh_retry(run, [gh, "pr", "list", "--state", "open", "--json",
                                      "number,headRefName,title,url"]).stdout)


def _create_pr(run: _t.Callable[..., subprocess.CompletedProcess], gh: str, branch: str, title: str,
               body: str) -> str:
    """`gh pr create`, its URL. Not repeatable as is (a 502 can come back after GitHub opened it), so
    after a transient failure the open PRs are listed first and `branch`'s is taken if it's there."""
    cmd = [gh, "pr", "create", "--base", "main", "--head", branch, "--title", title, "--body-file", "-"]
    for attempt in range(_issues.RETRIES + 1):
        try:
            return run(cmd, input=body).stdout.strip()
        except JudgeRunError as e:
            if not (_issues.transient(str(e)) and attempt < _issues.RETRIES):
                raise
            _sleep(_issues.retry_gap(str(e)))
            made = next((p["url"] for p in _open_prs(run, gh) if p["headRefName"] == branch), None)
            if made:
                return made
    raise AssertionError("unreachable")


def pin(ref: str, repo: pathlib.Path = _REPO) -> str:
    """Fetch, then resolve `ref` to a commit SHA."""
    git_output("fetch", "--quiet", "origin", cwd=str(repo))   # offline still pins the local ref
    sha = git_output("rev-parse", "--verify", f"{ref}^{{commit}}", cwd=str(repo))
    if not sha:
        raise JudgeRunError("pin", f"can't resolve {ref!r}")
    return sha


def prepare_worktree(path: pathlib.Path, sha: str, repo: pathlib.Path = _REPO) -> None:
    """One persistent worktree, reset to `sha` each run, its `.pixi` reused (publish runs recital there)."""
    if not (path / ".git").exists():
        path.parent.mkdir(parents=True, exist_ok=True)
        _run(["git", "worktree", "add", "--detach", str(path), sha], cwd=repo, stage="worktree")
    else:
        # detach first: the last run left the worktree on its `judge-run/*` branch, and a reset
        # there would move that branch
        _run(["git", "checkout", "--quiet", "--detach"], cwd=path, stage="worktree")
        _run(["git", "reset", "--hard", "--quiet", sha], cwd=path, stage="worktree")
        # keep the env and deps; anything else an earlier run left behind goes
        _run(["git", "clean", "-fdx", "--quiet", "-e", ".pixi", "-e", ".env",
              "-e", "frontend/node_modules"], cwd=path, stage="worktree")
    if (repo / ".env").is_file() and (repo / ".env").resolve() != (path / ".env").resolve():
        shutil.copy(str(repo / ".env"), str(path / ".env"))
    head = git_output("rev-parse", "HEAD", cwd=str(path))
    if head != sha:
        raise JudgeRunError("worktree", f"worktree HEAD is {head}, expected {sha}")
    pixi = shutil.which("pixi")
    if not pixi:
        raise JudgeRunError("worktree", "pixi not on PATH")
    _run([pixi, "install"], cwd=path, stage="worktree")


def _models(record: dict) -> list[str]:
    """The model ids the pass's judge calls ran on (`judge.usage` → the total meter); [] for a failure
    record or one from before models were kept. Named in the commit and PR, never a pinned name."""
    total = (((record.get("run") or {}).get("spend") or {}).get("tokens") or {}).get("total") or {}
    return list(total.get("models") or [])


def _footer(record: dict) -> str:
    return footer({"model": ", ".join(_models(record))})


def _title(record: dict) -> str:
    """The count says the two kinds apart, as the body does: a plan-only pass opens this PR too."""
    rules, plans = len(_record.rule_proposals(record)), len(_record.plan_proposals(record))
    return f"judge: rule proposals {record['date']} ({rules} rule" + (f", {plans} plan)" if plans else ")")


def _pr_body(record: dict) -> str:
    """The proposals, and the rollup this PR carries to main."""
    rules, plans = _record.rule_proposals(record), _record.plan_proposals(record)
    lines = [f"Weekly judge, {record['date']}: **{len(rules)} rule proposal(s)**, from findings broken in enough "
             "different sessions" + (f", and **{len(plans)} plan review proposal(s)**, from the plan post-mortem"
                                     if plans else "") + ".", ""]
    lines += [f"- {p['id']} · {p['kind']}: {p['summary']}" for p in (*rules, *plans)]
    lines += ["", "Answer them in `pixi run judge-review`, after the bugs: *edit the rule* starts a session on "
              "it, *reject* drops it. This PR only carries `docs/ai-assist/EFFECTIVENESS.md` (`pixi run "
              "audit-rollup`) to main; merge it whenever. `pixi run judge-review` also shows each "
              "proposal's sources, from the pass's local record.", "", _footer(record)]
    return _public_text.no_local_paths("\n".join(lines) + "\n")


def publish(record: dict, *, worktree: pathlib.Path, run: _t.Callable[..., subprocess.CompletedProcess] = None) -> str:
    """Commit the rollup on `judge-run/<date>`, open the PR that says the proposals, close older ones.

    Runs in the persistent worktree, which sits at the pinned SHA. One open PR at a time: the record
    is already in the local store, so closing an unmerged one loses nothing. Returns the PR's URL.
    """
    run = run or (lambda cmd, **kw: _run(cmd, cwd=worktree, stage="publish", **kw))
    pixi, gh = shutil.which("pixi") or "pixi", shutil.which("gh") or "gh"
    branch = f"judge-run/{record['date']}"
    title = _title(record)
    run(["git", "checkout", "--quiet", "-B", branch])
    run([pixi, "run", "audit-rollup"])
    run(["git", "add", "docs/ai-assist"])
    recital = run([pixi, "run", "recital"]).stdout   # docs-only: no reviewer spawns, but the tails
    run(["git", "commit", "--quiet", "--allow-empty", "-F", "-"],
        input=f"{title}\n\n{recital.strip()}\n\n" + "\n".join(run_lines(_models(record))) + "\n")
    run(["git", "push", "--quiet", "--force", "-u", "origin", branch])
    existing = _open_prs(run, gh)
    mine = next((p["url"] for p in existing if p["headRefName"] == branch), None)
    url = mine or _create_pr(run, gh, branch, title, _pr_body(record))
    newest = newer_record(record)
    if newest:   # `--date <past>`: the newest record's PR stays open
        print(f"  {record['date']} isn't the newest pass record ({newest}); no run PR closed", file=sys.stderr)
        return url
    for p in existing:
        if p["headRefName"].startswith("judge-run/") and p["headRefName"] != branch:
            _gh_retry(run, [gh, "pr", "close", str(p["number"]), "--comment", f"Superseded by {url}."])
    return url


# ── the pass ───────────────────────────────────────────────────────────────────────────────────

def _now() -> str:
    return _dt.datetime.now(_dt.timezone.utc).replace(microsecond=0).isoformat().replace("+00:00", "Z")


def weekly(*, ref: str = "origin/main", worktree: pathlib.Path | None = None, date: str | None = None,
           live: bool = True, persist: bool = True,
           assign: _t.Callable | None = None, state: dict | None = None,
           projects: pathlib.Path | None = None, fixture_projects: pathlib.Path | None = None,
           coherence: _t.Callable[[pathlib.Path], dict] | None = None,
           plan_judge: _t.Callable | None = None) -> dict:
    """Run one pass; returns its record, unwritten.

    `live=False` checks the local `ref` without fetching or preparing the worktree (a re-run, a test).
    `persist=False` (a dry run) stages no fixture cut.
    `projects`: where the agent run records are (default: `run_reviews.projects_dir()`).
    `fixture_projects`: where to look for images meeting fixture requests (default: the
    `fixture_requests.ENV` variable, else the Cecelia config's projects dir; none → the step only lists
    the open requests). `coherence`: counts the checkout (default `coherence.run` on a live pass; a
    pass that isn't live counts nothing unless given one). `plan_judge`: the plan post-mortem's judge
    call (default `plan_postmortem.default_judge`). With `persist`, it also stages a cut per matched request outside the repo
    (`fixture_requests.stage_cuts`). `state` is
    updated as it goes (`stage`, `sha`), so a crash can say where it stopped.
    """
    state = state if state is not None else {}
    ts = _now()
    date = date or ts[:10]
    state["stage"] = "pin"
    wt = None
    if live:
        sha = state["sha"] = pin(ref)
        state["stage"] = "worktree"
        wt = worktree or default_worktree()
        prepare_worktree(wt, sha)
    else:
        sha = state["sha"] = git_output("rev-parse", "--verify", f"{ref}^{{commit}}", cwd=str(_REPO))
        if not sha:
            raise JudgeRunError("pin", f"can't resolve {ref!r}")
    reviews, history = _review.read_reviews(), _record.pass_records(before=date)
    events = list(read_events())
    state["stage"] = "run reviews"
    reviewed = _run_reviews.scan(projects)
    # open fixture requests against the source projects: counts on the record, names and staged cuts local
    state["stage"] = "fixture requests"
    fixtures = _fixture_requests.run(fixture_projects, write=persist)
    # whole-repo coherence counts at the pinned SHA, beside the last passes' (counts only, no queue)
    state["stage"] = "coherence"
    count = coherence or (_coherence.run if live else None)
    counts = _coherence.trend(count(wt or _REPO), history) if count else None
    failed: dict = {}   # step → why its judge didn't run; a usage limit raises instead
    state["stage"] = "rules"
    rules_tokens: dict = {}
    rows, proposals, bins, rules_usd = _rules.propose(events, date=date, assign=assign, meter=rules_tokens,
                                                      failures=failed,
                                                      answered=_review.rule_answers(history, reviews))
    # what later plan edits say about the plan reviews: cases, and proposals beside the rules step's
    state["stage"] = "plan post-mortem"
    plan_tokens: dict = {}
    plan_pm, plan_props, plan_usd = _plan_postmortem.run(
        events, date=date, sha=sha, history=history, judge=plan_judge, meter=plan_tokens, failures=failed,
        answered=_review.rule_answers(history, reviews))
    proposals = [*proposals, *plan_props]
    steps = {"rules": rules_tokens,
             **({"plan_postmortem": plan_tokens} if plan_tokens else {})}
    total: dict = {}
    for t in steps.values():
        _judge.add_tokens(total, t)
    spend = {"rules_usd": round(rules_usd, 4),
             **({"plan_postmortem_usd": round(plan_usd, 4)} if plan_usd else {}),
             "total_usd": round(rules_usd + plan_usd, 4),
             "tokens": {**steps, "total": total},
             "finding_bins": bins}
    record = _record.build(date, ts=ts, sha=sha, rules=rows, proposals=proposals, spend=spend,
                           agent_causes=_run_reviews.agent_causes(reviewed), fixture_requests=fixtures,
                           coherence=counts, plan_postmortem=plan_pm)
    record["run"].update(rules_window_days=_rules.WINDOW_DAYS, min_sessions=_rules.MIN_SESSIONS,
                         **({"failed": failed} if failed else {}))
    return record


def newer_record(record: dict) -> str | None:
    """The newest stored pass record's date when it is later than `record`'s (`--date <past>`), else
    None. Such a record closes none of the newer one's PRs."""
    newest = max((r["date"] for r in _record.pass_records()), default=record["date"])
    return newest if newest > record["date"] else None


def chart_step(record: dict, *, push: bool, repo: pathlib.Path) -> str:
    """The public charts (`chart.py`), best-effort: rendered from the store and, unless `--no-pr`,
    pushed to the `judge-assets` branch. What happened is kept on `run.chart`; nothing here fails the
    pass."""
    result = _chart.update(push=push, repo=repo)
    record["run"]["chart"] = result
    try:
        _record.write(record, force=True)
    except (OSError, ValueError) as w:
        print(f"  chart result not recorded: {w}", file=sys.stderr)
    if "error" in result:
        return f"chart failed: {result['error']}"
    return "chart " + (f"pushed {result['pushed'][:8]}" if "pushed" in result else
                       f"unchanged, not pushed" if result.get("skipped") else f"rendered to {result['path']}")


def _write_failure(date: str | None, stage: str, error: Exception, sha: str | None) -> None:
    """Write the failure record, unless that date already has a pass record: never replace data."""
    date = date or _now()[:10]
    dest = _record.store_root() / f"{date}.json"
    try:
        if dest.is_file() and _record.load(dest).get("kind") == "pass":
            print(f"  {dest} holds a pass record; the failure is in the cron log only", file=sys.stderr)
            return
        failed = _record.failure_record(date, stage=stage, error=f"{type(error).__name__}: {error}", sha=sha)
        print(f"  wrote {_record.write(failed, force=True)}", file=sys.stderr)
    except (OSError, ValueError, _record.RecordError) as w:
        print(f"  failure record not written: {w}", file=sys.stderr)


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--ref", default="origin/main", help="what to pin and check (default origin/main)")
    ap.add_argument("--worktree", type=pathlib.Path, help=f"persistent worktree (default {default_worktree()})")
    ap.add_argument("--date", help="record date (default: today, UTC)")
    ap.add_argument("--dry-run", action="store_true", help="print the record's markdown; write nothing")
    ap.add_argument("--no-pr", action="store_true", help="write the record; don't commit, push or open a PR")
    ap.add_argument("--projects-dir", type=pathlib.Path,
                    help=f"where the agent run records are (default {_run_reviews.projects_dir()})")
    ap.add_argument("--fixture-projects-dir", type=pathlib.Path,
                    help=f"projects to match fixture requests against (default ${_fixture_requests.ENV}, "
                         "else [dirs] projects in the Cecelia config)")
    args = ap.parse_args(argv)

    lock = try_lock(state_dir() / "judge.lock")   # on Windows two passes simply aren't guarded
    if lock is None:
        print("judge-weekly: another pass holds the lock; exiting", file=sys.stderr)
        return 1
    state = {"stage": "start", "sha": None}
    try:
        record = weekly(ref=args.ref, worktree=args.worktree, date=args.date, persist=not args.dry_run,
                        state=state, projects=args.projects_dir.expanduser() if args.projects_dir else None,
                        fixture_projects=args.fixture_projects_dir)
        if args.dry_run:
            print(_record.render_markdown(record))
            return 0
        path = _record.write(record, force=True)   # a rerun the same day replaces that day's record
        print(f"{record['date']}: {len(_record.rule_proposals(record))} rule proposal(s), "
              f"{len(_record.plan_proposals(record))} plan review proposal(s)\n"
              f"  tokens: {_record.tokens_line(record['run']['spend'])}\n"
              f"  spend (list price): {_record.spend_line(record['run']['spend'])}\n  wrote {path}")
        if record["proposals"] and not args.no_pr:
            state["stage"] = "publish"
            print(f"  PR {publish(record, worktree=args.worktree or default_worktree())}")
        print(f"  {chart_step(record, push=not args.no_pr, repo=args.worktree or default_worktree())}",
              file=sys.stderr)
        return 0
    except Exception as e:  # noqa: BLE001 — any crash still leaves a record
        where = e.stage if isinstance(e, JudgeRunError) else state["stage"]
        print(f"judge-weekly: failed at {where}: {type(e).__name__}: {e}", file=sys.stderr)
        limited = isinstance(e, _judge.RateLimited)
        if not args.dry_run:
            if limited:
                _note_rate_limit(e, where)
            # written even when a retry follows: the retry's pass record replaces it
            _write_failure(args.date, where, e, state["sha"])
        return EX_TEMPFAIL if limited else 1
    finally:
        lock.close()


if __name__ == "__main__":
    sys.exit(main())
