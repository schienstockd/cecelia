#!/usr/bin/env python3
"""Weekly judge — the pass: pin, sweep the bugs, verify them, tally the rules, record, publish.

Design: docs/ai-assist/WEEKLY_JUDGE.md.

Python does everything deterministic: the lock, pinning `origin/main`, the persistent worktree, the
record and the PR. `claude -p` is used three ways, each capped: the bug sweep's one tool-less call
(`bugs.py`), read-only verify agents in a sandbox (`verify.py`), and the finding→rule mapping
(`rules.py`). The owner's answers since the last pass (`pixi run judge-review`) are folded into the
previous record first, so a `wont_fix` bug is not carried. Then the agent run records' reviews
(`run_reviews.py`): each new `guide` / `platform` cause a person set is logged as an
`agent_run_finding`, so the sweep opens it; `agent` causes are listed per guide in the record.

A crash at any stage still writes a failure record, so a missing week is visible rather than silent.
So does a usage limit (`judge.RateLimited`): no later call could run, and a record where nothing
was judged would read like a quiet week. That one exits `EX_TEMPFAIL` and leaves the reset time in
`judge-ratelimit.json`; `cron_pass.sh` waits for it and reruns the pass, and while a retry will follow
(`JUDGE_RETRY_LEFT` > 0 and the reset within `RETRY_MAX_WAIT`) no FAILED PR is opened. A step whose judge failed any other way still records,
and the record and PR say which step didn't run (`run.failed`).

Usage:
    pixi run judge-weekly                  # pin origin/main, sweep, verify, record, issues + status comment
    pixi run judge-weekly -- --no-pr       # write the record and mirror the issues; no rules PR
    pixi run judge-weekly -- --dry-run     # print the record; write nothing
    pixi run judge-weekly -- --no-issues   # the old layout: the record in a PR, no issues

The issue layout is the default (docs/todo/JUDGE_WORKFLOW_PLAN.md D7–D12): the open bugs are
mirrored to issues (`issues.py`), the pinned *Judge status* issue gets one comment, and a PR is
opened only when there are rule proposals, holding `EFFECTIVENESS.md`. The record isn't committed;
its rendered markdown sits beside the JSON in the store. A failed pass comments on the status issue
instead of opening a FAILED PR. `--no-issues` (or `JUDGE_ISSUES=0`) opens the record PR instead.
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
from cecelia.effectiveness.judge_staleness import backlog_warning  # noqa: E402
from cecelia.effectiveness.state import judge_worktree, state_dir, try_lock  # noqa: E402
from cecelia.utils.atomic_io import write_json_atomic  # noqa: E402


def _load_sibling(name: str):
    spec = _importlib_util.spec_from_file_location(f"_judge_{name}", pathlib.Path(__file__).parent / f"{name}.py")
    mod = _importlib_util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


_record = _load_sibling("record")
_review = _load_sibling("review")
_bugs = _load_sibling("bugs")
_verify = _load_sibling("verify")
_rules = _load_sibling("rules")
_judge = _load_sibling("judge")
_run_reviews = _load_sibling("run_reviews")
_fixture_requests = _load_sibling("fixture_requests")
_coherence = _load_sibling("coherence")
_plan_postmortem = _load_sibling("plan_postmortem")
_issues = _load_sibling("issues")
_chart = _load_sibling("chart")
_agent_found = _load_sibling("agent_found")


#: Exit code of a pass stopped by the usage limit (sysexits `EX_TEMPFAIL`): `cron_pass.sh` retries it.
EX_TEMPFAIL = _judge.EX_TEMPFAIL
#: A reset further off than this isn't waited for: that attempt is the last, and opens the FAILED PR.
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
    if record.get("kind") == "failure":
        return f"judge: run record {record['date']} (FAILED)"
    n = sum(b["status"] == "open" for b in record["bugs"])
    return f"judge: run record {record['date']} ({n} open bug{'s' if n != 1 else ''})"


def _pr_body(record: dict) -> str:
    date, rel = record["date"], f"{_record.MIRROR_REL}/{record['date']}.md"
    if record.get("kind") == "failure":
        return (f"The weekly judge pass for {date} **failed** at `{record['run']['stage']}`: "
                f"`{record['run']['error']}`.\n\nRecord: `{rel}`. The previous run's PR stays open."
                f"\n\n{_footer(record)}\n")
    bugs = record["bugs"]
    n = {k: sum(b["status"] == k for b in bugs) for k in ("open", "gone", "parked")}
    new = sum(_record.newly_open(b, date) for b in bugs)
    # a `reverify` bug verify didn't reach still holds its verdict from before the fix: not checked
    verified = sum(b["status"] == "open" and bool(b.get("verify")) and not b.get("reverify") for b in bugs)
    decide = len(record["queue"])
    landed, confirmed = _record.landed_counts(bugs)
    # fixed: what is gone, and a `dismissed` bug with a landed fix or that verify found fixed (a repeated error)
    due = sum(b["status"] == "parked" and bool(b.get("recheck")) for b in bugs)
    fixed = n["gone"] + sum(b["status"] == "dismissed" and (bool(b.get("fix_landed")) or _record.verified_fixed(b))
                            for b in bugs)
    lines = [f"Weekly judge, {date}. Record: [`{rel}`]({rel}). Point a session at it to work the bugs.", "",
             f"**Bugs: {n['open']} open** ({verified} verified, {new} new)"
             + (f", {n['parked']} parked (can't happen yet" + (f"; {due} due a re-check" if due else "") + ")"
                if n["parked"] else "")
             + f", {fixed} fixed since the last pass"
             + (f", {landed - confirmed} more with a fix landed, awaiting re-check" if landed > confirmed else "")
             + f", {_record.backlog_line(record)}"
             + (f", {decide} for you to decide (`pixi run judge-review`)" if decide else "") + "."]
    failed = record["run"].get("failed") or {}
    if failed.get("sweep"):
        lines += ["", f"**The bug sweep's judge failed** (`{_record.one_line(failed['sweep'])}`): nothing was "
                      "re-checked, so open bugs stay open and new findings wait for the next pass."]
    agents = (record["run"]["spend"].get("verify") or {}).get("failed")
    if agents:
        lines += ["", f"**Verify:** {agents} bug(s) unverified, their agent failed (the cron log has why)."]
    waiting = _record.verify_waiting(record["run"]["spend"])
    if waiting:
        lines += ["", f"**Verify:** {waiting}; the next pass verifies them."]
    props = _record.rule_proposals(record)
    lines += ["", f"**Rules: {len(props)} proposal(s).**" if props else
              f"**Rules: the judge failed** (`{_record.one_line(failed['rules'])}`), nothing tallied."
              if failed.get("rules") else "**Rules:** nothing broken in enough sessions."]
    lines += [f"- {p['id']} · {p['kind']}: {p['summary']}" for p in props]
    plan_props = _record.plan_proposals(record)
    if plan_props or failed.get("plan_postmortem"):
        lines += ["", f"**Plan review: {len(plan_props)} proposal(s).**" if plan_props else
                  f"**Plan post-mortem: the judge failed** (`{_record.one_line(failed['plan_postmortem'])}`)."]
        lines += [f"- {p['id']} · {p['kind']}: {p['summary']}" for p in plan_props]
    lines += ["", f"- Tokens: {_record.tokens_line(record['run']['spend'])}",
              f"- Spend (list price): {_record.spend_line(record['run']['spend'])}", "", _footer(record)]
    return "\n".join(lines) + "\n"


#: How a rules-only PR's title starts: what tells it from a full-record PR on the same `judge-run/*` branches.
_RULES_PREFIX = "judge: rule proposals "


def _rules_title(record: dict) -> str:
    """The count says the two kinds apart, as the body does: a plan-only pass opens this PR too."""
    rules, plans = len(_record.rule_proposals(record)), len(_record.plan_proposals(record))
    return f"{_RULES_PREFIX}{record['date']} ({rules} rule" + (f", {plans} plan)" if plans else ")")


def _rules_body(record: dict) -> str:
    """The rules-only PR (issue layout): the proposals, and the rollup this PR carries to main."""
    rules, plans = _record.rule_proposals(record), _record.plan_proposals(record)
    lines = [f"Weekly judge, {record['date']}: **{len(rules)} rule proposal(s)**, from findings broken in enough "
             "different sessions" + (f", and **{len(plans)} plan review proposal(s)**, from the plan post-mortem"
                                     if plans else "") + ". The bugs are issues (label `judge-bug`); the pinned "
             "*Judge status* issue has this pass's summary.", ""]
    lines += [f"- {p['id']} · {p['kind']}: {p['summary']}" for p in (*rules, *plans)]
    lines += ["", "Answer them in `pixi run judge-review`, after the bugs: *edit the rule* starts a session on "
              "it, *reject* drops it. This PR only carries `docs/ai-assist/EFFECTIVENESS.md` (`pixi run "
              "audit-rollup`) to main; merge it whenever. `pixi run judge-review` also shows each "
              "proposal's sources, from the pass's local record.", "", _footer(record)]
    return _public_text.no_local_paths("\n".join(lines) + "\n")


def publish(record: dict, *, worktree: pathlib.Path, run: _t.Callable[..., subprocess.CompletedProcess] = None,
            rules_only: bool = False) -> str:
    """Commit the record on `judge-run/<date>`, open its PR, close older ones (a failure closes none).

    Runs in the persistent worktree, which sits at the pinned SHA. One open PR at a time: the record
    is already in the local store, so closing an unmerged one loses nothing. Returns the PR's URL.
    `rules_only` (the issue layout): the PR holds the rollup, not the record, and says the proposals.
    """
    run = run or (lambda cmd, **kw: _run(cmd, cwd=worktree, stage="publish", **kw))
    pixi, gh = shutil.which("pixi") or "pixi", shutil.which("gh") or "gh"
    branch = f"judge-run/{record['date']}"
    title, body = (_rules_title(record), _rules_body(record)) if rules_only else (_title(record), _pr_body(record))
    run(["git", "checkout", "--quiet", "-B", branch])
    if not rules_only:
        _record.write(record, mirror=True, force=True, mirror_dir=worktree / _record.MIRROR_REL)
    if record.get("kind") != "failure":
        run([pixi, "run", "audit-rollup"])
    run(["git", "add", "docs/ai-assist"])
    recital = run([pixi, "run", "recital"]).stdout   # docs-only: no reviewer spawns, but the tails
    run(["git", "commit", "--quiet", *(["--allow-empty"] if rules_only else []), "-F", "-"],
        input=f"{title}\n\n{recital.strip()}\n\n" + "\n".join(run_lines(_models(record))) + "\n")
    run(["git", "push", "--quiet", "--force", "-u", "origin", branch])
    existing = _open_prs(run, gh)
    mine = next((p["url"] for p in existing if p["headRefName"] == branch), None)
    url = mine or _create_pr(run, gh, branch, title, body)
    if record.get("kind") == "failure":   # it supersedes nothing: the last pass's bugs are still the work list
        return url
    newest = newer_record(record)
    if newest:   # `--date <past>`: the newest record's PR stays open, as its issues do
        print(f"  {record['date']} isn't the newest pass record ({newest}); no run PR closed", file=sys.stderr)
        return url
    close_run_prs(f"Superseded by {url}.", keep=branch, run=run, existing=existing)
    return url


def close_run_prs(comment: str, *, keep: str | None = None, run: _t.Callable[..., subprocess.CompletedProcess] = None,
                  existing: list[dict] | None = None, records_only: bool = False) -> list[int]:
    """Close every open `judge-run/*` PR but `keep`'s, with `comment`; their numbers. `records_only`
    leaves a rules-only PR open: a pass with no proposals has nothing to supersede it, and its
    `EFFECTIVENESS.md` still has to reach main."""
    run = run or (lambda cmd, **kw: _run(cmd, cwd=_REPO, stage="publish", **kw))
    gh = shutil.which("gh") or "gh"
    if existing is None:
        existing = _open_prs(run, gh)
    closed = [p["number"] for p in existing if p["headRefName"].startswith("judge-run/") and p["headRefName"] != keep
              and not (records_only and (p.get("title") or "").startswith(_RULES_PREFIX))]
    for n in closed:
        _gh_retry(run, [gh, "pr", "close", str(n), "--comment", comment])
    return closed


# ── the pass ───────────────────────────────────────────────────────────────────────────────────

def _now() -> str:
    return _dt.datetime.now(_dt.timezone.utc).replace(microsecond=0).isoformat().replace("+00:00", "Z")


def weekly(*, ref: str = "origin/main", worktree: pathlib.Path | None = None, date: str | None = None,
           live: bool = True, persist: bool = True, bug_judge: _t.Callable | None = None,
           merged_prs: _t.Callable | None = None, verifier: _t.Callable | None = None,
           assign: _t.Callable | None = None, state: dict | None = None,
           projects: pathlib.Path | None = None, fixture_projects: pathlib.Path | None = None,
           coherence: _t.Callable[[pathlib.Path], dict] | None = None,
           plan_judge: _t.Callable | None = None, agent_found: _t.Callable | None = None) -> dict:
    """Run one pass; returns its record, unwritten.

    `live=False` checks the local `ref` without fetching or preparing the worktree (a re-run, a test).
    `persist=False` (a dry run) leaves the earlier records in the store and the log untouched.
    `projects`: where the agent run records are (default: `run_reviews.projects_dir()`).
    `fixture_projects`: where to look for images meeting fixture requests (default: the
    `fixture_requests.ENV` variable, else the Cecelia config's projects dir; none → the step only lists
    the open requests). `coherence`: counts the checkout (default `coherence.run` on a live pass; a
    pass that isn't live counts nothing unless given one). `plan_judge`: the plan post-mortem's judge
    call (default `plan_postmortem.default_judge`). `agent_found(events, pass_ts, write)`: the open
    agent-found issues as new event rows, and the closed ones (default `agent_found.intake` with the
    owner's `gh` on a live pass; none otherwise). With `persist`, it also stages a cut per matched request outside the repo
    (`fixture_requests.stage_cuts`). `state` is
    updated as it goes (`stage`, `sha`), so a crash can say where it stopped.
    """
    state = state if state is not None else {}
    ts = _now()
    date = date or ts[:10]
    state["stage"] = "pin"
    rerun = None   # an untested bug's function is mutated again in the pinned worktree
    wt = None
    if live:
        sha = state["sha"] = pin(ref)
        state["stage"] = "worktree"
        wt = worktree or default_worktree()
        prepare_worktree(wt, sha)
        rerun = lambda file, lo, hi: _bugs.default_rerun(file, lo, hi, root=wt, env=clean_env())   # noqa: E731
    else:
        sha = state["sha"] = git_output("rev-parse", "--verify", f"{ref}^{{commit}}", cwd=str(_REPO))
        if not sha:
            raise JudgeRunError("pin", f"can't resolve {ref!r}")
    # the owner's answers since the last pass go into the earlier records first, so a `wont_fix`
    # bug is not carried. The previous record also takes answers given to an older one after it
    # started: the owner was still working that one, and its next chance to apply is now
    state["stage"] = "reviews"
    reviews = _review.read_reviews()
    history = []
    earlier_records = _record.pass_records(before=date)
    for i, earlier in enumerate(earlier_records):
        last = i == len(earlier_records) - 1
        applied = _review.apply_reviews(earlier, reviews, older=earlier_records[:i] if last else ())
        if persist and applied != earlier:
            _record.write(applied, force=True)
        history.append(applied)
    previous = history[-1] if history else None
    events = list(read_events())
    # a person's causes on run records: new `guide` / `platform` ones join the log the sweep reads
    state["stage"] = "run reviews"
    reviewed = _run_reviews.scan(projects)
    events += _run_reviews.log_new(reviewed, events, pass_ts=ts, write=persist)
    # open fixture requests against the source projects: counts on the record, names and staged cuts local
    state["stage"] = "fixture requests"
    fixtures = _fixture_requests.run(fixture_projects, write=persist)
    # whole-repo coherence counts at the pinned SHA, beside the last passes' (counts only, no queue)
    state["stage"] = "coherence"
    count = coherence or (_coherence.run if live else None)
    counts = _coherence.trend(count(wt or _REPO), history) if count else None
    failed: dict = {}   # step → why its judge didn't run; a usage limit raises instead
    # issues agents filed for what they saw and didn't fix: each joins the sweep as a bug
    state["stage"] = "agent-found issues"
    intake = agent_found or (_default_intake if live else None)
    closed: dict[int, str] = {}
    if intake:
        try:
            rows, closed = intake(events, ts, persist)
            events += rows
        except Exception as e:   # noqa: BLE001 — GitHub down or a bad issue: they wait for the next pass
            failed["agent_found"] = f"{type(e).__name__}: {e}"[:300]
    state["stage"] = "bugs"
    sweep_tokens: dict = {}
    bugs, sweep_usd = _bugs.sweep(events, date=date, sha=sha, previous=previous, judge=bug_judge,
                                  merged_prs=merged_prs, meter=sweep_tokens, failures=failed, rerun=rerun)
    bugs = _agent_found.settle(bugs, closed)
    state["stage"] = "verify"
    bugs, verified = _verify.verify(bugs, date=date, sha=sha, agent=verifier)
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
    steps = {"sweep": sweep_tokens, "verify": verified.get("tokens") or {}, "rules": rules_tokens,
             **({"plan_postmortem": plan_tokens} if plan_tokens else {})}
    total: dict = {}
    for t in steps.values():
        _judge.add_tokens(total, t)
    spend = {"sweep_usd": round(sweep_usd, 4), "verify_usd": verified["usd"], "rules_usd": round(rules_usd, 4),
             **({"plan_postmortem_usd": round(plan_usd, 4)} if plan_usd else {}),
             "total_usd": round(sweep_usd + verified["usd"] + rules_usd + plan_usd, 4), "verify": verified,
             "tokens": {**steps, "total": total},
             "finding_bins": bins}
    record = _record.build(date, ts=ts, sha=sha, bugs=bugs, rules=rows, proposals=proposals, spend=spend,
                           agent_causes=_run_reviews.agent_causes(reviewed), fixture_requests=fixtures,
                           coherence=counts, plan_postmortem=plan_pm)
    record["run"].update(rules_window_days=_rules.WINDOW_DAYS, min_sessions=_rules.MIN_SESSIONS,
                         swept=list(_bugs.SOURCES),
                         backlog_last=_record.backlog(previous["bugs"]) if previous else None,
                         **({"failed": failed} if failed else {}))
    return record


def _default_intake(events: list[dict], pass_ts: str, write: bool) -> tuple[list[dict], dict[int, str]]:
    return _agent_found.intake(_issues.Gh(_issues.repo_slug()), events, pass_ts=pass_ts, write=write)


def newer_record(record: dict) -> str | None:
    """The newest stored pass record's date when it is later than `record`'s (`--date <past>`), else
    None. Such a record acts on nothing a newer one owns: not the issues, not the open run PRs."""
    newest = max((r["date"] for r in _record.pass_records()), default=record["date"])
    return newest if newest > record["date"] else None


def mirror_issues(record: dict, gh: "_issues.Gh | None" = None) -> dict:
    """The issue mirror for this pass's record, its report kept on `run.issues`. A failure is said
    there and on stderr, never fails the pass: the record is written, and the next pass catches up."""
    earlier = _review.applied_pass_records(before=record["date"])   # a dropped bug's close says the owner's answer
    newest = newer_record(record)
    if newest:
        # the issues mirror the newest record, as `judge-issues --apply` insists: an older one
        # (`--date` in the past) would close or reopen them from superseded state
        report = {"error": f"{record['date']} isn't the newest pass record ({newest}); issues not mirrored",
                  "superseded_by": newest}
        record["run"]["issues"] = report
        _record.write(record, force=True)
        return report
    try:
        gh = gh or _issues.Gh(_issues.repo_slug())
        report = _issues.mirror(record, gh=gh, previous=earlier[-1] if earlier else None,
                                uids=_issues.known_uids(), persist=lambda r: _record.write(r, force=True))
    except Exception as e:  # noqa: BLE001 — the record stands; the mirror reports what stopped it
        report = {"error": f"{type(e).__name__}: {e}"}
    record["run"]["issues"] = report
    _record.write(record, force=True)
    return report


def issues_on(args: argparse.Namespace) -> bool:
    """The issue layout, the default: off only with `--no-issues` or `JUDGE_ISSUES=0`. `--issues` /
    `JUDGE_ISSUES=1` (how the timer's unit turned it on before it was the default) still say on."""
    return bool(args.issues) or not args.no_issues and os.environ.get("JUDGE_ISSUES") != "0"


def post_status(record: dict, report: dict | None, *, pr: str | None = None,
                gh: "_issues.Gh | None" = None) -> str:
    """The pass's comment on the pinned Judge status issue; one line saying what happened. A failed
    comment is kept on the record too (`run.status_comment`), so the recital console says so."""
    try:
        gh = gh or _issues.Gh(_issues.repo_slug())
        paths = sorted(_record.store_root().glob("*.json"))
        warning = backlog_warning(paths) if record.get("kind") != "failure" else None
        n = _issues.post_status(gh, _issues.status_text(record, report, repo=gh.repo, pr=pr, warning=warning))
        return f"status comment on {_issues.issue_url(gh.repo, n)}" if n else "status comment (dry run)"
    except Exception as e:  # noqa: BLE001 — the record stands; the cron log has why
        record["run"]["status_comment"] = {"error": f"{type(e).__name__}: {e}"}
        try:
            _record.write(record, force=True)
        except (OSError, ValueError) as w:
            print(f"  status comment failure not recorded: {w}", file=sys.stderr)
        return f"status comment failed: {type(e).__name__}: {e}"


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


def _write_failure(date: str | None, stage: str, error: Exception, sha: str | None) -> dict | None:
    """Write the failure record, unless that date already has a pass record: never replace data."""
    date = date or _now()[:10]
    dest = _record.store_root() / f"{date}.json"
    try:
        if dest.is_file() and _record.load(dest).get("kind") == "pass":
            print(f"  {dest} holds a pass record; the failure is in the cron log only", file=sys.stderr)
            return None
        failed = _record.failure_record(date, stage=stage, error=f"{type(error).__name__}: {error}", sha=sha)
        print(f"  wrote {_record.write(failed, force=True)[0]}", file=sys.stderr)
        return failed
    except (OSError, ValueError, _record.RecordError) as w:
        print(f"  failure record not written: {w}", file=sys.stderr)
        return None


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--ref", default="origin/main", help="what to pin and check (default origin/main)")
    ap.add_argument("--worktree", type=pathlib.Path, help=f"persistent worktree (default {default_worktree()})")
    ap.add_argument("--date", help="record date (default: today, UTC)")
    ap.add_argument("--dry-run", action="store_true", help="print the record's markdown; write nothing")
    ap.add_argument("--no-pr", action="store_true", help="write the record; don't commit, push or open a PR")
    ap.add_argument("--issues", action="store_true", help="the issue layout (the default; kept for old units)")
    ap.add_argument("--no-issues", action="store_true",
                    help="the old layout: the record in a PR, no issues or status comment (also JUDGE_ISSUES=0)")
    ap.add_argument("--projects-dir", type=pathlib.Path,
                    help=f"where the agent run records are (default {_run_reviews.projects_dir()})")
    ap.add_argument("--fixture-projects-dir", type=pathlib.Path,
                    help=f"projects to match fixture requests against (default ${_fixture_requests.ENV}, "
                         "else [dirs] projects in the Cecelia config)")
    args = ap.parse_args(argv)

    lock = try_lock(state_dir() / "judge.lock")   # on Windows two passes simply aren't guarded
    if lock is None:
        print("judge-weekly: another pass holds the lock; exiting", file=sys.stderr)
        return 0
    state = {"stage": "start", "sha": None}
    try:
        record = weekly(ref=args.ref, worktree=args.worktree, date=args.date, persist=not args.dry_run,
                        state=state, projects=args.projects_dir.expanduser() if args.projects_dir else None,
                        fixture_projects=args.fixture_projects_dir)
        if args.dry_run:
            print(_record.render_markdown(record))
            return 0
        path = _record.write(record, force=True)[0]   # a rerun the same day replaces that day's record
        n = sum(b["status"] == "open" for b in record["bugs"])
        print(f"{record['date']}: {n} open bug(s), {len(_record.rule_proposals(record))} rule proposal(s), "
              f"{len(_record.plan_proposals(record))} plan review proposal(s)\n"
              f"  tokens: {_record.tokens_line(record['run']['spend'])}\n"
              f"  spend (list price): {_record.spend_line(record['run']['spend'])}\n  wrote {path}")
        if issues_on(args):
            state["stage"] = "issues"
            report = mirror_issues(record)
            print("  issues: " + ("failed: " + report["error"] if "error" in report else
                                  "; ".join(_issues.report_lines(report))), file=sys.stderr)
            pr = None
            if not args.no_pr:
                state["stage"] = "publish"
                if record["proposals"]:
                    pr = publish(record, worktree=args.worktree or default_worktree(), rules_only=True)
                    print(f"  PR {pr}")
                elif newer_record(record):   # `--date <past>`: the newest record's PRs aren't this one's to close
                    print(f"  no run PR closed: {record['date']} isn't the newest pass record", file=sys.stderr)
                else:   # the record PRs from before the switch: the status issue replaces them
                    close_run_prs("Superseded by the pinned Judge status issue (label `judge-status`).",
                                  records_only=True)
            print(f"  {post_status(record, report, pr=pr)}", file=sys.stderr)
        elif not args.no_pr:
            state["stage"] = "publish"
            print(f"  PR {publish(record, worktree=args.worktree or default_worktree())}")
        print(f"  {chart_step(record, push=not args.no_pr, repo=args.worktree or default_worktree())}",
              file=sys.stderr)
        return 0
    except Exception as e:  # noqa: BLE001 — any crash still leaves a record
        where = e.stage if isinstance(e, JudgeRunError) else state["stage"]
        print(f"judge-weekly: failed at {where}: {type(e).__name__}: {e}", file=sys.stderr)
        limited = isinstance(e, _judge.RateLimited)
        retrying = limited and not args.dry_run and _note_rate_limit(e, where)
        if not args.dry_run:
            # written even when a retry follows: the retry's pass record replaces it
            failed = _write_failure(args.date, where, e, state["sha"])
            # a failure gets its PR too, once there is a worktree at the pinned SHA to commit from;
            # not while a retry follows, which would open its own
            if failed and issues_on(args) and not retrying:
                print(f"  {post_status(failed, None)}", file=sys.stderr)
            elif failed and not args.no_pr and not retrying and where not in ("start", "pin", "worktree", "publish"):
                try:
                    print(f"  PR {publish(failed, worktree=args.worktree or default_worktree())}", file=sys.stderr)
                except Exception as p:  # noqa: BLE001
                    print(f"  failure PR not opened: {p}", file=sys.stderr)
        return EX_TEMPFAIL if limited else 1
    finally:
        lock.close()


if __name__ == "__main__":
    sys.exit(main())
