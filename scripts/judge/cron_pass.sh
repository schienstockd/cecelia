#!/usr/bin/env bash
# Scheduled (systemd user timer, Tuesday 23:59) `pixi run judge-weekly` pass.
#
# Wraps the pass with (a) logging to `~/.cecelia-effectiveness/cron/`, (b) a `nice`/`ionice` bump so
# a mid-run pass doesn't fight interactive work, (c) the lock the overnight agent runs share
# (`scripts/agent_eval/cron_night.sh`), so the two never overlap. `--pinned` checks the commit this
# checkout sits on (the unit has just reset it to origin/main) instead of fetching again.
#
# (d) The usage limit. A pass that hits it exits 75 (`EX_TEMPFAIL`) and writes `judge-ratelimit.json`
# with the reset time and whether to `retry` (weekly.py decides: attempts left, reset within 8h).
# This waits until 5 min after the reset and reruns the whole pass, at most MAX_ATTEMPTS times. The
# lock stays held through the wait: an overnight agent run would hit the same limit. A rerun pins
# the same commit: `--ref HEAD` is this checkout, and a pass that stops on the limit never commits.
#
# `--sync` resets this checkout to origin/main (the judge unit's ExecStartPre); `--chart` does that
# and redraws the public charts (systemd/weekly-chart.service). Both under the same lock, so neither
# resets the worktree under a running pass.
#
# (e) Then the fixes. A pass that succeeds runs `judge-review --auto` on the record it just wrote: every
# bug verify called `fix`, one sandboxed session and PR each, never a merge. Same lock, its own log
# (`auto-*.log`). It starts no session past AUTO_UNTIL_SEC after this script started, so the last one
# ends before the unit's 12h timeout kills it mid-way. Its exit never changes the pass's: a failed
# session or the usage limit leaves the rest for next week. `JUDGE_AUTO_FIX=0` in the unit skips it.
# Before it, `judge-deps` works the dependency-bot PRs whose CI is red (one session and PR each, the
# same fence and deadline, `deps-*.log`): they block every update behind them, and are usually 0-2.
# `JUDGE_DEPS_FIX=0` skips that. After it, `judge-gaps` closes the easiest few coherence gaps from
# docs/architecture/gaps.md (one session and PR each, the same fence and deadline, `gaps-*.log`): last,
# because a gap is never urgent. `JUDGE_GAPS_FIX=0` skips that.
#
# (f) Before the pass, the request ledger: `pixi run requests` opens this week's `requests/<date>` PR
# from the local request store (docs/todo/REQUEST_LEDGER_PLAN.md, decision 8). Plain code, no model,
# so it neither waits on the usage limit nor depends on the pass succeeding; it runs once, not per
# attempt. Same lock, `requests-*.log`; its exit never changes the pass's. `JUDGE_REQUESTS=0` skips it.
#
# (g) Last, the tidy: `park-finish` stops the parked sessions released at 20:00 whose PR has merged
# (docs/todo/PARK_RELEASE_PLAN.md), then `prune-worktrees --remove` takes every worktree that is merged,
# clean and no longer in use, theirs and the fix agent's. Plain code, its own log (`tidy-*.log`), never
# fails the run. `JUDGE_TIDY=0` skips it.
#
# `--fix` is the nightly fix window (systemd/nightly-fix.timer): sync, verify the bugs the pass's verify cap
# left waiting on the newest record (`judge-verify --write`, `verify-*.log`; unverified, `--auto` can't take
# them and they reach the owner as cards; `JUDGE_VERIFY_TOPUP=0` skips it), then only `judge-review --auto` on
# the newest record, starting no session FIX_UNTIL_SEC in, so the last one ends before the morning and the
# usage window it opened has reset by then (a limit wait never runs past the deadline: `auto_fix.py`).
# Same lock, so it skips a night a judge pass (or anything else here) is running; `--auto` itself
# refuses while a hand-started run holds `auto_run.lock`.
#
# Called by systemd/weekly-judge.service — see that dir's README. Fails loudly (exit non-zero) so
# `systemctl --user status weekly-judge.service` shows red. Design: docs/ai-assist/WEEKLY_JUDGE.md.

set -euo pipefail

TASK_ARGS=()
MODE=pass
case "${1:-}" in
    --pinned) TASK_ARGS=(--ref HEAD) ;;
    --sync) MODE=sync ;;
    --chart) MODE=chart ;;
    --fix) MODE=fix ;;
esac

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/../.." && pwd)"
LOG_DIR="${CECELIA_EVAL_CRON_LOG_DIR:-$HOME/.cecelia-effectiveness/cron}"
# beside events.jsonl, like weekly.py's `ratelimit_path()`
STATE_DIR="$(dirname "${CECELIA_EFFECTIVENESS_LOG:-$HOME/.cecelia-effectiveness/events.jsonl}")"
LIMIT_FILE="$STATE_DIR/judge-ratelimit.json"
MAX_ATTEMPTS=3
EX_TEMPFAIL=75
AFTER_RESET_SEC=300
SLEEP="${CECELIA_JUDGE_SLEEP:-sleep}"   # tests stand `true` in
SYSTEMCTL="${CECELIA_JUDGE_SYSTEMCTL:-systemctl}"   # tests stand a recorder in
mkdir -p "$LOG_DIR"
TS="$(date -u +%Y%m%dT%H%M%SZ)"
case "$MODE" in chart|fix) LOG_FILE="$LOG_DIR/$MODE-$TS.log" ;; *) LOG_FILE="$LOG_DIR/judge-$TS.log" ;; esac
AUTO_LOG_FILE="$LOG_DIR/auto-$TS.log"
DEPS_LOG_FILE="$LOG_DIR/deps-$TS.log"
GAPS_LOG_FILE="$LOG_DIR/gaps-$TS.log"
VERIFY_LOG_FILE="$LOG_DIR/verify-$TS.log"
REQUESTS_LOG_FILE="$LOG_DIR/requests-$TS.log"
TIDY_LOG_FILE="$LOG_DIR/tidy-$TS.log"
STARTED_S=$(date +%s)
# The unit's TimeoutStartSec is 12h: 4h left for the last session (the longest seen so far took ~2.5h,
# most of it waiting on its PR's CI).
AUTO_UNTIL_SEC=$((8 * 3600))
# The nightly window (00:45 start): no session starts after 04:45, so the last ends about 05:30, or
# later when a bundle waiting on CI (`CI_OVERLAP`) still has a CI round to go: the unit's 8h covers it.
FIX_UNTIL_SEC=$((4 * 3600))
[ "$MODE" = fix ] && AUTO_UNTIL_SEC=$FIX_UNTIL_SEC

log() { echo "$(date -Is) $*" | tee -a "$LOG_FILE" >&2; }

run_pass() {   # $1 = attempt; returns the pass's exit code
    local attempt=$1
    {
        echo "=== judge pass started $(date -Is) (attempt $attempt/$MAX_ATTEMPTS) ==="
        echo "repo: $REPO_ROOT"
        echo "pixi: $(command -v pixi || echo '(not found)')"
        cd "$REPO_ROOT"
        rc=0
        JUDGE_RETRY_LEFT=$((MAX_ATTEMPTS - attempt)) \
            nice -n 10 ionice -c 3 pixi run judge-weekly ${TASK_ARGS[@]+"${TASK_ARGS[@]}"} || rc=$?
        echo "=== judge pass finished $(date -Is) (exit $rc) ==="
        exit "$rc"
    } 2>&1 | tee -a "$LOG_FILE"
    return "${PIPESTATUS[0]}"
}

run_unattended() {   # $1 = its off-switch var, $2 = its log file, the rest = the pixi task; never fails the pass
    local switch=$1 file=$2 label rc=0
    shift 2
    label="${*}"
    if [ "${!switch:-1}" = 0 ]; then
        log "$switch=0: $label skipped"
        return 0
    fi
    (cd "$REPO_ROOT" && nice -n 10 ionice -c 3 pixi run "$@" --until "$((STARTED_S + AUTO_UNTIL_SEC))") \
        2>&1 | tee -a "$file" || rc=${PIPESTATUS[0]}
    case "$rc" in
        0) ;;
        "$EX_TEMPFAIL") log "$label stopped on the usage limit; the rest wait for the next run" ;;
        *) log "$label exited $rc (see $file); the pass itself succeeded" ;;
    esac
    return 0
}

tidy() {   # the night's sessions are done: stop the released ones that merged, then remove merged worktrees
    local rc=0
    if [ "${JUDGE_TIDY:-1}" = 0 ]; then
        log "JUDGE_TIDY=0: tidy skipped"
        return 0
    fi
    (cd "$REPO_ROOT" && pixi run park-finish; pixi run prune-worktrees --remove) \
        2>&1 | tee -a "$TIDY_LOG_FILE" || rc=${PIPESTATUS[0]}
    [ "$rc" = 0 ] || log "tidy exited $rc (see $TIDY_LOG_FILE)"
    return 0
}

sync_worktree() {   # this checkout to origin/main; the fetch retries because this machine's resolver drops
    # lookups now and then, and if it never succeeds the local origin/main is used. `--detach` first:
    # a pass leaves it on its `judge-run/*` branch, and a reset there would move that branch.
    local i
    for i in 1 2 3 4 5; do
        git -C "$REPO_ROOT" fetch --quiet origin && break
        log "fetch failed ($i/5)"
        "$SLEEP" 30
    done
    git -C "$REPO_ROOT" checkout --quiet --detach
    git -C "$REPO_ROOT" reset --quiet --hard origin/main
    # The units are links into this checkout (`pixi run install-timers`), so the reset may just have
    # changed one: systemd reads them again. Never fails the run (no systemd, no user manager).
    if command -v "$SYSTEMCTL" >/dev/null 2>&1; then
        "$SYSTEMCTL" --user daemon-reload >/dev/null 2>&1 || log "systemctl --user daemon-reload failed"
    fi
}

main() {
    exec 200>"$LOG_DIR/.lock"
    if ! flock -n 200; then
        log "another cron pass holds the lock; exiting"
        exit 0
    fi
    case "$MODE" in
        sync) sync_worktree; return 0 ;;
        fix)
            sync_worktree
            log "nightly fix window: no new session after $(date -Is -d "@$((STARTED_S + AUTO_UNTIL_SEC))")"
            run_unattended JUDGE_VERIFY_TOPUP "$VERIFY_LOG_FILE" judge-verify --write
            CECELIA_JUDGE_AUTO_LOG="$AUTO_LOG_FILE" run_unattended JUDGE_AUTO_FIX "$AUTO_LOG_FILE" judge-review --auto
            tidy
            return 0 ;;
        chart)
            sync_worktree
            cd "$REPO_ROOT"
            nice -n 10 pixi run effectiveness-chart -- --push 2>&1 | tee -a "$LOG_FILE"
            return "${PIPESTATUS[0]}" ;;
    esac
    local attempt=1 rc retry reset reset_s wait_s
    run_unattended JUDGE_REQUESTS "$REQUESTS_LOG_FILE" requests   # `--until` is accepted and ignored
    while :; do
        rm -f "$LIMIT_FILE"
        rc=0
        run_pass "$attempt" || rc=$?
        if [ "$rc" -ne "$EX_TEMPFAIL" ] || [ ! -f "$LIMIT_FILE" ]; then
            if [ "$rc" -eq 0 ]; then   # red bot PRs first: they block every update behind them
                run_unattended JUDGE_DEPS_FIX "$DEPS_LOG_FILE" judge-deps
                # the log the consoles' judge --auto line points at (`effectiveness/auto_run.py`)
                CECELIA_JUDGE_AUTO_LOG="$AUTO_LOG_FILE" run_unattended JUDGE_AUTO_FIX "$AUTO_LOG_FILE" judge-review --auto
                run_unattended JUDGE_GAPS_FIX "$GAPS_LOG_FILE" judge-gaps
                tidy
            fi
            return "$rc"
        fi
        read -r retry reset < <(python3 -c 'import json, sys
d = json.load(open(sys.argv[1], encoding="utf-8"))
print("1" if d.get("retry") else "0", d.get("reset") or "")' "$LIMIT_FILE") || retry=0
        if [ "$retry" != 1 ] || [ "$attempt" -ge "$MAX_ATTEMPTS" ]; then
            log "usage limit, lifts ${reset:-?}: no retry (attempt $attempt/$MAX_ATTEMPTS); the failure is on the status issue (or a FAILED PR)"
            return "$rc"
        fi
        reset_s=$(date -d "$reset" +%s 2>/dev/null) || reset_s=$(( $(date +%s) + 3600 ))   # unreadable: an hour
        wait_s=$(( reset_s + AFTER_RESET_SEC - $(date +%s) ))
        [ "$wait_s" -lt 0 ] && wait_s=0
        log "usage limit, lifts $reset: waiting ${wait_s}s, then attempt $((attempt + 1))/$MAX_ATTEMPTS (lock held)"
        "$SLEEP" "$wait_s"
        attempt=$((attempt + 1))
    done
}

# Everything runs from here, so bash has read the whole file before the pass resets this checkout.
main "$@"
