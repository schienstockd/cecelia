#!/usr/bin/env bash
# Scheduled `pixi run judge-weekly` pass: weekly-judge.service, which the night scheduler starts on
# Tuesday night after the fix's turn (`night.py`, docs/todo/NIGHT_SCHEDULER_PLAN.md).
#
# Wraps the pass with (a) logging to `~/.cecelia-effectiveness/cron/`, (b) a `nice`/`ionice` bump so
# a mid-run pass doesn't fight interactive work, (c) the lock the overnight agent runs share
# (`scripts/agent_eval/cron_night.sh`), so the two never overlap. `--pinned` checks the commit this
# checkout sits on (the unit has just reset it to origin/main) instead of fetching again.
#
# (d) The usage limit. A pass that hits it exits 75 (`EX_TEMPFAIL`) and writes `judge-ratelimit.json`
# with the reset time and whether to `retry` (weekly.py decides: attempts left, reset within 8h).
# This waits until 5 min after the reset and reruns the whole pass, at most MAX_ATTEMPTS times, but
# never a rerun that would start after the night's cut-off (NIGHT_CUTOFF, 06:00): that would land on
# the maintainer's morning window, and the night scheduler runs a pass not done a later night. The
# lock stays held through the wait: an overnight agent run would hit the same limit. A rerun pins
# the same commit: `--ref HEAD` is this checkout, and a pass that stops on the limit never commits.
#
# `--sync` resets this checkout to origin/main (the judge unit's ExecStartPre); `--chart` does that
# and redraws the public charts (systemd/weekly-chart.service). Both under the same lock, so neither
# resets the worktree under a running pass. Every reset then re-links the units (`install-timers
# --links-only`): one added on main is linked, one removed is stopped and unlinked, none is enabled.
#
# (e) No fixes in the weekly pass: it finds and sorts (intake, verify, impact tags, the issue mirror). Every
# fix session (`judge-deps`, `judge-review --auto`, `judge-gaps`) runs in the nightly window (`--fix`),
# so one place opens PRs and the pass never holds the lock through a night's fixing. Its record is
# what the next night works.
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
# `--fix` is the nightly fix window (nightly-fix.service, started by the night scheduler at the fix's turn),
# every fix session there is: sync; take in the
# agent-found issues filed since (`judge-verify --write`, `verify-*.log`) and, only when fewer than
# `VERIFY_BELOW` verified fix sessions wait, verify up to `VERIFY_USD` of what waits on the newest record.
# The turn is for fixing (`JUDGE_VERIFY_TOPUP=0` skips it); the red dependency-bot PRs (`judge-deps`, `deps-*.log`: they block
# every update behind them, usually 0-2; `JUDGE_DEPS_FIX=0` skips it); `judge-review --auto` on the newest
# record (`auto-*.log`; it first re-checks the PRs earlier runs left open, and opens no new one while
# `auto_fix.OPEN_PR_CAP` fix PRs wait to merge; `JUDGE_AUTO_FIX=0` skips it); closing the issues whose fix
# a commit on main names (`judge-issues --landed --apply`, no Claude call: verify re-checks them and the
# weekly mirror reopens a live one; `JUDGE_CLOSE_LANDED=0` skips it); the easiest coherence gaps
# from docs/architecture/gaps.md (`judge-gaps`, `gaps-*.log`, last because a gap is never urgent, and
# only in the first window after a new weekly record, kept in `gaps-record`: it stays a weekly 3;
# `JUDGE_GAPS_FIX=0` skips it); the tidy. No session starts after the cut-off (NIGHT_CUTOFF, 06:00;
# a `--fix` started by hand more than 10 h before it gets 4 h), so the morning keeps its usage window
# (a limit wait never runs past the deadline: `auto_fix.py`). Same lock: a night the weekly pass still holds it, the window waits for it
# (up to its deadline) instead of skipping the night; `--auto` itself refuses while a hand-started run
# holds `auto_run.lock`.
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
EX_LOCKED=73   # another run held the lock, so this one did nothing
AFTER_RESET_SEC=300
SLEEP="${CECELIA_JUDGE_SLEEP:-sleep}"   # tests stand `true` in
SYSTEMCTL="${CECELIA_JUDGE_SYSTEMCTL:-systemctl}"   # tests stand a recorder in
INSTALL_TIMERS="${CECELIA_JUDGE_INSTALL_TIMERS:-pixi run install-timers --links-only}"   # …and here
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
# `--until` for anything a pass itself runs (the request ledger accepts and ignores it).
AUTO_UNTIL_SEC=$((8 * 3600))
NIGHT_CUTOFF="${NIGHT_CUTOFF:-06:00}"   # D4 of docs/todo/NIGHT_SCHEDULER_PLAN.md; tests move it

cutoff_after() {   # $1 = epoch seconds: the first NIGHT_CUTOFF after it
    local day c
    day=$(date -d "@$1" +%F)
    c=$(date -d "$day $NIGHT_CUTOFF" +%s)
    if [ "$c" -le "$1" ]; then c=$(date -d "$(date -d "$day +1 day" +%F) $NIGHT_CUTOFF" +%s); fi
    echo "$c"
}
CUTOFF_S=$(cutoff_after "$STARTED_S")
# The nightly window: no session starts after the cut-off; the last ends about 45 min later, or later
# when a bundle waiting on CI (`CI_OVERLAP`) still has a CI round to go: the unit's 12h covers a 20:00
# start. Started by hand in the day (more than 10 h before the cut-off): 4 h, as before.
FIX_UNTIL_SEC=$((CUTOFF_S - STARTED_S))
[ "$FIX_UNTIL_SEC" -gt $((10 * 3600)) ] && FIX_UNTIL_SEC=$((4 * 3600))
# Verify only when the turn could run out of verified work: the most sessions a night has run since
# December 2026 is 19.
VERIFY_BELOW=20
VERIFY_USD=5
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

GAPS_RECORD="$STATE_DIR/gaps-record"
newest_record() {   # the newest valid pass record's date (`record.pass_records`: failures and invalid files skipped)
    PYTHONPATH="$REPO_ROOT/scripts/judge" python3 -c \
        'import record; r = record.pass_records(); print(r[-1]["date"] if r else "")' 2>/dev/null || true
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

# Called with the lock's descriptor closed (`200>&-`): `git fetch` can leave a `git gc` running, which would
# inherit it and hold the lock after this script exits, against the very pass the sync ran for.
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
    # changed, added or removed one: re-link (enabling nothing) and reload; when that fails, at least
    # reload. Never fails the run (no systemd, no user manager).
    if ! (cd "$REPO_ROOT" && $INSTALL_TIMERS) >/dev/null 2>&1; then
        log "install-timers --links-only failed; reloading only"
        if command -v "$SYSTEMCTL" >/dev/null 2>&1; then
            "$SYSTEMCTL" --user daemon-reload >/dev/null 2>&1 || log "systemctl --user daemon-reload failed"
        fi
    fi
}

main() {
    exec 200>"$LOG_DIR/.lock"
    # The nightly window waits for a pass still holding the lock (Tuesday's), up to its own deadline:
    # skipping would lose the night. Everything else skips at once.
    local wait=0
    if [ "$MODE" = fix ]; then wait="${CECELIA_JUDGE_LOCK_WAIT:-$FIX_UNTIL_SEC}"; fi
    if ! flock -w "$wait" 200; then
        log "another cron pass holds the lock; exiting"
        # a pass or fix window that did no work must not read as a good run; a skipped sync or chart is fine
        case "$MODE" in pass|fix) exit "$EX_LOCKED" ;; esac
        exit 0
    fi
    if [ "$(( $(date +%s) - STARTED_S ))" -gt 60 ]; then
        log "waited $(( ($(date +%s) - STARTED_S) / 60 )) min for the lock"
    fi
    # The night scheduler counts these runs (`night.runs_since`): only one that got the lock is a run.
    case "$MODE" in pass|fix) mkdir -p "$STATE_DIR/night" && date +%s >> "$STATE_DIR/night/runs-$MODE" ;; esac
    case "$MODE" in
        sync) sync_worktree 200>&-; return 0 ;;
        fix)
            sync_worktree 200>&-
            log "nightly fix window: no new session after $(date -Is -d "@$((STARTED_S + AUTO_UNTIL_SEC))")"
            run_unattended JUDGE_VERIFY_TOPUP "$VERIFY_LOG_FILE" judge-verify --write \
                --unless-queued "$VERIFY_BELOW" --cap "$VERIFY_USD"
            run_unattended JUDGE_DEPS_FIX "$DEPS_LOG_FILE" judge-deps   # red bot PRs block every update behind them
            # the log the consoles' judge --auto line points at (`effectiveness/auto_run.py`)
            CECELIA_JUDGE_AUTO_LOG="$AUTO_LOG_FILE" run_unattended JUDGE_AUTO_FIX "$AUTO_LOG_FILE" judge-review --auto
            # issues whose fix is on main close now, not at the next weekly pass (no Claude call)
            run_unattended JUDGE_CLOSE_LANDED "$LOG_FILE" judge-issues --landed --apply
            # gaps once a week, as when the pass ran them: the first window after a new weekly record
            local record
            record=$(newest_record)
            if [ -n "$record" ] && [ "$record" != "$(cat "$GAPS_RECORD" 2>/dev/null)" ]; then
                run_unattended JUDGE_GAPS_FIX "$GAPS_LOG_FILE" judge-gaps
                echo "$record" > "$GAPS_RECORD"
            fi
            tidy
            return 0 ;;
        chart)
            sync_worktree 200>&-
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
            if [ "$rc" -eq 0 ]; then   # the fixes are the nightly window's (`--fix`)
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
        if [ $((reset_s + AFTER_RESET_SEC)) -gt "$CUTOFF_S" ]; then
            log "usage limit, lifts $reset: after the $NIGHT_CUTOFF cut-off, no retry; the night scheduler runs the pass a later night"
            return "$rc"
        fi
        wait_s=$(( reset_s + AFTER_RESET_SEC - $(date +%s) ))
        [ "$wait_s" -lt 0 ] && wait_s=0
        log "usage limit, lifts $reset: waiting ${wait_s}s, then attempt $((attempt + 1))/$MAX_ATTEMPTS (lock held)"
        "$SLEEP" "$wait_s"
        attempt=$((attempt + 1))
    done
}

# Everything runs from here, so bash has read the whole file before the pass resets this checkout.
main "$@"
