#!/usr/bin/env bash
# The judge's scheduled work, three ways to call it. Each runs under one lock in `~/.cecelia-effectiveness/cron/`
# (shared with the overnight agent runs, `scripts/agent_eval/cron_night.sh`), logs beside it, and works in this
# checkout: the judge's own worktree, which nothing else uses.
#
# `--sync` resets this checkout to origin/main; `--chart` does that and redraws the public charts
# (systemd/weekly-chart.service). Every reset then re-links the units (`install-timers --links-only`): one added
# on main is linked, one removed is stopped and unlinked, none is enabled.
#
# `--fix` is the nightly fix window (nightly-fix.service, started by the night scheduler): every
# Claude session the judge starts is in it, so one place opens PRs. After the sync, each step with its own log
# and off-switch, and none fails the rest:
#
#   1. the request ledger (`requests --nightly`, `requests-*.log`, `JUDGE_REQUESTS=0`): plain code. It recovers
#      missed merged PRs once a week, and writes one local draft a calendar month, for the maintainer to read and publish.
#   2. file what only the local log knows and verify the open issues nobody has checked, up to `VERIFY_USD`
#      (`judge-verify --write`, `verify-*.log`, `JUDGE_VERIFY_TOPUP=0`): wrong results always, the others only
#      when fewer than `VERIFY_BELOW` fix sessions wait, as the turn is for fixing.
#   3. the red dependency-bot PRs (`judge-deps`, `deps-*.log`, `JUDGE_DEPS_FIX=0`): they block every update
#      behind them, usually 0-2.
#   4. until late January 2027, the weekly sample of rejected findings (`judge-rejections`, `rejections-*.log`,
#      `JUDGE_REJECTIONS=0`).
#   5. `judge-review --auto` on the open issues (`auto-*.log`, `JUDGE_AUTO_FIX=0`): it first re-checks the PRs
#      earlier runs left open, and opens no new one while `auto_fix.OPEN_PR_CAP` fix PRs wait to merge.
#   6. the coherence counts, once a calendar month (`judge-coherence --monthly`, `coherence-*.log`,
#      `JUDGE_COHERENCE=0`): plain code, some minutes, so after the sessions.
#   7. the tidy (`tidy-*.log`, `JUDGE_TIDY=0`): `park-finish` stops the parked sessions released at 20:00 whose
#      PR has merged (docs/todo/PARK_RELEASE_PLAN.md), then `prune-worktrees --remove` takes every worktree that
#      is merged, clean and no longer in use, theirs and the fix agent's, and saves one with unsaved work
#      nobody touched for 14 days as a patch before it takes that too.
#
# No session starts after the cut-off (NIGHT_CUTOFF, 06:00; a `--fix` started more than 10 h before it,
# by hand or on a Sunday by day, gets 4 h), so the morning keeps its usage window: a limit wait never runs past the deadline (`auto_fix.py`).
# When an overnight agent run still holds the lock, the window waits for it (up to its deadline) instead of
# skipping the night; `--auto` itself refuses while a hand-started run holds `auto_run.lock`.
#
# See systemd/README.md. Design: docs/ai-assist/WEEKLY_JUDGE.md.

set -euo pipefail

case "${1:-}" in
    --sync) MODE=sync ;;
    --chart) MODE=chart ;;
    --fix) MODE=fix ;;
    *) echo "usage: cron_pass.sh --fix | --chart | --sync" >&2; exit 2 ;;
esac

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/../.." && pwd)"
LOG_DIR="${CECELIA_EVAL_CRON_LOG_DIR:-$HOME/.cecelia-effectiveness/cron}"
# beside events.jsonl
STATE_DIR="$(dirname "${CECELIA_EFFECTIVENESS_LOG:-$HOME/.cecelia-effectiveness/events.jsonl}")"
EX_TEMPFAIL=75   # a step that stopped on the usage limit
EX_LOCKED=73   # another run held the lock, so this one did nothing
SLEEP="${CECELIA_JUDGE_SLEEP:-sleep}"   # tests stand `true` in
SYSTEMCTL="${CECELIA_JUDGE_SYSTEMCTL:-systemctl}"   # tests stand a recorder in
INSTALL_TIMERS="${CECELIA_JUDGE_INSTALL_TIMERS:-pixi run install-timers --links-only}"   # …and here
mkdir -p "$LOG_DIR"
TS="$(date -u +%Y%m%dT%H%M%SZ)"
LOG_FILE="$LOG_DIR/$MODE-$TS.log"
AUTO_LOG_FILE="$LOG_DIR/auto-$TS.log"
DEPS_LOG_FILE="$LOG_DIR/deps-$TS.log"
COHERENCE_LOG_FILE="$LOG_DIR/coherence-$TS.log"
REJECTIONS_LOG_FILE="$LOG_DIR/rejections-$TS.log"
VERIFY_LOG_FILE="$LOG_DIR/verify-$TS.log"
REQUESTS_LOG_FILE="$LOG_DIR/requests-$TS.log"
TIDY_LOG_FILE="$LOG_DIR/tidy-$TS.log"
STARTED_S=$(date +%s)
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
# start. Started in the day (more than 10 h before the cut-off; by hand, or on a Sunday, when the scheduler
# starts the next one after it): 4 h.
FIX_UNTIL_SEC=$((CUTOFF_S - STARTED_S))
[ "$FIX_UNTIL_SEC" -gt $((10 * 3600)) ] && FIX_UNTIL_SEC=$((4 * 3600))
# Verify only when the turn could run out of verified work: the most sessions a night has run since
# December 2026 is 19.
VERIFY_BELOW=20
VERIFY_USD=5   # a night, not a run (`verify.spent_tonight`)
# Until 14 January 2027 three times that: on 31 December 43 of the 70 open issues waited, and $5 checked 7 to 9 a night.
[ "$(date +%Y%m%d)" -lt 20270115 ] && VERIFY_USD=15

log() { echo "$(date -Is) $*" | tee -a "$LOG_FILE" >&2; }

run_unattended() {   # $1 = its off-switch var, $2 = its log file, the rest = the pixi task; never fails the window
    local switch=$1 file=$2 label rc=0
    shift 2
    label="${*}"
    if [ "${!switch:-1}" = 0 ]; then
        log "$switch=0: $label skipped"
        return 0
    fi
    (cd "$REPO_ROOT" && nice -n 10 ionice -c 3 pixi run "$@" --until "$((STARTED_S + FIX_UNTIL_SEC))") \
        2>&1 | tee -a "$file" || rc=${PIPESTATUS[0]}
    case "$rc" in
        0) ;;
        "$EX_TEMPFAIL") log "$label stopped on the usage limit; the rest wait for the next run" ;;
        *) log "$label exited $rc (see $file); the window goes on" ;;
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

# Called with the lock's descriptor closed (`200>&-`): `git fetch` can leave a `git gc` running, which would
# inherit it and hold the lock after this script exits, against the next window.
sync_worktree() {   # this checkout to origin/main; the fetch retries because this machine's resolver drops
    # lookups now and then, and if it never succeeds the local origin/main is used. `--detach` first:
    # left on a branch, a reset would move that branch.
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
    # The nightly window waits for an overnight agent run still holding the lock, up to its own deadline:
    # skipping would lose the night. Everything else skips at once.
    local wait=0
    if [ "$MODE" = fix ]; then wait="${CECELIA_JUDGE_LOCK_WAIT:-$FIX_UNTIL_SEC}"; fi
    if ! flock -w "$wait" 200; then
        log "another cron pass holds the lock; exiting"
        # a fix window that did no work must not read as a good run; a skipped sync or chart is fine
        [ "$MODE" = fix ] && exit "$EX_LOCKED"
        exit 0
    fi
    if [ "$(( $(date +%s) - STARTED_S ))" -gt 60 ]; then
        log "waited $(( ($(date +%s) - STARTED_S) / 60 )) min for the lock"
    fi
    # The night scheduler counts these runs (`night.runs_since`): only one that got the lock is a run.
    if [ "$MODE" = fix ]; then mkdir -p "$STATE_DIR/night" && date +%s >> "$STATE_DIR/night/runs-fix"; fi
    case "$MODE" in
        sync) sync_worktree 200>&-; return 0 ;;
        fix)
            sync_worktree 200>&-
            log "nightly fix window: no new session after $(date -Is -d "@$((STARTED_S + FIX_UNTIL_SEC))")"
            run_unattended JUDGE_REQUESTS "$REQUESTS_LOG_FILE" requests --nightly
            run_unattended JUDGE_VERIFY_TOPUP "$VERIFY_LOG_FILE" judge-verify --write \
                --unless-queued "$VERIFY_BELOW" --cap "$VERIFY_USD"
            run_unattended JUDGE_DEPS_FIX "$DEPS_LOG_FILE" judge-deps   # red bot PRs block every update behind them
            # before --auto, which works until the cut-off; four weeks only (`rejections.py`)
            run_unattended JUDGE_REJECTIONS "$REJECTIONS_LOG_FILE" judge-rejections --nightly
            # the log the consoles' judge --auto line points at (`effectiveness/auto_run.py`)
            CECELIA_JUDGE_AUTO_LOG="$AUTO_LOG_FILE" run_unattended JUDGE_AUTO_FIX "$AUTO_LOG_FILE" judge-review --auto
            run_unattended JUDGE_COHERENCE "$COHERENCE_LOG_FILE" judge-coherence --monthly
            tidy
            return 0 ;;
        chart)
            sync_worktree 200>&-
            cd "$REPO_ROOT"
            nice -n 10 pixi run effectiveness-chart -- --push 2>&1 | tee -a "$LOG_FILE"
            return "${PIPESTATUS[0]}" ;;
    esac
}

# Everything runs from here, so bash has read the whole file before the sync resets this checkout.
main "$@"
