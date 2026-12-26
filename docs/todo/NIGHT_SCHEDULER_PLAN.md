# Night scheduler — one queue for parked sessions, the weekly pass and the nightly fix

**Status:** P1 built (2026-12-18), branch `night-scheduler` (worktree `cecelia-night-scheduler`, PR #3122);
P2 (two weeks of nights) after merge and the one-time install.
Depends on: branch `fix-pipeline-split` (PR #3119: the weekly pass finds, the nightly window fixes).
Both merged. 2026-12-19: D9 (the fix first from 00:45) and the per-tick fix-PR upkeep, branch
`judge/rerun-every-tick`. 2026-12-24: D2, D3, D6 and D9 replaced by one reserved fix turn
([`JUDGE_BACKLOG_PLAN.md`](JUDGE_BACKLOG_PLAN.md) D8, S2), and P2 and the kill criterion closed with them. P2 also counted fix PRs the tick re-ran or set to merge (`night` journal).
2026-12-26: the reserved turn replaced by D10.
**The weekly pass is gone** (S7 of the same plan, 24 December 2026): D6 and every step about it below are history, `weekly-judge.service` is
retired, and the tick runs only parked work and the fix.
**Siblings:** [`PARK_RELEASE_PLAN.md`](PARK_RELEASE_PLAN.md) (park, release, limit resume — this
plan changes *when* they run, not what they do); `docs/ai-assist/WEEKLY_JUDGE.md` (the nightly
fix window). **Schematics:** `~/Downloads/TMP/night_usage_collisions.png` (what happened),
`~/Downloads/TMP/night_scheduler_plan.png` (the agreed design).

## Goal

Three timers start overnight work on their own clocks: `park-release.timer` (20:00),
`park-resume.timer` (every 15 min, all day) and `nightly-fix.timer` (00:45), plus
`weekly-judge.timer` (Tuesday 23:59). None knows what the others are using, and they share one
5-hour usage window. On a night with parked sessions the fix window gets nothing. One scheduler
should decide, every 15 minutes, what runs next, in an order the maintainer chose.

## What happened (checked 2026-12-18, nights of 6–17 Dec)

Sources: transcripts (`~/.claude/projects/*/*.jsonl`, the CLI's "You've hit your 5-hour limit"
turns), `~/.cecelia-effectiveness/parked/*.json` (`releases[]`, `resume: true`),
`journalctl --user -u nightly-fix.service`, and the status bar's window gauge
(`~/.cache/claude-statusbar/rate_projection.*.json`, `five_hour[].used_pct`; written only while an
interactive window shows the status line, so it has gaps).

- **The 20:00 release lands at the end of the daytime window.** Released sessions hit the limit within
  1–20 min on 6, 7, 11, 14 and 16 Dec (6 Dec: all 13 at 20:00).
- **`park-resume` takes the next window whole.** It resumes every stopped session 15 min after the
  reset; 8–14 sessions at once used a fresh window in 30–40 min (0 → 100% from 00:01 to 00:40 on
  15 Dec; 82 → 100% by 00:13 on 17 Dec), then everything waited ~4 h.
- **The nightly fix starts on a spent window.** 15 Dec: limit at its first session, 0 sessions. 17 Dec:
  waited to 04:41, 1 session. On nights without parked work (8–10, 12, 13 Dec) it ran 3–7 sessions.
- **The ~05:00 window runs into the morning.** `park-resume` used it too; on 17 Dec it was 97% used at
  08:30 and the maintainer hit the limit at 09:12.
- **A daytime `--auto` run blocks the night.** The nightly fix skipped ("another run is going") on
  5, 6 and 12 Dec and on 18 Dec (a run started 17 Dec 09:03).
- No 7-day limit hit in the period.

A window holds a fixed amount of work: more sessions at once finish it sooner, not more of it. Each
limit stop also means a resume about 4 h later, past the 1-hour prompt cache, so the resumed session
reads its whole context again (cost not measured).

## Decisions (2026-12-18, agreed with the maintainer on the schematic)

**D10 — Since 2026-12-26: parked work first on weeknights, the fix first at the weekend** (the maintainer's
ask). It replaces the reserved turn of 24 December (`JUDGE_BACKLOG_PLAN.md` D8) and D9.

- **Weeknights:** D2 and D3 again. The fix starts once no parked session is running or can start, from 20:00
  on, once a night; one parked while it runs starts beside it. A night with enough parked work has no fix, and
  the console doesn't warn about it (`gave_way` in the summary).
- **Saturday 20:00 to Monday 06:00**, Sunday's day included, counted as one night (Saturday's file and summary): the fix first, and no parked session starts
  while it runs. A run gets to 06:00, or 4 h when started on Sunday by day, so each starts from a fresh sync. The next
  starts at least 1 h after the last one's start when the limit or the deadline cut that short, else (nothing left, or `OPEN_PR_CAP`
  reached) 5 h after it, and parked work gets the time between.
- **Why:** the maintainer doesn't use the seat on Sundays, so the fix can have the whole day. On 24–25 Dec the turn began at 20:15 with 17 parked sessions waiting, and 11 still waited in the
  morning. On 25 Dec the fix was switched off by hand so that parked work had the night.
- **Cost:** in a week of busy nights, verifying, wrong-result fixes and red dependency PRs wait until Saturday.
  Parked work unfinished on Saturday morning can wait until Monday 20:00: it starts sooner only when a
  fix run ends with nothing left or at the 12-PR cap. `pixi run park` says so (`park.release_when`).
- The charts moved from Monday 00:30 to 12:00: they skip while the fix holds the cron lock.

D1, D4, D5, D7 and D8 stand on weeknights. At the weekend D1 and D7 do; D4's cut-off doesn't apply on Sunday morning, and
D5's and D8's parked work, started by day or not, waits for a fix run to end with nothing left or at the PR cap.
Accepted: `MAX_STARTS` counts over the whole weekend, so three starts that never become a run leave it to parked work.

1. **D1 — At most 4 parked sessions run at once**; the rest queue (oldest parked first). Same work per
   window, fewer limit stops and cold resumes.
2. **D2 — Order on a park night: parked → weekly pass (Tuesday) → nightly fix.** The maintainer chose
   parked first: it is work he approved and waits on.
3. **D3 — The fix starts once parked work is done**, from 20:00, not at a fixed 00:45. A quiet night
   gives it the whole night.
4. **D4 — Cut-off 06:00**: nothing new starts after it (no parked start or resume, no weekly pass, no
   fix session); a running session finishes. Keeps most of the ~05:00 window for the morning.
5. **D5 — Parked work unfinished at the cut-off goes first at the next 20:00**: a session the night
   released is not resumed by day. The ≤3 resumes a day per session (`park.MAX_LIMIT_RESUMES`) stays.
   This brings back, for night work only, the daytime gap `PARK_RELEASE_PLAN.md` → P2 dropped on
   2026-12-07, by the trigger P2 named itself: a morning resume on a day the maintainer hit the limit
   (17 Dec). P2's reason for dropping it still holds for work *started by day* (an ask run at once,
   `pixi run ask` without `--park`, or a release by hand), whose PR drifts into conflicts if it waits
   until 20:00: the tick keeps resuming those by day.
6. **D6 — A weekly pass not done by the cut-off runs first the next night**, before parked work: no
   parked session starts while it runs. Its record is then dated a day or two later than Tuesday. A
   pass that stops on the usage limit retries only if the retry starts before the cut-off; otherwise
   it counts as not done and the next night runs it.
7. **D7 — A daytime `--auto` run still going counts as the night's fix running**: the night waits for
   it instead of skipping.
8. **D8 — A parked session the limit stops is resumed by the scheduler after the reset**, with today's
   `CONTINUE_MESSAGE`, inside the 20:00–06:00 window only.

9. **D9 — From 00:45 the fix goes first** (2026-12-19, after the night of 18–19 Dec: parked sessions
   started until 01:45, the usage limit held from 02:00 to 04:52, parked sessions took the 05:00
   window too, and no fix session ran). From `FIX_START`
   (00:45) to the cut-off, no parked session starts (no release, no limit resume) until tonight's fix
   has run; sessions still running keep running and no longer hold the fix. Once the fix has run,
   parked work may start again until 06:00. On battery (`systemd-ac-power`) the fix can't start
   (`ConditionACPower`), so parked work isn't held for it. Tuesday's weekly pass (and an overdue one,
   D6) still comes before the fix, as in D2: the fix works off its record. Before 00:45, D2's order stands.

**Every tick: the fix PRs' GitHub upkeep** (2026-12-19). `rerun_held` (re-run the cancelled and red
macOS jobs of open fix PRs whose gating checks pass, up to 4 runs by GitHub's `run_attempt`) and
arming green fix PRs (`auto_fix.arm_green`: the #3125 rules, read from `auto_fix.jsonl`'s `merges`;
never a PR whose auto-merge was turned off) only call `gh`, so they spend no usage. On 18–19 Dec they
ran nowhere: both lived only in the fix window, which the limit held off. The tick now runs them every
15 min, day and night, under a limit too, before anything else (`night.upkeep`: `auto_fix.py --upkeep`
in its own process, 5 min at most, one GraphQL read of the open PRs; any failure is one log line).

"Parked work done" means no released session running and none waiting: every one has finished its
turn (merged, needs the maintainer, or out of resumes), or its window is open.

## Design

### The tick (`pixi run night`, `python/cecelia/effectiveness/night.py`)

`night.timer` fires every 15 min all day (`OnCalendar=*:00/15`). Each tick first runs the fix PRs'
upkeep (above, outside the lock), then, under `parked/.lock` (the lock `release` / `resume` / `finish`
take today), stops again any leftover copy of a parked session (`park.stop_copies`), then:

*Step 3 now holds on any session's 5-hour refusal too. Steps 4 to 6 are the 2026-12-18 order. The order now: limit holds → parked work → the fix,
and at the weekend the fix before parked work (D10, `night.py`).*

1. **Day** (06:00 ≤ now < 20:00) → resume only sessions the limit stopped whose current run started by
   day (`park.run_started` between 06:00 and 20:00: an ask run at once, a release by hand), as
   `park-resume.timer` does today (D5). Nothing else starts.
2. **First tick of the night** (no `night/<evening-date>.json` yet) → `park.finish` and
   `prune-worktrees --remove`, as `park-release.service` does today; write the night file.
3. **A usage limit holds** (a released session's last real turn is the CLI's refusal and its reset has
   not passed, `park.limit_stop`) → start nothing. An API error's turn holds only its own session for
   `park.ERROR_BACKOFF`, counted as parked work running (`PARK_RELEASE_PLAN.md` → P2, stalled sessions).
4. **The weekly pass is overdue** (D6: not done since the last Tuesday, and tonight is not that
   Tuesday) and the machine is on mains power → start it under step 6's guards; while it runs, start
   nothing else (no parked session). On battery it can't start, so it holds nothing.
5. **Parked work** (and the weekly pass not running, and not D9's fix turn: 00:45 until tonight's fix
   has run) → fill up to D1's 4 running sessions (`claude agents --json`, background and busy):
   first the sessions the limit or an API error stopped whose reset or backoff has passed
   (`park.resume_limited`, the same checks and caps), then waiting records in parked order (`park.release`, one record at a time).
   If none of it would start (each crashed on start, or Claude's background service refuses new
   sessions) and none is running, go on to step 6 (2026-12-22). The cost, against
   D2: a passing failure lets that night's weekly pass or fix go ahead of the parked queue. Parked work
   then waits for the pass, and from 00:45 for the fix window too (D9), which can cost it the night.
6. **Parked work done** (or D9's fix turn, or nothing parked would start) →
   - Tuesday night (or overdue), the weekly pass not done since Tuesday, not running, not started
     tonight, run fewer than 3 times this week and tried fewer than 3 times tonight → start it
     (`systemctl --user start --no-block weekly-judge.service`).
   - Else, the weekly pass not running, no hand-started `--auto` run alive (`auto_run.alive`), and the
     fix not yet run and tried fewer than 3 times tonight → start it (`nightly-fix.service`).
   - Else nothing.

"Started tonight" for a unit is a run stamp from tonight's 20:00 on: `cron_pass.sh` appends one to
`night/runs-pass` or `night/runs-fix` once it holds the cron lock (`night.runs_since`). It was systemd's
`InactiveExitTimestamp` until 2026-12-23: it read empty for both idle units (probably unloaded), so
nothing counted, and on 22–23 Dec the pass was started 19 times (the 19 `cron/judge-20261222T*.log`
files): the sync's `git fetch` left a `git gc` running that had inherited the lock, so each pass found
it held. The tick starts either unit only while the lock (`cron/.lock`) is free; a pass or fix window
that still finds it held exits 73, not 0. A start that never becomes a run is tried `MAX_STARTS` (3)
times a night, then parked work and the fix go on without it; on battery neither is started
(`ConditionACPower=true` would skip it). The night file (`state_dir()/night/<evening-date>.json`) holds
the tidy's time, the tries, the last thing the scheduler said and, from the first tick after 06:00 with
neither unit running, the night's `summary`: the recital console shows a line when a due pass left no
record, when no new fix session ran with bugs queued (one resumed at its open PR isn't counted), or when
the file or its summary is missing (`judge_staleness.night_warning`). "Weekly pass done" is a record in
`judge-runs/` (`judge_staleness.judge_store()`) dated on or after the last Tuesday that
`scripts/judge/record.load` accepts as a pass (`kind: pass`, valid; the gaps check reads the same way,
through `record.pass_records`); it runs at most 3 times a week, so a pass that keeps failing stops
retrying, and the console says it failed.

### What changes in the existing pieces

- **`park.release(limit=…)` / `park.resume_limited(limit=…)`**: start at most `limit` sessions and say
  how many went; the CLI (`pixi run release` / `park-resume` by hand) keeps no limit.
- **`cron_pass.sh --fix`**: its deadline becomes the next 06:00 (`NIGHT_CUTOFF`, D4) instead of
  start + 4 h; a `--fix` started more than 10 h before it (by hand in the day) keeps start + 4 h.
  `nightly-fix.service`'s `TimeoutStartSec` goes from 8 h to 12 h: 20:00 to 06:00 plus the last session
  and its CI round.
- **`cron_pass.sh` (the pass)**: a usage-limit retry whose wait ends after the next 06:00 is not made
  (D6); the tick runs the pass again a later night.
- **Gaps**: `judge-gaps` runs on the first fix window after a new weekly record (the record's date
  kept in `state_dir()/gaps-record`), not on ISO weekday 3: the fix can now start on Tuesday evening,
  after midnight or on Wednesday evening, and a D6-delayed pass would otherwise be overtaken.
- **The sync** (`cron_pass.sh`, after it resets the judge worktree) runs `install-timers --links-only`
  instead of a bare `daemon-reload`: it links a unit added on main and stops, disables and unlinks
  one retired (only links that point into the judge worktree's `scripts/judge/systemd/`), then reloads, but enables nothing, so a timer the maintainer disabled by hand stays off.
- **Units**: `night.service` + `night.timer` added. `park-release.{service,timer}`,
  `park-resume.{service,timer}`, `nightly-fix.timer` and `weekly-judge.timer` retired;
  `nightly-fix.service` and `weekly-judge.service` stay, started by the tick. `install-timers`
  stops, disables and removes a link into its `scripts/judge/systemd/` whose target is gone, so the retired timers stop when it is run.
  The old `cron_pass.sh` still on the judge worktree only reloads systemd, so the first sync after the
  merge would drop the old timers and leave `night.timer` unlinked. The day it merges, before 20:00,
  by hand: `scripts/judge/cron_pass.sh --sync` in the judge worktree (moves it to main;
  `install-timers` links from there, not from the checkout it runs in; it exits 0 without syncing when
  a pass holds the lock, so check the worktree's HEAD is `origin/main`), then `pixi run install-timers`
  (links, enables `night.timer`, retires the old timers).
- **Docs**: `WEEKLY_JUDGE.md` → *The night* and the timers table, `scripts/judge/systemd/README.md`,
  `PARK_RELEASE_PLAN.md` (status line: release/resume now run by the tick).

### Not changed

What a released session is told, the resume message and cap, how `finish` decides merged, the weekly
pass and the fix window's own steps and limit waits (`cron_pass.sh`). D9 and the per-tick upkeep
(2026-12-19) add `auto_fix.upkeep` / `arm_green` and the ratchets line in the fix briefs; the fix
sessions' steps are otherwise as they were.

## Phases

- **P1 (this branch)**: `night.py` + tests (the tick's decisions on stubbed agents, records, clock and
  services), the `limit` parameters, the `--fix` deadline, the units, `install-timers` retiring old
  links, docs. After merge: `pixi run install-timers` once on the maintainer's machine.
- **P2 (two weeks of nights)**: check from the same sources as above: parked sessions done per night,
  fix sessions per night, limit stops per parked session, the window gauge at 09:00. Compare with
  6–17 Dec.
- **Open: the agent eval's night run** (`AGENT_OVERNIGHT_PLAN.md` P4, built, not enabled). Its own
  00:30 timer would share the cron lock with the fix: skipped when the fix holds it, or making the
  fix wait when parked work still runs at 00:30, the race this plan removes. Before it is enabled
  the tick gets a step for it, and a slot to decide with the maintainer against the whole order:
  before the fix a run takes the fix's window.

## Kill criterion (closed 2026-12-24, no verdict)

Its second clause counts parked sessions done by 06:00, which the reserved turn of 24–26 December held back on purpose. What
the fix's time buys is reported with `JUDGE_BACKLOG_PLAN.md`'s kill criterion, by 31 January 2027. The criterion as it was:

After two weeks, or longer until at least 4 nights qualify for each clause but never past four weeks
(at four weeks, a clause short of 4 qualifying nights because `OPEN_PR_CAP` or a late finish
excluded them counts as failed; one short because there were fewer than 4 park nights, as over the
holidays, gives no verdict and the review waits for them), leaving out 22–23 Dec 2026 (the leaked lock)
and counting only park nights on which `--auto` had room under `OPEN_PR_CAP` (its log
has no "no new session until some merge" line):

- on those whose parked work was done before 03:00, the fix still runs 0–1 sessions on most, **or**
- fewer parked sessions are done (merged or waiting on the maintainer) by 06:00 than on the park
  nights of 6–17 Dec, counted per night released.

Either means the tick does not buy what it costs: go back to fixed timers with the fix first, and drop
D1. (Done by 06:00 is the measure, not time to merge: D5 holds unfinished work until 20:00 on purpose.)
