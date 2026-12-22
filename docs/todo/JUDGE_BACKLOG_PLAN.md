# Judge backlog — repair the night, reserve a window for fixes, queue less

**Status:** parked (2026-12-23) — all decisions agreed; P1 on branch `judge/night-repair`, P2–P4 not built.
**Siblings:** [`NIGHT_SCHEDULER_PLAN.md`](NIGHT_SCHEDULER_PLAN.md) (this plan changes its D2 and D9 and
fixes two defects in its tick); [`JUDGE_DECIDE_TRIAGE_PLAN.md`](JUDGE_DECIDE_TRIAGE_PLAN.md) (which bugs
reach the owner); [`../ai-assist/WEEKLY_JUDGE.md`](../ai-assist/WEEKLY_JUDGE.md) (how the pass and the
fix window work today).

## Goal

The number of live, verified, unfixed bugs goes down week by week on the Claude allocation there is now,
and a night that did no work is visible the next morning.

"Live" is verified, open and not waiting for the re-check of a landed fix (`record.awaiting_recheck`,
which keeps a bug live when verify finds its landed fix wanting), and not in the report's digest, which
nobody works. The digest's size is shown beside it.

## What happened (measured 2026-12-23)

Sources: `judge-runs/*.json`, `auto_fix.jsonl`, `events.jsonl`, `cron/*.log`, the user journal of the
night units, GitHub. Checked by one session and two fresh read-only reviewers; where their counts
differed, both are given.

**The night of 22–23 Dec did nothing after the limit reset.** The scheduler started the weekly pass 19
times, 01:15–05:45. Each run logged "another cron pass holds the lock" and exited 0; the pass, the issue
mirror and the fix never ran.

- `cron_pass.sh --sync` holds the lock on fd 200 while it runs `git fetch`. The fetch can start a
  detached `git gc --auto`, which inherits the fd and keeps the lock after the script exits.
  `ExecStart` then finds the lock held. Reproduced in a throwaway repository; without
  auto-maintenance the lock is free. The journal shows leftover `git` processes on each start. That
  systemd then kills the `gc`, so that every tick needs it again, is inferred.
- The guards against repeated starts did not work. `night.Systemd.started_at` reads
  `InactiveExitTimestamp`, which is empty for both units once they are idle (probably unloaded), so
  "not started tonight" and `MAX_WEEKLY_RUNS` never counted a run and `night/weekly.json` was never written.
- Nothing warned. `judge_record_warning` waits until the newest record is more than 9 days old.

**Fixes get the usage nobody else took.** On 6 of the last 9 nights the fix ran 0–1 sessions. When the
limit reset after 00:45 (nights of 19 and 20 Dec) it ran about 5; when it reset before 00:45 (18 and
21 Dec), parked sessions took the new window and it ran 0 and 1. D9 goes by the clock, not by the reset.

**More comes in than goes out.** Bugs first verified `fix` or `decide`, six passes from 10 Nov to 15 Dec:
406 in, 269 out. The last two passes brought in 82 and 124. 140 of the 406 (34%) came from `fix-*`
branches; many are older sites of the same bug, not regressions.

**The open count is about half stale.** Of 158 open bugs in the 15 Dec record, 72–73 are named by a
commit on main. That leaves 59–60 `fix`, 18 `decide` and 8 unverified. "Named" is not "verified fixed".

**The fixer itself works.** 69 of the 76 bugs attempted since 14 Dec have a merged PR.

## Decisions

Proposed 2026-12-23. The maintainer agreed D3, D5 and D8 the same day: D3 and D5 change
earlier choices, D8 commits to later ones. The rest follow from the measurements.

1. **D1 — A run that finds the lock held is a failure, not a success.** `cron_pass.sh --pinned` and
   `judge-weekly` exit non-zero when another run holds their lock.
2. **D2 — The scheduler counts runs from our own files, not systemd's timestamps.** `cron_pass.sh`
   writes a run stamp per mode once it holds the lock (`--sync` and `--chart` take the same lock and must
   not count as a pass), so a start skipped on battery or refused by the lock is not
   counted as a run. Start attempts get their own cap, so a unit that never gets the lock is not started
   every tick.
3. **D3 — The first usage window that resets after 20:00 belongs to the judge.** Parked sessions
   go first from 20:00, as now. Then the judge gets one turn a night:
   - *Start:* the reset of the first limit seen that night (one already holding at 20:00 counts), however
     late. With no limit seen by 00:45, 00:45.
   - *End:* the fix has finished, 5 hours after the start, or 06:00, whichever is first. `--auto` gets that
     end as its `--until`, so it exits instead of waiting for the next window and competing for it.
   - *During it* no parked session starts or resumes; ones already running keep running. After it they
     start again.
   - A due weekly pass goes first and may use the whole turn. That night has no guaranteed fix. A pass
     stopped by the limit reruns only if it can start before the turn ends; otherwise the next night runs it.
   - An overdue pass starts at 20:00, as now, and opens the turn itself. If it hits the limit, the turn
     starts again at that reset, once, and the pass's rerun is bounded by the restarted turn.

   *Changes* `NIGHT_SCHEDULER_PLAN.md` D2 and D9. *Cost:* some parked work slips a day.
4. **D4 — Re-checks don't take the fix window, and don't starve.** The nightly verify top-up gets a $5 cap
   (the pass keeps $20). New bugs go first, except that a re-check waiting over 7 days goes before them.
   Closing the issues of landed fixes marks those bugs for a re-check: a simulation put the number waiting
   at 78, up from 7. *Budget:* the last three passes verified 105–127 bugs for $18 each; $5 a night covers
   about 20 (a group starts only with $2 left), so a week covers about 220. A week needs about 125 new ones
   and up to 70 re-checks, so the 78 clear in about three weeks.
5. **D5 — Queue less.**
   - `plausible` fanout notes logged on a `fix-*` branch are still verified, but only those verify tags
     `result` (whether `fix` or `decide`) reach the fix queue and the issues. The rest are listed in the
     report's digest. Verifying one costs about $0.17, fixing one about $5. Dropping them unverified would
     have lost 12 result bugs over the last three passes. *Cost:* some real user-facing bugs are only
     listed.
   - Test gaps (`untested`) leave the sweep, the issues and the fix queue. Recital still reports them at
     commit time. *Reverses* the maintainer's 2026-12-02 choice to keep them in. Ones already open drain
     as now.
6. **D6 — The sweep stays weekly.** Sweeping every two weeks was considered and dropped: the sweep starts
   at the previous record, so the same findings arrive later in one bigger batch, and it would need a
   two-week notion in `weekly_done` and `last_tuesday`.
7. **D7 — No new finding source, and no wider fix queue, while the live count rises.** The unmerged
   `judge/auto-all` change (perf and hygiene bugs worked too, one retry of a stopped session) waits
   until the Kill criterion's review. It removes the digest D5 builds on, and no longer applies cleanly
   to main.
8. **D8 — The next cuts, agreed in advance and in order.** After the second pass under P3, if more bugs were
   queued than fixed since the first: (a) with agent-found above 25 a week, only `result` ones are queued;
   (b) then D5's `plausible` rule applies on every branch.

## Phases

Each is its own PR.

### P1 — Repair the night

- `cron_pass.sh`: run the whole sync with the lock's descriptor closed to its children
  (`sync_worktree 200>&-`): the fetch, the other git calls and `install-timers`. Checked in a throwaway
  script: the script itself keeps the lock and a process left behind doesn't. The pass's own children keep
  the descriptor, so a pass whose wrapper is killed still holds the lock.
- D1 and D2, in `cron_pass.sh`, `weekly.py` and `night.py`. Keep
  `test_a_start_systemd_skipped_on_battery_is_tried_again` passing.
- A blocked overdue pass must not hold the whole night: once its attempts are used up, the tick goes on
  to parked work and the fix.
- **Morning line.** The first tick after 06:00 writes a summary to the night file: passes started and
  recorded, fix sessions run, fix bugs queued, parked sessions waiting, and what held the fix back
  (`auto_run.json`'s `end` when that run started this night, else what the scheduler said while it held the
  fix; `--auto` records the PR cap in `end`). The recital console shows a warning when a due pass left no
  record, when no fix session ran with bugs queued, **or when last night's file or summary is missing** (a
  dead timer writes none). It extends `judge_record_warning`, `night.weekly_done` and `review.auto_items`;
  `JudgeWarning` must also watch the night folder, as it now refreshes only on `judge-runs/` or a new day.

*Checkpoint:* the stub `git fetch` leaves a background process behind, and the pass still gets the lock
(failing before the change); a lock another run really holds still stops it, with a non-zero exit; a test
gives an empty systemd timestamp and the caps still count. Merging is not deploying: the scheduler runs
the judge worktree's code, so sync that worktree after the merge and check its commit.

### P2 — Reserve the window (D3, D4)

- The tick writes the judge's turn (start and end, D3) to the night file from the first
  `parked_state().limit_until` it sees, and `fix_first` reads it. `cron_pass.sh --fix` passes the end as
  `--until`, which `auto_fix.wait_for_reset` already respects, and bounds the pass's rerun by it instead of
  the 06:00 cut-off.
- An overdue pass writes the turn when it starts, and again from `judge-ratelimit.json` if that file is from
  tonight (`cron_pass.sh` deletes it before each attempt). The tick does both and stays the only writer of
  the night file; the path comes from `weekly.ratelimit_path`. Compare full dates and times: the present
  `FIX_START <= now.time() and now.hour < CUTOFF` can't express a start before midnight.
- `test_the_fix_window_belongs_to_the_small_hours_only` changes with it.
- `judge-verify --write` in the `--fix` window passes `--cap 5` and takes new bugs before
  `reverify` ones, bar D4's 7-day rule. `reverify` is a bare flag today, so it also needs
  the date the wait began. The order has to be set in or after `verify.groups`, which
  re-sorts by the oldest `first_seen` and can join new bugs and re-checks in one group.

*Checkpoint:* replay the nights of 18–22 Dec in a test clock. After the first reset: the fix starts on
18, 19, 20 and 21 Dec; the due weekly pass starts on 22 Dec, then the fix if the turn has time left. More
cases: a limit still holding at 00:45 (nothing starts until its reset), no limit all night, a limit `--auto`
itself hits (it exits, and parked work resumes after the turn), an overdue pass that hits the limit.

### P3 — Queue less (D5)

- Test gaps: `bugs.swept`, the one "does the sweep read this row" test, which `flow_chart` also uses.
- `plausible` notes from `fix-*` branches: `record.worth_fixing`, the test the fix queue
  (`review.auto_items`) and `in_digest` (issues, digest) share. `in_digest` covers only `fix` verdicts
  today, so a `decide` one needs it widened, and `record.owner_bug` needs this rule (not all of
  `worth_fixing`, which would also drop perf and hygiene questions) or the owner is still asked about it.
  The rule applies only when every finding merged into the bug (`also`) is such a note. A bug the owner
  answered `open` stays in the queue and in the live count.
- The mutation reruns for `untested` bugs stop with the last open one.

*Checkpoint:* re-run the selection over the last two passes before merging. Expected for the 15 Dec pass:
124 down to 88, of them 40 agent-found, and no `result` bug lost except test gaps.

### P4 — An honest count

- The nightly window files issues for verified live bugs after it closes landed ones
  (`judge-issues --apply` already skips a bug whose fix has landed). No Claude calls. This adds
  visibility, not speed: `--auto` reads the record, not the issues.
- `agent_found.file_issue` reuses only an exact title. Also list open issues at the same file for the
  filing agent to check. Four duplicate pairs were open: #2973/#2985, #2974/#2986, #2975/#2987, #2977/#2988.
- Agent-found result bugs are verified first (unverified on 23 Dec: #3257, #3263, #3264, #3265).
- The report and the console lead with the live count (Goal), with *unverified* and *awaiting re-check*
  beside it, so a slow verify can't make the backlog look smaller.

## What to expect

**Out:** six fix nights a week (the pass takes the seventh), about 5 sessions each on a night with its own
window, 1.3 bugs a session (the 21 Dec queue: 49 bugs, 38 sessions): **about 39 bugs a week**, if every
session lands. About 70 a week were fixed since 30 Nov, but with daytime runs by hand, so that is not what
the nights alone do.

**In**, at the 15 Dec rate after P3: 48 a pass plus agent-found. Those were 40, including a one-off catch-up
of 26; the steady rate is unknown (nine days of data).

**So P1–P3 alone do not keep up**, even with no agent-found issue. They stop the waste, protect the result
bugs (the queue is worked worst first) and show the true gap. D8's cuts close it: with (b), the 15 Dec pass
would have queued 22 besides agent-found.

## Kill criterion

Two passes after P2 and P3 are both live, counting only nights with bugs queued and mains power, and leaving
out the weekly pass's night for the first two. The two night criteria need at least 6 counted
nights; the review waits for them up to four weeks, and still having too few then is itself a failure (find
out what keeps excluding nights). The other two are judged after the two passes either way:

- **The night works** if every counted night ran a fix session and every night that did little (pass nights
  too) showed its morning line. Otherwise P1 has failed. Not counted, here or below: a night whose summary
  gives one of these reasons: `OPEN_PR_CAP` allowed fewer than 4 sessions, a hand-started `--auto` was still
  running, or the limit left under an hour of the turn (or never lifted, as a weekly one).
- **The window works** if the median night runs at least 4 fix sessions. If not, D3 costs parked work for
  nothing: go back to D9.
- **The queue cut works** if a pass queues at most 55 bugs besides agent-found ones (48 predicted).
- **The backlog turns** if live + unverified is lower than on the day both went live, that day counted under
  P3's rule too (moving bugs to the digest is not fixing them), and recounted if D8(b) widens it. If not,
  D8's next cut goes in before anyone touches the machinery. Bugs awaiting a re-check are left out, since a
  landed fix moves a bug there; they fail on their own if any has waited over 14 days, which means D4's
  budget is too small.

## Not in this plan

- More Claude allocation: not available now.
- Pausing the coherence, plan post-mortem and rule-proposal steps. A reviewer suggested it to have fewer
  moving parts; they cost little usage. Revisit if P1 fails its criterion.
