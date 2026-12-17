# Weekly judge timer (Tuesday 23:59)

Systemd user timer that runs the weekly judge (`pixi run judge-weekly`) every Tuesday at 23:59 local
time. What the pass does: [`docs/ai-assist/WEEKLY_JUDGE.md`](../../../docs/ai-assist/WEEKLY_JUDGE.md).

## Install (Linux + systemd)

The timer runs from the pass's own worktree, `~/.cecelia-effectiveness/judge-worktree`, never from a
dev checkout. The unit resets that worktree to `origin/main` before each pass. It has to exist first,
so run one pass by hand from any up-to-date checkout:

```bash
pixi run judge-weekly -- --no-pr   # creates the worktree + its .pixi; spends real API $
```

Then install the units:

```bash
pixi run install-timers          # `-- --dry-run` says what it would change
loginctl enable-linger "$USER"   # fire when you're not logged in
```

`install-timers` (`cecelia.effectiveness.timers`) links every unit in this folder **of the judge
worktree** into `~/.config/systemd/user` (replacing a copy or an older link; a drop-in folder such as
`weekly-judge.service.d/` stays), reloads systemd and enables the timers. Run it once per machine, and
again only when a unit is added. Because the units are links, a merged change to one goes live at the
next reset of the judge worktree to main (`cron_pass.sh` `--sync` / `--fix` / `--chart`, which reloads
systemd after it) — no copying after a PR. Before this, the units were copies, and each schedule
change needed a hand `cp` + `daemon-reload`.

Coming from the CLAUDE.md eval timer, remove it first — its script is gone, so it would fail weekly:

```bash
systemctl --user disable --now claude-md-eval.timer
rm ~/.config/systemd/user/claude-md-eval.{service,timer}
systemctl --user daemon-reload
```

Verify:

```bash
systemctl --user list-timers weekly-judge.timer
systemctl --user start weekly-judge.service       # a pass now (spends real API $)
journalctl --user -u weekly-judge.service -f
```

Won't fire on battery (`ConditionACPower=true`), and won't fire on boot for a missed Tuesday
(`Persistent=` omitted): the next pass sweeps from the last record, so nothing is lost.

`weekly-chart.timer` redraws the public charts Monday at 00:30, the night a week completes, so the
chart isn't a week behind waiting for Tuesday's pass. It costs nothing, so it does fire on boot for a
missed Monday (`Persistent=true`), and it skips while a judge pass holds the cron lock.

`nightly-fix.timer` runs every fix session there is, every night at 00:45 (`cron_pass.sh --fix`: sync,
agent-found intake and the verify top-up, `judge-deps`, `judge-review --auto` on the newest record,
`judge-gaps` on Wednesdays; no session started after 04:45, and no usage-limit wait past that). The
weekly pass opens no fix PR. A night another cron pass holds the lock (Tuesday's judge pass), it waits
for it, up to 04:45; a hand-started `--auto` still makes it start nothing. It doesn't fire on battery
or at boot for a missed night. `JUDGE_AUTO_FIX=0` in a `systemctl --user edit nightly-fix.service`
drop-in pauses the fix bugs (`JUDGE_DEPS_FIX`, `JUDGE_GAPS_FIX`, `JUDGE_VERIFY_TOPUP` the rest).
Both the nightly run and a weekly pass end with a tidy: `pixi run park-finish` stops the released
sessions whose PR merged, then `pixi run prune-worktrees --remove` takes every merged, clean, unused
worktree and fast-forwards the main checkout's untouched `main` (`tidy-*.log`; `JUDGE_TIDY=0` skips it).

`park-release.timer` resumes every parked Claude Code session in the background at 20:00
(`pixi run release`, then `prune-worktrees --remove`): park one with `! pixi run park` in its window and
close the window. It takes no cron lock (it starts sessions and returns in seconds) and does nothing
when nothing is parked. `park-resume.timer` (every 15 min all day, `pixi run park-resume`) resumes a
released session the usage limit stopped with "continue" once the limit has lifted — a release that
lands on a spent limit, or a session the limit cuts off at any hour. Design: [`docs/todo/PARK_RELEASE_PLAN.md`](../../../docs/todo/PARK_RELEASE_PLAN.md).

## Issues are the default

The pass files bugs as GitHub issues, comments on a pinned *Judge status* issue, and opens a PR only
for rule proposals ([`WEEKLY_JUDGE.md`](../../../docs/ai-assist/WEEKLY_JUDGE.md) step 7). An
`Environment=JUDGE_ISSUES=1` drop-in from before it was the default is harmless. To go back to a
record PR each week, set the switch off in your local unit (not the repo's copy):

```bash
systemctl --user edit weekly-judge.service   # add the two lines below
#   [Service]
#   Environment=JUDGE_ISSUES=0
```

`pixi run judge-issues` prints what the mirror would do for the newest record (reads only);
`-- --apply` does it now, without waiting for the next pass.

**The usage limit.** A pass that hits it exits 75. `cron_pass.sh` sleeps until 5 min after the reset
the CLI names and reruns the pass (3 attempts at most, a reset at most 8h off), holding the cron lock,
so that night's fix window waits behind it. That is why `TimeoutStartSec` is 12h. The pass opens no fix
PR: those are the nightly window's ([`WEEKLY_JUDGE.md`](../../../docs/ai-assist/WEEKLY_JUDGE.md) → *Who does what*). Each wait is in the cron
log: `usage limit, lifts …: waiting …s, then attempt 2/3`. Details:
[`WEEKLY_JUDGE.md`](../../../docs/ai-assist/WEEKLY_JUDGE.md) → *Waiting out the limit*.

## Adjust, uninstall

`systemctl --user edit weekly-judge.service` to override `REPO` or `PATH`;
`julia` needn't be on it: every `pixi run` appends `~/.juliaup/bin` when no `julia` is on PATH
(`scripts/activate_juliaup.sh`), which the fix sessions' `bootstrap-worktree` and Julia tests need.
`systemctl --user edit weekly-judge.timer` to override `OnCalendar=` (`systemd.time(7)`).

```bash
systemctl --user disable --now weekly-judge.timer weekly-chart.timer nightly-fix.timer
rm ~/.config/systemd/user/weekly-{judge,chart}.{service,timer}
systemctl --user daemon-reload
```

macOS: wire `scripts/judge/cron_pass.sh` into a `launchd` plist yourself. Windows: run
`pixi run judge-weekly` by hand or from Task Scheduler via WSL.

## Matching fixture requests against your projects

The pass matches `test-data/NEEDS.toml` requests against your projects dir: `[dirs] projects` in the
Cecelia config that the judge worktree's `.env` names (`CECELIA_DEV_DIR`), so nothing to set when
that is your dev dir. To use another one, give the unit it in a drop-in, so no path lands in the repo:

```bash
systemctl --user edit weekly-judge.service
# [Service]
# Environment=CECELIA_FIXTURE_SOURCE_PROJECTS=/path/to/your/projects
```

The record then counts candidates per request and says when a cut is staged for review;
`pixi run judge-fixtures` lists them and `pixi run fixture-accept` takes one into `test-data/`.
`docs/ai-assist/WEEKLY_JUDGE.md` → *Fixture requests*.
