# The judge's and the night's systemd units

`night.timer` ticks every 15 minutes (`pixi run night`, `python/cecelia/effectiveness/night.py`). From
20:00 to the 06:00 cut-off it runs the parked Claude Code sessions (at most 4 at once), except in the
nightly fix's turn (`nightly-fix.service`: from the first usage-limit reset after 20:00, or 00:45 when none
is known, reserved for 5 h, `night.turn_ends`), when no parked session starts. A weekly judge pass that is due
(`weekly-judge.service`) goes right after the turn. So the three no longer race for one usage window. By day it only resumes sessions started by day that the usage limit stopped. Every
tick, day or night and under a usage limit too, it also re-runs the open fix PRs' held CI jobs and sets
the green ones to merge (`auto_fix.py --upkeep`: only `gh`, no usage; its lines in the night journal). Design: [`docs/todo/NIGHT_SCHEDULER_PLAN.md`](../../../docs/todo/NIGHT_SCHEDULER_PLAN.md).
What the pass does: [`docs/ai-assist/WEEKLY_JUDGE.md`](../../../docs/ai-assist/WEEKLY_JUDGE.md).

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
`weekly-judge.service.d/` stays), stops, disables and unlinks a link into this folder whose unit main
removed, reloads systemd and enables the timers. A unit installed as a **copy** whose file main
removed (the park-release, park-resume and nightly-fix / weekly-judge timers, before the night
scheduler) is not retired: `systemctl --user disable --now <unit>`, move the file out of
`~/.config/systemd/user`, `systemctl --user daemon-reload`. Run it once per machine, and again when a timer is
added. Because the units are links, a merged change to one goes live at the next reset of the judge
worktree to main (`cron_pass.sh` `--sync` / `--fix` / `--chart`, which runs `install-timers
--links-only` after it: link, retire, reload, enable nothing) — no copying after a PR. Before this, the units were copies, and each schedule
change needed a hand `cp` + `daemon-reload`.

Coming from the CLAUDE.md eval timer, remove it first — its script is gone, so it would fail weekly:

```bash
systemctl --user disable --now claude-md-eval.timer
rm ~/.config/systemd/user/claude-md-eval.{service,timer}
systemctl --user daemon-reload
```

Verify:

```bash
systemctl --user list-timers night.timer
journalctl --user -u night.service --since today   # one line a tick: what it started, or why not
systemctl --user start weekly-judge.service       # a pass now (spends real API $)
journalctl --user -u weekly-judge.service -f
```

The weekly pass and the fix window won't start on battery (`ConditionACPower=true`); the tick tries
again 15 min later. A Tuesday pass not done by the cut-off goes after a later night's fix turn, at most 3 runs a
week, and none starts after 02:00.

`weekly-chart.timer` redraws the public charts Monday at 00:30, the night a week completes, so the
chart isn't a week behind waiting for Tuesday's pass. It costs nothing, so it does fire on boot for a
missed Monday (`Persistent=true`), and it skips while a judge pass holds the cron lock.

`nightly-fix.service` runs every fix session there is, once a night, when the tick starts it at its
turn (`cron_pass.sh --fix`: sync, agent-found intake and, when little verified work waits, a small verify,
`judge-deps`, `judge-review --auto` on the newest record, `judge-gaps` once after each new weekly record; no
session started after 06:00, and no usage-limit wait past that). The weekly pass opens no fix PR. The tick
starts it only while the cron lock is free and no hand-started `--auto` is alive. `JUDGE_AUTO_FIX=0` in a `systemctl --user edit nightly-fix.service`
drop-in pauses the fix bugs (`JUDGE_DEPS_FIX`, `JUDGE_GAPS_FIX`, `JUDGE_VERIFY_TOPUP` the rest).
Both the nightly run and a weekly pass end with a tidy: `pixi run park-finish` stops the released
sessions whose PR merged, then `pixi run prune-worktrees --remove` takes every merged, clean, unused
worktree and fast-forwards the main checkout's untouched `main` (`tidy-*.log`; `JUDGE_TIDY=0` skips it).

Parked sessions (park one with `! pixi run park` in its window and close the window) are released by
the tick from 20:00, oldest first, at most 4 running at once; the first tick of a night tidies first
(`park-finish`, `prune-worktrees --remove`). A session the usage limit stopped is resumed with
"continue" once the limit lifts, before new ones but not in the fix's turn; one the night released waits for the next 20:00
after the cut-off. A session that crashes on start stays parked for the next tick that starts parked work, and
`pixi run agents` says why; if Claude's background service refuses new sessions, run the command it shows.
`pixi run release` / `park-resume` still do it by hand, with no cap. Design:
[`docs/todo/PARK_RELEASE_PLAN.md`](../../../docs/todo/PARK_RELEASE_PLAN.md).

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
so nothing else that needs the lock starts, but makes no retry that would start after the 06:00
cut-off. That is why `TimeoutStartSec` is 12h. The pass opens no fix
PR: those are the nightly window's ([`WEEKLY_JUDGE.md`](../../../docs/ai-assist/WEEKLY_JUDGE.md) → *Who does what*). Each wait is in the cron
log: `usage limit, lifts …: waiting …s, then attempt 2/3`. Details:
[`WEEKLY_JUDGE.md`](../../../docs/ai-assist/WEEKLY_JUDGE.md) → *Waiting out the limit*.

## Adjust, uninstall

`systemctl --user edit weekly-judge.service` to override `REPO` or `PATH`;
`julia` needn't be on it: every `pixi run` appends `~/.juliaup/bin` when no `julia` is on PATH
(`scripts/activate_juliaup.sh`), which the fix sessions' `bootstrap-worktree` and Julia tests need.
`systemctl --user disable --now night.timer` pauses the night (no release, no pass, no fix): the
sync re-links but never re-enables it.

```bash
systemctl --user disable --now night.timer weekly-chart.timer
rm ~/.config/systemd/user/{night,weekly-judge,nightly-fix}.service ~/.config/systemd/user/{night,weekly-chart}.timer
rm ~/.config/systemd/user/weekly-chart.service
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
