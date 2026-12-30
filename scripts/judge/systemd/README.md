# The judge's and the night's systemd units

`night.timer` ticks every 15 minutes (`pixi run night`, `python/cecelia/effectiveness/night.py`). From
20:00 to the 06:00 cut-off it runs the parked Claude Code sessions (at most 4 at once), and once none is
left the nightly fix (`nightly-fix.service`). From Saturday 20:00 to Monday 06:00 the fix goes first, by day
too, and no parked session starts while it runs. By day it only resumes
sessions started by day that the usage limit stopped. Every tick, day or night and under a usage limit too,
it also re-runs the open fix PRs' held CI jobs and sets the green ones to merge (`auto_fix.py --upkeep`:
only `gh`, no usage; its lines in the night journal). Design:
[`docs/todo/NIGHT_SCHEDULER_PLAN.md`](../../../docs/todo/NIGHT_SCHEDULER_PLAN.md). What the fix does, and
everything else that runs on a schedule:
[`docs/ai-assist/WEEKLY_JUDGE.md`](../../../docs/ai-assist/WEEKLY_JUDGE.md).

## Install (Linux + systemd)

The timers run from the judge's own worktree, `~/.cecelia-effectiveness/judge-worktree`, never from a dev
checkout: each run resets it to `origin/main`. Create it first, from any checkout:

```bash
git worktree add --detach ~/.cecelia-effectiveness/judge-worktree origin/main
(cd ~/.cecelia-effectiveness/judge-worktree && pixi install)
```

Then install the units:

```bash
pixi run install-timers          # `-- --dry-run` says what it would change
loginctl enable-linger "$USER"   # fire when you're not logged in
```

`install-timers` (`cecelia.effectiveness.timers`) links every unit in this folder **of the judge
worktree** into `~/.config/systemd/user` (replacing a copy or an older link; drop-in folders stay), stops,
disables and unlinks a link into this folder whose unit main removed, reloads systemd and enables the
timers. Run it once per machine, and again when a timer is added. Because the units are links, a merged
change to one goes live at the next reset of the judge worktree to main (`cron_pass.sh` `--sync` / `--fix` /
`--chart`, which runs `install-timers --links-only` after it: link, retire, reload, enable nothing).

To remove by hand:

- **A unit installed as a copy** whose file main removed (the park-release, park-resume, nightly-fix and
  weekly-judge units from before the night scheduler): `systemctl --user disable --now <unit>`, move the
  file out of `~/.config/systemd/user`, `systemctl --user daemon-reload`.
- **The weekly pass's settings**, `~/.config/systemd/user/weekly-judge.service.d/`: the pass ended in
  December 2026 and its unit is retired by the next reset, but a drop-in folder stays. Nothing reads it.

Verify:

```bash
systemctl --user list-timers night.timer weekly-chart.timer
journalctl --user -u night.service --since today   # one line a tick: what it started, or why not
systemctl --user start nightly-fix.service         # a fix window now (spends usage, opens and merges PRs)
journalctl --user -u nightly-fix.service -f
```

The fix window won't start on battery (`ConditionACPower=true`); the tick tries again 15 min later.

`weekly-chart.timer` redraws the public charts Monday at 12:00, after the weekend's fix. It costs
nothing, so it does fire on boot for a missed Monday (`Persistent=true`), and it skips while another run
holds the cron lock.

`nightly-fix.service` runs once a weeknight, when no parked work is left, and at the weekend again after each run
(`night.goes_again`; `cron_pass.sh --fix`). The tick
starts it only while the cron lock is free and no hand-started `--auto` is alive. Its steps, in order, and
the variable that skips each (`=0` in a `systemctl --user edit nightly-fix.service` drop-in):

| Step | Skip with |
|---|---|
| the request ledger, `requests --nightly` | `JUDGE_REQUESTS` |
| `judge-verify --write` on the open issues | `JUDGE_VERIFY_TOPUP` |
| `judge-deps`, the red dependency PRs | `JUDGE_DEPS_FIX` |
| `judge-rejections --nightly`, until late January 2027 | `JUDGE_REJECTIONS` |
| `judge-review --auto`, the fixes | `JUDGE_AUTO_FIX` |
| `judge-coherence --monthly` | `JUDGE_COHERENCE` |
| the tidy: `park-finish` stops the released sessions whose PR merged, then `prune-worktrees --remove` takes every merged, clean, unused worktree (and, saved as a patch, one with unsaved work untouched for 14 days) and fast-forwards the main checkout's `main` unless that would touch local work | `JUDGE_TIDY` |

Parked sessions (park one with `! pixi run park` in its window and close the window) are released by
the tick from 20:00, oldest first, at most 4 running at once; the first tick of a night tidies first.
A session the usage limit stopped is resumed with "continue" once the limit lifts, before new ones but not
while the weekend's fix runs; one the night released waits for the next 20:00 after the cut-off (from Saturday, for the weekend's fix too). A session that crashes
on start stays parked for the next tick that starts parked work, and `pixi run agents` says why; if Claude's
background service refuses new sessions, run the command it shows. `pixi run release` / `park-resume` still
do it by hand, with no cap. Design: [`docs/todo/PARK_RELEASE_PLAN.md`](../../../docs/todo/PARK_RELEASE_PLAN.md).

## The usage limit

`judge-review --auto` waits for the reset and resumes its session, but starts none after the 06:00 cut-off; the
other steps stop and go on the next night. `TimeoutStartSec` is 12h to cover a start at 20:00. Details:
[`WEEKLY_JUDGE.md`](../../../docs/ai-assist/WEEKLY_JUDGE.md) → *The night*.

## Matching fixture requests against your projects

`pixi run judge-fixtures` is run by hand and reads the projects dir itself: `WEEKLY_JUDGE.md` → *Fixture
requests*.

## Adjust, uninstall

`systemctl --user edit nightly-fix.service` to override `REPO` or `PATH`;
`julia` needn't be on it: every `pixi run` appends `~/.juliaup/bin` when no `julia` is on PATH
(`scripts/activate_juliaup.sh`), which the fix sessions' `bootstrap-worktree` and Julia tests need.
`systemctl --user disable --now night.timer` pauses the night (no release, no fix): the
sync re-links but never re-enables it.

```bash
systemctl --user disable --now night.timer weekly-chart.timer
rm ~/.config/systemd/user/{night,nightly-fix,weekly-chart}.service ~/.config/systemd/user/{night,weekly-chart}.timer
systemctl --user daemon-reload
```

macOS: wire `scripts/judge/cron_pass.sh --fix` into a `launchd` plist yourself. Windows: run
`pixi run judge-review --auto` by hand, or `cron_pass.sh --fix` from Task Scheduler via WSL.
