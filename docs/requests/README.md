# Requests

What the maintainer asked Claude Code for, with the merged pull requests each ask had led to when it was published,
in their own words. One file per month (`YYYY-MM.md`), grouped by the area of Cecelia the change was in.
Each line is one ask: open it for its other PRs and the prompts as typed (scrubbed of paths, ids and data
names), each with its time. Prompts that only moved the session on (`ok. build`) are left out.

**Generated, not hand-written.** `pixi run requests` (`python/cecelia/effectiveness/request_ledger.py`)
builds the entries once a month from a local store that each `gh pr create` writes. Don't edit these files by hand.

**Read before anything is public.** The maintainer reads every entry on their own machine and cuts or
rewrites what shouldn't be public (a project, lab or collaborator name, experiment details); only then is
the `requests/<date>` pull request opened. A cut entry is never offered again. Each entry ends with a
`<!-- request: … -->` line that ties it to its local record.

An entry the scrubber can't clear reads *Request withheld*. Code paths quoted in an ask are as they
were when it was asked; they aren't kept current.

Only asks typed by a person are listed: PRs opened by the judge's scripts or by bots are not,
and neither is a brief code wrote and opened a session on (judge-review's bug and rule briefs), nor
a `!` shell command or a bare slash command.
Design: [`../todo/REQUEST_LEDGER_PLAN.md`](../todo/REQUEST_LEDGER_PLAN.md).
