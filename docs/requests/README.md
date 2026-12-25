# Requests

Each merged pull request, with what the maintainer asked Claude Code for in the session that built it,
in their own words. One file per month (`YYYY-MM.md`) by merge date, one entry per ask: headed by its
first PR (title, merge date), its other PRs under it, then the prompts as typed (scrubbed of paths,
ids and data names), each with its time.

**Generated, not hand-written.** `pixi run requests` (`python/cecelia/effectiveness/request_ledger.py`)
builds the entries from a local store that each `gh pr create` writes, and opens them as one
`requests/<date>` pull request once a month, from the nightly fix window. Don't edit these files by hand; the only
hand edits are the maintainer's, in that pull request.

**Read before merging.** The maintainer reads every entry in the ledger PR and cuts or rewrites what
shouldn't be public (a project, lab or collaborator name, experiment details) before merging it. A cut
entry is never offered again. Each entry ends with a `<!-- request: … -->` line that ties it to its
local record; keep it when rewriting an entry.

An entry the scrubber can't clear reads *Request withheld*. Code paths quoted in an ask are as they
were when it was asked; they aren't kept current.

Only asks typed by a person are listed: PRs opened by the judge's scripts or by bots are not,
and neither is a brief code wrote and opened a session on (judge-review's bug and rule briefs), nor
a `!` shell command or a bare slash command.
Design: [`../todo/REQUEST_LEDGER_PLAN.md`](../todo/REQUEST_LEDGER_PLAN.md).
