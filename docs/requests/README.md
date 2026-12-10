# Requests

What the maintainer asked Claude Code for, in their own words, next to the merged pull requests that
came of each ask. One file per month (`YYYY-MM.md`), one entry per ask: when it was asked, the prompts
as typed (scrubbed of paths, ids and data names), and its PRs with their titles and merge dates.

**Generated, not hand-written.** `pixi run requests` (`python/cecelia/effectiveness/request_ledger.py`)
builds the entries from a local store that each `gh pr create` writes, and opens them as one
`requests/<date>` pull request before the weekly judge pass. Don't edit these files by hand; the only
hand edits are the maintainer's, in that pull request.

**Read before merging.** The maintainer reads every entry in the ledger PR and cuts or rewrites what
shouldn't be public (a project, lab or collaborator name, experiment details) before merging it. A cut
entry is never offered again. Each entry ends with a `<!-- request: … -->` line that ties it to its
local record; keep it when rewriting an entry.

An entry the scrubber can't clear reads *Request withheld*. Code paths quoted in an ask are as they
were when it was asked; they aren't kept current.

Only asks typed by a person are listed: PRs opened by the weekly judge's scripts or by bots are not.
Design: [`../todo/REQUEST_LEDGER_PLAN.md`](../todo/REQUEST_LEDGER_PLAN.md).
