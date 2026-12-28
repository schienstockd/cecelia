> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. How issues
> are filed is in [`docs/todo/ISSUE_FILING_PLAN.md`](../todo/ISSUE_FILING_PLAN.md) and
> [`docs/todo/JUDGE_BACKLOG_PLAN.md`](../todo/JUDGE_BACKLOG_PLAN.md).
>
> **State at archiving (2026-12-28, `origin/main` 550154d18):** built, reduced: filing links each place
> (`ISSUE_FILING_PLAN.md`, D4). The open issues are not backfilled yet. Read against main at archiving:
>
> 1. **The weekly judge no longer files.** It stopped in December 2026. Issues now come from
>    `scripts/judge/agent_found.py` (`body`, `add_sites`), which wrote a bare `path:line` and recorded no commit.
> 2. **The weekly judge did write permalinks**, #3307 included. Shortening the open issues on 2026-12-26
>    dropped them from the 15 still open that had one; they are in each issue's edit history.
> 3. **Those links used the finding's commit**, the parent of the staged diff a reviewer read, so the line
>    could be off. The commit verify read (`verify.sha` in the local `backlog.json`) is a clean checkout of main.
> 4. **Change 6 exists:** fix sessions start from a fresh `origin/main` and are told to confirm the bug first
>    (`auto_fix.py`, `review.py`).

# Pin weekly judge code references to a commit

Repo: `schienstockd/cecelia`. Example: issue #3307 cites `frontend/src/utils/viewerProps.ts:203` with no commit, so the reference breaks when the file changes.

## Goal
Every code reference the judge files is a permalink to the code it actually read:
`https://github.com/schienstockd/cecelia/blob/<full-sha>/<path>#L<line>`

## First, check
- Find where the judge reads code, records findings and files issues (start at `scripts/judge/`, including `bugs.py` and `verify.py`).
- Is a SHA already recorded anywhere? Report before changing anything.

## Changes
1. Capture the full SHA when the code is read, not when the issue is filed. Store it with the finding in the local record.
2. Render references in the issue body as permalinks.
3. If the file read differs from that commit (uncommitted changes), don't emit a permalink that claims otherwise. Flag it.
4. Make sure the SHA is reachable on GitHub (not a local-only or soon-to-be-deleted branch commit).
5. Keep the permalink when issue text is shortened or rewritten.
6. Fixers check that the bug still exists on current `main` before fixing.

## Existing issues
Backfill only where the local record holds the SHA. Don't guess from issue dates. List the rest, and show me the planned edits before touching any issue (some are locked).

## Done when
- A test shows a filed finding renders a permalink with the read-time SHA.
- A test covers the uncommitted-changes case.
