---
name: workbench-backfill
description: Put this session's earlier Workbench adds into one Blackboard entry, one section per add, so the Workbench's Rounds view shows them as a thread. Use when the user says "backfill the workbench", "backfill this session's rounds" or similar, for a session that added figures before an add could name its Blackboard entry.
---

# Backfill the Workbench from this session

Run, from this session:

```
pixi run workbench-backfill
```

With no argument it backfills the Claude Code session it runs under. If it says it can't tell which
session this is, ask the user for the session id (or the transcript path) and pass it. The script
writes the entry from the transcript; you never write or edit it, and you never add to it
(docs/todo/WORKBENCH_ROUNDS_PLAN.md, Decision 11): the server refuses a session's add or revise
naming a backfill record. For new work, open a new entry.

- If the user names a project, add `--project <uid>`; otherwise the script picks the one most adds named.
- If they want to see it first, use `--dry-run <scratchpad dir>` and show them `entry.md`.
- Running it again is safe: it appends only adds that are new since, and never rewrites a section.

Then tell them, briefly: the entry's title, how many rounds it wrote, how many figures it added back
(adds that were refused at the time) and how many existing figures it put in their rounds. Tell them
to mark each round on the Blackboard, and that parking or resolving the entry keeps its figures past
the 30-day scratch sweep. If it says "nothing to backfill", say why it gave.
