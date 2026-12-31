// Poster B: how a change to Cecelia is checked, and what happens to what the reviewers find. For the group
// *How it is built*: about the project's own process, so it has no app screens and no *Check it* strip.
//
// Dated by hand (`asOf`, `foot`), to redo together, at each release (docs/RELEASING.md):
// - FRAME: the work list `pixi run recital-console` opens with. Only rows of public PRs: a row without one names a
//   session. The worktree and context columns and the pane under the list are left out.
// - The numbers. Before the commit: the effectiveness log. The issues: GitHub's issues labelled
//   `agent-found` or `judge-bug`, without `test-gap`, by state and reason closed. The maintainer's part: the
//   judge-review log, each bug counted once, without the fix sessions the nightly run logs for itself.
//   *By design*: docs/todo/JUDGE_BACKLOG_PLAN.md → Why.
// - The process: docs/ai-assist/WEEKLY_JUDGE.md for the right half, CLAUDE.md (Git & commits) for the reviewers and the
//   commit hook, docs/DEV.md (`pixi run recital-console`) and docs/todo/WORK_LIST_PLAN.md for the console and *By design*.

import { type Poster } from './shell.ts'

const FRAME = `**Cecelia recital console**  {dim 2026-12-31 11:38}
{amber 4 waiting for you}{dim  · }{red 1 stuck}{dim  · }{blue 12 running}{dim  · 19 merged}
{dim ── waiting for you ────────────────────────────────────────────────────}
  judge: night fixes take the bu…        {cyan #3593}  {amber green, not set to merge}

{dim ── stuck ──────────────────────────────────────────────────────────────}
  Distance to region edge: gaps…         {cyan #3562}  {red conflicts with main}

{dim ── running ────────────────────────────────────────────────────────────}
  Sessions the maintainer is don… {dim window} {cyan #3594}  {blue checks running}
  judge: verify up to $15 of iss…        {cyan #3587}  {blue checks running}
  judge: an older bug a night fi… {dim window} {cyan #3586}  {blue checks running}
  Agents can preview a segmentat…        {cyan #3584}  {blue checks running}

{dim ── to look over ───────────────────────────────────────────────────────}
  {dim 19 merged · → list · d marks the merged ones done}
{dim Enter open   g GitHub   h hold   d done   f findings   l runs}`

export const RECITAL: Poster = {
  id: 'recital',
  group: 'built',
  area: 'How every change is reviewed',
  title: 'How is a change to Cecelia *checked*?',
  sub: 'Agents review every change before it is committed. No agent is sent to look for bugs.\nRead an arrow as a sentence: “Recital logs findings in the log.”',
  question: 'Claude writes the code. Who checks it, and what happens to what they find?',
  top: 318,
  bottom: 142,
  lanes: 14,
  legend: [
    { label: 'a script does it, every time', colour: 'plain' },
    { label: 'a finding on its way to an answer', colour: 'pink' },
    { label: '**Claude** changes code', colour: 'claude', dash: true },
    { label: '**The maintainer** decides', colour: 'step' },
  ],
  rows: [
    { widths: [492, 1240, 496, 496], gap: 120, blocks: [
      { kind: 'group', name: 'commit', gap: 60, rows: [
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'session', kicker: 'Work', colour: 'claude', title: 'A Claude session',
          text: 'One in a window, one **parked** for tonight, or a fix session. All commit the same way.', term: '{amber $} git add …\n{amber $} pixi run recital' }] },
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'recital', kicker: 'Before every commit', colour: 'pink', title: 'Recital',
          text: 'Fresh agents read the change. Each looks for one thing:',
          list: [
            ['Fan-out', 'the same bug, missed elsewhere'],
            ['Convention', 'a copy of code we already have'],
            ['Result', 'a number that is silently wrong'],
            ['Plan', 'a plan that gets code wrong'],
          ],
          lines: ['Scripts add quick checks, such as a test that cannot fail.'] }] },
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'hook', kicker: 'Gate', colour: 'plain', title: 'Commit hook',
          text: 'Blocks Claude’s commit until recital ran and each finding has an answer:',
          term: '{blue fixed_pre_commit}\n{amber false_positive}: why\n{amber dropped_no_action}: why\n{amber filed}: #N' }] },
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'pr', kicker: 'Land', colour: 'plain', title: 'Pull request → main',
          text: 'GitHub merges it once the required checks pass.' }] },
      ] },
      { kind: 'group', name: 'middle', gap: 60, rows: [
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'console', kicker: 'The maintainer', colour: 'step', title: 'Recital console',
          text: 'One row per piece of work, most urgent first. A script reads it from GitHub, git and the sessions. The maintainer opens a row and answers in that session.',
          term: FRAME }] },
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'log', colour: 'plain', title: 'The log',
          text: 'Every review, finding and answer, from all sessions. The **README** links to its charts, redrawn weekly.',
          numbers: [
            { label: 'Before the commit', value: '1,586', of: 'of 1,815', text: 'findings that needed an\nanswer were fixed: 87%' },
            { label: 'Filed as an issue', value: '265', of: 'of 411', text: 'are closed as fixed by\nnow: 64%' },
            { label: 'The maintainer’s part', value: '96', of: 'decided', text: 'bugs in judge review, and\n140 sent to a fix session' },
          ] }] },
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'design', aside: true, title: 'By design',
          text: 'Until December a weekly sweep filed bugs too. About 410 were confirmed in five weeks, and about 40 a week got fixed. Now only what matters is filed.', list: [
          ['Bugs', 'are met while changing code, or in a real run. **No agent scans for them.**'],
          ['Answers', 'come from the maintainer, in the session that asked. **No lead agent.**'],
          ['Overlaps', 'are read from git: the console marks PRs that conflict. **No message board.**'],
        ] }] },
      ] },
      { kind: 'group', name: 'judging', gap: 60, rows: [
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'issue', kicker: 'The one list', colour: 'plain', title: 'GitHub issues',
          text: 'Only a **wrong result** that ordinary use gives, or something a real run **hit**, in 60 words. Merging the fix closes it. Seen again, it reopens.',
          term: '{red wrong-result} #3430\n{amber hit} #3402' }] },
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'verify', kicker: 'Trace it, once', colour: 'pink', title: 'Verify',
          text: 'Before a fix is tried, a read-only agent traces the issue: **fix** it, ask the maintainer to **decide**, or close it with the reason.' }] },
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'follow', aside: true, title: 'Follow one finding', list: [
          ['25 Dec', '**Claude** files #3430: Cluster tracks leaves out speed when the first image has no tracks.'],
          ['26 Dec', '**Verify:** real. It reports success, and the Methods text still names speed.'],
          ['27 Dec', '**Nightly fix:** it reads every image’s tracks now. Recital finds more in the fix, settled before the PR.'],
          ['27 Dec', '**Filed:** a similar older bug, as #3480.'],
          ['28 Dec', '**Maintainer:** merges PR #3481. The issue closes.'],
        ] }] },
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'unmeasured', aside: true, title: 'Not measured',
          text: 'Bugs that recital missed and nobody has noticed since.' }] },
      ] },
      { kind: 'group', name: 'night-side', gap: 60, rows: [
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'night', kicker: 'From 20:00 to 06:00', colour: 'plain', title: 'Night scheduler',
          text: 'Every 15 minutes it starts what is next. On weeknights **parked** sessions, 4 at once, then the fixes if time is left. At weekends the fixes first, Sunday’s day too.' }] },
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'review', kicker: 'The maintainer', colour: 'step', title: 'Judge review',
          text: 'One card per screen, one key to answer. Bugs the nightly fix gave up on come here too.',
          term: '{dim ── question ──}\nDrop the old lens scores,\nor flag them stale?\n{amber [o]} follow recommendation\n{amber [a]} answer {amber [w]} won’t fix',
          lines: ['**The maintainer also** merges a nightly fix that changes a result or the screen.'] }] },
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'fix', kicker: 'Unattended', colour: 'claude', title: 'Nightly fix',
          text: 'One sandboxed session per bug or group of bugs. It fixes only those: similar older bugs go into one issue. Recital and the hook check it.',
          term: '{blue ✓} agent fixing · 2m 23s\n{blue ✓} recital · 1m 22s\n{blue ✓} recital · round 2 · 58s\n→ PR #2934' }] },
      ] },
    ] },
  ],
  arrows: [
    { from: 'session', side: 'b', at: 0.2, to: 'recital', toSide: 't', toAt: '=', label: 'stages a change for', colour: 'claude', dash: true },
    { from: 'recital', side: 'r', at: 0.95, to: 'log', toSide: 'l', toAt: '=', label: 'logs|findings|in', colour: 'pink' },
    { from: 'recital', side: 'b', at: 0.2, to: 'hook', toSide: 't', toAt: '=', label: 'hands its findings to', colour: 'pink' },
    { from: 'hook', side: 'r', at: 0.3, to: 'log', toSide: 'l', toAt: '=', label: 'logs|answers|in', colour: 'plain' },
    { from: 'hook', side: 'b', at: 0.2, to: 'pr', toSide: 't', toAt: '=', label: 'lets the commit into', colour: 'plain' },
    { from: 'log', side: 'r', at: 0.3, to: 'issue', toSide: 'l', toAt: 0.8, label: 'sends|errors|hit to', colour: 'pink' },
    { from: 'console', side: 'l', at: 0.12, to: 'session', toSide: 'r', toAt: '=', label: 'opens', colour: 'step' },
    { from: 'log', side: 't', at: 0.2, to: 'console', toSide: 'b', toAt: '=', label: 'gives the findings to', colour: 'plain' },
    { from: 'issue', side: 'b', at: 0.2, to: 'verify', toSide: 't', toAt: '=', label: 'are traced by', colour: 'pink' },
    { from: 'verify', side: 'r', at: 0.4, to: 'review', toSide: 'l', toAt: '=', label: 'asks', colour: 'pink' },
    { from: 'verify', side: 'r', at: 0.82, to: 'fix', toSide: 'l', toAt: 0.3, label: 'briefs', colour: 'pink' },
    { from: 'review', side: 'b', at: 0.2, to: 'fix', toSide: 't', toAt: '=', label: 'sends the answer to', colour: 'step' },
    { from: 'night', side: 'r', at: 0.5, to: 'fix', toSide: 'r', toAt: 0.2, via: 3182, colour: 'plain' },
    { from: 'night', side: 't', to: 'session', toSide: 't', via: 276, label: 'resumes the parked ones', colour: 'plain' },
    { from: 'fix', side: 'b', to: 'pr', toSide: 'b', via: 2176, label: 'opens a', colour: 'claude', dash: true },
  ],
  asOf: '31 Dec 2026',
  foot: 'Console: a real frame, 31 Dec 2026, 11:38, shortened. Findings: 27 Sep to 20 Dec 2026, the maintainer’s to 21 Dec, issues to 31 Dec. Other samples: real, shortened.',
}
