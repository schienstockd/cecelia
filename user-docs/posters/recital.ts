// Poster B: how a change to Cecelia is checked, and what happens to what the reviewers find. For the group
// *How it is built*: about the project's own process, so it has no app screens and no *Check it* strip.
//
// Dated by hand (`asOf`, `foot`), to redo together, at each release (docs/RELEASING.md):
// - FRAME: `pixi run recital-console -- --no-follow --tail 400`, 71 columns wide. Whole lines only: the list of running
//   agents and the session line under each finding are left out (they name sessions).
// - The numbers. Before the commit: the effectiveness log. The issues and the bars: GitHub's issues labelled
//   `agent-found` or `judge-bug`, without `test-gap`, by state and reason closed. The maintainer's part: the
//   judge-review log, each bug counted once, without the fix sessions the nightly run logs for itself.
// - The process: docs/ai-assist/WEEKLY_JUDGE.md for the right half, CLAUDE.md (Git & commits) for the reviewers and the commit hook.

import { HUE } from './drawings.ts'
import { INK, type Poster } from './shell.ts'

const FRAME = `**Cecelia recital console**  {dim ~/.cecelia-effectiveness/events.j}…
167 runs{red  (3 errored)}{dim  · }{amber 48 findings + 57 advisory (16 tagged fixed)}
{blue 84 resolved}

{dim ── by mechanism ───────────────────────────────────────────────────────}
  {cyan fnut}  21 runs{red  (1 errored)}{dim  · }{amber 19 confirmed}{dim  → }{blue 23 fixed}{dim  · }{olive 7 shipped}
        {olive 25 plausible}{dim  → }{blue 12 tagged fixed}
  {purple conv}  21 runs{red  (1 errored)}{dim  · }{olive 3 should reuse}{dim , }{olive 1 wrong home}{dim  → }{blue 6 fixed}
        {olive 14 potential duplicate}
  {green rslt}  8 runs{red  (1 errored)}{dim  · }{dim 13 skipped}{dim  · }{amber 2 reproduced}{dim  → }{blue 15 fixed}
        {olive 3 inferred}{dim  → }{blue 4 tagged fixed}
  {amber plnr}  12 runs{dim  · }{dim 9 skipped}{dim  · }{amber 15 design flaw}{dim , }{amber 8 wrong claim}{dim  → }{blue 33 fixed}
        {dim 15 scope}
  {dim test}{dim  · }{dim invt}{dim  · }{dim mlnt}{dim  · }{dim chlg}{dim  · }{dim licn}{dim  · }{dim 21 runs, nothing flagged}

{dim ── recent findings · → full text ──────────────────────────────────────}
{dim 11:00:06} {cyan fnut} **FIND** {olive plausible}  user-docs/posters/shell.ts:275
      {dim ↳ }\`drawArrows\`, \`bend\`. It now follows \`via\` for top
        and bottom sides only. With a left or right \`via\`, joins
        {dim …}
{dim ── activity ───────────────────────────────────────────────────────────}
{dim 11:00:22} {cyan fnut} **RSLV** {dim dropped_no_action}  {dim fanout-c9efb978}  {dim poster-recital@}…
{dim 11:00:22} {cyan fnut} **RSLV** {dim dropped_no_action}  {dim fanout-8504df07}  {dim poster-recital@}…
{dim 11:00:22} {cyan fnut} **RSLV** {blue fixed_pre_commit}  {dim fanout-a04bcc8e}  {dim poster-recital@0}…
{dim 11:00:22} {cyan fnut} **RSLV** {blue fixed_pre_commit}  {dim fanout-4b5f599c}  {dim poster-recital@0}…`

export const RECITAL: Poster = {
  id: 'recital',
  group: 'built',
  area: 'How every change is reviewed',
  title: 'How is a change to Cecelia *checked*?',
  sub: 'Reviewers write to one log. What is filed becomes an issue, and the nights fix those.\nRead an arrow as a sentence: “Recital logs findings in the log.”',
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
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'log', colour: 'plain', title: 'The log',
          text: 'Every review, finding and answer, from all sessions. Live: **pixi run recital-console**',
          term: FRAME,
          numbers: [
            { label: 'Before the commit', value: '1,586', of: 'of 1,815', text: 'findings that needed an\nanswer were fixed: 87%' },
            { label: 'Filed as an issue', value: '225', of: 'of 385', text: 'are closed as fixed by\nnow: 58%' },
            { label: 'The maintainer’s part', value: '96', of: 'decided', text: 'bugs in judge review, and\n140 sent to a fix session' },
          ] }] },
        { widths: [760, 440], fit: true, gap: 32, blocks: [
          { kind: 'card', name: 'follow', aside: true, title: 'Follow one finding', list: [
            ['25 Dec', '**Claude** files #3430: Cluster tracks leaves out speed when the first image has no tracks.'],
            ['26 Dec', '**Verify:** real. It reports success, and the Methods text still names speed.'],
            ['27 Dec', '**Nightly fix:** it reads every image’s tracks now. Recital finds more in the fix, settled before the PR.'],
            ['27 Dec', '**Filed:** a similar older bug, as #3480.'],
            ['28 Dec', '**Maintainer:** merges PR #3481. The issue closes.'],
          ] },
          { kind: 'card', name: 'charts', kicker: 'Show', colour: 'yellow', title: 'Public charts', text: 'The 385 issues:',
            bars: [
              { label: 'fixed', n: 225, colour: INK.blue },
              { label: 'open', n: 91, colour: INK.wrong },
              { label: 'no fix', n: 69, colour: HUE.line },
            ],
            lines: ['Redrawn weekly. The **README** links to them.'] },
        ] },
      ] },
      { kind: 'group', name: 'judging', gap: 60, rows: [
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'issue', kicker: 'The one list', colour: 'plain', title: 'GitHub issues',
          text: 'Only a **wrong result** that ordinary use gives, or something a real run **hit**, in 60 words. Merging the fix closes it. Seen again, it reopens.',
          term: '{red wrong-result} #3430\n{amber hit} #3402' }] },
        { widths: [1], fit: true, blocks: [{ kind: 'card', name: 'verify', kicker: 'Trace it, once', colour: 'pink', title: 'Verify',
          text: 'Before a fix is tried, a read-only agent traces the issue: **fix** it, ask the maintainer to **decide**, or close it with the reason.' }] },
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
    { from: 'recital', side: 'r', at: 0.3, to: 'log', toSide: 'l', toAt: '=', label: 'logs|findings|in', colour: 'pink' },
    { from: 'recital', side: 'b', at: 0.2, to: 'hook', toSide: 't', toAt: '=', label: 'hands its findings to', colour: 'pink' },
    { from: 'hook', side: 'r', at: 0.2, to: 'log', toSide: 'l', toAt: '=', label: 'logs|answers|in', colour: 'plain' },
    { from: 'hook', side: 'b', at: 0.2, to: 'pr', toSide: 't', toAt: '=', label: 'lets the commit into', colour: 'plain' },
    { from: 'log', side: 'r', at: 0.3, to: 'issue', toSide: 'l', toAt: '=', label: 'sends|errors|hit to', colour: 'pink' },
    { from: 'log', side: 'b', at: 0.8, to: 'charts', toSide: 't', toAt: '=', label: 'is drawn in', colour: 'plain' },
    { from: 'issue', side: 'b', at: 0.2, to: 'verify', toSide: 't', toAt: '=', label: 'are traced by', colour: 'pink' },
    { from: 'verify', side: 'r', at: 0.12, to: 'review', toSide: 'l', toAt: 0.78, label: 'asks', colour: 'pink' },
    { from: 'verify', side: 'r', at: 0.82, to: 'fix', toSide: 'l', toAt: 0.3, label: 'briefs', colour: 'pink' },
    { from: 'review', side: 'b', at: 0.2, to: 'fix', toSide: 't', toAt: '=', label: 'sends the answer to', colour: 'step' },
    { from: 'night', side: 'r', at: 0.5, to: 'fix', toSide: 'r', toAt: 0.2, via: 3182, colour: 'plain' },
    { from: 'night', side: 't', to: 'session', toSide: 't', via: 276, label: 'resumes the parked ones', colour: 'plain' },
    { from: 'fix', side: 'b', to: 'pr', toSide: 'b', via: 2176, label: 'opens a', colour: 'claude', dash: true },
  ],
  asOf: '29 Dec 2026',
  foot: 'Log: a real frame, 23 Dec 2026, 11:02, shortened, without the names of sessions. Findings: 27 Sep to 20 Dec 2026, the maintainer’s to 21 Dec, issues to 29 Dec. Other samples: real, shortened.',
}
