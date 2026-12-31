# Track correction in the viewer

Status: **built** (T1–T5, U1, U2; approved 2026-12-25). Replaces P3 of [`CORRECTION_DIRECT_PLAN.md`](CORRECTION_DIRECT_PLAN.md);
removing the old panel stays its P6.
Depends on, all merged: `track.swap` and the `touch` flag (#3384), the edit log, Edit mode and *Update measures* (#3382 to
#3423), `applied_track_edits` (#3424, #3459), and the flags' "this one is fine" for T4 (#3450).
Behaviour and keys: [`track-direct/mock.html`](track-direct/mock.html). Its layout (tools on the image, a side panel) is replaced by U2.

## Goal

Fix a broken track on the image, in the same Edit mode, undo and *Update measures* as the drawing tools. Many broken
tracks start as a wrong outline, and today outline and track are corrected in two places with a queue each.

## Decisions

Approved by the maintainer on 2026-12-25.

1. **Link** is the main action: "this track goes on with that cell".
2. Touching cells: splitting the outline is offered, not required, before the track is fixed.
3. Outlines and tracks share one log and one undo order.
4. Tracking again after an outline fix without losing hand edits is a plan of its own.
5. Nothing is linked automatically.

## What the user does

Edit mode gets a second strip, **Tracks**. Its keys work only while it is the active strip.

| Action | What happens |
|---|---|
| Select (`V`) | Click a cell: its track is selected and stays selected while stepping through time. The plane follows the cell |
| Link (`L`, then click a cell at frame t) | The selected track goes on with that cell and the rest of that cell's track. What the selected track had from t on becomes its own track |
| Give the end back | Offered after a Link that cut off an end, when the clicked track had cells before t (otherwise nothing of it is left to take the end). The two then have traded cells from t on |
| Break (`B`) | The selected track ends before this frame; the rest becomes its own track |
| Start a track / Add to track | Offered after a click on a cell in no track; Add when a track was selected before it. The cell joins that track also before its first cell, and the track keeps its id and mother. Refused where the track has a cell in this frame |
| Draw (`D`) | As in the Cells strip. With a track selected that has no cell in this frame, the new cell joins it |
| Take out cell / Remove track | The cells stay, without a track |

Selected track: past solid, future dashed, white with a dark edge; others thin and dimmed. While linking, the new connection shows before the
click. Previous / Next steps through the flags (T4). The mock's lane per track is not built: the timeline stays as the
overview, without edits (T5).

**Nothing is linked automatically.** After an outline edit the app may propose a link; the user confirms. This
replaces Decision 7 and the "auto-infer" rules in P3 of `CORRECTION_DIRECT_PLAN.md`: linking
a new cell to the nearest track is a guess, and "two ids merged, link the tracks" fails whenever the two tracks share
another frame.

## Which break gets which repair

Flags and rules: `TRACK_CUT_TOUCH_PLAN.md`; 7b: `docs/TRACKING.md` → *One cell tracked twice*.

| Case | Flag | Cause | Outline fix | Track fix |
|---|---|---|---|---|
| 1 Missed for a few frames | `gap`, built | missing mask | draw the cell, optional | L from A onto B's first cell |
| 2 Two cells touch, keep sides | `touch`, #3384 | two cells in one mask | split per shared frame, optional | L from A onto C's first cell |
| 3 They touch and change places | `touch`, looks the same as 2 | same | same | L from A onto K at t, then L from K onto C at t. Same result as swap + join on 239 real flags |
| 4 Track jumps to another cell | `jump`, built | wrong link | none | B at the jump |
| 5 Cell cut in two for a frame | none; rule tested | one cell in two masks | merge into A's piece | L from A onto B one frame later |
| 6 Same cut, A moves on to something else | none; needs measuring | same | merge into A's piece | as 5; A's wrong end becomes its own track |
| 7 Two cells trade tracks | none; needs measuring | wrong link | none | L, then give the end back |
| 7b One cell in pieces for longer, tracked twice | `duplicate`, built | one cell in two masks | merge per frame, optional; click the kept track's piece first, as the merged cell stays in its track | *Remove track* on the shorter one. If it goes on after the other ends: B there, L from the other onto the rest, then *Remove track* on the piece left over |
| 8 Leaves the view | stay quiet | real end | none | none |
| 9 One ends as another appears | must not be joined; looks like 5 | real | none | none |
| 10 Division | stay quiet | real | none | keep mother and daughter links |

In 5 and 6 the merge must keep A's piece, in 7b the kept track's. Today it keeps the first cell clicked, so a merge started from a flag sets
`into` itself.

## How an edit is stored

One log with the outline edits, `corrections/edits_{vn}.jsonl`, and one undo order.

- **A track line** holds the track ops (`TRACK_OP_KINDS`, one Link = up to two splits and a join) and the cells they
  changed (label, track before, track after). One line is one undo step. The viewer and *Update measures* both replay
  the ops over the table; the stored cells only check it: a replay that gives others stops with a reason.
- **What was meant, by cell.** The line also names the action with cell labels: Link = from label, to label; Break =
  the first label cut off. Tracking again gives new track ids but keeps the mask and its labels, so this is the part a
  later plan (Decision 4) could replay. It does not survive a new segmentation.
- **Reader first.** Before T1b an unknown kind was skipped silently, and `label_edit_journal` / `label_update_qc`
  assumed pixels. Both know the track lines now.
- **Stamp of the tracks.** The log knows its mask, not its tracks. Each track line carries a hash of the table's
  labels and `track_id`s it was made on, checked on read and in the update. A run id would not do: deleting a track
  set renumbers the others without a run. Waiting edits of other tracks are not applied; the panel offers to remove
  them. That is a log line that retires the track part of the lines it names and keeps their outlines: the older-mask
  way sets the whole log aside, which would lose outlines that are still right. Retiring drops lines it leaves empty
  and clears what could be redone. The update stops while a stale track part is in force: skipping it would let
  `applied` retire it as if it had been done.
- **Which tracks the viewer saw.** A finished run or a deleted track set gives other tracks the same ids without moving
  the log's number. So a request that names a track also sends the stamp it was shown, and gets a 409 when it is old.
  The stamp to send is that of the tracks **drawn**. The state's own can be newer, as every answer brings one: when the
  two differ the viewer loads the tracks again and clears the selection first (T2).
- **Cells that vanished.** An outline line names the cells it removed whole. Erase, and Draw, Paint or Fill without
  *Keep neighbours intact*, can do that too, so their lines say so as well. Without it such a cell keeps its
  place in its track, and redrawing it into that track is refused.
- **Draw into a track** is one line with both parts, so one undo takes back both.
- **Applied edits count too.** A tracking run asks before it replaces applied hand edits (`applied_track_edits`,
  #3424). It counts the track correction journal (`load_corrections`) by run id, so the update writes its track
  ops there with its own task id, one entry per edit: one Link can be three ops, and the count is of edits. An update
  keeps the tracks and must not clear that count (`run_on_tracks`).
- **Lost mothers.** Linking onto a daughter takes its mother away (`track.join` keeps the first track's lineage), and
  an end cut off a daughter becomes a root. `track_link_mothers` names both for the link about to be made, so the
  strip can say so before the click is saved.
- **Overlap with daughters.** Linking a mother onto another cell at or after her division leaves her alive beside her
  own daughters. The engine allows it; the strip says so before the click is saved (`track_link_daughters`).
  Draw into a mother past her division, and adding a cell to her there, say the same (`track_add_family`); so does a
  cell put before a daughter's first one while her mother still has cells. When the
  answer isn't on screen at the first press, that press saves nothing, says it and has to be repeated.
- **Refusals.** Tracking tasks, `tracking.correct` and deleting a track set don't start while edits wait, nor does
  measuring again while a track edit waits, as it drops the tracks. No exception for a table that no longer matches
  the mask: a track edit is only accepted when no mismatch is found, and a mask written since leaves the log behind. No track
  edit starts while one of them runs.

## Update measures

1. Outline edits, measuring and carrying over the other columns, as today.
2. The tracks, replayed over the **track frame**: one row per cell (label, frame, track, lineage, source) of the table
   before the edits. The whole log runs over it in the order it was made. A cell that an outline edit makes gets a row
   without a track; one that it removes is taken out of its track, then its row goes. The result is written to the new
   table by label.
3. Track measures from that table, in the working folder, with the settings of the newest run
   that had this step, composites included; with none on record the user is asked, as for cell measures. When the replay left
   any track with other cells than before, whichever kind of edit did it, the columns derived from tracks (HMM states
   and the like) are dropped with their records, as `tracking.correct` does. Otherwise they are carried over as today,
   also when a redrawn cell has a new centre.
4. The swap takes the per-track file `{vn}__tracks` too, with the four promises of D6 (`CORRECTION_DIRECT_PLAN.md`).

Track ops can't simply run on the finished new table: link a track, then merge away the cells it was split at, and the
split has an empty side and fails. The viewer replays the same frame, so what it shows is what is written.

With track edits only, step 1 is skipped: the mask is neither copied nor measured again, and no measure settings are
needed.

- **Ownership.** The mask then gets no mark naming this log, and after an update the log is matched by that mark alone.
  So the `applied` line records the mask's fingerprint and checksum, and `label_edits_match` accepts those of the latest
  `applied` line.
- **Its own task**, `tracking.update_tracks`, which the same button starts when only track edits wait. Run under
  `segment.update_measures`, every reader of the run log would take the mask as rewritten and measured: the next update
  would keep stale rows, the user's "I've checked this" tick would go, and tracks and branching would show as out of
  date. It declares that it writes tracks and nothing else.
- **Table and mask belong together.** The carry step checks that today, and this path skips it. So it is checked before
  the first track line on a table is accepted, and again in the update. Otherwise, after a new segmentation that was not
  measured, a clicked label names another cell of the old table and the link goes to the wrong cells.

Outline and track edits are always applied together, because `applied` retires everything up to one number.

## Flags while edits wait

- Track edits are applied to the scan, so a fixed break leaves the list at once.
- A cell drawn a moment ago has no centre in the table. The scan takes it from the pixels of its line: one missing
  position would make the whole list of flags fail.
- A redrawn cell's size is counted from its pixels too; the table's `area` is that count. A split ends the touch but
  not the break in the track. So the touches come from the table as stored, and each stays while a track that went in
  (A or K) still ends before one that came out (C, or K after the split) starts, whichever cells were linked in between.
  So case 3 keeps a flag after the first of its two links. Two cells only:
  in a cluster of three the second break can lose its flag once the first is joined, and `unfinished` leaves it out.
  Joining before splitting avoids that. It is marked `outlineFixed` once every shared frame is put right.
- Limit: after *Update measures* neither that flag nor `new` can be found again, and a break outside the limits of a gap
  (*gap frames*, *gap steps*) is then named by nothing. So the viewer says how many are left (`unfinished`) before it
  starts the update, counted with the default limits, not those set under the timeline's *Flagging*.
- "This one is fine" is stored by the cells of a flag (frame, label, position in µm), not by track ids, since ids change
  with every edit (`fine_flags.jl`, #3450). So the scan takes the position from the pixels for
  every cell whose outline a waiting edit changed, as *Update measures* will, and from the table for the rest: a
  flag dismissed on a cell just redrawn would otherwise return after the update.

A drawn or split-off cell that is in no track gets a flag of its own (kind `new`). Its op names the cell and no track.

Built: the scan (`GET /api/tracking/issues?pending=1`, `app/src/tracking/waiting_scan.jl`), the viewer's list and the question
before the update (`useVwTrackFlags.ts`, `useVwMeasureUpdate.ts`).

## Slices

| | Slice | Done when |
|---|---|---|
| T1a (built) | Link as existing ops, and what ops changed per cell (pure functions beside `track_correction.jl`) | Link twice equals swap + join, also when a cell divides after t or the linked track is itself a daughter |
| T1b (built) | Track lines in the log: reader, track frame, vanished cells, undo, track stamp, refusals | Replaying a log gives the tracks the viewer showed; undoing everything gives the original; outline and track edits in any order replay without an error; tracks that changed meanwhile get no edit made on the old ones; retiring, undo and redo in any order |
| T2 (built) | Tracks strip: Select, Link, Break, take out, remove, Draw into a track. The stored tracks (`/api/viewer/overlays`) come with their stamp, and the changes (`/api/labels/edits/tracks`, which has it) are laid on them only when both are the same. While edits wait the timeline says so and that it shows the tracks before them (`useWaitingEdits`) | Browser tests of each action; tracks replaced while the old ones are drawn: the next click changes none and the new ones appear; matches the mock; cases 1–7 can each be repaired by hand |
| T3 (built) | *Update measures* for tracks. A table of another mask that got past the first check: the refusal offers to remove the track edits, outlines stay. That needs retiring track parts that still fit, and a field in the state to offer it by (else *Measure labels* and *Update measures* each send the user to the other). Journal entry per edit: the action with its `ops` nested; `docs/TRACKING.md` and the Methods text follow: `_mr_entries` reads the track journal for both tasks, and an update with both kinds of edits gets a second sentence | Kill tests of the swap with the per-track file; result equals `tracking.correct_measures` for the same ops; a track-only update leaves the mask untouched and runs as its own task and is not taken for a measurement; a table of another mask stops it, the track edits can then be removed, *Measure labels* runs, and the outlines still wait; Methods names both kinds of edits; the `applied` line names its run and the mask, and `applied_track_edits` counts it |
| T4 (built) | The scan with the waiting edits, a flag for a new cell without a track; Previous / Next through the flags, each opening the right tool on the right cell and frame; "this one is fine" in the viewer | A flag that was fixed or dismissed does not return; the scan works with a cell just drawn into a track; the update says how many flags it would lose, and starts at once when there are none |
| T5 (built) | In the strip, what the timeline's two Adds do: start a track from a cell without one, and attach such a cell to the selected track, also before the track's first cell. Link refuses that, and linking a new track onto the old one instead would cost a daughter her mother: the track keeps its lineage. Then delete the timeline's edit queue; the timeline stays as an overview. Draw into a mother past her division says that she stays beside her daughters | Every track action the timeline had works in the viewer |

Where the timeline's edits went (T5): Join → Link; Split → Break; Swap → Link, then *Give the end back* or a second
Link; Remove → Remove track, one track at a time; its two Adds → *Start a track*, *Add to track*; Undo and Clear → Undo;
Apply → *Update measures*. Joining two tracks that alternate takes a Link at each change. One swap has no equal: when the
second track is a daughter and starts at that very frame, Link takes her whole and her mother loses her. Linking from
the next frame on keeps the mother, with that one frame still swapped. The tasks `tracking.correct` and
`tracking.correct_measures` stay: a form, a chain or the REPL can still start them.

T2 is released together with T3: edits that can't reach the measures are a dead end.

### After first use (maintainer, 2026-12-29)

Named by the maintainer: the selected track was a fine line, slow to appear, and the action buttons wrapped. A review of every
control followed. The model stays: one mode, one undo, saved at once, results updated on request.

| Slice | What | Done when |
|---|---|---|
| U1 (built) | A selected track that stands out, outlines instead of filled cells, *Loading…* and kept clicks, clicks ahead of the whole-mask read, *Correct* opening on the timeline's track | A click on the frame shown while loading counts once it is over (not with a brush); nothing says *Saving* without an edit |
| U2 (built) | One row under the Edit bar with what can be done to the selected cell or track (below) | The actions stay on one row down to a 900 px window |

U2 in detail:

- **The row** holds the strip's tools and actions, which leave the image and the side panel; the flags' count and Previous / Next sit at its end.
  An offer (*Give track … to track …*, *Start a track*, *Add to track …*, *Split outline*) takes the place of the actions that do nothing
  while it stands; one that still works (*Take out cell*, *Remove track*) stays beside it.
- **Split outline** is offered at a touch flag, on the cells the server names as still round two (`joint`), also after the first of two links and once some frames are split.
- **Tools** behave as before: Cells tools stay on, Link and Draw cell go back to Select once done. A Link left on would take the click that picks the next track.
- **Keys** stay: `B` is Break in Tracks and Paint in Cells, as in the mock the maintainer agreed to. ROIs are not shown in Edit, so their `F` does not clash.
- **Channels** stay in the side panel during Edit; the other sections do not.
- **Undo** says what it undid. *Fine* is not in the log (it would be a waiting edit), so Ctrl+Z takes it back only while *Flag again* is offered
  and no edit is still saving; the button follows the key, also when the log is empty. After a step, Undo is the log's again. A press while the *Fine* is being saved does nothing. Redo never repeats a *Fine*.
- **Flag texts** are the viewer's own, by kind; the timeline keeps the server's.

## Non-goals

- Tracking again locally, or hand edits that survive a re-track (Decision 4): its own plan.
- Flags for 6 and 7: how often they occur naturally has to be measured first. In planted cuts btrack carried the old
  track on to another object in 346 of 667 breaks (`docs/validation/runs/2026-12-24-cut-and-touching-cells.md`).
- Automatic repair of cut cells: the tested rule restores 17%.
