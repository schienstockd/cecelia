# Board undo, clearing a plot selection, next step from a drag

Status: in progress · branch `feat/ui-interactions` (approved 2026-12-28)

## Goal

Three interaction gaps found while auditing ProteomeFlow (`docs/ai-assist/EXTERNAL_AUDITS.md`):

1. Shrinking or rearranging an Analysis board can be undone.
2. A selection made on a plot can be cleared, and built dot by dot, wherever those plots are: the pages on
   `SummaryCanvas` (Segment, Behaviour, Spatial, Phenotype, custom pages, Workbench) and the Analysis
   board. Gate, Track and the cluster pages have no plot that selects dots this way.
3. In a chain, dragging from a step into empty space adds the next step, already connected.

Frontend only. No route, stored format or result changes.

## What exists

| Piece | Where |
|---|---|
| Snapshot undo stack | `utils/undoStack.ts`, used by the chain whiteboard (`ChainModule.vue`) |
| Board layout | `stores/analysisLayout.ts`: `applyTemplate` keeps contents by index and drops the rest; the store autosaves |
| Selection bag | `stores/linkedSelection.ts`; `main.ts` drops the viewer's highlights when the bag clears |
| Clear button, Esc, clear on leave | `BehaviourModule.vue` only |
| Dot click, lasso, rectangle | `PlotChart.vue` emits, `SummaryPanel.vue` writes the bag and the viewer highlight |
| Which output a param accepts | `utils/taskOutput.ts` (`taskHandsOn`, `consumerField`, `consumerAccepts`) |
| Searchable grouped list | `components/SearchSelect.vue` |
| "Does this field take text?" (sliders don't) | `takesText` in `utils/viewer/labelEdit.ts` |
| Undo keys, matched by hand today | `ChainModule.vue`, `PopulationManager.vue`, `editCommand` in `labelEdit.ts` |
| Which image the viewer outlines | `outlineSource` in `stores/linkedSelection.ts`; `SummaryPanel.vue` has its own version |
| Tasks grouped by page | `paletteCategories` in `ChainModule.vue` |

## Decisions

1. **Board undo covers the arrangement, not plot settings.** A step holds the grid (cols, rows, slot
   areas, tracks), the active slot, and *references* to the slot contents. Undoing a shrink brings the
   plots back with whatever was changed in them since. Settings inside a plot are not undone. Because a
   removed plot lives on in the history, a population rename is applied to the contents held there too
   (`LayoutCanvas`'s rename remaps walk the current contents only), or the plot would come back asking
   for a name that no longer exists. It has the same limit as plots on the board: a rename made while
   another board tab, or a plot of another population type, is active is not applied.
2. **The store records, not the callers.** `applyTemplate`, `setContent` and `swap` push the step
   themselves, so preset, custom plate, slider, add, remove, duplicate and drag are all covered. A call
   that changes nothing records nothing.
3. **One slider drag is one step, and it resizes from the contents at the start of the drag.** Sliding
   3 → 1 → 3 in one drag ends where it began, instead of leaving empty slots. The step is recorded on
   release and only if the arrangement changed, so that drag adds none and keeps the redo history.
4. **History is per board and per session.** It is dropped when the board closes, the project changes,
   or the boards reload from disk (another window or Claude wrote them): the old references would bring
   back stale contents. *Send to board* clears it once the new board is filled.
5. **Undo and redo are buttons in the board's Layout row, plus Ctrl/⌘+Z and Ctrl/⌘+Shift+Z / Ctrl+Y.**
   One key matcher serves the board, the chain editor, the population manager and the viewer's Edit mode.
   Only a field that takes text blocks it: a slider or a dropdown keeps focus after a change, and Ctrl+Z
   must still work then. `takesText` counts a dropdown as text (right for single-letter keys, wrong for
   Ctrl/⌘ combinations), so the matcher makes that one exception. `isTypingTarget` stays as it is:
   other callers need arrow keys on a slider ignored.
6. **Clearing is one component**, holding the button, Esc and clear on leave. It sits in
   `SummaryCanvas` and `TabbedCanvas`, and `BehaviourModule` loses its copy. Not in `LayoutCanvas`:
   that is remounted per board tab, walked tab by tab by the export, and mounted by the headless board
   render, and each of those would clear the user's selection.
7. **Leaving a page clears only what the user picked on a plot there.** `mark_tracks`, `mark_cells`,
   `select_on_plot` and the track timeline's *Show* fill the same bag, so "is it empty" is the wrong
   test: the bag's writer decides. The button and Esc clear whatever is selected
   on the pages in Goal 2. This narrows `LINKED_BRUSHING_PLAN.md` Decision 8, which gets a line saying so.
   The viewer highlights follow the selection they belong to: clearing it drops the outline of its own
   kind (tracks or cells) only, and Claude's outline only when the selection was Claude's. When a selection of the other kind replaces
   it, a plot pick's outline goes and one from Claude or a *Show* stays, to be cleared in the viewer. Adding a dot
   to a selection Claude made turns it into the user's own, so leaving the page clears all of it. The
   chain's live *Segmentation QC* overlay hosts a `SummaryCanvas` too: closing it counts as leaving.
8. **Clicking dots.** A click selects that dot; a click on the only selected dot clears; Shift, Ctrl or
   ⌘ + click adds or removes one. A dot is `(image, segmentation, population, id)`, never the bare id.
   A lasso or rectangle around no dots clears; a drag under 4 px does nothing.
9. **The next-step list ranks, it does not restrict.** Steps with an input that accepts this step's
   output come first, under "Uses <output>"; every other step follows by page. Edges also carry order
   alone (a step that reads a population names no upstream output), so a strict filter would hide valid
   chains. A step with no declared output shows only the page groups.
10. **The list is `SearchSelect`, opened at the drop point.** Escape or a click elsewhere adds nothing.
    Picking adds the node, the edge and the prefilled input as one undo step. Only a drag from an
    output dot onto the empty canvas opens it; from the start dot it lists the page groups.

## Build

Independent, all in one PR.

- **A. Board undo**: `stores/analysisLayout.ts`, `LayoutCanvas.vue`, `useSendToBoard.ts`, one
  undo-key matcher used by all four callers.
- **B. Selection**: new `components/canvas/LinkedSelectionClear.vue`; a pure `utils/brushSelection.ts`
  (toggle a dot; the outlined image goes through `outlineSource`); `PlotChart.vue`, `SummaryPanel.vue`,
  `SummaryCanvas.vue`, `TabbedCanvas.vue`, `BehaviourModule.vue`.
- **C. Next step**: `ChainModule.vue`; a walk over a task's accepting params in `utils/taskOutput.ts`,
  shared with `propagateValueName`; a pure function for the groups that takes over
  `paletteCategories`' grouping; `SearchSelect.vue` opened by its host.
  In the same code: a step dropped from the palette lands away from the pointer, because
  `onCanvasDrop` subtracts the canvas offset that `screenToFlowCoordinate` already subtracts.

Both new gestures go into the existing gesture lines (`PlotChart.vue`, the chain canvas's hints).

## Checks

- Store tests: shrink then undo restores the same plots with later settings kept; one drag is one step;
  3 → 1 → 3 loses nothing and adds no step; reload clears history; shrink, rename a population, undo:
  the plot returns with the new name.
- Browser tests, each watched failing first: the clear button and Esc on a `SummaryCanvas` page; a
  board tab switch keeps the selection; leaving a page keeps a Claude mark, also when the user
  lassoed after it; an empty lasso clears; Shift-click adds and removes; Ctrl+Z with
  a slider and with a dropdown focused.
- Browser test on the real Vue Flow: a drag from an output dot to empty canvas opens the list, a pick
  gives one node, one edge and the prefilled input, and one undo removes all three; a palette drop lands
  under the pointer.
- In the app on an isolated instance: each of the three once.

## Not in this plan

Hovering a dot to light it in every plot: dimming redraws each summary chart, so a hover would redraw
them all. It needs a highlight that does not redraw first.
