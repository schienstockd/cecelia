# Find leads: list what could not be tested

**Status:** proposed (2026-12-26), nothing built. Waits for the Find leads turns and for the test that decides
whether Find leads works. Source brief:
[`../archive/FIND_LEADS_GAPS_PROMPT.md`](../archive/FIND_LEADS_GAPS_PROMPT.md), cut down (see *What was cut*).

Find leads has its own plan, `FIND_LEADS_PLAN.md` (PR #3428), engine (PR #3451) and turns (branch
`feat/find-leads-turns`). This is a small follow-up and changes nothing in those three.

Depends on: branch `feat/find-leads-turns` (worktree `cecelia-find-leads-turns`)

## Goal

Find leads lets Claude ask for comparisons through one tool, `compare`. An idea `compare` cannot express, such as a
time lag or a pair of tracks, is lost without a trace. Keep those ideas, for two readers:

| Reader | What they need | Where |
|---|---|---|
| The analyst | what their data could not answer: a missing measure, too few replicates | "Couldn't test", collapsed, in the entry |
| The maintainer | what Cecelia cannot do yet: a missing kind of comparison or check | the run's ledger |

## What the code does today (read 2026-12-26, turns branch uncommitted)

- A refused `compare` is already a ledger row with what was asked and why. It is not counted and not shown.
- A check that could not run is stored with its comparison, and shows as "Open" on a lead or a maybe.
- A refusal has a free-text reason and no code. The same row covers a malformed request, a comparison that is true
  by definition, too few replicates, and an engine failure.
- So a refusal is often not a gap. The first real run had two, both "population not found" for the same comparison:
  the hypothesis session found the population on 9 of the 16 images, with the engine looking on all of them. Fixed on
  the turns branch. Many checks that could not run are by design, such as matching for size when size is what is
  compared.
- Since that fix, images without the population are skipped, and nothing records which. The comparison is refused only
  if no image has it or fewer than three replicates are left. Otherwise it can run on fewer images unnoticed.
- The second turn's matching can be refused too. An earlier run had three, for a channel only some images have; such
  channels are no longer offered. A refused match already shows as an open question on its lead.
- The second turn has no tools, on purpose. `compare` is closed once the first turn's answer is in.

## Decisions (proposed)

1. **Go ahead, reduced: ask once, after the leads are in.** No `report_gap` tool. When the first turn's answer has
   been accepted, the same session gets one follow-up: what did you want to compare and could not? The leads are
   fixed by then, so the question cannot make Claude give up on `compare` early. It costs one short model turn.
2. **Logging alone is not enough.** It sees only what was asked in the form `compare` accepts.
3. **A gap has a fixed shape:** one question; what is missing, from a closed list (measure, kind of comparison, check,
   data); the kind of comparison, from its own closed list (time lag, pairs of tracks, composition, two measures
   against each other, other); the measure if there is one; and a lag or distance, in its own field with a unit. The
   question goes through the check that rejects amounts in leads, unchanged except that it is given the set's
   population, group and measure names, so "Population 1" passes.
4. **A gap is never a finding.** No amounts in the question, no Claim button, not passed to the claim box, outside the
   cap of five and outside the correction for the number of comparisons.
5. **Refusals get a reason code:** bad request, true by definition, missing measure, too few replicates, kind not
   supported (a measure that holds codes has no mean to compare), engine failure. Missing measure, too few replicates
   and kind not supported count as gaps. An engine failure is a bug.
   Too few replicates and kind not supported always count, with repeats merged. A missing measure is not shown when the
   same run got its answer another way, under the right name or at the right level (`area` on tracks is `area.mean`).
   Refusals from the second turn's matching get the same codes, for the maintainer's list only: the analyst already
   sees them on the lead.
   - **Fewer images without a refusal** is said on the comparison itself, per side ("low mix: on 9 of 16 images"),
     not under "Couldn't test".
6. **Later runs do not read earlier gaps**, so they are not steered. Code removes repeats when showing them.
7. **Grouping is done in code**, by what is missing, kind of comparison and measure. The free text is for reading.
8. **An empty list says so honestly:** "Nothing reported", not "no gaps".

## Phases

One PR, after the deciding test and with or after the button (P3 in `FIND_LEADS_PLAN.md`):

- reason codes on refusals;
- the engine records which images it skipped for each population, for lack of the population or of its segmentation;
- the follow-up question and its reply check;
- "Couldn't test" in the entry, collapsed; the rest in the ledger only;
- a small script that reads the ledgers of a project and prints the gaps grouped (Decision 7), for the maintainer.

A follow-up that fails or times out still writes the leads. Stop keeps its meaning: the ledger stays, no leads are
written.

If the deciding test fails, this is dropped with Find leads.

**The deciding test is not changed.** It already records refusals and checks that could not run. The follow-up
question stays out of it.

## Is the follow-up question worth its turn

Yes, on a first look at the eight trial sessions' own logs. The bar was three sessions trying a kind of comparison
that `FIND_LEADS_PLAN.md` does not already name (time lags, pairs of tracks, two measures against each other). Only
the last four sessions count towards it, because the first four had seen the maintainer's messages.

- Whether cells speed up together (synchrony): all of the last four.
- The spread or skew between tracks or cells, not the mean: two of the last four (linden, rowan), and some of the first four.
  Spread within a track is already a measure.

This was a keyword search of each session's `comparisons.md`, not a reading of the scripts. Read those before building,
and add the kinds they show to the closed list in Decision 3. The files are on the maintainer's machine, in
`~/Downloads/TMP/find-leads-trials/`.

## What was cut from the brief

- **The `report_gap` tool:** offered during the search, it could replace trying, and it would change what the
  deciding test measures.
- **Reporting from both turns:** the second turn has no tools. A field for "a measure I would match for that is not
  here" can come later.

## Open

- How code tells that a missing measure was answered later. The ledger keeps a refused request as asked and a computed
  one completed, so the two cannot be compared as stored. A channel only some images have (CD8) must not pass for a
  misspelt one they all have (CD4). Settle it on real ledgers; when unsure, show the gap.
- Wording that implies a result ("why do B cells slow down near vessels?") passes a check for amounts. Look at real
  replies before showing them to analysts.
- The earlier gap search (`../archive/GAP_DISCOVERY_PROMPT.md`) was parked because it found bugs, not features. This
  one is a by-product of a run the analyst starts anyway, but the same can happen. Stop if the first runs show it.
