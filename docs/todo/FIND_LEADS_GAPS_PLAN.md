# Find leads: list what could not be tested

**Status:** built (2026-12-28). Open: whether the gaps of real runs say anything new (below). Source brief:
[`../archive/FIND_LEADS_GAPS_PROMPT.md`](../archive/FIND_LEADS_GAPS_PROMPT.md), cut down (see *What was cut*).

Find leads has its own plan, [`FIND_LEADS_PLAN.md`](FIND_LEADS_PLAN.md). Code: `api/src/leads/gaps.jl`, the refusal codes
in `app/src/leads.jl`, `scripts/leads_gaps.py`.

## Goal

Find leads lets Claude ask for comparisons through one tool, `compare`. An idea `compare` cannot express, such as a
time lag or a pair of tracks, is lost without a trace. Keep those ideas, for two readers:

| Reader | What they need | Where |
|---|---|---|
| The analyst | what their data could not answer: a missing measure, too few replicates | "Couldn't test", collapsed, in the entry |
| The maintainer | what Cecelia cannot do yet: a missing kind of comparison or check | the run's ledger |

## What the code did before (read 2026-12-26)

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

## Decisions

1. **Go ahead, reduced: ask once, after the leads are in.** No `report_gap` tool. When the first turn's answer has
   been accepted, the same session gets one follow-up: what did you want to compare and could not? The leads are
   fixed by then, so the question cannot make Claude give up on `compare` early. It costs one short model turn.
2. **Logging alone is not enough.** It sees only what was asked in the form `compare` accepts.
3. **A gap has a fixed shape:** one question; what is missing, from a closed list (measure, kind of comparison, check,
   data); the kind of comparison, from its own closed list (below); the measure if there is one; and a lag or distance,
   in its own field with a unit. It has to end in "?" and may not ask why, which takes the answer for granted. The
   question goes through the check that rejects amounts in leads, unchanged except that it is given the set's
   population, group and measure names, so "Population 1" passes.
4. **A gap is never a finding.** No amounts in the question, no Claim button, not passed to the claim box, outside the
   cap of five and outside the correction for the number of comparisons.
5. **Refusals get a reason code:** bad request, true by definition, missing measure, too few replicates, measure at
   another level only, kind not supported (a measure that holds codes has no mean to compare), engine failure. The
   analyst sees two of them, missing measure and too few replicates:
   - *Too few replicates* means too few hold the cells. Where enough hold them and too few have the measure, the code is
     *missing measure* and the text says so: more mice would not help.
   - *Measure at another level only* (depth per cell, asked per track) is a limit of `compare`, so the maintainer's.
   An engine failure is a bug. Repeats are merged. A missing measure or level is dropped when the same run got its answer
   another way, under the right name or at the right level (`area` on tracks is `area.mean`).
   Refusals from the second turn's matching get the same codes, for the maintainer's list only: the analyst already
   sees them on the lead.
   - **Fewer images without a refusal** is said on the comparison itself, per side ("low mix: on 9 of 16 images"),
     not under "Couldn't test".
6. **Later runs do not read earlier gaps**, so they are not steered. Code removes repeats when showing them.
7. **Grouping is done in code**, by what is missing, kind of comparison and measure. The free text is for reading.
8. **An empty list says so honestly:** "No missing data reported", not "no gaps". The gaps that only the maintainer sees
   are not mentioned.

The kinds of comparison, from the trial sessions' logs (below): time lag, before and after an event, pairs of tracks, one
place at different times, synchrony, spread, two measures against each other, composition, against a fixed value or
chance, other.

## As built

- `LeadRefused` has a code (`LeadRefusal`), written to the ledger's `refused` row; a crash is `engine`.
- A comparison records, per side, how many images were looked at and which have no cell of the population: not drawn,
  drawn and empty, or without its segmentation.
- Claude's own answer "the measure is missing" is asked again when it names a measure the set
  has: a kind of comparison, a check, or too few images with it. If it insists, it goes to the maintainer.
- The question resumes the first turn's session (`follow_up`), as a stage of its own (`asking`) after the second turn.
- Every gap is a `gap` row in the run's ledger. `leads_gap_shown` decides which the analyst sees: a missing measure or
  missing data from the first turn. `pixi run leads-gaps` prints all of them over every project, grouped,
  and names the runs that were never asked (from before this, stopped or failed): no gap there means nothing.
- A missing measure counts as answered when the run compared the same cells on the measure of the same name at another
  level (`area`, `area.mean`; `live.cell.speed`, `live.track.speed`). Names that only look alike never match, so CD8 is not
  taken for CD4; a misspelling stays listed.

A question that fails or times out still writes the leads, and the entry says so. Stop keeps its meaning: the ledger
stays, no leads are written.

## Is the follow-up question worth its turn

Yes, on a first look at the eight trial sessions' own logs. The bar was three sessions trying a kind of comparison
that `FIND_LEADS_PLAN.md` does not already name (time lags, pairs of tracks, two measures against each other). Only
the last four sessions count towards it, because the first four had seen the maintainer's messages.

- Whether cells speed up together (synchrony): all of the last four.
- The spread or skew between tracks or cells, not the mean: two of the last four (linden, rowan), and some of the first four.
  Spread within a track is already a measure.

This comes from the four sessions' `comparisons.md` and the outlines of their scripts, not every line of code. All four
also compared cells before and after an event (a contact, a pause) and one place at different times.

**First real run (2026-12-28, Sonnet, a shuffled copy of the T cell set, 3 min):** 26 comparisons, none refused, five
gaps of five kinds: before and after entering mixed surroundings, speed against the number of neighbours, the share of
tracks per movement state, time in mixed surroundings against chance, the spread of speed between cells. None hints at an
answer. All five are for the maintainer, so the entry said that no missing data was reported. Eight of the comparisons
used populations on 9 of 16 images, which the entry now says.

**Refusals of two other real runs, replayed on copies (2026-12-28):** six refusals. Four were differences by definition, so no
gap. Depth per track (`centroid_z.mean`) is the maintainer's, since the set has depth per cell. One reaches the analyst: "Only 2
of the 8 mice with both OTI and gBT have motif.distance for both".

## What was cut from the brief

- **The `report_gap` tool:** offered during the search, it could replace trying, and it would change what the
  deciding test measures.
- **Reporting from both turns:** the second turn has no tools. A field for "a measure I would match for that is not
  here" can come later.

## Open

- One real run is too few to say that the questions never imply a result. The check rejects amounts and "why"; it cannot
  catch "Do cells still slow down near vessels?". Look at the next runs' gaps.
- The earlier gap search (`../archive/GAP_DISCOVERY_PROMPT.md`) was parked because it found bugs, not features. This
  one is a by-product of a run the analyst starts anyway, but the same can happen. Stop if the first runs show it.
