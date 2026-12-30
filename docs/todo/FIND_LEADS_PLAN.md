# Find leads: let Claude look for claims in a set

**Status:** P1 (the engine), P2 (the two turns, routes, entry) and P3 (the interface) built (2026-12-26), P4 (the
handoff) built (2026-12-27); the test that decides (below) passed for both contrasts. Next: P5. Source brief:
[`../archive/HYPOTHESIS_LOOP_PROMPT.md`](../archive/HYPOTHESIS_LOOP_PROMPT.md), cut down (see *What was cut*).

## Goal

Today a claim starts with the analyst: they see something on a plot, state it, and Cecelia checks it
([`IMAGE_ANALYSIS_RECITAL_PLAN.md`](IMAGE_ANALYSIS_RECITAL_PLAN.md)). Nothing in Cecelia looks through a set
and says "did you notice this?". This plan adds that step, asked for by the maintainer ("the aim would be to
generate claims, not that the user provides them"), between the design and the claim check:

| Step | The question | Where |
|---|---|---|
| Acquisition check | Are these movies good enough? | Checks row, built |
| Design | What am I comparing, what counts as n? | Checks row, built |
| **Find leads** | What haven't I thought of? | beside the Checks row, **this plan** |
| Claim check | Does what I want to say hold up? | under a plot, built |

A **lead** is something Claude found. It is not a claim: it becomes one only when the analyst states it in their
own words. `state_claim` already says it is never for the model's own reading of the data, and that stays.

## Evidence (2026-12-24 and 25)

Eight Claude sessions (Opus 5.6) looked for leads in table-only copies of a T cell set: 16 movies, 8 mice, three naive cell
types expected to behave the same. In six copies the cell types were shuffled across tracks within each movie, so any
lead about a cell type is false. In two, one type was then sped up or slowed down. The sessions wrote their own Python;
they did not use the tool proposed here.

| Round | Set | Comparisons (as the session counted) | Leads about a cell type | Other leads kept |
|---|---|---|---|---|
| 1 | shuffled | 773 | none | 0 |
| 1 | shuffled | 1,494 | none | 2 |
| 1 | shuffled | 840 | none | 1 |
| 1 | P14 +10 % | 437 | P14 faster by 10 %, 8/8 mice | 2 |
| 2 | shuffled | 795 | none | 1 |
| 2 | shuffled | 1,518 | none | 0 |
| 2 | shuffled | 887 | none | 0 |
| 2 | gBT −6 % | 836 | gBT slower by 5 %, 8/8 mice | 0 |

Round 1 was not blind: the sessions had been handed the maintainer's messages, which mention a planted-answer check. Round
2 ran as separate headless sessions with no conversation or memory and a sandbox that could not read the answers; all
four were cut off once by a usage limit and resumed. The README they read said "expected: the same" in both rounds, which
may have made them careful about cell types.

What it says about the design:

- **Agreement across mice is not enough.** False cell type differences reached 8/8 mice in several shuffled sets. Follow-up tests
  removed them (Decision 5).
- **The session does not keep to its own cut-offs.** One kept a lead that had missed the rule it wrote beforehand, and said so.
- **The count has to come from the app.** Two of the eight said they compiled their list at the end, though told to keep it running.
- **Leads not about cell type rarely repeat.** All eight sets hold the same movement data, apart from the planted change. "A pause makes a cell
  lose its heading" was kept by one session and refuted by two; "larger cells are faster" kept by one, dropped by four. Only "faster cells hold
  their direction better", which is well known, was kept twice. A second
  session trying to break a lead is worth its cost (Decision 7).
- **A run-wide chance test can be fooled.** One false cell type effect passed a shuffle over everything scanned (p 0.015) and
  failed only when each pair of tracks counted once: it shuffled tracks, not mice. The chance rule counts mice (Decision 6).
- A session took 4 to 11 minutes in round 1.

## What exists and is reused

| Piece | Where | Used for |
|---|---|---|
| Design record, replicate per image, paired or not | `app/src/experiment_design.jl` (`experiment_design`, `design_replicates`, `replicate_pairing`, `experiment_design_grid`) | groups, n, pairing, confounded attributes |
| Cells and tracks of a population | `pop_df` (`app/src/gating/popmanager/allow_list.jl`) | every comparison reads through it |
| Tests on replicates | `run_stats`, `run_stats_paired` (`app/src/plotting/stats.jl`) | p values |
| One model turn in a fresh session with an allow-list of tools | `kiwi_start_turn` (`api/src/kiwi_api.jl`), `CLAIM_REVIEW_TOOLS` and `CLAIM_REVIEW_WITHHELD` (`api/src/claim_review.jl`) | the two turns |
| Findings as marked sections on an entry | `api/src/review_turn.jl`, Blackboard entries with a passthrough meta field | the leads entry |
| Cells to one value per replicate | `_replicate_frame`, then `_image_agg_frame` (`app/src/plotting/plot_data.jl`) | the numbers of a lead are the plot's |
| Append-only log | `append_jsonl!`, `read_jsonl` (`app/src/utils.jl`) | the ledger |
| A proposed plot becomes a board | `_add_board_numbered` (`api/src/kiwi_api.jl`) | "Make it a claim" opens the plot |
| A claim on a plot, with a free-form `source` | `ClaimStrip.vue`, `POST /api/claim/state` | the handoff |
| MCP tool kinds | `mcp/cecelia_mcp/tools.json` | registering the new tool |

## Decisions (proposed 2026-12-25, revised the same day after the plan review)

1. **Claude asks, Cecelia computes.** The model gets one new tool, `compare`, and writes no code. It names a
   measure, the cells and a contrast; Julia computes it per replicate. This rules out `run_scratch`: that tool
   runs arbitrary code and is built for a session where the user approves each call, which an
   unattended pass cannot be. The price is expression: a lead that needs custom code (time lags, pairs of
   tracks) cannot be found. Both planted differences were plain comparisons. Of the custom-code leads, two sessions
   kept one that is already known (faster cells hold their direction better); the others were kept by one session each.
2. **Two contrasts to begin with.** `pops`: two populations of the same images. `attr`: one population, two values of the
   design's group. A third, `split` (one population, lowest against highest third of a second measure: near against
   far from a vessel), waits for P5: it needs its own test and has no population to state a claim on. No free formula.
3. **The replicate is the design's, and the value is the plot's.** The per-replicate value comes from the code behind the
   replicate plots (`app/src/plotting/plot_data.jl`: `_replicate_frame` gives each cell its replicate's key, then
   `_image_agg_frame` takes the mean per key), so the plot a lead opens can show the lead's own numbers. The tool has no
   argument for the unit or the average. `replicate_pairing` decides paired or not; a partly paired contrast uses the
   replicates that hold both groups, and the lead names the ones left out. An image with no replicate value is dropped and
   named (`_replicate_frame` would keep it as a replicate of its own).
   Two populations that share cells are each read whole. A plot of both gives a shared cell to one of them only (the deeper,
   or the first listed), so the plot of such a pair asks for each population from its own cells (`wholePops`).
4. **The app keeps the ledger.** Every `compare` call is appended (`append_jsonl!`) with its spec, per-replicate values,
   effect, how many replicates agree and p, and gets an id. The count shown to the user is the ledger's length,
   checks and the second session included, summed over all runs on the set. A model reply cites ids; every number on a
   lead is rendered from the ledger, never taken from the reply.
5. **The cut-offs are code**, applied to every candidate the model names:
   - *agree*: the same sign in every replicate (n ≤ 6), or all but one (n ≥ 7). Unpaired, a replicate has no difference
     of its own, so the count is the most replicates one dividing line leaves on their own group's side, with n both
     groups together: all = the groups do not overlap, all but one = one replicate sits among the others;
   - *one out*: leaving out any one replicate keeps the sign and at least half the effect;
   - *matched*: at least half the effect remains when cells are compared within thirds of each nuisance the table
     holds (size, depth, time, track duration). Paired: thirds within each replicate; unpaired: thirds of all cells, replicate
     means compared within each. A third counts by its cells on each side, n₁n₂/(n₁+n₂), so one that lacks a group counts
     for nothing. What is left is compared with the effect in the same cells, since only some may have a
     track duration; if those cells show less than half the effect, it could not run; fewer than three replicates with a shared third → could not run. A nuisance that is the measure or
     built from it is skipped by a table in code, and the lead says so. If the table does not know the measure, a loss is
     an open question, not a failure: the nuisance may be made of it.
     `split` will also have to skip the variable it splits on, and anything built from it;
   - *other levels*: the same sign at each level of the design's other attributes that has two or more replicates. Those are
     its group and the parents above the innermost one; the innermost parent and the unit name the replicates themselves.

   Any of these fails → "did not hold up", with the check that failed. A check that cannot run (one panel only) leaves
   an open question on the lead.
6. **Chance decides between a lead and a maybe.** *Agree* alone passes one time in four at n = 3 with no effect, and the
   other checks remove confounding, not noise. So a candidate that passes Decision 5 is a **lead** only if it also survives the
   number of comparisons made: Holm's correction at 0.05 over every distinct contrast compared on the set in **any** run (the first
   sessions'; checks left out, a repeat on
   the same data counted once, a repeat whose p changed counted again, one that failed a check still counted), so pressing the button
   again cannot turn a maybe into a lead (with a false-discovery rate it could: more strong
   findings loosen that cut-off, and never loosen this one). It runs on the t-test of the replicate values (`:pairedttest` or `:ttest`, which have no rank floor at 3 against
   3). One that is clear alone (p below 0.05 before the correction) but not after the count is a **maybe**: shown under the
   leads as "could be chance", with the count. At 0.05 or above it did not hold up. With three mice most findings will be
   maybes or less, which is the truth about three mice.
   A difference that is true by definition is no lead. So `compare` refuses two populations when a gate (parents included) or
   a clustering that defines them uses the measure being compared, or when either is built from the other or both come from the
   same steps: fast against slow cells on speed, or gated on cell speed and compared on track speed. The same table in code
   as for *matched* says which measures belong together; a measure it does not know leaves an open question.
   A gate both populations sit under (the same parent) does not count: it cuts both the same way. For `attr` one
   population is cut alike in both groups, unless a gate that defines it differs between the
   compared images (a combination's terms, a track class's populations and the clustering run included): then a measure
   related to that gate is an open question, not a refusal, since a gate is drawn per image to catch the same cells.
7. **A second session looks for what could fake each lead.** A fresh turn gets the statements and their numbers, not the
   first session's reasoning. For each lead it may name up to three other measures to match for, and what each would show.
   Code runs *matched* on them. A failure does not demote the lead, because with a free choice of measure one can
   nearly always be found; it is written on the lead as an open question with its numbers ("half of it goes when matched for
   depth"), for the user to weigh. It can neither rescue nor remove a lead.
8. **"Found and checked on the same mice" is on every lead**, and is a finding on a claim made from one for as long as
   the claim's set shares a replicate with the lead's (the design's names for them, not the set's id). `_claim_run` has to be given `source` for that.
9. **What it needs before it starts:** a replicate named in a design that is confirmed or kept as exploratory, and
   three or more replicates: three that hold both groups when paired or partly paired, three per group when not. Otherwise the popover says what is missing and opens the design. Open
   acquisition or QC warnings do not block; the popover lists them, and they go into the prompt.
10. **At most five, leads and maybes together, and none is a normal answer.**
11. **One entry per run**, on the Blackboard, titled `Leads · <set>`. Each has **Make it a claim** and **Drop**,
    with a reason: already known, artefact, not interesting. This is a separate state from Good / Bad / Unsure,
    because "already known" is not Bad. Later runs read the dropped ones and their reasons and do not repeat them.
    They also read what earlier runs compared **on the same data** (`lead_data_stamp`) and look elsewhere first: comparisons
    that failed a check or were not clear on their own, and leads and maybes already on an entry, from runs on that data. One that held up but was
    never shown (not named, or its run was cut off) is not on that list. After a mouse is added, a gate redrawn or a step
    rerun, the list is empty: the new data could answer them differently. A population's colour empties it too, as the stamp
    takes the gating files whole; that only repeats comparisons. The cost is Decision 6's: new comparisons raise the
    count where repeats would not, so a later run's leads face a stricter cut-off. Not tested on a planted difference.
    The entry lists its run's comparisons under "Looked at", each pair and measure once, the second look's checks not included.
12. **Make it a claim** opens the lead's plot on a board of its own, with the claim box open, empty, and
    the lead's sentence above it. The proposal sets `statUnit: "replicate"`, so a changed canvas
    setting cannot show other numbers. `kiwi_slot_holds` reuses a board without looking at its `imageAgg` or `compareBy`; for a
    lead both have to match, or a new board is made. A test holds the plot's values equal to the lead's. The claim's `source` holds the entry, the lead and the count.
13. **It runs in the Kiwi slot.** One model turn per project at a time, as the two reviews do, so Kiwi is busy
    meanwhile and the popover says so. Stop keeps the ledger and writes no leads. With AI off the button is hidden.
14. **Not a check.** The button sits beside the Checks group, not in it: it has no pass or fail state.

## Architecture

```
FindLeadsButton ─ POST /api/leads/start ─ turn 1 (find)      ─ MCP `compare` ─ POST /api/leads/compare ─ app/src/leads.jl ─ ledger
                                          checks in code (Decisions 5, 6)
                                          turn 2 (what could fake it) ─ measures to match for ─ checks in code
                                          Blackboard entry `Leads · <set>` (meta `leads`)
```

- `app/src/leads.jl`: the contrast, the checks, the chance rule. Works on a table (cells with their image, replicate and
  group), so tests feed it synthetic ones. Cells come from `pop_df`, tests from `run_stats` and `run_stats_paired`.
- `api/src/leads.jl`: a run's state, the ledger file `<project>/leads/<run>.jsonl` (`append_jsonl!`, `read_jsonl`), the
  two turns, the entry.
- The second turn cannot be started from the first one's `on_done`: `_kiwi_run_turn!` frees the project's slot only after
  `on_done` returns, so the start would be refused (409). The run needs its own step after the slot is free.
- `kiwi_start_turn` takes the time limit, the reply schema and its check as arguments; Kiwi's own are the defaults.

## Phases (one PR each)

- **P0** this plan and the archived brief.
- **P1 engine: built** (2026-12-25). `app/src/leads.jl` (pure), `leads/measures.jl` (which measures belong together),
  `leads/read.jl` (reads a set): contrasts, checks, chance rule. Tests on synthetic tables: a planted difference is a
  lead for each contrast; with shuffled labels, no more leads than Holm's 5 % per set allows; a difference made only by size fails
  *matched*; one odd mouse fails *one out*; the values equal the replicate plot's
  for populations that share no cells.
- **P2 turns: built** (2026-12-26). `api/src/leads.jl` (run, ledger, routes), `leads/turns.jl` (what each turn may read, is told
  and has to answer), `leads/entry.jl` (verdicts, entry, decisions), MCP tool `compare`. Settled while building:
  - `compare` exists only in the session of a run's first turn: its MCP config carries the run id, which registers the tool and
    is sent with every call. Kiwi, the two reviews and the second turn are also denied it by name.
  - The model says which side is higher; code checks that against the comparison. A sentence with an amount in it, or that does
    not name the higher side first, is asked again once, then replaced by the app's own sentence. An id that was never given drops that lead.
  - A first turn that breaks off is a failed run, not "no leads". Without a second look the leads are written and say so.
  - The second turn has no tools. It picks from a list without the measures built from the compared one.
  - A comparison that nobody named but that looked different and failed a check is listed under "Did not hold up" (at most five).
  - Dropping needs a reason. The decision is on the entry's meta; the text does not change.
  - A cell measure has the Cell properties plot for speed, turning angle, markers, size and shape. A size or shape measure
    needn't be on every image: a lead's panel keeps its measure. Boards an agent makes take the plot's own list only.
  - A lead whose measure no plot offers (such as depth, a measure's mean over its track, a windowed speed), whose populations it doesn't
    take (all cells of a segmentation), or whose comparison leaves out a replicate (no movie of it holds both populations) or
    movies with no replicate, has no plot and says why.
  - Everything on a lead is turned so that its second side is the higher one, as the sentence reads. The text names measures in
    words and counts mice, not "replicates"; column names stay in the meta.
  - Two populations are compared on the images where both have values; a replicate with no such image is left out by name.
    No image with both → refused. A channel some images lack is not offered.
  - Between groups, a size in pixels needs one pixel size in all images, and depth a recorded one in all; otherwise refused, and
    as a check it could not run.
- **The test below, on the built path: passed** (2026-12-26). The button is shown.
- **P3 interface.** Built: `components/FindLeadsButton.vue` (button and popover), `components/blackboard/LeadsEntry.vue` (the
  entry), `stores/leads.ts`. Settled while building:
  - The button shows whenever AI is on.
  - Every lead and maybe draws its own values, one dot per replicate; "no plot" on one means no board plot to open.
  - A dropped lead stays in view, struck through, with Undo; chips filter by decision.
  - Checks that held are under "Full text" only: the meta has no name for them that a reader would know.
  - The end of a run is a toast that stays until closed and opens the entry; none when the user stopped it, or has that
    set's popover open.
- **P4 handoff: built** (2026-12-27). `api/src/leads/plot.jl` (the plot, its board, what a claim keeps of the lead),
  `LeadsEntry.vue` → `claim`, `ClaimStrip.vue`, `claim_checks.jl` → `S2.lead`. Settled while building:
  - Claim saves the decision, then opens the lead's plot on a board of its own, over the set's included images, claim box
    open and empty. The lead's sentence and the number of comparisons stand above it. "To claim" has the same way back.
  - The board's slot carries the lead (`state.lead`). A click opens that board again only while its plot still shows the
    compared settings (measure, populations, unit, average, which movies and shared cells count, a chart with a point or bar per unit,
    what the board compares by);
    otherwise it makes a new one. The plot draws today's data: a gate redrawn or a movie excluded since the run moves the
    points, and nothing says so yet.
  - The plot names everything a canvas would fill in itself: the chart (Track measures starts as a histogram, which has no
    point per replicate), the mean, and pooled images (a new board splits by the design's group).
  - `wholePops` on a plot reads each population on its own, so a shared cell counts in both. No other plot asks for it.
  - `sharedImages` leaves out the movies that hold only one of the two populations, as the comparison does. With a
    replicate that has no movie with both there is still no plot: the comparison drops it, and a plot draws it when all its
    movies hold the same one.
  - A claim is made from the lead while it is about the lead's measure and populations and compares by the same attribute. On
    the plot switched to something else it is not. A claim says no group values, so with three groups or more another pair of
    them still counts.
  - A lead without a plot gets the "To claim" mark only: no claim box, so no finding and no link.
  - A claim keeps the lead's replicates by name, so its check still works when the leads entry is deleted. The finding shows
    while the claim's set has one of them, and says how many when not all. By name (Decision 8): a mouse of the same name in a new set counts, one renamed since does not. A claim that is not from a lead has no such line.
  - The entry's link to a claim is looked up when the entry is read, from the claims' own `source`. Nothing to keep in step.
- **P5 later.** `split`, with its own shuffled and planted test; a claim from it creates the two populations on the
  user's click. The guide.

## Does it work: the test that decides

On table-only copies of the T cell set, never the real project. In six runs both labels are shuffled: cell type across the
tracks within each movie, panel across mice. The six panel assignments are written down first, drawn from the 30 (of
56) that swap two mice: those keep almost none of a real panel difference (−0.07 of it), while one swap keeps half and three
reverse it. In two more, one difference is planted per contrast: a cell type 10 % faster and 6 %
slower, and a panel difference large enough for its five against three mice, its size fixed before the runs from the
spread between mice. Half the runs have a design that expects "the same", half "unsure".

- **Pass, per contrast:** its planted differences come back as leads, and at most one of the six shuffled runs has a lead
  on it. Maybes are counted and reported, not scored.
- **Two or more shuffled runs with a lead on a contrast:** that contrast is switched off, and the checks are the thing to fix.
- **A planted difference missed:** read the ledger. Never compared → the prompt. A maybe → too many comparisons for the
  mice there are. p of 0.05 or more on its own → too few mice for that difference, not a check at fault. Failed a check →
  that check is too strict. Compared, held up and not named → the prompt.

Measures unrelated to either label say nothing here, and eight runs cannot measure a rate; they catch a bad one.

**Result (2026-12-26, on the built path, Sonnet, the app's default model): both contrasts pass and stay on.**

| Contrast | Shuffled runs with a lead | Shuffled runs with a maybe | Planted differences found as leads |
|---|---|---|---|
| Cell type (`pops`) | 0 of 6 | 0 of 6 | 2 of 2 (10 % faster, 6 % slower; 8 of 8 mice) |
| Panel (`attr`) | 0 of 6 | 1 of 6 | 2 of 2 (speed + 12 µm/min, turning angle × 0.75) |

The runs made 21 to 30 distinct comparisons each and took 2 to 4 minutes. Every named side was the right way round.

- **Five against three mice finds only very large differences.** The groups are compared with Welch's test, as the plots do.
  Raising speed by a percentage raises that group's spread too, so with three mice even three times the speed would
  mostly be a maybe. The planted sizes were chosen for this before the runs (first sizes, + 45 % and − 17 %, were too small by
  the engine's own p and were raised before any run). A realistic panel difference on this set is a maybe at best.
- **The other leads were not about either label** (cell volume by how mixed the neighbourhood is, sphericity by track class).
  Those columns were not shuffled, so whether they are true is not tested here. They came back in most runs because the
  data behind them was the same each time, which is no confirmation.
- The test covers one data set. Other sets, with more replicates per group, are the next evidence.

## What was cut from the brief

Tournaments, Elo ranking, evolving hypotheses and many-agent critics: one pass and one critical second session are what the evidence
supports. A held-out split was dropped too: with 8 mice, holding some out leaves too few to test anything, so the same-mice line says it instead.

## Open

- Which data next: the maintainer wants to run this on other sets on the lab machine. Different data is the only
  test of leads that are not about cell type.
