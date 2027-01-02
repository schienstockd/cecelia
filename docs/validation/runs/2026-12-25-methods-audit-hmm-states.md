# Methods audit · `behaviour.hmm_states` · 2026-12-25

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P2.
**Code:** audited at `38ada7a9a` (origin/main); the hashes below are of the PR that adds this entry.
**Verdict:** what the old sentence said was true, but it left out most of what a reader needs: how the model
is fitted, which cells get no state, and the two smoothing filters. It is rewritten from the code. The planted
states are recovered (harness test). Two result-changing defects are filed, not fixed (Decision 6): the fit runs
from one start that depends on which measure was picked first, and with 3 or more states another order can give
other states (#3395); and *Normalise to* max can merge states when one cell is very bright (#3398). Otherwise
*Normalise* and *Scale* leave the states as they are. No state changes in this PR. The transitions step and the composite have their own entries
([transitions](2026-12-25-methods-audit-hmm-transitions.md), [composite](2026-12-25-methods-audit-hmm.md)).
Behaviour below Methods resolution is in [`docs/TRACKING.md`](../../TRACKING.md) → *HMM states and transitions*.

**Re-read 2027-01-01**, when the measure order of #3395 was fixed: rows 3, 14 and 16 and H4 describe the code before
that. The fit now runs from one start per measure and keeps the highest log-likelihood, and the states are numbered by
speed when it is modelled. The text says so for runs from 0.2.16 on, and keeps the old sentence for earlier ones. The SD floor
(row 17, #3398) is unchanged.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

The forward–backward pass, the transition update and Viterbi are in HiddenMarkovModels.jl (0.7.1, read at the
pin); its manifest entry stands for them. The speed and angle functions are listed only for where they give no
value; what they measure is the track-measures audit's.

```methods-audit
task: behaviour.hmm_states
6394777dae54  app/src/tasks/behaviour/hmm_states.json#methodsText
ed37a6043817  app/src/tasks/behaviour/hmm_states.json#purpose
f4fde1bc12c9  app/src/tasks/behaviour/hmm_states.json#useWhen
8b48e8d0b129  app/src/tasks/behaviour/hmm_states.json#notWhen
80cf9fd50eed  app/src/tasks/behaviour/hmm_states.json#citations
c50f3e97cdc8  app/src/tasks/behaviour/hmm_states.json#params.label
7ea35b80806b  app/src/tasks/behaviour/hmm_states.json#params.default
39d81a7350b9  app/src/tasks/behaviour/hmm_states.json#params.options
2d8c2096b017  app/src/tasks/behaviour/hmm_states.json#params.tip
279ece92cb61  app/src/tasks/behaviour/hmm_states.jl:HmmStates
a8adbe584b89  app/src/tasks/behaviour/hmm_states.jl:parse_hmm_states_params
7969ce17a8c7  app/src/tasks/behaviour/hmm_states.jl:_hmm_pops
07ab053f6873  app/src/tasks/behaviour/hmm_states.jl:_hmm_fit_record
96bc30bc28f3  app/src/tasks/behaviour/hmm_states.jl:_hmm_temporal
25ccbe273aa8  app/src/tasks/behaviour/hmm_states.jl:_run_task
8ed21cd8db4d  app/src/behaviour/hmm.jl:DiagGaussEmission
270fc224538f  app/src/behaviour/hmm.jl:fit!
01f620a91874  app/src/behaviour/hmm.jl:_SD_FLOOR
42746b15d59a  app/src/behaviour/hmm.jl:_running_mean_vecs
c7dc6f9b4538  app/src/behaviour/hmm.jl:_normalise_scale!
32ed36d1285b  app/src/behaviour/hmm.jl:_mode_smooth
a8786117e19b  app/src/behaviour/hmm.jl:_init_hmm
f76cf074856a  app/src/behaviour/hmm.jl:_fit_best_start
f2779218ffa1  app/src/behaviour/hmm.jl:_BW_ATOL
835e627c61ca  app/src/behaviour/hmm.jl:_bw_converged
e9a413925d36  app/src/behaviour/hmm.jl:hmm_fit_stats
2af4da184093  app/src/behaviour/hmm.jl:hmm_fit_states
cf4fd3fc0ab1  app/src/gating/popmanager/mixed_resolution.jl:pop_df_multi
68ec73896f0f  app/src/gating/popmanager/mixed_resolution.jl:pooled_channel_columns
95dece1e5e73  app/src/tracking/motility/steps.jl:step_speeds
e05077498550  app/src/tracking/motility/steps.jl:step_turning_angles
d713be1aaf45  app/src/tracking/motility/steps.jl:_turn_angle
85300dcfc0bf  app/src/qc.jl:hmm_states_qc_findings
c3505d50372f  app/Manifest.toml#deps.HiddenMarkovModels
```

## Claims

Status: **match**, **drift**, **unstated**, **stated elsewhere**, as in the
[`afCorrect` entry](2026-12-21-methods-audit-af-correct.md). `hmm` = `app/src/behaviour/hmm.jl`, `task` =
`app/src/tasks/behaviour/hmm_states.jl`, *new test* = *HMM states and transitions do what the Methods sentence
says* in `tracking_hmm.jl`.

### C1 — the spec as it stood

| # | Claim | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | A {numStates}-state hidden Markov model on the picked measures and populations, one fit for all images (sentence, `useWhen`, *Populations* tip) | `task` `_run_task` pools with `pop_df_multi`; `hmm` `hmm_fit_states` fits once | match | `harness_behaviour.jl`; **new test** |
| 2 | `purpose`: one state per cell per timepoint | `hmm_fit_states` | match; cells without a measure have none, now in the text (row 12) | *HMM states + transitions* |
| 3 | *Properties* tip: one Gaussian each | `DiagGaussEmission`, no covariance between measures | match; the tip now adds that order can matter (row 14) | **new test** |
| 4 | *Noise filter window*: running mean before fitting, "0 = off" | `_running_mean_vecs`: `n ÷ 2` cells either side | **drift**: 1 is off too, and an even number spans one cell more | tip corrected; **new test** |
| 5 | *Post-filter window*: windowed mode, "0 = off" | `_mode_smooth`, same window | **drift**, as row 4 | tip corrected; **new test** |
| 6 | *Post-filter passes* | `_mode_smooth` | match | **new test** |
| 7 | *Normalise* / *Normalise to* / *Scale*: divide by a pooled statistic or SD, not centred | `_normalise_scale!` | match; the effect was unstated (row 17) | **new test** |
| 8 | Defaults: speed and angle, 2 states, no filters, no normalisation | same in `hmm_states.json`, `parse_hmm_states_params` | match | `typed_params.jl` |
| 9 | Citation: HiddenMarkovModels.jl, doi:10.21105/joss.06436 | `hmm` calls its `baum_welch` and `viterbi` | match | Crossref checked; Rabiner 1989 (doi:10.1109/5.18626), for the two algorithms now named, added |
| 10 | QC `hmm.not_converged`: "States may change on a re-run" | the start is fixed, so a re-run gives the same states | **drift** | text corrected; **new test** |
| 11 | Other QC notes, `notWhen` | `hmm_states_qc_findings` | match | *HMM fit statistics* |

### C2 — behaviour no text stated, now in the `methodsText`

| # | Behaviour | Code | Status | Test (C3) |
|---|---|---|---|---|
| 12 | A cell missing any measure is left out and has no state; the cells either side are read as consecutive, so a gap doesn't split a track. That includes a cell that didn't move at all, which has no turning angle | `hmm_fit_states`, `step_turning_angles` | unstated → text | **new test** (same states and log-likelihood as with the row removed); `result_review_hmm_still_cell.jl` (H9). Said only for tracks measured since 0.2.15, whose turning angles have those gaps (`result_review_hmm_old_tracks.jl`) |
| 13 | Each track is its own sequence; a normal distribution per measure and state | `hmm_fit_states` (`seq_ends`) | unstated → text | **new test** (log-likelihood of tracks that never switch, from its formula) |
| 14 | Baum–Welch, up to 200 iterations, one start: equal groups of cells ranked by the first measure | `_init_hmm`, `hmm_fit_states` | unstated → text; **filed #3395** | **new test** |
| 15 | States are the most likely sequence per track (Viterbi) | `hmm_fit_states` | unstated → text | `harness_behaviour.jl` |
| 16 | Noise filter, *Normalise*, *Scale* and post-filter, when on; state numbers are arbitrary | `_running_mean_vecs`, `_mode_smooth`; nothing sorts the states | unstated → text | **new test**; *Methods report — HMM states and transitions state what each setting ran* |

Row 14 on real tracks (speed + angle against angle + speed): with 2 states the two orders agreed in all four
comparisons. With 3 states on 7 images (3,653 cells) the log-likelihoods were −28624.6 and −28708.2, and 80%
of cells kept their state after matching the numbers. Neither order was always the better one.

### Stated elsewhere (Decision 7) — all in `TRACKING.md` → *HMM states and transitions*

| # | Behaviour | Code |
|---|---|---|
| 17 | *Normalise* and *Scale* move the log-likelihood and leave the states as they are; exceptions are a negative statistic and a measure that varies by less than 0.001, before or after normalising (**filed #3398**) | `_normalise_scale!`, `_SD_FLOOR`; **new test**; `result_review_hmm_sd_floor.jl` (H10) |
| 18 | Every cell counts once; no minimum track length; transition probabilities per step, whatever the frame interval | `hmm_fit_states` |
| 19 | Stopping rule, and an unfinished fit is kept with a QC warning | `_BW_ATOL`, `_bw_converged` |
| 20 | Windows count cells with all measures, so they reach across gaps; a post-filter tie goes to the lowest number | `_running_mean_vecs`, `_mode_smooth`; **new test** |

### Drift outside the spec — fixed here (no output changes)

| # | Text | Said | Code does |
|---|---|---|---|
| 21 | `_init_hmm` comment | a seed argument is accepted | there is none |
| 22 | `lib/tips.ts` | states are a measure "on each track" | on each tracked cell, per timepoint |
| 23 | `lib/callForDatasets.ts` | nothing checks states against a known answer | the harness does, on simulated tracks |

**Counts.** C1, 11 claims: 8 match, 3 drift. Unstated → text: 5. Stated elsewhere: 4. Other drift: 3. Filed: 2.
Each assertion group of the new test was watched failing on changed code.

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | The window tips are wrong for 1 and for even numbers | audit | **held** — test; rows 4, 5 |
| H2 | Repeated runs may differ, as the QC note says | audit | **dropped**: identical on a repeat; the note was the drift, row 10 |
| H3 | *Normalise* and *Scale* change nothing in the states | audit | **held** — test, and on real tracks at 2–5 states; row 17. Unstated, not a drift call |
| H4 | The single start stops at poorer fits | audit | **held** — planted (23 of 60 sets) and real tracks; row 14, #3395 |
| H5 | State numbers rise with the first measure, so they compare between runs | audit | **dropped**: with 4 states on real tracks the mean speeds were 2.6, 5.6, 18.9, 9.6 |
| H6 | The SD floor could make the likelihood fall and stop the run | audit | **dropped**: constant, two-valued and zero-heavy measures all fit. The run does stop with an error when a state is left without cells to leave it: more states than cells, or a state only on the last cell of tracks |
| H7 | The seed comment is wrong | audit | **held** — row 21 |
| H8 | "On each track" is wrong | audit | **held** — row 22 |
| H9 | The audit's own sentence: turning angle is missing only at a track's start and after a missing frame | commit result review (`result-fd25f868`, reproduced) | **audit wrong** — also where a cell didn't move; text corrected, row 12. No such cell among 5,717 in two real datasets |
| H10 | The audit's own tips: *Normalise* moves only the log-likelihood | commit result review (`result-e02a2d73`, reproduced) | **audit wrong** — it can push the spread under the SD floor; tips corrected, the text states the division, #3398 |
| H11 | The dataset ask still says nothing checks the states | commit fanout review (`fanout-3f7806c5`) | **held; missed by the audit** — row 23 |
| H12 | The audit's own division sentences hold for any pick | commit result review (`result-22df6615`, reproduced) | **audit wrong** — a measure that isn't modelled, or a statistic of 0, is skipped; the sentences now say so |
