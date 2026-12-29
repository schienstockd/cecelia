# Methods audit · `cleanupImages.afCorrect` · 2026-12-21

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P0 (pilot).
**Code:** audited at `a9f505b35` (origin/main); the hashes below are of the PR that adds this entry.
**Verdict:** the step had no `methodsText`; one is now written from the code (C2), and the spec's
`purpose`, labels, defaults and both citations match the code (C1). Every claim in the new text maps to
a test; three claims had none and got one each (C3). Two result-changing defects are filed, not fixed
(Decision 6): the gain dependence the 2026-08-06 audit measured still holds (#3220), and floating-point
images are not handled (#3221, new: no background subtracted below 1.0, clipped at 255 above). A third,
new, the commit's reviewer reproduced: the bleedthrough fit samples only the first part of a frame of
1–2× its sample quota (#3246). Three
text/comment drifts that change no output are fixed here. A Methods-report gap the commit's reviewer
raised is filed too (#3224: an old-algorithm run is described with today's text).
Behaviour below Methods resolution is stated in [`docs/CLEANUP.md`](../../CLEANUP.md) → *AF correction*.

**Fixed 2026-12-28:** #3246 (partial-frame sampling), so its row now matches. The hashes are of that change;
line numbers below are the original audit's. #3220 (gain) is still open.

**Fixed 2026-12-29:** #3221 and #3332 (floating-point images: rows 9 and 22 now match) and #3312 (AF reference
with a drift border). The hashes are of that change.

An audit runs nothing, so there is no command, data or numbers section: the planted checks it ran are
named in the table, and the ones worth keeping are tests.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

Functions by span, callees included; spec fields by value. Hash = first 12 hex of sha256 over the
span's code lines (blank and comment-only lines dropped), or over the field's sorted JSON.

```methods-audit
task: cleanupImages.afCorrect
c15212a90474  app/src/tasks/cleanupImages/af_correct.json#methodsText
bcb3ac66ac04  app/src/tasks/cleanupImages/af_correct.json#purpose
c14e0c2fb575  app/src/tasks/cleanupImages/af_correct.json#citations
f4a68fd0ec94  app/src/tasks/cleanupImages/af_correct.json#params.label
e4bcc91a3a8b  app/src/tasks/cleanupImages/af_correct.json#params.default
022037c635e9  app/src/tasks/cleanupImages/af_correct.json#params.options
db69d05525bd  app/src/tasks/cleanupImages/af_correct.json#params.tip
3afbf992ab35  app/src/tasks/cleanupImages/af_correct/translate.jl:parse_af_combinations
561a81c0953e  app/src/tasks/cleanupImages/af_correct/translate.jl:af_combinations_for_python
25cc2c291b49  app/src/tasks/cleanupImages/af_correct/translate.jl:scanner_af_subtracted
c7220b6177be  app/src/tasks/cleanupImages/af_correct/translate.jl:drop_scanner_af_targets!
4d77997c679f  app/src/tasks/cleanupImages/af_correct/run.jl:task_output_effect
974106c64fdd  app/src/tasks/cleanupImages/af_correct/run.jl:parse_af_correct_params
0fdf8b0d85c9  app/src/tasks/cleanupImages/af_correct/run.jl:preview_params
3aad0483cca8  app/src/tasks/cleanupImages/af_correct/run.jl:_run_task
8f1ee42773fa  app/src/tasks/cleanupImages/af_correct/qc.jl:parse_af_channel_stats
2b6d4dd3f2a5  app/src/tasks/cleanupImages/af_correct/qc.jl:af_qc_findings
d05e2bc3eb70  app/src/model/image.jl:channel_index
dc63aee4a47a  app/src/model/image.jl:channel_indices
d7a522f907e3  app/src/tasks/cleanupImages/af_correct_run.py:run
bff659c8fe1b  python/cecelia/utils/correction_utils.py:_af_slab
4e945908788d  python/cecelia/utils/correction_utils.py:_af_slabs
7ea35f7747ae  python/cecelia/utils/correction_utils.py:_af_subtract
74295f471515  python/cecelia/utils/correction_utils.py:AF_ALPHA_MAX_SAMPLES
377c7362057c  python/cecelia/utils/correction_utils.py:AF_ALPHA_MIN
bb453ddfe7a4  python/cecelia/utils/correction_utils.py:AF_ALPHA_MAX
a84fbee1a562  python/cecelia/utils/correction_utils.py:AF_WEIGHT_EXPONENT
7c24432444c1  python/cecelia/utils/correction_utils.py:AF_MASK_SCALES_UM
437bef9793cb  python/cecelia/utils/correction_utils.py:AF_MASK_K
5ebbe96adc83  python/cecelia/utils/correction_utils.py:AF_MASK_RAMP
94fbf85d89f1  python/cecelia/utils/correction_utils.py:AF_LEAK_PCT
25de901dfca5  python/cecelia/utils/correction_utils.py:af_mask_sigmas
df8935234bf9  python/cecelia/utils/correction_utils.py:af_mask_field
d8d570be0b0f  python/cecelia/utils/correction_utils.py:af_mask_levels
557827b4d827  python/cecelia/utils/correction_utils.py:af_mask
e8bd72bb84cf  python/cecelia/utils/correction_utils.py:af_reference_field
988cd26d8084  python/cecelia/utils/correction_utils.py:af_weight_stats
7708b559b2c6  python/cecelia/utils/correction_utils.py:af_reference_leaks
7ec902777a69  python/cecelia/utils/correction_utils.py:af_bleedthrough_alphas
57a5d3b7c269  python/cecelia/utils/correction_utils.py:af_correct_frame
e438b4ac5809  python/cecelia/utils/correction_utils.py:_stream_corrected_channel
a1cb190951a2  python/cecelia/utils/correction_utils.py:af_correction_output_shape
3257473d2154  python/cecelia/utils/correction_utils.py:_copy_channel
51221ae2aefd  python/cecelia/utils/correction_utils.py:af_participating_channels
02c245907d54  python/cecelia/utils/correction_utils.py:af_correct_image
0dc3a8a7882f  python/cecelia/utils/coloc_utils.py:tls_slope
f8946b60cdfe  python/cecelia/utils/coloc_utils.py:envelope_slope
15f63b06c81b  python/cecelia/utils/coloc_utils.py:ENVELOPE_FLOOR_PCT
d6a3179ab1ff  python/cecelia/utils/coloc_utils.py:ENVELOPE_BINS
1ae7eec52d1f  python/cecelia/utils/coloc_utils.py:ENVELOPE_MIN_PER_BIN
28890c2fb5f6  python/cecelia/utils/intensity_utils.py:background_threshold
c49a9e268cb8  python/cecelia/utils/intensity_utils.py:triangle_threshold
8bcf7a9f8106  python/cecelia/utils/intensity_utils.py:BACKGROUND_METHODS
f92620a11d63  python/cecelia/utils/correction_utils.py:_image_area
cbf97113ae34  python/cecelia/utils/correction_utils.py:_level_count
43f169d1632d  python/cecelia/utils/correction_utils.py:_float_bins
1158e3305550  python/cecelia/utils/correction_utils.py:_float_hist
183ded15611e  python/cecelia/utils/correction_utils.py:_float_background
0ad8e2f8000c  python/cecelia/utils/correction_utils.py:AF_FLOAT_BINS
fda4b9f1184a  python/cecelia/utils/correction_utils.py:AF_FLOAT_COARSE_BINS
060549796a14  python/cecelia/utils/correction_utils.py:AF_FLOAT_RESOLVED
f15928d0b02e  python/cecelia/utils/correction_utils.py:AF_FLOAT_DARK_PCT
16c52d1a377f  python/cecelia/utils/intensity_utils.py:hist_percentile
```

## Claims

Status: **match** (text and code agree), **drift** (they disagree), **unstated** (code does it, no
text says so), **stated elsewhere** (Decision 7 keeps it out of `methodsText`; the pointer says where).
Code lines are at the audited commit.

### C1 — the spec as it stood

| # | Claim | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | `purpose`: removes autofluorescence and bleedthrough shared across channels | `correction_utils.py:2526` (a), `:2549` (b), `:2562` (c) | match | — |
| 2 | "Image to correct", default `default` | `af_correct/run.jl` `_run_task` reads `valueName` through `versioned_get_field_at` | match | — |
| 3 | Roles tip: "Competes takes its share; AF zeroes this channel where it is bright" | `correction_utils.py:2549` (share), `:2123` + `:2562` (zero above 6σ, ramped to 8σ) | match | `test_a_bright_reference_zeroes_the_target_where_the_contest_would_keep_it` |
| 4 | "Different cell types", default on, "turn off if one cell can carry both markers" | `translate.jl:64` (absent = on), `correction_utils.py:2835`, `:2387` | match; read per **receiving** channel | stated elsewhere: `CLEANUP.md` → *AF correction* ("read per receiving channel") |
| 5 | "Background detection", default Triangle, options Triangle / Otsu | `run.jl` `AfCorrectParams` + `parse_af_correct_params` ("triangle"), `af_correct_run.py` default `'triangle'`; `'none'` not offered | match | `test_every_background_method_runs`, `test_without_background_subtraction_the_background_survives` |
| 6 | Citation Zack et al. 1977, doi:10.1177/25.7.70454 (shown for triangle) | `intensity_utils.py:312` — peak to last occupied bin, zero bin dropped (`:362`) | match (variant stated in the text) | DOI checked against Crossref 2026-12-22; `test_background_threshold_ignores_the_zero_bin`, `test_triangle_threshold_degenerate_histograms` |
| 7 | Citation Otsu 1979, doi:10.1109/TSMC.1979.4310076 (shown for Otsu) | `intensity_utils.py:368` (skimage on the histogram, zero bin dropped) | match | DOI checked against Crossref 2026-12-22 |

### C2 + C3 — the new `methodsText`, sentence by sentence

| # | Claim | Code | Status | Test (C3) |
|---|---|---|---|---|
| 8 | Per corrected channel, against the channels named for it | `translate.jl:92`, `correction_utils.py:2876` | match | `test_a_channel_can_be_af_for_one_target_and_compete_with_another`, `typed_params.jl` translator cases |
| 9 | Background of the corrected and competing channels from the whole-image histogram, zero voxels excluded, by triangle / Otsu | `correction_utils.py:2266`, `intensity_utils.py:362` | match (2026-12-29). Was **drift** for float images in 0–1: all voxels bin to the ignored zero bin, background 0, nothing subtracted (`:2204`) | `test_a_spatial_stride_gives_the_same_backgrounds`, `test_background_threshold_ignores_the_zero_bin`; float: #3221 (reproduced by the commit's result reviewer, `result-11095dd6`), fixed: `test_an_image_rescaled_to_0_1_is_corrected_in_its_own_units` |
| 10 | Subtracted, voxels below set to zero | `correction_utils.py:1968` (`_af_subtract`) | match | `test_a_channel_with_no_competition_passes_through_untouched` ([10,30,60,255] − 10 → [0,20,50,245]) |
| 11 | One proportional coefficient per ordered pair: TLS, or the lower envelope where the receiving channel may share cells | `correction_utils.py:2387` | match | `test_exclusive_recovers_the_WHOLE_leak_when_nothing_is_co_labelled`, `test_a_co_labelled_population_inflates_the_total_slope`, `test_the_flag_is_read_off_each_combination` |
| 12 | Coefficients outside 0.005–1 taken as no leak | `correction_utils.py:2395` | match | `test_a_coefficient_under_the_floor_is_not_applied`, `test_only_the_physically_possible_direction_survives` |
| 13 | One direction per pair kept | `correction_utils.py:2414` (the smaller when both fit) | match; the "smaller" rule stated elsewhere | `test_only_the_physically_possible_direction_survives`; `CLEANUP.md` |
| 14 | Leaked amount subtracted from the corrected channel and its competitors, floored at zero | `correction_utils.py:2526` | match | `test_the_leaked_amount_is_subtracted_not_scaled`, `test_every_channel_is_unmixed_not_only_the_target`, `test_the_subtraction_is_clamped_at_zero` |
| 15 | A competitor found to leak into the corrected channel is left out of the split | `correction_utils.py:2541` | match | `test_the_leaked_amount_is_subtracted_not_scaled` (400, not 55), `test_it_keeps_a_co_positive_voxel_the_weight_alone_would_erase` |
| 16 | The corrected channel keeps b²/Σb² of its counts | `correction_utils.py:2549` | match | `test_the_brighter_channel_keeps_more_by_a_fixed_power`, `test_n_equally_bright_channels_each_keep_one_nth`, `test_a_voxel_dimmer_than_a_competitor_is_SUPPRESSED_not_zeroed` |
| 17 | Dims the corrected channel where a competitor is comparably bright, most at dim cell edges (the AF audit's rim loss) | `correction_utils.py:2549` | match — **known**, AF_CORRECTION_AUDIT *The actual complaint* | **new:** `test_the_split_depends_on_detector_gain_and_dims_a_dim_rim_most` |
| 18 | Depends on the channels' relative detector gain | `correction_utils.py:2542` | match — **known, still holds**; planted check 2026-12-21: kept 10% / 64% / 97% at gain ×0.25 / ×1 / ×4, = definition | **new:** same test; fix filed #3220 (changes results, Decision 6) |
| 19 | AF reference smoothed at σ 1.2 / 0.6 µm laterally, 1.0 / 0.5 µm axially | `correction_utils.py:2079` (`AF_MASK_SCALES_UM`, µm → voxels) | match | **new:** `test_the_reference_is_smoothed_at_the_stated_microns` |
| 20 | … with bleedthrough into it removed | `af_reference_field`, `af_reference_leaks` | match | `test_a_bright_target_leaking_into_the_reference_is_not_hollowed` |
| 21 | Reduced linearly to zero from 6 to 8 robust SD above its median, at either scale | `correction_utils.py:2107` (median, 1.4826·MAD), `:2123`, `:2562` | match | `test_the_mask_ramps_over_its_edge`, `test_either_scale_can_mask_a_voxel`; **new:** `test_the_level_is_the_median_and_the_noise_a_robust_sigma` |
| 22 | Output in background-subtracted input counts, rounded | `correction_utils.py:2570` | match (2026-12-29; rounded for integer images). Was **drift** for float images (clipped at 255, `:2204` + `nbins − 1` clip) | `test_the_integer_output_is_rounded_not_truncated`, `test_the_corrected_output_stays_in_input_counts`; float: **filed #3221** (new; planted check: corrected max 3144 → 255.0), fixed: `test_counts_as_float_match_the_integer_image` |
| 23 | Channels not corrected copied unchanged | `correction_utils.py:2876` (`_copy_channel`) | match | `test_divide_and_passthrough`, `test_a_channel_no_combination_covers_is_carried_through_untouched` |

### Behaviour no text states — resolved

| # | Behaviour | Code | Status | Where |
|---|---|---|---|---|
| 24 | A target the acquisition marks `afSubtracted` is not corrected (logged `[WARN]`) | `run.jl:63` | stated elsewhere | `CLEANUP.md` → *AF correction*; `DATAMODEL.md` → *Autofluorescence-corrected intensities* |
| 25 | Legacy two-list shape: a channel in both lists is the reference; the target is dropped from its own competitors | `translate.jl:89`, `:92` | stated elsewhere | `CLEANUP.md` (the form gives one role per channel, so only a saved chain reaches it) |
| 26 | Globals derived once over every participating channel; ≤ 2 M voxels sampled over all timepoints | `correction_utils.py:2234`, `:2226`, `:2260` | stated elsewhere; **drift** in the sampling: the step rounds down, so a frame of 1–2× the per-frame quota is sampled from its first `quota` voxels only (the first half of Z at ~2×) and the fitted coefficient depends on where the leaking cells sit | `CLEANUP.md`; **filed #3246** (reproduced by the commit's result reviewer, `result-7cd4845c`; planted check: 15×512×512 frame, 2 M quota → 50.9% of the frame spanned) |
| 27 | No pixel size → 1 µm/px assumed for the mask σ; MAD 0 → std; no spread → nothing masked | `correction_utils.py:2079`, `:2109`, `af_mask` | stated elsewhere | `CLEANUP.md` |

### Drift in text that is not the Methods sentence — fixed here (no output changes)

| # | Text | Said | Code does | Action |
|---|---|---|---|---|
| 28 | `METHODS_CODE_AUDIT_PLAN.md` P0, `translate.jl` docstring, `run.jl` comment | a channel name that no longer exists is dropped without notice | the form prunes it before the run with an advisory (`paramValues.ts` `pruneChannelSelections`), or refuses the run when that would empty the picker (a corrected channel the image lacks); a backend caller that sends it has the run stopped by name (`app/src/model/image.jl:747`) | comments corrected; plan corrected; `CLEANUP.md` |
| 29 | `coloc_utils.envelope_slope` docstring | "A caller must gate on [R²]" | neither caller does (`af_reference_leaks` drops it, `af_bleedthrough_alphas` breaks ties with it; `AF_ALPHA_MIN`'s comment says why) | docstring corrected |
| 30 | Methods report (`methods_text.jl`) | appended "the run had N entries under … : the first is stated" to a template that names no param of that group | — | note limited to groups the template reads; `Methods report — AF correction states its method…` (fails on the old code) |

**Counts.** C1: 7 match. New text: 16 claims, all match on integer images; two drift on float images
(rows 9 and 22, one defect, #3221). Unstated → stated elsewhere: 4 (+2 nuances, rows 4 and 13); one
of them, row 26, also drifts (#3246). Text
drift fixed: 3 (rows 28–30). Known in advance from `AF_CORRECTION_AUDIT.md`: zeroing, rim loss, gain
dependence, the estimator choice — all stated now. New to this audit: the float input (#3221), the
partial-frame sampling (#3246), the
stale-name claim (row 28), the envelope docstring (row 29), the group-entries note (row 30), the
old-run description (#3224).

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | Gain dependence (AF_CORRECTION_AUDIT defect 1) still holds | audit | **held** — planted check + new test; #3220 |
| H2 | Float images are clipped at 255 | audit | **held** — planted check; #3221 |
| H3 | `envelope_slope` docstring contradicts its callers | audit | **held** — row 29 |
| H4 | The plan's "stale names dropped without notice" is wrong | audit | **held**, in part — row 28 |
| H5 | The group-entries note is untrue for a slot-free template | audit | **held** — test fails on the old code; row 30 |
| H6 | "Different cell types" is mis-keyed (applied to the receiving channel, labelled per target) | audit | **dropped** — for every leak into a corrected channel the receiving channel is that target; a by-design nuance, stated in `CLEANUP.md` (row 4) |
| H7 | The audit's own claim "a stale name is never skipped" | commit fanout review (`fanout-4891f155`) | **audit wrong** — the form prunes it with an advisory; text corrected before commit |
| H8 | The audit's own row 9 "match": float images in 0–1 get no background | commit result review (`result-11095dd6`, reproduced) | **audit wrong** — row 9 now drift; #3221 widened |
| H9 | The audit's own row 26 "sampled on a regular grid": a frame of 1–2× the quota is sampled from its start only | commit result review (`result-7cd4845c`, reproduced) | **audit wrong** — row 26 now drift; #3246 |

Also raised at commit, not a drift of this step's text: an old-algorithm run is described with the new
template (`result-f5830d64`, inferred) — filed as #3224, since fixed (`methodsTextFrom`).
