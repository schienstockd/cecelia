# Cecelia package smoke tests — the suite body.
#
# Split out of runtests.jl (which keeps the preamble and wraps this in the one aggregating
# @testset). The split is a PERFORMANCE fix, not organisation: as a single 8k-line `@testset
# begin ... end`, the whole body was one top-level thunk that Julia lowered and compiled in full
# before running a single assertion — ~90s of the suite's ~200s, on top of ~99s of ordinary method
# compilation, for ~11s of actual test work. Behind an include it is ~194 small statements instead.
# Keep it that way: do not re-wrap this file in a `begin` block or a single outer @testset.


# ── Config helpers + release-bundle testsets ─────────────────────────
# 9 sections covering: Config resolver (dev↔prod coordination), version-stamp consistency across
# the four files that carry it, fixture-size ratchet (in-repo dir → 1 MB cap), python_bin_path /
# rscript_bin_path (resolved paths, not bare names, macOS-GUI PATH fallbacks), expand_user
# (portable leading-~, silent no-op on Windows without it), ensure_config_dir (safe to WRITE),
# and release-bundle integrity (SHA-256 sidecars on the update payload). Extracted from this
# file to keep it small enough to merge without EOF conflicts on every append.
#
# Three `joinpath(@__DIR__, "..", "..")` repo-root reaches rerouted through `pathof(Cecelia)`
# — @__DIR__ from `app/test/suite/` resolves one dir too shallow, same fix the earlier splits did.
include(joinpath(@__DIR__, "suite", "config.jl"))
include(joinpath(@__DIR__, "suite", "fixture_registry.jl"))   # fixtures.toml / NEEDS.toml say only what the data backs
# ── Model vaults + denoise + support-training testsets ─────────────────
# 13 sections covering the cellpose / coastal / denoise model-vault + training-workflow
# pipeline (resolvers, enumeration, denoise_model_names / _target, opticalFlow.trainSupportDenoise
# wiring, _support_short_movie_refusal, _support_temporal_window_advisory, SUPPORT param
# validator, _support_train_qc_findings, _denoise_qc_findings, cleanupImages.denoise +
# CoastalSegment dynamic Model options). Extracted from this file to keep it small enough to
# merge without EOF conflicts on every append. The extracted file loads inside this file's
# aggregating testset scope, so any helpers defined earlier in suite.jl are still in scope
# for the extracted fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "models_training.jl"))
include(joinpath(@__DIR__, "suite", "channel_advisory.jl"))   # channel-pick + denoise model advisories

# ── Cohort stages + guides + flow + CellposeSegment testsets ───────────
# 9 sections covering: cohort-stages vs cohort-metrics parity, guide catalogue name
# check (every guide names a real task), composite-half guide declaration,
# parse_temporal_scales, flow_dropped_metrics, flow_model_target, flow_training_qc_findings,
# and CellposeSegment spec dynamic Model options. Extracted from this file to keep it
# small enough to merge without EOF conflicts on every append. The extracted file loads
# inside this file's aggregating testset scope, so any helpers defined earlier in suite.jl
# are still in scope for the extracted fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "guides_and_flow.jl"))

# ── Python spawning + setup wizard + preview worker testsets ────────────
# Five sections covering the Python subprocess dispatch environment (custom-modules
# PYTHONPATH via config_dir(), OPENBLAS_NUM_THREADS bounds, task-workers widening under
# BOTH conditions), the first-launch config setup wizard (isolated CECELIA_DEV_DIR temp
# dir, setup_required + set_projects_dir! merge + reload), and the resident preview
# worker PYTHONPATH pin. Extracted from this file to keep it small enough to merge without
# EOF conflicts on every append. The extracted file loads inside this file's aggregating
# testset scope, so any helpers defined earlier in suite.jl are still in scope for the
# extracted fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "pyspawn.jl"))

# ── Log rail testsets ───────────────────────────────────────────
# Five sections pinning the pure halves of app/src/log_stream.jl: log_record's exception
# formatting, child log-line reassembly (level + traceback), the LogRing seq that makes a
# dropped WS frame detectable, the discipline that long-lived children reach the log rail
# (never fire-and-forget), and the log-sources <-> frontend chip-set contract. Extracted
# from this file to keep it small enough to merge without EOF conflicts on every append.
# The extracted file loads inside this file's aggregating testset scope, so any helpers
# defined earlier in suite.jl are still in scope for the extracted fragments (Julia
# includes are lexical).
include(joinpath(@__DIR__, "suite", "logging.jl"))

# ── Observer / MCP / LabArchives testsets ───────────────────────
# Five sections covering the in-app AI observer runner (Claude CLI argv, MCP config,
# spawn wrapping, registration state, shadow scope cleanup), the observer prompt-as-role
# contract (loop's own tools named here, shared MCP catalogue not restated), MCP
# connections enumeration, the LabArchives context sidecar (round-trip / gaps / briefing),
# and the AI observer session sidecar (tokens + turns + clear). Extracted from this file
# to keep it small enough to merge without EOF conflicts on every append. The extracted
# file loads inside this file's aggregating testset scope, so any helpers defined earlier
# in suite.jl are still in scope for the extracted fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "observer.jl"))
include(joinpath(@__DIR__, "suite", "claude_auth.jl"))

# ── Model + storage + observer-state testsets ─────────────────────────
# 11 sections covering: create project + image, per-image rating (good / caution), REPL /
# notebook data-access surface (Observer Phase 2 foundation), run log (open→close + reaping),
# session briefing + all_qc_docs, lockfile guard, atomic commit_state! (concurrent-registration
# safety), durable state writes, state_file derivation, and resolve_value_name (the defaultOnly
# half of R's cciaImage$valueNames). Extracted from this file to keep it small enough to merge
# without EOF conflicts on every append. The extracted file loads inside this file's
# aggregating testset scope, so any helpers defined earlier in suite.jl are still in scope
# (lexical include).
include(joinpath(@__DIR__, "suite", "model.jl"))
# ── Lab-log + param-validation testsets ────────────────────────────────
# Per-project append-only lab log (read/append/dismiss + auto [Cecelia] activity digest capture)
# and task-dispatch param validation. Extracted from this file to keep it small enough to merge
# without EOF conflicts on every append. The extracted file loads inside this file's aggregating
# testset scope, so any helpers defined earlier in suite.jl are still in scope for the extracted
# fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "lablog_and_validation.jl"))

# ── meta accessors + axis gating + branching + anisotropy testsets ──────
# Five sections covering the typed meta_int / meta_float / meta_str accessors' contract,
# Axis gating (img_axes + task_applies), per-param requires.axes (smooth's temporal
# controls), Branching spec (µm keys, anisotropy sources, copy budget), and Anisotropy
# µm→px conversion. Extracted from this file to keep it small enough to merge without EOF
# conflicts on every append. The extracted file loads inside this file's aggregating
# testset scope, so any helpers defined earlier in suite.jl are still in scope for the
# extracted fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "meta_and_branching.jl"))

# ── QC + AF correction + channel-index resolver testsets ──────────
# Five sections covering Smoothing QC (photon-limited zeros / clipping), AF correction QC
# (retired exemption + per-channel plumbing), the every-QC-finding-carries-the-GUI-fields
# ratchet (walkdir over app/src/*), the channel names -> indices resolver (one resolver,
# 6-drift closure), and AF params being just channels. Extracted from this file to keep
# it small enough to merge without EOF conflicts on every append. The extracted file loads
# inside this file's aggregating testset scope, so any helpers defined earlier in suite.jl
# are still in scope for the extracted fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "qc_af.jl"))

# ── Spatial + neighbours + region-clustering testsets ─────────────────
# Six sections covering Cohort metrics (branching anisotropy), cellNeighbours QC findings,
# aggregate DBSCAN ids, cellContacts target-name sanitisation, neighbourStats spec, and
# clustRegions spec. Extracted from this file to keep it small enough to merge without EOF
# conflicts on every append. The extracted file loads inside this file's aggregating testset
# scope, so any helpers defined earlier in suite.jl are still in scope for the extracted
# fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "spatial_neighbours.jl"))
include(joinpath(@__DIR__, "suite", "region_lens_query.jl"))   # lens → region query helpers (LENS_QUERY_PLAN)
include(joinpath(@__DIR__, "suite", "result_review_preceded.jl"))
include(joinpath(@__DIR__, "suite", "aggregate_runs_boundaries.jl"))

# ── ROI discovery + reviews (docs/todo/ROI_TRIAGE_PLAN.md) ─────────────
include(joinpath(@__DIR__, "suite", "rois.jl"))
include(joinpath(@__DIR__, "suite", "rois_zclamp.jl"))
include(joinpath(@__DIR__, "suite", "spatial_pattern.jl"))
include(joinpath(@__DIR__, "suite", "stratified_null.jl"))
include(joinpath(@__DIR__, "suite", "proximity_profile.jl"))
include(joinpath(@__DIR__, "suite", "region_edge.jl"))
include(joinpath(@__DIR__, "suite", "region_edge_axis.jl"))
include(joinpath(@__DIR__, "suite", "region_edge_segmentations.jl"))
include(joinpath(@__DIR__, "suite", "result_review_old_edge_outline.jl"))
include(joinpath(@__DIR__, "suite", "result_review_edge_stale_ns.jl"))
include(joinpath(@__DIR__, "suite", "result_review_region_edge_text.jl"))
include(joinpath(@__DIR__, "suite", "proximity_waves.jl"))
include(joinpath(@__DIR__, "suite", "result_review_edge_profile_stale_ns.jl"))
include(joinpath(@__DIR__, "suite", "edge_profile.jl"))
include(joinpath(@__DIR__, "suite", "edge_profile_channels.jl"))   # one marker on every pooled image
include(joinpath(@__DIR__, "suite", "plot_quantity_every_image.jl"))   # a measure's kind, from every image
include(joinpath(@__DIR__, "suite", "proximity_single_population.jl"))
include(joinpath(@__DIR__, "suite", "proximity_reference_superset.jl"))

# ── Task spec + repeatable-group + param-defaults testsets ─────────────
# Six sections covering every slider (int/float) can reach its own max and default, a
# second model group is not born a copy of the first, coastal forwards every top-level
# spec param to its runner, an int param never declares a fractional step, a repeatable
# group's run order is resolved into the group, and a group's two sets of defaults agree.
# Extracted from this file to keep it small enough to merge without EOF conflicts on every
# append. The extracted file loads inside this file's aggregating testset scope, so any
# helpers defined earlier in suite.jl are still in scope for the extracted fragments
# (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "specs_and_params.jl"))

# ── Plot specs + canvas + spatial-graph + neighbourStats-QC testsets ──────
# Seven sections covering plot specs live on the page that EXPLORES (not DEFINES), plot
# spec groupByOptions name current columns, every canvas host offers Close all, summary
# canvas is set-scoped / gating canvas is image-scoped, interaction matrix aggregates with
# NO population targets, spatial graph path accessor + discovery, and neighbourStats QC
# findings. Extracted from this file to keep it small enough to merge without EOF conflicts
# on every append. The extracted file loads inside this file's aggregating testset scope,
# so any helpers defined earlier in suite.jl are still in scope for the extracted fragments
# (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "plot_specs.jl"))

include(joinpath(@__DIR__, "suite", "task_machinery.jl"))

# ── Task pure-helper testsets (calibration + copy) ───────────────────
# Eight sections covering pure task helpers that carry calibration/provenance metadata
# forward: CropImage, ZProject, TProject (inherit source calibration), BinImage (rescales
# by factor), ResampleZ (rewrites SizeZ), Register (stacks channels across cycles),
# CopyImage (calibration + provenance), and the CopyImage copy-tree helper. Extracted
# from this file to keep it small enough to merge without EOF conflicts on every append.
# The extracted file loads inside this file's aggregating testset scope, so any helpers
# defined earlier in suite.jl are still in scope for the extracted fragments (Julia
# includes are lexical).
include(joinpath(@__DIR__, "suite", "calibration_helpers.jl"))
include(joinpath(@__DIR__, "suite", "copy_image_ome_xml.jl"))   # a copy keeps the store-root OME-XML
include(joinpath(@__DIR__, "suite", "split_tissues.jl"))


# ── Plugin testsets ────────────────────────────────────────────────────────
# ~15 testsets covering plugin layout / enumeration, manifest + versioning, contributions,
# bundled examples, module staleness, fun_name precedence, custom-module load order,
# shipped examples end-to-end, points-import path, install/remove (P2), resource-pool mapping,
# live pool limit + status snapshot, and the custom-module reload prune. Extracted from this file
# to keep it small enough to merge without EOF conflicts on every append.
# The extracted file loads inside this file's aggregating testset scope, so any helpers defined
# earlier in suite.jl are still in scope for the plugin fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "plugins.jl"))
# API process and task runner agree on the handler a fun_name runs; no plugin deleted under work.
include(joinpath(@__DIR__, "suite", "plugins_runner_parity.jl"))
include(joinpath(@__DIR__, "suite", "shared_task_struct.jl"))
include(joinpath(@__DIR__, "suite", "module_file_fixture.jl"))        # used by the six below
include(joinpath(@__DIR__, "suite", "shared_module_helper.jl"))
include(joinpath(@__DIR__, "suite", "result_review_helper_other_signature.jl"))
include(joinpath(@__DIR__, "suite", "result_review_helper_copied_then_edited.jl"))
include(joinpath(@__DIR__, "suite", "result_review_constant_names_function.jl"))
include(joinpath(@__DIR__, "suite", "result_review_hand_dropped_sibling_helper.jl"))
include(joinpath(@__DIR__, "suite", "result_review_helper_own_folder.jl"))
include(joinpath(@__DIR__, "suite", "stale_module_older_mtime.jl"))   # RESULT-REVIEW result-0479921d


# ── Dispatch + param validation — ClustTracks (clustTracks.cluster, set-scope) ───

# ── Image + data-model round-trip testsets ─────────────────────────────
# 12 testsets covering: legacy `kind` silently ignored on load, image status/attr round-trip,
# task-subdir housekeeping, branch labels round-trip, reserved value_name suffixes, per-image
# user flags (included / note / rating), per-task funParams memory (R moduleFunParams parity),
# versioned channel names, destructive ops, boundary contract (real module fn end-to-end),
# storage reclaim, and analysis reset. Extracted from this file to keep it small enough to merge
# without EOF conflicts on every append. The extracted file loads inside this file's aggregating
# testset scope, so any helpers defined earlier in suite.jl are still in scope (lexical include).
include(joinpath(@__DIR__, "suite", "image_model.jl"))
# ── Per-run delete — run-kind coverage ratchet, drop_obsm, list → delete round trip ──
include(joinpath(@__DIR__, "suite", "analysis_runs.jl"))
include(joinpath(@__DIR__, "suite", "segmentation_qc.jl"))   # a segmentation's QC records follow its rename
# ── Scheduler + task-execution testsets ────────────────────────────────
# 10 testsets covering: TaskJob target sum type, task crash tee'd into per-image log,
# cancelled run banking, submitter-release on error-path throw, terminal task-rail replay,
# scheduler timing stamps, work-start timing, set expansion + rename, sink-agnostic
# execute_task, and the detached task runner. Extracted from this file to keep it small
# enough to merge without EOF conflicts on every append. The extracted file loads inside
# this file's aggregating testset scope, so any helpers defined earlier in suite.jl are
# still in scope for the scheduler fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "scheduler_tests.jl"))
# ── Chain testsets ────────────────────────────────────────────────────────
# 25+ testsets covering template round-trip, validation, run, resume, fault isolation,
# picnic-node policies, event bus, resource pools, pipelining and the headless entry point.
# Extracted from this file to keep it small enough to merge without EOF conflicts on every append.
# The extracted file loads inside this file's aggregating testset scope, so any helpers defined
# earlier in suite.jl are still in scope for the chain fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "chain.jl"))
include(joinpath(@__DIR__, "suite", "chain_manual.jl"))
include(joinpath(@__DIR__, "suite", "chain_after_live.jl"))   # "Queue after": wait for a run already going
include(joinpath(@__DIR__, "suite", "chain_after_live_sweep_early_review.jl"))
include(joinpath(@__DIR__, "suite", "chain_after_live_peer_process.jl"))
include(joinpath(@__DIR__, "suite", "gate_manual.jl"))
include(joinpath(@__DIR__, "suite", "gate_overlays.jl"))   # a gate-plot layer from another image / segmentation
include(joinpath(@__DIR__, "suite", "channel_names_dotted.jl"))   # a dotted channel name is a name, not an aggregate
# Gating + statistics QC and the chain's end-of-run cohort QC (CECELIA_STRUCTURE_PLAN rank 8).
include(joinpath(@__DIR__, "suite", "structure_qc.jl"))
include(joinpath(@__DIR__, "suite", "result_review_stats_floor.jl"))
include(joinpath(@__DIR__, "suite", "result_review_smooth_sparse_note.jl"))
include(joinpath(@__DIR__, "suite", "result_review_stats_ties.jl"))
include(joinpath(@__DIR__, "suite", "result_review_channel_fallback_case.jl"))
include(joinpath(@__DIR__, "suite", "result_review_channel_fallback_steal.jl"))
include(joinpath(@__DIR__, "suite", "result_review_stats_floor_pair.jl"))
include(joinpath(@__DIR__, "suite", "result_review_pop_run_at.jl"))
include(joinpath(@__DIR__, "suite", "result_review_stats_smallest_pairs.jl"))
include(joinpath(@__DIR__, "suite", "stats_letters_and_ladder.jl"))
include(joinpath(@__DIR__, "suite", "stats_paired.jl"))
include(joinpath(@__DIR__, "suite", "chain_from_history.jl"))
include(joinpath(@__DIR__, "suite", "result_review_hmm_sibling.jl"))
include(joinpath(@__DIR__, "suite", "chain_preflight.jl"))
include(joinpath(@__DIR__, "suite", "branch_network_not_the_maker.jl"))
include(joinpath(@__DIR__, "suite", "applied_track_edits.jl"))   # hand edits a tracking run would replace; its helpers serve the others
include(joinpath(@__DIR__, "suite", "result_review_track_edits_all_cells.jl"))
include(joinpath(@__DIR__, "suite", "result_review_track_edits_pop_spelling.jl"))
include(joinpath(@__DIR__, "suite", "result_review_track_edits_rename.jl"))
include(joinpath(@__DIR__, "suite", "result_review_track_edits_one_by_one.jl"))
include(joinpath(@__DIR__, "suite", "result_review_track_edits_remeasured.jl"))
include(joinpath(@__DIR__, "suite", "result_review_track_edits_failed_run.jl"))
include(joinpath(@__DIR__, "suite", "result_review_track_edits_rename_leftover.jl"))
include(joinpath(@__DIR__, "suite", "chain_replay.jl"))
# The draft Methods section: set / chain-run scopes (ai/methods_report.jl).
include(joinpath(@__DIR__, "suite", "methods_report.jl"))
include(joinpath(@__DIR__, "suite", "result_review_unstamped_later_run.jl"))
include(joinpath(@__DIR__, "suite", "result_review_old_track_shares.jl"))
include(joinpath(@__DIR__, "suite", "result_review_chain_own_corrections.jl"))
include(joinpath(@__DIR__, "suite", "result_review_stopped_reseg.jl"))
include(joinpath(@__DIR__, "suite", "result_review_region_diversity_since.jl"))
include(joinpath(@__DIR__, "suite", "result_review_cluster_split_note.jl"))
include(joinpath(@__DIR__, "suite", "result_review_hmm_old_tracks.jl"))
include(joinpath(@__DIR__, "suite", "result_review_correct_after_stop.jl"))
include(joinpath(@__DIR__, "suite", "result_review_corrected_set_renamed.jl"))
include(joinpath(@__DIR__, "suite", "result_review_chain_record_cite.jl"))
include(joinpath(@__DIR__, "suite", "result_review_stopped_retrack.jl"))
include(joinpath(@__DIR__, "suite", "result_review_deleted_set_corrections.jl"))
include(joinpath(@__DIR__, "suite", "result_review_methods_partial_input.jl"))
include(joinpath(@__DIR__, "suite", "chain_from_history_partial_input.jl"))
include(joinpath(@__DIR__, "suite", "result_review_methods_input_spread.jl"))
include(joinpath(@__DIR__, "suite", "result_review_methods_group_entries.jl"))
# A chain run as an RO-Crate (Workflow Run Crate 0.5): the profile's MUST list (ai/ro_crate.jl).
include(joinpath(@__DIR__, "suite", "ro_crate.jl"))
# Run log: inputs read, output replaced, archive past the cap (app/src/run_log.jl → *What it read* / *Archive*).
include(joinpath(@__DIR__, "suite", "run_log_provenance.jl"))
# …and its follow-ups: re-measure `replaces`, format number, custom weights, raw source check.
include(joinpath(@__DIR__, "suite", "run_log_followups.jl"))
include(joinpath(@__DIR__, "suite", "correction_output_name.jl"))   # a label correction names the set it corrected
include(joinpath(@__DIR__, "suite", "correction_replaces_any_maker.jl"))   # …and replaces it, whoever made it
include(joinpath(@__DIR__, "suite", "run_checks.jl"))   # which outputs a user can tick, and when a tick lapses
include(joinpath(@__DIR__, "suite", "run_checks_same_id.jl"))   # …when runs share a task id
include(joinpath(@__DIR__, "suite", "run_checks_renamed_set.jl"))   # …when a set took a deleted one's name
include(joinpath(@__DIR__, "suite", "run_checks_renamed_running.jl"))   # …or a name a running segmentation writes
include(joinpath(@__DIR__, "suite", "run_checks_noop_restart.jl"))   # …when a restart changed nothing
include(joinpath(@__DIR__, "suite", "run_record_fields.jl"))
include(joinpath(@__DIR__, "suite", "kept_analysis.jl"))
include(joinpath(@__DIR__, "suite", "module_code_record.jl"))
# A plugin step hashes every plugin's shared python/ (all on PYTHONPATH).
include(joinpath(@__DIR__, "suite", "plugin_shared_python_hash.jl"))
include(joinpath(@__DIR__, "suite", "gate_history.jl"))
# Reuse unchanged steps: a chain node marked reused instead of dispatched (tasks/chain/reuse.jl).
include(joinpath(@__DIR__, "suite", "chain_reuse.jl"))
include(joinpath(@__DIR__, "suite", "run_usage.jl"))   # `usage`: peak memory, host, cluster accounting



# ── Typed-params + label_props round-trip testsets ──────────────────────
# 10+ testsets: BayesianTracking + TrackMeasures param validation, Labels field round-trip,
# CompositeTask spec load, $include fragment resolution, label_props field round-trip,
# Param validation (AfCorrect group / DriftCorrect), Versioned helpers, LabelProps reader
# via HDF5.jl, LabelProps writer (add_obs / save! — the chain write path), Julia ↔ Python
# reader parity (the duplication safety net), and track-measures numeric cross-check vs
# celltrackR. Extracted from this file to keep it small enough to merge without EOF conflicts
# on every append. The extracted file loads inside this file's aggregating testset scope,
# so any helpers defined earlier in suite.jl are still in scope (lexical include).
include(joinpath(@__DIR__, "suite", "labelprops.jl"))
# ── Gating engine + population manager testsets ────────────────────────
# 8 sections covering: gating engine (transforms + gates + density), population manager
# (paths / tree / persistence), re-parenting (move_pop!), pop UIDs (stable id every outside
# reference points at), retired UIDs (MULTI_POP_TRACKING_ORPHANS_PLAN P2), del_children!
# (prune BELOW without dropping the pop), and boolean populations (Decision 16 — a pop defined
# by combining OTHER pops). Extracted from this file to keep it small enough to merge without
# EOF conflicts on every append. The extracted file loads inside this file's aggregating
# testset scope, so any helpers defined earlier in suite.jl are still in scope (lexical).
include(joinpath(@__DIR__, "suite", "gating.jl"))
include(joinpath(@__DIR__, "suite", "split_gates.jl"))
include(joinpath(@__DIR__, "suite", "hist_gates.jl"))
include(joinpath(@__DIR__, "suite", "valley_outlier.jl"))
include(joinpath(@__DIR__, "suite", "range_ends_overlap.jl"))
include(joinpath(@__DIR__, "suite", "rename_non_ascii.jl"))
include(joinpath(@__DIR__, "suite", "range_ends_fixed_end.jl"))
include(joinpath(@__DIR__, "suite", "range_ends_flags.jl"))
include(joinpath(@__DIR__, "suite", "follow_rule.jl"))
include(joinpath(@__DIR__, "suite", "follow_rule_no_cloud.jl"))
# ── Population types + cluster/region + spatial obs testsets ─────────────
# 10 sections covering GATING_POP_TYPES, img_has_value_name, clust/trackclust pop types,
# region pop type (spatial regions), contact_matrix, region pop auto-share, bare
# cluster/region pops, clustfeatures sidecar, spatial obs measures are numeric, and
# region 'other' column skipped when all-zero. Extracted from this file to keep it small
# enough to merge without EOF conflicts on every append. The extracted file loads inside
# this file's aggregating testset scope, so any helpers defined earlier in suite.jl are
# still in scope for the extracted fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "pop_types.jl"))
include(joinpath(@__DIR__, "suite", "pop_type_registry.jl"))

# ── Filter-pop + compound + FilterFun/FilterCondition testsets ──────────
# Five sections covering region composition column naming, compound filter populations
# (Decision 15 AND-ed conditions), FilterFun + FilterCondition boundary coercion + JSON
# round-trip, recompute! degrades to empty on missing filter/gate column, and
# the category colour rule + population labels. Extracted from this file to keep it small
# enough to merge without EOF conflicts on every append. The extracted file loads inside
# this file's aggregating testset scope, so any helpers defined earlier in suite.jl are
# still in scope for the extracted fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "filter_pop.jl"))

# ── Population pickers + resolve_pop_type testsets ───────────────────
# Six sections covering plot population picker (plot_pop_types / plot_population_groups),
# popScope population picker, population accepts allow-list + category tags, branch
# pop_type wiring, ensure_filter_pop! auto-created population, and resolve_pop_type +
# pop_namespace (mixed-type pickers). Extracted from this file to keep it small enough to
# merge without EOF conflicts on every append. The extracted file loads inside this file's
# aggregating testset scope, so any helpers defined earlier in suite.jl are still in scope
# for the extracted fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "pop_pickers.jl"))

# ── pop_df_multi membership over real H5AD (equals per-type pop_df; unknown refs skip cleanly) ──
# ── pop_df_multi + tracked_pop_parents + cluster-share testsets ────────────
# Three sections covering pop_df_multi integration (KDIeEm), tracked_pop_parents (no
# _tracked row that copies a deeper one), and cluster pop auto-share (co-clustered
# value_names). Extracted from this file to keep it small enough to merge without EOF
# conflicts on every append. The extracted file loads inside this file's aggregating
# testset scope, so any helpers defined earlier in suite.jl are still in scope for the
# extracted fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "pop_df_multi_share.jl"))
include(joinpath(@__DIR__, "suite", "request_cancel.jl"))

# ── Gating engine: recompute, membership, filtered (tracked) pops ─────────
# ── Gate + centroids + spatial-gate-units testsets ────────────────────
# Four sections covering recompute! + cells_in_pop, explicit-label (pick selection)
# membership, scale_centroids! maps each axis by name, and spatial gate units. Extracted
# from this file to keep it small enough to merge without EOF conflicts on every append.
# The extracted file loads inside this file's aggregating testset scope, so any helpers
# defined earlier in suite.jl are still in scope for the extracted fragments (Julia
# includes are lexical).
include(joinpath(@__DIR__, "suite", "gate_centroids.jl"))
include(joinpath(@__DIR__, "suite", "figures.jl"))

# ── pop_df(centroids=…): coordinates without naming the columns ────────────
# `pop_df` is the primary accessor for population data (docs/POPULATION.md) — a caller should never
# have to know which centroid columns exist (they differ per segmentation) or convert units by hand.
# ── pop_df core testsets ───────────────────────────────────────────
# Nine sections covering the pop_df read path: centroids (KDIeEm), pooling + dedup,
# drop_na, track_id dedup key, live _tracked (derived filter), reserved pop names,
# cache auto-invalidation, integration (KDIeEm), labels honours the value_name prefix.
# Extracted from this file to keep it small enough to merge without EOF conflicts on
# every append. The extracted file loads inside this file's aggregating testset scope,
# so any helpers defined earlier in suite.jl are still in scope for the extracted
# fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "pop_df.jl"))
include(joinpath(@__DIR__, "suite", "gating_membership_cache.jl"))
include(joinpath(@__DIR__, "suite", "pop_plot_cols.jl"))

# ── resolve_pops: cached, display-ready per-pop membership (napari points overlay) ──
# ── resolve_pops + labels + track-table + pop_df:track testsets ─────────
# Six sections covering resolve_pops (KDIeEm), resolve_pops has_tracks (data flag),
# has_tracks attribution guard, labels pop_type + count (KDIeEm), track table helpers,
# and pop_df :track (KDIeEm B). Extracted from this file to keep it small enough to
# merge without EOF conflicts on every append. The extracted file loads inside this
# file's aggregating testset scope, so any helpers defined earlier in suite.jl are still
# in scope for the extracted fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "resolve_labels.jl"))
include(joinpath(@__DIR__, "suite", "gating_stamp_large_map.jl"))   # RESULT-REVIEW result-9e123c3f

# ── summary-plot aggregation (server-side; pop_df → bins / freq counts) ────
# ── plot_summary_data + motion + uns + anisotropy testsets ─────────────
# Four sections covering plot_summary_data (KDIeEm B), motion dimensionality detection
# (2D vs 3D), uns reader (anisotropy grid), and anisotropy notebook readouts. Extracted
# from this file to keep it small enough to merge without EOF conflicts on every append.
# The extracted file loads inside this file's aggregating testset scope, so any helpers
# defined earlier in suite.jl are still in scope for the extracted fragments (Julia
# includes are lexical).
include(joinpath(@__DIR__, "suite", "summary_motion.jl"))
include(joinpath(@__DIR__, "suite", "track_measures_settings.jl"))   # reuse, approach in 2D
include(joinpath(@__DIR__, "suite", "result_review_approach_old_record.jl"))   # uses its fixture copy
include(joinpath(@__DIR__, "suite", "result_review_measures_recalibrated.jl"))   # uses its fixture copy
include(joinpath(@__DIR__, "suite", "result_review_approach_recalibrated.jl"))   # uses its fixture copy
include(joinpath(@__DIR__, "suite", "result_review_approach_skipped_target.jl"))   # uses its fixture copy
include(joinpath(@__DIR__, "suite", "result_review_track_dims_text.jl"))
include(joinpath(@__DIR__, "suite", "result_review_track_dims_short_tracks.jl"))
include(joinpath(@__DIR__, "suite", "spatial_graph_knn.jl"))   # RESULT-REVIEW result-be985135: directed kNN edges

# ── Branch value_names are NOT label_props value_names ────────────────────────────────────────
# Branching runs on a SEGMENTATION, which need not have a per-cell measurement table: an SHG
# collagen mask is skeletonised but never measured, so it lives in `labels`/`branch_labels`
# while `label_props` holds only the measured cell segmentations. Enumerating branch pops from
# `label_props` therefore found NOTHING — it looked for B__branch / T__branch and missed the
# SHG__branch that exists, so the branch picker came back empty. One image can carry several
# (SHG + DCs, per behaviourUbiTom3P.Rmd), so this is the plural case.
# ── plot suite testsets ────────────────────────────────────────────────
# 12 sections covering the plot family: branch/track value_names from sidecars, plot
# groupBy, plot percent, plot count (raw + proportion), plot raw (per-datapoint export),
# plot statUnit=image (per-image mean), plot matrix (heatmap: profile + crosstab), plot
# attribute grouping, plot_summary_data cross-image + multi-segmentation targets +
# helpers. Extracted from this file to keep it small enough to merge without EOF
# conflicts on every append. The extracted file loads inside this file's aggregating
# testset scope, so any helpers defined earlier in suite.jl are still in scope for the
# extracted fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "plots.jl"))
include(joinpath(@__DIR__, "suite", "result_review_hmm_gain_skip.jl"))
include(joinpath(@__DIR__, "suite", "plot_per_population.jl"))   # image totals + a value per another population
include(joinpath(@__DIR__, "suite", "run_qualified_labels.jl"))   # two runs never share a run label
include(joinpath(@__DIR__, "suite", "run_qualified_legacy.jl"))   # a legacy image beside a recorded run is two runs
include(joinpath(@__DIR__, "suite", "non_ascii_value_name.jl"))   # value-name prefixes strip by bytes
include(joinpath(@__DIR__, "suite", "region_area.jl"))   # region composition per mm² of region
include(joinpath(@__DIR__, "suite", "summary_channel_measure.jl"))   # a marker per population, by name
include(joinpath(@__DIR__, "suite", "branch_channel_names.jl"))   # the same on branch (skeleton) tables
include(joinpath(@__DIR__, "suite", "result_review_branch_default_name.jl"))
include(joinpath(@__DIR__, "suite", "pop_positions.jl"))   # the population positions plot read

# ── track_props: per-track aggregation (ports tracksInfo; cell→track properties) ──
# ── tracking + HMM testsets ────────────────────────────────────────────
# Five sections covering the tracking + HMM analysis pipeline: track_props (KDIeEm B),
# track_cell_measures, pop_df pop_type=track (KDIeEm B), HMM states + transitions, and
# HMM entry guards + transition state normalisation. Extracted from this file to keep
# it small enough to merge without EOF conflicts on every append. The extracted file
# loads inside this file's aggregating testset scope, so any helpers defined earlier in
# suite.jl are still in scope for the extracted fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "tracking_hmm.jl"))
include(joinpath(@__DIR__, "suite", "result_review_hmm_still_cell.jl"))
include(joinpath(@__DIR__, "suite", "result_review_hmm_sd_floor.jl"))
include(joinpath(@__DIR__, "suite", "result_review_hmm_state_numbers.jl"))
include(joinpath(@__DIR__, "suite", "result_review_hmm_skipped_division.jl"))
include(joinpath(@__DIR__, "suite", "result_review_hmm_skipped_overwrite.jl"))
include(joinpath(@__DIR__, "suite", "track_classes.jl"))
include(joinpath(@__DIR__, "suite", "result_review_pop_share_missing.jl"))

include(joinpath(@__DIR__, "suite", "ome_qc.jl"))
include(joinpath(@__DIR__, "suite", "clipped_cells.jl"))   # cells with clipped voxels, at measure time
include(joinpath(@__DIR__, "suite", "board_spec_pop_types.jl"))   # a board slot keeps a gate's stored family (#2945)
include(joinpath(@__DIR__, "suite", "ome_xml_units_legacy.jl"))   # per-axis spatial units, legacy root OME-XML
include(joinpath(@__DIR__, "suite", "import_bf2raw_run.jl"))
include(joinpath(@__DIR__, "suite", "drift_partial_timepoint.jl"))
include(joinpath(@__DIR__, "suite", "drift_motion_smoothed.jl"))   # fast motion the smoothing left in the movie
include(joinpath(@__DIR__, "suite", "acquisition_settings.jl"))
include(joinpath(@__DIR__, "suite", "result_review_z_order_overwritten_source.jl"))
include(joinpath(@__DIR__, "suite", "result_review_z_order_flip_cycle.jl"))
# the import probe's signal pass (photons, shared structure, drift) — ome_qc.jl is review-guarded
include(joinpath(@__DIR__, "suite", "acq_signal.jl"))
include(joinpath(@__DIR__, "suite", "channel_names_legacy_pick.jl"))   # RESULT-REVIEW repro: legacy Ch<n> picks
include(joinpath(@__DIR__, "suite", "channel_names_legacy_czi.jl"))   # RESULT-REVIEW repro: … on a legacy CZI
include(joinpath(@__DIR__, "suite", "channel_names_legacy_czi_renamed.jl"))   # RESULT-REVIEW repro: … renamed channel
include(joinpath(@__DIR__, "suite", "channel_names_legacy_pick_read.jl"))   # RESULT-REVIEW repro: … on the as_df read
include(joinpath(@__DIR__, "suite", "channel_names_legacy_register.jl"))   # RESULT-REVIEW repro: … on a register output
include(joinpath(@__DIR__, "suite", "channel_names_zen_ch_style.jl"))   # RESULT-REVIEW repro: ZEN names kept without acquisition settings
include(joinpath(@__DIR__, "suite", "track_level_shares_pooled.jl"))   # RESULT-REVIEW repro: absent HMM level = 0 share
include(joinpath(@__DIR__, "suite", "track_bouts.jl"))                  # stretches of a flag or level, their columns and survival curve
include(joinpath(@__DIR__, "suite", "contact_partners.jl"))             # the record of who a cell was in contact with, and the mesh route's
include(joinpath(@__DIR__, "suite", "bout_duration.jl"))                # survival curves of them (uses _bout_image from track_bouts.jl)
include(joinpath(@__DIR__, "suite", "track_events.jl"))                 # a track before, during and after a bout
include(joinpath(@__DIR__, "suite", "contact_events.jl"))               # the plot of them (uses _bout_image from track_bouts.jl)
include(joinpath(@__DIR__, "suite", "result_review_contact_events_paired_tracks.jl"))
include(joinpath(@__DIR__, "suite", "result_review_contact_events_one_image_n.jl"))
include(joinpath(@__DIR__, "suite", "result_review_contact_events_shared_images.jl"))
include(joinpath(@__DIR__, "suite", "acq_camera_unlisted.jl"))   # RESULT-REVIEW repro: a camera's unlisted channels
# test-acquisition check over a set (acq_check.jl): seeded facts, each rule firing and not
include(joinpath(@__DIR__, "suite", "acq_check.jl"))
# the experiment design record + grid (experiment_design.jl): one design per set, history, placement
include(joinpath(@__DIR__, "suite", "experiment_design.jl"))
# where a set's images came from (data_source.jl): record, precedence, import suggestions, derived images
include(joinpath(@__DIR__, "suite", "data_source.jl"))
include(joinpath(@__DIR__, "suite", "acq_check_ramp_missing.jl"))
include(joinpath(@__DIR__, "suite", "acq_check_ramp_compare.jl"))
include(joinpath(@__DIR__, "suite", "acq_check_ramp_partial.jl"))
include(joinpath(@__DIR__, "suite", "acq_check_ramp_autohv.jl"))
include(joinpath(@__DIR__, "suite", "acq_check_boundaries.jl"))
include(joinpath(@__DIR__, "suite", "acq_check_sampling.jl"))
# claim recital S0/S1 (claim_checks.jl): seeded faults, each with a clean twin
include(joinpath(@__DIR__, "suite", "claim_checks.jl"))
include(joinpath(@__DIR__, "suite", "claim_checks_coverage.jl"))
include(joinpath(@__DIR__, "suite", "claim_checks_design.jl"))
# Find leads, the engine (leads.jl): planted and shuffled tables, the refusals, one project read
include(joinpath(@__DIR__, "suite", "leads.jl"))
include(joinpath(@__DIR__, "suite", "result_review_leads_shared_cells.jl"))
include(joinpath(@__DIR__, "suite", "result_review_leads_tracked_key.jl"))
include(joinpath(@__DIR__, "suite", "result_review_leads_partly_tracked.jl"))
include(joinpath(@__DIR__, "suite", "result_review_leads_match_depth.jl"))
include(joinpath(@__DIR__, "suite", "result_review_leads_class_gate.jl"))
include(joinpath(@__DIR__, "suite", "result_review_leads_class_threshold.jl"))
include(joinpath(@__DIR__, "suite", "result_review_leads_gate_that_differs.jl"))
include(joinpath(@__DIR__, "suite", "result_review_claim_same_source.jl"))
include(joinpath(@__DIR__, "suite", "result_review_claim_mixed_cycles.jl"))
include(joinpath(@__DIR__, "suite", "result_review_custom_v3_checkpoint_cite.jl"))
include(joinpath(@__DIR__, "suite", "result_review_even_frames_cite.jl"))
include(joinpath(@__DIR__, "suite", "cohort_categorical.jl"))
include(joinpath(@__DIR__, "suite", "cohort_metric_versions.jl"))
include(joinpath(@__DIR__, "suite", "cohort_run_setup.jl"))
include(joinpath(@__DIR__, "suite", "qc_profile.jl"))
include(joinpath(@__DIR__, "suite", "import_finding_text.jl"))
include(joinpath(@__DIR__, "suite", "result_review_ome_xml_unit.jl"))
include(joinpath(@__DIR__, "suite", "result_review_first_gap.jl"))
include(joinpath(@__DIR__, "suite", "uniform_interval_boundaries.jl"))
include(joinpath(@__DIR__, "suite", "steady_interval.jl"))
include(joinpath(@__DIR__, "suite", "result_review_missing_thet.jl"))
include(joinpath(@__DIR__, "suite", "result_review_paused_interval.jl"))
include(joinpath(@__DIR__, "suite", "result_review_rounded_declared_interval.jl"))
include(joinpath(@__DIR__, "suite", "result_review_legacy_declared_interval.jl"))
include(joinpath(@__DIR__, "suite", "source_timing_ims.jl"))

include(joinpath(@__DIR__, "suite", "vn_pilot_writer.jl"))
include(joinpath(@__DIR__, "suite", "viewer_cache.jl"))
# HPC P1: site/profile/project settings, the network→hpc pool migration, ssh/rsync resolvers and
# the connection test (live part skips without CECELIA_HPC_TEST_HOST). docs/todo/HPC_PLAN.md.
include(joinpath(@__DIR__, "suite", "hpc.jl"))
include(joinpath(@__DIR__, "suite", "hpc_remote.jl"))
include(joinpath(@__DIR__, "suite", "hpc_pbs.jl"))

# ── Every directory whose params a USER actually sees ─────────────────────────────────────────
#
# All three copy testsets below walk THIS list. They each used to hardcode `src/tasks`, which
# exempted the custom-module examples — 7 tips, every one breaking the no-trailing-period rule,
# in the very file people COPY to write a drop-in module. Those specs are loaded by
# `load_custom_modules!` and rendered by the same `ParamRenderer`, so they are task specs that
# happen to live in `docs/`. Missing directories are skipped, so a trimmed checkout is fine.
#
# `app/src/plotDefinitions/` is deliberately NOT here, and the distinction is worth keeping
# straight: those files have a `params` array of the same SHAPE, but it is a defaults bag, not a
# form. Its only consumer is `SummaryPanel.vue` —
#     `props.spec.params?.find(p => p.key === k)?.default ?? d`
# — which reads `default` and nothing else. A `label` or `tip` there renders to nobody, so
# requiring one would have produced nine strings that look maintained and reach no user. The
# controls a user really operates for those plots are hand-rolled in the SFC, and the frontend
# ratchet already covers them. (The top-level `spec.label` IS rendered, in the plot picker, and
# is unchecked — a small, separate gap; don't fix it by dragging the whole directory in here.)
spec_dirs() = filter(isdir, [
    joinpath(dirname(dirname(pathof(Cecelia))), "src", "tasks"),
    joinpath(dirname(dirname(dirname(pathof(Cecelia)))), "docs", "examples", "custom-modules"),
    # Plugin examples are shipped, installable task specs rendered by the same `ParamRenderer` — and
    # they are what a plugin author COPIES, so a mistake here propagates. They were outside every
    # copy ratchet until plugins existed.
    joinpath(dirname(dirname(dirname(pathof(Cecelia)))), "docs", "examples", "plugins"),
])
# Walk every spec, yielding (label-for-messages, parsed spec) so a failure names a findable file.
# The label carries the containing directory — `tasks/x.json` vs `plotDefinitions/x.json` — because
# base names collide across surfaces (`track_measures.json` exists in both).
function each_spec(visit)
    for dir in spec_dirs(), (root, _, files) in walkdir(dir), fname in files
        endswith(fname, ".json") || continue
        # `plotDefinitions/` is excluded STRUCTURALLY, not by leaving one path off `spec_dirs`. Its
        # files carry a `params` array of the same shape, but it is a defaults bag read only for
        # `default` — a `tip` there renders to nobody (see the note above `spec_dirs`). The
        # positional version held only while every such directory happened to sit outside the listed
        # roots; adding `docs/examples/plugins`, which contains one, immediately broke it.
        basename(root) == "plotDefinitions" && continue
        spec = try JSON3.read(read(joinpath(root, fname), String)) catch; continue end
        spec isa AbstractDict || continue
        visit(basename(root) * "/" * fname, spec)   # "/" on every OS, so allow-lists match on Windows
    end
end

# ── UI copy budget: task-spec `tip` fields ────────────────────────────────────────────────────
#
# The enforceable half of `docs/ui/COPY.md`, for the surface Julia owns.
# A `tip` renders as a tooltip on the task form, so it carries the same bar as any other tooltip:
# one line, under 90 characters, no second sentence explaining itself. This lives here rather than
# in the frontend suite because task specs are backend files and the frontend never holds a copy.
#
# 56 of 175 tips had drifted past the budget (worst: 332 chars, three sentences on a form field)
# before this existed. An exact allow-list, not a count — a count silently permits swapping one
# violation for another. Before adding an entry, check whether the fact belongs in a `docs/` file:
# that was true of every tip the sweep shortened.
# ── Numeric param RANGES have to be plausible ─────────────────────────────────────────────────
#
# `min`/`max` are enforced (`_validate_leaf`) and rendered as the slider's travel, so a bound that
# was never thought about does two things: it makes the useful part of the slider a few pixels
# wide, and it lets one drag start a run nobody wants. Several were plainly copy-pasted — a cell
# **surface distance** and a "min cells" count both ran to **1000** (a cell is ~10 µm, so 1000 µm
# is 100 cell diameters; an aggregate of 1000 cells is an organ), and `nPermutations` reached
# 100 000, hours of compute one drag away.
#
# The check is a RATIO, not a table of blessed numbers: a table would just restate the JSON and
# would need editing every time a default legitimately moves. `max / default` is the tell for a
# bound nobody chose — a sane range puts the default somewhere you can reach, so a max fifty times
# the default means the default is pinned to the far left of the travel. The worst honest ratio in
# the tree is 20 (`minCells` 5→100), so 50 leaves real headroom while catching every case above.
# ── Task-spec ratchets + copy-style testsets ─────────────────────
# 11 sections pinning the task-spec surface: numeric param ranges, tips stay short,
# handler fallback contract, every field declared+documented, optionsFrom picker source,
# showIf conditions name existing param, segmentation reads SEGMENTATIONS, labels picker
# gates only when task needs the MASK, every param carries a tip, spec copy house style,
# and run_stats. Extracted from this file to keep it small enough to merge without EOF
# conflicts on every append. The extracted file loads inside this file's aggregating
# testset scope, so any helpers defined earlier in suite.jl are still in scope for the
# extracted fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "task_spec_ratchets.jl"))

# ── Segmentation testset ────────────────────────────────────────────────
# One big testset for algorithm-agnostic segmentation.jl + the live_outputs trait — plus the
# out-of-testset `_BadLiveTask` struct declaration it depends on. Extracted from this file to keep
# it small enough to merge without EOF conflicts on every append. The extracted file loads inside
# this file's aggregating testset scope, so any helpers defined earlier in suite.jl are still in
# scope for the segmentation fragment (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "segmentation.jl"))
# ── Label import ─────────────────────────────────────────────────────────────
# `segment.importLabels` params/validation/QC helper, and the end-to-end path a user runs: a temp
# project → import (TIFF + zarr) → registered labels → Measure labels → `label_props`.
include(joinpath(@__DIR__, "suite", "label_import.jl"))
# After label_import.jl: its fixture project is what the dispatch end-to-end runs on.
include(joinpath(@__DIR__, "suite", "hpc_dispatch.jl"))
include(joinpath(@__DIR__, "suite", "hpc_job.jl"))
include(joinpath(@__DIR__, "suite", "clipped_cells_measure.jl"))   # after label_import.jl: its fixture project
include(joinpath(@__DIR__, "suite", "smooth_gain.jl"))   # after label_import.jl too
include(joinpath(@__DIR__, "suite", "result_review_unrecorded_gain.jl"))   # after smooth_gain.jl
include(joinpath(@__DIR__, "suite", "result_review_gain_source_gone.jl"))
include(joinpath(@__DIR__, "suite", "label_update.jl"))   # drawn edits into mask + table: the swap, and end to end
include(joinpath(@__DIR__, "suite", "remeasure_prunes_runs.jl"))   # after label_import.jl too
include(joinpath(@__DIR__, "suite", "agent_keeps_default.jl"))
include(joinpath(@__DIR__, "suite", "label_props_active_fallback.jl"))
include(joinpath(@__DIR__, "suite", "ai_label_props_pin.jl"))
# ── Pipeline golden ──────────────────────────────────────────────────────────
# A synthetic movie with planted truth (intensities, straight-line motion, calibration) through
# import labels + measure → btrack + track measures → a rectangle gate → clustPops, asserted against
# the truth by construction. ~22 s in the full suite (~45 s alone), mostly the Python subprocesses.
include(joinpath(@__DIR__, "suite", "pipeline_golden.jl"))
# The downstream harness (suite/harness_*.jl) has its own entry point and CI job: runtests_harness.jl.
# ── Declared task-spec tests ─────────────────────────────────────────────────
# Every `tests` block in a spec (built-ins, docs/examples/, CECELIA_SPEC_TEST_MODULES) run against its
# fixture, plus the evaluator's own unit tests. After plugins.jl and the `spec_dirs` helpers.
include(joinpath(@__DIR__, "suite", "task_spec_tests.jl"))
include(joinpath(@__DIR__, "suite", "spec_test_output_written.jl"))

# ── chipSelect param type ────────────────────────────────────────────────────
# "1,2,4,8" was a raw text field, which is a parse error waiting to happen and reads as unfinished.
# The values are validated per element like a `select`, because they reach a runner that can only
# fail much later and much less clearly — a bad temporal scale corrupts the model's channel layout.
# ── OME-ZARR + bioformats2raw + OME-TIFF testsets ────────────────
# Eight sections covering the OME-ZARR / import boundary: chipSelect validation, flow
# boundary weight requires the metrics it is built from, intensity loss is an offered
# dial at the measured default, OME-ZARR metadata reads v2 and v3 alike, bioformats2raw
# chunk / worker+heap / format flags, and OME-TIFF export carries the calibration.
# Extracted from this file to keep it small enough to merge without EOF conflicts on
# every append. The extracted file loads inside this file's aggregating testset scope,
# so any helpers defined earlier in suite.jl are still in scope for the extracted
# fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "omezarr_bf2raw.jl"))

# ── Canonical-helper detectors ────────────────────────────────────────────────
# These exist because both rules below have now cost real debugging time, and neither was enforced.
# The pattern is the repo's existing one (`no_bare_write_h5ad`, `TextIoDeclaresEncodingTest`, the
# store-compressor/staging conventions): scan the SOURCE, fail on a new bypass.

# ── Task validation + platform ratchets testsets ──────────────────
# Five sections: channelSelection params resolve through channel_indices, zarr access
# routes through the canonical helpers, a process exit check also checks termsignal,
# dirPath param validation, and units written into OME-XML are schema-valid symbols.
# Extracted from this file to keep it small enough to merge without EOF conflicts on
# every append. The extracted file loads inside this file's aggregating testset scope,
# so any helpers defined earlier in suite.jl are still in scope for the extracted
# fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "task_validation.jl"))

# ── Runner + HTTP body testsets ─────────────────────────────────────
# Four sections: view profiles (curated sidebar), runner_serve stands down when the
# port is taken, _runner_owns_port recognises a port WE just bound, and an empty
# response body is written through write_http_body!. Extracted from this file to keep
# it small enough to merge without EOF conflicts on every append. The extracted file
# loads inside this file's aggregating testset scope, so any helpers defined earlier
# in suite.jl are still in scope for the extracted fragments (Julia includes are
# lexical).
include(joinpath(@__DIR__, "suite", "runner_http.jl"))

# ── Correction testsets ────────────────────────────────────────────────────
# Manual TRACK correction (docs/todo/CORRECTION_PLAN.md P1) + manual LABEL correction (P2)
# + track-issue triage worklist. Pure ops-engine tests against hand-built cell tables — no
# fixture, no .h5ad. Extracted from this file to keep it small enough to merge without EOF
# conflicts on every append. The extracted file loads inside this file's aggregating testset
# scope, so any helpers defined earlier in suite.jl are still in scope for the correction
# fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "correction.jl"))
include(joinpath(@__DIR__, "suite", "result_review_twice_handover.jl"))
include(joinpath(@__DIR__, "suite", "result_review_twice_population.jl"))
include(joinpath(@__DIR__, "suite", "result_review_twice_break_in_population.jl"))
include(joinpath(@__DIR__, "suite", "result_review_twice_gap.jl"))
include(joinpath(@__DIR__, "suite", "result_review_twice_three_pieces.jl"))
include(joinpath(@__DIR__, "suite", "fine_flags.jl"))
include(joinpath(@__DIR__, "suite", "track_swap_then_join_daughters.jl"))
include(joinpath(@__DIR__, "suite", "track_swap_earlier_daughter.jl"))
include(joinpath(@__DIR__, "suite", "track_swap_granddaughter.jl"))
include(joinpath(@__DIR__, "suite", "track_link.jl"))   # the viewer's Link as ops, and what ops changed
include(joinpath(@__DIR__, "suite", "track_link_mothers_sisters.jl"))
include(joinpath(@__DIR__, "suite", "track_join_mother_into_daughter.jl"))
include(joinpath(@__DIR__, "suite", "track_join_grandmother_kept.jl"))
include(joinpath(@__DIR__, "suite", "label_edits.jl"))   # edits drawn in the viewer: log, overlay, Draw rule
include(joinpath(@__DIR__, "suite", "label_edits_replaced_mask.jl"))   # no log pairs two masks
include(joinpath(@__DIR__, "suite", "track_edits.jl"))   # track edits in the same log: replay, retiring, which runs wait
include(joinpath(@__DIR__, "suite", "waiting_scan.jl"))   # the cells the flags are looked for in while edits wait
include(joinpath(@__DIR__, "suite", "result_review_touch_flag_waiting.jl"))
include(joinpath(@__DIR__, "suite", "result_review_touch_flag_swapped.jl"))
include(joinpath(@__DIR__, "suite", "result_review_touch_flag_short.jl"))
include(joinpath(@__DIR__, "suite", "result_review_touch_flag_partly_cut.jl"))
include(joinpath(@__DIR__, "suite", "result_review_started_track_source.jl"))
include(joinpath(@__DIR__, "suite", "track_update.jl"))   # those edits into the table: end to end, the swap, the run log
include(joinpath(@__DIR__, "suite", "result_review_update_tracks_motifs.jl"))
include(joinpath(@__DIR__, "suite", "result_review_track_settings_cached.jl"))
include(joinpath(@__DIR__, "suite", "nonascii_value_names.jl"))   # value names strip by bytes

# ── Which segmentation / version a result came from ───────────────────────
# Guards for the wrong-segmentation / wrong-version class on inputs that DIFFER (a distinct second
# segmentation, two image versions of different length). Uses `_label_import_project` from
# label_import.jl and `distinct_segmentation!` (app/test/distinct_segmentations.jl).
include(joinpath(@__DIR__, "suite", "segmentation_selection.jl"))

# ── Tracking / celltrackR testsets ─────────────────────────────────────────
# 5 testsets covering: analyze_cell_pairs (pair angles + double-tracking + angle/dist
# semantics), the diagnostics battery (app/src/tracking/track_diagnostics.jl), golden values
# cross-checked against celltrackR 1.2.2, image-pooled track_cohort readings, and the
# (images × population) grouping the two track plots share. Extracted from this file to keep
# it small enough to merge without EOF conflicts on every append. The extracted file loads
# inside this file's aggregating testset scope, so any helpers defined earlier in suite.jl
# are still in scope for the tracking fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "tracking.jl"))
include(joinpath(@__DIR__, "suite", "motility_snapshot.jl"))   # every motility output on two planted track tables
include(joinpath(@__DIR__, "suite", "track_colour_built_cols.jl"))
include(joinpath(@__DIR__, "suite", "track_built_cols_both_ways.jl"))   # built track columns on a plot; x.mean + x.1 gates
include(joinpath(@__DIR__, "suite", "card_features_as_clustered.jl"))   # cards read a pooled run's features as it did
include(joinpath(@__DIR__, "suite", "result_review_heading_rayleigh_p.jl"))
include(joinpath(@__DIR__, "suite", "result_review_heading_small_n.jl"))
include(joinpath(@__DIR__, "suite", "tracking_provenance.jl"))
include(joinpath(@__DIR__, "suite", "result_review_track_edits_redrawn_pop.jl"))   # uses its fixture copy
include(joinpath(@__DIR__, "suite", "result_review_track_edits_failed_run_unknown.jl"))

# ── bf2raw_series_subdir testset ───────────────────────────────────
# One section pinning the bioformats2raw --series N output-subdir resolver used by the
# import task. Extracted from this file so suite.jl contains only include lines +
# section header comments. The extracted file loads inside this file's aggregating
# testset scope, so any helpers defined earlier in suite.jl are still in scope for
# the extracted fragment (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "bf2raw_series_subdir.jl"))
# Six sections covering the parse_*_params boundary contract per task family:
# cleanupImages, editImages, tracking, segment, opticalFlow, and remaining families.
# Extracted from this file to keep it small enough to merge without EOF conflicts on
# every append. The extracted file loads inside this file's aggregating testset scope,
# so any helpers defined earlier in suite.jl are still in scope for the extracted
# fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "typed_params.jl"))
include(joinpath(@__DIR__, "suite", "um_scale.jl"))   # µm defaults scale with the image
include(joinpath(@__DIR__, "suite", "time_params.jl"))   # minutes / speed params → frames per image
include(joinpath(@__DIR__, "suite", "result_review_um_group_order.jl"))
include(joinpath(@__DIR__, "suite", "result_review_old_frames_omitted.jl"))
include(joinpath(@__DIR__, "suite", "result_review_old_frames_override.jl"))
include(joinpath(@__DIR__, "suite", "result_review_sim_speed_default.jl"))
include(joinpath(@__DIR__, "suite", "result_review_old_frames_repl.jl"))
include(joinpath(@__DIR__, "suite", "result_review_motion_dims_random_z.jl"))
include(joinpath(@__DIR__, "suite", "result_review_motion_dims_arrested.jl"))
include(joinpath(@__DIR__, "suite", "result_review_old_frames_new_node.jl"))
include(joinpath(@__DIR__, "suite", "result_review_old_frames_methods.jl"))
include(joinpath(@__DIR__, "suite", "result_review_tracking_gap_stated.jl"))
include(joinpath(@__DIR__, "suite", "result_review_whole_seg_sentence.jl"))
include(joinpath(@__DIR__, "suite", "result_review_drift_no_channel.jl"))
include(joinpath(@__DIR__, "suite", "result_review_model_entry_keys.jl"))
include(joinpath(@__DIR__, "suite", "result_review_aggregate_no_t_axis.jl"))
include(joinpath(@__DIR__, "suite", "history_um_defaults.jl"))   # history readers vs image-scaled µm defaults
include(joinpath(@__DIR__, "suite", "group_default_copies.jl"))   # …vs a repeatable group's defaults
include(joinpath(@__DIR__, "suite", "history_order_chips.jl"))
include(joinpath(@__DIR__, "suite", "result_review_history_pass_starts.jl"))
include(joinpath(@__DIR__, "suite", "result_review_renamed_setting_cite.jl"))
include(joinpath(@__DIR__, "suite", "result_review_old_frames_history.jl"))   # uses its project helper
include(joinpath(@__DIR__, "suite", "result_review_old_frames_nested.jl"))    # so does this
include(joinpath(@__DIR__, "suite", "result_review_old_frames_nested_override.jl"))
include(joinpath(@__DIR__, "suite", "result_review_history_um_group_order.jl"))
# segment.afCells: per-cell AF correction — dye groups, params, QC findings, registration
include(joinpath(@__DIR__, "suite", "af_cells.jl"))
include(joinpath(@__DIR__, "suite", "result_review_afcells_order_dapi.jl"))
include(joinpath(@__DIR__, "suite", "result_review_afcells_order_exclude.jl"))
include(joinpath(@__DIR__, "suite", "result_review_afcells_order_percycle.jl"))
include(joinpath(@__DIR__, "suite", "result_review_afcells_order_registered.jl"))
include(joinpath(@__DIR__, "suite", "result_review_afcells_order_dna.jl"))
include(joinpath(@__DIR__, "suite", "result_review_update_replaced_mask.jl"))
include(joinpath(@__DIR__, "suite", "result_review_update_not_stale.jl"))
include(joinpath(@__DIR__, "suite", "result_review_update_stopped_tick.jl"))
include(joinpath(@__DIR__, "suite", "result_review_label_split_snake.jl"))
include(joinpath(@__DIR__, "suite", "result_review_merged_every_frame.jl"))
include(joinpath(@__DIR__, "suite", "result_review_merged_neighbour_there.jl"))
include(joinpath(@__DIR__, "suite", "result_review_step_flags_population.jl"))
include(joinpath(@__DIR__, "suite", "result_review_pair_sample_mean.jl"))
include(joinpath(@__DIR__, "suite", "result_review_label_fill_branch.jl"))
include(joinpath(@__DIR__, "suite", "result_review_label_fill_moved.jl"))
include(joinpath(@__DIR__, "suite", "result_review_bouts_far_target.jl"))
include(joinpath(@__DIR__, "suite", "result_review_bouts_heatmap_zero.jl"))
include(joinpath(@__DIR__, "suite", "result_review_bouts_motif_window.jl"))
include(joinpath(@__DIR__, "suite", "result_review_bouts_never_examined.jl"))
include(joinpath(@__DIR__, "suite", "result_review_bouts_own_target.jl"))
# ── Boundary types + ratchet testsets ───────────────────────────────
# Four sections pinning type / convention boundaries across the code base: label_props
# boundary types (add_obs type refusals), typed params ratchet (every _run_task reads
# params through parse_*_params), cohort-metrics ratchet (write_qc callers in
# COHORT_METRICS or exempt), and zarr-access ratchet (Julia files don't `using Zarr`
# outside the sanctioned reader). Extracted from this file to keep it small enough to
# merge without EOF conflicts on every append. The extracted file loads inside this
# file's aggregating testset scope, so any helpers defined earlier in suite.jl are
# still in scope for the extracted fragments (Julia includes are lexical).
include(joinpath(@__DIR__, "suite", "ratchets.jl"))
