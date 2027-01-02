module Cecelia

# ── Config ────────────────────────────────────────────────────────────────────
export init_cecelia!, cecelia_conf, cecelia_version, cecelia_commit, config_dir, ensure_config_dir, custom_toml_path, expand_user,
       pluto_secret_path, read_pluto_secret
export service_port, port_slot
export read_api_token, ensure_api_token!, api_auth_header, api_launch_url
export acquire_single_instance!, release_single_instance!, single_instance_lock_path, AlreadyRunningError
export cellpose_models_dir, cellpose_model_path, list_cellpose_models, cellpose_model_backend
export coastal_models_dir, coastal_model_path, coastal_model_manifest, list_coastal_models
export vault_model_stem
export projects_dir, setup_required, set_projects_dir!
export bioformats2raw_bin, python_bin_path, rscript_bin_path, ssh_bin, rsync_bin, tasks_concurrent_limit
export task_worker_threads, default_task_worker_threads, set_task_worker_threads!
export usable_cpus, task_workers_max
export task_workers_widen, task_workers_derived, set_task_workers_widen!
export runner_enabled, set_runner_enabled!, is_dev_session
export tls_desired, set_tls_desired!
export api_multithreaded, set_api_multithreaded!
export image_compressor, set_image_compressor!, bf2raw_compression_flags, bf2raw_chunk_flags, bf2raw_format_flags, IMAGE_COMPRESSOR_CHOICES
export bf2raw_worker_flags, bf2raw_default_workers, bf2raw_java_heap_gib, bf2raw_default_heap_gib, bf2raw_java_env
export IMAGE_COMPRESSOR_MEASURED_ON
export ngff_version, chunk_separator, set_store_layout!
export NGFF_VERSION_DEFAULT, CHUNK_SEPARATOR_DEFAULT
export store_layout, STORE_LAYOUT_CHOICES, STORE_LAYOUT_DEFAULT, STORE_LAYOUT_MEASURED_ON
export keep_previous_version, set_keep_previous_version!, KEEP_PREVIOUS_VERSION_DEFAULT
export shared_workstation, shared_workstation_settings, set_shared_workstation!
export viewer_chunk_cache_setting, viewer_chunk_cache_bytes, viewer_chunk_cache_auto_bytes, set_viewer_chunk_cache!, VIEWER_CACHE_CHOICES

# ── Utils ─────────────────────────────────────────────────────────────────────
export gen_uid, UID_LENGTH
export write_atomic, write_json_atomic, append_jsonl!, read_jsonl
export AnalysisRun, RUN_KINDS, NOT_RUN_TASKS, list_analysis_runs, delete_analysis_run!, label_track_sources, orphan_track_sources, pop_track_sources
export write_http_body!
export safe_name_part, name_suffix, NAME_SUFFIX_MAX, numbered_name, derived_image_name

# ── Log rail (console records, the server tee, child-process capture) ─────────
# `log_record`/`TeeLogger`/`install_log_tee!` are what a SERVER installs to forward the package's own
# `@info`/`@warn`/`@error` to a transport; `spawn_logged` is how a long-lived child gets onto the same
# rail. Deliberately generic names are avoided (no bare `Tee`/`record`) — see the export rule in
# CLAUDE.md → Julia conventions.
export log_record, TeeLogger, install_log_tee!, log_level_name, log_timestamp, spawn_logged
export LogRing, log_ring_push!, log_ring_since, log_ring_seq, log_ring_id
export LOG_SOURCES, CHILD_LOG_SOURCES, LOG_DETAIL_CAP
export LOG_SOURCE_BACKEND, LOG_SOURCE_NAPARI, LOG_SOURCE_PREVIEW, LOG_SOURCE_RUNNER,
       LOG_SOURCE_NOTEBOOKS

# ── Versioned-variable helpers ────────────────────────────────────────────────
export VERSIONED_ACTIVE_KEY, VERSIONED_DEFAULT_VAL
export versioned_active, versioned_get, versioned_set!
export versioned_get_field, versioned_set_field!, unversioned_set_field!, assert_unversioned_field, versioned_keys, label_props_active_name, label_props_active_pin, set_active_label_set!, read_ccid_raw, read_state_json
export version_latest, version_get, version_set!, version_keys, version_next, version_write!, parse_version_pin
export versioned_get_field_at, is_versioned_entry, unversion_value, versioned_upgrade_entry!
export plan_versioned_target, versioned_filepath_write!
export LATEST_ACTIVE_KEY, LATEST_DEFAULT_VAL
export json_native
export project_storage_summary, reclaim_inactive!, remove_image_version!, reclaimable_versions, image_storage
export rename_value_name!, mask_task_running, rename_pop_refs!, follow_pop_paths!
export inner_versions_of, prune_inner_versions!
export reset_image_analysis!, analysis_bytes_of, ANALYSIS_KEEP

# ── Data model ────────────────────────────────────────────────────────────────
export CciaImage, CciaSet, CciaProject, ImageStatus
export IMAGE_PENDING, IMAGE_CONVERTING, IMAGE_DONE, IMAGE_FAILED
export parse_image_status
export save!
export load_project, init_object
export create_project!, add_image!, add_set!, images, image_by_uid, sets
export delete_image!, delete_set!, rename_set!, set_recipe!, set_attr_rules!, attr_rules,
       ExperimentDesign, experiment_design, experiment_design_from, experiment_design_dict, experiment_design_hash,
       set_experiment_design!, rename_design_attr,
       DataSource, DataSourceBy, SOURCE_BY_IMPORT, SOURCE_BY_USER, data_source, data_source_from, data_source_dict,
       data_source_reply, set_data_source!, set_image_data_source!, image_set, image_set_index, inherit_data_source!, suggest_data_source, immunemap_data_source, experiment_design_history, experiment_design_version, experiment_design_grid, replicate_pairing, design_replicates, design_expect_phrase, set_name_taken, move_image!
export discard!, move_aside, discard_later, with_prior_aside, sweep_discarded!
export img_filepath, img_zero_dir, img_project_dir, img_project_uid, img_physical_sizes, frames_in, physical_size_for_axis, img_is_calibrated, img_scale_axes, img_defaulted_scale, run_scale_defaults, run_scale_used,
       image_included, IMAGE_EXCLUDED_REASON, ImageRating, RATING_NONE, RATING_GOOD, RATING_CAUTION,
       parse_image_rating
export img_axes, img_has_time
export meta_int, meta_float, meta_str, derived_source_uid, derived_sources, crop_source
export img_label_props_dir, img_label_props_path, img_track_props_path, img_track_value_names, img_value_names, img_has_value_name, resolve_value_name, resolve_version
export img_labels_dir, img_labels_path, img_label_files
export img_spatial_graph_dir, img_spatial_graph_path, img_spatial_graph_suffixes
export img_stats_dir, img_stats_path, img_stats_suffixes, img_cluster_suffixes
export img_pattern_dir, img_pattern_path, img_pattern_suffixes
export img_proximity_dir, img_proximity_path, img_proximity_suffixes
export img_region_edge_dir, img_region_edge_path, img_region_edge_mask_path, img_region_edge_folders, img_region_edge_suffixes
export img_rois_dir, img_rois_path, img_roi_reviews_path, img_rois_suffixes
export load_roi_set, load_roi_reviews, roi_suffixes_on, apply_roi_review!, roi_review!, roi_status, roi_list_payload, roi_set_labels, roi_review_labels
export build_roi_set, add_roi_set!, roi_free_suffix, roi_suffix_ok, roi_set_claude_made, roi_shape_covering, roi_person_reviewed
export img_branch_props_path, img_branch_value_names, img_branch_labels_dir, img_branch_labels_path
export read_module_fun_params, read_module_fun_params_by_name, write_module_fun_params!
export state_file, obj_meta_dir, obj_zero_dir, STATE_FILENAME
export TRACK_PROPS_SUFFIX, BRANCH_PROPS_SUFFIX, is_reserved_value_name
export migrate_qc_findings
export write_qc, read_qc, read_all_qc, all_qc_docs, img_cleanup_facts, qc_finding, qc_canvas_expansion, qc_path, track_count_metrics
export cohort_qc, cohort_qc!, cohort_qc_for, cohort_qc_for!, read_cohort_qc, read_all_cohort_qc, cohort_qc_path, COHORT_METRICS, register_cohort_metrics!, cohort_parts, cohort_no_metrics_message, cohort_qc_reply, cohort_qc_by_step, cohort_reply_docs
export cohort_value_names, cohort_runs, cohort_qc_for_all, cohort_qc_for_all!
export cohort_qc_summary_lines, cohort_has_outliers
export cohort_has_answer, cohort_reply, cohort_check!, chain_cohort_qc!, cohort_state, stamp_cohort_check!
export gating_qc!, gating_qc_findings, gating_value_names, gating_qc_summary_lines
export ClaimScope, ClaimLead, claim_record_table, claim_checks, CLAIM_REL_TOLERANCE, claim_min_p_paired, claim_min_p_unpaired, claim_unit_attrs
export LeadContrast, LeadTable, LeadComparison, LeadCheck, LeadValue, LeadVerdict, LeadRefused, LeadRefusal, LeadStatus, LeadVerdictKind,
       lead_contrast, lead_contrast_from, lead_contrast_dict, lead_contrast_key, lead_table, lead_compare, lead_match,
       lead_holds, lead_open_questions, lead_check_dict, lead_comparison_dict, lead_verdicts,
       lead_measure_family, lead_measures_related, lead_built_from,
       lead_readiness, lead_data_stamp, lead_measures, lead_plot_limits
export read_run_log, run_log_row, run_pop_reads, append_run_log!, run_log_path, run_log_params_for_output, run_entry_output_name, run_entry_status, run_entry_ran, run_entry_format, read_run_log_archive, read_run_log_history, run_log_archive_path, run_provenance, run_inputs, run_replaces, run_write_check, run_gates, applied_track_edits, run_track_edits
export open_run_log!, close_run_log!, reap_run_log!, skip_run_log!, set_hand_check!, set_user_check!, checkable_runs, RUN_LOG_RUNNING, RUN_LOG_INTERRUPTED, RUN_LOG_SKIPPED
export run_author, run_env_of, read_run_env
export RequestCancelledError, with_request_cancel, request_cancelled, check_request_cancelled
export RunUsage, with_run_usage, record_run_usage!, run_usage, merge_run_usage!, read_local_py_usage, run_usage_from_hpc
export read_lab_log, append_lab_log!, lab_log_user_author, lab_log_claude_author, lab_log_author_kind, upsert_daily_context_block!, parse_lab_log, lab_log_path, LAB_LOG_FILENAME
export read_dismissed, set_dismissed!
export la_doc_path, read_la_doc, write_la_doc!, la_gaps, la_briefing, LA_DOC_FILE
export attr_value_counts, image_attr_groups
export capture_context!, record_stats_event!, CONTEXT_AUTHOR
export set_channel_names!, channel_names, unique_channel_names, acquisition_channel_names,
       drop_legacy_channel_placeholders
export channel_index, channel_indices, ccid_channel_names, inherited_channel_names

# ── Lockfile / transaction ────────────────────────────────────────────────────
export with_transaction, commit_state!

# ── LabelProps reader (H5AD via HDF5.jl) ──────────────────────────────────────
export LabelProps, label_props, branch_props, as_df, as_matrix, add_obs, drop_obs, drop_obsm, write_categorical_obs, n_obs
export select_cols, view_cols, view_channel_cols, view_centroid_cols, view_label_col, selectable_cols
export filter_rows, sort_by, rename_channels!
export col_names, channel_columns, centroid_columns, temporal_columns, axis_of, scale_centroids!
export obsm, obsm_keys, uns_keys, uns_array, uns_dict, uns_df, branch_paths
export SkeletonSegments, skeleton_segments, skeleton_segments_at
export region_edge_segments
export SpatialGraphSegments, spatial_graph_segments, SpatialGraphFrames, spatial_graph_frames, spatial_graph_window, spatial_graph_edges, spatial_graph_between, spatial_graph_window_grid, window_grid_segments

# ── Gating engine: transforms, gates, density ─────────────────────────────────
export AxisTransform, LinearTransform, LogTransform, AsinhTransform, LogicleTransform
export apply_transform, invert_transform, transform_spec, transform_from_spec, transform_column, invert_column, transform_key
export transform_kind, transform_collapses, effective_transform
export Gate, RectangleGate, PolygonGate, SliceGate, QuadrantGate, quadrant_of, gate_group,
       RangeGate, BisectorGate, ValleyRule, valley_cut, FollowRule, follow_mode
export inside, inside_t, point_in_polygon, gate_channels, gate_spec, gate_from_spec, project_gate, project_point, gate_raw
export Density2D, density_2d, axis_summary, grid_summary

# ── Population manager ─────────────────────────────────────────────────────────
export Population, PopulationTree, ROOT, PopType, PopTypeArg
export POP_FLOW, POP_CLUST, POP_TRACK, POP_TRACKCLUST, POP_BRANCH, POP_LIVE, POP_REGION, POP_LABELS
export parse_pop_type
export pop_parent, pop_name, pop_path, is_root, pop_display_labels
export add_pop!, stamp_edit!, set_gate!, set_boolean!, rename_pop!, move_pop!, del_pop!, del_children!,
       move_pops!, del_pops!, selection_roots, pops_with_subtrees
export boolean_dependents, boolean_spec, filter_spec, pops_depending_on, BOOLEAN_OPS, BoolMembership, BOOL_AND, BOOL_OR, parse_bool_membership
export FilterFun, FILTER_GT, FILTER_GTE, FILTER_LT, FILTER_LTE, FILTER_EQ, FILTER_NEQ, FILTER_IN,
       parse_filter_fun, FilterCondition
export is_reserved_pop_name, DERIVED_POP_PREFIX, derived_pop_paths, tracked_pop_parents
export GATING_POP_TYPES, is_gating_pop_type, STORED_POP_TYPES, CLUSTER_POP_TYPES, TRACK_FAMILY_POP_TYPES
export POP_TYPE_REGISTRY, POP_TYPE_PROBE_ORDER, PopTypeInfo, pop_type_info, pop_tree_type
export SPATIAL_UNIT_PX, SPATIAL_UNIT_UM, is_spatial_axis, has_spatial_gate
export flatten_pop_tree, plot_pop_types, plot_population_groups, live_where_tracked, pop_value_names, pop_granularity
export is_track_pop, pop_category, population_scope_groups, population_accept_groups
export AGGREGATED_POP_NAME, ensure_filter_pop!
export pop_at, has_pop, pop_paths, direct_children, descendants, topo_order
export pop_uid, pop_path_by_uid, pop_by_uid
export to_tree, from_tree, save_pop_tree!, load_pop_tree, gating_dir, gating_path, stored_pop_tree, pop_tree_sidecar, has_stored_pops, img_gated_value_names
export pop_gate_hashes, gating_history_path, read_gating_history, gate_state_for_hash
export pop_read_columns, pops_on_table
export copy_gating!, plan_gating_copy, plan_overlay_columns, has_gating, with_pop_tree_lock
export co_clustered_value_names, cluster_run_anchor, cluster_run_vns, cluster_run_at, cluster_pop_run_at, cluster_pop_stale, cluster_pop_stale_in, refine_source, refine_source_pop, cluster_refine_stale, cluster_run_info, cluster_pop_suffix, cluster_pop_suffixes, cluster_props_path, stamp_cluster_run!, cluster_pop_run_stamps,
       cluster_id_owners, as_cluster_id
export clustering_features_pooled, medoid_track, pick_card_example, track_bbox, card_stats, cell_cards_metadata, CELL_CARD_STATS_MEASURES
export category_colours, category_sort_key, pop_label_overrides, pop_name_colours, POPULATION_PALETTE
export recompute!, cells_in_pop, pop_membership, pop_stats, pop_df, resolve_pops, missing_gate_columns, pop_membership_cols
export pop_plot_cols, computed_pop_tree, recompute_cached!, pop_membership_fetch, is_track_grained, is_branch_grained, gates_in_um, gate_axis_scale
export pop_df_multi, resolve_pop_type, read_pop_type, pop_namespace, pop_name_conflict, pops_value_name
export region_membership, region_enrichment
export plot_summary_data
export pop_positions, pop_index_by_label
export image_metric_frame, image_metric_summary, IMAGE_METRIC_SOURCES
export edge_profile_data, edge_profile_summary
export bout_duration_data, bout_duration_summary
export contact_event_data, contact_event_summary
export quiver_df, branch_segments, anisotropy_df
export track_bouts, track_bout_table, track_bout_cols, km_curve
export track_events
export track_props, track_cell_measures, track_aggregate_base, track_aggregate_measures, track_table_cols, track_name_sets, is_tracked
export track_classes, track_class_table, track_class_children, track_class_settings, track_class_summary, track_step_children, track_pop_fractions
# manual track correction (docs/todo/CORRECTION_PLAN.md) — the ops engine, its journal and its QC.
# `apply_track_ops!`/`renumber_cell_ids!` are the names anything correcting tracks must go through;
# the per-op `_remove_points!`-style methods stay internal so there is one entry point, not six.
export apply_track_ops!, apply_track_op!, renumber_cell_ids!, next_track_id, track_ids_present
export track_link_ops, track_changes, track_link_mothers, track_link_daughters, track_add_family
export TRACK_OP_KINDS, TRACK_LINEAGE_OBS, TRACK_CORRECTION_OBS, MIN_USEFUL_TRACK_LENGTH
export corrections_dir, corrections_path, load_corrections, append_corrections!
export track_correction_metrics, track_correction_qc_findings, TRACK_CORRECTION_WARN_FRAC
# the journal of label corrections, peer of the tracking one above
export label_corrections_path, load_label_corrections, append_label_corrections!
# edits drawn in the viewer's Edit mode, kept in a log (docs/todo/CORRECTION_DIRECT_PLAN.md, P2)
export LabelEdit, LabelEditRun, LabelEditState, label_edits_path, load_label_edits, fold_label_edits
export label_store_checksum, label_edits_match, pending_label_edits, start_label_edits!, append_label_edit!, step_label_edits!
export TrackEdit, TRACK_EDIT_KINDS, retire_track_edits!, load_track_frame, track_stamp, replay_track_edits, replay_outline
export DrawnCell, redrawn_cells, cells_as_shown, new_cell_issues, waiting_touches, with_waiting_flags
export track_net_changes, track_edit, track_join_new_cell, track_link_give_back, waiting_edits_refusal, track_task_running
export finish_label_updates!, discard_dead_label_updates!, last_measure_settings, table_measured_as_is, table_intensity_measure
export last_track_measure_settings, update_measures_tracks, table_of_other_mask, edits_being_written
export UPDATE_MEASURES_FUN, UPDATE_TRACKS_FUN
export apply_label_edits!, label_edit_runs, rasterise_outline, shapes_overlap, draw_label
export rasterise_brush, paint_label, erase_label, split_label, interpolate_shape
# finding what needs correcting — the triage worklist (old R had no equivalent)
export TrackIssue, find_track_issues, track_issues_for, issue_to_dict, add_cell_volumes!, track_frames
export flag_cells, flag_key, load_fine_flags, set_fine_flag!, fine_flags_path
export TRACK_GAP_MAX_FRAMES, TRACK_GAP_STEPS, TRACK_TOUCH_MAX_FRAMES, TRACK_TWICE_FRAMES, TRACK_MERGED_SIZE, TRACK_JUMP_FACTOR, TRACK_JUMP_QUANTILE
export track_step_scale, analyze_cell_pairs, track_pair_drift
export track_path_dicts
# ── Track diagnostics (celltrackR QC battery) ─────────────────────────────────
export track_msd, msd_log_slope, msd_motion_kind, track_autocorrelation, persistence_lag,
       msd_furth_fit, track_duration_bias, track_order_index, order_chance
export plane_angle_profile, plane_artefact, drift_test
export track_diagnostics, track_diagnostics_for, track_diagnostic_findings, pooled_track_frame
export pooled_track_owner, track_step_sizes, track_pair_points, pair_angle_trend, next_flags, track_group_points
export track_net_headings, heading_test, heading_models, track_headings, HEADING_MIN_STEPS,
       HEADING_ALPHA, HEADING_MIN_TRACKS, rayleigh_critical_R
export window_measures, track_window_measures, window_span, WINDOW_CELL_COLS, WINDOW_TRACK_COLS,
       window_coverage
export approach_columns, step_approach, approach_index, approach_measures,
       contact_col_regex, approach_cell_col, approach_track_col, is_stale_track_measure,
       drop_stale_approach!
export TrackPlotGroup, TrackPlotSource, track_plot_groups, track_group_paths, track_groups_paths, track_group_diagnostics,
       track_group_headings
export track_group_frame
export track_groups_stale_pops, track_group_images, track_group_value_name, track_group_pop
export MSD_SLOPE_RANDOM, MSD_SLOPE_DIRECTED, MSD_SLOPE_CONFINED, ACOR_PERSIST_LEVEL
export PLANE_ANGLE_UNBIASED, DRIFT_STEP_SPACING, DRIFT_ALPHA, PAIR_SCAN_MAX_TRACKS
export hmm_fit_states, hmm_fit_stats, hmm_n_params, hmm_transitions, DiagGaussEmission

# ── Task system ───────────────────────────────────────────────────────────────
export CciaTask
export validate_params, ParamValidationError
export _task_from_fun_name, task_scope
export task_requires_axes, task_requires_scale, task_missing_scale, task_applies, task_applicability_reason, TaskApplicabilityError
export register_task!, load_custom_modules!, custom_modules_dir, custom_modules_report,
       custom_task_stale_error, custom_task_conflict_error, custom_task_refusal, custom_modules_stale
export register_param_validator!, validate_param, param_validator_keys, PARAM_VALIDATORS
export custom_task_clashes
export plugins_dir, plugin_roots, plugin_name_of, read_plugin_manifest, plugin_version_warning
export user_task_specs, user_plot_specs, plugins_report, tier_name, plugin_contributions, plugin_views, bundled_plugins, plugin_install_local!
export plugin_unpack!, plugin_remove!, plugin_tarball_url, plugin_name_from_url
export read_install_record, install_record_path, plugin_registry, plugin_registry_status
export PLUGINS_SUBDIR, PLUGIN_MANIFEST, PLUGIN_INSTALL_RECORD, LEGACY_LAYOUT_DIRS, PLOT_DEFS_SUBDIR
export TIER_PLUGIN, TIER_USER, TIER_BUILTIN

# ── View profiles (curated sidebar) ───────────────────────────────────────────
export view_profiles_dir, read_view_profiles, parse_view_profile,
       view_profile_id, write_view_profile, delete_view_profile!
export TestImageTask, TestSetTask, IncrementalPlotTask
export ImportOmezarr, read_ome_metadata, update_ome_scale!, update_ome_xml_pixels!, ome_xml_unit_name
# The ONE Julia resolver for zarr v2-vs-v3 NGFF metadata (see omezarr.jl). Exported because
# `api/src/image_geometry.jl` reads axes through it — without the export it resolved to nothing,
# the reader's catch-all swallowed the UndefVarError, and EVERY store silently reported no axes.
export ngff_attrs, ngff_multiscales, zarr_array_meta, ngff_version, store_rev, store_written_at
export resync_ome_meta!, adopt_store_counts!
export RemoveImage
export CellposeSegment
export CoastalSegment, coastal_models_for_python
export TrainFlowModel, parse_temporal_scales, flow_model_target, flow_training_qc_findings
export flow_model_filename
export MeasureLabels
export SegmentStalenessReport, TrackingStalenessReport
export stale_artefacts_for, staleness_sidecar_path, stale_outputs_for
export Branching
export BayesianTracking, TrackMeasures, TrackCorrect, parse_track_ops
export ClustPops, ClustTracks
export CellNeighbours, ClustRegions, LensQuery, NeighbourStats, SpatialPattern, RoiDiscovery, DetectAggregates, CellContacts, ContactsMeshes, ProximityProfile, RegionEdge
export AggregatesMeshes
export detect_motion_dims, MotionDims
export AfCorrect, DriftCorrect, StackAlign, FlowRegister, Smooth, Flip, DtypeConvert, CompositeTask
export CropImage, SplitTissues
export CopyImage
export ZProject
export TProject
export BinImage
export ResampleZ
export Register
export ExportOmeTiff

# ── Scheduler ─────────────────────────────────────────────────────────────────
export ResourcePool, TaskRecord, TaskStatus
export TASK_QUEUED, TASK_RUNNING, TASK_DONE, TASK_FAILED, TASK_CANCELLED
export run_task, run_tasks, DuplicateRunError
export cancel_task!, is_cancelled, cancel_chain_run!, is_chain_cancelled, list_pools, list_tasks,
       recent_tasks, record_task_outcome!, pool_status
export note_task_started!, note_relayed_start!, task_started_at, forget_task_start!, iso_utc, parse_iso_utc, TASK_TS_FORMAT
export MaintenancePatch, maintenance_patches, maintenance_patch, run_maintenance_patch, cancel_maintenance!
export start_job!, claim_job!, job_active, track_job!, job_cancelled, finish_job!, cancel_job!
export export_project, import_project, default_export_dir, list_bundles, bundle_info, reidentify_project!
export resize_pool!, set_pool_limit!
# Sink-agnostic execution (tasks/scheduler/execute.jl) — one implementation, driven by the API server today and
# by the detached runner next. See docs/todo/TASK_RUNNER_PLAN.md.
export TaskRequest, execute_task, task_request, task_request_dict
export ChainRequest, execute_chain, chain_request, chain_request_dict
export subscribe_chain_frames!, chain_event_task_id
# The detached task runner (runner/server.jl + runner/client.jl)
export RUNNER_PROTOCOL, runner_serve, runner_identity, runner_emit
export RunnerHandle, runner_launch!, runner_stop!, runner_ping, runner_alive, runner_subscribe!
export runner_submit, runner_cancel, runner_tasks, runner_recent, runner_logs, runner_pools, runner_set_pool_limit
export runner_set_task_workers, runner_reload_modules
export runner_submit_chain, runner_cancel_chain, runner_continue_chain, runner_chain_runs, runner_chain_funs

# ── Chain event bus ───────────────────────────────────────────────────────────
export subscribe_chain_events!, unsubscribe_chain_events!

# ── Chain executor ─────────────────────────────────────────────────────────────
export ChainNode, ChainEdge, ChainTemplate, ChainRun, ImageNodeState, ChainNodeStatus
export ChainScope, CHAIN_IMAGE, CHAIN_SET, CHAIN_INCREMENTAL
export ChainBarrierPolicy, BARRIER_ALL, BARRIER_REQUIRE_ALL, BARRIER_SUCCESSFUL_ONLY
export parse_chain_scope, parse_chain_barrier_policy
export NODE_PENDING, NODE_QUEUED, NODE_RUNNING, NODE_DONE, NODE_FAILED, NODE_CANCELLED, NODE_SKIPPED, NODE_WAITING
export parse_chain_node_status
export load_chain_template, save_chain_template!, load_template_from_cache
export validate_chain_template, ChainTemplateError, chain_template_from_raw, chain_root_ids, complete_template_frames!
export load_chain_run
export run_chain
export continue_chain_node!, continue_parked_on_disk!, chain_run_parked_here, task_manual, manual_check
export chain_from_history, chain_preflight, history_params_table, board_export_provenance, board_designs, gate_file_edits
export methods_report, methods_ai_phrase, methods_env_phrase, history_params_csv, methods_measure_phrase, methods_pop_phrase
export chain_run_ro_crate, chain_run_ro_crate_files, chain_run_ro_crate_zip, write_stored_zip, crc32_ieee
export chain_node, make_chain

# ── Task preview (resident worker) ────────────────────────────────────────────
# `launch!`/`close!`/`send` are the resident-child generics defined in preview.jl. Viewer used to
# define them too — retired in P9.
export launch!, close!, send
export PreviewWorker, PREVIEW_PROTOCOL, preview_alive, preview_stopping, preview_request
export preview_reply_payload
export task_previewable, preview_params, preview_params_for_run,
       preview_steps_not_previewed, preview_py_env, preview_env
export task_output_effect

# ── Includes ──────────────────────────────────────────────────────────────────
include("config_dir.jl")     # Base-only: also included standalone by api/dev.jl + api/portkill.jl
include("ports.jl")          # Base-only port-slot resolver — same standalone loaders
include("api_token.jl")      # Base-only API token (the loopback gate) — same standalone loaders
include("config.jl")
include("discard.jl")        # discard!: move a tree into projects_dir/.deleting, rm in the background
include("utils.jl")
include("run_sidecars.jl")   # {props}.{kind}.json per-run manifests (clustfeatures / motiffeatures / hmmfit)
include("single_instance.jl")  # at-most-one Cecelia per host — before any HTTP/WS bind. D7 / P5.
# The log rail: the canonical console-record shape, the tee a server installs, and `spawn_logged`
# (the only sanctioned way to start a long-lived child, because `run(cmd; wait=false)` swallows its
# stdio). Early — napari, the preview worker and the notebook server all launch through it.
include("lifeline.jl")       # Base-only: also included standalone by pluto/launch.jl
include("log_stream.jl")
include("run_usage.jl")     # the per-run usage accumulator run_py and the HPC dispatch report into
include("request_cancel.jl") # a request whose client has gone: `check_request_cancelled` between reads
include("py_runner.jl")
# OS process control (kill primitives) + the background-job registry (track/cancel by task_id) shared
# by data patches and project export/import. Foundational; before the scheduler + jobs that use it.
include("jobs.jl")
include("helpers.jl")
include("events.jl")
include("model/image.jl")
include("model/zarr_store.jl")   # OME-ZARR structural reads (series_base, ngff_*, store_rev) — before qc.jl
include("qc.jl")
include("run_log.jl")
include("run_provenance.jl")   # run history: inputs / replaces / gates a run read, read off the task specs
include("run_params_lookup.jl")   # run history: params by output name (`read_module_fun_params*`, `run_log_params_for_output`)
include("label_props.jl")
include("cell_measure_label.jl")          # a per-cell measure column in words, from the frontend's rules file
include("gating/transforms.jl")
include("gating/gates.jl")
include("gating/split_gates.jl")
include("gating/hist_gates.jl")
include("gating/follow_rule.jl")
include("gating/density.jl")
include("gating/population_manager.jl")
include("gating/gating_engine.jl")
include("spatial.jl")   # cross-poptype region queries (needs pop_df)
include("anisotropy.jl")   # branching anisotropy readouts as tidy frames (notebooks)
include("skeleton_lines.jl")   # a skeleton's branch polylines as segments (viewer + movies)
include("spatial_graph_lines.jl")   # a neighbour graph's edges as segments (viewer + movies)
include("region_edge_lines.jl")   # a region's boundary as segments (viewer + movies)
include("plotting/plot_data.jl")
include("plotting/region_area.jl")   # region composition per mm² of region (Voronoi area inside a tissue outline)
include("plotting/hmm_fit_curve.jl")   # HMM state-count comparison (chartType "elbow") from the hmmfit records
include("plotting/stats.jl")
include("plotting/image_metrics.jl")   # per-image sidecar metrics → summary plots (SPATIAL_PATTERN_PLAN D8)
include("plotting/edge_profile.jl")    # a measure along the signed distance to a region edge
include("plotting/pop_positions.jl")   # every cell at its position, tagged by population (popPositions plot)
include("tracking/track_types.jl")      # `Track` + its axis order (the measures, windows and task read it)
include("tracking/motility/steps.jl")     # the step table + per-step values (docs/TRACKING.md → Track measure definitions)
include("tracking/motility/measures.jl")  # per-track measures (same spec)
include("tracking/track_bouts.jl")       # stretches of a flag or level along a track, and their survival curve (pure)
include("tracking/contact_partners.jl")  # every target in range, by its track: what a contact run records, and its bouts per partner
include("tracking/track_props.jl")
include("tracking/merged_cells.jl")     # two cells in one outline, a flag of the next file
include("tracking/track_correction.jl")   # manual track edit ops + journal (pure; used by the task)
include("tracking/fine_flags.jl")         # flags the user called fine, known by their cells
include("tracking/motility/ensemble.jl")  # MSD, autocorrelation, plane angle, drift test, cell pairs (same spec)
include("tracking/track_headings.jl")     # per-movie heading circular stats (radiatR port; the battery reads it)
include("tracking/track_diagnostics.jl")  # track QC battery roll-up (pure; the plot AND the task QC)
include("tracking/track_events.jl")       # a track before, during and after a bout (pure; needs track_bouts.jl and motility/)
include("tracking/track_windows.jl")      # fixed-duration (tracklet) measures (pure; used by trackMeasures)
include("tracking/track_approach.jl")     # approach toward a contacts target (pure; used by trackMeasures)
include("tracking/track_cohort.jl")       # (images × population) grouping for the two track plots
include("tracking/track_classes.jl")      # one sub-population call per track (on read; TRACK_SUBPOP_GATING_PLAN P5)
include("plotting/bout_duration.jl")      # how long bouts last, as survival curves (needs track_bouts.jl)
include("plotting/contact_events.jl")     # a measure before, during and after a contact (needs track_events.jl)
include("tracking/bout_features.jl")      # bouts as Cluster tracks features (`bouts:` tokens)
include("behaviour/hmm.jl")
include("rois.jl")            # ROI sets + reviews (ROI_TRIAGE_PLAN); pure guard logic for /api/rois
include("model/set.jl")
include("model/project.jl")
include("qc_cohort.jl")   # after CciaSet (set.jl) — cohort QC dispatches on it
include("qc_gating.jl")   # after qc_cohort.jl — gating QC reuses its outlier test
include("experiment_design.jl")   # after CciaSet/CciaProject — one design per set (EXPERIMENT_DESIGN_PLAN)
include("data_source.jl")   # after CciaSet/CciaProject — where a set's images came from (DATA_SOURCE_PLAN)
include("claim_checks.jl")   # after qc_cohort.jl — claim recital S0/S1 over a set
include("leads.jl")          # after experiment_design.jl + claim_checks.jl — Find leads, the engine (FIND_LEADS_PLAN)
include("acq_sampling.jl")   # pixel size / z-step / pinhole against the optics (acq_check.jl reads it)
include("acq_check.jl")      # test-acquisition check over a set (reads meta only)
include("model/lab_log.jl")
include("lab_log_context.jl")
# the one reader/writer of settings/analysisBoards.json — after CciaProject (model/project.jl), and
# before ai/lineage.jl, whose board_summaries reads through it
include("analysis_boards.jl")
# the semantic board spec + its expander/validator (MCP board authoring, Phase 2). After
# analysis_boards.jl for BoardsDoc; `_observer_each_population` (ai/) is resolved at call time.
include("analysis_board_spec.jl")
# the agent's create-only units on a set's Workbench, expanded by the board spec above
include("workbench_units.jl")
include("tasks/task.jl")
# Form-time param advisories, single source of truth. After task.jl (uses no task types yet, but the
# registration sites in tasks/**/ are all beneath the task registry) and before any task file that
# registers a validator.
include("tasks/param_validators.jl")
include("tasks/cluster_split_advisory.jl")   # "one large group can split", on every clustering form
include("tasks/channel_advisory.jl")
# algorithm-agnostic segmentation label-store conventions shared by every segmentation task —
# after task.jl (uses the `LiveOutput` trait type), before the segment/ tasks that call it
include("segmentation.jl")
# the journal of label corrections, peer to `tracking/track_correction.jl`'s
include("label_correction.jl")
include("label_edits.jl")
include("tracking/track_edits.jl")   # what the log's lines mean for the tracks: the track frame and its replay
include("tracking/waiting_scan.jl")   # the cells the flags are looked for in while edits wait
include("label_update.jl")     # swapping an *Update measures* in: mask + table + log, finishable after a kill
# Enumerate downstream artefacts made stale by a label/track correction (P3 / Decision 5). Uses
# `img_*` accessors (image.jl) + `gating_path` (gating/population_manager.jl); comes after both.
include("correction_staleness.jl")
include("applied_track_edits.jl")   # hand edits a tracking run would replace
include("run_checks.jl")   # which outputs a user can tick, and whether the tick stands
include("waiting_edits.jl")   # which runs may not start while hand edits wait (reads run_checks.jl, label_update.jl)
include("tasks/testTasks/image_task.jl")
include("tasks/testTasks/set_task.jl")
include("tasks/testTasks/incremental_plot_task.jl")
include("tasks/importImages/omezarr.jl")
include("tasks/importImages/remove.jl")
include("tasks/importImages/measureSignal.jl")
include("tasks/importImages/migrateLegacy.jl")
include("tasks/importImages/immunemapFetch.jl")
include("tasks/cleanupImages/af_correct.jl")
include("tasks/cleanupImages/drift_correct.jl")
include("tasks/cleanupImages/stack_align.jl")
include("tasks/cleanupImages/flow_register.jl")
include("tasks/cleanupImages/smooth.jl")
include("tasks/cleanupImages/denoise.jl")
include("tasks/cleanupImages/denoise_advisory.jl")
include("tasks/opticalFlow/train_support_denoise.jl")
include("tasks/editImages/cropImage_box.jl")
include("tasks/editImages/cropImage.jl")
include("tasks/editImages/splitTissues.jl")
include("tasks/editImages/copyImage.jl")
include("tasks/editImages/zProject.jl")
include("tasks/editImages/tProject.jl")
include("tasks/editImages/bin.jl")
include("tasks/editImages/resampleZ.jl")
include("tasks/editImages/register_plan.jl")
include("tasks/editImages/register.jl")
include("tasks/editImages/flip.jl")
include("tasks/editImages/dtype.jl")
include("tasks/exportImages/ome_tiff.jl")
include("tasks/segment/cellpose.jl")
include("tasks/opticalFlow/train.jl")
include("tasks/segment/coastal.jl")
include("tasks/segment/smooth_gain.jl")   # a warning at measure time: intensities still hold smoothing's factor
include("tasks/segment/measure_step.jl")   # measuring a label set, wherever the table goes
include("tasks/segment/measure_labels.jl")
include("tasks/segment/af_cells.jl")      # per-cell AF correction → af_ intensity columns
include("tasks/segment/af_cells_reapply.jl")   # a re-measure re-applies it
include("tasks/segment/branching.jl")
include("tasks/segment/ridges.jl")
include("tasks/gate/manual_gate.jl")
include("tasks/segment/import_labels.jl")
include("tasks/segment/retired_correction.jl")  # the old cockpit's label tasks: readable, not runnable
include("tasks/segment/stale_run_qc.jl")  # QC of the runs a rebuilt cell table lost (`prune_stale_cell_run_qc!`)
include("tasks/tracking/bayesian_tracking_steps.jl")
include("tasks/tracking/bayesian_tracking.jl")
include("tasks/tracking/track_measures.jl")
include("tasks/tracking/correct.jl")
include("tasks/tracking/write_edits.jl")    # what both *Update measures* tasks do around their own work
include("tasks/tracking/update_tracks.jl")   # the viewer's track edits into the cell table
include("tasks/segment/update_measures.jl")  # drawn edits into the mask + table
include("behaviour/hmm_fit_records.jl")
include("behaviour/spatial_run_qc.jl")     # QC of aggregate and contact runs that are gone
include("behaviour/motif_records.jl")
include("tasks/behaviour/hmm_states.jl")
include("tasks/behaviour/hmm_transitions.jl")
include("tasks/behaviour/motif_discovery.jl")
include("tasks/clustPops/cluster.jl")
include("tasks/clustTracks/cluster.jl")
include("tasks/spatialAnalysis/neighbour_graph_qc.jl")
include("tasks/spatialAnalysis/cellNeighbours.jl")
include("tasks/spatialAnalysis/stratified_null.jl")   # "Keep position along", both tests below
include("tasks/spatialAnalysis/neighbourStats.jl")
include("tasks/spatialAnalysis/spatialPattern.jl")
include("tasks/spatialAnalysis/roiDiscovery.jl")
include("tasks/spatialAnalysis/aggregate_runs.jl")
include("tasks/spatialAnalysis/detectAggregates.jl")
include("tasks/spatialAnalysis/contact_targets.jl")   # target grouping shared by both contact routes
include("tasks/spatialAnalysis/cellContacts.jl")
include("tasks/spatialAnalysis/proximity_bands.jl")
include("tasks/spatialAnalysis/proximity_waves.jl")   # peak / centroid / FWHM / onset / order per population
include("tasks/spatialAnalysis/proximity_edge.jl")    # the "Region edge" distance source
include("tasks/spatialAnalysis/proximityProfile.jl")
include("tasks/spatialAnalysis/contactsMeshes.jl")
include("tasks/spatialAnalysis/aggregatesMeshes.jl")
include("tasks/spatialAnalysis/regionEdge.jl")
include("tasks/spatialAnalysis/region_edge_axis.jl")   # signed edge distance, the waves axis
include("tasks/clustRegions/graph.jl")
include("tasks/clustRegions/cluster.jl")
include("region_lens_query.jl")   # "find regions like this one" from a lens (LENS_QUERY_PLAN)
include("tasks/clustRegions/lensQuery.jl")
include("cell_cards.jl")   # docs/todo/CELL_CARDS_PLAN.md — pooled feature reader, medoid, bbox, stats
include("storage.jl")
include("segmentation_qc.jl")   # the QC records of one segmentation: moved by a rename, dropped by a delete
include("rename_value_name.jl")   # rename_value_name! (jobs tier: calls gating, ROI sets, scheduler)
include("figures.jl")         # paper figures from a spec (FIGURES_PLAN); the renderer is render_figure.py
include("analysis_runs.jl")   # per-run delete registry (IMAGE_DELETE_PLAN Decision 14); after the task files it names
include("tasks/task_registry.jl")
include("tasks/task/module_definitions.jl")
include("tasks/custom_modules.jl")
include("tasks/kept_analysis.jl")   # run_kept_analysis: the run behind a promoted scratch analysis (mcp promote.py)
include("tasks/plugins.jl")
# User drop-in sidebar profiles — the other <config_dir> data surface beside modules/. Read + written
# here; the ROUTE TABLE it filters lives in the frontend, so this validates shape only.
# See docs/todo/VIEW_PROFILES_PLAN.md.
include("view_profiles.jl")
include("tasks/scheduler.jl")
include("tasks/task_outcomes.jl")
include("tasks/chain.jl")
# Sink-agnostic task execution — the body `handle_task_run` used to inline, so the API server and the
# detached runner drive the SAME execution. See docs/todo/TASK_RUNNER_PLAN.md.
include("tasks/scheduler/execute.jl")
# Chain events -> wire frames, shared by the API server and the runner (one builder, one bank).
include("runner/chain_frames.jl")
# Task preview — the resident preview worker's lifecycle + request shape. Shares the resident-WS-
# process pattern napari.jl used to embody (retired in P9). Depends on jobs.jl's `_kill_proc_tree`.
include("preview.jl")
# The detached task runner: `server.jl` is the process that owns the pools and executes tasks,
# `client.jl` is the API server's side of it. Same resident-child lifecycle as preview.jl; after
# jobs.jl, whose `_kill_listeners_on_port` is how a runner we only ADOPTED gets stopped. See
# docs/todo/TASK_RUNNER_PLAN.md.
include("runner/server.jl")
include("runner/client.jl")
# Data patches (project-scoped maintenance scripts, run from Settings). After jobs.jl (track/cancel)
# + py_runner.jl (run_py/task_run_dir).
include("maintenance.jl")
# Project Manager export/import — background jobs (jobs.jl) that tar each store in parallel. See docs/JOBS.md.
include("project_io.jl")

# AI assistant plumbing — the engine contract (`agent_runner.jl`, one runner behind Kiwi's turns and
# the observer MCP registration) and the read-only summaries the observer tools serve. After
# scheduler.jl (uses _kill_proc_tree). The lab log's one-off "Ask Claude" pass was removed 2026-09-24:
# Kiwi's validated turn supersedes it; interactive sessions still write the lab log via append_lab_log.
include("ai/agent_runner.jl")
include("ai/observer_plugin.jl")   # the terminal plugin: observer MCP + caller hook
include("ai/claude_auth.jl")   # per-profile Claude login: status, log in, log out
# Per-profile settings (`active_profile_name()` itself is in config.jl).
include("config/profile_settings.jl")
include("ai/claude_conversations.jl")   # delete a profile's Claude conversations (shared workstation)
include("ai/ai_switch.jl")   # is AI allowed for this profile? workstation ceiling + profile preference
# HPC settings (site / profile identity / project override) + the ssh transport. After
# profile_settings.jl (identity lives in the profile bag) and jobs.jl (`_kill_proc_tree`).
# docs/todo/HPC_PLAN.md.
include("config/hpc.jl")
include("hpc/transport.jl")
# The scheduler-backend tier (D7) and the code + env on the cluster (Q1/P2). After py_runner.jl
# (`_app_dir`) and utils.jl (`_file_sha256`).
include("hpc/backend.jl")
include("hpc/usage.jl")
include("hpc/backends/slurm.jl")
include("hpc/backends/pbs.jl")
include("hpc/backends/local.jl")
include("hpc/remote_env.jl")
# Dispatch (P3): `run_py` → a cluster job. Needs the scheduler's `TaskRecord`/`is_cancelled` and
# `_task_spec`, all loaded above.
include("hpc/dispatch.jl")
# What outlives a process: reattach-by-rerun records and cancels retried until they land (P4).
include("hpc/job.jl")
include("ai/observer_summary.jl")
include("ai/lineage.jl")
include("analysis_export_provenance.jl")   # after ai/lineage.jl and tasks/chain.jl (`_parse_tkey`)
include("ai/methods_text.jl")          # a step as a sentence: `methodsText`, value phrases, references
include("ai/methods_populations.jl")   # how the populations were defined, for the Methods report
include("ai/methods_sections.jl")      # versions, hand corrections, Images and Models sections
include("ai/methods_report.jl")   # after analysis_export_provenance.jl: the draft Methods section
include("stored_zip.jl")          # a stored-method ZIP writer (the RO-Crate download)
include("ai/ro_crate.jl")         # after ai/methods_report.jl: a chain run as a Workflow Run Crate
include("ai/populations.jl")
include("ai/measures.jl")
include("ai/behaviour_clusters.jl")
include("ai/spatial.jl")
include("ai/chains.jl")
include("ai/repl_api.jl")
include("ai/labarchives.jl")   # before briefing.jl — session_briefing calls la_briefing
include("ai/briefing.jl")
export analysis_lineage, board_summaries, board_layout_summary, populations_summary, measure_summary, behaviour_summary, cluster_summary
export BoardsDoc, boards_doc_path, normalise_boards, read_boards_doc, write_boards_doc, boards_doc_payload
export BoardSpecError, expand_board, board_pop_ref, append_board, plot_specs, plot_spec_index, spec_on_page, board_template_grid,
       BOARD_VIEWS, BOARD_VIEWS_UNSUPPORTED, board_spec_cluster_suffixes,
       board_slot_areas, board_display_name,
       expand_workbench_units, append_workbench_units!, read_workbench_units, workbench_units_path, update_workbench_units!, read_workbench_kept, read_workbench_links, workbench_unit_thread, link_workbench_units!, keep_workbench_figures!, workbench_kept_captures, canvas_pages, unit_page, WORKBENCH_PAGE
export chains_summary, session_briefing
export NOTEBOOK_API, repl_api_reference, repl_api_section, write_repl_doc
export spatial_summary, contact_matrix
export active_profile_name, active_profile_dir, set_active_profile!, kiwi_terminal_command
export ClaudeAuth, claude_auth_status, claude_auth_logout!,
       claude_login_start!, claude_login_status, claude_login_code!, claude_login_cancel!
export purge_claude_conversations!, purge_claude_conversations_wanted, claude_profile_in_use
export AIOffBy, AI_OFF_MESSAGE, ai_off_by, ai_enabled, ai_state, ai_refusal
export profile_settings_path, read_profile_settings, write_profile_settings!, patch_profile_settings!
export read_profile_recents, touch_profile_recent!, overlay_profile_recents!, profile_names, record_profile_rename!
export render_figure, figure_params, figure_source, figure_stale_reason, figure_style_schema, project_figure_style, set_project_figure_style!, clean_figure_style   # figures.jl — FIGURES_PLAN
export REQUEST_VIA, REQUEST_CALLER, request_caller, author_stamp, caller_stamp
export HpcSite, HpcClass, HpcIdentity, HpcTestResult, HPC_SCHEDULERS, hpc_available, hpc_site,
       set_hpc_site!, hpc_identity, set_hpc_identity!, read_hpc_project_settings,
       set_hpc_project_account!, hpc_test_connection,
       HpcError, HpcConn, HpcSshConn, HpcLocalConn, hpc_conn, hpc_exec, hpc_exec!, hpc_rsync,
       hpc_remote_root, HpcBackend, SlurmBackend, LocalShellBackend, PbsBackend, HpcJobSpec, RemoteJobState,
       JOB_QUEUED, JOB_RUNNING, JOB_GONE, hpc_backend, hpc_render_script, hpc_submit, hpc_poll,
       hpc_cancel, hpc_exit_reason, hpc_watch_job, hpc_sync_code!, hpc_lock_hash, hpc_env_status,
       hpc_install_env!, hpc_require_env, hpc_cleanup!, hpc_active_jobs, hpc_node_shapes, HpcUsage, hpc_job_usage, hpc_usage_lines, RunTarget, TARGET_LOCAL, TARGET_HPC, run_target,
       HpcStage, HPC_STAGE_NONE, HPC_STAGE_SYNC, HPC_STAGE_QUEUED, HPC_STAGE_RUNNING, HPC_STAGE_PULL,
       task_runs_on_hpc, hpc_resources, HpcResources, hpc_task_cpus, hpc_queue_cancel!,
       hpc_pending_cancels, hpc_retry_cancels!
export ClaudeAgent, agent_available, agent_bin_path, observer_mcp_config, observer_mcp_spec,
       chat_mcp_config, chat_claude_argv, chat_claude_env, AUTONOMOUS_MCP_NAME,
       observer_api_url, observer_hook_settings, observer_caller_hook, OBSERVER_HOOK_MATCHER,
       OBSERVER_MCP_NAME, observer_registration_state,
       claude_config_path, read_registered_observer_spec,
       read_local_observer_specs, observer_shadow_dirs, shadowing_observer_dirs, mcp_connections,
       remove_shadowing_observer_mcps,
       OBSERVER_PLUGIN_ID, observer_marketplace_dir, observer_plugin_options, shipped_plugin_version,
       claude_settings_path, read_observer_plugin, observer_plugin_state, install_observer_plugin,
       observer_agent_bin, OBSERVER_MODELS, observer_default_model, observer_valid_model,
       turn_profile

end
