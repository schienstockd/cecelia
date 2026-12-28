# Julia — areas and who calls whom

> **Generated** by `scripts/architecture/julia_extract.jl` — do not edit; run `pixi run arch-diagrams`.

The backend is **one module** (`Cecelia`, every file `include`d), so there is no module graph. These
areas are a curated grouping of files (`scripts/architecture/julia_areas.toml`); the arrows are from
the code: `A → B (n)` means files in A call `n` distinct functions (or name `n` types) defined in B.
Static name matching — approximate, see the script header.

**Read it as a size map.** Big areas call more, so the thickest arrows mostly show where the code
is, not where it is wrong. What to act on is the calls up the declared layer order (below, and
listed by name in [`gaps.md`](../gaps.md#julia-upward)). Diagram rule: the strongest 25 arrows per diagram
(ties at the cut-off included); every count is in the full matrix at the bottom.

## Inside the package (`app/src`)

```mermaid
flowchart LR
  model["model<br/><small>10 files · 4.0k lines</small>"]
  jobs__export__import__maintenance_["jobs (export, import, maintenance)<br/><small>5 files · 1.4k lines</small>"]
  config["config<br/><small>18 files · 4.3k lines</small>"]
  run_history["run history<br/><small>8 files · 2.9k lines</small>"]
  scheduler_chains["scheduler+chains<br/><small>22 files · 6.1k lines</small>"]
  task_framework["task framework<br/><small>16 files · 5.1k lines</small>"]
  tasks["tasks<br/><small>98 files · 14.3k lines</small>"]
  runner["runner<br/><small>4 files · 1.2k lines</small>"]
  cell_data["cell data<br/><small>4 files · 2.1k lines</small>"]
  gating["gating<br/><small>24 files · 7.0k lines</small>"]
  tracking_spatial["tracking+spatial<br/><small>26 files · 6.6k lines</small>"]
  qc_checks["qc+checks<br/><small>11 files · 4.8k lines</small>"]
  plots_boards["plots+boards<br/><small>18 files · 7.7k lines</small>"]
  ai_lab_log["ai+lab log<br/><small>21 files · 5.5k lines</small>"]
  package_root["package root<br/><small>1 files · 0.6k lines</small>"]
  tasks -->|86| model
  scheduler_chains -->|66| task_framework
  tasks -->|57| tracking_spatial
  plots_boards -->|48| gating
  package_root -->|44| tasks
  plots_boards -->|43| model
  tasks -->|43| config
  run_history -->|33| model
  ai_lab_log -->|30| model
  tasks -->|30| qc_checks
  tasks -->|29| cell_data
  tasks -->|29| gating
  run_history -->|28| task_framework
  ai_lab_log -->|25| gating
  qc_checks -->|24| model
  tracking_spatial -->|24| cell_data
  plots_boards -->|23| tracking_spatial
  task_framework -->|22| model
  runner -->|21| scheduler_chains
  task_framework -->|21| config
  scheduler_chains -->|20| model
  cell_data -->|19| model
  gating -->|19| model
  tracking_spatial -->|19| model
  ai_lab_log -->|18| config
  ai_lab_log -->|18| scheduler_chains
  jobs__export__import__maintenance_ -->|18| config
  jobs__export__import__maintenance_ -->|18| model
  plots_boards -->|18| tasks
  scheduler_chains -->|18| config
  tracking_spatial -->|18| gating
```

## API server → package (`api/src` → `app/src`)

The API server's own files are grouped on the left; arrows into the package only.

```mermaid
flowchart LR
  subgraph API["api/src"]
    api__server_ws["api: server+ws<br/><small>6 files · 3.3k lines</small>"]
    api__rendering["api: rendering<br/><small>16 files · 10.2k lines</small>"]
    api__claude_kiwi["api: claude+kiwi<br/><small>14 files · 5.6k lines</small>"]
    api__routes["api: routes<br/><small>49 files · 19.8k lines</small>"]
  end
  subgraph PKG["app/src — Cecelia.jl"]
    model["model<br/><small>10 files · 4.0k lines</small>"]
    config["config<br/><small>18 files · 4.3k lines</small>"]
    run_history["run history<br/><small>8 files · 2.9k lines</small>"]
    scheduler_chains["scheduler+chains<br/><small>22 files · 6.1k lines</small>"]
    task_framework["task framework<br/><small>16 files · 5.1k lines</small>"]
    tasks["tasks<br/><small>98 files · 14.3k lines</small>"]
    runner["runner<br/><small>4 files · 1.2k lines</small>"]
    cell_data["cell data<br/><small>4 files · 2.1k lines</small>"]
    gating["gating<br/><small>24 files · 7.0k lines</small>"]
    tracking_spatial["tracking+spatial<br/><small>26 files · 6.6k lines</small>"]
    qc_checks["qc+checks<br/><small>11 files · 4.8k lines</small>"]
    plots_boards["plots+boards<br/><small>18 files · 7.7k lines</small>"]
    hpc["hpc<br/><small>9 files · 2.5k lines</small>"]
    ai_lab_log["ai+lab log<br/><small>21 files · 5.5k lines</small>"]
  end
  api__routes -->|140| gating
  api__routes -->|100| model
  api__routes -->|77| config
  api__routes -->|56| tracking_spatial
  api__claude_kiwi -->|47| ai_lab_log
  api__routes -->|40| plots_boards
  api__rendering -->|37| model
  api__routes -->|34| cell_data
  api__routes -->|34| scheduler_chains
  api__routes -->|31| task_framework
  api__routes -->|30| qc_checks
  api__server_ws -->|30| config
  api__claude_kiwi -->|26| config
  api__rendering -->|26| gating
  api__rendering -->|22| config
  api__routes -->|21| ai_lab_log
  api__claude_kiwi -->|20| plots_boards
  api__rendering -->|18| tracking_spatial
  api__routes -->|18| tasks
  api__server_ws -->|17| runner
  api__server_ws -->|17| scheduler_chains
  api__routes -->|16| run_history
  api__routes -->|15| hpc
  api__claude_kiwi -->|11| model
  api__rendering -->|10| cell_data
```

## Two-way dependencies between package areas

Both directions present (any n). In one module these are legal, but each pair is two areas that cannot be understood apart.

| Areas | → | ← |
|---|---|---|
| run history ↔ task framework | 28: `CompositeTask`, `_absent_param_defaults`, `_composite_sets`, `_composite_step_names`, … | 1: `run_provenance` |
| scheduler+chains ↔ hpc | 3: `_with_run_target`, `hpc_resources`, `task_runs_on_hpc` | 3: `_task_pool_name`, `is_cancelled`, `iso_utc` |
| gating ↔ tracking+spatial | 13: `_class_level_for`, `_track_class_mask`, `add_pop_fraction_cols!`, `is_track_id`, … | 18: `PopulationTree`, `_catkey`, `_clustfeatures_features`, `_coerce_filter_fun`, … |
| gating ↔ qc+checks | 7: `_cohort_outliers`, `cohort_value_names`, `prune_stale_run_qc!`, `qc_finding`, … | 7: `_gate_canon`, `gating_qc!`, `gating_qc_fun`, `gating_qc_pop_type`, … |
| tracking+spatial ↔ qc+checks | 3: `prune_stale_bare_qc!`, `prune_stale_run_qc!`, `qc_finding` | 1: `is_track_id` |
| plots+boards ↔ ai+lab log | 5: `_collect_contact_stats`, `_collect_pattern_stats`, `_collect_proximity_stats`, `contact_matrix`, … | 4: `boards_doc_path`, `plot_spec_index`, `plot_summary_data`, `read_boards_doc` |

## Layers — calls up the declared order

The declared order, bottom first (`[layers]` in `julia_areas.toml`). An area may call its own tier and the ones below; a call up the order is a gap, listed by name in [`gaps.md`](../gaps.md#julia-upward).

| Tier | Areas |
|---|---|
| 1 | config, logging |
| 2 | model, run records |
| 3 | python bridge, cell data |
| 4 | gating, tracking+spatial, qc+checks |
| 5 | task framework, run history |
| 6 | tasks |
| 7 | scheduler+chains, hpc, jobs (export, import, maintenance) |
| 8 | runner, plots+boards, ai+lab log |
| 9 | package root |

<details><summary>Full matrix (rows call columns)</summary>

| | model | jobs (export, import, maintenance) | config | run records | run history | scheduler+chains | task framework | tasks | runner | python bridge | cell data | gating | tracking+spatial | qc+checks | plots+boards | hpc | ai+lab log | logging | package root |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| **model** | · |  | 11 | 1 |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |
| **jobs (export, import, maintenance)** | 18 | · | 18 | 9 | 7 | 1 | 5 |  |  | 2 | 4 | 11 | 4 | 7 |  |  |  |  |  |
| **config** |  |  | · |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |
| **run records** |  |  | 5 | · |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |
| **run history** | 33 |  | 3 | 16 | · |  | 28 |  |  |  | 9 | 16 | 7 | 12 |  |  |  |  |  |
| **scheduler+chains** | 20 |  | 18 | 16 | 13 | · | 66 | 5 |  | 2 | 2 | 6 |  | 2 |  | 3 |  | 1 |  |
| **task framework** | 22 |  | 21 | 4 | 1 |  | · |  |  |  | 4 | 2 | 2 | 3 |  |  |  |  |  |
| **tasks** | 86 |  | 43 | 14 | 12 |  | 14 | · |  | 2 | 29 | 29 | 57 | 30 |  |  |  |  |  |
| **runner** | 1 |  | 15 |  |  | 21 | 3 |  | · |  |  |  |  |  |  |  |  | 6 |  |
| **python bridge** |  |  | 10 | 2 |  |  |  |  |  | · |  |  |  |  |  |  |  |  |  |
| **cell data** | 19 |  | 11 |  |  |  |  |  |  | 2 | · |  |  |  |  |  |  |  |  |
| **gating** | 19 |  | 16 | 9 |  |  |  |  |  |  | 17 | · | 13 | 7 |  |  |  |  |  |
| **tracking+spatial** | 19 |  | 10 | 6 |  |  |  |  |  |  | 24 | 18 | · | 3 |  |  |  |  |  |
| **qc+checks** | 24 |  | 7 | 2 |  |  |  |  |  |  | 4 | 7 | 1 | · |  |  |  |  |  |
| **plots+boards** | 43 |  | 11 | 9 | 6 | 3 | 3 | 18 |  | 2 | 16 | 48 | 23 | 12 | · |  | 5 |  |  |
| **hpc** | 3 |  | 16 | 1 |  | 3 | 2 | 1 |  | 2 |  |  |  |  |  | · |  |  |  |
| **ai+lab log** | 30 | 1 | 18 | 11 | 4 | 18 | 15 |  |  |  | 5 | 25 | 6 | 8 | 4 | 1 | · |  |  |
| **logging** |  |  | 1 |  |  |  |  |  |  |  |  |  |  |  |  |  |  | · |  |
| **package root** | 4 | 1 | 5 | 1 | 3 | 12 | 3 | 44 | 1 |  | 5 | 17 | 7 | 1 | 10 | 10 | 2 | 1 | · |
| **api: server+ws** | 8 | 5 | 30 | 2 | 2 | 17 | 3 | 2 | 17 |  |  |  |  |  |  |  | 2 | 6 |  |
| **api: rendering** | 37 |  | 22 |  |  | 3 |  | 1 |  | 1 | 10 | 26 | 18 |  |  |  |  |  |  |
| **api: claude+kiwi** | 11 |  | 26 | 5 |  |  | 3 |  |  |  | 4 | 8 | 1 | 6 | 20 |  | 47 |  |  |
| **api: routes** | 100 | 7 | 77 | 9 | 16 | 34 | 31 | 18 | 7 | 2 | 34 | 140 | 56 | 30 | 40 | 15 | 21 | 1 |  |

</details>

