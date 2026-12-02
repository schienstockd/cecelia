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
  model["model<br/><small>10 files · 3.6k lines</small>"]
  jobs__export__import__maintenance_["jobs (export, import, maintenance)<br/><small>4 files · 1.0k lines</small>"]
  config["config<br/><small>17 files · 4.1k lines</small>"]
  scheduler_chains["scheduler+chains<br/><small>22 files · 5.7k lines</small>"]
  task_framework["task framework<br/><small>14 files · 4.1k lines</small>"]
  tasks["tasks<br/><small>91 files · 13.5k lines</small>"]
  runner["runner<br/><small>4 files · 1.1k lines</small>"]
  cell_data["cell data<br/><small>3 files · 1.7k lines</small>"]
  gating["gating<br/><small>23 files · 6.4k lines</small>"]
  tracking_spatial["tracking+spatial<br/><small>17 files · 5.0k lines</small>"]
  qc_checks["qc+checks<br/><small>9 files · 4.3k lines</small>"]
  plots_boards["plots+boards<br/><small>13 files · 5.2k lines</small>"]
  ai_lab_log["ai+lab log<br/><small>20 files · 4.9k lines</small>"]
  package_root["package root<br/><small>1 files · 0.6k lines</small>"]
  tasks -->|71| model
  package_root -->|47| tasks
  plots_boards -->|41| model
  scheduler_chains -->|38| task_framework
  tasks -->|37| config
  tasks -->|37| tracking_spatial
  plots_boards -->|28| gating
  tasks -->|26| cell_data
  ai_lab_log -->|25| gating
  ai_lab_log -->|25| model
  tasks -->|22| gating
  tasks -->|22| qc_checks
  tracking_spatial -->|21| cell_data
  runner -->|19| scheduler_chains
  task_framework -->|18| model
  ai_lab_log -->|17| config
  gating -->|17| model
  jobs__export__import__maintenance_ -->|17| config
  package_root -->|17| gating
  qc_checks -->|17| model
  tracking_spatial -->|17| gating
  tracking_spatial -->|17| model
  ai_lab_log -->|16| scheduler_chains
  gating -->|16| cell_data
  jobs__export__import__maintenance_ -->|16| model
  scheduler_chains -->|16| config
  scheduler_chains -->|16| model
```

## API server → package (`api/src` → `app/src`)

The API server's own files are grouped on the left; arrows into the package only.

```mermaid
flowchart LR
  subgraph API["api/src"]
    api__server_ws["api: server+ws<br/><small>6 files · 3.1k lines</small>"]
    api__rendering["api: rendering<br/><small>16 files · 9.7k lines</small>"]
    api__claude_kiwi["api: claude+kiwi<br/><small>10 files · 4.1k lines</small>"]
    api__routes["api: routes<br/><small>46 files · 17.7k lines</small>"]
  end
  subgraph PKG["app/src — Cecelia.jl"]
    model["model<br/><small>10 files · 3.6k lines</small>"]
    config["config<br/><small>17 files · 4.1k lines</small>"]
    run_records["run records<br/><small>3 files · 0.7k lines</small>"]
    scheduler_chains["scheduler+chains<br/><small>22 files · 5.7k lines</small>"]
    task_framework["task framework<br/><small>14 files · 4.1k lines</small>"]
    tasks["tasks<br/><small>91 files · 13.5k lines</small>"]
    runner["runner<br/><small>4 files · 1.1k lines</small>"]
    cell_data["cell data<br/><small>3 files · 1.7k lines</small>"]
    gating["gating<br/><small>23 files · 6.4k lines</small>"]
    tracking_spatial["tracking+spatial<br/><small>17 files · 5.0k lines</small>"]
    qc_checks["qc+checks<br/><small>9 files · 4.3k lines</small>"]
    plots_boards["plots+boards<br/><small>13 files · 5.2k lines</small>"]
    hpc["hpc<br/><small>9 files · 2.6k lines</small>"]
    ai_lab_log["ai+lab log<br/><small>20 files · 4.9k lines</small>"]
    logging["logging<br/><small>1 files · 0.4k lines</small>"]
  end
  api__routes -->|124| gating
  api__routes -->|84| model
  api__routes -->|69| config
  api__claude_kiwi -->|46| ai_lab_log
  api__rendering -->|35| model
  api__routes -->|32| plots_boards
  api__routes -->|31| scheduler_chains
  api__routes -->|31| tracking_spatial
  api__routes -->|28| qc_checks
  api__routes -->|28| task_framework
  api__server_ws -->|28| config
  api__claude_kiwi -->|23| config
  api__routes -->|21| ai_lab_log
  api__rendering -->|19| config
  api__rendering -->|19| gating
  api__server_ws -->|16| runner
  api__server_ws -->|16| scheduler_chains
  api__rendering -->|15| tracking_spatial
  api__routes -->|15| hpc
  api__routes -->|13| cell_data
  api__routes -->|12| tasks
  api__rendering -->|10| cell_data
  api__server_ws -->|8| model
  api__claude_kiwi -->|7| model
  api__routes -->|6| run_records
  api__server_ws -->|6| logging
```

## Two-way dependencies between package areas

Both directions present (any n). In one module these are legal, but each pair is two areas that cannot be understood apart.

| Areas | → | ← |
|---|---|---|
| run history ↔ task framework | 12: `_composite_step_names`, `_history_leaves`, `_history_output`, `_keyed_strings`, … | 1: `run_provenance` |
| scheduler+chains ↔ hpc | 3: `_with_run_target`, `hpc_resources`, `task_runs_on_hpc` | 3: `_task_pool_name`, `is_cancelled`, `iso_utc` |
| gating ↔ tracking+spatial | 8: `_track_class_mask`, `add_pop_fraction_cols!`, `is_tracked`, `track_aggregate_base`, … | 17: `PopulationTree`, `_catkey`, `_clustfeatures_features`, `_coerce_filter_fun`, … |
| gating ↔ qc+checks | 6: `_cohort_outliers`, `cohort_value_names`, `qc_finding`, `qc_path`, … | 7: `_gate_canon`, `gating_qc!`, `gating_qc_fun`, `gating_qc_pop_type`, … |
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
| **jobs (export, import, maintenance)** | 16 | · | 17 | 8 |  | 1 | 1 |  |  | 2 | 2 | 5 | 2 |  |  |  |  |  |  |
| **config** |  |  | · |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |
| **run records** |  |  | 5 | · |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |
| **run history** | 15 |  | 2 | 9 | · |  | 12 |  |  |  | 2 | 10 | 1 | 11 |  |  |  |  |  |
| **scheduler+chains** | 16 |  | 16 | 15 | 9 | · | 38 | 3 |  | 3 | 2 | 7 |  | 2 |  | 3 |  | 1 |  |
| **task framework** | 18 |  | 15 | 4 | 1 |  | · |  |  |  | 4 | 2 |  | 3 |  |  |  |  |  |
| **tasks** | 71 |  | 37 | 7 | 3 |  | 8 | · |  | 2 | 26 | 22 | 37 | 22 |  |  |  |  |  |
| **runner** | 1 |  | 14 |  |  | 19 |  |  | · |  |  |  |  |  |  |  |  | 6 |  |
| **python bridge** |  |  | 8 | 2 |  |  |  |  |  | · |  |  |  |  |  |  |  |  |  |
| **cell data** | 14 |  | 7 |  |  |  |  |  |  | 2 | · |  |  |  |  |  |  |  |  |
| **gating** | 17 |  | 13 | 9 |  |  |  |  |  |  | 16 | · | 8 | 6 |  |  |  |  |  |
| **tracking+spatial** | 17 |  | 6 | 2 |  |  |  |  |  |  | 21 | 17 | · | 1 |  |  |  |  |  |
| **qc+checks** | 17 |  | 6 | 2 |  |  |  |  |  |  |  | 7 |  | · |  |  |  |  |  |
| **plots+boards** | 41 |  | 7 | 10 | 2 | 3 | 5 | 12 |  | 2 | 11 | 28 | 9 | 6 | · |  | 5 |  |  |
| **hpc** | 1 |  | 14 | 1 |  | 3 | 2 | 1 |  | 3 |  |  |  |  |  | · |  |  |  |
| **ai+lab log** | 25 | 1 | 17 | 11 | 2 | 16 | 9 | 1 |  |  | 5 | 25 | 1 | 8 | 4 | 1 | · |  |  |
| **logging** |  |  | 1 |  |  |  |  |  |  |  |  |  |  |  |  |  |  | · |  |
| **package root** | 4 | 1 | 4 | 1 | 3 | 12 | 3 | 47 | 1 |  | 1 | 17 | 7 | 1 | 3 | 10 | 2 | 1 | · |
| **api: server+ws** | 8 | 5 | 28 | 2 |  | 16 | 2 |  | 16 |  |  |  |  |  |  |  | 2 | 6 |  |
| **api: rendering** | 35 |  | 19 |  |  | 3 |  |  |  | 1 | 10 | 19 | 15 |  |  |  |  |  |  |
| **api: claude+kiwi** | 7 |  | 23 | 5 |  |  | 3 |  |  |  | 4 | 5 | 1 |  | 5 |  | 46 |  |  |
| **api: routes** | 84 | 5 | 69 | 6 | 5 | 31 | 28 | 12 | 5 | 3 | 13 | 124 | 31 | 28 | 32 | 15 | 21 | 1 |  |

</details>

