# Vue — stores

> **Generated** by `scripts/architecture/vue_extract.py` — do not edit; run `pixi run arch-diagrams`.


The 37 Pinia stores in `frontend/src/stores/`. Arrow `a → b`: store a imports store b.

**Base stores** — imported by 5 or more other stores: `log`, `project`, `projectMeta`, `settings`, `ws`.
Arrows into them are not drawn (they would hide everything else); each box says which base stores it
uses instead. Box also shows how many files import the store.

```mermaid
flowchart LR
  subgraph BASE["base stores"]
    log["log<br/><small>52 importers</small>"]
    project["project<br/><small>80 importers</small>"]
    projectMeta["projectMeta<br/><small>65 importers</small>"]
    settings["settings<br/><small>82 importers</small>"]
    ws["ws<br/><small>37 importers</small>"]
  end
  analysisLayout["analysisLayout<br/><small>6 importers</small><br/><small>uses log, projectMeta, ws</small>"]
  analysisTabs["analysisTabs<br/><small>7 importers</small>"]
  animation["animation<br/><small>3 importers</small>"]
  appControl["appControl<br/><small>22 importers</small><br/><small>uses settings</small>"]
  blackboard["blackboard<br/><small>3 importers</small>"]
  canvasPanelExports["canvasPanelExports<br/><small>5 importers</small><br/><small>uses projectMeta, ws</small>"]
  canvasPanels["canvasPanels<br/><small>11 importers</small><br/><small>uses projectMeta</small>"]
  captureReshow["captureReshow<br/><small>6 importers</small>"]
  correctionCockpit["correctionCockpit<br/><small>2 importers</small>"]
  customModules["customModules<br/><small>7 importers</small>"]
  gating["gating<br/><small>8 importers</small><br/><small>uses log, project, projectMeta, ws</small>"]
  guide["guide<br/><small>7 importers</small><br/><small>uses project, projectMeta</small>"]
  guideMirror["guideMirror<br/><small>2 importers</small>"]
  kiwi["kiwi<br/><small>13 importers</small><br/><small>uses projectMeta, settings, ws</small>"]
  labCapture["labCapture<br/><small>4 importers</small><br/><small>uses projectMeta, settings</small>"]
  layoutFold["layoutFold<br/><small>4 importers</small><br/><small>uses settings</small>"]
  leads["leads<br/><small>4 importers</small><br/><small>uses project, projectMeta, ws</small>"]
  linkedSelection["linkedSelection<br/><small>6 importers</small>"]
  observer["observer<br/><small>26 importers</small>"]
  paramHandoff["paramHandoff<br/><small>2 importers</small>"]
  plotNotes["plotNotes<br/><small>2 importers</small><br/><small>uses projectMeta</small>"]
  plotRegistry["plotRegistry<br/><small>4 importers</small><br/><small>uses projectMeta</small>"]
  push["push<br/><small>7 importers</small>"]
  shareTarget["shareTarget<br/><small>3 importers</small>"]
  staleOutputs["staleOutputs<br/><small>6 importers</small><br/><small>uses project, projectMeta</small>"]
  taskDefs["taskDefs<br/><small>16 importers</small>"]
  taskDrafts["taskDrafts<br/><small>1 importers</small>"]
  taskPreview["taskPreview<br/><small>1 importers</small><br/><small>uses log</small>"]
  tasks["tasks<br/><small>28 importers</small>"]
  trackOpsQueue["trackOpsQueue<br/><small>2 importers</small>"]
  viewProfiles["viewProfiles<br/><small>5 importers</small><br/><small>uses settings</small>"]
  viewer["viewer<br/><small>46 importers</small>"]
  analysisLayout --> analysisTabs
  guide --> appControl
  guide --> customModules
  guide --> layoutFold
  guide --> observer
  guide --> tasks
  guide --> viewProfiles
  kiwi --> observer
  plotNotes --> blackboard
  project --> analysisLayout
  project --> analysisTabs
  project --> canvasPanels
  project --> log
  project --> settings
  projectMeta --> analysisLayout
  projectMeta --> analysisTabs
  projectMeta --> animation
  projectMeta --> canvasPanels
  projectMeta --> log
  projectMeta --> project
  settings --> appControl
  staleOutputs --> tasks
  taskPreview --> viewer
  tasks --> appControl
  viewer --> canvasPanels
  ws --> appControl
  ws --> blackboard
  ws --> labCapture
  ws --> linkedSelection
  ws --> log
  ws --> project
  ws --> projectMeta
  ws --> push
  ws --> taskDefs
  ws --> tasks
  ws --> viewer
```

## Who imports each store

| Store | Importers | By group |
|---|---|---|
| `settings` | 82 | components (flat) 20, composables 18, components/viewerWindow 12, modules 10, components/canvas 6, stores 6, components (other) 3, tasks 3, app root 2, components/plots 1, utils (flat) 1 |
| `project` | 80 | components (flat) 23, modules 19, components/plots 11, composables 7, stores 6, components/canvas 5, components (other) 3, tasks 2, utils (flat) 2, app root 1, lib (flat) 1 |
| `projectMeta` | 65 | modules 19, components (flat) 18, stores 12, composables 6, components/canvas 3, tasks 3, components (other) 2, app root 1, utils (flat) 1 |
| `log` | 52 | modules 16, components (flat) 13, composables 6, stores 6, app root 2, components/canvas 2, tasks 2, utils/viewer 2, components/plots 1, lib (flat) 1, utils (flat) 1 |
| `viewer` | 46 | composables 10, modules 10, components/plots 9, components (flat) 5, utils/viewer 3, components/viewerWindow 2, stores 2, app root 1, components (other) 1, components/canvas 1, tasks 1, utils (flat) 1 |
| `ws` | 37 | composables 11, components (flat) 8, modules 6, stores 5, tasks 2, app root 1, components/canvas 1, components/plots 1, lib (flat) 1, utils (flat) 1 |
| `tasks` | 28 | components (flat) 9, modules 5, composables 3, stores 3, tasks 3, utils (flat) 2, app root 1, components/plots 1, lib (flat) 1 |
| `observer` | 26 | components (flat) 14, components (other) 4, components/canvas 2, composables 2, stores 2, app root 1, components/viewerWindow 1 |
| `appControl` | 22 | components (flat) 8, stores 4, composables 3, modules 3, app root 2, components (other) 1, lib (flat) 1 |
| `taskDefs` | 16 | components (flat) 7, components/plots 2, composables 2, modules 2, components (other) 1, stores 1, tasks 1 |
| `kiwi` | 13 | components (flat) 4, composables 4, components (other) 3, components/canvas 2 |
| `canvasPanels` | 11 | composables 4, stores 3, components/canvas 2, modules 2 |
| `gating` | 8 | modules 4, components/canvas 2, components (flat) 1, components/plots 1 |
| `analysisTabs` | 7 | stores 3, components/canvas 1, composables 1, modules 1, utils (flat) 1 |
| `customModules` | 7 | components (flat) 4, modules 2, stores 1 |
| `guide` | 7 | components (flat) 6, app root 1 |
| `push` | 7 | composables 3, components (other) 1, components/plots 1, modules 1, stores 1 |
| `analysisLayout` | 6 | components/canvas 2, stores 2, composables 1, modules 1 |
| `captureReshow` | 6 | modules 3, components/canvas 2, composables 1 |
| `linkedSelection` | 6 | app root 1, components/canvas 1, composables 1, modules 1, stores 1, utils (flat) 1 |
| `staleOutputs` | 6 | components (flat) 4, modules 1, tasks 1 |
| `canvasPanelExports` | 5 | composables 3, components/canvas 1, components/plots 1 |
| `viewProfiles` | 5 | components (flat) 4, stores 1 |
| `labCapture` | 4 | components (flat) 2, app root 1, stores 1 |
| `layoutFold` | 4 | components (flat) 3, stores 1 |
| `leads` | 4 | app root 1, components (flat) 1, components (other) 1, components/canvas 1 |
| `plotRegistry` | 4 | composables 2, components (other) 1, components/canvas 1 |
| `animation` | 3 | modules 2, stores 1 |
| `blackboard` | 3 | stores 2, components/canvas 1 |
| `shareTarget` | 3 | composables 2, components (other) 1 |
| `correctionCockpit` | 2 | components (other) 1, components/plots 1 |
| `guideMirror` | 2 | app root 1, components (flat) 1 |
| `paramHandoff` | 2 | modules 1, tasks 1 |
| `plotNotes` | 2 | components/canvas 2 |
| `trackOpsQueue` | 2 | components (other) 1, components/plots 1 |
| `taskDrafts` | 1 | tasks 1 |
| `taskPreview` | 1 | components (flat) 1 |
