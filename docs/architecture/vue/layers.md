# Vue — layers and who imports whom

> **Generated** by `scripts/architecture/vue_extract.py` — do not edit; run `pixi run arch-diagrams`.


Groups are the directories under `frontend/src/` (rule in the script header). `A → B (n)`: n import
statements from files in A to files in B. **A size map:** big directories import more, so the thick
arrows show where the code is. The strongest 30 arrows are drawn; the full matrix is below.

```mermaid
flowchart LR
  app_root["app root<br/><small>3 files · 0.5k lines</small>"]
  components__flat_["components (flat)<br/><small>141 files · 27.5k lines</small>"]
  components__other_["components (other)<br/><small>11 files · 2.4k lines</small>"]
  components_canvas["components/canvas<br/><small>31 files · 9.2k lines</small>"]
  components_lightPath["components/lightPath<br/><small>6 files · 0.3k lines</small>"]
  components_plots["components/plots<br/><small>41 files · 10.7k lines</small>"]
  components_viewerWindow["components/viewerWindow<br/><small>29 files · 3.4k lines</small>"]
  composables["composables<br/><small>83 files · 9.4k lines</small>"]
  directives["directives<br/><small>2 files · 0.1k lines</small>"]
  lib__flat_["lib (flat)<br/><small>40 files · 4.0k lines</small>"]
  lib_guides["lib/guides<br/><small>25 files · 4.5k lines</small>"]
  lib_webgpu["lib/webgpu<br/><small>15 files · 5.2k lines</small>"]
  modules["modules<br/><small>52 files · 19.9k lines</small>"]
  plots["plots<br/><small>57 files · 9.7k lines</small>"]
  stores["stores<br/><small>36 files · 8.4k lines</small>"]
  tasks["tasks<br/><small>21 files · 10.8k lines</small>"]
  utils__flat_["utils (flat)<br/><small>334 files · 40.7k lines</small>"]
  utils_viewer["utils/viewer<br/><small>29 files · 3.8k lines</small>"]
  components__flat_ -->|262| utils__flat_
  modules -->|179| utils__flat_
  components__flat_ -->|156| stores
  composables -->|155| utils__flat_
  modules -->|138| components__flat_
  components_canvas -->|117| utils__flat_
  modules -->|106| stores
  components_plots -->|103| plots
  stores -->|99| utils__flat_
  composables -->|91| stores
  components_plots -->|83| utils__flat_
  modules -->|81| composables
  components__flat_ -->|67| lib__flat_
  components__flat_ -->|66| composables
  tasks -->|62| utils__flat_
  components_plots -->|60| composables
  components_canvas -->|51| plots
  components_canvas -->|50| components__flat_
  modules -->|50| plots
  modules -->|46| components_canvas
  utils_viewer -->|43| utils__flat_
  components_viewerWindow -->|41| components__flat_
  components_canvas -->|39| stores
  composables -->|35| utils_viewer
  components__other_ -->|32| utils__flat_
  components_canvas -->|32| composables
  app_root -->|31| modules
  components_plots -->|31| stores
  components_plots -->|30| components__flat_
  lib_webgpu -->|27| utils__flat_
```

<details><summary>Full matrix (rows import columns)</summary>

| | app root | components (flat) | components (other) | components/canvas | components/lightPath | components/plots | components/viewerWindow | composables | directives | lib (flat) | lib/guides | lib/webgpu | modules | plots | stores | tasks | utils (flat) | utils/viewer |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| **app root** | · | 18 | 2 |  |  |  |  | 4 | 2 | 14 |  |  | 31 |  | 17 |  | 3 | 1 |
| **components (flat)** |  | · | 2 |  | 5 | 1 |  | 66 |  | 67 | 11 |  |  | 11 | 156 | 2 | 262 | 2 |
| **components (other)** |  | 20 | · |  |  | 1 |  | 13 |  | 6 |  |  |  |  | 23 |  | 32 | 4 |
| **components/canvas** |  | 50 | 2 | · |  | 21 |  | 32 |  | 4 |  |  | 2 | 51 | 39 |  | 117 | 2 |
| **components/lightPath** |  |  |  |  | · |  |  |  |  |  |  |  |  |  |  |  |  |  |
| **components/plots** |  | 30 |  | 2 |  | · |  | 60 |  | 6 |  |  |  | 103 | 31 |  | 83 | 3 |
| **components/viewerWindow** |  | 41 | 2 |  |  | 1 | · | 6 |  | 3 |  |  |  | 3 | 15 |  | 24 | 18 |
| **composables** |  |  |  |  |  |  |  | · |  | 6 |  |  |  | 14 | 91 |  | 155 | 35 |
| **directives** |  |  |  |  |  |  |  |  | · |  |  |  |  |  |  |  | 3 |  |
| **lib (flat)** |  |  |  |  |  |  |  |  |  | · |  |  |  |  | 1 |  | 12 |  |
| **lib/guides** |  |  |  | 1 |  |  |  |  |  | 4 | · |  | 1 |  |  |  | 4 |  |
| **lib/webgpu** |  |  |  |  |  |  |  |  |  |  |  | · |  |  |  |  | 27 |  |
| **modules** |  | 138 | 1 | 46 |  | 11 | 26 | 81 |  | 18 |  | 3 | · | 50 | 106 | 20 | 179 | 19 |
| **plots** |  |  |  |  |  |  |  |  |  | 1 |  |  |  | · |  |  | 24 | 1 |
| **stores** | 1 |  |  |  |  |  |  | 5 |  | 12 | 4 |  |  | 2 | · | 1 | 99 | 9 |
| **tasks** |  | 22 | 1 |  |  |  |  | 7 |  | 9 |  |  |  |  | 20 | · | 62 | 1 |
| **utils (flat)** |  |  |  |  |  |  |  | 1 |  | 19 | 14 | 1 |  | 25 | 12 | 11 | · | 2 |
| **utils/viewer** |  |  |  |  |  |  |  |  |  | 2 |  |  |  | 2 | 5 |  | 43 | · |

</details>

## Where the backend is called

Files that call the backend (a bare `fetch(` or a `utils/api.ts` shape), open a `WebSocket` or an `EventSource`: **128** of 956. HTTP calls go through `utils/api.ts` (status checked, failures logged); a bare `fetch(` is a call not moved onto it yet.

| Group | Files |
|---|---|
| utils (flat) | 29 |
| components (flat) | 21 |
| composables | 21 |
| components/plots | 14 |
| modules | 13 |
| stores | 13 |
| components/canvas | 5 |
| tasks | 4 |
| utils/viewer | 3 |
| lib (flat) | 2 |
| components (other) | 1 |
| components/viewerWindow | 1 |
| plots | 1 |
