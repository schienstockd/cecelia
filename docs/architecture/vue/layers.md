# Vue — layers and who imports whom

> **Generated** by `scripts/architecture/vue_extract.py` — do not edit; run `pixi run arch-diagrams`.


Groups are the directories under `frontend/src/` (rule in the script header). `A → B (n)`: n import
statements from files in A to files in B. **A size map:** big directories import more, so the thick
arrows show where the code is. The strongest 30 arrows are drawn; the full matrix is below.

```mermaid
flowchart LR
  app_root["app root<br/><small>3 files · 0.5k lines</small>"]
  components__flat_["components (flat)<br/><small>141 files · 27.5k lines</small>"]
  components__other_["components (other)<br/><small>11 files · 2.5k lines</small>"]
  components_canvas["components/canvas<br/><small>30 files · 9.2k lines</small>"]
  components_lightPath["components/lightPath<br/><small>6 files · 0.3k lines</small>"]
  components_plots["components/plots<br/><small>39 files · 10.9k lines</small>"]
  components_viewerWindow["components/viewerWindow<br/><small>25 files · 3.1k lines</small>"]
  composables["composables<br/><small>78 files · 8.4k lines</small>"]
  directives["directives<br/><small>2 files · 0.1k lines</small>"]
  lib__flat_["lib (flat)<br/><small>40 files · 4.4k lines</small>"]
  lib_guides["lib/guides<br/><small>25 files · 4.6k lines</small>"]
  lib_webgpu["lib/webgpu<br/><small>15 files · 5.2k lines</small>"]
  modules["modules<br/><small>52 files · 19.9k lines</small>"]
  plots["plots<br/><small>57 files · 9.7k lines</small>"]
  stores["stores<br/><small>37 files · 8.5k lines</small>"]
  tasks["tasks<br/><small>21 files · 10.8k lines</small>"]
  utils__flat_["utils (flat)<br/><small>332 files · 40.5k lines</small>"]
  utils_viewer["utils/viewer<br/><small>26 files · 3.5k lines</small>"]
  components__flat_ -->|262| utils__flat_
  modules -->|177| utils__flat_
  components__flat_ -->|156| stores
  composables -->|141| utils__flat_
  modules -->|136| components__flat_
  modules -->|109| stores
  components_canvas -->|108| utils__flat_
  components_plots -->|103| plots
  stores -->|98| utils__flat_
  composables -->|90| stores
  components_plots -->|81| utils__flat_
  modules -->|81| composables
  components__flat_ -->|67| lib__flat_
  components__flat_ -->|66| composables
  tasks -->|61| utils__flat_
  components_plots -->|59| composables
  components_canvas -->|51| plots
  modules -->|50| plots
  components_canvas -->|49| components__flat_
  modules -->|46| components_canvas
  components_viewerWindow -->|39| components__flat_
  components_canvas -->|37| stores
  utils_viewer -->|37| utils__flat_
  app_root -->|31| modules
  components_plots -->|31| stores
  components__other_ -->|30| utils__flat_
  components_canvas -->|30| composables
  components_plots -->|28| components__flat_
  composables -->|27| utils_viewer
  lib_webgpu -->|27| utils__flat_
```

<details><summary>Full matrix (rows import columns)</summary>

| | app root | components (flat) | components (other) | components/canvas | components/lightPath | components/plots | components/viewerWindow | composables | directives | lib (flat) | lib/guides | lib/webgpu | modules | plots | stores | tasks | utils (flat) | utils/viewer |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| **app root** | · | 18 | 2 |  |  |  |  | 4 | 2 | 14 |  |  | 31 |  | 17 |  | 3 | 1 |
| **components (flat)** |  | · | 2 |  | 5 | 1 |  | 66 |  | 67 | 11 |  |  | 11 | 156 | 2 | 262 | 2 |
| **components (other)** |  | 20 | · |  |  | 1 |  | 13 |  | 7 |  |  |  |  | 22 |  | 30 | 4 |
| **components/canvas** |  | 49 | 2 | · |  | 21 |  | 30 |  | 4 |  |  | 2 | 51 | 37 |  | 108 | 2 |
| **components/lightPath** |  |  |  |  | · |  |  |  |  |  |  |  |  |  |  |  |  |  |
| **components/plots** |  | 28 |  | 2 |  | · |  | 59 |  | 5 |  |  |  | 103 | 31 |  | 81 | 3 |
| **components/viewerWindow** |  | 39 | 2 |  |  |  | · | 7 |  | 3 |  |  |  | 3 | 15 |  | 23 | 13 |
| **composables** |  |  |  |  |  |  |  | · |  | 4 |  |  |  | 14 | 90 |  | 141 | 27 |
| **directives** |  |  |  |  |  |  |  |  | · |  |  |  |  |  |  |  | 3 |  |
| **lib (flat)** |  |  |  |  |  |  |  |  |  | · |  |  |  |  | 5 |  | 11 |  |
| **lib/guides** |  |  |  | 1 |  |  |  |  |  | 4 | · |  | 1 |  |  |  | 4 |  |
| **lib/webgpu** |  |  |  |  |  |  |  |  |  |  |  | · |  |  |  |  | 27 |  |
| **modules** |  | 136 | 1 | 46 |  | 11 | 23 | 81 |  | 18 |  | 3 | · | 50 | 109 | 20 | 177 | 19 |
| **plots** |  |  |  |  |  |  |  |  |  | 1 |  |  |  | · |  |  | 23 | 1 |
| **stores** | 1 |  |  |  |  |  |  | 4 |  | 12 | 4 |  |  | 2 | · | 1 | 98 | 9 |
| **tasks** |  | 21 | 1 |  |  |  |  | 7 |  | 9 |  |  |  |  | 20 | · | 61 | 1 |
| **utils (flat)** |  |  |  |  |  |  |  | 1 |  | 19 | 14 | 1 |  | 23 | 11 | 11 | · | 2 |
| **utils/viewer** |  |  |  |  |  |  |  |  |  | 1 |  |  |  | 1 | 5 |  | 37 | · |

</details>

## Where the backend is called

Files that call the backend (a bare `fetch(` or a `utils/api.ts` shape), open a `WebSocket` or an `EventSource`: **122** of 940. HTTP calls go through `utils/api.ts` (status checked, failures logged); a bare `fetch(` is a call not moved onto it yet.

| Group | Files |
|---|---|
| utils (flat) | 29 |
| components (flat) | 21 |
| composables | 16 |
| components/plots | 14 |
| modules | 13 |
| stores | 13 |
| components/canvas | 5 |
| tasks | 4 |
| utils/viewer | 3 |
| components (other) | 1 |
| components/viewerWindow | 1 |
| lib (flat) | 1 |
| plots | 1 |
