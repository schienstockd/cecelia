# Vue — layers and who imports whom

> **Generated** by `scripts/architecture/vue_extract.py` — do not edit; run `pixi run arch-diagrams`.


Groups are the directories under `frontend/src/` (rule in the script header). `A → B (n)`: n import
statements from files in A to files in B. **A size map:** big directories import more, so the thick
arrows show where the code is. The strongest 30 arrows are drawn; the full matrix is below.

```mermaid
flowchart LR
  app_root["app root<br/><small>3 files · 0.5k lines</small>"]
  components__flat_["components (flat)<br/><small>136 files · 26.6k lines</small>"]
  components__other_["components (other)<br/><small>10 files · 2.4k lines</small>"]
  components_canvas["components/canvas<br/><small>24 files · 8.0k lines</small>"]
  components_lightPath["components/lightPath<br/><small>6 files · 0.3k lines</small>"]
  components_plots["components/plots<br/><small>33 files · 10.2k lines</small>"]
  components_viewerWindow["components/viewerWindow<br/><small>14 files · 2.0k lines</small>"]
  composables["composables<br/><small>62 files · 4.7k lines</small>"]
  directives["directives<br/><small>2 files · 0.1k lines</small>"]
  lib__flat_["lib (flat)<br/><small>40 files · 4.3k lines</small>"]
  lib_guides["lib/guides<br/><small>23 files · 4.4k lines</small>"]
  lib_webgpu["lib/webgpu<br/><small>15 files · 5.1k lines</small>"]
  modules["modules<br/><small>50 files · 21.6k lines</small>"]
  plots["plots<br/><small>51 files · 9.0k lines</small>"]
  stores["stores<br/><small>36 files · 7.9k lines</small>"]
  tasks["tasks<br/><small>20 files · 10.2k lines</small>"]
  utils__flat_["utils (flat)<br/><small>302 files · 36.6k lines</small>"]
  utils_viewer["utils/viewer<br/><small>24 files · 2.9k lines</small>"]
  components__flat_ -->|226| utils__flat_
  modules -->|172| utils__flat_
  components__flat_ -->|138| stores
  modules -->|128| components__flat_
  modules -->|105| stores
  components_plots -->|98| plots
  stores -->|84| utils__flat_
  composables -->|79| utils__flat_
  components_canvas -->|70| utils__flat_
  modules -->|70| composables
  components__flat_ -->|66| lib__flat_
  components__flat_ -->|61| composables
  composables -->|61| stores
  components_plots -->|58| utils__flat_
  tasks -->|57| utils__flat_
  components_canvas -->|52| plots
  components_plots -->|51| composables
  modules -->|48| plots
  modules -->|40| components_canvas
  components_canvas -->|37| components__flat_
  components_canvas -->|32| stores
  utils_viewer -->|31| utils__flat_
  app_root -->|30| modules
  components_viewerWindow -->|29| components__flat_
  components__other_ -->|27| utils__flat_
  lib_webgpu -->|27| utils__flat_
  components_canvas -->|26| composables
  modules -->|24| utils_viewer
  components__other_ -->|23| stores
  components_plots -->|23| stores
```

<details><summary>Full matrix (rows import columns)</summary>

| | app root | components (flat) | components (other) | components/canvas | components/lightPath | components/plots | components/viewerWindow | composables | directives | lib (flat) | lib/guides | lib/webgpu | modules | plots | stores | tasks | utils (flat) | utils/viewer |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| **app root** | · | 17 | 2 |  |  |  |  | 4 | 2 | 13 |  |  | 30 |  | 16 |  | 2 | 1 |
| **components (flat)** |  | · | 2 |  | 5 |  |  | 61 |  | 66 | 11 |  |  | 11 | 138 | 2 | 226 | 2 |
| **components (other)** |  | 17 | · |  |  |  |  | 12 |  | 8 |  |  |  |  | 23 |  | 27 | 4 |
| **components/canvas** |  | 37 | 1 | · |  | 16 |  | 26 |  | 3 |  |  | 2 | 52 | 32 |  | 70 | 1 |
| **components/lightPath** |  |  |  |  | · |  |  |  |  |  |  |  |  |  |  |  |  |  |
| **components/plots** |  | 22 |  | 1 |  | · |  | 51 |  | 4 |  |  |  | 98 | 23 |  | 58 | 3 |
| **components/viewerWindow** |  | 29 | 2 |  |  |  | · | 6 |  | 2 |  |  |  | 3 | 11 |  | 18 | 7 |
| **composables** |  |  |  |  |  |  |  | · |  | 3 |  |  |  | 7 | 61 |  | 79 | 8 |
| **directives** |  |  |  |  |  |  |  |  | · |  |  |  |  |  |  |  | 3 |  |
| **lib (flat)** |  |  |  |  |  |  |  |  |  | · |  |  |  |  | 5 |  | 8 |  |
| **lib/guides** |  |  |  | 1 |  |  |  |  |  | 4 | · |  | 1 |  |  |  | 4 |  |
| **lib/webgpu** |  |  |  |  |  |  |  |  |  |  |  | · |  |  |  |  | 27 |  |
| **modules** |  | 128 | 1 | 40 |  | 11 | 14 | 70 |  | 16 |  | 3 | · | 48 | 105 | 20 | 172 | 24 |
| **plots** |  |  |  |  |  |  |  |  |  | 1 |  |  |  | · |  |  | 19 | 1 |
| **stores** | 1 |  |  |  |  |  |  | 4 |  | 11 | 4 |  |  | 2 | · |  | 84 | 5 |
| **tasks** |  | 21 | 1 |  |  |  |  | 7 |  | 7 |  |  |  |  | 20 | · | 57 | 1 |
| **utils (flat)** |  |  |  |  |  |  |  | 1 |  | 18 | 13 | 1 |  | 18 | 14 | 9 | · | 1 |
| **utils/viewer** |  |  |  |  |  |  |  |  |  | 1 |  |  |  | 1 | 5 |  | 31 | · |

</details>

## Where the backend is called

Files that call the backend (a bare `fetch(` or a `utils/api.ts` shape), open a `WebSocket` or an `EventSource`: **109** of 851. HTTP calls go through `utils/api.ts` (status checked, failures logged); a bare `fetch(` is a call not moved onto it yet.

| Group | Files |
|---|---|
| utils (flat) | 25 |
| components (flat) | 20 |
| modules | 15 |
| stores | 12 |
| components/plots | 11 |
| composables | 11 |
| components/canvas | 4 |
| tasks | 4 |
| utils/viewer | 3 |
| components (other) | 1 |
| components/viewerWindow | 1 |
| lib (flat) | 1 |
| plots | 1 |
