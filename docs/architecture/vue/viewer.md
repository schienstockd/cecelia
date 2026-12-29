# Vue — the viewer boundary

> **Generated** by `scripts/architecture/vue_extract.py` — do not edit; run `pixi run arch-diagrams`.


The viewer is `lib/webgpu`, `utils/viewer`, `components/viewerWindow`. Below: what it imports from the rest of the app
(the less, the more the viewer is a self-contained engine), and who imports it.

```mermaid
flowchart LR
  subgraph V["viewer"]
    components_viewerWindow["components/viewerWindow<br/><small>29 files</small>"]
    lib_webgpu["lib/webgpu<br/><small>15 files</small>"]
    utils_viewer["utils/viewer<br/><small>29 files</small>"]
  end
  utils_viewer -->|25| utils__flat_["utils (flat)"]
  components_viewerWindow -->|19| utils__flat_["utils (flat)"]
  lib_webgpu -->|14| utils__flat_["utils (flat)"]
  components_viewerWindow -->|13| components__flat_["components (flat)"]
  components_viewerWindow -->|7| composables["composables"]
  components_viewerWindow -->|3| lib__flat_["lib (flat)"]
  components_viewerWindow -->|3| plots["plots"]
  components_viewerWindow -->|3| stores["stores"]
  utils_viewer -->|2| plots["plots"]
  utils_viewer -->|2| stores["stores"]
  components_viewerWindow -->|1| components__other_["components (other)"]
  components_viewerWindow -->|1| components_plots["components/plots"]
  utils_viewer -->|1| lib__flat_["lib (flat)"]
  modules["modules"] -.->|49| V
  composables["composables"] -.->|35| V
  stores["stores"] -.->|9| V
  components__other_["components (other)"] -.->|4| V
  components_plots["components/plots"] -.->|3| V
  utils__flat_["utils (flat)"] -.->|3| V
  components__flat_["components (flat)"] -.->|2| V
  components_canvas["components/canvas"] -.->|2| V
  app_root["app root"] -.->|1| V
  plots["plots"] -.->|1| V
  tasks["tasks"] -.->|1| V
```

Solid: the viewer imports from outside (n files). Dotted: outside imports the viewer (n imports).

## Viewer → app stores

Each store the viewer reaches into — the coupling a self-contained viewer would replace with inputs.

| Viewer group | Stores imported |
|---|---|
| components/viewerWindow | `observer`, `settings`, `viewer` |
| lib/webgpu | — |
| utils/viewer | `log`, `viewer` |
