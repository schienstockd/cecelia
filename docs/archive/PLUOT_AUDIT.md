> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. Current
> verdict is the Pluot row in [`docs/ai-assist/EXTERNAL_AUDITS.md`](../ai-assist/EXTERNAL_AUDITS.md) → *Registry*.

# Pluot audit (2026-12-18)

[Pluot](https://github.com/keller-mark/pluot) ([arXiv 2605.14118](https://arxiv.org/abs/2605.14118),
Keller and Gehlenborg, "Towards 'write once, run everywhere' visualization software"). A **Pull** audit
against one gap: the agent's plot grammar, SCRATCH_VIEWS S2 (#2968, `frontend/src/plots/scratchPlotSpec.json`,
cap 20,000 rows).

**Verdict: reject.** Pluot is fast and renders headless, but it would be a second look beside Plot, and
`SCRATCH_VIEWS_PLAN.md` → *Prior art → Plotting* already ruled that out. Its spec is a layer list (camera
matrix, unit modes, GPU layers), not a grammar. The agent's spec would lose Plot's transforms (`binX`,
`group`) and the box, density, contour and hexagon marks.

## Triage

- **Fit.** 2D only (3D points are a demo, with no SVG output). There is no time axis, and its units are
  `Data` or `Pixels`, with nothing for µm or anisotropic z. That matters less for a chart than for an
  image tool, since our charts are 2D too. It reads OME-Zarr and AnnData-as-zarr through zarrs, and h5ad
  through hdf5-as-virtual-zarr. Its OME-Zarr scale handling was not checked.
- **Licence.** Apache-2.0, so it could be a dependency.
- **Maturity.** v0.1.27 and "new and experimental". It has one author (1,431 of 1,457 commits; the rest
  are a bot and one outside commit), 364 Rust `#[test]`s and a test workflow, but nothing that compares
  its output against a reference renderer. Its API is wide and low-level.
- **Overlap.** Plot already gives us summaries and the agent spec as SVG. regl-scatterplot draws large
  scatters in the browser. The gating density base already sits as a raster `<image>` inside a vector
  SVG (`docs/PLOTS.md` L475), which is Pluot's "bitmap or vector from one layer" idea. Agents can already
  save a matplotlib PNG to SCRATCH for anything over the cap.

## Measured

The same synthetic scatter in every run: N normal points, 8 categories, a 600×600 frame, dots 1.5 px.
Pluot came from pypi (`pluot[bindings]`) in an isolated venv. It ran headless on the Intel iGPU through
Mesa Vulkan (the NVIDIA driver here is mismatched). It also ran on the CPU-only lavapipe adapter:
20k PNG 0.36 s, 1M PNG 1.02 s. Times are render plus encode, with no Python start-up.

| N | Pluot PNG | Pluot SVG (size) | matplotlib PNG | matplotlib SVG (size) | Plot SVG in Chromium (size) |
|---|---|---|---|---|---|
| 20k | 0.21 s | 0.18 s (2.0 MB) | 0.15 s | 0.49 s (2.8 MB) | 0.10–0.14 s (1.6 MB), 4 runs |
| 200k | 0.21 s | 1.06 s (20 MB) | 0.58 s | 4.6 s (28 MB) | not measured (over the cap; `buildScratchPlot` refuses) |
| 1M | 0.59 s | 5.0 s (101 MB) | 2.7 s | 22.6 s (141 MB) | not measured |

At the cap, Plot in the browser is as fast as Pluot, and its SVG is smaller. Pluot's SVG holds one
`<circle>` per point, about 100 bytes each, with no culling: points outside the view are written and
then clipped. So an SVG over the cap is unusable from either tool, and a large SVG needs the raster
base we already have. Pluot's real edge is a headless PNG of 200k–1M points, at 4–5× matplotlib's speed.
That is seconds saved in an agent's script, not something the GUI waits on.

Also seen: with no `x_lim` or `y_lim`, inline point arrays rendered in a 0–1 view rather than fitting
the data, so every run here passes the limits explicitly. This was not reproduced beyond that, and
nothing was filed.

## The questions

- **Pluot as the engine behind the agent's spec.** No. The spec's value is that it is Plot: the house
  look, theme, resize and export helpers, and the checks shared between TS and Python. Putting Pluot
  underneath means either rewriting Plot's marks and transforms as Pluot layers, or running two looks.
  Neither fits a single-author 0.1 library. Plotting over 20k rows straight from zarr or h5ad is a
  real Pluot strength, but the spec carries its data inline on purpose (durable and checkable), and
  over the cap the agent bins or sends a PNG.
- **Its "explore in the GUI, re-render from a script" path.** Our kept analysis already does this: the
  `*.plot.json` is the parameters, and `promote_scratch` reruns the module that writes it. What we lack
  is a headless render of a `*.plot.json`, since it draws only in an open browser panel (`get_plot_image`
  asks the panel). Pluot would not close that without the second look. The system Chromium the browser
  tests already use could, if that is ever needed.

**Better when:** an agent needs a static scatter of 200k–1M points with no browser. Pluot drew a 1M PNG
in 0.59 s against matplotlib's 2.7 s, on the same data.
