# Third-party acknowledgements

Cecelia Feijoa is licensed under **GPL-3.0-or-later** (see [`LICENSE`](LICENSE)). This file
acknowledges the third-party software it derives from, bundles, or depends on, together with the
license each is distributed under. It is informational; each component remains governed by its own
license.

## Derived from / ported

| Component | License | Relationship |
|-----------|---------|--------------|
| **cecelia** (`schienstockd/cecelia`, R) — Schienstock & Mueller, *Nature Communications* (2025) | GPL-3.0-or-later | Cecelia Feijoa is a port of this R package; the GPL-3-or-later license is inherited from it. |
| **celltrackR** (`ingewortel/celltrackR`, R) — Wortel et al., *ImmunoInformatics* 1–2:100003 (2021), [DOI 10.1016/j.immuno.2021.100003](https://doi.org/10.1016/j.immuno.2021.100003) | method (no code reused) | The track measures, the per-step speed and turning angle, MSD, autocorrelation, drift test, plane angle and cell-pair checks (`app/src/tracking/motility/`) follow the definitions of this paper and celltrackR's behaviour. They are a clean-room implementation written from the specification in `docs/TRACKING.md` → *Track measure definitions*, which replaced an earlier Julia port (celltrackR is GPL-2 only). Validated against celltrackR 1.2.2 golden values. Cited inline. |
| **radiatR** (`JohnKirwan/radiatR`, R) — J. D. Kirwan, CRAN 0.1.3 | GPL (>= 3) (compatible with cecelia's GPL-3-or-later) | The heading model comparison in `app/src/tracking/track_headings.jl` (uniform / unimodal / axial von Mises likelihoods and the AICc table, from `R/model_selection.R` `circ_model_select`) is ported, restricted to its three closed-form models; Fitak & Johnsen (2017), [DOI 10.1242/jeb.167056](https://doi.org/10.1242/jeb.167056). Cited inline, with golden values. Source: [github.com/JohnKirwan/radiatR](https://github.com/JohnKirwan/radiatR). |
| **CytoMAP** (`DrStoltzfus/CytoMAP`, MATLAB) — Stoltzfus et al., *Cell Reports* 31(3):107523 (2020), [DOI 10.1016/j.celrep.2020.107523](https://doi.org/10.1016/j.celrep.2020.107523) | MIT | The spatial region-clustering / neighbourhood-composition readouts in `app/src/tasks/spatialAnalysis/` and `app/src/tasks/clustRegions/` are informed by CytoMAP's analytical outputs (raster-window composition, region SOM, density co-localization, region adjacency). Functions derived from a CytoMAP method are cited inline. Statistical tests use squidpy rather than porting CytoMAP's MATLAB code. |
| **CODEX i-niches** — Goltsev et al., *Cell* 174(4):968-981 (2018), [DOI 10.1016/j.cell.2018.07.010](https://doi.org/10.1016/j.cell.2018.07.010) | method (no code reused) | The pairwise cell-type contact **log-odds ratio** statistic (`spatial_utils.pairwise_contact_logodds`, `spatialAnalysis.neighbourStats`) is a from-scratch implementation of the CODEX observed-vs-expected Delaunay-contact metric; the neighbourhood-composition "i-niche" concept behind region clustering is theirs. Cited inline. |
| **ILEE_CSK** — Li et al., *Plant Cell* 35(2):371-397 (2023), [DOI 10.1093/plcell/koac290](https://doi.org/10.1093/plcell/koac290) | method (no code vendored) | The anisotropy path in `app/src/tasks/segment/branching_run.py` (`_anisotropy_2d/3d`) — local structure tensor at scale σ, mean-pooled over `box × box` windows, eigendecomposed per box → the same 5-array output ILEE_CSK produced for cytoskeleton anisotropy — is a from-scratch reimplementation against `skimage.feature.structure_tensor`. The upstream `ILEE_CSK` Python package is unmaintained (last commit 2024-04-22, `imp` unimportable on py3.12); no code from it is bundled. Cited inline. |
| **sitkibex** (`niaid/sitk-ibex`, v0.2.1) — Lowekamp / NIAID, [Zenodo 4632320](https://zenodo.org/record/4632320) | Apache-2.0 | The staining-cycle registration engine used by `editImages.register` (SimpleITK ITKv4 multi-modal affine + `resample`). Vendored under [`python/sitkibex/`](python/sitkibex/) rather than a PyPI dep (not on conda-forge). Only the `registration`/`resample`/utilities modules are kept; the upstream CLI + OME-XML reader (`cli.py`, `__main__.py`, `io.py`, `xml_info.py`) are dropped because we read OME-XML through `cecelia.utils.ome_xml_utils`. Source: [github.com/niaid/sitk-ibex](https://github.com/niaid/sitk-ibex). |
| **Galene** (`flimfit/Galene`, `flimfit/frame-aligner`) — Warren et al., *eLife* 7:e35800 (2018), [DOI 10.7554/eLife.35800](https://doi.org/10.7554/eLife.35800) | GPL-3.0-or-later (compatible with cecelia's GPL-3-or-later) | The per-frame post-warp correlation metric in [`app/src/tasks/cleanupImages/flow_register_run.py`](app/src/tasks/cleanupImages/flow_register_run.py) — pearson correlation between warped and reference over the covered region, banked per-frame + averaged as the cohort metric `meanFrameCorrelation` — is derived from Galene's `FrameWarpAligner::addFrame` (`FrameWarpAligner.cpp:241-243`). Galene also uses it as a frame gate (`:277-278`); cecelia ships the metric only after measuring on the anchor movie (c91ICQ) that flow was uniformly helping and no frame needed gating. Cited inline against the paper DOI + reference-implementation file:line pointer. Rationale + phased plan: [`docs/todo/FLOW_REGISTER_ROBUSTNESS_PLAN.md`](docs/todo/FLOW_REGISTER_ROBUSTNESS_PLAN.md). |
| **Bio-Formats** (`ome/bioformats`) — Linkert et al., *J Cell Biol* 189(5):777-782 (2010), [DOI 10.1083/jcb.201004104](https://doi.org/10.1083/jcb.201004104) | GPL-2.0-or-later (compatible with cecelia's GPL-3-or-later) | Two acquisition-settings readers take field meanings from its format readers, cited inline: `python/cecelia/utils/lif_meta.py` (the `DimensionDescription DimID` codes, `LIFReader.translateImageNodes`) and `python/cecelia/utils/qptiff_meta.py` (`ExposureTime` unit and the `Biomarker`/`Name` split, `VectraReader`). Bio-Formats is also the pixel path of every import, through bioformats2raw (below). Source: [github.com/ome/bioformats](https://github.com/ome/bioformats). |
| **libCZI** (`ZEISS/libczi`) | LGPL-3.0-or-later | `python/cecelia/utils/czi_meta.py` takes the CZI file-header layout (`MetadataPosition` offset in `FileHeaderSegmentData`) from `Src/libCZI/CziStructs.h`, cited inline and checked on public files. No code copied. Source: [github.com/ZEISS/libczi](https://github.com/ZEISS/libczi). |
| **SUPPORT** (`NICALab/SUPPORT`) — Eom et al., *Nature Methods* 20:1581-1588 (2023), [DOI 10.1038/s41592-023-02005-8](https://doi.org/10.1038/s41592-023-02005-8) | GPL-3.0 (compatible with cecelia's GPL-3-or-later) | The self-supervised temporal blind-spot denoiser used by `cleanupImages.denoise` and trained by `opticalFlow.trainSupportDenoise`. **Lives in the sibling [coastal](https://github.com/schienstockd/coastal) project** (see `coastal/support/`, migrated 2026-09-05 from cecelia's `python/cecelia/vendor/support/` to match the CPnet pattern — algorithms in coastal, cecelia is the orchestration layer). Cecelia's runners import `coastal.support.train_support` (trainer) and `coastal.support.denoise_stack` (inference); the coastal `THIRD_PARTY.md` carries the vendored-subset detail, commit pin and upstream `#25` rationale. Verbatim third-party algorithm — cited inline in the runners. Source: [github.com/NICALab/SUPPORT](https://github.com/NICALab/SUPPORT). |

## Design patterns adopted

Ideas — not code — borrowed from another tool. Cecelia's implementations are from scratch and no
upstream licence attaches; the acknowledgement is academic. Each adoption is also cited at the top of
the module that lands the pattern (`# Design pattern adapted from <tool> (<citation>). See
THIRD_PARTY.md → Design patterns adopted.`), same as the inline-cite convention for methods.

| Component | License (source) | Relationship |
|-----------|------------------|--------------|
| **spaCR** (`EinarOlafsson/spacr`) — Olafsson et al. | BSD-3-Clause with additional noncommercial terms (custom; none attach — no code lifted) | The one-command fresh-clone environment audit exposed as `pixi run doctor` (`scripts/doctor.jl`) — a dispatcher over cecelia's existing checks (`scripts/check_claude_env.sh`, `scripts/bundle_check.sh`, `pixi.toml` sanity, `npm ci` on the worktree, optional pixi envs, `set_projects_dir` isolation) that prints one ordered green/amber/red report with a fix hint per row — is modelled on spaCR's `spacr doctor` ([spacr/doctor.py](https://github.com/EinarOlafsson/spacr/blob/main/spacr/doctor.py)). No code lifted. Source: [github.com/EinarOlafsson/spacr](https://github.com/EinarOlafsson/spacr). |

## Bundled / dependencies

### Python analysis env (Pixi — see `pixi.toml`)

| Package | License |
|---------|---------|
| napari | BSD-3-Clause |
| Cellpose | BSD-3-Clause |
| DINOv3 (`dinov3`, optional) | DINOv3 License (Meta) |
| btrack | MIT |
| scanpy | BSD-3-Clause |
| anndata | BSD-3-Clause |
| leidenalg | GPL-3.0-or-later |
| squidpy | BSD-3-Clause |
| scikit-image | BSD-3-Clause |
| skan | BSD-3-Clause |
| NumPy / SciPy | BSD-3-Clause |
| pandas | BSD-3-Clause |
| zarr | MIT |
| dask | BSD-3-Clause |
| trimesh | MIT |
| ome-types | BSD-2-Clause |
| PyTorch / torchvision | BSD-3-Clause |
| PyQt5 | GPL-3.0 (Qt bindings) |
| websockets | BSD-3-Clause |
| SimpleITK | Apache-2.0 |

> **DINOv3** is not shipped with cecelia. It is downloaded from Meta's repository only when a user
> installs the Cellpose-DINO models, under the
> [DINOv3 License](https://github.com/facebookresearch/dinov3/blob/main/LICENSE.md). Publications that
> use those models must acknowledge the use of DINO Materials.

> **Cellpose image restoration (denoise) — method lineage.** cecelia no longer runs a Cellpose
> denoiser: `cleanupImages.cellposeCorrect` was retired with the move to **cellpose 4**, which has no
> `DenoiseModel` (see docs/todo/CELLPOSE_V4_PLAN.md). `cleanupImages.smooth` uses coastal's
> model-free restorers instead. The lineage is kept here because the sibling **coastal** project
> still carries a reimplementation of that inference path, and because the restoration work it
> builds on is worth attributing:
> **CARE / CSBDeep** — Weigert et al., *Nature Methods* 2018,
> [DOI 10.1038/s41592-018-0216-7](https://doi.org/10.1038/s41592-018-0216-7); **Noise2Void** —
> Krull et al., CVPR 2019; **Noise2Self** — Batson & Royer, ICML 2019. The sibling **coastal**
> project reimplements this denoise inference path (CPnet) from scratch; see its `THIRD_PARTY.md`
> for the architecture-reimplementation attribution.

### Image import

| Package | License | Use |
|---------|---------|-----|
| bioformats2raw (Glencoe Software) | GPL-2.0 | Converts every vendor file to OME-Zarr; run as a separate program (`bioformats2raw_bin()`), installed by `install.sh` / `install.ps1` |
| Bio-Formats (OME) | GPL-2.0-or-later | The readers inside bioformats2raw |
| OpenJDK | GPL-2.0 with Classpath Exception | Runs bioformats2raw (`pixi.toml`) |
| readlif | GPL-3.0 | Lists the series of a Leica `.lif` before conversion; `lif_meta` reads its XML through it |
| tifffile (Christoph Gohlke) | BSD-3-Clause | TIFF pages and their descriptions (`ome_xml_utils`, which `qptiff_meta` reads through; label import) |
| h5py | BSD-3-Clause | Imaris `.ims` timing and relinking (`ims_meta`, `ims_relink`) |

### Julia package (`app/Project.toml`)

| Package | License |
|---------|---------|
| DataFrames.jl | MIT |
| Distributions.jl | MIT |
| HiddenMarkovModels.jl | MIT |
| HDF5.jl | MIT |
| HTTP.jl | MIT |
| JSON3.jl | MIT |
| StructTypes.jl | MIT |
| StatsAPI.jl | MIT |
| DensityInterface.jl | MIT |

### Frontend (`frontend/package.json`)

| Package | License |
|---------|---------|
| Vue 3 / vue-router / Pinia | MIT |
| Lucide icons (vendored subset in `frontend/src/icons.css`, via `lucide-static`) | ISC |
| Observable Plot (`@observablehq/plot`) | ISC |
| regl-scatterplot | MIT |
| Vue Flow (`@vue-flow/*`) | MIT |
| vega-embed | BSD-3-Clause |

---

License names are best-effort summaries of each project's published license at the time of writing;
the authoritative text ships with each package. If you spot an inaccuracy, please open an issue.
