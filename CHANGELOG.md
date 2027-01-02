# Changelog

All notable changes to Cecelia Feijoa are documented here.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project aims to follow [Semantic Versioning](https://semver.org/spec/v2.0.0.html).
While the project is pre-1.0, minor versions may contain breaking changes.

Cecelia Feijoa is a ground-up reimplementation of the original R/Shiny
[Cecelia](https://github.com/schienstockd/cecelia-legacy) in a Julia + Python + Vue
stack. Per-tag notes are also on the
[GitHub releases](https://github.com/schienstockd/cecelia/releases) page.

## [Unreleased]

### Read this first

These change results when old work is re-run or re-opened:

- **HMM states** no longer depend on the order measures are picked in: the best of several fits is kept. States and their numbers can change, even with 2: re-run HMM.
- **Motif discovery** groups motifs by speed, turning angle and HMM state alike. Turning angle alone decided the classes. Re-run it.
- **Import external tracks** (plugin): the Imaris template skips the 3 lines above the header by itself. If your file has none, set Skip rows to None.
- **Split into tissues** finds a dim section beside a saturated speck and a tiny faint one, and ignores a steady ramp in the light. Re-run affected slides.
- **Distance to region edge** rarely counts the image border as an edge between sparse cells, and leaves out thin layers of other cells there. Distances were too short: re-run.
- **Cluster cells / tracks on few-valued measures** (contact flags, HMM states) keeps identical cells or tracks in one cluster. Close values can still split: lower the resolution. Re-run these.
- **Tracking movies of 3, 103, 203, … frames** links the last frame too. Its cells had no track, and 3-frame movies got none at all. Re-run tracking on those.
- **Tracking keeps to Allowed gap**: a longer gap splits the track; up to 5 missed frames got through before. Re-run tracking; raise it if tracks split too much.
- **Tracking 2D movies** keeps a moving cell's track over missed frames, up to Allowed gap. It split at the first one, giving more, shorter tracks. Re-run tracking on 2D movies.
- **Tracks no longer jump while a cell is missed**: a step over the search radius splits the track, unless the cell moved steadily. Some fast cells split too. Re-run tracking.
- **Proximity profile band labels** keep every decimal (2.25 µm read "2.2"); bands under 0.1 µm wide could share a label and be merged. Re-run profiles with such edges.
- **Neighbour graph** links cells in frames with few cells. They got none (for kNN, k cells or fewer). Re-run it on sparse movies, then the steps reading it.
- **Cluster regions** gives cells without neighbours no region. They were put with the evenly mixed neighbourhoods. Re-run it.
- **Distance to region edge** no longer counts the empty border of a drift-corrected movie as an edge, and fills tears that run through a whole stack. Re-run it on those.
- **One region edge name on two segmentations** keeps two outlines. Proximity profile divided one's cells by the other's areas. Re-run both edges, then the profile.
- **Proximity profile density over the image** leaves out the empty border of a drift-corrected movie. The outer bands read too low. Re-run the edge, then the profile.
- **Proximity profile enrichment** no longer reads above 0 where a rare population is absent, nor shifts when another population is empty. Values change slightly: re-run profiles you compare.
- **Contacts within one population** measure the nearest other cell. Each cell touched itself, so all read as in contact. Re-run both contact steps.
- **Contacts to a population that is now empty** are emptied when you re-run. The old ones stayed.
- **Track measures, Motion dimensions on auto** keeps cells that move at random in Z in 3D; their speeds read about a fifth too low. Re-run Track measures (#3340).
- **Approach index**: too large where a Z-stack's tracks were measured in 2D; re-run Track measures. After a pixel size change it is left out until you re-run contacts.
- **AF correction, bleedthrough** is looked for in the whole stack; it could miss leaks in the last planes of large ones, and counted the border drift correction adds. Re-run those.
- **Drift correction, Multi-lag** follows a sample that reverses every 2–3 frames; it left most of that motion in, as smoothing still does. Re-run those with smoothing at 0.
- **AF correction, AF reference**: the empty border of a drift-corrected movie no longer shifts its threshold. It could erase nearly all signal, or leave autofluorescence in. Re-run those.
- **AF correction on floating-point images** subtracts the background of images in 0–1, and no longer cuts values off at 255. Re-run those.
- **Intensities measured on smoothed images** compare between images: each image's brightness factor is divided out. Re-run Smoothing, later steps and Measure on the whole set; redraw gates on intensity.
- **Smoothing with *Gated*** no longer counts the empty border of a drift-corrected movie as noise-free, so movies that drifted are smoothed as much as those that didn't. Re-run those.
- **Smoothing with *Farneback*, and Flow-based registration,** now follow motion in dim images, and in images with values in 0–1. Both left them almost unmoved before. Re-run those.
- **Flow-based registration, Within-stack alignment, Bin, Resample Z, Bit depth, projections and staining-cycle registration** round to whole counts instead of cutting the fraction off. Too-large sums clip. Re-run dim images.
- **Cluster tracks when the first image has no tracks** left out speed, straightness and other whole-track measures. A picked measure no image has now stops the run. Re-run such sets.
- **Results on "mostly X" populations** go out of date when a gate or threshold behind them changes. Existing ones show so once; re-run them.
- **t-tests and ANOVA on values with no spread** give p = 1 for equal groups, otherwise no p. They failed or gave p = 0.
- **Track plots over images where some lack the population** now skip those images. They stopped with an error.

### Added

- **Undo on the Analysis board**: take back a layout change, or a plot you added, removed or moved, with the buttons or Ctrl+Z.
- **Clear a selection made on a plot**, with the button or Esc, on every page with summary plots and the Analysis board. Shift-click adds or removes a dot.
- **Add the next chain step from a dot**: drag it to empty space and pick a step, connected and filled in. Steps that use the output come first.
- **Find leads** (the light bulb beside Checks): Claude looks through a set for differences you have not asked about. Claim or drop each one.
- **Touching cells on the track timeline**: tracks broken where two cells merged are flagged, with a suggested join.
- **Compare Cellpose models before a run**: tick models under Compare in preview to see their outlines side by side in the viewer, same region and settings.
- **Cellpose-DINO models**: pick one in the Cellpose form and install it from there. The small one needs about a quarter of the GPU memory.
- **Tracking again asks first** when it would replace track edits you made by hand, and says how many.
- **Mark results as checked**: on Cleanup and Segment, Status names what you have not checked; click to tick it. The sidebar ticks a page that is all checked.
- **Fine**: select a flagged track on the track timeline to see why it is flagged, and take a flag off the list. Take it back under *Flagging*.
- **Correct a segmentation in the viewer**: Edit → draw, paint, split, merge or delete cells. *Update measures* keeps tracks and clusters.
- **Correct tracks in the viewer**: Edit → Tracks, then link, break or start a track, or add a missed cell to one. *Update measures* writes the edits.
- **Step through track flags in the viewer**: Previous / Next in Edit → Tracks opens each with the right tool. *Update measures* says how many it would lose.
- **One cell tracked twice** is flagged: two tracks that stay within a cell width of each other, usually a cell in pieces. *Remove track* takes the extra one away.
- **Plots per mouse warn about images that lack a population**, as its mean then covers other images. *Shared images only* leaves them out; Find leads uses it.
- **Bout duration** (Behaviour, Analysis board): how long contacts or HMM states last, counting those the movie cut off. Cluster tracks takes them under *Bouts*.
- **Contacts per partner**, where the target cells are tracked: *each partner* on Bout duration, and *Partners* in Cluster tracks. Run contacts again first.
- **Around a contact** (Behaviour, Analysis board): speed, turning, straightness, shape or intensity before, during and after a contact, against cells without one.
- **Drift correction warns** when Trajectory smoothing left fast motion, such as breathing, in the movie.

### Changed

- **Clustering and Motif discovery start about 10 seconds sooner** from the second run on. Results are unchanged.
- **A stale result no longer counts as done**: re-run a step and pages made from its old result turn amber in the sidebar, and "next" points back to them.
- **Methods reports cite the right Cellpose paper**: each run cites the paper for the model it used. Export again to update an older report.
- **Methods text for Track measures** defines each measure and says 2D or 3D.
- **Methods report, Cluster cells**: the sentence now states the pooling, scaling, transform, neighbour graph, UMAP and left-out cells; results are unchanged.
- **Methods report, Cluster tracks and Cluster regions**: the text states what was clustered; regions on a cell graph cite CODEX. Results are unchanged.
- **Methods report, HMM**: the sentences now state the model, how it is fitted, the smoothing, cells without a state and how transitions are recorded; results are unchanged.

### Removed

- **Editing on the track timeline**: its *Correct* opens the viewer instead. The timeline still shows tracks and flags. Edits queued there but not applied are lost.
- **Correcting labels in the correction cockpit**: use Edit in the viewer. A saved chain with *Correct labels* stops with that message; old runs still show.

### Fixed

- **Claude's run and scratch tools start in an installed release.** They only started in a development checkout.
- **`pixi run chat` works in an installed release.** Its file was missing from the download.
- **The Methods report and leads** can name cell and track measures in an installed release. A file they read was missing from the download.
- **Movie title cards show a colour bar** when the movie is coloured by a measure such as speed. They didn't say what the colours meant (#3145).
- **Saved channel colours come back when you open an image**, those from older (napari) projects and those you picked. With Distinct colours on, the viewer showed its own (#3307).
- **Population positions exported from a dark theme** has dark axis names and grey cells. They were nearly invisible on white (#2988).
- **Every plot of cluster populations flags clusters picked before a re-run**, exported images and legends too: the values may be of other cells. Pick them again.
- **Cluster names and colours** are dropped after a re-run until you pick the clusters again, on plots, in the viewer and in movies. They could name another group (#3550).
- **Viewer colours** follow a cluster population you recolour or pick again while cells are coloured by its clustering (#3601).
- **Lens figures** say when their similarity scores are out of date, on Movies & figures, on the Analysis board and to Claude (#3316, #3578).
- **Methods report flags clusters picked before a re-run**: the cluster numbers may now be other groups. Pick them again, then export again (#3027).
- **Population lists in task forms and Batch movies** follow populations added, renamed or deleted elsewhere while they are open.
- **A plugin beside its fork** no longer runs the other's Julia code: tasks whose struct, helper or constant another module defines differently are refused. Rename it in one.
- **Import from Immunemap** warns when timestamps are irregular throughout; speeds took the file's nominal step silently. To flag imported ones, add the video to a new set.
- **Methods reports name channels properly**: a filter on clipped voxels or intensity names its channel, not the channel's number. A channel used as a measure keeps its capitals. Export again.
- **Save as figure keeps the view's turn**: a view turned by 90°, 180° or 270° was saved straight. Save such figures again.
- **Branch plots across images** match channels by name. Images with different channel orders had different markers under one name. A missing channel now gives an error.
- **Track measures with Force recompute off** recompute when Motion dimensions, Window, pixel size, frame interval or contact distances changed. They kept the old values.
- **Dragging the Analysis board's column or row slider** down and back no longer loses plots.
- **Chains page** says when a run or the chain list is loading or failed. After *Run chain*, Live shows the new run starting, not the previous one.
- **A step dragged into a chain** lands under the pointer, not to the left of it.
- **Splitting a cell after a multi-pass segmentation** keeps its `pass`: the new part no longer drops out of populations filtered on it. Cells split before this stay as they are.
- **Correcting tracks removes motifs found on the old ones**, as it does HMM states. Motif plots mixed old and new tracks; run Motif discovery again after a correction.
- **Correcting tracks that divide**: with Track branching on, daughters now follow the cell that divided when you join, split or remove it. They kept naming the old track.
- **Correction forms no longer bring back edits already applied**: the form now opens empty of edits, and empties once you run it.
- **Chain: the step after Branching** gets the segmentation Branching read, not the branch network's name. Check that step in chains you already saved.
- **Denoising with a per-channel model** that lacks a picked channel says which channels it covers, instead of failing with an internal error. The Methods report now describes the step.
- **Tracking's Methods sentence states the gaps tracks really keep**: btrack bridges up to 5 missed frames, whatever Allowed gap says. Runs from this release on keep to Allowed gap.
- **Cluster cells, tracks and regions, and Motif discovery, say that one large group can split into several**, which is likely when it holds most of the data. Results are unchanged.
- **Methods text for Neighbour graph** says links stay within a frame, and for runs before this version, which small frames got none. Check any Methods section written from it.
- **Methods text and tips for Bayesian tracking** say what decides a link, a join and a division.
- **Tracking with *Prob. to assign track* at 1**, the highest value the form offers, runs. It crashed and wrote no tracks (#3437).
- **Track plots with *pool to groups*** keep every track of a population picked in two segmentations. Tracks sharing an id were dropped, their headings overlaid (#3359).
- **Methods text for Cell contacts (points) and Proximity profile** states two limits of older runs: a cell in both populations touches itself, and rare cells can look enriched.
- **Methods text for Distance to region edge** says when the image border counted as an edge in older runs: sparse cells and drift padding. Check text written from it (#3432).
- **Methods describes tracking of a whole segmentation**: with no population picked, the report only said the step was run.
- **Chain from history leaves hand corrections out**: they named one image's cells and tracks, and were copied into the chain for every image.
- **Methods report counts only the corrections still in your data**: edits a later segmentation or tracking replaced were counted too. Export again (#3204).
- **Methods report no longer describes old runs with today's method**: what has changed since is left out, or only the run's settings are listed. Export again (#3224).
- **Track UMAP coloured by a per-track average** was empty. The cluster heatmap shows 0, not a gap, for a state an image lacks.
- **Cluster tracks on motifs** counts an image without any motif as 0. Its tracks were left out; run it again if you had such images.
- **Methods parameter table** no longer lists untouched settings of a repeatable group (Cellpose models, AF correction channels) as changed. Export again to update an older report (#2980).
- **Redrawing a gate marks Cluster tracks results out of date** when they used that population's share. Applies to runs made from now on.
- **Shape measures with few values** (Euler number) plot as amounts also when the first image or segmentation was measured without them.
- **Motif discovery** finds the HMM state when the first image has none.
- **Find leads and the Methods report** take the "mostly" threshold into account: one that differs between images is an open question, and a changed one is stated.
- **Claim checks on a crop, copy, bin, projection or registration** list the cleanup done on the image it was made from. They said none was done (#3355).
- **Gate checks across a set** no longer warn about the populations *Detect aggregates* makes. The next check clears old warnings (#3357).
- **Windows: reading a project file while it is being saved** is tried again. A chain run could show as "not found", or an image as having no past runs.

## [0.2.15] — 2026-12-23

### Read this first

These change results when old work is re-run or re-opened:

- **Turning angles** skip turns across a missing frame (~1 in 9; no HMM state there). Uncomputable **straightness** and **asphericity** are NaN, not 1. Re-run track measures, then HMM states (#3199).
- **Cluster cells / tracks** leave out cells or tracks with an uncomputable (NaN) measure instead of clustering them as 0. Re-run clusterings on motility measures (#3207).
- **Two segmentations clustered separately under one run name** are now two runs; heatmaps, UMAPs and cluster populations mixed their cluster IDs. Re-open those plots (#2763, #2782, #2811, #2890).
- **Cluster-share plots across different runs** no longer draw a false 0 for a named cluster an image's run lacks. Averages rise and n drops; re-open them (#2746).
- **Track plots and gates on a cell measure's mean or sum** could drop images, or come up empty, when it holds small whole numbers. Re-open and check counts (#2744, #2908).
- **Population summary plots** draw and test one point per mouse, not per image, when the set's design names replicates. Re-open the plot (#2854).
- **Significance letters on plots split into panels** were drawn over each other in every panel. Check figures exported from such plots (#2904).
- **Immunemap Zeiss/Olympus `.ims` with no file timestamps** take Immunemap's measured interval, not the requested one. Re-import, then re-run tracking measures (#2745).
- **Leica `.lif` files with tile scans** could import a different image than the one picked. Re-import images picked after a tile scan (#2790).
- **TIFFs whose pixel size has no unit** no longer pass as µm: µm tasks wait until the pixel size is set in the metadata editor (#2910).
- **Editing one pixel size** could relabel the untouched axes with its unit, 1000× off for nm and µm. Check images edited this way (#2794, #2931).
- **3D shape measures** (axes, `ellipticity_*`, mesh surface/sphericity/feret) are in µm again; the PSF-stretched Z axis read as minor. Re-measure 3D labels; gates shift (#2812).
- **Measuring a denoised image**: the form now preselects the version it was denoised from, as denoising dims weak signal unevenly. Re-measure sets measured on `denoised` (#3133, #3203).
- **Denoise** no longer skips channels with only a trace of clipped voxels (under 1% of signal). Re-run it to denoise them (#2936).
- **Old placeholder channel names** (`Ch0, Ch1, …`) now read as `CH1, CH2, …`; `Ch<n>` and `CH<n>` never match: such a pick reads as missing. Re-pick it (#2906, #3092).
- **3D optical-flow segmentation** joins each plane to its best-overlapping object, not the first one over the threshold; objects change across Z. Re-segment, then re-measure (#3213).
- **Bayesian tracking** settings are minutes and µm/min; saved runs and chains keep their frames. New defaults track differently unless at 15 s/frame, and always on super-resolution images (#3255).
- **Detect aggregates** linking and the **motif window** take minutes; saved runs keep their frames. New defaults differ unless at 15 s/frame; motif discovery refuses mixed intervals (#3255).
- **Small biopsies on slide scans** (under 0.5% of the scan) are found; the whole slide counted as tissue. Re-import, re-register or re-split such scans (#3130, #3178).
- **Distance to region edge**: empty glass between a region and the image frame no longer reads as inside. Re-run it, then any Proximity profile on it (#3080).
- **TrackMate CSV track imports** (example *Import tracks* plugin) keep TrackMate's 0-based frames; they landed one frame early, on the wrong frame's cells. Re-import (#3055).

### Added

- **Workbench**: one canvas per set for plots, figures, populations and kept analyses, to discuss with Claude; *Send to Workbench* copies a page's plot there (#2820, #2851, #2861, #2873) (Experimental).
- **Workbench → Rounds**: Claude's figures round by round under their Blackboard entry, with Pin and Compare (#3227, #3233, #3234, #3238) (Experimental).
- **Scratch views**: Claude shows an unsaved figure, table or plot on the Workbench, and labels or a processed channel in the viewer (#2940, #2968, #2969, #2983) (Experimental).
- **Claude can run Python on the open project** with your approval, and keep an analysis as a module you can re-run (#2786, #2801) (Experimental).
- **Claude in the viewer**: opens an image, switches segmentations and populations, goes to one ROI, and records a movie per ROI (#3070, #3105, #3163) (Experimental).
- **ROI sets from Claude**: it saves candidate events with a reason each; you accept, reject or label them in the viewer (#3050) (Experimental).
- **Gate overlays**: draw populations from another segmentation, another image, or all images sharing an attribute on a gate plot (#3225, #3229) (Experimental).
- **All gates** (Gate page): one plot per gate, narrowed by ticked populations; duplicate a gate plot, or hide a gate's outline (#3069, #3161) (Experimental).
- **Paired** (plot → Stats): test populations within each image or replicate, with lines linking the dots (#2796) (Experimental).
- **Dots, Total and Per** (plot options): choose what a point is; show an image's total, or a value per another population (#2793, #2810) (Experimental).
- **Export on module pages**: save a page's plot canvas as PDF, SVG or CSV, split over A4 pages (#2809) (Experimental).
- **Notes on plots**: you or Claude leave a short note on a plot, and you resolve it (#3087) (Experimental).
- **Clipped cells**: Measure labels counts the cells with voxels at a clipped channel's detector ceiling, and stores each cell's count to filter on (#3218) (Experimental).
- **Optical flow segmentation**: *Follow image valleys* splits touching cells, *Z-stitch small pieces* joins end slices, *Outline threshold* tightens outlines. All off (#3190, #3213) (Experimental).
- **Cluster tracks / cells → Transformation → Only these**: log just the picked measures (speed, displacement), not angles. Empty logs all, as before (#3073) (Experimental).
- **Branching**: *Measure channels* gives each branch its mean intensity; branch types can be plotted in Cell properties (#3223) (Experimental).
- **Ridge segmentation → Halo**: a ring around each fibre, so Measure reads the markers next to collagen. Off by default (#2882) (Experimental).
- **Viewer**: turn the view 90° or straighten it; *Save as figure* keeps the view on screen in one click (#2878, #2879) (Experimental).
- **Saved attribute rules** (Metadata page): images added to a set later get blank attributes filled from the same regex or table (#2813) (Experimental).
- **Methods report**: new Images and Models sections, and papers cited for many more tasks; each step states its engine version, device and seed (#2735, #3146) (Experimental).
- **Board legends** state an image strip's display ranges; **Save image** names its channels on the PNG (#3146) (Experimental).

### Changed

- **Viewer → Colour**: one pick colours points, mask and ribbons; track clusters colour the dots in their populations' colours. Re-recorded movies look different (#2872).
- **Viewer → Distinct colours** is on by default and starts green, magenta, cyan, orange: colour-blind readers could not tell the old order apart (#2807, #3146).
- **Viewer → Tracks → Untracked**: dim, hide or show the dots of cells without a track, in recordings too. Replaces *Tracked only* (#2859).
- **Sidebar** is one list: the recipe's steps with image counts, other pages folded below (#2865).
- **Plot axes and legends** show population names (`gBT`), not gate paths (`qc/non-OTI/gBT`), adding a parent only where names clash. CSVs keep the path (#3241).
- **Panel letters** (A, B, C) show on analysis boards and their PDF/SVG. Turn off with *A B C* in the Layout row (#2795).
- **Canvas plots** maximise to fill the canvas or minimise to a tray, replacing collapse (#3106, #3143, #3211).
- **Time settings** are in minutes and search radius is a speed; the form shows the frames. Old frame values run as stored (#3075, #3222, #3255).
- **Track measures and track diagnostics** are a clean-room implementation now, not a port of celltrackR (GPL-2 only). The rewrite itself leaves outputs unchanged (#3187).
- **Stale flags** also catch moved gates, re-run lenses, gated tracking and label corrections. Existing projects may show new ones (#2866, #2909, #2913, #2991).
- **Task panel** keeps Run in view, warns when channels missing on some images are left out, and has a number box for every numeric setting (#2747, #2792, #2864).

### Fixed

- **Correct labels + measures** is recorded under the label set it corrected: tracks made before it now show as stale, the image it was segmented from no longer does (#3283).
- **Label correction** rewrites the halo and nucleus stores too: no ghost rings around deleted or merged cells. Stale rings from earlier corrections go at the next one (#2910).
- **Denoise (SUPPORT)**: a Z plane with one value over the whole movie no longer breaks the model. A model already broken (output all 0) is refused: retrain it (#3267).
- **Methods text for Drift correction** names the method that ran and its smoothing. Check any Methods section already written from it (#3251).
- **Board legends** use the caption typed above a plot; stacked bars no longer claim points and n = 0 (#3241).
- **Plot CSV per replicate** now has `replicate`, `n_images` and image attribute columns, not a replicate key under `uID` (#2799).
- **Re-import and retraining** keep the current image or model until the new one succeeds (#2903, #3113).
- **Cluster page counts** cover every image in the run, not just the first selected; clustering names the images it left out (#2966, #3160).
- **Segmentation of small crops** with *normalise to whole image* no longer stops for too few pixels (#3180).
- **Chains from history** no longer pin one image's µm defaults, and follow renamed populations. Rebuild affected chains (#2742, #2767).
- **Cohort QC** no longer flags images for a different setup, and drops metrics of deleted runs (#2743, #2773, #3176).
- **Plots, viewer and pickers** follow recoloured populations, moved gates and quick image switches at once (#2821, #2862, #2877, #2952).
- **PDF export** no longer freezes the page; plot data over 1 MB is left out of the PDF (use PDF + CSV) (#2904, #2905).
- **Viewer scale bar and ruler** were 1000× off on images stored in nm; colour by track matches the ribbons (#2794, #3200).
- **Queue after** waits for every value of a parameter sweep, not just the first (#2848).
- **Plugins**: a newly installed one runs without a restart, and *Reuse unchanged steps* notices its code changes (#2930, #2941, #3174).
- **Security**: crafted requests could reach folders outside the projects folder (#2754).

## [0.2.14] — 2026-12-04

### Read this first

These change results when old work is re-run:

- **Z pixel size in another unit than x/y** (e.g. nm beside µm) is converted; it was read 1000× too large. Re-import affected images, then re-run 3D work (#2618).
- **Legacy Z steps in nm** are converted on *Refresh metadata* (2000 → 2 µm); legacy projects with a root OME-XML migrate calibrated. Re-run 3D measures and tracks (#2709, #2710).
- **Cell contacts (meshes)** across two segmentations: a cell inside a target cell now goes to that cell at distance 0, not a neighbour's nearer outline. Re-run to update (#2702).
- **Mesh contacts and aggregates on one-plane images** with a length-1 Z are now measured in 2D: cells under 8 px, skipped before, now get results. Re-run to update (#2702).
- **Nucleus–cell matching** keeps a nucleus when half of it lies in its cell (was IoU 0.3). A saved 0.3 now means 30% of the nucleus: set 0.5 and re-run (#2667).
- **Neighbour stats on kNN graphs** now count edges stored one way (about a fifth were missed). Re-run on every image; cohort QC flags those not re-run (#2317, #2622).
- **Region clustering (Leiden)** clusters each distinct neighbourhood mix once; small neighbourhoods used to split regions into thousands. Runs over 200 regions now fail (#2367).
- **Region re-runs under the same name** drop the old run's share columns, which read as current; deleting a run keeps a sibling's (e.g. t2.default). Re-check gates on them (#2575).
- **Stats on plots grouped by an image attribute** with several populations now test each population separately, with its own correction and letters. P-values on such boards change (#2314, #2343, #2418).
- **Segmentation coloured by Populations with a Colour by on** now shades cells by the Colour by, matching their dots. Saved batch movies change; clear Colour by for population colours (#2642).
- **Track measures on z-stacks:** auto 2D/3D now judges z (it judged x), and 2D keeps x–y (it kept y–z). Re-run track measures on 3D movies (#2589).
- **Cluster tracks** on a shape measure with few whole-number values (e.g. Euler number) now uses its per-track mean/median/…, not the share of each value. Re-run to compare (#2534).
- **Bayesian tracking refuses** a Distance threshold under 1 µm and stops when track ends have over 10 candidate links. Saved settings may stop: use the threshold it names (#2603).
- **µm defaults follow the image scale:** on fine pixels (SIM, confocal) default µm params — cell diameter, btrack's distances — now start scaled down. Saved settings unchanged (#2624, #2647, #2653).
- **Signal and SNR on camera images** (widefield, slide scanners) no longer assume photon counting, so the dim-and-noisy check changes. *Refresh metadata* re-probes older images (#2404).
- **Slide tissue detection** ignores bright debris specks, which split the glass into fake tissues, and keeps a section's strip at the image edge. Re-run tissue masks and slide registration (#2725).
- **Imaris frame interval** from whole-second time stamps (e.g. Zeiss Elyra SIM) no longer reads as irregular. Re-import to pick it up (#2580).
- **Irregular Imaris frame interval** is taken from the steady frames, and a missing time stamp is no longer a pause. Re-import to pick it up (#2607, #2666).
- **Bayesian tracking: Processing noise** now takes effect; default 1 reproduces previous results. Images and chains that saved the old 100 now really apply it: set 1 to reproduce (#2625).
- **Irregular OME / Immunemap frame interval** (per-plane timestamps that change partway) is taken from the steady frames too, with the other timepoints flagged. Re-import to pick it up (#2631).
- **Cellpose / coastal passes missing a setting** (REPL, MCP, hand-written chain) now get the task default: cellpose 3D stitch 0.2 (was 0); a coastal second pass its own thresholds (#2671).
- **Several clustering runs on one segmentation:** pickers and the viewer list only the newest run's populations until you pick others. Older runs are hidden, not deleted (#2626, #2627).

### Added

- **Experiment design** (Checks → Design): what is compared and what n counts. Plots compare by it, state the n, draw SuperPlots, caption exports (#2415, #2417, #2421, #2448, #2462) (Experimental).
- **Claim checks follow the experiment design,** comparing groups of images by its replicates (#2420, #2447) (Experimental).
- **Methods (draft):** a Methods section for a board, set or chain run, written from what ran, with citations (#2436, #2440, #2483) (Experimental).
- **Data source:** where a set's images came from (citation, DOI, licence), pre-filled at import from HuBMAP and Immunemap, carried to derived images (#2452) (Experimental).
- **Attributes from a table:** paste or drop a CSV/TSV on the Metadata page, with a layout guide and fill-in template (#2445, #2461) (Experimental).
- **Reuse unchanged steps** (Chain → Run, off by default): a step is skipped when an identical run with the same code and image scale is still current (#2444, #2726) (Experimental).
- **Queue after:** while a run is going, queue the next function on those images; queued tasks say which runs they wait for (#2359, #2458, #2554) (Experimental).
- **Split into tissues** (Edit → Reshape): one image per tissue on a slide scan, masked to its outline (#2378) (Experimental).
- **Per-cell autofluorescence correction** (Segment → Measure) for cyclic multiplex panels: new `af_` channels beside the measured ones; a re-measure re-applies it (#2485, #2539) (Experimental).
- **Slice, quadrant and histogram gates:** a bendable dividing line, a tiltable quadrant, and range or bisector gates whose ends can follow a valley per image (#2465, #2469, #2482) (Experimental).
- **Gates that follow their cloud:** a rectangle or polygon can move with the cloud it was drawn on, per image; Check images previews it across the set (#2536, #2545) (Experimental).
- **Refine runs:** cluster one cluster population again at a higher resolution; its clusters nest under it (#2484) (Experimental).
- **UMAP colour by feature:** colour the cluster map by any feature the run clustered on (#2463) (Experimental).
- **Population lists filter by clustering run:** a segmentation clustered twice shows a chip per run in the viewer and population pickers (#2613) (Experimental).
- **Population positions:** every cell at its place on the image, picked populations coloured, others optionally grey; plays frame by frame or pools all frames (#2382, #2391, #2594, #2601) (Experimental).
- **Cell properties** plots any marker or measure per population, for every population family, with a searchable measure list (#2363) (Experimental).
- **Region composition:** cell types × regions as % of region, % of population, enrichment or cells per mm² of region (#2364, #2708) (Experimental).
- **Behaviour regions:** pool a neighbourhood over a whole track, or cluster fixed windows on the image; each cell blends the windows around it (#2380, #2643) (Experimental).
- **Local diversity:** each region run also writes, per cell, the effective number of cell types nearby (#2567) (Experimental).
- **Proximity profile:** which populations sit near a structure (germinal centre, follicle, aggregate), in distance bands, against the image as a whole. Two Spatial plots and MCP `get_proximity_profiles` (#2318) (Experimental).
- **Proximity waves:** measure a Proximity profile from a region edge, with per-population wave stats, waves plots and cells per mm² per band (#2641, #2664, #2707) (Experimental).
- **Distance to region edge** (Spatial analysis → Contacts): each cell's distance to a tissue, region or population edge, inside or out, and which edge piece it borders (#2609, #2706) (Experimental).
- **Edge profile** plot: any cell measure in signed distance bands across a region edge, track-weighted by default (#2640) (Experimental).
- **Keep position along** (Interaction matrix, Spatial pattern): shuffle only among cells at the same depth on a measure, so a shared gradient is not called co-localisation (#2628) (Experimental).
- **Mesh contacts and aggregates on 2D images:** *Cell contacts (meshes)* and *Detect aggregates (meshes)* now run on 2D images, using each cell's outline as its surface (#2702) (Experimental).
- **Heading** in track diagnostics: per movie, whether cells run one way, both ways along a structure, or at random (#2316) (Experimental).
- **Neighbour graphs drawn** in the viewer and in recordings, edges only between the populations shown, with a sketch of the graph type (#2315, #2319, #2596) (Experimental).
- **Channel lens** on the 2D viewer, and **Find similar** regions by what the lens sees (#2369, #2392, #2394) (Experimental).
- **Add tracked cells** (a population's ⋯ menu): its tracked cells as a population to gate under, also on Phenotype plots; follows re-tracking (#2516, #2538) (Experimental).
- **Cluster tracks on population shares:** each track's share of cells in a population as features; the heatmap and UMAP show the shares it clustered on (#2557, #2590, #2616) (Experimental).
- **"Mostly" populations** (a population's ⋯ menu): per sub-population, the tracks mostly in it — every cell of those tracks, flicker included (#2546, #2550) (Experimental).
- **Ribbons by sub-population** (viewer Tracks colour): each step in its cell's sub-population, or each track in the one most of its cells are in (#2549) (Experimental).
- **Tracked only** (viewer Tracks section, on by default): while tracks are drawn, dots of cells with no track are dimmed; ribbon rows show tracked / gated (#2537) (Experimental).
- **Track gating on cell measures:** a track gate can use any shape or channel measure, summarised per track (median by default) (#2534) (Experimental).
- **Colour cells by a marker** (or its AF-corrected value) in the viewer, Population positions and movies (#2569) (Experimental).
- **Viewer cursor readout and Measure ruler,** opt-in from the viewer's top row (#2311) (Experimental).
- **Viewer picks are marked on the viewer,** including the tiled 2D view, as well as on the gating plots (#2586, #2587) (Experimental).
- **Movie resolution:** screen, full (one pixel per image pixel) or a custom size (#2602) (Experimental).
- **Use a label set as default:** star one in the Image metadata dialog to make it the set gating and the viewer open, including one Claude made (#2730) (Experimental).
- **Image thumbnails** in the image table, square with a hover preview; Claude can see a set montage (#2312, #2352, #2525) (Experimental).
- **Image search:** find an image by name or uid in the Filter pane; attribute filters apply as you click; *Select shown* follows the filters (#2540, #2553, #2660) (Experimental).
- **Acquisition check: Sampling notes:** pixel size and z-step against the optics, and confocal channels with different pinholes (#2372) (Experimental).
- **Jump search (Ctrl K) finds in-app guides** (#2572) (Experimental).
- **µm sliders follow the image scale:** on fine pixels (SIM, confocal) µm sliders shrink to fit; pick the factor by Parameters, or type any value (#2598) (Experimental).
- **Custom module runs record their code:** a hand-dropped module's run stores a hash and a copy of its files in the project; the methods report names it (#2723) (Experimental).
- **Claude can start runs in your session** once you approve each call. It measures and tracks only its own sets, never your default. Re-run Set up (#2614, #2639, #2717) (Experimental).
- **Claude names and colours split gates,** and can rename and recolour the populations it made, one part at a time (#2722, #2729) (Experimental).
- **Claude reports Cecelia bugs** it hits rather than working around them; nothing is posted for you (#2313) (Experimental).

### Changed

- **Copy gating is Tested:** a test fails if a copied gate reads the wrong marker. The dialog shows uids and marks targets whose gating it replaces (#2304, #2541).
- **One word for populations:** the app says *Populations* where it said *Pops* or *pop* (#2474).
- **Same-named populations are told apart** in lists, legends and CSVs (OTI/_tracked, gBT/_tracked); such columns no longer merge on cluster and HMM heatmaps (#2384).
- **Track pages list each population once:** picking it plots its tracked cells; the root reads *All tracks* (#2433).
- **Cell measures read in words,** e.g. *Edge distance · tissue*, in pickers, gate axes, legends, cards and the methods report. Stored column names are unchanged (#2638, #2646, #2703).
- **Segmentation size QC (2D)** names a Diameter over 2× off the cells' size instead of calling them fragmented or merged, judged against their own median. 3D is unchanged (#2663).
- **Summary-plot points** share one sina layout: no chevrons at thousands of points. Offset is now sina / random / none; a saved beeswarm opens as sina (#2477).
- **Box and strip points** subsample to 500 per series by default (Points → Subsample; off draws every point). Point opacity now fades the dot outlines too (#2477).
- **Plot picker** shows kinds of plot beside their plots, each card sketching its subject (#2357).
- **Plot settings** show only what the active plot reacts to; the canvas grows to its lowest panel; heatmap *Rotate 90°* transposes the grid (#2308, #2355).
- **Plot order** for attribute groups can be dragged; the strip lists only the populations on the plot (#2358).
- **Axis titles** sit Prism-style: y rotated beside the axis, no arrows (#2467).
- **Snap** (magnet beside Cascade, on by default): dragged plots snap to each other and the canvas edges (#2464, #2476).
- **Gating on large movies is faster:** adding, editing or recolouring gates on ~600k cells no longer freezes the app (#2507, #2512, #2514, #2515).
- **Large slide scans open fast:** the viewer fetches only visible channels, and the first contrast reads a coarse level (#2345).
- **Cluster populations:** one shared cluster strip with undo/redo; new populations are named for their run, e.g. *win50 region 1* (#2351, #2371).
- **Population manager multi-select:** Ctrl/Shift-click rows, then move or delete them together from ⋯ (#2475).
- **Deleting a population that made tracks** warns that its tracks stop drawing as ribbons, and the viewer names such tracks (#2568, #2573).
- **Population picker** no longer has a viewer point-size slider; the viewer's Populations section owns it (#2595).
- **Motif and HMM state cards** are on the Behaviour page's + Plot (#2432).
- **Search box** for long channel lists in viewer and gate axis pickers (#2353).
- **Image table:** a Columns popover to hide, reorder and freeze columns, a Tissue size column, and only visible rows render, so 2000-image sets stay responsive (#2481, #2519, #2543).
- **Welcome lists only your own and shared projects;** others open from Open project (#2528).
- **Checks collapse to icons** on the set row (#2555).
- **Hidden gestures are shown:** Ctrl/Shift-click, lasso and gate-edit hints appear where they work; Preferences → Interface can hide them (#2520, #2530, #2612).
- **Claude's notebook edits arrive disabled** until you run them; plugins install from https only; bundle import drops symlinks (#2386, #2390, #2393).

### Fixed

- **Task preview masks** show again in the 2D viewer; they were invisible in 0.2.13 (#2349).
- **A TIFF with no scale unit** imported as 1 µm/px. It is now flagged *Pixel size has no unit* until the size is set. Re-import to pick it up (#2658).
- **Calibration edits** (Apply, Copy to selected, Fill flagged) kept a Z step in nm or Å in the wrong unit; QC now flags an unknown Y/Z unit (#2709, #2710).
- **Imaris files with dense attribute storage** (Bio-Formats "FractalHeap" error) now import, through a local repaired copy (#2574).
- **Older .oir files** no longer report another channel's HV, gain or offset on a shared detector. Re-import to pick it up (#2506).
- **Acquisition settings:** *Refresh metadata* gives bins and copies their source's settings; Auto HV no longer shows a false Bright Z ramp; objectives without /NA give a magnification (#2409, #2480).
- **Cell cards** pooled an image re-clustered on its own, giving wrong medoid tracks and stats; a cluster population given several ids held 0 cells (#2712).
- **Old cluster runs** label features with the marker they were clustered on; cluster ticks no longer copy onto an image re-clustered alone under that name (#2398, #2407).
- **Cluster plots keep up:** the heatmap adds a re-run's new columns, frequency plots follow regrouped populations, the map no longer paints a new run on old points (#2428, #2523, #2719).
- **Re-measure after an aborted correction** drops stale HMM and cluster records; a correction that changed nothing no longer marks tracks stale (#2410, #2411).
- **Populations with a comma in the name** are no longer dropped from track-group plots (#2642).
- **Viewer z plane:** cells on some whole-voxel z steps drew one plane low (#2402).
- **Viewer population colours** show on movies past 300k cells; the overlay was refused (#2451).
- **Wide 2D images on integrated GPUs** no longer go blank on zoom, and 2D tile playback caches frames like 3D (#2552, #2581).
- **Movie renders with the viewer open** no longer run out of GPU memory: the viewer lends its GPU, then reloads. Its 3D cache size now counts the mask (#2662).
- **3D batch movies** with no saved camera fit the image; they came out zoomed into the middle (#2665).
- **The open viewer lists a new image version** without reopening (#2585).
- **Motion dimensions** on a 2D movie say 2D before tracking; they said "3D recommended" (#2588).
- **Y min / Y max** works on histogram, frequency, stacked and trend charts, and marks clip to the frame (#2591, #2592, #2600).
- **Switching a canvas to local scope** keeps each plot's populations and options (#2455).
- **Chain pre-flight** now warns before a run overwrites a region, cluster or HMM result of the same name, not only images and label sets (#2617).
- **New chain** with an existing name replaced that chain with an empty one; the name is now refused (#2670).
- **Chain from history** waits for drift correction when any image segmented on it (#2532).
- **A cancelled or failed run** removes the images it created instead of leaving them pending, and a cancelled set run no longer shows as running (#2377, #2521).
- **An active row filter stays visible,** and a table whose filters hide every image says so (#2527).
- **Acquisition rows** report partial scanner AF subtraction, as the light path does (#2619).
- **Claude's population tools flag stale cluster populations,** and whole-section figures of large multiplex images render (#2570).
- **Lab log Capture** no longer fails on days with a neighbour-stats, spatial-pattern or track-diagnostics QC finding (#2728).
- **Model name suggestions** on training follow the Model vault's scope (#2583).
- **Side by side** works on Wayland (#2459).
- **A stable update** after a dev install no longer reports "dev" (#2436).

## [0.2.13] — 2026-11-17

### Read this first

These change results when old work is re-run:

- **Drift correction keeps stage bumps**, which it smoothed away. Re-run it on movies flagged *Frames did not register* (#2303).
- **Coastal embedding blur** defaults to 0.5 µm; it read 1.5 µm, a pixel value taken as microns, and shrank cells (#2287).
- **Cellpose 3 in 3D** stitches planes with `stitch_planes`; it no longer merges unrelated cells. Re-run 3D segmentations (#2001).
- **Axis order** comes from the store's NGFF axes. Where it disagreed with the OME-XML, re-run projection, drift, stack-align and AF correction (#2226).
- **`vn/root` is the root population**; it resolved to 0 cells. Boards and plots using it change (#1914).
- **Stored units are converted.** Intervals in ms or minutes and pixel sizes in nm or mm were read as s or µm. Re-run measures (#1906).
- **A paused time-lapse gets no frame interval**; it recorded the median, making speeds across the pause wrong. Set the interval (#2061).
- **Import drops an incomplete last timepoint.** Tick *Keep incomplete last timepoint* to keep it; re-import older images to drop it (#1948).
- **Aggregate runs have names.** Columns gain `#<name>`, the population is `_aggregated_<name>`; re-pick plots and gates after a re-run (#2067).
- **Registered stacks** showed cycle 1's markers on every cycle; *Refresh metadata* repairs them (#2232).
- **Calibration fixes reach the OME-XML**, not just the zarr scale. Resync older images (#1952).

And these change what you see:

- **The app opens in light colours.** A profile that already picked a scheme keeps it (#2281).
- **AI is off until you turn it on** in Preferences → Kiwi, after a dialog on what goes to Anthropic (#2022).
- **Softer population colours,** 12 of them; clusters keep their own palette. Colours already saved on a population stay (#2257, #2261, #2291).
- **Plots show populations in the order you pick them**, not alphabetically; drag *plot order* to change it (#2292).
- **Blank or repeated channel names are filled in** (`CH<n>`, `_2`) at import and on read (#2299).
- **Two Claude tools are renamed:** `get_plot_catalogue`, `list_open_plots`. Update Claude Code permission rules naming the old ones (#2302).
- **Drift is no longer estimated** at import or in the acquisition check (#2138, #2149).
- **Skeletons draw as lines coloured by branch type.** Re-run branching on older skeletons (#2223, #2230).

### Changed — a new layout

- **Header:** Help and avatar menus, lab log, Ask Kiwi and the Viewer chip replace six icons; Ctrl K jumps to a page, task or image (#2139, #2144, #2176).
- **Sidebar:** text rows, groups open, maturity on each page row; the project name sits in the header (#2140).
- **Viewer panel removed.** The Viewer chip raises the viewer; its controls live in the viewer window's header, Share menu and side panel (#2150, #2160, #2161, #2220).
- **Each set keeps a recipe.** Welcome lists recent projects and resumes the step most images are on; pages show the next step (#2099, #2145, #2266).
- **Module pages:** a set row with a ⋯ menu, a last-run line, and either settings or the task list, never both (#2141, #2142, #2215).
- **Settings** is a two-pane modal shared with Preferences (#2194).
- **Narrow windows** fold the main window; *Side by side* puts the viewer on the right half (#2249, #2252).
- **Checks:** Acquisition, QC and Cohort sit behind one button; stale outputs show on the QC dot (#2097, #2098).
- **Crop is drawn on the viewer**, optionally square, with a target set. New images are named `_crop`, `_bin2`, `_copy`, then `_001` (#2045).
- **Recordings follow the viewer's** scale bar, timestamp and 3D Steps; pick a Render quality to override (#2230).

### Added

- **Multiplex slide scans:** Akoya qptiff reader, a tissue mask, and *Register staining cycles* into one image; AF correction skips scanner-subtracted channels (#2159, #2180, #2198) (Experimental).
- **Track several populations in one run** (#2270) (Experimental).
- **Parameter sweeps** from the task form (#1939, #2260) (Experimental).
- **Spatial pattern:** is a population randomly placed, compared between groups (#1937) (Experimental).
- **Populations over time** plot, and **Track cluster frequency** per gated population (#2047, #2273) (Experimental).
- **Named aggregate runs** with *Max cells*, *Exclude*, an *isolated* population and *Over time* (#2067) (Experimental).
- **Find ROIs** groups by an id column and merges one spot; **Record ROIs** makes a movie or figure per ROI (#2067, #2068, #2074) (Experimental).
- **Import from Immunemap:** an experiment becomes a set, its groups attributes (#2046) (Experimental).
- **Acquisition settings** for .ims, .lif, .oir, .czi and qptiff, a printable settings card, and a light-path diagram (#1941, #1943, #2046, #2151, #2225) (Experimental).
- **Set-level acquisition check**, with bands from the set or shot noise, and a pre-run checkpoint under *When to use* (#2075, #2088, #2100) (Experimental).
- **Image rating:** not rated, good, use with care, with a *Scored* filter (#2219) (Experimental).
- **Parameters (CSV)** for a board or a chain; chains replay a past run (#1910, #1917, #2043) (Experimental).
- **Ridge segmentation** with segment and measure (#2154) (Experimental).
- **Claude can propose** combined, filter and cluster populations; it never edits yours (#2271, #2277, #2294, #2297) (Experimental).
- **Claude can look at and adjust** the open viewer and any open plot (#2289, #2298) (Experimental).
- **Track ribbons and the mask coloured by a measure** such as HMM state, in the viewer and movies (#2293) (Experimental).

### Fixed

- **Channels are matched by name** when copying gates, clustering, heatmaps and HMM states; images lacking a channel are skipped with a reason (#1901, #2285).
- **Detect aggregates** creates its population again (#2067).
- **Tracking remembers settings per segmentation** (#1977).
- **Re-tracking** keeps track measures, clusters and corrections on the right tracks; viewer picks refuse another version's mask (#2128).
- **Imaris** frame intervals with nine-decimal timestamps are read (#2046, #2064).
- **Crops and bins** keep their acquisition settings (#2078, #2080).
- **Refresh metadata** no longer errors on every click (#1954).
- **Movies page** plays a re-recorded movie, not the cached one (#2127).
- **3D recordings and batch movies** draw the viewer's segmentation and its track-cluster colours (#2292).
- **Viewer playback** no longer stalls brick loading on z changes (#2021, #2029, #2035).
- **HPC** no longer submits a task twice after a timeout (#2006).
- **Project export** leaves out the Claude pairing token (#2032).
- **Cohort QC** flags a set whose tracks mix 2D and 3D (#1958).

## [0.2.12] — 2026-11-02

### Read this first

These change results when old work is re-run:

- **Coastal with several model groups:** re-run. Groups 2+ used group 1's motion (#1837).
- **Cellpose:** flow threshold 1.0 (was 0.4), no per-tile re-normalising (#1705).
- **Tile size and overlap** default to Auto (#1827).
- **Segmentation:** per-frame window when *Normalise to whole image* is off (#1830); stitched 3D
  Cellpose no longer merges across planes (#1825).
- **Cell contacts:** one column set per target; tick *Combine targets* for the old behaviour (#1734).
- **Crops made before 0.2.12** may record the wrong Z size; re-crop (#1877).
- **Mesh contact distances** are measured to the nearest vertex; they shift by up to ~half a voxel (#1891).
- **AF correction:** saved settings don't pre-fill the new role rows (#1711).
- **Renamed:** UMAP → Cluster map, `mergeUmap` → `createUmap` (#1822); Whiteboard → Chains;
  Project profile → About this project (#1841); `pixi run headless` → `pixi run chat` (#1849).
- **Claude Code setup** is now the Cecelia plugin; it replaces the old MCP registration (#1826).

### Added

- AF correction: mark a channel as AF for a marker; bright AF zeroes the marker (#1711).
- Figures from the viewer, kept with movies and placeable on boards; Claude can make them (#1880–#1890).
- Find ROIs: where a population gathers, reviewed in the viewer (#1793, #1884).
- Containment in *Cell contacts (meshes)*: how enclosed each cell is (0–1), and how many each holds (#1793, #1891).
- Motility: persistence, order index, windowed measures, approach to a target (#1862–#1875).
- Behaviour axes for track clusters (#1821, #1823).
- Colour masks by population or track cluster (#1756, #1792, #1819).
- Viewer populations: all on, all off, one at a time (#1751).
- Chains: pause for a manual step, build from history, pre-flight check (#1847).
- In-app map and guides (#1850).
- Claude can propose gates; it never edits yours (#1852, #1856, #1869).
- Claude login inside Cecelia (#1717, #1718, #1840); Kiwi and Claude Code modes (#1860, #1864).
- Claude's writes record which model made them (#1826).
- `pixi run chat` (#1835–#1839).
- HPC on NCI Gadi; live job logs; out-of-date environment warning (#1758, #1786, #1796, #1800).
- Share a project when creating it (#1716).
- Seam QC for tiled segmentation (#1832).

### Changed

- Coastal ~24% faster on time-lapses (#1825, #1831, #1837).
- Mesh contacts take seconds per frame, not minutes (#1891).
- Range sliders: drag the span to move the whole range (#1895).
- Gate plot: click to select before dragging (#1752, #1776, #1866).
- Task forms hide settings that don't apply (#1763, #1774).
- Landscape captures aren't comparable with earlier ones (#1710, #1824).
- Confirm buttons flip in place (#1719).
- Viewer channel stepper on the canvas (#1708).

### Fixed

- Clustering crashed on cluster populations (#1743, #1744).
- Population Manager *Show in viewer* (#1818).
- Gate plot error on Float32 + logicle (#1851).
- Renaming a segmentation updates saved settings (#1876).
- Warnings where results were silently empty or cut short (#1761, #1764, #1783, #1797).
- Viewer *Save PNG*, stale preview mask, ribbon visibility (#1778, #1790, #1791, #1792).
- Board heatmaps, facet labels, panel resize (#1755, #1787, #1789, #1820).
- Windows exports landing in the projects folder (#1829).
- HPC series metadata and settings (#1745, #1753, #1757, #1781).

## [0.2.11] — 2026-10-16

### Read this first

- **Sign in once per browser.** Cecelia now only answers the person who launched it (#1574). The
  launcher opens a sign-in link for you; after that the browser remembers you for a year. Other
  accounts on the machine, and other web pages, can no longer reach your projects.
- **The address is now `http://`, not `https://`** (#1592). It is faster. A bookmarked `https://`
  link stops working; use the one the launcher opens. If you turned HTTPS on in Settings, it stays on.
- **Re-running a segmentation into a name that already exists is refused** (#1626). Tick
  **Overwrite existing**, or use the free name it suggests (e.g. `default_2`). This applies to
  Cellpose, Coastal, ridges, branching and label import. Saved chains that re-segment into the same
  name need the box ticked.
- **Tile seams are now joined by default** (#1383). The seam stitch never worked before; it does
  now, and its default moved from 0 to 0.25. A cell crossing a tile seam gets one label instead of
  two. Images that saved their own settings keep them.
- **Neighbours and aggregates are per frame on time-lapses** (#1649). `cellNeighbours` and
  `detectAggregates` used to pool every frame, pairing cells across time. Results already on disk
  are not recomputed; saved settings that turn pooling on still pool. `cellContacts` was also fixed
  to search within each frame (#1497).
- **Single-plane images are measured as 2D** (#1615). Images stored with one Z plane now get the 2D
  shape measures (perimeter, solidity, eccentricity, Feret). Existing tables change only when you
  re-measure; a gate on a 3D-only measure on such an image is lost on re-measure.
- **Re-measuring or re-tracking clears that table's clusters** (#1424). This always happened, but
  silently. Now the stale cluster runs are dropped and the log says which clustering to re-run.
  Your cluster populations are kept, empty until you re-run it.
- **Newly imported images use 512 px chunks** (#1576), which load about 4x faster in the viewer.
  Corrections now keep their source image's chunk size. Images imported earlier keep 1024.
- **Masks get their image's zoom levels** (#1488). Masks from ridges, branching and correction made
  before this update show only when fully zoomed in; re-run the task to fix them.
- **The installed app uses all CPU cores** (#1508). Turn it off in Settings → System → *Use all CPU
  cores*.
- **Per-person settings follow your profile, not the browser** (#1355). On a shared browser, the
  first profile to open after the update inherits the current panel and filter state.
- **Removed: the Cleanup correction-plan recommender** (#1548, #1609). Old `plan.json` files are
  left on disk but are no longer read.
- **Removed: Measure's tile size and overlap fields** (#1611). They never did anything; measuring
  now tiles itself.
- **HPC pool renamed** (#1632). The reserved `network` pool is now `hpc`; your settings are
  migrated on start.
- **Bit depth to 32-bit float** keeps the image's values. With Rescale = None every value above 1
  was flattened to 1.0, which destroys an ordinary 16-bit image. Re-run any float conversion, and
  anything measured from one.

### Added

- **Run tasks on an HPC cluster (SLURM or PBS)** (#1632, #1637, #1638, #1639, #1640). Set up the
  cluster in Settings → HPC and your login in Preferences → HPC (#1641, #1648), install the
  environment with one click, then pick the cluster from a task's environment chip. The Task Manager
  shows the job's stage. Jobs are sized with sliders, and a memory hint offers more memory when the
  selected images need it (#1688, #1690). Not available on Windows yet.
- **Import external labels** (#1626). Bring in an OME-Zarr or TIFF label image, optionally measured
  straight away.
- **Halo mode** (#1631). One segmentation gives two outlines: the nucleus, and a grown ring for
  membrane markers (`halo_` columns on the Gate page).
- **Editable preview box** (#1567). Drag the task-preview region on the viewer, QuPath-style.
- **Delete one analysis run** from Manage images → Runs (#1415).
- **Who did it.** Tasks, notebooks, chains and blackboard entries show which profile, or Claude,
  wrote them (#1355, #1365).
- **Model vault scoped to you and this project**, with search and toggles for other users and
  projects (#1379, #1597).
- **Track tails fade with age** in the viewer and movies (#1604).
- **"One at a time" channel toggle** with up/down stepping (#1368); every channel shown on compact
  cards (#1580).
- **Task picker explains each task** — what it is for and when to use it (#1483, #1491, #1496).
- **What's New on the dev channel** lists the PRs merged since your build (#1565).
- **Several people can run Cecelia on one machine** — each gets its own set of ports (#1568).
- **Uninstaller.** `uninstall.sh` and `uninstall.ps1` remove Cecelia: the app, its environment and
  its menu entry. Your settings and projects are kept unless you choose to delete them. It asks on a
  terminal, or you can pass `--wipe-settings` / `--wipe-projects`. Projects are deleted one by one;
  other files in your projects folder are left alone. See *Uninstall* in `docs/INSTALL.md`.

### Changed

- **A shared (system-wide) install now belongs to the admin who installs it, not to root.** Run the
  installer as your admin account, without `sudo`. It asks for your password only to create
  `/opt/cecelia` and the menu entry. Downloads and caches no longer pile up in `/root`, and the admin
  can update it without `sudo`.
- **Model weights download in the background** — during install, at app start, or as a Task Manager
  job — instead of timing out a preview (#1569).
- **Movies and stills draw exactly what the viewer draws** — same shaders, same tracks, populations
  from every segmentation, the same colours (#1349, #1371, #1393, #1477, #1504, #1630).
- **Viewer shows populations from every segmentation**, grouped in the sidebar (#1504).
- **Flat 3D picks the sharpest level that fits** in Auto (#1370); the 2D/3D toggle keeps your
  position and zoom (#1474).
- **Restart to update.** After an update installs, the header says *Restart to update* instead of
  offering it again (#1507).
- **Duplicate runs are refused.** A second run of the same task and output on an image waits for you
  to cancel the first; Cancel now shows *Cancelling…* until confirmed (#1625).
- **Restart refuses while tasks would be lost** (#1677).
- **The intravital recipe follows the paper's workflow**, with cellpose by default (#1437).
- **New look for icons, tooltips and toasts** (#1373, #1377, #1378), and one look for every slider
  (#1691).
- **Rename a population from its ⋯ menu** in the population manager. Double-clicking the name no
  longer renames it, so it no longer changes the plot's parent by accident (#1693).
- **A z range draws exactly its planes.** Dots and tracks no longer reach past a Plane ± window or
  the 3D depth crop, in the viewer and in movies. *Z reach* now applies only to a single 2D plane
  (#1695).
- **Saved settings outside a task's range are pulled into it.** When a task's limits change (Cellpose
  cell diameter is now 2–60), remembered and chain values are clamped, with a log line, instead of
  failing every run. A chain whose settings still can't run is refused at launch, before any step
  starts (#1700, #1701).
- **Small images get no preview box**; the preview covers the whole image (#1646).
- **Notebooks and scripts using `CeceliaClient()`** find your backend and sign-in token on their own
  (#1686).

### Fixed

- **Example notebooks are now included in installed versions.**
- **Project manager shows the default profile as `peanut`.** The Owners column still said `default`;
  it now uses the same name as the header and profile picker.
- **Other accounts can start a shared install.** Julia used to fail for any account except the one
  that installed it, while trying to write into the shared, read-only package folder. Each account
  now gets its own small writable Julia folder. On Windows, other accounts also couldn't run the
  installed Python ("Access is denied"). On Linux, other accounts could write into the shared folder.
  Both are fixed, and every OS is now tested in CI with a second, non-admin account.
- **Gate axes named the wrong channel** when a segmentation had a nucleus, cell or halo store (#1624).
- **Gate and cluster labels follow a channel rename** without reopening (#1385, #1367).
- **One label per cell after cellpose Z stitching** — two cells planes apart no longer share an id
  (#1376).
- **Segmenting a large single-plane image no longer crashes** (Cellpose and Coastal) (#1562).
- **Measuring a whole-slide image no longer runs out of memory** (#1611).
- **Cellpose 3 previews really use cellpose 3** instead of quietly switching to SAM (#1570).
- **Motif discovery reads the HMM states** the HMM run wrote (#1498).
- **Viewer:** new segmentations appear without reopening (#1472); masks in the whole-slide tile view
  (#1605); dots and track tails scale with zoom (#1628); overlays survive view switches (#1602); no
  reload unless a shown store changed (#1484); out-of-memory and stutter fixes on large 3D images
  (#1583, #1585, #1606); no false out-of-memory switch to bricks after a mask toggle or level swap
  (#1683); the Tracks controls stay when every ribbon is off (#1674); the preview box stays inside
  the canvas (#1646).
- **Several people on one machine:** stopping Cecelia no longer kills another person's runner,
  notebook server or preview worker. One that belongs to someone else is reported, with a confirmed
  *Stop it*, instead of being used. The preview worker and notebook server now close when Cecelia
  crashes, so they no longer hold the port and GPU memory (#1689).
- **Preview:** turning it off after a restart frees its GPU memory (#1682); flow inspection and
  stills export no longer fail while the preview worker restarts (#1678).
- **Movies** honour the viewer's plane window and depth crop (#1481); title cards name what is drawn
  (#1421, #1425).
- **Gate plots:** open-ended thresholds no longer zoom the axes out (#1452); axes are padded so you
  can draw past the border (#1603); prev/next keeps the segmentation (#1411).
- **Board exports keep their legends** (#1459).
- **Shipped example notebooks are no longer overwritten** when opened; duplicate them to open (#1680).
  On a shared install, non-owners get a clear message instead of a failed fast-plot build (#1629).
- **Install:** native Julia on Apple Silicon (#1374); movies on Apple Silicon (#1364); macOS installs
  no longer need system git (#1461); Windows shared install fixes (#1443, #1446); the launcher finds
  Julia from a desktop launch (#1587); *Install* buttons show their errors (#1561); terminal
  `pixi run` tasks use the Julia the installer recorded, not another one on PATH (#1696, #1698).
- **Claude can find Claude Code off your PATH**, with Re-check in Settings (#1506).

## [0.2.10] — 2026-10-02

Patch release: two data-loss fixes in image bookkeeping, 3D movies at the viewer's brightness, and
summary-plot CSV export working again. Also: the Task Manager shows which resource pool each task runs in.

### Changed

- **3D movies are brighter — they now match the viewer.** The 3D renderer (Record 3D, batch 3D,
  keyframe animations) skipped the sRGB encode, so every 3D movie played about 2× darker in the
  mid-tones than the viewer showed. **3D movies exported before this release will look darker than
  re-rendered ones; re-export any you want to compare side by side.** (#1333)
- **Storage sizes count every version.** The storage modal and reclaim list sized a versioned image
  as its current version only (or as 0); they now sum all versions, so the totals go up — they were
  under-reported, nothing new was written. (#1346)

### Added

- **Task Manager — Pool column.** Each task shows the resource pool it actually runs in, with a sortable
  column, pool filter chips and a pool tag in the per-module task list. History / This project /
  Auto-follow move into a View popover that lights while any is off its default. (#1329)

### Fixed

- **Images no longer lose task output when another image is added, removed or moved.** Adding an
  image to a set (including the crop / bin / project / resample / register / copy tasks, which add their
  result to a set loaded minutes earlier) re-wrote every sibling image from memory, wiping any output a
  task had committed since — filepath, calibration, labels. Only the changed member is written now.
  (#1348)
- **Versioned images keep their history when "keep previous version" is off.** Re-running a task on an
  image that already had versions overwrote v1 and orphaned v2+; it now overwrites the current version.
  Deleting an image version removes every version store and its emptied folders. (#1346, #1335)
- **Summary-plot CSV export works again.** Every summary-plot CSV (panel, board zip, PDF attachment)
  failed with `e.series.map is undefined`. (#1352)
- **Tasks on an uncalibrated image say why they can't run** instead of a blank
  `TaskApplicabilityError`. (#1348)

## [0.2.9] — 2026-10-01

Patch release: Record now exports what the viewer shows, with real 3D movies, and summary-plot CSVs
carry condition columns (both user requests), plus a round of viewer, movie, task-manager and plot-page
fixes.

### Changed

- **Record exports what the viewer shows.** A new **Match viewer** toggle in the Movie row (per set, on
  by default) takes the version, mask, populations, tracks, z/3D, contrast and camera from the live
  viewer; the popover keeps only output settings (fps, size, name, frame range, title card, timestamp,
  scale bar). Turn it off to pick version and segmentation by hand as before. (#1313)
- **3D movies are real 3D.** 3D in Record and Batch was a flat all-Z projection since napari was
  retired; it now renders a volume as one fixed view swept over time, and **Fill from view** captures the
  viewer's 3D camera. The "detail" slider is replaced by render quality (draft / standard / high). No
  masks in 3D yet; a 3D comparison grid is still a flat projection. (#1313)
- **Image-table CSV attribute headers lose their `attr:` prefix** (`attr:genotype` → `genotype`). An
  attribute now gets an `attr_` prefix only when its name clashes (ignoring case) with one of that CSV's
  own columns. **If you have a script that reads these CSVs by the `attr:` header, update it.** (#1309)
- **Plot pages stay alive across navigation.** Switching module pages no longer throws plots away and
  refetches them on return; up to 10 pages are kept per project.

### Added

- **Summary-plot CSVs carry the image name and its attributes** after `uID`, so a row can be tied to
  its condition. An **Attributes** toggle beside Export (on by default, per profile) covers the board
  zip, the PDF attachment and the per-panel CSV. Gating, UMAP, track and HMM CSVs are not covered. (#1309)
- **Viewer — `± planes` window** in 2D and 3D: loads the current plane ± n (2D shows it as a MIP). The
  Depth range gets a reset icon.
- **Maximise the plot canvas** — a **Max** button on every module page fills the window with the image
  panel and plots; Esc restores.
- **Behaviour cards — show another example.** Swap a card's medoid for another representative, per
  card or all at once; Reload never serves stale cards.
- **Task Manager — search box** (image, task, function, module).
- **Movies — the channel picker names the viewer's Distinct colours**, so a batch movie can use them.

### Fixed

- **Movies and animations — colours and framing match the viewer.** Hex channel colours rendered white
  in 3D, and the zoom was about 5× off; animation overlays now use the right segmentation. (#1313)
- **Movies — masks from another image version no longer crash the recording.** A mask whose grid
  doesn't match the recorded version is skipped with a warning in the task log. The single Record now
  honours the outline width, an outline of 0 fills, and custom channel colours are kept.
- **Viewer — first frame could stay blank until the time slider moved.**
- **Populations — rename keeps highlights and hidden track populations** on cluster, gate and summary
  canvases and in batch movies; the "wait for pop selection" toggle shows on cluster/gate pages.
- **Plots — series axis is sorted by category** (e.g. `MerTK.M2` → `WT.M1` → `WT.M3`), not in image
  order.
- **Task Manager — History rows no longer duplicate** when sorting or toggling History; the list
  scrollbar can be grabbed again.
- **Console — long task log lines wrap** instead of spilling into what looked like new entries.
- **Optical flow — the preview worker no longer spawns duplicates** (`EADDRINUSE`) on every inspect poll.
- **Denoise model details — per-channel models show a Mode row** instead of `[object Object]`.

## [0.2.8] — 2026-09-28

Identity becomes an app-wide primitive (USER_PROFILE_PLAN P1–P6); Kiwi becomes a working cockpit
persisting into the Blackboard; guides catalogue rebuilt (P1–P5); linked brushing end-to-end; one
resize gesture across floating panels.

### Added

- **User profile primitive (USER_PROFILE_PLAN P1–P6).** Launch picker, Preferences modal,
  per-profile `settings.toml` via `/api/profile/settings{,/patch}`, project ownership +
  `POST /api/projects/{claim,unclaim}`.
- **Kiwi cockpit + headless engine.** In-app prompt box, live claims feed, per-claim "Add to
  Kiwi" → Blackboard. Per-profile `CLAUDE_CONFIG_DIR`, ambient-env scrub, single-instance lock,
  eval harness. Capture toggles on the annotate overlay.
- **Guides P1–P5 rebuild.** User + view profile · Kiwi · Blackboard · preprocess /
  cluster-regions / spatial-analysis · correction cockpit.
- **Linked brushing.** Shared `linkedSelection` store; category chips on frequency charts; lasso +
  shift-drag rectangle on boxplot dots. MCP `select_on_plot` + `mark_tracks`/`mark_cells` mirror in.
- **One 8-handle resize** across `FloatingPanel`, `CanvasPanel`, `CanvasSidePanel`.
- **Populations panel** — accordion + opt-in manual-apply.
- **`pixi run doctor`** — fresh-clone / new-worktree audit.
- **MCP** — `seek_viewer`, `open_analysis_board_plot`.
- **DrawSurface** — notes pop-out.

### Changed

- **Profile dirs renamed** — `kiwi-profiles/` → `user-profiles/`, `profiles/` → `view-profiles/`.
  HTTP routes unchanged. **Migration:** dev boxes need a one-time `mv`; no installed user affected.
- **Capture toggles per-profile.** **Migration:** v0.2.7 setting doesn't carry over; next toggle
  seeds the bag.
- **Default profile displayed as `peanut`** (UI relabel; on-disk name unchanged).
- **Lab-log "Ask Claude" removed** — asking is Kiwi now.
- **Kiwi cockpit profile row removed** — `AppProfilePicker` + Preferences own identity.
- **Terminal setup CTA** moves from the lab log to Kiwi → Assistant → Terminal. Viewer pop-out
  `@` (Add-to-Kiwi) moves to a new title row next to the image name.

### Fixed

- **Viewer — trackclust ribbons render for every trackable vn.** The pi-sitemap toggle was a
  no-op on a fresh viewer session and only drew for one vn otherwise; route through
  `pop_df(granularity=:cell)` and widen the client fetch.
- **Viewer — `/api/viewer/seek` accepts string ints** (`"t": "12"` was 400ing).
- **Analysis Tile — plots no longer stretch or overlap; resize handles clear the control overlay.**
- **Guides tour — `tipsEverShown` machine-scoped** so a shared box doesn't replay the first-ever tour.
- **Header icon buttons — spurious anchor underline gone** (`.cc-btn` clears `text-decoration`).

## [0.2.7] — 2026-09-23

Patch release: one fix for installs running over HTTPS (the default since v0.2.5, reachable since
v0.2.6's launcher fix).

### Fixed

- **Connection badge flapping / no live task updates under HTTPS.** The frontend opened its WebSocket
  as a hardcoded `ws://`, so on an `https://` page every handshake failed: the header badge cycled
  Error → Disconnected → Connecting while REST (relative URLs) kept the rest of the app working. With
  the socket down nothing pushed from the backend arrived — task progress, done/failed, the console
  log stream, Blackboard updates — and the 3 s outcome poll never started, so a finished task could
  look "running" until reload. The socket now follows the page scheme (`wss://` under HTTPS). Workaround
  on v0.2.6: turn TLS off in Settings (or `CECELIA_TLS=0`) and restart. (#1189)

## [0.2.6] — 2026-09-22

Four-day heartbeat after v0.2.5. Two threads: the Claude/Blackboard arc reaches its capstone (entry
fingerprints + outcome-biased guardrail retrieval, and plot point-out rolls out across ten families
so a Claude pick lights up the corresponding mark) and the behaviour-cards families land on the
Analysis board. Also: a launcher fix so installs with TLS on by default can actually start the app.

### Added

- **Launcher — HTTPS-default installs can now start the app.** The launcher hardcoded `http://` for
  the health probe and browser open, so with TLS on by default (`config/tls.jl`) the poll never
  succeeded, the 180 s window elapsed, and SIGTERM killed the server before the user reached the app
  (*"Cecelia server did not become ready in time"*). `app.py` now probes HTTPS first (unverified
  context — self-signed loopback cert), falls back to HTTP, and pins the winning URL for the browser
  open and shutdown POST.
- **Blackboard — outcome tagging, guardrails, and fingerprints (MEMORY P1–P5).** Notebook entries
  now carry good/bad outcome tags with a required note that bias future retrieval
  (bad > good > untagged) so past incidents surface before we repeat them; a content fingerprint
  (schema v1) plus a guardrail-retrieval path let the observer detect repeat sessions and pin the
  relevant prior context. The blackboard UI gains status + outcome chips, filters, profile pin, and
  wiki-link resolution (marked inline extension). Session briefing carries memory context
  (newProject flag + profile placeholder body).
- **Behaviour cards — cell / motif / hmmState families shipped on the Analysis board.** One
  card per behaviour, medoid rendering per family (hmm-cards Phase 3: one card per HMM state,
  medoid = state-run). Convention lives in `docs/ANALYSIS.md` → *Behaviour cards*.
- **Bidirectional plot point-out — 10 families adopt.** Store + MCP surface for `point_at_ui` on
  plot marks, then rolled out across ten plot families; TrackScheme, TrackPaths, card families,
  UMAP and gating-scatter subscribe to pick/trackHighlight so a Claude pick lights up the plot
  mark (Slices A + B). Aggregate-plot highlight chip closes Decision 19.
- **`list_plots` MCP registry.** Claude can now enumerate the plots on a board with per-family
  axis meta, prerequisite for cross-plot reasoning (BIDIR PR #8).
- **DrawSurface — thickness, selection, rotate, uniform bbox frame.** The annotation primitive
  gains editing affordances and a consistent bounding box; the pure `drawGeometry.ts` state
  primitive keeps geometry logic UI-free.
- **Plot Frame contract.** Axis-rect Frame adopted across plot families (fixes CVS letterbox)
  including cluster panels (heatmap + HMM); MotifCardsView + GatingStrategyView proxy Frame through.
- **`rename_value_name!` + `/api/images/labels/rename`.** Rename a value_name with matching input
  control and tooltip in `ImageMetadataDialog`.
- **Landscape Z-awareness.** Bidir landscape Phase 6 honors the viewer's 2D/3D mode.
- **Slim landscape on `get_capture`.** The landscape tile bag is compressed on the `get_capture`
  MCP response; `get_capture_landscape_tiles` covers on-demand tile subsets under a marked region.
- **`useCanvasShare` composable.** Share flow extracted and adopted by LayoutCanvas
  (Analysis board), ClusterPlots and GatingPlots.

### Changed

- **`observer` — `get_spatial_stats` split** into `get_region_clusters` + `get_contact_stats`.
  Callers that queried the combined tool need to pick the new one.
- **`get_capture` — hybrid `capturePath` escape hatch added and dropped in the same cycle.** The
  loopback-gated absolute-path field that briefly let a local Claude session `Read` the fat
  `meta.json` alongside the slim response is gone. It shipped mid-cycle to bypass the slim
  transform when a landscape got dense, but slim + `get_capture_landscape_tiles` cover every
  reader task, and a fat-form path re-introduced the exact truncation risk slim was written to
  avoid. Not on any released tag — no on-disk migration needed. If a workflow relied on it, use
  `get_capture_landscape_tiles(project_uid, capture_id, tile_ids=[...])` or `bbox=[x1,y1,x2,y2]`
  for the subset you actually need.
- **Test suite split.** `app/test/runtests.jl` is now pure includes + preamble; individual testsets
  moved into `app/test/suite/*.jl` files (blackboard CRUD, push writer + Kiwi, movie registry,
  overlay author, viewer picks/guards, storage/versions, and ~15 more). Faster to navigate and
  cheaper to run a single area.

### Fixed

- **Viewer — pops-on-zoom re-resolves against current `segPops`.** Zoom-driven pop re-fetch now
  resolves by uid + path so it does not stick to a stale reference.
- **Viewer — per-pop track-eye hides persist across refetches.** Previously flipped back on when
  tracks reloaded.
- **Viewer — per-pop ribbon filters by `track_source`, not just labels.**
- **Bidir — DrawSurface freeform/polygon resize, drag-to-edge, delete overlap** all fixed.
- **`ImageMetadataDialog` — rename input ref inside `v-for` is an array** (previously grabbed the
  wrong element).
- **MCP — `set_blackboard_outcome`** error prose reworded to pass the guarantee ratchet.
- **Motif** — span-broadcast per-track + cards picker + instance crop; notebook requires pops
  selection, drops fictional `/live` default; ribbon helper is UID-free per the shipped-example
  convention.
- **Task console test** — tolerate ±1 s in `dur_since` asserts (timing flake).
- **Lablog / Kiwi** — move `?` to Kiwi header, match blackboard vote icons.

## [0.2.5] — 2026-09-18

Follow-up patch after v0.2.4 focused on the legacy-migrate flow, plus the WebGPU multi-atlas
shader-variants arc (S1–S4), HTTPS-by-default in prod, and a shape-aware import advisor. Also a
large Julia-side refactor sweep (split modules, typed API boundary) that is invisible to a user
but ratcheted by tests.

### Format & default changes — read first

- **Legacy migrate now backfills the label pyramid and rewrites legacy NGFF on the fly.** A newly
  migrated project's label stores are written in the current NGFF layout with a full pyramid.
  Projects migrated before v0.2.5 are unaffected until you re-migrate. Nothing user-visible
  changes, but the on-disk shape does.
- **HTTPS + HTTP/2 are the default in `pixi run prod` and installed builds.** A self-signed cert
  lands automatically; the browser shows a one-time click-through on first launch. Toggle in
  Settings → Diagnostics (or the `CECELIA_TLS` env var). Dev (`pixi run dev`) is unchanged.

### Fixed

- **Legacy migrate — 4D live images no longer crash.** The T-first (TZYX) centroid split errored
  out after the Python side had already succeeded; the split is now shape-aware.
- **Legacy migrate — label store backfilled and rewritten** on migrate; existing legacy NGFF used
  to be read but not upgraded, so gaps showed up downstream.
- **Legacy migrate — register-time legacy source pointers preserved across the meta rewrite** (was
  losing them silently).
- **Legacy migrate — precompile succeeds after aligning the migrate-flow docstrings** with their
  functions.
- **In-app dev-channel update finds `pixi` off `PATH`.** A GUI-launched macOS `.app` inherits a
  stripped environment (`/usr/bin:/bin:/usr/sbin:/sbin`); dev-apply now discovers `pixi` regardless.
- **Dev-channel toggle no longer "sticks" and reports one version** (was drifting between two).
- **Import — the metadata peek reads TIFF via `ome_xml_utils`** (was going around the shared
  reader).
- **Settings — the HTTP protocol pill lives in the Diagnostics grid** now, next to the port/host
  rows it belongs with.
- **Tasks — function picker sorts alphabetically within each category**; copy/reset icons are
  right-aligned in the params heading row.
- **`segment.ridges` — live σ in the vis, corrected ratio, advanced-params collapse, covered by
  CI.**
- **CI smoke test runs over HTTPS** to match the new prod TLS default.

### Added

- **Import — JVM peek fallback for CZI/ND2/OIR/… via bundled bftools.** When the Python-side
  metadata reader can't parse a vendor format, the peek falls back to Java Bio-Formats. Fewer
  "unsupported file" errors on microscope-native formats.
- **Import — shape-aware pyramid-levels advisor + pre-fill.** The import wizard recommends a
  pyramid depth from the image dimensions and pre-fills the field.
- **Viewer — WebGPU multi-atlas shader variants (S1–S4).** The label atlas grows to N — replacing
  the single-atlas ceiling. Per-N shader variants replace the runtime `binding_array` clamp; the
  orphan-brick gate is dropped; per-atlas cache chips + a Debug atlas row are visible from the
  viewer for diagnostics. Ends the MULTI_ATLAS_SHADER_VARIANTS arc.
- **Segmentation — `segment.ridges` task** using Hessian filters.
- **Header — running version chip beside the WS badge.**

### Changed (internal — you shouldn't notice)

- **Big Julia-side split-by-responsibility refactor.** `api/src/routes.jl` (3082 L) into
  `routes/*.jl` families; `app/src/gating/population_manager.jl`, `app/src/tasks/scheduler.jl`,
  `app/src/tasks/chain.jl`, `app/src/tasks/task.jl`, and `app/src/tasks/cleanupImages/af_correct.jl` each
  split into sub-module directories. Segmentation label-store writers collapsed into
  `open_multiscales_for_writing`; per-frame zarr streaming enforced.
- **API — null-safety sweep** across every `_api.jl` handler and `routes/*.jl` family: body reads
  now go through typed `_wstr` / `_wstr_any` / `_wbool` at a shared boundary. Ratcheted by tests.
- **Model / gating / scheduler type tightening** — `img.meta` accessors unified as `meta_int` /
  `meta_float` / `meta_str`; `filter_fun` a `FilterFun` sum type with a `FilterCondition` struct;
  `Population.boolean_op` a `BoolMembership` sum type; `Population.explicit_labels` typed
  `Vector{Int}`; `TaskJob.imgs` a `TaskJobTarget` ADT; `CciaImage.im_channel_names` value type
  tightened; `sockets.jl` WS message dispatch typed via `WsMsgType`.
- **Test suite reorganised into per-topic files under `app/test/suite/`** — same behaviour, easier
  to navigate.

## [0.2.4] — 2026-09-16

Follow-up patch after v0.2.3 hit real-world users. Three unrelated fixes surfaced by one macOS
user working through legacy import + dev-channel upgrade.

### Fixed

- **Legacy migrate — three run-time errors in one flow.** First real end-to-end migrate turned up
  a `shutil.rmtree` race on macOS APFS (Zarr chunk trees with thousands of tiny files hit
  `_rmtree_safe_fd`'s ENOTEMPTY race), a `value_names` → `versioned_keys` typo at three sites in
  `migrateLegacy.jl` that crashed after the Python side succeeded, and a misleading fallback log
  line that blamed Rscript for any Python-side exception. `_rmtree_robust` retries only on
  ENOTEMPTY; the typo is corrected; the message now points at the traceback already streamed
  above.
- **macOS — silent `.app` deaths are now diagnosable.** A `.app` launched from Finder / Dock runs
  headlessly, so an update-time failure (reprovision crash, server crash-loop past `CRASH_LIMIT`)
  showed the user only *"The application 'Cecelia' is not open anymore."* on the next Dock click,
  with no cause anywhere. `Contents/MacOS/cecelia` now redirects the whole session to
  `~/Library/Logs/Cecelia/launcher.log` (kept as `launcher.log.prev` on next launch) — Console.app
  reads from there, so a bad update is a diff away.
- **Dev channel no longer needs system Node.js.** Dev-channel installs (`install.sh --channel dev`)
  and in-app dev-channel apply used to shell out to `npm` directly, so a macOS user without Node
  hit *"npm was not found on PATH"* and could not take a dev update. Both paths now use
  `pixi exec --spec nodejs -- npm …`, which fetches Node into an ephemeral pixi env (~40 MB,
  cached in `~/.cache/pixi/`) — no host Node needed. Precheck now guards on `pixi` instead. Not
  `nodejs` in `pixi.toml` because that would grow every install by ~40 MB and chicken-and-egg its
  own delivery (the frontend build runs before `_apply_pending_update` reprovisions the env).

## [0.2.3] — 2026-09-15

Patch cut so a macOS user with a legacy R/Shiny project can actually import it. Three unrelated
blockers hit in one sitting on the *Migrate legacy project* dialog: a copy-paste hazard, a macOS
`PATH` trap, and a stale file path left behind by an earlier refactor.

### Fixed

- **Legacy migrate — strip quotes around the source path.** macOS Finder's *Copy as Pathname*
  wraps the result in single quotes; the literal `'…'` was then sent to `/api/import/scan-legacy`
  and the folder read as missing. A tiny `cleanPathInput` helper trims + strips one matched pair
  of straight/curly single or double quotes at both dialog call sites (scan + register), covering
  the Finder paste plus Windows double-quote and autocorrect curly quotes.
- **Legacy migrate — find Rscript on macOS.** GUI-launched macOS apps inherit a bare `PATH`
  (`/usr/bin:/bin:/usr/sbin:/sbin`) that omits both the CRAN R.framework and Homebrew, so
  `subprocess.run(['Rscript', ...])` died with `FileNotFoundError: 'Rscript'` even when Terminal
  ran R fine. A new `rscript_bin_path` in `app/src/config.jl` — same shape as `python_bin_path` —
  resolves through the configured path, then `Sys.which`, then the three canonical macOS install
  locations (CRAN framework, Homebrew Apple Silicon, Homebrew Intel), and is wired into both the
  scan route and the `importImages.migrateLegacy` task.
- **Legacy migrate — ship the R helper next to its Python caller.** The
  `python/cecelia = IO library only` refactor moved `read_ccid_rds.R` out from beside
  `legacy_migrate.py`, but the caller still resolved it via `Path(__file__).with_name(...)`.
  Rscript then exited 2 (*cannot open input script*) at first scan. Moved back and a co-location
  test added so the same move-and-forget cannot slip past the suite again.

## [0.2.2] — 2026-09-10

One-day heartbeat after v0.2.1, cut so Mac users can test the segmentation pipeline again:
Cellpose-SAM (v4) is much slower than CUDA on Apple Silicon MPS, so cellpose 3's `cyto2`/`cyto3`
CNNs are revived as an **opt-in Mac-only pixi env** — one click from the model dropdown.
The rest is a week's accumulated correction / viewer / image-strip work merged since v0.2.1.

### Added

- **Cellpose v3 as a Mac-only opt-in.** `[feature.cellpose-v3]` (`osx-arm64` only,
  `cellpose>=3.1,<4`) is a non-default pixi environment — `pixi install` and the app installers
  do NOT install it. Pick `cpsam_v2` on Mac and the model dropdown shows an inline
  **Install cellpose-v3 (~500 MB)** button (`cellposeModelAdvisory`); the button POSTs to
  `/api/system/envs/install`, which shells `pixi install -e cellpose-v3` as a jobs.jl-tracked
  background job and pre-warms cyto2 + cyto3 weights so the first run does not stall on
  cellpose's server. Once installed, cyto2/cyto3 appear in the dropdown; `_run_task` routes them
  to `run_py(..., env = :cellpose_v3)`. Missing env fails LOUDLY with a message pointing at the
  Install button — never a silent fallback to v4 that would return different labels. Silent on
  Linux/Windows (v4 is fast on CUDA). See `docs/SEGMENTATION.md` →
  *Cellpose v3 (Mac-only opt-in)* and `docs/todo/CELLPOSE_V3_OPTIN_PLAN.md`.
- **Correction cockpit — pick highlight** (WIP behind sidebar badge). Cockpit picks outline the
  selected label on the viewer via a shader-mode extension (`pickOutlineLUT` primitive), no new
  layer.
- **Viewer — log-scale contrast slider + density histogram.** The slider reads how the data is
  actually distributed rather than pretending the range is uniform; Auto shrinks the ceiling back
  to the data range instead of clinging to the bit-depth max.
- **Viewer — play-health readout** on the bricks path (dropped the `?playInflight` knob after
  bench12 showed it does not help).
- **Cell Cards — viewer-matched rendering + interactive detail.**
- **Image strip — px sliders** for legend / scale-bar / timestamp; clear-highlight button on the
  viewer's Populations & tracks row.
- **Tasks — Copy from a previous run.** Pull `funParams` from another image without re-typing.
- **Correction — Z-coupling vis-aid** + graduation-cap icon convention for vis-aid buttons.

### Fixed

- **Viewer.** Picker pan-sign matches the shader — was picking the diagonally-opposite cell on a
  panned image; masks whose dims don't fit the open image version are flagged; contrast-slider
  ceiling no longer tracks `hi` downward; Apple Silicon no longer mislabelled as a
  reduced-performance integrated GPU; the "try Chrome" suggestion dropped (Chrome-on-Mac hits
  the same 2048 ceiling).
- **Correction.** Composite runner correctness — `skipDownstream`, `outputValueName`, labels
  axes.
- **Image strip / analysis board.** Pop legend rows keyed on the pop payload's `vn`; analysis
  board image-strip capture parity with the viewer restored.
- **UI.** Emoji fonts appended so ❌ / ⚠️ no longer render as text glyphs; `.ccd-time` uses
  `--cc-radius-xs` instead of a raw `3px`; What's New refetches the update check when the modal
  opens.

### Docs

- `CORRECTION_DIRECT_PLAN.md` added — retire queue-and-apply, adopt direct manipulation.
- P1 amended: shader-mode extension, not a new line-strip layer.
- `SEGMENTATION.md` gains *Cellpose v3 (Mac-only opt-in)*; `SHIPPING.md` updated for the
  two-feature cellpose split.

## [0.2.1] — 2026-09-09

The heartbeat after v0.2.0 — one week, ~105 PRs. The **correction cockpit** is behind a WIP
sidebar badge and stays opt-in; the rest is the accumulated week's work across correction,
denoise, drift/register, viewer, and import.

### Changed

- **`afDriftCorrect` composite is gone.** Chain templates that referenced it will fail to load;
  rebuild the sequence in the chain editor (its two steps live individually). This was the last
  hard-coded correction order in the codebase — every order is now the user's chain-editor choice.
- **`flowRegister` default aggressiveness is now `strong`.** New runs produce a different output
  from the same store; runs before v0.2.1 ran at the old level.
- **Coastal normalise percentile default is `99.9`** (step `0.1`, range capped at `90–99.99`).

### Added

- **Denoise — SUPPORT.** Self-supervised temporal denoiser for photon-limited data —
  `cleanupImages.denoise` task + Model Training page with `kind` selector, per-channel training +
  collapse QC, patience-based early stopping, sub-epoch loss trace + Detail view on the convergence
  plot, pooled per-set channel training + VRAM pre-flight, live temporal-window advisor mirroring
  the run-time refusal. SUPPORT now lives in coastal (vendor tree deleted, called in).
- **Drift & register.** `sitkRigid` estimator + applier for stage rotation; per-Z-plane drift for
  breathing shear; `stackAlign` per-timepoint intra-stack XY alignment; trajectory low-pass to
  kill integer-rounding jitter; `flowRegister` dense per-pixel registration with structural-channel
  passthrough, per-frame post-warp correlation metric, and three-scenario vis aid.
- **Smoothing.** Bilateral (VST) spatial engine + per-z parallelism, polish σ, farneback dense
  flow-warped fusion, `farnebackMaxShiftPx` knob.
- **Correction plan wizard.** Score-band QC layer (photon-limited + sparsity metrics at import),
  card recommender + mount-to-chain, `plan.json` sidecar with saturation fingerprint, W2/W3/W5
  cards, launcher chip in TaskRunner bar, downstream-artefact staleness surface, non-measurement
  obs carried across `correct_measures`.
- **Correction cockpit (WIP, behind sidebar badge).** Panel + accordion, label-correction engine
  + journal + QC, `segment.correct` task + Python runner, frontend `labelCorrection` queue,
  Labels mode wiring, Review pager + `label.split`, chip strip + clear, image-face card picker,
  C-Resonance denoise seeds.
- **Cell Cards.** Headless pipeline + `/api/cell_cards`, `CellCardsView` + `StripCell` in
  `CLUSTER_PANELS`, popType picked from the plot.
- **Browser viewer.** Auto-fall-back to bricks (or flat) on OOM + dismissable error chip; 3D
  orientation gizmo with zoom readout; tunable auto contrast + reset-to-bit-range; track-id
  highlight + centre-camera-on-cell primitives; same-store label rewrites invalidate on the same
  rev channel; sidebar Viewer launcher (eye icon).
- **Import.** ImageJ-style series picker for multi-series LIF files, LIF pre-probe + one-shot
  hint, `DeltaT` fallback (sidecar median of frame diffs).
- **Tasks.** Cluster-tracks multi-VN support + pop-picker compat advisory, Task Manager Date
  column when History is on, generic param validator (one source of truth for form-time
  advisories), reset-to-defaults button on the params form, bounded history-row log slice.
- **UI / installer.** Dev-channel toggle + revert in Settings → Software, Call for Datasets
  modal + header entry, guided tour + walkthroughs for the correction/model surfaces, icon
  legend refresh, feijoa desktop-launcher icon, track-scheme untracked lane + `points.add` +
  timeline keybindings.

### Fixed

- **Viewer.** OOM-flag TDZ guard; silent-OOM pump scoped to the flat renderer; stale-renderer
  error suppressed during `loadVersion`; tile map dropped on store-identity change; stale
  persisted image version pruned on re-import and on delete; popup viewer follows server active
  version; slab HTTP cache invalidated on same-store rewrites; `visibleRegion` aligned with the
  L0-pixel `camera.center` convention; colour-by dropdown / live-preview row read `openImageUid`
  not the retired napari field; frame cache auto-invalidates when a task finishes; Auto-brick
  classification + mode-toggle renderer swap unstuck; brick renderer OOM init race (#872).
- **Gating.** `project_gate` no longer densifies polygon corners; axis stops resetting on
  task-done; trackclust pop chips populate; `pageVn` accepted as vn identifier in ckey;
  `/channels` for `trackclust` prefers a tracked vn that has a clustering run — cluster
  PopulationManager stops going empty when the resolved tracked vn has no runs (#876).
- **Import.** `DeltaT` recovered from sidecar median on bf2raw imports; `ImageTable` renders
  `s` with a space (#875).
- **Tasks / picker.** Falls back to the vault manifest when the picker's per-project record is
  empty; strips `.pt` from `denoiseModels` option values; one lookup for coastal + denoise models
  (bare stem OR `.pt`); Model Vault kind persisted so denoise picks survive navigation; training
  plot recovers from stale term list on vault-kind switch.
- **Whiteboard.** New chain can save empty; throttle next to pool picker.
- **`git_probe`.** No longer spawns git without a `.git` — pops the macOS CLT installer (#874).
- **`cropImage`.** Resolves slice bounds against source shape.
- **Metadata.** `outputValueName` only enriched for image-writing tasks; resolves via
  `_spec_output_value_name` too. Version lineage in `ImageMetadataDialog`.
- **Movie compare.** Per-cell `max_px` scaled up to each cell's native size.
- **`SeriesPickerModal`.** Uses `--cc-surface-2` and `cc-empty` scenario.

### Docs

- README compact rewrite with a *What Cecelia does* figure + a dev-workflow figure.
- `CORRECTION_QC_PLAN.md` open questions resolved (Q-C3, Q-C4, Q-C6/C7, Q-C8, Q-P3;
  W4/W6 retired).
- Cell cards board-plot InteractiveView plan; SimpleITK opportunity audit + parked plans;
  flow-register plan.

## [0.2.0] — 2026-09-01

~150 PRs since `v0.1.3`. Two changes affect existing work — read those first.

### Removed — napari  ⚠️ retirement

- **napari is gone.** The WebGPU browser viewer covers everything napari did: 2D/3D, mask outlines,
  overlay layers, task previews, animations, movie recording, picking, cursor-zoom, projection toggle,
  linked brushing. The napari bridge (`:7655`), the `pixi run napari` task, the `[napari]` config
  block, and `CECELIA_NAPARI_DISCRETE_GPU` are all gone.
- **Nothing on disk changes.** Saved LUTs, palettes, and overlay props load unchanged.

### Changed — Cellpose 4  ⚠️ breaking

- Pin moved to `cellpose>=4.2` (Cellpose-SAM, `cpsam_v2` — weights ~1.2 GB fetched on first use;
  `CELLPOSE_LOCAL_MODELS_PATH` to pre-seed).
- `cyto2` / `cyto3` / `cyto` / `nuclei` are refused rather than silently substituted with `cpsam_v2`.
  Custom v3 checkpoints must be retrained; the shared `ceceliaModels` set (all v3, including
  `ccia.fluo`) is no longer fetched by the installers.
- **Cellpose denoising removed.** Use `cleanupImages.smooth` (~30× faster, fewer merged cells; see
  `docs/todo/SEG_QUALITY_PLAN.md`). Existing `cpCorrected` variants stay readable. Deblur and upsample
  are gone with it.
- For dim / moving / 3D data prefer `segment.coastal` — Cellpose-SAM measured 0% QC-pass on an
  intravital movie where tuned `cyto2` reached 13.4%.

### Added

- **Browser viewer parity** — brick renderer + octree, task-preview overlays, mask outlines,
  animations & movie recording, picking, cursor-zoom, projection toggle, point border/outline.
- **Per-pop track-layer rows** in the viewer's Tracks section — each ribbon-eligible pop shows and
  toggles on its own row.
- **Plugin contribution model** — user drop-in tasks under `<config_dir>/modules/` (see
  `docs/CUSTOM_MODULES.md`); ccia-example plugins publishable to their own repos.
- **Workflow recipes** — "what are you trying to do?" sequences of guides with a reason per step, in
  the guide picker.
- **Measure groups** on the Analysis board and a **cohort split** for the two track plots (`paths`,
  `diagnostics`) — treatments and populations side by side, driven by the board's own compare rail.
- **Boolean populations** in the population manager.
- **Task Manager pop-out window** with a history toggle.
- **Flow-training in seconds** — temporal spans (`5,10,20,40 s`) resolved per-movie onto frame lags;
  models declare the frame rate they need and refuse coarser movies rather than reshaping silently.
- **Movie recording follows the viewer** — plane, canvas size and crop rectangle are all honoured
  across every record path (one-shot, keyframe, compare grid), so a zoomed / cropped view records at
  that view rather than the whole image.
- **Stable population UIDs** — `Population.uid` + `PopulationMap.uid_index`; path stays the display
  identity, UID is what outside tables and provenance can reference across rename/move.
- **Batch-movie generation** — pick which segmentation's pop tree to draw from (was locked to the
  first image's first `labels` entry), plus a schematic overlay preview and multi-source track
  composition (per-segmentation visibility + colour).
- **Preprocessing module** — new page with six tasks (Z/T projection, XY bin, Z isotropic resample,
  flip, dtype) behind a generic `imagePicker`; crop cuts over to it.
- **Staining-cycle registration** (`register`) — port of the R version's cross-cycle image
  registration, feature-gated as *Coming soon* while it lands.
- **Track-property gating shipped end-to-end** — the `track` pop_type is wired from the per-track
  store through the API to a Tracking-module canvas and to ribbon rendering in the viewer.

### Changed

- **Flow training form** — one chip row per span (`4 · 60s`), coarsest-movie anchor, shared 0–4
  loss-weight range. Flow-boundary weight now sits beside the foreground blur in model details.
- **AF correction** — bleedthrough unmixed before the dominance weight; per-channel-pair *Different
  cell types* switch (default on).
- **Store layout** — chunk keys are always nested; the flat variant is gone. Existing stores still
  open.
- **`hasTracks` on pop payloads** — flow gates over cells that were later tracked qualify as
  ribbon-drawable in the viewer and the movie compositor. The master toggle formerly labelled
  *"gated tracks"* is now called *"cell tracks"* to distinguish it from the strict track-poptype
  case (per-track gating of track measures).
- **Movie compositor title-card** names every ribbon the frame actually draws — the legend was
  reading *"points"* while the frame drew a ribbon.
- **Batch-movie panel** — busy banner removed (runner already reports the same events); overlay row
  tightened so the tail slider matches the size slider's width.
- **`pop_df(pop_type="track"|"trackclust", granularity=:cell, centroids=…)`** now returns coordinates
  (was empty for gated / clustered tracks).
- **Brick renderer** — mode-aware auto-picks per view, atlas sizer uses the whole budget, LRU
  protects `boundT` bricks; prefetch depth capped by atlas capacity; two-tier inflight cap.
- **editImages / cleanup tasks** stream progress, land a task-effect line, and carry image attributes
  forward through the pipeline.
- **Smooth** — temporal-param guards run per-image, not per-task, so a mixed-rate cohort is validated
  against the movie it will actually run on.

### Fixed

- Two-pass segmentation preview now matches the run — filtering + object counts reflect the merge
  order, not the per-group order.
- Viewer z-plane slider follows the drag through the same 120 ms scheduler as shift+wheel.
- Coastal `Match durations (seconds)` fed motion channels in the wrong order (`mag_16` before
  `mag_2`) — re-run anything trained on it. A movie too coarse for the model is now refused.
- Flow preview channel set matches the run under `Match durations`.
- Chain-node param validation now honours a `showIf` default when the referenced key is absent.
- Guide picker no longer opens with a phantom *"1 missing"* warning, and no longer adopts someone
  else's run as yours. *"Wait again"* really waits for the next run.
- Guides that point at a page via its sidebar row now warn correctly when a view profile hides it.
- Gating page remembers the last-picked segmentation per (popType, image); *Show defining plot*
  retunes the active scatter panel instead of stacking a new one on every click.
- Gating panel watches are guarded on `popType` — mounting the Track page no longer resets the Gate
  page's persisted axes.
- Sequential btrack runs on the same segmentation no longer overwrite each other's `track_id` —
  `_write_back` is provenance-aware and keyed on pop UID (running `/CD169-/fragments` after
  `/CD169-/cells` used to NaN out the cells' `track_id`).
- Batch-movie overlay config — `showTracks` now actually pushes ribbons rather than silently
  turning into `all-tracks`, and `showPops` overrides the all-tracks fill.
- Brick renderer — atlas thrash on repeat scrubs (LRU protects `boundT`), Z-edge padding, residency
  map layout + column cap (3–4 max), stale-`t` inflight fetches aborted on frontier change,
  multi-level brick fixes (`VJy1Nx` repro), `brickZ` clamped to `meta.nZ`.
- `has_tracks` fires only for the pop that authored the row — a later re-track can't retroactively
  flip an unrelated pop's ribbon eligibility.
- Sequential re-tracks on the same segmentation are refused when they would overwrite another pop's
  rows (conflict detector); deleted pop UIDs are retired so they can never be reissued; orphan
  `track_source` rows are swept against the live UID set.

## [0.1.3] — 2026-08-15

41 pull requests since `v0.1.2`. Still `0.1.x`.

**Read the first three sections before re-opening old work.** Several changes correct results rather
than add anything: autofluorescence correction could erase a channel, asking for one segmentation
could return another's cells, and the store layout `v0.1.1` announced is reversed. Anything derived
from those paths should be re-checked, and one class of saved canvas layout does not survive the
upgrade.

### Changed — autofluorescence correction

- **AF correction could erase a channel.** Where one channel leaks into another, the leak was removed
  by the *dominance weight*, which scales rather than subtracts, so every voxel carrying both channels
  read as the brighter one's. Measured on `WIaUjL/p6t4mC` (CH3 leaking 2.3% into CH2, ~7x brighter above
  background): corrected CH2 came out 98-99% zero, and segmenting it found the residue at the bright CH3
  spots — i.e. it found CH3. The preview was faithful throughout; the correction under it was broken.
  Bleedthrough is now unmixed as an amount *before* the weight, and a channel identified as a leak
  source is dropped from the weight's denominator. **Anything AF-corrected before this is wrong, along
  with what was derived from it** (#555).
- **The bleedthrough coefficient is estimated per channel combination, and which estimator is right is
  a question about the specimen.** Each combination carries a **Different cell types** switch, on by
  default: on → the total slope (with nothing co-labelled, the whole proportional relationship is leak);
  off → the lower envelope. The previous release used the envelope for everything, which under-corrected
  mutually exclusive reporters (0.0248 where the slope gives 0.113). The default's cost, tested: a
  genuinely co-labelled experiment left on it over-subtracts (+80% on synthetic co-positive data) (#559).
- AF correction reports real progress instead of one number for the whole long stage (#559).

### Changed — store format

- **Chunk keys are always nested now; the flat layout is removed.** A flat-keyed store conforms to no
  published OME-NGFF version — nested storage is what NGFF 0.2 introduced, so flat keys are 0.1
  *storage* under the 0.4-shaped metadata written beside them, which is why bioformats2raw stamped `0.1`
  on such imports while our own writers stamped `0.4`. This reverses the default `v0.1.1` announced.
  Re-measured, flat saved ~5% on a real 3.5 GB movie (not the ~14% its 81 MB fixture suggested) at
  identical read time (#551).
- **Reading is untouched — every existing store still opens and nothing needs re-importing.** The
  separator is self-describing (v2 `.zarray` `dimension_separator`, v3 `chunk_key_encoding`). Settings →
  Storage still chooses the layout, now between **zarr v2 · nested keys** and **zarr v3 · sharded**.
- **Derived stores no longer inherit the separator**, so a correction of a legacy flat image comes out
  nested; the zarr *format* is still inherited. Flat stores already on disk keep claiming NGFF 0.4, and
  there is no converter — `rechunk_zarr.py` preserves a store's layout — so a re-import is the only fix
  if that label matters.

### Changed — segmentation results

- **Asking for one segmentation could return another's cells.** `pop_df` with `pop_type="labels"`
  ignored the requested populations entirely and always read the image's **active** segmentation, so on
  a two-segmentation image a request for `Neutrophil` returned `Tcell`'s cells — the wrong data under
  the right label, with no error. Comparing two label sets was not expressible at all. The value_name
  prefix now selects the segmentation, several pool in one call, and a value_name absent on a given
  image is skipped rather than raising. **This is shared code, so it reaches anything reading raw
  segmentation output, not only the QC plot it was found in** (#564).
- **A fresh 3D segmentation stitches its z-planes.** Both segmentation tasks shipped
  `stitchThreshold: 0.0` in the model-group default — the row that seeds a new task — so a new 3D run
  segmented each plane independently while the Advanced spec said 0.2. **Only new tasks change; a saved
  task keeps its stored value** (#553).
- **Segmentation honours the valid box on Y and X**, not just Z, so padded regions introduced by drift
  correction are no longer segmented (#567).
- **Every image-version picker now says when a run would read a version the image is not on.** Segmenting
  `WIaUjL/p6t4mC` on `default` (512×512 raw import) while it was active on `afCorrected` (605×617, the
  drift-corrected canvas) reported **done**, banked 92 374 cells, and laid a 512×512 label store over a
  605×617 image — every cell displaced in XY, with nothing in the app saying the run and the view
  disagreed. The picker now warns, names the active version, and stays silent when only one version
  exists (#575).
- **Smoothing offers `gated` as a third temporal statistic**, preserving sharpness where the median
  smears moving cells: 45% of noise removed at punctum amplitude and motion sharpness 1.00/1.01, against
  0.85/0.91 for `median(5)`. `median` stays the default — `gated` is measured on 30 s intravital data
  only, costs ~0.12 s/plane, and the photon-limited case the task was built for is untested with it (#554).
- Optical-flow training handles a whole set — ragged pool, bounded memory, cropping, z-spacing (#549).

### Changed — saved state and on-disk layout

- **The module summary canvas is scoped to the set, not to whichever image was first in the selection.**
  The old key tied both the saved layout and what got plotted to the first ticked image, so re-ticking
  silently swapped the canvas for a different image's plots, and ticking five images showed one.
  `compareMode` now seeds to **per-image**. **Saved module-page layouts from earlier versions are not
  ported** — there is no honest merge from N per-image layouts into one, so each set starts from an
  empty canvas. The stale entries stay on disk, unread. Gating canvases remain per (image, value_name),
  because a gate does belong to one image (#568).
- **The task run log records a run twice — at start and at finish — so a killed run leaves a trace.**
  It was append-on-finish and skipped `:cancelled`, which is also how a task ends when its process is
  killed, so 22 minutes of GPU segmentation could end with nothing written down anywhere. A new
  `running` status means "started, outcome not yet known" (#574).
- **Per-image task subdirectories are created only once something writes to them.** Ten directories were
  pre-created for every image; six of them (`populations`, `stats`, `shapes`, `models`, `out`, `cl`) were
  empty on all 30 images in the dev projects dir and have no writer anywhere in the codebase (#579).

### Changed — what the pickers call the centroid columns

- **The centroid columns are named by what they are.** Every picker offering a data column showed the
  raw `.h5ad` name, so the axis you gate on for position read `centroid_x` and the one that splits a
  movie into timepoints — the first thing you meet on the segmentation-QC plot — read `centroid_t`.
  They now read **X / Y / Z position** and **Time**, in the gate axis pickers and their plot titles, the
  pair-grid measure list, and the summary "Split by" and heatmap "Category" menus. A time axis that
  could not be converted to seconds says `Time (frames)` rather than naming the column (#583).
- **Display only** — the stored column, CSV exports and the REPL keep `centroid_x`, and saved plot
  settings keep working, since they record the column and not its label. This is the same split that
  already showed intensity columns under their channel names.

### Added

- **A detached task runner** (dev only, off by default). Tasks and chains run in a second process, so a
  backend restart no longer kills work in flight: Restart leaves it running, Quit takes it. It keeps the
  code it started with and flags "old code" with the commit when behind (#543).
- **Floating panels maximise**, by button or by double-clicking the header — the Viewer controls and the
  Lab log fill the width and everything below the app header. Drag and resize are inert while maximised,
  and the panel's own position and size are kept, so restoring puts it back where it was (#584).
- **Output names are a first-class control, and pick their settings back up.** Re-running a segmentation
  as `Tcell` when the last run was `Neutrophil` meant retyping the output name and every model parameter.
  A new `SuggestInput` opens on focus showing the names already in use and narrows as you type — for
  output names, image-attribute values and movie tags — and choosing one restores that name's parameters.
  Existing projects are covered by falling back to `runlog.json`, which has always recorded each run's
  params (#573).
- **Sets can be renamed**, with one duplicate-name guard behind every path that names a set — including
  the REPL. This also fixes `copyImage` creating a second set with an identical name instead of reusing
  the existing one (#563).
- **Plots facet by image.** `Facet by` — None / Image / Series — replaces the on/off toggle; the
  time-series chart could not facet at all, so five images × two segmentations was ten overlaid curves on
  one axis. A chart that cannot honour the setting now says so instead of silently ignoring it (#569).
- **`find_object` resolves a uid to its project in one call**, so a uid quoted in a note or a filename no
  longer means listing every project until one matches (#571).
- **The observer briefs its own session** — the MCP server describes what it can do, so the in-app prompt
  is one line; boards can compare by attribute (#546).
- **"Close all" on every plot canvas**, armed before firing, scoped to the canvas's current key (#566).
- Movie comparisons can be **wrapped into a grid** — four movies as 2x2 instead of a wide strip (#558).
- Optical-flow plots export their contact sheets (#562).
- Task parameter options can carry a note, and the smoothing methods explain what each is for (#556).
- The task console shows which project each row belongs to (#547).
- Imaris `.ims` import repairs soft-linked sources and recovers the frame interval (#548).

### Fixed

- **A floating panel dragged too far up could not be brought back.** The Viewer controls and the Lab log
  are held above the app content, but the app header sits above *them* — so a panel dragged over it lost
  not just its visibility but its pointer events, starting with its own header, which is the only handle
  it can be dragged by. The position was clamped to the top of the window rather than to the bottom of
  the header, in both of the two places that clamped it. **A panel already stuck this way comes back on
  its own** the next time the app loads (#584).
- **Quit, Ctrl-C and `pixi run stop` now actually stop the app.** Four separate pieces of Julia 1.12
  signal/exit behaviour meant stopping left processes running behind hundreds of lines of backtrace that
  read like a crash: `exit()` segfaulted with a worker mid-compile and the supervisor read the fault as a
  crash and **relaunched the app you had just quit**; a SIGTERM did not stop a process whose threads were
  not at a safepoint, while `pixi run stop` printed "stopped" regardless; Ctrl-C left the task runner
  orphaned on :7657 every time. The backend now runs detached and is asked to stop first, escalating only
  if ignored, and the 18 per-OS shell one-liners behind `stop` are one tested Julia file (#580).
- **Task state survives a backend restart.** The image-table badge picked whichever run sat first in an
  array rather than rolling up an image's runs; a run that started while the socket was down stayed
  Queued forever; and the task log came back truncated because the backfill was skipped for any row that
  already had lines. A **Reload log from disk** button reads a run whole (#577).
- **Killing an already-finished process segfaulted the server** — the pid came from a raw libuv call that
  dereferences null once a process is reaped, which is the common case when cancelling a task whose
  Python just exited, and a segfault is not catchable. The supervisors now also relaunch the backend
  after a crash instead of treating it as a quit, leaving the runner and viewer for the fresh server to
  adopt (#560).
- **Component output is no longer discarded.** `run(cmd; wait = false)` swallows both streams to
  devnull, so the napari bridge, the preview worker, the task runner and Vite were writing to nowhere —
  not the console, not the terminal. Every component now logs onto one rail (#572).
- **The segmentation QC plot's per-timepoint view was unreachable**, and three further defects kept it
  dark without erroring: the time axis was never offered (the spec named a column renamed long ago), the
  trend line drew negative counts where LOESS overshot a cliff, and the count axis still read `count`
  with Fraction on. The x axis now reads `Time (s)`, converted per image, and stays in frames when the
  interval is unknown rather than assuming 1 s (#564).
- A task's progress frames could write into a project that was not its own (#550).
- The live task preview is keyed by the output label name, not the input version (#552).
- A parameter load that did not happen no longer resets the form to defaults (#559).
- QC findings say which task raised them (#561).
- An exported SVG references its raster with `xlink:href`, which SVG 1.1 renderers read (#562).
- The padded-skip spans are reported per timepoint in the log, which is what they always were — the
  message just printed frame 0's numbers once. Log only; nothing segments differently (#570).

### Performance

- **Segmentation measurement was `O(cells × volume)`.** `_extended_3d_measures` ran marching cubes over
  the entire label volume once per cell, which scales the wrong way twice. On `WIaUjL/p6t4mC`,
  measurement was two-thirds of a `segment.cellposeMeasure` run: 100 253 cells took a projected 3.0 h
  against 10 min for 5 216. Meshes now come from the shared `mesh_utils.build_label_meshes` — the slow
  copy was the duplicate. **60.32 s → 1.94 s per timepoint (31x); that image's measureLabels 3.0 h →
  5.8 min**, with all 21 columns bit-identical over 719 real cells (#567).
- **The optical-flow module's plots answer the t and z sliders about 3x faster.** Nudging a slider on
  the flow-metrics sheet or the model-probability map took ~3.1 s to redraw and sent a 7.3 MB reply;
  it is now ~1.0 s and 3.6 MB, measured on a 181-frame 4-channel movie at the default 512 px crop.
  Two causes, both pure overhead: the temporal window the metrics are built from was read one frame
  at a time through a lazy array handle, which rebuilt a task graph per frame (12x slower than
  reading the same pixels directly), and each plane's colour map was expanded to full RGB before the
  PNG was encoded rather than being written as the PNG's own palette. The pictures are unchanged —
  byte-identical once decoded. The coastal segmentation preview read its window the same way and got
  the same fix (#565).
- Gated smoothing is 3.8x faster: one gate for all channels, which it had to be anyway since the AF
  weight is a cross-channel ratio (#557).

### Internal

- Both task lists render through `SelectionTable`, the canonical list, instead of two independently
  hand-rolled ones that shared no markup, selection idiom or selection colour (#576, #578).
- The pre-release bundle rehearsal (`scripts/bundle_check.sh --launch`) no longer hangs after it
  passes. It sent one SIGTERM to the server it had started and then waited indefinitely, which a Julia
  process mid-compile ignores — 64 minutes of wall clock for 69 seconds of work. It now uses the same
  escalating port-kill the rest of the app does (#582).

## [0.1.2] — 2026-08-13

A fix release. Fresh installs of `v0.1.1` did not launch — if you hit
`pluto/sysimage_stamp.jl not found`, this is the fix. Update in the app, or re-run the installer.

### Fixed

- **The release bundle was missing three directories the app loads at runtime**, so every stable
  install failed on first launch: the API server reads a file from `pluto/` while starting up, and
  `preview/` (task preview) and `mcp/` (the AI observer) were absent by the same gap, failing more
  quietly. The `dev` channel was never affected, which is why it took an install to find (#540).
  Reported by @lxfhfut, with the cause and the fix.
- **Packaged launches no longer print `fatal: not a git repository`** to the console. The dev
  diagnostics probe git on startup; in an installed app there is no repository to find, and the
  failure was harmless but read like a broken install.
- **Smoothing reports progress while it runs.** It stood at 50% through the whole streaming stage —
  the long one — and now advances per z-plane.
- **The daily lab-log digest no longer calls a task failed when a later re-run succeeded.** A day
  where four images failed and were all re-run successfully was headed ❌ *"4 failed"*; it now
  reports where the day left each image, and notes the retry separately.

## [0.1.1] — 2026-08-13

60 pull requests since `v0.1.0`. Still `0.1.x` deliberately — this is the framework's first iteration
and it is still finding its shape, so the minor bump waits for it to settle rather than for the next
substantial change.

Two sections lead because they are the only parts a user can act on wrongly: the **store format**, and
**how images are corrected and segmented**. Everything else is additive.

### Changed — store format (read this first)

- **Zarr v3 / OME-NGFF 0.5 stores can now be written.** Opt-in and **not** the default: the default
  stays flat-key v2, chosen from a measured storage-vs-access table in Settings → Storage (v3 costs
  ~14% less on disk and reads ~40% slower). Import picks the format and **every derived store inherits
  it**; there is no converter.
- **A store written as v3 cannot be opened by `v0.1.0`.** v3 *reading* landed in this same cycle, so an
  older install has no reader for it. Nothing forces the choice, but it is a one-way door per store.
- **New imports are little-endian** (`<u2` rather than `>u2`), following bioformats2raw 0.12 — which
  retires the byte-order class of bug entirely. Existing stores are untouched and still read correctly.
- **The NGFF version is now stamped** on the stores we write. Anything written before this has none,
  which is why the metadata modal reports it per stored version.
- Chunk-key separator and shard depth are import settings, inherited by derived stores like the format.

### Changed — drift correction and segmentation (read this second)

- **Drift correction has a new default estimator, `multiLag`, and it produces a different trajectory
  than `v0.1.0` did.** It estimates from redundant frame pairs rather than chaining frame-to-frame, so
  an error in one pair no longer propagates through the rest of the movie. Re-running a correction you
  already ran will not reproduce the old result — it should be a better one, but it is not the same
  one. On the drifting test movie: 105.0 s → 56.1 s and the padded canvas 9.21× → 3.51×. On a clean
  movie the difference is small (42.4 s → 39.8 s, 1.05× → 1.02×). The previous chain algorithm remains
  selectable.
- **Segmentation now skips the empty z planes a drift correction padded in**, and the valid box
  survives smoothing and correction rather than being dropped or widened to the union over frames — so
  the saving is reachable from the version people actually segment. Measured across 17 corrected
  stores here: ~24% of plane-frames skipped, range 3.1–55.6%. Those figures describe **this machine's
  data**, not the feature.
- **Every Python task now runs with a bounded BLAS thread pool** (4 threads, set by the launcher).
  Uncapped, a single drift task took every core on a 32-core box, so concurrent tasks fought each
  other: four together went 309.7 s → 70.7 s, and one alone 56.3 s → 31.8 s, with an **identical**
  residual at every setting. This is pure overhead removed, not accuracy traded.
- **The Import page is now Manage images.** It hosts add/copy/move/delete and export alongside the
  import tasks, so the old name described a third of it.

### Added

- **Movies are a managed collection, not a directory listing** — a per-project registry under
  `settings/` (so it travels with a `.ccbundle`), an in-app player, star / tags / rename / delete and
  bulk actions on a checked selection, and a sortable, resizable, collapsible list. A movie banks the
  config that produced it, so it can be **reopened for editing on the page that made it**.
- **The movie list shows its source image** — channel and attribute columns behind a Details toggle,
  with the image table's attribute filter (now one shared control, `AttrFilterPanel`).
- **Side-by-side comparison movies** — image versions across the columns × segmentation masks down the
  rows, recorded one pass per cell and composed into one file.
- Movie options throughout: explicit output size, frame range, title cards, mask outline width,
  filename suffix and attribute-based naming, and recording on the task rail with progress + cancel.
- **The Animation page picks its own image**, having become a proper module page.
- **A LabArchives notebook can be linked to a project.** The person analysing the images is often not
  the one who ran the experiment, and the design — cohort, protocol, the question being asked — lives
  in a lab notebook nothing here could see. Cecelia never talks to LabArchives and deliberately never
  learns how: Claude reads it through the user's own authenticated session and hands over a summary,
  which is cached beside the data and carried into the next session's briefing and the GUI.
- **Export an image version as OME-TIFF**, for the people who render figures in Imaris and cannot read
  a zarr store. The point is the calibration, not the file: `PhysicalSizeX/Y/Z` with units,
  `TimeIncrement` and channel names are written from `ccid.json` — the authoritative copy — and an
  unknown size is **omitted rather than defaulted to 1.0**. The old route (OME-TIFF → ImageJ → plain
  TIFF → converter) silently lost Z spacing, because a plain TIFF has nowhere to record it.
- **In-app guides** — bubble walkthroughs of the basics, on your own data, from a compass in the
  header. A guide points and observes; it never clicks, selects or runs anything. Prerequisites are
  checked live and shown before you start, never enforced. There is also an orientation tour of the app
  itself, which starts once on a first launch, and GitHub / Zulip links beside the compass.
- **Optical-flow segmentation** — a training task, a model vault page, and a preview backend. **Early
  and still moving**: it ships here because the import and correction changes above should not wait
  for it, not because it is finished.
- The HMM state-frequency and transition-matrix plots **discover their measures from the data** instead
  of offering a hardcoded `movement` suffix.
- **The MCP observer can author analysis boards** (add-only; the user keeps them) and **design chain
  templates it cannot run**, and it can see image attributes and existing boards.
- Chain whiteboard: automatic layout for a DAG with no saved positions, plus a Tidy button.
- Gates are positioned in µm, through one pixel scale.

### Fixed

- The Movies page rendered blank (a temporal-dead-zone throw in setup), and the detector gap that let
  it through is closed.
- The analysis board re-rendered itself to Vue's recursion limit; a client reloaded its own write on
  every autosave; the read-back could not tell two boards apart. Boards are now versioned so two tabs
  stop clobbering each other.
- Skeletons vanished from a recording exactly like masks did, and a mask's outline width did not reach
  napari — so recordings came out filled.
- The mp4 writer leaked a staged `.tmp.mp4` on a failed or cancelled render.
- Movie title cards rendered every non-ASCII character as a box.
- A re-import reverted renamed channels; the import chunk-size parameter was wired to nothing.
- **The Metadata panel's "Original path" regex read the wrong path** — it fed the *converted* store
  name (`ccidImage.ome.zarr`), identical on every image, so the option could never do what it exists
  for. It now reads the recorded source location, and the builder gained a `/ folder` separator,
  2nd/3rd-last field positions (an absolute path has a variable number of leading folders, so counting
  from the start is useless), and a `strip extension` that applies only to the last field — applied to
  a `2026.07.16` date folder it had matched nothing at all.
- Column widths in `SelectionTable` were squeezed below what was specified while the frozen-column
  offsets were computed from the specified values, so sticky columns sat misaligned — visible on the
  Movies table once the Details columns ran past the panel.
- **Copying a corrected image version could lose every channel name.** Channel names are usually
  registered only under `default` while a processed version carries none of its own, and the copy read
  the version's own field with no fallback — so the copy came out with no names at all.
- **`segment.coastal` died at the first timepoint** on any drift-corrected image once the padded-plane
  skip landed: the tile was narrowed to the valid z range but the temporal window was still read at
  full depth, and the mask came back the wrong shape.
- **The flow-metrics panel worked on exactly one image** and failed everywhere else with `message too
  large`. Not the image — a websocket frame cap nobody had set on the Julia side, where the default is
  16 MiB and a whole-frame reply is ~36 MB. One cap now covers all four ends of the napari and preview
  legs, which removes the same latent failure from the AF and segmentation previews over a large view.
  The panel also renders a **centred crop** (512 px by default, 256/512/768 selectable) rather than the
  whole frame — a crop, not a downsample, because the panel's claim is that these are the planes a run
  is actually fed.
- The guide picker declared "needs a tracked image" for projects migrated from the R version — it
  scanned the run log, which records what *this app executed*, instead of asking what tracks are on
  disk. Same substitution as the earlier "no imported images" report.
- The IoU hot path in the label-matching code, and a `testTasks` name that no longer described it.

### Infrastructure

- **Release notes now come from `CHANGELOG.md`.** They used to be GitHub's auto-generated pull-request
  list — which is also what the in-app What's New modal rendered, so the app's answer to "what
  changed" was a list of branch names. This section is what you are reading in both places.
- The notebook table takes the shared resize path (drag-to-resize, persisted widths, a reset).
- One write-behind autosave helper for the three stores that each had their own, `rafCoalesce` for
  paint-rate work, and a written-down coalescing rule with detectors for the two ways it breaks.
- Three more canonical-helper bypasses fixed, with detectors for the two that keep recurring: reading a
  versioned field without its active-version fallback, and treating `exitcode == 0` as success for a
  process that was signal-killed.
- The first-use hint callouts on module pages are gone. Three of them asserted a prerequisite, which is
  a question the app can answer live and a static sentence gets wrong for the user who already met it.

## [0.1.0] — 2026-08-05

**The first plain release.** Everything before this was an `-rcN` snapshot; nine of them never
converged, and because Julia sorts an `rc10` prerelease *below* `rc9` as a string, no further rc could
have reached an installed client at all. This tag ends that: it outranks every prerelease, and
`releases/latest` resolves for the first time.

498 commits since `v0.1.0-rc9`. Highlights:

### Added
- **Statistics on summary plots** — between-group hypothesis tests (Mann-Whitney / Kruskal-Wallis by
  default, t/ANOVA opt-in), Prism-parity brackets with p-value labels, Compact Letter Display as
  hoverable HTML overlays that survive PDF/PNG/SVG export, a Compare-groups toggle, which test `auto`
  picked, a sibling `{name}.stats.csv` per plot, and raw+stats zipped into one download.
- **Task preview** — a resident worker (`:7656`) runs a task's *own* compute over the visible region so
  parameters can be judged before a full run. Previewability is a declared task trait; re-previews are
  debounced on view change with a visible state, contrast windows survive moving T/Z, corrected
  channels keep their original's name and colour, and a failure says why somewhere readable.
- **Branching / skeleton analysis** (`segment.branching`) — skeleton extraction, a `branch` pop type
  with per-branch-type filter populations, anisotropy via `skimage.feature.structure_tensor` expressed
  in µm, napari skeleton + branch-type visualisation, and notebook readouts for the orientation field.
- **Spatial analysis + region clustering** — neighbour graphs, neighbourhood-composition region
  clustering with a `region` pop type, cell–cell contact statistics, and a CODEX-style contact heatmap.
- **Structured image delete** — one modal on the Import page with four scopes (whole images, versions
  with the new active picked, label sets with their companions, all analysis), replacing five deletion
  entry points spread across four screens. `reset_image_analysis!` drops derived output while keeping
  the image and never touching gate definitions.
- **Image file operations on the selection** — Copy / Move / Delete in the Import action bar instead of
  hidden at the end of each table row, applied to every checked image at once.
- **Copy an image version into a new image/set** (`editImages.copyImage`) — a re-import shortcut.
- **Custom cellpose checkpoints are drop-in** — `ccia.fluo` (fluorescence, for dendritic/SHG stroma)
  is fetched at install time; any checkpoint dropped into the models dir appears in the picker without
  a restart.
- **What's New + tip of the day** — a release-notes modal on launch, with feijoa sketches on the cards.
- **Observer / MCP** — one-click terminal setup for Claude, shadowed-entry detection and repair.
- **A set reference image**, nominated by the user, plus axis-based task gating (replacing the
  project-wide static/live distinction).
- **QC**: clipped-detector channels flagged on every import; AF's derived ceiling banked.

### Changed
- **The acquired bit depth is kept** — the 16→8-bit import conversion is gone as a non-goal, and the
  store codec is now an explicit, measured decision surfaced in Settings.
- **Every Julia↔Python boundary is versioned**, not just the preview worker.
- **UI unification** — one `.cc-btn` family, one `CcToggle`, one task-status colour map, semantic
  scenario utilities (`.cc-muted` / `.cc-readout` / `.cc-empty` …) with detectors that fail the build
  on a hand-rolled variant, and a tooltip *coverage* ratchet on top of the length one.
- **Storage reporting** — the Settings storage box now accounts for derived analysis, not just images.

### Fixed
- **`rc10` sorted below `rc9`**, so the updater told every client it was up to date. Prerelease digits
  now compare numerically.
- **Staged updates apply on every launch**, not only the first.
- **A worktree's Python env could resolve `cecelia` into a different checkout** — `PYTHONPATH` is
  pinned per checkout, and the shutdown path now stops every resident child.
- **Calibration**: the time scale reaches NGFF metadata and napari; both zarr layouts resolve when
  syncing; OME-XML is written into staged stores instead of being silently skipped.
- **Python text I/O declares UTF-8**, so Windows stops decoding sources as cp1252.
- **A store is identified by structure, not file extension**; the debris sweep finds what is
  incomplete rather than what is named `.partial`.
- Numerous AF-correction, import-window, QC-text, tooltip-layout and task-param fixes.

## [0.1.0-rc9] — 2026-07-21

### Added
- **Spatial analysis + region clustering** — squidpy neighbour graphs, neighbourhood-composition
  region clustering with a new `region` pop type and cross-poptype region queries, cell–cell contact
  statistics (Julia kNN points + trimesh mesh), and a CODEX-style log-odds contact heatmap on a new
  Spatial Analysis page (with napari region colouring and per-timepoint behaviour regions).
- **MCP observer** — read-only Claude access to a running project: session briefing, synthesized
  analysis lineage, population definitions, per-population phenotype/motility summaries, HMM behaviour
  + cluster summaries, spatial stats, cohort QC, whiteboard chains, task-param specs, and board plot
  types; plus notebook tools (create / revise / describe / read) and the REPL data-access surface.
- **In-app AI observer** — Ask/Chat-to-Claude with token readout, sessions, activity log, on-demand
  (non-auto) operation, and a "What Claude can do here" overview.
- **QC system** — objective per-task metrics from segmentation/measure/tracking/clustering/behaviour,
  cohort-consistency checks (median/MAD outliers, flags at n=3) banked per-image, a colour-blind-safe
  severity model, and `[Cecelia]` lab-log digests.
- **Per-project lab log** — auto activity digests, mute-by-category, reactions, and stale
  backend/napari diagnostics.
- **Notebooks (Pluto)** — real versioning (snapshot/restore), create-from-cells, in-place revise, and
  short descriptions.
- **Filter populations** — compound AND-ed conditions with full add/edit/delete in the Population Manager.
- **Custom modules** — user drop-in Julia + Python tasks with no rebuild.
- **Import** — optional 16→8-bit rescale + local staging for large OIRs; per-image metadata dialog;
  whole-filesystem file browser.
- **Analysis board** — unified figure/CSV export; true-vector SVG export for dot plots.

### Changed
- **Gating transforms follow the axis** — spatial/centroid axes (`centroid_x/_y/_z/_t`) default to
  linear and re-derive on axis/channel change; intensity columns select by channel name.
- Storage reclaim frees every non-active version (not just the original).
- Removed Harmony batch integration from clustering.

### Fixed
- **`pixi run dev` GUI shutdown** and **`pixi run stop`** no longer hang on Linux (use `ss`, not `lsof`).
- Revising a notebook preserves cell ids so an open notebook reloads live; revise/describe keep the
  existing description instead of blanking it.
- Self-heal stale `pluto`/`api` manifests on new app deps; macOS CI pin fixes; assorted import and
  scheduler fixes.

## [0.1.0-rc8] — 2026-07-16

### Added
- **Legacy migration**: import original R/Shiny Cecelia projects (images +
  segmentation + tracking).
- **First-launch setup wizard** + onboarding; **system-wide install scope** and
  in-app update surfacing.
- **Per-project lab log** — backend, routes, and Vue panel: auto-generated
  `[Cecelia]` activity digests, mute-by-category, reactions on entries, and
  GUI diagnostics that flag a stale backend or napari bridge.
- **MCP observer server** — read-only Claude access to a running project
  (Phase 1, Slice A).
- **napari 3D crop** — draw a box, preview, save as a new image.
- **Animation module** — keyframe render engine + timeline editor, batch
  movies (one mp4 per image), clean-capture publication stills, vector scale
  bar and timestamp.
- `INVENTORY.md` + a discovery-first rule; raw-datapoint CSV export, duplicate
  boards, and per-image stat units on the analysis board.

### Changed
- Plots aligned with the original R/ggplot look (UMAP, heatmap, palette).
- Consolidated zarr/OME image readers into one path; ImageJ TIFF metadata read
  via `ome_xml_utils`.
- Track/cluster populations render in their own colour under colour-by.

### Fixed
- Installer now expands a leading `~` in `CECELIA_HOME`.
- README config path; PDF/CSV export waits for plots to render (no fixed sleep).

## [0.1.0-rc7] — 2026-07-14

### Changed
- Fetch bioformats2raw at install time instead of bundling it — slims the
  release download.

## [0.1.0-rc6] — 2026-07-13

### Added
- **Population summary** — count / % specs, distribution charts, per-popType
  backbones (gated and tracked populations).
- **Analysis board** view-snapshot atom (zoom-to-source, sidecar board images,
  autosave); per-slot titles for PDF captions.
- Cluster UMAP **faceting**, colour-by population or image attribute, and
  **run-global cluster pops** pooled across co-clustered segmentations.
- Generic `ConfirmDeleteButton` and `TeleportPopover`; napari animation movie
  recorder; extracted `cecelia.utils.napari_utils` layer helpers.
- Frontend typecheck script + CI gate (`vue-tsc -b`).

### Changed
- **Gating overhaul**: 2D raster gating (dropped WebGL), multi-segmentation
  napari pops with autoscale, FlowJo-style dot plot, copy-strategy-to-images.
- Nav sidebar regrouped by pipeline stage; Settings moved to the footer.

### Fixed
- Gates re-project on scale change; freshly-drawn gates show immediately;
  morphology axes auto-linearise.
- Numerous plot/export fixes (square gate dots on PDF, heatmap left margin,
  canvas placement under zoom transforms).
- Dev supervisor: worktree switch relaunches the frontend; free a port by
  killing only the listening process; tear down Vite children on Ctrl-C.

## [0.1.0-rc5] — 2026-07-02

### Added
- **Universal Analysis canvas** (`/analysis`) — tabbed multi-board layout,
  gating-strategy plot, filmstrip, PDF/CSV export.
- One plot-hosting mechanism across surfaces with unified hi-res export; cluster
  UMAP, heatmap, and HMM plots on the board; read-only cluster manager.

### Changed
- Migrated theming to `@primeuix/themes` (`@primevue/themes` deprecated).

### Fixed
- Honour `yMin`/`yMax` on count/proportion charts; keep gate name labels
  on-canvas; CI bumped off the deprecated Node 20 runtime.

## [0.1.0-rc4] — 2026-07-01

### Added
- **Clustering** — Leiden cell + track clustering (`clust` / `trackclust` pop
  types), UMAP endpoint and module pages, cluster population manager, a generic
  interactive-plot canvas (UMAP + heatmap), and cluster HMM behaviour plots.
- **`LICENSE` (GPL-3.0-or-later)** + third-party acknowledgements.
- `run_py` launcher; collapsible left nav + right function/tasks panel; CI +
  Release status badges.

### Changed
- Route all Python spawns through `run_py` (drop inline spawn + `sys.path`);
  standardise Python runner filenames; move the update control to Settings.
- Removed the unused `PythonCall` dependency.

### Fixed
- macOS-arm64 install (cvxopt source build) + full cross-platform CI; installer
  404 while only prereleases exist; restore `ome-types`; several API/napari
  robustness fixes (missing `labelProps`, single-timepoint overlay, name coercion).

## [0.1.0-rc3] — 2026-06-30

### Added
- Bundle **bioformats2raw + Java** for out-of-the-box image import; per-OS README
  guidance for the projects folder / `custom.toml`.

### Fixed
- Use `read_idle_timeout` (`readtimeout` deprecated in HTTP.jl) in the updater.

## [0.1.0-rc2] — 2026-06-30

### Added
- **In-app update** — check + staged-apply-on-restart.

### Fixed
- README links point at the `cecelia-legacy` R/Shiny source.

## [0.1.0-rc1] — 2026-06-30

### Added
- **Initial release** — Cecelia ported to a Julia + Python + Vue stack: the core
  pipeline (image import, segmentation, tracking, gating, population management,
  behavioural track measures), headless-runnable `Cecelia.jl`, and the Vue
  frontend.
- **Bootstrap installer** + release workflow (`release.yml`); CI smoke-test
  workflow; README + docs.

[Unreleased]: https://github.com/schienstockd/cecelia/compare/v0.2.15...HEAD
[0.2.15]: https://github.com/schienstockd/cecelia/compare/v0.2.14...v0.2.15
[0.2.14]: https://github.com/schienstockd/cecelia/compare/v0.2.13...v0.2.14
[0.2.13]: https://github.com/schienstockd/cecelia/compare/v0.2.12...v0.2.13
[0.2.12]: https://github.com/schienstockd/cecelia/compare/v0.2.11...v0.2.12
[0.2.11]: https://github.com/schienstockd/cecelia/compare/v0.2.10...v0.2.11
[0.2.10]: https://github.com/schienstockd/cecelia/compare/v0.2.9...v0.2.10
[0.2.9]: https://github.com/schienstockd/cecelia/compare/v0.2.8...v0.2.9
[0.2.8]: https://github.com/schienstockd/cecelia/compare/v0.2.7...v0.2.8
[0.2.7]: https://github.com/schienstockd/cecelia/compare/v0.2.6...v0.2.7
[0.2.6]: https://github.com/schienstockd/cecelia/compare/v0.2.5...v0.2.6
[0.2.5]: https://github.com/schienstockd/cecelia/compare/v0.2.4...v0.2.5
[0.2.4]: https://github.com/schienstockd/cecelia/compare/v0.2.3...v0.2.4
[0.2.3]: https://github.com/schienstockd/cecelia/compare/v0.2.2...v0.2.3
[0.2.2]: https://github.com/schienstockd/cecelia/compare/v0.2.1...v0.2.2
[0.2.1]: https://github.com/schienstockd/cecelia/compare/v0.2.0...v0.2.1
[0.2.0]: https://github.com/schienstockd/cecelia/compare/v0.1.3...v0.2.0
[0.1.3]: https://github.com/schienstockd/cecelia/compare/v0.1.2...v0.1.3
[0.1.2]: https://github.com/schienstockd/cecelia/compare/v0.1.1...v0.1.2
[0.1.1]: https://github.com/schienstockd/cecelia/compare/v0.1.0...v0.1.1
[0.1.0]: https://github.com/schienstockd/cecelia/compare/v0.1.0-rc9...v0.1.0
[0.1.0-rc9]: https://github.com/schienstockd/cecelia/compare/v0.1.0-rc8...v0.1.0-rc9
[0.1.0-rc8]: https://github.com/schienstockd/cecelia/compare/v0.1.0-rc7...v0.1.0-rc8
[0.1.0-rc7]: https://github.com/schienstockd/cecelia/compare/v0.1.0-rc6...v0.1.0-rc7
[0.1.0-rc6]: https://github.com/schienstockd/cecelia/compare/v0.1.0-rc5...v0.1.0-rc6
[0.1.0-rc5]: https://github.com/schienstockd/cecelia/compare/v0.1.0-rc4...v0.1.0-rc5
[0.1.0-rc4]: https://github.com/schienstockd/cecelia/compare/v0.1.0-rc3...v0.1.0-rc4
[0.1.0-rc3]: https://github.com/schienstockd/cecelia/compare/v0.1.0-rc2...v0.1.0-rc3
[0.1.0-rc2]: https://github.com/schienstockd/cecelia/compare/v0.1.0-rc1...v0.1.0-rc2
[0.1.0-rc1]: https://github.com/schienstockd/cecelia/releases/tag/v0.1.0-rc1
