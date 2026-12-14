# Scenario generator changelog

Every change to what the generator draws or paints gets an entry, with its **reason**
(docs/todo/SYNTHETIC_SCENARIOS_PLAN.md, Decision 6). After a chain-arm failure, only two reasons are
allowed:

- **acceptance**: an acceptance test failed (the key disagrees with the pixels, Decision 7);
- **realism**: a stated realism reason with real data cited ("real CD11c never bleeds this much", with the
  image).

"The chain scores better" is never a reason. A version bump goes in `__init__.py` (`GENERATOR_VERSION`);
every key records the version that wrote it.

## 1.0.0 (2026-12-14): the layered generator (P1)

Rewrites the P0 prototype (local, never committed) as layers (placement, morphology, structures,
dynamics, optics) with TOML presets holding ranges. `fixture.py`'s 2D movie becomes the `migration_2d`
preset; `fixture.py` keeps its fixed-spec outputs, pixel for pixel. P0's numbers are not a baseline.

| Change | Reason |
|---|---|
| Cells are placed so that no two overlap (a conservative spheroid test), movers before tissue, and the tissue packs around every frame of every mover | acceptance: in P0, 147 of 168 walker frames covered a foreign nucleus |
| DC processes are rasterised plane by plane (an xy disc on the nearest z plane, on both planes where it changes), and any piece a parked cell cuts off is dropped | acceptance: in P0, 7 of 8 DCs were split into several components on the 2 µm z grid |
| A parked cell sits 1 µm into its DC's body, painted over it, and slides around it during its window | acceptance: in P0, parked cells touched a DC in 87 of 168 frames |
| The key records contacts (T cell, partner, first and last frame, duration; planted or not), read off the painted labels | acceptance: P0's key had no contact record |
| Label files are `.npz` with the voxel size, frame interval and axes inside; never a TIFF or zarr in the vault | acceptance: P0's label files had no voxel size. `segment.importLabels` reads any TIFF or zarr path, so the vault holds neither |
| `checks.objects_in_plane`: a 2D score on one plane counts the nuclei within one plane of it | acceptance: P0's contact-sheet F1 (0.60) counted real nuclei from z ± 1 as false positives |
| Drift (random walk, z a quarter of xy), bleaching per channel, walkers that enter or leave the field, tissue beyond the field edge | the plan, P1 (the P0 review: no drift, no bleaching, no track entered or left the field) |
| Tissue count 550–750 in the field (P0: 1,100 overlapping) | acceptance: hard-core packing jams above that, so a higher drawn count would not be the count in the key |
| A walker boxed in by its neighbours is dropped (a parked cell is re-placed), never left overlapping one; the parking overlap went from 0.4 to 1 µm | acceptance: the generator's own key check refused 6 of 20 seeds before this (covered nuclei, a contact gap) |
| Randomised nulls: `true_double_positives`, `contact_dependent_arrest`, `group_speed` | the plan, Decision 5 |
