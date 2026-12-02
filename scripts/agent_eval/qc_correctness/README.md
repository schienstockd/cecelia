# QC correctness eval

Replays `docs/todo/QC_CORRECTNESS_PLAN.md` on BIABench's HeLa task. Everything runs in an isolated dev dir;
nothing touches the developer's projects or config. `$BIABENCH` = a local BIABench checkout with the
HF data downloaded.

1. `fixture_hela20.json` (substitute `$BIABENCH`) → `julia --project=app scripts/agent_eval/setup_project.jl
   --fixture DIR --dev-dir DEV --out setup.json --prior none`
2. `julia --project=api calibrate.jl setup.json 0.645 <repo>`: XY scale through the metadata route's handler.
3. `smooth.jl setup.json` (blur arm input), then `run_arms.jl setup.json base,diam_small,...`
   (`QC_EVAL_MATCH`, `QC_EVAL_SUFFIX`, `QC_EVAL_INPUT_<ARM>` env).
4. `score.py setup.json $BIABENCH GT_DIR out.csv ARM...` (from `python/`): BIABench's own per-image metric.
5. `analyse.py BASE_ARM csv...`: degraded / sensitivity / false alarms. `overlay.py`: the visual check.
6. `null_split.jl cells.csv`: B, false-positive rate cells-as-n vs images-as-n.

## Second pass: the other native tasks

Same isolated-project setup (`setup_project.jl` with a `fixture.json` per task).
- NPC counting: `run_count.jl setup.json base:15,small:5,large:60` → `count_score.py` (BIABench's
  counting metric on centroids from the measure table; no table = no cells).
- BBBC014: stack each well's two BMPs into one ImageJ `TZCYX` TIFF first (Cecelia has no channel merge),
  then `run_bbbc.jl` → `bbbc_score.py SETUP BIABENCH TASK OUT ARM CH`. File Channel 1 is NF-κB and
  Channel 2 DAPI, the reverse of the task spec.
- 3D lateral line: `run_ll.jl` (and `run_ll_stitch.jl` for the stitch probe) → `score_ll.py SETUP
  BIABENCH [ARM]`.
- `size_replay.jl`: the size findings replayed on banked `objectStats` at other diameters.
