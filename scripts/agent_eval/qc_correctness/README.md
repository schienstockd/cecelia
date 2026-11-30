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
