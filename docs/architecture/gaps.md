# Coherence gaps

> **Generated** by `scripts/architecture/gaps.py` from what the other extractors found — do not edit; run `pixi run arch-diagrams`. Machine-readable: `gaps/*.json`.

Where the code breaks the rules in [`README.md`](README.md#rules-and-how-they-are-enforced). Each count may only go down: `test_architecture_gaps.py` fails a change that adds one. Static text matching, so an item can be a false alarm (a name built at runtime) — close it by making the name a literal. After closing gaps: `pixi run arch-diagrams && pixi run arch-gaps-baseline`.

| Section | Kind | Count |
|---|---|---|
| Layers | [A Julia function called from an area below its own in the declared order](#julia-upward) | 7 |

## Layers

<a id="julia-upward"></a>
### A Julia function called from an area below its own in the declared order

`julia-upward` · to close: move it down to the lowest tier that calls it (or a shared lower area), or — if the order is wrong — change `[layers]` in `scripts/architecture/julia_areas.toml`. Most callers first: one move closes every listed call.

- **`_task_from_fun_name`** — defined in task framework (tier 5), called from qc+checks (tier 4), run records (tier 2)
- **`_composite_step_names`** — defined in task framework (tier 5), called from qc+checks (tier 4)
- **`_finite`** — defined in plots+boards (tier 8), called from tracking+spatial (tier 4)
- **`_task_spec`** — defined in task framework (tier 5), called from cell data (tier 3)
- **`qc_finding`** — defined in qc+checks (tier 4), called from cell data (tier 3)
- **`task_params_name`** — defined in task framework (tier 5), called from run records (tier 2)
- **`write_qc`** — defined in qc+checks (tier 4), called from cell data (tier 3)
