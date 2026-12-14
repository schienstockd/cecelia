"""The layered scenario generator (docs/todo/SYNTHETIC_SCENARIOS_PLAN.md, Decision 1).

Layers: placement, morphology, structures, dynamics, optics. A preset (`presets/*.toml`) holds ranges
over them; `generate.generate_set` draws one set and writes its key to the vault. Every change to what
the generator draws or paints goes in `CHANGELOG.md` with its reason (Decision 6).
"""

GENERATOR_VERSION = "1.0.0"
KEY_SCHEMA_VERSION = 1
