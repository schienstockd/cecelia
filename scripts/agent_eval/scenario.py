"""Generate a scenario set (docs/todo/SYNTHETIC_SCENARIOS_PLAN.md): the images go to `--out`, the answer
key to the vault (`scenario_vault_dir()`, outside every project and every arm's reach). Prints the set
id and the image names, never anything about the null pattern or the drawn values.

    pixi run scenario-generate --preset intravital_ln_2p --out /tmp/arm-chain/images
    pixi run scenario-generate --preset intravital_ln_2p --out /tmp/arm-agent/images --pattern-from <set id>

`--pattern-from` reuses an earlier set's null pattern (every arm of one comparison shares it, Decision 8);
the pixels are always fresh. `setup.py --fixture <out>` then imports the set into an isolated project.
"""
from __future__ import annotations

import argparse
import json
import pathlib
import sys

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))    # the synth package beside this file
from synth.generate import generate_set  # noqa: E402


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--preset", required=True, help="a name in synth/presets/ or a .toml path")
    ap.add_argument("--out", required=True)
    ap.add_argument("--pattern-from", default=None, help="set id whose null pattern to reuse")
    ap.add_argument("--groups", type=int, default=None)
    ap.add_argument("--replicates", type=int, default=None)
    ap.add_argument("--images-per-replicate", type=int, default=None)
    a = ap.parse_args(argv)
    m = generate_set(a.preset, a.out, pattern_from=a.pattern_from, groups=a.groups,
                     replicates=a.replicates, images_per_replicate=a.images_per_replicate)
    print(json.dumps({"out": a.out, "set": m["set"], "images": [i["name"] for i in m["images"]]}))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
