"""A `models` entry as `resolve_run_params` hands it to Python, built from the task spec.

The segmentation runners read entry sub-params without literal fallbacks (`SegmentationUtils.
entry_param`): Julia fills every one an entry left out (`_fill_entry_defaults`, um_scale.jl). A test
that builds `models` by hand starts from the same spec values here — at ×1, which is what a run on
a ≥0.3 µm/px image gets — so it never restates a default the spec could change under it.
"""
import json
from pathlib import Path

_SPECS = Path(__file__).resolve().parents[3] / 'app' / 'src' / 'tasks' / 'segment'


def _leaves(params):
    for p in params:
        if p.get('type') == 'section':
            yield from _leaves(p.get('params') or [])
        elif p.get('key') and 'default' in p:
            yield p


def spec_entry(task, over=None, pos=0):
    """Entry `pos` (0-based) of task `task`'s `models` group (`'cellpose'`, `'coastal'`): every
    sub-param's default, the spec's default entry for the first, an `entryDefaults` seed for later
    ones (the rule of `_hp_entry_defaults`), then `over` on top."""
    spec = json.loads((_SPECS / f'{task}.json').read_text(encoding='utf-8'))
    group = next(p for p in spec['params'] if p.get('key') == 'models')
    entry = {p['key']: p['default'] for p in _leaves(group.get('params') or [])}
    table = group.get('entryDefaults') or []
    seed = (next(iter((group.get('default') or {}).values()), {}) if pos == 0
            else table[min(pos, len(table) - 1)] if table else {})
    entry.update({k: v for k, v in seed.items() if k in entry})
    entry.update(over or {})
    return entry
