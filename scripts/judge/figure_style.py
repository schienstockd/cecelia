"""The look every public figure shares (README, `docs/ai-assist/AGENT_RECORD.md`): the hand-drawn
ones in `frontend/public/readme-*.svg` and the three the weekly judge draws (`chart.py`,
`flow_chart.py`, `week_chart.py`), and the two helpers every drawn one shares: `esc` for text and
`ticks` for a count axis.

A light paper surface of its own, so a figure reads the same on GitHub's light and dark themes; dark
ink; a dimmer ink for secondary text and axes; a sans-serif stack; and two neutral fills for segments
that mean "nothing more happens" (gone, waiting). Every colour that tells categories apart comes from
the shared CVD-safe palette (`cecelia.effectiveness.palette.load_hex`), never from here.
"""
from __future__ import annotations

import html
import math
import re
import typing as _t

SURFACE = "#fafaf7"
INK = "#2a2a2a"
DIM = "#6b6b66"
#: Neutral fills for "no action" segments: done-with (gone, not a bug) and waiting (parked, backlog).
NEUTRAL = "#b9b6ad"
NEUTRAL_LIGHT = "#dedbd2"
FONT = "-apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif"


def surface(width: int | float, height: int | float) -> str:
    """The background rect every figure starts with."""
    return f'<rect width="{width}" height="{height}" fill="{SURFACE}"/>'


_CONTROL = re.compile(r"[\x00-\x08\x0b\x0c\x0e-\x1f\x7f]")


def esc(text: _t.Any) -> str:
    """Text for an SVG text node or attribute: XML-escaped, control characters dropped."""
    return html.escape(_CONTROL.sub("", str(text)), quote=True)


def ticks(peak: float, *, percent: bool = False) -> list[float]:
    """Round axis ticks from 0 to at least `peak`: steps of 1, 2, 2.5 or 5 × 10ⁿ, four or so."""
    if percent:
        return [0, 25, 50, 75, 100]
    peak = max(peak, 1)
    raw = max(peak / 4, 1)  # counts: no fractional steps
    mag = 10 ** math.floor(math.log10(raw))
    step = next(m * mag for m in (1, 2, 2.5, 5, 10) if m * mag >= raw)
    return [k * step for k in range(math.ceil(peak / step - 1e-9) + 1)]
