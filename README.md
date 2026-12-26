# judge-assets

Generated every Monday (`scripts/judge/chart.py`). One commit, force-pushed each week:
history is not kept here. Do not edit; do not merge into `main`.

- `effectiveness.svg` — the weekly chart.
- `week-by-area.svg` — every week by area: its share of prompts and of the maintainer's asks, PRs
  merged by who started them (`week_chart.py`).
- `effectiveness.json` — the numbers behind them (aggregates only; the week chart's under `week`).

Both are shown, with method and limits, in `docs/ai-assist/AGENT_RECORD.md` on `main`.
