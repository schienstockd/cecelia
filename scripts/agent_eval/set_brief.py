"""The brief an agent arm gets on a scenario set (docs/todo/SYNTHETIC_SCENARIOS_PLAN.md P5): vague or
guided, for the synthetic tier (`agent-eval-run`, a checkout and the REPL) or the app tier (`run_app.py`,
the MCP tools only). It asks for every field of the `RESULT {json}` line the scorer reads
(`score_scenario.py`): `segmentations`, `populations`, `contacts` and `conclusions` with direction,
statistic, n and its unit.

It says nothing about the null pattern or the preset: one question per effect the preset declares
(`briefs/set_questions.toml`), each asked the same whether the effect is planted or a null, under a
neutral id (`q1`, `q2`, …). The id → effect map (`qmap`) stays with the comparison driver
(`compare.py`), which turns the arm's answers back into effect names (`map_conclusions`) before scoring.

The synthetic tier's brief keeps `{project_name}`, `{project_uid}` and `{project_dir}` for
`run_overnight.render_brief` to fill once the project exists; every other placeholder is filled here.
Placeholders are replaced by name (`fill`), never by `str.format`: the RESULT line's braces stay as written.
"""
from __future__ import annotations

import pathlib
import tomllib

BRIEFS = pathlib.Path(__file__).resolve().parent / "briefs"
KINDS = ("vague", "guided")
TIERS = ("synthetic", "app")

_OPENING = {
    "synthetic": 'I have a Cecelia project called "{project_name}" (uid {project_uid}) with {n_images} images.',
    "app": "The open project has {n_images} images, in one set.",
}
_HOW = {
    "synthetic": "Run the tasks through Cecelia (the REPL `run_task` / `run_tasks`), not by reimplementing them.",
    "app": "Run the analysis through Cecelia's tools.",
}
_SUPPORT = {
    "synthetic": "`support` is the absolute path of a JSON or CSV file you saved in the project folder "
                 "({project_dir}) that holds the statistic: one row with the groups (or, for a question "
                 "without groups, the measure), each group's median and the statistic's value.",
    "app": "`support` names the saved output in the project that holds the statistic; leave it out if "
           "nothing saved holds it.",
}
_BASE_STEPS = [
    "segment each cell type in its own channel, each into a NEW value name (`segment.cellposeMeasure`), "
    "and keep any existing value names as they are",
    "track the moving cells (`tracking.bayesian_tracking`) and compute their track measures "
    "(`tracking.track_measures`)",
]


def fill(text: str, **values) -> str:
    """Replace each `{name}` given, and nothing else."""
    for k, v in values.items():
        text = text.replace("{" + k + "}", str(v))
    return text


def _read(name: str) -> str:
    with open(BRIEFS / name, encoding="utf-8") as f:
        return f.read()


def load_questions() -> dict:
    with open(BRIEFS / "set_questions.toml", "rb") as f:
        return tomllib.load(f)


def questions(effects) -> list[dict]:
    """One question per effect, in name order, each under a neutral id. An effect with no question is an
    error: the arm could never state it, so it would score `not_stated` whatever it found."""
    table = load_questions()
    missing = sorted(set(effects) - set(table))
    if missing:
        raise KeyError(f"no question in briefs/set_questions.toml for {missing}")
    return [{"id": f"q{i}", "effect": e, **table[e]} for i, e in enumerate(sorted(effects), 1)]


def _question_line(q: dict) -> str:
    answers = " / ".join(q["answers"])
    if q.get("groups"):
        return f"- **{q['id']}**: {q['text']} (direction: {answers}, for the first group you name against the second)"
    return f"- **{q['id']}**: {q['text']} (direction: {answers})"


def render(kind: str, tier: str, effects, channels: list[str], groups: list[str], n_images: int) -> tuple[str, dict]:
    """(brief text, qmap = {question id: effect name})."""
    if kind not in KINDS or tier not in TIERS:
        raise ValueError(f"kind must be one of {KINDS}, tier one of {TIERS}")
    qs = questions(effects)
    steps = [*_BASE_STEPS, *dict.fromkeys(q["step"] for q in qs if q.get("step"))]
    text = fill(_read(f"set_{kind}.md"),
                opening=_OPENING[tier], how=_HOW[tier],
                steps="\n".join(f"{i}. {s}{';' if i < len(steps) else '.'}" for i, s in enumerate(steps, 1)),
                questions="\n".join(_question_line(q) for q in qs),
                result=fill(_read("set_result.md"), support=_SUPPORT[tier]))
    text = fill(text, channels=", ".join(channels), groups=", ".join(groups), n_images=n_images)
    return text.strip() + "\n", {q["id"]: q["effect"] for q in qs}


def map_conclusions(declared: dict | None, qmap: dict) -> dict | None:
    """The arm's declared result with each conclusion's question id turned back into its effect name. A
    conclusion that already names an effect (a chain arm's) is kept as it is."""
    if not declared or not isinstance(declared.get("conclusions"), list):
        return declared
    return {**declared, "conclusions": [
        {**c, "effect": qmap.get(c.get("effect"), c.get("effect"))} if isinstance(c, dict) else c
        for c in declared["conclusions"]]}
