"""`save_plot` / `plot_spec.validate` agree with the canvas's checker (frontend/src/plots/scratchPlot.ts):
both run the shared cases in scratchPlotSpec.cases.json (docs/todo/SCRATCH_VIEWS_PLAN.md → S2)."""

import json
import math

import numpy as np
import pandas as pd
import pytest

from cecelia.scratch import plot_spec

with open(plot_spec.PLOTS_DIR / "scratchPlotSpec.cases.json", encoding="utf-8") as f:
    CASES = json.load(f)["cases"]


@pytest.mark.parametrize("case", CASES, ids=[c["name"] for c in CASES])
def test_shared_cases(case):
    errs = plot_spec.validate(case["spec"])
    if "refused" in case:
        assert errs, "should be refused"
        assert case["refused"] in errs[0]
    else:
        assert errs == []


def test_row_cap_from_the_registry():
    cap = plot_spec.registry()["maxRows"]
    spec = {"data": [{"v": i} for i in range(cap + 1)], "marks": [{"mark": "dot", "options": {"x": "v"}}]}
    assert "cap" in plot_spec.validate(spec)[0]
    spec["data"].pop()
    assert plot_spec.validate(spec) == []


def test_a_boolean_is_not_a_number():
    # JSON true is not a margin, though Python's bool is an int
    assert plot_spec.validate({"data": [], "marks": [{"mark": "frame"}], "marginLeft": True}) == [
        "marginLeft: must be a number"]


def test_save_plot_writes_a_dataframe_as_json_safe_rows(tmp_path):
    df = pd.DataFrame({"speed": np.array([1.5, np.nan], dtype="float32"), "pop": ["OTI", None],
                       "n": np.array([3, 4], dtype="int64")})
    out = plot_spec.save_plot({"marks": [{"mark": "dot", "options": {"x": "speed", "fill": "pop"}}]}, df,
                              "speed", scratch_dir=tmp_path)
    assert out == tmp_path / "speed.plot.json"
    spec = json.loads(out.read_text(encoding="utf-8"))
    assert spec["data"] == [{"speed": 1.5, "pop": "OTI", "n": 3}, {"speed": None, "pop": None, "n": 4}]
    assert plot_spec.validate(spec) == []


def test_save_plot_refuses_with_every_reason_and_writes_nothing(tmp_path):
    with pytest.raises(ValueError) as e:
        plot_spec.save_plot({"data": [], "marks": [{"mark": "pie"}], "onclick": "x"}, None, "p", scratch_dir=tmp_path)
    assert '"onclick" is not an allowed top-level key' in str(e.value)
    assert '"pie" is not an allowed mark' in str(e.value)
    assert list(tmp_path.iterdir()) == []


def test_save_plot_name_stays_in_scratch(tmp_path):
    spec = {"data": [], "marks": [{"mark": "frame"}]}
    with pytest.raises(ValueError):
        plot_spec.save_plot(spec, None, "../out", scratch_dir=tmp_path)
    assert plot_spec.save_plot(spec, None, "a.plot.json", scratch_dir=tmp_path).name == "a.plot.json"


def test_rows_unwraps_numpy_and_infinities():
    assert plot_spec.rows([{"a": np.float64(math.inf), "b": np.bool_(True)}]) == [{"a": None, "b": True}]


def test_a_list_cell_is_refused_not_drawn_as_text(tmp_path):
    df = pd.DataFrame({"centroid": [np.array([1.0, 2.0])], "v": [1]})
    with pytest.raises(ValueError, match="a row must map column names"):
        plot_spec.save_plot({"marks": [{"mark": "dot", "options": {"x": "v"}}]}, df, "p", scratch_dir=tmp_path)


def test_an_integer_the_browser_would_round_is_refused(tmp_path):
    df = pd.DataFrame({"id": np.array([2 ** 60 + 1], dtype="int64")})
    with pytest.raises(ValueError, match=r"spec\.data\[0\]\.id: .* as text"):
        plot_spec.save_plot({"marks": [{"mark": "dot", "options": {"x": "id"}}]}, df, "p", scratch_dir=tmp_path)
    assert list(tmp_path.iterdir()) == []


def test_the_whitelist_ships_in_the_release_bundle():
    # save_plot reads it from frontend/src on every install: the release tarball is an allow-list
    repo = plot_spec.PLOTS_DIR.parents[2]
    required = (repo / "scripts" / "bundle_required_paths.txt").read_text(encoding="utf-8").splitlines()
    assert plot_spec.REGISTRY_PATH.relative_to(repo).as_posix() in required


def test_a_dict_cell_is_refused_not_drawn_as_text():
    assert "a row must map column names" in plot_spec.validate(
        {"data": plot_spec.rows([{"a": {"k": 1}}]), "marks": [{"mark": "dot"}]})[0]


def test_a_big_integer_in_an_option_is_refused(tmp_path):
    spec = {"data": [], "marks": [{"mark": "dot"}], "x": {"domain": [0, 2 ** 60]}}
    with pytest.raises(ValueError, match=r"spec\.x\.domain\[1\]"):
        plot_spec.save_plot(spec, None, "p", scratch_dir=tmp_path)


def test_a_big_integer_is_reported_beside_every_other_reason(tmp_path):
    with pytest.raises(ValueError) as e:
        plot_spec.save_plot({"data": [{"id": 2 ** 60}], "marks": [{"mark": "pie"}]}, None, "p", scratch_dir=tmp_path)
    assert '"pie" is not an allowed mark' in str(e.value) and "spec.data[0].id" in str(e.value)
