"""Doc test: the two-pass "tuned pair" table in `docs/SEGMENTATION.md` matches the script it names.

The table converts coastal's tuned `two_pass_movie.py` (pixels) into the form's µm values at
0.33 µm/px. A user copies it into the two-pass form, so a row that drifts from the script hands them
settings that are not the tuned reference the doc says it reproduces. Each row's pixel value in
parentheses must equal the script's keyword argument, and its µm value must be that pixel value
converted at 0.33 µm/px, to within half the form control's `step` in `coastal.json` (the table may
round to a value the spinner reaches, never further).

Run with `pixi run test-py`.
"""
import ast
import json
import os
import re
import unittest

_REPO = os.path.abspath(os.path.join(os.path.dirname(__file__), '..', '..', '..'))
_DOC = os.path.join(_REPO, 'docs', 'SEGMENTATION.md')
_SCRIPT = os.path.join(_REPO, 'docs', 'todo', 'flow-seg-experiments', 'two_pass_movie.py')
_TASK = os.path.join(_REPO, 'app', 'src', 'tasks', 'segment', 'coastal.json')
_UM_PER_PX = 0.33

# form row -> (pass-1 kwarg, pass-2 kwarg, power of the length unit: 1 = µm, 2 = µm², form key)
_ROWS = {
    'Seed window': ('seed_size_large', 'seed_size_small', 1, 'seedSize'),
    'Seed blur': ('seed_blur_sigma_large', 'seed_blur_sigma_small', 1, 'seedBlurSigma'),
    'Embedding blur': ('embedding_blur_sigma_large', 'embedding_blur_sigma_small', 1, 'embeddingBlurSigma'),
    'Min fragment': ('min_component_size', 'min_component_size_small', 2, 'minComponentSize'),
}
_PLAIN_ROWS = {
    'Seed / growth threshold': ('prob_threshold', 'prob_threshold'),
    'Growing threshold': ('affinity_threshold_large', 'affinity_threshold_small'),
    'Merge threshold': ('merge_affinity_threshold_large', 'merge_affinity_threshold_small'),
}


def _script_kwargs():
    with open(_SCRIPT, encoding='utf-8') as f:
        tree = ast.parse(f.read())
    for node in ast.walk(tree):
        if (isinstance(node, ast.Call) and isinstance(node.func, ast.Name)
                and node.func.id == 'TwoPassSegmentationInference'):
            return {kw.arg: ast.literal_eval(kw.value) for kw in node.keywords
                    if isinstance(kw.value, ast.Constant)}
    raise AssertionError('no TwoPassSegmentationInference(...) call in two_pass_movie.py')


# The script's docstring repeats the tuned pair by hand; its names -> the kwargs they summarise.
_DOCSTRING_NAMES = {
    ('pass 1', 'seed_blur'): 'seed_blur_sigma_large',
    ('pass 1', 'seed_size'): 'seed_size_large',
    ('pass 1', 'min_component_size'): 'min_component_size',
    ('pass 2', 'seed_blur'): 'seed_blur_sigma_small',
    ('pass 2', 'seed_size'): 'seed_size_small',
    ('pass 2', 'min_component_size_small'): 'min_component_size_small',
}


def _script_docstring_pairs():
    with open(_SCRIPT, encoding='utf-8') as f:
        doc = ast.get_docstring(ast.parse(f.read()))
    pairs = {}
    for line in doc.splitlines():
        m = re.match(r'\s*(pass [12]) \(\w+\)\s+(.*)$', line)
        if m:
            for name, val in re.findall(r'(\w+) ([\d.]+)', m.group(2)):
                pairs[(m.group(1), name)] = float(val)
    return pairs


def _form_steps():
    with open(_TASK, encoding='utf-8') as f:
        task = json.load(f)
    steps = {}

    def walk(node):
        if isinstance(node, dict):
            if 'key' in node and 'step' in node:
                steps.setdefault(node['key'], node['step'])
            for v in node.values():
                walk(v)
        elif isinstance(node, list):
            for v in node:
                walk(v)
    walk(task)
    return steps


def _table_rows():
    with open(_DOC, encoding='utf-8') as f:
        text = f.read()
    start = text.index('| form control | pass 1 (cells) | pass 2 (fragments) |')
    rows = {}
    for line in text[start:].splitlines()[2:]:
        if not line.startswith('|'):
            break
        cells = [c.strip() for c in line.strip('|').split('|')]
        rows[cells[0]] = (cells[1], cells[2])
    return rows


def _parse(cell):
    """'0.33 µm (1 px)' -> (0.33, 1.0); '**0**' -> (0.0, 0.0)."""
    cell = cell.strip('*')
    m = re.fullmatch(r'([\d.]+) µm²? \(([\d.]+) px\)', cell)
    if m:
        return float(m.group(1)), float(m.group(2))
    return float(cell), float(cell)


class TwoPassTableMatchesScriptTest(unittest.TestCase):
    def setUp(self):
        self.kw = _script_kwargs()
        self.rows = _table_rows()

    def test_every_row_is_present(self):
        self.assertEqual(set(self.rows), set(_ROWS) | set(_PLAIN_ROWS))

    def test_pixel_values_match_script(self):
        for row, (k1, k2, _, _) in _ROWS.items():
            for cell, key in zip(self.rows[row], (k1, k2)):
                with self.subTest(row=row, kwarg=key):
                    self.assertEqual(_parse(cell)[1], float(self.kw[key]))

    def test_um_values_are_the_pixels_converted(self):
        steps = _form_steps()
        for row, (_, _, power, key) in _ROWS.items():
            for cell in self.rows[row]:
                um, px = _parse(cell)
                with self.subTest(row=row, cell=cell):
                    self.assertLessEqual(abs(um - px * _UM_PER_PX ** power), steps[key] / 2 + 1e-9)

    def test_script_docstring_matches_its_kwargs(self):
        pairs = _script_docstring_pairs()
        self.assertEqual(set(pairs), set(_DOCSTRING_NAMES))
        for (p, name), key in _DOCSTRING_NAMES.items():
            with self.subTest(line=p, name=name):
                self.assertEqual(pairs[(p, name)], float(self.kw[key]))

    def test_unitless_values_match_script(self):
        for row, (k1, k2) in _PLAIN_ROWS.items():
            for cell, key in zip(self.rows[row], (k1, k2)):
                with self.subTest(row=row, kwarg=key):
                    self.assertEqual(float(cell), float(self.kw[key]))


if __name__ == '__main__':
    unittest.main()
