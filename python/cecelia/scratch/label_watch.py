"""Did a scratch call make label arrays that nobody drew? The kernel asks after each call, and the reply then
names `show_layer` (`labels_not_shown`, mcp/cecelia_mcp/scratch.py): a segmentation is judged by its outlines.

Two signs, because a trial often keeps only its counts: a new array that looks like label ids, or a call to a
segmentation function, in this call's code or in a function an earlier call defined. A sign, not a proof: the
hint is one sentence, and a mask read with `.labels()` is not taken for a new one.
"""
from __future__ import annotations

import ast
import os

import numpy as np

# Last name of the call: skimage / scipy `label`, `watershed`; cellpose's and this repo's own entry points.
MAKERS = {"label", "watershed", "predict_slice", "predict_from_zarr", "expand_labels", "random_walker"}
_SIDE = 512         # px of the plane looked at
_MIN_SIDE = 8       # smaller is a table, not an image
_SAME = 0.8         # share of touching non-zero pixels with one id; intensities sit far below


def looks_like_labels(a) -> bool:
    """Whether `a` is an integer image of ids: background 0, at least two ids, each in connected patches."""
    if type(a) is not np.ndarray or a.ndim < 2 or min(a.shape[-2:]) < _MIN_SIDE \
            or not np.issubdtype(a.dtype, np.integer) or 0 in a.shape:
        return False
    plane = a[tuple(n // 2 for n in a.shape[:-2])]
    y0, x0 = (max(0, (n - _SIDE) // 2) for n in plane.shape)
    plane = plane[y0:y0 + _SIDE, x0:x0 + _SIDE]
    ids = np.unique(plane)
    if ids[0] != 0 or ids.size < 3:
        return False
    left, right = plane[:, :-1], plane[:, 1:]
    both = (left != 0) & (right != 0)
    n = int(both.sum())
    return n > 0 and int((left == right)[both].sum()) / n >= _SAME


def _arrays(v, depth: int = 2):
    if isinstance(v, np.ndarray):
        yield v
    elif depth and isinstance(v, dict):
        for x in list(v.values())[:50]:
            yield from _arrays(x, depth - 1)
    elif depth and isinstance(v, (list, tuple)):
        for x in v[:50]:
            yield from _arrays(x, depth - 1)


def _calls(node):
    """`(name, node)` of every call under `node`, by the function's last name; a nested `def` is not run."""
    todo = [node]
    while todo:
        n = todo.pop()
        if isinstance(n, ast.Call):
            f = n.func
            yield (f.attr if isinstance(f, ast.Attribute) else f.id if isinstance(f, ast.Name) else ""), n
        todo += [c for c in ast.iter_child_nodes(n) if not isinstance(c, (ast.FunctionDef, ast.AsyncFunctionDef))]


def _makes(node, makers) -> bool:
    # cellpose's `model.eval(img, …)`; torch's `model.eval()` takes nothing
    return any(name in makers or (name == "eval" and isinstance(c.func, ast.Attribute) and c.args)
               for name, c in _calls(node))


class LabelWatch:
    """One kernel's memory of it: `before(ns)` ahead of a call, `unshown(ns, code, written)` after it."""

    def __init__(self):
        self._makers = set(MAKERS)
        self._ids: dict = {}

    def before(self, ns: dict) -> None:
        self._ids = {k: id(v) for k, v in ns.items()}

    def unshown(self, ns: dict, code: str, written: list) -> bool:
        """Whether the call that ran `code` made labels and drew none. `written`: the files it wrote in
        scratch, relative; a layer is under `layers/`."""
        tree = ast.parse(code)
        defs = [n for n in ast.walk(tree) if isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef))]
        for _ in defs:   # a function calling one defined later in the same call
            for d in defs:
                if any(_makes(s, self._makers) for s in d.body):
                    self._makers.add(d.name)
        if any(p.split(os.sep, 1)[0] == "layers" for p in written):
            return False
        if _makes(tree, self._makers):
            return True
        if any(name == "labels" for name, _ in _calls(tree)):   # an existing mask, read from its store
            return False
        return any(looks_like_labels(a) for k, v in ns.items()
                   if not k.startswith("__") and self._ids.get(k) != id(v) for a in _arrays(v))
