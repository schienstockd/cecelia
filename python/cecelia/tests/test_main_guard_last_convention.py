"""Convention test: a test module's `if __name__ == "__main__":` guard is its last top-level statement.

The bug this guards is silent. `unittest.main()` runs when the guard is reached, so every class or
helper defined below it is never seen by `python test_x.py` — the run reports OK on a subset. CI
(`unittest discover`, pytest) imports the module and still collects everything, so nothing ever
fails; the gap only bites whoever runs one file directly. Appending a new class at the bottom of a
file is how it keeps happening.

Matching is over the AST, so a guard inside a string or comment is not an offender.

Run with `pixi run test-py`.
"""
import ast
import os
import unittest

_REPO = os.path.abspath(os.path.join(os.path.dirname(__file__), '..', '..', '..'))
_SKIP_DIRS = {'node_modules', '__pycache__'}


def is_main_guard(node: ast.stmt) -> bool:
    """True for a top-level `if __name__ == "__main__":` (either operand order)."""
    if not isinstance(node, ast.If) or not isinstance(node.test, ast.Compare):
        return False
    t = node.test
    if len(t.ops) != 1 or not isinstance(t.ops[0], ast.Eq):
        return False
    sides = [t.left, t.comparators[0]]
    has_name = any(isinstance(s, ast.Name) and s.id == '__name__' for s in sides)
    has_main = any(isinstance(s, ast.Constant) and s.value == '__main__' for s in sides)
    return has_name and has_main


def statements_after_guard(source: str) -> list[int]:
    """Line numbers of top-level statements that follow the module's `__main__` guard."""
    body = ast.parse(source).body
    for i, node in enumerate(body):
        if is_main_guard(node):
            return [n.lineno for n in body[i + 1:]]
    return []


def _iter_test_modules():
    for dirpath, dirnames, filenames in os.walk(_REPO):
        dirnames[:] = [d for d in dirnames if d not in _SKIP_DIRS and not d.startswith('.')]
        for f in filenames:
            if f.startswith('test_') and f.endswith('.py'):
                path = os.path.join(dirpath, f)
                yield os.path.relpath(path, _REPO), path


class StatementsAfterGuardTest(unittest.TestCase):
    def test_class_below_guard_is_flagged(self):
        src = 'import unittest\nif __name__ == "__main__":\n    unittest.main()\n\nclass T: pass\n'
        self.assertEqual(statements_after_guard(src), [5])

    def test_guard_last_is_clean(self):
        src = "class T: pass\nif '__main__' == __name__:\n    pass\n"
        self.assertEqual(statements_after_guard(src), [])

    def test_no_guard_is_clean(self):
        self.assertEqual(statements_after_guard('x = 1\n'), [])


class MainGuardLastTest(unittest.TestCase):
    def test_every_test_module_ends_with_its_guard(self):
        offenders = []
        for rel, path in _iter_test_modules():
            with open(path, encoding='utf-8') as fh:
                try:
                    after = statements_after_guard(fh.read())
                except SyntaxError:
                    continue
            if after:
                offenders.append(f'{rel}: statements after the __main__ guard at lines {after}')
        self.assertEqual(offenders, [], 'move the guard to the end of the file:\n' + '\n'.join(offenders))


if __name__ == '__main__':
    unittest.main()
