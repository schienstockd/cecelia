"""Unit tests for the mechanical maintainability lint — `python/cecelia/effectiveness/maintainability_lint.py`
— and the shared diff parser it builds on (`git_context.parse_diff`)."""
import json
import os
import pathlib
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness.git_context import parse_diff
from cecelia.effectiveness.maintainability_lint import (
    REUSE_RULES,
    comment_text,
    format_section,
    is_task_file,
    lint_diff,
    looks_like_uid,
    marker_findings,
    run_maintainability_lint,
)


def _diff(path: str, added: list[str], *, context: list[str] = (), removed: list[str] = (),
          new: bool = False) -> str:
    """A one-hunk staged diff for `path`: context lines, then removals, then additions."""
    head = f"diff --git a/{path} b/{path}\n"
    head += "new file mode 100644\n--- /dev/null\n" if new else f"--- a/{path}\n"
    head += f"+++ b/{path}\n@@ -1,{len(context) + len(removed)} +1,{len(context) + len(added)} @@\n"
    body = [f" {c}" for c in context] + [f"-{r}" for r in removed] + [f"+{a}" for a in added]
    return head + "\n".join(body) + "\n"


def _lint(diff: str, lines: dict[str, int] | None = None):
    return lint_diff(diff, after_lines=lambda p: (lines or {}).get(p))


class ParseDiffTest(unittest.TestCase):
    def test_files_hunks_and_new_side_line_numbers(self):
        diff = _diff("a.jl", ["x", "y"], context=["c"], removed=["old"]) + _diff("b.ts", ["z"], new=True)
        a, b = parse_diff(diff)
        self.assertEqual((a.path, a.is_new, b.path, b.is_new), ("a.jl", False, "b.ts", True))
        self.assertEqual([(ln.text, ln.lineno) for ln in a.added], [("x", 2), ("y", 3)])
        self.assertEqual([ln.text for ln in a.removed], ["old"])

    def test_header_lines_are_not_body(self):
        # `--- a/…` / `+++ b/…` sit before the first `@@` and must not count as a removal / addition.
        [fd] = parse_diff(_diff("a.jl", ["x"]))
        self.assertEqual(([ln.text for ln in fd.added], fd.removed), (["x"], []))


class CommentTextTest(unittest.TestCase):
    def test_hash_and_slash_comments(self):
        self.assertEqual(comment_text("a.jl", "    # hello"), "hello")
        self.assertEqual(comment_text("a.py", "x = 1  # trailing"), "trailing")
        self.assertEqual(comment_text("a.ts", "  // hello"), "hello")
        self.assertEqual(comment_text("a.ts", "const x = 1 // trailing"), "trailing")

    def test_code_and_strings_are_not_comments(self):
        self.assertIsNone(comment_text("a.jl", 'x = "a # b"'))
        self.assertIsNone(comment_text("a.ts", "const u = 'http://x'"))
        self.assertIsNone(comment_text("a.jl", "x = 1"))


class DatasetUidTest(unittest.TestCase):
    # Every real uid the 600-PR replay found, plus the doc's own examples. The filter was tuned on
    # that replay, so this list is the guard against a later tweak dropping a real one.
    REAL = ("fXgbTl 4kS67f 2h06xA Dml3RG f8gzA2 x4E5HU VJy1Nx SispLk nG1jSi ttRMjQ p6t4mC "
            "c91ICQ 3w4IY5 1SqevM p6T4MC EaMaVq 35uedD WIaUjL").split()
    # The word shapes the same replay flagged before the filter was tightened.
    NOISE = "GitHub SetBar UiMark show3D cpSAM2 setAll useApi UInt16 abcdef ABCDEF".split()

    def test_real_uids_flagged(self):
        self.assertEqual([t for t in self.REAL if not looks_like_uid(t)], [])

    def test_word_shapes_not_flagged(self):
        self.assertEqual([t for t in self.NOISE if looks_like_uid(t)], [])


class IncidentHistoryTest(unittest.TestCase):
    def _checks(self, path, added, **kw):
        return [f.check for f in _lint(_diff(path, added, **kw))]

    def test_each_pattern(self):
        self.assertEqual(self._checks("app/src/x.jl", ["# a live turn on 4kS67f came back"]),
                         ["incident:dataset_uid"])
        self.assertEqual(self._checks("frontend/src/x.ts", ["// Maintainer, 2026-09-10: keep it"]),
                         ["incident:dated_authorship"])
        self.assertEqual(self._checks("app/src/x.jl", ["# same class as commit 860da24b"]),
                         ["incident:commit_sha"])
        self.assertEqual(self._checks("frontend/src/x.ts", ["// see P9 slice 4"]),
                         ["incident:phase_code"])

    def test_only_added_comment_lines(self):
        self.assertEqual(self._checks("app/src/x.jl", ['uid = "4kS67f"']), [])
        self.assertEqual(self._checks("app/src/x.jl", ["x = 1"], context=["# on 4kS67f"]), [])

    def test_tests_and_docs_are_skipped(self):
        self.assertEqual(self._checks("python/cecelia/tests/test_x.py", ["# fixture 4kS67f"]), [])
        self.assertEqual(self._checks("notes.md", ["on 4kS67f"]), [])

    def test_constant_provenance_is_protected(self):
        # `MAINTAINABILITY.md` → *No incident history*: a measurement defending the number is kept.
        added = ["// Measured on f8gzA2, 2026-09-04: 0.12 s per plane", "export const GATED_SEC_PER_PLANE = 0.12"]
        self.assertEqual(self._checks("frontend/src/tasks/smoothVis.ts", added), [])

    def test_exempt_marker_on_line_or_above(self):
        self.assertEqual(self._checks("app/src/x.jl", ["# 4kS67f  MAINT-EXEMPT: parser example"]), [])
        self.assertEqual(self._checks("app/src/x.jl", ["# MAINT-EXEMPT: parser example", "# token 3w4IY5"]), [])
        self.assertEqual(self._checks("app/src/x.jl", ["# MAINT-EXEMPT:", "# token 3w4IY5"]),
                         ["incident:dataset_uid"])


class SizeTest(unittest.TestCase):
    TASK = "app/src/tasks/segment/cellpose.jl"

    def test_line_count_is_only_read_for_task_files(self):
        # Counting lines reads the staged copy as text; a binary fixture in the diff must not be read.
        binary = ("diff --git a/test-data/x.bin b/test-data/x.bin\nnew file mode 100644\n"
                  "index 00000000..c5f8edf4\nBinary files /dev/null and b/test-data/x.bin differ\n")
        read = []
        lint_diff(binary + _diff(self.TASK, ["x"]), after_lines=lambda p: read.append(p) or 1)
        self.assertEqual(read, [self.TASK])

    def test_git_output_of_a_binary_blob_is_none(self):
        # The staged-copy reader underneath: `git show` of a binary file is not text.
        from cecelia.effectiveness.git_context import git_output
        with tempfile.TemporaryDirectory() as d:
            for args in (["init", "-q"], ["config", "user.email", "t@t"], ["config", "user.name", "t"]):
                git_output(*args, cwd=d)
            pathlib.Path(d, "x.bin").write_bytes(bytes([0x94, 0xff, 0x00, 0x80]) * 64)
            git_output("add", "x.bin", cwd=d)
            self.assertIsNone(git_output("show", ":x.bin", cwd=d))

    def _size(self, path, added, after, **kw):
        return [f.detail for f in _lint(_diff(path, ["x"] * added, **kw), {path: after}) if f.check == "size"]

    def test_crossing_the_limit(self):
        self.assertEqual(self._size(self.TASK, 43, 242), ["199 → 242 lines, crosses 200"])

    def test_growth_past_the_limit(self):
        self.assertEqual(self._size(self.TASK, 57, 267), ["210 → 267 lines, +57 past 200"])
        self.assertEqual(self._size(self.TASK, 19, 400), [])  # old debt, small change: quiet

    def test_under_the_limit(self):
        self.assertEqual(self._size(self.TASK, 50, 200), [])

    def test_task_files_only(self):
        self.assertTrue(is_task_file(self.TASK))
        for path in ("app/src/tasks/task.jl", "app/src/tasks/chain/execute.jl",
                     "app/src/tasks/scheduler/run.jl", "app/src/tasks/task/spec.jl",
                     "app/src/tasks/testTasks/set_task.jl", "app/src/gating/x.jl"):
            self.assertFalse(is_task_file(path), path)


class FormatSectionTest(unittest.TestCase):
    def test_tails(self):
        self.assertEqual(format_section([], files_checked=0), "_Maintainability lint: skipped — no source files_")
        self.assertEqual(format_section([], files_checked=3), "_Maintainability lint: run — nothing flagged_")

    def test_warnings_name_location_and_fix(self):
        section = format_section(_lint(_diff("app/src/x.jl", ["# on 4kS67f"])), files_checked=1)
        self.assertIn("`app/src/x.jl:1`", section)
        self.assertIn("dataset uid", section)
        self.assertIn("MAINT-EXEMPT", section)
        self.assertTrue(section.endswith("_Maintainability lint: run_"))


class RunMaintainabilityLintTest(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmp.cleanup)
        self.log_path = pathlib.Path(self._tmp.name) / "events.jsonl"
        patch = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(self.log_path)})
        patch.start()
        self.addCleanup(patch.stop)

    def test_emits_one_event_with_the_flagged_locations(self):
        diff = _diff("app/src/x.jl", ["# on 4kS67f"]) + _diff("notes.md", ["prose"])
        run_maintainability_lint(diff, after_lines=lambda p: None, branch="feat/x")
        [event] = [json.loads(ln) for ln in self.log_path.read_text(encoding="utf-8").splitlines()]
        self.assertEqual(event["event"], "maintainability_lint_run")
        self.assertEqual(event["branch"], "feat/x")
        payload = event["payload"]
        self.assertEqual((payload["files_checked"], payload["warnings_emitted"]), (1, 1))
        self.assertEqual(payload["findings"], [{"check": "incident:dataset_uid", "path": "app/src/x.jl",
                                                "line": 1, "detail": "4kS67f"}])


# Built split so this file carries no whole marker itself (the hook would guard it, the lint flag it).
_M = "RESULT-" "REVIEW: "


class ReproMarkerTest(unittest.TestCase):
    def test_marker_in_the_header_of_its_own_file_is_clean(self):
        d = _diff("python/cecelia/tests/test_x.py", [f'"""{_M}result-0123abcd — two groups."""', "import x"], new=True)
        self.assertEqual(_lint(d), [])

    def test_marker_inside_a_shared_suite_is_flagged(self):
        d = _diff("app/test/suite/ome_qc.jl", [f"    # kinds. {_M}result-0123abcd"], context=["x"] * 8)
        (f,) = [f for f in _lint(d) if f.check.startswith("marker")]
        self.assertEqual((f.check, f.line, f.detail), ("marker:placement", 9, "result-0123abcd"))
        self.assertIn("own file", format_section([f], files_checked=1))

    def test_a_slug_the_hook_cannot_parse_is_flagged(self):
        d = _diff("python/cecelia/tests/test_y.py", [f'"""{_M}noise-partial-clip — clipped background."""'], new=True)
        (f,) = marker_findings(parse_diff(d)[0])
        self.assertEqual((f.check, f.detail), ("marker:slug", "noise-partial-clip"))

    def test_prose_about_the_marker_is_not_a_marker(self):
        d = _diff("python/cecelia/effectiveness/x.py", ['"""an added `RESULT-REVIEW:` line"""',
                                                         '_M = re.compile(r"RESULT-REVIEW:\\s*(x)")'], context=["a"] * 8)
        self.assertEqual(marker_findings(parse_diff(d)[0]), [])

    def test_a_tests_only_diff_is_still_checked(self):
        d = _diff("python/cecelia/tests/test_z.py", ["x = 1"], new=True)
        self.assertIn("nothing flagged", format_section(_lint(d), files_checked=1))
        with mock.patch("cecelia.effectiveness.maintainability_lint.append_event"):
            self.assertNotIn("skipped", run_maintainability_lint(d, after_lines=lambda p: 1))



class FixtureByPathTest(unittest.TestCase):
    """A new test reaching a fixture by path is flagged; `fixture_for` asks for properties instead."""

    def _checks(self, path, added, **kw):
        return [(f.check, f.line, f.detail) for f in _lint(_diff(path, added, **kw)) if f.check.startswith("fixture")]

    def test_each_way_of_reaching_a_fixture_by_path(self):
        # MAINT-EXEMPT: these strings are the lint's inputs, not fixture reads
        for line, detail in (('    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")', "fixture_path"),
                             ('    h5 = api_fixture("testpr", "1", "KDIeEm")', "api_fixture"),
                             ('    _B = os.path.join(_ROOT, "testpr", "1", "KDIeEm")', "testpr")):
            path = "python/cecelia/tests/test_x.py" if line.lstrip().startswith("_B") else "app/test/suite/x.jl"
            self.assertEqual(self._checks(path, [line]), [("fixture:by_path", 1, detail)], line)

    def test_asking_for_properties_is_clean(self):
        self.assertEqual(self._checks("api/test/suite/x.jl", ['    fx = fixture_for(:cells, :calibrated; need = "multiplex-structure-still")']), [])

    def test_source_files_comments_and_exempt_lines_are_not_flagged(self):
        self.assertEqual(self._checks("app/src/x.jl", ['    p = fixture_path("testpr")']), [])
        self.assertEqual(self._checks("app/test/suite/x.jl", ['    # KDIeEm via fixture_path("testpr") is uncalibrated']), [])
        self.assertEqual(self._checks("app/test/suite/x.jl", [
            '    # MAINT-EXEMPT: reads the table only, no property of the data matters',
            '    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")']), [])

    def test_only_added_lines_and_once_per_hunk(self):
        self.assertEqual(self._checks("app/test/suite/x.jl", ['    @test true'],
                                      context=['    h5 = fixture_path("testpr")']), [])
        two = self._checks("app/test/suite/x.jl", ['    a = fixture_path("testpr")', '    b = fixture_path("testpr")'])
        self.assertEqual(len(two), 1)
        # an exemption on the hunk's first use covers the hunk
        self.assertEqual(self._checks("app/test/suite/x.jl", ['    # MAINT-EXEMPT: reader round-trip',
                                                              '    a = fixture_path("testpr")',
                                                              '    b = fixture_path("testpr")']), [])

    def test_the_warning_names_the_fix(self):
        section = format_section(_lint(_diff("app/test/suite/x.jl", ['    h5 = fixture_path("testpr")'])), files_checked=1)
        self.assertIn("fixture_for(", section)
        self.assertIn("NEEDS.toml", section)
        self.assertIn("MAINT-EXEMPT", section)


#: Per rule: (path, a line that hand-rolls the shape, the line written with the helper).
REUSE_CASES = {
    "atomic_write": ("scripts/x.py", '    OUT.write_text("\\n".join(L), encoding="utf-8")',
                     '    write_atomic(OUT).write("\\n".join(L))'),
    "git_subprocess": ("scripts/x.py", '    sha = subprocess.run(["git", "rev-parse", "HEAD"], cwd=REPO)',
                       '    sha = git_output("rev-parse", "HEAD")'),
    "versioned_unwrap": ("python/cecelia/x.py", '    p = d["filepath"]["_latest"]',
                         '    p = versioned_get_field(d, "filepath")'),
    "hand_built_path": ("app/src/x.jl", '    labels_path = joinpath(img._dir, "labels", f)',
                        '    sidecar = joinpath(img._dir, "data", f)'),
    "outcome_vocab_literal": ("scripts/x.py", '_NOT_FIXED = ("shipped_with_finding", "false_positive")',
                              '    if outcome == "false_positive":'),
    "cluster_prefix_literal": ("app/src/x.jl", '    startswith(c, "clusters.") || continue',
                               '    startswith(c, _cluster_measure_prefix(pt)) || continue'),
    "ui_table": ("frontend/src/components/X.vue", '    <table class="x-stats">',
                 '    <SelectionTable selection-mode="none" :rows="rows" />'),
    "subtree_prefix": ("frontend/src/utils/x.ts", "  g.flat.filter(x => x.path.startsWith(p.path + '/'))",
                       "  g.flat.filter(x => x.path.startsWith(p.path))"),
    "object_dir": ("app/src/tasks/x.jl", '    d = joinpath(proj_dir, "1", image_uid)', "    d = obj_meta_dir(proj_dir, image_uid)"),
    "icon_button": ("frontend/src/components/X.vue",
                    '  <button class="cc-btn cc-btn-ghost" @click="cancel"><i class="pi pi-times" /></button>',
                    '  <button class="cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" @click="cancel"><i class="pi pi-times" /></button>'),
    "path_containment": ("app/src/x.jl", "    ok = startswith(f, normpath(dir) * Base.Filesystem.path_separator)", "    ok = path_inside(dir, f)"),
    "text_query": ("frontend/src/utils/x.ts", "  return query.toLowerCase().split(/\\s+/).filter(Boolean).every(w => hay.includes(w))",
                   "  return matchesQuery([a.name], query)"),
    "image_lookup": ("frontend/src/components/X.vue",
                     "  project.sets.flatMap(s => s.images).find(i => i.uid === uid)?.name",
                     "  project.imageByUid(uid)?.name"),
    "sym_or_string_get": ("api/src/x.jl", '    v = something(get(cfg, :popTypes, nothing), get(cfg, "popTypes", nothing))',
                          '    w = something(get(c, "yLabel", nothing), get(c, "measure", nothing), "")'),
}


class ReuseRulesTest(unittest.TestCase):
    def _checks(self, path, added, **kw):
        return [f.check for f in _lint(_diff(path, added, **kw))]

    def test_every_rule_has_a_case(self):
        self.assertEqual(set(REUSE_CASES), {r.name for r in REUSE_RULES})

    def test_each_rule_fires_on_its_shape_only(self):
        for name, (path, bad, good) in REUSE_CASES.items():
            with self.subTest(name):
                self.assertEqual(self._checks(path, [bad]), [f"reuse:{name}"])
                self.assertEqual(self._checks(path, [good]), [])

    def test_every_way_an_object_dir_was_built_by_hand(self):
        for line in ("p = dirname(dirname(img._dir))", "u = basename(img_project_dir(img))",
                     "f = state_file(joinpath(dirname(img._dir), uid))", 'd = joinpath(projects_dir(), uid, "0", x)'):
            with self.subTest(line):
                self.assertEqual(self._checks("api/src/x.jl", [line]), ["reuse:object_dir"])
        self.assertEqual(self._checks("app/src/model/image.jl", ["p = dirname(dirname(img._dir))"]), [])
        self.assertEqual(self._checks("api/src/x.jl", ['z = joinpath(zarr_path, "0", "0")', "r = dirname(dirname(@__DIR__))"]), [])

    def test_only_added_lines(self):
        path, bad, _ = REUSE_CASES["image_lookup"]
        self.assertEqual(self._checks(path, ["x"], context=[bad]), [])
        self.assertEqual(self._checks(path, ["x"], removed=[bad]), [])

    def test_home_tests_comments_docs_and_exempt_lines_are_quiet(self):
        _, bad, _ = REUSE_CASES["atomic_write"]
        self.assertEqual(self._checks("python/cecelia/utils/atomic_io.py", [bad]), [])
        self.assertEqual(self._checks("python/cecelia/tests/test_x.py", [bad]), [])
        self.assertEqual(self._checks("docs/todo/spike/x.py", [bad]), [])
        self.assertEqual(self._checks("scripts/x.py", ["# " + bad.strip()]), [])
        self.assertEqual(self._checks("scripts/x.py", ["# MAINT-EXEMPT: scratch file", bad]), [])
        self.assertEqual(self._checks("app/src/x.jl", ['  p = f(c)   # "clusters." | "regions." — never hardcoded']), [])

    def test_the_warning_names_the_helper(self):
        path, bad, _ = REUSE_CASES["image_lookup"]
        section = format_section(_lint(_diff(path, [bad])), files_checked=1)
        self.assertIn("imageByUid", section)
        self.assertIn("MAINT-EXEMPT", section)


class ReuseOnWriteHookTest(unittest.TestCase):
    """`.claude/hooks/check_reuse_on_write.py` — the same rules on an Edit / Write's new lines."""

    @classmethod
    def setUpClass(cls):
        import importlib.util
        hook = pathlib.Path(__file__).resolve().parents[3] / ".claude" / "hooks" / "check_reuse_on_write.py"
        spec = importlib.util.spec_from_file_location("check_reuse_on_write", hook)
        cls.hook = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(cls.hook)

    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = pathlib.Path(tmp.name)
        (self.root / ".git").mkdir()
        (self.root / ".claude" / "hooks").mkdir(parents=True)
        (self.root / ".claude" / "hooks" / "check_commit_recital.py").write_text("", encoding="utf-8")
        self.log = self.root / "events.jsonl"
        env = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(self.log)})
        env.start()
        self.addCleanup(env.stop)
        self.file = self.root / "frontend" / "src" / "utils" / "x.ts"
        self.file.parent.mkdir(parents=True)
        _, self.bad, self.good = REUSE_CASES["image_lookup"]

    def _event(self, tool, **ti):
        return {"tool_name": tool, "tool_input": {"file_path": str(self.file), **ti}}

    def test_write_of_a_new_file_is_blocked_with_the_fix(self):
        msg = self.hook.check(self._event("Write", content=f"const a = 1\n{self.bad}\n"))
        self.assertIn("x.ts:2", msg)
        self.assertIn("imageByUid", msg)

    def test_existing_debt_does_not_block_an_unrelated_edit(self):
        self.file.write_text(f"const a = 1\n{self.bad}\n", encoding="utf-8")
        self.assertIsNone(self.hook.check(self._event("Edit", old_string="const a = 1", new_string="const a = 2")))
        self.assertIsNone(self.hook.check(self._event("Write", content=f"const a = 2\n{self.bad}\n")))

    def test_edit_adding_the_shape_is_blocked_at_its_file_line(self):
        self.file.write_text("const a = 1\nconst b = 2\n", encoding="utf-8")
        msg = self.hook.check(self._event("Edit", old_string="const b = 2", new_string=f"const b = 2\n{self.bad}"))
        self.assertIn("x.ts:3", msg)
        self.assertIsNone(self.hook.check(self._event("MultiEdit", edits=[
            {"old_string": "const b = 2", "new_string": f"const b = 2\n{self.good}"}])))

    def test_outside_a_cecelia_checkout_passes(self):
        (self.root / ".claude" / "hooks" / "check_commit_recital.py").unlink()
        self.assertIsNone(self.hook.check(self._event("Write", content=self.bad)))

    def _rows(self):
        return [json.loads(r)["payload"] for r in self.log.read_text(encoding="utf-8").splitlines()]

    def test_blocks_and_exemptions_are_logged(self):
        self.hook.check(self._event("Write", content=f"{self.bad}\n// MAINT-EXEMPT: walks every set on purpose\n{self.bad}\n"))
        rows = self._rows()
        self.assertEqual([(r["ratchet_id"], r["line"], r.get("outcome")) for r in rows],
                         [("reuse:image_lookup", 3, "shipped_with_finding"),
                          ("reuse:image_lookup", 1, None)])

    def test_main_exits_2_on_a_hit_and_0_on_bad_input(self):
        import contextlib, io
        with mock.patch("sys.stdin", io.StringIO(json.dumps(self._event("Write", content=self.bad)))), \
                contextlib.redirect_stderr(io.StringIO()) as err:
            self.assertEqual(self.hook.main(), 2)
        self.assertIn("imageByUid", err.getvalue())
        with mock.patch("sys.stdin", io.StringIO("not json")):
            self.assertEqual(self.hook.main(), 0)


if __name__ == "__main__":
    unittest.main()
