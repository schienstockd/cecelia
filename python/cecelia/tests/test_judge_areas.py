"""`scripts/judge/areas.py`: the one table behind the chart's rows and the issues' `area:` labels."""
import unittest

from cecelia.tests.test_judge_issues import load_judge

areas = load_judge("areas")


class AreasTest(unittest.TestCase):
    def test_one_file_with_two_areas_is_split_by_the_title(self):
        f = "python/cecelia/utils/correction_utils.py"
        self.assertEqual(areas.issue_area(f, "Drift correction leaves motion"), "Drift correction")
        self.assertEqual(areas.issue_area(f, "Bleedthrough fit reads one part of a frame"), "AF correction")
        self.assertEqual(areas.issue_area("python/cecelia/utils/smooth_utils.py", "The more a movie drifted"), "Smoothing")
        self.assertEqual(areas.issue_area("app/src/checks.jl", "Drift is not checked"), "Record & checks")

    def test_every_issue_area_has_a_chart_row_and_a_short_label(self):
        self.assertLessEqual({row for _, row, _ in areas.FINE}, set(areas.AREAS))
        for name in areas.LABELS:
            self.assertLessEqual(len(name), 50)   # GitHub's limit

    def test_a_title_votes_by_the_chart_rows_only(self):
        self.assertEqual(areas.title_area("Region composition per mm² from a tissue outline"), "Populations & clusters")

    def test_no_file_or_no_rule_is_other(self):
        self.assertEqual((areas.issue_area(None, "Drift"), areas.issue_area("LICENSE")), ("other", "other"))
        self.assertIsNone(areas.chart_area("LICENSE"))


if __name__ == "__main__":
    unittest.main()
