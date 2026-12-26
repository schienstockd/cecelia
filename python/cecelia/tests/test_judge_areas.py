"""`cecelia.effectiveness.areas`: the one table behind the chart's rows and the issues' `area:` labels."""
import unittest

from cecelia.effectiveness import areas


class AreasTest(unittest.TestCase):
    def test_one_file_with_two_areas_is_split_by_the_title(self):
        f = "python/cecelia/utils/correction_utils.py"
        self.assertEqual(areas.issue_area(f, "Drift correction leaves motion"), "Drift correction")
        self.assertEqual(areas.issue_area(f, "Bleedthrough fit reads one part of a frame"), "AF correction")
        self.assertEqual(areas.issue_area("python/cecelia/utils/smooth_utils.py", "The more a movie drifted"), "Smoothing")
        self.assertEqual(areas.issue_area("app/src/checks.jl", "Drift is not checked"), "Record & checks")

    def test_every_issue_area_has_a_row_and_a_short_label(self):
        self.assertLessEqual({row for _, row, _ in areas.FINE}, set(areas.AREAS))
        for name in areas.LABELS:
            self.assertLessEqual(len(name), 50)   # GitHub's limit

    def test_spatial_analysis_is_one_area_whatever_the_language(self):
        for f in ("app/src/tasks/spatialAnalysis/cellContacts.jl", "python/cecelia/utils/region_edge_utils.py",
                  "python/cecelia/utils/spatial_pattern_utils.py", "app/src/spatial.jl",
                  "app/src/plotDefinitions/spatial_interactions.json", "frontend/src/modules/SpatialAnalysisModule.vue"):
            self.assertEqual((areas.issue_area(f), areas.file_area(f)), ("Spatial analysis", "Populations & clusters"))

    def test_the_hmm_fit_is_with_the_behaviour_tasks(self):
        self.assertEqual(areas.issue_area("app/src/behaviour/hmm.jl"), "Behaviour states")

    def test_a_title_votes_by_the_main_rows_only(self):
        self.assertEqual(areas.title_area("Region composition per mm² from a tissue outline"), "Populations & clusters")

    def test_no_file_or_no_rule_is_other(self):
        self.assertEqual((areas.issue_area(None, "Drift"), areas.issue_area("LICENSE")), ("other", "other"))
        self.assertIsNone(areas.file_area("LICENSE"))


if __name__ == "__main__":
    unittest.main()
