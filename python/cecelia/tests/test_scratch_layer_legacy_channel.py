"""RESULT-REVIEW: result-7dd47e3c

An unlabelled image's channels are the 1-based placeholders `CH1`, `CH2`, … (`unique_channel_names`,
app/src/model/image.jl). The old 0-based spelling `Ch1` meant channel 1, so a case-only match of `Ch1`
to `CH1` (channel 0) would put the scratch image in place of the wrong channel, with no error. It is
refused, as `label_props_utils._legacy_placeholder_shift` refuses it for cell data."""
import unittest

from cecelia.scratch import layers


class LegacyPlaceholderChannelTest(unittest.TestCase):
    def test_the_old_zero_based_spelling_is_refused_not_shifted(self):
        with self.assertRaisesRegex(ValueError, "only in case"):
            layers.layer_channel("Ch1", ["CH1", "CH2", "CH3"], 3)

    def test_the_placeholder_as_listed_still_resolves(self):
        self.assertEqual(layers.layer_channel("CH2", ["CH1", "CH2", "CH3"], 3), 1)


if __name__ == "__main__":
    unittest.main()
