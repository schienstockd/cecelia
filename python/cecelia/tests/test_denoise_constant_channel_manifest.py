"""RESULT-REVIEW: result-ae57b389

Pooled SUPPORT training on two channels where the second has one value on every pooled plane, so it is
left out of training. The manifest still named it, and the vault showed a model trained on a channel it
never saw. The right record is the first channel only, as a perChannel run of the same data writes.

Skipped without `app/` or torch + coastal.support (the runner imports them at module scope).
"""
import json
import os
import unittest

from cecelia.tests import test_denoise_trainer as trainer


@unittest.skipUnless(trainer._RUNNER.is_file(), f'runner not present at {trainer._RUNNER}')
@unittest.skipUnless(trainer._HAS_TORCH, 'torch + coastal.support required')
class ConstantChannelManifestTest(unittest.TestCase):
    SHAPE = trainer.SupportTrainerSmokeTest.SHAPE
    setUp = trainer.SupportTrainerSmokeTest.setUp
    _train = trainer.SupportTrainerSmokeTest._train
    _set_channel = trainer.SupportTrainerSmokeTest._set_channel

    def test_the_manifest_names_the_trained_channel_only(self):
        self._set_channel(1, 0)
        model_path = os.path.join(self.dir, 'vault', 'tiny.pt')
        self._train(model_path)
        with open(os.path.splitext(model_path)[0] + '.json', encoding='utf-8') as f:
            manifest = json.load(f)
        self.assertEqual(manifest['channels'], ['CH1'])
        self.assertEqual(manifest['training']['channelIndices'], [0])


if __name__ == '__main__':
    unittest.main()
