"""RESULT-REVIEW: result-9478fa41

SUPPORT training on two movies where the second has one value on every pooled plane, so it gives no
training volume. The manifest's `imageUids` and the QC's `nImages` still counted it. The right record is
the first movie only.

Skipped without `app/` or torch + coastal.support (the runner imports them at module scope).
"""
import json
import os
import unittest

import zarr

import cecelia.utils.ome_xml_utils as ome_xml_utils
import cecelia.utils.zarr_utils as zarr_utils
from cecelia.tests import test_denoise_trainer as trainer


@unittest.skipUnless(trainer._RUNNER.is_file(), f'runner not present at {trainer._RUNNER}')
@unittest.skipUnless(trainer._HAS_TORCH, 'torch + coastal.support required')
class BlankMovieManifestTest(unittest.TestCase):
    SHAPE = trainer.SupportTrainerSmokeTest.SHAPE
    setUp = trainer.SupportTrainerSmokeTest.setUp
    _train = trainer.SupportTrainerSmokeTest._train
    _set_channel = trainer.SupportTrainerSmokeTest._set_channel

    def test_the_blank_movie_is_not_counted(self):
        # a second movie like setUp's, blank throughout
        src = self.in_path
        blank = os.path.join(self.dir, 'blank.ome.zarr')
        du_xml = ome_xml_utils.load_ome_xml(src)
        du = trainer.DimUtils(du_xml, use_channel_axis=True)
        shape = zarr.open_group(src, mode='r')['0'].shape
        du.calc_image_dimensions(shape)
        _, level0, _ = zarr_utils.open_multiscales_for_writing(blank, tuple(shape), 'uint16', du, nscales=1)
        level0[:] = 0
        ome_xml_utils.save_meta_in_zarr(blank, omexml=du_xml)

        model_path = os.path.join(self.dir, 'vault', 'tiny.pt')
        qc_path = os.path.join(self.dir, 'qc.json')
        self._train(model_path, qcOutPath=qc_path, trainChannels=[0], channelNames=['CH1'],
                    movies=[{'uID': 'good', 'imPath': src}, {'uID': 'blank', 'imPath': blank}])
        with open(os.path.splitext(model_path)[0] + '.json', encoding='utf-8') as f:
            self.assertEqual(json.load(f)['training']['imageUids'], ['good'])
        with open(qc_path, encoding='utf-8') as f:
            self.assertEqual(json.load(f)['nImages'], 1)


if __name__ == '__main__':
    unittest.main()
