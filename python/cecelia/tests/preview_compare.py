"""The preview worker's reply to a model comparison, for one 10x10 px cell on an image with the given
`<Pixels>` size attributes. Not a test itself; the store the reply names is stubbed."""
import importlib.util
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

import numpy as np
import ome_types

from cecelia.utils.dim_utils import DimUtils

_WORKER = Path(__file__).resolve().parents[3] / 'preview' / 'preview_worker.py'


def compare_reply(size_attributes):
    spec = importlib.util.spec_from_file_location('preview_worker', _WORKER)
    worker = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(worker)
    du = DimUtils(ome_types.from_xml(
        '<?xml version="1.0" encoding="UTF-8"?><OME xmlns="http://www.openmicroscopy.org/Schemas/OME/2016-06">'
        '<Image ID="Image:0"><Pixels ID="Pixels:0" DimensionOrder="XYZCT" Type="uint16" SizeT="1" SizeZ="1" '
        f'SizeC="1" SizeY="30" SizeX="40" {size_attributes}><Channel ID="Channel:0:0" SamplesPerPixel="1"/>'
        '</Pixels></Image></OME>'), use_channel_axis=True)
    du.calc_image_dimensions((1, 1, 1, 30, 40))
    cell = np.zeros((30, 40), np.uint32)
    cell[5:15, 5:15] = 1
    ctx = SimpleNamespace(compare={'id': 'a', 'reference': True}, dim_utils=du, im_path='/none', task_dir='/none',
                          value_name='default', bounds={})
    with mock.patch.object(worker, '_stage_labels_store', return_value='/none'):
        return worker._labels_reply(ctx, cell, cell, ['Y', 'X'], [30, 40], {})['compare']
