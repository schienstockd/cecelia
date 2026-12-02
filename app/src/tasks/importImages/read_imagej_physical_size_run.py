"""
Independently re-derive PhysicalSizeZ from a source TIFF's ImageJ metadata.

bioformats2raw correctly converts X/Y pixel size to micrometers (via the standard TIFF
XResolution/YResolution + ResolutionUnit tags) but does not apply the same conversion to Z (from
ImageJ's own `spacing` tag) when the file's calibration unit isn't already micron — it writes the
raw, unconverted `spacing` value straight into PhysicalSizeZ. ImageJ's ImageDescription tag carries
`unit` + `spacing` directly, so we can recompute the correct micrometer value ourselves without
touching bioformats2raw. Called by the Julia ImportOmezarr task handler, only for TIFF sources.

Parameter contract (JSON written by Julia):
  imPath     - absolute path to the ORIGINAL source file (pre-conversion)
  resultPath - absolute path to write the result JSON to

Result JSON: {"PhysicalSizeZ": <float, µm>, "sourceUnit": <str>} when the Z spacing needs correcting,
and {"xyUnitless": true} when the TIFF's XY scale carries no unit at all
(`ome_xml_utils.tiff_xy_unitless`) — Bio-Formats labels that number µm anyway. {} otherwise.
"""

import cecelia.utils.ome_xml_utils as ome_xml_utils
import cecelia.utils.script_utils as script_utils
from cecelia.utils.atomic_io import write_json_atomic

# ImageJ calibration unit → micrometers — the shared table (cecelia.utils.units)
from cecelia.utils.units import LENGTH_UNIT_UM as _UNIT_TO_MICRON


def run(params):
    log = script_utils.get_logfile_utils(params)

    im_path     = params['imPath']
    result_path = params['resultPath']
    result = {}

    try:
        meta = ome_xml_utils.read_imagej_metadata(im_path)
    except Exception as e:
        meta = None
        log.log(f'>> not a readable TIFF, skipping ImageJ Z-spacing check: {e}')

    if meta:
        unit    = str(meta.get('unit', '')).lower()
        spacing = meta.get('spacing')
        factor  = _UNIT_TO_MICRON.get(unit)

        if spacing is not None and factor is not None and unit not in ('micron', 'microns', 'um', 'µm', 'micrometer'):
            result = {'PhysicalSizeZ': float(spacing) * factor, 'sourceUnit': unit}
            log.log(f'>> ImageJ spacing={spacing} unit={unit} -> PhysicalSizeZ={result["PhysicalSizeZ"]} um')
        elif spacing is not None and factor is None:
            log.log(f'>> ImageJ unit "{unit}" has no known micron conversion, skipping')

    try:
        if ome_xml_utils.tiff_xy_unitless(im_path):
            result['xyUnitless'] = True
            log.log('>> TIFF XY scale has no unit (ResolutionUnit NONE, no ImageJ/OME unit)')
    except Exception as e:
        log.log(f'>> could not read TIFF resolution tags: {e}')

    write_json_atomic(result_path, result)


def main():
    params = script_utils.script_params()
    if params is None:
        print('[ERROR] No params file provided (--params missing or not found)', flush=True)
        raise SystemExit(1)
    run(params)


if __name__ == '__main__':
    main()
