"""Read calibration out of an Imaris `.ims` that Bio-Formats does not put in the OME model.

`ImarisHDFReader` loads the file's timing into Bio-Formats' *original metadata* table — the
unstructured key/value dump ImageJ prints under "Show Info" — and never promotes it into the OME
model. Measured on a 180-timepoint Imaris 11 file:

    Pixels TimeIncrement = null
    PlaneCount           = 0          (so there is no per-plane DeltaT either)

while the same table shows `Time_Step = 30.000` and 180 wall-clock `TimePointN` stamps 30 s apart. So
bioformats2raw has nothing to write, the converted store carries no interval at all, and cecelia
correctly refuses to invent one (docs/OBJECTMODEL.md → *a `unit` on the t axis means the interval is
KNOWN*). The number is in the file; it just never reaches us through Bio-Formats. This reads it
directly, the same way `read_imagej_physical_size_run.py` re-derives Z spacing for ImageJ TIFFs.

Three sources, best first — see `time_increment`.
"""
import os
import re
from datetime import datetime

#: Fractional tolerance on the gap between consecutive timepoints. Acquisition clocks jitter by a
#: frame or two of scan time; a genuinely irregular series (a paused or resumed acquisition, a fast
#: start) is a different animal and must NOT be flattened to its median — its interval comes from its
#: steady part only, and is flagged with the frames that deviate (`steady_interval`).
UNIFORM_TOL = 0.05

#: Imaris stores `DataSetTimes/Time` Birth/Death in nanoseconds.
_NS_PER_S = 1e9

_TIMESTAMP_FORMATS = (
    '%Y-%m-%d %H:%M:%S.%f',
    '%Y-%m-%d %H:%M:%S',
)


def _h5py():
    """Imported lazily — the `cecelia` IO tier does not depend on h5py, and only Imaris needs it."""
    import h5py
    return h5py


def _attr(group, key):
    """An Imaris attribute as a string. They are stored as arrays of one-byte chars, not as strings."""
    if key not in group.attrs:
        return None
    v = group.attrs[key]
    if hasattr(v, 'tolist'):
        v = v.tolist()
        if isinstance(v, list):
            return b''.join(x if isinstance(x, bytes) else str(x).encode() for x in v).decode(
                'utf-8', 'replace')
        if isinstance(v, bytes):
            return v.decode('utf-8', 'replace')
    return str(v)


def summarise_gaps(gaps, tol=UNIFORM_TOL, resolution=0.0):
    """`(interval, uniform, spread)` for a list of consecutive gaps in seconds.

    `interval` is the median, `spread` the largest fractional deviation from it. A caller must only
    record the interval when `uniform` — see `UNIFORM_TOL`.

    `resolution` is how finely the stamps behind the gaps were recorded, in seconds (0 = exact). Imaris
    writes whole-second `TimePointN` stamps for some sources (a Zeiss Elyra SIM file), so a steady
    5.1 s series reads back as gaps of 5 and 6 — 20% apart, which the per-gap `tol` calls irregular.
    For rounded stamps a series is also uniform when the stamps fit one steady interval once the
    rounding is undone (`_rounded_uniform`); the interval is then the MEAN gap — span over count, where
    the rounding cancels — not the rounded median. The allowance only ever adds: a series the per-gap
    rule accepts stays accepted. Anything it cannot tell from a rate change gets no interval.
    """
    if not gaps:
        return None, False, None
    ordered = sorted(gaps)
    n = len(ordered)
    median = ordered[n // 2] if n % 2 else (ordered[n // 2 - 1] + ordered[n // 2]) / 2
    if median <= 0:
        return None, False, None
    spread = max(abs(g - median) for g in gaps) / median
    if resolution > 0:
        mean = sum(gaps) / n
        return mean, spread <= tol or _rounded_uniform(gaps, mean, tol, resolution), spread
    return median, spread <= tol, spread


def _rounded_uniform(gaps, interval, tol, resolution):
    """Whether stamps rounded to `resolution` could come from a steady series: every true gap within
    `tol / 2` of `interval`, the times before rounding unknown but each inside its stamp's band.

    Each true time lies somewhere in its stamp's rounding band `[stamp, stamp + resolution]`. Walking the
    series, the range a true time can take is the previous range plus one allowed gap, cut to the band;
    an empty range means no such series exists — a pause, or a rate change. A steady 5.1 s series
    rounded to the second alternates gaps of 5 and 6 and never empties it.

    The allowed gap is `interval ± tol/2`, not `± tol`: `interval` is the MEAN, which sits inside a rate
    change, and a full `± tol` around it would pass a 30 s series that slows to 32 s (spread 6.7% from
    its median) only because its stamps are rounded.
    """
    lo_step, hi_step = interval * (1 - tol / 2), interval * (1 + tol / 2)
    lo, hi, at = 0.0, float(resolution), 0.0
    for g in gaps:
        at += g
        lo, hi = max(lo + lo_step, at), min(hi + hi_step, at + resolution)
        if lo > hi:
            return False
    return True


def steady_interval(gaps, tol=UNIFORM_TOL, resolution=0.0):
    """The interval of an IRREGULAR series' steady part, as `(interval, (start, stop), deviating)`, or
    None when it has no steady part. `gaps[start:stop]` is the longest run it was measured on;
    `deviating` lists the gap indices that don't fit it — never empty for a series `summarise_gaps`
    calls irregular.

    A Zeiss Elyra SIM file (VYZ9TQ) starts with gaps of 2, 3, 2 s and then runs at a steady ~5.26 s for
    54 gaps: its interval is 5.26 s, with the first frames flagged — not "no interval". Definition:

      1. runs — every maximal run of two or more consecutive gaps that `summarise_gaps` calls uniform
         (the whole-series rule, same `tol` / `resolution`), with its interval (median; mean for
         rounded stamps);
      2. the steady run is the LONGEST (the earliest on a tie) — never a short run that straddles a
         rate change, whose in-between interval would sit within `tol` of both rates;
      3. a gap is covered when it lies in a run whose interval is within `tol` of the steady one AND
         is itself within `tol` (plus `resolution`) of it;
      4. it is the series' interval only when it covers MORE THAN HALF of all gaps. Otherwise None:
         random gaps, or two halves at different rates, have no one interval to record.

    Coverage counts runs anywhere, not one unbroken run, so a single pause in the middle of a steady
    series still yields its interval with the pause flagged. A gap counts only inside a run (never on
    its own), so whole-second stamps of random gaps rarely pass: one gap of 5 s fits a 5.3 s series
    after rounding, but a run of them must fit it jointly (`_rounded_uniform`). Random gaps of only
    1–4 s stamped to the second can still pass — at that resolution they cannot be told from a 2.5 s
    series, as for `summarise_gaps` itself.
    """
    n = len(gaps)
    if n < 2:
        return None
    # Maximal uniform runs by two pointers: `stop` never moves back, so O(n) window checks. The
    # earliest start per stop is the longest run ending there.
    starts, stop = {}, 0
    for start in range(n - 1):
        stop = max(stop, start + 1)
        while stop < n and summarise_gaps(gaps[start:stop + 1], tol, resolution)[1]:
            stop += 1
        if stop - start >= 2 and stop not in starts and summarise_gaps(gaps[start:stop], tol, resolution)[1]:
            starts[stop] = start
    runs = [(start, stop, summarise_gaps(gaps[start:stop], tol, resolution)[0])
            for stop, start in starts.items()]
    if not runs:
        return None
    start, stop, interval = max(runs, key=lambda r: (r[1] - r[0], -r[0]))
    covered = [False] * n
    for a, b, other in runs:
        if abs(other - interval) <= tol * interval:
            for i in range(a, b):
                covered[i] = covered[i] or abs(gaps[i] - interval) <= tol * interval + resolution
    if sum(covered) * 2 <= n:
        return None
    deviating = [i for i, c in enumerate(covered) if not c]
    # Every gap within `tol` of the steady interval, yet the series failed the whole-series rule (its
    # median sits elsewhere): the gaps outside the steady run are the unverified ones, so flag those.
    # Never empty — the run itself passed that rule, so it can't be the whole series.
    return interval, (start, stop), deviating or [i for i in range(n) if not start <= i < stop]


def deviating_frames(deviating):
    """Gap indices → 0-based frame ranges `[first, last]`: gap `i` runs from frame `i` to `i + 1`, and
    consecutive deviating gaps merge into one range."""
    out = []
    for i in deviating:
        if out and out[-1][1] == i:
            out[-1][1] = i + 1
        else:
            out.append([i, i + 1])
    return out


def gap_timing(gaps, tol=UNIFORM_TOL, resolution=0.0):
    """The frame interval a list of measured gaps (seconds) supports, as a dict — or None when the gaps
    are empty or degenerate. The one rule for every reader of per-frame timestamps (Imaris
    `time_increment`, Immunemap `time_step_timing`; Julia's OME `DeltaT` reader ports it,
    `_gap_timing` in `omezarr/gap_timing.jl`, pinned to this by `app/test/golden/steady_interval.json`):

    - uniform (`summarise_gaps`): `{TimeIncrement, uniform: True, spread}`;
    - irregular with a steady part (`steady_interval`): `{TimeIncrement, uniform: False, spread,
      steadyFrames: [start, stop], irregularFrames: [[first, last], …]}` — 0-based frames;
    - irregular with none: `{uniform: False, spread, median, reason}` — no `TimeIncrement`.
      Deliberately not the median: a plausible number here would be indistinguishable downstream
      from a measured one.
    """
    interval, uniform, spread = summarise_gaps(gaps, tol=tol, resolution=resolution)
    if interval is None:
        return None
    if uniform:
        return {'TimeIncrement': interval, 'uniform': True, 'spread': spread}
    steady = steady_interval(gaps, tol=tol, resolution=resolution)
    if steady is None:
        return {'uniform': False, 'spread': spread, 'median': interval,
                'reason': f'gaps vary by {spread:.1%} — no steady interval'}
    step, (start, stop), deviating = steady
    return {'TimeIncrement': step, 'uniform': False, 'spread': spread,
            'steadyFrames': [start, stop], 'irregularFrames': deviating_frames(deviating)}


def _from_dataset_times(f):
    """`DataSetTimes/Time` — a per-timepoint record whose `Birth` is nanoseconds from the start.

    The best source: numeric, exact, and written for every Imaris timelapse regardless of the
    acquisition software that fed the converter.
    """
    ds = f.get('DataSetTimes/Time')
    if ds is None or len(ds) < 2:
        return None
    names = getattr(ds.dtype, 'names', None) or ()
    if 'Birth' not in names:
        return None
    births = [float(row['Birth']) / _NS_PER_S for row in ds[...]]
    return [births[i + 1] - births[i] for i in range(len(births) - 1)], 0.0, None


def _from_timepoint_stamps(f):
    """`DataSetInfo/TimeInfo/TimePointN` — wall-clock stamps, one per timepoint (1-based), as
    `(gaps, resolution, frames)`: `resolution` is 1 s when no stamp carries fractional seconds, and
    `frames` the 0-based timepoint of each stamp. Gaps are PER FRAME (`per_frame_gaps`): a timepoint
    with no stamp leaves a gap spanning two frames, which is two intervals, not a pause."""
    ti = f.get('DataSetInfo/TimeInfo')
    if ti is None:
        return None
    idx = sorted(int(m.group(1)) for m in
                 (re.fullmatch(r'TimePoint(\d+)', k) for k in ti.attrs) if m)
    if len(idx) < 2:
        return None
    stamps = []
    whole_seconds = True
    for i in idx:
        raw = _attr(ti, f'TimePoint{i}')
        # `%f` takes at most six fractional digits; Imaris writes nine for a file converted from a
        # Zeiss .lsm (`12:20:54.742000000`). Nanoseconds are far below any frame interval.
        raw = re.sub(r'(\.\d{6})\d+$', r'\1', raw.strip()) if isinstance(raw, str) else raw
        if isinstance(raw, str) and '.' in raw:
            whole_seconds = False
        for fmt in _TIMESTAMP_FORMATS:
            try:
                stamps.append(datetime.strptime(raw.strip(), fmt))
                break
            except (ValueError, AttributeError):
                continue
        else:
            return None                      # one unparseable stamp invalidates the series
    frames = [i - 1 for i in idx]
    return (per_frame_gaps(frames, [(s - stamps[0]).total_seconds() for s in stamps]),
            1.0 if whole_seconds else 0.0, frames)


def per_frame_gaps(frames, times):
    """Gaps between consecutive stamped frames, each divided by the number of frames it spans: a
    frame with no stamp is a missing STAMP, not a missing interval. The same rule as the OME `DeltaT`
    reader (`_delta_t_fallback`, which skips a `TheT` the same way). Gap `k` runs from stamped frame
    `frames[k]` to `frames[k + 1]` — `to_stamped_frames` maps a `gap_timing` result back."""
    return [(times[k + 1] - times[k]) / (frames[k + 1] - frames[k]) for k in range(len(frames) - 1)]


def to_stamped_frames(timing, frames):
    """A `gap_timing` result over `per_frame_gaps` with its `steadyFrames` / `irregularFrames`
    (indices into the stamped frames) mapped to the series' own 0-based frames."""
    out = dict(timing)
    if 'steadyFrames' in out:
        out['steadyFrames'] = [frames[i] for i in out['steadyFrames']]
    if 'irregularFrames' in out:
        out['irregularFrames'] = [[frames[a], frames[b]] for a, b in out['irregularFrames']]
    return out


# The NOMINAL interval a vendor's software was set to, in seconds, by the group Imaris copies it into:
# Olympus `.oir` and Zeiss `.lsm` sources. Last resort: what was requested, not what happened.
_NOMINAL_STEPS = (('DataSetInfo/OIR Dataset Size', 'Time Step'),
                  ('DataSetInfo/LSM Dataset Size', 'Time Interval [s]'))


def _from_nominal_step(f, group, key):
    g = f.get(group)
    if g is None:
        return None
    raw = _attr(g, key)
    try:
        step = float(raw)
    except (TypeError, ValueError):
        return None
    return step if step > 0 else None


def time_increment(path, tol=UNIFORM_TOL):
    """Frame interval of an Imaris timelapse, in seconds.

    Returns a dict — always with `source` and, when the interval could be established,
    `TimeIncrement`. **Always seconds**, and deliberately WITHOUT a unit field: the unit belongs to
    the tier that stores the value, and the two tiers spell it differently (ccid/NGFF want the UDUNITS
    name `second`, OME-XML wants the symbol `s`). The Julia caller stamps the ccid unit, exactly as it
    does for the `_delta_t_fallback` path, and `sync_zarr_calibration!` converts at the OME-XML
    boundary. Sources in order:

      1. `DataSetTimes/Time` `Birth` (nanoseconds) — numeric and exact
      2. `DataSetInfo/TimeInfo/TimePointN` wall-clock stamps — millisecond or whole-second resolution
      3. `DataSetInfo/OIR Dataset Size/Time Step` (Olympus) or `LSM Dataset Size/Time Interval [s]`
         (Zeiss) — NOMINAL

    1 and 2 are measured, so they are checked for uniformity. An irregular series yields the interval
    of its steady part (`steady_interval`) with `uniform: False`, `steadyFrames` (the run it was
    measured on, frames `[start, stop]`) and `irregularFrames` (0-based `[first, last]` frame ranges
    whose gaps deviate) — or nothing when it has no steady part; `spread` reports how irregular. 3 is a
    single declared number with nothing to check.
    """
    h5py = _h5py()
    if not os.path.isfile(path):
        return {'source': None, 'reason': 'file not found'}
    try:
        with h5py.File(path, 'r') as f:
            for name, fn in (('DataSetTimes/Time', _from_dataset_times),
                             ('DataSetInfo/TimeInfo', _from_timepoint_stamps)):
                try:
                    gaps, resolution, frames = fn(f) or (None, 0.0, None)
                except (KeyError, TypeError, ValueError):
                    continue
                if not gaps:
                    continue
                timing = gap_timing(gaps, tol=tol, resolution=resolution)
                if timing is None:
                    continue
                if frames is None:
                    return {'source': name, 'frames': len(gaps) + 1, **timing}
                return {'source': name, 'frames': frames[-1] + 1, **to_stamped_frames(timing, frames)}

            for group, key in _NOMINAL_STEPS:
                step = _from_nominal_step(f, group, key)
                if step is not None:
                    return {'TimeIncrement': step, 'source': group, 'nominal': True}
    except OSError as e:
        return {'source': None, 'reason': f'could not read: {e}'}
    return {'source': None, 'reason': 'no timing in the file'}


_UNIT_TO_UM = {'um': 1.0, 'µm': 1.0, 'micron': 1.0, 'nm': 1e-3, 'mm': 1e3, 'm': 1e6}


def voxel_size(path):
    """Voxel size of an Imaris file as `[x, y, z]` in µm, from `DataSetInfo/Image`.

    Imaris stores no voxel size, only the physical extent (`ExtMin0..2`, `ExtMax0..2`) and the voxel
    count (`X`, `Y`, `Z`); the size is extent / count — the same derivation Bio-Formats' reader makes,
    so this agrees with what the import writes. Used to cross-check calibration a third party
    published about the file (Immunemap's `spacing`) against the file itself. Returns
    `{'voxelSizeXYZ': [...], 'unit': 'µm'}`, or `{'voxelSizeXYZ': None, 'reason': ...}`.
    """
    h5py = _h5py()
    if not os.path.isfile(path):
        return {'voxelSizeXYZ': None, 'reason': 'file not found'}
    try:
        with h5py.File(path, 'r') as f:
            g = f['DataSetInfo/Image']
            unit = (_attr(g, 'Unit') or 'um').strip()
            scale = _UNIT_TO_UM.get(unit)
            if scale is None:
                return {'voxelSizeXYZ': None, 'reason': f'unknown unit {unit!r}'}
            out = []
            for i, n_key in enumerate(('X', 'Y', 'Z')):
                lo, hi, n = (_attr(g, f'ExtMin{i}'), _attr(g, f'ExtMax{i}'), _attr(g, n_key))
                out.append((float(hi) - float(lo)) / int(n) * scale)
    except (KeyError, TypeError, ValueError, ZeroDivisionError) as e:
        return {'voxelSizeXYZ': None, 'reason': f'no extent in DataSetInfo/Image: {e}'}
    except OSError as e:
        return {'voxelSizeXYZ': None, 'reason': f'could not read: {e}'}
    return {'voxelSizeXYZ': out, 'unit': 'µm'}


def _num(s):
    try:
        return float(str(s).strip())
    except (TypeError, ValueError):
        return None


def _objective(text, na):
    """`{name, magnification, na}` from an objective string like `Plan-Neofluar 10x/0.3`. The `/NA`
    suffix is optional — `UPlanSApo 20x` or `20x LWD` still give the magnification (the NA then
    comes from `NumericalAperture` alone)."""
    if not text:
        return None
    # `MAGx/NA` first: a bare `Nx` earlier in the name (`Objective 1 XLUMPLFLN 20x/1.0`) is not it.
    # Without one, a bare `20x` — digits right against the `x` (`20x LWD`, also with no space before the next word).
    m = (re.search(r'(\d+(?:\.\d+)?)\s*[xX×]\s*/\s*(\d+(?:\.\d+)?)', text)
         or re.search(r'(?<!\w)(\d+(?:\.\d+)?)[xX×]()', text))
    return {'name': text.strip(),
            'magnification': float(m.group(1)) if m else None,
            'na': na if na is not None else (float(m.group(2)) if m and m.group(2) else None),
            'immersion': None}


def acquisition_settings(path, series=0):
    """Acquisition settings an Imaris file records, normalised like `oir_meta` / `czi_meta`. `series`
    is the reader contract (`acquisition_readers.json`); an `.ims` holds one image, so it is unused.

    Imaris copies the source microscope's metadata into `DataSetInfo`: the objective and NA
    (`Image`), per channel the excitation wavelength, emission filter and pinhole (`Channel N`,
    `LSM*` keys), the vendor (`Manufactor Information`) and the planned z-stack and time-lapse
    (`LSM Dataset Size`). Only those are read. The Zeiss `Subblock*` groups carry lasers and detector
    gains too, but which entries were active is encoded in flags whose meaning is unverified
    (`Acquire: 0` on the laser that took the image), so they are left alone rather than guessed.
    Returns `{'reason': …}` when there is nothing to read. Never raises.
    """
    if not os.path.isfile(path):
        return {'reason': 'file not found'}
    h5py = _h5py()
    try:
        with h5py.File(path, 'r') as f:
            info = f.get('DataSetInfo')
            if info is None:
                return {'reason': 'no DataSetInfo in the file'}
            img = info.get('Image')
            obj_text = na = when = None
            if img is not None:
                obj_text = _attr(img, 'Objective') or (_attr(img, 'Description') or '').replace(
                    'Objective:', '').strip() or None
                na = _num(_attr(img, 'NumericalAperture'))
                when = _attr(img, 'RecordingDate')
            chans = []
            for key in sorted((k for k in info if re.fullmatch(r'Channel \d+', k)),
                              key=lambda k: int(k.split()[1])):
                g = info[key]
                obj_text = obj_text or _attr(g, 'Objective')
                ex = _num(_attr(g, 'LSMExcitationWavelength'))
                pin = _num(_attr(g, 'LSMPinhole'))
                chans.append({
                    'order': int(key.split()[1]) + 1,
                    'name': _attr(g, 'Name'),
                    'dyePreset': None,
                    'laser': f'{ex:g} nm' if ex else None,
                    'detector': None, 'hv': None, 'gain': None, 'offset': None,
                    'emissionFilter': (_attr(g, 'LSMEmissionWavelength') or '').strip() or None,
                    'pinholeUm': pin if pin else None,    # 0 = none (non-descanned detection)
                })
            maker = info.get('Manufactor Information')
            system = None
            if maker is not None:
                parts = [(_attr(maker, k) or '').strip() for k in ('Manufactor String', 'Manufactor Model')]
                system = ' '.join(p for p in parts if p and p != 'not known') or None
            out = {
                'source': 'ims',
                'system': system,
                'softwareVersion': None,
                'acquiredAt': when.strip().replace(' ', 'T', 1)[:19] if when else None,
                'objective': _objective(obj_text, na),
                'lasers': [{'name': f'{w:g} nm', 'wavelengthNm': w, 'transmissionPct': None}
                           for w in dict.fromkeys(_num(_attr(info[k], 'LSMExcitationWavelength'))
                                                  for k in info if re.fullmatch(r'Channel \d+', k))
                           if w],
                'channels': chans,
            }
            size = info.get('LSM Dataset Size')
            if size is not None:
                nz = _num(_attr(size, 'Number of Z-Slices (Dimension Z)'))
                nt = _num(_attr(size, 'Number of Timepoints (Dimension T)'))
                if nz and nz > 1:
                    out['zStack'] = {'stepUm': _num(_attr(size, 'Voxelsize Z [um]')), 'count': int(nz)}
                if nt and nt > 1:
                    out['timelapse'] = {'intervalS': _num(_attr(size, 'Time Interval [s]')),
                                        'count': int(nt)}
    except OSError as e:
        return {'reason': f'could not read: {e}'}
    if not out['channels'] and out['objective'] is None and out['system'] is None:
        return {'reason': 'no acquisition metadata in DataSetInfo'}
    return out
