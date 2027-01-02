"""End-to-end test of the motif-discovery RUNNER — `app/src/tasks/behaviour/motif_discovery_run.py`.

Guards the span-broadcast row mapping (docs/todo/HARDENING_RESULT_CORRECTNESS.md, motif row-indexing
row): the pooled frame Julia hands over (`pop_df_multi`) is not per-track contiguous, so an instance's
window must map through ITS track's ordered pooled row ids — walking `start_row + k` in pooled order
puts its labels on `window` UNRELATED tracks' cells at the same pool positions.

Known answer: three tracks interleaved round-robin in pooled order (row i belongs to track i % 3),
an 8-frame snippet planted four times in track 1 only, the other tracks noise. The planted copies
are the only matrix-profile minima, so with topK=4 every instance comes from track 1 — every
labelled cell must be a track-1 cell, and each instance must cover `window` consecutive frames of
ONE track. Pre-fix, each instance's labels spread over all three tracks.

The runner is launched the way `run_py` launches it — its own process, `python <runner> --params
<file>` with `PYTHONPATH=python/` — never imported into the test process: STUMPY's numba/OpenMP
runtime segfaults (OMP pthread_mutex_init) when it meets the OpenMP runtime earlier tests loaded.
Skipped when `app/` is absent — an external `pip install cecelia` consumer gets the IO library only.
"""
import json
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

import numpy as np

_RUNNER = (Path(__file__).resolve().parents[3]
           / 'app' / 'src' / 'tasks' / 'behaviour' / 'motif_discovery_run.py')

N_TRACKS = 3
N_FRAMES = 60
WINDOW = 8
MOTIF_TRACK = 1
MOTIF_STARTS = (2, 16, 30, 44)   # four non-overlapping copies, separated by noise


def _run_runner(params, td):
    """Run the runner in its own process, as `run_py` does; return its results JSON."""
    pfile = os.path.join(td, 'params.json')
    with open(pfile, 'w', encoding='utf-8') as f:
        json.dump(params, f)
    env = dict(os.environ, PYTHONPATH=str(_RUNNER.parents[4] / 'python'))
    env.pop('CECELIA_PY_CONTRACT', None)
    proc = subprocess.run([sys.executable, str(_RUNNER), '--params', pfile], env=env,
                          capture_output=True, text=True, encoding='utf-8')
    if proc.returncode != 0 or not os.path.isfile(params['resultsOutPath']):
        raise AssertionError(f'runner failed ({proc.returncode}):\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}')
    with open(params['resultsOutPath'], encoding='utf-8') as f:
        return json.load(f)


def _interleaved_pool():
    """Pooled per-cell columns, tracks interleaved round-robin: row i = track (i % 3) + 1, frame i // 3."""
    rng = np.random.default_rng(7)
    motif = np.stack([np.sin(np.linspace(0, 2 * np.pi, WINDOW)) * 5 + 6,      # speed
                      np.linspace(-1.5, 1.5, WINDOW),                          # angle
                      np.array([0, 0, 1, 1, 2, 2, 1, 0], dtype=float)], axis=1)  # hmm state
    per_track = {}
    for tid in range(1, N_TRACKS + 1):
        stream = np.stack([rng.uniform(0, 12, N_FRAMES),
                           rng.uniform(-3, 3, N_FRAMES),
                           rng.integers(0, 3, N_FRAMES).astype(float)], axis=1)
        if tid == MOTIF_TRACK:
            for s in MOTIF_STARTS:
                stream[s: s + WINDOW] = motif
        per_track[tid] = stream
    track_ids, ts, labels, feats = [], [], [], []
    for t in range(N_FRAMES):
        for tid in range(1, N_TRACKS + 1):
            track_ids.append(tid)
            ts.append(t)
            labels.append(len(labels) + 1)
            feats.append(per_track[tid][t])
    feats = np.asarray(feats)
    return track_ids, ts, labels, feats


@unittest.skipUnless(_RUNNER.is_file(), f'runner not present at {_RUNNER}')
class MotifDiscoverySpanBroadcastTest(unittest.TestCase):
    def test_instances_land_on_their_own_track_only(self):
        track_ids, ts, labels, feats = _interleaved_pool()
        n = len(labels)
        with tempfile.TemporaryDirectory() as td:
            out = os.path.join(td, 'results.json')
            res = _run_runner({
                'suffix': 'T', 'windowSize': WINDOW, 'topK': len(MOTIF_STARTS), 'numClasses': 2,
                'resolution': 0.5, 'randomState': 0, 'resultsOutPath': out,
                'uIDs': ['img1'] * n, 'valueNames': ['T'] * n, 'labels': labels,
                'trackIds': track_ids, 'ts': ts,
                'speed': feats[:, 0].tolist(), 'angle': feats[:, 1].tolist(),
                'hmmState': feats[:, 2].tolist()}, td)

        inst = res['instance_id_by_cell']
        self.assertEqual(len(inst), n)
        labelled = [i for i in range(n) if inst[i] is not None]
        self.assertTrue(labelled, 'no cell received a motif label')
        # fails if: an instance's labels walk pooled order (start_row + k) onto other tracks
        self.assertEqual(sorted({track_ids[i] for i in labelled}), [MOTIF_TRACK],
                         'motif labels landed on tracks the motif was not found in')
        # each instance covers consecutive frames of ONE track (overlap may trim, never scatter)
        by_inst = {}
        for i in labelled:
            by_inst.setdefault(inst[i], []).append(i)
        for iid, rows in by_inst.items():
            self.assertEqual(len({track_ids[i] for i in rows}), 1, f'instance {iid} spans tracks')
            frames = sorted(ts[i] for i in rows)
            self.assertEqual(frames, list(range(frames[0], frames[0] + len(frames))),
                             f'instance {iid} is not a contiguous run of frames')
        # the four planted copies (MP == 0) are exactly what got labelled
        planted = {s + k for s in MOTIF_STARTS for k in range(WINDOW)}
        self.assertEqual(sorted(ts[i] for i in labelled), sorted(planted))


# Runs the runner's `run()` once per params file, in one process: STUMPY compiles once, not per case.
_BATCH = """
import importlib.util, json, sys
spec = importlib.util.spec_from_file_location('motif_discovery_run', sys.argv[1])
mod = importlib.util.module_from_spec(spec)
spec.loader.exec_module(mod)
for f in sys.argv[2:]:
    with open(f, encoding='utf-8') as fh:
        mod.run(json.load(fh))
"""


def _run_cases(cases):
    """Run `{name: (streams, topK, numClasses)}`; `streams` are (n, 3) [speed, angle, hmm] arrays, one
    per track. Returns `{name: (run_stats, cls)}`, `cls[track][frame]` the class name; a run that ends
    without results gives `(None, None)`."""
    out = {}
    with tempfile.TemporaryDirectory() as td:
        files, rows_of = [], {}
        for name, (streams, top_k, num_classes) in cases.items():
            rows = [(k + 1, t, *map(float, r)) for k, s in enumerate(streams) for t, r in enumerate(s)]
            n = len(rows)
            col = lambda i: [None if r[i] != r[i] else r[i] for r in rows]   # NaN -> null, as Julia sends it
            files.append(os.path.join(td, f'{name}.params.json'))
            rows_of[name] = rows
            with open(files[-1], 'w', encoding='utf-8') as f:
                json.dump({
                    'suffix': 'T', 'windowSize': WINDOW, 'topK': top_k, 'numClasses': num_classes,
                    'resolution': 0.5, 'randomState': 0, 'resultsOutPath': os.path.join(td, f'{name}.json'),
                    'uIDs': ['img1'] * n, 'valueNames': ['T'] * n, 'labels': list(range(1, n + 1)),
                    'trackIds': col(0), 'ts': col(1), 'speed': col(2), 'angle': col(3), 'hmmState': col(4)}, f)
        proc = subprocess.run([sys.executable, '-c', _BATCH, str(_RUNNER), *files],
                              env=dict(os.environ, PYTHONPATH=str(_RUNNER.parents[4] / 'python')),
                              capture_output=True, text=True, encoding='utf-8')
        if proc.returncode != 0:
            raise AssertionError(f'runner failed ({proc.returncode}):\n{proc.stderr[-2000:]}')
        for name, (streams, _, _) in cases.items():
            path = os.path.join(td, f'{name}.json')
            if not os.path.isfile(path):
                out[name] = (None, None)
                continue
            with open(path, encoding='utf-8') as f:
                res = json.load(f)
            cls = [[] for _ in streams]
            for r, c in zip(rows_of[name], res['class_by_cell']):
                cls[r[0] - 1].append(c)
            out[name] = (res['run_stats'], cls)
    return out


def _noise(rng, n):
    return np.stack([rng.gamma(3, 2, n), rng.uniform(0, 180, n), rng.integers(1, 4, n).astype(float)], axis=1)


def _planted_pair(third_copy=False):
    """One noise track with a pattern at 5 and 40, the second at 10x the speed and in another state."""
    rng = np.random.default_rng(1)
    s, motif = _noise(rng, 60), _noise(rng, WINDOW)
    motif[3, 1] = 0              # so a missing value read as 0 would match too
    s[5:13] = np.column_stack([motif[:, 0], motif[:, 1], np.full(WINDOW, 1.0)])
    s[40:48] = np.column_stack([10 * motif[:, 0], motif[:, 1], np.full(WINDOW, 3.0)])
    if third_copy:
        s[22:30] = s[5:13]
        s[25, 1] = np.nan
    return [s]


def _short_tracks(n):
    rng = np.random.default_rng(2)
    out = [_noise(rng, n) for _ in range(4)]
    for s in out:
        s[:2, 1] = np.nan        # a track's first two cells have no turning angle
    return out


def _two_kinds(measure):
    """20 tracks, each repeating one pattern; odd and even tracks differ in `measure` only."""
    rng = np.random.default_rng(4)
    streams = []
    for k in range(20):
        s = _noise(rng, 40)
        for start in (6, 25):
            angle = 60 + 30 * np.sin(np.arange(WINDOW)) + rng.normal(0, 8, WINDOW)
            s[start:start + WINDOW] = np.column_stack([
                np.array([1, 2, 3, 4, 4, 3, 2, 1]) + (8 if measure == 'speed' and k % 2 else 0),
                angle + (60 if measure == 'angle' and k % 2 else 0),
                np.full(WINDOW, 3.0 if measure == 'state' and k % 2 else 1.0)])
        streams.append(s)
    return streams


def _rescaled(streams, speed, angle):
    return [s * np.array([speed, angle, 1.0]) for s in streams]


def _purity(cls):
    """Share of the planted cells whose class is mostly made of their own kind (0.5 = no separation)."""
    counts = {}
    for k, c in enumerate(cls):
        for name in c[6:14] + c[25:33]:
            if name:
                counts.setdefault(name, [0, 0])[k % 2] += 1
    return sum(max(v) for v in counts.values()) / sum(map(sum, counts.values()))


@unittest.skipUnless(_RUNNER.is_file(), f'runner not present at {_RUNNER}')
class MotifMethodsTextTest(unittest.TestCase):
    """What the task's `methodsText`, `notWhen` and tips state (docs/DATAMODEL.md, *Motif discovery output*)."""

    @classmethod
    def setUpClass(cls):
        rng = np.random.default_rng(3)
        noise = [_noise(rng, 60) for _ in range(5)]
        cls.got = _run_cases({
            'pair': (_planted_pair(), 2, 3), 'gap': (_planted_pair(third_copy=True), 2, 3),
            'short12': (_short_tracks(12), 50, 3), 'short13': (_short_tracks(13), 50, 3),
            'target2': (noise, 40, 2), 'target12': (noise, 40, 12),
            'angle': (_two_kinds('angle'), 40, 3), 'state': (_two_kinds('state'), 40, 3),
            'speed': (_two_kinds('speed'), 40, 3),
            'units': (_rescaled(_two_kinds('state'), 1 / 64, 1 / 128), 40, 3)})

    def _labelled(self, name):
        return [t for t, c in enumerate(self.got[name][1][0]) if c]

    def test_shape_matches_at_any_size_and_any_constant_state(self):
        # z(10x) = z(x), and a constant state carries no shape, so the two copies are a perfect match
        self.assertEqual(self._labelled('pair'), [*range(5, 13), *range(40, 48)])

    def test_a_window_with_a_missing_value_is_skipped(self):
        # a third copy, with the turning angle missing inside it as beside a missing frame
        self.assertEqual(self._labelled('gap'), [*range(5, 13), *range(40, 48)])

    def test_a_track_needs_13_frames_for_an_8_frame_window(self):
        # 2 cells without an angle + a match 3 or more frames away + 8. At 13, starts 2 and 5 match.
        self.assertIsNone(self.got['short12'][0])
        self.assertEqual(self.got['short13'][0]['nCandidatePositions'], 4 * 2)

    def test_noise_fills_the_count_and_target_classes_changes_nothing(self):
        stats, cls = self.got['target2']
        self.assertEqual(stats['nSurvivors'], 40)
        self.assertEqual(cls, self.got['target12'][1])

    def test_classes_follow_each_measure(self):
        for measure in ('angle', 'speed', 'state'):
            with self.subTest(measure):
                self.assertGreater(_purity(self.got[measure][1]), 0.9)

    def test_classes_do_not_depend_on_the_units(self):
        self.assertEqual(self.got['units'][1], self.got['state'][1])


@unittest.skipUnless(_RUNNER.is_file(), f'runner not present at {_RUNNER}')
class GroupingFeaturesTest(unittest.TestCase):
    """The scales the DTW compares on. Loads only `_grouping_features` (no STUMPY), so in-process is safe."""

    def _features(self, speed, angle, hmm, tracked):
        import importlib.util
        import pandas as pd
        spec = importlib.util.spec_from_file_location('motif_discovery_run', _RUNNER)
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        return mod._grouping_features(pd.DataFrame({'speed': speed, 'angle': angle, 'hmm': hmm}), np.array(tracked))

    def test_z_scores_over_tracked_cells_and_states_without_order(self):
        nan = np.nan
        # the last cell is untracked: it moves neither mean nor SD, and its state gets no column
        f = self._features([1, 3, nan, 1000], [0, 180, 90, 5], [1, 3, 2, 9], [0, 1, 2])
        self.assertEqual(f.shape, (4, 2 + 3))
        np.testing.assert_allclose(f[:3, 0], [-1, 1, nan])
        np.testing.assert_allclose(f[:3, 1], np.array([-90, 90, 0]) / np.sqrt(5400))
        gap = lambda i, j: np.linalg.norm(f[i, 2:] - f[j, 2:])
        for i, j in ((0, 1), (0, 2), (1, 2)):
            self.assertAlmostEqual(gap(i, j), np.sqrt(2))

    def test_a_measure_without_spread_counts_for_nothing(self):
        f = self._features([0.1] * 3, [10, 20, 30], [1, 1, np.nan], [0, 1, 2])
        np.testing.assert_array_equal(f[:, 0], 0)
        self.assertTrue(np.isnan(f[2, 2]))       # a cell without a state is still missing


@unittest.skipUnless(_RUNNER.is_file(), f'runner not present at {_RUNNER}')
class PairwiseDtwFallbackTest(unittest.TestCase):
    """Without dtaidistance's compiled C library (the macOS wheels), the DTW matrix still comes out —
    and equal to the fast path's. Loads only `_pairwise_dtw` (no STUMPY), so in-process is safe."""

    def test_no_c_library_gives_the_same_matrix(self):
        import importlib.util
        from unittest import mock
        from dtaidistance import dtw_ndim
        from dtaidistance.exceptions import CythonException
        spec = importlib.util.spec_from_file_location('motif_discovery_run', _RUNNER)
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        rng = np.random.default_rng(3)
        windows = [rng.normal(size=(WINDOW, 3)) for _ in range(5)]
        ref = mod._pairwise_dtw(windows, lambda *_: None)

        def no_c(*_a, **_k):
            raise CythonException('The compiled dtaidistance C library is not available.')
        with mock.patch.object(dtw_ndim, 'distance_matrix_fast', no_c):
            got = mod._pairwise_dtw(windows, lambda *_: None)
        np.testing.assert_allclose(got, ref, rtol=1e-6)
        self.assertTrue(np.allclose(got, got.T) and np.all(np.diag(got) == 0))


if __name__ == '__main__':
    unittest.main()
