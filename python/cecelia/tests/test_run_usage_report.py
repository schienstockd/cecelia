"""The runner's exit-time usage report — `script_utils.register_usage_report` + `cpu_utils.peak_rss_bytes`.

`run_py` names a file in `CECELIA_USAGE_OUT`; the runner writes its peak resident memory there at exit,
and Julia stamps it on the run-log entry as `usage.peakRssBytes` (app/src/run_usage.jl). The Julia
testset `Run usage: a scheduled run's entry carries…` runs the whole loop; these pin the Python half on
every OS, including the Windows branch of `peak_rss_bytes` when CI runs there.
"""
import json
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

from cecelia.utils import cpu_utils, script_utils

_PYTHON_DIR = str(Path(__file__).resolve().parents[2])      # python/, so the child imports cecelia.*

_ALLOC = """
from cecelia.utils import script_utils
script_utils.register_usage_report()
buf = b'\\x01' * ({mb} * 2**20)
"""


# an excerpt of a real Linux /proc/self/status, verbatim (tabs and kB padding as the kernel prints them)
_REAL_STATUS = (
    "Name:\tcat\nUmask:\t0002\nState:\tR (running)\nTgid:\t3\n"
    "VmPeak:\t    8436 kB\nVmSize:\t    8436 kB\nVmLck:\t       0 kB\nVmPin:\t       0 kB\n"
    "VmHWM:\t    1792 kB\nVmRSS:\t    1792 kB\nRssAnon:\t       0 kB\nRssFile:\t    1792 kB\n")


def _vmhwm_kb():
    with open('/proc/self/status', encoding='utf-8') as fh:
        return next(int(l.split()[1]) for l in fh if l.startswith('VmHWM:'))


def _run_child(code, env_extra):
    env = dict(os.environ, PYTHONPATH=_PYTHON_DIR, **env_extra)
    return subprocess.run([sys.executable, '-c', code], env=env, capture_output=True, text=True,
                          encoding='utf-8', timeout=120)


class PeakRssTest(unittest.TestCase):
    def test_this_process_has_a_peak_on_every_platform(self):
        peak = cpu_utils.peak_rss_bytes()
        self.assertIsInstance(peak, int)
        self.assertGreater(peak, 2**20)                    # an interpreter is bigger than a megabyte

    def test_report_is_the_peak_in_bytes(self):
        rep = script_utils.usage_report()
        self.assertEqual(set(rep), {'peakRssBytes'})
        self.assertGreaterEqual(rep['peakRssBytes'], cpu_utils.peak_rss_bytes())


@unittest.skipUnless(os.path.exists('/proc/self/status'), 'Linux /proc only')
class LinuxHighWaterTest(unittest.TestCase):
    def test_peak_is_vmhwm_in_bytes(self):
        # proc(5): `VmHWM` = peak resident set size, in kB
        with open('/proc/self/status', encoding='utf-8') as fh:
            kb = next(int(l.split()[1]) for l in fh if l.startswith('VmHWM:'))
        self.assertAlmostEqual(cpu_utils._linux_vm_hwm(), kb * 1024, delta=64 * 2**20)
        self.assertAlmostEqual(cpu_utils.peak_rss_bytes(), kb * 1024, delta=64 * 2**20)

    def test_peak_lies_between_two_reads_of_vmhwm(self):
        # VmHWM never decreases, so a read taken between two reads lies between them, in kB * 1024
        before = _vmhwm_kb()
        got = cpu_utils._linux_vm_hwm()
        after = _vmhwm_kb()
        self.assertLessEqual(before * 1024, got)
        self.assertLessEqual(got, after * 1024)

    def test_reads_vmhwm_kb_from_a_real_status_file(self):
        # copied from a real Linux /proc/self/status (kernel 6.8); VmHWM 1792 kB = 1835008 bytes
        with mock.patch.object(cpu_utils, 'open', mock.mock_open(read_data=_REAL_STATUS), create=True):
            self.assertEqual(cpu_utils._linux_vm_hwm(), 1792 * 1024)

    def test_a_runner_does_not_inherit_its_parents_peak(self):
        # getrusage(2)/proc(5): ru_maxrss survives execve, so a child exec'd from a 500 MiB parent would
        # read >= 500 MiB through it. The runner's own peak (VmHWM, new address space) stays far below.
        with tempfile.TemporaryDirectory() as d:
            out = os.path.join(d, 'u.usage.json')
            parent = (
                "import os, subprocess, sys\n"
                "big = b'\\x01' * (500 * 2**20)\n"
                f"subprocess.run([sys.executable, '-c', {_ALLOC.format(mb=10)!r}], check=True)\n")
            r = _run_child(parent, {script_utils.USAGE_OUT_ENV: out})
            self.assertEqual(r.returncode, 0, r.stderr)
            with open(out, encoding='utf-8') as fh:
                peak = json.load(fh)['peakRssBytes']
            self.assertGreaterEqual(peak, 10 * 2**20)
            self.assertLess(peak, 250 * 2**20)


class PeakRssBranchTest(unittest.TestCase):
    """Each platform branch of `peak_rss_bytes`, reachable from any CI runner."""

    @unittest.skipIf(os.name == 'nt', 'no resource module on Windows')
    def test_without_vmhwm_it_falls_back_to_this_process_ru_maxrss(self):
        # getrusage(2): ru_maxrss is in kB on Linux, bytes on macOS
        import resource
        with mock.patch.object(cpu_utils, '_linux_vm_hwm', return_value=None):
            got = cpu_utils.peak_rss_bytes()
        ru = resource.getrusage(resource.RUSAGE_SELF).ru_maxrss
        self.assertEqual(got, ru if sys.platform == 'darwin' else ru * 1024)

    def test_off_windows_vmhwm_wins_when_readable(self):
        # the docstring's rule: VmHWM, not the exec-inherited ru_maxrss, whenever /proc offers it
        with mock.patch.object(cpu_utils.os, 'name', 'posix'), \
                mock.patch.object(cpu_utils, '_linux_vm_hwm', return_value=4242 * 1024):
            self.assertEqual(cpu_utils.peak_rss_bytes(), 4242 * 1024)

    @unittest.skipIf(os.name == 'nt', 'no resource module on Windows')
    def test_ru_maxrss_units_per_platform(self):
        # getrusage(2): ru_maxrss is kilobytes on Linux; macOS getrusage(2) gives bytes
        import resource
        with mock.patch.object(resource, 'getrusage', return_value=mock.Mock(ru_maxrss=5000)):
            with mock.patch.object(sys, 'platform', 'linux'):
                self.assertEqual(cpu_utils._ru_maxrss_bytes(resource.RUSAGE_SELF), 5000 * 1024)
            with mock.patch.object(sys, 'platform', 'darwin'):
                self.assertEqual(cpu_utils._ru_maxrss_bytes(resource.RUSAGE_SELF), 5000)

    def test_windows_reports_the_peak_working_set(self):
        with mock.patch.object(cpu_utils.os, 'name', 'nt'), \
                mock.patch.object(cpu_utils, '_windows_peak_working_set', return_value=123456789), \
                mock.patch.object(cpu_utils, '_linux_vm_hwm', return_value=1):
            self.assertEqual(cpu_utils.peak_rss_bytes(), 123456789)


class UsageReportTest(unittest.TestCase):
    def test_no_env_no_report(self):
        self.assertIsNone(script_utils.register_usage_report(env={}))

    def test_registers_once_for_this_process(self):
        with mock.patch.object(script_utils, '_usage_report_registered', False), \
                mock.patch('atexit.register') as reg:
            self.assertEqual(script_utils.register_usage_report(env={'CECELIA_USAGE_OUT': '/x/u.json'}), '/x/u.json')
            reg.assert_called_once_with(script_utils.write_usage_report, '/x/u.json', os.getpid())
            self.assertIsNone(script_utils.register_usage_report(env={'CECELIA_USAGE_OUT': '/y/u.json'}))
            reg.assert_called_once()

    def test_reads_the_process_environment_by_default(self):
        with mock.patch.object(script_utils, '_usage_report_registered', False), \
                mock.patch('atexit.register') as reg, \
                mock.patch.dict(os.environ, {'CECELIA_USAGE_OUT': '/z/u.json'}):
            self.assertEqual(script_utils.register_usage_report(), '/z/u.json')
            reg.assert_called_once()

    def test_a_child_writes_its_own_peak_at_exit(self):
        with tempfile.TemporaryDirectory() as d:
            out = os.path.join(d, 'u.usage.json')
            r = _run_child(_ALLOC.format(mb=80), {script_utils.USAGE_OUT_ENV: out})
            self.assertEqual(r.returncode, 0, r.stderr)
            with open(out, encoding='utf-8') as fh:
                peak = json.load(fh)['peakRssBytes']
            # it held 80 MiB; and not the parent's memory (a forked child's ru_maxrss would carry ours)
            self.assertGreaterEqual(peak, 80 * 2**20)
            self.assertLess(peak, 80 * 2**20 + 200 * 2**20)

    def test_only_the_registering_process_writes(self):
        # a forked worker inherits the atexit hook; its exit must not overwrite the runner's report
        with tempfile.TemporaryDirectory() as d:
            out = os.path.join(d, 'u.usage.json')
            script_utils.write_usage_report(out, pid=os.getpid() + 1)
            self.assertFalse(os.path.exists(out))
            script_utils.write_usage_report(out, pid=os.getpid())
            self.assertTrue(os.path.exists(out))

    def test_a_crashing_runner_still_reports(self):
        # an uncaught exception still runs atexit — a failed run is when the peak matters most
        with tempfile.TemporaryDirectory() as d:
            out = os.path.join(d, 'u.usage.json')
            r = _run_child(_ALLOC.format(mb=1) + "\nraise RuntimeError('boom')\n",
                           {script_utils.USAGE_OUT_ENV: out})
            self.assertNotEqual(r.returncode, 0)
            self.assertTrue(os.path.exists(out))


@unittest.skipIf(os.name == 'nt', 'no RUSAGE_CHILDREN on Windows')
class ChildrenPeakTest(unittest.TestCase):
    def test_a_child_reaped_here_is_counted(self):
        subprocess.run([sys.executable, '-c', "b = b'\\x01' * (150 * 2**20)"], check=True, timeout=120)
        self.assertGreaterEqual(cpu_utils.children_peak_rss_bytes(), 150 * 2**20)

    def test_no_child_reads_none_not_zero(self):
        import resource
        with mock.patch.object(resource, 'getrusage', return_value=mock.Mock(ru_maxrss=0)):
            self.assertIsNone(cpu_utils.children_peak_rss_bytes())

    def test_windows_has_no_children_figure(self):
        # even with a child figure on offer, Windows answers None: RUSAGE_CHILDREN does not exist there
        import resource
        with mock.patch.object(cpu_utils.os, 'name', 'nt'), \
                mock.patch.object(resource, 'getrusage', return_value=mock.Mock(ru_maxrss=10**6)):
            self.assertIsNone(cpu_utils.children_peak_rss_bytes())

    def test_largest_waited_child_counts(self):
        r = _run_child(
            "import subprocess, sys\n"
            "subprocess.run([sys.executable, '-c', \"b = b'\\\\x01' * (150 * 2**20)\"], check=True)\n"
            "from cecelia.utils import cpu_utils\n"
            "print(cpu_utils.children_peak_rss_bytes())\n", {})
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertGreaterEqual(int(r.stdout.strip()), 150 * 2**20)


if __name__ == '__main__':
    unittest.main()
