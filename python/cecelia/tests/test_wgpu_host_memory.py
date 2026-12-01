"""The movie renderer's out-of-memory report (``wgpu_host.is_out_of_memory`` / ``gpu_memory_report``).

The ``nvidia-smi`` lines are copied from the lab GPU box (RTX A4500) with a viewer open — a browser's
GPU process is listed with its whole command line as the name.
"""
import unittest

from cecelia.utils import wgpu_host

GPU_LINE = "19602 MiB, 20470 MiB\n"
APPS = (
    "101649, /usr/libexec/gnome-remote-desktop-daemon, 270 MiB\n"
    "109058, ptyxis, 21 MiB\n"
    "102981, /opt/brave.com/brave/brave --type=gpu-process --gpu-recent-crash-count=0 "
    "--ozone-platform=wayland --render-node-override=/dev/dri/renderD128, 18972 MiB\n"
)


def fake_run(args):
    return GPU_LINE if "--query-gpu=memory.used,memory.total" in args else APPS


class TestGpuMemoryReport(unittest.TestCase):
    def test_names_the_biggest_holders(self):
        self.assertEqual(wgpu_host.gpu_memory_report(run=fake_run),
                         "19.1 of 20.0 GB in use — brave 18.5 GB, gnome-remote-desktop-daemon 0.3 GB")

    def test_no_report_when_nvidia_smi_fails(self):
        def broken(args):
            raise OSError("no nvidia-smi")
        self.assertIsNone(wgpu_host.gpu_memory_report(run=broken))

    def test_wgpu_allocation_failure_is_out_of_memory(self):
        # wgpu-native's text for a texture that does not fit (render_animation_run on the lab box)
        err = Exception("Validation Error\n\nCaused by:\n  In wgpuDeviceCreateTexture\n    Not enough memory left.")
        self.assertTrue(wgpu_host.is_out_of_memory(err))
        self.assertFalse(wgpu_host.is_out_of_memory(Exception("Validation Error: texture dimension too large")))
        # WebGPU's typed error for the same thing ("out-of-memory" error scope, GPUOutOfMemoryError)
        self.assertTrue(wgpu_host.is_out_of_memory(Exception("GPUOutOfMemoryError: Out of memory")))

    def test_renderer_reports_instead_of_a_traceback(self):
        from unittest import mock
        from cecelia.writers import render_animation_run as rar

        lines = []

        class Log:
            def log(self, msg):
                lines.append(msg)

        def oom_host():
            raise Exception("Validation Error\n\nCaused by:\n  In wgpuDeviceCreateTexture\n    Not enough memory left.")

        with mock.patch.object(rar.script_utils, "get_logfile_utils", return_value=Log()), \
                mock.patch.object(rar.wgpu_host, "MipHost", oom_host), \
                mock.patch.object(rar.wgpu_host, "gpu_memory_report", return_value="19.1 of 20.0 GB in use"):
            with self.assertRaises(SystemExit) as cm:
                rar.run({})
        self.assertEqual(cm.exception.code, 1)
        self.assertEqual(len(lines), 1)
        self.assertTrue(lines[0].startswith("[ERROR] the GPU is out of memory (19.1 of 20.0 GB in use) — "))

        def other_error():
            raise ValueError("a real bug")
        with mock.patch.object(rar.script_utils, "get_logfile_utils", return_value=Log()), \
                mock.patch.object(rar.wgpu_host, "MipHost", other_error):
            with self.assertRaises(ValueError):
                rar.run({})


if __name__ == "__main__":
    unittest.main()
