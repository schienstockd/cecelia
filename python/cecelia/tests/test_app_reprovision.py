"""An app update re-installs the opt-in pixi envs too (``app.py`` → ``_reprovision_env``)."""
import importlib.util
import os
import pathlib
import tempfile
import unittest
from unittest import mock

APP_PY = pathlib.Path(__file__).resolve().parents[3] / "app.py"


class ReprovisionTest(unittest.TestCase):
    def test_every_installed_env_follows_the_update(self):
        spec = importlib.util.spec_from_file_location("cecelia_app_launcher", APP_PY)
        app = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(app)
        app.ROOT = tempfile.mkdtemp()
        python = "python.exe" if os.name == "nt" else os.path.join("bin", "python")
        for env in ("default", "cellpose-dino"):
            exe = os.path.join(app.ROOT, ".pixi", "envs", env, python)
            os.makedirs(os.path.dirname(exe), exist_ok=True)
            open(exe, "w", encoding="utf-8").close()
        os.makedirs(os.path.join(app.ROOT, ".pixi", "envs", "half-installed"))
        with mock.patch.object(app, "_find_pixi", return_value="pixi"), \
             mock.patch.object(app, "_find_julia", return_value="julia"), \
             mock.patch.object(app.subprocess, "run") as run:
            app._reprovision_env()
        installs = [c.args[0] for c in run.call_args_list if c.args[0][0] == "pixi"]
        self.assertEqual(installs, [["pixi", "install"], ["pixi", "install", "-e", "cellpose-dino"]])


if __name__ == "__main__":
    unittest.main()
