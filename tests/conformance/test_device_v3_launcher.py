# SPDX-License-Identifier: Apache-2.0
"""Device v3: launcher exit codes at the process level, and the DeviceCheck gate.

ghcjvm.rts.DeviceCheck covers every exit path in-process (exit codes plus
the hsExit flush proof); this module proves the process boundary (System.exit
wiring) for the cheap paths and gates the whole harness green. DeviceCheck
must exit 0 here: the mutation suite leans on a green baseline.
"""

from __future__ import annotations

import importlib.util
import os
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"


def load_module(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


def build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT")
    if raw:
        p = Path(raw)
        return p if p.is_absolute() else ROOT / p
    return ROOT / ".build"


class LauncherExit(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        sys.path.insert(0, str(SCRIPTS))
        agent_env = load_module("agent_env_dv3l", SCRIPTS / "agent_env.py")
        cls.env = agent_env.sanitize_env()
        java_home = os.environ.get("JAVA_HOME")
        assert java_home, "JAVA_HOME is not set"
        cls.java = str(Path(java_home) / "bin" / "java")
        br = build_root()
        rts, rts_test = br / "jvm" / "rts", br / "jvm" / "rts-test"
        assert rts.is_dir(), f"RTS classes missing: {rts}"
        assert rts_test.is_dir(), f"RTS test classes missing: {rts_test}"
        cls.cp = os.pathsep.join([str(rts), str(rts_test)])

    def run_main(self, *args: str):
        proc = subprocess.Popen(
            [self.java, "-Xmx1g", "-cp", self.cp, "ghcjvm.rts.Main", *args],
            stdin=subprocess.DEVNULL,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            env=self.env,
            start_new_session=True,
        )
        out, err = proc.communicate(timeout=120)
        return proc.returncode, out, err

    def test_device_check_is_green(self) -> None:
        proc = subprocess.Popen(
            [self.java, "-Xmx1g", "-cp", self.cp, "ghcjvm.rts.DeviceCheck"],
            stdin=subprocess.DEVNULL,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            env=self.env,
            start_new_session=True,
        )
        out, err = proc.communicate(timeout=300)
        self.assertEqual(proc.returncode, 0, out.decode("utf-8", "replace") + err.decode("utf-8", "replace"))
        self.assertNotIn(b"FAIL ", out)

    def test_no_args_exits_2_with_usage(self) -> None:
        rc, out, err = self.run_main()
        self.assertEqual(rc, 2)
        self.assertIn(b"usage: ghcjvm.rts.Main", err)

    def test_unknown_option_exits_2(self) -> None:
        rc, out, err = self.run_main("--bogus")
        self.assertEqual(rc, 2)
        self.assertIn(b"unknown option", err)

    def test_missing_jar_exits_5(self) -> None:
        rc, out, err = self.run_main("--link-only", "/nonexistent-device-v3.jar", "A.entry", "0")
        self.assertEqual(rc, 5)
        self.assertIn(b"load failed", err)

    def test_bad_n_exits_2(self) -> None:
        rc, out, err = self.run_main("p.jar", "A.e", "xx")
        self.assertEqual(rc, 2)
        self.assertIn(b"decimal Int#", err)
