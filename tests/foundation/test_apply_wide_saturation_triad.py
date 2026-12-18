# SPDX-License-Identifier: Apache-2.0
"""Exercise PAP saturation with and without the fast register-tail fuel debit."""

import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

from tests.foundation._jvm_test_cache import cached_javac

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build/jvm/rts"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/ApplyWordVoidWideSaturationCheck.java"


class WideSaturationTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS / "ghcjvm/rts/Apply.class").is_file():
            raise unittest.SkipTest("Run make rts-build-fast to build the RTS")
        cache = tempfile.TemporaryDirectory()
        cls.addClassCleanup(cache.cleanup)
        tests = cached_javac([CHECK], classpath=[RTS], cache_root=cache.name)
        java = (Path(os.environ["JAVA_HOME"]) / "bin/java"
                if "JAVA_HOME" in os.environ else shutil.which("java"))
        cls.results = {}
        for mode in ("false", "true"):
            cls.results[mode] = subprocess.run(
                [java, "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2",
                 "--enable-native-access=ALL-UNNAMED", f"-Dghcjvm.fastRuntime={mode}",
                 "-cp", os.pathsep.join(map(str, (tests, RTS))),
                 "ghcjvm.rts.ApplyWordVoidWideSaturationCheck"],
                cwd=ROOT, capture_output=True, text=True, timeout=60,
                env={k: os.environ[k] for k in ("HOME", "PATH", "TMPDIR") if k in os.environ},
            )

    def assert_legs(self, *legs):
        for mode, result in self.results.items():
            with self.subTest(fast_runtime=mode):
                self.assertIn(f"mode fastRuntime={mode}", result.stdout)
                for leg in legs:
                    self.assertIn(f"ok {leg}", result.stdout.splitlines(), result.stderr)
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assertIn("apply-wordvoid-wide PASS", result.stdout)
                self.assertNotIn("FAIL ", result.stdout)

    def test_wide_transfer_while_poll_lock_held(self):
        self.assert_legs("reg-wide-wordvoid-no-lock-poll")

    def test_wide_and_narrow_argument_lanes_and_fuel(self):
        self.assert_legs("pos-wide-wordvoid-saturates", "pos-wide-refvoid-saturates",
                         "pos-narrow-wordvoid-saturates")

    def test_malformed_lanes_and_direct_entry_refusals(self):
        self.assert_legs("neg-wide-lane-mismatch-faults", "neg-checking-narrow-clears-lanes",
                         "neg-delivering-async-register-enters")
