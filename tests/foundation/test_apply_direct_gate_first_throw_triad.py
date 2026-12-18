# SPDX-License-Identifier: Apache-2.0
"""Exercise the first-throw fast path in Apply.directGateOpen."""

import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

from tests.foundation._jvm_test_cache import cached_javac

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build/jvm/rts"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/ApplyDirectGateFirstThrowCheck.java"


class DirectGateFirstThrowTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS / "ghcjvm/rts/Apply.class").is_file():
            raise unittest.SkipTest("Run make rts-build-fast to build the RTS")
        cache = tempfile.TemporaryDirectory()
        cls.addClassCleanup(cache.cleanup)
        tests = cached_javac([CHECK], classpath=[RTS], cache_root=cache.name)
        java = (Path(os.environ["JAVA_HOME"]) / "bin/java"
                if "JAVA_HOME" in os.environ else shutil.which("java"))
        # The check must pass identically in both fast-runtime regimes:
        # the masked first-throw leg lands in the masked slot under
        # -Dghcjvm.fastRuntime=true and in the target queue on the slow
        # path under =false, with hasPendingAsync and a closed gate in both.
        cls.results = {}
        for mode in ("true", "false"):
            cls.results[mode] = subprocess.run(
                [java, f"-Dghcjvm.fastRuntime={mode}",
                 "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2",
                 "--enable-native-access=ALL-UNNAMED",
                 "-cp", os.pathsep.join(map(str, (tests, RTS))),
                 "ghcjvm.rts.ApplyDirectGateFirstThrowCheck"],
                cwd=ROOT, capture_output=True, text=True, timeout=60,
                env={k: os.environ[k] for k in ("HOME", "PATH", "TMPDIR") if k in os.environ},
            )

    def assert_legs(self, *legs):
        for mode, result in self.results.items():
            for leg in legs:
                self.assertIn(f"ok {leg}", result.stdout.splitlines(),
                              f"fastRuntime={mode}: {result.stdout} {result.stderr}")
            self.assertEqual(result.returncode, 0,
                             f"fastRuntime={mode}: {result.stdout} {result.stderr}")
            self.assertIn("apply-direct-gate-first-throw PASS", result.stdout)
            self.assertNotIn("FAIL ", result.stdout)

    def test_held_lock_regression_gate_open_without_probe_lock(self):
        self.assert_legs("reg-held-lock-gate-open")

    def test_post_invalidate_clear_positive(self):
        self.assert_legs("pos-post-invalidate-clear-gate-open")

    def test_slow_path_real_queue_and_masked_slot_reject(self):
        self.assert_legs("neg-true-queue-closes-gate", "neg-masked-slot-closes-gate")

    def test_real_masked_first_throw_pending_rejects(self):
        self.assert_legs("neg-real-masked-first-throw-pending-closes-gate")

    def test_post_invalidate_held_lock_waits_then_open(self):
        self.assert_legs("neg-post-invalidate-held-lock-waits-then-open")

    def test_other_guards_intact_and_invalidate_enqueue_race(self):
        self.assert_legs("neg-deferred-closes-gate", "neg-checking-closes-gate",
                         "neg-delivering-closes-gate",
                         "race-monotone-after-invalidate-enqueue")
