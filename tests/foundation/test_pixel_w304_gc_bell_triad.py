#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Compare the RTS -B bell with pinned GHC stat_startGC (rts/Stats.c).

The upstream rtsflags002 case bakes -B three times and expects exactly
one BEL for one collection. Before the fix the flag was parsed but
stderr stayed empty. Drive real collection requests through a bound
scheduler carrier. Check repeated flags, distinct passes, disabled
bells, rejected flags, failed snapshots and boundaries with no work.
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

from tests.foundation._jvm_test_cache import cached_javac, resolve_javac

ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "GcBellW304Check.java"
BEL = b"\x07"
EXPECTED_STDERR = {
    "none": b"",
    "one": BEL,
    "repeat": BEL,
    "multi": BEL + BEL,
    "noservice": b"",
    "snapfail": b"",
    "malformed": b"",
}
# Options inherited by the JVM can print a startup banner on stderr.
_JVM_ENV_TO_STRIP = ("JAVA_TOOL_OPTIONS", "JDK_JAVA_OPTIONS", "_JAVA_OPTIONS")


def _java_bin() -> str:
    return str(Path(resolve_javac()).parent / "java")


def _java_tmpdir(fallback: Path) -> str:
    inherited = os.environ.get("TMPDIR", "")
    return inherited if inherited and Path(inherited).is_dir() else str(fallback)


def _run_scenario(test, scenario, driver_classes, tmpdir: Path):
    env = dict(os.environ)
    for key in _JVM_ENV_TO_STRIP:
        env.pop(key, None)
    cp = os.pathsep.join([str(driver_classes), str(RTS_CLASSES)])
    proc = subprocess.run(
        [_java_bin(), "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
         "-Xverify:all", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
         f"-Djava.io.tmpdir={_java_tmpdir(tmpdir)}",
         "-cp", cp, "ghcjvm.rts.GcBellW304Check", scenario],
        capture_output=True, timeout=300, cwd=str(ROOT), env=env, check=False)
    test.assertEqual(proc.returncode, 0,
                     proc.stdout.decode("utf-8", "replace")
                     + proc.stderr.decode("utf-8", "replace"))
    return proc.stdout.decode("utf-8"), proc.stderr


class GcBellTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS_CLASSES / "ghcjvm" / "rts" / "ThreadCensus.class").is_file():
            raise unittest.SkipTest(
                "built RTS classes unavailable; run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory(prefix="w304-gcbell-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.tmp = Path(cls._tmp.name)
        cls.driver_classes = cached_javac(
            [CHECK_SRC], classpath=[RTS_CLASSES],
            cache_root=cls.tmp / "cache")

    def test_regression_repeat_bell_published_pass(self) -> None:
        stdout, stderr = _run_scenario(self, "repeat", self.driver_classes, self.tmp)
        self.assertIn("ok repeat-flag-on", stdout)
        self.assertIn("ok repeat-published", stdout)
        self.assertIn("ok repeat-pass-ran", stdout)
        self.assertIn("failures 0", stdout)
        self.assertEqual(stderr, BEL)

    def test_positive_exact_bel_bytes(self) -> None:
        for scenario, want in EXPECTED_STDERR.items():
            with self.subTest(scenario=scenario):
                stdout, stderr = _run_scenario(
                    self, scenario, self.driver_classes, self.tmp)
                self.assertEqual(stderr, want)
                self.assertIn("failures 0", stdout)

    def test_negative_refusals_ring_nothing(self) -> None:
        legs = {
            "noservice": ("ok noservice-skipped",),
            "snapfail": ("ok snapfail-outcome", "ok snapfail-no-pass"),
            "malformed": ("ok malformed-refused", "ok malformed-flag-off",
                          "ok malformed-published"),
        }
        for scenario, needles in legs.items():
            with self.subTest(scenario=scenario):
                stdout, stderr = _run_scenario(
                    self, scenario, self.driver_classes, self.tmp)
                self.assertEqual(stderr, b"")
                for needle in needles:
                    self.assertIn(needle, stdout)

    def test_source_shape_and_hygiene(self) -> None:
        census = (RTS_SRC / "ThreadCensus.java").read_text(encoding="utf-8")
        self.assertEqual(census.count("ErrorBelchOps.debugBelch2("), 1)
        runtime = census.index("collectRuntime(Scheduler sched, Fiber parked)")
        bind = census.index("epoch.bind(snap);", runtime)
        bell = census.index("ErrorBelchOps.debugBelch2(", runtime)
        run_pass = census.index("WeakTrace.runRuntimePass(parked, snap, ownerIndex)")
        self.assertLess(bind, bell)
        self.assertLess(bell, run_pass)
        self.assertIn("Addr.staticBytes(new byte[] {7, 0})", census)
        flags = (RTS_SRC / "RtsFlags.java").read_text(encoding="utf-8")
        self.assertNotIn("ring bell on heap overflow", flags)
        self.assertIn("stat_startGC", flags)
        check_src = CHECK_SRC.read_text(encoding="utf-8")
        self.assertIn("bindCarrier(0)", check_src)
        self.assertIn("unbindCarrier(0)", check_src)
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertNotIn("git" + " log", text)
        self.assertNotIn("subprocess.run([\"" + "git" + "\"", text)


if __name__ == "__main__":
    unittest.main()
