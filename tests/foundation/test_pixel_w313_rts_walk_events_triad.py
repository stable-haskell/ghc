#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w313 slot-09 RTS stack-walk/snapshot/events.

Regression: short result lanes published partial banks then raw AIOOBE;
saturated causal depth wrapped under the space-leak limit; null STM-watch /
pending / stable / inbox roots escaped as bare NPEs instead of
SnapshotFailedException; S0 borrow and speculation counters wrapped negative.
(+) valid bitmap/advance/root/s0/spark/counter legs. (-): mid-frame,
null-result, negative-offset, bad-realm/cap and null-scheduler refusals,
with the pinned dud-spark bad-cap-returns-1 order preserved.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_TEST = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK = RTS_TEST / "StackWalkEventsW313Check.java"
REGS = ("reg-smallbitmap-short-lane", "reg-walk-short-lane",
        "reg-causal-depth-overflow", "reg-causal-null-hooks",
        "reg-root-null-watch", "reg-root-null-pending",
        "reg-s0-activeops-saturate", "reg-spec-counter-saturate")
POS = ("pos-smallbitmap-valid", "pos-walk-advance-valid", "pos-root-valid",
       "pos-s0-and-spark-and-counters")
def _run(test: unittest.TestCase) -> str:
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "StackDecodeWalk.class").is_file():
        test.skipTest("built RTS classes unavailable; run make rts-build-fast first")
    with tempfile.TemporaryDirectory(prefix="w313-") as td:
        classes = cached_javac([CHECK], classpath=[RTS_CLASSES],
                               cache_root=Path(td) / "cache")
        env = dict(os.environ); env.pop("JAVA_TOOL_OPTIONS", None)
        env.pop("GHCRTS", None)
        proc = subprocess.run(
            [shutil.which("java") or "java", "--enable-native-access=ALL-UNNAMED",
             "-Dghcjvm.rts.counters=true", "-Xmx512m",
             "-cp", f"{classes}{os.pathsep}{RTS_CLASSES}",
             "ghcjvm.rts.StackWalkEventsW313Check"],
            capture_output=True, text=True, timeout=180, cwd=str(ROOT), env=env)
        test.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        return proc.stdout
class TriadTests(unittest.TestCase):
    def test_regression(self) -> None:
        out = _run(self)
        for leg in REGS:
            self.assertIn("ok " + leg, out)
        small = (RTS_SRC / "StackDecodeSmallBitmap.java").read_text(encoding="utf-8")
        self.assertIn("result fiber word lanes too short", small)
        causal = (RTS_SRC / "CausalJfrTelemetry.java").read_text(encoding="utf-8")
        self.assertIn("Integer.MAX_VALUE", causal)
        snap = (RTS_SRC / "RootSnapshot.java").read_text(encoding="utf-8")
        self.assertIn("malformed STM watch", snap)
    def test_positive(self) -> None:
        out = _run(self)
        for leg in POS:
            self.assertIn("ok " + leg, out)
        self.assertIn("StackWalkEventsW313Check PASS", out)
    def test_negative_and_hygiene(self) -> None:
        out = _run(self)
        self.assertIn("ok neg-refusals", out)
        s0 = (RTS_SRC / "S0ManagedSnapshotOps.java").read_text(encoding="utf-8")
        self.assertIn("S0_BUSY", s0)
        spec = (RTS_SRC / "SpeculationProfiler.java").read_text(encoding="utf-8")
        self.assertIn("incSaturated", spec)
        spark = (RTS_SRC / "SparkPrimopOps.java").read_text(encoding="utf-8")
        self.assertIn("numSparks# cap", spark)
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
if __name__ == "__main__": unittest.main()
