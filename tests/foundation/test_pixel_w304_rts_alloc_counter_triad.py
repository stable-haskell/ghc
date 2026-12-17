#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for W304 RTS allocation counters/limits/overflow.

Defect: the AllocationLimitExceeded boundary (enabled && logical counter
< 0) had no owned predicate: the only statement was Dispatcher inline
flush+raw<0, which misreads a nursery-buffered fiber (raw positive,
logical negative), and the AllocationCharge/AllocationCounterOps docs
still claimed limits were refused outright despite Dispatcher delivery.
Fix (See allocLimitBreached in AllocationCounterOps.java): pure logical
predicate get()-offset < 0 && enabled, null/disabled never breach; docs
corrected; HeapOverflow write clamped to remaining count.
Regression fails pre-fix (AllocCounterW304Check does not compile).
(+): boundary 0/-1/MIN/wrap, allocLimit1 shape, exact heap/stack bytes.
(-): disabled/null never breach; non-ASCII/bad-carrier stack reports
refuse IllegalStateException, never JVM StackOverflowError (INV-STACK-005).
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "AllocCounterW304Check.java"

def _run(test: unittest.TestCase) -> str:
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "AllocationCounterOps.class").is_file():
        test.skipTest("built RTS classes unavailable; run make rts-build-fast first")
    with tempfile.TemporaryDirectory(prefix="w304-") as td:
        classes = cached_javac([CHECK_SRC], classpath=[RTS_CLASSES],
                               cache_root=Path(td) / "cache")
        env = dict(os.environ); env.pop("JAVA_TOOL_OPTIONS", None)
        proc = subprocess.run(
            [shutil.which("java") or "java", "--enable-native-access=ALL-UNNAMED",
             "-Xmx512m", "-Xverify:all",
             "-cp", f"{classes}{os.pathsep}{RTS_CLASSES}",
             "ghcjvm.rts.AllocCounterW304Check"],
            capture_output=True, text=True, timeout=300, cwd=str(ROOT), env=env)
        test.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        return proc.stdout + proc.stderr

class TriadTests(unittest.TestCase):
    def test_regression(self) -> None:
        out = _run(self)
        for leg in ("reg-buffered-raw-positive", "reg-buffered-logical-negative",
                    "reg-buffered-only-negative-breached",
                    "reg-buffered-disabled-not-breached",
                    "reg-after-exit-bill-preserved"):
            self.assertIn("ok " + leg, out)
        src = (RTS_SRC / "AllocationCounterOps.java").read_text(encoding="utf-8")
        self.assertIn("allocLimitBreached", src)
        self.assertNotIn("no materialized-safe-point async delivery exists",
                         src)

    def test_positive(self) -> None:
        out = _run(self)
        for leg in ("pos-zero-not-breached", "pos-minus1-breached",
                    "pos-max-not-breached", "pos-wrap-to-min-breached",
                    "pos-min-breached", "pos-alloclimit1-shape",
                    "pos-heap-bytes", "pos-heap-prefixed",
                    "pos-heap-clone-isolation", "pos-stack-min-size"):
            self.assertIn("ok " + leg, out)
        self.assertIn("failures 0", out)

    def test_negative_and_hygiene(self) -> None:
        out = _run(self)
        for leg in ("neg-disabled-min-not-breached", "neg-null-not-breached",
                    "neg-null-isLimitEnabled", "neg-nonascii-refuses",
                    "neg-bad-tid-refuses"):
            self.assertIn("ok " + leg, out)
        text = Path(__file__).read_text(encoding="utf-8")
        self.assertLessEqual(len(text.splitlines()), 140)
        needle = "git" + " log"
        self.assertNotIn(needle, text)
        self.assertNotIn("subprocess.run([\"" + "git" + "\"", text)
        heap = (RTS_SRC / "HeapOverflowReportOps.java").read_text(encoding="utf-8")
        self.assertIn("Math.min(n, (long) bytes.length - off)", heap)

if __name__ == "__main__":
    unittest.main()
