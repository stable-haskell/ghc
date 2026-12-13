#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 rtsref90: regional (Makefile lines 1200..6150) RTS recipes must
not carry stale Java-compiler dependencies after jvm/compiler retirement.

Behavioral surface is the public make interface: `make -n <target>` prints
the exact expanded command graph that would run, without executing it.

Regression (fail-first before the fix): the Wave 24 RTS legs AsyncCheck,
WeakCheck and AnnotateStackCheck existed only inside the mixed
compiler-wave24-check target, whose compiler-build-fast prerequisite target
no longer exists, so `make -n rts-wave24-check` failed with
"*** No rule to make target 'rts-wave24-check'.  Stop." and those RTS
checks were not runnable at all. Fix: pure rts-wave24-check retains the
three legs verbatim with rts-build-fast/rts-test-build-fast only; the
compiler-* target is left untouched for the coordinator's deletion.

Positive (+): retained pure RTS targets dry-run cleanly, still invoke
their ghcjvm.rts.* classes, and mention no compiler build target,
compiler classpath entry, or ghcjvm.compiler.* class anywhere in the
expanded graph (prerequisites included).

Negative (-): mixed compiler-wave18/24/27-check targets still fail
closed (their compiler-build-fast prerequisite is gone; untouched here,
reported for deletion with jvm/compiler), and an unknown target fails
closed instead of silently succeeding.
"""
from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
COMPILER_MARKERS = ("compiler-build", "compiler-test-build", "/jvm/compiler", "ghcjvm.compiler.")
MIXED_COMPILER_TARGETS = ("compiler-wave18-check", "compiler-wave24-check", "compiler-wave27-check")
PURE_POSITIVE = (
    ("rts-weak-check", "ghcjvm.rts.WeakCheck"),
    ("rts-wave18-check", "ghcjvm.rts.Wave18TrufflePeAndValhallaMultiReturnCheck"),
    ("check-cas-slice3", "ghcjvm.rts.WaveCasSlice3CausalJfrCheck"),
    ("rts-heap-capture-check", "ghcjvm.rts.HeapClosureCaptureCheck"),
    ("rts-test", "ghcjvm.rts.SelfCheck"),
)
WAVE24_RTS_CLASSES = ("ghcjvm.rts.AsyncCheck", "ghcjvm.rts.WeakCheck", "ghcjvm.rts.AnnotateStackCheck")


def gnu_make() -> str:
    make = shutil.which("make") or shutil.which("gmake")
    if not make:
        raise unittest.SkipTest("no make on PATH")
    ver = subprocess.run([make, "--version"], capture_output=True, text=True, timeout=30)
    if "GNU Make" not in (ver.stdout + ver.stderr):
        raise unittest.SkipTest("GNU make required for this Makefile")
    return make


class RtsRef90TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.make = gnu_make()
        cls.tmp = tempfile.TemporaryDirectory(prefix="g37-rtsref90-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.build_root = str(Path(cls.tmp.name).resolve())

    def dry_run(self, target: str) -> tuple[int, str]:
        res = subprocess.run(
            [self.make, "--no-print-directory", "-n", f"BUILD_ROOT={self.build_root}", target],
            cwd=ROOT, capture_output=True, text=True, timeout=120,
        )
        return res.returncode, res.stdout + res.stderr

    def assert_pure(self, target: str, classes: tuple[str, ...]) -> None:
        rc, out = self.dry_run(target)
        self.assertEqual(rc, 0, f"make -n {target} failed:\n{out[-2000:]}")
        for cls in classes:
            self.assertIn(cls, out, f"{target} no longer invokes {cls}")
        for marker in COMPILER_MARKERS:
            self.assertNotIn(marker, out, f"{target} still carries stale compiler dep: {marker}")

    def test_regression_wave24_rts_legs_runnable_without_compiler(self):
        # Fail-first repro: before the fix this target did not exist and
        # its classes were hostage to the deleted compiler-build-fast.
        self.assert_pure("rts-wave24-check", WAVE24_RTS_CLASSES)

    def test_positive_pure_rts_targets_retained_and_clean(self):
        for target, cls in PURE_POSITIVE:
            with self.subTest(target=target):
                self.assert_pure(target, (cls,))

    def test_negative_mixed_compiler_targets_not_silently_runnable(self):
        for target in MIXED_COMPILER_TARGETS:
            with self.subTest(target=target):
                rc, out = self.dry_run(target)
                self.assertNotEqual(rc, 0, f"mixed {target} unexpectedly dry-runs clean")
                self.assertIn("No rule to make target", out)

    def test_negative_unknown_target_fails_closed(self):
        rc, out = self.dry_run("rts-wave24-check-does-not-exist")
        self.assertNotEqual(rc, 0)
        self.assertIn("No rule to make target", out)


if __name__ == "__main__":
    unittest.main()
