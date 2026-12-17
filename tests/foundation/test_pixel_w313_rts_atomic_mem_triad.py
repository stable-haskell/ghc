# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w313): RTS atomic/float/memory null-bounds audit.

Regression: KeepAlive.apply(null Fiber, ...) threw a raw
NullPointerException instead of failing closed with the
IllegalStateException used by the CStringOps panic/absentError
null-Fiber arms. Positive legs pin the audited-sound behaviour:
8/16-bit CAS sign-extended witnesses with low-bit input truncation,
single-CX NAND, float/double -0.0/NaN/Inf/denormal classifiers over
raw bits, unsigned word-to-float/double encoding, -0.0 fill collapse,
STATIC CString virtual-NUL handling. Negative legs pin typed
fail-closed refusal for negative/overflowing counts and indexes,
out-of-span CString offsets, null pointer-atomic operands, null
ForeignPtr installs (FALLBACK), and negative/over-cap malloc sizes.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

from tests.foundation._jvm_test_cache import cached_javac

ROOT = Path(__file__).resolve().parents[2]
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "AtomicFloatMemW313Check.java"

POSITIVE = (
    "pos-float-negzero", "pos-float-nan", "pos-float-inf-finite",
    "pos-float-denormal", "pos-float-family-decode", "pos-double-negzero",
    "pos-double-nan-inf", "pos-double-denormal", "pos-double-decode",
    "pos-word-encode-unsigned", "pos-int-encode-min-wrap",
    "pos-rint-specials", "pos-cas8-sign-extended-witness",
    "pos-cas8-truncates-inputs", "pos-cas16-sign-extended-witness",
    "pos-nand-array", "pos-nand-array-loss-stores-nothing",
    "pos-fill-negzero-collapses", "pos-fill-truncates-value",
    "pos-cstring-static", "pos-cstring-empty-at-end",
    "pos-malloc-cap-boundary", "pos-block-accounting",
)
NEGATIVE = (
    "neg-cas8-index", "neg-cas16-index-overflow", "neg-nand-nulls",
    "neg-fill-counts", "neg-fillptr", "neg-cstring-overlong-panic-decode",
    "neg-cstring-bounds", "neg-ptr-atomic-nulls",
    "neg-foreignptr-null-fallback", "neg-malloc-negative-overcap",
)


def _java() -> str:
    found = shutil.which("java")
    if found:
        return found
    return "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"


class W313RtsAtomicMemTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS_CLASSES / "ghcjvm" / "rts" / "KeepAlive.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory()
        cls.check_dir = cached_javac(
            [CHECK_SRC], classpath=[RTS_CLASSES],
            cache_root=Path(cls._tmp.name) / "cache")

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def _run_check(self) -> subprocess.CompletedProcess:
        env = dict(os.environ)
        env.pop("GHCRTS", None)
        env.pop("JAVA_TOOL_OPTIONS", None)
        cp = f"{self.check_dir}{os.pathsep}{RTS_CLASSES}"
        return subprocess.run(
            [_java(), "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
             "-cp", cp, "ghcjvm.rts.AtomicFloatMemW313Check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120, env=env)

    def test_regression_keepalive_null_fiber(self):
        p = self._run_check()
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("ok reg-keepalive-null-fiber", p.stdout)
        self.assertNotIn("NullPointerException", p.stdout + p.stderr)

    def test_positive_atomic_float_mem(self):
        p = self._run_check()
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("AtomicFloatMemW313Check PASS", p.stdout)
        for leg in POSITIVE:
            self.assertIn(f"ok {leg}", p.stdout)

    def test_negative_fail_closed(self):
        p = self._run_check()
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for leg in NEGATIVE:
            self.assertIn(f"ok {leg}", p.stdout)


if __name__ == "__main__":
    unittest.main()
