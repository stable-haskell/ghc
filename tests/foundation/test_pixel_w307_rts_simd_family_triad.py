# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w307): RTS SIMD/Word64 family audit.

Regression: Word64Ops.formatUnsigned64 faulted mid-write on a short
or negative-offset buffer (AIOOBE after a partial prefix),
quotRemUnsigned64 stored f.w[0] before faulting on a length-1
scratch, and VecCarrier.canonical(null kind) threw NPE instead of
the IAE used by of/broadcast. Fixes preflight both destinations
fail-closed with the buffers/scratch untouched.
Positive: unsigned Word64 div/rem/quotRem/gcd/mulMod/powMod/format
edges vs BigInteger, signed MIN/-1 at every integral width, float
min/max signed-zero + NaN-payload propagation, ByteArray/OffAddr
little-endian round-trips, shuffle select bounds, SimdVectorOps
range checks + overlapping xor, DoubleFamily subnormal decode.
Negative: zero divisors, past-end/overflow/negative transfer spans,
kind mismatches -- all refused with no partial mutation.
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
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "SimdVecFamilyW307Check.java"
REG_LEGS = ("reg-fmt-span-preflight-untouched", "reg-quotrem-scratch-preflight",
            "reg-canonical-null-kind-iae")
POS_LEGS = ("pos-word64-unsigned-edges", "pos-minmax-signed-zero-nan",
            "pos-integral-min-minus-one-all-widths", "pos-bytearray-offaddr-roundtrip",
            "pos-struct-shuffle-bounds", "pos-simd-bounds-and-overlap",
            "pos-double-decode-subnormal")
NEG_LEGS = ("neg-word64-zero-divisor", "neg-minmax-kind",
            "neg-integral-float-and-null-kind", "neg-transfer-bounds-no-mutation")


def _run(cp: str, cls: str) -> subprocess.CompletedProcess:
    java = shutil.which("java") or (
        "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java")
    env = dict(os.environ)
    env.pop("GHCRTS", None)
    env.pop("JAVA_TOOL_OPTIONS", None)
    return subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp, cls],
        cwd=str(ROOT), capture_output=True, text=True, timeout=120, env=env)


class W307RtsSimdFamilyTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS_CLASSES / "ghcjvm" / "rts" / "SimdVectorOps.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory()
        cls.classes = cached_javac(
            [CHECK_SRC], classpath=[RTS_CLASSES],
            cache_root=Path(cls._tmp.name) / "cache")

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def _check(self) -> subprocess.CompletedProcess:
        cp = f"{self.classes}{os.pathsep}{RTS_CLASSES}"
        return _run(cp, "ghcjvm.rts.SimdVecFamilyW307Check")

    def test_regression_preflight_refusals(self):
        p = self._check()
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("w307-check PASS", p.stdout)
        for leg in REG_LEGS:
            self.assertIn(f"ok {leg}", p.stdout)

    def test_positive_edges(self):
        p = self._check()
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for leg in POS_LEGS:
            self.assertIn(f"ok {leg}", p.stdout)

    def test_negative_fail_closed(self):
        p = self._check()
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for leg in NEG_LEGS:
            self.assertIn(f"ok {leg}", p.stdout)
        self.assertNotIn("FAIL ", p.stdout)


if __name__ == "__main__":
    unittest.main()
