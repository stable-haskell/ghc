#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (W305): JVM RTS SIMD vector primop parity.

Regression: float vector negation (VecArithOps.neg) and negated FMA
operands (VecFmaOps FMSUB/FNMADD/FNMSUB) used Java unary minus, whose
NaN payload handling the JLS leaves implementation-defined; GHC's
LLVM fneg is a pure sign flip. Both legs now flip the raw sign bit,
keeping signaling/quiet NaN payloads and signed zeros bit-exact.
* (+) SimdVecW305Check: unsigned Word8/16/32/64 quot/rem oracle rows
  (sign-bit divisors, MIN/-1 wrap), width-masking wrap rows, IEEE
  -0.0/NaN min/max rows, FMA signed-zero matrix + BigDecimal
  single-rounding oracle, unaligned little-endian ByteArray transfers,
  VecStructOps insert/shuffle/lane edges.
* (-) zero divisor, unsigned negate, int divide#, out-of-bounds and
  negative/overflow ByteArray indices, insert/shuffle/lane refusals;
  OOB writes leave every byte unchanged.
Java compilation rides cached_javac (run make rts-build-fast first).
"""
from __future__ import annotations
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402

CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/SimdVecW305Check.java"
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
_OUT: dict[str, str] = {}


def _java() -> str:
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin", "java").is_file():
        return str(Path(home, "bin", "java"))
    found = shutil.which("java")
    if found:
        return found
    raise unittest.SkipTest("no java runtime available")


def _env() -> dict[str, str]:
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY", "AUTH")
    return {k: v for k, v in os.environ.items()
            if not any(s in k.upper() for s in keep)}


def _run_check() -> str:
    if "out" in _OUT:
        return _OUT["out"]
    rts_dir = ROOT / ".build" / "jvm" / "rts"
    jar = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
    if not rts_dir.is_dir() and not jar.is_file():
        raise unittest.SkipTest(
            "RTS classes unavailable (.build/jvm/rts); run make rts-build-fast")
    cp = [rts_dir] if rts_dir.is_dir() else [jar]
    bcprov = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
    if bcprov.is_file():
        cp.append(bcprov)
    home = os.environ.get("JAVA_HOME", "")
    javac = str(Path(home, "bin", "javac")) if Path(home, "bin", "javac").is_file() else None
    classes = cached_javac([CHECK], classpath=cp, javac_bin=javac)
    proc = subprocess.run(
        [_java(), "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", str(classes) + ":" + ":".join(str(p) for p in cp),
         "ghcjvm.rts.SimdVecW305Check"],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        timeout=300, check=False)
    out = proc.stdout.decode("utf-8", "replace")
    err = proc.stderr.decode("utf-8", "replace")
    if proc.returncode != 0:
        raise AssertionError("W305 check rc=%d out=%s err=%s"
                             % (proc.returncode, out[-4000:], err[-2000:]))
    _OUT["out"] = out
    return out


class W305SourcePinTest(unittest.TestCase):
    def test_raw_bit_negation_pins(self):
        arith = (RTS / "VecArithOps.java").read_text(encoding="utf-8")
        fma = (RTS / "VecFmaOps.java").read_text(encoding="utf-8")
        for src, needles in (
            (arith, ("xc.lane(i) ^ 0x8000_0000L", "xc.lane(i) ^ 0x8000_0000_0000_0000L")),
            (fma, ("zb ^ 0x8000_0000", "xb ^ 0x8000_0000_0000_0000L",
                   "zb ^ 0x8000_0000_0000_0000L")),
        ):
            for n in needles:
                self.assertIn(n, src)
        # Java unary minus must not reappear on the float-negate paths.
        self.assertNotIn("-Float.intBitsToFloat((int) xc.lane(i))", arith)
        self.assertNotIn("-fz", fma)
        self.assertNotIn("-fx", fma)

    def test_no_banned_git_log_s(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


class W305RuntimeTest(unittest.TestCase):
    def test_regression_float_negate_payload_bits(self):
        out = _run_check()
        for name in ("w305-f32-neg-bits-0", "w305-f32-neg-bits-1",
                     "w305-f64-neg-snan", "w305-f64-neg-qnan",
                     "w305-fma-snan-neg-class", "w305-fma-snan-sub-class"):
            self.assertIn("ok " + name, out)

    def test_positive_unsigned_ieee_and_memory_rows(self):
        out = _run_check()
        for name in ("w305-w32-signbit-quot", "w305-w32-signbit-rem",
                     "w305-I32x4-min-div-neg1-q", "w305-W64x2-signbit-div1-q",
                     "w305-f64-min-negpos", "w305-f64-max-posneg",
                     "w305-f32-min-mixed", "w305-f32-max-mixed",
                     "w305-fma-fnmsub-pz-pz", "w305-fma-fmsub-nz-nz",
                     "w305-ba-le-lane-order", "w305-ba-as-roundtrip",
                     "w305-shuffle-reverse-boundary", "w305-insert-canonical",
                     "w305-lane-w8-255", "w305-lane-i8-neg1"):
            self.assertIn("ok " + name, out)
        self.assertIn("failures=0", out)

    def test_negative_refusals(self):
        out = _run_check()
        for name in ("w305-integral-zero-divisor-refused",
                     "w305-neg-unsigned-refused", "w305-div-int-refused",
                     "w305-ba-oob-write-refused", "w305-ba-oob-write-unchanged",
                     "w305-ba-negative-index-refused",
                     "w305-ba-overflow-index-refused",
                     "w305-ba-refusals-unchanged", "w305-insert-oob-refused",
                     "w305-shuffle-oob-refused", "w305-lane-kind-refused"):
            self.assertIn("ok " + name, out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()
