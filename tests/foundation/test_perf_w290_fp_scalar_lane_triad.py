#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""
INV-QUAL-007 triad (w290-e13): eliminate redundant FP unboxing conversions.
Regression: RTS isNaNBits/isSubnormalBits/isFiniteBits took only `double`, so
a raw-bits carrier caller paid longBitsToDouble + doubleToRawLongBits round
trip; float side had no int-bits predicates at all. Compiler FloatFamily /
DoubleFamily duplicated the fused-multiply-add conversion sequences (plain
and negated-operand bodies each re-emitting every load/convert/store).
Fix (Note [W290 FP Scalar Lane Conversion Elimination]): raw-bits overloads
classify directly from the carrier (value overloads delegate via one
conversion); compiler lanes share one load/convert/store helper pair and one
parameterized fused body. Emission byte-identical; NaN payloads, -0.0 sign,
subnormal/infinite classification unchanged. Positive: canonical double and
float bit patterns, payload NaNs, signed zeros. Negative: finite normals and
zeros never classify as NaN/subnormal, infinities never finite, source guards
(source conversion sites de-duplicated, single fused body per family).
"""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
RTS = ROOT / ".build" / "jvm" / "rts"
BC = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
JAVA = r'''
package ghcjvm.rts;
import java.util.List;
public final class W290FpScalarCheck {
  private static void ok(List<String> bad, String n, boolean b) {
    System.out.println((b ? "ok w290: " : "FAIL ") + n); if (!b) bad.add(n); }
  public static void main(String[] a) {
    List<String> bad = new java.util.ArrayList<>();
    // Regression: pre-existing double-value predicates keep their verdicts.
    ok(bad, "r-value-predicates", DoubleFamily.isNaNBits(Double.NaN)
        && DoubleFamily.isNaNBits(Double.longBitsToDouble(0x7FF8000000000001L))
        && !DoubleFamily.isNaNBits(1.5) && DoubleFamily.isSubnormalBits(Double.MIN_VALUE)
        && !DoubleFamily.isSubnormalBits(1.5) && DoubleFamily.isFiniteBits(-0.0)
        && DoubleFamily.isFiniteBits(1.5) && !DoubleFamily.isFiniteBits(Double.POSITIVE_INFINITY)
        && !DoubleFamily.isFiniteBits(Double.NaN));
    // Positive: raw long carrier predicates need no conversion round trip.
    ok(bad, "p-double-bits", DoubleFamily.isNaNBits(0xFFF8000000000001L)
        && DoubleFamily.isSubnormalBits(0x8000000000000001L)
        && DoubleFamily.isFiniteBits(0x8000000000000000L)
        && DoubleFamily.isFiniteBits(0x3FF0000000000000L)
        && (DoubleFamily.doubleClass(0x7FF0000000000000L) & 7) == DoubleFamily.INFINITE
        && DoubleFamily.absBits(DoubleFamily.negateBits(0x3FF0000000000000L)) == 0x3FF0000000000000L);
    // Positive: raw int carrier float predicates mirror the double lanes.
    ok(bad, "p-float-bits", DoubleFamily.isNaNBitsF(0xFFC00001)
        && DoubleFamily.isSubnormalBitsF(0x00000001)
        && DoubleFamily.isFiniteBitsF(0x80000000) && DoubleFamily.isFiniteBitsF(0x3F800000)
        && DoubleFamily.isNaNBitsF(Float.intBitsToFloat(0x7FC00000))
        && (DoubleFamily.floatClass(0x7F800000) & 7) == DoubleFamily.INFINITE
        && DoubleFamily.absBitsF(DoubleFamily.negateBitsF(0xBF800000)) == 0x3F800000);
    // Positive: scalar decode on the carrier stays bit-exact (signed zero, subnormal).
    ok(bad, "p-decode-carrier", DoubleFamily.decodeDoubleExponent(0x8000000000000000L) == 0L
        && DoubleFamily.decodeDoubleMantissa(0x8000000000000000L) == 0L
        && DoubleFamily.decodeFloatExponent(0x00000001) == -172
        && DoubleFamily.decodeFloatMantissa(0x80000001) == -(1 << 23)
        && DoubleFamily.sqrt(16.0) == 4.0 && DoubleFamily.sqrtF(16.0f) == 4.0f);
    // Negative: finite normals and both zeros are never NaN/subnormal.
    ok(bad, "n-finite-not-special", !DoubleFamily.isNaNBits(0x3FF0000000000000L)
        && !DoubleFamily.isSubnormalBits(0x3FF0000000000000L)
        && !DoubleFamily.isNaNBits(0x0000000000000000L) && !DoubleFamily.isSubnormalBits(0L)
        && !DoubleFamily.isNaNBitsF(0x3F800000) && !DoubleFamily.isSubnormalBitsF(0)
        && !DoubleFamily.isFiniteBits(0xFFF0000000000000L) && !DoubleFamily.isFiniteBitsF(0xFF800000));
    // Negative: infinities/NaNs are never subnormal; subnormals are finite.
    ok(bad, "n-special-not-subnormal", !DoubleFamily.isSubnormalBits(0x7FF0000000000000L)
        && !DoubleFamily.isSubnormalBits(Double.NaN) && DoubleFamily.isFiniteBits(Double.MIN_VALUE)
        && !DoubleFamily.isSubnormalBitsF(0x7FC00000) && DoubleFamily.isFiniteBitsF(1));
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
    System.out.println("w290 all cases passed");
  }
}
'''
def _run() -> str:
    if not (RTS / "ghcjvm/rts/DoubleFamily.class").is_file():
        p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                           capture_output=True, text=True, timeout=900)
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    src = ROOT / ".build" / "test-javac-cache" / "w290e13-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W290FpScalarCheck.java"; f.write_text(JAVA, encoding="utf-8")
    cp = [RTS] + ([BC] if BC.is_file() else [])
    classes = cached_javac([f], classpath=cp)
    p = subprocess.run([shutil.which("java") or "java", "-cp",
                        ":".join(str(q) for q in (classes, *cp)), "ghcjvm.rts.W290FpScalarCheck"],
                       capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    assert p.returncode == 0, p.stdout + p.stderr
    return p.stdout
class FpScalarLaneTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_regression_value_predicates(self) -> None:
        self.assertIn("ok w290: r-value-predicates", self.out)
    def test_positive_carrier_lanes(self) -> None:
        for leg in ("p-double-bits", "p-float-bits", "p-decode-carrier"):
            self.assertIn("ok w290: " + leg, self.out, leg)
    def test_negative_and_source_guards(self) -> None:
        for leg in ("n-finite-not-special", "n-special-not-subnormal"):
            self.assertIn("ok w290: " + leg, self.out, leg)
        rts = (ROOT / "jvm/rts/src/ghcjvm/rts/DoubleFamily.java").read_text()
        self.assertIn("Note [W290 FP Scalar Lane Conversion Elimination]", rts)
        self.assertIn("isNaNBits(long bits)", rts); self.assertIn("isNaNBitsF(int bits)", rts)
        for fam in ("FloatFamily.java", "DoubleFamily.java"):
            src = (ROOT / "jvm/compiler/src/ghcjvm/compiler" / fam).read_text()
            self.assertEqual(src.count("negativeFusedMultiplyAdd(boolean"), 0, fam)
            self.assertIn("Note [W290 FP Scalar Lane Conversion Elimination]", src)
        dbl = (ROOT / "jvm/compiler/src/ghcjvm/compiler/DoubleFamily.java").read_text()
        self.assertLessEqual(dbl.count('"longBitsToDouble"'), 2)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
