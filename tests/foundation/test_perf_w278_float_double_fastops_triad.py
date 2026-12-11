#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w278-s1d: DoubleFamily/RealFastOps Double#/Float# perf.
Pre-fix: no RTS DoubleFamily; classify re-extracted per predicate, decode boxed.
Post-fix: fused classify (class|sign), scalar pinned decode, pinned encode
delegation, direct primitive Math transcendentals. Regression: structural
legs fail pre-fix. (+): class/decode/round-trip, encode/Math fixed vectors.
(-): NaN payloads, inf, +/-0, INT64_MIN wrap, overflow/underflow, rint NaN."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
DF = ROOT / "jvm/rts/src/ghcjvm/rts/DoubleFamily.java"
RFO = ROOT / "jvm/rts/src/ghcjvm/rts/RealFastOps.java"
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
public final class W278DdCheck {
  static void ok(String n, boolean b) { System.out.println((b ? "ok " : "FAIL ") + n); if (!b) throw new AssertionError(n); }
  static long db(double d) { return Double.doubleToRawLongBits(d); }
  public static void main(String[] a) {
    ok("w278.clsD", DoubleFamily.doubleClass(0L) == 0 && DoubleFamily.doubleClass(Long.MIN_VALUE) == 8
        && DoubleFamily.doubleClass(1L) == 1 && DoubleFamily.doubleClass(Long.MIN_VALUE | 1L) == 9
        && DoubleFamily.doubleClass(db(1.0)) == 2 && DoubleFamily.doubleClass(db(-1.0)) == 10
        && DoubleFamily.doubleClass(db(Double.POSITIVE_INFINITY)) == 3
        && DoubleFamily.doubleClass(db(Double.NEGATIVE_INFINITY)) == 11
        && DoubleFamily.doubleClass(0x7FF8000000001234L) == 4
        && DoubleFamily.doubleClass(0xFFF0000000000001L) == 12
        && DoubleFamily.doubleClass(0x7FF0000000000001L) == 4);
    ok("w278.clsF", DoubleFamily.floatClass(0) == 0 && DoubleFamily.floatClass(Integer.MIN_VALUE) == 8
        && DoubleFamily.floatClass(1) == 1 && DoubleFamily.floatClass(0x3F800000) == 2
        && DoubleFamily.floatClass(0x7F800000) == 3 && DoubleFamily.floatClass(0x7FC00001) == 4
        && DoubleFamily.floatClass(0xFF800000) == 11);
    ok("w278.clsViaReal", RealFastOps.doubleClass(db(-1.0)) == 10
        && RealFastOps.floatClass(1) == 1 && RealFastOps.decodeDoubleExponent(db(1.0)) == -52L);
    ok("w278.decD", DoubleFamily.decodeDoubleMantissa(db(1.0)) == (1L << 52)
        && DoubleFamily.decodeDoubleExponent(db(1.0)) == -52L
        && DoubleFamily.decodeDoubleMantissa(db(-1.5)) == -((1L << 52) + (1L << 51))
        && DoubleFamily.decodeDoubleMantissa(1L) == (1L << 52)
        && DoubleFamily.decodeDoubleExponent(1L) == -1126L
        && DoubleFamily.decodeDoubleMantissa(0L) == 0 && DoubleFamily.decodeDoubleMantissa(Long.MIN_VALUE) == 0
        && DoubleFamily.decodeDoubleExponent(Long.MIN_VALUE) == 0);
    ok("w278.decF", DoubleFamily.decodeFloatMantissa(Float.floatToRawIntBits(1.0f)) == (1 << 23)
        && DoubleFamily.decodeFloatExponent(Float.floatToRawIntBits(1.0f)) == -23
        && DoubleFamily.decodeFloatMantissa(1) == (1 << 23)
        && DoubleFamily.decodeFloatExponent(1) == -172
        && DoubleFamily.decodeFloatMantissa(Integer.MIN_VALUE) == 0
        && DoubleFamily.decodeFloatExponent(Integer.MIN_VALUE) == 0);
    double[] dv = {1.0, -1.5, Double.MIN_VALUE, 1234.5, -0.25};
    boolean rt = true;
    for (double d : dv) {
      long m = DoubleFamily.decodeDoubleMantissa(db(d)), e = DoubleFamily.decodeDoubleExponent(db(d));
      rt &= db(DoubleFamily.intEncodeDouble(m, e)) == db(d);
    }
    float[] fv = {1.0f, -1.5f, Float.MIN_VALUE, 1234.5f};
    for (float f : fv) {
      int m = DoubleFamily.decodeFloatMantissa(Float.floatToRawIntBits(f));
      int e = DoubleFamily.decodeFloatExponent(Float.floatToRawIntBits(f));
      rt &= Float.floatToRawIntBits(DoubleFamily.intEncodeFloat(m, e)) == Float.floatToRawIntBits(f);
    }
    ok("w278.roundTrip", rt);
    boolean enc = true;
    long[][] vec = {{0, Long.MAX_VALUE}, {1, 2000}, {-1, -2000}, {Long.MIN_VALUE, 0}, {-1L, 0}, {123456789L, -17}};
    for (long[] p : vec) {
      enc &= db(DoubleFamily.intEncodeDouble(p[0], p[1])) == db(PrimFloatEncodeOps.intEncodeDouble(p[0], p[1]))
          && db(DoubleFamily.wordEncodeDouble(p[0], p[1])) == db(PrimFloatEncodeOps.wordEncodeDouble(p[0], p[1]))
          && Float.floatToRawIntBits(DoubleFamily.intEncodeFloat(p[0], p[1]))
              == Float.floatToRawIntBits(PrimFloatEncodeOps.intEncodeFloat(p[0], p[1]));
    }
    ok("w278.encodePinned", enc && db(DoubleFamily.intEncodeDouble(Long.MIN_VALUE, 0)) == db(9223372036854775808.0)
        && db(DoubleFamily.intEncodeDouble(-1, -2000)) == Long.MIN_VALUE
        && db(DoubleFamily.intEncodeDouble(0, Long.MAX_VALUE)) == 0L);
    boolean tr = true;
    for (double d : dv) {
      tr &= db(DoubleFamily.exp(d)) == db(Math.exp(d)) && db(DoubleFamily.log(d)) == db(Math.log(d))
          && db(DoubleFamily.sin(d)) == db(Math.sin(d)) && db(DoubleFamily.sqrt(d)) == db(Math.sqrt(d))
          && db(DoubleFamily.pow(d, 2.5d)) == db(Math.pow(d, 2.5d))
          && db(RealFastOps.exp(d)) == db(Math.exp(d));
    }
    for (float f : fv) {
      tr &= Float.floatToRawIntBits(DoubleFamily.sinF(f)) == Float.floatToRawIntBits((float) Math.sin(f))
          && Float.floatToRawIntBits(DoubleFamily.sqrtF(f)) == Float.floatToRawIntBits((float) Math.sqrt(f));
    }
    ok("w278.transcendental", tr);
    long nan = 0x7FF8000000001234L;
    ok("w278.negPayload", DoubleFamily.negateBits(nan) == (nan ^ Long.MIN_VALUE)
        && DoubleFamily.absBits(nan | Long.MIN_VALUE) == nan
        && DoubleFamily.isNaNBits(Double.longBitsToDouble(nan))
        && DoubleFamily.isSubnormalBits(Double.longBitsToDouble(1L))
        && !DoubleFamily.isFiniteBits(Double.POSITIVE_INFINITY)
        && DoubleFamily.rintDouble(0.5) == 0.0 && DoubleFamily.rintDouble(1.5) == 2.0
        && db(DoubleFamily.rintDouble(Double.longBitsToDouble(nan))) == nan);
    int bad = 0; long acc = 0;
    for (int i = 0; i < 200000; i++) {
      double d = i * 0.25 - 1000.0;
      acc += DoubleFamily.doubleClass(db(d));
      if (db(DoubleFamily.intEncodeDouble(DoubleFamily.decodeDoubleMantissa(db(d)),
          DoubleFamily.decodeDoubleExponent(db(d)))) != db(d)) bad++;
    }
    ok("w278.loop", bad == 0 && acc > 0);
    System.out.println("w278 all cases passed");
  }
}
"""


class W278DdTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/PrimFloatEncodeOps.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w278-dd-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W278DdCheck.java"
        src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])

    def test_regression_shape(self) -> None:
        self.assertTrue(DF.is_file())
        df, rfo = DF.read_text(encoding="utf-8"), RFO.read_text(encoding="utf-8")
        for bad in ("Double[]", "Float[]", "Object[]", "new double[", "new float[",
                    ".stream(", "BigDecimal", "Double.valueOf", "Float.valueOf"):
            self.assertNotIn(bad, df)
        for good in ("note [w278 fused float classify and scalar decode]",
                     "decodedoublemantissa", "decodefloatexponent", "doubleclass", "floatclass"):
            self.assertIn(good, df.lower())
        self.assertIn("DoubleFamily.doubleClass", rfo); self.assertTrue(all(rfo.count(s) == 1 for s in ("int doubleClass(long", "int floatClass(int", "long decodeDoubleMantissa", "long decodeDoubleExponent", "int decodeFloatMantissa", "int decodeFloatExponent", "double encodeDouble", "float encodeFloat", "double exp(", "double log(", "double sin(", "double cos(", "double sqrt(", "double pow(")), "w281 duplicate RealFastOps forwarding methods")
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}",
                            "ghcjvm.rts.W278DdCheck"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode == 0, True, p.stdout + p.stderr)
        for m in ("ok w278.clsD", "ok w278.clsF", "ok w278.clsViaReal", "ok w278.decD", "ok w278.decF",
                  "ok w278.roundTrip", "ok w278.encodePinned", "ok w278.transcendental",
                  "ok w278.negPayload", "ok w278.loop", "w278 all cases passed"):
            self.assertIn(m, p.stdout)

if __name__ == "__main__":
    unittest.main()
