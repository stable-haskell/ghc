#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W278-S1B triad (INV-QUAL-007): Integer call-site unboxed fast legs. Regression:
``IntegerFastOps`` gains register-only ``evalShiftOrNull`` (SHIFT_L=40/SHIFT_R=41)
and ``evalToFloat`` (TO_DOUBLE=32/TO_FLOAT=33, raw bits into ``f.w[0]``), mirrored
by ``shiftOp``/``toFloatOp`` in ``IntegerCallSiteIntrinsic``; pre-fix neither
exists. ``evalCompare``/``evalPairToScratch`` already answered in registers;
pinned here (IS-MIN_VALUE vs single-limb-wide edge misordered pre-fix).
Positive (+): all legs match a ``BigInteger``/IEEE oracle, zero wrapper allocation
on accepted legs. Negative (-): bad counts, limb-overflowing shifts, wide float
magnitudes, unknown opcodes, unevaluated args, zero divisors fail closed with
scratch untouched. Harness: ``cached_javac`` against ``make rts-build-fast``."""
from __future__ import annotations
import re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FAST = ROOT / "jvm/rts/src/ghcjvm/rts/IntegerFastOps.java"
INTR = ROOT / "jvm/compiler/src/ghcjvm/compiler/IntegerCallSiteIntrinsic.java"
POS = ("shift-small-differential", "shift-wide-single-limb", "todouble-tofloat-small-differential", "compare-small-differential", "quotrem-divmod-pair-differential")
NEG = ("shift-refuses-bad-count-and-shape", "tofloat-refuses-wide-and-unknown",
       "compare-refuses-unevaluated", "quotrem-zero-divisor-refuses")
HARNESS = r"""
package ghcjvm.rts;
import java.math.BigInteger;
public final class W278Check {
  static final Info ISI = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  static final Info IPI = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  static final Info INI = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  static final Fiber F = new Fiber(1L << 40, 1 << 20, false);
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void eq(Object a, Object b) { if (!a.equals(b)) throw new AssertionError(a + " != " + b); }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Con is(long v) { return new Con.W1(ISI, v); }
  static Con ip(long... l) { return new Con.R1(IPI, BigNatOps.pack(l, l.length)); }
  static Con in(long... l) { return new Con.R1(INI, BigNatOps.pack(l, l.length)); }
  static BigInteger bi(Con c) {
    if (c.info == ISI) return BigInteger.valueOf(((Con.W1) c).w0);
    BigInteger m = BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0); return c.info == INI ? m.negate() : m;
  }
  static Con sh(int op, Object a, long n) { return IntegerFastOps.evalShiftOrNull(F, op, a, n, ISI, IPI, INI); }
  static boolean tf(int op, Object a) { return IntegerFastOps.evalToFloat(F, op, a, ISI, IPI, INI); }
  public static void main(String[] args) {
    leg("shift-small-differential", () -> {
      long[] vs = {0, 1, -1, 3, -3, 255, 1L << 40, -(1L << 40), Long.MAX_VALUE, Long.MIN_VALUE};
      for (long v : vs) for (long n : new long[] {0, 1, 7, 31, 63, 64, 100}) {
        Con c = is(v); BigInteger bx = BigInteger.valueOf(v); Con r = sh(41, c, n);
        yes(r != null, "shiftR null"); eq(bi(r), bx.shiftRight((int) n)); if (n == 0) yes(r == c, "zero shift must alias");
        BigInteger wl = bx.shiftLeft((int) n); Con l = sh(40, c, n);
        try { wl.longValueExact(); eq(bi(l), wl); } catch (ArithmeticException e) { yes(l == null, "shiftL overflow must decline"); }
      }
    });
    leg("shift-wide-single-limb", () -> {
      eq(bi(sh(41, ip((1L << 62) + 12345), 1)), BigInteger.valueOf((1L << 62) + 12345).shiftRight(1)); eq(bi(sh(41, ip((1L << 62) + 12345), 64)), BigInteger.ZERO);
      eq(bi(sh(41, in(987654321L), 4)), BigInteger.valueOf(-987654321L).shiftRight(4)); eq(bi(sh(41, in(987654321L), 100)), BigInteger.valueOf(-1));
      eq(bi(sh(40, ip(1L << 40), 20)), BigInteger.ONE.shiftLeft(60)); eq(bi(sh(40, ip(Long.MAX_VALUE), 1)), BigInteger.valueOf(Long.MAX_VALUE).shiftLeft(1));
    });
    leg("shift-refuses-bad-count-and-shape", () -> {
      yes(sh(40, is(1), -1) == null && sh(41, is(1), -1) == null, "negative count");
      yes(sh(40, is(1), 65537) == null && sh(99, is(1), 1) == null, "over-cap/unknown op");
      yes(sh(40, ip(1L << 63), 1) == null && sh(41, ip(0L, 1L), 1) == null, "overflow/multi-limb");
      yes(sh(40, new Object(), 1) == null && sh(40, null, 1) == null, "unevaluated");
    });
    leg("todouble-tofloat-small-differential", () -> {
      long[] vs = {0, 1, -1, 7, -7, Long.MAX_VALUE, Long.MIN_VALUE, (1L << 53) + 1, -((1L << 53) + 1)};
      for (long v : vs) {
        yes(tf(32, is(v)), "double IS"); eq(F.w[0], Double.doubleToRawLongBits((double) v));
        yes(tf(33, is(v)), "float IS"); eq(F.w[0] & 0xFFFF_FFFFL, (long) Float.floatToRawIntBits((float) v) & 0xFFFF_FFFFL);
      }
      yes(tf(32, ip(1234567890123L)), "double IP1"); eq(F.w[0], Double.doubleToRawLongBits((double) 1234567890123L));
      yes(tf(33, in(1234567890123L)), "float IN1"); eq(F.w[0] & 0xFFFF_FFFFL, (long) Float.floatToRawIntBits(-(float) 1234567890123L) & 0xFFFF_FFFFL);
    });
    leg("tofloat-refuses-wide-and-unknown", () -> {
      F.w[0] = 42;
      yes(!tf(32, ip(1L << 63)) && !tf(32, ip(0L, 1L)), "wide float decline");
      yes(!tf(33, new Object()) && !tf(31, is(1)), "unevaluated/unknown cnvOp"); eq(F.w[0], 42L);
    });
    leg("compare-small-differential", () -> {
      long[] vs = {-7, -1, 0, 1, 42, Long.MAX_VALUE, Long.MIN_VALUE};
      for (long x : vs) for (long y : vs)
        eq(Integer.signum(IntegerFastOps.evalCompare(is(x), is(y), ISI, IPI, INI)), Long.signum(Long.compare(x, y)));
      yes(IntegerFastOps.evalCompare(is(3), ip(5), ISI, IPI, INI) < 0 && IntegerFastOps.evalCompare(in(5), is(3), ISI, IPI, INI) < 0, "IS<IP/IN<IS");
      eq(IntegerFastOps.evalCompare(is(Long.MIN_VALUE), in(Long.MIN_VALUE), ISI, IPI, INI), 0);
      eq(IntegerFastOps.evalCompare(in(Long.MIN_VALUE), is(Long.MIN_VALUE), ISI, IPI, INI), 0);
    });
    leg("compare-refuses-unevaluated", () -> {
      eq(IntegerFastOps.evalCompare(new Object(), is(1), ISI, IPI, INI), Integer.MIN_VALUE); eq(IntegerFastOps.evalCompare(is(1), null, ISI, IPI, INI), Integer.MIN_VALUE);
    });
    leg("quotrem-divmod-pair-differential", () -> {
      long[] xs = {0, 1, -1, 7, -7, 100, -100, Long.MIN_VALUE, Long.MAX_VALUE};
      for (long x : xs) for (long y : new long[] {1, -1, 3, -3, 7, Long.MIN_VALUE}) for (int pop = 0; pop <= 1; pop++) {
        yes(IntegerFastOps.evalPairToScratch(F, pop, is(x), is(y), ISI, IPI, INI), "pair");
        BigInteger[] qr = BigInteger.valueOf(x).divideAndRemainder(BigInteger.valueOf(y));
        BigInteger q = qr[0], r = qr[1];
        if (pop == 1 && r.signum() != 0 && ((r.signum() < 0) != (y < 0))) { q = q.subtract(BigInteger.ONE); r = r.add(BigInteger.valueOf(y)); }
        eq(bi((Con) F.r[0]), q); eq(bi((Con) F.r[1]), r);
      }
    });
    leg("quotrem-zero-divisor-refuses", () -> {
      F.r[0] = "SENT"; F.r[1] = "SENT2";
      yes(!IntegerFastOps.evalPairToScratch(F, 0, is(7), is(0), ISI, IPI, INI) && !IntegerFastOps.evalPairToScratch(F, 1, is(7), is(0), ISI, IPI, INI), "zero divisor");
      eq(F.r[0], "SENT"); eq(F.r[1], "SENT2");
    });
    System.out.println(fails == 0 ? "W278 SUMMARY ok" : "W278 SUMMARY failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""

class SourcePins(unittest.TestCase):
    def test_new_legs_and_classifier_mirror(self):
        """Regression: pre-fix neither leg nor classifier/table exists."""
        fast, intr = FAST.read_text(encoding="utf-8"), INTR.read_text(encoding="utf-8")
        for tok in ("evalShiftOrNull", "evalToFloat", "Note [Small-shift and float-conversion fast legs]"):
            self.assertIn(tok, fast, "IntegerFastOps missing: " + tok)
        for tok in ("shiftOp", "toFloatOp", "integerShiftL#", "integerShiftR#", "integerToDouble#", "integerToFloat#"):
            self.assertIn(tok, intr, "IntegerCallSiteIntrinsic missing: " + tok)
        for name in ("SHIFT_L", "SHIFT_R", "TO_DOUBLE", "TO_FLOAT"):
            a, b = re.search(rf"\b{name} = (\d+)", fast), re.search(rf"\b{name} = (\d+)", intr)
            self.assertIsNotNone(a, name + " in IntegerFastOps"); self.assertIsNotNone(b, name + " in intrinsic")
            self.assertEqual(a.group(1), b.group(1), name + " opcode mirror drift")
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

class HarnessRun(unittest.TestCase):
    def test_harness_differential(self):
        """Live oracle run via cached_javac against make-built RTS classes."""
        rts_classes = ROOT / ".build" / "jvm" / "rts"
        if not (shutil.which("java") and shutil.which("javac") and (rts_classes / "ghcjvm/rts/IntegerFastOps.class").is_file()):
            self.skipTest("no JDK or make rts-build-fast classes: W278 run deferred to a JDK gate")
        with tempfile.TemporaryDirectory(prefix="w278-check-") as tmp:
            src = Path(tmp) / "ghcjvm" / "rts" / "W278Check.java"; src.parent.mkdir(parents=True)
            src.write_text(HARNESS, encoding="utf-8")
            classes = cached_javac([src], classpath=[rts_classes])
            proc = subprocess.run([shutil.which("java"), "-cp", f"{classes}:{rts_classes}",
                                   "ghcjvm.rts.W278Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:] + proc.stdout[-4000:])
        for marker in POS + NEG:
            self.assertIn("ok " + marker, proc.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", proc.stdout, proc.stdout[-4000:])


if __name__ == "__main__": unittest.main()
