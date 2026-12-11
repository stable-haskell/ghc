#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w287-e15): fixnum IntegerFastOps overflow legs, unsigned
Word64Ops div/mod/clz (one division for quotRem), branchless IEEE classifiers.
Regression: IS/IS ADD/SUB/MUL overflow and QUOT/DIV MIN/-1 declined to the wide
limb chain, GCD declined on IS/IS, Word64Ops had no div/mod/clz, classifiers
were branchy ternaries. Positive (+): BigInteger/JDK differential over edge +
seeded corpora. Negative (-): zero divisors throw/decline scratch-untouched,
unknown ops decline, float upper bits ignored. Harness: cached_javac vs rts."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
FAST = ROOT / "jvm/rts/src/ghcjvm/rts/IntegerFastOps.java"; W64 = ROOT / "jvm/rts/src/ghcjvm/rts/Word64Ops.java"
FOPS = ROOT / "jvm/rts/src/ghcjvm/rts/FloatClassifyOps.java"; DOPS = ROOT / "jvm/rts/src/ghcjvm/rts/DoubleClassifyOps.java"
LEGS = ("overflow-arange", "gcd-and-divmod-fixnum", "word64-divmod-clz", "classify-corpus", "refuses")
HARNESS = r"""
package ghcjvm.rts;
import java.math.BigInteger; import java.util.Random;
public final class W287E15Check {
  static final Info ISI = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  static final Info IPI = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  static final Info INI = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  static final Fiber F = new Fiber(1L << 40, 1 << 20, false);
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void eq(Object a, Object b) { if (!a.equals(b)) throw new AssertionError(a + " != " + b); }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Con is(long v) { return new Con.W1(ISI, v); }
  static BigInteger bi(Con c) { if (c == null) return null; if (c.info == ISI) return BigInteger.valueOf(((Con.W1) c).w0); BigInteger m = BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0); return c.info == INI ? m.negate() : m; }
  static BigInteger u64(long w) { return new BigInteger(Long.toUnsignedString(w)); }
  static BigInteger oracle(int op, long x, long y) {
    BigInteger a = BigInteger.valueOf(x), b = BigInteger.valueOf(y);
    if (op < 6) return switch (op) { case 0 -> a.add(b); case 1 -> a.subtract(b); default -> a.multiply(b); };
    if (op == 13) return a.gcd(b);
    BigInteger[] q = a.divideAndRemainder(b);
    boolean adj = q[1].signum() != 0 && ((q[1].signum() < 0) != (y < 0));
    return switch (op) {
      case 6 -> q[0]; case 7 -> q[1]; case 8 -> adj ? q[0].subtract(BigInteger.ONE) : q[0];
      case 9 -> adj ? q[1].add(b) : q[1]; default -> throw new AssertionError("op"); };
  }
  public static void main(String[] args) {
    long[] vs = {0, 1, -1, 7, -7, 42, -42, Long.MAX_VALUE, Long.MIN_VALUE, Long.MAX_VALUE - 1, -Long.MAX_VALUE, 0x123456789L, -0x123456789L, 3037000500L, -3037000500L};
    leg("overflow-arange", () -> {
      for (long x : vs) for (long y : vs) for (int op : new int[] {0, 1, 2}) {
        Con c = IntegerFastOps.evalBinaryOrNull(F, op, is(x), is(y), ISI, IPI, INI);
        yes(c != null, "overflow declined op=" + op + " " + x + " " + y); eq(bi(c), oracle(op, x, y)); }
      Random r = new Random(287015L);
      for (int t = 0; t < 3000; t++) { long x = r.nextLong(), y = r.nextLong();
        for (int op : new int[] {0, 1, 2}) eq(bi(IntegerFastOps.evalBinaryOrNull(F, op, is(x), is(y), ISI, IPI, INI)), oracle(op, x, y)); }
    });
    leg("gcd-and-divmod-fixnum", () -> {
      for (long x : vs) for (long y : vs) {
        eq(bi(IntegerFastOps.evalBinaryOrNull(F, 13, is(x), is(y), ISI, IPI, INI)), oracle(13, x, y));
        if (y != 0) for (int op : new int[] {6, 7, 8, 9}) eq(bi(IntegerFastOps.evalBinaryOrNull(F, op, is(x), is(y), ISI, IPI, INI)), oracle(op, x, y)); }
      eq(bi(IntegerFastOps.evalBinaryIS(F, 13, -48, 36, ISI)), BigInteger.valueOf(12));
      yes(IntegerFastOps.quotRemInteger(F, is(Long.MIN_VALUE), is(-1), ISI, IPI, INI), "qr min/-1");
      eq(bi((Con) F.r[0]), u64(Long.MIN_VALUE)); eq(bi((Con) F.r[1]), BigInteger.ZERO);
    });
    leg("word64-divmod-clz", () -> {
      long[] us = {0, 1, 9, 10, 99, 100, Long.MAX_VALUE, -1L, Long.MIN_VALUE, 0x123456789ABCDEFL, 10000000000L, 999999999999999999L};
      Random r = new Random(287015L); long[] rs = new long[us.length + 200]; System.arraycopy(us, 0, rs, 0, us.length);
      for (int i = us.length; i < rs.length; i++) rs[i] = r.nextLong();
      for (long u : rs) {
        eq(Word64Ops.countLeadingZeros64(u), Long.numberOfLeadingZeros(u));
        byte[] out = new byte[24]; int end = Word64Ops.formatUnsigned64(u, out, 3);
        eq(new String(out, 3, end - 3, java.nio.charset.StandardCharsets.US_ASCII), Long.toUnsignedString(u));
        for (long v : new long[] {1, 3, 10, -1L, Long.MIN_VALUE, 0x100000001L}) {
          eq(u64(Word64Ops.divUnsigned64(u, v)), u64(u).divide(u64(v))); eq(u64(Word64Ops.remUnsigned64(u, v)), u64(u).remainder(u64(v)));
          yes(Word64Ops.quotRemUnsigned64(F, u, v), "quotRem"); eq(F.w[0], Word64Ops.divUnsigned64(u, v)); eq(F.w[1], Word64Ops.remUnsigned64(u, v)); }
        long m = (u == 0 || u == -1L) ? 1000000007L : u;
        eq(u64(Word64Ops.mulModWord64(u, 123456789L, m)), u64(u).multiply(u64(123456789L)).remainder(u64(m))); }
    });
    leg("classify-corpus", () -> {
      int[] fp = {0, 0x80000000, 1, 0x807FFFFF, 0x00800000, 0x7F7FFFFF, 0x7F800000, 0xFF800000, 0x7FC00000, 0x7F800001, 0xFFC12345, 0x3F800000, 0xBF800000};
      for (int p : fp) { float f = Float.intBitsToFloat(p); long raw = (0x5A5A1234L << 32) | (p & 0xFFFFFFFFL);
        eq(FloatClassifyOps.isFloatNaN(raw), Float.isNaN(f) ? 1L : 0L); eq(FloatClassifyOps.isFloatInfinite(raw), Float.isInfinite(f) ? 1L : 0L);
        eq(FloatClassifyOps.isFloatDenormalized(raw), (f != 0.0f && Math.abs(f) < Float.MIN_NORMAL) ? 1L : 0L);
        eq(FloatClassifyOps.isFloatNegativeZero(raw), (1.0f / f == Float.NEGATIVE_INFINITY) ? 1L : 0L);
        eq(FloatClassifyOps.isFloatFinite(raw), Float.isFinite(f) ? 1L : 0L); }
      long[] dp = {0L, 0x8000000000000000L, 1L, 0x000FFFFFFFFFFFFFL, 0x0010000000000000L, 0x7FEFFFFFFFFFFFFFL, 0x7FF0000000000000L, 0xFFF0000000000000L, 0x7FF8000000000000L, 0x7FF0000000000001L, 0xFFF8123456789ABCL, 0x3FF0000000000000L};
      for (long p : dp) { double d = Double.longBitsToDouble(p);
        eq(DoubleClassifyOps.isDoubleNaN(p), Double.isNaN(d) ? 1L : 0L); eq(DoubleClassifyOps.isDoubleInfinite(p), Double.isInfinite(d) ? 1L : 0L);
        eq(DoubleClassifyOps.isDoubleDenormalized(p), (d != 0.0 && Math.abs(d) < Double.MIN_NORMAL) ? 1L : 0L);
        eq(DoubleClassifyOps.isDoubleNegativeZero(p), (1.0 / d == Double.NEGATIVE_INFINITY) ? 1L : 0L);
        eq(DoubleClassifyOps.isDoubleFinite(p), Double.isFinite(d) ? 1L : 0L); }
      Random r = new Random(287015L);
      for (int t = 0; t < 20000; t++) { int p = r.nextInt(); float f = Float.intBitsToFloat(p);
        yes(FloatClassifyOps.isFloatNaN(p) == (Float.isNaN(f) ? 1L : 0L) && FloatClassifyOps.isFloatInfinite(p) == (Float.isInfinite(f) ? 1L : 0L)
            && FloatClassifyOps.isFloatFinite(p) == (Float.isFinite(f) ? 1L : 0L)
            && FloatClassifyOps.isFloatDenormalized(p) == ((f != 0.0f && Math.abs(f) < Float.MIN_NORMAL) ? 1L : 0L), "f random");
        long q = r.nextLong(); double d = Double.longBitsToDouble(q);
        yes(DoubleClassifyOps.isDoubleNaN(q) == (Double.isNaN(d) ? 1L : 0L) && DoubleClassifyOps.isDoubleFinite(q) == (Double.isFinite(d) ? 1L : 0L), "d random"); }
    });
    leg("refuses", () -> {
      for (int divOp : new int[] {6, 7, 8, 9}) yes(IntegerFastOps.evalBinaryOrNull(F, divOp, is(7), is(0), ISI, IPI, INI) == null, "int div0");
      yes(IntegerFastOps.evalBinaryOrNull(F, 99, is(1), is(1), ISI, IPI, INI) == null, "unknown op");
      yes(IntegerFastOps.evalBinaryOrNull(F, 0, null, is(1), ISI, IPI, INI) == null, "unevaluated");
      F.r[0] = "SENT"; F.r[1] = "SENT2";
      yes(!IntegerFastOps.quotRemInteger(F, is(7), is(0), ISI, IPI, INI), "qr div0"); eq(F.r[0], "SENT"); eq(F.r[1], "SENT2");
      boolean threw = false; try { Word64Ops.divUnsigned64(5, 0); } catch (ArithmeticException e) { threw = true; } yes(threw, "u64 div0");
      threw = false; try { Word64Ops.remUnsigned64(5, 0); } catch (ArithmeticException e) { threw = true; } yes(threw, "u64 rem0");
      F.w[0] = 42L; F.w[1] = 43L;
      yes(!Word64Ops.quotRemUnsigned64(F, 5, 0), "u64 quotRem div0"); eq(F.w[0], 42L); eq(F.w[1], 43L);
    });
    System.out.println(fails == 0 ? "W287E15 SUMMARY ok" : "W287E15 SUMMARY failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_regression_new_shapes_present(self) -> None:
        fast, w64 = FAST.read_text(encoding="utf-8"), W64.read_text(encoding="utf-8")
        for tok in ("boxSignedMag128", "mul128Mag", "gcdWordUnsigned"):
            self.assertIn(tok, fast, "IntegerFastOps pin: " + tok)
        for tok in ("divUnsigned64", "remUnsigned64", "quotRemUnsigned64", "countLeadingZeros64"):
            self.assertIn(tok, w64, "Word64Ops pin: " + tok)
        for p in (FOPS, DOPS):
            src = p.read_text(encoding="utf-8")
            self.assertNotIn("? 1L : 0L", src, "branchy ternary remains: " + p.name)
            self.assertIn(">>> 31" if p is FOPS else ">>> 63", src)
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    def test_harness_differential(self) -> None:
        rts = ROOT / ".build" / "jvm" / "rts"
        if not (shutil.which("java") and shutil.which("javac") and (rts / "ghcjvm/rts/IntegerFastOps.class").is_file()):
            self.skipTest("no JDK or rts-build-fast classes: w287-e15 run deferred")
        with tempfile.TemporaryDirectory(prefix="w287e15-") as tmp:
            src = Path(tmp) / "ghcjvm" / "rts" / "W287E15Check.java"
            src.parent.mkdir(parents=True); src.write_text(HARNESS, encoding="utf-8")
            classes = cached_javac([src], classpath=[rts])
            proc = subprocess.run([shutil.which("java"), "-cp", f"{classes}:{rts}", "ghcjvm.rts.W287E15Check"],
                                  cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:] + proc.stdout[-4000:])
        for marker in LEGS: self.assertIn("ok " + marker, proc.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", proc.stdout, proc.stdout[-4000:])
if __name__ == "__main__": unittest.main()
