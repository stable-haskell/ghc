#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W279-s1c triad (INV-QUAL-007): direct static Integer/Word64 fast paths.
Regression: ``IntegerFastOps`` gains primitive-payload ``compareIS`` /
``evalBinaryIS`` / ``evalPairIS`` (no temporary ``Integer`` boxes as args),
named ``quotRemInteger``/``divModInteger``/``andInteger``/``orInteger``/
``xorInteger``/``compareInteger`` entries, a new RTS ``Word64Ops``
(``word2Integer``/``integer2Word``/unsigned ``compareWord64``), and intrinsic
mirrors (``pairOp``/``compare3Op`` + Haskell-level names); pre-fix none exist.
Positive (+): every leg matches a ``BigInteger`` oracle (IS/IS, ISxwide,
high-bit words). Negative (-): zero divisors, unevaluated args, unknown ops
fail closed, scratch untouched. Harness: ``cached_javac`` vs rts classes."""
from __future__ import annotations
import re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FAST = ROOT / "jvm/rts/src/ghcjvm/rts/IntegerFastOps.java"
INTR = ROOT / "jvm/compiler/src/ghcjvm/compiler/IntegerCallSiteIntrinsic.java"
W64 = ROOT / "jvm/rts/src/ghcjvm/rts/Word64Ops.java"
POS = ("compare-is-differential", "logic-is-differential", "logic-wide-differential", "pair-is-differential", "word2integer-integer2word-differential")
NEG = ("compare-refuses-unevaluated", "pair-refuses-zero-divisor", "logic-refuses-unevaluated-and-unknown", "word-refuses-unevaluated")
HARNESS = r"""
package ghcjvm.rts;
import java.math.BigInteger;
public final class W279Check {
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
  static BigInteger u64(long w) { return new BigInteger(Long.toUnsignedString(w)); }
  public static void main(String[] args) {
    leg("compare-is-differential", () -> {
      long[] vs = {0, 1, -1, 42, -42, Long.MAX_VALUE, Long.MIN_VALUE};
      for (long x : vs) for (long y : vs) {
        eq(Integer.signum(IntegerFastOps.compareIS(x, y)), Long.signum(Long.compare(x, y)));
        eq(Integer.signum(IntegerFastOps.compareInteger(is(x), is(y), ISI, IPI, INI)), Long.signum(Long.compare(x, y)));
      }
      yes(Word64Ops.compareWord64(-1L, 1L) > 0 && Word64Ops.compareWord64(1L, -1L) < 0 && Word64Ops.compareWord64(-1L, -1L) == 0, "unsigned word compare");
    });
    leg("logic-is-differential", () -> {
      long[] vs = {0, 1, -1, 0x1234L, -0x1234L, Long.MAX_VALUE, Long.MIN_VALUE};
      for (long x : vs) for (long y : vs) {
        eq(bi(IntegerFastOps.andInteger(F, is(x), is(y), ISI, IPI, INI)), BigInteger.valueOf(x & y));
        eq(bi(IntegerFastOps.orInteger(F, is(x), is(y), ISI, IPI, INI)), BigInteger.valueOf(x | y));
        eq(bi(IntegerFastOps.xorInteger(F, is(x), is(y), ISI, IPI, INI)), BigInteger.valueOf(x ^ y));
        eq(bi(IntegerFastOps.evalBinaryIS(F, 4, x, y, ISI)), BigInteger.valueOf(x & y));
      }
    });
    leg("logic-wide-differential", () -> {
      eq(bi(IntegerFastOps.andInteger(F, ip(-1L, 1L), is(0xFFL), ISI, IPI, INI)), BigInteger.ONE.shiftLeft(65).subtract(BigInteger.ONE).and(BigInteger.valueOf(0xFFL)));
      eq(bi(IntegerFastOps.orInteger(F, in(5L), is(-8L), ISI, IPI, INI)), BigInteger.valueOf(-5).or(BigInteger.valueOf(-8)));
      eq(bi(IntegerFastOps.xorInteger(F, ip(7L, 3L), ip(1L, 3L), ISI, IPI, INI)), BigInteger.valueOf(6));
    });
    leg("pair-is-differential", () -> {
      long[] xs = {0, 1, -1, 7, -7, 100, -100, Long.MIN_VALUE, Long.MAX_VALUE};
      for (long x : xs) for (long y : new long[] {1, -1, 3, -3, Long.MIN_VALUE}) {
        BigInteger[] qr = BigInteger.valueOf(x).divideAndRemainder(BigInteger.valueOf(y));
        yes(IntegerFastOps.quotRemInteger(F, is(x), is(y), ISI, IPI, INI), "quotRemInteger");
        eq(bi((Con) F.r[0]), qr[0]); eq(bi((Con) F.r[1]), qr[1]);
        BigInteger q = qr[0], r = qr[1];
        if (r.signum() != 0 && ((r.signum() < 0) != (y < 0))) { q = q.subtract(BigInteger.ONE); r = r.add(BigInteger.valueOf(y)); }
        yes(IntegerFastOps.divModInteger(F, is(x), is(y), ISI, IPI, INI), "divModInteger");
        eq(bi((Con) F.r[0]), q); eq(bi((Con) F.r[1]), r);
        yes(IntegerFastOps.evalPairIS(F, 0, x, y, ISI, IPI, INI), "evalPairIS");
        eq(bi((Con) F.r[0]), qr[0]); eq(bi((Con) F.r[1]), qr[1]);
      }
    });
    leg("word2integer-integer2word-differential", () -> {
      for (long w : new long[] {0, 1, Long.MAX_VALUE, -1L, Long.MIN_VALUE, 0x123456789ABCDEFL}) {
        Con c = Word64Ops.word2Integer(F, w, ISI, IPI); eq(bi(c), u64(w));
        yes(Word64Ops.integer2Word(F, c, ISI, IPI, INI), "integer2Word"); eq(F.w[0], w);
      }
      yes(Word64Ops.integer2Word(F, in(9L), ISI, IPI, INI), "IN low limb"); eq(F.w[0], -9L);
      eq(bi(IntegerFastOps.evalFromWord(F, -1L, ISI, IPI)), u64(-1L));
    });
    leg("compare-refuses-unevaluated", () -> {
      eq(IntegerFastOps.compareInteger(new Object(), is(1), ISI, IPI, INI), Integer.MIN_VALUE);
      eq(IntegerFastOps.compareInteger(is(1), null, ISI, IPI, INI), Integer.MIN_VALUE);
    });
    leg("pair-refuses-zero-divisor", () -> {
      F.r[0] = "SENT"; F.r[1] = "SENT2";
      yes(!IntegerFastOps.quotRemInteger(F, is(7), is(0), ISI, IPI, INI), "quotRem div0");
      yes(!IntegerFastOps.divModInteger(F, is(7), is(0), ISI, IPI, INI), "divMod div0");
      yes(!IntegerFastOps.evalPairIS(F, 1, 7, 0, ISI, IPI, INI), "evalPairIS div0");
      eq(F.r[0], "SENT"); eq(F.r[1], "SENT2");
    });
    leg("logic-refuses-unevaluated-and-unknown", () -> {
      yes(IntegerFastOps.andInteger(F, null, is(1), ISI, IPI, INI) == null, "and null");
      yes(IntegerFastOps.xorInteger(F, is(1), new Object(), ISI, IPI, INI) == null, "xor unevaluated");
      yes(IntegerFastOps.evalBinaryIS(F, 99, 1, 1, ISI) == null, "unknown binary op");
      yes(IntegerFastOps.evalBinaryOrNull(F, 99, is(1), is(1), ISI, IPI, INI) == null, "unknown wide op");
    });
    leg("word-refuses-unevaluated", () -> {
      F.w[0] = 42;
      yes(!Word64Ops.integer2Word(F, new Object(), ISI, IPI, INI), "unevaluated");
      yes(!Word64Ops.integer2Word(F, null, ISI, IPI, INI), "null"); eq(F.w[0], 42L);
    });
    System.out.println(fails == 0 ? "W279 SUMMARY ok" : "W279 SUMMARY failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_new_direct_paths_and_mirrors(self):
        fast = FAST.read_text(encoding="utf-8"); intr = INTR.read_text(encoding="utf-8"); w64 = W64.read_text(encoding="utf-8")
        for tok in ("compareIS", "evalBinaryIS", "evalPairIS", "quotRemInteger", "divModInteger", "andInteger", "orInteger", "xorInteger", "compareInteger"):
            self.assertIn(tok, fast, "IntegerFastOps missing: " + tok)
        for tok in ("word2Integer", "integer2Word", "compareWord64"):
            self.assertIn(tok, w64, "Word64Ops missing: " + tok)
        for tok in ("pairOp", "compare3Op", "quotRemInteger", "divModInteger", "word2Integer", "integer2Word", "andInteger", "orInteger", "xorInteger", "compareInteger"):
            self.assertIn(tok, intr, "IntegerCallSiteIntrinsic missing: " + tok)
        for name in ("QUOT_REM", "DIV_MOD", "COMPARE3"):
            a, b = re.search(rf"\b{name} = (\d+)", fast), re.search(rf"\b{name} = (\d+)", intr)
            if name != "COMPARE3":
                self.assertIsNotNone(a, name + " in IntegerFastOps"); self.assertEqual(a.group(1), b.group(1), name + " mirror drift")
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    def test_harness_differential(self):
        rts = ROOT / ".build" / "jvm" / "rts"
        if not (shutil.which("java") and shutil.which("javac") and (rts / "ghcjvm/rts/IntegerFastOps.class").is_file()):
            self.skipTest("no JDK or rts-build-fast classes: W279 run deferred")
        with tempfile.TemporaryDirectory(prefix="w279-check-") as tmp:
            src = Path(tmp) / "ghcjvm" / "rts" / "W279Check.java"; src.parent.mkdir(parents=True)
            src.write_text(HARNESS, encoding="utf-8")
            classes = cached_javac([src], classpath=[rts])
            proc = subprocess.run([shutil.which("java"), "-cp", f"{classes}:{rts}", "ghcjvm.rts.W279Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:] + proc.stdout[-4000:])
        for marker in POS + NEG: self.assertIn("ok " + marker, proc.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", proc.stdout, proc.stdout[-4000:])
if __name__ == "__main__": unittest.main()
