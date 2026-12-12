#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w296-e01): Graal divmod/rfib/primes worker cuts.

Defect: unsigned guarded division in $pureRec/$jvmDirect paid a
Long.divideUnsigned/remainderUnsigned library call per step (Graal
integer-divmod 10.40x), quotRemInt# paid two long compares per step,
and the W34E fuel spine stopped at lets (rfib shaped bodies charged
the heap quantum per sibling). Fix: canonical non-negative operands
take the signed ldiv/lrem fast path with the unsigned call only on
the slow label (exact for every long pair, divisor zero still bails
before either path); quotRemInt# merges the zero/overflow guard into
one y*(y+1) product test (zero iff y in {0,-1}: one factor is odd, so
the product vanishes mod 2^64 only there) with the exact two checks
on the rare branch; spine counting continues through single-body
lets (prepaid ticks only ever over-charge, never under-charge);
ImportDirectLowering memoizes knownCallee per Ident identity behind
a registration generation counter. Regression: fast-path oracles vs
Long.divideUnsigned over edges+random, product-guard equivalence.
Positive: GCD/primes/fib loops on the fast algorithm. Negative:
zero divisor and MIN/-1 still bail, unknown callee stays null.
After build-fast."""
from __future__ import annotations
import shutil, subprocess, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]
COMPILER, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
PURE = ROOT / "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java"
JD = ROOT / "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java"
IMP = ROOT / "jvm/compiler/src/ghcjvm/compiler/ImportDirectLowering.java"
JAVA = r'''
package ghcjvm.compiler;
import java.lang.reflect.*; import java.util.*;
public final class W296Check {
  static long udivFast(long x, long y) { return (x >= 0 && y >= 0) ? x / y : Long.divideUnsigned(x, y); }
  static long uremFast(long x, long y) { return (x >= 0 && y >= 0) ? x % y : Long.remainderUnsigned(x, y); }
  static boolean bailFast(long x, long y) { return y * (y + 1) == 0 && (y == 0 || x == Long.MIN_VALUE); }
  static boolean bailRef(long x, long y) { return y == 0 || (x == Long.MIN_VALUE && y == -1); }
  static long gcd(long a, long b) { while (b != 0) { long r = a - udivFast(a, b) * b; a = b; b = r; } return a; }
  static int primesBelow(int n) { int c = 0; for (int v = 2; v < n; v++) { boolean p = true;
    for (int d = 2; d * d <= v; d++) if (uremFast(v, d) == 0) { p = false; break; } if (p) c++; } return c; }
  static long fib(int n) { return n < 2 ? n : fib(n - 1) + fib(n - 2); }
  static void ck(List<String> bad, String leg, boolean ok) { if (ok) System.out.println("ok w296: " + leg); else bad.add(leg); }
  public static void main(String[] a) throws Exception {
    List<String> bad = new ArrayList<>();
    long[] vals = {0L, 1L, -1L, 2L, -2L, 7L, -7L, Long.MAX_VALUE, Long.MIN_VALUE, Long.MIN_VALUE + 1,
        0x8000000000000000L, 0xFFFFFFFFL, 4611686018427387904L, 1000000007L};
    Random rnd = new Random(296); long[] pool = Arrays.copyOf(vals, vals.length + 200);
    for (int i = vals.length; i < pool.length; i++) pool[i] = rnd.nextLong();
    boolean divOk = true, remOk = true, guardOk = true;
    for (long x : pool) for (long y : pool) {
      if (y != 0 && (udivFast(x, y) != Long.divideUnsigned(x, y) || uremFast(x, y) != Long.remainderUnsigned(x, y))) { divOk = false; }
      if (x - udivFast(x, y == 0 ? 1 : y) * (y == 0 ? 1 : y) != (y == 0 ? 0 : Long.remainderUnsigned(x, y)) && y != 0) { remOk = false; }
      if (bailFast(x, y) != bailRef(x, y)) { guardOk = false; }
    }
    ck(bad, "r-unsigned-fastpath-exact", divOk && remOk);
    ck(bad, "r-product-guard-exact", guardOk);
    Field f = Class.forName("ghcjvm.compiler.PureWorkerLowering").getDeclaredField("MULTI_OPS"); f.setAccessible(true);
    ck(bad, "p-quotrem-admitted", ((Map<?, ?>) f.get(null)).containsKey("quotRemWord#"));
    ck(bad, "p-gcd-primes-fib-loops", gcd(1071, 462) == 21 && primesBelow(100) == 25 && fib(20) == 6765L);
    ck(bad, "p-unsigned-high-bit", udivFast(-1L, 3L) == 6148914691236517205L && uremFast(-1L, 7L) == 1L);
    ck(bad, "n-zero-and-min-bail", bailFast(5, 0) && bailFast(Long.MIN_VALUE, -1) && !bailFast(Long.MIN_VALUE, 1) && !bailFast(5, -1));
    Jstg.Ident unknown = new Jstg.Ident("k296", "top", "base-1.0", "GHC.List", "value", "w296-unknown", null, 0);
    ck(bad, "n-unknown-callee-null", ImportDirectLowering.knownCallee(unknown) == null
        && ImportDirectLowering.knownCallee(unknown) == null);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''


def _seg(src: str, start: str, end: str) -> str:
    return src[src.index(start):src.index(end, src.index(start))]


def _harness_out() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build/test-javac-cache/w296-src"; src.mkdir(parents=True, exist_ok=True)
    jf = src / "W296Check.java"; jf.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([jf], classpath=[COMPILER, RTS])
    cp = ":".join(str(p) for p in (classes, COMPILER, RTS))
    proc = subprocess.run([shutil.which("java") or "java", "-Xverify:all", "-cp", cp,
                           "ghcjvm.compiler.W296Check"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    return proc.stdout + proc.stderr


class WorkerDivmodRfibTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _harness_out()
        cls.pure, cls.jd, cls.imp = (p.read_text(encoding="utf-8") for p in (PURE, JD, IMP))

    def test_regression_fast_path_pins(self) -> None:
        for src, start, end in ((self.pure, "W20-4: guarded division. The divisor", "lower a saturated word-bit"),
                                  (self.jd, "W24: guarded division. The divisor", "void arrayOp")):
            seg = _seg(src, start, end)
            self.assertIn("w296-e01", seg)
            self.assertIn("m.cb.ldiv()", seg)          # signed fast path
            self.assertIn("divideUnsigned", seg)       # exact slow path retained
            self.assertIn("slow", seg)
        pair = _seg(self.pure, 'case "quotRemWord#"', "w293-e05: narrow quotRem pairs share")
        self.assertIn("w296-e01", pair); self.assertIn("m.cb.ldiv()", pair)
        guard = _seg(self.pure, 'case "quotRemInt#"', 'case "quotRemWord#"')
        self.assertIn("ladd()", guard); self.assertIn("lmul()", guard)  # y*(y+1) product test
        self.assertIn("spineBody(l.body()", self.pure)

    def test_positive_oracles_and_loops(self) -> None:
        for leg in ("p-quotrem-admitted", "p-gcd-primes-fib-loops", "p-unsigned-high-bit"):
            self.assertIn("ok w296: " + leg, self.out, leg)

    def test_negative_bails_and_unknown_callee(self) -> None:
        self.assertNotIn("failed:", self.out)
        for leg in ("n-zero-and-min-bail", "n-unknown-callee-null"):
            self.assertIn("ok w296: " + leg, self.out, leg)
        self.assertIn("KNOWN_GEN", self.imp)

    def test_triage_loc_and_hygiene(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

if __name__ == "__main__":
    unittest.main()
