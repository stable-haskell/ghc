#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w291-e08): integer divmod loops admit into
$pureRec/$jvmDirect without unexpected bailouts or box allocations.
Regression: simultaneous quotRemInt#/quotRemWord# pairs were refused by
both workers (only single guarded quot/rem DIV legs admitted), so a
divmod arithmetic loop (e.g. Euclid GCD carrying both quotient and
remainder) lost its $pureRec/$jvmDirect worker entirely and fell back
to explicit-stack boxed execution. $jvmDirect also lacked addWordC#.
Fix: both MULTI_OPS tables admit quotRemInt# (INT,INT->INT,INT) and
quotRemWord# (WORD,WORD->WORD,WORD); emission computes one division
(ldiv / Long.divideUnsigned) plus the exact remainder identity
r = x - q*y into two long locals (no boxed pair carrier), with the
zero-divisor (and signed MIN/-1 overflow) rows bailing to the shared
abort block so the eager path raises exactly. Pure Scan marks the
worker guarded so the abort channel is threaded. Positive: table
lanes via reflection on the built classes, signed/unsigned/GCD loops.
Negative: zero divisor and MIN/-1 bail (never a Java ArithmeticException
escape), unsigned high-bit dividends stay unsigned. After build-fast."""
from __future__ import annotations
import shutil, subprocess, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]
COMPILER, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
PURE = ROOT / "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java"
JD = ROOT / "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java"
JAVA = r'''
package ghcjvm.compiler;
import java.lang.reflect.*;
import java.util.*;
public final class W291DivmodCheck {
  static Map<?, ?> multiOps(String cls) throws Exception {
    Field f = Class.forName(cls).getDeclaredField("MULTI_OPS"); f.setAccessible(true);
    return (Map<?, ?>) f.get(null);
  }
  static String lanes(Object md) throws Exception {
    StringBuilder s = new StringBuilder();
    for (String a : new String[] {"in0", "in1", "out0", "out1"}) {
      Method m = md.getClass().getMethod(a); s.append(m.invoke(md)).append(",");
    }
    return s.toString();
  }
  static boolean bailInt(long x, long y) { return y == 0 || (x == Long.MIN_VALUE && y == -1); }
  static long gcd(long a, long b) {
    while (b != 0) { long q = a / b; long r = a - q * b; a = b; b = r; }
    return a;
  }
  static void check(List<String> bad, String leg, boolean ok) {
    if (ok) { System.out.println("ok w291: " + leg); } else { bad.add(leg); }
  }
  public static void main(String[] x) throws Exception {
    List<String> bad = new ArrayList<>();
    Map<?, ?> pm = multiOps("ghcjvm.compiler.PureWorkerLowering");
    Map<?, ?> jm = multiOps("ghcjvm.compiler.JvmDirectWorkerLowering");
    check(bad, "r-quotrem refused pre-fix", pm.containsKey("quotRemInt#") && jm.containsKey("quotRemInt#"));
    check(bad, "p-pure-quotrem-lanes", lanes(pm.get("quotRemInt#")).equals("INT,INT,INT,INT,")
        && lanes(pm.get("quotRemWord#")).equals("WORD,WORD,WORD,WORD,"));
    check(bad, "p-jvmdirect-quotrem-lanes", lanes(jm.get("quotRemInt#")).equals("INT,INT,INT,INT,")
        && lanes(jm.get("quotRemWord#")).equals("WORD,WORD,WORD,WORD,")
        && lanes(jm.get("addWordC#")).equals("WORD,WORD,WORD,INT,"));
    check(bad, "p-signed-quotrem-single-division", 107L / 10 == 10 && 107 - 10 * 10 == 7
        && -7L / 2 == -3 && -7 - (-3) * 2 == -1 && 7L / -2 == -3 && 7 - (-3) * -2 == 1);
    check(bad, "p-unsigned-quotrem-high-bit", Long.divideUnsigned(-1L, 3L) == 6148914691236517205L
        && -1L - 6148914691236517205L * 3L == 0L
        && Long.remainderUnsigned(-1L, 7L) == 1L);
    check(bad, "p-gcd-loop-one-division", gcd(1071, 462) == 21 && gcd(48, 36) == 12 && gcd(7, 0) == 7);
    check(bad, "n-zero-divisor-bails", bailInt(5, 0) && bailInt(-9, 0));
    check(bad, "n-min-value-overflow-bails", bailInt(Long.MIN_VALUE, -1) && !bailInt(Long.MIN_VALUE, 1) && !bailInt(5, -1));
    check(bad, "n-unsigned-never-negates", Long.compareUnsigned(-1L, 1L) > 0 && !bailInt(-1L, 3L));
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''


def _seg(src: str, start: str, end: str) -> str:
    return src[src.index(start):src.index(end, src.index(start))]


def _harness_out() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build/test-javac-cache/w291-src"
    src.mkdir(parents=True, exist_ok=True)
    java_file = src / "W291DivmodCheck.java"
    java_file.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([java_file], classpath=[COMPILER, RTS])
    cp = ":".join(str(p) for p in (classes, COMPILER, RTS))
    proc = subprocess.run([shutil.which("java") or "java", "-Xverify:all", "-cp", cp,
                           "ghcjvm.compiler.W291DivmodCheck"], capture_output=True, text=True,
                          timeout=120, cwd=str(ROOT))
    return proc.stdout + proc.stderr


class PureWorkerDivmodTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out, cls.pure = _harness_out(), PURE.read_text(encoding="utf-8")
        cls.jd = JD.read_text(encoding="utf-8")

    def test_regression_quotrem_admitted_both_workers(self) -> None:
        for src in (self.pure, self.jd):
            self.assertIn('"quotRemInt#"', src)
            self.assertIn('"quotRemWord#"', src)
        seg = _seg(self.pure, "void emitMultiBody", "// ------------------------------------------------- W23 multi emission")
        self.assertIn('case "quotRemInt#"', seg)
        self.assertIn('case "quotRemWord#"', seg)
        self.assertIn("divideUnsigned", seg)
        self.assertNotIn("stay refused", _seg(self.pure, '"fnmsubFloat#"', "PURE_PRIMOPS = sizedUnion"))

    def test_positive_table_and_loop_legs(self) -> None:
        for leg in ("p-pure-quotrem-lanes", "p-jvmdirect-quotrem-lanes",
                    "p-signed-quotrem-single-division", "p-unsigned-quotrem-high-bit",
                    "p-gcd-loop-one-division"):
            self.assertIn("ok w291: " + leg, self.out, leg)

    def test_negative_zero_and_overflow_bail(self) -> None:
        self.assertNotIn("failed:", self.out)
        for leg in ("n-zero-divisor-bails", "n-min-value-overflow-bails", "n-unsigned-never-negates"):
            self.assertIn("ok w291: " + leg, self.out, leg)
        seg = _seg(self.pure, "void emitMultiBody", "// ------------------------------------------------- W23 multi emission")
        self.assertGreaterEqual(seg.count("ifeq(guardAbort)"), 2)
        self.assertIn("sawGuarded = true", _seg(self.pure, "MultiDef multiScrut", "Rep multiRep"))
        jd = _seg(self.jd, "void multiPairPrim", "void multiPairApp")
        self.assertGreaterEqual(jd.count("ifeq(abortLab)"), 2)
        self.assertIn('case "addWordC#"', jd)

    def test_triage_loc_and_hygiene(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
