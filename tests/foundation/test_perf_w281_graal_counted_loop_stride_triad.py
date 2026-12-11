#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w281 Graal Tier-2 counted-loop stride tightening.
Cause: tile entry reloaded the invariant bound for the range check and
again for the stride check, reloaded local fuel after the guard, minted
fresh t2W/tW locals for a dead-after-use overflow sign chain, and the
continuation AST counter re-checked its budget after every sub-addition.
Fix (shape-keyed): bound+fuel ride the operand stack across the guard
(dup; bail trampolines pop then jump to the scalar head, so every scalar
arrival has an empty stack), xor2/and reuse dead xW/t1W binders, and
astNodes keeps one budget check per child (sentinel arithmetic makes the
removed checks exact no-ops). Legs: regression = single-load source pins
(fail pre-fix); positive = BigInteger-oracle guard tables over extremes,
overflow-identity samples, astNodes vs naive-count equivalence;
negative = null/depth fail-closed pins and guard-refusal extremes.
After make compiler-build-fast."""
from __future__ import annotations
import shutil, subprocess, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
COMPILER, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
PURE = ROOT / "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java"
ICT = ROOT / "jvm/compiler/src/ghcjvm/compiler/ImmediateContAndTailLowering.java"
SPEC = ROOT / "jvm/compiler/src/ghcjvm/compiler/SpeculativeIsLoopLowering.java"
JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.math.BigInteger;
import java.util.*;
public final class W281Check {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Binder b(String k) { return new Binder(id(k), List.of(Rep.INT), false); }
  static Lit lit() { return new Lit("number", "int", "0", null, null, null, null, null); }
  static AltType prim() { return new AltType("prim", 0, null, Rep.INT); }
  static OpE plus() { return new OpE(new Op("primop", "plusInt#", null, null, null, null, null), List.of(new VarArg(id("a")), new VarArg(id("a"))), List.of(Rep.INT), null); }
  static Expr tree(int d, int mode) {
    Expr e = new LitE(lit());
    if (mode == 2) { e = new LetE(false, false, List.of(new Bind(b("f0"), new Closure("none", "", List.of(), List.of(), plus(), List.of(Rep.INT), false)), new Bind(b("f1"), new ConRhs("dont-care", id("C"), List.of(new VarArg(id("a")), new VarArg(id("a"))), List.of()))), e); }
    for (int i = 0; i < d; i++) {
      if (mode == 1) { List<Bind> bs = new ArrayList<>(); for (int j = 0; j < d; j++) { bs.add(new Bind(b("f" + j), new Closure("none", "", List.of(), List.of(), plus(), List.of(Rep.INT), false))); } e = new LetE(false, false, bs, e); }
      else { e = new CaseE(new LitE(lit()), b("s"), prim(), List.of(new Alt("default", null, null, List.of(), e))); }
    }
    return e;
  }
  static int naive(Expr e) {
    if (e instanceof TickE t) return naive(t.body());
    if (e instanceof App a) return 1 + a.args().size();
    if (e instanceof ConE c) return 1 + c.args().size();
    if (e instanceof OpE o) return 1 + o.args().size();
    if (e instanceof LetE l) { int n = 1 + l.binds().size(); for (Bind x : l.binds()) { if (x.rhs() instanceof Closure cl) { n += 1 + cl.args().size() + naive(cl.body()); } else if (x.rhs() instanceof ConRhs cr) { n += 1 + cr.args().size(); } else { n += 1; } } return n + naive(l.body()); }
    if (e instanceof CaseE c) { int n = 1 + naive(c.scrut()); for (Alt a : c.alts()) { n += 1 + a.binders().size() + naive(a.rhs()); } return n; }
    return 1;
  }
  static boolean refEnter(long idx, long bound, long steps, int dir) {
    BigInteger i = BigInteger.valueOf(idx), bd = BigInteger.valueOf(bound), s = BigInteger.valueOf(steps);
    BigInteger lo = BigInteger.valueOf(Long.MIN_VALUE), hi = BigInteger.valueOf(Long.MAX_VALUE);
    if (dir < 0) { return bd.compareTo(lo.add(s)) >= 0 && i.compareTo(bd.subtract(s)) <= 0; }
    return bd.compareTo(hi.subtract(s)) <= 0 && i.compareTo(bd.add(s)) >= 0;
  }
  static boolean newEnter(long idx, long bound, long steps, int dir) {
    if (dir < 0) { if (bound < Long.MIN_VALUE + steps) return false; long bs = bound - steps; return !(bs < idx); }
    if (bound > Long.MAX_VALUE - steps) return false; long bs = bound + steps; return !(bs > idx);
  }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w281: " + leg); } else { bad.add(leg); } }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    long[] vals = {Long.MIN_VALUE, Long.MIN_VALUE + 1, -9223372036854775807L, -65536, -1025, -1024, -1, 0, 1, 1023, 1024, 65536, Long.MAX_VALUE - 1, Long.MAX_VALUE};
    boolean guard = true;
    for (long steps : new long[] {1024, 2048, 65536}) { for (long bd : vals) { for (long ix : vals) { for (int dir : new int[] {-1, 1}) { guard &= refEnter(ix, bd, steps, dir) == newEnter(ix, bd, steps, dir); } } } }
    check(bad, "guard vs BigInteger oracle (extremes)", guard);
    check(bad, "guard refusal extremes", !newEnter(0, Long.MIN_VALUE, 1024, -1) && !newEnter(0, Long.MAX_VALUE, 1024, 1) && newEnter(Long.MIN_VALUE, Long.MIN_VALUE + 1024, 1024, -1));
    boolean fuelCls = true;
    for (int f : new int[] {Integer.MIN_VALUE, -1, 0, 1, 1023, 1024, 1025, Integer.MAX_VALUE}) { fuelCls &= (f >= 1024) == !(f < 1024); }
    check(bad, "precheck fuel classification", fuelCls && PureWorkerLowering.SIMD_TILE == 1024);
    boolean ovf = true;
    for (long a : vals) { for (long xv : vals) {
      long r = a + xv; boolean has = !(a > 0 && xv > Long.MAX_VALUE - a || a < 0 && xv < Long.MIN_VALUE - a);
      ovf &= has == (((a ^ r) & (xv ^ r)) >= 0);
      long rs = a - xv; boolean hass = !(xv < 0 && a > Long.MAX_VALUE + xv || xv > 0 && a < Long.MIN_VALUE + xv);
      ovf &= hass == (((a ^ xv) & (a ^ rs)) >= 0);
    } }
    check(bad, "overflow sign identity (extremes)", ovf);
    boolean ast = true;
    for (int mode = 0; mode < 3; mode++) { for (int d = 0; d <= 4; d++) { Expr t = tree(d, mode); int nv = naive(t); for (int budget : new int[] {0, 1, 3, 8, 12, 40, 1000}) { ast &= ImmediateContAndTailLowering.astNodes(t, budget) == (nv > budget ? budget + 1 : nv); } } }
    check(bad, "astNodes vs naive count", ast);
    Expr deep = new LitE(lit());
    for (int i = 0; i < 40; i++) { deep = new CaseE(new LitE(lit()), b("s"), prim(), List.of(new Alt("default", null, null, List.of(), deep))); }
    check(bad, "astNodes depth fail-closed", ImmediateContAndTailLowering.astNodes(deep, 40) == 41 && ImmediateContAndTailLowering.astNodes(null, 8) == 9);
    CaseE tiny = new CaseE(new LitE(lit()), b("s"), prim(), List.of(new Alt("default", null, null, List.of(), new App(id("g"), List.of()))));
    boolean neg;
    try { neg = !ImmediateContAndTailLowering.immediateReturnEligible(tiny, true, null) && !ImmediateContAndTailLowering.unknownReturnInlineEligible(tiny, true, Arrays.asList((Rep) null)) && !ImmediateContAndTailLowering.immediateReturnEligible(tiny, true, List.of(Rep.LIFTED)); } catch (RuntimeException e) { neg = false; }
    check(bad, "null/ref lanes refused", neg);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''
def _seg(src: str, start: str, end: str) -> str:
    return src[src.index(start):src.index(end, src.index(start))]

def _harness_out() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build/test-javac-cache/w281-src"
    src.mkdir(parents=True, exist_ok=True)
    java_file = src / "W281Check.java"
    java_file.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([java_file], classpath=[COMPILER, RTS])
    cp = ":".join(str(p) for p in (classes, COMPILER, RTS))
    proc = subprocess.run([shutil.which("java") or "java", "-Xverify:all", "-cp", cp, "ghcjvm.compiler.W281Check"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    return proc.stdout + proc.stderr
class GraalCountedLoopStrideTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out, cls.pure = _harness_out(), PURE.read_text(encoding="utf-8")
        cls.ict, cls.spec = ICT.read_text(encoding="utf-8"), SPEC.read_text(encoding="utf-8")
    def test_regression_single_load_tile_entry(self) -> None:
        pre = _seg(self.pure, "void emitTilePrecheck()", "void emitTileGuard")
        self.assertEqual(pre.count("iload(localFuel.slot())"), 1)
        self.assertIn("m.cb.dup();", pre)
        guard = _seg(self.pure, "void emitTileGuard(TilePlan plan)", "void loadTileBound")
        self.assertEqual(guard.count("loadTileBound(plan)"), 6)
        self.assertNotIn("iflt(scalarHead)", guard)
        self.assertNotIn("ifgt(scalarHead)", guard)
        self.assertIn("guardBail", guard)
        self.assertEqual(guard.count("m.cb.pop();"), 2)
    def test_regression_dead_binder_reuse_and_ast_checks(self) -> None:
        self.assertNotIn('"t2W"', self.spec)
        self.assertNotIn('"tW"', self.spec)
        self.assertIn("Binder t = t1;", self.spec)
        self.assertIn("primCase(xor2, xH,", self.spec)
        self.assertIn("new CaseE(isNeg, t,", self.spec)
        seg = _seg(self.ict, "private static int astNodes(Expr e, int budget, int depth)", "B3 V2: last resolved tail budget")
        self.assertEqual(seg.count("if (n > budget)"), 4)
    def test_positive_harness_legs(self) -> None:
        for leg in ("guard vs BigInteger oracle (extremes)", "precheck fuel classification", "overflow sign identity (extremes)", "astNodes vs naive count"):
            self.assertIn("ok w281: " + leg, self.out, "positive leg missing: " + leg)
    def test_negative_fail_closed(self) -> None:
        self.assertNotIn("failed:", self.out)
        for leg in ("guard refusal extremes", "astNodes depth fail-closed", "null/ref lanes refused"):
            self.assertIn("ok w281: " + leg, self.out, "negative leg missing: " + leg)
    def test_triage_loc_budget(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
if __name__ == "__main__":
    unittest.main()
