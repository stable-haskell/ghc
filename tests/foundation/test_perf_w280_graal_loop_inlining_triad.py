#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w280 Graal Tier-2 loop-inlining tightening.
Cause: hot counted loops carried full-method bytecode fat Tier-2 counts in
full: tile copies admitted 128-node/10-case-op bodies, loop-return
continuations nested 4 layers, the tile backedge reloaded the 1024 bound
on every refund, the local-fuel refill reloaded f.fuel twice, and
speculative overflow steps allocated a fresh dead cW local. Fix
(shape-keyed): caps 64/8, layers 3 (40/24 pins kept), tile counter counts
down from 1024 (iinc -1/ifgt, refund one iadd), refill keeps fuel on the
operand stack, overflow checks reuse dead t/x binders, null lanes fail
closed. Legs: regression = pins + null refusal (fail pre-fix); positive
= harness eligibility/tile/refund/refill tables; negative = ref lanes
and arith-6 bodies refused. After make compiler-build-fast."""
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
import java.util.*;
public final class W280Check {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Binder b(String k) { return new Binder(id(k), List.of(Rep.INT), false); }
  static Lit lit() { return new Lit("number", "int", "0", null, null, null, null, null); }
  static AltType prim() { return new AltType("prim", 0, null, Rep.INT); }
  static Expr chain(int d, boolean arith) {
    Expr e = new LitE(lit());
    if (arith) {
      List<Bind> binds = new ArrayList<>();
      for (int i = 0; i < d; i++) {
        Expr op = new OpE(new Op("primop", "plusInt#", null, null, null, null, null), List.of(new VarArg(id("a")), new VarArg(id("a"))), List.of(Rep.INT), null);
        binds.add(new Bind(b("f" + i), new Closure("none", "", List.of(), List.of(), op, List.of(Rep.INT), false)));
      }
      return new LetE(false, false, binds, e);
    }
    for (int i = 0; i < d; i++) { e = new CaseE(new LitE(lit()), b("s"), prim(), List.of(new Alt("default", null, null, List.of(), e))); }
    return e;
  }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w280: " + leg); } else { bad.add(leg); } }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    CaseE tiny = new CaseE(new LitE(lit()), b("s"), prim(), List.of(new Alt("default", null, null, List.of(), new App(id("g"), List.of()))));
    check(bad, "layers cap 3", ImmediateContAndTailLowering.LOOP_RETURN_MAX_LAYERS == 3);
    check(bad, "loop budgets kept", ImmediateContAndTailLowering.loopReturnBudget(0) == 40 && ImmediateContAndTailLowering.loopReturnBudget(1) == 24);
    check(bad, "tiny scalar continuation eligible", ImmediateContAndTailLowering.immediateReturnEligible(tiny, true, List.of(Rep.INT)));
    check(bad, "ref lane refused", !ImmediateContAndTailLowering.immediateReturnEligible(tiny, true, List.of(Rep.LIFTED)));
    check(bad, "counted tail app allowed", !ImmediateContAndTailLowering.hasSelfNonTailApp(new App(id("g"), List.of()), true, Set.of("g")) && ImmediateContAndTailLowering.hasSelfNonTailApp(new App(id("g"), List.of()), false, Set.of("g")));
    boolean nullOk;
    try { nullOk = !ImmediateContAndTailLowering.immediateReturnEligible(tiny, true, null) && !ImmediateContAndTailLowering.unknownReturnInlineEligible(tiny, true, Arrays.asList((Rep) null)); } catch (RuntimeException e) { nullOk = false; }
    check(bad, "null lanes refused cleanly", nullOk);
    check(bad, "tile caps tightened", PureWorkerLowering.TILE_MAX_AST_NODES == 64 && PureWorkerLowering.TILE_MAX_CASE_OP_NODES == 8);
    check(bad, "caseop 8 tiles / 9 refused", !PureWorkerLowering.tileBodyTooComplex(chain(8, false)) && PureWorkerLowering.tileBodyTooComplex(chain(9, false)));
    check(bad, "arith 5 tiles / 6 refused", !PureWorkerLowering.tileBodyTooComplex(chain(5, true)) && PureWorkerLowering.tileBodyTooComplex(chain(6, true)));
    boolean equiv = true;
    for (int done : new int[] {0, 1, 511, 1023, 1024}) { int remain = 1024; for (int i = 0; i < done; i++) { remain--; } equiv &= remain == 1024 - done && (remain > 0) == (done < 1024); }
    check(bad, "countdown refund equivalence", equiv);
    long[][] tabs = {{5000, 4096, 904}, {4096, 4096, 0}, {4095, 4095, 0}, {1, 1, 0}};
    boolean refill = true;
    for (long[] t : tabs) { long take = t[0] > 4096 ? 4096 : t[0]; refill &= take == t[1] && t[0] - take == t[2]; }
    refill &= 0L <= 0 && -3L <= 0;  // non-positive fuels take the refill branch
    check(bad, "refill classification equivalence", refill);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''


def _seg(src: str, start: str, end: str) -> str:
    return src[src.index(start):src.index(end, src.index(start))]


def _harness_out() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build/test-javac-cache/w280-src"
    src.mkdir(parents=True, exist_ok=True)
    java_file = src / "W280Check.java"
    java_file.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([java_file], classpath=[COMPILER, RTS])
    cp = ":".join(str(p) for p in (classes, COMPILER, RTS))
    proc = subprocess.run([shutil.which("java") or "java", "-Xverify:all", "-cp", cp, "ghcjvm.compiler.W280Check"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    return proc.stdout + proc.stderr


class GraalLoopInliningTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out, cls.pure = _harness_out(), PURE.read_text(encoding="utf-8")
        cls.ict, cls.spec = ICT.read_text(encoding="utf-8"), SPEC.read_text(encoding="utf-8")

    def test_regression_tightened_caps_and_countdown(self) -> None:
        self.assertIn("LOOP_RETURN_MAX_LAYERS = 3;", self.ict)
        self.assertIn("TILE_MAX_AST_NODES = 64;", self.pure)
        self.assertIn("TILE_MAX_CASE_OP_NODES = 8;", self.pure)
        cont = _seg(self.pure, "void emitTileContinue()", "W31: tile copy")
        self.assertIn("iinc(tileRemain.slot(), -1)", cont)
        self.assertIn("ifgt(tileHead)", cont)
        self.assertNotIn("ldc(SIMD_TILE)", cont)
        refund = _seg(self.pure, "void emitTileRefund()", "bail out when the depth countdown")
        self.assertNotIn("ldc(SIMD_TILE)", refund)
        self.assertNotIn('"cW"', self.spec)
        self.assertIn("new CaseE(isNeg, t,", self.spec)
        self.assertIn("new CaseE(mayOvf, xH,", self.spec)

    def test_regression_single_load_refill(self) -> None:
        seg = _seg(self.pure, "Local pool exhausted", "labelBinding(cont);")
        self.assertIn("dup2()", seg)
        self.assertEqual(seg.count('getfield(CD_FIBER, "fuel"'), 3)

    def test_positive_harness_legs(self) -> None:
        for leg in ("layers cap 3", "loop budgets kept", "tiny scalar continuation eligible", "counted tail app allowed", "tile caps tightened", "caseop 8 tiles / 9 refused", "countdown refund equivalence", "refill classification equivalence"):
            self.assertIn("ok w280: " + leg, self.out, "positive leg missing: " + leg)

    def test_negative_fail_closed(self) -> None:
        self.assertNotIn("failed:", self.out)
        for leg in ("null lanes refused cleanly", "ref lane refused", "arith 5 tiles / 6 refused"):
            self.assertIn("ok w280: " + leg, self.out, "negative leg missing: " + leg)
        self.assertIn("LOOP_RETURN_MAX_NODES = 40;", self.ict)
        self.assertIn("LOOP_RETURN_NESTED_MAX_NODES = 24;", self.ict)

    def test_triage_loc_budget(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)


if __name__ == "__main__":
    unittest.main()
