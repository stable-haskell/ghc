#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w287-e03): worker sibling-arm slot reuse + charged
multi-return continuation elision.

Regression: JvmDirectWorkerLowering.Emitter.tmp allocated monotonically, so
mutually exclusive word/ref/fused-cmp arms and sequential multi-case lane
temps in a $jvmDirect loop each consumed fresh slots (maxLocals grew by the
SUM of arm temps; frames bloated past C2/Graal inline budgets), and
ImmediateContAndTailLowering charged a 2+-result continuation the same flat
8/12-node budget as a 1-result one while refusing every multi-ref pair, so
multi-return loops paid a frame push plus bReturn bounce per iteration.
Fix: Note [Worker Sibling-Arm Slot Rewind] checkpoints after the scrutinee/
binder local live across arms and rewinds between arms and after multi-case
lane bodies (env/laneEnv restored first; reused slot numbers ride fresh
Local objects); continuation budgets charge one node per extra non-void
result, unknown-return admits a pure two-ref pair (or one-ref mixed multi)
under the charged budget, and redundant frame-push elision refuses pure
two-ref pairs (frame stays, epilogue pop+inline still elides the bounce).
Positive (+): charged boundaries at exact node counts, void results free,
pair/mixed admission, frame elision for scalar/mixed multi-return.
Negative (-): over-budget multi-return, three refs, null reps, non-tail,
multi-alternative, and two-ref frame elision all fail closed.
Regression: w283 single-result pins (scalar immediate, single-ref unknown)
and zero-cost tick accounting unchanged."""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMPILER = ROOT / ".build" / "jvm" / "compiler"; RTS = ROOT / ".build" / "jvm" / "rts"
JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W287TailContCheck {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static final AltType PRIMI = new AltType("prim", 0, null, Rep.INT);
  static final Rep L = Rep.LIFTED, I = Rep.INT;
  // astNodes = 1(case) + 1(lit scrut) + 1(alt) + (1 + nArgs)(rhs App) = 4 + n.
  static CaseE tiny(int nArgs) {
    List<Arg> as = new ArrayList<>();
    for (int i = 0; i < nArgs; i++) { as.add(new VarArg(id("a" + i))); }
    Expr rhs = new App(id("g"), as);
    return new CaseE(new LitE(new Lit("number", "int", "0", null, null, null, null, null)),
        b("s", I), PRIMI, List.of(new Alt("default", null, null, List.of(), rhs)));
  }
  static CaseE tinyTick(int nArgs) {
    CaseE c = tiny(nArgs);
    Alt a = c.alts().get(0);
    return new CaseE(c.scrut(), c.binder(), c.altType(),
        List.of(new Alt(a.c(), a.con(), a.lit(), a.binders(), new TickE("scc", a.rhs()))));
  }
  static boolean imm(CaseE c, List<Rep> r) {
    try { return ImmediateContAndTailLowering.immediateReturnEligible(c, true, r); } catch (Throwable t) { return false; } }
  static boolean unk(CaseE c, List<Rep> r) {
    try { return ImmediateContAndTailLowering.unknownReturnInlineEligible(c, true, r); } catch (Throwable t) { return false; } }
  static boolean noPush(CaseE c, List<Rep> r) {
    try { return ImmediateContAndTailLowering.redundantFramePushEligible(c, true, r, true, Set.of("g")); } catch (Throwable t) { return false; } }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w287: " + leg); } else { bad.add(leg); } }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    check(bad, "nodes-exact", ImmediateContAndTailLowering.astNodes(tiny(8), 100) == 12
        && ImmediateContAndTailLowering.astNodes(tiny(0), 100) == 4
        && ImmediateContAndTailLowering.astNodes(tinyTick(8), 100) == 12);
    // Positive: charged multi-return boundaries (unknown budget 12-charge).
    check(bad, "p-unk-1res-12", unk(tiny(8), List.of(I)));
    check(bad, "p-unk-2scalar-11", unk(tiny(7), List.of(I, I)));
    check(bad, "p-unk-2ref-pair-10", unk(tiny(6), List.of(L, L)));
    check(bad, "p-unk-mixed-1ref-11", unk(tiny(7), List.of(I, L)));
    check(bad, "p-unk-mixed3-1ref-10", unk(tiny(6), List.of(L, I, I)));
    check(bad, "p-imm-2scalar-7", imm(tiny(3), List.of(I, I)));
    check(bad, "p-imm-void-plus-scalar-8", imm(tiny(4), List.of(Rep.VOID, I)));
    check(bad, "p-noframe-2scalar", noPush(tiny(0), List.of(I, I)));
    check(bad, "p-noframe-mixed", noPush(tiny(0), List.of(I, L)));
    // Negative: one node over each charged boundary, refused shapes.
    check(bad, "r-unk-2scalar-12-over", !unk(tiny(8), List.of(I, I)));
    check(bad, "r-unk-2ref-11-over", !unk(tiny(8), List.of(L, L)));
    check(bad, "r-unk-3ref", !unk(tiny(6), List.of(L, L, L)));
    check(bad, "r-imm-2scalar-8-over", !imm(tiny(4), List.of(I, I)));
    check(bad, "r-imm-ref-result", !imm(tiny(0), List.of(L, L)));
    check(bad, "r-noframe-2ref-pair", !noPush(tiny(0), List.of(L, L)));
    CaseE twoAlt = new CaseE(tiny(0).scrut(), b("s", I), PRIMI, List.of(
        new Alt("default", null, null, List.of(), new App(id("g"), List.of())),
        new Alt("default", null, null, List.of(), new App(id("g"), List.of()))));
    check(bad, "r-multi-alt", !unk(twoAlt, List.of(L, L)) && !imm(twoAlt, List.of(I)));
    check(bad, "r-nulls", !unk(tiny(0), Arrays.asList((Rep) null, L)) && !imm(tiny(0), null)
        && !noPush(tiny(0), Arrays.asList(L, null)));
    boolean nonTail = false;
    try { nonTail = !ImmediateContAndTailLowering.unknownReturnInlineEligible(tiny(0), false, List.of(L, L)); } catch (Throwable t) { }
    check(bad, "r-non-tail", nonTail);
    // Regression: w283 single-result pins unchanged.
    check(bad, "regression-single-pins", imm(tiny(0), List.of(I)) && !imm(tiny(0), List.of(L))
        && unk(tiny(0), List.of(L)) && noPush(tiny(0), List.of(L)));
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''
def _run() -> str:
    if not (COMPILER / "ghcjvm/compiler/JvmDirectWorkerLowering.class").is_file():
        p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    src = ROOT / ".build" / "test-javac-cache" / "w287e03-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W287TailContCheck.java"; f.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([f], classpath=[COMPILER, RTS])
    p = subprocess.run([shutil.which("java") or "java", "-cp", ":".join(str(q) for q in (classes, COMPILER, RTS)), "ghcjvm.compiler.W287TailContCheck"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    assert p.returncode == 0, p.stdout + p.stderr
    return p.stdout
class JvmDirectTailContTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_positive(self) -> None:
        for leg in ("nodes-exact", "p-unk-1res-12", "p-unk-2scalar-11", "p-unk-2ref-pair-10", "p-unk-mixed-1ref-11", "p-unk-mixed3-1ref-10", "p-imm-2scalar-7", "p-imm-void-plus-scalar-8", "p-noframe-2scalar", "p-noframe-mixed"):
            self.assertIn("ok w287: " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("r-unk-2scalar-12-over", "r-unk-2ref-11-over", "r-unk-3ref", "r-imm-2scalar-8-over", "r-imm-ref-result", "r-noframe-2ref-pair", "r-multi-alt", "r-nulls", "r-non-tail"):
            self.assertIn("ok w287: " + leg, self.out, leg)
    def test_regression_and_loc(self) -> None:
        self.assertIn("ok w287: regression-single-pins", self.out)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        base = ROOT / "jvm/compiler/src/ghcjvm/compiler"
        jd = (base / "JvmDirectWorkerLowering.java").read_text()
        self.assertIn("Note [Worker Sibling-Arm Slot Rewind]", jd)
        self.assertGreaterEqual(jd.count("rewindArm("), 8)
        ic = (base / "ImmediateContAndTailLowering.java").read_text()
        self.assertIn("continuationBudget", ic)
        self.assertIn("Note [Multi-Result Continuation Charge]", ic)
if __name__ == "__main__":
    unittest.main()
