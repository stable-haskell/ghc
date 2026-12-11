#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w285-s2b: multi-stride scalar loops (Phase-2 JstgOpt).

Regression: the counted join-unroll proved only stride-1 steps
(`indexAdvancesByOne`) and TailLoopPass refused a strided primop arm
whose OpE carries no result reps, so strided unboxed loops kept their
boxed/stepped back-edge. Fix: CountedArrayLoopPass admits a constant
stride S in [1,8] (`indexStride`), requires (last-first) % S == 0 and,
for S > 1, a scalar INT/WORD accumulator; copies substitute the literal
index first + k*S and thread the accumulator as a plain scalar arg.
TailLoopPass floats a null-reps `+#`/`plusWord#` arm stepping the alt's
own scalar field (or a peeled let binder) by a literal in [2,16] under
a same-lane prim outer (`isStridedStepArm`).
(+): stride-1 unroll (indices 0,1,2), stride-3 unroll (0,3,6), INT and
WORD strided tail floats. (-): stride 0 / negative, non-divisible span,
boxed accumulator, non-field operand all stay byte-identical (same Doc).
Source pins keep guards; no workload/module/literal recognition."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CA = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/CountedArrayLoopPass.java"
TL = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/TailLoopPass.java"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
POS = ("reg-stride1-unroll", "pos-stride3-unroll", "pos-tail-int-stride", "pos-tail-word-stride")
NEG = ("neg-counted-zero-stride", "neg-counted-nondivisible", "neg-counted-boxed-acc",
       "neg-tail-zero-stride", "neg-tail-neg-stride", "neg-tail-nonfield")
JAVA = r"""package ghcjvm.compiler.opt;
import ghcjvm.compiler.Jstg.*;
import java.util.List;
import java.util.Map;
public final class W285S2bCheck {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Ident id(String k) { return new Ident(k, "binding", null, null, "v", k, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static Lit lit(String v, String t) { return new Lit("number", t, v, null, null, null, null, null); }
  static OpE op(String n, List<Arg> a, List<Rep> r) { return new OpE(new Op("primop", n, null, null, null, null, null), a, r, null); }
  static AltType prim(Rep r) { return new AltType("prim", 0, null, r); }
  static Alt dflt(Expr e) { return new Alt("default", null, null, List.of(), e); }
  static boolean hasLit(Expr e, String v) {
    if (e instanceof OpE o) { for (Arg a : o.args()) if (a instanceof LitArg l && v.equals(l.lit().value())) return true; }
    if (e instanceof App a) { for (Arg ar : a.args()) if (ar instanceof LitArg l && v.equals(l.lit().value())) return true; }
    if (e instanceof CaseE c) { if (hasLit(c.scrut(), v)) return true; for (Alt x : c.alts()) if (hasLit(x.rhs(), v)) return true; }
    if (e instanceof LetE l) { if (hasLit(l.body(), v)) return true; for (Bind x : l.binds()) if (x.rhs() instanceof Closure cl && hasLit(cl.body(), v)) return true; }
    if (e instanceof TickE t) return hasLit(t.body(), v);
    return false;
  }
  static Doc tailDoc(Rep fr, String vk, String opn, String sv, String lt, Rep orr) {
    Expr arm = op(opn, List.of(new VarArg(id(vk)), new LitArg(lit(sv, lt))), null);
    Expr inner = new CaseE(new App(id("box"), List.of()), b("wild", Rep.LIFTED), new AltType("alg", 1, null, null),
        List.of(new Alt("data", id("I#"), null, List.of(b("x", fr)), arm)));
    Expr outer = new CaseE(inner, b("y", orr), prim(orr), List.of(dflt(new LitE(lit("0", "int")))));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(new Bind(b("top", Rep.LIFTED),
        new Closure("non-updatable", null, List.of(), List.of(), outer, List.of(), false))))), Map.of(), Map.of(), Map.of(), null);
  }
  static boolean floated(Doc d) {
    Closure c = (Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs();
    return c.body() instanceof CaseE ce && ce.scrut() instanceof App a && a.fun().key().equals("box") && ce.alts().get(0).rhs() instanceof CaseE;
  }
  static Doc countDoc(String stride, String last, Rep accRep) {
    Expr step = new CaseE(op("+#", List.of(new VarArg(id("idx")), new LitArg(lit(stride, "int"))), List.of(Rep.INT)),
        b("idx2", Rep.INT), prim(Rep.INT), List.of(dflt(new App(id("wgo"), List.of(new VarArg(id("idx2")), new VarArg(id("acc2")))))));
    Expr fold = new CaseE(op("+#", List.of(new VarArg(id("acc")), new VarArg(id("idx"))), List.of(Rep.INT)),
        b("acc2", accRep), prim(accRep), List.of(dflt(step)));
    Expr disp = new CaseE(new App(id("idx"), List.of()), b("wild", Rep.INT), new AltType("alg", 0, null, null),
        List.of(dflt(fold), new Alt("lit", null, lit(last, "int"), List.of(), new App(id("exit"), List.of(new VarArg(id("acc")))))));
    Expr pre = new CaseE(op("+#", List.of(new VarArg(id("acc")), new VarArg(id("idx"))), List.of(Rep.INT)), b("accPre", accRep), prim(accRep), List.of(dflt(disp)));
    Closure w = new Closure("non-updatable", null, List.of(), List.of(b("idx", Rep.INT), b("acc", accRep)), pre, List.of(), false);
    Expr nest = new LetE(false, true, List.of(new Bind(b("wgo", Rep.LIFTED), w)),
        new App(id("wgo"), List.of(new LitArg(lit("0", "int")), new LitArg(lit("0", "int")))));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(new Bind(b("top", Rep.LIFTED),
        new Closure("non-updatable", null, List.of(), List.of(), nest, List.of(), false))))), Map.of(), Map.of(), Map.of(), null);
  }
  static Expr topBody(Doc d) { return ((Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs()).body(); }
  public static void main(String[] args) {
    TailLoopPass tl = new TailLoopPass();
    CountedArrayLoopPass ca = new CountedArrayLoopPass();
    leg("reg-stride1-unroll", () -> { Doc d = countDoc("1", "2", Rep.INT); Doc o = ca.apply(new OptCtx(), d);
      yes(o != d && hasLit(topBody(o), "1") && hasLit(topBody(o), "2"), "stride1 unroll indices 0,1,2"); });
    leg("pos-stride3-unroll", () -> { Doc d = countDoc("3", "6", Rep.INT); Doc o = ca.apply(new OptCtx(), d);
      yes(o != d && hasLit(topBody(o), "3") && hasLit(topBody(o), "6"), "stride3 unroll indices 0,3,6, pre-fix refused"); });
    leg("pos-tail-int-stride", () -> { Doc d = tailDoc(Rep.INT, "x", "+#", "3", "int", Rep.INT);
      yes(floated(tl.apply(new OptCtx(), d)), "INT +# x 3 null-reps arm floats"); });
    leg("pos-tail-word-stride", () -> { Doc d = tailDoc(Rep.WORD, "x", "plusWord#", "4", "word", Rep.WORD);
      yes(floated(tl.apply(new OptCtx(), d)), "WORD plusWord# x 4 null-reps arm floats"); });
    leg("neg-counted-zero-stride", () -> { Doc d = countDoc("0", "6", Rep.INT); yes(ca.apply(new OptCtx(), d) == d, "stride 0 refused"); });
    leg("neg-counted-nondivisible", () -> { Doc d = countDoc("3", "7", Rep.INT); yes(ca.apply(new OptCtx(), d) == d, "non-divisible span refused"); });
    leg("neg-counted-boxed-acc", () -> { Doc d = countDoc("3", "6", Rep.LIFTED); yes(ca.apply(new OptCtx(), d) == d, "boxed acc lane refused for stride>1"); });
    leg("neg-tail-zero-stride", () -> { Doc d = tailDoc(Rep.INT, "x", "+#", "0", "int", Rep.INT); yes(tl.apply(new OptCtx(), d) == d, "tail stride 0 refused"); });
    leg("neg-tail-neg-stride", () -> { Doc d = tailDoc(Rep.INT, "x", "+#", "-2", "int", Rep.INT); yes(tl.apply(new OptCtx(), d) == d, "tail negative stride refused"); });
    leg("neg-tail-nonfield", () -> { Doc d = tailDoc(Rep.INT, "thunk", "+#", "3", "int", Rep.INT); yes(tl.apply(new OptCtx(), d) == d, "non-field operand refused"); });
    System.out.println(fails == 0 ? "W285S2B SUMMARY ok" : "W285S2B SUMMARY failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_stride_guards(self) -> None:
        ca, tl = CA.read_text(), TL.read_text()
        self.assertIn("Note [Multi-stride counted unroll]", ca)
        self.assertIn("long stride = indexStride(", ca)
        self.assertIn("(last - first) % stride != 0", ca)
        self.assertIn("stride > 1 && !accB.reps().equals(INT)", ca)
        self.assertIn("first + k * stride", ca)
        self.assertNotIn("indexAdvancesByOne", ca)
        self.assertIn("Note [Strided step tail]", tl)
        self.assertIn("isStridedStepArm(op, outer, innerArm, letBinders, binderReps)", tl)
        self.assertIn("stride < 2 || stride > 16", tl)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = COMP / "ghcjvm/compiler/opt/TailLoopPass.class"
        stale = not cls_file.is_file() or any(s.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for s in (CA, TL))
        if stale:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w285-s2b-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W285S2bCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}",
                            "ghcjvm.compiler.opt.W285S2bCheck"],
                           cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-4000:] + p.stdout[-4000:])
        for marker in POS + NEG:
            self.assertIn("ok " + marker, p.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
