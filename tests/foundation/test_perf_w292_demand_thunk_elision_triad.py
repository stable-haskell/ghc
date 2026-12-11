#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w292-e05: tick-transparent strict-let elision +
single-use let-variable scrutinee producer cloning.
Regression: a tick on the spine vetoed strict-call-arg/strict-op-arg/
trivial-inline outright, and a demanding case over a single-use let
variable scrutinee recorded no producer demand. Fix: ticks bind and
evaluate nothing, so in-place replacement under a tick spine keeps the
evaluation point and exception order; a non-recursive single-use thunk
whose body is the producer call is demand-transparent. (+): plain and
ticked strict/primop/trivial elisions, plain and let-variable clone
retargets, verify-green. (-): lazy callee, shadowed RHS free variable,
multi-use let variable, and case-binder-shadowed let variable all
refuse identically."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
OPT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
CLONE, THUNK = OPT / "DemandProducerCloningPass.java", OPT / "DemandThunkElisionPass.java"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
REG = ("reg-thunk-ticked-strict", "reg-clone-letvar")
POS = ("pos-thunk-plain-strict", "pos-thunk-ticked-op", "pos-thunk-ticked-trivial", "pos-clone-plain")
NEG = ("neg-thunk-ticked-lazy", "neg-thunk-ticked-shadow", "neg-clone-letvar-multiuse", "neg-clone-letvar-shadow")
JAVA = r"""
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.opt.*;
import java.util.*;
public final class W292E05Check {
  static int bad;
  static void ck(boolean c, String n) { System.out.println((c ? "ok " : "FAIL ") + n); if (!c) bad++; }
  static Ident id(String n, String e, String mod, int ord) { Map<String, Object> m = new LinkedHashMap<>(); m.put("entity", e); if (mod != null) m.put("module", mod); m.put("name", n); String ns = e.equals("constructor") ? "d" : e.equals("tycon") ? "t" : "v"; if (mod != null) m.put("unit", "main"); if (ord >= 0) m.put("ord", ord); return new Ident(ghcjvm.rts.Json.render(m), e, mod == null ? null : "main", mod, ns, n, null, ord); }
  static Ident top(String n) { return id(n, "binding", "Demo", -1); }
  static Ident loc(String n) { return id(n, "binding", null, 0); }
  static Ident con(String n) { return id(n, "constructor", "Demo", -1); }
  static Ident ty(String n) { return id(n, "tycon", "Demo", -1); }
  static final Ident BOX = con("MkBox"), BOXTY = ty("Box");
  static Binder B(String k) { return new Binder(loc(k), List.of(Rep.LIFTED), false); }
  static Binder BT(Ident i) { return new Binder(i, List.of(Rep.LIFTED), false); }
  static VarArg v(String k) { return new VarArg(loc(k)); }
  static Lit lit(String x) { return new Lit("number", "int", x, null, null, null, null, null); }
  static LitArg litA(String x) { return new LitArg(lit(x)); }
  static OpE op(String n, Arg... as) { return new OpE(new Op("primop", n, null, null, null, null, null), List.of(as), List.of(Rep.INT), null); }
  static Closure fn(List<Binder> a, Expr body) { return new Closure("reentrant", "none", List.of(), a, body, List.of(Rep.LIFTED), false); }
  static Closure fnf(List<Ident> f, List<Binder> a, Expr body, List<Rep> res) { return new Closure("reentrant", "none", f, a, body, res, false); }
  static App A(Ident f, Arg... xs) { return new App(f, List.of(xs)); }
  static App av(String k) { return new App(loc(k), List.of()); }
  static Alt dalt(Expr r) { return new Alt("default", null, null, List.of(), r); }
  static long cnt(OptCtx ctx, String pass, String rule) { return ctx.statsFor(pass).counters().getOrDefault("rewrote/" + rule, 0L); }
  static Doc doc(List<Item> items) { Map<String, Constructor> cs = new LinkedHashMap<>(); cs.put(BOX.key(), new Constructor(BOX, BOXTY, 0, 1, List.of(Rep.LIFTED), null)); Map<String, TyConEntry> ts = new LinkedHashMap<>(); ts.put(BOXTY.key(), new TyConEntry(BOXTY, List.of(BOX), List.of(1))); return new Doc("main", "Demo", List.of(), items, cs, ts, Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of())); }
  static BindGroup grp(Ident i, Closure c) { return new BindGroup(false, List.of(new Bind(BT(i), c))); }
  static CaseE boxCase(Expr s, String w, String f, Expr rhs) { return new CaseE(s, B(w), new AltType("alg", 1, BOXTY, Rep.LIFTED), List.of(new Alt("data", BOX, null, List.of(B(f)), rhs))); }
  static Closure thunk(List<Ident> free, Expr body) { return new Closure("updatable", "none", free, List.of(), body, List.of(Rep.LIFTED), false); }
  static Expr mainBody(Doc d, String name) { for (Item it : d.bindings()) if (it instanceof BindGroup g) for (Bind b : g.binds()) if (b.binder().id().name().equals(name) && b.rhs() instanceof Closure c) return c.body(); return null; }
  static Closure strictF() { return fn(List.of(B("fx")), boxCase(av("fx"), "fr", "ff", av("ff"))); }
  static Closure lazyL() { return fn(List.of(B("lx")), new ConE(BOX, List.of(v("lx")), List.of(List.of(Rep.LIFTED)))); }
  static Doc thunkDoc(Expr letBody, Expr rhs, List<Ident> free, boolean intMain) {
    Closure main = intMain ? fnf(List.of(), List.of(BT(loc("ca")), BT(loc("wu"))), letBody, List.of(Rep.INT)) : fn(List.of(BT(loc("ca")), BT(loc("wu"))), letBody);
    return doc(List.of(grp(top("wF"), strictF()), grp(top("wL"), lazyL()), grp(top("wmain"), main))); }
  static Expr letT(Expr rhs, List<Ident> free, Expr body) { return new LetE(false, false, List.of(new Bind(B("wt"), thunk(free, rhs))), body); }
  static void thunkLegs() {
    Expr rhsInd = A(loc("wu"));
    { Expr b = letT(rhsInd, List.of(loc("wu")), A(top("wF"), v("wt"))); Doc d = thunkDoc(b, rhsInd, null, false); OptCtx c = new OptCtx(); Doc o = new DemandThunkElisionPass().apply(c, d); JstgVerify.verify(o); ck(cnt(c, DemandThunkElisionPass.NAME, "strict-call-arg") == 1, "pos-thunk-plain-strict"); }
    { Expr b = letT(rhsInd, List.of(loc("wu")), new TickE("scc", new TickE("scc2", A(top("wF"), v("wt"))))); Doc d = thunkDoc(b, rhsInd, null, false); OptCtx c = new OptCtx(); Doc o = new DemandThunkElisionPass().apply(c, d); JstgVerify.verify(o); ck(cnt(c, DemandThunkElisionPass.NAME, "strict-call-arg") == 1 && mainBody(o, "wmain") instanceof TickE, "reg-thunk-ticked-strict"); }
    { Expr b = letT(rhsInd, List.of(loc("wu")), new TickE("scc", op("+#", v("wt"), litA("1")))); Doc d = thunkDoc(b, rhsInd, null, true); OptCtx c = new OptCtx(); Doc o = new DemandThunkElisionPass().apply(c, d); JstgVerify.verify(o); ck(cnt(c, DemandThunkElisionPass.NAME, "strict-op-arg") == 1, "pos-thunk-ticked-op"); }
    { Expr rhsCon = new ConE(BOX, List.of(v("ca")), List.of(List.of(Rep.LIFTED))); Expr b = letT(rhsCon, List.of(loc("ca")), new TickE("scc", av("wt"))); Doc d = thunkDoc(b, rhsCon, null, false); OptCtx c = new OptCtx(); Doc o = new DemandThunkElisionPass().apply(c, d); JstgVerify.verify(o); ck(cnt(c, DemandThunkElisionPass.NAME, "trivial-thunk-inline") == 1, "pos-thunk-ticked-trivial"); }
    { Expr b = letT(rhsInd, List.of(loc("wu")), new TickE("scc", A(top("wL"), v("wt")))); Doc d = thunkDoc(b, rhsInd, null, false); OptCtx c = new OptCtx(); Doc o = new DemandThunkElisionPass().apply(c, d); JstgVerify.verify(o); ck(cnt(c, DemandThunkElisionPass.NAME, "strict-call-arg") == 0 && o == d, "neg-thunk-ticked-lazy"); }
    { Expr inner = new TickE("scc", A(top("wF"), v("wt"))); Expr outer = new CaseE(A(loc("wu")), B("wu"), new AltType("alg", 1, BOXTY, Rep.LIFTED), List.of(new Alt("data", BOX, null, List.of(B("ch")), inner))); Expr b = letT(rhsInd, List.of(loc("wu")), outer); Doc d = thunkDoc(b, rhsInd, null, false); OptCtx c = new OptCtx(); Doc o = new DemandThunkElisionPass().apply(c, d); JstgVerify.verify(o); ck(cnt(c, DemandThunkElisionPass.NAME, "strict-call-arg") == 0, "neg-thunk-ticked-shadow"); }
  }
  static Closure mkProd() { return fn(List.of(BT(loc("cv"))), new ConE(BOX, List.of(v("cv")), List.of(List.of(Rep.LIFTED)))); }
  static Doc cloneDoc(Expr userBody) { return doc(List.of(grp(top("mkB"), mkProd()), grp(top("useB"), fn(List.of(BT(loc("ca")), BT(loc("cg"))), userBody)))); }
  static Expr letR(Expr body, Expr altRhs) { Closure th = thunk(List.of(loc("ca")), A(top("mkB"), v("ca"))); return new LetE(false, false, List.of(new Bind(B("cr"), th)), boxCase(av("cr"), "cw", "cf", altRhs)); }
  static String thunkFun(Doc d) { Expr b = mainBody(d, "useB"); if (b instanceof LetE l && l.binds().get(0).rhs() instanceof Closure c && c.body() instanceof App a && a.fun() != null) return a.fun().name(); return null; }
  static void cloneLegs() {
    System.setProperty(DemandProducerCloningPass.PROPERTY, "true");
    { Expr demand = boxCase(A(top("mkB"), v("ca")), "cw", "cf", av("cf")); Doc d = cloneDoc(demand); OptCtx c = new OptCtx(true, 4); Doc o = new DemandProducerCloningPass().apply(c, d); JstgVerify.verify(o); ck(cnt(c, DemandProducerCloningPass.NAME, "producer-cloned") == 1 && cnt(c, DemandProducerCloningPass.NAME, "callsite-retargeted") == 1, "pos-clone-plain"); }
    { Doc d = cloneDoc(letR(null, av("cf"))); OptCtx c = new OptCtx(true, 4); Doc o = new DemandProducerCloningPass().apply(c, d); JstgVerify.verify(o); ck(cnt(c, DemandProducerCloningPass.NAME, "producer-cloned") == 1 && cnt(c, DemandProducerCloningPass.NAME, "callsite-retargeted") == 1 && "mkB$strictFields".equals(thunkFun(o)), "reg-clone-letvar"); }
    { Doc d = cloneDoc(letR(null, av("cr"))); OptCtx c = new OptCtx(true, 4); Doc o = new DemandProducerCloningPass().apply(c, d); JstgVerify.verify(o); ck(cnt(c, DemandProducerCloningPass.NAME, "producer-cloned") == 0 && o == d, "neg-clone-letvar-multiuse"); }
    { Expr inner = boxCase(av("cr"), "cw", "cf", av("cf")); Expr outer = new CaseE(A(loc("cg"), v("cr")), B("cr"), new AltType("alg", 1, BOXTY, Rep.LIFTED), List.of(new Alt("data", BOX, null, List.of(B("ch")), inner))); Closure th = thunk(List.of(loc("ca")), A(top("mkB"), v("ca"))); Expr body = new LetE(false, false, List.of(new Bind(B("cr"), th)), outer); Doc d = cloneDoc(body); OptCtx c = new OptCtx(true, 4); Doc o = new DemandProducerCloningPass().apply(c, d); JstgVerify.verify(o); ck(cnt(c, DemandProducerCloningPass.NAME, "producer-cloned") == 0 && o == d, "neg-clone-letvar-shadow"); }
  }
  public static void main(String[] x) { thunkLegs(); cloneLegs(); System.out.println(bad == 0 ? "W292E05 OK" : "W292E05 failures=" + bad); if (bad != 0) System.exit(1); }
}
"""
class SourcePins(unittest.TestCase):
    def test_pins(self) -> None:
        self.assertIn("Tick-transparent strict-let elision", THUNK.read_text())
        self.assertIn("Single-use let-variable scrutinee", CLONE.read_text())
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (COMP.is_dir() and RTS.is_dir()):
            raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
        cls.tmp = tempfile.TemporaryDirectory(prefix="w292e05-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W292E05Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src, CLONE, THUNK], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")): self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.W292E05Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for marker in REG + POS + NEG: self.assertIn("ok " + marker, p.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__": unittest.main()
