#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w284-s2a): scalar pair/enum-fold deforestation.
Regression: 2-arg strict fold over enumFromTo fused before this slice.
Fix: EnumFold admits any threaded width, refuses literal zero step; StreamFold
pair path fuses replicate/enum into one counting loop, step==0 refused."""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac  # noqa: E402
COMPILER = ROOT / ".build" / "jvm" / "compiler"; RTS = ROOT / ".build" / "jvm" / "rts"
JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.opt.*;
import java.util.*;
public final class W284Probe {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Ident con(String n) { return new Ident(n, "data", "u", "GHC.Types", "con", n.equals("(:)") ? ":" : n, null, 0); } static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); } static Lit lit(String x) { return new Lit("number", "int", x, null, null, null, null, null); }
  static LitArg litA(String x) { return new LitArg(lit(x)); } static final AltType ALG = new AltType("alg", 0, null, null);
  static final AltType PRIMI = new AltType("prim", 0, null, Rep.INT);
  static Closure fn(List<Binder> a, Expr body, List<Rep> res) { return new Closure("reentrant", "none", List.of(), a, body, res, false); }
  static Closure fnf(List<Ident> f, List<Binder> a, Expr body, List<Rep> res) { return new Closure("reentrant", "none", f, a, body, res, false); }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w284: " + leg); } else { bad.add(leg); } }
  static Map<String, Constructor> ctors() {
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put("[]", new Constructor(con("[]"), id("List"), 0, 0, List.of(), null)); m.put("(:)", new Constructor(con("(:)"), id("List"), 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    m.put("I#", new Constructor(con("I#"), id("Int"), 0, 1, List.of(Rep.INT), null)); return m; }
  static OpE op(String n, Arg... as) { return new OpE(new Op("primop", n, null, null, null, null, null), List.of(as), List.of(Rep.INT), null); }
  static Alt defA(Expr r) { return new Alt("default", null, null, List.of(), r); } static Alt litA2(String x, Expr r) { return new Alt("lit", null, lit(x), List.of(b("gd", Rep.INT)), r); }
  static CaseE pcase(Expr s, String bn, Expr r) { return new CaseE(s, b(bn, Rep.INT), PRIMI, List.of(defA(r))); } static Closure go(boolean three) {
    List<Arg> tail = new ArrayList<>(List.of(v("accN"), v("ws"))); if (three) { tail.add(v("acc2")); }
    Expr step = pcase(op("+#", v("acc"), v("vf")), "accN", new App(id("go"), List.copyOf(tail)));
    Expr elem = new CaseE(new App(id("w"), List.of()), b("eb", Rep.LIFTED), ALG, List.of(new Alt("data", con("I#"), null, List.of(b("vf", Rep.INT)), step)));
    Expr body = new CaseE(new App(id("zs"), List.of()), b("sd", Rep.LIFTED), ALG, List.of(new Alt("data", con("[]"), null, List.of(), new App(id("acc"), List.of())), new Alt("data", con("(:)"), null, List.of(b("w", Rep.LIFTED), b("ws", Rep.LIFTED)), elem)));
    List<Binder> as = new ArrayList<>(List.of(b("acc", Rep.INT), b("zs", Rep.LIFTED))); if (three) { as.add(b("acc2", Rep.INT)); }
    return fnf(List.of(id("go")), as, body, List.of(Rep.INT)); }
  static Expr entry(App prodCall, App goCall) {
    Expr inner = new CaseE(goCall, b("r", Rep.INT), PRIMI, List.of(defA(new App(id("r"), List.of()))));
    return new CaseE(prodCall, b("l", Rep.LIFTED), ALG, List.of(defA(inner))); }
  static Doc doc(Bind main) { return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(main))), ctors(), Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of())); }
  static Doc sfDoc(Closure prod, List<Binder> margs, App prodCall, App goCall) {
    LetE let = new LetE(true, true, List.of(new Bind(new Binder(id("prod"), List.of(Rep.LIFTED), false), prod), new Bind(new Binder(id("go"), List.of(Rep.LIFTED), false), go(false))), entry(prodCall, goCall));
    return doc(new Bind(new Binder(id("main"), List.of(Rep.LIFTED), true), fn(margs, let, List.of(Rep.INT)))); }
  static Expr sfNest(String headState, App self, Expr next, String consHead) {
    Expr cons = new ConE(con("(:)"), List.of(v(consHead), v("ds")), List.of());
    Expr hd = headState == null ? cons : new CaseE(new ConE(con("I#"), List.of(v(headState)), List.of(List.of(Rep.INT))), b("h", Rep.LIFTED), ALG, List.of(new Alt("data", con("I#"), null, List.of(b("hw", Rep.INT)), cons)));
    Expr tl = new CaseE(self, b("ds", Rep.LIFTED), ALG, List.of(defA(hd)));
    return next == null ? tl : pcase(next, "nx", tl); }
  static Doc sfEnum(String stepLit, boolean varStep) {
    List<Arg> selfArgs = new ArrayList<>(List.of(v("nx"))); if (varStep) { selfArgs.add(v("step")); } selfArgs.add(v("hi"));
    Expr next = op("+#", v("lo"), varStep ? v("step") : litA(stepLit));
    Expr step = sfNest("lo", new App(id("prod"), List.copyOf(selfArgs)), next, "h");
    Expr body = new CaseE(op("<=#", v("lo"), v("hi")), b("gd", Rep.INT), PRIMI, List.of(litA2("1", step), litA2("0", new ConE(con("[]"), List.of(), List.of()))));
    List<Binder> as = new ArrayList<>(List.of(b("lo", Rep.INT))); if (varStep) { as.add(b("step", Rep.INT)); } as.add(b("hi", Rep.INT));
    Closure prod = fnf(List.of(id("prod")), as, body, List.of(Rep.LIFTED));
    List<Binder> ma = new ArrayList<>(List.of(b("lo0", Rep.INT))); if (varStep) { ma.add(b("step0", Rep.INT)); } ma.add(b("hi0", Rep.INT));
    List<Arg> pa = new ArrayList<>(List.of(v("lo0"))); if (varStep) { pa.add(v("step0")); } pa.add(v("hi0"));
    return sfDoc(prod, ma, new App(id("prod"), List.copyOf(pa)), new App(id("go"), List.of(litA("0"), v("l")))); }
  static Doc sfRep(String stepLit) {
    Expr step = sfNest(null, new App(id("prod"), List.of(v("nx"))), op("-#", v("n"), litA(stepLit)), "vbox0");
    Expr body = new CaseE(op("<=#", v("n"), litA("0")), b("gd", Rep.INT), PRIMI, List.of(litA2("1", new ConE(con("[]"), List.of(), List.of())), litA2("0", step)));
    Closure prod = fnf(List.of(id("prod"), id("vbox0")), List.of(b("n", Rep.INT)), body, List.of(Rep.LIFTED));
    return sfDoc(prod, List.of(b("n0", Rep.INT), b("vbox0", Rep.LIFTED)), new App(id("prod"), List.of(v("n0"))), new App(id("go"), List.of(litA("0"), v("l")))); }
  static Closure efProd(String stepLit) {
    Expr test = new CaseE(op("<=#", v("lo"), v("hi")), b("gd", Rep.INT), PRIMI, List.of(new Alt("lit", null, lit("1"), List.of(), pcase(op("+#", v("lo"), litA(stepLit)), "nx", new App(id("prod"), List.of(v("nx"), v("hi"))))), new Alt("lit", null, lit("0"), List.of(), new ConE(con("[]"), List.of(), List.of()))));
    Closure tail = fnf(List.of(id("prod"), id("lo"), id("hi")), List.of(), test, List.of(Rep.LIFTED));
    Expr rest = new LetE(false, false, List.of(new Bind(b("h", Rep.LIFTED), new ConRhs("current", con("I#"), List.of(v("lo")), List.of()))), new ConE(con("(:)"), List.of(v("h"), v("t")), List.of()));
    return fnf(List.of(id("prod")), List.of(b("lo", Rep.INT), b("hi", Rep.INT)), new LetE(false, false, List.of(new Bind(b("t", Rep.LIFTED), tail)), rest), List.of(Rep.LIFTED)); }
  static Doc efDoc(boolean three, String stepLit) {
    Closure prod = efProd(stepLit);
    List<Arg> ga = new ArrayList<>(List.of(v("acc0"), v("l"))); if (three) { ga.add(v("acc20")); }
    LetE let = new LetE(true, true, List.of(new Bind(new Binder(id("prod"), List.of(Rep.LIFTED), false), prod), new Bind(new Binder(id("go"), List.of(Rep.LIFTED), false), go(three))), entry(new App(id("prod"), List.of(v("lo0"), v("hi0"))), new App(id("go"), List.copyOf(ga))));
    List<Binder> ma = new ArrayList<>(List.of(b("lo0", Rep.INT), b("hi0", Rep.INT), b("acc0", Rep.INT))); if (three) { ma.add(b("acc20", Rep.INT)); }
    return doc(new Bind(new Binder(id("main"), List.of(Rep.LIFTED), true), fn(ma, let, List.of(Rep.INT)))); }
  static void walk(Expr e, List<Closure> out) {
    if (e instanceof CaseE c) { walk(c.scrut(), out); c.alts().forEach(a -> walk(a.rhs(), out)); }
    else if (e instanceof LetE l) { for (Bind bd : l.binds()) { if (bd.rhs() instanceof Closure cl) { out.add(cl); if (cl.body() != null) { walk(cl.body(), out); } } } walk(l.body(), out); }
    else if (e instanceof TickE t) { walk(t.body(), out); } }
  static boolean hasOp(Expr e, String n) {
    if (e instanceof OpE o) { return n.equals(o.op().name()) || o.args().stream().anyMatch(a -> false); }
    if (e instanceof CaseE c) { return hasOp(c.scrut(), n) || c.alts().stream().anyMatch(a -> hasOp(a.rhs(), n)); }
    if (e instanceof LetE l) { boolean inBind = l.binds().stream().anyMatch(x -> x.rhs() instanceof Closure cl && cl.body() != null && hasOp(cl.body(), n)); return inBind || hasOp(l.body(), n); }
    if (e instanceof TickE t) { return hasOp(t.body(), n); } return false; }
  static boolean hasCons(Expr e) {
    if (e instanceof ConE c) { return ":".equals(c.con().name()); }
    if (e instanceof CaseE c) { return hasCons(c.scrut()) || c.alts().stream().anyMatch(a -> hasCons(a.rhs())); }
    if (e instanceof LetE l) { boolean inBind = l.binds().stream().anyMatch(x -> x.rhs() instanceof Closure cl && cl.body() != null && hasCons(cl.body())); return inBind || hasCons(l.body()); }
    if (e instanceof TickE t) { return hasCons(t.body()); } return false; }
  static Closure loop(Doc d) {
    List<Closure> all = new ArrayList<>(); for (Item it : d.bindings()) { if (it instanceof BindGroup g) { for (Bind bd : g.binds()) { if (bd.rhs() instanceof Closure cl) { if (!"main".equals(bd.binder().id().key())) { all.add(cl); } if (cl.body() != null) { walk(cl.body(), all); } } } } }
    for (Closure cl : all) { if (cl.args().size() >= 2 && cl.body() != null && hasOp(cl.body(), "<=#") && !hasCons(cl.body())) { return cl; } } return null; }
  static boolean fused(Doc in, Doc out, int loopArgs) {
    if (out == in) { return false; } Closure l = loop(out); if (l == null || l.args().size() != loopArgs) { return false; }
    try { JstgVerify.verify(out); } catch (Throwable t) { System.out.println("verify-fail: " + t.getMessage()); return false; } return true; }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    StreamFoldFusionPass sf = new StreamFoldFusionPass();
    Doc e1 = sfEnum("1", false); check(bad, "sf enum+1 scalar fused", fused(e1, sf.apply(new OptCtx(), e1), 3));
    Doc e2 = sfEnum("2", false); Doc o2 = sf.apply(new OptCtx(), e2); check(bad, "sf enum+2 stepped fused", fused(e2, o2, 3) && hasOp(loop(o2).body(), "+#"));
    Doc e3 = sfEnum(null, true); check(bad, "sf enum var-step fused", fused(e3, sf.apply(new OptCtx(), e3), 4));
    Doc r1 = sfRep("1"); check(bad, "sf replicate fused", fused(r1, sf.apply(new OptCtx(), r1), 2));
    Doc e0 = sfEnum("0", false); check(bad, "sf enum step==0 refused", sf.apply(new OptCtx(), e0) == e0);
    Doc r0 = sfRep("0"); check(bad, "sf replicate step==0 refused", sf.apply(new OptCtx(), r0) == r0);
    EnumFoldFusionPass ef = new EnumFoldFusionPass();
    Doc f2 = efDoc(false, "1"); check(bad, "regression ef 2-arg fused", fused(f2, ef.apply(new OptCtx(), f2), 3));
    Doc f3 = efDoc(true, "1"); check(bad, "ef 3-thread fused", fused(f3, ef.apply(new OptCtx(), f3), 4));
    Doc f0 = efDoc(false, "0"); check(bad, "ef step==0 refused", ef.apply(new OptCtx(), f0) == f0);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''
def _run() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build" / "test-javac-cache" / "w284-src"; src.mkdir(parents=True, exist_ok=True); f = src / "W284Probe.java"; f.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([f], classpath=[COMPILER, RTS])
    p = subprocess.run([shutil.which("java") or "java", "-cp", ":".join(str(p) for p in (classes, COMPILER, RTS)), "ghcjvm.compiler.W284Probe"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    if p.returncode != 0:
        raise AssertionError(p.stdout + p.stderr)
    return p.stdout
class PairScalarFusionTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_positive(self) -> None:
        for leg in ("sf enum+1 scalar fused", "sf enum+2 stepped fused", "sf enum var-step fused", "sf replicate fused", "regression ef 2-arg fused", "ef 3-thread fused"):
            self.assertIn("ok w284: " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("sf enum step==0 refused", "sf replicate step==0 refused", "ef step==0 refused"):
            self.assertIn("ok w284: " + leg, self.out, leg)
    def test_loc_and_guards(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        base = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
        self.assertIn("pair-fused", (base / "StreamFoldFusionPass.java").read_text())
        self.assertIn("con.cl.args().size()", (base / "EnumFoldFusionPass.java").read_text())
if __name__ == "__main__":
    unittest.main()
