#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w286-e08): direct strict-enum + mapped-head scalar fusion.
Regression: EnumFold refused the direct-case [lo..hi] producer (body is the
primop test case itself, cons in the step arm) that GHC emits; StreamFold pair
fusion refused a producer whose head value is a mapped primop (lo*#lo).
Fix: EnumFold normalizes the direct producer (base folds no head, step drops
the cons/tail case, head box synth'd as a rest bind; literal zero step and
trapping/other heads refuse). StreamFold carries one extra total primop layer
as the head map into the counting loop; zero step / trapping map ops refuse."""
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
public final class W286Probe {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Ident con(String n) { return new Ident(n, "data", "u", "GHC.Types", "con", n.equals("(:)") ? ":" : n, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static LitArg litA(String x) { return new LitArg(new Lit("number", "int", x, null, null, null, null, null)); }
  static final AltType ALG = new AltType("alg", 0, null, null);
  static final AltType PRIMI = new AltType("prim", 0, null, Rep.INT);
  static Closure fn(List<Binder> a, Expr body, List<Rep> res) { return new Closure("reentrant", "none", List.of(), a, body, res, false); }
  static Closure fnf(List<Ident> f, List<Binder> a, Expr body, List<Rep> res) { return new Closure("reentrant", "none", f, a, body, res, false); }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w286: " + leg); } else { bad.add(leg); } }
  static Map<String, Constructor> ctors() {
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put("[]", new Constructor(con("[]"), id("List"), 0, 0, List.of(), null));
    m.put("(:)", new Constructor(con("(:)"), id("List"), 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    m.put("I#", new Constructor(con("I#"), id("Int"), 0, 1, List.of(Rep.INT), null)); return m; }
  static OpE op(String n, Arg... as) { return new OpE(new Op("primop", n, null, null, null, null, null), List.of(as), List.of(Rep.INT), null); }
  static Alt defA(Expr r) { return new Alt("default", null, null, List.of(), r); }
  static Alt litA2(String x, Expr r) { return new Alt("lit", null, new Lit("number", "int", x, null, null, null, null, null), List.of(b("gd", Rep.INT)), r); }
  static CaseE pcase(Expr s, String bn, Expr r) { return new CaseE(s, b(bn, Rep.INT), PRIMI, List.of(defA(r))); }
  static Closure go() {
    Expr step = pcase(op("+#", v("acc"), v("vf")), "accN", new App(id("go"), List.of(v("accN"), v("ws"))));
    Expr elem = new CaseE(new App(id("w"), List.of()), b("eb", Rep.LIFTED), ALG, List.of(new Alt("data", con("I#"), null, List.of(b("vf", Rep.INT)), step)));
    Expr body = new CaseE(new App(id("zs"), List.of()), b("sd", Rep.LIFTED), ALG, List.of(new Alt("data", con("[]"), null, List.of(), new App(id("acc"), List.of())), new Alt("data", con("(:)"), null, List.of(b("w", Rep.LIFTED), b("ws", Rep.LIFTED)), elem)));
    return fnf(List.of(id("go")), List.of(b("acc", Rep.INT), b("zs", Rep.LIFTED)), body, List.of(Rep.INT)); }
  static Expr entry(App prodCall, App goCall) {
    Expr inner = new CaseE(goCall, b("r", Rep.INT), PRIMI, List.of(defA(new App(id("r"), List.of()))));
    return new CaseE(prodCall, b("l", Rep.LIFTED), ALG, List.of(defA(inner))); }
  static Doc doc(Bind main) { return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(main))), ctors(), Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of())); }
  static Doc pairDoc(Closure prod) {
    LetE let = new LetE(true, true, List.of(new Bind(new Binder(id("prod"), List.of(Rep.LIFTED), false), prod), new Bind(new Binder(id("go"), List.of(Rep.LIFTED), false), go())), entry(new App(id("prod"), List.of(v("lo0"), v("hi0"))), new App(id("go"), List.of(v("acc0"), v("l")))));
    return doc(new Bind(new Binder(id("main"), List.of(Rep.LIFTED), true), fn(List.of(b("lo0", Rep.INT), b("hi0", Rep.INT), b("acc0", Rep.INT)), let, List.of(Rep.INT)))); }
  static Expr nest(String headVal, String stepLit) {
    Expr cons = new ConE(con("(:)"), List.of(v("h"), v("ds")), List.of());
    Expr hd = new CaseE(new ConE(con("I#"), List.of(v(headVal)), List.of(List.of(Rep.INT))), b("h", Rep.LIFTED), ALG, List.of(new Alt("data", con("I#"), null, List.of(b("hw", Rep.INT)), cons)));
    Expr tl = new CaseE(new App(id("prod"), List.of(v("nx"), v("hi"))), b("ds", Rep.LIFTED), ALG, List.of(defA(hd)));
    return pcase(op("+#", v("lo"), litA(stepLit)), "nx", tl); }
  static Closure directProd(String stepLit) {
    Expr body = new CaseE(op("<=#", v("lo"), v("hi")), b("gd", Rep.INT), PRIMI, List.of(litA2("1", nest("lo", stepLit)), litA2("0", new ConE(con("[]"), List.of(), List.of()))));
    return fnf(List.of(id("prod")), List.of(b("lo", Rep.INT), b("hi", Rep.INT)), body, List.of(Rep.LIFTED)); }
  static Closure mappedProd(String mapOp, String stepLit) {
    Expr step = pcase(op(mapOp, v("lo"), v("lo")), "mq", nest("mq", stepLit));
    Expr body = new CaseE(op("<=#", v("lo"), v("hi")), b("gd", Rep.INT), PRIMI, List.of(litA2("1", step), litA2("0", new ConE(con("[]"), List.of(), List.of()))));
    return fnf(List.of(id("prod")), List.of(b("lo", Rep.INT), b("hi", Rep.INT)), body, List.of(Rep.LIFTED)); }
  static void walk(Expr e, List<Closure> out) {
    if (e instanceof CaseE c) { walk(c.scrut(), out); c.alts().forEach(a -> walk(a.rhs(), out)); }
    else if (e instanceof LetE l) { for (Bind bd : l.binds()) { if (bd.rhs() instanceof Closure cl) { out.add(cl); if (cl.body() != null) { walk(cl.body(), out); } } } walk(l.body(), out); }
    else if (e instanceof TickE t) { walk(t.body(), out); } }
  static boolean hasOp(Expr e, String n) {
    if (e instanceof OpE o) { return n.equals(o.op().name()); }
    if (e instanceof CaseE c) { return hasOp(c.scrut(), n) || c.alts().stream().anyMatch(a -> hasOp(a.rhs(), n)); }
    if (e instanceof LetE l) { boolean inBind = l.binds().stream().anyMatch(x -> x.rhs() instanceof Closure cl && cl.body() != null && hasOp(cl.body(), n)); return inBind || hasOp(l.body(), n); }
    if (e instanceof TickE t) { return hasOp(t.body(), n); } return false; }
  static boolean hasCons(Expr e) {
    if (e instanceof ConE c) { return ":".equals(c.con().name()); }
    if (e instanceof CaseE c) { return hasCons(c.scrut()) || c.alts().stream().anyMatch(a -> hasCons(a.rhs())); }
    if (e instanceof LetE l) { boolean inBind = l.binds().stream().anyMatch(x -> x.rhs() instanceof Closure cl && cl.body() != null && hasCons(cl.body())); return inBind || hasCons(l.body()); }
    if (e instanceof TickE t) { return hasCons(t.body()); } return false; }
  static Closure loop(Doc d) {
    List<Closure> all = new ArrayList<>();
    for (Item it : d.bindings()) { if (it instanceof BindGroup g) { for (Bind bd : g.binds()) { if (bd.rhs() instanceof Closure cl) { if (!"main".equals(bd.binder().id().key())) { all.add(cl); } if (cl.body() != null) { walk(cl.body(), all); } } } } }
    for (Closure cl : all) { if (cl.args().size() >= 2 && cl.body() != null && hasOp(cl.body(), "<=#") && !hasCons(cl.body())) { return cl; } } return null; }
  static boolean fused(Doc in, Doc out, int loopArgs) {
    if (out == in) { return false; } Closure l = loop(out); if (l == null || l.args().size() != loopArgs) { return false; }
    try { JstgVerify.verify(out); } catch (Throwable t) { System.out.println("verify-fail: " + t.getMessage()); return false; } return true; }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    EnumFoldFusionPass ef = new EnumFoldFusionPass();
    StreamFoldFusionPass sf = new StreamFoldFusionPass();
    Doc e1 = pairDoc(directProd("1")); check(bad, "regression ef direct enum fused", fused(e1, ef.apply(new OptCtx(), e1), 3));
    Doc e2 = pairDoc(directProd("2")); Doc oe2 = ef.apply(new OptCtx(), e2); check(bad, "ef direct enum step2 fused", fused(e2, oe2, 3) && hasOp(loop(oe2).body(), "+#"));
    Doc e0 = pairDoc(directProd("0")); check(bad, "ef direct step==0 refused", ef.apply(new OptCtx(), e0) == e0);
    Doc m1 = pairDoc(mappedProd("*#", "1")); Doc om = sf.apply(new OptCtx(), m1); check(bad, "sf enum mapped-head fused", fused(m1, om, 3) && hasOp(loop(om).body(), "*#"));
    Doc m2 = pairDoc(mappedProd("/#", "1")); check(bad, "sf trapping map refused", sf.apply(new OptCtx(), m2) == m2);
    Doc m0 = pairDoc(mappedProd("*#", "0")); check(bad, "sf mapped step==0 refused", sf.apply(new OptCtx(), m0) == m0);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); } } }
'''
def _run() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build" / "test-javac-cache" / "w286-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W286Probe.java"; f.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([f], classpath=[COMPILER, RTS])
    p = subprocess.run([shutil.which("java") or "java", "-cp", ":".join(str(p) for p in (classes, COMPILER, RTS)), "ghcjvm.compiler.W286Probe"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    if p.returncode != 0:
        raise AssertionError(p.stdout + p.stderr)
    return p.stdout
class EnumMapScalarFusionTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None: cls.out = _run()
    def test_positive(self) -> None:
        for leg in ("regression ef direct enum fused", "ef direct enum step2 fused", "sf enum mapped-head fused"):
            self.assertIn("ok w286: " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("ef direct step==0 refused", "sf trapping map refused", "sf mapped step==0 refused"):
            self.assertIn("ok w286: " + leg, self.out, leg)
    def test_loc_and_guards(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        base = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
        self.assertIn("direct", (base / "EnumFoldFusionPass.java").read_text())
        self.assertIn("headMapOp", (base / "StreamFoldFusionPass.java").read_text())
if __name__ == "__main__":
    unittest.main()
