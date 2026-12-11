#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w280-s3c): unboxed projections + filtered ranges.
Regression: ref selector, scrutinee single-entry, list/enum sum fusion.
Fix: word-lane selector Spec + nested identity-case chains; word-rep
binder forced by ConE scrutinee; filtered enum fused guarded loop."""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac  # noqa: E402
COMPILER = ROOT / ".build" / "jvm" / "compiler"; RTS = ROOT / ".build" / "jvm" / "rts"
JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W280Probe {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Ident con(String n) { return new Ident(n, "data", "u", "GHC.Types", "con", n, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static Lit lit(String x) { return new Lit("number", "int", x, null, null, null, null, null); }
  static LitArg litA(String x) { return new LitArg(lit(x)); }
  static final AltType ALG = new AltType("alg", 0, null, null);
  static final AltType PRIMI = new AltType("prim", 0, null, Rep.INT);
  static Closure fn(List<Binder> a, Expr body, List<Rep> res) { return new Closure("reentrant", "none", List.of(), a, body, res, false); }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w280: " + leg); } else { bad.add(leg); } }
  static Map<String, Constructor> ctors() {
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put("[]", new Constructor(con("[]"), id("List"), 0, 0, List.of(), null)); m.put("(:)", new Constructor(con("(:)"), id("List"), 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    m.put("I#", new Constructor(con("I#"), id("Int"), 0, 1, List.of(Rep.INT), null)); m.put("A", new Constructor(id("A"), id("Rec"), 0, 3, List.of(Rep.LIFTED, Rep.INT, Rep.INT), null)); m.put("B", new Constructor(id("B"), id("Rec"), 0, 3, List.of(Rep.LIFTED, Rep.INT, Rep.INT), null)); m.put("P", new Constructor(id("P"), id("Pair"), 0, 2, List.of(Rep.LIFTED, Rep.LIFTED), null)); return m; }
  static String sel(List<Alt> alts) {
    try {
      Expr body = new CaseE(new App(id("tgt"), List.of()), null, ALG, alts);
      Bind bind = new Bind(b("sel", Rep.LIFTED), new Closure("updatable", "none", List.of(id("tgt")), List.of(), body, null, false));
      var o = SelectorThunkLowering.match(bind, ctors());
      if (o.isEmpty()) { return "empty"; }
      Object wi = "none"; Object wp = "none"; try { wi = o.get().getClass().getMethod("fieldWordIndex").invoke(o.get()); wp = o.get().getClass().getMethod("wordProjection").invoke(o.get()); } catch (Throwable ignored) {}
      return "present:" + o.get().fieldRefIndex() + ":w" + wi + ":" + wp;
    } catch (Throwable t) { return "THROW:" + t.getClass().getSimpleName(); } }
  static Alt dalt(String c, List<Binder> bs, Expr rhs) { return new Alt("data", id(c), null, bs, rhs); }
  static Alt def(String r) { return new Alt("default", null, null, List.of(), new App(id(r), List.of())); }
  static Expr chain(String scr, String bind, String ret) { return new CaseE(new App(id(scr), List.of()), b(bind, Rep.LIFTED), ALG, List.of(def(ret))); }
  static String se(Expr body, Rep br) {
    try {
      Bind xb = new Bind(b("x", br), new Closure("single-entry", "none", List.of(), List.of(), new App(id("k"), List.of()), null, false));
      return "" + SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(xb), body), xb);
    } catch (Throwable t) { return "THROW:" + t.getClass().getSimpleName(); } }
  static CaseE caseOf(Expr s) { return new CaseE(s, null, null, List.of(new Alt("default", null, null, List.of(), new LitE(lit("1"))))); }
  static Closure sumClosure() {
    OpE plus = new OpE(new Op("primop", "+#", null, null, null, null, null), List.of(v("acc"), v("vf")), List.of(Rep.INT), null);
    Expr step = new CaseE(plus, b("accN", Rep.INT), PRIMI, List.of(new Alt("default", null, null, List.of(), new App(id("sum"), List.of(v("accN"), v("ws"))))));
    Expr elem = new CaseE(new App(id("w"), List.of()), b("eb", Rep.LIFTED), ALG, List.of(new Alt("data", con("I#"), null, List.of(b("vf", Rep.INT)), step)));
    Expr body = new CaseE(new App(id("zs"), List.of()), b("sd", Rep.LIFTED), ALG, List.of(new Alt("data", con("[]"), null, List.of(), new App(id("acc"), List.of())), new Alt("data", con("(:)"), null, List.of(b("w", Rep.LIFTED), b("ws", Rep.LIFTED)), elem)));
    return fn(List.of(b("acc", Rep.INT), b("zs", Rep.LIFTED)), body, List.of(Rep.INT)); }
  static Expr scopeBody(App prodCall) {
    Expr inner = new CaseE(new App(id("sum"), List.of(litA("0"), v("l"))), b("r", Rep.INT), PRIMI, List.of(new Alt("default", null, null, List.of(), new App(id("r"), List.of()))));
    return new CaseE(prodCall, b("l", Rep.LIFTED), ALG, List.of(new Alt("default", null, null, List.of(), inner))); }
  static LetE listLet() {
    Expr prodBody = new CaseE(new App(id("xs"), List.of()), b("pd", Rep.LIFTED), ALG, List.of(new Alt("data", con("[]"), null, List.of(), new ConE(con("[]"), List.of(), List.of())),
        new Alt("data", con("(:)"), null, List.of(b("y", Rep.LIFTED), b("ys", Rep.LIFTED)), new App(id("prod"), List.of(v("ys"))))));
    return new LetE(true, true, List.of(new Bind(new Binder(id("prod"), List.of(Rep.LIFTED), false), fn(List.of(b("xs", Rep.LIFTED)), prodBody, List.of(Rep.LIFTED))),
        new Bind(new Binder(id("sum"), List.of(Rep.INT), false), sumClosure())), scopeBody(new App(id("prod"), List.of(v("xs0"))))); }
  static Alt def2(Expr e) { return new Alt("default", null, null, List.of(), e); }
  static Expr enumCons(boolean filtered, String fop, boolean skipWrong, boolean foreign) {
    Expr cons = new ConE(con("(:)"), List.of(v("h"), v("ds")), List.of());
    Expr afterHead = cons;
    if (filtered) {
      OpE fg = new OpE(new Op("primop", fop, null, null, null, null, null), List.of(foreign ? v("zz") : v("lo"), litA("7")), List.of(Rep.INT), null);
      Alt a1 = new Alt("lit", null, lit("1"), List.of(b("fgd", Rep.INT)), cons);
      Alt a0 = new Alt("lit", null, lit("0"), List.of(b("fgd", Rep.INT)), new App(id(skipWrong ? "h" : "ds"), List.of()));
      afterHead = new CaseE(fg, b("fgd", Rep.INT), PRIMI, List.of(a1, a0)); }
    Expr head = new CaseE(new ConE(con("I#"), List.of(v("lo")), List.of(List.of(Rep.INT))), b("h", Rep.LIFTED), ALG, List.of(def2(afterHead)));
    Expr tail = new CaseE(new App(id("prod"), List.of(v("n"), v("hi"))), b("ds", Rep.LIFTED), ALG, List.of(def2(head))); OpE plus = new OpE(new Op("primop", "+#", null, null, null, null, null), List.of(v("lo"), litA("1")), List.of(Rep.INT), null);
    return new CaseE(plus, b("n", Rep.INT), PRIMI, List.of(def2(tail))); }
  static LetE enumLet(boolean filtered, String fop, boolean skipWrong, boolean foreign) {
    OpE guard = new OpE(new Op("primop", "<=#", null, null, null, null, null), List.of(v("lo"), v("hi")), List.of(Rep.INT), null);
    Alt a1 = new Alt("lit", null, lit("1"), List.of(b("gd", Rep.INT)), enumCons(filtered, fop, skipWrong, foreign));
    Alt a0 = new Alt("lit", null, lit("0"), List.of(b("gd", Rep.INT)), new ConE(con("[]"), List.of(), List.of()));
    Expr body = new CaseE(guard, b("gd", Rep.INT), PRIMI, List.of(a1, a0));
    Closure prod = fn(List.of(b("lo", Rep.INT), b("hi", Rep.INT)), body, List.of(Rep.LIFTED));
    return new LetE(true, true, List.of(new Bind(new Binder(id("prod"), List.of(Rep.LIFTED), false), prod),
        new Bind(new Binder(id("sum"), List.of(Rep.INT), false), sumClosure())), scopeBody(new App(id("prod"), List.of(v("lo0"), v("hi0"))))); }
  static boolean hasOp(Expr e, String n) {
    if (e instanceof OpE o) { return o.op() != null && n.equals(o.op().name()); }
    if (e instanceof CaseE c) { return hasOp(c.scrut(), n) || c.alts().stream().anyMatch(a -> hasOp(a.rhs(), n)); }
    if (e instanceof TickE t) { return hasOp(t.body(), n); }
    if (e instanceof LetE l) { return l.binds().stream().anyMatch(x -> x.rhs() instanceof Closure cl && hasOp(cl.body(), n)) || hasOp(l.body(), n); }
    return false; }
  static boolean enumFusedGuard(LetE out, String op) {
    if (out.binds().size() != 1) { return false; } Closure cl = (Closure) out.binds().get(0).rhs();
    return cl.body() instanceof CaseE c && c.scrut() instanceof OpE oe && op.equals(oe.op().name()) && cl.args().size() == 3; }
  static boolean filteredFused(LetE out) { if (!enumFusedGuard(out, "<=#")) { return false; } Closure cl = (Closure) out.binds().get(0).rhs(); return hasOp(cl.body(), ">=#") && hasOp(cl.body(), "+#"); }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    var bsR = List.of(b("a", Rep.LIFTED), b("bb", Rep.LIFTED));
    var bsW = List.of(b("a", Rep.LIFTED), b("w", Rep.INT), b("vv", Rep.INT));
    check(bad, "regression ref selector", sel(List.of(dalt("P", bsR, new App(id("bb"), List.of())))).equals("present:1:w-1:false")); check(bad, "word selector", sel(List.of(dalt("A", bsW, new App(id("vv"), List.of())))).equals("present:-1:w1:true"));
    var bsW2 = List.of(b("c", Rep.LIFTED), b("w2", Rep.INT), b("v2", Rep.INT));
    check(bad, "word multi selector", sel(List.of(dalt("A", bsW, new App(id("vv"), List.of())), dalt("B", bsW2, new App(id("v2"), List.of())))).equals("present:-1:w1:true"));
    var bsW3 = List.of(b("c", Rep.LIFTED), b("v2", Rep.INT), b("w2", Rep.INT));
    check(bad, "word multi diff refused", sel(List.of(dalt("A", bsW, new App(id("vv"), List.of())), dalt("B", bsW3, new App(id("v2"), List.of())))).equals("empty")); check(bad, "void selector refused", sel(List.of(dalt("A", List.of(b("a", Rep.LIFTED), b("z", Rep.VOID)), new App(id("z"), List.of())))).equals("empty")); check(bad, "nested chain result", sel(List.of(dalt("P", bsR, chain("bb", "ib", "bb")))).equals("present:1:w-1:false")); check(bad, "nested chain scrutinee", sel(List.of(dalt("P", bsR, new CaseE(chain("bb", "ib", "bb"), b("ib2", Rep.LIFTED), ALG, List.of(def("ib2")))))).equals("present:1:w-1:false")); check(bad, "nested chain foreign refused", sel(List.of(dalt("P", bsR, chain("bb", "ib", "zz")))).equals("empty")); check(bad, "regression scrutinee single-entry", se(caseOf(new App(id("x"), List.of())), Rep.LIFTED).equals("true")); check(bad, "word box scrutinee single-entry", se(caseOf(new ConE(con("I#"), List.of(v("x")), List.of(List.of(Rep.INT)))), Rep.INT).equals("true")); check(bad, "word tuple scrutinee single-entry", se(caseOf(new ConE(con("Pair"), List.of(v("x"), litA("1")), List.of())), Rep.INT).equals("true"));
    check(bad, "lifted box scrutinee refused", se(caseOf(new ConE(con("I#"), List.of(v("x")), List.of())), Rep.LIFTED).equals("false")); check(bad, "word box plain refused", se(new ConE(con("I#"), List.of(v("x")), List.of()), Rep.INT).equals("false")); check(bad, "word box twice refused", se(caseOf(new ConE(con("Pair"), List.of(v("x"), v("x")), List.of())), Rep.INT).equals("false"));
    Map<String, Constructor> ct = ctors();
    LetE listIn = listLet();
    check(bad, "regression list sum fuses", ComprehensionSumLowering.rewriteLet(listIn, ct, new HashSet<>()) != listIn);
    LetE e1 = enumLet(false, null, false, false); LetE o1 = ComprehensionSumLowering.rewriteLet(e1, ct, new HashSet<>());
    check(bad, "enum plain fuses unboxed", o1 != e1 && enumFusedGuard(o1, "<=#"));
    LetE e2 = enumLet(true, ">=#", false, false); LetE o2 = ComprehensionSumLowering.rewriteLet(e2, ct, new HashSet<>());
    check(bad, "enum filtered fuses guarded", o2 != e2 && filteredFused(o2));
    LetE e3 = enumLet(true, "/#", false, false); check(bad, "enum filtered div refused", ComprehensionSumLowering.rewriteLet(e3, ct, new HashSet<>()) == e3);
    LetE e4 = enumLet(true, ">=#", true, false); check(bad, "enum filtered skip-wrong refused", ComprehensionSumLowering.rewriteLet(e4, ct, new HashSet<>()) == e4);
    LetE e5 = enumLet(true, ">=#", false, true); check(bad, "enum filtered foreign refused", ComprehensionSumLowering.rewriteLet(e5, ct, new HashSet<>()) == e5);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''
def _run() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build" / "test-javac-cache" / "w280-src"; src.mkdir(parents=True, exist_ok=True); f = src / "W280Probe.java"; f.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([f], classpath=[COMPILER, RTS])
    p = subprocess.run([shutil.which("java") or "java", "-cp", ":".join(str(p) for p in (classes, COMPILER, RTS)), "ghcjvm.compiler.W280Probe"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    if p.returncode != 0:
        raise AssertionError(p.stdout + p.stderr)
    return p.stdout
class SelectorEnumFusionTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_positive(self) -> None:
        for leg in ("regression ref selector", "word selector", "word multi selector", "nested chain result", "nested chain scrutinee", "regression scrutinee single-entry", "word box scrutinee single-entry", "word tuple scrutinee single-entry", "regression list sum fuses", "enum plain fuses unboxed", "enum filtered fuses guarded"):
            self.assertIn("ok w280: " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("word multi diff refused", "void selector refused", "nested chain foreign refused", "lifted box scrutinee refused", "word box plain refused", "word box twice refused", "enum filtered div refused", "enum filtered skip-wrong refused", "enum filtered foreign refused"):
            self.assertIn("ok w280: " + leg, self.out, leg)
    def test_loc_and_guards(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        base = ROOT / "jvm/compiler/src/ghcjvm/compiler"
        self.assertIn("fieldWordIndex", (base / "SelectorThunkLowering.java").read_text())
        self.assertIn("wordBinder", (base / "SingleEntryThunkLowering.java").read_text())
        self.assertIn("filtered enum", (base / "ComprehensionSumLowering.java").read_text())
if __name__ == "__main__":
    unittest.main()
